"""
dl_06_predict.py

Apply trained model to new rasters for inference.
Handles full rasters with sliding window and outputs GeoTIFFs.

Band names are matched by name from rasterio descriptions,
so prediction rasters can have bands in any order or extra bands.

v4 (2026-12-16): predict_raster/predict_from_source copied from
NYS_Wetlands_Prod/prod/dl_06_predict.py -- p1p99 stats ("nodata_policy": "mask")
write nodata wherever an input predictor is missing, plus batched/fp16 inference
and seed ensembles. The CLI below is the factorial's (explicit --stats).
"""

import json
import time
import numpy as np
import rasterio
from rasterio.windows import Window
import torch
import torch.nn as nn
from pathlib import Path
from typing import Callable, Optional
from tqdm import tqdm

from dl_02_dataset import normalize_bands, predictor_invalid_mask
from dl_03_unet_model import get_device
from dl_band_utils import validate_prediction_bands, default_stats_path
from dl_model_utils import assert_mode_matches, load_model


TIMING_STAGES = ("read", "normalize", "forward", "accumulate", "finalize", "write")


def window_positions(height: int, width: int, patch_size: int, overlap: int):
    """Top-left (y, x) offsets of the sliding windows, edge windows included."""
    step = patch_size - overlap
    y_positions = list(range(0, height - patch_size + 1, step))
    x_positions = list(range(0, width - patch_size + 1, step))
    if y_positions[-1] + patch_size < height:
        y_positions.append(height - patch_size)
    if x_positions[-1] + patch_size < width:
        x_positions.append(width - patch_size)
    return y_positions, x_positions


def load_normalization_stats(stats_path: Path) -> dict:
    """Load normalization statistics from JSON."""
    with open(stats_path) as f:
        return json.load(f)


@torch.no_grad()
def predict_raster(
    model: nn.Module,
    input_path: Path,
    output_path: Path,
    stats: dict,
    device: torch.device,
    patch_size: int = 128,
    overlap: int = 64,
    save_probabilities: bool = False
):
    """
    Apply model to a full raster file using a sliding window.

    Thin wrapper that opens the GeoTIFF and delegates to predict_from_source so
    a file-on-disk and an in-memory VirtualHucStack share one inference loop.

    Args:
        model: Trained model
        input_path: Path to input raster (predictor bands, with or without label band)
        output_path: Path for output classification raster
        stats: Normalization statistics
        device: Computation device
        patch_size: Size of sliding window
        overlap: Overlap between windows for smoother predictions
        save_probabilities: Whether to save per-class probability maps
    """
    with rasterio.open(input_path) as src:
        predict_from_source(
            model=model,
            src=src,
            output_path=output_path,
            stats=stats,
            device=device,
            patch_size=patch_size,
            overlap=overlap,
            save_probabilities=save_probabilities,
        )


@torch.no_grad()
def predict_from_source(
    model,
    src,
    output_path: Path,
    stats: dict,
    device: torch.device,
    patch_size: int = 128,
    overlap: int = 64,
    save_probabilities: bool = False,
    timings: Optional[dict] = None,
    batch_size: int = 1,
    precision: str = "fp32",
    prob_transform: Optional[Callable[[np.ndarray], np.ndarray]] = None,
    prob_label: Optional[str] = None,
):
    """
    Apply model to any opened, dataset-like source using a sliding window.

    model: one nn.Module, or a list of them (a seed ensemble). An ensemble
    averages the members' softmax probabilities per window, so each window is
    read and normalized once whatever the number of members.

    batch_size / precision: windows per forward pass, and "fp32" or "fp16"
    (CUDA autocast; fp32 elsewhere). The defaults (1, fp32) are the original
    loop. Batching changes no result: each window is blended exactly as before.

    prob_transform: optional function applied to the blended (C, H, W)
    probabilities before they are written (e.g. temperature calibration). It
    must keep the argmax: the class map is derived BEFORE it is applied.
    prob_label: suffix for the probability band descriptions (e.g. "calibrated T=0.398").

    timings: if a dict is passed, it is filled with wall seconds per stage
    (TIMING_STAGES: window read, normalize, forward = host->device + model +
    softmax + device->host, accumulate, finalize = blend/argmax, write) plus
    "windows", "height", "width" and "total". The forward stage ends with a
    .cpu() copy, which synchronizes the GPU, so its time is real, not queued.

    `src` must expose the rasterio-dataset surface this loop relies on:
        .descriptions  .profile  .nodata  .height  .width
        .read(indexes, window=Window(...)) -> (len(indexes), h, w)
    Both a rasterio DatasetReader and dl_huc_stack.VirtualHucStack satisfy this.
    Predictor windows are read on demand (never the whole raster at once), so a
    full-HUC virtual stack stays bounded by one tile of memory.
    """
    predictor_names = stats["predictor_names"]
    label_band = stats["label_band"]
    class_names = stats["class_names"]
    num_classes = len(class_names)

    profile = src.profile.copy()
    height = src.height
    width = src.width
    nodata = src.nodata

    # Match bands by name -> 1-based indices into the source, in model order.
    raster_bands = list(src.descriptions)
    band_indices = validate_prediction_bands(raster_bands, predictor_names, label_band)

    print(f"Input raster: {width} x {height} pixels")
    print(f"Matched {len(predictor_names)} predictor bands by name")
    print(f"Patch size: {patch_size}, Overlap: {overlap}")

    # Initialize output arrays — always accumulate in probability space
    probabilities = np.zeros((num_classes, height, width), dtype=np.float32)
    counts = np.zeros((height, width), dtype=np.float32)
    # p1p99 stats ("nodata_policy": "mask"): pixels with any missing predictor
    # were never trained on, so they are written as nodata, not guessed.
    mask_nodata = stats.get("nodata_policy") == "mask"
    input_invalid = np.zeros((height, width), dtype=bool) if mask_nodata else None

    t_start = time.perf_counter()
    tm = dict.fromkeys(TIMING_STAGES, 0.0)
    models = list(model) if isinstance(model, (list, tuple)) else [model]
    use_amp = precision == "fp16" and device.type == "cuda"
    if precision not in ("fp32", "fp16"):
        raise ValueError(f"precision must be fp32 or fp16, got {precision!r}")
    batch_size = max(1, int(batch_size))
    buf_x, buf_pos = [], []

    def flush():
        """Forward the buffered windows through every member, average, blend."""
        t2 = time.perf_counter()
        X = torch.from_numpy(np.stack(buf_x)).to(device)
        probs = None
        with torch.autocast("cuda", dtype=torch.float16, enabled=use_amp):
            for m in models:
                p = torch.softmax(m(X).float(), dim=1)
                probs = p if probs is None else probs + p
        if len(models) > 1:
            probs = probs / len(models)
        probs = probs.cpu().numpy()
        t3 = time.perf_counter()
        for (yy, xx), pr in zip(buf_pos, probs):
            probabilities[:, yy:yy+patch_size, xx:xx+patch_size] += pr * weight
            counts[yy:yy+patch_size, xx:xx+patch_size] += weight
        tm["forward"] += t3 - t2
        tm["accumulate"] += time.perf_counter() - t3
        buf_x.clear()
        buf_pos.clear()

    # Build 2D Hanning blending kernel: smooth taper from 1.0 at center
    # to ~0 at edges, eliminating hard tile boundaries
    hann_1d = np.hanning(patch_size).astype(np.float32)
    weight = np.outer(hann_1d, hann_1d)
    # Clamp minimum so pixels still contribute even at corners
    weight = np.clip(weight, 1e-3, None)

    # Generate window positions (final row/column added so edges are covered)
    y_positions, x_positions = window_positions(height, width, patch_size, overlap)

    total_patches = len(y_positions) * len(x_positions)
    print(f"Processing {total_patches} patches... ({len(models)} model(s), batch {batch_size}, "
          f"{'fp16' if use_amp else 'fp32'})")

    # Process patches
    for y in tqdm(y_positions, desc="Rows"):
        for x in x_positions:
            t0 = time.perf_counter()
            # Read this window's predictor bands on demand (in model order)
            patch = src.read(
                band_indices,
                window=Window(x, y, patch_size, patch_size),
            ).astype(np.float32)
            t1 = time.perf_counter()

            if mask_nodata:
                input_invalid[y:y+patch_size, x:x+patch_size] |= predictor_invalid_mask(patch, nodata)

            # Normalize
            normalized = normalize_bands(patch, stats["normalization"], predictor_names, nodata)
            tm["read"] += t1 - t0
            tm["normalize"] += time.perf_counter() - t1

            # Predict in batches; accumulation (Hann-weighted blend) happens in flush()
            buf_x.append(normalized)
            buf_pos.append((y, x))
            if len(buf_x) == batch_size:
                flush()
    if buf_x:
        flush()

    t_fin = time.perf_counter()
    # Normalize accumulated probabilities by total weight
    valid = counts > 0
    probabilities[:, valid] /= counts[valid]
    if mask_nodata:
        valid &= ~input_invalid

    # Derive class predictions from blended probabilities
    predictions = np.where(valid, probabilities.argmax(axis=0).astype(np.uint8), 255)
    if prob_transform is not None and save_probabilities:
        for r in range(0, height, 512):            # row blocks bound the temporary memory
            blk, v = probabilities[:, r:r+512], valid[r:r+512]
            blk[:, v] = prob_transform(blk[:, v])

    t_write = time.perf_counter()
    tm["finalize"] = t_write - t_fin

    # Write output
    profile.update(
        count=1,
        dtype='uint8',
        nodata=255,
        BIGTIFF='YES'
    )

    output_path.parent.mkdir(parents=True, exist_ok=True)

    with rasterio.open(output_path, 'w', **profile) as dst:
        dst.write(predictions, 1)
        dst.set_band_description(1, "Predicted Class")

    print(f"Classification saved to {output_path}")

    # Save probability maps if requested
    if save_probabilities:
        prob_path = output_path.with_name(f"{output_path.stem}_probs.tif")
        prob_profile = profile.copy()
        prob_profile.update(
            count=num_classes,
            dtype='float32',
            nodata=-1
        )

        # Zero out probabilities where no predictions were made
        probabilities[:, ~valid] = -1

        with rasterio.open(prob_path, 'w', **prob_profile) as dst:
            for i in range(num_classes):
                dst.write(probabilities[i], i + 1)
                dst.set_band_description(i + 1, f"{class_names[i]} Probability"
                                         + (f" ({prob_label})" if prob_label else ""))

        print(f"Probability maps saved to {prob_path}")

    tm["write"] = time.perf_counter() - t_write
    if timings is not None:
        timings.update({k: round(v, 2) for k, v in tm.items()})
        timings.update(windows=total_patches, height=height, width=width,
                       total=round(time.perf_counter() - t_start, 2))
        tot = max(timings["total"], 1e-9)
        print("Timing: " + "  ".join(f"{k} {tm[k]:.1f}s ({tm[k] / tot:.0%})" for k in TIMING_STAGES)
              + f"  | {total_patches} windows, {1000 * tm['forward'] / max(total_patches, 1):.1f} ms forward/window")

    # Print class distribution
    unique, counts_arr = np.unique(predictions[predictions != 255], return_counts=True)
    total_valid = counts_arr.sum()
    print("\nPredicted class distribution:")
    for val, count in zip(unique, counts_arr):
        if val < len(class_names):
            pct = count / total_valid * 100
            print(f"  {class_names[val]}: {count:,} pixels ({pct:.1f}%)")


def main(
    model_path: Path,
    input_path: Path,
    output_path: Path,
    stats_path: Path,
    patch_size: int = 128,
    overlap: int = 64,
    base_filters: int = 32,
    depth: int = 4,
    save_probabilities: bool = False,
):
    """
    Main prediction function.

    Args:
        model_path: Path to trained model
        input_path: Path to input raster
        output_path: Path for output classification
        stats_path: Path to normalization stats
        patch_size: Sliding window size
        overlap: Window overlap
        base_filters: Model base filters
        depth: Model depth
        save_probabilities: Save probability maps
    """
    device = get_device()
    print(f"Using device: {device}")

    # Load normalization stats
    stats = load_normalization_stats(stats_path)
    in_channels = stats["in_channels"]
    num_classes = len(stats["class_names"])

    mode = stats.get("classification_mode", "multiclass")
    output_path = output_path.with_name(f"{output_path.stem}_{mode}{output_path.suffix}")

    # Verify model and stats were built for the same classification mode
    assert_mode_matches(model_path, mode)

    # Load model
    print(f"\nLoading model from {model_path}")
    model = load_model(model_path, device, in_channels, num_classes, base_filters, depth)

    # Run prediction
    print(f"\nProcessing {input_path}")
    predict_raster(
        model=model,
        input_path=input_path,
        output_path=output_path,
        stats=stats,
        device=device,
        patch_size=patch_size,
        overlap=overlap,
        save_probabilities=save_probabilities
    )


if __name__ == "__main__":
    import argparse

    parser = argparse.ArgumentParser(description="Apply wetland classification model to raster")
    parser.add_argument("input", type=Path, help="Input raster (predictor bands)")
    parser.add_argument("output", type=Path, help="Output classification raster")
    parser.add_argument("--model", type=Path, default=Path("Models/best_model.pth"))
    parser.add_argument("--stats", type=Path, default=default_stats_path())
    parser.add_argument("--patch-size", type=int, default=128)
    parser.add_argument("--overlap", type=int, default=64)
    parser.add_argument("--base-filters", type=int, default=32,
                        help="Model base filters (auto-detected from checkpoint if available)")
    parser.add_argument("--depth", type=int, default=4,
                        help="Model depth (auto-detected from checkpoint if available)")
    parser.add_argument("--probs", action="store_true", help="Save probability maps")
    args = parser.parse_args()

    # Handle relative paths
    project_root = Path(__file__).parent.parent.parent
    model_path = project_root / args.model if not args.model.is_absolute() else args.model
    stats_path = project_root / args.stats if not args.stats.is_absolute() else args.stats

    main(
        model_path=model_path,
        input_path=args.input,
        output_path=args.output,
        stats_path=stats_path,
        patch_size=args.patch_size,
        overlap=args.overlap,
        base_filters=args.base_filters,
        depth=args.depth,
        save_probabilities=args.probs,
    )
