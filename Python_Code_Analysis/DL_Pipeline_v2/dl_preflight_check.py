"""
dl_preflight_check.py  (factorial v4, plan Phase 0)

Hard gate run on the CPU node BEFORE any GPU time: fails if the patch set is
not wired the way the experiment needs. Each label source lives in its OWN
directory (Decision 4.1) -- R_Patches (field), R_Patches_NWI (paired), and
R_Patches_NWIextra (new locations) -- each with a single MOD_CLASS band, so the
checks are built around directory-aware keys and the field-anchored pools:

  [0] Directory presence + counts (every dir any config needs).
  [1] Off-size patches (WARN): flags non-256x256 patches -- the dataset silently
      skips them (modal-size filter), so they should be known, not surprising.
  [2] Predictor parity: every predictor + MOD_CLASS present & identically named
      in every patch of every dir (authoritative set = stats predictor_names).
      This is also the cross-directory band-set guard: a dir left at an old
      schema (e.g. v3's 21-band patches, no hand/indices) would other-
      wise be dropped SILENTLY by the dataset's band-count filter rather than
      raising -- see dl_02_dataset.py's "Skipping ...: N bands" path.
  [3] Field<->NWI pairing (WARN in v4: Prod field patches whose vector file
      has no PatchGroup get no twin; reverse orphans WARN too)
      + NWIextra HUC12s subset field.
  [4] Footprint identity per paired twin: field & NWI share CRS/transform/H/W/
      nodata (pixel-aligned) -- the paired nwi-vs-fld contrast depends on it.
  [5] Label values in {0,1,2,3,255} per dir + wetland prevalence (flddeg target).
  [6] NWI 255-mask == field 255-mask per twin (Decision 4.2 alignment).
  [7] Field-anchored split + leakage gate: for each seed, resolve_pools succeeds
      (it self-asserts no test footprint reaches train/val) and the test set is
      identical across all configs and drawn only from field (the frozen
      test_hucs_v4 HUC12s).
  [8] Per-config channel counts + per-config/per-mode stats files present.
  [9] Fusion branch partition (--arch mbfusion): branch slices are disjoint,
      cover every channel exactly once, and keep the Geomorph one-hot block
      contiguous inside the terrain branch. Derived from the STATS file's
      predictor_names (what the dataset indexes by), so it also catches drift
      between the stats files and the config registry.
  [10] v4 data + split: the split file matches the pinned sha256
      (dl_experiment_config.SPLIT_SHA256); the field patch set is exactly
      NYS_Wetlands_Prod's R_Patches_Prod basenames (same patches as production);
      every test HUC12 holds field patches; hand >= 0; ndvi/ndwi/ndvi_lo/ndwi_lo
      within [-1, 1]; per-band nodata share in the field dir (report).
  [11] v4 stats: every file is norm=p1p99 with the "mask" nodata policy,
      mask_bands == the full v4 band set, percentiles from the field non-test
      patches of test_hucs_v4, and identical normalization for every shared band
      across all configs and modes (a contrast never mixes scalings).
  [12] Normalization signal (the v3 bug this rerun fixes): on field train
      patches, normalized TPI_local / meanc_local / dmv_local must have
      SD >= 0.01 (v3's global min/max squeezed them into ~0.001 of [0, 1]).
  [13] Test-pixel parity: the labeled test-pixel count (after the nodata mask)
      is identical under every eval-stats file, so all configs score the same
      pixels.

Pixel-level checks ([4]-[6]) accept --sample N to bound I/O on slow storage
(default: all). Exit 0 = all required checks green; 1 = a required check failed.

Usage:
    python dl_preflight_check.py                         # default data-root/stats-dir
    python dl_preflight_check.py --sample 120            # quick pixel checks
    python dl_preflight_check.py --leakage-guard coord   # validate the sensitivity split
"""

import argparse
import sys
from pathlib import Path

import numpy as np
import rasterio
from tqdm import tqdm

from dl_band_utils import load_band_config, discover_bands_from_raster, compute_in_channels
from dl_experiment_config import (
    CONFIGS, config_bands, config_patch_dirs, config_pool_rule,
    FIELD_TEST_DIR, LEAKAGE_GUARD, ALL_BANDS, NORM, SPLIT_FILE, SPLIT_NAME, SPLIT_SHA256,
    field_key, nwi_field_twin, huc12_of, stats_basename, eval_config_name,
    verify_branch_partition,
)
import dl_patch_pools as P

VALID_LABEL_VALUES = {0, 1, 2, 3, 255}
IGNORE_VALUE = 255
PATCH_SIZE = 256
_SHOW_BARS = sys.stderr.isatty()


class Report:
    """Collects check results; required failures drive the exit code."""

    def __init__(self):
        self.failures = 0
        self.warnings = 0

    def ok(self, name, detail=""):
        print(f"  [PASS] {name}" + (f" -- {detail}" if detail else ""))

    def fail(self, name, detail=""):
        self.failures += 1
        print(f"  [FAIL] {name}" + (f" -- {detail}" if detail else ""))

    def warn(self, name, detail=""):
        self.warnings += 1
        print(f"  [WARN] {name}" + (f" -- {detail}" if detail else ""))

    def check(self, condition, name, detail_ok="", detail_fail="", required=True):
        if condition:
            self.ok(name, detail_ok)
        elif required:
            self.fail(name, detail_fail)
        else:
            self.warn(name, detail_fail)
        return bool(condition)


def _header(path: Path) -> dict:
    """Cheap per-patch header: band names, dims, grid, nodata (no pixel read)."""
    with rasterio.open(path) as s:
        return {
            "bands": tuple(s.descriptions),
            "hw": (s.height, s.width),
            "transform": tuple(s.transform)[:6],
            "epsg": s.crs.to_epsg() if s.crs else None,
            "nodata": s.nodata,
        }


def _grid_equal(a: dict, b: dict) -> bool:
    """Two patch headers describe the same grid pixel-for-pixel.

    NaN-aware on nodata (nan != nan under ==) and tolerant on the affine transform
    (float round-trip), so identical grids are not falsely flagged.
    """
    if a["hw"] != b["hw"] or a["epsg"] != b["epsg"]:
        return False
    if not np.allclose(a["transform"], b["transform"], rtol=0, atol=1e-6):
        return False
    na, nb = a["nodata"], b["nodata"]
    na_nan = isinstance(na, float) and np.isnan(na)
    nb_nan = isinstance(nb, float) and np.isnan(nb)
    if na_nan or nb_nan:
        return na_nan and nb_nan
    return na == nb


def _read_label(path: Path, band: str = "MOD_CLASS") -> np.ndarray:
    """MOD_CLASS as int64 with NaN/nodata -> IGNORE (matches the dataset loader)."""
    with rasterio.open(path) as s:
        idx = list(s.descriptions).index(band) + 1
        arr = s.read(idx)
        nod = s.nodata
    if np.issubdtype(arr.dtype, np.floating):
        arr = np.where(np.isnan(arr), IGNORE_VALUE, arr)
    arr = arr.astype(np.int64)
    if nod is not None and not (isinstance(nod, float) and np.isnan(nod)):
        arr = np.where(arr == int(nod), IGNORE_VALUE, arr)
    return arr


def _sampled(files, sample):
    """Deterministic evenly-spaced subsample of a file list (or all if sample None)."""
    if sample is None or sample >= len(files):
        return files
    step = max(1, len(files) // sample)
    return files[::step][:sample]


def run_preflight(data_root: Path, stats_dir: Path, norm_master: Path,
                  seeds=(0, 1, 2, 3, 4), leakage_guard=None,
                  modes=("multiclass", "binary"),
                  sample=None, prod_patches: Path = None) -> int:
    rep = Report()
    guard = leakage_guard or LEAKAGE_GUARD
    band_config = load_band_config()
    print(f"\n=== Factorial v4 preflight ===")
    print(f"data_root={data_root}  stats_dir={stats_dir}  leakage_guard={guard}  "
          f"modes={list(modes)}  sample={sample or 'all'}\n")

    # Authoritative predictor set from the normalization master.
    with open(norm_master) as f:
        master = __import__("json").load(f)
    # v4: the authoritative set is the registry's full band set (the master also
    # lists DEM, which is on the patches but in no config).
    expected_predictors = list(ALL_BANDS)
    master_predictors = master.get("predictor_names", [])

    needed_dirs = sorted({FIELD_TEST_DIR} | {d for c in CONFIGS for d in config_patch_dirs(c)})

    # ---[0] Directory presence + counts ---
    print("[0] Directory presence & counts")
    files_by_dir = {}
    for d in needed_dirs:
        dp = data_root / d
        files = sorted(dp.glob("*.tif")) if dp.is_dir() else []
        files_by_dir[d] = files
        rep.check(len(files) > 0, f"dir '{d}'",
                  detail_ok=f"{len(files)} patches",
                  detail_fail=f"missing or empty: {dp}")
    if rep.failures:
        print("\nPREFLIGHT FAILED -- missing patch directories.")
        return 1

    # ---[1] Off-size patches (WARN) ---
    print("\n[1] Off-size patches (dataset skips non-256x256; flagged, not fatal)")
    headers_by_dir = {}
    for d in needed_dirs:
        headers = {f.name: _header(f) for f in tqdm(files_by_dir[d],
                   desc=f"    headers {d}", leave=False, disable=not _SHOW_BARS)}
        headers_by_dir[d] = headers
        off = {name: h["hw"] for name, h in headers.items() if h["hw"] != (PATCH_SIZE, PATCH_SIZE)}
        rep.check(not off, f"patch sizes '{d}'",
                  detail_ok=f"all {len(headers)} are {PATCH_SIZE}x{PATCH_SIZE}",
                  detail_fail=f"{len(off)} off-size (skipped in training): "
                              f"{dict(list(off.items())[:5])}",
                  required=False)

    # ---[2] Predictor parity ---
    print(f"\n[2] Predictor parity (all {len(expected_predictors)} predictors + "
          f"MOD_CLASS, identically named in every dir)")
    for d in needed_dirs:
        missing = {}
        for name, h in headers_by_dir[d].items():
            bs = set(h["bands"])
            miss = [b for b in expected_predictors if b not in bs] + \
                   (["MOD_CLASS"] if "MOD_CLASS" not in bs else [])
            if miss:
                missing[name] = miss
        rep.check(not missing, f"predictor parity '{d}'",
                  detail_ok=f"all {len(expected_predictors)} predictors + MOD_CLASS present",
                  detail_fail=f"{len(missing)} patch(es) missing bands, e.g. "
                              f"{next(iter(missing.items())) if missing else ''}")

    # ---[3] Pairing (field<->NWI) + NWIextra HUC12 subset ---
    print("\n[3] Field<->NWI pairing + NWIextra HUC12 coverage")
    fld_keys = {field_key(f) for f in files_by_dir[FIELD_TEST_DIR]}
    if "R_Patches_NWI" in files_by_dir:
        twin_keys = {nwi_field_twin(f) for f in files_by_dir["R_Patches_NWI"]}
        # REQUIRED direction: every field patch has an NWI twin. The `paired` pool
        # rule maps field train/val basenames -> NWI, so a field patch without a
        # twin silently shrinks the nwi arm's pool relative to fld and confounds
        # the label contrast with training quantity.
        # v4: a WARN, not a FAIL. The Prod vectors include one file without a
        # PatchGroup column, which nwi_in_patch_extract.sh cannot twin; the count
        # is reported so the nwi arm's slightly smaller pool is on record.
        untwinned = sorted(fld_keys - twin_keys)
        rep.check(not untwinned, "field<->NWI pairing (every field patch twinned)",
                  detail_ok=f"{len(fld_keys)} field footprints all have NWI twins",
                  detail_fail=f"{len(untwinned)}/{len(fld_keys)} field patch(es) lack a twin "
                              f"(nwi pool is that much smaller than fld), e.g. {untwinned[:3]}",
                  required=False)
        # NOT required in reverse: NWI patches with no field twin are never
        # selected by `paired` (the map runs field->NWI), so they are inert.
        # Surfaced as a WARN so the dir-count difference is explained, not mysterious.
        orphans = sorted(twin_keys - fld_keys)
        rep.check(not orphans, "NWI orphans (no field twin)",
                  detail_ok="none",
                  detail_fail=f"{len(orphans)} inert NWI patch(es) never selected by "
                              f"the paired rule, e.g. {orphans[:3]}",
                  required=False)
    if "R_Patches_NWIextra" in files_by_dir:
        fld_hucs = {huc12_of(f) for f in files_by_dir[FIELD_TEST_DIR]}
        ext_hucs = {huc12_of(f) for f in files_by_dir["R_Patches_NWIextra"]}
        rep.check(ext_hucs <= fld_hucs, "NWIextra HUC12 subset of field",
                  detail_ok=f"all {len(ext_hucs)} extra HUC12s within field's {len(fld_hucs)}",
                  detail_fail=f"extra-only HUC12s: {sorted(ext_hucs - fld_hucs)[:5]}")
    if "R_Patches_NWIextra10" in files_by_dir:
        # NOT required: the 10x pool deliberately reaches beyond the field HUC12s.
        # dl_patch_pools._outside_huc_trainval routes those HUC12s to train/val
        # (never test), so this WARN only reports how much of the pool they are.
        fld_hucs = {huc12_of(f) for f in files_by_dir[FIELD_TEST_DIR]}
        e10 = files_by_dir["R_Patches_NWIextra10"]
        out = [f for f in e10 if huc12_of(f) not in fld_hucs]
        rep.check(not out, "NWIextra10 HUC12s outside field (train/val only)",
                  detail_ok="none",
                  detail_fail=f"{len(out)}/{len(e10)} patches in "
                              f"{len({huc12_of(f) for f in out})} non-field HUC12s -> train/val by HUC",
                  required=False)

    # ---[4] Footprint identity per paired twin ---
    print("\n[4] Footprint identity per field<->NWI twin (CRS/transform/H/W/nodata)")
    if "R_Patches_NWI" in headers_by_dir:
        fld_h = {field_key(Path(n)): h for n, h in headers_by_dir[FIELD_TEST_DIR].items()}
        nwi_h = {nwi_field_twin(Path(n)): h for n, h in headers_by_dir["R_Patches_NWI"].items()}
        full = (PATCH_SIZE, PATCH_SIZE)
        mism = []
        skipped_off = 0
        for k, fh in fld_h.items():
            nh = nwi_h.get(k)
            if nh is None:
                continue
            if fh["hw"] != full or nh["hw"] != full:
                skipped_off += 1  # off-size already surfaced by [1]; not trainable
                continue
            if not _grid_equal(fh, nh):
                mism.append((k, fh["hw"], nh["hw"]))
        off_note = f" ({skipped_off} off-size twin(s) skipped -- see [1])" if skipped_off else ""
        rep.check(not mism, "field/NWI footprint identity",
                  detail_ok=f"all {len(fld_h) - skipped_off} trainable twins share grid "
                            f"pixel-for-pixel{off_note}",
                  detail_fail=f"{len(mism)} trainable twin(s) differ (key, field_hw, nwi_hw), "
                              f"e.g. {mism[:3]}{off_note}")

    # ---[5] Label values + prevalence ---
    print(f"\n[5] Label values in {{0,1,2,3,255}} + wetland prevalence (sample={sample or 'all'})")
    prevalence = {}
    label_cache = {}  # dir -> {name: array} for sampled patches (reused by [6])
    for d in needed_dirs:
        samp = _sampled(files_by_dir[d], sample)
        counts = np.zeros(256, dtype=np.int64)
        stray = set()
        cache = {}
        for f in tqdm(samp, desc=f"    labels {d}", leave=False, disable=not _SHOW_BARS):
            arr = _read_label(f)
            cache[f.name] = arr
            vals, cnts = np.unique(arr, return_counts=True)
            for v, c in zip(vals, cnts):
                counts[v] += c
                if v not in VALID_LABEL_VALUES:
                    stray.add(int(v))
        label_cache[d] = cache
        rep.check(not stray, f"label values '{d}'",
                  detail_ok=f"only {sorted(int(v) for v in np.nonzero(counts)[0])}",
                  detail_fail=f"stray values {sorted(stray)}")
        labeled = counts[[0, 1, 2, 3]].sum()
        if labeled:
            wet = round(float(counts[[0, 1, 2]].sum() / labeled), 4)
            prevalence[d] = wet
            print(f"      {d}: wetland prevalence={wet}")
    if FIELD_TEST_DIR in prevalence and "R_Patches_NWI" in prevalence:
        print(f"      -> flddeg target: degrade field {prevalence[FIELD_TEST_DIR]} "
              f"down to NWI {prevalence['R_Patches_NWI']} "
              f"({'OK, field>NWI' if prevalence[FIELD_TEST_DIR] > prevalence['R_Patches_NWI'] else 'WARN: field<=NWI, degrade infeasible'})")

    # ---[6] 255-mask identity per twin (reuse sampled label reads) ---
    print("\n[6] NWI 255-mask == field 255-mask per twin (Decision 4.2)")
    fld_cache = label_cache.get(FIELD_TEST_DIR, {})
    nwi_files = {nwi_field_twin(f): f for f in files_by_dir.get("R_Patches_NWI", [])}
    mask_mism = []
    checked = 0
    skipped_off = 0
    full = (PATCH_SIZE, PATCH_SIZE)
    for fname, farr in fld_cache.items():
        nf = nwi_files.get(field_key(Path(fname)))
        if nf is None:
            continue
        narr = _read_label(nf)
        # Same exclusion as [4]: the dataset's modal-size filter drops off-size
        # patches, so a twin where either side is off-size never reaches training
        # and its masks cannot be compared anyway (different shapes). [1] already
        # reports it. Without this, one oversized patch fails a gate about an
        # alignment that has no bearing on any cell that will actually run.
        if farr.shape != full or narr.shape != full:
            skipped_off += 1
            continue
        if not np.array_equal(farr == IGNORE_VALUE, narr == IGNORE_VALUE):
            mask_mism.append(fname)
        checked += 1
    off_note = f" ({skipped_off} off-size twin(s) skipped -- see [1])" if skipped_off else ""
    rep.check(not mask_mism, "fld/NWI 255-mask identity",
              detail_ok=f"identical no-data mask in all {checked} trainable twins{off_note}",
              detail_fail=f"{len(mask_mism)} mismatch(es), e.g. {mask_mism[:3]}{off_note}")

    # ---[7] Field-anchored split + leakage gate ---
    print(f"\n[7] Field-anchored split + leakage gate (guard={guard}, seeds={list(seeds)})")
    split_ok = True
    detail = ""
    try:
        for seed in seeds:
            tests = []
            for c in CONFIGS:
                _, _, te = P.resolve_pools(c, seed, leakage_guard=guard, data_root=data_root)
                tests.append({f.name for f in te})
            if any(t != tests[0] for t in tests):
                split_ok = False
                detail = f"seed {seed}: test set differs across configs"
                break
            # test must be field only
            if any(not (data_root / FIELD_TEST_DIR / n).exists() for n in list(tests[0])[:20]):
                split_ok = False
                detail = f"seed {seed}: test patches not all from {FIELD_TEST_DIR}"
                break
            if seed == seeds[0]:
                detail = f"seed {seeds[0]}: test={len(tests[0])} field patches, identical across all {len(CONFIGS)} configs"
    except AssertionError as e:
        split_ok = False
        detail = f"leakage guard tripped: {e}"
    rep.check(split_ok, "split + leakage gate",
              detail_ok=detail, detail_fail=detail)

    # ---[8] Channel counts + stats file presence ---
    print("\n[8] Per-config channels + per-mode stats files")
    for name, cfg in CONFIGS.items():
        n = compute_in_channels(config_bands(cfg), band_config)
        rep.check(n == cfg["channels"], f"channels '{name}'",
                  detail_ok=f"{n} (label={cfg['label']})",
                  detail_fail=f"got {n}, expected {cfg['channels']}")
    lacking = [b for b in ALL_BANDS if b not in master_predictors]
    rep.check(not lacking, "norm-master covers the v4 band set",
              detail_ok=f"all {len(ALL_BANDS)} v4 bands in {norm_master.name}",
              detail_fail=f"{norm_master.name} lacks {lacking} (rerun dl_01 on R_Patches)")
    missing_stats = []
    for name in CONFIGS:
        for mode in modes:
            if not (stats_dir / stats_basename(name, mode=mode)).exists():
                missing_stats.append(stats_basename(name, mode=mode))
    rep.check(not missing_stats, "per-config stats files present",
              detail_ok=f"all {len(CONFIGS) * len(modes)} config x mode stats found",
              detail_fail=f"{len(missing_stats)} missing, e.g. {missing_stats[:3]} "
                          f"(run dl_make_config_stats.py --all --mode <mode>)")

    # ---[9] Fusion branch partition (factorial_experiment/PLAN.md 6.5, req. 3) ---
    # The guard against the one silent failure mode in --arch mbfusion: a wrong
    # branch->channel map trains fine and reports plausible metrics while feeding
    # each encoder the wrong bands. Validated here, on CPU, before any GPU time.
    #
    # Checked against the STATS FILE's predictor_names, not config_bands(), because
    # the stats file is what WetlandPatchDataset actually indexes the raster by --
    # so this also catches a stats/registry drift that config_bands alone cannot.
    print("\n[9] Fusion branch partition (post-expansion channel space)")
    import json as _json
    for name, cfg in CONFIGS.items():
        stats_p = stats_dir / stats_basename(name, mode=modes[0])
        if not stats_p.exists():
            rep.check(False, f"branch partition '{name}'",
                      detail_fail=f"stats file absent: {stats_p.name}")
            continue
        with open(stats_p) as f:
            preds = _json.load(f)["predictor_names"]
        drift = preds != config_bands(cfg)
        try:
            idx = verify_branch_partition(preds, band_config)
        except (AssertionError, ValueError) as e:
            rep.check(False, f"branch partition '{name}'", detail_fail=str(e))
            continue
        total = sum(len(v) for v in idx.values())
        desc = " ".join(f"{b}:{len(v)}" for b, v in idx.items())
        rep.check(total == cfg["channels"], f"branch partition '{name}'",
                  detail_ok=f"{desc} = {total} ch",
                  detail_fail=f"branches cover {total} ch, config expects {cfg['channels']}")
        rep.check(not drift, f"stats/registry band order '{name}'",
                  detail_ok="stats predictor_names == config_bands()",
                  detail_fail="stats predictor_names differ from config_bands(); "
                              "branch_indices MUST be derived from the stats file "
                              "(re-run dl_make_config_stats.py if unintended)",
                  required=False)

    _v4_checks(rep, data_root, stats_dir, files_by_dir, modes, sample, prod_patches, band_config)

    # --- Summary ---
    print("\n=== Summary ===")
    print(f"  failures (required): {rep.failures}")
    print(f"  warnings (advisory): {rep.warnings}")
    if rep.failures:
        print("\nPREFLIGHT FAILED -- fix the [FAIL] items before GPU time.")
        return 1
    print("\nPREFLIGHT GREEN -- all required checks pass"
          + (" (see WARNs above)." if rep.warnings else "."))
    return 0


def _v4_checks(rep, data_root, stats_dir, files_by_dir, modes, sample, prod_patches, band_config):
    """[10]-[13]: the v4 data, split, stats and normalization gates."""
    import hashlib
    import json as _json
    from dl_02_dataset import WetlandPatchDataset, normalize_bands

    field = files_by_dir[FIELD_TEST_DIR]
    test_hucs = P.load_test_hucs()

    # ---[10] split pin + Prod patch identity + value ranges ---
    print(f"\n[10] v4 split + data (split={SPLIT_NAME})")
    sha = hashlib.sha256(Path(SPLIT_FILE).read_bytes()).hexdigest()
    rep.check(sha == SPLIT_SHA256, "split file sha256",
              detail_ok=f"{Path(SPLIT_FILE).name} matches the pinned copy of Prod's",
              detail_fail=f"{sha[:12]} != pinned {SPLIT_SHA256[:12]} -- the split file changed")
    names = {f.name for f in field}
    if prod_patches is not None and Path(prod_patches).is_dir():
        prod_names = {f.name for f in Path(prod_patches).glob("*.tif")}
        rep.check(names == prod_names, "field patches == R_Patches_Prod",
                  detail_ok=f"identical set of {len(names)} basenames",
                  detail_fail=f"{len(names - prod_names)} extra, {len(prod_names - names)} missing "
                              f"vs {prod_patches} (e.g. missing {sorted(prod_names - names)[:3]})")
    else:
        rep.warn("field patches == R_Patches_Prod", f"not checked: {prod_patches} not found")
    fld_hucs = {huc12_of(f) for f in field}
    rep.check(test_hucs <= fld_hucs, "every test HUC12 holds field patches",
              detail_ok=f"{len(test_hucs)} test HUC12s, "
                        f"{sum(huc12_of(f) in test_hucs for f in field)} test patches",
              detail_fail=f"test HUC12s with no field patch: {sorted(test_hucs - fld_hucs)}")

    idx_bands = ["ndvi", "ndwi", "ndvi_lo", "ndwi_lo"]
    samp = _sampled(field, sample)
    bad_hand, bad_idx = [], []
    nan_px = {b: 0 for b in ALL_BANDS}
    tot_px = 0
    for f in tqdm(samp, desc="    ranges", leave=False, disable=not _SHOW_BARS):
        with rasterio.open(f) as s:
            desc = list(s.descriptions)
            nd = s.nodata
            data = s.read([desc.index(b) + 1 for b in ALL_BANDS]).astype(np.float32)
        miss = np.isnan(data)
        if nd is not None and not np.isnan(nd):
            miss |= data == nd
        tot_px += data[0].size
        for i, b in enumerate(ALL_BANDS):
            nan_px[b] += int(miss[i].sum())
            v = data[i][~miss[i]]
            if not v.size:
                continue
            if b == "hand" and v.min() < 0:
                bad_hand.append(f.name)
            if b in idx_bands and (v.min() < -1 - 1e-6 or v.max() > 1 + 1e-6):
                bad_idx.append((f.name, b))
    rep.check(not bad_hand, "hand >= 0", detail_ok=f"{len(samp)} field patches",
              detail_fail=f"{len(bad_hand)} patch(es) with negative hand, e.g. {bad_hand[:3]}")
    rep.check(not bad_idx, "indices in [-1, 1]", detail_ok=", ".join(idx_bands),
              detail_fail=f"{len(bad_idx)} out of range, e.g. {bad_idx[:3]}")
    shares = {b: nan_px[b] / tot_px for b in ALL_BANDS if tot_px}
    high = {b: round(v, 4) for b, v in shares.items() if v > 0.02}
    print("      nodata share per band (field): " +
          ", ".join(f"{b}={v:.4f}" for b, v in shares.items() if v > 0))
    rep.check(not high, "per-band nodata share <= 2%",
              detail_ok="all bands", required=False,
              detail_fail=f"{high} -- these pixels become ignore_index in EVERY config")

    # ---[11] stats regime + cross-config normalization identity ---
    print("\n[11] v4 stats (p1p99, mask policy, shared normalization)")
    ref, problems = {}, []
    for name in CONFIGS:
        for mode in modes:
            sp = stats_dir / stats_basename(name, mode=mode)
            if not sp.exists():
                continue  # reported by [8]
            st = _json.loads(sp.read_text())
            if st.get("norm") != NORM or st.get("nodata_policy") != "mask":
                problems.append(f"{sp.name}: norm={st.get('norm')} nodata={st.get('nodata_policy')}")
            if st.get("mask_bands") != list(ALL_BANDS):
                problems.append(f"{sp.name}: mask_bands != ALL_BANDS")
            if (st.get("percentiles") or {}).get("split") != SPLIT_NAME:
                problems.append(f"{sp.name}: percentiles not from {SPLIT_NAME}")
            for b, e in st["normalization"].items():
                if b in ref and ref[b] != e:
                    problems.append(f"{sp.name}: normalization of {b} differs from other configs")
                ref.setdefault(b, e)
    rep.check(not problems, "stats regime + shared normalization",
              detail_ok=f"{NORM} + mask in every file; {len(ref)} bands scaled identically",
              detail_fail=f"{len(problems)} problem(s), e.g. {problems[:3]}")

    # ---[12] normalized terrain signal ---
    print("\n[12] Normalized terrain signal (TPI/meanc/dmv SD on field train patches)")
    full = stats_dir / stats_basename("fld_chmret_leafoff", mode=modes[0])
    if full.exists():
        st = _json.loads(full.read_text())
        train_files = [f for f in field if huc12_of(f) not in test_hucs]
        chk = ["TPI_local", "meanc_local", "dmv_local"]
        vals = {b: [] for b in chk}
        for f in _sampled(train_files, min(sample or 200, 200)):
            with rasterio.open(f) as s:
                desc = list(s.descriptions)
                data = s.read([desc.index(b) + 1 for b in chk]).astype(np.float32)
                nd = s.nodata
            norm = normalize_bands(data, st["normalization"], chk, nd)
            for i, b in enumerate(chk):
                vals[b].append(norm[i].ravel()[::16])
        sds = {b: float(np.std(np.concatenate(v))) for b, v in vals.items()}
        rep.check(all(v >= 0.01 for v in sds.values()), "terrain bands carry signal",
                  detail_ok=", ".join(f"{b} SD={v:.3f}" for b, v in sds.items()),
                  detail_fail=", ".join(f"{b} SD={v:.4f}" for b, v in sds.items()) +
                              " -- below 0.01: scaling still squeezes them")
    else:
        rep.fail("terrain bands carry signal", f"{full.name} absent")

    # ---[13] test-pixel parity across eval stats ---
    print("\n[13] Test-pixel parity across eval-stats files")
    test_files = [f for f in field if huc12_of(f) in test_hucs]
    test_files = _sampled(test_files, sample)
    counts = {}
    for ev in sorted({eval_config_name(c) for c in CONFIGS}):
        sp = stats_dir / stats_basename(ev, mode=modes[0])
        if not sp.exists():
            continue
        ds = WetlandPatchDataset(test_files, sp, augment=False, validate_bands=False)
        n = 0
        for i in range(len(ds)):
            _, y = ds[i]
            n += int((y != ds.ignore_index).sum())
        counts[ev] = n
    rep.check(len(set(counts.values())) <= 1 and counts, "labeled test pixels identical",
              detail_ok=f"{next(iter(counts.values())) if counts else 0} px under "
                        f"{len(counts)} eval-stats files ({len(test_files)} test patches)",
              detail_fail=f"counts differ: {counts}")


def main():
    project_root = Path(__file__).resolve().parents[2]
    data_default = project_root / "Data/Training_Data"
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--data-root", type=Path, default=data_default,
                    help="Dir holding the v2 patch directories")
    ap.add_argument("--stats-dir", type=Path, default=data_default / "stats",
                    help="Dir of per-config stats files")
    ap.add_argument("--norm-master", type=Path,
                    default=data_default / "multiclass_normalization_stats_wp0.5.json",
                    help="Normalization master (authoritative predictor_names / in_channels)")
    ap.add_argument("--seeds", type=int, nargs="+", default=[0, 1, 2, 3, 4],
                    help="Replicate seeds to check splits for (default: R=5)")
    ap.add_argument("--leakage-guard", choices=["huc12", "coord"], default=None,
                    help="Split regime to validate (default: dl_experiment_config.LEAKAGE_GUARD)")
    ap.add_argument("--modes", nargs="+", default=["multiclass", "binary"],
                    choices=["multiclass", "binary"])
    ap.add_argument("--prod-patches", type=Path,
                    default=project_root.parent / "NYS_Wetlands_Prod/Data/Training_Data/R_Patches_Prod",
                    help="Prod's patch dir; [10] requires the field basenames to match it")
    ap.add_argument("--sample", type=int, default=None,
                    help="Subsample N patches per dir for the pixel checks [4-6] (default: all)")
    args = ap.parse_args()

    rc = run_preflight(args.data_root, args.stats_dir, args.norm_master,
                       seeds=tuple(args.seeds), leakage_guard=args.leakage_guard,
                       modes=tuple(args.modes), sample=args.sample,
                       prod_patches=args.prod_patches)
    sys.exit(rc)


if __name__ == "__main__":
    main()
