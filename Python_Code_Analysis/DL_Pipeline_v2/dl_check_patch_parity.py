#!/usr/bin/env python
"""
dl_check_patch_parity.py -- factorial v4 field patches vs NYS_Wetlands_Prod's.

v4 field patches (R_Patches_Factorial upstream, synced to
Data/Training_Data/R_Patches here) are the R_Patches_Prod footprints rasterized
with huc_stack.R's `factorial` profile = the prod profile + the lidar return
fractions. So, by construction:

  1. the basename sets are identical;
  2. every band the two share (by NAME) is pixel-identical, NaN in the same
     places -- including MOD_CLASS, so labels match Prod exactly;
  3. the v4 patch additionally carries pct_below_1m pct_1m_to_5m pct_above_5m.

Any difference means the two upstream runs read different source rasters
(e.g. a HUC re-processed in between) and must be explained before training.

Run on the CPU node after Phase 2 (sync):
    python dl_check_patch_parity.py                       # every patch
    python dl_check_patch_parity.py --sample 200          # quick
Exit code 0 = parity, 1 = any mismatch.
"""

import argparse
import random
import sys
from pathlib import Path

import numpy as np
import rasterio

REPO = Path(__file__).resolve().parents[2]
LIDAR_FRACS = ("pct_below_1m", "pct_1m_to_5m", "pct_above_5m")


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--v4", type=Path, default=REPO / "Data/Training_Data/R_Patches")
    ap.add_argument("--prod", type=Path,
                    default=REPO.parent / "NYS_Wetlands_Prod/Data/Training_Data/R_Patches_Prod")
    ap.add_argument("--sample", type=int, default=0, help="check N random patches (0 = all)")
    ap.add_argument("--seed", type=int, default=0)
    ap.add_argument("--atol", type=float, default=0.0,
                    help="absolute tolerance for continuous bands (default exact)")
    a = ap.parse_args()

    v4 = {p.name: p for p in a.v4.glob("*.tif")}
    prod = {p.name: p for p in a.prod.glob("*.tif")}
    only_v4, only_prod = sorted(set(v4) - set(prod)), sorted(set(prod) - set(v4))
    print(f"v4   {a.v4}: {len(v4)} patches")
    print(f"prod {a.prod}: {len(prod)} patches")
    bad = 0
    if only_v4 or only_prod:
        bad += 1
        print(f"[FAIL] basenames differ: {len(only_v4)} only in v4, {len(only_prod)} only in prod")
        for n in (only_v4[:5] + only_prod[:5]):
            print("       ", n)
    else:
        print("[PASS] basename sets identical")

    names = sorted(set(v4) & set(prod))
    if a.sample and a.sample < len(names):
        names = sorted(random.Random(a.seed).sample(names, a.sample))
    band_bad, shape_bad, lidar_missing = {}, [], []
    for i, n in enumerate(names, 1):
        with rasterio.open(v4[n]) as s4, rasterio.open(prod[n]) as sp:
            d4, dp = list(s4.descriptions), list(sp.descriptions)
            if (s4.height, s4.width, s4.transform) != (sp.height, sp.width, sp.transform):
                shape_bad.append(n)
                continue
            if not all(b in d4 for b in LIDAR_FRACS):
                lidar_missing.append(n)
            for b in dp:
                if b not in d4:
                    band_bad.setdefault(f"{b} (absent in v4)", []).append(n)
                    continue
                x = s4.read(d4.index(b) + 1).astype(np.float64)
                y = sp.read(dp.index(b) + 1).astype(np.float64)
                nx, ny = np.isnan(x), np.isnan(y)
                ok = np.array_equal(nx, ny) and (
                    np.array_equal(x[~nx], y[~ny]) if a.atol == 0
                    else np.allclose(x[~nx], y[~ny], atol=a.atol, rtol=0))
                if not ok:
                    band_bad.setdefault(b, []).append(n)
        if i % 250 == 0:
            print(f"  ... {i}/{len(names)}")

    print(f"checked {len(names)} common patches")
    if shape_bad:
        bad += 1
        print(f"[FAIL] grid (shape/transform) differs in {len(shape_bad)}: {shape_bad[:5]}")
    if band_bad:
        bad += 1
        for b, ns in sorted(band_bad.items()):
            print(f"[FAIL] {b}: {len(ns)} patches differ, e.g. {ns[:3]}")
    else:
        print("[PASS] every shared band (incl. MOD_CLASS) identical")
    if lidar_missing:
        bad += 1
        print(f"[FAIL] {len(lidar_missing)} v4 patches lack the lidar fractions, e.g. {lidar_missing[:3]}")
    else:
        print(f"[PASS] every v4 patch carries {', '.join(LIDAR_FRACS)}")
    print("PARITY OK" if not bad else "PARITY FAILED")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
