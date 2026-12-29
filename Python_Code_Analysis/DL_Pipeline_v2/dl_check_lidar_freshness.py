#!/usr/bin/env python
"""List LiDAR HUC rasters and patches that are out of date upstream. Read-only.

Chain in NYS_Wetlands_Data: Lidar/Metrics tiles -> Lidar/HUC_Lidar_Metrics rasters
-> Training_Data/R_Patches_* patches. Each step skips outputs that already exist,
so newer inputs never propagate by themselves, and gaps are filled with (1, 0, 0),
which no nodata check can see. This compares modification times down the chain.

A HUC raster is flagged if it is older than a usable tile that overlaps the HUC,
or lacks the three named bands. A patch is flagged if it lacks those bands (e.g. cut
with the `prod` profile), is older than its HUC raster, or that raster is flagged. Only HUC12s that hold patches are checked
unless --all.

  python dl_check_lidar_freshness.py --out-dir /ibstorage/anthony/tmp/v4_lidar

Writes rasters_to_rebuild.txt (paths), and prints the clusters to rebuild and to
re-cut. Exit code 0 = everything is fresh, 1 = something is flagged.
"""
import argparse
import collections as C
import re
import sys
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path

import geopandas as gpd
import rasterio
from shapely.geometry import box

BANDS = ("pct_below_1m", "pct_1m_to_5m", "pct_above_5m")
PATCH_DIRS = ("R_Patches_Factorial", "R_Patches_NWI", "R_Patches_NWIextra", "R_Patches_NWIextra10")
KEY = re.compile(r"cluster_(\d+)_huc_(\d{12})")
MIN_OVERLAP_M2 = 100  # ignore tiles that only touch the HUC edge


def info(path):
    with rasterio.open(path) as s:
        return path, tuple(s.bounds), s.descriptions, path.stat().st_mtime


def excluded_collections(r_file):
    """Quoted names in LIDAR_EXCLUDED_COLLECTIONS, so R stays the single source."""
    m = re.search(r"LIDAR_EXCLUDED_COLLECTIONS\s*<-\s*c\((.*?)\n\)", r_file.read_text(), re.S)
    if not m:
        sys.exit(f"cannot parse LIDAR_EXCLUDED_COLLECTIONS in {r_file}")
    body = re.sub(r"#.*", "", m.group(1))
    return set(re.findall(r'"([^"]+)"', body))


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--data-repo", type=Path, default=Path("/ibstorage/anthony/NYS_Wetlands_Data"))
    ap.add_argument("--out-dir", type=Path, help="write rasters_to_rebuild.txt here")
    ap.add_argument("--all", action="store_true", help="check every HUC raster, not only HUCs with patches")
    ap.add_argument("--workers", type=int, default=16)
    a = ap.parse_args()
    lidar = a.data_repo / "Data/Lidar"

    files = [p for d in PATCH_DIRS for p in (a.data_repo / "Data/Training_Data" / d).glob("*.tif")]
    with ProcessPoolExecutor(a.workers) as ex:  # (dir, cluster, huc, mtime, has lidar bands)
        patches = [(p.parent.name, *KEY.search(p.name).groups(), m, set(BANDS) <= set(desc))
                   for p, _, desc, m in ex.map(info, files, chunksize=200)]
    pool = {(c, h) for _, c, h, _, _ in patches}

    idx = gpd.read_file(lidar / "NYS_Lidar_All_Indexes.gpkg")
    idx["COLLECTION"] = idx["COLLECTION"].fillna(idx["COLLECTION_NAME"])
    idx = idx[~idx["COLLECTION"].isin(excluded_collections(a.data_repo / "R_Code_Analysis/lidar_collections.R"))]
    usable = {re.sub(r"\.[A-Za-z0-9]+$", "", f) for f in idx["FILENAME"].dropna()}

    hucs = gpd.read_file(a.data_repo / "Data/NY_HUCS/NY_Cluster_Zones_250_CROP_NAomit_6347.gpkg")
    hucs = hucs.dissolve("huc12")

    with ProcessPoolExecutor(a.workers) as ex:
        tiles = list(ex.map(info, sorted((lidar / "Metrics").glob("*_metrics.tif")), chunksize=200))
        rasters = {KEY.search(r[0].name).groups(): r
                   for r in ex.map(info, sorted((lidar / "HUC_Lidar_Metrics").glob("Lidar_cluster_*.tif")), chunksize=20)}
    bad_tiles = [t[0] for t in tiles if t[2] != BANDS]
    tiles = [t for t in tiles if t[0].name[: -len("_metrics.tif")] in usable]
    tg = gpd.GeoSeries([box(*t[1]) for t in tiles], crs=6347)
    sidx = tg.sindex

    flagged, missing = {}, []
    for key in sorted(rasters if a.all else pool):
        if key not in rasters:
            missing.append(key)
            continue
        path, _, desc, mtime = rasters[key]
        geom = hucs.geometry[key[1]]
        newer = [i for i in sidx.query(geom, predicate="intersects")
                 if tiles[i][3] > mtime and tg.iloc[i].intersection(geom).area > MIN_OVERLAP_M2]
        if desc != BANDS:
            flagged[key] = (path, "wrong bands")
        elif newer:
            flagged[key] = (path, f"{len(newer)} newer tile(s)")

    print(f"tiles with wrong bands: {len(bad_tiles)}")
    for t in bad_tiles:
        print("  ", t)
    print(f"HUC rasters missing: {len(missing)}", *missing)
    print(f"HUC rasters to rebuild: {len(flagged)} of {len(rasters if a.all else pool)} checked")
    for (c, h), (_, why) in sorted(flagged.items(), key=lambda kv: (int(kv[0][0]), kv[0][1])):
        print(f"   cluster {c:>3}  {h}  {why}")
    join = lambda s: ",".join(sorted(set(s), key=int))
    print("REBUILD_CLUSTERS=" + join(c for c, _ in [*flagged, *missing]))

    n, nobands, cl = C.Counter(), C.Counter(), C.defaultdict(set)
    for d, c, h, m, ok in patches:
        nobands[d] += not ok
        if not ok or (c, h) in flagged or ((c, h) in rasters and m < rasters[c, h][3]):
            n[d] += 1
            cl[d].add(c)
    for d in PATCH_DIRS:
        print(f"{d}: {n[d]} patches to re-cut ({nobands[d]} without lidar bands)\n   RECUT={join(cl[d])}")

    if a.out_dir:
        a.out_dir.mkdir(parents=True, exist_ok=True)
        out = a.out_dir / "rasters_to_rebuild.txt"
        out.write_text("".join(f"{p}\n" for p, _ in flagged.values()))
        print("wrote", out)
    sys.exit(1 if bad_tiles or flagged or missing or n else 0)


if __name__ == "__main__":
    main()
