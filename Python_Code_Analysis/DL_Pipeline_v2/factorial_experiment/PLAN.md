# Factorial v4 — design

Design rationale for the v4 factorial. How to run it is in the root [README.md](../../../README.md); results and the v3-bug record are in [CURRENT_RESULTS.md](../../../CURRENT_RESULTS.md). The v1–v3 plans are in `archive/` (`PLAN_v3.md` is the most recent).

## Goal
Re-run the v3 factorial, unchanged in scope, on the production model's data and processing. The questions stay the same:
1. Does LiDAR structure help?
2. Does leaf-off imagery help?
3. How much do NWI labels cost against field labels, and does more NWI (2×, 10×) or mixing with field labels recover it?
4. Does the architecture matter (U-Net / UNet3+ / multi-branch fusion)?

Each is asked in both multiclass and binary modes. **No new features or analyses** are added; v4 changes only data, scaling, split, loss, and fixes for the v3 bugs.

## Why rerun
- **Prod found real defects that also affect v3** (CURRENT_RESULTS §7). The worst is global min/max scaling, which squashed TPI/meanc/dmv to ~0.001 of [0, 1] and made them invisible.
- **Better data.** `R_Patches_Prod` is a larger, quality-revised field set: 2,035 patches in 118 HUC12s, against v3's 1,126 in 47.
- **A shared test set.** Prod's frozen `test_hucs_v4` makes factorial and production numbers directly comparable.
- **One live version.** v4 replaces v3 rather than adding a fifth generation of result trees.

## Fixed design choices

### Predictors: 24 bands → 33 channels
Prod's `prod21`, plus the three LiDAR return fractions, so the factorial keeps its two-tier LiDAR axis. DEM is dropped, as in Prod: absolute elevation is a location proxy, not a wetland signal.
- `BASE_BANDS` = slope_local, TPI_local, Geomorph_local (one-hot 10), meanc_local, dmv_local, flowacc, twi, hand, r, g, b, nir, ndvi, ndwi → 23 ch
- `chmret` adds CHM, pct_below_1m, pct_1m_to_5m, pct_above_5m (+4)
- `leafoff` adds r_lo, g_lo, b_lo, nir_lo, ndvi_lo, ndwi_lo (+6)
- Feature configs: 23 / 29 / 27 / 33. All label configs use 33.
- mbfusion branches: terrain 17 (incl. hand) / lidar 4 / leafon 6 / leafoff 6. Widths 48/32/32/32 are unchanged from v3.

### Labels and pools
These are unchanged from v3, rebuilt on the Prod footprints:
- `fld`: `R_Patches`
- `nwi`: twins in `R_Patches_NWI`
- `nwiextra`: + `R_Patches_NWIextra`
- `nwiextra10`: + `R_Patches_NWIextra10`
- `nwifield`, `nwifield10`: field ∪ extras
- `flddeg`: field degraded to the NWI wetland prevalence

`nwiextra10` and `nwifield10` move into the base grid: 10 configs, 100 cells.

### Split
- **Test** is `test_hucs_v4`, the same 14 HUC12s and 267 field patches for every cell, region-stratified by Prod.
- **Val** is drawn per seed as whole HUC12s sized to ~15% of the remaining patches, with Prod's algorithm, so the field split is identical to Prod's for seeds 0–4.
- Seeds vary train/val and the initialization; v3 varied the test set too. **Contrasts stay paired by seed.**
- Under `huc12` (headline), every NWI patch in a test HUC12 is excluded from training.
- Under `coord` (sensitivity), only footprint twins are excluded.

### Scaling and nodata
- **p1p99:** min_max bands are scaled to their 1st/99th percentile over the **field non-test patches**, computed once and written identically into every config's stats. Scaling is therefore never a between-config variable.
- **Nodata:** a pixel missing any of the 24 bands is ignored in the loss and the metrics. The mask is built from the full band set in every config, so a reduced config can't score on pixels the full config ignores. This rule exists only in the factorial; Prod has a single band set.

### Objective
- Weighted focal loss (γ 2, no Dice), class weights at power 0.5, from each config's own training pool with test HUC12s excluded.
- 50 epochs, AdamW + ReduceLROnPlateau, checkpoint and early stop on min `val/loss`.
- Focal matches Prod's production objective. Prod's selection-rule experiments (p023–p026) were ties, so v3's rule is kept.

### Augmentation
Flips and rotations, plus noise and brightness jitter on spectral channels only (Prod's `spectral`).

## Comparability notes
- **v4 numbers are not comparable to v3's.** Data, test set, predictors, scaling and loss all differ. Compare directions and sign consistency, not values.
- **The binary `fld_chmret_leafoff` seed mean should land near Prod p027's** (WET IoU 0.729). Three things legitimately differ: v4 adds the LiDAR fractions, selects on min val/loss, and trains 50 epochs instead of 100.
- **Focal-loss probabilities are underconfident.** Class maps and all factorial metrics (argmax-based) are unaffected, and no calibration step is added.

## Risks
- **LiDAR content.** Every pool HUC12 now has a LiDAR raster, but some rasters and patches are outdated or incomplete (review of 2026-12-28, CURRENT_RESULTS §9). 5 of the affected patches are in test. They must be rebuilt and re-cut before stats or training. A patch with no LiDAR tile at all needs a decision: drop it (the patch set then differs from Prod's), or accept the fill values.
- **Training cost.** About 2× the field patches and about 2× the 10× NWI pool. The `nwiextra10` and `nwifield10` cells dominate the run time.
