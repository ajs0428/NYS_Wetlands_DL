# NYS Wetlands DL — factorial experiment

A controlled benchmark of U-Net wetland segmentation: LiDAR × leaf-off × label source (field / NWI 1×, 2×, 10× / hybrids / degraded field) × mode (multiclass / binary), plus three architecture arms (unet, unet3plus, mbfusion). **README.md is the runbook. Read it first.** Results, decisions and the v3-bug record are in **CURRENT_RESULTS.md**. Record new results there, and keep README to how-to. The design rationale is in `Python_Code_Analysis/DL_Pipeline_v2/factorial_experiment/PLAN.md`.

## Version state
- **v4 is the live factorial** (unfrozen 2026-12-16). It replaced v3. It writes `Models/{factorial_results_v4,results_arch_v4,results_arch_fusion_v4}/<mode>/…` and `Data/HUC_DL_Predictions_v4/`, and is tagged `factorial-v4` when done.
- v3 lives only at tag `factorial-v3`, and its result trees are being archived and deleted. Don't add code paths for v1–v3 data.

## Relationship to the other projects
- **`NYS_Wetlands_Prod`** is the single production model. v4 reuses its patch footprints, its `prod21` band set (+ LiDAR fractions), p1p99 scaling, nodata masking, spectral augmentation, focal loss and its frozen `test_hucs_v4` split. Code was ported **from** it. **Never modify that repo** from here; copy only. Its README's "how this differs from the factorial" table changes only if the user asks.
- **`NYS_Wetlands_Data`** builds the patches: the `factorial` stack profile in `huc_stack.R` (= prod + lidar), `R_Patches_Factorial`, and the NWI vector and raster dirs. It also builds the per-HUC source rasters used for inference.

## Agent boundary
Claude prepares code, scripts and docs. **The user runs** all GPU and long jobs, containers, SLURM jobs, rsyncs, and every deletion. GPU node rules: `docker1` only (never bare `docker`); mount only `/workdir/$USER` paths; long jobs in `tmux`. Container knobs go through `-e`.

## Invariants (don't break these)
- **`dl_experiment_config.py` is the single source of truth** for configs, bands (`ALL_BANDS`), channel counts, branch partition and the split constants. Never hardcode the config table elsewhere.
- **The test set is the frozen `factorial_experiment/splits/test_hucs_v4.json`** (sha256 pinned in `SPLIT_SHA256`). Never edit it. `dl_patch_pools.resolve_pools()` is the only place splits and the leakage guard happen, and the preflight imports it. Split by whole HUC12s only. Never key patches by the `cluster_…_patch_N` substring: it drops the source prefix and collides.
- **Stats:** p1p99 percentiles come from the **field non-test** patches and are identical in every config's stats file. Class weights come from each config's own pool, test HUC12s excluded. `dl_make_config_stats` refuses to overwrite stats a trained cell used.
- **The nodata mask uses all 24 bands** (`mask_bands = ALL_BANDS`) in every config, so all configs score the same test pixels.
- Bands are resolved **by name** from raster descriptions, never by position. Use rasterio; use `np.isnan()`; `ignore_index=255`; NWI "non-wetland" = UPL (3).
- Run the preflight (`dl_preflight_check.py`) green before any GPU time.
- `.gitignore` starts with a blanket `*`. Whitelist new paths explicitly and check with `git check-ignore -v --no-index <path>`.
- **Git safety (HARD RULE):** never `git checkout -- <file>`, `git restore`, or `git reset --hard` on a file with uncommitted changes. Much analysis and notebook work lives uncommitted, and a large `.ipynb` diff is real work. `cp` the file to scratch first and ask.
- **Don't touch `Data/HUC_DL_Predictions_v2/cogs/`.** The Prod webmap serves it through a dev-server mount.

## Key facts
- 24 bands → **33 channels** (Geomorph_local one-hot = 10). Feature configs are 23 / 29 / 27 / 33; label configs are 33. `hand` uses `log1p_min_max`. ndvi/ndwi/ndvi_lo/ndwi_lo are `shift_scale` from [−1, 1]. `ndvi_lo`/`ndwi_lo` are on no source raster: `dl_huc_stack.py` derives them from the ortho, mirroring `huc_stack.R`'s `ortho_lo_indices()`, so change both or neither.
- Loss: `HybridLoss(ce_weight=1, dice_weight=0, focal_gamma=2)` with class weights (`run_config.sh`). It equals Prod's `build_loss("focal")`. 50 epochs; checkpoint on min `val/loss`.
- Architecture is chosen by `--arch` and dispatched by `dl_model_factory.build_net()`. It is stored in the checkpoint and `.meta.json`, so eval and predict auto-detect it. mbfusion's branch map is derived from `stats["predictor_names"]`; it is never a CLI knob.
- `metrics.json` nests scores under `test_metrics`, and `confusion_matrix` is `{labels, matrix}`. `dl_08`/`dl_08b` handle both.
- SHAP: read the per-channel MEAN. The SUM inflates the one-hot Geomorph_local about 10×.
- Python on the CPU node: `/workdir/ajs544/miniconda3/envs/wetland-cnn/bin/python`. It has torch, rasterio and geopandas, but no Lightning, so training and prediction run in Docker. Self-tests: `python dl_experiment_config.py`, `python dl_patch_pools.py --seed 0`.
- The patch size must be divisible by 2^depth (32 at depth 5).
