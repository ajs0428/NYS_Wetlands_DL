# NYS Wetlands DL — Factorial Experiment (v4)

A controlled benchmark of U-Net wetland segmentation for New York State. It isolates the effects of **LiDAR structure**, **leaf-off imagery**, **training-label source** (field vs NWI, incl. 2× and 10× NWI pools) and **classification mode**, and compares three **architectures** (U-Net, UNet3+, multi-branch fusion). It is the in-depth research counterpart of the single production model in `../NYS_Wetlands_Prod`, on the same patches, predictors, scaling and frozen test split.

**This file is the runbook (how to run things).** Results and the evidence behind decisions are in **[CURRENT_RESULTS.md](CURRENT_RESULTS.md)**. The design rationale is in [`factorial_experiment/PLAN.md`](Python_Code_Analysis/DL_Pipeline_v2/factorial_experiment/PLAN.md). The v1–v3 plans and runbooks are archived in `factorial_experiment/archive/`, and the v3 code is at tag `factorial-v3`.

> **v4 replaces v3** (2026-12-16). v3 results are archived and removed, and v4 writes to the `*_v4` roots. See CURRENT_RESULTS.md §"v4 changes vs v3" for what changed and which v3 bugs it fixes.

---

## 1. Concepts

| Term | Meaning |
|---|---|
| **config** | `<label>_<lidar>_<spectral>`, one input/label combination. 10 configs. The single source of truth is `dl_experiment_config.py` (`--list`, `--emit <config> --mode <mode>`, no args = self-check). |
| **mode** | `multiclass` (EMW / FSW / SSW / UPL) or `binary` (WET / UPL). Every config runs in both. |
| **seed** | 0–4. Varies the train/val HUC12 draw and the initialization. Same seed ⇒ same train/val/test field split for every config. |
| **split** | Frozen `test_hucs_v4` (14 HUC12s, 267 field patches), copied from Prod. Test is the same for **every** config, mode and seed. Val per seed is whole HUC12s sized to ~15% of the remaining patches. |
| **cell** | One (config, mode, seed) training run. `Models/factorial_results_v4/<mode>/<config>/seed<k>/`. |
| **stats** | One JSON per (config, mode) in `Data/Training_Data/stats/`. It holds normalization (p1p99, identical across configs) and class weights (from the config's own training pool, test HUC12s excluded). |
| **arm** | Architecture. `unet` is the base grid; `unet3plus` and `mbfusion` run on `fld_chmret_leafoff` only. |

### Predictors (v4): 24 bands → 33 channels
Prod's `prod21` set plus the three LiDAR return fractions. No DEM. The authoritative list is `dl_experiment_config.ALL_BANDS`.

| Group | Bands |
|---|---|
| Terrain (base) | slope_local, TPI_local, Geomorph_local (one-hot, 10 ch), meanc_local, dmv_local, flowacc, twi, hand |
| Leaf-on NAIP (base) | r, g, b, nir, ndvi, ndwi |
| LiDAR (`chmret`) | CHM, pct_below_1m, pct_1m_to_5m, pct_above_5m |
| Leaf-off ortho (`leafoff`) | r_lo, g_lo, b_lo, nir_lo, ndvi_lo, ndwi_lo |

### Configs

| Config | ch | Label source (patch dirs) |
|---|---|---|
| `fld_nolidar_leafon` | 23 | field (`R_Patches`) |
| `fld_nolidar_leafoff` | 29 | field |
| `fld_chmret_leafon` | 27 | field |
| `fld_chmret_leafoff` | **33** | field (full feature set; the channel anchor) |
| `nwi_chmret_leafoff` | 33 | NWI twins of the field patches (`R_Patches_NWI`) |
| `nwiextra_chmret_leafoff` | 33 | NWI twins ∪ ~1× extra same-HUC12 NWI (`+ R_Patches_NWIextra`) |
| `nwiextra10_chmret_leafoff` | 33 | the above ∪ ~8× more NWI (`+ R_Patches_NWIextra10`), incl. HUC12s with no field patch |
| `nwifield_chmret_leafoff` | 33 | field ∪ NWIextra |
| `nwifield10_chmret_leafoff` | 33 | field ∪ NWIextra ∪ NWIextra10 |
| `flddeg_chmret_leafoff` | 33 | field, degraded on the fly to NWI-like wetland prevalence |

Every config is **evaluated on the field test set**. NWI "non-wetland" = UPL (class 3), and 255 = unlabeled.

### Processing (identical in every cell)
- **Scaling `p1p99`:** min_max bands are scaled to their 1st/99th percentile over the **field non-test patches** and clipped to [0, 1]. `hand` is scaled in log1p space. ndvi/ndwi/ndvi_lo/ndwi_lo use shift_scale from [−1, 1]. Geomorph_local is one-hot.
- **Nodata → ignore:** a pixel missing any of the **24** bands gets label 255 and its inputs are filled with the band median. The mask is built from all 24 bands even in reduced configs, so every config scores the same test pixels.
- **Loss:** weighted focal (γ 2, no Dice), class weights `^0.5`. 50 epochs, AdamW + ReduceLROnPlateau, checkpoint and early stop on min `val/loss`.
- **Augmentation:** flips/rotations, plus noise and brightness jitter on the spectral channels only.
- **Leakage guard:** `LEAKAGE_GUARD=huc12` (default) keeps every NWI patch in a test HUC12 out of train/val. `coord` (sensitivity) keeps only footprint twins out, so NWIextra-family patches inside test HUC12s may train. `dl_patch_pools.resolve_pools()` is the one place this lives.

---

## 2. Layout

```
Python_Code_Analysis/DL_Pipeline_v2/
  dl_experiment_config.py        configs, bands, branch partition, split constants (source of truth)
  dl_patch_pools.py              frozen test split + per-seed val + per-config pools + leakage guard
  dl_01_compute_statistics.py    master stats (band discovery, raw min/max)
  dl_make_config_stats.py        per-config x mode stats: p1p99 + class weights
  dl_preflight_check.py          HARD GATE before GPU time
  dl_check_patch_parity.py       v4 field patches == R_Patches_Prod (+ lidar fractions)
  dl_02_dataset.py               dataset: by-name bands, p1p99, nodata mask, spectral augment
  dl_03_*.py, dl_model_factory   unet / unet3plus / mbfusion
  dl_04_train_lightning.py       trainer (evaluates on the test set at the end)
  dl_06_predict.py, dl_06b_predict_huc.py, dl_huc_stack.py   HUC inference
  dl_08_aggregate_factorial.py   base-grid aggregation;  dl_08b_* --arch-compare  arms
  dl_09_shap_factorial.py        SHAP;  dl_11_export_gates.py  mbfusion gate rasters
  dl_band_config.json            per-band normalization method, classes
  factorial_experiment/PLAN.md   design (v4);  splits/  frozen test_hucs_v4.json (+ regions, sha256)
Shell_Scripts/                   run_config.sh (one cell), run_factorial.sh, run_<config>.sh,
                                 run_arch_*.sh, run_shap_factorial.sh, run_predict_*.sh,
                                 rsync_push_v4.sh, rsync_results.sh, rsync_huc_sources.sh
R_Code_Analysis/dl_10_Factorial_viz_R.qmd    figures
Data/Training_Data/{R_Patches,R_Patches_NWI,R_Patches_NWIextra,R_Patches_NWIextra10,stats}/
Models/{factorial_results_v4,results_arch_v4,results_arch_fusion_v4}/<mode>/...
Data/HUC_DL_Predictions_v4/
```

`.gitignore` starts with a blanket `*`, so new files are invisible until whitelisted. Check with `git check-ignore -v --no-index <path>`.

---

## 3. Environment

- **CPU node** (prep, stats, preflight, aggregation): `conda activate wetland-cnn` (`/workdir/ajs544/miniconda3/envs/wetland-cnn/bin/python`). It has no Lightning, so training and prediction run only in Docker.
- **GPU node** (`cbsugpu07`): the `nys-wetlands-dl` Docker image, run with `docker1`. See §6.
- **uv** (`uv sync`; add `--extra-index-url https://download.pytorch.org/whl/cu121` for CUDA) or the conda env file `Python_Code_Analysis/wetland-cnn-env.yml`.

---

## 4. Workflow

`PIPE=Python_Code_Analysis/DL_Pipeline_v2`, run from the repo root unless noted.

### A. Upstream data (`../NYS_Wetlands_Data`, SLURM)
The v4 field patches are the `R_Patches_Prod` footprints (`R_Patches_Vector_Prod/`) rasterized with the `factorial` stack profile in `huc_stack.R` (= the prod profile + LiDAR). Run from `/ibstorage/anthony/NYS_Wetlands_Data`.

1. **Close the LiDAR gap.** 38 Prod HUC12s (22 clusters, incl. 6 test HUC12s) have no LiDAR metrics, because Prod skips LiDAR. The list is in `factorial_experiment/lidar_gap_v4_pairs.txt`.
   ```bash
   C=49,76,79,80,81,83,93,100,103,125,126,132,142,146,161,186,199,200,201,216,232,235
   bash Shell_Scripts/step_combined_master.sh $C lidar_ftp     # download tiles (resumable)
   bash Shell_Scripts/step_combined_master.sh $C lidar         # per-HUC return-fraction rasters
   bash Shell_Scripts/check_stack_ready.sh $C --profile factorial -o /ibstorage/anthony/tmp/v4_ready.txt
   ```
   If the tile download finds no coverage, refresh the indexes first (`download_lidar_indexes.R`, then `build_lidar_index.R`). **If any HUC12 has no point cloud at all, stop.** Dropping it changes the patch set and breaks comparability with Prod.
2. **Field patches.** Rasterize to their own folder. `patch_out_dir()` refuses to write into `R_Patches_Prod/`.
   ```bash
   bash Shell_Scripts/cut_factorial_field.sh            # all clusters; or a list, e.g. 26,30,67
   ```
   Use this wrapper, not a bare `sbatch`: without `HUC_STACK_PROFILE` and `PATCH_OUT_DIR` the job rewrites `R_Patches_Prod/` with no LiDAR. The job log must say `HUC_STACK_PROFILE=factorial`.
3. **NWI vectors from the Prod footprints.** First move the v3 vector gpkgs aside (e.g. to `R_Patches_Vector_NWI_superseded_20261216/`, likewise for `NWIextra` and `NWIextra10`).
   ```bash
   export SRC_VECTOR_DIR=Data/Training_Data/R_Patches_Vector_Prod/
   sbatch Shell_Scripts/nwi_in_patch_extract.sh 1                 # 1x twins  -> R_Patches_Vector_NWI/
   sbatch Shell_Scripts/nwiextra_in_patch_extract.sh 1 x1         # 1x extras -> R_Patches_Vector_NWIextra/
   # after x1 finishes (x10 avoids the x1 boxes):
   COUNT_DIR=Data/Training_Data/R_Patches_Factorial/ \
     sbatch Shell_Scripts/nwiextra_in_patch_extract.sh 1 x10      # ~8x more -> R_Patches_Vector_NWIextra10/
   ```
   One Prod vector file has no `PatchGroup` column and gets no twins. The preflight reports field patches without an NWI twin.
4. **Rasterize the NWI vectors.** The factorial profile is the default for these dirs.
   ```bash
   for d in NWI NWIextra NWIextra10; do
     HUC_STACK_PROFILE=factorial sbatch Shell_Scripts/raster_chipspatches_dl.sh Data/Training_Data/R_Patches_Vector_$d/ 1 vectors
   done
   ```
No global min/max JSON is needed, because p1p99 comes from the patches.

### B. Bring the data in (CPU node)
Full paths, so it does the same thing from any folder. Run it only when no patch job is running (`squeue -u $USER`).
```bash
PY=/workdir/ajs544/miniconda3/envs/wetland-cnn/bin/python
DL=/ibstorage/anthony/NYS_Wetlands_DL
P=$DL/Python_Code_Analysis/DL_Pipeline_v2
S=/ibstorage/anthony/NYS_Wetlands_Data/Data/Training_Data
T=$DL/Data/Training_Data
$PY $P/dl_check_lidar_freshness.py       # must show 0 to rebuild and 0 to re-cut; if not, stop
rsync -a --delete $S/R_Patches_Factorial/ $T/R_Patches/
for d in NWI NWIextra NWIextra10; do
  rsync -a --delete $S/R_Patches_$d/ $T/R_Patches_$d/
done
$PY $P/dl_check_patch_parity.py          # basenames + 22 shared bands == R_Patches_Prod; lidar present
```
`--delete` assumes the v3 patch dirs have been archived or removed (see CURRENT_RESULTS.md §"Retiring v3").

### C. Stats and preflight (CPU node)
```bash
python $PIPE/dl_experiment_config.py                                   # 23/29/27/33 + branch partition
python $PIPE/dl_01_compute_statistics.py --patches-dir Data/Training_Data/R_Patches --weight-power 0.5
python $PIPE/dl_make_config_stats.py --all --mode multiclass           # 10 files
python $PIPE/dl_make_config_stats.py --all --mode binary               # 10 files
python $PIPE/dl_patch_pools.py --seed 0                                # pool counts per config (test = 267)
python $PIPE/dl_preflight_check.py                                     # must be GREEN
```
- `dl_make_config_stats` refuses to overwrite a stats file that a trained v4 cell used (`--force` overrides; don't).
- The preflight checks, among other things: the split sha256, field basenames == `R_Patches_Prod`, test HUC12s present, `hand ≥ 0`, indices in [−1, 1], per-band nodata share, p1p99 in every stats file with identical normalization, normalized TPI/meanc/dmv SD ≥ 0.01, and the same labeled test-pixel count across configs.

**Commit** the code before GPU time, so every manifest records a clean SHA.

### D. GPU runs (GPU node, in `tmux`)
1. Push from the CPU node (see §6.1): `GPU_NODE=cbsugpu07.biohpc.cornell.edu bash Shell_Scripts/rsync_push_v4.sh [-n] [--with-image]`
2. **Smoke test:** one cell per arch at 1 epoch into a scratch root:
   ```bash
   R="docker1 run --rm --gpus all --shm-size=32g --user $(id -u):$(id -g) -v /workdir/$USER/nys_wetlands:/app -e TMPDIR=/app/tmp"
   $R -e EPOCHS=1 -e SEEDS=0 -e MODE=binary -e RESULTS_DIR=/app/Models/smoke_v4 nys-wetlands-dl bash Shell_Scripts/run_config.sh fld_chmret_leafoff 0
   $R -e EPOCHS=1 -e SEEDS=0 -e MODE=binary -e RESULTS_DIR=/app/Models/smoke_v4_u3p nys-wetlands-dl bash Shell_Scripts/run_arch_compare.sh fld_chmret_leafoff
   $R -e EPOCHS=1 -e SEEDS=0 -e MODE=binary -e RESULTS_DIR=/app/Models/smoke_v4_mbf nys-wetlands-dl bash Shell_Scripts/run_arch_fusion.sh fld_chmret_leafoff
   ```
3. **Base grid:** 10 configs × 2 modes × 5 seeds = 100 cells. Resumable: completed cells are skipped.
   ```bash
   $R nys-wetlands-dl bash Shell_Scripts/run_factorial.sh
   ```
4. **Architecture arms:** 2 arms × 2 modes × 5 seeds = 20 cells. The arm drivers take one `MODE` per call. Watch `train/gate_entropy/level*` for mbfusion (max 1.386; it falls at deep levels as gates pick a branch per pixel, so check branch shares with `run_export_gates.sh` before calling it collapse).
   ```bash
   for m in multiclass binary; do
     $R -e MODE=$m nys-wetlands-dl bash Shell_Scripts/run_arch_compare.sh fld_chmret_leafoff
     $R -e MODE=$m nys-wetlands-dl bash Shell_Scripts/run_arch_fusion.sh  fld_chmret_leafoff
   done
   ```
5. **Before teardown:** SHAP for both modes, mbfusion gate rasters, HUC predictions (§F).

Knobs go through `-e` (container paths, `/app/...`): `MODES`, `MODE`, `CONFIGS`, `SEEDS`, `EPOCHS`, `BATCH_SIZE` (16 everywhere), `WORKERS` (16; same for every cell), `LEAKAGE_GUARD`, `RESULTS_DIR`, `STATS_DIR`, `DRY_RUN=1`. A host-side `VAR=x docker1 run …` does **not** reach the container.

### E. Pull back and aggregate (CPU node)
```bash
SERVER="$USER@cbsugpu07.biohpc.cornell.edu:" \
REMOTE_RESULTS="/workdir/$USER/nys_wetlands/Models/factorial_results_v4" \
LOCAL_DEST="/ibstorage/anthony/NYS_Wetlands_DL/Models/factorial_results_v4" \
  Shell_Scripts/rsync_results.sh --metrics-only       # repeat for results_arch_v4, results_arch_fusion_v4
RESULTS_DIR=Models/factorial_results_v4/multiclass Shell_Scripts/run_aggregate.sh
RESULTS_DIR=Models/factorial_results_v4/binary     Shell_Scripts/run_aggregate.sh
for m in multiclass binary; do
  python $PIPE/dl_08b_aggregate_patchcurve.py --arch-compare --config fld_chmret_leafoff --mode $m \
    --arch-dir unet=Models/factorial_results_v4 --arch-dir unet3plus=Models/results_arch_v4 \
    --arch-dir mbfusion=Models/results_arch_fusion_v4
done
```
Keep the `*.log` files: `train.log` is the only source of the GFLOPs column. Contrasts are paired by seed. At n=5 the credible summary is sign consistency (`n_better`/`n_seeds`), and no p-values are computed.

### F. SHAP, gates, inference, figures
```bash
# GPU node, in the container:
bash Shell_Scripts/run_shap_factorial.sh --results-dir Models/factorial_results_v4/multiclass
bash Shell_Scripts/run_shap_factorial.sh --results-dir Models/factorial_results_v4/binary --mode binary   # --force on re-run
bash Shell_Scripts/run_export_gates.sh
# HUC maps: pull sources (incl. HUC_HAND, HUC_Ortho, LiDAR) to /workdir/$USER/NYS_Wetlands_Data, then
SERVER="$USER@cbsulogin.biohpc.cornell.edu:" REMOTE_ROOT=/ibstorage/anthony/NYS_Wetlands_Data \
  LOCAL_ROOT=/workdir/$USER/NYS_Wetlands_Data bash Shell_Scripts/rsync_huc_sources.sh --pairs Shell_Scripts/huc.txt
bash Shell_Scripts/run_predict_factorial.sh fld_chmret_leafoff <cluster> <huc>   # -> Data/HUC_DL_Predictions_v4/
```
SHAP writes band importance both summed over a band's channels and as a per-channel mean. The one-hot Geomorph_local is 10 channels, so the sum inflates it about 10×; read the mean. Focal-loss probabilities are underconfident (Prod needed T ≈ 0.35), so treat `_probs.tif` as uncalibrated. Class maps are unaffected.

Figures: render `R_Code_Analysis/dl_10_Factorial_viz_R.qmd` (R 4.4.3). It reads only the small CSV/JSON outputs.

---

## 5. Split reference
- `factorial_experiment/splits/test_hucs_v4.json` was copied from `NYS_Wetlands_Prod/splits/` at Prod commit `0ae1c72`. Its sha256 is pinned in `dl_experiment_config.SPLIT_SHA256` and `splits/SOURCE.sha256`, and the preflight checks it. **Never edit it.** A new split means a new factorial version.
- Field: test = the 14 HUC12s. Val = whole HUC12s drawn per seed to ~0.15/0.85 of the remaining patches (Prod's `_val_by_patches`). The rest is train. For seeds 0–4 this matches Prod's `resolve_split` exactly (1456 / 312 / 267 patches).
- NWI pools inherit the field HUC12 partition. HUC12s with NWI but no field patch (the NWIextra10 spill) go to train/val only, as whole HUC12s (seed + 202).

## 6. Running on the GPU node
The GPU node has **no shared mount** to `/ibstorage`, and `/workdir` is local to each node. Rules: always use `docker1` (never bare `docker`), mount only paths under `/workdir/$USER`, and run long jobs in `tmux`. The node copy is `/workdir/$USER/nys_wetlands`, mounted at `/app`.

### 6.1 Push
`rsync_push_v4.sh` stages only what a run reads: code, `Shell_Scripts`, `stats/`, the four patch dirs, the splits, the HUC12 boundaries and a `.git_commit` stamp. A blanket `rsync -av` of the repo moves hundreds of GB of old models. In v4 `R_Patches_NWIextra10` alone is ~16k patches, so check the node's free space. Always restage, even if `/workdir/$USER/nys_wetlands` survived the last reservation.

### 6.2 Docker image
```bash
# on a Docker host (amd64):
docker build --platform linux/amd64 -t nys-wetlands-dl . && docker save nys-wetlands-dl | gzip > nys-wetlands-dl.tar.gz
# push with rsync_push_v4.sh --with-image, then on the GPU node:
docker1 load -i /workdir/$USER/nys-wetlands-dl.tar.gz
```
`--shm-size=32g` is required, because the 64 MB default crashes DataLoader workers with a bus error. `--user $(id -u):$(id -g)` makes the outputs yours. Mounting the repo at `/app` keeps the scripts in step with the host copy.

### 6.3 Monitoring
`Shell_Scripts/run_tensorboard.sh`. BioHPC allows web ports 8009–8039. If TensorBoard reports duplicate plugins in a RHEL venv, remove `tb_env/lib64`.

---

## 7. Decisions (evidence in CURRENT_RESULTS.md)
- v4 replaces v3 rather than adding a version. v3 stays at tag `factorial-v3`.
- Predictors are `prod21` + LiDAR return fractions (no DEM), to match Prod plus the factorial's LiDAR axis.
- The objective is weighted focal, 50 epochs, min `val/loss`. Only Prod's *fixes* were ported (p1p99, spectral-only augmentation, nodata → ignore, `hand` log1p, `best_epoch` logging). Prod's loss and checkpoint experiments (p023–p026) were ties, not fixes.
- Frozen `test_hucs_v4` for every cell, so the factorial and Prod share one test set.
- No new analyses unless an audit finds a bug in the v3 analysis.
