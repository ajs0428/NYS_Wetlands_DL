# Current results and decisions — factorial v4

How to run things is in [README.md](README.md). This file records the latest results, the evidence for each decision, and what is still open. Every number should name its source file under `Models/*_v4/.../analysis/` (or the check that produced it).

**Status (2026-12-29):** the code port is done and tested on CPU, and all four v4 patch dirs are synced. The LiDAR problems found in review are fixed (§9); stats and preflight are next. **No v4 cell has trained yet**, so §1–§5 are placeholders.

---

## 1. Feature factorial (LiDAR × leaf-off, field labels)
*Pending.* Source: `Models/factorial_results_v4/<mode>/analysis/{factorial_summary,contrasts}.csv`. Report the LiDAR main effect, the leaf-off main effect and their interaction, paired by seed, as sign consistency (`n_better`/5) and mean Δ per metric (macro-F1, per-class IoU; binary WET IoU).

## 2. Label-source gradient
*Pending.* `nwi → nwiextra → nwiextra10 → nwifield → nwifield10 → flddeg → fld`, all on 33 ch and scored on the field test set. Source: same `contrasts.csv`.

## 3. Architecture arms (U-Net / UNet3+ / mbfusion)
*Pending.* Source: `Models/results_arch_fusion_v4/<mode>/analysis/{arch_compare_long,arch_contrasts,arch_cost}.csv`, including the row-normalized FSW→UPL confusion rate. Gate entropy per scale from TensorBoard.

## 4. SHAP band importance
*Pending.* Read the per-channel MEAN, not the SUM: Geomorph_local is 10 one-hot channels, so the SUM inflates it about 10×. Source: `*_shap_importance.json`.

## 5. HUC inference
*Pending.* `Data/HUC_DL_Predictions_v4/`. Probabilities from a focal-loss model are underconfident (Prod: T ≈ 0.35), so the `_probs.tif` outputs are uncalibrated and the class maps are what to use.

**Sanity anchor for §1:** binary `fld_chmret_leafoff`'s seed mean should land near Prod p027's (WET IoU 0.729 on `test_hucs_v4`, from `NYS_Wetlands_Prod/CURRENT_RESULTS.md` §3). Three things legitimately differ (plus the terrain bands of 7 training patches, §9): v4 adds the LiDAR fractions, selects on min val/loss, and trains 50 epochs. A large gap points to a port bug.

---

## 6. v4 changes vs v3

### 6.1 Data
| | v3 | v4 |
|---|---|---|
| Field patches | `R_Patches`, 1,126 patches, 47 HUC12s | the `R_Patches_Prod` footprints (2,035 patches, 118 HUC12s), rasterized with the `factorial` stack profile (Prod's 22 bands + 3 LiDAR fractions) |
| NWI patches | built from `R_Patches_Vector_Reviewed` | rebuilt from `R_Patches_Vector_Prod`: 1× twins, 1× extras, ~8× extras |
| Predictors | 20 bands → 29 ch, incl. DEM | 24 bands → **33 ch**: no DEM; + `hand`, `ndvi`, `ndwi`, `ndvi_lo`, `ndwi_lo` (Prod `prod21` + LiDAR fractions) |
| Feature configs (nolidar_leafon / nolidar_leafoff / chmret_leafon / chmret_leafoff) | 21 / 25 / 25 / 29 ch | 23 / 29 / 27 / 33 ch |
| Grid | 8 configs (+2 post-freeze) | 10 configs in the base grid (100 cells) + 20 arm cells |

### 6.2 Processing
| | v3 | v4 | Why |
|---|---|---|---|
| Scaling | global raster min/max (`--global-stats`) | **p1p99** over field non-test patches, clipped | bug, §7.1 |
| `hand` | — | `log1p_min_max` | heavy right tail (Prod) |
| Nodata | filled with 0 and trained on | any missing predictor → label 255; inputs filled with the band median; mask from **all 24 bands** in every config | bug, §7.3 |
| Augmentation | noise and jitter on every channel, incl. one-hot | flips/rotations + noise and jitter on spectral channels only | bug, §7.2 |
| Loss | weighted CE (focal γ 0) | weighted focal γ 2 (no Dice) | user decision, to match Prod's production objective |
| Epochs / checkpoint | 50 / min val/loss | unchanged | Prod p023–p026: selection rules were ties |
| Split | per-seed random field split, ratios 70/15/15 | frozen `test_hucs_v4` test set; val per seed = whole HUC12s sized by patches | shared test set with Prod; HUC12-level test |
| Class weights, flddeg flip probability | measured over whole directories | test HUC12s excluded | bug, §7.4 |

### 6.3 Code (all in `Python_Code_Analysis/DL_Pipeline_v2/`)
- `dl_experiment_config.py`: v4 bands, `ALL_BANDS`, branch partition (terrain 17 / lidar 4 / leafon 6 / leafoff 6), split constants (`SPLIT_FILE`, `SPLIT_SHA256`, `NORM`).
- `dl_patch_pools.py`: `field_huc_split` (frozen test + per-seed val by patches). It matches Prod's `resolve_split` exactly for seeds 0–4.
- `dl_02_dataset.py`: Prod's dataset (by-name bands, p1p99, `predictor_invalid_mask`, spectral augmentation), plus the factorial's full-band mask (`mask_bands`).
- `dl_04_train_lightning.py`: `best_epoch` = the selected epoch; journal carries norm, nodata policy, mask bands, augmentation, split file and hash, stats hashes.
- `dl_make_config_stats.py`: p1p99 percentiles, test-excluded class weights, overwrite guard for stats used by trained cells.
- `dl_preflight_check.py`: new checks [10]–[13] (split hash, Prod parity, value ranges, nodata share, stats consistency, terrain SD, test-pixel parity).
- `dl_huc_stack.py`, `dl_06_predict.py`: Prod's inference core (HAND source, ortho-derived `ndvi_lo`/`ndwi_lo`, nodata written as nodata under p1p99). LiDAR fractions count as a required source for `chmret` checkpoints.
- New `dl_check_patch_parity.py`.
- Upstream (`NYS_Wetlands_Data`): `factorial` profile redefined in `huc_stack.R`; `PATCH_OUT_DIR` with a guard against overwriting `R_Patches_Prod`; `SRC_VECTOR_DIR` for the NWI extracts; HAND in `check_stack_ready.sh`.

**Checks run on CPU (synthetic root: 114 real Prod field patches with synthetic LiDAR bands + synthetic NWI dirs):**
- config self-check;
- field split == Prod for seeds 0–4 (1456/312/267);
- focal loss == Prod `build_loss("focal")` (C = 2: 0.55552; C = 4: 1.09160);
- stats for both modes;
- preflight green except the expected patch-count mismatch with `R_Patches_Prod`;
- dataloaders at 23 and 33 ch;
- forward passes for all three archs at 33 ch;
- no leakage under either guard;
- HUC stack window vs an on-disk Prod patch identical in all 22 bands (flowacc within 1e-6);
- the R `factorial` profile builds the expected 25 bands.

Lightning isn't on the CPU node, so the 1-epoch smoke cells (README §D.2) are the first full-trainer test.

---

## 7. Bugs found in v3 (fixed in v4)

### 7.1 Global min/max squashed the terrain bands
With global raster min/max, TPI_local, meanc_local and dmv_local occupied ~0.001 of [0, 1]. That is below both the augmentation noise (σ 0.01–0.03) and fp16 resolution near their values, so the model effectively could not see them.
- **Evidence:** normalized SD on patches under the global JSON: TPI 0.00016, meanc 0.00089, dmv 0.00078.
- **Under p1p99** (114-patch subset): 0.153, 0.159, 0.138.
- Preflight [12] now requires SD ≥ 0.01 on the full set.
- **Consequence for v3:** v3 SHAP and the LiDAR/leaf-off contrasts were computed with three terrain bands that carried almost no signal. Read v3's terrain conclusions with that in mind.

### 7.2 Noise on one-hot channels
Augmentation added Gaussian noise to the 10 Geomorph_local one-hot channels and to the terrain bands. v4 restricts noise and jitter to spectral channels.

### 7.3 Nodata trained as 0
Nodata pixels (water, edges, missing LiDAR returns) were filled with 0 and kept as labeled training pixels. In v4 they are ignore_index. The mask is built from all 24 bands in every config, so reduced configs are scored on exactly the same test pixels. Preflight [13] checks that the labeled test-pixel counts are identical across configs.

### 7.4 Test labels in class weights and the flddeg flip rate
- `dl_make_config_stats` counted class pixels over every patch in a directory, test patches included.
- `flddeg`'s flip probability was measured over the whole directory.
- The stats builder and the trainer measured that flip probability differently: no size filter vs a modal-size filter.

In v4 both exclude the test HUC12s and share one function (`dl_degrade_labels.measure_flip_prob`).

### 7.5 `best_epoch` logged the last epoch
The journal's `best_epoch` was `current_epoch` at the end of training, not the epoch the checkpoint came from. Nothing in `dl_08*` or the qmd reports it, so no v3 table changes. v4 reads it from the CSV log (`val/loss` idxmin).

### Audit: not bugs
- SHAP SUM vs MEAN handling is band-name driven and holds at 33 ch.
- `nwi_field_twin()` strips one `NWI_` prefix, which is correct for Prod's many `NWI_`-sourced field patches.
- `dl_05b_evaluate_patches.py` and `dl_07_shap_analysis.ipynb` still use the legacy random split (`create_data_splits`). They are not part of the factorial and were left unchanged.

---

## 8. Retiring v3
The code stays at tag `factorial-v3`; the v3 analysis CSVs are tracked in git at that tag. **The user runs every step below.** Never touch `Data/HUC_DL_Predictions_v2/cogs/`: the Prod webmap serves it.

1. **Archive the small result files:**
   ```bash
   cd /ibstorage/anthony/NYS_Wetlands_DL && mkdir -p Models/archive
   find Models/factorial_results_v3 Models/results_arch_v3 Models/results_arch_fusion_v3 \
     \( -name metrics.json -o -name manifest.json -o -name confusion_matrix.csv -o -name training_log.json \
        -o -name train.log -o -name '*_shap_importance.json' -o -path '*/analysis/*' -o -name gate_summary.json \) -type f \
     | tar czf Models/archive/factorial_v3_results_small.tar.gz -T -
   tar tzf Models/archive/factorial_v3_results_small.tar.gz | wc -l
   tar czf Models/archive/factorial_v3_stats.tar.gz Data/Training_Data/stats Data/Training_Data/*normalization_stats*.json
   ```
   Also archived (`factorial_v3_results_extra.tar.gz`, 720 files): per-channel SHAP `.npz`, `metrics.csv`, `.meta.json`, `hparams.yaml`, `training_history_*.json`.

   **Done 2026-12-28.** All three archives were checked byte for byte against the originals (805 + 27 + 720 files). `Models/archive/` is not in git.
2. **Delete:**
   - **Done 2026-12-28:** the v3 `.ckpt` files (100, ~152 GB) and the v3 stats JSONs.
   - **Keep for now:** the 120 v3 `.safetensors` (~61 GB) and their `.meta.json`, in `Models/factorial_results_v3`, `Models/results_arch_v3` and `Models/results_arch_fusion_v3`. **Don't delete these folders:** the weights are in no archive, and v3 can't be re-predicted or re-evaluated without them.
   - Still to delete: `Data/HUC_DL_Predictions_v3{,_masked,_mbfusion,_mbfusion_masked,_unet3plus,_unet3plus_masked}` (~520 G, not archived).
   - **Keep for now:** `Data/_superseded_20261226_patches_v3/`. Its `R_Patches` is the only known copy of the v3 field patches, because the one in `NYS_Wetlands_Data` was overwritten on 2026-12-28.
   - The `R_Patches*` dirs in `Data/Training_Data/` now hold the **v4** patches; don't delete them as v3.
   - Older generations (optional, not archived): `R_Patches_Merged*`, `stats_v1`, `stats_v2`, `HUC_DL_Stacks_Extracted_Values.json` (v4 doesn't read it), and the v1/v2/patchcurve `Models/` trees.
3. **git: done 2026-12-28** (`1b5b78c`). The 830 tracked v3 result files are untracked but still on disk; the history keeps them.

---

## 9. Still open
- **Bad terrain raster for HUC 042900030804 (cluster 81): fixed 2026-12-29.** The raster was rebuilt and the patches re-cut and synced. All 80 match the rebuilt raster, and the stats were then regenerated (preflight green).
  - **Fault:** the HUC's terrain raster had been saved as uint32. `slope_local`, `TPI_local`, `meanc_local` and `dmv_local` lost their decimals, and about half the pixels of the last three were empty. `Geomorph_local` was unaffected. The raster was rebuilt as float32 (job 823496).
  - **Affected:** 80 patches, none in test: 7 field, 7 NWI, 10 NWIextra, 56 NWIextra10. The nodata mask uses all 24 bands, so 66–70% of their pixels would have been ignored in every config (about 0% after the fix). No v4 cell had trained on them.
  - **Other HUC12s:** none found. All 214 terrain rasters behind the v4 patches are float32, and one patch per HUC12 in each patch folder showed no other case.
  - **Difference from Prod:** `R_Patches_Prod` keeps the old values, because p027 was trained on them. `dl_check_patch_parity.py` therefore reports PARITY FAILED for exactly these 7 field patches (`info_jc_cluster_81_huc_042900030804_patch_{109,251,284,347,407,423,438}`), in those four bands only. This is expected; any other difference needs explaining.
  - Stats: the master and all 20 config files were regenerated after the sync (2026-12-29, 18:06–19:32). The preflight does not detect this kind of fault, so compare patches with their rasters after any terrain rebuild.
- **LiDAR content: fixed 2026-12-29.** The outdated HUC rasters and the wrong-band tile (cluster 83) were rebuilt and the affected patches re-cut. A pixel check of all 22,381 patches found every one equal to its current HUC raster. `dl_check_lidar_freshness.py` catches a recurrence; run it before every sync.
  - Final counts: field 2,035, NWI 2,035, NWIextra 2,031, NWIextra10 16,280. NWIextra10 gained 192 patches that the old rasters didn't reach. NWIextra lost 4 (HUC 042900060408, which has no field patches).
- **LiDAR gaps left in the patches (accepted 2026-12-29).** `Lidar_HUC_Processing.R` (in NYS_Wetlands_Data) fills missing LiDAR with "100% open ground" (1, 0, 0). The nodata mask only catches NaN, so filled pixels are trained on and scored; the preflight has no check for them. Shares are of non-test (train/val) pixels, from the 2026-12-29 pixel check:

  | Gap | Patches | Share of pixels | Masked? |
  |---|---|---|---|
  | NaN along HUC edges | 9 field | 0.14% of field | yes |
  | Fill where a tile has real returns (>5% of pixels) | 3 field, 4 NWIextra10 | at most 0.12% of field, 0.004% of NWIextra10 | no |
  | No LiDAR tile at all | 1 field (cluster 64, HUC 041402010202, patch 33), 8 NWIextra10 | 0.06% of field, 0.05% of NWIextra10 | no |
  | All fill where no tile has a value (includes the row above) | many, mostly partial | 2.0% of field, 1.2% of NWIextra, 1.3% of NWIextra10 | no |

  - In test: none of the first three rows, but 1.3% of field test pixels are fill, and 3 of the 267 field test patches are more than 25% filled (none above 50%).
  - Some of the fill may be harmless (e.g. open water with no returns); this was not separated out. About 1% of field pixels are coded open where CHM is above 5 m, from fill and from the LiDAR itself.
  - Kept because the share is small, every config is scored on the same pixels, and dropping field patches would break the match with Prod. Any bias should run against the LiDAR configs, but the effect on training has not been measured.
- The NWIextra10 pool roughly doubles to ~16k patches, which about doubles the training time of the `nwiextra10` and `nwifield10` cells. Plan GPU reservations around that.
