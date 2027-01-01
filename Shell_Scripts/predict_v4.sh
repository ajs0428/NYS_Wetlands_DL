#!/usr/bin/env bash
# predict_v4.sh -- HUC12 maps for ONE trained v4 cell, over a HUC list.
# Run on the GPU node, in tmux, from anywhere. Finished HUCs are skipped.
#
#   bash predict_v4.sh <arch> <config> <mode> <seed>
#     arch: unet | unet3plus | mbfusion     mode: multiclass | binary
#   DRY_RUN=1   resolve the first HUC only, predict nothing
#   HUC_LIST=f  other list of <cluster>:<huc> lines (default: huc.txt)
#
# Each cell gets its own folder, because DLpred filenames carry no config or
# seed: Data/HUC_DL_Predictions_v4/<cell>_seed<k>/
set -uo pipefail
[[ $# -eq 4 ]] || { sed -n '2,13p' "$0"; exit 2; }
ARCH=$1 CONFIG=$2 MODE=$3 SEED=$4
REPO=/workdir/$USER/nys_wetlands
DATA=/workdir/$USER/NYS_Wetlands_Data
LIST="${HUC_LIST:-$REPO/Shell_Scripts/huc.txt}"

case "$ARCH" in
    unet)      ROOT=factorial_results_v4;   CELL=$CONFIG ;;
    unet3plus) ROOT=results_arch_v4;        CELL=${CONFIG}_unet3plus ;;
    mbfusion)  ROOT=results_arch_fusion_v4; CELL=${CONFIG}_mbfusion ;;
    *) echo "[error] unknown arch: $ARCH"; exit 2 ;;
esac
SRC=Models/$ROOT/$MODE/$CELL/seed$SEED
OUT=Data/HUC_DL_Predictions_v4/${CELL}_seed$SEED

ok=1
ls "$REPO/$SRC"/best_*.safetensors "$REPO/$SRC"/best_*.meta.json \
    "$REPO/$SRC/manifest.json" >/dev/null || ok=0
[[ -d "$DATA/Data" ]] || { echo "[error] no source rasters in $DATA"; ok=0; }
[[ -f "$LIST" ]] || { echo "[error] no HUC list: $LIST"; ok=0; }
ls "$REPO"/Data/NY_HUCS/*.gpkg >/dev/null || ok=0
(( ok )) || exit 1
mkdir -p "$REPO/$OUT" "$REPO/tmp"

mapfile -t PAIRS < <(sed 's/#.*//; s/[[:space:]]//g' "$LIST" | grep -E '^[0-9]+:[0-9]+$')
echo "model: $SRC"
echo "out:   $REPO/$OUT"
echo "hucs:  ${#PAIRS[@]} from $LIST"
(( ${#PAIRS[@]} )) || { echo "[error] no <cluster>:<huc> lines"; exit 1; }

t0=$SECONDS; done_n=0; failed=()
for p in "${PAIRS[@]}"; do
    c=${p%%:*} h=${p#*:}
    mark="$REPO/$OUT/.done_${MODE}_${c}_$h"
    if [[ -f "$mark" ]]; then done_n=$((done_n + 1)); echo "[skip] $p"; continue; fi
    echo "=== $(date '+%F %T') $MODE $p"
    if docker1 run --rm --gpus all --shm-size=8g \
        --user "$(id -u):$(id -g)" -v "$REPO:/app" -v "$DATA:/data" \
        -e DATA_ROOT=/data -e TMPDIR=/app/tmp -e DRY_RUN="${DRY_RUN:-0}" \
        -e MODE="$MODE" -e CELL_NAME="$CELL" \
        -e RESULTS_DIR="/app/Models/$ROOT/$MODE" -e OUT_DIR="/app/$OUT" \
        nys-wetlands-dl bash Shell_Scripts/run_predict_factorial.sh \
        "$CONFIG" "$c" "$h" "$SEED" </dev/null; then
        [[ "${DRY_RUN:-0}" == 1 ]] && { echo "[dry run] first HUC only"; exit 0; }
        touch "$mark"; done_n=$((done_n + 1))
    else
        echo "[FAILED] $p"; failed+=("$p")
        [[ "${DRY_RUN:-0}" == 1 ]] && exit 1
    fi
done
echo "=== $done_n of ${#PAIRS[@]} HUCs done, ${#failed[@]} failed: ${failed[*]:-none}"
echo "=== $(( (SECONDS - t0) / 60 )) min, $(du -sh "$REPO/$OUT" | cut -f1) in $OUT"
(( ${#failed[@]} == 0 ))
