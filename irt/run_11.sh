#!/bin/bash
# =====================================================================
# Latent score estimation as a batch job: one R process per model, run side by side,
# then one last pass that assembles latent_scores.csv.
#
#   sbatch run_scores.sh
#   sbatch --export=ALL,SCRIPT=10_latent_scores.R,MODELS="bf2 bf4" --time=04:00:00 run_scores.sh
#
# Before submitting:  mkdir -p logs model_output/final
# =====================================================================
#SBATCH --account=rrg-mchakrav-ab
#SBATCH --job-name=irt_scores
#SBATCH --nodes=1
#SBATCH --ntasks-per-node=192
#SBATCH --mem=0
#SBATCH --time=00:45:00               # <- set from check_time_11.R
#SBATCH --output=logs/irt_scores_%j.out
#SBATCH --error=logs/irt_scores_%j.err

set -u
SCRIPT=${SCRIPT:-11_latent_scores.R}
# TODO: model list (ex: uni bf2 bf3)
MODELS=${MODELS:-"<MODEL LIST>"}
THREADS=${THREADS:-8}

cd "$SLURM_SUBMIT_DIR"

module load StdEnv/2023
module load r/4.5.0

export OMP_NUM_THREADS=1
export OPENBLAS_NUM_THREADS=1
export MKL_NUM_THREADS=1
export THREADS

mkdir -p logs model_output/final

if ! command -v Rscript > /dev/null; then
  echo "ERROR: Rscript not found. Uncomment and fill in the 'module load' line above." >&2
  exit 1
fi
if [ ! -f "$SCRIPT" ]; then
  echo "ERROR: $SCRIPT not found in $(pwd). Submit from the directory that holds the script." >&2
  exit 1
fi

read -ra MODEL_LIST <<< "$MODELS"
declare -A PIDS
for m in "${MODEL_LIST[@]}"; do
  echo "$(date) | scoring with $m ($SCRIPT)"
  Rscript "$SCRIPT" "$m" > "logs/scores_${m}.log" 2>&1 &
  PIDS[$m]=$!
done

status=0
for m in "${MODEL_LIST[@]}"; do
  if wait "${PIDS[$m]}"; then
    echo "$(date) | $m finished OK"
  else
    echo "$(date) | $m FAILED, see logs/scores_${m}.log" >&2
    status=1
  fi
done

# final pass: with no model argument every model is already cached, so this only assembles the CSV
if (( status == 0 )); then
  echo "$(date) | assembling the CSV"
  Rscript "$SCRIPT" > "logs/scores_assemble.log" 2>&1 || { echo "assemble step FAILED, see logs/scores_assemble.log" >&2; status=1; }
fi
exit $status
