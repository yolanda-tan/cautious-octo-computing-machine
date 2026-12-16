#!/bin/bash
# =====================================================================
# Final fits on all training data, one process per model, on one Trillium node.
#
#   sbatch run_final.sh                                    # bf2 and bf4
#   sbatch --export=ALL,MODELS="uni bf2 bf4" run_final.sh  # include the unidimensional model
#   sbatch --time=16:00:00 run_final.sh                    # override walltime
#
# Walltime guide: the CV fits used 80% of the training data and these use 100%, so
# expect roughly 1.1-1.25x the slowest minutes_fit in your CV results, plus scoring.
# keep (number of models) * THREADS <= 192
# Before submitting:  mkdir -p logs model_output/final
# =====================================================================
#SBATCH --account=rrg-mchakrav-ab          # <- your Alliance allocation (see earlier notes)
#SBATCH --job-name=irt_final
#SBATCH --nodes=1
#SBATCH --ntasks-per-node=192
#SBATCH --mem=0
#SBATCH --time=3:00:00               # <- set from your CV timings; check Trillium's maximum
#SBATCH --output=logs/irt_final_%j.out
#SBATCH --error=logs/irt_final_%j.err

set -u
# TODO: set models (ex: "uni bf2")
MODELS=${MODELS:-"<HERE>"}
# threads = 192 / number of models
THREADS=${THREADS:-32}

cd "$SLURM_SUBMIT_DIR"

module load StdEnv/2023
module load r/4.5.0

export OMP_NUM_THREADS=1
export OPENBLAS_NUM_THREADS=1
export MKL_NUM_THREADS=1
export THREADS

read -ra MODEL_LIST <<< "$MODELS"
if (( ${#MODEL_LIST[@]} * THREADS > 192 )); then
  echo "WARNING: ${#MODEL_LIST[@]} models x $THREADS threads exceeds 192 cores" >&2
fi

mkdir -p logs model_output/final

for m in "${MODEL_LIST[@]}"; do
  echo "$(date) | launching final fit: $m"
  Rscript 09_build_full.R "$m" > "logs/final_${m}.log" 2>&1 &
done

wait
echo "$(date) | all final fits finished"
