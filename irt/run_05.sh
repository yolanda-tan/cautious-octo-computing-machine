#!/bin/bash
# =====================================================================
# Packs fold x model CV tasks onto whole Trillium nodes.
# 15 tasks in total: 5 folds x 3 models (uni, bf2, bf4).
#
# Settings (you normally only touch these three):
#   --time      walltime, below in the #SBATCH line
#   CHUNK       tasks per job   (default 15 = everything in one job)
#   THREADS     worker processes per task (default 12)
#   keep CHUNK * THREADS <= 192 (cores per Trillium node)
#
# One job for everything:
#   sbatch run_cv.sh
# Several jobs, e.g. 8 tasks per job with 24 threads each (2 jobs):
#   sbatch --array=0-1 --export=ALL,CHUNK=8,THREADS=24 run_cv.sh
# (number of array jobs = ceil(15 / CHUNK), indexed from 0)
#
# Before the first submit:  mkdir -p logs model_output/cv_parts model_output/cv_models
# =====================================================================
#SBATCH --account=rrg-mchakrav-ab
#SBATCH --job-name=irt_cv
#SBATCH --nodes=1
#SBATCH --ntasks-per-node=192         # whole node (Trillium schedules whole 192-core nodes)
#SBATCH --mem=0
#SBATCH --time=4:00:00               # <- check Trillium's maximum walltime
#SBATCH --array=0-0
#SBATCH --output=logs/irt_cv_%A_%a.out
#SBATCH --error=logs/irt_cv_%A_%a.err

CHUNK=${CHUNK:-25} # adjust to number of folds * models
THREADS=${THREADS:-1}
NTASKS=25 # adjust to number of folds
# TODO: adjust models (ex: uni bf2 bf3 bf4)
MODELS=(<MODEL NAMES>) 
NMODELS=${#MODELS[@]}

cd "$SLURM_SUBMIT_DIR"

module load StdEnv/2023
module load r/4.5.0

set -u

# one thread per R process; parallelism comes from mirtCluster workers
export OMP_NUM_THREADS=1
export OPENBLAS_NUM_THREADS=1
export MKL_NUM_THREADS=1
export THREADS

if (( CHUNK * THREADS > 192 )); then
  echo "WARNING: CHUNK*THREADS = $(( CHUNK * THREADS )) exceeds 192 cores" >&2
fi

mkdir -p logs model_output/cv_parts model_output/cv_models

start=$(( ${SLURM_ARRAY_TASK_ID:-0} * CHUNK ))
echo "$(date) | array index ${SLURM_ARRAY_TASK_ID:-0}: tasks $start to $(( start + CHUNK - 1 )) (of $NTASKS), $THREADS threads each"

for (( t = start; t < start + CHUNK && t < NTASKS; t++ )); do
  fold=$(( t / NMODELS + 1 ))          # tasks 0-2 -> fold 1, 3-5 -> fold 2, ...
  model=${MODELS[$(( t % NMODELS ))]}
  echo "$(date) | launching fold $fold, model $model"
  Rscript 05_cross_validation.R "$fold" "$model" > "logs/task_f${fold}_${model}.log" 2>&1 &
done

wait
echo "$(date) | all tasks in this job finished"
