#!/bin/bash

#SBATCH --account=rrg-mchakrav-ab
#SBATCH --time=15:00
#SBATCH --cpus-per-task=4
#SBATCH --output=03a_output-%j.log

module load StdEnv/2023
module load r/4.5.0

export OMP_NUM_THREADS=1
export OPENBLAS_NUM_THREADS=1
export MKL_NUM_THREADS=1

Rscript 03a_explore_factors.R
