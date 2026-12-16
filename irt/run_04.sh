#!/bin/bash

#SBATCH --account=rrg-mchakrav-ab
#SBATCH --time=2:30:00
#SBATCH --output=04_output-%j.log

module load StdEnv/2023
module load r/4.5.0

export OMP_NUM_THREADS=1
export OPENBLAS_NUM_THREADS=1
export MKL_NUM_THREADS=1

Rscript 04_check_models.R
