#!/usr/bin/env bash

module load cobralab

export QBATCH_SYSTEM=slurm
export QBATCH_PPJ=192
export QBATCH_CORES=8
export QBATCH_CHUNKSIZE=8
export ITK_GLOBAL_DEFAULT_NUMBER_OF_THREADS=24

./optimized_antsMultivariateTemplateConstruction/twolevel_modelbuild.sh \
<modelbuild input file> \
--secondlevel-starting-target <mask> \
--secondlevel-starting-target-mask <mask> \
--secondlevel-final-target <mask> \
--secondlevel-final-target-mask  <mask> \
--chunksize-linear 8 \
--chunksize-nonlinear 8 \
--walltime-short 0:40:00 \
--walltime-linear 0:40:00 \
--walltime-nonlinear 1:00:00

# walltimes are for second level now 
# first level is 15 15 30
