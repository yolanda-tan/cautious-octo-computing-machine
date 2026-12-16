#!/usr/bin/env bash

module load cobralab

export QBATCH_SYSTEM=slurm
export QBATCH_PPJ=192
export QBATCH_CORES=180
export QBATCH_CHUNKSIZE=180
export ITK_GLOBAL_DEFAULT_NUMBER_OF_THREADS=24

./optimized_antsMultivariateTemplateConstruction/twolevel_dbm.sh \
<modelbuild joblist> \

# when timing, two subjects took 3 seconds and used half a core

