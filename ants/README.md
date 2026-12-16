
# ANTs for deformation-based morphometry

It would probably be useful to have a directory for templates. I used mni_icbm 152 and mni adni. 

optimized_antsMultivariateTemplateConstruction -> modelbuild and dbm

## Script Overview

### make_modelbuild_input.sh

makes modelbuild input txt file that is used to run dbm

adjust target, subfolder, and output file as needed

### time_modelbuild_commands

commands to run to time linear and nonlinear phases (paste into debugjob terminal)

adjust paths to extracted brain files as needed

outputs will appear as separate files


### run_modelbuild.sh

submits dbm jobs to trillium based off of modelbuild input file

adjust input filename as needed

will probably need to be run multiple times since trillium has 500 job submission limit


### find_stuck.sh

finds incomplete subjects

usually you'd want to delete and rerun

some subjects may also have a failed synthstrip run


## Sources

https://github.com/CoBrALab/optimized_antsMultivariateTemplateConstruction
