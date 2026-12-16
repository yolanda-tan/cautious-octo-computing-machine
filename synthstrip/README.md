# SynthStrip_N3 for preprocessing 


libBIDS -> read dataset directory into joblist
synthstrip_N3 -> skullstripping preprocess


## Script Overview

### Making directories

**`make_bids_dir.sh`:** creates empty folders according to bids in postprocessing directory (must be done before running)

**`generate_bids_synthstrip_csv.sh`:** - makes libBIDs .csv file for troubleshooting bids_dir.sh

---

### Making joblist
**`make_synthstrip_joblist.sh`:** reads dataset dictionary into synthstrip joblist

**`make_synthstrip_joblist_cont.sh`:** added function of skipping past first n lines

**`combine_joblists.sh`:** combines separate joblists (due to cpu timeout) into one

**`split_joblist.sh`:** splits combined joblist into 500 line files (for trillium 500 max jobs)

---

### Running synthstrip

`qbatch <input> <parameters>`
- `-w <walltime>`
- `-c <number of commands/job>`
- `-j <number of commands to run in parallel>`

---

### Troubleshooting failed jobs

**`find_missing_jobs.sh`:** looks for empty directories in postprocessing directory indicating failed jobs

**`find_failed_jobs.sh`:** gives paths to missing files based on original directory (probably better than `find_missing_jobs.sh`)

**`find_still_missing.sh`:** genuinely do not know what this script does but it's probably also helpful to run

---

### Quality control

**`make_pyqc_csv.sh`:** generates qc csv to be run

**`find_empty_rows_qc.sh`:** - finds any missed qc rows in csv

to run qc software (run in PyQC directory): `uv run pyqc -csv <path to csv>`

### Extracted brain

**`make_extracted_brain.sh`:** multiplies masks together to make extracted brain for dbm 

---

## Sources

https://github.com/CoBrALab/synthstrip_N3
