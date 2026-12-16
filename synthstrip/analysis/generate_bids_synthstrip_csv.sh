#!/bin/bash
set -euo pipefail

# makes csv that qbatch_joblist refers to. for troubleshooting purposes

# load functions and stuff
module load cobralab
source "../libBIDS.sh/libBIDS.sh"

# adjust paths as needed
# define where to find the files
BIDS_DIR="<path to subject directory>"
# define where the files will go
OUTPUT_DIR="<path to output directory>"
# make the output directory (if not there yet)
mkdir -p "$OUTPUT_DIR"

output_csv="t1w_files.csv"

# make csv of the files
csv_data=$(libBIDSsh_parse_bids_to_table "$BIDS_DIR")
# make csv of rows with .nii.gz extension
t1w_csv=$(libBIDSsh_table_filter "${csv_data}"  -r "suffix:T1w" -r "datatype:anat" -r "extension:nii.gz")

echo "$t1w_csv" > "$output_csv"

# ฅ₍^•⩊ •マⳊ
