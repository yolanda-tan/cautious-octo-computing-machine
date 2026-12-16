#!/bin/bash
set -euo pipefail

# use this in case of cpu timeout on first joblist run

# load functions and stuff
module load cobralab
source "../libBIDS.sh/libBIDS.sh"

# define where to find the files
BIDS_DIR="<path to subject directory>"
# define where the files will go
OUTPUT_DIR="<path to output directory"
# make the output directory (if not there yet)
mkdir -p "$OUTPUT_DIR"

# make csv of the files
csv_data=$(libBIDSsh_parse_bids_to_table "$BIDS_DIR")
# make csv of rows with .nii.gz extension
t1w_csv=$(libBIDSsh_table_filter "${csv_data}" -r "suffix:T1w" -r "datatype:anat" -r "extension:nii.gz")

# make file of jobs to run
qbatch_run="qbatch_joblist4"
: >> "$qbatch_run"

# chop off some rows (use csv script to check)
t1w_csv_cut=$(echo "$t1w_csv" | awk 'NR==1 || NR >=8480') # will continue from the 2nd number given 

declare -A row
while libBIDSsh_table_iterator "$t1w_csv_cut" row; do
	input="${row[path]}" # synthstrip input
	basename=$(basename "${input%.nii.gz}")
	subject="${row[subject]}" # grab subject name
	session="${row[session]}" # grab session name
	output="${OUTPUT_DIR}/${subject}/${session}/anat/${basename}_synthstripN3.mnc" # synthstrip output
	echo "synthstrip_N3.sh $input $output" >> "$qbatch_run" # write to qbatch file
	echo "added $input and $output" # print
done
# ฅ₍^•⩊ •マⳊ
