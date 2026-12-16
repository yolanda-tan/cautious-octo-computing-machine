#!/bin/bash
set -euo pipefail

# load functions and stuff
module load cobralab
source "../libBIDS.sh/libBIDS.sh"

# define where to find the files (depends on user)
BIDS_DIR="<path to subject directory>"
# define where the files will go
OUTPUT_DIR="<path to output directory>"
# make the output directory (if not there yet)
mkdir -p "$OUTPUT_DIR"

# make csv of the files
csv_data=$(libBIDSsh_parse_bids_to_table "$BIDS_DIR")
# make csv of rows with .nii.gz extension
t1w_csv=$(libBIDSsh_table_filter "${csv_data}" -r "suffix:T1w" -r "datatype:anat" -r "extension:nii.gz")

# make file of jobs to run
qbatch_run="qbatch_joblist"
: > "$qbatch_run"

# change numbers in NR>=2 && NR<=1500 for which rows to make directories for (inclusive)
t1w_csv_cut=$(printf '%s\n' "$t1w_csv" | awk 'NR==1 || (NR>=2 && NR<=1500)')
declare -A row 
while libBIDSsh_table_iterator "$t1w_csv_cut" row; do # remember to change filename in iterator
	input="${row[path]}" # synthstrip input
	basename=$(basename "${input%.nii.gz}")
	subject="${row[subject]}" # grab subject name
	session="${row[session]}" # grab session name
	output="${OUTPUT_DIR}/${subject}/${session}/anat" # synthstrip output
	if [[ -d "$output" ]]; then
    		echo "skipping ${subject} - folder already exists."
    		continue
	fi
	mkdir -p "$output"
	echo "added ${subject}" # print
done
# ฅ₍^•⩊ •マⳊ
