#!/bin/bash
# check_by_input.sh -- run from analysis/
BIDS_DIR=<path to subject directory>
OUT_ROOT=$PWD<path to output directory>
: > still_missing.txt
total=0
while read -r t1; do
    name=$(basename "$t1" .nii.gz)
    sub=${name%%_*}; rest=${name#*_}; ses=${rest%%_*}
    out="$OUT_ROOT/$sub/$ses/anat/${name}_synthstripN3.mnc"
    total=$((total+1))
    [[ -s "$out" ]] || echo "$t1" >> still_missing.txt
done < <(find "$BIDS_DIR" -path '*/anat/*T1w.nii.gz')
echo "$(wc -l < still_missing.txt) of $total inputs have no non-empty output (see still_missing.txt)"
