#!/bin/bash
# check_outputs.sh  -- run from analysis/
OUTPUT_DIR="${1:-$PWD/<path to output directory>"
BIDS_DIR="<path to subject directory>"
CHECK_MINC=${CHECK_MINC:-1}   # set to 1 to also test that the .mnc opens (needs minc-toolkit loaded)

: > output_status.tsv
: > rerun_inputs.txt
echo -e "subject\tsession\tstatus\tdetail" >> output_status.tsv

for anat in "$OUTPUT_DIR"/sub-*/ses-*/anat; do
    ses=$(basename "$(dirname "$anat")")
    sub=$(basename "$(dirname "$(dirname "$anat")")")
    mnc="$anat/${sub}_${ses}_T1w_synthstripN3.mnc"
    status="ok"; detail=""

    if [[ ! -e "$mnc" ]]; then
        status="missing"; detail="no .mnc"
    elif [[ ! -s "$mnc" ]]; then
        status="empty"; detail="0-byte .mnc"
    elif [[ "$CHECK_MINC" == 1 ]] && ! mincinfo -dimnames "$mnc" >/dev/null 2>&1; then
        status="unreadable"; detail="mincinfo failed"
    else
        # main output is fine; flag any other zero-byte file (QC images etc.)
        zero=$(find "$anat" -type f -size 0 -printf '%f ' )
        [[ -n "$zero" ]] && { status="partial"; detail="0-byte: $zero"; }
    fi

    echo -e "${sub}\t${ses}\t${status}\t${detail}" >> output_status.tsv
    if [[ "$status" != "ok" ]]; then
        echo "${BIDS_DIR}/${sub}/${ses}/anat/${sub}_${ses}_T1w.nii.gz" >> rerun_inputs.txt
    fi
done

echo "Summary:"
tail -n +2 output_status.tsv | cut -f3 | sort | uniq -c
echo "Rerun list: $(wc -l < rerun_inputs.txt) inputs in rerun_inputs.txt"
