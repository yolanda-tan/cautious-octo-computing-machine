#!/usr/bin/env bash

# Exit immediately if a command fails, uninitialized variable, or pipeline fails
set -uo pipefail

# Directory containing your subject folders (pass as argument or default to current directory)
ROOT_DIR="<path to processed subject directory>"

echo "Starting processing in: ${ROOT_DIR}"

select_preferred_run() {
    local matches="$1"
    local run2_matches
    run2_matches=$(echo "${matches}" | grep -E '(^|[._-])run-?2([._-]|$)' || true)

    if [[ -n "${run2_matches}" ]]; then
        echo "${run2_matches}" | head -n 1
    else
        echo "${matches}" | head -n 1
    fi
}

# Find all 'anat' directories anywhere under ROOT_DIR
find "${ROOT_DIR}" -type d \( -path "*/sub-*/ses-*/anat" -o -name "anat" \) -print0 | while IFS= read -r -d '' anat_dir; do
    echo "----------------------------------------"
    echo "Processing directory: ${anat_dir}"

    # Exclude previously generated brain_extracted outputs so re-runs stay clean
    denoise_candidates=$(find "${anat_dir}" -maxdepth 1 -type f -name "*denoise*.mnc" ! -name "*brain_extracted*" | sort)
    mask_candidates=$(find "${anat_dir}" -maxdepth 1 -type f -name "*mask_withcsf*.mnc" | sort)

    denoise_file=$(select_preferred_run "${denoise_candidates}")

    # If the selected denoise file specifies a run tag (e.g. run-2 or run2), prefer a mask with that same run
    denoise_base=$(basename "${denoise_file}")
    run_tag=$(echo "${denoise_base}" | grep -oE '(^|[._-])run-?[0-9]+([._-]|$)' | sed -E 's/^[._-]+|[._-]+$//' || true)

    if [[ -n "${run_tag}" ]]; then
        matched_masks=$(echo "${mask_candidates}" | grep -F "${run_tag}" || true)
        if [[ -n "${matched_masks}" ]]; then
            mask_file=$(select_preferred_run "${matched_masks}")
        else
            mask_file=$(select_preferred_run "${mask_candidates}")
        fi
    else
        mask_file=$(select_preferred_run "${mask_candidates}")
    fi

    # Verify both required input files exist before proceeding
    if [[ -z "${denoise_file}" || -z "${mask_file}" ]]; then
        echo "Skipping ${anat_dir}: Missing denoise or mask_withcsf file."
        continue
    fi

    # Derive output base name while preserving run/session/custom tags
    stem="${denoise_base%.mnc}"
    base_prefix=$(echo "${stem}" | sed -E 's/(^|[._-])denoise([._-]|$)/\1\2/g; s/[._-]+$//; s/^[._-]+//')

    if [[ -n "${base_prefix}" ]]; then
        out_minc="${anat_dir}/${base_prefix}_brain_extracted.mnc"
        out_nii="${anat_dir}/${base_prefix}_brain_extracted.nii"
    else
        out_minc="${anat_dir}/brain_extracted.mnc"
        out_nii="${anat_dir}/brain_extracted.nii"
    fi

    # 1. Multiply denoise * mask_withcsf -> MINC
    echo "-> Using denoise: $(basename "${denoise_file}")"
    echo "-> Using mask:    $(basename "${mask_file}")"
    echo "-> Extracting brain: $(basename "${out_minc}")"
    mincmath -clobber -mult "${denoise_file}" "${mask_file}" "${out_minc}"

    # 2. Convert MINC -> NIfTI
    echo "-> Converting to NIfTI: $(basename "${out_nii}")"
    mnc2nii -quiet "${out_minc}" "${out_nii}"

    echo "Done with ${anat_dir}"
done

echo "----------------------------------------"
echo "Processing complete!"



