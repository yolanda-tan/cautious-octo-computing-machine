#!/usr/bin/env bash
set -euo pipefail

# 1. Set the directory containing all 'person' folders
TARGET_DIR="<path to preprocessed subject directory>"

# 2. Set the target subfolder name inside each point folder
SUBFOLDER_NAME="anat"

# 3. Set the destination text file path
OUTPUT_FILE="scan_modelbuild_input.txt"

# Check if target directory exists
if [ ! -d "$TARGET_DIR" ]; then
    echo "Error: Directory '$TARGET_DIR' does not exist." >&2
    exit 1
fi

TARGET_DIR=$(cd "$TARGET_DIR" && pwd)

# Search for .nii or .nii.gz files at depth 3-4 (following symlinks if present)
# Search for brain-extracted .mnc files at depth 3-4 (following symlinks if present)
find -L "$TARGET_DIR" -mindepth 3 -maxdepth 4 -xtype f -name "*_brain_extracted.mnc" \
  | grep "/${SUBFOLDER_NAME}/" \
  | sort \
  | awk -F'/' -v base="$TARGET_DIR" '
BEGIN {
    sub(/\/+$/, "", base)
    split(base, base_parts, "/")
    base_depth = (base == "" ? 0 : length(base_parts))
}
{
    person = $(base_depth + 1)
    if (person != current_person) {
        if (current_person != "") {
            print line
        }
        current_person = person
        line = $0
    } else {
        line = line "," $0
    }
}
END {
    if (line != "") {
        print line
    }
}' > "$OUTPUT_FILE"

echo "Wrote $(wc -l < "$OUTPUT_FILE") subject rows to $OUTPUT_FILE"

# ฅ₍^•⩊ •マⳊ

