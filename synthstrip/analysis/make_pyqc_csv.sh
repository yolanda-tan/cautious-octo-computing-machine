module load cobralab
#!/usr/bin/env bash

# ./make_pyqc_csv path/to/first/level/directory

# Set default target directory to current directory if not provided
TARGET_DIR="${1:-.}"
OUTPUT_CSV="qc_images.csv"

# Write the CSV header
echo "filepath" > "$OUTPUT_CSV"

# used for completing relative path. change as needed
PREFIX=""

# Use find to locate webp, jpg, and jpeg files (case-insensitive)
# -print0 and IFS= read -r -d '' handle paths with spaces or special characters safely
find "$TARGET_DIR" -type f \( -iname "*.webp" -o -iname "*.jpg" -o -iname "*.jpeg" \) -print0 | while IFS= read -r -d '' file; do
	# Get path relative to the current working directory
    rel_path=$(realpath --relative-to="." "$file")
    
    # Combine prefix with relative path
    full_entry="${PREFIX}${rel_path}"
    
    # Escape quotes for CSV format
    escaped_entry="${full_entry//\"/\"\"}"
    echo "\"$escaped_entry\"" >> "$OUTPUT_CSV"
done
# ฅ₍^•⩊ •マⳊ
