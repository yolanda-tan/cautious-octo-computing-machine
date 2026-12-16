#!/usr/bin/env bash
set -euo pipefail

output_file="qbatch_joblist"

# Option 1: List specific files
input_files=(
)

# Option 2: Match all .txt files in a directory in sorted order
# shopt -s nullglob
# input_files=(./my_folder/*.txt)
# IFS=$'\n' input_files=($(printf '%s\n' "${input_files[@]}" | sort))
# unset IFS

mkdir -p "$(dirname "$output_file")"
: > "$output_file"

for file in "${input_files[@]}"; do
  if [ ! -f "$file" ]; then
    echo "Skipping (not a file): $file" >&2
    continue
  fi

  cat "$file" >> "$output_file"

  # Add a newline if the file is non-empty and does not end with one
  if [ -s "$file" ] && [ "$(tail -c 1 "$file")" != $'\n' ]; then
    printf '\n' >> "$output_file"
  fi
done

echo "Combined ${#input_files[@]} entries into $output_file"
