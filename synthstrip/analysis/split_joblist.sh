#!/usr/bin/env bash
set -euo pipefail

input_file="qbatch_joblist"
output_dir="./jobscripts"
output_prefix="chunk_"
output_suffix=""
lines_per_file=500

if [ ! -f "$input_file" ]; then
  echo "Input file not found: $input_file" >&2
  exit 1
fi

mkdir -p "$output_dir"

# Remove old output chunks before splitting
rm -f "${output_dir}/${output_prefix}"*"${output_suffix}"

split -l "$lines_per_file" -d --additional-suffix="$output_suffix" \
  "$input_file" "${output_dir}/${output_prefix}"

echo "Split $input_file into ${lines_per_file}-line files in $output_dir"
