# ./find_non_t1w.sh /path/to/your/bids_or_scans_dir

#!/usr/bin/env bash
set -euo pipefail

if [[ $# -lt 1 ]]; then
  echo "Usage: $0 <bids_or_scans_dir> [output_txt_file]" >&2
  exit 1
fi

target_dir="$1"
out_file="${2:-subjects_without_t1w.txt}"

if [[ ! -d "$target_dir" ]]; then
  echo "Error: '$target_dir' is not a valid directory." >&2
  exit 1
fi

: > "$out_file"

# Helper function to check a directory (session or subject) and log its files if no T1w exists
check_dir() {
  local dir="$1"
  local sub_name="$2"
  local ses_name="$3"

  # Check if this directory has at least one T1w scan
  local has_t1w
  has_t1w=$(find "$dir" -type f \( \
    -iname "*_t1w.nii" -o \
    -iname "*_t1w.nii.gz" -o \
    -iname "*_t1w.mgz" -o \
    -iname "*_t1w.mgh" -o \
    -iname "*t1w*.nii" -o \
    -iname "*t1w*.nii.gz" \
  \) -print -quit || true)

  # If no T1w exists, list all scan files present in this directory
  if [[ -z "$has_t1w" ]]; then
    mapfile -d '' -t other_files < <(find "$dir" -type f \( \
      -iname "*.nii" -o \
      -iname "*.nii.gz" -o \
      -iname "*.mgz" -o \
      -iname "*.mgh" -o \
      -iname "*.dcm" -o \
      -iname "*.ima" \
    \) -print0 | sort -z)

    if (( ${#other_files[@]} > 0 )); then
      for f in "${other_files[@]}"; do
        if [[ -n "$ses_name" ]]; then
          printf '%s\t%s\t%s\n' "$sub_name" "$ses_name" "$f" >> "$out_file"
        else
          printf '%s\t%s\n' "$sub_name" "$f" >> "$out_file"
        fi
      done
    else
      # Session/subject folder exists but contains no scan files at all
      if [[ -n "$ses_name" ]]; then
        printf '%s\t%s\tNO_SCANS_FOUND\n' "$sub_name" "$ses_name" >> "$out_file"
      else
        printf '%s\tNO_SCANS_FOUND\n' "$sub_name" >> "$out_file"
      fi
    fi
  fi
}

while IFS= read -r -d '' sub_dir; do
  sub_name="$(basename "$sub_dir")"

  mapfile -d '' -t ses_dirs < <(find "$sub_dir" -mindepth 1 -maxdepth 1 -type d -name 'ses-*' -print0 | sort -z)

  if (( ${#ses_dirs[@]} > 0 )); then
    for ses_dir in "${ses_dirs[@]}"; do
      ses_name="$(basename "$ses_dir")"
      check_dir "$ses_dir" "$sub_name" "$ses_name"
    done
  else
    check_dir "$sub_dir" "$sub_name" ""
  fi
done < <(find "$target_dir" -mindepth 1 -maxdepth 1 -type d -name 'sub-*' -print0 | sort -z)

echo "Done. Wrote results to: $out_file"

