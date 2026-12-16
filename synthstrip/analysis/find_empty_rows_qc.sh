#!/bin/bash

# will find empty rows in qc csv
# ./find_empty_rows_qc.sh /path/to/csv

# check if a file argument was provided
if [ -z "$1" ]; then
    echo "Usage: $0 <path_to_csv>"
    exit 1
fi

# check if the file exists
if [ ! -f "$1" ]; then
    echo "Error: File '$1' not found."
    exit 1
fi

# extract column 1 where column 2 is empty, whitespace, or 0 / 0.0
awk -F',' '$2 ~ /^[[:space:]]*$/ || $2 ~ /^[[:space:]]*0(\.0+)?$/ { print $1 }' "$1"
# ฅ₍^•⩊ •マⳊ

