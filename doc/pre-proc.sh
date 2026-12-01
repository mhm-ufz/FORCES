#!/bin/bash
set -euo pipefail

source_file="$1"
if [[ "$source_file" != /* ]]; then
  source_file="$PWD/$source_file"
fi

compiler="${FC:-gfortran}"
if ! command -v "$compiler" >/dev/null; then
  compiler=gfortran
fi

defines=(-DFORCES_WITH_NETCDF -DFORCES_WITH_OPTIMIZATION
  "-DFORCESVERSION='$(cat version.txt)'" "-DFORCESDATE='$(cat version_date.txt)'")
work_dir="$(mktemp -d)"
trap 'rm -rf -- "$work_dir"' EXIT
preprocessed="$work_dir/source.fpp"

if [[ "$compiler" == *nagfor ]]; then
  "$compiler" -fpp -F "${defines[@]}" -o "$preprocessed" "$source_file" >/dev/null
else
  "$compiler" -cpp -E "${defines[@]}" "$source_file" >"$preprocessed"
fi

# Restore the input line numbers from CPP markers. Doxygen uses the filtered
# text to parse declarations and the original text to render the source browser.
awk '
  BEGIN { in_source = 1; line = 1 }
  FILENAME == ARGV[1] { source_lines = FNR; next }
  /^#[[:blank:]]*(line[[:blank:]]+)?[0-9]+([[:blank:]]|$)/ {
    marker = $0
    sub(/^#[[:blank:]]*(line[[:blank:]]+)?/, "", marker)
    line = marker + 0
    sub(/^[0-9]+[[:blank:]]*/, "", marker)
    if (marker ~ /^"/) {
      sub(/^"/, "", marker)
      sub(/".*$/, "", marker)
    }
    if (marker != "") in_source = (marker == ARGV[1])
    next
  }
  in_source && line > 0 && line <= source_lines { output[line] = $0 }
  { ++line }
  END { for (i = 1; i <= source_lines; ++i) print output[i] }
' "$source_file" "$preprocessed"
