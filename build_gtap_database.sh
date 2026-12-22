#!/usr/bin/env bash
# =============================================================================
# build_gtap_database.sh
#
# Standalone CLI (NOT part of run_model.R). Builds the aggregated GTAP database
# the model reads (basedata.har, default.prm, sets.har) from a GTAP FlexAgg
# package, by running FlexAgg's data-agg.bat under Wine in the GEMPACK
# container. Replaces the old manual GTAPAgg step on a Windows laptop: the
# aggregation is now defined by a tracked mapping file in resources/gtap/flexagg/
# and is reproducible on the cluster.
#
# Usage (from repo root):
#   build_gtap_database.sh <flexagg_zip> <mapping_file> <output_dir> [inner_zip]
#
#   flexagg_zip   A FlexAgg package zip from the GTAP distribution, e.g.
#                 .../GTAP12/FlexAgg/GTAP_12_Data_Base/flexAgg12a_23.zip
#   mapping_file  FlexAgg aggregation file, e.g.
#                 resources/gtap/flexagg/gtap12_tbl9_65x9.txt
#   output_dir    Where to write the database. Must not exist yet. Keep it out
#                 of the repo: GTAP data is licensed and never goes in git.
#   inner_zip     Optional. For all-reference-year packages, which hold one zip
#                 per year (e.g. flexAgg11a17.zip inside flexAgg11aAY43593.zip).
#
# Environment (required):
#   GTAP_WINE_SIF  Apptainer image with wine64 (the one bin/gtapv7 uses)
#   WINEPREFIX     A Wine prefix owned by you whose drive_c/GP holds licen.gem
#
# Output: output_dir/{basedata.har, default.prm, sets.har}, the full FlexAgg
# output in output_dir/flexagg_output/, the FlexAgg console log, and
# output_dir/provenance.txt (sources, checksums, GTAP release stamp).
# =============================================================================
set -euo pipefail

usage() {
  sed -n '/^# Usage/,/^# Output/p' "$0" | sed 's/^# \{0,1\}//'
  exit 1
}

[[ $# -eq 3 || $# -eq 4 ]] || usage
flexagg_zip=$(realpath "$1")
mapping_file=$(realpath "$2")
output_dir=$3
inner_zip=${4:-}

: "${GTAP_WINE_SIF:?GTAP_WINE_SIF must point to the Wine apptainer image}"
: "${WINEPREFIX:?WINEPREFIX must point to your Wine prefix}"

[[ -f "$flexagg_zip" ]] || { echo "ERROR: FlexAgg zip not found: $flexagg_zip" >&2; exit 1; }
[[ -f "$mapping_file" ]] || { echo "ERROR: mapping file not found: $mapping_file" >&2; exit 1; }
[[ -f "$GTAP_WINE_SIF" ]] || { echo "ERROR: GTAP_WINE_SIF not found: $GTAP_WINE_SIF" >&2; exit 1; }
[[ -d "$WINEPREFIX" ]] || { echo "ERROR: WINEPREFIX not found: $WINEPREFIX" >&2; exit 1; }
[[ ! -e "$output_dir" ]] || { echo "ERROR: output_dir already exists: $output_dir" >&2; exit 1; }

work_dir=$(mktemp -d "${TMPDIR:-/tmp}/flexagg.XXXXXX")
echo "Work dir: $work_dir"

# ---- unpack the FlexAgg package ----
echo "Unpacking $(basename "$flexagg_zip")${inner_zip:+ -> $inner_zip}..."
if [[ -n "$inner_zip" ]]; then
  unzip -q "$flexagg_zip" "$inner_zip" -d "$work_dir"
  unzip -q "$work_dir/$inner_zip" -d "$work_dir/flexagg"
  rm "$work_dir/$inner_zip"
else
  unzip -q "$flexagg_zip" -d "$work_dir/flexagg"
fi
for f in data-agg.bat gsdfdat.har gsdfpar.har gsdfset.har; do
  [[ -f "$work_dir/flexagg/$f" ]] || { echo "ERROR: $f missing from FlexAgg package" >&2; exit 1; }
done

# data-agg.bat takes the mapping name without .txt and writes to a folder of
# that name.
map_name=agg_map
cp "$mapping_file" "$work_dir/flexagg/$map_name.txt"

# ---- run FlexAgg under Wine ----
echo 'Running FlexAgg (data-agg.bat)...'
log_file="$work_dir/flexagg_run.log"
set +e
(
  cd "$work_dir/flexagg"
  apptainer exec \
    --bind "$work_dir" \
    --bind "$(dirname "$(realpath "$WINEPREFIX")")" \
    --pwd "$work_dir/flexagg" \
    --env WINEPREFIX="$WINEPREFIX" \
    --env WINEARCH=win64 \
    --env WINEDEBUG=-all \
    --env OMP_NUM_THREADS=1 \
    "$GTAP_WINE_SIF" wine64 cmd /c data-agg.bat "$map_name"
) > "$log_file" 2>&1
agg_exit=$?
set -e

# FlexAgg's batch files can exit 0 after a failed step; check the outputs and
# the log, not just the exit code.
out="$work_dir/flexagg/$map_name"
missing=()
for f in gsdfgdat.har gsdfgpar.har gsdfgset.har; do
  [[ -s "$out/$f" ]] || missing+=("$f")
done
if [[ $agg_exit -ne 0 || ${#missing[@]} -gt 0 ]] || grep -q 'PROBLEM' "$log_file"; then
  echo "ERROR: FlexAgg failed (exit $agg_exit; missing: ${missing[*]:-none})." >&2
  echo "Log: $log_file (work dir kept for debugging)" >&2
  tail -20 "$log_file" >&2
  exit 1
fi

# ---- install outputs ----
mkdir -p "$output_dir"
output_dir=$(realpath "$output_dir")
cp "$out/gsdfgdat.har" "$output_dir/basedata.har"
cp "$out/gsdfgpar.har" "$output_dir/default.prm"
cp "$out/gsdfgset.har" "$output_dir/sets.har"
cp -r "$out" "$output_dir/flexagg_output"
cp "$log_file" "$output_dir/flexagg_run.log"

# GTAP release stamp (header DREL: version, reference year, build date)
release=$(strings -n 3 "$output_dir/default.prm" | grep -A3 -x 'DREL' | tail -1 | awk '{print $1, $2, $3}')
[[ -n "$release" ]] || { echo 'ERROR: could not read the DREL release stamp' >&2; exit 1; }

repo_commit=$(git -C "$(dirname "$mapping_file")" rev-parse --short HEAD 2>/dev/null || echo 'unknown')
{
  echo "built:          $(date -u +%Y-%m-%dT%H:%M:%SZ) by $(whoami) on $(hostname)"
  echo "gtap_release:   $release"
  echo "flexagg_zip:    $flexagg_zip"
  echo "flexagg_sha256: $(sha256sum "$flexagg_zip" | cut -d' ' -f1)"
  echo "inner_zip:      ${inner_zip:-none}"
  echo "mapping_file:   $mapping_file"
  echo "mapping_sha256: $(sha256sum "$mapping_file" | cut -d' ' -f1)"
  echo "repo_commit:    $repo_commit"
} > "$output_dir/provenance.txt"

rm -rf "$work_dir"
echo "Done: $output_dir"
cat "$output_dir/provenance.txt"
