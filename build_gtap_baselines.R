#!/usr/bin/env Rscript
# =============================================================================
# build_gtap_baselines.R
#
# Standalone CLI (NOT part of run_model.R). Regenerates the two GTAP baseline
# resources the model reads, from the pre-simulation values of any GTAP
# solution run on the database in question:
#
#   viws_baseline.csv  US imports by commodity x source region ($M, CIF;
#                      .slc header 0028, VALIMPORTS): 3 significant figures,
#                      at most 3 decimals, never fewer than all integer digits
#   vgdp_baseline.csv  GDP by region ($M; .slc header 0161), rounded to $1M
#
# Rounding (half up) reproduces the tracked GTAP 11 files exactly from the
# production solution.
#
# Pre-simulation values depend only on the database, not the shocks, so any
# solution on that database will do. Run it after building a new database
# (build_gtap_database.sh) and solving one scenario on it.
#
# Usage (from repo root):
#   Rscript build_gtap_baselines.R <solution_prefix> <output_dir> [region_set]
#
#   solution_prefix  Path to the solution without extension; <prefix>.slc and
#                    <prefix>.sl4 must exist, e.g.
#                    output/tracker_actual_2026-06-25/gtap/tracker_actual_2026-06-25
#   output_dir       Where to write the two CSVs. Use resources/gtap_baseline
#                    only when switching the model's database.
#   region_set       GTAP region set of the database (default tbl9; see
#                    resources/gtap/regions/region_sets.yaml).
# =============================================================================

suppressPackageStartupMessages({
  library(HARr)
  library(tidyverse)
})

source('src/read_gtap.R')
source('src/regions.R')

VIWS_SIGNIF_DIGITS <- 3
VIWS_MAX_DECIMALS <- 3
args <- commandArgs(trailingOnly = TRUE)
if (!length(args) %in% c(2, 3)) {
  stop('Usage: Rscript build_gtap_baselines.R <solution_prefix> <output_dir> [region_set]')
}
solution_prefix <- args[1]
output_dir <- args[2]
set_gtap_setup(region_set = if (length(args) == 3) args[3] else DEFAULT_REGION_SET)

slc_path <- paste0(solution_prefix, '.slc')
sl4_path <- paste0(solution_prefix, '.sl4')
for (path in c(slc_path, sl4_path)) {
  if (!file.exists(path)) stop('GTAP solution file not found: ', path)
}
if (!dir.exists(output_dir)) stop('Output directory not found: ', output_dir)

# Round half up to `digits` decimals (base round() is half-to-even)
round_half_up <- function(x, digits = 0) floor(x * 10^digits + 0.5) / 10^digits

# Significant figures with a cap on decimals and no rounding of integer digits
round_viws <- function(x) {
  digits <- pmin(VIWS_MAX_DECIMALS, pmax(0, VIWS_SIGNIF_DIGITS - 1 - floor(log10(abs(x)))))
  round_half_up(x, digits)
}

slc <- read_har(slc_path)
stel <- read_har(sl4_path)[['stel']]
if (is.null(stel)) stop('.sl4 file has no stel set-element header: ', sl4_path)

# Same element layout read_gtap_full() relies on: regions, then commodities
gtap_sets <- split_gtap_stel(stel)
regions <- tolower(gtap_sets$regions)
commodities <- tolower(gtap_sets$commodities)
if (regions[1] != 'usa') stop('Expected usa as the first region, got ', regions[1])

viws <- extract_viws(slc, regions, commodities, target_region = 1,
                     viws_header = GTAP_SLC_HEADERS$viws_baseline)
vgdp <- extract_vgdp(slc, regions)
if (anyNA(viws) || anyNA(vgdp)) stop('Missing values in the GTAP baseline headers')

viws_baseline <- as_tibble(round_viws(viws), rownames = 'commodity')
vgdp_baseline <- tibble(region = regions, vgdp = round_half_up(vgdp))

write_csv(viws_baseline, file.path(output_dir, 'viws_baseline.csv'))
write_csv(vgdp_baseline, file.path(output_dir, 'vgdp_baseline.csv'))
message('Wrote viws_baseline.csv and vgdp_baseline.csv to ', output_dir)
