#!/usr/bin/env Rscript
# =============================================================================
# build_import_baseline_dollars.R
#
# Standalone CLI (NOT part of run_model.R). Writes import_baseline_dollars.csv
# (2024 US goods imports, $, by GTAP sector x partner region) for a region set
# that splits countries out of the 9-region set's partners.
#
# The tracked 9-region file (resources/gtap_baseline/import_baseline_dollars.csv)
# is the reference: every partner that exists in both sets keeps its column
# exactly. A split-out partner's column comes from the tracker's HS10 x country
# import weights (via the HS6 -> GTAP crosswalk), and is subtracted from the
# 9-region partner it came from (row or ftrow), so sector totals are unchanged.
# Rebuilt from the same weights, the tracked file matches to 0.08% per cell and
# exactly in total (it is rounded, and one HS6 line has since moved sector).
#
# Usage (from repo root):
#   Rscript build_import_baseline_dollars.R <region_set> <weights_parquet> <output_csv>
#
#   region_set       e.g. tbl15 (resources/gtap/regions/region_sets.yaml)
#   weights_parquet  Tracker bundle weights/import_weights_hs10_country.parquet
#                    for 2024 imports
#   output_csv       Where to write the file
# =============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(arrow)
})

source('src/regions.R')

REFERENCE_FILE <- 'resources/gtap_baseline/import_baseline_dollars.csv'
REFERENCE_PARTNER_MAP <- 'resources/rate_aggregation/2024/country_partner_mapping.csv'
HS6_GTAP_CROSSWALK <- 'resources/rate_aggregation/hs6_gtap_crosswalk.csv'
WEIGHTS_YEAR <- 2024

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3) {
  stop('Usage: Rscript build_import_baseline_dollars.R <region_set> <weights_parquet> <output_csv>')
}
set_gtap_setup(region_set = args[1])
weights_path <- args[2]
output_csv <- args[3]

reference <- read_csv(REFERENCE_FILE, show_col_types = FALSE)
read_map <- function(path) {
  read_csv(path, show_col_types = FALSE, col_types = cols(.default = col_character())) %>%
    select(cty_code, partner)
}
ref_map <- read_map(REFERENCE_PARTNER_MAP)
new_map <- read_map(partner_map_path())

weights <- read_parquet(weights_path)
years <- unique(weights$import_value_year)
if (!identical(as.integer(years), as.integer(WEIGHTS_YEAR))) {
  stop('Expected ', WEIGHTS_YEAR, ' import weights, got: ', paste(years, collapse = ', '))
}
crosswalk <- read_csv(HS6_GTAP_CROSSWALK, show_col_types = FALSE,
                      col_types = cols(.default = col_character())) %>%
  mutate(gtap_code = tolower(gtap_code))  # crosswalk codes are upper case

# Country-level imports by GTAP sector, tagged with old and new partner
weights_gtap <- weights %>%
  mutate(hs6_code = substr(hts10, 1, 6), cty_code = as.character(country)) %>%
  left_join(crosswalk, by = 'hs6_code')
unmapped <- weights_gtap %>% filter(!gtap_code %in% reference$gtap_code)
if (nrow(unmapped) > 0) {
  stop(sprintf('%d HS10 x country rows ($%.1fbn) map to no GTAP goods sector, e.g. HS10 %s',
               nrow(unmapped), sum(unmapped$imports) / 1e9, unmapped$hts10[1]))
}
by_country <- weights_gtap %>%
  group_by(gtap_code, cty_code) %>%
  summarise(imports = sum(imports), .groups = 'drop') %>%
  left_join(rename(ref_map, old_partner = partner), by = 'cty_code') %>%
  left_join(rename(new_map, new_partner = partner), by = 'cty_code') %>%
  mutate(old_partner = coalesce(old_partner, 'row'), new_partner = coalesce(new_partner, 'row'))

moved <- by_country %>% filter(old_partner != new_partner)
bad <- moved %>% filter(!old_partner %in% c('row', 'ftrow'))
if (nrow(bad) > 0) stop('Only row/ftrow countries can be split out; got ', bad$cty_code[1])

split_cols <- moved %>%
  group_by(gtap_code, new_partner, old_partner) %>%
  summarise(imports = sum(imports), .groups = 'drop')

out <- reference
for (p in unique(split_cols$new_partner)) out[[p]] <- 0
for (i in seq_len(nrow(split_cols))) {
  cell <- split_cols[i, ]
  row_idx <- match(cell$gtap_code, out$gtap_code)
  out[[cell$new_partner]][row_idx] <- out[[cell$new_partner]][row_idx] + cell$imports
  out[[cell$old_partner]][row_idx] <- out[[cell$old_partner]][row_idx] - cell$imports
}
if (any(out[-1] < 0)) {
  neg <- which(out[-1] < 0, arr.ind = TRUE)
  stop('Negative residual after the split, e.g. ', out$gtap_code[neg[1, 1]], ' / ', names(out)[-1][neg[1, 2]])
}

partners <- partner_regions()$region
missing <- setdiff(partners, names(out))
if (length(missing) > 0) stop('No import column for partner(s): ', paste(missing, collapse = ', '))
out <- select(out, gtap_code, all_of(partners))
stopifnot(isTRUE(all.equal(rowSums(out[-1]), rowSums(reference[-1]))))

write_csv(out, output_csv)
message(sprintf('Wrote %s: %d sectors x %d partners; total $%.1fbn (reference $%.1fbn)',
                output_csv, nrow(out), length(partners), sum(out[-1]) / 1e9, sum(reference[-1]) / 1e9))
