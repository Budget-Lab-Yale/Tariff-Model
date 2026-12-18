#!/usr/bin/env Rscript
# =============================================================================
# build_retaliation_shocks.R
#
# Standalone CLI (NOT part of run_model.R). Builds a scenario's GTAP retaliation
# shock file, config/scenarios/<scenario>/retaliation/shocks.txt, from:
#
#   1. The WTO-IMF Tariff Tracker "tariff actions" GTAP-sector downloads in
#      resources/retaliation/*_gtap.csv. Each file is one reporter's
#      trade-weighted tariff change (percentage points, 2024 import weights,
#      measured from the 2025-01-01 applied rate) on each partner by GTAP
#      sector, at each date the rate changed. We keep partner = USA and take
#      the latest row on or before the as-of date.
#
#   2. Canadian overrides built from the legal schedules, because the WTO file
#      (a) wrongly zeroes the steel and aluminum surtax on 2025-09-01 -- the
#      Order in Council only de-scoped non-metal goods, the metals stayed at
#      25 percent (see docs/canada_retaliation_2026-09/) -- and (b) does not
#      yet contain the two 2026-09-08 orders (P.C. 2026-0785 and 2026-0786).
#      Schedules are in resources/retaliation/canada/; rates are weighted to
#      GTAP sectors with Canada's HS6 imports from the US (Global Tariff
#      Database, 2017 values -- the only export-side weights on hand).
#
# Exclusions, by design:
#   - Mexico: the WTO file shows a 150-point rise on sugar from 2025-11-11. That
#     is Mexico's general (MFN) tariff increase on non-FTA partners; US goods
#     keep USMCA preference, and Mexico has no retaliation in force.
#   - India: retaliation is a small residual and India is not a partner region
#     in the model's GTAP aggregation (it sits inside ROW).
#
# Units: percentage points, written straight into GTAP's tms shock. KNOWN
# LIMITATION: tms is the percent change in the power of the tariff (1 + rate),
# so these should be divided by 1 + the partner's 2025-01-01 tariff on US goods,
# as 00a_prepare_rate_inputs.R now does for the US shocks. The WTO-IMF files
# carry changes only, not levels, so that conversion is not yet possible. Until
# it is, run_gtap() caps negative shocks so GTAP's tariff cannot fall below zero
# (cap_retaliation_shocks() in src/00b_run_gtap.R).
#
# Usage (from repo root):
#   Rscript build_retaliation_shocks.R <scenario> [--as-of YYYY-MM-DD]
#
# --as-of defaults to the scenario's gtap_reference_date. Writes shocks.txt plus
# retaliation_by_sector.csv (the numbers and their sources) beside it.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(purrr)
  library(stringr)
  library(tidyr)
})

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) stop('Usage: Rscript build_retaliation_shocks.R <scenario> [--as-of YYYY-MM-DD]')
scenario <- args[1]
as_of <- NULL
if (length(args) >= 3 && args[2] == '--as-of') as_of <- as.Date(args[3])

scenario_dir <- file.path('config', 'scenarios', scenario)
params <- yaml::read_yaml(file.path(scenario_dir, 'model_params.yaml'))
if (is.null(as_of)) as_of <- as.Date(params$gtap_reference_date)
message('Scenario: ', scenario, '  as-of date: ', as_of)

# Model partner regions that can carry a retaliation shock, keyed by the WTO
# reporter code. Mexico is read and then dropped (see header).
REPORTER_TO_PARTNER <- c(can = 'Canada', chn = 'China', eun = 'EU', gbr = 'UK',
                         mex = 'Mexico')
DROP_PARTNERS <- c('Mexico')

SECTOR_ORDER <- c(
  'pdr', 'wht', 'gro', 'v_f', 'osd', 'c_b', 'pfb', 'ocr', 'ctl', 'oap',
  'rmk', 'wol', 'frs', 'fsh', 'coa', 'oil', 'gas', 'oxt', 'cmt', 'omt',
  'vol', 'mil', 'pcr', 'sgr', 'ofd', 'b_t', 'tex', 'wap', 'lea', 'lum',
  'ppp', 'p_c', 'chm', 'bph', 'rpp', 'nmm', 'i_s', 'nfm', 'fmp', 'ele',
  'eeq', 'ome', 'mvh', 'otn', 'omf', 'ely', 'gdt', 'wtr', 'cns'
)

# ---- 1. WTO-IMF tracker: latest change on or before as_of, partner = USA ----
wto_files <- list.files('resources/retaliation', pattern = '_gtap\\.csv$', full.names = TRUE)
if (length(wto_files) == 0) stop('No WTO-IMF *_gtap.csv files in resources/retaliation/')

wto <- map_dfr(wto_files, read_csv, show_col_types = FALSE,
               col_types = cols(date = col_date(), .default = col_guess())) %>%
  filter(gtap160 == 'usa', reporter_code %in% names(REPORTER_TO_PARTNER)) %>%
  mutate(partner = REPORTER_TO_PARTNER[reporter_code]) %>%
  filter(date <= as_of) %>%
  group_by(partner, gtap) %>%
  slice_max(date, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(partner, gtap_code = gtap, wto_date = date, wto_points = tw_rate_delta)

latest_by_partner <- wto %>% group_by(partner) %>% summarise(latest = max(wto_date), .groups = 'drop')
message('WTO-IMF latest change dates used:')
print(as.data.frame(latest_by_partner), row.names = FALSE)

# ---- 2. Canada overrides from the legal schedules --------------------------
xwalk <- read_csv('resources/rate_aggregation/hs6_gtap_crosswalk.csv', show_col_types = FALSE,
                  col_types = cols(.default = col_character())) %>%
  transmute(hs6 = hs6_code, gtap_code = str_to_lower(gtap_code))

can_w <- read_csv('resources/retaliation/canada/can_imports_from_usa_hs6_2017.csv',
                  show_col_types = FALSE, col_types = cols(hs6 = col_character())) %>%
  rename(w = imports_from_usa_2017_kusd) %>%
  filter(w > 0)

item_to_hs6 <- function(item) str_replace_all(item, '\\.', '') %>% str_sub(1, 6)

# The 2026-09-08 order (P.C. 2026-0785): three tiers, 349 items.
new_order <- read_csv('resources/retaliation/canada/us_surtax_order_2026_schedules.csv',
                      show_col_types = FALSE, col_types = cols(.default = col_character())) %>%
  filter(hs_chapter != '98', hs_chapter != '99') %>%
  transmute(hs6 = item_to_hs6(canadian_tariff_item),
            rate_new = as.numeric(surtax_rate_percent))

# Steel and aluminum after P.C. 2026-0786: most lines 50, a few household lines 25.
metals <- read_csv('resources/retaliation/canada/us_surtax_steel_aluminum_2026_schedules.csv',
                   show_col_types = FALSE, col_types = cols(.default = col_character())) %>%
  transmute(hs6 = item_to_hs6(canadian_tariff_item),
            rate_metal = as.numeric(surtax_rate_percent))

# Where several 8-digit items share an HS6 we have no sub-HS6 weights, so take
# the simple mean of item rates within the HS6. Where an HS6 is in both orders,
# the surtaxes do not stack: take the higher.
can_hs6 <- full_join(
  new_order %>% group_by(hs6) %>% summarise(rate_new = mean(rate_new), .groups = 'drop'),
  metals    %>% group_by(hs6) %>% summarise(rate_metal = mean(rate_metal), .groups = 'drop'),
  by = 'hs6') %>%
  mutate(rate = pmax(rate_new, rate_metal, na.rm = TRUE))

unmatched_xw <- setdiff(can_hs6$hs6, xwalk$hs6)
unmatched_w  <- setdiff(can_hs6$hs6, can_w$hs6)
message(sprintf('Canada schedules: %d HS6 codes; %d not in GTAP crosswalk; %d with no 2017 trade weight',
                nrow(can_hs6), length(unmatched_xw), length(unmatched_w)))
if (length(unmatched_xw) > 0) message('  not in crosswalk: ', paste(unmatched_xw, collapse = ' '))

# Sector average = sum(w * rate) / sum(w) over ALL HS6 in the sector with
# Canada-from-US trade, so lines the orders do not touch pull the average down.
can_sector <- can_w %>%
  inner_join(xwalk, by = 'hs6') %>%
  left_join(can_hs6 %>% select(hs6, rate), by = 'hs6') %>%
  mutate(rate = replace_na(rate, 0)) %>%
  group_by(gtap_code) %>%
  summarise(canada_schedule_points = sum(w * rate) / sum(w),
            covered_share = sum(w[rate > 0]) / sum(w), .groups = 'drop') %>%
  filter(canada_schedule_points > 0)

# The WTO Canada series is kept only for autos (mvh), where the 25 percent
# vehicle surtax has run unchanged since 2025-04-09 and the WTO figure already
# reflects the CUSMA-content reduction. Everything else for Canada comes from
# the schedules above.
canada <- wto %>%
  filter(partner == 'Canada') %>%
  mutate(wto_points = if_else(gtap_code == 'mvh', wto_points, 0)) %>%
  full_join(can_sector, by = 'gtap_code') %>%
  mutate(partner = 'Canada',
         wto_points = replace_na(wto_points, 0),
         canada_schedule_points = replace_na(canada_schedule_points, 0),
         points = wto_points + canada_schedule_points,
         source = case_when(
           canada_schedule_points > 0 & wto_points > 0 ~ 'Canada schedules + WTO-IMF (autos)',
           canada_schedule_points > 0 ~ 'Canada legal schedules (P.C. 2026-0785 / 2026-0786)',
           wto_points != 0 ~ 'WTO-IMF tracker (autos surtax, unchanged since 2025-04-09)',
           TRUE ~ 'none'))

others <- wto %>%
  filter(partner != 'Canada') %>%
  mutate(points = wto_points, canada_schedule_points = NA_real_, covered_share = NA_real_,
         source = 'WTO-IMF tracker')

result <- bind_rows(canada, others) %>%
  filter(gtap_code %in% SECTOR_ORDER) %>%
  mutate(dropped = partner %in% DROP_PARTNERS) %>%
  arrange(match(partner, c('China', 'Canada', 'EU', 'UK', 'Mexico')),
          match(gtap_code, SECTOR_ORDER))

# ---- 3. Write outputs ---------------------------------------------------------
out_dir <- file.path(scenario_dir, 'retaliation')
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

write_csv(result %>% select(partner, gtap_code, points, wto_points, wto_date,
                            canada_schedule_points, covered_share, source, dropped),
          file.path(out_dir, 'retaliation_by_sector.csv'))

active <- result %>% filter(!dropped, abs(points) >= 0.05)

header <- c(
  '# Retaliation shocks: tariffs imposed by trading partners on US exports.',
  sprintf('# Generated by build_retaliation_shocks.R on %s for scenario %s, as of %s.',
          Sys.Date(), scenario, as_of),
  '# Units: percentage-point change in the partner tariff on US goods since',
  '# 2025-01-01, trade-weighted to GTAP sectors, written straight into tms.',
  '# run_gtap() caps negative values at GTAP\'s zero-tariff bound. See',
  '# retaliation_by_sector.csv for sources.',
  '# Sources: WTO-IMF Tariff Tracker GTAP-sector files (resources/retaliation/);',
  '# Canada from the legal schedules (resources/retaliation/canada/). Mexico',
  '# excluded (MFN change, not retaliation). India not a model partner region.',
  '')
lines <- header
for (p in unique(active$partner)) {
  sub <- active %>% filter(partner == p)
  lines <- c(lines, sprintf('# %s (%d sectors)', p, nrow(sub)),
             sprintf('Shock tms("%s","USA","%s") = %.2f;', sub$gtap_code, p, sub$points),
             '')
}
write_lines(lines, file.path(out_dir, 'shocks.txt'))

message(sprintf('\nWrote %d shock lines to %s', nrow(active), file.path(out_dir, 'shocks.txt')))
message('Summary by partner (mean and max points over nonzero sectors):')
print(as.data.frame(active %>% group_by(partner) %>%
  summarise(n = n(), mean = round(mean(points), 1), max = round(max(points), 1), .groups = 'drop')),
  row.names = FALSE)
message('\nCanada by sector:')
print(as.data.frame(active %>% filter(partner == 'Canada') %>%
  transmute(gtap_code, points = round(points, 1), covered_share = round(covered_share, 2), source)),
  row.names = FALSE)
if (any(result$dropped)) {
  message('\nDropped (not retaliation): ')
  print(as.data.frame(result %>% filter(dropped, abs(points) > 0.05) %>% select(partner, gtap_code, points)),
        row.names = FALSE)
}
