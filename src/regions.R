# =============================================================================
# regions.R - GTAP region set, database and baseline selection
# =============================================================================
#
# The model's trading partners are the regions of the GTAP database it solves
# on. They used to be hardcoded (8 partners + the US) across 00a, 02, 08, 11 and
# helpers; they are now read from a region set (resources/gtap/regions/), chosen
# per scenario in model_params.yaml:
#
#   gtap:
#     database: gtap12a_2023_tbl15   # dir under gtap_config's gtap_database_root
#     region_set: tbl15              # must match the database's regions
#     baseline_dir: resources/gtap_baseline/gtap12a_2023_tbl15
#
# All three are optional. Without them the scenario runs exactly as before:
# region set tbl9, gtap_config's gtap_data_dir, resources/gtap_baseline.
#
# activate_scenario_gtap() sets the active choice once per scenario (run_model,
# calibrate.R); the accessors below read it.
# =============================================================================

library(tidyverse)

REGION_SETS_FILE <- 'resources/gtap/regions/region_sets.yaml'
DEFAULT_REGION_SET <- 'tbl9'
DEFAULT_BASELINE_DIR <- 'resources/gtap_baseline'
N_GTAP_COMMODITIES <- 65

# Guarded so re-sourcing this file (several modules source it) keeps the active setup.
if (!exists('.gtap_setup', inherits = FALSE)) .gtap_setup <- new.env(parent = emptyenv())

#' Load and validate a region set
#'
#' @param name Region set name (a key of region_sets.yaml)
#' @return List: name, regions (tibble), partner_map (path)
read_region_set <- function(name) {
  sets <- yaml::read_yaml(REGION_SETS_FILE)
  if (is.null(sets[[name]])) {
    stop('Unknown region set: ', name, ' (known: ', paste(names(sets), collapse = ', '), ')')
  }
  spec <- sets[[name]]
  regions <- read_csv(spec$regions, show_col_types = FALSE,
                      col_types = cols(.default = col_character(),
                                       gtap_order = col_integer(), etr_order = col_integer(),
                                       gdp_order = col_integer(), shock_order = col_integer()))
  required <- c('region', 'gtap_label', 'gtap_order', 'etr_code', 'etr_order', 'gdp_key',
                'gdp_code', 'gdp_order', 'shock_order', 'label', 'eta_group')
  missing <- setdiff(required, names(regions))
  if (length(missing) > 0) stop('Region set ', name, ' missing column(s): ', paste(missing, collapse = ', '))
  if (sum(regions$region == 'usa') != 1) stop('Region set ', name, ' must have exactly one usa row')
  partners <- filter(regions, region != 'usa')
  if (anyNA(partners[required])) stop('Region set ', name, ': NA in a partner row')
  for (col in c('region', 'etr_code', 'gdp_key', 'gdp_code')) {
    if (anyDuplicated(regions[[col]][!is.na(regions[[col]])])) stop('Region set ', name, ': duplicate ', col)
  }
  if (!file.exists(spec$partner_map)) stop('Region set ', name, ' partner map not found: ', spec$partner_map)
  list(name = name, regions = regions, partner_map = spec$partner_map)
}

#' Set the GTAP setup (region set, database, baseline dir) for a scenario
#'
#' @param scenario Scenario name (reads config/scenarios/<scenario>/model_params.yaml)
#' @return Invisibly, the active setup
activate_scenario_gtap <- function(scenario) {
  params <- yaml::read_yaml(file.path('config', 'scenarios', scenario, 'model_params.yaml'))
  g <- params$gtap
  set_gtap_setup(region_set = g$region_set %||% DEFAULT_REGION_SET,
                 database = g$database,
                 baseline_dir = g$baseline_dir %||% DEFAULT_BASELINE_DIR)
  message(sprintf('  GTAP setup: region set %s | database %s | baselines %s',
                  .gtap_setup$region_set$name, .gtap_setup$database %||% '(gtap_config default)',
                  .gtap_setup$baseline_dir))
  invisible(.gtap_setup)
}

#' Set the GTAP setup directly (tests, tools)
set_gtap_setup <- function(region_set = DEFAULT_REGION_SET, database = NULL,
                           baseline_dir = DEFAULT_BASELINE_DIR) {
  if (!dir.exists(baseline_dir)) stop('GTAP baseline dir not found: ', baseline_dir)
  .gtap_setup$region_set <- read_region_set(region_set)
  .gtap_setup$database <- database
  .gtap_setup$baseline_dir <- baseline_dir
  invisible(.gtap_setup)
}

active_gtap_setup <- function() {
  if (is.null(.gtap_setup$region_set)) set_gtap_setup()
  .gtap_setup
}

# ---- accessors --------------------------------------------------------------

#' All GTAP regions (US included), in the database's REG order
gtap_regions <- function() arrange(active_gtap_setup()$region_set$regions, gtap_order)

#' Partner regions (US excluded), in country-ETR output order
partner_regions <- function() {
  gtap_regions() %>% filter(region != 'usa') %>% arrange(etr_order)
}

#' Census cty_code -> partner map for the active region set
partner_map_path <- function() active_gtap_setup()$region_set$partner_map

#' GTAP database dir name chosen by the scenario, or NULL for gtap_config's default
gtap_database <- function() active_gtap_setup()$database

#' Dir holding viws_baseline.csv, vgdp_baseline.csv and import_baseline_dollars.csv
gtap_baseline_file <- function(file) {
  path <- file.path(active_gtap_setup()$baseline_dir, file)
  if (!file.exists(path)) stop('GTAP baseline file not found: ', path)
  path
}

#' Country-ETR configuration: GTAP column, output suffix (was COUNTRY_CONFIG)
country_config <- function() {
  p <- partner_regions()
  tibble(viws = p$region, etr = p$region, suffix = p$etr_code)
}

#' Region -> shock label (as in the GTAP sets) and the shocks.txt block order
partner_shock_label <- function() {
  p <- partner_regions()
  setNames(p$gtap_label, p$region)
}
partner_order_shocks <- function() arrange(partner_regions(), shock_order)$gtap_label

#' Foreign-GDP output: output key -> GTAP short code, in output order
gdp_region_codes <- function() {
  r <- arrange(gtap_regions(), gdp_order)
  setNames(r$gdp_code, r$gdp_key)
}

#' GTAP region name <-> foreign-GDP short code (were GTAP_TO_ABBR / ABBR_TO_GTAP)
gtap_to_abbr <- function() { r <- gtap_regions(); setNames(r$gdp_code, r$region) }
abbr_to_gtap <- function() { r <- gtap_regions(); setNames(r$region, r$gdp_code) }

#' Region -> eta (noncompliance) group; Korea's own group is applied by cty_code
partner_eta_group <- function() { p <- partner_regions(); setNames(p$eta_group, p$region) }

#' Split a GTAP solution's set-element list (sl4 'stel') into regions and commodities
#'
#' The first set is REG, then COMM. Stops when the solution's regions are not the
#' active region set's, i.e. the scenario's database and region_set disagree.
#'
#' @param stel Character vector from sl4[['stel']]
#' @return List: regions, commodities (as stored in the solution)
split_gtap_stel <- function(stel) {
  expected <- gtap_regions()$region
  n <- length(expected)
  regions <- stel[seq_len(n)]
  if (!identical(tolower(regions), expected) || tolower(stel[n + 1]) != 'pdr') {
    stop('GTAP solution regions (', paste(stel[seq_len(n + 1)], collapse = ', '),
         ') do not match region set ', active_gtap_setup()$region_set$name,
         ' (', paste(expected, collapse = ', '), ')')
  }
  list(regions = regions, commodities = stel[n + seq_len(N_GTAP_COMMODITIES)])
}
