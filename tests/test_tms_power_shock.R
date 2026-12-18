# Run from the repository root with Rscript tests/test_tms_power_shock.R.
# (read_gtap.R attaches HARr, so the library that holds it must be on .libPaths().)
suppressPackageStartupMessages(library(tidyverse))
source('src/00a_prepare_rate_inputs.R')
source('src/read_gtap.R')

same <- function(x, y) isTRUE(all.equal(x, y, tolerance = 1e-10, check.attributes = FALSE))

# ---- write_shocks: tms is the percent change in the power of the tariff ----
# etr = rate change, level = all-in scenario rate (fractions).
shock_frame <- tribble(
  ~partner, ~gtap_code, ~etr,  ~level,
  'china',  'i_s',       0.10,  0.30,   # 20% -> 30%: 0.10 / 1.20 = 8.3
  'china',  'ele',       0.10,  0.10,   #  0% -> 10%: 10.0
  'canada', 'i_s',      -0.10,  0.20,   # 30% -> 20%: -0.10 / 1.30 = -7.7
  'mexico', 'ele',       0.00,  0.05    # no change: no shock line
)
shocks_path <- tempfile(fileext = '.txt')
write_shocks(shock_frame, shocks_path)
shock_lines <- read_lines(shocks_path)
shock_lines <- shock_lines[shock_lines != '']
stopifnot(setequal(shock_lines, c(
  'Shock tms("i_s","China","USA") = 8.3;',
  'Shock tms("ele","China","USA") = 10.0;',
  'Shock tms("i_s","Canada","USA") = -7.7;'
)))
no_level <- tryCatch(write_shocks(select(shock_frame, -level), shocks_path),
                     error = function(e) conditionMessage(e))
stopifnot(grepl('level', no_level))

# ---- rebase_mtax_etr_increase: recover the rate change GTAP was asked for ----
# GTAP's own base tariff (gtap_base) differs from the tracker baseline; the
# shock is applied to GTAP's power, so its revenue records the wrong rate change.
flows <- tribble(
  ~partner, ~gtap_code, ~imports_baseline, ~imports_scenario, ~gtap_base, ~tracker_base, ~delta,
  'china',  'i_s',      100,               60,                0.03,       0.20,          0.10,
  'canada', 'i_s',      200,               210,               0.00,       0.30,         -0.10,
  'mexico', 'ele',      300,               310,               0.01,       0.05,          0.00,
  'china',  'ofi',      50,                50,                0.00,       NA,            0.00,  # services
  'uk',     'ele',      0,                 0,                 0.00,       0.02,          0.00   # no trade
) %>%
  mutate(
    power_change = coalesce(delta / (1 + tracker_base), 0),
    mtax_baseline = imports_baseline * gtap_base,
    mtax_scenario = imports_scenario * ((1 + gtap_base) * (1 + power_change) - 1)
  )
mtax_data <- list(
  flows = select(flows, partner, gtap_code, mtax_baseline, imports_baseline,
                 mtax_scenario, imports_scenario),
  mtax_baseline = sum(flows$mtax_baseline), imports_baseline = sum(flows$imports_baseline),
  mtax_scenario = sum(flows$mtax_scenario), imports_scenario = sum(flows$imports_scenario)
)
mtax_data$etr_baseline <- mtax_data$mtax_baseline / mtax_data$imports_baseline
mtax_data$etr_scenario <- mtax_data$mtax_scenario / mtax_data$imports_scenario
mtax_data$etr_increase <- mtax_data$etr_scenario - mtax_data$etr_baseline
baseline_levels <- tribble(
  ~gtap_code, ~china, ~canada, ~mexico, ~uk,
  'i_s',      20,     30,      0,       0,
  'ele',      0,      0,       5,       2
)

rebased <- rebase_mtax_etr_increase(mtax_data, baseline_levels)
expected_scenario <- sum(flows$imports_scenario * (flows$gtap_base + flows$delta)) /
  sum(flows$imports_scenario)
stopifnot(same(rebased$etr_scenario, expected_scenario),
          same(rebased$etr_increase, expected_scenario - mtax_data$etr_baseline),
          same(rebased$etr_increase_gtap_base, mtax_data$etr_increase),
          !same(rebased$etr_increase, mtax_data$etr_increase))

# A shocked flow with no tracker baseline rate cannot be restated.
missing_base <- tryCatch(rebase_mtax_etr_increase(mtax_data, filter(baseline_levels, gtap_code != 'i_s')),
                         error = function(e) conditionMessage(e))
stopifnot(grepl('no tracker baseline rate', missing_base))

message('PASS: tms shocks in power-of-tariff units; revenue rate restated on the tracker baseline')
