# Run from the repository root with Rscript tests/test_retaliation_shock_cap.R.
suppressPackageStartupMessages(library(tidyverse))
source('src/00b_run_gtap.R')

gtap_base_tariffs <- tribble(
  ~gtap_code, ~partner, ~gtap_base_rate,
  'cmt',      'uk',     0.25,     # bound: -100 * 0.25 / 1.25 = -20
  'wap',      'eu',     0.10,     # bound: -9.09, written as -9.09 (rounded toward zero)
  'c_b',      'eu',     0.00,     # no tariff to cut: bound 0, line dropped
  'i_s',      'canada', 0.00,
  'b_t',      'uk',     0.05      # bound: -4.76
)
retaliation_lines <- c(
  'shock tms("cmt","usa","uk") = -57.30;',    # capped
  'shock tms("wap","usa","eu") = -10.84;',    # capped
  'shock tms("c_b","usa","eu") = -2.65;',     # capped to zero -> dropped
  'shock tms("i_s","usa","canada") = 46.25;', # increases are never touched
  'shock tms("b_t","usa","uk") = -3.00;'      # cut inside the bound: unchanged
)
capped <- cap_retaliation_shocks(retaliation_lines, gtap_base_tariffs)
stopifnot(identical(capped, c(
  'shock tms("cmt","usa","uk") = -20.00;',
  'shock tms("wap","usa","eu") = -9.09;',
  'shock tms("i_s","usa","canada") = 46.25;',
  'shock tms("b_t","usa","uk") = -3.00;'
)))
# The written value never takes the tariff below zero.
stopifnot((1 + 0.10) * (1 - 9.09 / 100) - 1 >= 0)

unknown_flow <- tryCatch(cap_retaliation_shocks('shock tms("cmt","usa","japan") = -1.00;', gtap_base_tariffs),
                         error = function(e) conditionMessage(e))
bad_line <- tryCatch(cap_retaliation_shocks('shock tm("cmt","uk") = -1.00;', gtap_base_tariffs),
                     error = function(e) conditionMessage(e))
stopifnot(grepl('not in the GTAP base data', unknown_flow), grepl('Unrecognised', bad_line))

message('PASS: negative retaliation shocks capped at the zero-tariff bound')
