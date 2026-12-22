# ============================================================================
# 00b_run_gtap.R
#
# Run GTAP model for a scenario
# ============================================================================

source('src/regions.R')

#' Load global GTAP configuration
#'
#' Loads GTAP paths from config/gtap_config.yaml. When the active scenario names a
#' GTAP database (model_params gtap.database; see src/regions.R), gtap_data_dir is
#' that directory under gtap_config's gtap_database_root.
#'
#' @return List with GTAP configuration
load_gtap_config <- function() {
  config_file <- 'config/gtap_config.yaml'

  if (!file.exists(config_file)) {
    stop(
      'GTAP configuration file not found: ', config_file, '\n',
      'Please create this file with your GTAP installation paths.\n',
      'See README.md for setup instructions.'
    )
  }

  config <- yaml::read_yaml(config_file)

  # Normalize paths (convert backslashes to forward slashes)
  config$gtap_executable <- str_replace_all(config$gtap_executable, '\\\\', '/')

config$gtap_work_dir <- str_replace_all(config$gtap_work_dir, '\\\\', '/')
  config$gtap_data_dir <- str_replace_all(config$gtap_data_dir, '\\\\', '/')
  config$gtap_aux_dir <- str_replace_all(config$gtap_aux_dir, '\\\\', '/')
  config$sltoht_executable <- str_replace_all(config$sltoht_executable, '\\\\', '/')

  database <- gtap_database()
  if (!is.null(database)) {
    if (is.null(config$gtap_database_root)) {
      stop('Scenario names GTAP database "', database, '" but ', config_file,
           ' has no gtap_database_root')
    }
    config$gtap_data_dir <- file.path(config$gtap_database_root, database)
  }

  return(config)
}


#' Check GTAP availability and prompt user if not found
#'
#' Validates that all required GTAP components are installed and accessible.
#' If components are missing, provides helpful error messages with setup instructions.
#'
#' @param gtap_config GTAP configuration from load_gtap_config()
#' @return TRUE if all checks pass, otherwise stops with error
check_gtap_availability <- function(gtap_config = NULL) {

  if (is.null(gtap_config)) {
    gtap_config <- tryCatch(
      load_gtap_config(),
      error = function(e) {
        message('\n', strrep('=', 60))
        message('GTAP CONFIGURATION REQUIRED')
        message(strrep('=', 60))
        message('\nGTAP is not configured. Please follow these steps:\n')
        message('1. Copy config/gtap_config.yaml.example to config/gtap_config.yaml')
        message('2. Edit config/gtap_config.yaml with your GTAP installation paths')
        message('3. Re-run the model\n')
        message('Required GTAP components:')
        message('  - RunGTAP (gtapv7.exe) from https://www.gtap.agecon.purdue.edu/')
        message('  - GEMPACK (sltoht.exe) from https://www.copsmodels.com/gempack.htm')
        message('  - GTAP database files (sets.har, basedata.har, default.prm)\n')
        message(strrep('=', 60))
        stop('GTAP configuration missing. See above for setup instructions.')
      }
    )
  }

  issues <- list()

  # Check GTAP executable
if (!file.exists(gtap_config$gtap_executable)) {
    issues <- c(issues, paste0(
      'GTAP executable not found: ', gtap_config$gtap_executable, '\n',
      '  -> Install RunGTAP from https://www.gtap.agecon.purdue.edu/'
    ))
  }

  # Check GTAP work directory
  if (!dir.exists(gtap_config$gtap_work_dir)) {
    issues <- c(issues, paste0(
      'GTAP work directory not found: ', gtap_config$gtap_work_dir, '\n',
      '  -> This should be created during RunGTAP installation'
    ))
  }

  # Check GTAP data directory and required files
  if (!dir.exists(gtap_config$gtap_data_dir)) {
    issues <- c(issues, paste0(
      'GTAP data directory not found: ', gtap_config$gtap_data_dir, '\n',
      '  -> This should contain sets.har, basedata.har, default.prm'
    ))
  } else {
    required_files <- c('sets.har', 'basedata.har', 'default.prm')
    for (f in required_files) {
      fpath <- file.path(gtap_config$gtap_data_dir, f)
      if (!file.exists(fpath)) {
        issues <- c(issues, paste0('Required GTAP file not found: ', fpath))
      }
    }
  }

  # Check sltoht executable
  if (!file.exists(gtap_config$sltoht_executable)) {
    issues <- c(issues, paste0(
      'sltoht executable not found: ', gtap_config$sltoht_executable, '\n',
      '  -> Install GEMPACK from https://www.copsmodels.com/gempack.htm'
    ))
  }

  # Report issues
  if (length(issues) > 0) {
    message('\n', strrep('=', 60))
    message('GTAP SETUP ISSUES DETECTED')
    message(strrep('=', 60), '\n')

    for (issue in issues) {
      message('- ', issue, '\n')
    }

    message('\nPlease update config/gtap_config.yaml with correct paths.')
    message('See README.md section "GTAP Setup" for detailed instructions.\n')
    message(strrep('=', 60))

    stop('GTAP setup incomplete. See above for details.')
  }

  message('  GTAP configuration validated')
  return(TRUE)
}


#' Read GTAP's base-data tariff rates on US exports
#'
#' @param gtap_data_dir Directory holding basedata.har
#' @return Tibble: gtap_code, partner (destination region), gtap_base_rate
#'   (fraction; VMSB / VCIF - 1, and 0 where the base data has no trade)
read_gtap_base_tariffs_on_us_exports <- function(gtap_data_dir) {
  basedata <- HARr::read_har(file.path(gtap_data_dir, 'basedata.har'))
  if (is.null(basedata$vmsb) || is.null(basedata$vcif)) {
    stop('basedata.har is missing the vmsb / vcif headers')
  }
  vmsb <- basedata$vmsb[, 'usa', ]
  vcif <- basedata$vcif[, 'usa', ]
  expand_grid(partner = colnames(vcif), gtap_code = rownames(vcif)) %>%
    mutate(gtap_base_rate = if_else(as.vector(vcif) > 0,
                                    as.vector(vmsb) / as.vector(vcif) - 1, 0))
}

#' Cap negative retaliation shocks at GTAP's zero-tariff bound
#'
#' Interim safeguard. Retaliation shocks are still percentage-point changes
#' measured from the partner's 2025-01-01 tariff, while GTAP applies them to the
#' power of its own (2017) base tariff. A cut larger than GTAP's base tariff
#' turns it into an import subsidy (UK beef: 24.6% -> -46.8%, US exports up
#' 500-fold). Until the shocks are restated with partners' 2025-01-01 levels,
#' no shock may take GTAP's tariff on US goods below zero:
#'   shock >= -100 * g0 / (1 + g0).
#'
#' @param retaliation_lines Lowercased 'shock tms("c","usa","d") = x;' lines
#' @param gtap_base_tariffs Output of read_gtap_base_tariffs_on_us_exports()
#' @return The lines with capped values; lines capped to zero are dropped
cap_retaliation_shocks <- function(retaliation_lines, gtap_base_tariffs) {

  parsed <- str_match(retaliation_lines,
                      '^shock tms\\("(\\w+)","usa","(\\w+)"\\) = (-?[0-9.]+);$')
  if (anyNA(parsed[, 1])) {
    stop('Unrecognised retaliation shock line: ', retaliation_lines[is.na(parsed[, 1])][1])
  }
  shocks <- tibble(gtap_code = parsed[, 2], partner = parsed[, 3],
                   shock = as.numeric(parsed[, 4])) %>%
    left_join(gtap_base_tariffs, by = c('gtap_code', 'partner'))
  if (anyNA(shocks$gtap_base_rate)) {
    missing <- filter(shocks, is.na(gtap_base_rate))
    stop(sprintf('Retaliation shock on a flow not in the GTAP base data: %s to %s',
                 missing$gtap_code[1], missing$partner[1]))
  }

  # Round the bound toward zero so the written value never crosses it.
  shocks <- shocks %>%
    mutate(zero_tariff_bound = ceiling(-100 * gtap_base_rate / (1 + gtap_base_rate) * 100) / 100,
           capped = shock < zero_tariff_bound,
           shock_sent = if_else(capped, zero_tariff_bound, shock) + 0)  # + 0: no negative zero

  if (any(shocks$capped)) {
    message(sprintf('  Capped %d negative retaliation shock(s) at GTAP\'s zero-tariff bound:',
                    sum(shocks$capped)))
    shocks %>% filter(capped) %>%
      pwalk(function(gtap_code, partner, shock, gtap_base_rate, shock_sent, ...) {
        message(sprintf('    %s to %s: %.2f -> %.2f (GTAP base tariff %.2f%%)',
                        gtap_code, partner, shock, shock_sent, 100 * gtap_base_rate))
      })
  }

  shocks %>%
    filter(shock_sent != 0) %>%
    transmute(line = sprintf('shock tms("%s","usa","%s") = %.2f;', gtap_code, partner, shock_sent)) %>%
    pull(line)
}

#' Run GTAP model for a scenario
#'
#' Generates a CMF file from template + shocks and executes gtapv7.exe
#'
#' @param scenario Name of the scenario
#' @param include_retaliation Include retaliation shocks (default: TRUE)
#' @param shocks_file_override Path to a specific shocks.txt to use, bypassing
#'   the flat/reference-date selection logic. Used by the trade-weights driver
#'   to run GTAP for an arbitrary historical date. (default: NULL)
#' @param output_subdir Output directory for the GTAP solution, relative to repo
#'   root. (default: NULL -> 'output/{scenario}/gtap')
#' @param solution_name Base name for the solution files (.cmf/.sl4/.slc/.sol).
#'   (default: NULL -> scenario)
#' @return List with paths to solution files and exit code
run_gtap <- function(scenario, include_retaliation = TRUE,
                     shocks_file_override = NULL, output_subdir = NULL,
                     solution_name = NULL) {

  # Load global GTAP configuration
  gtap_config <- load_gtap_config()

  # Validate GTAP installation
  check_gtap_availability(gtap_config)

  # Paths
  scenario_dir <- file.path('config', 'scenarios', scenario)
  output_dir <- if (is.null(output_subdir)) file.path(run_scenario_dir(scenario), 'gtap') else output_subdir
  solution_name <- solution_name %||% scenario
  template_file <- 'resources/gtap/cmf_template.cmf'
  retaliation_file <- file.path(scenario_dir, 'retaliation', 'shocks.txt')

  # Step 0a writes the shocks source to rate_inputs/. Explicit overrides bypass
  # this selection.
  params_check <- yaml::read_yaml(file.path(scenario_dir, 'model_params.yaml'))
  if (is.null(params_check$rate_panel)) {
    stop('model_params.yaml must have a rate_panel block')
  }
  if (!is.null(shocks_file_override)) {
    shocks_file <- shocks_file_override
    if (!file.exists(shocks_file)) {
      stop('Override shocks file not found: ', shocks_file)
    }
  } else {
    # A normal model run reads the flat shocks from this run's rate_inputs dir.
    rates_dir <- file.path(run_scenario_dir(scenario), 'rate_inputs')
    flat_shocks <- file.path(rates_dir, 'shocks.txt')
    if (file.exists(flat_shocks)) {
      shocks_file <- flat_shocks
    } else {
      stop('No shocks.txt found in: ', rates_dir)
    }
  }

  # Load scenario-specific params (for retaliation flag override)
  params <- yaml::read_yaml(file.path(scenario_dir, 'model_params.yaml'))

  # Use global config for GTAP paths
  gtap_exe <- gtap_config$gtap_executable
  gtap_work <- gtap_config$gtap_work_dir
  gtap_data <- gtap_config$gtap_data_dir
  gtap_aux <- gtap_config$gtap_aux_dir
  sltoht_exe <- gtap_config$sltoht_executable

  # Create output directory
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

  # Build CMF file
  # Use forward slashes for GEMPACK compatibility. Absolutize via the (already
  # created) output_dir: normalizePath() leaves a non-existent leaf path relative
  # on Linux (it only absolutizes it on Windows), which breaks GEMPACK's Solution
  # file create when it runs from gtap_work_dir.
  solution_path <- file.path(normalizePath(output_dir, mustWork = TRUE), solution_name)
  solution_path <- str_replace_all(solution_path, '\\\\', '/')

  # Replace all placeholders in CMF template
  cmf <- read_file(template_file) %>%
    str_replace(fixed('{{SOLUTION_FILE}}'), solution_path) %>%
    str_replace(fixed('{{SCENARIO_NAME}}'), solution_name) %>%
    str_replace(fixed('{{GTAP_AUX_DIR}}'), gtap_aux) %>%
    str_replace_all(fixed('{{GTAP_DATA_DIR}}'), gtap_data)

  # Read and transform shocks (lowercase for GEMPACK)
  tariff_shocks <- read_lines(shocks_file) %>%
    str_subset('^\\s*$', negate = TRUE) %>%
    str_to_lower()

  # Optionally add retaliation
  if (include_retaliation && file.exists(retaliation_file)) {
    retaliation <- read_lines(retaliation_file) %>%
      str_subset('^[^#]') %>%
      str_subset('^\\s*$', negate = TRUE) %>%
      str_to_lower() %>%
      cap_retaliation_shocks(read_gtap_base_tariffs_on_us_exports(gtap_data))
    tariff_shocks <- c(tariff_shocks, retaliation)
    message('  Including retaliation shocks')
  }

  # Write CMF (use absolute path for GTAP)
  cmf_path <- file.path(output_dir, paste0(solution_name, '.cmf'))
  write_lines(c(cmf, tariff_shocks), cmf_path)
  cmf_path <- normalizePath(cmf_path)
  message('  CMF written: ', cmf_path)

  # Resolve paths that are relative to repo root before changing directories
  map_file <- params$gtap$map_file %||% 'resources/gtap/tariff_model.map'
  map_file_abs <- normalizePath(map_file, mustWork = TRUE)
  output_dir_abs <- normalizePath(output_dir, mustWork = TRUE)

  # Run GTAP from a PER-RUN isolated work dir. GEMPACK writes scratch files
  # (gpxx*.log, gdata.upd, SUMMARY.har, *.cdk, ...) into the cwd with FIXED names,
  # so two GTAP processes sharing one work dir clobber each other's intermediates —
  # which surfaces as bogus "Failed Reusing pivots" / "set_header_data" fatal errors
  # rather than a clean message. Key the dir by solution name + PID so concurrent
  # Slurm jobs and same-session multi-solves each get their own cwd. Cleaned up on
  # exit (the solution files are written to output_dir via absolute paths).
  message('  Running GTAP...')
  run_work_dir <- file.path(gtap_work, paste0(solution_name, '_', Sys.getpid()))
  dir.create(run_work_dir, recursive = TRUE, showWarnings = FALSE)
  old_wd <- getwd()
  setwd(run_work_dir)
  on.exit({ setwd(old_wd); unlink(run_work_dir, recursive = TRUE) }, add = TRUE)

  result <- system2(
    gtap_exe,
    args = c('-cmf', cmf_path),
    stdout = TRUE,
    stderr = TRUE
  )

  # Check exit code
  exit_code <- attr(result, 'status') %||% 0
  if (exit_code != 0) {
    message('GTAP output:')
    message(paste(result, collapse = '\n'))
    stop('GTAP failed with exit code ', exit_code)
  }

  # Verify .sl4 file created
  sl4_file <- paste0(solution_path, '.sl4')
  slc_file <- paste0(solution_path, '.slc')
  sol_file <- paste0(solution_path, '.sol')

  if (!file.exists(sl4_file)) {
    stop('GTAP did not create solution file: ', sl4_file)
  }

  message('  GTAP simulation complete')

  # Post-process: Extract solution variables to HAR file using sltoht
  message('  Extracting solution variables (sltoht)...')

  # Run sltoht from output directory (scoped so on.exit restores immediately)
  # sltoht reads .sl4 and writes .sol (HAR format)
  # Input format: sl4_file, then output_file, then map_file via stdin
  sltoht_input <- paste0(basename(sol_file), '\n', map_file_abs, '\n\n')
  sltoht_result <- local({
    old_wd2 <- getwd()
    setwd(output_dir_abs)
    on.exit(setwd(old_wd2))

    system2(
      sltoht_exe,
      args = basename(sl4_file),
      input = sltoht_input,
      stdout = TRUE,
      stderr = TRUE
    )
  })

  sltoht_exit <- attr(sltoht_result, 'status') %||% 0
  if (sltoht_exit != 0 || !file.exists(sol_file)) {
    message('sltoht output:')
    message(paste(sltoht_result, collapse = '\n'))
    stop('sltoht failed to create .sol file')
  }

  message('  GTAP complete')

  return(list(
    cmf = cmf_path,
    sol = sol_file,
    sl4 = sl4_file,
    slc = slc_file,
    exit_code = exit_code
  ))
}
