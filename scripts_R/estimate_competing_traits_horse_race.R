# ==============================================================================
# R2_1_09_estimate_competing_traits_horse_race.R
#
# R2.1 competing-characteristics horse race for Model B1.
#
# Frozen design:
#   - 1 baseline + 6 one-at-a-time + 2 joint models;
#   - h = 0:12, for exactly 117 estimations;
#   - country and date fixed effects;
#   - two-way clustered inference by iso3 and date_fe, matching the
#     authoritative 08_panel_lp_model_b.R implementation;
#   - the original Model B complete-case filter is retained, including the
#     GPT-related fields used to keep B1 and B2 on common support;
#   - all exposure and competing-characteristic columns are already lagged or
#     mapped. This script must never apply lag(..., 12) to them again;
#   - no re-standardization and no result-dependent model or horizon selection.
#
# The authoritative B1 results must be reproduced before any augmented model
# is estimated or any formal horse-race output is written.
# ==============================================================================

# ---- 1. Packages -------------------------------------------------------------

required_packages <- c("readr", "dplyr", "tibble", "digest", "fixest")

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0L) {
  stop(
    "Install the following required package(s) before running this script: ",
    paste(missing_packages, collapse = ", ")
  )
}

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tibble)
  library(fixest)
})

# ---- 2. Locate project roots -------------------------------------------------

file_args <- grep(
  "^--file=",
  commandArgs(trailingOnly = FALSE),
  value = TRUE
)

if (length(file_args) != 1L) {
  stop("Run this script with Rscript.", call. = FALSE)
}

launch_script <- normalizePath(
  sub("^--file=", "", file_args),
  winslash = "/",
  mustWork = TRUE
)

script_dir <- dirname(launch_script)

if (!identical(basename(script_dir), "scripts_R")) {
  stop("Script must be in scripts_R.", call. = FALSE)
}

package_root <- dirname(script_dir)

script_rel <- "scripts_R/estimate_competing_traits_horse_race.R"

canonical_script <- normalizePath(
  file.path(package_root, script_rel),
  winslash = "/",
  mustWork = TRUE
)

if (!identical(launch_script, canonical_script)) {
  stop("Launch file does not match canonical path.", call. = FALSE)
}

project_root <- package_root
clean_data_directory <- file.path(
  package_root, "data", "clean_data"
)

results_table_directory <- file.path(package_root, "results", "tables")
authoritative_table_directory <- file.path(project_root, "results", "tables")

dir.create(results_table_directory, recursive = TRUE, showWarnings = FALSE)

# ---- 3. Frozen inputs, hashes, and outputs ----------------------------------

standardized_panel_file <- file.path(
  clean_data_directory,
  "panel_competing_traits_standardized.csv"
)

parameter_file <- file.path(
  results_table_directory,
  "competing_traits_standardization_parameters.csv"
)

design_audit_file <- file.path(
  results_table_directory,
  "competing_traits_design_individual_horizon_audit.csv"
)

authoritative_baseline_file <- file.path(
  authoritative_table_directory,
  "panel_lp_model_b_20c_irf_key_terms.csv"
)

all_coefficients_file <- file.path(
  results_table_directory,
  "horse_race_all_coefficients.csv"
)

key_terms_file <- file.path(
  results_table_directory,
  "horse_race_key_terms.csv"
)

core_stability_file <- file.path(
  results_table_directory,
  "horse_race_core_stability.csv"
)

path_stability_file <- file.path(
  results_table_directory,
  "horse_race_path_stability.csv"
)

horizon_sample_file <- file.path(
  results_table_directory,
  "horse_race_horizon_sample.csv"
)

estimation_audit_file <- file.path(
  results_table_directory,
  "horse_race_estimation_audit.csv"
)

expected_hashes <- c(
  standardized_panel =
    "e5bbb254dbfbbb5c3728987bfc45653814e4a6808a7489737d7dab5cfd7e482b",
  parameter_file =
    "a0dc8daa7c8ce1e2039f77750db0dd94516a8339611a6eff2fef823a0c206ae3",
  design_audit =
    "3eb19afb50aa1db24df245baa113e3535de5c50e0b2f43ce3a1715a4a352a3a0",
  authoritative_baseline =
    "8f3731f6ead63795f85e87503d14d70dfbe307fedba78d0a8c34153dcccd6a78"
)

horizons <- 0L:12L
reporting_horizon <- 11L
expected_full_rows <- 6220L
expected_full_columns <- 46L
expected_h0_rows <- 5520L
expected_countries <- 20L
expected_h0_months <- 276L
expected_model_count <- 9L
expected_estimation_count <- 117L

estimate_tolerance <- 1e-10
std_error_tolerance <- 1e-10
ci_tolerance <- 1e-8
p_value_tolerance <- 1e-8
parameter_tolerance <- 1e-12
stored_z_tolerance <- 1e-12
ratio_denominator_tolerance <- 1e-10
required_ci_method <- "fixest::confint(level = 0.95)"
required_nobs_method <- "stats::nobs"

baseline_model_id <- "B1_baseline"
authoritative_baseline_model_name <-
  "Model_B1_oil_supply_x_energy_exposure_20c"
core_term <- "oil_supply_z_x_exposure_lag1y_z"

allowed_categories <- c(
  "exchange_rate_anchor",
  "monetary_aggregate_target",
  "inflation_targeting",
  "other"
)

# Five new continuous scales, frozen in R2_1_07.
locked_competing_parameters <- tibble::tribble(
  ~source_variable, ~standardized_variable, ~locked_mean, ~locked_sd,
  "broad_comm", "broad_comm_z", 45.065950940196331, 27.214908328171177,
  "nonenergy_comm", "nonenergy_comm_z", 28.03792817221078, 22.510533922756185,
  "reserve_buffer", "reserve_buffer_z", 0.14584365479534017, 0.08749572576705901,
  "kaopen", "kaopen_z", 0.60994194389685341, 0.33270091965574272,
  "nfa_gdp", "nfa_gdp_z", -0.17400676956936059, 0.46866782607237345
)

# Existing core scales, retained exactly from the frozen 20-country main panel.
locked_core_parameters <- tibble::tribble(
  ~source_variable, ~standardized_variable, ~locked_mean, ~locked_sd,
  "oil_supply_shock", "oil_supply_shock_z", 0.15055424403417431, 1.3290168873890305,
  "energy_exposure_lag1y", "energy_exposure_lag1y_z", 40.713574550867826, 165.96082250104843
)

trait_specs <- tibble::tribble(
  ~trait_id, ~main_term, ~interaction_term,
  "broad_comm", "broad_comm_z", "oil_supply_z_x_broad_comm_z",
  "nonenergy_comm", "nonenergy_comm_z", "oil_supply_z_x_nonenergy_comm_z",
  "reserve_buffer", "reserve_buffer_z", "oil_supply_z_x_reserve_buffer_z",
  "kaopen", "kaopen_z", "oil_supply_z_x_kaopen_z",
  "nfa_gdp", "nfa_gdp_z", "oil_supply_z_x_nfa_gdp_z",
  "mon_framework_cat", "mon_framework_other", "oil_supply_z_x_mon_framework_other"
)

model_specs <- list(
  list(
    model_id = "HR_broad_comm",
    model_class = "individual",
    joint_design = NA_character_,
    trait_ids = "broad_comm"
  ),
  list(
    model_id = "HR_nonenergy_comm",
    model_class = "individual_discriminant",
    joint_design = NA_character_,
    trait_ids = "nonenergy_comm"
  ),
  list(
    model_id = "HR_reserve_buffer",
    model_class = "individual",
    joint_design = NA_character_,
    trait_ids = "reserve_buffer"
  ),
  list(
    model_id = "HR_kaopen",
    model_class = "individual",
    joint_design = NA_character_,
    trait_ids = "kaopen"
  ),
  list(
    model_id = "HR_nfa_gdp",
    model_class = "individual",
    joint_design = NA_character_,
    trait_ids = "nfa_gdp"
  ),
  list(
    model_id = "HR_mon_framework",
    model_class = "individual",
    joint_design = NA_character_,
    trait_ids = "mon_framework_cat"
  ),
  list(
    model_id = "HR_joint_primary",
    model_class = "joint",
    joint_design = "primary",
    trait_ids = c(
      "broad_comm", "reserve_buffer", "kaopen", "nfa_gdp",
      "mon_framework_cat"
    )
  ),
  list(
    model_id = "HR_joint_discriminant",
    model_class = "joint",
    joint_design = "discriminant",
    trait_ids = c(
      "nonenergy_comm", "reserve_buffer", "kaopen", "nfa_gdp",
      "mon_framework_cat"
    )
  )
)

# ---- 4. General helpers ------------------------------------------------------

assert_file_exists <- function(path) {
  if (!file.exists(path)) stop("Required file does not exist: ", path)
}

file_sha256 <- function(path) {
  tolower(digest::digest(file = path, algo = "sha256"))
}

assert_sha256 <- function(path, expected_hash) {
  observed_hash <- file_sha256(path)
  if (!identical(observed_hash, tolower(expected_hash))) {
    stop(
      "SHA-256 mismatch for ", basename(path),
      ". Expected ", tolower(expected_hash),
      "; observed ", observed_hash, "."
    )
  }
  observed_hash
}

safe_min_date <- function(x) {
  if (length(x) == 0L || all(is.na(x))) return(as.Date(NA))
  min(x, na.rm = TRUE)
}

safe_max_date <- function(x) {
  if (length(x) == 0L || all(is.na(x))) return(as.Date(NA))
  max(x, na.rm = TRUE)
}

make_sorted_keys <- function(data) {
  data %>%
    transmute(iso3 = as.character(iso3), date = as.Date(date)) %>%
    arrange(iso3, date)
}

make_key_hash <- function(data) {
  keys <- make_sorted_keys(data)
  key_text <- paste(keys$iso3, format(keys$date, "%Y-%m-%d"), sep = "::")
  digest::digest(paste(key_text, collapse = "\n"), algo = "sha256", serialize = FALSE)
}

compare_key_sets <- function(reference_data, candidate_data) {
  reference_keys <- make_sorted_keys(reference_data)
  candidate_keys <- make_sorted_keys(candidate_data)
  
  missing_candidate_keys <- anti_join(
    reference_keys, candidate_keys, by = c("iso3", "date")
  )
  extra_candidate_keys <- anti_join(
    candidate_keys, reference_keys, by = c("iso3", "date")
  )
  
  reference_hash <- make_key_hash(reference_keys)
  candidate_hash <- make_key_hash(candidate_keys)
  
  list(
    reference_rows = nrow(reference_keys),
    candidate_rows = nrow(candidate_keys),
    missing_candidate_keys = nrow(missing_candidate_keys),
    extra_candidate_keys = nrow(extra_candidate_keys),
    reference_key_hash = reference_hash,
    candidate_key_hash = candidate_hash,
    identical_key_set =
      nrow(reference_keys) == nrow(candidate_keys) &&
      nrow(missing_candidate_keys) == 0L &&
      nrow(extra_candidate_keys) == 0L &&
      identical(reference_hash, candidate_hash)
  )
}

safe_nobs <- function(model, data_used) {
  n_obs <- tryCatch(
    stats::nobs(model),
    error = function(e) NA_real_
  )
  
  if (
    length(n_obs) == 0L ||
    is.na(n_obs[1]) ||
    !is.finite(n_obs[1])
  ) {
    return(list(
      n_obs = as.integer(nrow(data_used)),
      nobs_method = "nrow fallback after stats::nobs failure"
    ))
  }
  
  list(
    n_obs = as.integer(n_obs[1]),
    nobs_method = required_nobs_method
  )
}

safe_max_finite <- function(values) {
  if (
    length(values) == 0L ||
    anyNA(values) ||
    any(!is.finite(values))
  ) {
    return(Inf)
  }
  
  max(values)
}

get_collin_vars <- function(model) {
  collin_vars <- model$collin.var
  if (is.null(collin_vars) || length(collin_vars) == 0L) return("none")
  paste(collin_vars, collapse = " | ")
}

# ---- 5. Frozen LP sample and model helpers ----------------------------------

make_lp_data <- function(main_sample_data, horizon) {
  main_sample_data %>%
    arrange(iso3, date) %>%
    group_by(iso3) %>%
    mutate(
      ln_exr_lead_h = dplyr::lead(ln_exr, n = horizon),
      lp_response = ln_exr_lead_h - ln_exr_lag1
    ) %>%
    ungroup() %>%
    mutate(
      date_fe =
        as.integer(format(date, "%Y")) * 100L +
        as.integer(format(date, "%m")),
      exposure_lag1y_z_x_gpt_z = energy_exposure_lag1y_z * gpt_z,
      mon_framework_other = as.integer(mon_framework_cat == "other"),
      oil_supply_z_x_broad_comm_z = oil_supply_shock_z * broad_comm_z,
      oil_supply_z_x_nonenergy_comm_z = oil_supply_shock_z * nonenergy_comm_z,
      oil_supply_z_x_reserve_buffer_z = oil_supply_shock_z * reserve_buffer_z,
      oil_supply_z_x_kaopen_z = oil_supply_shock_z * kaopen_z,
      oil_supply_z_x_nfa_gdp_z = oil_supply_shock_z * nfa_gdp_z,
      oil_supply_z_x_mon_framework_other =
        oil_supply_shock_z * mon_framework_other
    ) %>%
    filter(
      model_ready_main == 1L,
      !is.na(ln_exr_lag1),
      !is.na(lp_response),
      !is.na(oil_supply_shock_z),
      !is.na(gpt_z),
      !is.na(energy_exposure_lag1y_z),
      !is.na(oil_supply_z_x_exposure_lag1y_z),
      !is.na(exposure_lag1y_z_x_gpt_z),
      !is.na(oil_supply_z_x_exposure_lag1y_z_x_gpt_z),
      !is.na(dln_exr_lag1),
      !is.na(dln_exr_lag2)
    )
}

get_trait_rows <- function(trait_ids) {
  output <- trait_specs %>% filter(trait_id %in% trait_ids)
  if (nrow(output) != length(trait_ids)) {
    stop("A model specification contains an unknown or duplicate trait id.")
  }
  output <- output[match(trait_ids, output$trait_id), , drop = FALSE]
  output
}

make_model_formula <- function(trait_ids = character()) {
  trait_rows <- get_trait_rows(trait_ids)
  
  right_hand_side <- c(
    core_term,
    "energy_exposure_lag1y_z",
    trait_rows$main_term,
    trait_rows$interaction_term,
    "dln_exr_lag1",
    "dln_exr_lag2"
  )
  
  stats::as.formula(paste(
    "lp_response ~",
    paste(right_hand_side, collapse = " + "),
    "| iso3 + date_fe"
  ))
}

make_model_data <- function(lp_data, trait_ids = character()) {
  trait_rows <- get_trait_rows(trait_ids)
  additional_terms <- c(trait_rows$main_term, trait_rows$interaction_term)
  
  if (length(additional_terms) == 0L) return(lp_data)
  
  support <- Reduce(`&`, lapply(additional_terms, function(column_name) {
    values <- lp_data[[column_name]]
    !is.na(values) & is.finite(values)
  }))
  
  lp_data[support, , drop = FALSE]
}

fit_one_model <- function(model_data, formula) {
  fixest::feols(
    formula,
    data = model_data,
    vcov = ~ iso3 + date_fe
  )
}

get_coefficient_table <- function(
    model,
    model_id,
    model_class,
    joint_design,
    horizon,
    data_used
) {
  nobs_audit <- safe_nobs(model, data_used)
  
  coefficient_table <- as.data.frame(fixest::coeftable(model))
  coefficient_table$term <- rownames(coefficient_table)
  rownames(coefficient_table) <- NULL
  
  p_column <- grep("^Pr", names(coefficient_table), value = TRUE)
  if (length(p_column) == 0L) {
    coefficient_table$p_value <- NA_real_
  } else {
    coefficient_table$p_value <- coefficient_table[[p_column[1]]]
  }
  
  confidence_interval <- tryCatch(
    stats::confint(model, level = 0.95),
    error = function(e) NULL
  )
  
  ci_method <- required_ci_method
  
  if (is.null(confidence_interval)) {
    ci_method <- "normal approximation after confint failure"
    confidence_interval <- cbind(
      coefficient_table$Estimate - 1.96 * coefficient_table$`Std. Error`,
      coefficient_table$Estimate + 1.96 * coefficient_table$`Std. Error`
    )
    rownames(confidence_interval) <- coefficient_table$term
  }
  
  confidence_interval <- as.data.frame(confidence_interval)
  confidence_interval$term <- rownames(confidence_interval)
  rownames(confidence_interval) <- NULL
  names(confidence_interval)[1:2] <- c("conf_low_95", "conf_high_95")
  
  coefficient_table %>%
    left_join(
      confidence_interval %>%
        select(term, conf_low_95, conf_high_95),
      by = "term"
    ) %>%
    transmute(
      model_id = model_id,
      model_class = model_class,
      joint_design = joint_design,
      horizon = as.integer(horizon),
      term = term,
      estimate = Estimate,
      std_error = `Std. Error`,
      conf_low_95 = conf_low_95,
      conf_high_95 = conf_high_95,
      p_value = p_value,
      confidence_level = 0.95,
      confidence_interval_method = ci_method,
      n_obs = nobs_audit$n_obs,
      nobs_method = nobs_audit$nobs_method,
      n_countries = n_distinct(data_used$iso3),
      n_months = n_distinct(data_used$date_fe),
      first_date = safe_min_date(data_used$date),
      last_date = safe_max_date(data_used$date)
    )
}

extract_one_term <- function(coefficient_table, term_name) {
  output <- coefficient_table %>% filter(term == term_name)
  if (nrow(output) != 1L) {
    stop("Expected exactly one coefficient row for term: ", term_name)
  }
  output
}

make_sample_audit_row <- function(
    model,
    model_id,
    model_class,
    joint_design,
    horizon,
    baseline_data,
    model_data
) {
  key_audit <- compare_key_sets(baseline_data, model_data)
  nobs_audit <- safe_nobs(model, model_data)
  collin_vars <- get_collin_vars(model)
  
  tibble(
    model_id = model_id,
    model_class = model_class,
    joint_design = joint_design,
    horizon = as.integer(horizon),
    expected_horizon_rows = expected_h0_rows - expected_countries * horizon,
    baseline_input_rows = key_audit$reference_rows,
    model_input_rows = key_audit$candidate_rows,
    model_n_obs = nobs_audit$n_obs,
    nobs_method = nobs_audit$nobs_method,
    baseline_keys_missing_from_model = key_audit$missing_candidate_keys,
    extra_model_keys = key_audit$extra_candidate_keys,
    baseline_key_hash = key_audit$reference_key_hash,
    model_key_hash = key_audit$candidate_key_hash,
    identical_key_set = key_audit$identical_key_set,
    n_countries = n_distinct(model_data$iso3),
    n_months = n_distinct(model_data$date_fe),
    first_date = safe_min_date(model_data$date),
    last_date = safe_max_date(model_data$date),
    collin_var = collin_vars,
    no_collinear_terms_dropped = identical(collin_vars, "none")
  )
}

# ---- 6. Hash gates and input reading ----------------------------------------

input_paths <- c(
  standardized_panel = standardized_panel_file,
  parameter_file = parameter_file,
  design_audit = design_audit_file,
  authoritative_baseline = authoritative_baseline_file
)

invisible(lapply(input_paths, assert_file_exists))

observed_hashes <- vapply(
  names(input_paths),
  function(input_name) {
    assert_sha256(input_paths[[input_name]], expected_hashes[[input_name]])
  },
  FUN.VALUE = character(1)
)

panel <- read_csv(
  standardized_panel_file,
  col_types = cols(
    date = col_date(format = "%Y-%m-%d"),
    iso3 = col_character(),
    mon_framework_cat = col_character(),
    .default = col_guess()
  ),
  show_col_types = FALSE,
  progress = FALSE
)

parameters <- read_csv(parameter_file, show_col_types = FALSE, progress = FALSE)
design_audit <- read_csv(design_audit_file, show_col_types = FALSE, progress = FALSE)

authoritative_baseline <- read_csv(
  authoritative_baseline_file,
  col_types = cols(
    first_date = col_date(format = "%Y-%m-%d"),
    last_date = col_date(format = "%Y-%m-%d"),
    .default = col_guess()
  ),
  show_col_types = FALSE,
  progress = FALSE
)

for (input_object in list(panel, parameters, design_audit, authoritative_baseline)) {
  if (nrow(readr::problems(input_object)) > 0L) {
    print(readr::problems(input_object))
    stop("At least one frozen input contains readr parsing problems.")
  }
}

# ---- 7. Structural and scale gates ------------------------------------------

required_panel_columns <- unique(c(
  "date", "iso3", "model_ready_main", "ln_exr", "ln_exr_lag1",
  "dln_exr_lag1", "dln_exr_lag2", "oil_supply_shock",
  "oil_supply_shock_z", "gpt_z", "energy_exposure_lag1y",
  "energy_exposure_lag1y_z", core_term,
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z", "mon_framework_cat",
  locked_competing_parameters$source_variable,
  locked_competing_parameters$standardized_variable
))

missing_panel_columns <- setdiff(required_panel_columns, names(panel))
if (length(missing_panel_columns) > 0L) {
  stop("Missing standardized-panel column(s): ", paste(missing_panel_columns, collapse = ", "))
}

if (nrow(panel) != expected_full_rows || ncol(panel) != expected_full_columns) {
  stop("The standardized panel does not match the frozen 6,220 x 46 shape.")
}

if (anyNA(panel$iso3) || anyNA(panel$date)) {
  stop("At least one standardized-panel key failed to parse.")
}

if (anyDuplicated(panel[c("iso3", "date")]) > 0L) {
  stop("The standardized panel contains duplicate iso3-date keys.")
}

unexpected_categories <- setdiff(
  unique(stats::na.omit(panel$mon_framework_cat)), allowed_categories
)
if (length(unexpected_categories) > 0L) {
  stop("Unexpected monetary-framework category: ", paste(unexpected_categories, collapse = ", "))
}

main_sample <- panel %>%
  mutate(model_ready_main = as.integer(model_ready_main)) %>%
  filter(model_ready_main == 1L)

h0_data <- make_lp_data(main_sample, 0L)

if (
  nrow(h0_data) != expected_h0_rows ||
  n_distinct(h0_data$iso3) != expected_countries ||
  n_distinct(h0_data$date) != expected_h0_months
) {
  stop("The reproduced h=0 Model B sample does not match 5,520 rows, 20 countries, and 276 months.")
}

required_parameter_columns <- c(
  "source_variable", "standardized_variable", "raw_mean", "raw_sd"
)
if (length(setdiff(required_parameter_columns, names(parameters))) > 0L) {
  stop("The frozen parameter file has an unexpected schema.")
}

competing_parameter_checks <- locked_competing_parameters %>%
  left_join(
    parameters %>% select(source_variable, standardized_variable, raw_mean, raw_sd),
    by = c("source_variable", "standardized_variable")
  ) %>%
  rowwise() %>%
  mutate(
    recomputed_mean = mean(h0_data[[source_variable]]),
    recomputed_sd = stats::sd(h0_data[[source_variable]]),
    stored_z_max_abs_error = max(abs(
      h0_data[[standardized_variable]] -
        (h0_data[[source_variable]] - locked_mean) / locked_sd
    )),
    passed =
      !is.na(raw_mean) && !is.na(raw_sd) &&
      abs(raw_mean - locked_mean) <= parameter_tolerance &&
      abs(raw_sd - locked_sd) <= parameter_tolerance &&
      abs(recomputed_mean - locked_mean) <= parameter_tolerance &&
      abs(recomputed_sd - locked_sd) <= parameter_tolerance &&
      is.finite(stored_z_max_abs_error) &&
      stored_z_max_abs_error <= stored_z_tolerance
  ) %>%
  ungroup()

core_parameter_checks <- locked_core_parameters %>%
  rowwise() %>%
  mutate(
    recomputed_mean = mean(h0_data[[source_variable]]),
    recomputed_sd = stats::sd(h0_data[[source_variable]]),
    stored_z_max_abs_error = max(abs(
      h0_data[[standardized_variable]] -
        (h0_data[[source_variable]] - locked_mean) / locked_sd
    )),
    passed =
      abs(recomputed_mean - locked_mean) <= parameter_tolerance &&
      abs(recomputed_sd - locked_sd) <= parameter_tolerance &&
      is.finite(stored_z_max_abs_error) &&
      stored_z_max_abs_error <= stored_z_tolerance
  ) %>%
  ungroup()

scale_gates_passed <- isTRUE(
  nrow(competing_parameter_checks) == 5L &&
    all(competing_parameter_checks$passed) &&
    nrow(core_parameter_checks) == 2L &&
    all(core_parameter_checks$passed)
)

if (!scale_gates_passed) {
  print(competing_parameter_checks, width = Inf)
  print(core_parameter_checks, width = Inf)
  stop("At least one frozen scale assertion failed.")
}

required_design_columns <- c(
  "horizon", "trait_id",
  "fe_residualized_correlation_shock_exposure_vs_shock_trait",
  "n_countries_with_within_variation", "identical_key_set",
  "conditional_rank_passed"
)
missing_design_columns <- setdiff(required_design_columns, names(design_audit))

if (length(missing_design_columns) > 0L) {
  stop(
    "The individual design audit has an unexpected schema. Missing column(s): ",
    paste(missing_design_columns, collapse = ", "),
    ". Observed columns: ",
    paste(names(design_audit), collapse = ", "),
    "."
  )
}

expected_design_keys <- expand.grid(
  horizon = horizons,
  trait_id = trait_specs$trait_id,
  stringsAsFactors = FALSE
) %>%
  transmute(key = paste(horizon, trait_id, sep = "::")) %>%
  arrange(key)

observed_design_keys <- design_audit %>%
  transmute(key = paste(horizon, trait_id, sep = "::")) %>%
  arrange(key)

if (
  nrow(design_audit) != 78L ||
  anyDuplicated(observed_design_keys$key) > 0L ||
  !identical(expected_design_keys$key, observed_design_keys$key) ||
  !isTRUE(all(design_audit$identical_key_set)) ||
  !isTRUE(all(design_audit$conditional_rank_passed))
) {
  stop("The frozen individual design audit failed its 78-row key/rank gate.")
}

# ---- 8. Estimate the 13 authoritative baseline models -----------------------

baseline_coefficient_rows <- vector("list", length(horizons))
baseline_sample_rows <- vector("list", length(horizons))

for (horizon_index in seq_along(horizons)) {
  horizon <- horizons[horizon_index]
  lp_data <- make_lp_data(main_sample, horizon)
  baseline_formula <- make_model_formula(character())
  baseline_model <- fit_one_model(lp_data, baseline_formula)
  
  baseline_coefficient_rows[[horizon_index]] <- get_coefficient_table(
    baseline_model,
    baseline_model_id,
    "baseline",
    NA_character_,
    horizon,
    lp_data
  )
  
  baseline_sample_rows[[horizon_index]] <- make_sample_audit_row(
    baseline_model,
    baseline_model_id,
    "baseline",
    NA_character_,
    horizon,
    lp_data,
    lp_data
  )
}

baseline_coefficients <- bind_rows(baseline_coefficient_rows)
baseline_samples <- bind_rows(baseline_sample_rows)
baseline_core <- baseline_coefficients %>% filter(term == core_term)

# ---- 9. Numerical reproduction gate against authoritative B1 ----------------

required_reference_columns <- c(
  "model", "horizon", "term", "estimate", "std_error", "conf_low_95",
  "conf_high_95", "p_value", "n_obs", "n_countries", "n_months",
  "first_date", "last_date"
)
if (length(setdiff(required_reference_columns, names(authoritative_baseline))) > 0L) {
  stop("The authoritative baseline file has an unexpected schema.")
}

reference_b1 <- authoritative_baseline %>%
  filter(
    model == authoritative_baseline_model_name,
    term == core_term
  ) %>%
  arrange(horizon)

if (
  nrow(reference_b1) != 13L ||
  !identical(as.integer(reference_b1$horizon), horizons)
) {
  stop("The authoritative baseline does not contain exactly the frozen 13 B1 horizons.")
}

baseline_comparison <- baseline_core %>%
  select(
    horizon,
    current_estimate = estimate,
    current_std_error = std_error,
    current_conf_low_95 = conf_low_95,
    current_conf_high_95 = conf_high_95,
    current_p_value = p_value,
    current_n_obs = n_obs,
    current_n_countries = n_countries,
    current_n_months = n_months,
    current_first_date = first_date,
    current_last_date = last_date
  ) %>%
  left_join(
    reference_b1 %>%
      select(
        horizon,
        reference_estimate = estimate,
        reference_std_error = std_error,
        reference_conf_low_95 = conf_low_95,
        reference_conf_high_95 = conf_high_95,
        reference_p_value = p_value,
        reference_n_obs = n_obs,
        reference_n_countries = n_countries,
        reference_n_months = n_months,
        reference_first_date = first_date,
        reference_last_date = last_date
      ),
    by = "horizon"
  ) %>%
  mutate(
    estimate_abs_difference = abs(current_estimate - reference_estimate),
    std_error_abs_difference = abs(current_std_error - reference_std_error),
    conf_low_abs_difference = abs(current_conf_low_95 - reference_conf_low_95),
    conf_high_abs_difference = abs(current_conf_high_95 - reference_conf_high_95),
    p_value_abs_difference = abs(current_p_value - reference_p_value),
    exact_sample_metadata =
      current_n_obs == reference_n_obs &
      current_n_countries == reference_n_countries &
      current_n_months == reference_n_months &
      current_first_date == reference_first_date &
      current_last_date == reference_last_date
  )

baseline_reproduction_metrics <- list(
  max_estimate_abs_difference = safe_max_finite(
    baseline_comparison$estimate_abs_difference
  ),
  max_std_error_abs_difference = safe_max_finite(
    baseline_comparison$std_error_abs_difference
  ),
  max_conf_low_abs_difference = safe_max_finite(
    baseline_comparison$conf_low_abs_difference
  ),
  max_conf_high_abs_difference = safe_max_finite(
    baseline_comparison$conf_high_abs_difference
  ),
  max_p_value_abs_difference = safe_max_finite(
    baseline_comparison$p_value_abs_difference
  ),
  sample_metadata_passed = isTRUE(all(
    baseline_comparison$exact_sample_metadata
  )),
  no_baseline_collin_vars = isTRUE(all(
    baseline_samples$no_collinear_terms_dropped
  )),
  baseline_nobs_method_gate_passed = isTRUE(all(
    baseline_samples$nobs_method == required_nobs_method
  ))
)

authoritative_absolute_peak_horizon <- reference_b1$horizon[
  which.max(abs(reference_b1$estimate))
]

reporting_horizon_gate_passed <-
  authoritative_absolute_peak_horizon == reporting_horizon

baseline_reproduction_gate_passed <- isTRUE(
  baseline_reproduction_metrics$max_estimate_abs_difference <= estimate_tolerance &&
    baseline_reproduction_metrics$max_std_error_abs_difference <= std_error_tolerance &&
    baseline_reproduction_metrics$max_conf_low_abs_difference <= ci_tolerance &&
    baseline_reproduction_metrics$max_conf_high_abs_difference <= ci_tolerance &&
    baseline_reproduction_metrics$max_p_value_abs_difference <= p_value_tolerance &&
    baseline_reproduction_metrics$sample_metadata_passed &&
    baseline_reproduction_metrics$no_baseline_collin_vars &&
    baseline_reproduction_metrics$baseline_nobs_method_gate_passed &&
    reporting_horizon_gate_passed
)

baseline_gate_audit <- tibble(
  script = "R2_1_09_estimate_competing_traits_horse_race.R",
  audit_stage = "Authoritative B1 numerical reproduction gate",
  fixest_version = as.character(utils::packageVersion("fixest")),
  authoritative_baseline_sha256 = observed_hashes[["authoritative_baseline"]],
  estimate_tolerance = estimate_tolerance,
  std_error_tolerance = std_error_tolerance,
  ci_tolerance = ci_tolerance,
  p_value_tolerance = p_value_tolerance,
  max_estimate_abs_difference = baseline_reproduction_metrics$max_estimate_abs_difference,
  max_std_error_abs_difference = baseline_reproduction_metrics$max_std_error_abs_difference,
  max_conf_low_abs_difference = baseline_reproduction_metrics$max_conf_low_abs_difference,
  max_conf_high_abs_difference = baseline_reproduction_metrics$max_conf_high_abs_difference,
  max_p_value_abs_difference = baseline_reproduction_metrics$max_p_value_abs_difference,
  sample_metadata_passed = baseline_reproduction_metrics$sample_metadata_passed,
  no_baseline_collin_vars = baseline_reproduction_metrics$no_baseline_collin_vars,
  required_nobs_method = required_nobs_method,
  baseline_nobs_method_gate_passed =
    baseline_reproduction_metrics$baseline_nobs_method_gate_passed,
  authoritative_absolute_peak_horizon = authoritative_absolute_peak_horizon,
  reporting_horizon_gate_passed = reporting_horizon_gate_passed,
  baseline_reproduction_gate_passed = baseline_reproduction_gate_passed,
  formal_horse_race_outputs_written = FALSE
)

if (!baseline_reproduction_gate_passed) {
  write_csv(baseline_gate_audit, estimation_audit_file, na = "")
  print(baseline_comparison, width = Inf)
  stop(
    "The authoritative B1 numerical reproduction gate failed. Only the failure ",
    "audit was written; no formal horse-race result was produced."
  )
}

# ---- 10. Estimate the 104 augmented models ----------------------------------

augmented_coefficient_rows <- vector(
  "list", length(model_specs) * length(horizons)
)
augmented_sample_rows <- vector(
  "list", length(model_specs) * length(horizons)
)

augmented_row_index <- 0L

for (horizon in horizons) {
  lp_data <- make_lp_data(main_sample, horizon)
  
  for (model_spec in model_specs) {
    augmented_row_index <- augmented_row_index + 1L
    model_data <- make_model_data(lp_data, model_spec$trait_ids)
    model_formula <- make_model_formula(model_spec$trait_ids)
    model <- fit_one_model(model_data, model_formula)
    
    augmented_coefficient_rows[[augmented_row_index]] <- get_coefficient_table(
      model,
      model_spec$model_id,
      model_spec$model_class,
      model_spec$joint_design,
      horizon,
      model_data
    )
    
    augmented_sample_rows[[augmented_row_index]] <- make_sample_audit_row(
      model,
      model_spec$model_id,
      model_spec$model_class,
      model_spec$joint_design,
      horizon,
      lp_data,
      model_data
    )
  }
}

augmented_coefficients <- bind_rows(augmented_coefficient_rows)
augmented_samples <- bind_rows(augmented_sample_rows)

all_coefficients <- bind_rows(
  baseline_coefficients,
  augmented_coefficients
) %>%
  arrange(model_id, horizon, term)

horizon_sample <- bind_rows(
  baseline_samples,
  augmented_samples
) %>%
  arrange(model_id, horizon)

# ---- 11. Paired key-terms output --------------------------------------------

design_lookup <- design_audit %>%
  select(
    horizon,
    trait_id,
    fe_residualized_interaction_correlation =
      fe_residualized_correlation_shock_exposure_vs_shock_trait,
    n_countries_with_within_variation
  )

key_term_rows <- list()
key_term_index <- 0L

for (horizon in horizons) {
  baseline_core_row <- extract_one_term(
    baseline_coefficients %>% filter(horizon == .env$horizon),
    core_term
  )
  
  key_term_index <- key_term_index + 1L
  key_term_rows[[key_term_index]] <- tibble(
    model_id = baseline_model_id,
    model_class = "baseline",
    joint_design = NA_character_,
    horizon = horizon,
    reporting_horizon = horizon == reporting_horizon,
    rival_trait_id = NA_character_,
    core_term = core_term,
    core_estimate = baseline_core_row$estimate,
    core_std_error = baseline_core_row$std_error,
    core_conf_low_95 = baseline_core_row$conf_low_95,
    core_conf_high_95 = baseline_core_row$conf_high_95,
    core_p_value = baseline_core_row$p_value,
    rival_interaction_term = NA_character_,
    rival_interaction_estimate = NA_real_,
    rival_interaction_std_error = NA_real_,
    rival_interaction_conf_low_95 = NA_real_,
    rival_interaction_conf_high_95 = NA_real_,
    rival_interaction_p_value = NA_real_,
    fe_residualized_interaction_correlation = NA_real_,
    n_countries_with_within_variation = NA_integer_,
    n_obs = baseline_core_row$n_obs,
    first_date = baseline_core_row$first_date,
    last_date = baseline_core_row$last_date
  )
  
  for (model_spec in model_specs) {
    model_coefficients <- augmented_coefficients %>%
      filter(
        model_id == model_spec$model_id,
        horizon == .env$horizon
      )
    
    core_row <- extract_one_term(model_coefficients, core_term)
    trait_rows <- get_trait_rows(model_spec$trait_ids)
    
    for (trait_index in seq_len(nrow(trait_rows))) {
      trait_id <- trait_rows$trait_id[trait_index]
      interaction_term <- trait_rows$interaction_term[trait_index]
      rival_row <- extract_one_term(model_coefficients, interaction_term)
      
      design_row <- design_lookup %>%
        filter(horizon == .env$horizon, trait_id == .env$trait_id)
      
      if (nrow(design_row) != 1L) {
        stop("The design-audit lookup is not unique for a key-term row.")
      }
      
      key_term_index <- key_term_index + 1L
      key_term_rows[[key_term_index]] <- tibble(
        model_id = model_spec$model_id,
        model_class = model_spec$model_class,
        joint_design = model_spec$joint_design,
        horizon = horizon,
        reporting_horizon = horizon == reporting_horizon,
        rival_trait_id = trait_id,
        core_term = core_term,
        core_estimate = core_row$estimate,
        core_std_error = core_row$std_error,
        core_conf_low_95 = core_row$conf_low_95,
        core_conf_high_95 = core_row$conf_high_95,
        core_p_value = core_row$p_value,
        rival_interaction_term = interaction_term,
        rival_interaction_estimate = rival_row$estimate,
        rival_interaction_std_error = rival_row$std_error,
        rival_interaction_conf_low_95 = rival_row$conf_low_95,
        rival_interaction_conf_high_95 = rival_row$conf_high_95,
        rival_interaction_p_value = rival_row$p_value,
        fe_residualized_interaction_correlation =
          design_row$fe_residualized_interaction_correlation,
        n_countries_with_within_variation =
          design_row$n_countries_with_within_variation,
        n_obs = core_row$n_obs,
        first_date = core_row$first_date,
        last_date = core_row$last_date
      )
    }
  }
}

key_terms <- bind_rows(key_term_rows) %>%
  arrange(model_id, horizon, rival_trait_id)

# ---- 12. Core-coefficient stability output ----------------------------------

baseline_core_for_join <- baseline_core %>%
  select(
    horizon,
    baseline_core_estimate = estimate,
    baseline_core_std_error = std_error,
    baseline_conf_low_95 = conf_low_95,
    baseline_conf_high_95 = conf_high_95,
    baseline_core_p_value = p_value
  )

core_stability <- augmented_coefficients %>%
  filter(term == core_term) %>%
  select(
    model_id,
    model_class,
    joint_design,
    horizon,
    augmented_core_estimate = estimate,
    augmented_core_std_error = std_error,
    augmented_conf_low_95 = conf_low_95,
    augmented_conf_high_95 = conf_high_95,
    augmented_core_p_value = p_value,
    n_obs,
    first_date,
    last_date
  ) %>%
  left_join(baseline_core_for_join, by = "horizon") %>%
  mutate(
    reporting_horizon = horizon == reporting_horizon,
    estimate_difference = augmented_core_estimate - baseline_core_estimate,
    estimate_ratio = if_else(
      abs(baseline_core_estimate) <= ratio_denominator_tolerance,
      NA_real_,
      augmented_core_estimate / baseline_core_estimate
    ),
    same_sign = case_when(
      abs(baseline_core_estimate) <= ratio_denominator_tolerance ~ NA,
      abs(augmented_core_estimate) <= ratio_denominator_tolerance ~ NA,
      TRUE ~ sign(augmented_core_estimate) == sign(baseline_core_estimate)
    ),
    difference_inference =
      "Descriptive only; no standard error or p-value is computed for the difference"
  ) %>%
  arrange(model_id, horizon)

# ---- 13. Pre-frozen 13-horizon path-stability output ------------------------

make_path_stability_row <- function(data) {
  data <- data %>% arrange(horizon)
  
  baseline_peak_position <- which.max(abs(data$baseline_core_estimate))
  augmented_peak_position <- which.max(abs(data$augmented_core_estimate))
  
  tibble(
    model_class = data$model_class[1],
    joint_design = data$joint_design[1],
    n_horizons = nrow(data),
    path_correlation = stats::cor(
      data$baseline_core_estimate,
      data$augmented_core_estimate
    ),
    path_rmse = sqrt(mean(
      (data$augmented_core_estimate - data$baseline_core_estimate)^2
    )),
    maximum_absolute_path_deviation = max(abs(
      data$augmented_core_estimate - data$baseline_core_estimate
    )),
    sign_consistent_horizons = sum(data$same_sign %in% TRUE),
    sign_undefined_horizons = sum(is.na(data$same_sign)),
    baseline_absolute_peak_horizon = data$horizon[baseline_peak_position],
    baseline_estimate_at_absolute_peak =
      data$baseline_core_estimate[baseline_peak_position],
    augmented_absolute_peak_horizon = data$horizon[augmented_peak_position],
    augmented_estimate_at_absolute_peak =
      data$augmented_core_estimate[augmented_peak_position],
    baseline_h11_estimate =
      data$baseline_core_estimate[data$horizon == reporting_horizon],
    augmented_h11_estimate =
      data$augmented_core_estimate[data$horizon == reporting_horizon],
    peak_tie_rule =
      "If absolute peaks tie, which.max selects the earliest horizon",
    difference_metrics_inference =
      "Descriptive only; no p-value is assigned to cross-model differences"
  )
}

path_stability <- core_stability %>%
  group_by(model_id) %>%
  group_modify(~ make_path_stability_row(.x)) %>%
  ungroup()

# ---- 14. Final estimation and output gates ----------------------------------

expected_all_coefficient_rows <- 884L
expected_key_term_rows <- 221L
expected_core_stability_rows <- 104L
expected_path_stability_rows <- 8L

estimation_count <- nrow(horizon_sample)

sample_gates_passed <- isTRUE(
  estimation_count == expected_estimation_count &&
    all(horizon_sample$baseline_input_rows == horizon_sample$expected_horizon_rows) &&
    all(horizon_sample$model_input_rows == horizon_sample$expected_horizon_rows) &&
    all(horizon_sample$model_n_obs == horizon_sample$expected_horizon_rows) &&
    all(horizon_sample$identical_key_set) &&
    all(horizon_sample$baseline_keys_missing_from_model == 0L) &&
    all(horizon_sample$extra_model_keys == 0L)
)

nobs_method_gate_passed <- isTRUE(all(
  horizon_sample$nobs_method == required_nobs_method
))

collin_gate_passed <- isTRUE(
  all(horizon_sample$no_collinear_terms_dropped) &&
    all(horizon_sample$collin_var == "none")
)

ci_method_gate_passed <- isTRUE(all(
  all_coefficients$confidence_interval_method == required_ci_method
))

coefficient_numeric_fields <- c(
  "estimate",
  "std_error",
  "conf_low_95",
  "conf_high_95",
  "p_value"
)

coefficient_numeric_gate_passed <- isTRUE(all(vapply(
  coefficient_numeric_fields,
  function(column_name) {
    values <- all_coefficients[[column_name]]
    length(values) == nrow(all_coefficients) &&
      !anyNA(values) &&
      all(is.finite(values))
  },
  FUN.VALUE = logical(1)
)))

result_shape_gates_passed <- isTRUE(
  nrow(all_coefficients) == expected_all_coefficient_rows &&
    nrow(key_terms) == expected_key_term_rows &&
    nrow(core_stability) == expected_core_stability_rows &&
    nrow(path_stability) == expected_path_stability_rows &&
    n_distinct(horizon_sample$model_id) == expected_model_count &&
    n_distinct(horizon_sample$horizon) == length(horizons)
)

all_hard_gates_passed <- isTRUE(all(c(
  baseline_reproduction_gate_passed,
  scale_gates_passed,
  sample_gates_passed,
  nobs_method_gate_passed,
  collin_gate_passed,
  ci_method_gate_passed,
  coefficient_numeric_gate_passed,
  result_shape_gates_passed
)))

estimation_audit <- tibble(
  script = "R2_1_09_estimate_competing_traits_horse_race.R",
  estimation_stage = "Formal R2.1 Model B1 competing-characteristics horse race",
  fixest_version = as.character(utils::packageVersion("fixest")),
  fixest_small_sample_correction =
    "fixest defaults; no explicit ssc override, matching authoritative script",
  confidence_interval = "Two-sided 95%",
  required_confidence_interval_method = required_ci_method,
  required_nobs_method = required_nobs_method,
  vcov = "Two-way clustered by iso3 and date_fe",
  fixed_effects = "iso3 and date_fe",
  standardized_panel_sha256 = observed_hashes[["standardized_panel"]],
  parameter_file_sha256 = observed_hashes[["parameter_file"]],
  design_audit_sha256 = observed_hashes[["design_audit"]],
  authoritative_baseline_sha256 = observed_hashes[["authoritative_baseline"]],
  scale_gates_passed = scale_gates_passed,
  baseline_reproduction_gate_passed = baseline_reproduction_gate_passed,
  estimate_tolerance = estimate_tolerance,
  std_error_tolerance = std_error_tolerance,
  ci_tolerance = ci_tolerance,
  p_value_tolerance = p_value_tolerance,
  max_estimate_abs_difference = baseline_reproduction_metrics$max_estimate_abs_difference,
  max_std_error_abs_difference = baseline_reproduction_metrics$max_std_error_abs_difference,
  max_conf_low_abs_difference = baseline_reproduction_metrics$max_conf_low_abs_difference,
  max_conf_high_abs_difference = baseline_reproduction_metrics$max_conf_high_abs_difference,
  max_p_value_abs_difference = baseline_reproduction_metrics$max_p_value_abs_difference,
  baseline_sample_metadata_passed = baseline_reproduction_metrics$sample_metadata_passed,
  reporting_horizon = reporting_horizon,
  authoritative_absolute_peak_horizon = authoritative_absolute_peak_horizon,
  reporting_horizon_gate_passed = reporting_horizon_gate_passed,
  reporting_horizon_rule =
    "h=11 frozen from the pre-existing authoritative B1 absolute peak before horse-race estimation",
  n_models = n_distinct(horizon_sample$model_id),
  n_horizons = n_distinct(horizon_sample$horizon),
  estimation_count = estimation_count,
  expected_estimation_count = expected_estimation_count,
  sample_gates_passed = sample_gates_passed,
  nobs_method_gate_passed = nobs_method_gate_passed,
  models_using_nobs_fallback = sum(
    horizon_sample$nobs_method != required_nobs_method
  ),
  nobs_method_rule = paste0(
    "Formal outputs require stats::nobs for all 117 models. The nrow fallback ",
    "is diagnostic only and causes the hard gate to fail."
  ),
  collin_gate_passed = collin_gate_passed,
  models_with_collin_var = sum(horizon_sample$collin_var != "none"),
  ci_method_gate_passed = ci_method_gate_passed,
  coefficient_numeric_gate_passed = coefficient_numeric_gate_passed,
  all_coefficients_rows = nrow(all_coefficients),
  expected_all_coefficients_rows = expected_all_coefficient_rows,
  key_terms_rows = nrow(key_terms),
  expected_key_terms_rows = expected_key_term_rows,
  core_stability_rows = nrow(core_stability),
  expected_core_stability_rows = expected_core_stability_rows,
  path_stability_rows = nrow(path_stability),
  expected_path_stability_rows = expected_path_stability_rows,
  result_shape_gates_passed = result_shape_gates_passed,
  no_second_lag_rule = paste0(
    "All exposure and rival columns are used directly. No lag(..., 12) is ",
    "applied in this script."
  ),
  matched_support_rule = paste0(
    "Every augmented model must have the same sorted iso3-date key hash as ",
    "the baseline at the same horizon."
  ),
  key_terms_definition = paste0(
    "Each augmented row reports core beta, rival interaction phi, and the ",
    "pre-estimation pairwise FE-residualized correlation between Shock x ",
    "Exposure and Shock x that rival. For joint-model rows, this correlation ",
    "is pairwise and is not conditioned on the other included rivals."
  ),
  core_difference_inference =
    "Estimate differences and ratios are descriptive; no p-value is computed for differences",
  ratio_denominator_tolerance = ratio_denominator_tolerance,
  path_metrics_rule = paste0(
    "All eight augmented models report the pre-frozen 13-horizon correlation, ",
    "RMSE, maximum absolute deviation, sign consistency, and absolute peaks."
  ),
  all_hard_gates_passed = all_hard_gates_passed,
  formal_horse_race_outputs_written = all_hard_gates_passed
)

if (!all_hard_gates_passed) {
  write_csv(estimation_audit, estimation_audit_file, na = "")
  print(estimation_audit, width = Inf)
  stop(
    "At least one R2.1 estimation hard gate failed. Only the audit file was ",
    "written; formal horse-race outputs were not written."
  )
}

# ---- 15. Write formal outputs and record their hashes ------------------------

write_csv(all_coefficients, all_coefficients_file, na = "")
write_csv(key_terms, key_terms_file, na = "")
write_csv(core_stability, core_stability_file, na = "")
write_csv(path_stability, path_stability_file, na = "")
write_csv(horizon_sample, horizon_sample_file, na = "")

output_hashes <- c(
  all_coefficients = file_sha256(all_coefficients_file),
  key_terms = file_sha256(key_terms_file),
  core_stability = file_sha256(core_stability_file),
  path_stability = file_sha256(path_stability_file),
  horizon_sample = file_sha256(horizon_sample_file)
)

estimation_audit <- estimation_audit %>%
  mutate(
    all_coefficients_sha256 = output_hashes[["all_coefficients"]],
    key_terms_sha256 = output_hashes[["key_terms"]],
    core_stability_sha256 = output_hashes[["core_stability"]],
    path_stability_sha256 = output_hashes[["path_stability"]],
    horizon_sample_sha256 = output_hashes[["horizon_sample"]]
  )

write_csv(estimation_audit, estimation_audit_file, na = "")

cat("\n============================================================\n")
cat("R2.1 competing-characteristics horse race completed\n")
cat("============================================================\n")
cat("All coefficients: ", all_coefficients_file, "\n", sep = "")
cat("Key terms: ", key_terms_file, "\n", sep = "")
cat("Core stability: ", core_stability_file, "\n", sep = "")
cat("Path stability: ", path_stability_file, "\n", sep = "")
cat("Horizon sample: ", horizon_sample_file, "\n", sep = "")
cat("Audit: ", estimation_audit_file, "\n\n", sep = "")

print(estimation_audit, width = Inf)

cat("\nPre-frozen h=11 core stability:\n")
h11_core_display <- core_stability %>%
  filter(reporting_horizon) %>%
  select(
    model_id,
    baseline_core_estimate,
    augmented_core_estimate,
    estimate_difference,
    estimate_ratio,
    same_sign,
    baseline_conf_low_95,
    baseline_conf_high_95,
    augmented_conf_low_95,
    augmented_conf_high_95
  ) %>%
  as.data.frame()

print(h11_core_display, row.names = FALSE)

cat("\nPath stability:\n")
print(as.data.frame(path_stability), row.names = FALSE)
