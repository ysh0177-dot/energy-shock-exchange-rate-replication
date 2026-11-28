# ==============================================================================
# R2_1_08_audit_competing_traits_design.R
#
# Design-only audit for the six frozen R2.1 competing characteristics.
#
# This script:
#   1. verifies the standardized panel and parameter-file hashes;
#   2. re-asserts the five frozen standardization parameters;
#   3. reproduces the original Model B horizon samples for h = 0:12;
#   4. audits one-at-a-time and two frozen joint design matrices;
#   5. checks exact baseline/augmented key equality, conditional rank,
#      within-country support, and fixed-effect-residualized interaction
#      correlations;
#   6. writes diagnostic CSV files even when a final design hard gate fails.
#
# It does not estimate coefficients, use outcome values in rank/correlation
# diagnostics, select variables, alter the frozen categories, or save a new
# regression panel. The outcome is used only to reproduce each horizon's
# original Model B estimation support.
# ==============================================================================

# ---- 1. Packages -------------------------------------------------------------

required_packages <- c(
  "readr",
  "dplyr",
  "tibble",
  "digest"
)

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
})

# ---- 2. Project-root discovery ----------------------------------------------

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

script_rel <- "scripts_R/audit_competing_traits_design.R"

canonical_script <- normalizePath(
  file.path(package_root, script_rel),
  winslash = "/",
  mustWork = TRUE
)

if (!identical(launch_script, canonical_script)) {
  stop("Launch file does not match canonical path.", call. = FALSE)
}

clean_data_directory <- file.path(
  package_root,
  "data",
  "clean_data"
)

results_table_directory <- file.path(
  package_root,
  "results",
  "tables"
)

dir.create(results_table_directory, recursive = TRUE, showWarnings = FALSE)

# ---- 3. Frozen files, hashes, and constants ---------------------------------

standardized_panel_file <- file.path(
  clean_data_directory,
  "panel_competing_traits_standardized.csv"
)

parameter_file <- file.path(
  results_table_directory,
  "competing_traits_standardization_parameters.csv"
)

individual_output_file <- file.path(
  results_table_directory,
  "competing_traits_design_individual_horizon_audit.csv"
)

joint_output_file <- file.path(
  results_table_directory,
  "competing_traits_design_joint_horizon_audit.csv"
)

summary_output_file <- file.path(
  results_table_directory,
  "competing_traits_design_audit_summary.csv"
)

expected_standardized_panel_sha256 <-
  "e5bbb254dbfbbb5c3728987bfc45653814e4a6808a7489737d7dab5cfd7e482b"

expected_parameter_sha256 <-
  "a0dc8daa7c8ce1e2039f77750db0dd94516a8339611a6eff2fef823a0c206ae3"

expected_full_rows <- 6220L
expected_full_columns <- 46L
expected_h0_rows <- 5520L
expected_countries <- 20L
expected_h0_months <- 276L
horizons <- 0L:12L

parameter_tolerance <- 1e-12
stored_z_tolerance <- 1e-12
correlation_warning_threshold <- 0.80
condition_number_warning_threshold <- 30

allowed_categories <- c(
  "exchange_rate_anchor",
  "monetary_aggregate_target",
  "inflation_targeting",
  "other"
)

reference_category <- "inflation_targeting"

locked_parameters <- tibble::tribble(
  ~source_variable,  ~standardized_variable, ~locked_mean,               ~locked_sd,
  "broad_comm",      "broad_comm_z",         45.065950940196331,         27.214908328171177,
  "nonenergy_comm",  "nonenergy_comm_z",     28.03792817221078,          22.510533922756185,
  "reserve_buffer",  "reserve_buffer_z",     0.14584365479534017,        0.08749572576705901,
  "kaopen",          "kaopen_z",             0.60994194389685341,        0.33270091965574272,
  "nfa_gdp",         "nfa_gdp_z",           -0.17400676956936059,        0.46866782607237345
)

trait_specs <- tibble::tribble(
  ~trait_id,         ~trait_type,   ~main_effect_column,       ~interaction_column,
  "broad_comm",      "continuous", "broad_comm_z",            "shock_x_broad_comm_z",
  "nonenergy_comm",  "continuous", "nonenergy_comm_z",        "shock_x_nonenergy_comm_z",
  "reserve_buffer",  "continuous", "reserve_buffer_z",        "shock_x_reserve_buffer_z",
  "kaopen",          "continuous", "kaopen_z",                "shock_x_kaopen_z",
  "nfa_gdp",         "continuous", "nfa_gdp_z",               "shock_x_nfa_gdp_z",
  "mon_framework_cat", "categorical", "mon_framework_other", "shock_x_mon_framework_other"
)

joint_specs <- list(
  primary = c(
    "broad_comm",
    "reserve_buffer",
    "kaopen",
    "nfa_gdp",
    "mon_framework_cat"
  ),
  discriminant = c(
    "nonenergy_comm",
    "reserve_buffer",
    "kaopen",
    "nfa_gdp",
    "mon_framework_cat"
  )
)

# ---- 4. Helper functions -----------------------------------------------------

assert_file_exists <- function(path) {
  if (!file.exists(path)) {
    stop("Required file does not exist: ", path)
  }
}

file_sha256 <- function(path) {
  tolower(digest::digest(file = path, algo = "sha256"))
}

assert_sha256 <- function(path, expected_hash) {
  observed_hash <- file_sha256(path)
  
  if (!identical(tolower(observed_hash), tolower(expected_hash))) {
    stop(
      "SHA-256 mismatch for ", basename(path),
      ". Expected ", tolower(expected_hash),
      "; observed ", tolower(observed_hash), "."
    )
  }
  
  observed_hash
}

make_sorted_keys <- function(data) {
  data %>%
    transmute(
      iso3 = as.character(.data$iso3),
      date = as.Date(.data$date)
    ) %>%
    arrange(.data$iso3, .data$date)
}

make_key_hash <- function(data) {
  keys <- make_sorted_keys(data)
  key_text <- paste(keys$iso3, format(keys$date, "%Y-%m-%d"), sep = "::")
  digest::digest(paste(key_text, collapse = "\n"), algo = "sha256", serialize = FALSE)
}

compare_key_sets <- function(baseline_data, augmented_data) {
  baseline_keys <- make_sorted_keys(baseline_data)
  augmented_keys <- make_sorted_keys(augmented_data)
  
  baseline_missing_from_augmented <- dplyr::anti_join(
    baseline_keys,
    augmented_keys,
    by = c("iso3", "date")
  )
  
  extra_augmented_keys <- dplyr::anti_join(
    augmented_keys,
    baseline_keys,
    by = c("iso3", "date")
  )
  
  baseline_hash <- make_key_hash(baseline_keys)
  augmented_hash <- make_key_hash(augmented_keys)
  
  list(
    n_obs_baseline = nrow(baseline_keys),
    n_obs_augmented = nrow(augmented_keys),
    baseline_keys_missing_from_augmented = nrow(baseline_missing_from_augmented),
    extra_augmented_keys = nrow(extra_augmented_keys),
    key_hash_baseline = baseline_hash,
    key_hash_augmented = augmented_hash,
    identical_key_set =
      nrow(baseline_keys) == nrow(augmented_keys) &&
      nrow(baseline_missing_from_augmented) == 0L &&
      nrow(extra_augmented_keys) == 0L &&
      identical(baseline_hash, augmented_hash)
  )
}

make_horizon_data <- function(data, horizon) {
  data %>%
    filter(.data$model_ready_main == 1L) %>%
    arrange(.data$iso3, .data$date) %>%
    group_by(.data$iso3) %>%
    mutate(
      lp_response = dplyr::lead(.data$ln_exr, n = horizon) - .data$ln_exr_lag1,
      exposure_lag1y_z_x_gpt_z =
        .data$energy_exposure_lag1y_z * .data$gpt_z,
      mon_framework_other = as.integer(.data$mon_framework_cat == "other"),
      date_fe =
        as.integer(format(.data$date, "%Y")) * 100L +
        as.integer(format(.data$date, "%m"))
    ) %>%
    ungroup()
}

get_baseline_support <- function(data) {
  required_filter_columns <- c(
    "ln_exr_lag1",
    "lp_response",
    "oil_supply_shock_z",
    "gpt_z",
    "energy_exposure_lag1y_z",
    "oil_supply_z_x_exposure_lag1y_z",
    "exposure_lag1y_z_x_gpt_z",
    "oil_supply_z_x_exposure_lag1y_z_x_gpt_z",
    "dln_exr_lag1",
    "dln_exr_lag2"
  )
  
  Reduce(
    `&`,
    lapply(required_filter_columns, function(column_name) {
      values <- data[[column_name]]
      !is.na(values) & is.finite(values)
    })
  )
}

get_trait_vectors <- function(data, trait_id) {
  trait_row <- trait_specs %>%
    filter(.data$trait_id == .env$trait_id)
  
  if (nrow(trait_row) != 1L) {
    stop("Trait specification is not unique for: ", trait_id)
  }
  
  if (identical(trait_row$trait_type[[1]], "continuous")) {
    main_values <- data[[trait_row$main_effect_column[[1]]]]
  } else {
    main_values <- as.integer(data$mon_framework_cat == "other")
  }
  
  interaction_values <- data$oil_supply_shock_z * main_values
  
  list(
    main_values = main_values,
    interaction_values = interaction_values,
    main_effect_column = trait_row$main_effect_column[[1]],
    interaction_column = trait_row$interaction_column[[1]],
    trait_type = trait_row$trait_type[[1]]
  )
}

count_within_varying_countries <- function(data, values) {
  tibble::tibble(
    iso3 = data$iso3,
    value = values
  ) %>%
    group_by(.data$iso3) %>%
    summarise(
      n_distinct_values = dplyr::n_distinct(.data$value),
      .groups = "drop"
    ) %>%
    summarise(
      n_countries_with_within_variation =
        sum(.data$n_distinct_values > 1L),
      .groups = "drop"
    ) %>%
    pull("n_countries_with_within_variation")
}

build_fixed_effect_matrix <- function(data) {
  stats::model.matrix(
    ~ factor(iso3) + factor(date_fe),
    data = data
  )
}

build_baseline_design_matrix <- function(data) {
  cbind(
    build_fixed_effect_matrix(data),
    energy_exposure_lag1y_z = data$energy_exposure_lag1y_z,
    shock_x_exposure = data$oil_supply_z_x_exposure_lag1y_z,
    dln_exr_lag1 = data$dln_exr_lag1,
    dln_exr_lag2 = data$dln_exr_lag2
  )
}

residualize_against <- function(target_matrix, conditioning_matrix) {
  target_matrix <- as.matrix(target_matrix)
  conditioning_matrix <- as.matrix(conditioning_matrix)
  
  conditioning_qr <- qr(conditioning_matrix)
  conditioning_rank <- conditioning_qr$rank
  
  if (conditioning_rank != ncol(conditioning_matrix)) {
    stop(
      "The conditioning matrix is not full column rank: rank ",
      conditioning_rank, " of ", ncol(conditioning_matrix), "."
    )
  }
  
  conditioning_q <- qr.Q(conditioning_qr, complete = FALSE)
  
  target_matrix -
    conditioning_q %*% crossprod(conditioning_q, target_matrix)
}

audit_conditional_design <- function(baseline_matrix, added_matrix) {
  baseline_matrix <- as.matrix(baseline_matrix)
  added_matrix <- as.matrix(added_matrix)
  
  baseline_rank <- qr(baseline_matrix)$rank
  baseline_columns <- ncol(baseline_matrix)
  
  if (baseline_rank != baseline_columns) {
    stop(
      "The baseline Model B1 conditioning matrix is not full column rank: rank ",
      baseline_rank, " of ", baseline_columns, "."
    )
  }
  
  augmented_matrix <- cbind(baseline_matrix, added_matrix)
  augmented_rank <- qr(augmented_matrix)$rank
  rank_increment <- augmented_rank - baseline_rank
  
  residualized_added <- residualize_against(
    added_matrix,
    baseline_matrix
  )
  
  residualized_norms <- sqrt(colSums(residualized_added^2))
  
  if (any(!is.finite(residualized_norms)) || any(residualized_norms <= 0)) {
    minimum_normalized_singular_value <- 0
    normalized_condition_number <- Inf
  } else {
    normalized_residualized_added <- sweep(
      residualized_added,
      MARGIN = 2L,
      STATS = residualized_norms,
      FUN = "/"
    )
    
    normalized_singular_values <- svd(
      normalized_residualized_added,
      nu = 0L,
      nv = 0L
    )$d
    
    minimum_normalized_singular_value <- min(normalized_singular_values)
    
    if (
      !is.finite(minimum_normalized_singular_value) ||
      minimum_normalized_singular_value <= 0
    ) {
      normalized_condition_number <- Inf
    } else {
      normalized_condition_number <-
        max(normalized_singular_values) /
        minimum_normalized_singular_value
    }
  }
  
  list(
    baseline_columns = baseline_columns,
    baseline_rank = baseline_rank,
    added_columns = ncol(added_matrix),
    augmented_columns = ncol(augmented_matrix),
    augmented_rank = augmented_rank,
    rank_increment = rank_increment,
    minimum_normalized_residualized_singular_value =
      minimum_normalized_singular_value,
    normalized_residualized_added_condition_number =
      normalized_condition_number
  )
}

fe_residualized_correlation <- function(data, first_values, second_values) {
  fixed_effect_matrix <- build_fixed_effect_matrix(data)
  
  residualized_values <- residualize_against(
    cbind(
      first = first_values,
      second = second_values
    ),
    fixed_effect_matrix
  )
  
  first_sd <- stats::sd(residualized_values[, "first"])
  second_sd <- stats::sd(residualized_values[, "second"])
  
  if (
    !is.finite(first_sd) ||
    !is.finite(second_sd) ||
    first_sd <= 0 ||
    second_sd <= 0
  ) {
    return(NA_real_)
  }
  
  stats::cor(
    residualized_values[, "first"],
    residualized_values[, "second"]
  )
}

fe_residualized_correlation_matrix <- function(data, interaction_matrix) {
  fixed_effect_matrix <- build_fixed_effect_matrix(data)
  
  residualized_interactions <- residualize_against(
    interaction_matrix,
    fixed_effect_matrix
  )
  
  stats::cor(residualized_interactions)
}

# ---- 5. File and hash gates --------------------------------------------------

assert_file_exists(standardized_panel_file)
assert_file_exists(parameter_file)

observed_standardized_panel_sha256 <- assert_sha256(
  standardized_panel_file,
  expected_standardized_panel_sha256
)

observed_parameter_sha256 <- assert_sha256(
  parameter_file,
  expected_parameter_sha256
)

# ---- 6. Read inputs ----------------------------------------------------------

panel <- readr::read_csv(
  standardized_panel_file,
  col_types = readr::cols(
    date = readr::col_date(format = "%Y-%m-%d"),
    iso3 = readr::col_character(),
    mon_framework_cat = readr::col_character(),
    .default = readr::col_guess()
  ),
  show_col_types = FALSE,
  progress = FALSE
)

parameters <- readr::read_csv(
  parameter_file,
  show_col_types = FALSE,
  progress = FALSE
)

if (nrow(readr::problems(panel)) > 0L) {
  print(readr::problems(panel))
  stop("The standardized panel contains readr parsing problems.")
}

if (nrow(readr::problems(parameters)) > 0L) {
  print(readr::problems(parameters))
  stop("The standardization-parameter file contains readr parsing problems.")
}

# ---- 7. Input-structure gates -----------------------------------------------

required_panel_columns <- c(
  "date",
  "iso3",
  "ln_exr",
  "ln_exr_lag1",
  "dln_exr_lag1",
  "dln_exr_lag2",
  "oil_supply_shock_z",
  "gpt_z",
  "energy_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z",
  "model_ready_main",
  "mon_framework_cat",
  locked_parameters$source_variable,
  locked_parameters$standardized_variable
)

missing_panel_columns <- setdiff(required_panel_columns, names(panel))

if (length(missing_panel_columns) > 0L) {
  stop(
    "The standardized panel is missing required column(s): ",
    paste(missing_panel_columns, collapse = ", ")
  )
}

required_parameter_columns <- c(
  "source_variable",
  "standardized_variable",
  "raw_mean",
  "raw_sd"
)

missing_parameter_columns <- setdiff(
  required_parameter_columns,
  names(parameters)
)

if (length(missing_parameter_columns) > 0L) {
  stop(
    "The parameter file is missing required column(s): ",
    paste(missing_parameter_columns, collapse = ", ")
  )
}

if (nrow(panel) != expected_full_rows) {
  stop("The standardized panel does not contain exactly 6,220 rows.")
}

if (ncol(panel) != expected_full_columns) {
  stop("The standardized panel does not contain exactly 46 columns.")
}

if (anyNA(panel$iso3) || anyNA(panel$date)) {
  stop("At least one standardized-panel iso3/date key failed to parse.")
}

if (anyDuplicated(panel[c("iso3", "date")]) > 0L) {
  stop("The standardized panel contains duplicate iso3-date keys.")
}

if (!all(panel$model_ready_main %in% c(0, 1))) {
  stop("model_ready_main contains a value outside {0,1}.")
}

observed_categories <- sort(unique(stats::na.omit(panel$mon_framework_cat)))
unexpected_categories <- setdiff(observed_categories, allowed_categories)

if (length(unexpected_categories) > 0L) {
  stop(
    "Unexpected mon_framework_cat value(s): ",
    paste(unexpected_categories, collapse = ", ")
  )
}

if (!reference_category %in% observed_categories) {
  stop("The frozen inflation_targeting reference category has no support.")
}

# ---- 8. Reproduce the frozen h=0 support and parameter assertions -----------

h0_data <- make_horizon_data(panel, 0L)
h0_support <- get_baseline_support(h0_data)
h0_sample <- h0_data[h0_support, , drop = FALSE]

if (nrow(h0_sample) != expected_h0_rows) {
  stop("The reproduced h=0 Model B support does not contain 5,520 rows.")
}

if (dplyr::n_distinct(h0_sample$iso3) != expected_countries) {
  stop("The reproduced h=0 Model B support does not contain 20 countries.")
}

if (dplyr::n_distinct(h0_sample$date) != expected_h0_months) {
  stop("The reproduced h=0 Model B support does not contain 276 months.")
}

if (
  min(h0_sample$date) != as.Date("2001-01-01") ||
  max(h0_sample$date) != as.Date("2023-12-01")
) {
  stop("The reproduced h=0 Model B support has the wrong date window.")
}

if (
  anyDuplicated(parameters$source_variable) > 0L ||
  anyDuplicated(parameters$standardized_variable) > 0L
) {
  stop("The standardization-parameter file contains duplicate variable keys.")
}

parameter_assertions <- locked_parameters %>%
  left_join(
    parameters %>%
      select(
        source_variable,
        standardized_variable,
        raw_mean,
        raw_sd
      ),
    by = c("source_variable", "standardized_variable")
  ) %>%
  rowwise() %>%
  mutate(
    recomputed_mean = mean(h0_sample[[.data$source_variable]]),
    recomputed_sd = stats::sd(h0_sample[[.data$source_variable]]),
    stored_z_max_abs_error = max(abs(
      h0_sample[[.data$standardized_variable]] -
        (
          h0_sample[[.data$source_variable]] - .data$locked_mean
        ) / .data$locked_sd
    )),
    parameter_file_mean_passed =
      !is.na(.data$raw_mean) &&
      abs(.data$raw_mean - .data$locked_mean) <= parameter_tolerance,
    parameter_file_sd_passed =
      !is.na(.data$raw_sd) &&
      abs(.data$raw_sd - .data$locked_sd) <= parameter_tolerance,
    recomputed_mean_passed =
      abs(.data$recomputed_mean - .data$locked_mean) <= parameter_tolerance,
    recomputed_sd_passed =
      abs(.data$recomputed_sd - .data$locked_sd) <= parameter_tolerance,
    stored_z_passed =
      is.finite(.data$stored_z_max_abs_error) &&
      .data$stored_z_max_abs_error <= stored_z_tolerance
  ) %>%
  ungroup()

parameter_assertions_passed <-
  nrow(parameter_assertions) == nrow(locked_parameters) &&
  all(parameter_assertions$parameter_file_mean_passed) &&
  all(parameter_assertions$parameter_file_sd_passed) &&
  all(parameter_assertions$recomputed_mean_passed) &&
  all(parameter_assertions$recomputed_sd_passed) &&
  all(parameter_assertions$stored_z_passed)

if (!parameter_assertions_passed) {
  print(parameter_assertions, width = Inf)
  stop("At least one frozen standardization-parameter assertion failed.")
}

# ---- 9. Individual horizon design audit -------------------------------------

individual_rows <- vector("list", length(horizons) * nrow(trait_specs))
individual_row_index <- 0L

for (horizon in horizons) {
  horizon_data <- make_horizon_data(panel, horizon)
  baseline_support <- get_baseline_support(horizon_data)
  baseline_data <- horizon_data[baseline_support, , drop = FALSE]
  expected_horizon_rows <- expected_h0_rows - expected_countries * horizon
  
  for (trait_id in trait_specs$trait_id) {
    individual_row_index <- individual_row_index + 1L
    
    trait_vectors <- get_trait_vectors(horizon_data, trait_id)
    
    augmented_support <-
      baseline_support &
      !is.na(trait_vectors$main_values) &
      is.finite(trait_vectors$main_values) &
      !is.na(trait_vectors$interaction_values) &
      is.finite(trait_vectors$interaction_values)
    
    augmented_data <- horizon_data[augmented_support, , drop = FALSE]
    augmented_trait_vectors <- get_trait_vectors(augmented_data, trait_id)
    
    key_audit <- compare_key_sets(baseline_data, augmented_data)
    
    baseline_matrix <- build_baseline_design_matrix(augmented_data)
    
    added_matrix <- cbind(
      trait_main_effect = augmented_trait_vectors$main_values,
      trait_shock_interaction = augmented_trait_vectors$interaction_values
    )
    
    colnames(added_matrix) <- c(
      trait_vectors$main_effect_column,
      trait_vectors$interaction_column
    )
    
    design_audit <- audit_conditional_design(
      baseline_matrix,
      added_matrix
    )
    
    shock_interaction_correlation <- fe_residualized_correlation(
      augmented_data,
      augmented_data$oil_supply_z_x_exposure_lag1y_z,
      augmented_trait_vectors$interaction_values
    )
    
    n_countries_with_within_variation <-
      count_within_varying_countries(
        augmented_data,
        augmented_trait_vectors$main_values
      )
    
    individual_rows[[individual_row_index]] <- tibble::tibble(
      horizon = horizon,
      trait_id = trait_id,
      trait_type = trait_vectors$trait_type,
      main_effect_column = trait_vectors$main_effect_column,
      interaction_column = trait_vectors$interaction_column,
      expected_horizon_rows = expected_horizon_rows,
      n_obs_baseline = key_audit$n_obs_baseline,
      n_obs_augmented = key_audit$n_obs_augmented,
      baseline_keys_missing_from_augmented =
        key_audit$baseline_keys_missing_from_augmented,
      extra_augmented_keys = key_audit$extra_augmented_keys,
      identical_key_set = key_audit$identical_key_set,
      key_hash_baseline = key_audit$key_hash_baseline,
      key_hash_augmented = key_audit$key_hash_augmented,
      n_countries = dplyr::n_distinct(augmented_data$iso3),
      n_months = dplyr::n_distinct(augmented_data$date),
      n_countries_with_within_variation =
        n_countries_with_within_variation,
      baseline_columns = design_audit$baseline_columns,
      baseline_rank = design_audit$baseline_rank,
      added_columns = design_audit$added_columns,
      augmented_columns = design_audit$augmented_columns,
      augmented_rank = design_audit$augmented_rank,
      rank_increment = design_audit$rank_increment,
      expected_rank_increment = 2L,
      conditional_rank_passed = design_audit$rank_increment == 2L,
      minimum_normalized_residualized_singular_value =
        design_audit$minimum_normalized_residualized_singular_value,
      normalized_residualized_added_condition_number =
        design_audit$normalized_residualized_added_condition_number,
      fe_residualized_correlation_shock_exposure_vs_shock_trait =
        shock_interaction_correlation,
      absolute_fe_residualized_interaction_correlation =
        abs(shock_interaction_correlation),
      high_correlation_flag =
        is.finite(shock_interaction_correlation) &&
        abs(shock_interaction_correlation) >= correlation_warning_threshold,
      conditioning_fragility_flag =
        !is.finite(
          design_audit$normalized_residualized_added_condition_number
        ) ||
        design_audit$normalized_residualized_added_condition_number >=
        condition_number_warning_threshold
    )
  }
}

individual_output <- dplyr::bind_rows(individual_rows)

# ---- 10. Joint horizon design audit -----------------------------------------

joint_rows <- vector("list", length(horizons) * length(joint_specs))
joint_row_index <- 0L

for (horizon in horizons) {
  horizon_data <- make_horizon_data(panel, horizon)
  baseline_support <- get_baseline_support(horizon_data)
  baseline_data <- horizon_data[baseline_support, , drop = FALSE]
  expected_horizon_rows <- expected_h0_rows - expected_countries * horizon
  
  for (joint_name in names(joint_specs)) {
    joint_row_index <- joint_row_index + 1L
    joint_trait_ids <- joint_specs[[joint_name]]
    
    joint_trait_vectors <- lapply(
      joint_trait_ids,
      function(trait_id) get_trait_vectors(horizon_data, trait_id)
    )
    
    names(joint_trait_vectors) <- joint_trait_ids
    
    joint_main_matrix_full <- do.call(
      cbind,
      lapply(joint_trait_vectors, `[[`, "main_values")
    )
    
    joint_interaction_matrix_full <- do.call(
      cbind,
      lapply(joint_trait_vectors, `[[`, "interaction_values")
    )
    
    colnames(joint_main_matrix_full) <- vapply(
      joint_trait_vectors,
      `[[`,
      character(1),
      "main_effect_column"
    )
    
    colnames(joint_interaction_matrix_full) <- vapply(
      joint_trait_vectors,
      `[[`,
      character(1),
      "interaction_column"
    )
    
    joint_augmented_support <-
      baseline_support &
      apply(joint_main_matrix_full, 1L, function(values) {
        all(!is.na(values) & is.finite(values))
      }) &
      apply(joint_interaction_matrix_full, 1L, function(values) {
        all(!is.na(values) & is.finite(values))
      })
    
    joint_data <- horizon_data[joint_augmented_support, , drop = FALSE]
    joint_main_matrix <- joint_main_matrix_full[joint_augmented_support, , drop = FALSE]
    joint_interaction_matrix <-
      joint_interaction_matrix_full[joint_augmented_support, , drop = FALSE]
    
    key_audit <- compare_key_sets(baseline_data, joint_data)
    
    baseline_matrix <- build_baseline_design_matrix(joint_data)
    joint_added_matrix <- cbind(
      joint_main_matrix,
      joint_interaction_matrix
    )
    
    design_audit <- audit_conditional_design(
      baseline_matrix,
      joint_added_matrix
    )
    
    interaction_matrix_for_correlation <- cbind(
      shock_x_exposure = joint_data$oil_supply_z_x_exposure_lag1y_z,
      joint_interaction_matrix
    )
    
    interaction_correlation_matrix <- fe_residualized_correlation_matrix(
      joint_data,
      interaction_matrix_for_correlation
    )
    
    upper_triangle_mask <- upper.tri(interaction_correlation_matrix)
    
    upper_triangle_indices <- which(
      upper_triangle_mask,
      arr.ind = TRUE
    )
    
    upper_triangle_values <- interaction_correlation_matrix[
      upper_triangle_mask
    ]
    
    finite_correlation_positions <- which(
      is.finite(upper_triangle_values)
    )
    
    if (length(finite_correlation_positions) == 0L) {
      maximum_pairwise_correlation_signed <- NA_real_
      maximum_absolute_pairwise_correlation <- NA_real_
      maximum_correlation_pair <- NA_character_
    } else {
      maximum_position_within_finite <- which.max(
        abs(upper_triangle_values[finite_correlation_positions])
      )
      
      maximum_position <- finite_correlation_positions[
        maximum_position_within_finite
      ]
      
      maximum_pairwise_correlation_signed <-
        upper_triangle_values[maximum_position]
      
      maximum_absolute_pairwise_correlation <- abs(
        maximum_pairwise_correlation_signed
      )
      
      maximum_pair_indices <- upper_triangle_indices[
        maximum_position,
        ,
        drop = FALSE
      ]
      
      maximum_correlation_pair <- paste(
        colnames(interaction_correlation_matrix)[
          maximum_pair_indices[1, 1]
        ],
        colnames(interaction_correlation_matrix)[
          maximum_pair_indices[1, 2]
        ],
        sep = " ~ "
      )
    }
    
    joint_rows[[joint_row_index]] <- tibble::tibble(
      horizon = horizon,
      joint_design = joint_name,
      included_traits = paste(joint_trait_ids, collapse = " | "),
      expected_horizon_rows = expected_horizon_rows,
      n_obs_baseline = key_audit$n_obs_baseline,
      n_obs_augmented = key_audit$n_obs_augmented,
      baseline_keys_missing_from_augmented =
        key_audit$baseline_keys_missing_from_augmented,
      extra_augmented_keys = key_audit$extra_augmented_keys,
      identical_key_set = key_audit$identical_key_set,
      key_hash_baseline = key_audit$key_hash_baseline,
      key_hash_augmented = key_audit$key_hash_augmented,
      n_countries = dplyr::n_distinct(joint_data$iso3),
      n_months = dplyr::n_distinct(joint_data$date),
      baseline_columns = design_audit$baseline_columns,
      baseline_rank = design_audit$baseline_rank,
      added_columns = design_audit$added_columns,
      augmented_columns = design_audit$augmented_columns,
      augmented_rank = design_audit$augmented_rank,
      rank_increment = design_audit$rank_increment,
      expected_rank_increment = 10L,
      conditional_rank_passed = design_audit$rank_increment == 10L,
      minimum_normalized_residualized_singular_value =
        design_audit$minimum_normalized_residualized_singular_value,
      normalized_residualized_added_condition_number =
        design_audit$normalized_residualized_added_condition_number,
      maximum_correlation_pair = maximum_correlation_pair,
      maximum_pairwise_fe_residualized_interaction_correlation_signed =
        maximum_pairwise_correlation_signed,
      maximum_absolute_pairwise_fe_residualized_interaction_correlation =
        maximum_absolute_pairwise_correlation,
      high_correlation_flag =
        is.finite(maximum_absolute_pairwise_correlation) &&
        maximum_absolute_pairwise_correlation >=
        correlation_warning_threshold,
      conditioning_fragility_flag =
        !is.finite(
          design_audit$normalized_residualized_added_condition_number
        ) ||
        design_audit$normalized_residualized_added_condition_number >=
        condition_number_warning_threshold
    )
  }
}

joint_output <- dplyr::bind_rows(joint_rows)

# ---- 11. Final hard gates ----------------------------------------------------

expected_individual_design_rows <-
  nrow(trait_specs) * length(horizons)

expected_joint_design_rows <-
  length(joint_specs) * length(horizons)

individual_row_count_passed <-
  nrow(individual_output) == expected_individual_design_rows

joint_row_count_passed <-
  nrow(joint_output) == expected_joint_design_rows

individual_horizon_row_counts_passed <- all(
  individual_output$n_obs_baseline ==
    individual_output$expected_horizon_rows &
    individual_output$n_obs_augmented ==
    individual_output$expected_horizon_rows
)

joint_horizon_row_counts_passed <- all(
  joint_output$n_obs_baseline == joint_output$expected_horizon_rows &
    joint_output$n_obs_augmented == joint_output$expected_horizon_rows
)

individual_key_support_passed <- all(
  individual_output$identical_key_set &
    individual_output$baseline_keys_missing_from_augmented == 0L &
    individual_output$extra_augmented_keys == 0L
)

joint_key_support_passed <- all(
  joint_output$identical_key_set &
    joint_output$baseline_keys_missing_from_augmented == 0L &
    joint_output$extra_augmented_keys == 0L
)

individual_rank_passed <- all(
  individual_output$conditional_rank_passed &
    individual_output$baseline_rank == individual_output$baseline_columns &
    individual_output$added_columns == 2L
)

joint_rank_passed <- all(
  joint_output$conditional_rank_passed &
    joint_output$baseline_rank == joint_output$baseline_columns &
    joint_output$added_columns == 10L
)

all_hard_gates_passed <- all(c(
  identical(
    tolower(observed_standardized_panel_sha256),
    tolower(expected_standardized_panel_sha256)
  ),
  identical(
    tolower(observed_parameter_sha256),
    tolower(expected_parameter_sha256)
  ),
  parameter_assertions_passed,
  nrow(h0_sample) == expected_h0_rows,
  dplyr::n_distinct(h0_sample$iso3) == expected_countries,
  dplyr::n_distinct(h0_sample$date) == expected_h0_months,
  individual_row_count_passed,
  joint_row_count_passed,
  individual_horizon_row_counts_passed,
  joint_horizon_row_counts_passed,
  individual_key_support_passed,
  joint_key_support_passed,
  individual_rank_passed,
  joint_rank_passed
))

# ---- 12. Summary audit -------------------------------------------------------

summary_output <- tibble::tibble(
  script = "R2_1_08_audit_competing_traits_design.R",
  audit_stage = paste0(
    "Design-only audit; no coefficient estimation, specification selection, ",
    "dummy recoding, or regression-panel output"
  ),
  standardized_panel_file = basename(standardized_panel_file),
  standardized_panel_sha256 = observed_standardized_panel_sha256,
  standardized_panel_sha256_passed = identical(
    tolower(observed_standardized_panel_sha256),
    tolower(expected_standardized_panel_sha256)
  ),
  parameter_file = basename(parameter_file),
  parameter_file_sha256 = observed_parameter_sha256,
  parameter_file_sha256_passed = identical(
    tolower(observed_parameter_sha256),
    tolower(expected_parameter_sha256)
  ),
  parameter_assertions_passed = parameter_assertions_passed,
  parameter_assertion_tolerance = parameter_tolerance,
  stored_z_assertion_tolerance = stored_z_tolerance,
  full_panel_rows = nrow(panel),
  full_panel_columns = ncol(panel),
  h0_rows = nrow(h0_sample),
  h0_countries = dplyr::n_distinct(h0_sample$iso3),
  h0_months = dplyr::n_distinct(h0_sample$date),
  h0_first_month = format(min(h0_sample$date), "%Y-%m-%d"),
  h0_last_month = format(max(h0_sample$date), "%Y-%m-%d"),
  horizons = paste(horizons, collapse = " | "),
  individual_design_rows = nrow(individual_output),
  expected_individual_design_rows = expected_individual_design_rows,
  individual_row_count_passed = individual_row_count_passed,
  joint_design_rows = nrow(joint_output),
  expected_joint_design_rows = expected_joint_design_rows,
  joint_row_count_passed = joint_row_count_passed,
  individual_horizon_row_counts_passed =
    individual_horizon_row_counts_passed,
  joint_horizon_row_counts_passed = joint_horizon_row_counts_passed,
  individual_key_support_passed = individual_key_support_passed,
  joint_key_support_passed = joint_key_support_passed,
  individual_conditional_rank_passed = individual_rank_passed,
  joint_conditional_rank_passed = joint_rank_passed,
  correlation_warning_threshold = correlation_warning_threshold,
  condition_number_warning_threshold = condition_number_warning_threshold,
  individual_high_correlation_flags =
    sum(individual_output$high_correlation_flag, na.rm = TRUE),
  individual_conditioning_fragility_flags =
    sum(individual_output$conditioning_fragility_flag, na.rm = TRUE),
  joint_high_correlation_flags =
    sum(joint_output$high_correlation_flag, na.rm = TRUE),
  joint_conditioning_fragility_flags =
    sum(joint_output$conditioning_fragility_flag, na.rm = TRUE),
  rank_conditioning_set = paste0(
    "Country fixed effects, date fixed effects, energy_exposure_lag1y_z, ",
    "Shock x Exposure, dln_exr_lag1, and dln_exr_lag2"
  ),
  condition_number_definition = paste0(
    "Condition number of the added design columns after residualizing against ",
    "country fixed effects, date fixed effects, energy_exposure_lag1y_z, ",
    "Shock x Exposure, dln_exr_lag1, and dln_exr_lag2, with each residualized ",
    "added column normalized to unit Euclidean norm"
  ),
  correlation_definition = paste0(
    "Pearson correlation between Shock x Exposure and Shock x rival after ",
    "residualizing both interaction columns against country and date fixed ",
    "effects only. Joint diagnostics report the maximum absolute pairwise ",
    "correlation, its signed value, and the corresponding pair."
  ),
  outcome_use_boundary = paste0(
    "The outcome is used only to reproduce the original horizon-specific Model B ",
    "support. No outcome values enter rank, singular-value, condition-number, ",
    "or interaction-correlation calculations."
  ),
  matched_support_rule = paste0(
    "For every horizon and rival design, baseline and augmented iso3-date keys ",
    "must match exactly by bidirectional anti-join and stable SHA-256 key hash."
  ),
  monetary_framework_design = paste0(
    "The frozen four-category source field is retained. Because only ",
    "inflation_targeting and other have support, the design contains one other ",
    "indicator and its Shock interaction, with inflation_targeting as reference."
  ),
  monetary_framework_interpretation = paste0(
    "The estimable contrast is other relative to inflation_targeting; it is not ",
    "a separately estimated four-category framework comparison."
  ),
  joint_design_rule = paste0(
    "Primary uses broad_comm; discriminant substitutes nonenergy_comm. The two ",
    "commodity measures never enter the same joint design."
  ),
  warning_flag_interpretation = paste0(
    "Correlation and conditioning flags are descriptive design diagnostics only. ",
    "They do not trigger variable deletion, category changes, or specification ",
    "selection."
  ),
  all_hard_gates_passed = all_hard_gates_passed,
  regression_status = "Not performed in this script",
  regression_panel_output_status = "No new regression panel written",
  gate_failure_behavior = paste0(
    "The three audit CSV files are written before the final hard-gate stop so ",
    "that any failed design check remains inspectable. Do not proceed to ",
    "estimation when all_hard_gates_passed is FALSE."
  )
)

# ---- 13. Write audit files, then enforce the final gate ----------------------

readr::write_csv(individual_output, individual_output_file, na = "")
readr::write_csv(joint_output, joint_output_file, na = "")
readr::write_csv(summary_output, summary_output_file, na = "")

cat("\n============================================================\n")
cat("R2.1 competing-traits design audit completed\n")
cat("============================================================\n")
cat("Individual audit: ", individual_output_file, "\n", sep = "")
cat("Joint audit: ", joint_output_file, "\n", sep = "")
cat("Summary audit: ", summary_output_file, "\n\n", sep = "")

print(summary_output, width = Inf)

cat("\nIndividual design flags by trait:\n")
print(
  individual_output %>%
    group_by(.data$trait_id) %>%
    summarise(
      minimum_within_varying_countries =
        min(.data$n_countries_with_within_variation),
      maximum_absolute_fe_residualized_interaction_correlation =
        max(
          .data$absolute_fe_residualized_interaction_correlation,
          na.rm = TRUE
        ),
      maximum_normalized_condition_number =
        max(
          .data$normalized_residualized_added_condition_number,
          na.rm = TRUE
        ),
      high_correlation_flags = sum(.data$high_correlation_flag, na.rm = TRUE),
      conditioning_fragility_flags =
        sum(.data$conditioning_fragility_flag, na.rm = TRUE),
      .groups = "drop"
    ),
  width = Inf
)

cat("\nJoint design diagnostics:\n")
print(
  joint_output %>%
    select(
      horizon,
      joint_design,
      n_obs_augmented,
      rank_increment,
      normalized_residualized_added_condition_number,
      maximum_correlation_pair,
      maximum_pairwise_fe_residualized_interaction_correlation_signed,
      maximum_absolute_pairwise_fe_residualized_interaction_correlation,
      high_correlation_flag,
      conditioning_fragility_flag
    ),
  width = Inf
)

if (!all_hard_gates_passed) {
  stop(
    "At least one R2.1 design hard gate failed. Audit files were written; ",
    "do not proceed to estimation."
  )
}
