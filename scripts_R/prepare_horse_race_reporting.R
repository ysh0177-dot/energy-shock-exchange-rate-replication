# ============================================================
# R2_1_10_prepare_horse_race_reporting.R
#
# Prepare the frozen R2.1 horse-race reporting tables and the
# long-form input for the later Python figure script.
#
# This script:
# - reads only the five formally audited R2.1 result CSV files;
# - verifies their frozen SHA-256 hashes before reading them;
# - rechecks the estimation, sample, model-composition, and
#   cross-file consistency gates;
# - prepares the pre-frozen h = 11 core reporting table;
# - prepares the h = 11 rival-interaction companion table;
# - prepares 13-horizon long-form plotting data for R2_1_11;
# - writes a reporting audit containing input and output hashes.
#
# This script does not:
# - re-estimate any regression;
# - read the 884-row all-coefficients file;
# - recalculate or overwrite any standardization scale;
# - select a horizon or model after viewing the new results;
# - test differences between coefficients from separate models;
# - adjust p-values;
# - draw or edit a figure.
# ============================================================


# ============================================================
# 1. Required packages
# ============================================================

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
    "Install the required package(s) before running this script: ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tibble)
})


# ============================================================
# 2. Locate replication package root
# ============================================================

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

script_rel <- "scripts_R/prepare_horse_race_reporting.R"

canonical_script <- normalizePath(
  file.path(package_root, script_rel),
  winslash = "/",
  mustWork = TRUE
)

if (!identical(launch_script, canonical_script)) {
  stop("Launch file does not match canonical path.", call. = FALSE)
}

table_directory <- file.path(package_root, "results", "tables")

if (!dir.exists(table_directory)) {
  stop("The results/tables directory does not exist.", call. = FALSE)
}


# ============================================================
# 3. Frozen inputs, hashes, and outputs
# ============================================================

input_files <- c(
  core_stability = file.path(
    table_directory,
    "horse_race_core_stability.csv"
  ),
  path_stability = file.path(
    table_directory,
    "horse_race_path_stability.csv"
  ),
  key_terms = file.path(
    table_directory,
    "horse_race_key_terms.csv"
  ),
  horizon_sample = file.path(
    table_directory,
    "horse_race_horizon_sample.csv"
  ),
  estimation_audit = file.path(
    table_directory,
    "horse_race_estimation_audit.csv"
  )
)

expected_input_sha256 <- c(
  core_stability =
    "9f7a76a0cb0f28b9ff1ddf1835f83206a8fa2b923b6ddb7ddaa8306b85359648",
  path_stability =
    "afac80d0cbd15d11c875014b79f5ad89945c157cad95443844266fe5cb36a8fa",
  key_terms =
    "37f8606fa7198fd68b4a9f20beff224fbcb98c86edc876c8ccb11c17c29f451c",
  horizon_sample =
    "8467a36eb9513a339cc2f5af894efd63888f27188b657d7a0601cde6bf28fa03",
  estimation_audit =
    "be4cd1e1bbf61c403688eeb503786f2428ec2797bf88b7450b8bed89f3469b61"
)

core_reporting_file <- file.path(
  table_directory,
  "horse_race_h11_core_reporting.csv"
)

rival_reporting_file <- file.path(
  table_directory,
  "horse_race_h11_rival_interactions.csv"
)

plot_data_file <- file.path(
  table_directory,
  "horse_race_plot_data.csv"
)

reporting_audit_file <- file.path(
  table_directory,
  "horse_race_reporting_audit.csv"
)

reporting_horizon <- 11L
horizons <- 0L:12L
expected_countries <- 20L
expected_h0_rows <- 5520L
display_scale_multiplier <- 100
numeric_tolerance <- 1e-12
# This exact value is stored in the hash-frozen R2_1_09 estimation audit and
# is rechecked below before it is used to validate estimate_ratio.
ratio_denominator_tolerance <- 1e-10


# ============================================================
# 4. Frozen model order, composition, and labels
# ============================================================

# The exact model_class and joint_design strings below are the values stored
# in the hash-frozen R2_1_09 outputs. Section 7 rechecks all four source files
# against this registry before any reporting table is constructed.
model_meta <- tibble::tribble(
  ~model_id, ~display_order, ~model_label, ~reporting_group, ~model_class_frozen, ~joint_design_frozen,
  "B1_baseline", 0L, "Baseline B1", "Baseline", "baseline", "",
  "HR_broad_comm", 1L, "Broad commodity dependence", "Individual", "individual", "",
  "HR_nonenergy_comm", 2L, "Non-energy commodity dependence", "Individual: discriminant", "individual_discriminant", "",
  "HR_reserve_buffer", 3L, "Reserve buffer", "Individual", "individual", "",
  "HR_kaopen", 4L, "Capital-account openness", "Individual", "individual", "",
  "HR_nfa_gdp", 5L, "Net foreign assets / GDP", "Individual", "individual", "",
  "HR_mon_framework", 6L, "Monetary framework: other vs inflation targeting", "Individual", "individual", "",
  "HR_joint_primary", 7L, "Joint model: broad commodity measure", "Joint", "joint", "primary",
  "HR_joint_discriminant", 8L, "Joint model: non-energy commodity measure", "Joint", "joint", "discriminant"
)

model_traits <- list(
  B1_baseline = character(),
  HR_broad_comm = "broad_comm",
  HR_nonenergy_comm = "nonenergy_comm",
  HR_reserve_buffer = "reserve_buffer",
  HR_kaopen = "kaopen",
  HR_nfa_gdp = "nfa_gdp",
  HR_mon_framework = "mon_framework_cat",
  HR_joint_primary = c(
    "broad_comm",
    "reserve_buffer",
    "kaopen",
    "nfa_gdp",
    "mon_framework_cat"
  ),
  HR_joint_discriminant = c(
    "nonenergy_comm",
    "reserve_buffer",
    "kaopen",
    "nfa_gdp",
    "mon_framework_cat"
  )
)

trait_order <- c(
  broad_comm = 1L,
  nonenergy_comm = 2L,
  reserve_buffer = 3L,
  kaopen = 4L,
  nfa_gdp = 5L,
  mon_framework_cat = 6L
)

trait_labels <- c(
  broad_comm = "Broad commodity dependence",
  nonenergy_comm = "Non-energy commodity dependence",
  reserve_buffer = "Reserve buffer",
  kaopen = "Capital-account openness",
  nfa_gdp = "Net foreign assets / GDP",
  mon_framework_cat = "Other vs inflation targeting"
)

expected_model_ids <- names(model_traits)
expected_augmented_model_ids <- setdiff(
  expected_model_ids,
  "B1_baseline"
)

model_meta <- model_meta %>%
  mutate(
    n_competing_traits = vapply(
      .data$model_id,
      function(model_id) length(model_traits[[model_id]]),
      integer(1)
    )
  )


# ============================================================
# 5. Validation helpers
# ============================================================

sha256_file <- function(file_path) {
  tolower(digest::digest(file = file_path, algo = "sha256"))
}

assert_file_hash <- function(file_path, expected_hash) {
  if (!file.exists(file_path)) {
    stop("Required input does not exist: ", file_path, call. = FALSE)
  }
  
  observed_hash <- sha256_file(file_path)
  
  if (!identical(tolower(observed_hash), tolower(expected_hash))) {
    stop(
      "SHA-256 mismatch for ", basename(file_path),
      ". Expected ", tolower(expected_hash),
      "; observed ", tolower(observed_hash), ".",
      call. = FALSE
    )
  }
  
  observed_hash
}

read_csv_as_character <- function(file_path) {
  readr::read_csv(
    file_path,
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE,
    progress = FALSE,
    name_repair = "minimal"
  )
}

require_columns <- function(data, required_columns, label) {
  missing_columns <- setdiff(required_columns, names(data))
  
  if (length(missing_columns) > 0L) {
    stop(
      label,
      " has an unexpected schema. Missing column(s): ",
      paste(missing_columns, collapse = ", "),
      ". Actual columns: ",
      paste(names(data), collapse = " | "),
      call. = FALSE
    )
  }
}

parse_logical_strict <- function(values, label) {
  normalized <- toupper(trimws(values))
  
  invalid <- is.na(normalized) | !normalized %in% c("TRUE", "FALSE")
  
  if (any(invalid)) {
    stop(
      label,
      " contains a missing or invalid TRUE/FALSE value.",
      call. = FALSE
    )
  }
  
  normalized == "TRUE"
}

parse_logical_optional <- function(values, label) {
  trimmed <- trimws(ifelse(is.na(values), "", values))
  normalized <- toupper(trimmed)
  missing <- !nzchar(trimmed)
  invalid <- !missing & !normalized %in% c("TRUE", "FALSE")
  
  if (any(invalid)) {
    stop(
      label,
      " contains an invalid nonmissing TRUE/FALSE value.",
      call. = FALSE
    )
  }
  
  output <- rep(NA, length(values))
  output[!missing] <- normalized[!missing] == "TRUE"
  output
}

coerce_numeric_required <- function(values, label) {
  converted <- suppressWarnings(as.numeric(values))
  
  if (any(is.na(converted))) {
    stop(
      label,
      " contains a missing or nonnumeric value.",
      call. = FALSE
    )
  }
  
  if (any(!is.finite(converted))) {
    stop(label, " contains a nonfinite value.", call. = FALSE)
  }
  
  converted
}

coerce_numeric_optional <- function(values, label) {
  nonmissing_source <- !is.na(values) & nzchar(trimws(values))
  converted <- suppressWarnings(as.numeric(values))
  
  invalid <- nonmissing_source & is.na(converted)
  
  if (any(invalid)) {
    stop(label, " contains a nonnumeric value.", call. = FALSE)
  }
  
  if (any(!is.na(converted) & !is.finite(converted))) {
    stop(label, " contains a nonfinite value.", call. = FALSE)
  }
  
  converted
}

coerce_date_strict <- function(values, label) {
  converted <- as.Date(values, format = "%Y-%m-%d")
  
  if (
    any(is.na(converted)) ||
    any(format(converted, "%Y-%m-%d") != values)
  ) {
    stop(
      label,
      " failed strict YYYY-MM-DD parsing.",
      call. = FALSE
    )
  }
  
  converted
}

assert_close <- function(actual, expected, label) {
  if (
    length(actual) != 1L ||
    length(expected) != 1L ||
    !is.finite(actual) ||
    !is.finite(expected)
  ) {
    stop(label, " contains a nonfinite value.", call. = FALSE)
  }
  
  if (abs(actual - expected) > numeric_tolerance) {
    stop(
      label,
      " mismatch. Actual = ", format(actual, digits = 17),
      "; expected = ", format(expected, digits = 17), ".",
      call. = FALSE
    )
  }
}

same_set <- function(actual, expected) {
  setequal(as.character(actual), as.character(expected))
}


# ============================================================
# 6. Verify input hashes before reading
# ============================================================

observed_input_sha256 <- vapply(
  names(input_files),
  function(input_name) {
    assert_file_hash(
      input_files[[input_name]],
      expected_input_sha256[[input_name]]
    )
  },
  character(1),
  USE.NAMES = TRUE
)

expected_input_sha256_aligned <-
  expected_input_sha256[names(observed_input_sha256)]

if (anyNA(expected_input_sha256_aligned)) {
  stop(
    "The expected hash registry is missing at least one named input.",
    call. = FALSE
  )
}

input_hash_checks_passed <- all(
  tolower(unname(observed_input_sha256)) ==
    tolower(unname(expected_input_sha256_aligned))
)

if (!input_hash_checks_passed) {
  stop("At least one frozen input hash check failed.", call. = FALSE)
}

core <- read_csv_as_character(input_files[["core_stability"]])
path_stability <- read_csv_as_character(input_files[["path_stability"]])
key <- read_csv_as_character(input_files[["key_terms"]])
sample_audit <- read_csv_as_character(input_files[["horizon_sample"]])
estimation_audit <- read_csv_as_character(input_files[["estimation_audit"]])


# ============================================================
# 7. Input schemas and formal estimation gates
# ============================================================

required_core_columns <- c(
  "model_id", "model_class", "joint_design", "horizon",
  "augmented_core_estimate", "augmented_core_std_error",
  "augmented_conf_low_95", "augmented_conf_high_95",
  "augmented_core_p_value", "n_obs", "first_date", "last_date",
  "baseline_core_estimate", "baseline_core_std_error",
  "baseline_conf_low_95", "baseline_conf_high_95",
  "baseline_core_p_value", "reporting_horizon", "estimate_difference",
  "estimate_ratio", "same_sign", "difference_inference"
)

required_path_columns <- c(
  "model_id", "model_class", "joint_design", "n_horizons",
  "path_correlation", "path_rmse", "maximum_absolute_path_deviation",
  "sign_consistent_horizons", "sign_undefined_horizons",
  "baseline_absolute_peak_horizon",
  "baseline_estimate_at_absolute_peak",
  "augmented_absolute_peak_horizon",
  "augmented_estimate_at_absolute_peak", "baseline_h11_estimate",
  "augmented_h11_estimate", "peak_tie_rule",
  "difference_metrics_inference"
)

required_key_columns <- c(
  "model_id", "model_class", "joint_design", "horizon",
  "reporting_horizon", "rival_trait_id", "core_term", "core_estimate",
  "core_std_error", "core_conf_low_95", "core_conf_high_95",
  "core_p_value", "rival_interaction_term",
  "rival_interaction_estimate", "rival_interaction_std_error",
  "rival_interaction_conf_low_95", "rival_interaction_conf_high_95",
  "rival_interaction_p_value",
  "fe_residualized_interaction_correlation",
  "n_countries_with_within_variation", "n_obs", "first_date", "last_date"
)

required_sample_columns <- c(
  "model_id", "model_class", "joint_design", "horizon",
  "expected_horizon_rows", "baseline_input_rows", "model_input_rows",
  "model_n_obs", "nobs_method", "baseline_keys_missing_from_model",
  "extra_model_keys", "baseline_key_hash", "model_key_hash",
  "identical_key_set", "n_countries", "n_months", "first_date",
  "last_date", "collin_var", "no_collinear_terms_dropped"
)

required_estimation_audit_columns <- c(
  "fixest_version", "confidence_interval",
  "required_confidence_interval_method", "required_nobs_method", "vcov",
  "fixed_effects", "scale_gates_passed",
  "baseline_reproduction_gate_passed", "baseline_sample_metadata_passed",
  "reporting_horizon", "reporting_horizon_gate_passed", "n_models",
  "n_horizons", "estimation_count", "expected_estimation_count",
  "sample_gates_passed", "nobs_method_gate_passed",
  "models_using_nobs_fallback", "collin_gate_passed",
  "models_with_collin_var", "ci_method_gate_passed",
  "coefficient_numeric_gate_passed", "all_coefficients_rows",
  "expected_all_coefficients_rows", "key_terms_rows",
  "expected_key_terms_rows", "core_stability_rows",
  "expected_core_stability_rows", "path_stability_rows",
  "expected_path_stability_rows", "result_shape_gates_passed",
  "ratio_denominator_tolerance",
  "all_hard_gates_passed", "formal_horse_race_outputs_written",
  "key_terms_sha256", "core_stability_sha256", "path_stability_sha256",
  "horizon_sample_sha256", "all_coefficients_sha256"
)

require_columns(core, required_core_columns, "core_stability")
require_columns(path_stability, required_path_columns, "path_stability")
require_columns(key, required_key_columns, "key_terms")
require_columns(sample_audit, required_sample_columns, "horizon_sample")
require_columns(
  estimation_audit,
  required_estimation_audit_columns,
  "estimation_audit"
)

model_identity_rows <- bind_rows(
  core %>%
    transmute(
      source_file = "core_stability",
      model_id = .data$model_id,
      model_class = .data$model_class,
      joint_design = .data$joint_design
    ),
  path_stability %>%
    transmute(
      source_file = "path_stability",
      model_id = .data$model_id,
      model_class = .data$model_class,
      joint_design = .data$joint_design
    ),
  key %>%
    transmute(
      source_file = "key_terms",
      model_id = .data$model_id,
      model_class = .data$model_class,
      joint_design = .data$joint_design
    ),
  sample_audit %>%
    transmute(
      source_file = "horizon_sample",
      model_id = .data$model_id,
      model_class = .data$model_class,
      joint_design = .data$joint_design
    )
) %>%
  mutate(
    model_class = if_else(
      is.na(.data$model_class),
      "",
      trimws(.data$model_class)
    ),
    joint_design = if_else(
      is.na(.data$joint_design),
      "",
      trimws(.data$joint_design)
    )
  ) %>%
  distinct()

blank_model_class_rows <- model_identity_rows %>%
  filter(!nzchar(.data$model_class))

if (nrow(blank_model_class_rows) > 0L) {
  print(blank_model_class_rows, n = Inf, width = 160)
  stop(
    "model_class must be nonmissing and nonblank in every frozen input.",
    call. = FALSE
  )
}

model_identity_conflicts <- model_identity_rows %>%
  distinct(.data$model_id, .data$model_class, .data$joint_design) %>%
  count(.data$model_id, name = "n_identities") %>%
  filter(.data$n_identities != 1L)

if (nrow(model_identity_conflicts) > 0L) {
  print(model_identity_conflicts, n = Inf, width = 160)
  stop(
    "At least one model has inconsistent model_class or joint_design labels across the frozen inputs.",
    call. = FALSE
  )
}

observed_model_identity <- model_identity_rows %>%
  distinct(.data$model_id, .data$model_class, .data$joint_design)

expected_model_identity <- model_meta %>%
  transmute(
    model_id = .data$model_id,
    model_class = .data$model_class_frozen,
    joint_design = .data$joint_design_frozen
  )

unexpected_model_identity <- anti_join(
  observed_model_identity,
  expected_model_identity,
  by = c("model_id", "model_class", "joint_design")
)

missing_model_identity <- anti_join(
  expected_model_identity,
  observed_model_identity,
  by = c("model_id", "model_class", "joint_design")
)

model_identity_gate_passed <-
  nrow(unexpected_model_identity) == 0L &&
  nrow(missing_model_identity) == 0L

if (!model_identity_gate_passed) {
  if (nrow(unexpected_model_identity) > 0L) {
    cat("\nUnexpected model identity labels:\n")
    print(unexpected_model_identity, n = Inf, width = 160)
  }
  
  if (nrow(missing_model_identity) > 0L) {
    cat("\nMissing frozen model identity labels:\n")
    print(missing_model_identity, n = Inf, width = 160)
  }
  
  stop(
    "The source model identity labels do not match the frozen reporting registry.",
    call. = FALSE
  )
}

if (nrow(estimation_audit) != 1L) {
  stop("estimation_audit must contain exactly one row.", call. = FALSE)
}

required_true_audit_fields <- c(
  "scale_gates_passed",
  "baseline_reproduction_gate_passed",
  "baseline_sample_metadata_passed",
  "reporting_horizon_gate_passed",
  "sample_gates_passed",
  "nobs_method_gate_passed",
  "collin_gate_passed",
  "ci_method_gate_passed",
  "coefficient_numeric_gate_passed",
  "result_shape_gates_passed",
  "all_hard_gates_passed",
  "formal_horse_race_outputs_written"
)

estimation_gate_values <- vapply(
  required_true_audit_fields,
  function(field) {
    parse_logical_strict(
      estimation_audit[[field]],
      paste0("estimation_audit.", field)
    )[[1L]]
  },
  logical(1),
  USE.NAMES = TRUE
)

estimation_hard_gates_reconfirmed <- all(estimation_gate_values)

if (!estimation_hard_gates_reconfirmed) {
  stop(
    "Frozen estimation audit gate(s) failed: ",
    paste(names(estimation_gate_values)[!estimation_gate_values], collapse = ", "),
    call. = FALSE
  )
}

expected_audit_text <- c(
  fixest_version = "0.14.0",
  confidence_interval = "Two-sided 95%",
  required_confidence_interval_method = "fixest::confint(level = 0.95)",
  required_nobs_method = "stats::nobs",
  vcov = "Two-way clustered by iso3 and date_fe",
  fixed_effects = "iso3 and date_fe"
)

for (field in names(expected_audit_text)) {
  if (!identical(
    trimws(estimation_audit[[field]][[1L]]),
    expected_audit_text[[field]]
  )) {
    stop(
      "Unexpected estimation-audit value for ", field, ".",
      call. = FALSE
    )
  }
}

expected_audit_counts <- c(
  reporting_horizon = 11,
  n_models = 9,
  n_horizons = 13,
  estimation_count = 117,
  expected_estimation_count = 117,
  models_using_nobs_fallback = 0,
  models_with_collin_var = 0,
  all_coefficients_rows = 884,
  expected_all_coefficients_rows = 884,
  key_terms_rows = 221,
  expected_key_terms_rows = 221,
  core_stability_rows = 104,
  expected_core_stability_rows = 104,
  path_stability_rows = 8,
  expected_path_stability_rows = 8
)

for (field in names(expected_audit_counts)) {
  observed <- coerce_numeric_required(
    estimation_audit[[field]],
    paste0("estimation_audit.", field)
  )
  
  if (!identical(as.integer(observed[[1L]]), as.integer(expected_audit_counts[[field]]))) {
    stop(
      "Unexpected estimation-audit count for ", field,
      ". Expected ", expected_audit_counts[[field]],
      "; observed ", observed[[1L]], ".",
      call. = FALSE
    )
  }
}

observed_ratio_denominator_tolerance <- coerce_numeric_required(
  estimation_audit$ratio_denominator_tolerance,
  "estimation_audit.ratio_denominator_tolerance"
)[[1L]]

assert_close(
  observed_ratio_denominator_tolerance,
  ratio_denominator_tolerance,
  "estimation_audit.ratio_denominator_tolerance"
)

audit_hash_links <- c(
  key_terms_sha256 = observed_input_sha256[["key_terms"]],
  core_stability_sha256 = observed_input_sha256[["core_stability"]],
  path_stability_sha256 = observed_input_sha256[["path_stability"]],
  horizon_sample_sha256 = observed_input_sha256[["horizon_sample"]]
)

for (field in names(audit_hash_links)) {
  if (!identical(
    tolower(estimation_audit[[field]][[1L]]),
    tolower(audit_hash_links[[field]])
  )) {
    stop("Audit-to-output hash link failed for ", field, ".", call. = FALSE)
  }
}


# ============================================================
# 8. Strict types and horizon-sample validation
# ============================================================

core$reporting_horizon <- parse_logical_strict(
  core$reporting_horizon,
  "core.reporting_horizon"
)
core$same_sign <- parse_logical_optional(core$same_sign, "core.same_sign")
key$reporting_horizon <- parse_logical_strict(
  key$reporting_horizon,
  "key.reporting_horizon"
)
sample_audit$identical_key_set <- parse_logical_strict(
  sample_audit$identical_key_set,
  "sample.identical_key_set"
)
sample_audit$no_collinear_terms_dropped <- parse_logical_strict(
  sample_audit$no_collinear_terms_dropped,
  "sample.no_collinear_terms_dropped"
)

core_numeric_columns <- c(
  "horizon", "augmented_core_estimate", "augmented_core_std_error",
  "augmented_conf_low_95", "augmented_conf_high_95",
  "augmented_core_p_value", "n_obs", "baseline_core_estimate",
  "baseline_core_std_error", "baseline_conf_low_95",
  "baseline_conf_high_95", "baseline_core_p_value",
  "estimate_difference"
)

for (column in core_numeric_columns) {
  core[[column]] <- coerce_numeric_required(
    core[[column]],
    paste0("core.", column)
  )
}

core$estimate_ratio <- coerce_numeric_optional(
  core$estimate_ratio,
  "core.estimate_ratio"
)

path_numeric_columns <- c(
  "n_horizons", "path_correlation", "path_rmse",
  "maximum_absolute_path_deviation", "sign_consistent_horizons",
  "sign_undefined_horizons", "baseline_absolute_peak_horizon",
  "baseline_estimate_at_absolute_peak",
  "augmented_absolute_peak_horizon",
  "augmented_estimate_at_absolute_peak", "baseline_h11_estimate",
  "augmented_h11_estimate"
)

for (column in path_numeric_columns) {
  path_stability[[column]] <- coerce_numeric_required(
    path_stability[[column]],
    paste0("path.", column)
  )
}

key_required_numeric_columns <- c(
  "horizon", "core_estimate", "core_std_error", "core_conf_low_95",
  "core_conf_high_95", "core_p_value", "n_obs"
)

for (column in key_required_numeric_columns) {
  key[[column]] <- coerce_numeric_required(
    key[[column]],
    paste0("key.", column)
  )
}

key_optional_numeric_columns <- c(
  "rival_interaction_estimate", "rival_interaction_std_error",
  "rival_interaction_conf_low_95", "rival_interaction_conf_high_95",
  "rival_interaction_p_value",
  "fe_residualized_interaction_correlation",
  "n_countries_with_within_variation"
)

for (column in key_optional_numeric_columns) {
  key[[column]] <- coerce_numeric_optional(
    key[[column]],
    paste0("key.", column)
  )
}

sample_numeric_columns <- c(
  "horizon", "expected_horizon_rows", "baseline_input_rows",
  "model_input_rows", "model_n_obs", "baseline_keys_missing_from_model",
  "extra_model_keys", "n_countries", "n_months"
)

for (column in sample_numeric_columns) {
  sample_audit[[column]] <- coerce_numeric_required(
    sample_audit[[column]],
    paste0("sample.", column)
  )
}

core$first_date <- coerce_date_strict(core$first_date, "core.first_date")
core$last_date <- coerce_date_strict(core$last_date, "core.last_date")
key$first_date <- coerce_date_strict(key$first_date, "key.first_date")
key$last_date <- coerce_date_strict(key$last_date, "key.last_date")
sample_audit$first_date <- coerce_date_strict(
  sample_audit$first_date,
  "sample.first_date"
)
sample_audit$last_date <- coerce_date_strict(
  sample_audit$last_date,
  "sample.last_date"
)

if (!identical(core$reporting_horizon, core$horizon == reporting_horizon)) {
  stop(
    "core.reporting_horizon must identify h = 11 and no other horizon.",
    call. = FALSE
  )
}

if (!identical(key$reporting_horizon, key$horizon == reporting_horizon)) {
  stop(
    "key.reporting_horizon must identify h = 11 and no other horizon.",
    call. = FALSE
  )
}

if (nrow(sample_audit) != 117L) {
  stop("horizon_sample must contain exactly 117 rows.", call. = FALSE)
}

sample_key_counts <- sample_audit %>%
  count(.data$model_id, .data$horizon, name = "n")

if (
  nrow(sample_key_counts) != 117L ||
  any(sample_key_counts$n != 1L) ||
  !same_set(sample_audit$model_id, expected_model_ids) ||
  !same_set(sample_audit$horizon, horizons)
) {
  stop(
    "horizon_sample does not contain one row for each frozen model-horizon.",
    call. = FALSE
  )
}

expected_rows_by_horizon <- expected_h0_rows -
  expected_countries * sample_audit$horizon

for (column in c(
  "expected_horizon_rows",
  "baseline_input_rows",
  "model_input_rows",
  "model_n_obs"
)) {
  if (any(sample_audit[[column]] != expected_rows_by_horizon)) {
    stop(
      "sample.", column,
      " violates the frozen 5520 - 20h row rule.",
      call. = FALSE
    )
  }
}

if (any(sample_audit$n_countries != expected_countries)) {
  stop("At least one model-horizon does not contain 20 countries.", call. = FALSE)
}

if (any(sample_audit$n_months != 276L - sample_audit$horizon)) {
  stop("At least one model-horizon has an unexpected month count.", call. = FALSE)
}

if (any(sample_audit$first_date != as.Date("2001-01-01"))) {
  stop("At least one model-horizon has an unexpected first date.", call. = FALSE)
}

expected_last_dates <- seq.Date(
  from = as.Date("2023-12-01"),
  by = "-1 month",
  length.out = length(horizons)
)

expected_last_date_for_row <- expected_last_dates[
  as.integer(sample_audit$horizon) + 1L
]

if (any(sample_audit$last_date != expected_last_date_for_row)) {
  stop("At least one model-horizon has an unexpected last date.", call. = FALSE)
}

if (any(sample_audit$nobs_method != "stats::nobs")) {
  stop("At least one model used an nobs fallback.", call. = FALSE)
}

if (
  any(sample_audit$baseline_keys_missing_from_model != 0) ||
  any(sample_audit$extra_model_keys != 0) ||
  !all(sample_audit$identical_key_set) ||
  any(sample_audit$baseline_key_hash != sample_audit$model_key_hash)
) {
  stop("At least one model failed exact matched-key support.", call. = FALSE)
}

hash_counts_by_horizon <- sample_audit %>%
  group_by(.data$horizon) %>%
  summarise(n_hashes = n_distinct(.data$model_key_hash), .groups = "drop")

if (any(hash_counts_by_horizon$n_hashes != 1L)) {
  stop("Models at the same horizon do not share one key hash.", call. = FALSE)
}

normalized_collin_var <- ifelse(
  is.na(sample_audit$collin_var),
  "",
  trimws(sample_audit$collin_var)
)

if (
  any(normalized_collin_var != "none") ||
  !all(sample_audit$no_collinear_terms_dropped)
) {
  stop("At least one model dropped a collinear term.", call. = FALSE)
}


# ============================================================
# 9. Result shapes and frozen model composition
# ============================================================

if (
  nrow(core) != 104L ||
  !same_set(core$model_id, expected_augmented_model_ids)
) {
  stop(
    "core_stability must contain eight augmented models x 13 horizons.",
    call. = FALSE
  )
}

core_key_counts <- core %>%
  count(.data$model_id, .data$horizon, name = "n")

if (
  nrow(core_key_counts) != 104L ||
  any(core_key_counts$n != 1L) ||
  any((core %>% count(.data$model_id))$n != 13L)
) {
  stop(
    "Each augmented model must contain h = 0:12 exactly once.",
    call. = FALSE
  )
}

if (
  nrow(path_stability) != 8L ||
  !same_set(path_stability$model_id, expected_augmented_model_ids) ||
  anyDuplicated(path_stability$model_id) > 0L ||
  any(path_stability$n_horizons != 13L)
) {
  stop("path_stability must contain one 13-horizon row per augmented model.", call. = FALSE)
}

if (
  nrow(key) != 221L ||
  !same_set(key$model_id, expected_model_ids)
) {
  stop("key_terms must contain the frozen 221 rows and nine models.", call. = FALSE)
}

baseline_key <- key %>%
  filter(.data$model_id == "B1_baseline")

if (
  nrow(baseline_key) != 13L ||
  any(!is.na(baseline_key$rival_trait_id)) ||
  !same_set(baseline_key$horizon, horizons) ||
  anyDuplicated(baseline_key$horizon) > 0L
) {
  stop(
    "key_terms must contain exactly one baseline row per horizon.",
    call. = FALSE
  )
}

for (model_id in expected_augmented_model_ids) {
  expected_traits <- model_traits[[model_id]]
  
  model_rows <- key %>%
    filter(.data$model_id == .env$model_id)
  
  if (!same_set(model_rows$rival_trait_id, expected_traits)) {
    stop(
      "Unexpected rival composition for ", model_id, ".",
      call. = FALSE
    )
  }
  
  for (horizon_value in horizons) {
    horizon_rows <- model_rows %>%
      filter(.data$horizon == .env$horizon_value)
    
    if (
      nrow(horizon_rows) != length(expected_traits) ||
      !same_set(horizon_rows$rival_trait_id, expected_traits) ||
      anyDuplicated(horizon_rows$rival_trait_id) > 0L
    ) {
      stop(
        model_id,
        " does not contain its frozen rival set at h = ",
        horizon_value,
        ".",
        call. = FALSE
      )
    }
  }
}

primary_traits <- model_traits[["HR_joint_primary"]]
discriminant_traits <- model_traits[["HR_joint_discriminant"]]

if (!setequal(
  setdiff(primary_traits, "broad_comm"),
  setdiff(discriminant_traits, "nonenergy_comm")
)) {
  stop("The two joint models differ by more than the commodity measure.", call. = FALSE)
}

if (
  "nonenergy_comm" %in% primary_traits ||
  "broad_comm" %in% discriminant_traits
) {
  stop("The mutually exclusive commodity measures appear together.", call. = FALSE)
}


# ============================================================
# 10. Cross-file numerical consistency
# ============================================================

augmented_numeric_links <- c(
  augmented_core_estimate = "core_estimate",
  augmented_core_std_error = "core_std_error",
  augmented_conf_low_95 = "core_conf_low_95",
  augmented_conf_high_95 = "core_conf_high_95",
  augmented_core_p_value = "core_p_value",
  n_obs = "n_obs"
)

baseline_numeric_links <- c(
  baseline_core_estimate = "core_estimate",
  baseline_core_std_error = "core_std_error",
  baseline_conf_low_95 = "core_conf_low_95",
  baseline_conf_high_95 = "core_conf_high_95",
  baseline_core_p_value = "core_p_value",
  n_obs = "n_obs"
)

estimate_difference_recalculation_max_abs_error <- 0
estimate_ratio_recalculation_max_abs_error <- 0
same_sign_recalculation_failures <- 0L
same_sign_zero_coefficient_rows <- 0L

for (row_index in seq_len(nrow(core))) {
  core_row <- core[row_index, , drop = FALSE]
  model_id <- core_row$model_id[[1L]]
  horizon_value <- core_row$horizon[[1L]]
  
  recalculated_difference <-
    core_row$augmented_core_estimate[[1L]] -
    core_row$baseline_core_estimate[[1L]]
  
  difference_error <- abs(
    recalculated_difference - core_row$estimate_difference[[1L]]
  )
  
  estimate_difference_recalculation_max_abs_error <- max(
    estimate_difference_recalculation_max_abs_error,
    difference_error
  )
  
  assert_close(
    recalculated_difference,
    core_row$estimate_difference[[1L]],
    paste0("core.", model_id, ".h", horizon_value, ".estimate_difference")
  )
  
  baseline_denominator <- core_row$baseline_core_estimate[[1L]]
  stored_ratio <- core_row$estimate_ratio[[1L]]
  
  if (abs(baseline_denominator) <= ratio_denominator_tolerance) {
    if (!is.na(stored_ratio)) {
      stop(
        "core.estimate_ratio must be NA when the baseline denominator is near zero for ",
        model_id, " at h = ", horizon_value, ".",
        call. = FALSE
      )
    }
  } else {
    recalculated_ratio <-
      core_row$augmented_core_estimate[[1L]] / baseline_denominator
    
    if (is.na(stored_ratio)) {
      stop(
        "core.estimate_ratio is unexpectedly missing for ",
        model_id, " at h = ", horizon_value, ".",
        call. = FALSE
      )
    }
    
    ratio_error <- abs(recalculated_ratio - stored_ratio)
    
    estimate_ratio_recalculation_max_abs_error <- max(
      estimate_ratio_recalculation_max_abs_error,
      ratio_error
    )
    
    assert_close(
      recalculated_ratio,
      stored_ratio,
      paste0("core.", model_id, ".h", horizon_value, ".estimate_ratio")
    )
  }
  
  augmented_sign_value <- core_row$augmented_core_estimate[[1L]]
  baseline_sign_value <- core_row$baseline_core_estimate[[1L]]
  
  if (augmented_sign_value == 0 || baseline_sign_value == 0) {
    same_sign_zero_coefficient_rows <-
      same_sign_zero_coefficient_rows + 1L
  } else {
    recalculated_same_sign <-
      sign(augmented_sign_value) == sign(baseline_sign_value)
    
    if (
      is.na(core_row$same_sign[[1L]]) ||
      !identical(core_row$same_sign[[1L]], recalculated_same_sign)
    ) {
      same_sign_recalculation_failures <-
        same_sign_recalculation_failures + 1L
    }
  }
  
  linked_augmented <- key %>%
    filter(
      .data$model_id == .env$model_id,
      .data$horizon == .env$horizon_value
    )
  
  if (nrow(linked_augmented) != length(model_traits[[model_id]])) {
    stop(
      "Unexpected key-term multiplicity for ", model_id,
      " at h = ", horizon_value, ".",
      call. = FALSE
    )
  }
  
  for (core_column in names(augmented_numeric_links)) {
    key_column <- augmented_numeric_links[[core_column]]
    expected_value <- core_row[[core_column]][[1L]]
    observed_values <- linked_augmented[[key_column]]
    
    if (any(abs(observed_values - expected_value) > numeric_tolerance)) {
      stop(
        "Cross-file mismatch in ", core_column,
        " for ", model_id, " at h = ", horizon_value, ".",
        call. = FALSE
      )
    }
  }
  
  linked_baseline <- baseline_key %>%
    filter(.data$horizon == .env$horizon_value)
  
  if (nrow(linked_baseline) != 1L) {
    stop(
      "Missing unique baseline key-term row at h = ",
      horizon_value,
      ".",
      call. = FALSE
    )
  }
  
  for (core_column in names(baseline_numeric_links)) {
    key_column <- baseline_numeric_links[[core_column]]
    
    assert_close(
      core_row[[core_column]][[1L]],
      linked_baseline[[key_column]][[1L]],
      paste0(
        "baseline cross-file link.", model_id,
        ".h", horizon_value, ".", core_column
      )
    )
  }
  
  if (
    any(linked_augmented$first_date != core_row$first_date[[1L]]) ||
    any(linked_augmented$last_date != core_row$last_date[[1L]]) ||
    linked_baseline$first_date[[1L]] != core_row$first_date[[1L]] ||
    linked_baseline$last_date[[1L]] != core_row$last_date[[1L]]
  ) {
    stop(
      "Cross-file date-range mismatch for ", model_id,
      " at h = ", horizon_value, ".",
      call. = FALSE
    )
  }
}

if (same_sign_zero_coefficient_rows > 0L) {
  stop(
    "At least one baseline or augmented core estimate is exactly zero. ",
    "Inspect and explicitly reproduce the R2_1_09 undefined-sign rule before ",
    "preparing reporting outputs.",
    call. = FALSE
  )
}

if (same_sign_recalculation_failures > 0L) {
  stop(
    "At least one stored same_sign value disagrees with the two core estimates.",
    call. = FALSE
  )
}

path_recalculation_max_abs_error <- 0

for (row_index in seq_len(nrow(path_stability))) {
  path_row <- path_stability[row_index, , drop = FALSE]
  model_id <- path_row$model_id[[1L]]
  
  model_core <- core %>%
    filter(.data$model_id == .env$model_id) %>%
    arrange(.data$horizon)
  
  baseline_values <- model_core$baseline_core_estimate
  augmented_values <- model_core$augmented_core_estimate
  differences <- augmented_values - baseline_values
  
  recalculated_values <- c(
    path_correlation = stats::cor(baseline_values, augmented_values),
    path_rmse = sqrt(mean(differences ^ 2)),
    maximum_absolute_path_deviation = max(abs(differences)),
    baseline_estimate_at_absolute_peak =
      baseline_values[[which.max(abs(baseline_values))]],
    augmented_estimate_at_absolute_peak =
      augmented_values[[which.max(abs(augmented_values))]]
  )
  
  for (field in names(recalculated_values)) {
    stored_value <- path_row[[field]][[1L]]
    error <- abs(recalculated_values[[field]] - stored_value)
    
    path_recalculation_max_abs_error <- max(
      path_recalculation_max_abs_error,
      error
    )
    
    assert_close(
      recalculated_values[[field]],
      stored_value,
      paste0("path.", model_id, ".", field)
    )
  }
  
  baseline_peak_horizon <- model_core$horizon[[
    which.max(abs(baseline_values))
  ]]
  
  augmented_peak_horizon <- model_core$horizon[[
    which.max(abs(augmented_values))
  ]]
  
  if (
    baseline_peak_horizon != path_row$baseline_absolute_peak_horizon[[1L]] ||
    augmented_peak_horizon != path_row$augmented_absolute_peak_horizon[[1L]]
  ) {
    stop("Peak-horizon mismatch for ", model_id, ".", call. = FALSE)
  }
  
  recalculated_sign_consistent_horizons <- sum(
    model_core$same_sign %in% TRUE
  )
  
  recalculated_sign_undefined_horizons <- sum(
    is.na(model_core$same_sign)
  )
  
  if (
    recalculated_sign_consistent_horizons !=
    path_row$sign_consistent_horizons[[1L]] ||
    recalculated_sign_undefined_horizons !=
    path_row$sign_undefined_horizons[[1L]]
  ) {
    stop("Path sign-count mismatch for ", model_id, ".", call. = FALSE)
  }
  
  h11_row <- model_core %>%
    filter(.data$horizon == .env$reporting_horizon)
  
  if (nrow(h11_row) != 1L) {
    stop("Missing unique h = 11 core row for ", model_id, ".", call. = FALSE)
  }
  
  assert_close(
    h11_row$baseline_core_estimate[[1L]],
    path_row$baseline_h11_estimate[[1L]],
    paste0("path.", model_id, ".baseline_h11_estimate")
  )
  
  assert_close(
    h11_row$augmented_core_estimate[[1L]],
    path_row$augmented_h11_estimate[[1L]],
    paste0("path.", model_id, ".augmented_h11_estimate")
  )
}


# ============================================================
# 11. Pre-frozen h = 11 core reporting table
# ============================================================

support_string <- function(model_id) {
  if (identical(model_id, "B1_baseline")) {
    return("not applicable")
  }
  
  support_rows <- key %>%
    filter(
      .data$model_id == .env$model_id,
      .data$horizon == .env$reporting_horizon
    ) %>%
    mutate(
      trait_order = unname(.env$trait_order[.data$rival_trait_id])
    ) %>%
    arrange(.data$trait_order)
  
  paste0(
    support_rows$rival_trait_id,
    "=",
    as.integer(support_rows$n_countries_with_within_variation),
    collapse = " | "
  )
}

baseline_h11 <- baseline_key %>%
  filter(.data$horizon == .env$reporting_horizon)

if (nrow(baseline_h11) != 1L) {
  stop("The baseline h = 11 row is not unique.", call. = FALSE)
}

core_reporting <- tibble(
  model_id = "B1_baseline",
  horizon = reporting_horizon,
  core_estimate = baseline_h11$core_estimate,
  core_std_error = baseline_h11$core_std_error,
  core_conf_low_95 = baseline_h11$core_conf_low_95,
  core_conf_high_95 = baseline_h11$core_conf_high_95,
  core_p_value = baseline_h11$core_p_value,
  n_obs = as.integer(baseline_h11$n_obs),
  estimate_difference_from_baseline = NA_real_,
  estimate_ratio_to_baseline = NA_real_,
  relative_change_percent = NA_real_,
  same_sign_as_baseline = NA,
  path_correlation_with_baseline = NA_real_,
  path_rmse = NA_real_,
  maximum_absolute_path_deviation = NA_real_,
  augmented_absolute_peak_horizon = NA_integer_,
  within_variation_support = "not applicable",
  maximum_absolute_pairwise_fe_correlation = NA_real_
)

core_h11 <- core %>%
  filter(.data$horizon == .env$reporting_horizon)

if (
  nrow(core_h11) != 8L ||
  !all(core_h11$reporting_horizon)
) {
  stop("core_stability does not contain the frozen eight h = 11 rows.", call. = FALSE)
}

augmented_core_rows <- vector("list", nrow(core_h11))

for (row_index in seq_len(nrow(core_h11))) {
  current_row <- core_h11[row_index, , drop = FALSE]
  model_id <- current_row$model_id[[1L]]
  
  path_row <- path_stability %>%
    filter(.data$model_id == .env$model_id)
  
  if (nrow(path_row) != 1L) {
    stop("Missing unique path-stability row for ", model_id, ".", call. = FALSE)
  }
  
  correlations <- key %>%
    filter(
      .data$model_id == .env$model_id,
      .data$horizon == .env$reporting_horizon
    ) %>%
    pull(fe_residualized_interaction_correlation)
  
  correlations <- correlations[!is.na(correlations)]
  
  maximum_absolute_correlation <- if (length(correlations) == 0L) {
    NA_real_
  } else {
    max(abs(correlations))
  }
  
  augmented_core_rows[[row_index]] <- tibble(
    model_id = model_id,
    horizon = reporting_horizon,
    core_estimate = current_row$augmented_core_estimate,
    core_std_error = current_row$augmented_core_std_error,
    core_conf_low_95 = current_row$augmented_conf_low_95,
    core_conf_high_95 = current_row$augmented_conf_high_95,
    core_p_value = current_row$augmented_core_p_value,
    n_obs = as.integer(current_row$n_obs),
    estimate_difference_from_baseline = current_row$estimate_difference,
    estimate_ratio_to_baseline = current_row$estimate_ratio,
    relative_change_percent =
      100 * (current_row$estimate_ratio - 1),
    same_sign_as_baseline = current_row$same_sign,
    path_correlation_with_baseline = path_row$path_correlation,
    path_rmse = path_row$path_rmse,
    maximum_absolute_path_deviation =
      path_row$maximum_absolute_path_deviation,
    augmented_absolute_peak_horizon = as.integer(
      path_row$augmented_absolute_peak_horizon
    ),
    within_variation_support = support_string(model_id),
    maximum_absolute_pairwise_fe_correlation =
      maximum_absolute_correlation
  )
}

core_reporting <- bind_rows(
  core_reporting,
  bind_rows(augmented_core_rows)
) %>%
  left_join(model_meta, by = "model_id") %>%
  mutate(
    core_estimate_x100 =
      .data$core_estimate * display_scale_multiplier,
    core_std_error_x100 =
      .data$core_std_error * display_scale_multiplier,
    core_conf_low_95_x100 =
      .data$core_conf_low_95 * display_scale_multiplier,
    core_conf_high_95_x100 =
      .data$core_conf_high_95 * display_scale_multiplier,
    estimate_difference_from_baseline_x100 =
      .data$estimate_difference_from_baseline * display_scale_multiplier,
    path_rmse_x100 = .data$path_rmse * display_scale_multiplier,
    maximum_absolute_path_deviation_x100 =
      .data$maximum_absolute_path_deviation * display_scale_multiplier,
    core_coefficient_unit =
      "Log-point coefficient multiplied by 100 for display; approximately a percentage-point response for small log changes",
    cross_model_difference_inference =
      "Descriptive only; no standard error or p-value is assigned to the difference",
    path_metrics_inference =
      "Descriptive only; path correlation and deviation metrics are not tests"
  ) %>%
  arrange(.data$display_order) %>%
  select(
    display_order,
    reporting_group,
    model_id,
    model_label,
    joint_design_frozen,
    model_class_frozen,
    n_competing_traits,
    horizon,
    n_obs,
    core_estimate,
    core_std_error,
    core_conf_low_95,
    core_conf_high_95,
    core_p_value,
    core_estimate_x100,
    core_std_error_x100,
    core_conf_low_95_x100,
    core_conf_high_95_x100,
    estimate_difference_from_baseline,
    estimate_difference_from_baseline_x100,
    estimate_ratio_to_baseline,
    relative_change_percent,
    same_sign_as_baseline,
    path_correlation_with_baseline,
    path_rmse,
    path_rmse_x100,
    maximum_absolute_path_deviation,
    maximum_absolute_path_deviation_x100,
    augmented_absolute_peak_horizon,
    within_variation_support,
    maximum_absolute_pairwise_fe_correlation,
    core_coefficient_unit,
    cross_model_difference_inference,
    path_metrics_inference
  )


# ============================================================
# 12. h = 11 rival-interaction companion table
# ============================================================

rival_h11 <- key %>%
  filter(
    .data$horizon == .env$reporting_horizon,
    .data$model_id != "B1_baseline"
  )

if (nrow(rival_h11) != 16L) {
  stop("The h = 11 rival table must contain exactly 16 rows.", call. = FALSE)
}

required_rival_numeric_columns <- c(
  "rival_interaction_estimate",
  "rival_interaction_std_error",
  "rival_interaction_conf_low_95",
  "rival_interaction_conf_high_95",
  "rival_interaction_p_value",
  "fe_residualized_interaction_correlation",
  "n_countries_with_within_variation"
)

for (column in required_rival_numeric_columns) {
  if (
    any(is.na(rival_h11[[column]])) ||
    any(!is.finite(rival_h11[[column]]))
  ) {
    stop("The h = 11 rival table contains invalid ", column, ".", call. = FALSE)
  }
}

rival_reporting <- rival_h11 %>%
  left_join(
    model_meta %>%
      select(
        model_id,
        display_order,
        model_label,
        reporting_group,
        model_class_frozen,
        joint_design_frozen
      ),
    by = "model_id"
  ) %>%
  mutate(
    trait_order = unname(.env$trait_order[.data$rival_trait_id]),
    rival_label = unname(.env$trait_labels[.data$rival_trait_id]),
    rival_interaction_estimate_x100 =
      .data$rival_interaction_estimate * display_scale_multiplier,
    rival_interaction_std_error_x100 =
      .data$rival_interaction_std_error * display_scale_multiplier,
    rival_interaction_conf_low_95_x100 =
      .data$rival_interaction_conf_low_95 * display_scale_multiplier,
    rival_interaction_conf_high_95_x100 =
      .data$rival_interaction_conf_high_95 * display_scale_multiplier,
    rival_interaction_unit = if_else(
      .data$rival_trait_id == "mon_framework_cat",
      "Other relative to inflation targeting; not a 1-SD contrast",
      "One-SD increase in the continuous rival"
    ),
    p_value_interpretation =
      "Nominal p-value without multiple-testing adjustment; secondary descriptive evidence",
    correlation_interpretation =
      "Pre-estimation pairwise FE-residualized correlation with Shock x Exposure"
  ) %>%
  arrange(.data$display_order, .data$trait_order) %>%
  select(
    display_order,
    reporting_group,
    model_id,
    model_label,
    model_class,
    model_class_frozen,
    joint_design,
    joint_design_frozen,
    horizon,
    trait_order,
    rival_trait_id,
    rival_label,
    rival_interaction_term,
    rival_interaction_estimate,
    rival_interaction_std_error,
    rival_interaction_conf_low_95,
    rival_interaction_conf_high_95,
    rival_interaction_p_value,
    rival_interaction_estimate_x100,
    rival_interaction_std_error_x100,
    rival_interaction_conf_low_95_x100,
    rival_interaction_conf_high_95_x100,
    fe_residualized_interaction_correlation,
    n_countries_with_within_variation,
    rival_interaction_unit,
    p_value_interpretation,
    correlation_interpretation
  )


# ============================================================
# 13. Long-form plotting data for R2_1_11
# ============================================================

plot_meta <- model_meta %>%
  filter(.data$model_id != "B1_baseline") %>%
  transmute(
    facet_model_id = .data$model_id,
    facet_order = .data$display_order,
    facet_label = .data$model_label,
    reporting_group = .data$reporting_group
  )

plot_shared <- core %>%
  left_join(
    plot_meta,
    by = c("model_id" = "facet_model_id")
  ) %>%
  transmute(
    facet_order = .data$facet_order,
    facet_model_id = .data$model_id,
    facet_label = .data$facet_label,
    reporting_group = .data$reporting_group,
    model_class = .data$model_class,
    joint_design = .data$joint_design,
    horizon = as.integer(.data$horizon),
    reporting_horizon = .data$horizon == .env$reporting_horizon,
    n_obs = as.integer(.data$n_obs),
    same_sign_at_horizon = .data$same_sign,
    augmented_minus_baseline = .data$estimate_difference,
    augmented_minus_baseline_x100 =
      .data$estimate_difference * display_scale_multiplier,
    baseline_core_estimate = .data$baseline_core_estimate,
    baseline_core_std_error = .data$baseline_core_std_error,
    baseline_conf_low_95 = .data$baseline_conf_low_95,
    baseline_conf_high_95 = .data$baseline_conf_high_95,
    baseline_core_p_value = .data$baseline_core_p_value,
    augmented_core_estimate = .data$augmented_core_estimate,
    augmented_core_std_error = .data$augmented_core_std_error,
    augmented_conf_low_95 = .data$augmented_conf_low_95,
    augmented_conf_high_95 = .data$augmented_conf_high_95,
    augmented_core_p_value = .data$augmented_core_p_value
  )

baseline_plot_data <- plot_shared %>%
  transmute(
    facet_order = .data$facet_order,
    facet_model_id = .data$facet_model_id,
    facet_label = .data$facet_label,
    reporting_group = .data$reporting_group,
    model_class = .data$model_class,
    joint_design = .data$joint_design,
    horizon = .data$horizon,
    reporting_horizon = .data$reporting_horizon,
    n_obs = .data$n_obs,
    same_sign_at_horizon = NA,
    augmented_minus_baseline = NA_real_,
    augmented_minus_baseline_x100 = NA_real_,
    series_order = 1L,
    series_id = "baseline",
    series_label = "Baseline B1",
    estimate = .data$baseline_core_estimate,
    std_error = .data$baseline_core_std_error,
    conf_low_95 = .data$baseline_conf_low_95,
    conf_high_95 = .data$baseline_conf_high_95,
    p_value = .data$baseline_core_p_value
  )

augmented_plot_data <- plot_shared %>%
  transmute(
    facet_order = .data$facet_order,
    facet_model_id = .data$facet_model_id,
    facet_label = .data$facet_label,
    reporting_group = .data$reporting_group,
    model_class = .data$model_class,
    joint_design = .data$joint_design,
    horizon = .data$horizon,
    reporting_horizon = .data$reporting_horizon,
    n_obs = .data$n_obs,
    same_sign_at_horizon = .data$same_sign_at_horizon,
    augmented_minus_baseline = .data$augmented_minus_baseline,
    augmented_minus_baseline_x100 = .data$augmented_minus_baseline_x100,
    series_order = 2L,
    series_id = "augmented",
    series_label = "Augmented model",
    estimate = .data$augmented_core_estimate,
    std_error = .data$augmented_core_std_error,
    conf_low_95 = .data$augmented_conf_low_95,
    conf_high_95 = .data$augmented_conf_high_95,
    p_value = .data$augmented_core_p_value
  )

plot_data <- bind_rows(
  baseline_plot_data,
  augmented_plot_data
) %>%
  mutate(
    estimate_x100 = .data$estimate * display_scale_multiplier,
    std_error_x100 = .data$std_error * display_scale_multiplier,
    conf_low_95_x100 = .data$conf_low_95 * display_scale_multiplier,
    conf_high_95_x100 = .data$conf_high_95 * display_scale_multiplier,
    confidence_interval = "Two-sided 95% from fixest::confint",
    plotting_scale =
      "Raw log-point coefficient multiplied by 100 for display",
    reporting_horizon_rule =
      "h=11 frozen from the authoritative baseline before horse-race estimation"
  ) %>%
  arrange(.data$facet_order, .data$horizon, .data$series_order)


# ============================================================
# 14. Pre-write reporting gates
# ============================================================

expected_plot_rows <- 8L * 13L * 2L

if (
  nrow(core_reporting) != 9L ||
  !identical(core_reporting$display_order, 0L:8L)
) {
  stop("The h = 11 core table must contain nine ordered rows.", call. = FALSE)
}

if (nrow(rival_reporting) != 16L) {
  stop("The h = 11 rival table must contain 16 rows.", call. = FALSE)
}

if (nrow(plot_data) != expected_plot_rows) {
  stop(
    "The plotting table must contain exactly ",
    expected_plot_rows,
    " rows.",
    call. = FALSE
  )
}

plot_key_counts <- plot_data %>%
  count(.data$facet_model_id, .data$series_id, .data$horizon, name = "n")

if (
  nrow(plot_key_counts) != expected_plot_rows ||
  any(plot_key_counts$n != 1L) ||
  !same_set(plot_data$facet_model_id, expected_augmented_model_ids) ||
  !same_set(plot_data$series_id, c("baseline", "augmented")) ||
  !same_set(plot_data$horizon, horizons)
) {
  stop(
    "The plotting table does not contain the frozen eight facets, two series, and 13 horizons.",
    call. = FALSE
  )
}

baseline_core_positive_all_horizons <- all(
  baseline_key$core_estimate > 0
)

augmented_core_positive_all_horizons <- all(
  core$augmented_core_estimate > 0
)

paths_matching_baseline_sign_all_horizons <- core %>%
  group_by(.data$model_id) %>%
  summarise(path_same_sign = all(.data$same_sign), .groups = "drop") %>%
  summarise(n_paths = sum(.data$path_same_sign)) %>%
  pull(n_paths)

# The three sign quantities immediately above are recorded outcomes.
# They are deliberately not used as pass/fail gates.

reporting_shape_gates_passed <-
  nrow(core_reporting) == 9L &&
  nrow(rival_reporting) == 16L &&
  nrow(plot_data) == expected_plot_rows &&
  nrow(plot_key_counts) == expected_plot_rows &&
  all(plot_key_counts$n == 1L)

derived_core_metrics_recalculation_passed <-
  same_sign_zero_coefficient_rows == 0L &&
  same_sign_recalculation_failures == 0L &&
  estimate_difference_recalculation_max_abs_error <= numeric_tolerance &&
  estimate_ratio_recalculation_max_abs_error <= numeric_tolerance

# Summary bookkeeping only: every component has already been enforced by a
# fail-fast check above. This aggregate is recorded in the success-only audit;
# it is not a second, separately reachable failure branch.
all_reporting_gates_passed <-
  input_hash_checks_passed &&
  estimation_hard_gates_reconfirmed &&
  model_identity_gate_passed &&
  derived_core_metrics_recalculation_passed &&
  reporting_shape_gates_passed


# ============================================================
# 15. Write reporting outputs and their audit
# ============================================================

readr::write_csv(core_reporting, core_reporting_file, na = "")
readr::write_csv(rival_reporting, rival_reporting_file, na = "")
readr::write_csv(plot_data, plot_data_file, na = "")

reporting_outputs_written <- all(
  file.exists(c(
    core_reporting_file,
    rival_reporting_file,
    plot_data_file
  ))
)

if (!reporting_outputs_written) {
  stop(
    "At least one reporting output could not be written; the audit was not written.",
    call. = FALSE
  )
}

output_sha256 <- c(
  core_reporting = sha256_file(core_reporting_file),
  rival_reporting = sha256_file(rival_reporting_file),
  plot_data = sha256_file(plot_data_file)
)

reporting_audit <- tibble(
  script = "R2_1_10_prepare_horse_race_reporting.R",
  reporting_stage =
    "Frozen table and plot-data preparation only; no re-estimation and no figure drawing",
  reporting_horizon = reporting_horizon,
  reporting_horizon_rule =
    "h=11 was frozen from the authoritative B1 absolute peak before horse-race estimation",
  audit_write_rule =
    "Success-only audit: any validation failure stops before writing reporting outputs; R2_1_09 alone retains failure diagnostics because it performs the 117 estimations",
  input_hash_checks_passed = input_hash_checks_passed,
  core_stability_sha256 = observed_input_sha256[["core_stability"]],
  path_stability_sha256 = observed_input_sha256[["path_stability"]],
  key_terms_sha256 = observed_input_sha256[["key_terms"]],
  horizon_sample_sha256 = observed_input_sha256[["horizon_sample"]],
  estimation_audit_sha256 = observed_input_sha256[["estimation_audit"]],
  all_coefficients_sha256_recorded_not_reread = tolower(
    estimation_audit$all_coefficients_sha256[[1L]]
  ),
  estimation_hard_gates_reconfirmed =
    estimation_hard_gates_reconfirmed,
  upstream_revalidation_interpretation =
    "Structural checks are redundant under the current exact hashes but are retained as defense in depth if an authorized upstream rerun changes and re-freezes those hashes",
  model_identity_gate_passed = model_identity_gate_passed,
  model_identity_rule =
    "model_class and joint_design must agree across core stability, path stability, key terms, and horizon-sample inputs and with the frozen reporting registry",
  frozen_model_identity_values_source =
    "Exact model_class and joint_design strings are taken from and rechecked against the hash-frozen R2_1_09 outputs",
  reporting_label_rule =
    "model_label and reporting_group are editorial display labels; source model identity is carried by the separately audited model_id, model_class, joint_design, and rival composition",
  n_models = 9L,
  n_augmented_models = 8L,
  n_horizons = 13L,
  horizon_sample_rows = nrow(sample_audit),
  expected_horizon_sample_rows = 117L,
  core_source_rows = nrow(core),
  expected_core_source_rows = 104L,
  path_source_rows = nrow(path_stability),
  expected_path_source_rows = 8L,
  key_term_source_rows = nrow(key),
  expected_key_term_source_rows = 221L,
  core_reporting_rows = nrow(core_reporting),
  expected_core_reporting_rows = 9L,
  rival_reporting_rows = nrow(rival_reporting),
  expected_rival_reporting_rows = 16L,
  plot_data_rows = nrow(plot_data),
  expected_plot_data_rows = expected_plot_rows,
  joint_primary_competing_traits =
    "broad_comm | reserve_buffer | kaopen | nfa_gdp | mon_framework_cat",
  joint_discriminant_competing_traits =
    "nonenergy_comm | reserve_buffer | kaopen | nfa_gdp | mon_framework_cat",
  joint_model_rule =
    "Each joint model contains five rivals and ten added design columns; broad_comm and nonenergy_comm never enter together",
  commodity_comparison_rule =
    "The two joint models replace broad_comm_z and Shock x broad_comm_z with nonenergy_comm_z and Shock x nonenergy_comm_z",
  commodity_interpretation_boundary =
    "The joint-model difference is discriminant evidence about fuel-related commodity overlap, not an estimate of the causal contribution of fuel_share",
  monetary_framework_contrast =
    "The frozen key-term output reports one contrast: other relative to inflation targeting",
  monetary_framework_support_boundary =
    "Zero support for exchange-rate-anchor and monetary-aggregate-target is not re-audited here; see the R2_1_04 annual and R2_1_05 monthly category-support audits",
  display_scale_multiplier = display_scale_multiplier,
  display_scale_basis =
    "The frozen Model B dependent variable is a cumulative log exchange-rate difference; raw log-point coefficients are multiplied by 100 only for display and the raw columns are retained",
  display_scale_interpretation =
    "The x100 columns are approximately percentage-point responses for small log changes; they are not newly standardized estimates",
  continuous_rival_unit =
    "One SD on each rival's separately frozen scale",
  categorical_rival_unit =
    "Other relative to inflation targeting; not comparable in magnitude with 1-SD continuous-rival coefficients",
  relative_change_rule =
    "Point-estimate ratios and percentage changes are descriptive only; no cross-model difference test is reported",
  rival_p_value_rule =
    "Nominal p-values are secondary descriptive evidence and are not used to claim that competing traits have no effect",
  path_metric_rule =
    "Path correlations, RMSE, peak locations, and maximum deviations are descriptive and are not statistical tests",
  baseline_core_positive_all_horizons =
    baseline_core_positive_all_horizons,
  augmented_core_positive_all_horizons =
    augmented_core_positive_all_horizons,
  augmented_paths_matching_baseline_sign_all_horizons =
    as.integer(paths_matching_baseline_sign_all_horizons),
  sign_count_interpretation =
    "Eight paths are the reporting unit; model-horizon coefficients are not treated as independent evidence",
  path_recalculation_max_abs_error =
    path_recalculation_max_abs_error,
  path_recalculation_interpretation =
    "Cross-file arithmetic consistency check of the frozen path metrics; not a new statistical test",
  estimate_difference_recalculation_max_abs_error =
    estimate_difference_recalculation_max_abs_error,
  estimate_ratio_recalculation_max_abs_error =
    estimate_ratio_recalculation_max_abs_error,
  ratio_denominator_tolerance = ratio_denominator_tolerance,
  ratio_denominator_tolerance_source =
    "Exact value read from and checked against the hash-frozen R2_1_09 estimation audit",
  same_sign_zero_coefficient_rows =
    same_sign_zero_coefficient_rows,
  same_sign_recalculation_scope =
    "The frozen estimates contain no exact zeros, so same_sign is independently recomputed from nonzero coefficient signs; any future exact-zero case stops for explicit review of the R2_1_09 undefined-sign rule",
  same_sign_recalculation_failures =
    same_sign_recalculation_failures,
  derived_core_metrics_recalculation_passed =
    derived_core_metrics_recalculation_passed,
  core_reporting_file = basename(core_reporting_file),
  core_reporting_sha256 = output_sha256[["core_reporting"]],
  rival_reporting_file = basename(rival_reporting_file),
  rival_reporting_sha256 = output_sha256[["rival_reporting"]],
  plot_data_file = basename(plot_data_file),
  plot_data_sha256 = output_sha256[["plot_data"]],
  figure_status =
    "Not drawn; R2_1_11 will read the frozen plot-data CSV and apply the final polished Python figure style",
  gate_aggregation_interpretation =
    "all_reporting_gates_passed summarizes earlier fail-fast checks and is audit bookkeeping rather than an additional reachable failure branch",
  all_reporting_gates_passed = all_reporting_gates_passed,
  reporting_outputs_written = reporting_outputs_written
)

readr::write_csv(reporting_audit, reporting_audit_file, na = "")


# ============================================================
# 16. Console summary
# ============================================================

cat("\n============================================================\n")
cat("R2.1 horse-race reporting preparation completed\n")
cat("============================================================\n")
cat("Core h=11 table: ", core_reporting_file, "\n", sep = "")
cat("Rival h=11 table: ", rival_reporting_file, "\n", sep = "")
cat("Plot data: ", plot_data_file, "\n", sep = "")
cat("Audit: ", reporting_audit_file, "\n\n", sep = "")

cat("Pre-frozen h=11 core reporting table:\n")

print(
  core_reporting %>%
    select(
      display_order,
      model_label, 
      core_estimate_x100,
      core_conf_low_95_x100,
      core_conf_high_95_x100,
      core_p_value,
      relative_change_percent,
      path_correlation_with_baseline
    ),
  n = Inf,
  width = 160
)

cat("\nOutput SHA-256 values:\n")

for (output_name in names(output_sha256)) {
  cat(output_name, ": ", output_sha256[[output_name]], "\n", sep = "")
}
