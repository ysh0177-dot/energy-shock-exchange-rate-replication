# ============================================================
# R2_1_07_standardize_competing_traits.R
#
# Standardize five continuous R2.1 competing traits using the
# common h = 0 matched-support sample.
#
# This script:
#   1. verifies the frozen merged-panel SHA-256;
#   2. reproduces the original Model B h = 0 filters;
#   3. requires all five rival supports to equal 5,520 rows;
#   4. computes pooled monthly-sample z-scores once;
#   5. retains those scales for all later horizons h = 0,...,12;
#   6. does not change the frozen shock or exposure scales;
#   7. does not standardize or dummy-code mon_framework_cat;
#   8. does not construct interactions or run regressions.
# ============================================================


# =========================
# 1. Required packages
# =========================

required_packages <- c(
  "readr",
  "dplyr",
  "tibble",
  "digest"
)

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    quietly = TRUE,
    FUN.VALUE = logical(1)
  )
]

if (length(missing_packages) > 0L) {
  stop(
    "Install the following required package(s): ",
    paste(missing_packages, collapse = ", ")
  )
}

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tibble)
  library(digest)
})


# =========================
# 2. Locate revision root
# =========================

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

script_rel <- "scripts_R/standardize_competing_traits.R"

canonical_script <- normalizePath(
  file.path(package_root, script_rel),
  winslash = "/",
  mustWork = TRUE
)

if (!identical(launch_script, canonical_script)) {
  stop("Launch file does not match canonical path.", call. = FALSE)
}


# =========================
# 3. Paths and frozen input
# =========================

input_file <- file.path(
  package_root,
  "data",
  "clean_data",
  "panel_competing_traits_merged.csv"
)

standardized_output_file <- file.path(
  package_root,
  "data",
  "clean_data",
  "panel_competing_traits_standardized.csv"
)

parameter_output_file <- file.path(
  package_root,
  "results",
  "tables",
  "competing_traits_standardization_parameters.csv"
)

audit_output_file <- file.path(
  package_root,
  "results",
  "tables",
  "competing_traits_standardization_audit.csv"
)

expected_input_sha256 <- tolower(
  "0d9b802b6a10fcb16fb42849a9e8f672c958b0e4a90a8ba9bdcc43fb51ae07e6"
)

expected_full_rows <- 6220L
expected_input_columns_n <- 41L
expected_h0_rows <- 5520L
expected_countries_n <- 20L
expected_months_n <- 276L

model_window_start <- as.Date("2001-01-01")
model_window_end <- as.Date("2023-12-01")

target_iso3 <- c(
  "AUS", "BRA", "CAN", "CHL", "COL",
  "GBR", "IDN", "IND", "JPN", "KAZ",
  "KOR", "MEX", "NOR", "NZL", "PER",
  "PHL", "POL", "THA", "TUR", "ZAF"
)

continuous_rivals <- c(
  "broad_comm",
  "nonenergy_comm",
  "reserve_buffer",
  "kaopen",
  "nfa_gdp"
)

standardized_rivals <- paste0(
  continuous_rivals,
  "_z"
)

allowed_mon_framework_categories <- c(
  "exchange_rate_anchor",
  "monetary_aggregate_target",
  "inflation_targeting",
  "other"
)

reference_mon_framework_category <- "inflation_targeting"

expected_input_columns <- c(
  "date",
  "year",
  "month",
  "country",
  "iso3",
  "group",
  "exporter_dummy",
  "exr_usd",
  "ln_exr",
  "dln_exr",
  "ln_exr_lag1",
  "dln_exr_lag1",
  "dln_exr_lag2",
  "oil_supply_shock",
  "oil_supply_shock_z",
  "gpr",
  "gpt",
  "gpa",
  "gpr_z",
  "gpt_z",
  "gpa_z",
  "net_energy_imports_pct",
  "energy_exposure",
  "net_energy_imports_pct_lag1y",
  "energy_exposure_lag1y",
  "energy_exposure_z",
  "energy_exposure_lag1y_z",
  "oil_supply_x_exposure_lag1y",
  "oil_supply_x_exposure_lag1y_x_gpt",
  "oil_supply_z_x_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z",
  "oil_supply_x_exporter",
  "oil_supply_x_exporter_x_gpt",
  "model_ready_main",
  "source_year",
  "broad_comm",
  "nonenergy_comm",
  "reserve_buffer",
  "kaopen",
  "nfa_gdp",
  "mon_framework_cat"
)


# =========================
# 4. Input hash gate
# =========================

if (!file.exists(input_file)) {
  stop(
    "Required input file not found: ",
    input_file
  )
}

observed_input_sha256 <- tolower(
  digest::digest(
    file = input_file,
    algo = "sha256",
    serialize = FALSE
  )
)

input_sha256_passed <- identical(
  observed_input_sha256,
  expected_input_sha256
)

if (!input_sha256_passed) {
  stop(
    "Input SHA-256 mismatch for ",
    basename(input_file),
    ". Expected: ",
    expected_input_sha256,
    "; observed: ",
    observed_input_sha256,
    "."
  )
}


# =========================
# 5. Read merged panel
# =========================

panel <- readr::read_csv(
  input_file,
  col_types = readr::cols(
    .default = readr::col_guess(),
    
    date = readr::col_date(
      format = "%Y-%m-%d"
    ),
    
    model_ready_main = readr::col_integer(),
    
    broad_comm = readr::col_double(),
    nonenergy_comm = readr::col_double(),
    reserve_buffer = readr::col_double(),
    kaopen = readr::col_double(),
    nfa_gdp = readr::col_double(),
    
    mon_framework_cat = readr::col_character()
  ),
  na = c("", "NA"),
  name_repair = "minimal",
  show_col_types = FALSE,
  progress = FALSE
)

parse_problems <- readr::problems(panel)

if (nrow(parse_problems) > 0L) {
  print(
    dplyr::slice_head(
      parse_problems,
      n = 20L
    ),
    width = Inf
  )
  
  stop(
    "The frozen merged panel contains CSV parsing problems."
  )
}

if (!identical(
  names(panel),
  expected_input_columns
)) {
  stop(
    "The input column names or order do not match the ",
    "frozen 41-column merged-panel schema."
  )
}

if (nrow(panel) != expected_full_rows) {
  stop(
    "The merged panel must contain exactly ",
    expected_full_rows,
    " rows; observed ",
    nrow(panel),
    "."
  )
}

if (ncol(panel) != expected_input_columns_n) {
  stop(
    "The merged panel must contain exactly ",
    expected_input_columns_n,
    " columns; observed ",
    ncol(panel),
    "."
  )
}

if (any(standardized_rivals %in% names(panel))) {
  stop(
    "The input already contains one or more proposed ",
    "standardized rival columns. Use the frozen ",
    "unstandardized merged panel."
  )
}


# =========================
# 6. Key and type gates
# =========================

if (anyNA(panel$date)) {
  stop(
    "At least one date failed to parse."
  )
}

if (
  anyNA(panel$iso3) ||
  any(trimws(panel$iso3) == "")
) {
  stop(
    "At least one ISO3 identifier is missing or blank."
  )
}

if (any(
  panel$iso3 != toupper(trimws(panel$iso3))
)) {
  stop(
    "ISO3 identifiers must already be uppercase and free ",
    "of leading or trailing whitespace."
  )
}

if (
  anyNA(panel$model_ready_main) ||
  any(!panel$model_ready_main %in% c(0L, 1L))
) {
  stop(
    "model_ready_main must contain only 0 and 1, ",
    "with no missing values."
  )
}

duplicate_keys <- panel %>%
  count(
    iso3,
    date,
    name = "n"
  ) %>%
  filter(n > 1L)

if (nrow(duplicate_keys) > 0L) {
  print(
    dplyr::slice_head(
      duplicate_keys,
      n = 20L
    ),
    width = Inf
  )
  
  stop(
    "The merged panel contains duplicate iso3-date keys."
  )
}


# =========================
# 7. Verify frozen model window
# =========================

expected_months <- seq.Date(
  from = model_window_start,
  to = model_window_end,
  by = "month"
)

expected_ready_keys <- tibble::tibble(
  iso3 = rep(
    target_iso3,
    each = length(expected_months)
  ),
  
  date = rep(
    expected_months,
    times = length(target_iso3)
  )
)

model_ready_flag <- panel$model_ready_main == 1L

date_window_flag <-
  panel$date >= model_window_start &
  panel$date <= model_window_end

model_ready_data <- panel[
  model_ready_flag,
  ,
  drop = FALSE
]

observed_ready_keys <- model_ready_data %>%
  distinct(
    iso3,
    date
  )

missing_expected_ready_keys <- dplyr::anti_join(
  expected_ready_keys,
  observed_ready_keys,
  by = c(
    "iso3",
    "date"
  )
)

extra_observed_ready_keys <- dplyr::anti_join(
  observed_ready_keys,
  expected_ready_keys,
  by = c(
    "iso3",
    "date"
  )
)

window_not_model_ready_rows <- sum(
  date_window_flag &
    !model_ready_flag
)

model_ready_outside_window_rows <- sum(
  model_ready_flag &
    !date_window_flag
)

if (
  nrow(model_ready_data) != expected_h0_rows ||
  n_distinct(model_ready_data$iso3) != expected_countries_n ||
  n_distinct(model_ready_data$date) != expected_months_n ||
  nrow(missing_expected_ready_keys) != 0L ||
  nrow(extra_observed_ready_keys) != 0L ||
  window_not_model_ready_rows != 0L ||
  model_ready_outside_window_rows != 0L
) {
  if (nrow(missing_expected_ready_keys) > 0L) {
    cat(
      "\nExpected model-ready keys that are missing:\n"
    )
    
    print(
      dplyr::slice_head(
        missing_expected_ready_keys,
        n = 20L
      ),
      width = Inf
    )
  }
  
  if (nrow(extra_observed_ready_keys) > 0L) {
    cat(
      "\nUnexpected model-ready keys:\n"
    )
    
    print(
      dplyr::slice_head(
        extra_observed_ready_keys,
        n = 20L
      ),
      width = Inf
    )
  }
  
  stop(
    "The model-ready sample does not equal the frozen ",
    "20-country 2001-01 through 2023-12 key grid."
  )
}


# =========================
# 8. Reproduce Model B h = 0 support
# =========================

# Original Model B order:
#   1. filter model_ready_main == 1L;
#   2. calculate the horizon-specific lead;
#   3. at h = 0, lp_response = ln_exr - ln_exr_lag1;
#   4. apply the following common B1/B2 non-missing filters.

lp_response_h0 <-
  panel$ln_exr -
  panel$ln_exr_lag1

exposure_lag1y_z_x_gpt_z_h0 <-
  panel$energy_exposure_lag1y_z *
  panel$gpt_z

h0_filter_frame <- tibble::tibble(
  ln_exr_lag1 =
    panel$ln_exr_lag1,
  
  lp_response =
    lp_response_h0,
  
  oil_supply_shock_z =
    panel$oil_supply_shock_z,
  
  gpt_z =
    panel$gpt_z,
  
  energy_exposure_lag1y_z =
    panel$energy_exposure_lag1y_z,
  
  oil_supply_z_x_exposure_lag1y_z =
    panel$oil_supply_z_x_exposure_lag1y_z,
  
  exposure_lag1y_z_x_gpt_z =
    exposure_lag1y_z_x_gpt_z_h0,
  
  oil_supply_z_x_exposure_lag1y_z_x_gpt_z =
    panel$oil_supply_z_x_exposure_lag1y_z_x_gpt_z,
  
  dln_exr_lag1 =
    panel$dln_exr_lag1,
  
  dln_exr_lag2 =
    panel$dln_exr_lag2
)

h0_filter_nonfinite_counts <- vapply(
  h0_filter_frame,
  function(variable_values) {
    as.integer(
      sum(
        !is.na(variable_values) &
          !is.finite(variable_values)
      )
    )
  },
  FUN.VALUE = integer(1),
  USE.NAMES = TRUE
)

if (any(h0_filter_nonfinite_counts > 0L)) {
  stop(
    "An h=0 Model B filter variable contains non-missing, ",
    "non-finite values: ",
    paste(
      names(
        h0_filter_nonfinite_counts[
          h0_filter_nonfinite_counts > 0L
        ]
      ),
      collapse = ", "
    ),
    "."
  )
}

h0_base_support <-
  model_ready_flag &
  stats::complete.cases(
    h0_filter_frame
  )

h0_rows_removed_by_explicit_filters <- sum(
  model_ready_flag &
    !h0_base_support
)

if (
  sum(h0_base_support) != expected_h0_rows ||
  h0_rows_removed_by_explicit_filters != 0L
) {
  stop(
    "The original Model B h=0 filters do not retain exactly ",
    expected_h0_rows,
    " observations."
  )
}


# =========================
# 9. Validate continuous rivals
# =========================

rival_nonfinite_counts <- vapply(
  continuous_rivals,
  function(variable_name) {
    variable_values <- panel[[
      variable_name
    ]]
    
    as.integer(
      sum(
        !is.na(variable_values) &
          !is.finite(variable_values)
      )
    )
  },
  FUN.VALUE = integer(1),
  USE.NAMES = TRUE
)

if (any(rival_nonfinite_counts > 0L)) {
  stop(
    "At least one continuous rival contains non-missing, ",
    "non-finite values: ",
    paste(
      names(
        rival_nonfinite_counts[
          rival_nonfinite_counts > 0L
        ]
      ),
      collapse = ", "
    ),
    "."
  )
}

rival_missing_inside_h0 <- vapply(
  continuous_rivals,
  function(variable_name) {
    as.integer(
      sum(
        h0_base_support &
          is.na(panel[[variable_name]])
      )
    )
  },
  FUN.VALUE = integer(1),
  USE.NAMES = TRUE
)

if (any(rival_missing_inside_h0 > 0L)) {
  stop(
    "At least one continuous rival is missing within the ",
    "original Model B h=0 sample: ",
    paste(
      names(
        rival_missing_inside_h0[
          rival_missing_inside_h0 > 0L
        ]
      ),
      collapse = ", "
    ),
    "."
  )
}


# =========================
# 10. Validate categorical boundary
# =========================

if (!is.character(panel$mon_framework_cat)) {
  stop(
    "mon_framework_cat must remain character."
  )
}

observed_mon_framework_categories <- sort(
  unique(
    stats::na.omit(
      panel$mon_framework_cat
    )
  )
)

unexpected_mon_framework_categories <- setdiff(
  observed_mon_framework_categories,
  allowed_mon_framework_categories
)

if (length(unexpected_mon_framework_categories) > 0L) {
  stop(
    "Unexpected mon_framework_cat value(s): ",
    paste(
      unexpected_mon_framework_categories,
      collapse = ", "
    ),
    "."
  )
}

missing_mon_framework_inside_h0 <- sum(
  h0_base_support &
    is.na(panel$mon_framework_cat)
)

if (missing_mon_framework_inside_h0 != 0L) {
  stop(
    "mon_framework_cat is missing within the h=0 sample."
  )
}

reference_category_rows_h0 <- sum(
  h0_base_support &
    panel$mon_framework_cat ==
    reference_mon_framework_category
)

if (reference_category_rows_h0 == 0L) {
  stop(
    "The frozen reference category has zero support in ",
    "the h=0 matched-support sample."
  )
}


# =========================
# 11. Construct five fixed z-scores
# =========================

original_input_columns <- names(panel)
standardized_panel <- panel

parameter_rows <- vector(
  mode = "list",
  length = length(continuous_rivals)
)

for (
  rival_index in seq_along(continuous_rivals)
) {
  source_variable <- continuous_rivals[
    rival_index
  ]
  
  standardized_variable <- standardized_rivals[
    rival_index
  ]
  
  source_values <- panel[[
    source_variable
  ]]
  
  prospective_interaction <-
    panel$oil_supply_shock_z *
    source_values
  
  matched_support <-
    h0_base_support &
    !is.na(source_values) &
    !is.na(prospective_interaction) &
    is.finite(source_values) &
    is.finite(prospective_interaction)
  
  matched_support_rows <- sum(
    matched_support
  )
  
  # Implementation-level governance constraint:
  # all five supports must remain identical to the full h=0
  # support. Any difference stops construction for author review.
  if (matched_support_rows != expected_h0_rows) {
    stop(
      source_variable,
      " has ",
      matched_support_rows,
      " h=0 matched-support observations; expected ",
      expected_h0_rows,
      ". Construction is stopped rather than computing ",
      "a variable-specific scale on a different sample."
    )
  }
  
  scale_mean <- mean(
    source_values[
      matched_support
    ]
  )
  
  scale_sd <- stats::sd(
    source_values[
      matched_support
    ]
  )
  
  if (
    !is.finite(scale_mean) ||
    !is.finite(scale_sd) ||
    scale_sd <= 0
  ) {
    stop(
      "Invalid standardization parameters for ",
      source_variable,
      "."
    )
  }
  
  standardized_values <- rep(
    NA_real_,
    nrow(panel)
  )
  
  standardized_values[
    matched_support
  ] <- (
    source_values[
      matched_support
    ] -
      scale_mean
  ) / scale_sd
  
  standardized_panel[[
    standardized_variable
  ]] <- standardized_values
  
  z_mean_on_support <- mean(
    standardized_values[
      matched_support
    ]
  )
  
  z_sd_on_support <- stats::sd(
    standardized_values[
      matched_support
    ]
  )
  
  # This repeats the construction expression and is therefore
  # a construction self-consistency check, not an independent
  # empirical validation.
  reconstruction_values <- (
    source_values[
      matched_support
    ] -
      scale_mean
  ) / scale_sd
  
  reconstruction_max_abs_error <- max(
    abs(
      standardized_values[
        matched_support
      ] -
        reconstruction_values
    )
  )
  
  missing_z_inside_support <- sum(
    is.na(
      standardized_values[
        matched_support
      ]
    )
  )
  
  nonmissing_z_outside_support <- sum(
    !is.na(
      standardized_values[
        !matched_support
      ]
    )
  )
  
  parameter_rows[[
    rival_index
  ]] <- tibble::tibble(
    source_variable =
      source_variable,
    
    standardized_variable =
      standardized_variable,
    
    standardization_sample =
      paste0(
        "Full uniform h=0 matched support based on the ",
        "original Model B filters plus non-missing ",
        "Shock x rival inputs; all five rivals must retain ",
        "the complete 5,520 observations or the script aborts"
      ),
    
    n_obs =
      matched_support_rows,
    
    n_countries =
      n_distinct(
        panel$iso3[
          matched_support
        ]
      ),
    
    n_months =
      n_distinct(
        panel$date[
          matched_support
        ]
      ),
    
    first_date =
      min(
        panel$date[
          matched_support
        ]
      ),
    
    last_date =
      max(
        panel$date[
          matched_support
        ]
      ),
    
    raw_mean =
      scale_mean,
    
    raw_sd =
      scale_sd,
    
    raw_min =
      min(
        source_values[
          matched_support
        ]
      ),
    
    raw_max =
      max(
        source_values[
          matched_support
        ]
      ),
    
    z_mean_on_support =
      z_mean_on_support,
    
    z_sd_on_support =
      z_sd_on_support,
    
    reconstruction_max_abs_error =
      reconstruction_max_abs_error,
    
    missing_z_inside_support =
      missing_z_inside_support,
    
    nonmissing_z_outside_support =
      nonmissing_z_outside_support,
    
    support_count_passed =
      matched_support_rows ==
      expected_h0_rows,
    
    z_mean_passed =
      abs(
        z_mean_on_support
      ) <= 1e-12,
    
    z_sd_passed =
      abs(
        z_sd_on_support -
          1
      ) <= 1e-12,
    
    reconstruction_passed =
      reconstruction_max_abs_error <=
      1e-15,
    
    missing_pattern_passed =
      missing_z_inside_support == 0L &&
      nonmissing_z_outside_support == 0L
  )
}

parameter_output <- dplyr::bind_rows(
  parameter_rows
)


# =========================
# 12. Post-construction gates
# =========================

expected_output_columns <- c(
  original_input_columns,
  standardized_rivals
)

if (!identical(
  names(standardized_panel),
  expected_output_columns
)) {
  stop(
    "The output columns do not equal the frozen input columns ",
    "followed by the five new z-score columns."
  )
}

original_column_checks <- vapply(
  original_input_columns,
  function(column_name) {
    identical(
      panel[[column_name]],
      standardized_panel[[column_name]]
    )
  },
  FUN.VALUE = logical(1),
  USE.NAMES = TRUE
)

all_original_columns_unchanged <- all(
  original_column_checks
)

if (!all_original_columns_unchanged) {
  stop(
    "Original merged-panel columns changed: ",
    paste(
      names(
        original_column_checks[
          !original_column_checks
        ]
      ),
      collapse = ", "
    ),
    "."
  )
}

frozen_core_scales_unchanged <-
  identical(
    panel$oil_supply_shock_z,
    standardized_panel$oil_supply_shock_z
  ) &&
  identical(
    panel$energy_exposure_lag1y_z,
    standardized_panel$energy_exposure_lag1y_z
  )

if (!frozen_core_scales_unchanged) {
  stop(
    "The frozen oil-shock or energy-exposure scale changed."
  )
}

if (!is.character(
  standardized_panel$mon_framework_cat
)) {
  stop(
    "mon_framework_cat was not preserved as character."
  )
}

parameter_gate_columns <- c(
  "support_count_passed",
  "z_mean_passed",
  "z_sd_passed",
  "reconstruction_passed",
  "missing_pattern_passed"
)

all_parameter_gates_passed <- all(
  unlist(
    parameter_output[
      parameter_gate_columns
    ],
    use.names = FALSE
  )
)

if (!all_parameter_gates_passed) {
  print(
    parameter_output,
    width = Inf
  )
  
  stop(
    "At least one standardization gate failed."
  )
}

total_missing_z_inside_h0 <- sum(
  vapply(
    standardized_rivals,
    function(variable_name) {
      as.integer(
        sum(
          h0_base_support &
            is.na(
              standardized_panel[[
                variable_name
              ]]
            )
        )
      )
    },
    FUN.VALUE = integer(1)
  )
)

total_nonmissing_z_outside_h0 <- sum(
  vapply(
    standardized_rivals,
    function(variable_name) {
      as.integer(
        sum(
          !h0_base_support &
            !is.na(
              standardized_panel[[
                variable_name
              ]]
            )
        )
      )
    },
    FUN.VALUE = integer(1)
  )
)

if (
  total_missing_z_inside_h0 != 0L ||
  total_nonmissing_z_outside_h0 != 0L
) {
  stop(
    "The standardized variables do not follow the frozen ",
    "h=0 support missing-value pattern."
  )
}


# =========================
# 13. Write panel and parameters
# =========================

readr::write_csv(
  standardized_panel,
  standardized_output_file,
  na = ""
)

readr::write_csv(
  parameter_output,
  parameter_output_file,
  na = ""
)

standardized_output_sha256 <- tolower(
  digest::digest(
    file = standardized_output_file,
    algo = "sha256",
    serialize = FALSE
  )
)

parameter_output_sha256 <- tolower(
  digest::digest(
    file = parameter_output_file,
    algo = "sha256",
    serialize = FALSE
  )
)


# =========================
# 14. Build audit table
# =========================

support_rows_text <- paste(
  paste0(
    parameter_output$source_variable,
    "=",
    parameter_output$n_obs
  ),
  collapse = " | "
)

scale_means_text <- paste(
  sprintf(
    "%s=%.17g",
    parameter_output$source_variable,
    parameter_output$raw_mean
  ),
  collapse = " | "
)

scale_sds_text <- paste(
  sprintf(
    "%s=%.17g",
    parameter_output$source_variable,
    parameter_output$raw_sd
  ),
  collapse = " | "
)

z_means_text <- paste(
  sprintf(
    "%s=%.17g",
    parameter_output$standardized_variable,
    parameter_output$z_mean_on_support
  ),
  collapse = " | "
)

z_sds_text <- paste(
  sprintf(
    "%s=%.17g",
    parameter_output$standardized_variable,
    parameter_output$z_sd_on_support
  ),
  collapse = " | "
)

category_counts_h0 <- standardized_panel %>%
  mutate(
    .h0_support = h0_base_support
  ) %>%
  filter(
    .h0_support
  ) %>%
  count(
    mon_framework_cat,
    name = "monthly_rows"
  )

category_support_h0 <- tibble::tibble(
  mon_framework_cat =
    allowed_mon_framework_categories
) %>%
  left_join(
    category_counts_h0,
    by = "mon_framework_cat"
  ) %>%
  mutate(
    monthly_rows = ifelse(
      is.na(monthly_rows),
      0L,
      as.integer(monthly_rows)
    )
  )

category_support_h0_text <- paste(
  paste0(
    category_support_h0$mon_framework_cat,
    "=",
    category_support_h0$monthly_rows
  ),
  collapse = " | "
)

audit_output <- tibble::tibble(
  script =
    "R2_1_07_standardize_competing_traits.R",
  
  construction_stage =
    paste0(
      "Five continuous competing traits standardized on ",
      "the common h=0 matched-support sample only; no ",
      "interaction construction, regression, or inference"
    ),
  
  input_file =
    basename(input_file),
  
  expected_input_sha256 =
    expected_input_sha256,
  
  observed_input_sha256 =
    observed_input_sha256,
  
  input_sha256_check_passed =
    input_sha256_passed,
  
  input_rows =
    nrow(panel),
  
  input_columns =
    ncol(panel),
  
  output_rows =
    nrow(standardized_panel),
  
  output_columns =
    ncol(standardized_panel),
  
  duplicate_iso3_date_rows =
    nrow(duplicate_keys),
  
  model_ready_rows =
    sum(model_ready_flag),
  
  model_ready_countries =
    n_distinct(
      panel$iso3[
        model_ready_flag
      ]
    ),
  
  model_ready_months =
    n_distinct(
      panel$date[
        model_ready_flag
      ]
    ),
  
  model_window_start =
    as.character(
      model_window_start
    ),
  
  model_window_end =
    as.character(
      model_window_end
    ),
  
  window_not_model_ready_rows =
    window_not_model_ready_rows,
  
  model_ready_outside_window_rows =
    model_ready_outside_window_rows,
  
  h0_support_definition =
    paste0(
      "Original Model B ordering: first restrict to ",
      "model_ready_main==1; at h=0 set lp_response=",
      "ln_exr-ln_exr_lag1; then apply the original ",
      "common Model B1/B2 non-missing filters"
    ),
  
  h0_base_support_rows =
    sum(h0_base_support),
  
  h0_rows_removed_by_explicit_filters =
    h0_rows_removed_by_explicit_filters,
  
  continuous_rivals =
    paste(
      continuous_rivals,
      collapse = " | "
    ),
  
  standardized_variables =
    paste(
      standardized_rivals,
      collapse = " | "
    ),
  
  matched_support_rows =
    support_rows_text,
  
  all_rival_h0_supports_identical =
    all(
      parameter_output$n_obs ==
        expected_h0_rows
    ),
  
  matched_support_uniformity_gate =
    paste0(
      "All five rival matched supports must equal the full ",
      "5,520-observation h=0 sample. The script aborts if ",
      "any support differs rather than silently computing ",
      "scales on different samples."
    ),
  
  governance_sync_note =
    paste0(
      "Implementation constraint to retain in the next ",
      "governance synchronization: the five continuous ",
      "rival h=0 supports must be identical; any difference ",
      "requires author review before standardization."
    ),
  
  matched_support_comparison_note =
    paste0(
      "All five continuous rivals are complete on the same ",
      "5,520 observations. Later baseline B1 and B1 plus ",
      "Shock x rival models can therefore be compared without ",
      "changes in sample composition."
    ),
  
  scale_means =
    scale_means_text,
  
  scale_sds =
    scale_sds_text,
  
  standardized_means_on_support =
    z_means_text,
  
  standardized_sds_on_support =
    z_sds_text,
  
  maximum_reconstruction_abs_error =
    max(
      parameter_output$
        reconstruction_max_abs_error
    ),
  
  reconstruction_check_interpretation =
    paste0(
      "Construction self-consistency only; this check ",
      "recomputes the identical expression used for ",
      "assignment and is not independent empirical validation."
    ),
  
  standardization_rule =
    paste0(
      "Each continuous rival is standardized once using ",
      "the common h=0 matched-support mean and R sample SD; ",
      "the same scale must be retained for h=0 through h=12."
    ),
  
  horizon_scale_rule =
    paste0(
      "No horizon-specific restandardization is permitted; ",
      "the h=0 scale is fixed across all horizons."
    ),
  
  horizon_scale_consequence =
    paste0(
      "Because the h=0 scale is fixed, the realized mean and ",
      "sample SD of each standardized rival may depart from ",
      "(0,1) within the progressively smaller h>0 estimation ",
      "samples. This is intentional and must not be corrected."
    ),
  
  common_reference_sample_note =
    paste0(
      "The frozen oil shock, lagged energy exposure, and all ",
      "five continuous rivals use the same 5,520-observation ",
      "reference sample for their standardization scales."
    ),
  
  joint_model_scale_rule =
    paste0(
      "Any later joint specification must reuse these stored ",
      "z-score variables and must not recompute scales on the ",
      "joint-model sample."
    ),
  
  frozen_core_scale_rule =
    paste0(
      "oil_supply_shock_z and energy_exposure_lag1y_z retain ",
      "their frozen 20-country main-panel scales on every ",
      "matched support and are not recomputed here."
    ),
  
  frozen_core_scales_unchanged =
    frozen_core_scales_unchanged,
  
  all_original_columns_unchanged =
    all_original_columns_unchanged,
  
  all_parameter_gates_passed =
    all_parameter_gates_passed,
  
  total_missing_z_inside_h0 =
    total_missing_z_inside_h0,
  
  total_nonmissing_z_outside_h0 =
    total_nonmissing_z_outside_h0,
  
  mon_framework_storage_class =
    class(
      standardized_panel$mon_framework_cat
    )[1],
  
  mon_framework_reference_category =
    reference_mon_framework_category,
  
  mon_framework_h0_support =
    category_support_h0_text,
  
  mon_framework_standardization_status =
    paste0(
      "Not applicable; retained as an unmodified ",
      "character variable."
    ),
  
  horse_race_table_scale_note =
    paste0(
      "The five continuous rival interactions are expressed ",
      "per one pooled-sample SD. The monetary-framework term ",
      "is an other-versus-inflation-targeting categorical ",
      "contrast and must not be compared numerically as if ",
      "it had the same unit."
    ),
  
  dummy_encoding_status =
    paste0(
      "Not performed; the modeling stage must explicitly ",
      "use inflation_targeting as the reference category."
    ),
  
  downstream_parameter_assertion_rule =
    paste0(
      "The subsequent estimation script must hard-code and ",
      "verify the five means and sample SDs reported here, ",
      "as well as the standardized-panel SHA-256, before ",
      "estimating any model."
    ),
  
  interaction_construction_status =
    "Not performed in this script",
  
  regression_status =
    "Not performed in this script",
  
  output_serialization_note =
    paste0(
      "The standardized CSV is newly serialized by ",
      "readr::write_csv with blank missing fields; inherited ",
      "columns must be compared by value rather than by ",
      "whole-file hash."
    ),
  
  standardized_output_file =
    basename(
      standardized_output_file
    ),
  
  standardized_output_sha256 =
    standardized_output_sha256,
  
  parameter_output_file =
    basename(
      parameter_output_file
    ),
  
  parameter_output_sha256 =
    parameter_output_sha256,
  
  gate_fields_interpretation =
    paste0(
      "All source-hash, key-grid, h=0 support, finite-value, ",
      "z-score, missing-pattern, and inherited-column checks ",
      "passed before the audit file was written."
    )
)

readr::write_csv(
  audit_output,
  audit_output_file,
  na = ""
)


# =========================
# 15. Console report
# =========================

cat(
  "\n============================================================\n"
)

cat(
  "R2.1 competing-traits standardization completed\n"
)

cat(
  "============================================================\n"
)

cat(
  "Standardized panel: ",
  standardized_output_file,
  "\n",
  sep = ""
)

cat(
  "Standardized panel SHA-256: ",
  standardized_output_sha256,
  "\n",
  sep = ""
)

cat(
  "Parameter output: ",
  parameter_output_file,
  "\n",
  sep = ""
)

cat(
  "Audit output: ",
  audit_output_file,
  "\n\n",
  sep = ""
)

cat(
  "Standardization parameters:\n"
)

print(
  parameter_output,
  width = Inf
)

cat(
  "\nAudit summary:\n"
)

print(
  audit_output,
  width = Inf
)