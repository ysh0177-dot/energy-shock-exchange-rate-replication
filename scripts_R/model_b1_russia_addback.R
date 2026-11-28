# ============================================================
# model_b1_russia_addback.R
#
# Reviewer R1.1:
# Russia add-back robustness for Model B1
#
# Design:
# 1. Freeze the existing 20-country panel and its original
#    2001-01 to 2023-12 standardization scale.
# 2. Reproduce the frozen Model B1 output before proceeding.
# 3. Re-estimate Model B1 over the same 2001-01 to 2021-12
#    lead-safe window for:
#       (a) the original 20 countries;
#       (b) the original 20 countries plus Russia.
# 4. Change only country composition.
# 5. Use the verified baseline inference:
#       country and month two-way clustered standard errors.
#
# beta_1 is measured per 1-SD oil shock x 1-SD exposure.
# Re-standardizing over the 21-country/common-period sample
# would change the coefficient's units. Russia is therefore
# placed on the frozen original 20-country scale.
#
# This script writes new files only under:
# results/tables/
# ============================================================

rm(list = ls())

library(readr)
library(dplyr)
library(tidyr)
library(lubridate)
library(tibble)
library(fixest)

# ============================================================
# 1. Locate project root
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
  stop("Script must be located in scripts_R.", call. = FALSE)
}

project_root <- dirname(script_dir)

SCRIPT_REL <- "scripts_R/model_b1_russia_addback.R"

SCRIPT_PATH <- normalizePath(
  file.path(project_root, SCRIPT_REL),
  winslash = "/",
  mustWork = TRUE
)

if (!identical(launch_script, SCRIPT_PATH)) {
  stop("Launch file does not match canonical path.", call. = FALSE)
}

# ============================================================
# 2. Paths
# ============================================================

frozen_panel_file <- file.path(
  project_root,
  "data",
  "model_data",
  "panel_monthly_main_20c.csv"
)

frozen_irf_file <- file.path(
  project_root,
  "results",
  "tables",
  "panel_lp_model_b_20c_irf_key_terms.csv"
)

imf_er_file <- file.path(
  project_root,
  "data",
  "raw_data",
  "IMF_ER_full_dataset_2026.csv"
)

wdi_file <- file.path(
  project_root,
  "data",
  "raw_data",
  "world_bank_net_energy_imports_raw.csv"
)

output_dir <- file.path(
  project_root,
  "results",
  "tables"
)

out_irf_long <- file.path(
  output_dir,
  "russia_addback_B1_2001_2021_irf_long.csv"
)

out_comparison <- file.path(
  output_dir,
  "russia_addback_B1_2001_2021_comparison.csv"
)

out_exposure_rank <- file.path(
  output_dir,
  "russia_exposure_z_rank_2001_2021.csv"
)

out_audit <- file.path(
  output_dir,
  "russia_addback_B1_2001_2021_audit.csv"
)

required_input_files <- c(
  frozen_panel_file,
  frozen_irf_file,
  imf_er_file,
  wdi_file
)

missing_input_files <- required_input_files[
  !file.exists(required_input_files)
]

if (length(missing_input_files) > 0L) {
  stop(
    "Required input files are missing:\n",
    paste(missing_input_files, collapse = "\n")
  )
}

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

cat(
  "\nProject root: ", project_root,
  "\nFrozen panel: ", frozen_panel_file,
  "\nFrozen Model B output: ", frozen_irf_file,
  "\nIMF ER input: ", imf_er_file,
  "\nWDI input: ", wdi_file,
  "\nOutput directory: ", output_dir,
  "\n\n",
  sep = ""
)

# ============================================================
# 3. Locked settings
# ============================================================

horizons <- 0:12

common_start <- as.Date("2001-01-01")
common_response_end <- as.Date("2021-12-01")

russia_series_code <- "RUS.XDC_USD.EOP_RT.M"

expected_main_iso3 <- c(
  "AUS", "BRA", "CAN", "CHL", "COL",
  "GBR", "IDN", "IND", "JPN", "KAZ",
  "KOR", "MEX", "NOR", "NZL", "PER",
  "PHL", "POL", "THA", "TUR", "ZAF"
)

# Previously audited values from the frozen 20-country panel.
locked_oil_mean <- 0.15055424403417431
locked_oil_sd <- 1.3290168873890305

locked_exposure_lag_mean <- 40.713574550867826
locked_exposure_lag_sd <- 165.96082250104843

numeric_tolerance <- 1e-10

# Coefficients and standard errors should be numerically identical.
coefficient_tolerance <- 1e-10
standard_error_tolerance <- 1e-10

# Confidence intervals and p-values can differ slightly across
# fixest versions because of small-sample degrees-of-freedom handling.
confidence_interval_tolerance <- 1e-8
p_value_tolerance <- 1e-8

fixest_version <- as.character(
  utils::packageVersion("fixest")
)

# ============================================================
# 4. Helper functions
# ============================================================

observed_values <- function(x) {
  values <- unique(as.character(x))
  values <- values[!is.na(values)]
  
  if (length(values) == 0L) {
    return("<all missing>")
  }
  
  paste(values, collapse = " | ")
}

coerce_numeric_strict <- function(x, variable_label) {
  raw_character <- trimws(as.character(x))
  
  converted <- suppressWarnings(
    as.numeric(raw_character)
  )
  
  bad_index <- (
    !is.na(x) &
      nzchar(raw_character) &
      is.na(converted)
  )
  
  if (any(bad_index)) {
    bad_values <- unique(raw_character[bad_index])
    bad_values <- bad_values[
      seq_len(min(5L, length(bad_values)))
    ]
    
    stop(
      "Numeric conversion failed for ",
      variable_label,
      ". Example raw values: ",
      paste(bad_values, collapse = " | ")
    )
  }
  
  converted
}

max_abs_diff_same_na <- function(actual, expected, label) {
  if (length(actual) != length(expected)) {
    stop(
      label,
      ": actual and expected vectors have different lengths."
    )
  }
  
  na_pattern_mismatch <- xor(
    is.na(actual),
    is.na(expected)
  )
  
  if (any(na_pattern_mismatch)) {
    stop(
      label,
      ": actual and expected values have different NA patterns. ",
      "Number of mismatched rows = ",
      sum(na_pattern_mismatch)
    )
  }
  
  usable <- !is.na(actual) & !is.na(expected)
  
  if (!any(usable)) {
    return(0)
  }
  
  max(
    abs(actual[usable] - expected[usable]),
    na.rm = TRUE
  )
}

assert_numeric_identity <- function(
    actual,
    expected,
    label,
    tolerance = numeric_tolerance) {
  
  difference <- max_abs_diff_same_na(
    actual = actual,
    expected = expected,
    label = label
  )
  
  if (difference > tolerance) {
    stop(
      label,
      " failed. Maximum absolute difference = ",
      format(difference, scientific = TRUE),
      "; tolerance = ",
      format(tolerance, scientific = TRUE)
    )
  }
  
  difference
}

safe_min_date <- function(x) {
  if (length(x) == 0L || all(is.na(x))) {
    return(as.Date(NA))
  }
  
  min(x, na.rm = TRUE)
}

safe_max_date <- function(x) {
  if (length(x) == 0L || all(is.na(x))) {
    return(as.Date(NA))
  }
  
  max(x, na.rm = TRUE)
}

make_lp_data <- function(sample_data, h) {
  # The authoritative 08_panel_lp_heterogeneity.R first creates:
  #
  # main_sample <- panel %>% filter(model_ready_main == 1L)
  #
  # and only then calls make_lp_data(), where lead() is computed.
  # Therefore, filtering before lead() is intentional:
  #
  # h = 0  -> 5,520 observations in the frozen full sample
  # h = 12 -> 5,280 observations in the frozen full sample
  #
  # Do not move lead() to the unfiltered 2000-2025 panel.
  
  sample_data %>%
    arrange(iso3, date) %>%
    group_by(iso3) %>%
    mutate(
      ln_exr_lead_h = lead(ln_exr, h),
      lp_response = ln_exr_lead_h - ln_exr_lag1
    ) %>%
    ungroup() %>%
    mutate(
      date_fe = year(date) * 100L + month(date),
      
      # Retained to reproduce the exact sample filter used
      # by the authoritative 08 script.
      exposure_lag1y_z_x_gpt_z =
        energy_exposure_lag1y_z * gpt_z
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
      !is.na(
        oil_supply_z_x_exposure_lag1y_z_x_gpt_z
      ),
      !is.na(dln_exr_lag1),
      !is.na(dln_exr_lag2)
    )
}

run_b1_one_horizon <- function(sample_data, h, sample_name) {
  lp_data <- make_lp_data(sample_data, h)
  
  if (nrow(lp_data) == 0L) {
    stop(
      "No usable observations for ",
      sample_name,
      " at horizon h = ",
      h
    )
  }
  
  model_b1 <- feols(
    lp_response ~
      oil_supply_z_x_exposure_lag1y_z +
      energy_exposure_lag1y_z +
      dln_exr_lag1 +
      dln_exr_lag2 |
      iso3 + date_fe,
    data = lp_data,
    
    # Verified baseline inference.
    vcov = ~ iso3 + date_fe
  )
  
  coefficient_table <- as.data.frame(
    coeftable(model_b1)
  )
  
  coefficient_table$term <- rownames(coefficient_table)
  rownames(coefficient_table) <- NULL
  
  target_term <- "oil_supply_z_x_exposure_lag1y_z"
  
  target_row <- coefficient_table %>%
    filter(term == target_term)
  
  if (nrow(target_row) != 1L) {
    stop(
      "Cannot uniquely extract ",
      target_term,
      " for ",
      sample_name,
      " at h = ",
      h
    )
  }
  
  p_column <- grep(
    "^Pr",
    names(target_row),
    value = TRUE
  )
  
  if (length(p_column) != 1L) {
    stop(
      "Cannot identify the p-value column for ",
      sample_name,
      " at h = ",
      h
    )
  }
  
  confidence_interval <- tryCatch(
    confint(model_b1, level = 0.95),
    error = function(e) NULL
  )
  
  if (is.null(confidence_interval) ||
      !target_term %in% rownames(confidence_interval)) {
    stop(
      "fixest::confint() failed for ",
      sample_name,
      " at h = ",
      h,
      ". No normal-approximation fallback is allowed ",
      "in this audit."
    )
  }
  
  first_base_date <- safe_min_date(lp_data$date)
  last_base_date <- safe_max_date(lp_data$date)
  
  tibble(
    sample = sample_name,
    horizon = h,
    term = target_term,
    estimate = target_row$Estimate,
    std_error = target_row$`Std. Error`,
    conf_low_95 =
      confidence_interval[target_term, 1],
    conf_high_95 =
      confidence_interval[target_term, 2],
    p_value = target_row[[p_column]],
    n_obs = as.integer(nobs(model_b1)),
    n_countries = n_distinct(lp_data$iso3),
    n_months = n_distinct(lp_data$date_fe),
    first_base_date = first_base_date,
    last_base_date = last_base_date,
    first_response_date =
      first_base_date %m+% months(h),
    last_response_date =
      last_base_date %m+% months(h)
  )
}

run_b1_all_horizons <- function(sample_data, sample_name) {
  bind_rows(lapply(horizons, function(h) {
    run_b1_one_horizon(
      sample_data = sample_data,
      h = h,
      sample_name = sample_name
    )
  }))
}

# ============================================================
# 5. Read and freeze the authoritative 20-country panel
# ============================================================

panel20 <- read_csv(
  frozen_panel_file,
  show_col_types = FALSE
) %>%
  mutate(
    date = as.Date(date),
    model_ready_main = as.integer(model_ready_main)
  )

required_panel_columns <- c(
  "date",
  "country",
  "iso3",
  "group",
  "model_ready_main",
  "exr_usd",
  "ln_exr",
  "dln_exr",
  "ln_exr_lag1",
  "dln_exr_lag1",
  "dln_exr_lag2",
  "oil_supply_shock",
  "oil_supply_shock_z",
  "gpt_z",
  "energy_exposure_lag1y",
  "energy_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z"
)

missing_panel_columns <- setdiff(
  required_panel_columns,
  names(panel20)
)

if (length(missing_panel_columns) > 0L) {
  stop(
    "Frozen panel is missing required columns: ",
    paste(missing_panel_columns, collapse = ", ")
  )
}

if (nrow(panel20) != 6220L) {
  stop(
    "Frozen panel mismatch: expected 6,220 total rows, found ",
    nrow(panel20),
    ". Do not substitute the non-companion 6,240-row panel."
  )
}

if (nrow(panel20) !=
    nrow(distinct(panel20, iso3, date))) {
  stop("Duplicate iso3-date rows in the frozen panel.")
}

if (!setequal(
  unique(panel20$iso3),
  expected_main_iso3
)) {
  stop(
    "The country list in the frozen panel does not match ",
    "the locked 20-country sample."
  )
}

if (min(panel20$date) != as.Date("2000-01-01") ||
    max(panel20$date) != as.Date("2025-11-01")) {
  stop(
    "Frozen panel raw date range mismatch. Observed: ",
    min(panel20$date),
    " to ",
    max(panel20$date)
  )
}

rows_per_country <- panel20 %>%
  count(iso3, name = "n_rows")

if (!isTRUE(all(rows_per_country$n_rows == 311L))) {
  stop(
    "The frozen panel does not contain 311 rows per country."
  )
}

main20_full <- panel20 %>%
  filter(model_ready_main == 1L)

if (nrow(main20_full) != 5520L) {
  stop(
    "Frozen model-ready sample mismatch: expected 5,520 rows, found ",
    nrow(main20_full)
  )
}

if (n_distinct(main20_full$iso3) != 20L ||
    n_distinct(main20_full$date) != 276L ||
    min(main20_full$date) != as.Date("2001-01-01") ||
    max(main20_full$date) != as.Date("2023-12-01")) {
  stop(
    "Frozen model-ready sample is not the locked balanced ",
    "20-country, 2001-01 to 2023-12 sample."
  )
}

if (nrow(main20_full) !=
    n_distinct(main20_full$iso3) *
    n_distinct(main20_full$date)) {
  stop("The frozen model-ready sample is not balanced.")
}

# ============================================================
# 5A. Verify the frozen-panel FX construction recipe
# ============================================================

if (any(
  !is.na(panel20$exr_usd) &
  panel20$exr_usd <= 0
)) {
  stop(
    "The frozen panel contains non-positive exchange-rate values."
  )
}

panel20_fx_formula_check <- panel20 %>%
  arrange(iso3, date) %>%
  group_by(iso3) %>%
  mutate(
    expected_ln_exr =
      log(exr_usd),
    
    expected_dln_exr =
      ln_exr - lag(ln_exr, 1),
    
    expected_ln_exr_lag1 =
      lag(ln_exr, 1),
    
    expected_dln_exr_lag1 =
      lag(dln_exr, 1),
    
    expected_dln_exr_lag2 =
      lag(dln_exr, 2)
  ) %>%
  ungroup()

ln_exr_formula_max_diff <- assert_numeric_identity(
  actual = panel20_fx_formula_check$ln_exr,
  expected = panel20_fx_formula_check$expected_ln_exr,
  label = "Frozen-panel ln_exr = log(exr_usd)"
)

dln_exr_formula_max_diff <- assert_numeric_identity(
  actual = panel20_fx_formula_check$dln_exr,
  expected = panel20_fx_formula_check$expected_dln_exr,
  label = "Frozen-panel dln_exr construction"
)

ln_exr_lag1_formula_max_diff <- assert_numeric_identity(
  actual = panel20_fx_formula_check$ln_exr_lag1,
  expected =
    panel20_fx_formula_check$expected_ln_exr_lag1,
  label = "Frozen-panel ln_exr_lag1 construction"
)

dln_exr_lag1_formula_max_diff <- assert_numeric_identity(
  actual = panel20_fx_formula_check$dln_exr_lag1,
  expected =
    panel20_fx_formula_check$expected_dln_exr_lag1,
  label = "Frozen-panel dln_exr_lag1 construction"
)

dln_exr_lag2_formula_max_diff <- assert_numeric_identity(
  actual = panel20_fx_formula_check$dln_exr_lag2,
  expected =
    panel20_fx_formula_check$expected_dln_exr_lag2,
  label = "Frozen-panel dln_exr_lag2 construction"
)

# ============================================================
# 6. Recover and validate the frozen 20-country scale
# ============================================================

oil_mean <- mean(
  main20_full$oil_supply_shock,
  na.rm = TRUE
)

oil_sd <- sd(
  main20_full$oil_supply_shock,
  na.rm = TRUE
)

exposure_lag_mean <- mean(
  main20_full$energy_exposure_lag1y,
  na.rm = TRUE
)

exposure_lag_sd <- sd(
  main20_full$energy_exposure_lag1y,
  na.rm = TRUE
)

if (abs(oil_mean - locked_oil_mean) >
    numeric_tolerance ||
    abs(oil_sd - locked_oil_sd) >
    numeric_tolerance ||
    abs(
      exposure_lag_mean -
      locked_exposure_lag_mean
    ) > numeric_tolerance ||
    abs(
      exposure_lag_sd -
      locked_exposure_lag_sd
    ) > numeric_tolerance) {
  stop(
    "Recovered standardization parameters do not match ",
    "the audited frozen-panel values."
  )
}

oil_z_check <- max(
  abs(
    main20_full$oil_supply_shock_z -
      (
        main20_full$oil_supply_shock -
          oil_mean
      ) / oil_sd
  ),
  na.rm = TRUE
)

exposure_z_check <- max(
  abs(
    main20_full$energy_exposure_lag1y_z -
      (
        main20_full$energy_exposure_lag1y -
          exposure_lag_mean
      ) / exposure_lag_sd
  ),
  na.rm = TRUE
)

if (oil_z_check > numeric_tolerance ||
    exposure_z_check > numeric_tolerance) {
  stop(
    "Existing z-scores do not reproduce from the frozen ",
    "20-country standardization parameters."
  )
}

interaction_check <- max(
  abs(
    main20_full$oil_supply_z_x_exposure_lag1y_z -
      main20_full$oil_supply_shock_z *
      main20_full$energy_exposure_lag1y_z
  ),
  na.rm = TRUE
)

if (interaction_check > numeric_tolerance) {
  stop(
    "The frozen B1 interaction does not equal ",
    "oil_supply_shock_z * energy_exposure_lag1y_z."
  )
}

# ============================================================
# 7. Reproduce the frozen 2001-2023 Model B1 output
# ============================================================

frozen_irf <- read_csv(
  frozen_irf_file,
  show_col_types = FALSE
) %>%
  mutate(
    horizon = as.integer(horizon),
    first_date = as.Date(first_date),
    last_date = as.Date(last_date)
  )

frozen_b1 <- frozen_irf %>%
  filter(
    model ==
      "Model_B1_oil_supply_x_energy_exposure_20c",
    term ==
      "oil_supply_z_x_exposure_lag1y_z"
  ) %>%
  arrange(horizon)

if (nrow(frozen_b1) != 13L ||
    !identical(frozen_b1$horizon, horizons)) {
  stop(
    "Frozen Model B1 output must contain exactly ",
    "h = 0,...,12."
  )
}

reproduced_b1 <- run_b1_all_horizons(
  sample_data = main20_full,
  sample_name =
    "frozen_20c_2001_2023_reproduction"
)

reproduction_check <- reproduced_b1 %>%
  transmute(
    horizon,
    estimate_new = estimate,
    std_error_new = std_error,
    conf_low_95_new = conf_low_95,
    conf_high_95_new = conf_high_95,
    p_value_new = p_value,
    n_obs_new = n_obs,
    n_countries_new = n_countries,
    n_months_new = n_months,
    first_date_new = first_base_date,
    last_date_new = last_base_date
  ) %>%
  inner_join(
    frozen_b1 %>%
      transmute(
        horizon,
        estimate_old = estimate,
        std_error_old = std_error,
        conf_low_95_old = conf_low_95,
        conf_high_95_old = conf_high_95,
        p_value_old = p_value,
        n_obs_old = as.integer(n_obs),
        n_countries_old =
          as.integer(n_countries),
        n_months_old =
          as.integer(n_months),
        first_date_old = first_date,
        last_date_old = last_date
      ),
    by = "horizon"
  )

if (nrow(reproduction_check) != 13L) {
  stop(
    "Failed to align reproduced and frozen B1 results."
  )
}

reproduction_differences <- tibble(
  metric = c(
    "estimate",
    "std_error",
    "conf_low_95",
    "conf_high_95",
    "p_value"
  ),
  
  max_abs_difference = c(
    max_abs_diff_same_na(
      reproduction_check$estimate_new,
      reproduction_check$estimate_old,
      "Reproduced versus frozen estimate"
    ),
    
    max_abs_diff_same_na(
      reproduction_check$std_error_new,
      reproduction_check$std_error_old,
      "Reproduced versus frozen standard error"
    ),
    
    max_abs_diff_same_na(
      reproduction_check$conf_low_95_new,
      reproduction_check$conf_low_95_old,
      "Reproduced versus frozen lower confidence bound"
    ),
    
    max_abs_diff_same_na(
      reproduction_check$conf_high_95_new,
      reproduction_check$conf_high_95_old,
      "Reproduced versus frozen upper confidence bound"
    ),
    
    max_abs_diff_same_na(
      reproduction_check$p_value_new,
      reproduction_check$p_value_old,
      "Reproduced versus frozen p-value"
    )
  ),
  
  tolerance = c(
    coefficient_tolerance,
    standard_error_tolerance,
    confidence_interval_tolerance,
    confidence_interval_tolerance,
    p_value_tolerance
  )
)

failed_reproduction_metrics <- reproduction_differences %>%
  filter(max_abs_difference > tolerance)

if (nrow(failed_reproduction_metrics) > 0L) {
  failure_text <- failed_reproduction_metrics %>%
    transmute(
      message = paste0(
        metric,
        ": difference = ",
        format(
          max_abs_difference,
          scientific = TRUE
        ),
        "; tolerance = ",
        format(
          tolerance,
          scientific = TRUE
        )
      )
    ) %>%
    pull(message)
  
  stop(
    "The authoritative Model B1 result was not reproduced.\n",
    "fixest version used in this run: ",
    fixest_version,
    "\n",
    paste(failure_text, collapse = "\n")
  )
}

reproduction_metadata_ok <- isTRUE(all(
  reproduction_check$n_obs_new ==
    reproduction_check$n_obs_old
)) &&
  isTRUE(all(
    reproduction_check$n_countries_new ==
      reproduction_check$n_countries_old
  )) &&
  isTRUE(all(
    reproduction_check$n_months_new ==
      reproduction_check$n_months_old
  )) &&
  isTRUE(all(
    reproduction_check$first_date_new ==
      reproduction_check$first_date_old
  )) &&
  isTRUE(all(
    reproduction_check$last_date_new ==
      reproduction_check$last_date_old
  ))

if (!reproduction_metadata_ok) {
  stop(
    "The reproduced B1 sample metadata does not match ",
    "the frozen B1 output."
  )
}

reproduction_max_abs_difference <- max(
  reproduction_differences$max_abs_difference
)

reproduction_difference_named <- setNames(
  reproduction_differences$max_abs_difference,
  reproduction_differences$metric
)

cat(
  "Frozen Model B1 reproduced successfully.\n",
  "fixest version: ",
  fixest_version,
  "\n",
  sep = ""
)

print(reproduction_differences)
cat("\n")

# ============================================================
# 8. Read Russia EOP exchange rate from IMF ER
# ============================================================

imf_header <- names(data.table::fread(
  imf_er_file,
  nrows = 0L,
  check.names = FALSE
))

required_imf_metadata <- c(
  "SERIES_CODE",
  "COUNTRY",
  "INDICATOR",
  "TYPE_OF_TRANSFORMATION",
  "FREQUENCY",
  "IFS_FLAG"
)

missing_imf_metadata <- setdiff(
  required_imf_metadata,
  imf_header
)

if (length(missing_imf_metadata) > 0L) {
  stop(
    "IMF ER file is missing metadata columns: ",
    paste(missing_imf_metadata, collapse = ", ")
  )
}

russia_fx_dates <- seq.Date(
  from = as.Date("2000-01-01"),
  to = common_response_end,
  by = "month"
)

required_imf_months <- format(
  russia_fx_dates,
  "%Y-M%m"
)

missing_imf_months <- setdiff(
  required_imf_months,
  imf_header
)

if (length(missing_imf_months) > 0L) {
  stop(
    "IMF ER file is missing required monthly columns: ",
    paste(missing_imf_months, collapse = ", ")
  )
}

imf_selected <- data.table::fread(
  imf_er_file,
  select = c(
    required_imf_metadata,
    required_imf_months
  ),
  na.strings = c("", "NA"),
  check.names = FALSE
)

russia_imf_row <- imf_selected[
  SERIES_CODE == russia_series_code
]

if (nrow(russia_imf_row) != 1L) {
  stop(
    "Expected exactly one IMF ER row for ",
    russia_series_code,
    ", found ",
    nrow(russia_imf_row)
  )
}

if (!isTRUE(all(
  russia_imf_row$INDICATOR ==
  "Domestic currency per US Dollar"
))) {
  stop(
    "Unexpected Russia IMF INDICATOR. Observed: ",
    observed_values(russia_imf_row$INDICATOR)
  )
}

if (!isTRUE(all(
  russia_imf_row$TYPE_OF_TRANSFORMATION ==
  "End-of-period (EoP)"
))) {
  stop(
    "Unexpected Russia TYPE_OF_TRANSFORMATION. Observed: ",
    observed_values(
      russia_imf_row$TYPE_OF_TRANSFORMATION
    )
  )
}

if (!isTRUE(all(
  russia_imf_row$FREQUENCY == "Monthly"
))) {
  stop(
    "Unexpected Russia FREQUENCY. Observed: ",
    observed_values(russia_imf_row$FREQUENCY)
  )
}

russia_ifs_flag <- tolower(trimws(
  as.character(russia_imf_row$IFS_FLAG)
))

if (!isTRUE(all(russia_ifs_flag == "true"))) {
  warning(
    "Russia is not consistently flagged as IFS. Observed: ",
    observed_values(russia_imf_row$IFS_FLAG)
  )
}

russia_country_name <- as.character(
  russia_imf_row$COUNTRY[1]
)

russia_fx <- data.table::melt(
  russia_imf_row,
  id.vars = required_imf_metadata,
  measure.vars = required_imf_months,
  variable.name = "month_raw",
  value.name = "exr_raw",
  variable.factor = FALSE
) %>%
  as_tibble() %>%
  transmute(
    date = ymd(
      paste0(
        sub(
          "-M",
          "-",
          month_raw,
          fixed = TRUE
        ),
        "-01"
      )
    ),
    
    exr_usd = coerce_numeric_strict(
      exr_raw,
      "Russia IMF EOP exchange rate"
    )
  ) %>%
  arrange(date)

if (nrow(russia_fx) != length(russia_fx_dates) ||
    !identical(russia_fx$date, russia_fx_dates)) {
  stop(
    "Russia IMF EOP data do not form the required ",
    "complete monthly grid."
  )
}

if (anyNA(russia_fx$exr_usd)) {
  stop(
    "Russia IMF EOP exchange rate contains missing values ",
    "between 2000-01 and 2021-12."
  )
}

if (any(russia_fx$exr_usd <= 0)) {
  stop(
    "Russia IMF EOP exchange rate contains non-positive values."
  )
}

# ============================================================
# 9. Read Russia annual energy exposure from World Bank
# ============================================================

wdi_preview_lines <- read_lines(
  wdi_file,
  n_max = 20L,
  progress = FALSE
)

# Remove a possible UTF-8 byte-order mark.
wdi_preview_lines <- sub(
  "^\ufeff",
  "",
  wdi_preview_lines
)

wdi_header_hits <- which(grepl(
  '^"?Country Name"?\\s*,',
  wdi_preview_lines
))

if (length(wdi_header_hits) == 0L) {
  stop(
    "Cannot locate the World Bank header row beginning ",
    "with Country Name within the first 20 lines."
  )
}

wdi_header_line_number <- wdi_header_hits[1L]
wdi_skip_rows <- wdi_header_line_number - 1L

wdi_raw <- read_csv(
  wdi_file,
  skip = wdi_skip_rows,
  show_col_types = FALSE
)

cat(
  "Detected World Bank header at line ",
  wdi_header_line_number,
  "; skipped ",
  wdi_skip_rows,
  " metadata rows.\n",
  sep = ""
)

required_wdi_columns <- c(
  "Country Name",
  "Country Code",
  "Indicator Code"
)

missing_wdi_columns <- setdiff(
  required_wdi_columns,
  names(wdi_raw)
)

if (length(missing_wdi_columns) > 0L) {
  stop(
    "WDI file is missing required columns: ",
    paste(missing_wdi_columns, collapse = ", ")
  )
}

required_exposure_years <- 2000:2021

required_exposure_columns <- as.character(
  required_exposure_years
)

missing_exposure_columns <- setdiff(
  required_exposure_columns,
  names(wdi_raw)
)

if (length(missing_exposure_columns) > 0L) {
  stop(
    "WDI file is missing required year columns: ",
    paste(missing_exposure_columns, collapse = ", ")
  )
}

russia_annual_exposure <- wdi_raw %>%
  filter(
    `Country Code` == "RUS",
    `Indicator Code` == "EG.IMP.CONS.ZS"
  ) %>%
  select(
    country = `Country Name`,
    all_of(required_exposure_columns)
  ) %>%
  pivot_longer(
    cols = all_of(required_exposure_columns),
    names_to = "year",
    values_to = "net_energy_imports_raw"
  ) %>%
  mutate(
    year = as.integer(year),
    
    net_energy_imports_pct =
      coerce_numeric_strict(
        net_energy_imports_raw,
        "Russia World Bank EG.IMP.CONS.ZS"
      ),
    
    energy_exposure =
      -net_energy_imports_pct
  ) %>%
  select(
    country,
    year,
    net_energy_imports_pct,
    energy_exposure
  ) %>%
  arrange(year)

if (nrow(russia_annual_exposure) !=
    length(required_exposure_years) ||
    !identical(
      russia_annual_exposure$year,
      required_exposure_years
    )) {
  stop(
    "Russia does not have exactly one exposure observation ",
    "for every year from 2000 through 2021."
  )
}

if (anyNA(
  russia_annual_exposure$net_energy_imports_pct
)) {
  stop(
    "Russia has missing World Bank exposure values ",
    "during 2000-2021."
  )
}

russia_monthly_exposure <- tidyr::expand_grid(
  year = required_exposure_years,
  month = 1:12
) %>%
  left_join(
    russia_annual_exposure,
    by = "year"
  ) %>%
  mutate(
    date = as.Date(sprintf(
      "%d-%02d-01",
      year,
      month
    ))
  ) %>%
  select(
    date,
    year,
    month,
    country,
    net_energy_imports_pct,
    energy_exposure
  ) %>%
  arrange(date)

if (nrow(russia_monthly_exposure) !=
    length(required_exposure_years) * 12L ||
    anyNA(russia_monthly_exposure$energy_exposure)) {
  stop(
    "Russia annual-to-monthly exposure expansion failed."
  )
}

# ============================================================
# 10. Obtain frozen global regressors by month
# ============================================================

# Shock and GPT enter the regression only for base months
# beginning in 2001-01. The 2000 observations are needed only
# as buffers for Russia's FX and exposure lag construction.

global_source <- panel20 %>%
  filter(
    date >= common_start,
    date <= common_response_end
  )

global_consistency <- global_source %>%
  group_by(date) %>%
  summarise(
    n_oil_z = n_distinct(
      oil_supply_shock_z,
      na.rm = TRUE
    ),
    
    n_gpt_z = n_distinct(
      gpt_z,
      na.rm = TRUE
    ),
    
    missing_oil_z =
      all(is.na(oil_supply_shock_z)),
    
    missing_gpt_z =
      all(is.na(gpt_z)),
    
    .groups = "drop"
  )

if (!isTRUE(all(
  global_consistency$n_oil_z == 1L &
  global_consistency$n_gpt_z == 1L &
  !global_consistency$missing_oil_z &
  !global_consistency$missing_gpt_z
))) {
  stop(
    "Frozen global regressors are not unique and complete ",
    "by month during 2001-01 to 2021-12."
  )
}

global_monthly <- global_source %>%
  select(
    date,
    oil_supply_shock_z,
    gpt_z
  ) %>%
  distinct()

if (nrow(global_monthly) != 252L) {
  stop(
    "Frozen global monthly regressors do not cover exactly ",
    "2001-01 through 2021-12."
  )
}

# ============================================================
# 11. Construct Russia model variables
# ============================================================

russia_panel_full <- russia_fx %>%
  left_join(
    russia_monthly_exposure,
    by = "date"
  ) %>%
  left_join(
    global_monthly,
    by = "date"
  ) %>%
  arrange(date) %>%
  mutate(
    iso3 = "RUS",
    country = russia_country_name,
    
    # Same formulas verified against the frozen panel in Section 5A.
    ln_exr = log(exr_usd),
    dln_exr = ln_exr - lag(ln_exr, 1),
    
    ln_exr_lag1 = lag(ln_exr, 1),
    dln_exr_lag1 = lag(dln_exr, 1),
    dln_exr_lag2 = lag(dln_exr, 2),
    
    energy_exposure_lag1y =
      lag(energy_exposure, 12),
    
    # Apply the frozen original 20-country scale.
    energy_exposure_lag1y_z =
      (
        energy_exposure_lag1y -
          exposure_lag_mean
      ) / exposure_lag_sd,
    
    oil_supply_z_x_exposure_lag1y_z =
      oil_supply_shock_z *
      energy_exposure_lag1y_z,
    
    oil_supply_z_x_exposure_lag1y_z_x_gpt_z =
      oil_supply_shock_z *
      energy_exposure_lag1y_z *
      gpt_z
  )

russia_group <- if (
  mean(
    russia_panel_full$energy_exposure_lag1y[
      russia_panel_full$date >= common_start &
      russia_panel_full$date <= common_response_end
    ],
    na.rm = TRUE
  ) >= 0
) {
  "exporter"
} else {
  "importer"
}

russia_panel_full <- russia_panel_full %>%
  mutate(
    group = russia_group,
    
    model_ready_main = if_else(
      date >= common_start &
        date <= common_response_end &
        complete.cases(
          ln_exr,
          ln_exr_lag1,
          dln_exr_lag1,
          dln_exr_lag2,
          oil_supply_shock_z,
          gpt_z,
          energy_exposure_lag1y_z,
          oil_supply_z_x_exposure_lag1y_z,
          oil_supply_z_x_exposure_lag1y_z_x_gpt_z
        ),
      1L,
      0L
    )
  )

russia_common <- russia_panel_full %>%
  filter(
    date >= common_start,
    date <= common_response_end
  )

if (nrow(russia_common) != 252L ||
    sum(russia_common$model_ready_main == 1L) != 252L) {
  stop(
    "Russia does not contribute exactly 252 complete ",
    "model-ready months during 2001-01 to 2021-12."
  )
}

# ============================================================
# 12. Build common-window 20- and 21-country samples
# ============================================================

model_columns <- c(
  "date",
  "country",
  "iso3",
  "group",
  "model_ready_main",
  "ln_exr",
  "ln_exr_lag1",
  "dln_exr_lag1",
  "dln_exr_lag2",
  "oil_supply_shock_z",
  "gpt_z",
  "energy_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z"
)

main20_common <- main20_full %>%
  filter(
    date >= common_start,
    date <= common_response_end
  ) %>%
  select(all_of(model_columns))

russia_common_model <- russia_common %>%
  select(all_of(model_columns))

if (nrow(main20_common) != 5040L ||
    n_distinct(main20_common$iso3) != 20L ||
    n_distinct(main20_common$date) != 252L) {
  stop(
    "The 20-country common-window sample must contain ",
    "5,040 rows: 20 countries x 252 months."
  )
}

main21_common <- bind_rows(
  main20_common,
  russia_common_model
) %>%
  arrange(iso3, date)

if (nrow(main21_common) != 5292L ||
    n_distinct(main21_common$iso3) != 21L ||
    n_distinct(main21_common$date) != 252L) {
  stop(
    "The 21-country common-window sample must contain ",
    "5,292 rows: 21 countries x 252 months."
  )
}

if (nrow(main21_common) !=
    nrow(distinct(main21_common, iso3, date))) {
  stop(
    "Duplicate iso3-date rows in the 21-country sample."
  )
}

if (nrow(main21_common) !=
    n_distinct(main21_common$iso3) *
    n_distinct(main21_common$date)) {
  stop(
    "The 21-country common-window sample is not balanced."
  )
}

# ============================================================
# 13. Russia exposure-z position
# ============================================================

main20_exposure_position <- main20_common %>%
  group_by(iso3, country) %>%
  summarise(
    mean_exposure_lag1y_z =
      mean(energy_exposure_lag1y_z),
    
    min_exposure_lag1y_z =
      min(energy_exposure_lag1y_z),
    
    max_exposure_lag1y_z =
      max(energy_exposure_lag1y_z),
    
    n_months = n(),
    .groups = "drop"
  ) %>%
  mutate(sample_role = "baseline_20c")

russia_exposure_position <- russia_common_model %>%
  summarise(
    iso3 = first(iso3),
    country = first(country),
    
    mean_exposure_lag1y_z =
      mean(energy_exposure_lag1y_z),
    
    min_exposure_lag1y_z =
      min(energy_exposure_lag1y_z),
    
    max_exposure_lag1y_z =
      max(energy_exposure_lag1y_z),
    
    n_months = n()
  ) %>%
  mutate(sample_role = "added_country")

exposure_rank <- bind_rows(
  main20_exposure_position,
  russia_exposure_position
) %>%
  arrange(
    desc(mean_exposure_lag1y_z),
    iso3
  ) %>%
  mutate(
    rank_high_to_low = row_number(),
    common_window = "2001-01 to 2021-12",
    
    standardization_reference =
      paste(
        "Frozen original 20-country",
        "2001-01 to 2023-12 scale"
      )
  ) %>%
  select(
    rank_high_to_low,
    iso3,
    country,
    sample_role,
    mean_exposure_lag1y_z,
    min_exposure_lag1y_z,
    max_exposure_lag1y_z,
    n_months,
    common_window,
    standardization_reference
  )

russia_mean_z <- russia_exposure_position$
  mean_exposure_lag1y_z

main20_min_country_mean_z <- min(
  main20_exposure_position$mean_exposure_lag1y_z
)

main20_max_country_mean_z <- max(
  main20_exposure_position$mean_exposure_lag1y_z
)

russia_outside_20c_country_mean_range <- (
  russia_mean_z < main20_min_country_mean_z ||
    russia_mean_z > main20_max_country_mean_z
)

russia_rank_high_to_low <- exposure_rank %>%
  filter(iso3 == "RUS") %>%
  pull(rank_high_to_low)

russia_percentile_vs_20c_country_means <- mean(
  main20_exposure_position$mean_exposure_lag1y_z <=
    russia_mean_z
) * 100

# ============================================================
# 14. Estimate common-window Model B1
# ============================================================

results_20c <- run_b1_all_horizons(
  sample_data = main20_common,
  sample_name = "20c_common_window_2001_2021"
)

results_21c <- run_b1_all_horizons(
  sample_data = main21_common,
  sample_name = "21c_with_russia_2001_2021"
)

validate_common_results <- function(
    results,
    n_countries_expected) {
  
  expected_n_obs <- n_countries_expected *
    (252L - results$horizon)
  
  expected_n_months <- 252L -
    results$horizon
  
  if (!isTRUE(all(
    results$n_obs == expected_n_obs
  ))) {
    stop(
      "Unexpected LP observation counts for the ",
      n_countries_expected,
      "-country sample."
    )
  }
  
  if (!isTRUE(all(
    results$n_countries ==
    n_countries_expected
  ))) {
    stop(
      "Unexpected number of countries in LP results."
    )
  }
  
  if (!isTRUE(all(
    results$n_months ==
    expected_n_months
  ))) {
    stop(
      "Unexpected number of months in LP results."
    )
  }
  
  if (!isTRUE(all(
    results$first_base_date ==
    common_start
  ))) {
    stop(
      "Unexpected first base date in common-window LP."
    )
  }
  
  if (!isTRUE(all(
    results$last_response_date ==
    common_response_end
  ))) {
    stop(
      "Lead-safe endpoint failed: every horizon must ",
      "end at response month 2021-12."
    )
  }
  
  invisible(TRUE)
}

validate_common_results(results_20c, 20L)
validate_common_results(results_21c, 21L)

# ============================================================
# 15. Prepare output tables
# ============================================================

irf_long <- bind_rows(
  results_20c,
  results_21c
) %>%
  mutate(
    model = "Model B1",
    
    dependent_variable =
      "ln_exr_{i,t+h} - ln_exr_{i,t-1}",
    
    exchange_rate_definition =
      paste(
        "Domestic currency per US dollar;",
        "IMF ER end-of-period monthly rate;",
        "XDC_USD.EOP_RT.M"
      ),
    
    fixed_effects =
      paste(
        "Country fixed effects",
        "and full month fixed effects"
      ),
    
    vcov =
      paste(
        "Two-way clustered standard errors",
        "by country and month"
      ),
    
    standardization_reference =
      paste(
        "Frozen original 20-country",
        "2001-01 to 2023-12 scale"
      )
  ) %>%
  select(
    sample,
    model,
    horizon,
    term,
    estimate,
    std_error,
    conf_low_95,
    conf_high_95,
    p_value,
    n_obs,
    n_countries,
    n_months,
    first_base_date,
    last_base_date,
    first_response_date,
    last_response_date,
    dependent_variable,
    exchange_rate_definition,
    fixed_effects,
    vcov,
    standardization_reference
  ) %>%
  arrange(sample, horizon)

comparison <- results_20c %>%
  transmute(
    horizon,
    estimate_20c = estimate,
    std_error_20c = std_error,
    conf_low_95_20c = conf_low_95,
    conf_high_95_20c = conf_high_95,
    p_value_20c = p_value,
    n_obs_20c = n_obs,
    last_base_date_20c = last_base_date,
    last_response_date_20c =
      last_response_date
  ) %>%
  inner_join(
    results_21c %>%
      transmute(
        horizon,
        estimate_21c_with_russia =
          estimate,
        
        std_error_21c_with_russia =
          std_error,
        
        conf_low_95_21c_with_russia =
          conf_low_95,
        
        conf_high_95_21c_with_russia =
          conf_high_95,
        
        p_value_21c_with_russia =
          p_value,
        
        n_obs_21c_with_russia =
          n_obs,
        
        last_base_date_21c_with_russia =
          last_base_date,
        
        last_response_date_21c_with_russia =
          last_response_date
      ),
    by = "horizon"
  ) %>%
  mutate(
    estimate_difference_21c_minus_20c =
      estimate_21c_with_russia -
      estimate_20c,
    
    common_window =
      "2001-01 to 2021-12",
    
    scale_rule =
      paste(
        "Both estimates use the frozen original",
        "20-country 2001-01 to 2023-12 scale"
      ),
    
    inference =
      paste(
        "Country and month fixed effects;",
        "country and month two-way clustered SE"
      )
  ) %>%
  arrange(horizon)

audit <- tibble(
  script =
    "R1_1_russia_addback_B1_2001_2021.R",
  
  fixest_version =
    fixest_version,
  
  frozen_panel =
    basename(frozen_panel_file),
  
  frozen_panel_total_rows =
    nrow(panel20),
  
  frozen_panel_model_ready_rows =
    nrow(main20_full),
  
  frozen_panel_model_start =
    as.character(min(main20_full$date)),
  
  frozen_panel_model_end =
    as.character(max(main20_full$date)),
  
  frozen_result =
    basename(frozen_irf_file),
  
  frozen_result_reproduction_gate_passed =
    TRUE,
  
  reproduction_max_abs_numeric_difference =
    reproduction_max_abs_difference,
  
  reproduction_estimate_max_difference =
    unname(
      reproduction_difference_named["estimate"]
    ),
  
  reproduction_std_error_max_difference =
    unname(
      reproduction_difference_named["std_error"]
    ),
  
  reproduction_conf_low_max_difference =
    unname(
      reproduction_difference_named["conf_low_95"]
    ),
  
  reproduction_conf_high_max_difference =
    unname(
      reproduction_difference_named["conf_high_95"]
    ),
  
  reproduction_p_value_max_difference =
    unname(
      reproduction_difference_named["p_value"]
    ),
  
  baseline_vcov =
    paste(
      "Two-way clustered standard errors",
      "by country and month"
    ),
  
  lead_construction_order =
    paste(
      "Filter model_ready_main first, then compute lead;",
      "matches authoritative 08_panel_lp_heterogeneity.R"
    ),
  
  ln_exr_formula_max_difference =
    ln_exr_formula_max_diff,
  
  dln_exr_formula_max_difference =
    dln_exr_formula_max_diff,
  
  ln_exr_lag1_formula_max_difference =
    ln_exr_lag1_formula_max_diff,
  
  dln_exr_lag1_formula_max_difference =
    dln_exr_lag1_formula_max_diff,
  
  dln_exr_lag2_formula_max_difference =
    dln_exr_lag2_formula_max_diff,
  
  common_response_window =
    "2001-01 to 2021-12",
  
  n_rows_20c_common =
    nrow(main20_common),
  
  n_rows_21c_common =
    nrow(main21_common),
  
  n_months_per_country =
    252L,
  
  global_regressor_check_start =
    as.character(common_start),
  
  russia_fx_series =
    russia_series_code,
  
  russia_fx_definition =
    paste(
      "Domestic currency per US dollar;",
      "end-of-period; monthly"
    ),
  
  russia_ifs_flag =
    observed_values(russia_imf_row$IFS_FLAG),
  
  russia_exposure_source =
    "World Bank EG.IMP.CONS.ZS",
  
  exposure_definition =
    "- net energy imports (% of energy use)",
  
  wdi_header_line_number =
    wdi_header_line_number,
  
  wdi_metadata_rows_skipped =
    wdi_skip_rows,
  
  standardization_reference =
    paste(
      "Frozen original 20-country",
      "2001-01 to 2023-12 model-ready sample"
    ),
  
  frozen_oil_mean =
    oil_mean,
  
  frozen_oil_sd =
    oil_sd,
  
  frozen_exposure_lag1y_mean =
    exposure_lag_mean,
  
  frozen_exposure_lag1y_sd =
    exposure_lag_sd,
  
  russia_mean_exposure_lag1y_z =
    russia_mean_z,
  
  russia_rank_high_to_low_among_21 =
    russia_rank_high_to_low,
  
  russia_percentile_vs_20c_country_means =
    russia_percentile_vs_20c_country_means,
  
  main20_min_country_mean_exposure_z =
    main20_min_country_mean_z,
  
  main20_max_country_mean_exposure_z =
    main20_max_country_mean_z,
  
  russia_outside_20c_country_mean_range =
    russia_outside_20c_country_mean_range,
  
  interpretation_guard =
    paste(
      "This script estimates the complete B1 path h=0:12.",
      "It does not evaluate only h=11 and does not",
      "re-standardize after adding Russia."
    ),
  
  main_panel_fx_alignment_note =
    paste(
      "The frozen 20-country panel was externally verified",
      "on 2026-08-31 against IMF ER EOP values;",
      "the verification recorded",
      "a maximum absolute difference of 0."
    )
)

# ============================================================
# 16. Write only after every validation succeeds
# ============================================================

write_csv(irf_long, out_irf_long)
write_csv(comparison, out_comparison)
write_csv(exposure_rank, out_exposure_rank)
write_csv(audit, out_audit)

cat(
  "\n===== Russia add-back Model B1 completed =====\n",
  "IRF long table: ",
  out_irf_long,
  "\n",
  "20c-versus-21c comparison: ",
  out_comparison,
  "\n",
  "Russia exposure-z rank: ",
  out_exposure_rank,
  "\n",
  "Audit table: ",
  out_audit,
  "\n\n",
  sep = ""
)

cat("Russia exposure-z position:\n")

print(
  exposure_rank %>%
    filter(iso3 == "RUS")
)

cat("\nAudit summary:\n")
print(audit)

cat("\n20-country versus 21-country comparison:\n")
print(comparison)