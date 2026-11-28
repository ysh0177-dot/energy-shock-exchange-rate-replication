# ============================================================
# R2_2_02_map_fuel_trade_exposure_monthly.R
#
# Purpose:
#   Map the frozen annual fuel-trade exposure from source year y
#   to all 12 months of calendar year y + 1.
#
# Scope:
#   - Verify the frozen annual input SHA-256.
#   - Reconfirm the complete 20-country, 2000-2022 annual grid.
#   - Expand every source year y to all 12 months of year y+1.
#   - Verify the complete 2001-01 through 2023-12 monthly grid.
#   - Verify exact preservation of the frozen annual values.
#   - Save the four-column monthly exposure file.
#   - Write a success-only monthly-mapping audit.
#
# This script does NOT:
#   - reconstruct fuel-trade exposure;
#   - interpolate, extrapolate, or fill missing values;
#   - standardize any variable;
#   - compute means or standard deviations;
#   - merge with the main panel;
#   - construct interactions;
#   - estimate regressions;
#   - apply an additional lag(..., 12).
# ============================================================


# ------------------------------------------------------------
# 1. Required packages
# ------------------------------------------------------------

required_packages <- c(
  "digest",
  "dplyr",
  "readr",
  "tibble",
  "tidyr"
)

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0L) {
  stop(
    "Missing required packages: ",
    paste(missing_packages, collapse = ", ")
  )
}

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
})


# ------------------------------------------------------------
# 2. Locate replication package root
# ------------------------------------------------------------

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

script_rel <- "scripts_R/map_fuel_trade_exposure_monthly.R"

canonical_script <- normalizePath(
  file.path(package_root, script_rel),
  winslash = "/",
  mustWork = TRUE
)

if (!identical(launch_script, canonical_script)) {
  stop("Launch file does not match canonical path.", call. = FALSE)
}


# ------------------------------------------------------------
# 3. Frozen paths and constants
# ------------------------------------------------------------

annual_input_file <- file.path(
  package_root,
  "data",
  "clean_data",
  "fuel_trade_exposure_annual.csv"
)

monthly_output_file <- file.path(
  package_root,
  "data",
  "clean_data",
  "fuel_trade_exposure_monthly.csv"
)

audit_output_file <- file.path(
  package_root,
  "results",
  "tables",
  "fuel_trade_exposure_monthly_audit.csv"
)

dir.create(
  dirname(monthly_output_file),
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  dirname(audit_output_file),
  recursive = TRUE,
  showWarnings = FALSE
)

expected_annual_input_sha256 <-
  "88f06158318a84071378b91729ae2c278445531b332b92f9fe8a5573c9842e67"

target_iso3 <- c(
  "AUS",
  "BRA",
  "CAN",
  "CHL",
  "COL",
  "GBR",
  "IDN",
  "IND",
  "JPN",
  "KAZ",
  "KOR",
  "MEX",
  "NOR",
  "NZL",
  "PER",
  "PHL",
  "POL",
  "THA",
  "TUR",
  "ZAF"
)

target_source_years <- 2000:2022

expected_annual_rows <-
  length(target_iso3) *
  length(target_source_years)

expected_monthly_dates <- seq.Date(
  from = as.Date("2001-01-01"),
  to = as.Date("2023-12-01"),
  by = "month"
)

expected_monthly_rows <-
  length(target_iso3) *
  length(expected_monthly_dates)

expected_months_per_source_year <- 12L
expected_country_count <- 20L
expected_source_year_count <- 23L
expected_month_count <- 276L

expected_input_columns <- c(
  "iso3",
  "year",
  "fuel_export_share_pct",
  "fuel_import_share_pct",
  "merchandise_exports_usd",
  "merchandise_imports_usd",
  "gdp_usd",
  "fuel_exports_usd_constructed",
  "fuel_imports_usd_constructed",
  "net_fuel_trade_usd_constructed",
  "fuel_trade_exposure_pct_gdp"
)

expected_output_columns <- c(
  "iso3",
  "date",
  "source_year",
  "fuel_trade_exposure_pct_gdp"
)


# ------------------------------------------------------------
# 4. Helper functions
# ------------------------------------------------------------

sha256_file <- function(file_path) {
  if (!file.exists(file_path)) {
    stop(
      "File does not exist: ",
      file_path
    )
  }
  
  tolower(
    digest::digest(
      file = file_path,
      algo = "sha256"
    )
  )
}


count_missing_values <- function(data) {
  sum(
    vapply(
      data,
      function(column) {
        sum(is.na(column))
      },
      integer(1)
    )
  )
}


count_duplicate_key_groups <- function(
    data,
    key_columns
) {
  data %>%
    count(
      across(
        all_of(key_columns)
      ),
      name = ".key_count"
    ) %>%
    filter(
      .data$.key_count > 1L
    ) %>%
    nrow()
}


# ------------------------------------------------------------
# 5. Verify the frozen annual input
# ------------------------------------------------------------

if (!file.exists(annual_input_file)) {
  stop(
    "Frozen annual input does not exist: ",
    annual_input_file
  )
}

observed_annual_input_sha256 <- sha256_file(
  annual_input_file
)

annual_input_sha256_check_passed <- identical(
  observed_annual_input_sha256,
  tolower(expected_annual_input_sha256)
)

if (!annual_input_sha256_check_passed) {
  stop(
    paste0(
      "Annual input SHA-256 mismatch.\n",
      "Expected: ",
      expected_annual_input_sha256,
      "\nObserved: ",
      observed_annual_input_sha256
    )
  )
}


# ------------------------------------------------------------
# 6. Read the annual input
# ------------------------------------------------------------

annual_input <- readr::read_csv(
  annual_input_file,
  col_types = readr::cols(
    iso3 = readr::col_character(),
    year = readr::col_integer(),
    fuel_export_share_pct = readr::col_double(),
    fuel_import_share_pct = readr::col_double(),
    merchandise_exports_usd = readr::col_double(),
    merchandise_imports_usd = readr::col_double(),
    gdp_usd = readr::col_double(),
    fuel_exports_usd_constructed = readr::col_double(),
    fuel_imports_usd_constructed = readr::col_double(),
    net_fuel_trade_usd_constructed = readr::col_double(),
    fuel_trade_exposure_pct_gdp = readr::col_double()
  ),
  na = c("", "NA"),
  name_repair = "minimal",
  show_col_types = FALSE,
  progress = FALSE,
  lazy = FALSE
)

input_parsing_problems <- readr::problems(
  annual_input
)

if (nrow(input_parsing_problems) > 0L) {
  stop(
    "The annual input contains CSV parsing problems."
  )
}

if (!identical(
  names(annual_input),
  expected_input_columns
)) {
  stop(
    paste0(
      "The annual input has an unexpected schema.\n",
      "Expected: ",
      paste(expected_input_columns, collapse = " | "),
      "\nObserved: ",
      paste(names(annual_input), collapse = " | ")
    )
  )
}

if (any(
  annual_input$iso3 != trimws(annual_input$iso3)
)) {
  stop(
    "The annual input contains leading or trailing whitespace in iso3."
  )
}


# ------------------------------------------------------------
# 7. Reconfirm annual key support and completeness
# ------------------------------------------------------------

annual_input_rows <- nrow(
  annual_input
)

annual_input_countries <- n_distinct(
  annual_input$iso3
)

annual_input_source_years <- n_distinct(
  annual_input$year
)

annual_input_duplicate_key_groups <-
  count_duplicate_key_groups(
    annual_input,
    c(
      "iso3",
      "year"
    )
  )

expected_annual_key_grid <- tidyr::expand_grid(
  iso3 = sort(target_iso3),
  year = target_source_years
)

missing_annual_keys <- expected_annual_key_grid %>%
  anti_join(
    annual_input %>%
      select(
        iso3,
        year
      ),
    by = c(
      "iso3",
      "year"
    )
  )

unexpected_annual_keys <- annual_input %>%
  select(
    iso3,
    year
  ) %>%
  anti_join(
    expected_annual_key_grid,
    by = c(
      "iso3",
      "year"
    )
  )

annual_input_missing_values <- count_missing_values(
  annual_input
)

annual_numeric_columns <- setdiff(
  expected_input_columns,
  "iso3"
)

annual_input_nonfinite_numeric_values <- sum(
  !is.finite(
    as.matrix(
      annual_input[
        annual_numeric_columns
      ]
    )
  )
)

annual_support_gate_passed <- isTRUE(
  annual_input_rows == expected_annual_rows &&
    annual_input_countries == expected_country_count &&
    annual_input_source_years == expected_source_year_count &&
    annual_input_duplicate_key_groups == 0L &&
    nrow(missing_annual_keys) == 0L &&
    nrow(unexpected_annual_keys) == 0L &&
    annual_input_missing_values == 0L &&
    annual_input_nonfinite_numeric_values == 0L &&
    identical(
      sort(unique(annual_input$iso3)),
      sort(target_iso3)
    ) &&
    identical(
      sort(unique(annual_input$year)),
      target_source_years
    )
)

if (!annual_support_gate_passed) {
  stop(
    paste(
      "The frozen annual input failed the reconfirmed",
      "country-year support or completeness gate."
    )
  )
}


# ------------------------------------------------------------
# 8. Expand each source year to 12 months of year y + 1
# ------------------------------------------------------------

annual_for_mapping <- annual_input %>%
  arrange(
    .data$iso3,
    .data$year
  )

repeated_annual_rows <- rep(
  seq_len(
    nrow(annual_for_mapping)
  ),
  each = expected_months_per_source_year
)

mapped_month_numbers <- rep(
  seq_len(
    expected_months_per_source_year
  ),
  times = nrow(annual_for_mapping)
)

monthly_expanded <- annual_for_mapping[
  repeated_annual_rows,
  ,
  drop = FALSE
] %>%
  mutate(
    .mapped_month =
      mapped_month_numbers
  )

monthly_output <- monthly_expanded %>%
  transmute(
    iso3 =
      .data$iso3,
    
    date =
      as.Date(
        sprintf(
          "%04d-%02d-01",
          .data$year + 1L,
          .data$.mapped_month
        )
      ),
    
    source_year =
      .data$year,
    
    fuel_trade_exposure_pct_gdp =
      .data$fuel_trade_exposure_pct_gdp
  ) %>%
  arrange(
    .data$iso3,
    .data$date
  )


# ------------------------------------------------------------
# 9. Validate the monthly key grid
# ------------------------------------------------------------

monthly_output_rows <- nrow(
  monthly_output
)

monthly_output_countries <- n_distinct(
  monthly_output$iso3
)

monthly_output_months <- n_distinct(
  monthly_output$date
)

monthly_output_source_years <- n_distinct(
  monthly_output$source_year
)

monthly_output_duplicate_key_groups <-
  count_duplicate_key_groups(
    monthly_output,
    c(
      "iso3",
      "date"
    )
  )

expected_monthly_key_grid <- tidyr::expand_grid(
  iso3 = sort(target_iso3),
  date = expected_monthly_dates
)

missing_monthly_keys <- expected_monthly_key_grid %>%
  anti_join(
    monthly_output %>%
      select(
        iso3,
        date
      ),
    by = c(
      "iso3",
      "date"
    )
  )

unexpected_monthly_keys <- monthly_output %>%
  select(
    iso3,
    date
  ) %>%
  anti_join(
    expected_monthly_key_grid,
    by = c(
      "iso3",
      "date"
    )
  )

monthly_output_missing_values <- count_missing_values(
  monthly_output
)

monthly_output_nonfinite_exposure_values <- sum(
  !is.finite(
    monthly_output$fuel_trade_exposure_pct_gdp
  )
)

mapped_calendar_year <- as.integer(
  format(
    monthly_output$date,
    "%Y"
  )
)

mapped_calendar_day <- as.integer(
  format(
    monthly_output$date,
    "%d"
  )
)

source_year_mapping_failures <- sum(
  mapped_calendar_year !=
    monthly_output$source_year + 1L
)

non_month_start_dates <- sum(
  mapped_calendar_day != 1L
)


# ------------------------------------------------------------
# 10. Verify 12-month replication and unchanged annual values
# ------------------------------------------------------------

annual_group_mapping_audit <- monthly_output %>%
  mutate(
    mapped_month =
      as.integer(
        format(
          .data$date,
          "%m"
        )
      )
  ) %>%
  group_by(
    .data$iso3,
    .data$source_year
  ) %>%
  summarise(
    mapped_rows =
      n(),
    
    distinct_dates =
      n_distinct(
        .data$date
      ),
    
    distinct_months =
      n_distinct(
        .data$mapped_month
      ),
    
    first_month =
      min(
        .data$mapped_month
      ),
    
    last_month =
      max(
        .data$mapped_month
      ),
    
    distinct_exposure_values =
      n_distinct(
        .data$fuel_trade_exposure_pct_gdp,
        na.rm = FALSE
      ),
    
    .groups = "drop"
  )

mapped_country_year_groups <- nrow(
  annual_group_mapping_audit
)

groups_with_incomplete_month_mapping <- sum(
  annual_group_mapping_audit$mapped_rows != 12L |
    annual_group_mapping_audit$distinct_dates != 12L |
    annual_group_mapping_audit$distinct_months != 12L |
    annual_group_mapping_audit$first_month != 1L |
    annual_group_mapping_audit$last_month != 12L
)

groups_with_exposure_value_variation <- sum(
  annual_group_mapping_audit$distinct_exposure_values != 1L
)

annual_value_reference <- annual_for_mapping %>%
  transmute(
    iso3 =
      .data$iso3,
    
    source_year =
      .data$year,
    
    annual_fuel_trade_exposure_pct_gdp =
      .data$fuel_trade_exposure_pct_gdp
  )

mapping_value_comparison <- monthly_output %>%
  left_join(
    annual_value_reference,
    by = c(
      "iso3",
      "source_year"
    )
  )

missing_annual_value_references <- sum(
  is.na(
    mapping_value_comparison$
      annual_fuel_trade_exposure_pct_gdp
  )
)

mapping_value_max_abs_difference <- max(
  abs(
    mapping_value_comparison$
      fuel_trade_exposure_pct_gdp -
      mapping_value_comparison$
      annual_fuel_trade_exposure_pct_gdp
  )
)

mapping_value_exactly_unchanged <- isTRUE(
  identical(
    mapping_value_comparison$
      fuel_trade_exposure_pct_gdp,
    mapping_value_comparison$
      annual_fuel_trade_exposure_pct_gdp
  )
)


# ------------------------------------------------------------
# 11. Output schema and hard gates
# ------------------------------------------------------------

output_schema_passed <- identical(
  names(monthly_output),
  expected_output_columns
)

monthly_mapping_gate_passed <- isTRUE(
  monthly_output_rows == expected_monthly_rows &&
    monthly_output_countries == expected_country_count &&
    monthly_output_months == expected_month_count &&
    monthly_output_source_years == expected_source_year_count &&
    min(monthly_output$date) == as.Date("2001-01-01") &&
    max(monthly_output$date) == as.Date("2023-12-01") &&
    monthly_output_duplicate_key_groups == 0L &&
    nrow(missing_monthly_keys) == 0L &&
    nrow(unexpected_monthly_keys) == 0L &&
    monthly_output_missing_values == 0L &&
    monthly_output_nonfinite_exposure_values == 0L &&
    source_year_mapping_failures == 0L &&
    non_month_start_dates == 0L &&
    mapped_country_year_groups == expected_annual_rows &&
    groups_with_incomplete_month_mapping == 0L &&
    groups_with_exposure_value_variation == 0L &&
    missing_annual_value_references == 0L &&
    is.finite(mapping_value_max_abs_difference) &&
    mapping_value_max_abs_difference == 0 &&
    mapping_value_exactly_unchanged &&
    output_schema_passed
)

all_hard_gates_passed <- isTRUE(
  annual_input_sha256_check_passed &&
    annual_support_gate_passed &&
    monthly_mapping_gate_passed
)

if (!all_hard_gates_passed) {
  stop(
    paste(
      "At least one R2.2 monthly-mapping hard gate failed.",
      "No monthly output or audit file was written."
    )
  )
}


# ------------------------------------------------------------
# 12. Write the frozen monthly output
# ------------------------------------------------------------

readr::write_csv(
  monthly_output,
  monthly_output_file,
  na = ""
)

monthly_output_sha256 <- sha256_file(
  monthly_output_file
)


# ------------------------------------------------------------
# 13. Construct and write the audit table
# ------------------------------------------------------------

audit_output <- tibble::tibble(
  script =
    "R2_2_02_map_fuel_trade_exposure_monthly.R",
  
  mapping_stage =
    paste(
      "Annual source-year y to all 12 months of calendar year",
      "y+1 only; no reconstruction, standardization, panel merge,",
      "interaction construction, or regression"
    ),
  
  annual_input_file =
    basename(
      annual_input_file
    ),
  
  expected_annual_input_sha256 =
    expected_annual_input_sha256,
  
  observed_annual_input_sha256 =
    observed_annual_input_sha256,
  
  annual_input_sha256_check_passed =
    annual_input_sha256_check_passed,
  
  annual_input_rows =
    annual_input_rows,
  
  expected_annual_input_rows =
    expected_annual_rows,
  
  annual_input_countries =
    annual_input_countries,
  
  annual_input_source_years =
    annual_input_source_years,
  
  annual_input_duplicate_key_groups =
    annual_input_duplicate_key_groups,
  
  missing_annual_keys =
    nrow(
      missing_annual_keys
    ),
  
  unexpected_annual_keys =
    nrow(
      unexpected_annual_keys
    ),
  
  annual_input_missing_values =
    annual_input_missing_values,
  
  annual_input_nonfinite_numeric_values =
    annual_input_nonfinite_numeric_values,
  
  annual_support_gate_passed =
    annual_support_gate_passed,
  
  mapping_rule =
    paste(
      "Each annual source-year y value is copied without",
      "numerical transformation to January-December of year y+1."
    ),
  
  source_years =
    "2000-2022",
  
  mapped_monthly_window =
    "2001-01-01 through 2023-12-01",
  
  monthly_output_rows =
    monthly_output_rows,
  
  expected_monthly_output_rows =
    expected_monthly_rows,
  
  monthly_output_countries =
    monthly_output_countries,
  
  expected_monthly_output_countries =
    expected_country_count,
  
  monthly_output_months =
    monthly_output_months,
  
  expected_monthly_output_months =
    expected_month_count,
  
  monthly_output_source_years =
    monthly_output_source_years,
  
  first_month =
    as.character(
      min(monthly_output$date)
    ),
  
  last_month =
    as.character(
      max(monthly_output$date)
    ),
  
  monthly_output_duplicate_key_groups =
    monthly_output_duplicate_key_groups,
  
  missing_monthly_keys =
    nrow(
      missing_monthly_keys
    ),
  
  unexpected_monthly_keys =
    nrow(
      unexpected_monthly_keys
    ),
  
  monthly_output_missing_values =
    monthly_output_missing_values,
  
  monthly_output_nonfinite_exposure_values =
    monthly_output_nonfinite_exposure_values,
  
  source_year_mapping_failures =
    source_year_mapping_failures,
  
  non_month_start_dates =
    non_month_start_dates,
  
  mapped_country_year_groups =
    mapped_country_year_groups,
  
  expected_mapped_country_year_groups =
    expected_annual_rows,
  
  groups_with_incomplete_month_mapping =
    groups_with_incomplete_month_mapping,
  
  groups_with_exposure_value_variation =
    groups_with_exposure_value_variation,
  
  missing_annual_value_references =
    missing_annual_value_references,
  
  mapping_value_max_abs_difference =
    mapping_value_max_abs_difference,
  
  mapping_value_exactly_unchanged =
    mapping_value_exactly_unchanged,
  
  mapping_check_interpretation =
    paste(
      "The month-start, twelve-month group-completeness, and",
      "within-group value-constancy fields are construction",
      "self-consistency checks that restate properties created",
      "directly by sprintf(), rep(), and row copying. The",
      "bidirectional expected-key comparison, date-to-source-year",
      "round trip, and annual join-back provide separate checks",
      "of the resulting key placement and value linkage. None is",
      "independent empirical validation of the annual measure."
    ),
  
  output_schema_passed =
    output_schema_passed,
  
  explicit_output_columns =
    paste(
      expected_output_columns,
      collapse = " | "
    ),
  
  exposure_reconstruction_status =
    paste(
      "Not performed. fuel_trade_exposure_pct_gdp is copied",
      "directly from the frozen annual input."
    ),
  
  missing_value_rule =
    paste(
      "The script aborts on any missing annual or monthly value.",
      "No interpolation, extrapolation, zero filling, or other",
      "replacement is permitted."
    ),
  
  transformation_rule =
    paste(
      "No winsorization, trimming, clipping, rescaling,",
      "or other distributional transformation is performed."
    ),
  
  standardization_status =
    "Not performed; no mean or SD is calculated in this script",
  
  panel_merge_status =
    "Not performed in this script",
  
  interaction_construction_status =
    "Not performed in this script",
  
  regression_status =
    "Not performed in this script",
  
  no_second_lag_rule =
    paste(
      "The y-to-y+1 mapping implements the frozen one-year timing.",
      "Downstream scripts must use this mapped variable directly",
      "and must not apply an additional lag(..., 12)."
    ),
  
  forward_panel_merge_rule =
    paste(
      "When this 5,520-row monthly file is left-joined to the",
      "frozen 6,220-row main panel, the merge script must assert,",
      "following the frozen precedent of",
      "R2_1_06_merge_competing_traits_panel.R:",
      "(i) the merged panel still has 6,220 rows in the original",
      "row order, with all original columns unchanged;",
      "(ii) exactly 5,520 rows match, and no main-panel key inside",
      "2001-01 through 2023-12 is missing from this monthly file;",
      "(iii) exactly 700 main-panel rows fall outside that window;",
      "and (iv) fuel_trade_exposure_pct_gdp has zero missing values",
      "inside the window and zero non-missing values outside it.",
      "This coverage pattern is intended and must not be filled,",
      "interpolated, or extrapolated. This forward expectation is",
      "recorded but not tested in this script."
    ),
  
  forward_standardization_rule =
    paste(
      "A later script will standardize the mapped exposure once",
      "on the frozen h=0 matched-support sample and retain the",
      "same mean and sample SD for every horizon h=0:12."
    ),
  
  audit_write_rule =
    paste(
      "This is a success-only audit. Any failed input-hash,",
      "support, mapping, value-preservation, or schema gate stops",
      "execution before the monthly output and audit are written."
    ),
  
  monthly_mapping_gate_passed =
    monthly_mapping_gate_passed,
  
  all_hard_gates_passed =
    all_hard_gates_passed,
  
  monthly_output_file =
    basename(
      monthly_output_file
    ),
  
  monthly_output_sha256 =
    monthly_output_sha256,
  
  gate_fields_interpretation =
    paste(
      "All frozen-input, annual-support, monthly-key-grid,",
      "date-mapping, twelve-month replication, exact-value,",
      "missingness, finiteness, and output-schema gates passed",
      "before the saved monthly output was accepted."
    )
)

readr::write_csv(
  audit_output,
  audit_output_file,
  na = ""
)


# ------------------------------------------------------------
# 14. Console report
# ------------------------------------------------------------

cat(
  "\n============================================================\n",
  "R2.2 fuel-trade exposure monthly mapping completed\n",
  "============================================================\n",
  sep = ""
)

cat(
  "Monthly output: ",
  monthly_output_file,
  "\n",
  sep = ""
)

cat(
  "Monthly output SHA-256: ",
  monthly_output_sha256,
  "\n",
  sep = ""
)

cat(
  "Audit output: ",
  audit_output_file,
  "\n\n",
  sep = ""
)

print(
  audit_output,
  width = 160
)

cat(
  "\nMonthly mapping support:\n"
)

print(
  monthly_output %>%
    summarise(
      rows =
        n(),
      
      countries =
        n_distinct(
          .data$iso3
        ),
      
      months =
        n_distinct(
          .data$date
        ),
      
      source_years =
        n_distinct(
          .data$source_year
        ),
      
      first_month =
        min(
          .data$date
        ),
      
      last_month =
        max(
          .data$date
        )
    ),
  width = 160
)

cat(
  "\nMapped rows by source year:\n"
)

print(
  monthly_output %>%
    count(
      source_year,
      name = "monthly_rows"
    ) %>%
    arrange(
      source_year
    ),
  n = Inf,
  width = 160
)