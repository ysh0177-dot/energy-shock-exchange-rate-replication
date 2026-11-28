# ============================================================
# R2_1_03_construct_nfa_gdp_annual.R
#
# Construct the annual R2.1 net-foreign-asset variable:
#
#   nfa_gdp =
#     EWN "net IIP excl gold / GDP domestic currency"
#
# Frozen source:
#   EWN database, version April 7, 2026,
#   covering through 2024.
#
# Important:
# - The provider-published ratio is the analysis value.
# - The ratio is not multiplied by 100.
# - The ratio is not reconstructed for the saved output.
# - Four source components are read only to verify that the
#   provider-published ratio is internally consistent.
# - Matching is performed exclusively through numeric IFS_Code.
# - Country names are audit labels only.
#
# This script:
# - verifies the frozen workbook SHA-256 hash;
# - verifies workbook sheets, header names, and source fields;
# - extracts the frozen 20 countries for 2000–2022;
# - validates country-year coverage and keys;
# - independently recalculates the provider ratio as an audit;
# - writes only iso3, year, and nfa_gdp;
# - does not standardize;
# - does not apply the y -> y+1 monthly mapping;
# - does not merge the main panel;
# - does not run regressions.
#
# Downstream merge rule:
# Future scripts must select R2.1 variables explicitly by name.
# They must not use across(where(is.numeric), ...), because
# source-component and audit columns must never enter the
# estimation panel automatically.
# ============================================================

rm(list = ls())

# ------------------------------------------------------------
# 1. Packages
# ------------------------------------------------------------

required_packages <- c(
  "readxl",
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
    FUN.VALUE = logical(1),
    USE.NAMES = FALSE
  )
]

if (length(missing_packages) > 0L) {
  stop(
    "Missing required R packages: ",
    paste(missing_packages, collapse = ", "),
    ". Install them before running this script."
  )
}

library(readxl)
library(readr)
library(dplyr)

# ------------------------------------------------------------
# 2. Locate the replication package root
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

script_rel <- "scripts_R/construct_nfa_gdp_annual.R"

canonical_script <- normalizePath(
  file.path(package_root, script_rel),
  winslash = "/",
  mustWork = TRUE
)

if (!identical(launch_script, canonical_script)) {
  stop("Launch file does not match canonical path.", call. = FALSE)
}

cat(
  "Package root: ",
  package_root,
  "\n",
  sep = ""
)

# ------------------------------------------------------------
# 3. Frozen sample, years, and IFS_Code crosswalk
# ------------------------------------------------------------

target_years <- 2000:2022

country_crosswalk <- tibble::tribble(
  ~iso3, ~ifs_code, ~expected_ewn_country,
  "AUS", 193, "Australia",
  "BRA", 223, "Brazil",
  "CAN", 156, "Canada",
  "CHL", 228, "Chile",
  "COL", 233, "Colombia",
  "GBR", 112, "United Kingdom",
  "IDN", 536, "Indonesia",
  "IND", 534, "India",
  "JPN", 158, "Japan",
  "KAZ", 916, "Kazakhstan",
  "KOR", 542, "Korea",
  "MEX", 273, "Mexico",
  "NOR", 142, "Norway",
  "NZL", 196, "New Zealand",
  "PER", 293, "Peru",
  "PHL", 566, "Philippines",
  "POL", 964, "Poland",
  "THA", 578, "Thailand",
  "TUR", 186, "Turkey",
  "ZAF", 199, "South Africa"
)

target_iso3 <- country_crosswalk$iso3
target_ifs_codes <- country_crosswalk$ifs_code

expected_country_year_rows <-
  length(target_iso3) *
  length(target_years)

if (expected_country_year_rows != 460L) {
  stop(
    "Internal error: expected country-year count is not 460."
  )
}

if (anyDuplicated(country_crosswalk$iso3) > 0L) {
  stop(
    "Duplicate ISO3 codes were found in the frozen crosswalk."
  )
}

if (anyDuplicated(country_crosswalk$ifs_code) > 0L) {
  stop(
    "Duplicate IFS_Code values were found in the frozen crosswalk."
  )
}

if (nrow(country_crosswalk) != 20L) {
  stop(
    "The frozen country crosswalk must contain exactly 20 countries."
  )
}

# ------------------------------------------------------------
# 4. Frozen source file and SHA-256 hash
# ------------------------------------------------------------

source_file_name <-
  "EWN-dataset-year-end-2024_4.9.26.xlsx"

expected_sha256 <-
  paste0(
    "616c3544225a08bb12441df602d08206",
    "d159e9db672a5dddc7a70e91c970f589"
  )

all_data_files <- list.files(
  file.path(package_root, "data", "raw_data"),
  recursive = TRUE,
  full.names = TRUE,
  all.files = FALSE
)

source_matches <- all_data_files[
  basename(all_data_files) == source_file_name
]

if (length(source_matches) == 0L) {
  stop(
    "Original input file not found under data/raw_data: ",
    source_file_name
  )
}

if (length(source_matches) > 1L) {
  stop(
    "More than one copy of the original EWN workbook was found: ",
    source_file_name,
    "\nMatches:\n",
    paste(source_matches, collapse = "\n")
  )
}

workbook_path <- normalizePath(
  source_matches[1L],
  winslash = "/",
  mustWork = TRUE
)

observed_sha256 <- tolower(
  digest::digest(
    file = workbook_path,
    algo = "sha256"
  )
)

if (observed_sha256 != tolower(expected_sha256)) {
  stop(
    "The EWN workbook failed the frozen SHA-256 check.\n",
    "Expected: ",
    tolower(expected_sha256),
    "\nObserved: ",
    observed_sha256
  )
}

cat(
  "The EWN workbook passed the frozen SHA-256 check.\n"
)

# ------------------------------------------------------------
# 5. Strict numeric conversion
# ------------------------------------------------------------

coerce_numeric_strict <- function(x, label) {
  raw_chr <- trimws(
    as.character(x)
  )
  
  raw_missing <-
    is.na(raw_chr) |
    raw_chr == ""
  
  converted <- suppressWarnings(
    as.numeric(raw_chr)
  )
  
  bad <-
    !raw_missing &
    is.na(converted)
  
  if (any(bad)) {
    bad_values <- unique(
      raw_chr[bad]
    )
    
    bad_values <- bad_values[
      seq_len(
        min(
          length(bad_values),
          5L
        )
      )
    ]
    
    stop(
      "Numeric conversion failed for ",
      label,
      ". Example raw values: ",
      paste(
        bad_values,
        collapse = " | "
      )
    )
  }
  
  converted[raw_missing] <- NA_real_
  
  converted
}

# ------------------------------------------------------------
# 6. Verify workbook structure
# ------------------------------------------------------------

required_sheets <- c(
  "Introduction",
  "Read me",
  "Variables",
  "Metadata",
  "Dataset"
)

observed_sheets <- readxl::excel_sheets(
  workbook_path
)

missing_sheets <- setdiff(
  required_sheets,
  observed_sheets
)

if (length(missing_sheets) > 0L) {
  stop(
    "The EWN workbook is missing required sheet(s): ",
    paste(missing_sheets, collapse = ", ")
  )
}

dataset_sheet <- "Dataset"

ewn_raw <- readxl::read_excel(
  workbook_path,
  sheet = dataset_sheet,
  col_types = "text",
  .name_repair = "minimal"
)

required_columns <- c(
  "Country",
  "IFS_Code",
  "Year",
  "Net IIP excl gold",
  "GDP (US$)",
  "Exchange rate (period avg)",
  "Exchange rate (end of period)",
  "net IIP excl gold / GDP domestic currency"
)

duplicate_column_names <- names(ewn_raw)[
  duplicated(names(ewn_raw))
]

if (length(duplicate_column_names) > 0L) {
  stop(
    "Duplicate column names were found in the EWN Dataset sheet: ",
    paste(
      unique(duplicate_column_names),
      collapse = ", "
    )
  )
}

missing_columns <- setdiff(
  required_columns,
  names(ewn_raw)
)

if (length(missing_columns) > 0L) {
  stop(
    "Missing required columns in the EWN Dataset sheet: ",
    paste(
      missing_columns,
      collapse = ", "
    )
  )
}

# ------------------------------------------------------------
# 7. Resolve numeric IFS_Code and restrict to target countries
# ------------------------------------------------------------

# IFS_Code is the sole matching key.
# Country names are retained only for an audit comparison.

ewn_with_ifs <- ewn_raw %>%
  mutate(
    ifs_code_numeric = coerce_numeric_strict(
      IFS_Code,
      "IFS_Code"
    )
  )

noninteger_target_ifs_codes <- ewn_with_ifs %>%
  filter(
    !is.na(ifs_code_numeric),
    ifs_code_numeric %in% target_ifs_codes,
    ifs_code_numeric != floor(ifs_code_numeric)
  )

if (nrow(noninteger_target_ifs_codes) > 0L) {
  print(
    noninteger_target_ifs_codes %>%
      select(
        Country,
        IFS_Code,
        ifs_code_numeric
      )
  )
  
  stop(
    "A non-integer IFS_Code was found for a frozen target country."
  )
}

ewn_target_raw <- ewn_with_ifs %>%
  filter(
    !is.na(ifs_code_numeric),
    ifs_code_numeric %in% target_ifs_codes
  ) %>%
  mutate(
    ifs_code = as.integer(
      ifs_code_numeric
    ),
    year_numeric = coerce_numeric_strict(
      Year,
      "Year for the frozen target countries"
    )
  )

noninteger_target_years <- ewn_target_raw %>%
  filter(
    !is.na(year_numeric),
    year_numeric >= min(target_years),
    year_numeric <= max(target_years),
    year_numeric != floor(year_numeric)
  )

if (nrow(noninteger_target_years) > 0L) {
  print(
    noninteger_target_years %>%
      select(
        Country,
        IFS_Code,
        Year,
        year_numeric
      )
  )
  
  stop(
    "Non-integer years were found within the frozen target window."
  )
}

ewn_selected <- ewn_target_raw %>%
  filter(
    !is.na(year_numeric),
    year_numeric %in% target_years
  ) %>%
  mutate(
    year = as.integer(
      year_numeric
    ),
    source_country = trimws(
      as.character(Country)
    ),
    nfa_gdp = coerce_numeric_strict(
      `net IIP excl gold / GDP domestic currency`,
      "net IIP excl gold / GDP domestic currency"
    ),
    net_iip_excl_gold = coerce_numeric_strict(
      `Net IIP excl gold`,
      "Net IIP excl gold"
    ),
    gdp_usd = coerce_numeric_strict(
      `GDP (US$)`,
      "GDP (US$)"
    ),
    exchange_rate_period_avg = coerce_numeric_strict(
      `Exchange rate (period avg)`,
      "Exchange rate (period avg)"
    ),
    exchange_rate_end_period = coerce_numeric_strict(
      `Exchange rate (end of period)`,
      "Exchange rate (end of period)"
    )
  ) %>%
  select(
    ifs_code,
    year,
    source_country,
    nfa_gdp,
    net_iip_excl_gold,
    gdp_usd,
    exchange_rate_period_avg,
    exchange_rate_end_period
  ) %>%
  left_join(
    country_crosswalk,
    by = "ifs_code"
  ) %>%
  select(
    iso3,
    ifs_code,
    year,
    source_country,
    expected_ewn_country,
    nfa_gdp,
    net_iip_excl_gold,
    gdp_usd,
    exchange_rate_period_avg,
    exchange_rate_end_period
  ) %>%
  arrange(
    iso3,
    year
  )

if (anyNA(ewn_selected$iso3)) {
  print(
    ewn_selected %>%
      filter(
        is.na(iso3)
      )
  )
  
  stop(
    "At least one selected IFS_Code did not resolve through ",
    "the frozen ISO3-to-IFS_Code crosswalk."
  )
}

# ------------------------------------------------------------
# 8. Frozen coverage, key, and numeric checks
# ------------------------------------------------------------

missing_countries <- setdiff(
  target_iso3,
  unique(ewn_selected$iso3)
)

if (length(missing_countries) > 0L) {
  stop(
    "Missing target countries in the EWN source: ",
    paste(missing_countries, collapse = ", ")
  )
}

unexpected_countries <- setdiff(
  unique(ewn_selected$iso3),
  target_iso3
)

if (length(unexpected_countries) > 0L) {
  stop(
    "Unexpected countries were retained from the EWN source: ",
    paste(unexpected_countries, collapse = ", ")
  )
}

if (nrow(ewn_selected) != expected_country_year_rows) {
  stop(
    "Expected ",
    expected_country_year_rows,
    " country-year rows, but found ",
    nrow(ewn_selected),
    "."
  )
}

duplicate_keys <- ewn_selected %>%
  count(
    iso3,
    year,
    name = "n"
  ) %>%
  filter(
    n != 1L
  )

if (nrow(duplicate_keys) > 0L) {
  print(duplicate_keys)
  
  stop(
    "Duplicate or non-unique iso3-year keys were found ",
    "in the selected EWN data."
  )
}

country_coverage <- ewn_selected %>%
  count(
    iso3,
    name = "n_years"
  ) %>%
  filter(
    n_years != length(target_years)
  )

if (nrow(country_coverage) > 0L) {
  print(country_coverage)
  
  stop(
    "At least one target country does not have exactly ",
    length(target_years),
    " annual rows."
  )
}

year_coverage <- ewn_selected %>%
  count(
    year,
    name = "n_countries"
  ) %>%
  filter(
    n_countries != length(target_iso3)
  )

if (nrow(year_coverage) > 0L) {
  print(year_coverage)
  
  stop(
    "At least one target year does not contain exactly ",
    length(target_iso3),
    " countries."
  )
}

numeric_check_columns <- c(
  "nfa_gdp",
  "net_iip_excl_gold",
  "gdp_usd",
  "exchange_rate_period_avg",
  "exchange_rate_end_period"
)

missing_numeric_values <- ewn_selected %>%
  filter(
    if_any(
      all_of(numeric_check_columns),
      is.na
    )
  )

if (nrow(missing_numeric_values) > 0L) {
  print(
    missing_numeric_values %>%
      select(
        iso3,
        year,
        all_of(numeric_check_columns)
      )
  )
  
  stop(
    "Unexpected missing values were found in the EWN ratio ",
    "or its audit components. No missing values were filled."
  )
}

nonfinite_numeric_values <- ewn_selected %>%
  filter(
    if_any(
      all_of(numeric_check_columns),
      ~ !is.finite(.x)
    )
  )

if (nrow(nonfinite_numeric_values) > 0L) {
  print(
    nonfinite_numeric_values %>%
      select(
        iso3,
        year,
        all_of(numeric_check_columns)
      )
  )
  
  stop(
    "Non-finite values were found in the EWN ratio ",
    "or its audit components."
  )
}

nonpositive_denominators <- ewn_selected %>%
  filter(
    gdp_usd <= 0 |
      exchange_rate_period_avg <= 0 |
      exchange_rate_end_period <= 0
  )

if (nrow(nonpositive_denominators) > 0L) {
  print(
    nonpositive_denominators %>%
      select(
        iso3,
        year,
        gdp_usd,
        exchange_rate_period_avg,
        exchange_rate_end_period
      )
  )
  
  stop(
    "A non-positive GDP or exchange-rate component was found ",
    "in the provider-ratio audit."
  )
}

# ------------------------------------------------------------
# 9. Country-label audit
# ------------------------------------------------------------

# Country names do not determine matching and are not written
# to the final annual output. Differences are recorded as audit
# information only.

country_name_mismatches <- ewn_selected %>%
  filter(
    is.na(source_country) |
      source_country != expected_ewn_country
  ) %>%
  distinct(
    iso3,
    ifs_code,
    source_country,
    expected_ewn_country
  ) %>%
  arrange(
    iso3,
    source_country
  )

country_label_mismatch_details <-
  if (nrow(country_name_mismatches) == 0L) {
    "none"
  } else {
    paste(
      paste0(
        country_name_mismatches$iso3,
        " [IFS_Code=",
        country_name_mismatches$ifs_code,
        "]: source='",
        ifelse(
          is.na(country_name_mismatches$source_country),
          "<missing>",
          country_name_mismatches$source_country
        ),
        "', frozen audit label='",
        country_name_mismatches$expected_ewn_country,
        "'"
      ),
      collapse = " | "
    )
  }

if (nrow(country_name_mismatches) > 0L) {
  warning(
    "EWN country labels differ from the frozen audit labels for ",
    nrow(country_name_mismatches),
    " distinct label combination(s); matching is by numeric ",
    "IFS_Code and is unaffected.",
    call. = FALSE,
    immediate. = TRUE
  )
  
  print(country_name_mismatches)
}

# ------------------------------------------------------------
# 10. Provider-published ratio consistency audit
# ------------------------------------------------------------

# The source publishes nfa_gdp directly. That published field
# remains the saved analysis value.
#
# The calculation below independently checks whether it agrees
# with the four stored source components:
#
#   Net IIP excl gold * exchange rate (end of period)
#   ------------------------------------------------
#   GDP (US$) * exchange rate (period average)
#
# The recalculated value is an audit field only and must not
# replace the provider-published nfa_gdp value.

ratio_check_tolerance <- 1e-10

ratio_audit <- ewn_selected %>%
  mutate(
    nfa_gdp_recalculated =
      (
        net_iip_excl_gold *
          exchange_rate_end_period
      ) /
      (
        gdp_usd *
          exchange_rate_period_avg
      ),
    ratio_abs_error = abs(
      nfa_gdp -
        nfa_gdp_recalculated
    )
  )

if (
  any(
    !is.finite(
      ratio_audit$nfa_gdp_recalculated
    )
  )
) {
  stop(
    "The independently recalculated EWN ratio contains ",
    "non-finite values."
  )
}

ratio_check_max_abs_error <- max(
  ratio_audit$ratio_abs_error
)

ratio_check_mean_abs_error <- mean(
  ratio_audit$ratio_abs_error
)

ratio_check_failures <- ratio_audit %>%
  filter(
    ratio_abs_error >
      ratio_check_tolerance
  ) %>%
  arrange(
    desc(ratio_abs_error)
  )

if (nrow(ratio_check_failures) > 0L) {
  print(
    ratio_check_failures %>%
      select(
        iso3,
        year,
        nfa_gdp,
        nfa_gdp_recalculated,
        ratio_abs_error,
        net_iip_excl_gold,
        gdp_usd,
        exchange_rate_period_avg,
        exchange_rate_end_period
      ) %>%
      slice_head(
        n = 20L
      )
  )
  
  stop(
    "The provider-published EWN ratio does not agree with ",
    "the independently recalculated ratio within tolerance ",
    format(
      ratio_check_tolerance,
      scientific = TRUE
    ),
    ". Do not relax the tolerance automatically. First check ",
    "readxl numeric precision and arithmetic order."
  )
}

# ------------------------------------------------------------
# 11. Final annual output
# ------------------------------------------------------------

annual_output <- ewn_selected %>%
  select(
    iso3,
    year,
    nfa_gdp
  ) %>%
  arrange(
    iso3,
    year
  )

expected_output_columns <- c(
  "iso3",
  "year",
  "nfa_gdp"
)

if (!identical(names(annual_output), expected_output_columns)) {
  stop(
    "The annual output columns do not exactly match the ",
    "frozen output schema: ",
    paste(expected_output_columns, collapse = ", "),
    "."
  )
}

forbidden_columns <- c(
  "source_country",
  "expected_ewn_country",
  "ifs_code",
  "net_iip_excl_gold",
  "gdp_usd",
  "exchange_rate_period_avg",
  "exchange_rate_end_period",
  "nfa_gdp_recalculated",
  "ratio_abs_error",
  "nfa_gdp_z",
  "year_lagged",
  "date"
)

if (
  any(
    forbidden_columns %in%
    names(annual_output)
  )
) {
  stop(
    "Source components, audit calculations, standardization, ",
    "or monthly-mapping fields entered the annual output."
  )
}

if (anyNA(annual_output$nfa_gdp)) {
  stop(
    "Internal error: the final annual nfa_gdp output ",
    "contains missing values."
  )
}

# ------------------------------------------------------------
# 12. Audit table
# ------------------------------------------------------------

audit_output <- tibble::tibble(
  script =
    "R2_1_03_construct_nfa_gdp_annual.R",
  
  construction_stage =
    paste(
      "Annual extraction and source-consistency audit only;",
      "no standardization, monthly mapping, panel merge,",
      "or regression"
    ),
  
  source_database =
    "External Wealth of Nations database",
  
  source_version =
    "April 7, 2026, covering through 2024",
  
  source_workbook =
    basename(workbook_path),
  
  source_sheet =
    dataset_sheet,
  
  source_country_label_column =
    "Country",
  
  source_country_id_column =
    "IFS_Code",
  
  source_year_column =
    "Year",
  
  source_value_column =
    "net IIP excl gold / GDP domestic currency",
  
  source_value_definition =
    paste(
      "Ratio of net IIP excluding monetary gold to GDP,",
      "with the source components converted to domestic currency"
    ),
  
  output_variable =
    "nfa_gdp",
  
  output_unit =
    paste(
      "Ratio; source unit retained;",
      "not multiplied by 100"
    ),
  
  country_matching_rule =
    paste(
      "Frozen numeric IFS_Code-to-ISO3 crosswalk;",
      "country names are audit labels only and never determine matching"
    ),
  
  country_label_mismatches =
    nrow(country_name_mismatches),
  
  country_label_mismatch_details =
    country_label_mismatch_details,
  
  country_label_mismatch_action =
    paste(
      "Audit warning only;",
      "numeric IFS_Code remains the authoritative matching key"
    ),
  
  n_rows =
    nrow(annual_output),
  
  n_countries =
    n_distinct(annual_output$iso3),
  
  n_years =
    n_distinct(annual_output$year),
  
  first_year =
    min(annual_output$year),
  
  last_year =
    max(annual_output$year),
  
  expected_country_year_rows =
    expected_country_year_rows,
  
  duplicate_iso3_year_rows =
    nrow(annual_output) -
    nrow(
      distinct(
        annual_output,
        iso3,
        year
      )
    ),
  
  total_missing_nfa_gdp =
    sum(
      is.na(
        annual_output$nfa_gdp
      )
    ),
  
  total_nonfinite_nfa_gdp =
    sum(
      !is.finite(
        annual_output$nfa_gdp
      )
    ),
  
  nfa_gdp_min =
    min(
      annual_output$nfa_gdp
    ),
  
  nfa_gdp_max =
    max(
      annual_output$nfa_gdp
    ),
  
  economic_range_gate =
    paste(
      "None;",
      "no source-documented finite economic bounds exist"
    ),
  
  economic_range_interpretation =
    paste(
      "Negative values represent net external liabilities;",
      "values above one may represent a net position exceeding GDP;",
      "neither is treated as an error"
    ),
  
  ratio_check_n =
    nrow(ratio_audit),
  
  ratio_check_tolerance =
    ratio_check_tolerance,
  
  ratio_check_max_abs_error =
    ratio_check_max_abs_error,
  
  ratio_check_mean_abs_error =
    ratio_check_mean_abs_error,
  
  ratio_check_failures =
    nrow(ratio_check_failures),
  
  ratio_check_passed =
    TRUE,
  
  ratio_check_formula =
    paste0(
      "(Net IIP excl gold * Exchange rate (end of period)) / ",
      "(GDP (US$) * Exchange rate (period avg))"
    ),
  
  ratio_check_interpretation =
    paste(
      "Independent internal-consistency check using four",
      "separately stored source columns;",
      "the provider-published ratio remains the saved analysis value"
    ),
  
  provider_ratio_used_as_output =
    TRUE,
  
  recalculated_ratio_saved =
    FALSE,
  
  missing_value_rule =
    paste(
      "The frozen 20-country input is expected to be complete",
      "for 2000-2022;",
      "the script aborts on missing values and performs no",
      "interpolation, extrapolation, inference, or zero filling"
    ),
  
  annual_mapping_status =
    paste(
      "Not performed in this script;",
      "the frozen annual y to y+1 monthly mapping is deferred"
    ),
  
  project_standardization_status =
    paste(
      "Not performed in this script;",
      "matched-support z-score construction is deferred"
    ),
  
  downstream_merge_selection_rule =
    paste(
      "Future merge must explicitly select",
      "iso3, year, and nfa_gdp from this output;",
      "selection or transformation by numeric column type is prohibited"
    ),
  
  frozen_continuous_rivals =
    paste(
      c(
        "broad_comm",
        "nonenergy_comm",
        "reserve_buffer",
        "kaopen",
        "nfa_gdp"
      ),
      collapse = " | "
    ),
  
  categorical_rival =
    "mon_framework_cat",
  
  sha256_check_passed =
    TRUE,
  
  observed_sha256 =
    observed_sha256,
  
  gate_fields_interpretation =
    paste(
      "All passed flags and zero failure counts are pre-write gates;",
      "the script aborts before writing if any required check fails"
    )
)

# ------------------------------------------------------------
# 13. Save paths
# ------------------------------------------------------------

annual_output_file <- file.path(
  package_root,
  "data",
  "clean_data",
  "nfa_gdp_annual.csv"
)

audit_output_file <- file.path(
  package_root,
  "results",
  "tables",
  "nfa_gdp_annual_audit.csv"
)

dir.create(
  dirname(annual_output_file),
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  dirname(audit_output_file),
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# 14. Write only after every check has passed
# ------------------------------------------------------------

readr::write_csv(
  annual_output,
  annual_output_file,
  na = ""
)

readr::write_csv(
  audit_output,
  audit_output_file,
  na = ""
)

# ------------------------------------------------------------
# 15. Print results
# ------------------------------------------------------------

cat(
  "\n============================================================\n",
  "R2.1 annual nfa_gdp construction completed\n",
  "============================================================\n",
  sep = ""
)

cat(
  "Annual output: ",
  annual_output_file,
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
  width = Inf
)

cat(
  "\nnfa_gdp summary:\n"
)

print(
  annual_output %>%
    summarise(
      mean = mean(nfa_gdp),
      sd = sd(nfa_gdp),
      min = min(nfa_gdp),
      max = max(nfa_gdp)
    ),
  width = Inf
)