# ============================================================
# R2_1_05_construct_competing_traits_monthly.R
#
# Combine the four audited annual R2.1 outputs and map annual
# source year y to all 12 months of calendar year y + 1.
#
# Frozen estimated competing characteristics:
#   Continuous:
#     1. broad_comm
#     2. nonenergy_comm
#     3. reserve_buffer
#     4. kaopen
#     5. nfa_gdp
#
#   Categorical:
#     6. mon_framework_cat
#
# This script:
# - verifies frozen SHA-256 hashes of four annual outputs;
# - validates the frozen 20-country, 2000-2022 annual grid;
# - explicitly selects only the six competing traits;
# - excludes fuel_share and all raw component columns;
# - maps annual source year y to January-December of y+1;
# - preserves source_year for auditability;
# - keeps mon_framework_cat as character data;
# - does not standardize;
# - does not merge the main panel;
# - does not generate model dummies;
# - does not run regressions.
#
# IMPORTANT UPSTREAM COUPLING:
# After rerunning R2_1_01 through R2_1_04, re-check the four
# annual-output hashes below. Update a frozen hash only after
# the corresponding upstream output has been re-audited.
# ============================================================

rm(list = ls())

# ------------------------------------------------------------
# 1. Packages
# ------------------------------------------------------------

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

script_rel <- "scripts_R/construct_competing_traits_monthly.R"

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
# 3. Frozen sample, years, window, and variable roles
# ------------------------------------------------------------

target_iso3 <- c(
  "AUS", "BRA", "CAN", "CHL", "COL",
  "GBR", "IDN", "IND", "JPN", "KAZ",
  "KOR", "MEX", "NOR", "NZL", "PER",
  "PHL", "POL", "THA", "TUR", "ZAF"
)

source_years <- 2000:2022

expected_country_year_rows <-
  length(target_iso3) * length(source_years)

expected_months <- seq.Date(
  from = as.Date("2001-01-01"),
  to = as.Date("2023-12-01"),
  by = "month"
)

expected_number_of_months <- length(expected_months)

expected_monthly_rows <-
  length(target_iso3) * expected_number_of_months

if (expected_country_year_rows != 460L) {
  stop(
    "Internal error: expected annual row count is not 460."
  )
}

if (expected_number_of_months != 276L) {
  stop(
    "Internal error: expected monthly window is not 276 months."
  )
}

if (expected_monthly_rows != 5520L) {
  stop(
    "Internal error: expected monthly row count is not 5,520."
  )
}

continuous_rivals <- c(
  "broad_comm",
  "nonenergy_comm",
  "reserve_buffer",
  "kaopen",
  "nfa_gdp"
)

categorical_rival <- "mon_framework_cat"

allowed_categories <- c(
  "exchange_rate_anchor",
  "monetary_aggregate_target",
  "inflation_targeting",
  "other"
)

reference_category <- "inflation_targeting"

if (!(reference_category %in% allowed_categories)) {
  stop(
    "Internal error: the reference category is not registered."
  )
}

# Construct the frozen expected grid with explicit types.
expected_annual_keys <- tibble::tibble(
  iso3 = rep(
    target_iso3,
    each = length(source_years)
  ),
  year = rep(
    as.integer(source_years),
    times = length(target_iso3)
  )
) %>%
  arrange(
    iso3,
    year
  )

if (nrow(expected_annual_keys) != 460L) {
  stop(
    "Internal error: expected annual-key grid is not 460 rows."
  )
}

# ------------------------------------------------------------
# 4. Frozen upstream annual outputs and hashes
# ------------------------------------------------------------

annual_input_directory <- file.path(
  package_root,
  "data",
  "clean_data"
)

input_registry <- tibble::tribble(
  ~source_key,
  ~file_name,
  ~expected_sha256,
  
  "wdi",
  "wdi_competing_traits_annual.csv",
  "6191ada30e041b2645784c6089829720b973d0dff3bf2ce031816c71d379bc0a",
  
  "kaopen",
  "kaopen_annual.csv",
  "d901e0876a9b269c88809952cd7607c4dec5ac644372a263a5876a027ad5629a",
  
  "nfa_gdp",
  "nfa_gdp_annual.csv",
  "14fc57ed011700c993d702947d454a97e64b2989926e565cb0e187e9c591e622",
  
  "mon_framework",
  "mon_framework_annual.csv",
  "536ec51b8b94e7e8bde2064c274f153553303158bc176cdf56e9c3dad2b56de0"
) %>%
  mutate(
    file_path = file.path(
      annual_input_directory,
      file_name
    )
  )

missing_input_files <- input_registry %>%
  filter(!file.exists(file_path))

if (nrow(missing_input_files) > 0L) {
  stop(
    "Frozen annual input file(s) not found:\n",
    paste(
      missing_input_files$file_path,
      collapse = "\n"
    )
  )
}

input_registry <- input_registry %>%
  mutate(
    file_path = vapply(
      file_path,
      normalizePath,
      winslash = "/",
      mustWork = TRUE,
      FUN.VALUE = character(1),
      USE.NAMES = FALSE
    ),
    
    expected_sha256 = tolower(expected_sha256),
    
    observed_sha256 = vapply(
      file_path,
      function(path) {
        tolower(
          digest::digest(
            file = path,
            algo = "sha256"
          )
        )
      },
      FUN.VALUE = character(1),
      USE.NAMES = FALSE
    ),
    
    sha256_check_passed =
      observed_sha256 == expected_sha256
  )

hash_failures <- input_registry %>%
  filter(
    is.na(sha256_check_passed) |
      !sha256_check_passed
  ) %>%
  select(
    source_key,
    file_name,
    expected_sha256,
    observed_sha256
  )

if (nrow(hash_failures) > 0L) {
  print(
    hash_failures,
    width = Inf
  )
  
  stop(
    "At least one upstream annual input failed its frozen ",
    "SHA-256 check. Identify and re-audit the changed file."
  )
}

source_hash_text <- paste(
  paste0(
    input_registry$file_name,
    "=",
    input_registry$observed_sha256
  ),
  collapse = " | "
)

get_input_path <- function(source_key_value) {
  matched_paths <- input_registry %>%
    filter(source_key == source_key_value) %>%
    pull(file_path)
  
  if (length(matched_paths) != 1L) {
    stop(
      "Source key does not identify exactly one file: ",
      source_key_value
    )
  }
  
  matched_paths
}

# ------------------------------------------------------------
# 5. Strict parsing and structural helpers
# ------------------------------------------------------------

read_csv_as_text <- function(path) {
  readr::read_csv(
    path,
    col_types = readr::cols(
      .default = readr::col_character()
    ),
    na = character(),
    trim_ws = FALSE,
    show_col_types = FALSE,
    name_repair = "minimal",
    progress = FALSE
  )
}

assert_required_columns <- function(
    data,
    required_columns,
    source_label
) {
  column_counts <- vapply(
    required_columns,
    function(column_name) {
      sum(names(data) == column_name)
    },
    FUN.VALUE = integer(1),
    USE.NAMES = TRUE
  )
  
  missing_columns <- names(
    column_counts[column_counts == 0L]
  )
  
  duplicated_columns <- names(
    column_counts[column_counts > 1L]
  )
  
  if (length(missing_columns) > 0L) {
    stop(
      source_label,
      " is missing required column(s): ",
      paste(missing_columns, collapse = ", ")
    )
  }
  
  if (length(duplicated_columns) > 0L) {
    stop(
      source_label,
      " contains duplicated required column name(s): ",
      paste(duplicated_columns, collapse = ", ")
    )
  }
  
  invisible(TRUE)
}

normalize_iso3 <- function(x, source_label) {
  original <- x
  output <- toupper(trimws(as.character(x)))
  
  blank_input <- is.na(original) |
    trimws(as.character(original)) == ""
  
  output[blank_input] <- NA_character_
  
  if (anyNA(output)) {
    stop(
      source_label,
      " contains a missing or blank ISO3 value."
    )
  }
  
  output
}

coerce_numeric_strict <- function(
    x,
    field_name,
    source_label
) {
  text_value <- trimws(as.character(x))
  
  blank_input <- is.na(x) |
    text_value == ""
  
  output <- suppressWarnings(
    as.numeric(text_value)
  )
  
  invalid_input <- !blank_input &
    (
      is.na(output) |
        !is.finite(output)
    )
  
  if (any(invalid_input)) {
    invalid_examples <- unique(
      text_value[invalid_input]
    )
    
    stop(
      source_label,
      " contains a nonnumeric or nonfinite value in ",
      field_name,
      ". Example(s): ",
      paste(
        head(invalid_examples, 10L),
        collapse = " | "
      )
    )
  }
  
  output[blank_input] <- NA_real_
  
  output
}

coerce_integer_strict <- function(
    x,
    field_name,
    source_label
) {
  numeric_value <- coerce_numeric_strict(
    x,
    field_name,
    source_label
  )
  
  noninteger_input <- !is.na(numeric_value) &
    abs(
      numeric_value - round(numeric_value)
    ) > 1e-9
  
  if (any(noninteger_input)) {
    stop(
      source_label,
      " contains a noninteger value in ",
      field_name,
      "."
    )
  }
  
  as.integer(round(numeric_value))
}

validate_annual_input <- function(
    data,
    source_label,
    continuous_fields = character(),
    categorical_field = NULL
) {
  if (nrow(data) != expected_country_year_rows) {
    stop(
      source_label,
      " has ",
      nrow(data),
      " rows; expected ",
      expected_country_year_rows,
      "."
    )
  }
  
  duplicate_keys <- data %>%
    count(
      iso3,
      year,
      name = "n"
    ) %>%
    filter(n > 1L)
  
  if (nrow(duplicate_keys) > 0L) {
    print(
      duplicate_keys,
      width = Inf
    )
    
    stop(
      source_label,
      " contains duplicated ISO3-year keys."
    )
  }
  
  observed_keys <- data %>%
    select(
      iso3,
      year
    ) %>%
    distinct()
  
  missing_expected_keys <- dplyr::anti_join(
    expected_annual_keys,
    observed_keys,
    by = c("iso3", "year")
  )
  
  unexpected_observed_keys <- dplyr::anti_join(
    observed_keys,
    expected_annual_keys,
    by = c("iso3", "year")
  )
  
  if (
    nrow(missing_expected_keys) > 0L ||
    nrow(unexpected_observed_keys) > 0L
  ) {
    if (nrow(missing_expected_keys) > 0L) {
      cat(
        "\nExpected keys missing from ",
        source_label,
        ":\n",
        sep = ""
      )
      
      print(
        missing_expected_keys,
        width = Inf
      )
    }
    
    if (nrow(unexpected_observed_keys) > 0L) {
      cat(
        "\nUnexpected keys found in ",
        source_label,
        ":\n",
        sep = ""
      )
      
      print(
        unexpected_observed_keys,
        width = Inf
      )
    }
    
    stop(
      source_label,
      " does not contain exactly the frozen 20-country ",
      "2000-2022 key grid."
    )
  }
  
  if (length(continuous_fields) > 0L) {
    continuous_data <- data[
      continuous_fields
    ]
    
    if (anyNA(continuous_data)) {
      stop(
        source_label,
        " contains missing values in a frozen continuous variable."
      )
    }
    
    finite_fields <- vapply(
      continuous_data,
      function(x) {
        all(is.finite(x))
      },
      FUN.VALUE = logical(1),
      USE.NAMES = TRUE
    )
    
    if (any(!finite_fields)) {
      stop(
        source_label,
        " contains nonfinite values in: ",
        paste(
          names(finite_fields)[!finite_fields],
          collapse = ", "
        )
      )
    }
  }
  
  if (!is.null(categorical_field)) {
    category_values <- data[[categorical_field]]
    
    if (anyNA(category_values) || any(category_values == "")) {
      stop(
        source_label,
        " contains missing or blank values in ",
        categorical_field,
        "."
      )
    }
    
    unregistered_categories <- setdiff(
      unique(category_values),
      allowed_categories
    )
    
    if (length(unregistered_categories) > 0L) {
      stop(
        source_label,
        " contains unregistered category value(s): ",
        paste(
          sort(unregistered_categories),
          collapse = ", "
        )
      )
    }
  }
  
  invisible(TRUE)
}

# ------------------------------------------------------------
# 6. Read and select WDI annual output
# ------------------------------------------------------------

wdi_source_label <-
  "wdi_competing_traits_annual.csv"

wdi_raw <- read_csv_as_text(
  get_input_path("wdi")
)

assert_required_columns(
  wdi_raw,
  c(
    "iso3",
    "year",
    "broad_comm",
    "nonenergy_comm",
    "reserve_buffer"
  ),
  wdi_source_label
)

wdi_annual <- wdi_raw %>%
  transmute(
    iso3 = normalize_iso3(
      iso3,
      wdi_source_label
    ),
    
    year = coerce_integer_strict(
      year,
      "year",
      wdi_source_label
    ),
    
    broad_comm = coerce_numeric_strict(
      broad_comm,
      "broad_comm",
      wdi_source_label
    ),
    
    nonenergy_comm = coerce_numeric_strict(
      nonenergy_comm,
      "nonenergy_comm",
      wdi_source_label
    ),
    
    reserve_buffer = coerce_numeric_strict(
      reserve_buffer,
      "reserve_buffer",
      wdi_source_label
    )
  )

validate_annual_input(
  wdi_annual,
  wdi_source_label,
  continuous_fields = c(
    "broad_comm",
    "nonenergy_comm",
    "reserve_buffer"
  )
)

# ------------------------------------------------------------
# 7. Read and select KAOPEN annual output
# ------------------------------------------------------------

kaopen_source_label <- "kaopen_annual.csv"

kaopen_raw <- read_csv_as_text(
  get_input_path("kaopen")
)

assert_required_columns(
  kaopen_raw,
  c(
    "iso3",
    "year",
    "kaopen"
  ),
  kaopen_source_label
)

kaopen_annual <- kaopen_raw %>%
  transmute(
    iso3 = normalize_iso3(
      iso3,
      kaopen_source_label
    ),
    
    year = coerce_integer_strict(
      year,
      "year",
      kaopen_source_label
    ),
    
    kaopen = coerce_numeric_strict(
      kaopen,
      "kaopen",
      kaopen_source_label
    )
  )

validate_annual_input(
  kaopen_annual,
  kaopen_source_label,
  continuous_fields = "kaopen"
)

# ------------------------------------------------------------
# 8. Read and select EWN annual output
# ------------------------------------------------------------

nfa_source_label <- "nfa_gdp_annual.csv"

nfa_raw <- read_csv_as_text(
  get_input_path("nfa_gdp")
)

assert_required_columns(
  nfa_raw,
  c(
    "iso3",
    "year",
    "nfa_gdp"
  ),
  nfa_source_label
)

nfa_annual <- nfa_raw %>%
  transmute(
    iso3 = normalize_iso3(
      iso3,
      nfa_source_label
    ),
    
    year = coerce_integer_strict(
      year,
      "year",
      nfa_source_label
    ),
    
    nfa_gdp = coerce_numeric_strict(
      nfa_gdp,
      "nfa_gdp",
      nfa_source_label
    )
  )

validate_annual_input(
  nfa_annual,
  nfa_source_label,
  continuous_fields = "nfa_gdp"
)

# ------------------------------------------------------------
# 9. Read and select CMPF annual output
# ------------------------------------------------------------

mon_framework_source_label <-
  "mon_framework_annual.csv"

mon_framework_raw <- read_csv_as_text(
  get_input_path("mon_framework")
)

assert_required_columns(
  mon_framework_raw,
  c(
    "iso3",
    "year",
    "mon_framework_cat"
  ),
  mon_framework_source_label
)

mon_framework_annual <- mon_framework_raw %>%
  transmute(
    iso3 = normalize_iso3(
      iso3,
      mon_framework_source_label
    ),
    
    year = coerce_integer_strict(
      year,
      "year",
      mon_framework_source_label
    ),
    
    mon_framework_cat = trimws(
      as.character(mon_framework_cat)
    )
  )

mon_framework_annual$mon_framework_cat[
  is.na(mon_framework_raw$mon_framework_cat) |
    trimws(
      as.character(mon_framework_raw$mon_framework_cat)
    ) == ""
] <- NA_character_

validate_annual_input(
  mon_framework_annual,
  mon_framework_source_label,
  categorical_field = "mon_framework_cat"
)

if (!is.character(
  mon_framework_annual$mon_framework_cat
)) {
  stop(
    "mon_framework_cat is not character data after reading."
  )
}

# ------------------------------------------------------------
# 10. Verify that all four annual key sets are identical
#
# Compare sorted character vectors rather than data frames.
# ------------------------------------------------------------

make_annual_key_vector <- function(data) {
  sort(
    paste(
      data$iso3,
      data$year,
      sep = "::"
    )
  )
}

wdi_keys <- make_annual_key_vector(wdi_annual)
kaopen_keys <- make_annual_key_vector(kaopen_annual)
nfa_keys <- make_annual_key_vector(nfa_annual)
mon_framework_keys <- make_annual_key_vector(
  mon_framework_annual
)

if (!identical(wdi_keys, kaopen_keys)) {
  stop(
    "The WDI and KAOPEN annual key sets are not identical."
  )
}

if (!identical(wdi_keys, nfa_keys)) {
  stop(
    "The WDI and EWN annual key sets are not identical."
  )
}

if (!identical(wdi_keys, mon_framework_keys)) {
  stop(
    "The WDI and CMPF annual key sets are not identical."
  )
}

# ------------------------------------------------------------
# 11. Combine annual traits using explicit columns
# ------------------------------------------------------------

annual_traits <- wdi_annual %>%
  left_join(
    kaopen_annual,
    by = c("iso3", "year")
  ) %>%
  left_join(
    nfa_annual,
    by = c("iso3", "year")
  ) %>%
  left_join(
    mon_framework_annual,
    by = c("iso3", "year")
  ) %>%
  transmute(
    iso3,
    source_year = year,
    broad_comm,
    nonenergy_comm,
    reserve_buffer,
    kaopen,
    nfa_gdp,
    mon_framework_cat
  ) %>%
  arrange(
    iso3,
    source_year
  )

expected_annual_columns <- c(
  "iso3",
  "source_year",
  continuous_rivals,
  categorical_rival
)

if (!identical(
  names(annual_traits),
  expected_annual_columns
)) {
  stop(
    "The combined annual table does not have the frozen ",
    "explicit column schema."
  )
}

if (nrow(annual_traits) != expected_country_year_rows) {
  stop(
    "The combined annual table does not contain 460 rows."
  )
}

if (anyNA(annual_traits)) {
  stop(
    "The combined annual table contains a missing value."
  )
}

if (!is.character(
  annual_traits$mon_framework_cat
)) {
  stop(
    "mon_framework_cat ceased to be character data ",
    "during the annual merge."
  )
}

# ------------------------------------------------------------
# 12. Derive category expectations from annual input
#
# allowed_categories is the left-side skeleton, so zero-support
# categories remain explicit rows.
# ------------------------------------------------------------

annual_category_counts <- annual_traits %>%
  count(
    mon_framework_cat,
    name = "annual_rows"
  )

expected_category_counts <- tibble::tibble(
  mon_framework_cat = allowed_categories
) %>%
  left_join(
    annual_category_counts,
    by = "mon_framework_cat"
  ) %>%
  mutate(
    annual_rows = coalesce(
      annual_rows,
      0L
    ),
    
    expected_monthly_rows_for_category =
      annual_rows * 12L
  )

if (
  nrow(expected_category_counts) !=
  length(allowed_categories)
) {
  stop(
    "The expected category table does not retain all ",
    "four frozen categories."
  )
}

if (
  sum(
    expected_category_counts$
    expected_monthly_rows_for_category
  ) != expected_monthly_rows
) {
  stop(
    "Annual category counts multiplied by 12 do not sum ",
    "to the expected monthly row count."
  )
}

# ------------------------------------------------------------
# 13. Map annual source year y to 12 months of y+1
# ------------------------------------------------------------

n_annual_rows <- nrow(annual_traits)

expanded_row_index <- rep(
  seq_len(n_annual_rows),
  each = 12L
)

month_number <- rep(
  1L:12L,
  times = n_annual_rows
)

monthly_output <- annual_traits[
  expanded_row_index,
  ,
  drop = FALSE
]

monthly_output$month_number <- month_number

monthly_output <- monthly_output %>%
  mutate(
    date = as.Date(
      sprintf(
        "%04d-%02d-01",
        source_year + 1L,
        month_number
      )
    )
  ) %>%
  select(
    iso3,
    date,
    source_year,
    broad_comm,
    nonenergy_comm,
    reserve_buffer,
    kaopen,
    nfa_gdp,
    mon_framework_cat
  ) %>%
  arrange(
    iso3,
    date
  )

expected_monthly_columns <- c(
  "iso3",
  "date",
  "source_year",
  continuous_rivals,
  categorical_rival
)

if (!identical(
  names(monthly_output),
  expected_monthly_columns
)) {
  stop(
    "The monthly output does not have the frozen ",
    "explicit column schema."
  )
}

# ------------------------------------------------------------
# 14. Audit the annual-to-monthly mapping
# ------------------------------------------------------------

if (nrow(monthly_output) != expected_monthly_rows) {
  stop(
    "Monthly output has ",
    nrow(monthly_output),
    " rows; expected ",
    expected_monthly_rows,
    "."
  )
}

if (
  dplyr::n_distinct(monthly_output$iso3) !=
  length(target_iso3)
) {
  stop(
    "Monthly output does not contain exactly 20 countries."
  )
}

observed_months <- sort(
  unique(monthly_output$date)
)

if (!identical(
  observed_months,
  expected_months
)) {
  stop(
    "Monthly output does not contain exactly the frozen ",
    "2001-01 through 2023-12 window."
  )
}

duplicate_country_month_keys <- monthly_output %>%
  count(
    iso3,
    date,
    name = "n"
  ) %>%
  filter(n > 1L)

if (nrow(duplicate_country_month_keys) > 0L) {
  print(
    duplicate_country_month_keys,
    width = Inf
  )
  
  stop(
    "Monthly output contains duplicated ISO3-month keys."
  )
}

monthly_calendar_year <- as.integer(
  format(
    monthly_output$date,
    "%Y"
  )
)

monthly_calendar_month <- as.integer(
  format(
    monthly_output$date,
    "%m"
  )
)

annual_mapping_failures <- sum(
  monthly_calendar_year !=
    monthly_output$source_year + 1L
)

if (annual_mapping_failures > 0L) {
  stop(
    annual_mapping_failures,
    " monthly row(s) fail the frozen y to y+1 mapping."
  )
}

source_year_block_audit <- monthly_output %>%
  mutate(
    calendar_month = as.integer(
      format(
        date,
        "%m"
      )
    )
  ) %>%
  group_by(
    iso3,
    source_year
  ) %>%
  summarise(
    n_rows = n(),
    n_distinct_months = n_distinct(calendar_month),
    minimum_month = min(calendar_month),
    maximum_month = max(calendar_month),
    .groups = "drop"
  )

source_year_block_failures <- source_year_block_audit %>%
  filter(
    n_rows != 12L |
      n_distinct_months != 12L |
      minimum_month != 1L |
      maximum_month != 12L
  )

if (nrow(source_year_block_failures) > 0L) {
  print(
    source_year_block_failures,
    width = Inf
  )
  
  stop(
    "At least one ISO3-source_year block does not contain ",
    "exactly January through December."
  )
}

countries_per_month <- monthly_output %>%
  group_by(date) %>%
  summarise(
    n_countries = n_distinct(iso3),
    n_rows = n(),
    .groups = "drop"
  )

country_month_balance_failures <-
  countries_per_month %>%
  filter(
    n_countries != length(target_iso3) |
      n_rows != length(target_iso3)
  )

if (nrow(country_month_balance_failures) > 0L) {
  print(
    country_month_balance_failures,
    width = Inf
  )
  
  stop(
    "At least one month does not contain exactly one row ",
    "for each of the 20 countries."
  )
}

if (
  min(monthly_calendar_month) != 1L ||
  max(monthly_calendar_month) != 12L
) {
  stop(
    "Monthly output does not span calendar months 1 through 12."
  )
}

# ------------------------------------------------------------
# 15. Audit values, classes, and forbidden columns
# ------------------------------------------------------------

continuous_missing_counts <- vapply(
  monthly_output[continuous_rivals],
  function(x) {
    sum(is.na(x))
  },
  FUN.VALUE = integer(1),
  USE.NAMES = TRUE
)

continuous_nonfinite_counts <- vapply(
  monthly_output[continuous_rivals],
  function(x) {
    sum(!is.na(x) & !is.finite(x))
  },
  FUN.VALUE = integer(1),
  USE.NAMES = TRUE
)

if (any(continuous_missing_counts > 0L)) {
  stop(
    "At least one continuous rival contains missing values."
  )
}

if (any(continuous_nonfinite_counts > 0L)) {
  stop(
    "At least one continuous rival contains nonfinite values."
  )
}

missing_mon_framework_cat <- sum(
  is.na(monthly_output$mon_framework_cat) |
    monthly_output$mon_framework_cat == ""
)

if (missing_mon_framework_cat > 0L) {
  stop(
    "mon_framework_cat contains missing or blank values."
  )
}

unregistered_monthly_categories <- setdiff(
  unique(monthly_output$mon_framework_cat),
  allowed_categories
)

if (length(unregistered_monthly_categories) > 0L) {
  stop(
    "Monthly output contains unregistered category value(s): ",
    paste(
      sort(unregistered_monthly_categories),
      collapse = ", "
    )
  )
}

if (!is.character(
  monthly_output$mon_framework_cat
)) {
  stop(
    "mon_framework_cat is not character data in monthly output."
  )
}

forbidden_output_columns <- c(
  "fuel_share",
  "agri_share",
  "food_share",
  "mmtl_share",
  "reserves_xgld_usd",
  "gdp_current_usd",
  "oil_supply_shock",
  "oil_supply_shock_z",
  "energy_exposure_lag1y",
  "energy_exposure_lag1y_z"
)

present_forbidden_columns <- intersect(
  names(monthly_output),
  forbidden_output_columns
)

if (length(present_forbidden_columns) > 0L) {
  stop(
    "Forbidden column(s) entered the monthly output: ",
    paste(
      present_forbidden_columns,
      collapse = ", "
    )
  )
}

# ------------------------------------------------------------
# 16. Construct monthly category-support audit
# ------------------------------------------------------------

category_support_details <- lapply(
  allowed_categories,
  function(category_value) {
    category_rows <- monthly_output[
      monthly_output$mon_framework_cat == category_value,
      ,
      drop = FALSE
    ]
    
    if (nrow(category_rows) == 0L) {
      return(
        tibble::tibble(
          mon_framework_cat = category_value,
          n_countries_ever = 0L,
          country_list = "none",
          observed_monthly_rows = 0L,
          n_months_observed = 0L,
          first_month_observed = NA_character_,
          last_month_observed = NA_character_
        )
      )
    }
    
    category_countries <- sort(
      unique(category_rows$iso3)
    )
    
    tibble::tibble(
      mon_framework_cat = category_value,
      n_countries_ever = length(category_countries),
      country_list = paste(
        category_countries,
        collapse = " | "
      ),
      observed_monthly_rows = nrow(category_rows),
      n_months_observed = dplyr::n_distinct(
        category_rows$date
      ),
      first_month_observed = as.character(
        min(category_rows$date)
      ),
      last_month_observed = as.character(
        max(category_rows$date)
      )
    )
  }
)

category_support_output <- bind_rows(
  category_support_details
) %>%
  left_join(
    expected_category_counts,
    by = "mon_framework_cat"
  ) %>%
  select(
    mon_framework_cat,
    n_countries_ever,
    country_list,
    annual_rows,
    expected_monthly_rows_for_category,
    observed_monthly_rows,
    n_months_observed,
    first_month_observed,
    last_month_observed
  ) %>%
  mutate(
    count_check_passed =
      observed_monthly_rows ==
      expected_monthly_rows_for_category
  ) %>%
  arrange(
    match(
      mon_framework_cat,
      allowed_categories
    )
  )

category_count_failures <- category_support_output %>%
  filter(
    is.na(count_check_passed) |
      !count_check_passed
  )

if (nrow(category_count_failures) > 0L) {
  print(
    category_count_failures,
    width = Inf
  )
  
  stop(
    "At least one monthly category count does not equal ",
    "its annual count multiplied by 12."
  )
}

if (
  sum(
    category_support_output$
    observed_monthly_rows
  ) != expected_monthly_rows
) {
  stop(
    "Observed category counts do not sum to 5,520."
  )
}

category_support_text <- paste(
  paste0(
    category_support_output$mon_framework_cat,
    "=",
    category_support_output$observed_monthly_rows
  ),
  collapse = " | "
)

# ------------------------------------------------------------
# 17. Build audit output
# ------------------------------------------------------------

audit_output <- tibble::tibble(
  script =
    "R2_1_05_construct_competing_traits_monthly.R",
  
  construction_stage =
    paste(
      "Annual-to-monthly mapping of the six frozen R2.1",
      "competing characteristics only; no standardization,",
      "main-panel merge, dummy construction, or regression"
    ),
  
  upstream_input_directory =
    annual_input_directory,
  
  upstream_input_files =
    paste(
      input_registry$file_name,
      collapse = " | "
    ),
  
  upstream_hash_rule =
    paste(
      "All four upstream annual CSV files must match their",
      "frozen SHA-256 hashes before being read.",
      "After an upstream reconstruction, hashes must be",
      "rechecked and updated only after re-audit."
    ),
  
  upstream_sha256_checks_passed =
    all(input_registry$sha256_check_passed),
  
  upstream_source_hashes =
    source_hash_text,
  
  annual_key_validation_rule =
    paste(
      "Each annual input is compared with the frozen",
      "20-country 2000-2022 grid using bidirectional",
      "anti_join; data-frame attributes are not compared."
    ),
  
  annual_source_year_range =
    paste0(
      min(source_years),
      "-",
      max(source_years)
    ),
  
  monthly_model_window =
    "2001-01 through 2023-12",
  
  annual_mapping_rule =
    paste(
      "Each annual source-year y value is assigned to",
      "all 12 months of calendar year y+1"
    ),
  
  n_annual_rows =
    nrow(annual_traits),
  
  expected_annual_rows =
    expected_country_year_rows,
  
  n_monthly_rows =
    nrow(monthly_output),
  
  expected_monthly_rows =
    expected_monthly_rows,
  
  n_countries =
    dplyr::n_distinct(monthly_output$iso3),
  
  n_source_years =
    dplyr::n_distinct(monthly_output$source_year),
  
  n_months =
    dplyr::n_distinct(monthly_output$date),
  
  first_month =
    as.character(min(monthly_output$date)),
  
  last_month =
    as.character(max(monthly_output$date)),
  
  duplicate_iso3_month_rows =
    nrow(duplicate_country_month_keys),
  
  annual_mapping_failures =
    annual_mapping_failures,
  
  source_year_block_failures =
    nrow(source_year_block_failures),
  
  country_month_balance_failures =
    nrow(country_month_balance_failures),
  
  missing_broad_comm =
    continuous_missing_counts[["broad_comm"]],
  
  missing_nonenergy_comm =
    continuous_missing_counts[["nonenergy_comm"]],
  
  missing_reserve_buffer =
    continuous_missing_counts[["reserve_buffer"]],
  
  missing_kaopen =
    continuous_missing_counts[["kaopen"]],
  
  missing_nfa_gdp =
    continuous_missing_counts[["nfa_gdp"]],
  
  missing_mon_framework_cat =
    missing_mon_framework_cat,
  
  nonfinite_broad_comm =
    continuous_nonfinite_counts[["broad_comm"]],
  
  nonfinite_nonenergy_comm =
    continuous_nonfinite_counts[["nonenergy_comm"]],
  
  nonfinite_reserve_buffer =
    continuous_nonfinite_counts[["reserve_buffer"]],
  
  nonfinite_kaopen =
    continuous_nonfinite_counts[["kaopen"]],
  
  nonfinite_nfa_gdp =
    continuous_nonfinite_counts[["nfa_gdp"]],
  
  continuous_rivals =
    paste(
      continuous_rivals,
      collapse = " | "
    ),
  
  categorical_rival =
    categorical_rival,
  
  allowed_mon_framework_categories =
    paste(
      allowed_categories,
      collapse = " | "
    ),
  
  mon_framework_reference_category =
    reference_category,
  
  mon_framework_storage_class =
    class(
      monthly_output$mon_framework_cat
    )[1L],
  
  category_expectation_rule =
    paste(
      "The four-category skeleton is retained.",
      "For each category, expected monthly observations",
      "equal its annual input count multiplied by 12;",
      "no observed category total is hard-coded."
    ),
  
  monthly_category_support =
    category_support_text,
  
  category_count_failures =
    nrow(category_count_failures),
  
  explicit_output_columns =
    paste(
      expected_monthly_columns,
      collapse = " | "
    ),
  
  forbidden_output_columns_present =
    if (
      length(present_forbidden_columns) == 0L
    ) {
      "none"
    } else {
      paste(
        present_forbidden_columns,
        collapse = " | "
      )
    },
  
  project_standardization_status =
    paste(
      "Not performed in this script.",
      "The five continuous rivals remain in source units;",
      "mon_framework_cat is categorical and is not z-scored."
    ),
  
  forward_standardization_rule =
    paste(
      "oil_supply_shock_z and energy_exposure_lag1y_z retain",
      "their frozen 20-country main-panel scales on every",
      "matched support and are never re-standardized.",
      "Each continuous rival is standardized once using its",
      "own pre-specified h=0 matched-support mean and SD;",
      "that scale is held fixed for h=0 through h=12.",
      "The categorical rival is not standardized."
    ),
  
  dummy_encoding_status =
    paste(
      "Not performed in this script.",
      "The modeling stage must explicitly use",
      "inflation_targeting as the reference category and",
      "must not rely on alphabetical factor ordering."
    ),
  
  main_panel_merge_status =
    "Not performed in this script",
  
  regression_status =
    "Not performed in this script",
  
  gate_fields_interpretation =
    paste(
      "All hash checks, key-grid checks, mapping checks,",
      "missing-value checks, and category-count checks",
      "are pre-write gates."
    )
)

# ------------------------------------------------------------
# 18. Output paths
# ------------------------------------------------------------

monthly_output_file <- file.path(
  package_root,
  "data",
  "clean_data",
  "competing_traits_monthly.csv"
)

category_support_output_file <- file.path(
  package_root,
  "results",
  "tables",
  "competing_traits_monthly_category_support.csv"
)

audit_output_file <- file.path(
  package_root,
  "results",
  "tables",
  "competing_traits_monthly_audit.csv"
)

dir.create(
  dirname(monthly_output_file),
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  dirname(category_support_output_file),
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  dirname(audit_output_file),
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# 19. Write only after every check has passed
# ------------------------------------------------------------

readr::write_csv(
  monthly_output,
  monthly_output_file,
  na = ""
)

readr::write_csv(
  category_support_output,
  category_support_output_file,
  na = ""
)

readr::write_csv(
  audit_output,
  audit_output_file,
  na = ""
)

# ------------------------------------------------------------
# 20. Print audit results
# ------------------------------------------------------------

cat(
  "\n============================================================\n",
  "R2.1 competing traits monthly construction completed\n",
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
  "Category-support output: ",
  category_support_output_file,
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
  "\nMonthly category support:\n"
)

print(
  category_support_output,
  width = Inf
)

cat(
  "\nMonthly continuous-variable summaries:\n"
)

print(
  monthly_output %>%
    summarise(
      across(
        all_of(continuous_rivals),
        list(
          mean = mean,
          sd = sd,
          min = min,
          max = max
        )
      )
    ),
  width = Inf
)