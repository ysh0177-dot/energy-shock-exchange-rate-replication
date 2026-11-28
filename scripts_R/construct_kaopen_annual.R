# ============================================================
# R2_1_02_construct_kaopen_annual.R
#
# Construct the annual R2.1 financial-openness variable:
#   kaopen = author-published Chinn-Ito field ka_open
#
# Important distinction:
# - Source column "kaopen"  = original Chinn-Ito index
# - Source column "ka_open" = author-published index normalized
#                             to the range [0, 1]
#
# The frozen R2.1 source field is ka_open.
#
# This script:
# - reads the original XLS file without modifying it;
# - verifies the frozen XLS and README SHA-256 hashes;
# - extracts the frozen 20 countries for 2000–2022;
# - records the affine consistency between kaopen and ka_open;
# - does not calculate the project-specific z-score;
# - does not apply the y -> y+1 monthly mapping;
# - does not merge the main panel;
# - does not run regressions.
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

script_rel <- "scripts_R/construct_kaopen_annual.R"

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
# 3. Frozen sample and years
# ------------------------------------------------------------

target_iso3 <- c(
  "AUS", "BRA", "CAN", "CHL", "COL",
  "GBR", "IDN", "IND", "JPN", "KAZ",
  "KOR", "MEX", "NOR", "NZL", "PER",
  "PHL", "POL", "THA", "TUR", "ZAF"
)

target_years <- 2000:2022

expected_country_year_rows <-
  length(target_iso3) *
  length(target_years)

if (expected_country_year_rows != 460L) {
  stop(
    "Internal error: expected country-year count is not 460."
  )
}

# ------------------------------------------------------------
# 4. Frozen source files and SHA-256 hashes
# ------------------------------------------------------------

source_registry <- tibble::tribble(
  ~source_role,
  ~file_name,
  ~expected_sha256,
  
  "data_workbook",
  "kaopen_2023.xls",
  "f8001e50f44ddc0b61a39bae66813e22e2f5c6ef9ecd56f6792db649912b7367",
  
  "source_documentation",
  "Readme_kaopen2023.pdf",
  "2152f7df72512e41156d9d3cedf79ae828db2162b791281448c7e74d03448e67"
)

all_data_files <- list.files(
  file.path(package_root, "data", "raw_data"),
  recursive = TRUE,
  full.names = TRUE,
  all.files = FALSE
)

locate_exact_original <- function(file_name) {
  matches <- all_data_files[
    basename(all_data_files) == file_name
  ]
  
  if (length(matches) == 0L) {
    stop(
      "Original input file not found under data/raw_data: ",
      file_name
    )
  }
  
  if (length(matches) > 1L) {
    stop(
      "More than one copy of the original input was found: ",
      file_name,
      "\nMatches:\n",
      paste(matches, collapse = "\n")
    )
  }
  
  normalizePath(
    matches,
    winslash = "/",
    mustWork = TRUE
  )
}

source_registry <- source_registry %>%
  mutate(
    file_path = vapply(
      file_name,
      locate_exact_original,
      FUN.VALUE = character(1),
      USE.NAMES = FALSE
    ),
    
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
    )
  )

hash_failures <- source_registry %>%
  filter(
    observed_sha256 !=
      tolower(expected_sha256)
  )

if (nrow(hash_failures) > 0L) {
  print(
    hash_failures %>%
      select(
        file_name,
        expected_sha256,
        observed_sha256
      )
  )
  
  stop(
    "At least one frozen Chinn-Ito source file ",
    "failed the SHA-256 check."
  )
}

cat(
  "The Chinn-Ito workbook and README passed ",
  "the frozen SHA-256 checks.\n",
  sep = ""
)

workbook_path <- source_registry %>%
  filter(
    source_role == "data_workbook"
  ) %>%
  pull(file_path)

if (length(workbook_path) != 1L) {
  stop(
    "Internal error: a unique Chinn-Ito workbook ",
    "was not resolved."
  )
}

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

observed_sheets <- readxl::excel_sheets(
  workbook_path
)

if (length(observed_sheets) != 1L) {
  stop(
    "Expected exactly one sheet in kaopen_2023.xls. ",
    "Observed: ",
    if (length(observed_sheets) == 0L) {
      "<none>"
    } else {
      paste(
        observed_sheets,
        collapse = " | "
      )
    }
  )
}

sheet_name <- observed_sheets[1L]

kaopen_raw <- readxl::read_excel(
  workbook_path,
  sheet = sheet_name,
  col_types = "text",
  .name_repair = "minimal"
)

required_columns <- c(
  "cn",
  "ccode",
  "country_name",
  "year",
  "kaopen",
  "ka_open"
)

missing_columns <- setdiff(
  required_columns,
  names(kaopen_raw)
)

if (length(missing_columns) > 0L) {
  stop(
    "Missing required columns in kaopen_2023.xls: ",
    paste(
      missing_columns,
      collapse = ", "
    )
  )
}

duplicate_column_names <- names(kaopen_raw)[
  duplicated(names(kaopen_raw))
]

if (length(duplicate_column_names) > 0L) {
  stop(
    "Duplicate column names found in kaopen_2023.xls: ",
    paste(
      unique(duplicate_column_names),
      collapse = ", "
    )
  )
}

# ------------------------------------------------------------
# 7. Restrict conversion to the frozen countries
# ------------------------------------------------------------

# Only the target countries enter strict year and value
# conversion. Unused countries cannot stop the script because
# of irrelevant formatting or annotation differences.

kaopen_target_raw <- kaopen_raw %>%
  mutate(
    ccode = trimws(
      as.character(ccode)
    )
  ) %>%
  filter(
    ccode %in% target_iso3
  ) %>%
  mutate(
    year_numeric = coerce_numeric_strict(
      year,
      "year"
    )
  )

noninteger_target_years <- kaopen_target_raw %>%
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
        ccode,
        country_name,
        year,
        year_numeric
      )
  )
  
  stop(
    "Non-integer years were found within the frozen target window."
  )
}

kaopen_selected <- kaopen_target_raw %>%
  filter(
    !is.na(year_numeric),
    year_numeric %in% target_years
  ) %>%
  mutate(
    year = as.integer(
      year_numeric
    ),
    
    kaopen_value = coerce_numeric_strict(
      ka_open,
      "ka_open"
    ),
    
    kaopen_raw_index_value =
      coerce_numeric_strict(
        kaopen,
        "kaopen"
      )
  ) %>%
  transmute(
    iso3 = ccode,
    year,
    kaopen = kaopen_value,
    kaopen_raw_index =
      kaopen_raw_index_value
  ) %>%
  arrange(
    iso3,
    year
  )

# ------------------------------------------------------------
# 8. Frozen coverage and key checks
# ------------------------------------------------------------

missing_countries <- setdiff(
  target_iso3,
  unique(kaopen_selected$iso3)
)

if (length(missing_countries) > 0L) {
  stop(
    "Missing target countries in the Chinn-Ito source: ",
    paste(
      missing_countries,
      collapse = ", "
    )
  )
}

unexpected_countries <- setdiff(
  unique(kaopen_selected$iso3),
  target_iso3
)

if (length(unexpected_countries) > 0L) {
  stop(
    "Unexpected countries were retained: ",
    paste(
      unexpected_countries,
      collapse = ", "
    )
  )
}

if (nrow(kaopen_selected) != expected_country_year_rows) {
  stop(
    "Expected ",
    expected_country_year_rows,
    " country-year rows, but found ",
    nrow(kaopen_selected),
    "."
  )
}

duplicate_keys <- kaopen_selected %>%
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
    "Duplicate or non-unique iso3-year keys ",
    "were found in the selected Chinn-Ito data."
  )
}

country_coverage <- kaopen_selected %>%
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
    "At least one target country does not have ",
    "exactly 23 annual rows."
  )
}

year_coverage <- kaopen_selected %>%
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
    "At least one target year does not contain ",
    "exactly 20 countries."
  )
}

if (anyNA(kaopen_selected$kaopen)) {
  missing_kaopen <- kaopen_selected %>%
    filter(
      is.na(kaopen)
    )
  
  print(missing_kaopen)
  
  stop(
    "Unexpected missing ka_open values were found. ",
    "The frozen 20-country 2000-2022 input is expected ",
    "to be complete. No missing values were filled."
  )
}

if (
  any(
    !is.finite(
      kaopen_selected$kaopen
    )
  )
) {
  stop(
    "Non-finite values were found in ka_open."
  )
}

# The author-published ka_open field is normalized to [0, 1].
# The 1e-6 tolerance accommodates the approximately 1e-8
# precision of the published file.
# This is a source-integrity check, not a sample-selection rule.

range_tolerance <- 1e-6

outside_unit_interval <- kaopen_selected %>%
  filter(
    kaopen < 0 - range_tolerance |
      kaopen > 1 + range_tolerance
  )

if (nrow(outside_unit_interval) > 0L) {
  print(outside_unit_interval)
  
  stop(
    "ka_open falls outside its documented [0, 1] range ",
    "by more than the allowed tolerance for at least ",
    "one country-year."
  )
}

# ------------------------------------------------------------
# 9. Descriptive affine consistency audit
# ------------------------------------------------------------

# This check records the numerical relationship between the
# source columns kaopen and ka_open. It does not determine which
# field is used: ka_open was frozen before this calculation.
# It is not a regression result and is not used to modify the
# R2.1 specification.

affine_data <- kaopen_selected %>%
  filter(
    !is.na(kaopen),
    is.finite(kaopen),
    !is.na(kaopen_raw_index),
    is.finite(kaopen_raw_index)
  )

affine_n_complete <- nrow(
  affine_data
)

if (
  affine_n_complete >= 2L &&
  stats::sd(
    affine_data$kaopen_raw_index
  ) > 0
) {
  affine_model <- stats::lm(
    kaopen ~ kaopen_raw_index,
    data = affine_data
  )
  
  affine_intercept <- unname(
    stats::coef(affine_model)[1L]
  )
  
  affine_slope <- unname(
    stats::coef(affine_model)[2L]
  )
  
  affine_residual_max <- max(
    abs(
      stats::residuals(
        affine_model
      )
    )
  )
} else {
  affine_intercept <- NA_real_
  affine_slope <- NA_real_
  affine_residual_max <- NA_real_
}

# ------------------------------------------------------------
# 10. Final annual output
# ------------------------------------------------------------

annual_output <- kaopen_selected %>%
  select(
    iso3,
    year,
    kaopen
  ) %>%
  arrange(
    iso3,
    year
  )

forbidden_columns <- c(
  "kaopen_z",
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
    "This script must not standardize or monthly-expand kaopen."
  )
}

# ------------------------------------------------------------
# 11. Audit table
# ------------------------------------------------------------

source_hash_text <- paste(
  paste0(
    source_registry$file_name,
    "=",
    source_registry$observed_sha256
  ),
  collapse = " | "
)

audit_output <- tibble::tibble(
  script =
    "R2_1_02_construct_kaopen_annual.R",
  
  construction_stage =
    paste(
      "Annual extraction only;",
      "no project-specific z-score, monthly mapping,",
      "panel merge, or regression"
    ),
  
  source_workbook =
    basename(workbook_path),
  
  source_sheet =
    sheet_name,
  
  source_iso3_column =
    "ccode",
  
  source_year_column =
    "year",
  
  source_value_column =
    "ka_open",
  
  unused_source_index_column =
    "kaopen",
  
  reporting_label =
    "Normalized Chinn-Ito index (source field: ka_open)",
  
  source_value_definition =
    paste(
      "Author-published Chinn-Ito index",
      "normalized to the range [0, 1]"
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
  
  total_missing_kaopen =
    sum(
      is.na(
        annual_output$kaopen
      )
    ),
  
  kaopen_min =
    min(
      annual_output$kaopen
    ),
  
  kaopen_max =
    max(
      annual_output$kaopen
    ),
  
  source_range_tolerance =
    range_tolerance,
  
  source_range_gate_passed =
    TRUE,
  
  source_range_gate_interpretation =
    paste(
      "Pre-write source-integrity gate:",
      "the script aborts if ka_open falls below 0 or above 1",
      "by more than the recorded tolerance.",
      "The tolerance accommodates the published file's",
      "approximately 1e-8 numerical precision."
    ),
  
  affine_n_complete =
    affine_n_complete,
  
  affine_intercept_ka_open_on_kaopen =
    affine_intercept,
  
  affine_slope_ka_open_on_kaopen =
    affine_slope,
  
  affine_residual_max =
    affine_residual_max,
  
  affine_check_interpretation =
    paste(
      "Descriptive source-column consistency check only.",
      "A small residual records that ka_open is approximately",
      "an affine transformation of kaopen in the frozen sample;",
      "the check did not determine the selected source field."
    ),
  
  missing_value_rule =
    paste(
      "The frozen 20-country input is expected to be complete",
      "for 2000-2022.",
      "The script aborts if ka_open is missing;",
      "no interpolation, extrapolation, or zero filling is performed."
    ),
  
  annual_mapping_status =
    paste(
      "Not performed in this script;",
      "the frozen annual y to y+1 monthly mapping is deferred."
    ),
  
  project_standardization_status =
    paste(
      "Not performed in this script;",
      "the frozen project-specific pooled z-score is deferred."
    ),
  
  sha256_checks_passed =
    TRUE,
  
  gate_fields_interpretation =
    paste(
      "All *_passed flags and the missing/duplicate counts are",
      "pre-write gates: the script aborts on failure, so any saved",
      "audit file necessarily records the passing values."
    ),
  
  source_hashes =
    source_hash_text
)

# ------------------------------------------------------------
# 12. Save paths
# ------------------------------------------------------------

annual_output_file <- file.path(
  package_root,
  "data",
  "clean_data",
  "kaopen_annual.csv"
)

audit_output_file <- file.path(
  package_root,
  "results",
  "tables",
  "kaopen_annual_audit.csv"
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
# 13. Write only after every check has passed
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
# 14. Print results
# ------------------------------------------------------------

cat(
  "\n============================================================\n",
  "R2.1 annual kaopen construction completed\n",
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
  "\nkaopen summary:\n"
)

print(
  annual_output %>%
    summarise(
      mean = mean(kaopen),
      sd = sd(kaopen),
      min = min(kaopen),
      max = max(kaopen)
    ),
  width = Inf
)