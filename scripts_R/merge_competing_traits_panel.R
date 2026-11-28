# ============================================================
# R2_1_06_merge_competing_traits_panel.R
#
# Merge the audited monthly R2.1 competing characteristics into
# the frozen 20-country main panel.
#
# Join rule:
# - panel_monthly_main_20c.csv is always the LEFT table;
# - the full 6,220-row main panel is retained;
# - competing traits match the 5,520 model_ready_main == 1 rows;
# - rows outside the frozen model window remain present and have
#   missing values only in the newly added trait fields.
#
# This script:
# - verifies both frozen SHA-256 hashes before reading;
# - does not use any legacy check-summary file;
# - verifies model_ready_main == 1 corresponds exactly to
#   2001-01 through 2023-12;
# - verifies exact one-to-one key support before merging;
# - verifies every original main-panel column remains unchanged;
# - verifies every added trait column equals its source column;
# - writes a new merged panel and formal merge audit;
# - does not overwrite the original main panel;
# - does not standardize;
# - does not generate interactions or dummy variables;
# - does not run regressions.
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

script_rel <- "scripts_R/merge_competing_traits_panel.R"

canonical_script <- normalizePath(
  file.path(package_root, script_rel),
  winslash = "/",
  mustWork = TRUE
)

if (!identical(launch_script, canonical_script)) {
  stop("Launch file does not match canonical path.", call. = FALSE)
}

project_root <- package_root
cat(
  "Project root: ",
  project_root,
  "\n",
  sep = ""
)

# ------------------------------------------------------------
# 3. Frozen sample and model window
# ------------------------------------------------------------

target_iso3 <- c(
  "AUS", "BRA", "CAN", "CHL", "COL",
  "GBR", "IDN", "IND", "JPN", "KAZ",
  "KOR", "MEX", "NOR", "NZL", "PER",
  "PHL", "POL", "THA", "TUR", "ZAF"
)

model_window_start <- as.Date("2001-01-01")
model_window_end <- as.Date("2023-12-01")

expected_model_months <- seq.Date(
  from = model_window_start,
  to = model_window_end,
  by = "month"
)

expected_model_rows <-
  length(target_iso3) * length(expected_model_months)

expected_main_full_rows <- 6220L

if (length(expected_model_months) != 276L) {
  stop(
    "Internal error: frozen model window is not 276 months."
  )
}

if (expected_model_rows != 5520L) {
  stop(
    "Internal error: frozen model sample is not 5,520 rows."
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

added_trait_columns <- c(
  "source_year",
  continuous_rivals,
  categorical_rival
)

allowed_categories <- c(
  "exchange_rate_anchor",
  "monetary_aggregate_target",
  "inflation_targeting",
  "other"
)

reference_category <- "inflation_targeting"

# ------------------------------------------------------------
# 4. Frozen input paths and SHA-256 hashes
# ------------------------------------------------------------

main_panel_path <- file.path(
  project_root,
  "data",
  "model_data",
  "panel_monthly_main_20c.csv"
)

traits_path <- file.path(
  project_root,
  "data",
  "clean_data",
  "competing_traits_monthly.csv"
)

input_registry <- tibble::tibble(
  input_name = c(
    "frozen_main_panel",
    "r2_1_monthly_competing_traits"
  ),
  
  file_name = c(
    "panel_monthly_main_20c.csv",
    "competing_traits_monthly.csv"
  ),
  
  file_path = c(
    main_panel_path,
    traits_path
  ),
  
  expected_sha256 = c(
    "63e4f97da912ca67e3e44f2312c3c7372baf4c054fb209c8203af72455dde68e",
    "72bde9dc8188e4f179b4fd8dfd9da58720dafc15b3f2196bf23fb26b4e6ddb76"
  )
)

missing_inputs <- input_registry %>%
  filter(!file.exists(file_path))

if (nrow(missing_inputs) > 0L) {
  stop(
    "Required input file(s) not found:\n",
    paste(
      missing_inputs$file_path,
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
  )

if (nrow(hash_failures) > 0L) {
  print(
    hash_failures,
    width = Inf
  )
  
  stop(
    "At least one merge input failed its frozen SHA-256 check."
  )
}

main_panel_path <- input_registry %>%
  filter(input_name == "frozen_main_panel") %>%
  pull(file_path)

traits_path <- input_registry %>%
  filter(
    input_name == "r2_1_monthly_competing_traits"
  ) %>%
  pull(file_path)

source_hash_text <- paste(
  paste0(
    input_registry$file_name,
    "=",
    input_registry$observed_sha256
  ),
  collapse = " | "
)

# ------------------------------------------------------------
# 5. Structural helper
# ------------------------------------------------------------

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

# ------------------------------------------------------------
# 6. Read the full main panel
# ------------------------------------------------------------

main_panel <- readr::read_csv(
  main_panel_path,
  col_types = readr::cols(
    date = readr::col_date(format = "%Y-%m-%d"),
    iso3 = readr::col_character(),
    model_ready_main = readr::col_integer()
  ),
  show_col_types = FALSE,
  name_repair = "minimal",
  progress = FALSE
)

main_parse_problems <- readr::problems(main_panel)

if (nrow(main_parse_problems) > 0L) {
  print(
    slice_head(main_parse_problems, n = 20L),
    width = Inf
  )
  
  stop(
    "The frozen main panel contains parsing problems."
  )
}

required_main_columns <- c(
  "iso3",
  "date",
  "model_ready_main",
  "oil_supply_shock_z",
  "energy_exposure_lag1y_z"
)

assert_required_columns(
  main_panel,
  required_main_columns,
  "panel_monthly_main_20c.csv"
)

if (nrow(main_panel) != expected_main_full_rows) {
  stop(
    "The frozen main panel contains ",
    nrow(main_panel),
    " rows; expected ",
    expected_main_full_rows,
    "."
  )
}

if (
  anyNA(main_panel$iso3) ||
  any(main_panel$iso3 == "")
) {
  stop(
    "The frozen main panel contains a missing or blank ISO3."
  )
}

if (anyNA(main_panel$date)) {
  stop(
    "The frozen main-panel date failed to parse as YYYY-MM-DD."
  )
}

if (anyNA(main_panel$model_ready_main)) {
  stop(
    "model_ready_main contains a missing or unparsed value."
  )
}

if (!all(
  main_panel$model_ready_main %in% c(0L, 1L)
)) {
  stop(
    "model_ready_main contains a value other than 0 or 1."
  )
}

if (!setequal(
  unique(main_panel$iso3),
  target_iso3
)) {
  stop(
    "The frozen main panel does not contain exactly ",
    "the frozen 20 ISO3 codes."
  )
}

if (any(format(main_panel$date, "%d") != "01")) {
  stop(
    "At least one main-panel date is not the first day ",
    "of its calendar month."
  )
}

main_duplicate_keys <- main_panel %>%
  count(
    iso3,
    date,
    name = "n"
  ) %>%
  filter(n > 1L)

if (nrow(main_duplicate_keys) > 0L) {
  print(
    slice_head(main_duplicate_keys, n = 20L),
    width = Inf
  )
  
  stop(
    "The frozen main panel contains duplicated ISO3-date keys."
  )
}

conflicting_main_columns <- intersect(
  names(main_panel),
  added_trait_columns
)

if (length(conflicting_main_columns) > 0L) {
  stop(
    "The main panel already contains proposed trait column(s): ",
    paste(
      conflicting_main_columns,
      collapse = ", "
    )
  )
}

# ------------------------------------------------------------
# 7. Validate model_ready_main and the frozen date window
# ------------------------------------------------------------

main_ready_keys <- main_panel %>%
  filter(model_ready_main == 1L) %>%
  select(
    iso3,
    date
  )

main_window_keys <- main_panel %>%
  filter(
    date >= model_window_start,
    date <= model_window_end
  ) %>%
  select(
    iso3,
    date
  )

window_not_model_ready <- anti_join(
  main_window_keys,
  main_ready_keys,
  by = c("iso3", "date")
)

model_ready_outside_window <- anti_join(
  main_ready_keys,
  main_window_keys,
  by = c("iso3", "date")
)

if (nrow(main_ready_keys) != expected_model_rows) {
  stop(
    "model_ready_main == 1 contains ",
    nrow(main_ready_keys),
    " rows; expected 5,520."
  )
}

if (nrow(main_window_keys) != expected_model_rows) {
  stop(
    "The frozen date window contains ",
    nrow(main_window_keys),
    " rows; expected 5,520."
  )
}

if (
  nrow(window_not_model_ready) > 0L ||
  nrow(model_ready_outside_window) > 0L
) {
  if (nrow(window_not_model_ready) > 0L) {
    cat(
      "\nDate-window keys not marked model-ready:\n"
    )
    
    print(
      slice_head(window_not_model_ready, n = 20L),
      width = Inf
    )
  }
  
  if (nrow(model_ready_outside_window) > 0L) {
    cat(
      "\nModel-ready keys outside the frozen window:\n"
    )
    
    print(
      slice_head(model_ready_outside_window, n = 20L),
      width = Inf
    )
  }
  
  stop(
    "model_ready_main == 1 is not identical to the frozen ",
    "2001-01 through 2023-12 date window."
  )
}

if (
  n_distinct(main_ready_keys$iso3) !=
  length(target_iso3)
) {
  stop(
    "The model-ready sample does not contain 20 countries."
  )
}

if (
  n_distinct(main_ready_keys$date) !=
  length(expected_model_months)
) {
  stop(
    "The model-ready sample does not contain 276 months."
  )
}

main_ready_core_audit <- main_panel %>%
  filter(model_ready_main == 1L) %>%
  summarise(
    missing_or_nonfinite_oil_supply_shock_z =
      sum(
        is.na(oil_supply_shock_z) |
          !is.finite(oil_supply_shock_z)
      ),
    
    missing_or_nonfinite_energy_exposure_lag1y_z =
      sum(
        is.na(energy_exposure_lag1y_z) |
          !is.finite(energy_exposure_lag1y_z)
      )
  )

missing_frozen_shock <-
  main_ready_core_audit$
  missing_or_nonfinite_oil_supply_shock_z

missing_frozen_exposure <-
  main_ready_core_audit$
  missing_or_nonfinite_energy_exposure_lag1y_z

if (
  missing_frozen_shock > 0L ||
  missing_frozen_exposure > 0L
) {
  stop(
    "The model-ready sample contains a missing or nonfinite ",
    "frozen shock/exposure value."
  )
}

# ------------------------------------------------------------
# 8. Read and validate the monthly competing traits
# ------------------------------------------------------------

traits <- readr::read_csv(
  traits_path,
  col_types = readr::cols(
    iso3 = readr::col_character(),
    date = readr::col_date(format = "%Y-%m-%d"),
    source_year = readr::col_integer(),
    broad_comm = readr::col_double(),
    nonenergy_comm = readr::col_double(),
    reserve_buffer = readr::col_double(),
    kaopen = readr::col_double(),
    nfa_gdp = readr::col_double(),
    mon_framework_cat = readr::col_character()
  ),
  show_col_types = FALSE,
  name_repair = "minimal",
  progress = FALSE
)

traits_parse_problems <- readr::problems(traits)

if (nrow(traits_parse_problems) > 0L) {
  print(
    slice_head(traits_parse_problems, n = 20L),
    width = Inf
  )
  
  stop(
    "The monthly competing-traits file contains parsing problems."
  )
}

required_trait_columns <- c(
  "iso3",
  "date",
  added_trait_columns
)

assert_required_columns(
  traits,
  required_trait_columns,
  "competing_traits_monthly.csv"
)

if (!identical(
  names(traits),
  required_trait_columns
)) {
  stop(
    "The competing-traits file does not have the frozen ",
    "explicit column schema."
  )
}

if (nrow(traits) != expected_model_rows) {
  stop(
    "The competing-traits file contains ",
    nrow(traits),
    " rows; expected 5,520."
  )
}

if (anyNA(traits)) {
  stop(
    "The competing-traits file contains a missing value."
  )
}

if (!is.character(traits$mon_framework_cat)) {
  stop(
    "mon_framework_cat is not stored as character data."
  )
}

if (
  any(traits$iso3 == "") ||
  any(format(traits$date, "%d") != "01")
) {
  stop(
    "The competing-traits file contains a blank ISO3 or ",
    "a non-month-start date."
  )
}

if (!setequal(
  unique(traits$iso3),
  target_iso3
)) {
  stop(
    "The competing-traits file does not contain exactly ",
    "the frozen 20 ISO3 codes."
  )
}

if (!identical(
  sort(unique(traits$date)),
  expected_model_months
)) {
  stop(
    "The competing-traits file does not contain exactly ",
    "the frozen 2001-01 through 2023-12 monthly window."
  )
}

traits_duplicate_keys <- traits %>%
  count(
    iso3,
    date,
    name = "n"
  ) %>%
  filter(n > 1L)

if (nrow(traits_duplicate_keys) > 0L) {
  print(
    slice_head(traits_duplicate_keys, n = 20L),
    width = Inf
  )
  
  stop(
    "The competing-traits file contains duplicated keys."
  )
}

continuous_nonfinite_counts <- vapply(
  traits[continuous_rivals],
  function(x) {
    sum(!is.finite(x))
  },
  FUN.VALUE = integer(1),
  USE.NAMES = TRUE
)

if (any(continuous_nonfinite_counts > 0L)) {
  stop(
    "The competing-traits file contains nonfinite values in: ",
    paste(
      names(
        continuous_nonfinite_counts[
          continuous_nonfinite_counts > 0L
        ]
      ),
      collapse = ", "
    )
  )
}

unregistered_categories <- setdiff(
  unique(traits$mon_framework_cat),
  allowed_categories
)

if (length(unregistered_categories) > 0L) {
  stop(
    "The competing-traits file contains unregistered ",
    "monetary-framework category value(s): ",
    paste(
      sort(unregistered_categories),
      collapse = ", "
    )
  )
}

traits_mapping_failures <- sum(
  as.integer(format(traits$date, "%Y")) !=
    traits$source_year + 1L
)

if (traits_mapping_failures > 0L) {
  stop(
    traits_mapping_failures,
    " competing-trait row(s) fail the frozen y to y+1 mapping."
  )
}

# ------------------------------------------------------------
# 9. Verify exact model-ready key support
# ------------------------------------------------------------

trait_keys <- traits %>%
  select(
    iso3,
    date
  )

main_keys_missing_from_traits <- anti_join(
  main_ready_keys,
  trait_keys,
  by = c("iso3", "date")
)

extra_trait_keys <- anti_join(
  trait_keys,
  main_ready_keys,
  by = c("iso3", "date")
)

if (
  nrow(main_keys_missing_from_traits) > 0L ||
  nrow(extra_trait_keys) > 0L
) {
  if (nrow(main_keys_missing_from_traits) > 0L) {
    cat(
      "\nMain-panel model-ready keys missing from traits:\n"
    )
    
    print(
      slice_head(
        main_keys_missing_from_traits,
        n = 20L
      ),
      width = Inf
    )
  }
  
  if (nrow(extra_trait_keys) > 0L) {
    cat(
      "\nTraits keys absent from the model-ready sample:\n"
    )
    
    print(
      slice_head(
        extra_trait_keys,
        n = 20L
      ),
      width = Inf
    )
  }
  
  stop(
    "The main model-ready sample and competing-traits file ",
    "do not have exact key support."
  )
}

# ------------------------------------------------------------
# 10. LEFT JOIN: full main panel remains the left table
# ------------------------------------------------------------

original_main_columns <- names(main_panel)

main_panel_with_row_id <- main_panel %>%
  mutate(
    .main_row_id = row_number()
  )

merged_with_row_id <- main_panel_with_row_id %>%
  left_join(
    traits,
    by = c("iso3", "date")
  )

if (nrow(merged_with_row_id) != nrow(main_panel)) {
  stop(
    "The left join changed the number of main-panel rows."
  )
}

if (!identical(
  merged_with_row_id$.main_row_id,
  seq_len(nrow(main_panel))
)) {
  stop(
    "The left join changed the original main-panel row order."
  )
}

merged_panel <- merged_with_row_id %>%
  select(
    all_of(original_main_columns),
    all_of(added_trait_columns)
  )

expected_merged_columns <- c(
  original_main_columns,
  added_trait_columns
)

if (!identical(
  names(merged_panel),
  expected_merged_columns
)) {
  stop(
    "The merged panel does not have the expected column schema."
  )
}

# ------------------------------------------------------------
# 11. Verify every original main-panel field is unchanged
# ------------------------------------------------------------

original_column_checks <- vapply(
  original_main_columns,
  function(column_name) {
    identical(
      main_panel[[column_name]],
      merged_panel[[column_name]]
    )
  },
  FUN.VALUE = logical(1),
  USE.NAMES = TRUE
)

changed_original_columns <- names(
  original_column_checks[
    !original_column_checks
  ]
)

if (length(changed_original_columns) > 0L) {
  stop(
    "The merge altered original main-panel column(s): ",
    paste(
      changed_original_columns,
      collapse = ", "
    )
  )
}

# ------------------------------------------------------------
# 12. Verify matched and unmatched trait values
# ------------------------------------------------------------

merged_ready <- merged_panel %>%
  filter(model_ready_main == 1L)

merged_outside_ready <- merged_panel %>%
  filter(model_ready_main == 0L)

# Compare each added column separately. Vector-level identical()
# avoids false failures from readr/tibble table attributes.
merged_trait_values <- merged_ready %>%
  arrange(
    iso3,
    date
  ) %>%
  select(
    all_of(added_trait_columns)
  )

source_trait_values <- traits %>%
  arrange(
    iso3,
    date
  ) %>%
  select(
    all_of(added_trait_columns)
  )

added_trait_value_checks <- vapply(
  added_trait_columns,
  function(column_name) {
    identical(
      merged_trait_values[[column_name]],
      source_trait_values[[column_name]]
    )
  },
  FUN.VALUE = logical(1),
  USE.NAMES = TRUE
)

added_trait_values_unchanged <- all(
  added_trait_value_checks
)

if (!added_trait_values_unchanged) {
  stop(
    "The merged model-ready trait values differ from the source ",
    "competing-traits values in column(s): ",
    paste(
      names(
        added_trait_value_checks[
          !added_trait_value_checks
        ]
      ),
      collapse = ", "
    )
  )
}

ready_missing_counts <- vapply(
  merged_ready[added_trait_columns],
  function(x) {
    sum(is.na(x))
  },
  FUN.VALUE = integer(1),
  USE.NAMES = TRUE
)

outside_nonmissing_counts <- vapply(
  merged_outside_ready[added_trait_columns],
  function(x) {
    sum(!is.na(x))
  },
  FUN.VALUE = integer(1),
  USE.NAMES = TRUE
)

if (any(ready_missing_counts > 0L)) {
  stop(
    "At least one added trait is missing inside the ",
    "model-ready sample: ",
    paste(
      names(
        ready_missing_counts[
          ready_missing_counts > 0L
        ]
      ),
      collapse = ", "
    )
  )
}

if (any(outside_nonmissing_counts > 0L)) {
  stop(
    "At least one added trait is populated outside the ",
    "model-ready sample: ",
    paste(
      names(
        outside_nonmissing_counts[
          outside_nonmissing_counts > 0L
        ]
      ),
      collapse = ", "
    )
  )
}

if (nrow(merged_ready) != expected_model_rows) {
  stop(
    "The merged model-ready sample is not 5,520 rows."
  )
}

expected_outside_rows <-
  nrow(main_panel) - expected_model_rows

if (nrow(merged_outside_ready) != expected_outside_rows) {
  stop(
    "The number of rows outside model_ready_main is incorrect."
  )
}

merged_mapping_failures <- sum(
  as.integer(format(merged_ready$date, "%Y")) !=
    merged_ready$source_year + 1L
)

if (merged_mapping_failures > 0L) {
  stop(
    "At least one merged model-ready row fails the ",
    "source_year y to calendar year y+1 mapping."
  )
}

if (!is.character(
  merged_panel$mon_framework_cat
)) {
  stop(
    "mon_framework_cat ceased to be character data after merge."
  )
}

matched_rows <- sum(
  !is.na(merged_panel$source_year)
)

if (matched_rows != expected_model_rows) {
  stop(
    "The number of matched trait rows is not 5,520."
  )
}

# ------------------------------------------------------------
# 13. Category-support record after merge
# ------------------------------------------------------------

merged_category_support <- tibble::tibble(
  mon_framework_cat = allowed_categories
) %>%
  left_join(
    merged_ready %>%
      count(
        mon_framework_cat,
        name = "monthly_rows"
      ),
    by = "mon_framework_cat"
  ) %>%
  mutate(
    monthly_rows = coalesce(
      monthly_rows,
      0L
    )
  )

category_support_text <- paste(
  paste0(
    merged_category_support$mon_framework_cat,
    "=",
    merged_category_support$monthly_rows
  ),
  collapse = " | "
)

if (
  sum(merged_category_support$monthly_rows) !=
  expected_model_rows
) {
  stop(
    "Merged monetary-framework category counts do not ",
    "sum to 5,520."
  )
}

# ------------------------------------------------------------
# 14. Output paths
# ------------------------------------------------------------

merged_output_file <- file.path(
  project_root,
  "data",
  "clean_data",
  "panel_competing_traits_merged.csv"
)

audit_output_file <- file.path(
  project_root,
  "results",
  "tables",
  "panel_competing_traits_merge_audit.csv"
)

dir.create(
  dirname(merged_output_file),
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  dirname(audit_output_file),
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# 15. Write the new merged panel
# ------------------------------------------------------------

readr::write_csv(
  merged_panel,
  merged_output_file,
  na = ""
)

merged_output_sha256 <- tolower(
  digest::digest(
    file = merged_output_file,
    algo = "sha256"
  )
)

# ------------------------------------------------------------
# 16. Build and write the formal merge audit
# ------------------------------------------------------------

audit_output <- tibble::tibble(
  script =
    "R2_1_06_merge_competing_traits_panel.R",
  
  construction_stage =
    paste(
      "Full-panel left join only; no standardization,",
      "dummy construction, interaction construction,",
      "matched-support estimation, or regression"
    ),
  
  main_panel_source_file =
    basename(main_panel_path),
  
  competing_traits_source_file =
    basename(traits_path),
  
  legacy_summary_files_used =
    FALSE,
  
  join_type =
    "left_join",
  
  left_table =
    "panel_monthly_main_20c.csv",
  
  join_keys =
    "iso3 | date",
  
  source_sha256_checks_passed =
    all(input_registry$sha256_check_passed),
  
  source_hashes =
    source_hash_text,
  
  main_panel_full_rows_before =
    nrow(main_panel),
  
  merged_panel_full_rows_after =
    nrow(merged_panel),
  
  original_main_panel_columns =
    length(original_main_columns),
  
  added_columns =
    paste(
      added_trait_columns,
      collapse = " | "
    ),
  
  added_column_count =
    length(added_trait_columns),
  
  final_column_count =
    ncol(merged_panel),
  
  main_panel_duplicate_keys =
    nrow(main_duplicate_keys),
  
  traits_duplicate_keys =
    nrow(traits_duplicate_keys),
  
  model_ready_rows_before =
    nrow(main_ready_keys),
  
  model_ready_rows_after =
    nrow(merged_ready),
  
  model_ready_countries =
    n_distinct(merged_ready$iso3),
  
  model_ready_months =
    n_distinct(merged_ready$date),
  
  model_window_start =
    as.character(min(merged_ready$date)),
  
  model_window_end =
    as.character(max(merged_ready$date)),
  
  window_not_model_ready =
    nrow(window_not_model_ready),
  
  model_ready_outside_window =
    nrow(model_ready_outside_window),
  
  main_keys_missing_from_traits =
    nrow(main_keys_missing_from_traits),
  
  extra_trait_keys =
    nrow(extra_trait_keys),
  
  matched_trait_rows =
    matched_rows,
  
  expected_matched_trait_rows =
    expected_model_rows,
  
  rows_outside_model_ready =
    nrow(merged_outside_ready),
  
  expected_rows_outside_model_ready =
    expected_outside_rows,
  
  total_ready_trait_missing_values =
    sum(ready_missing_counts),
  
  total_outside_trait_nonmissing_values =
    sum(outside_nonmissing_counts),
  
  source_year_mapping_failures =
    merged_mapping_failures,
  
  original_row_order_unchanged =
    TRUE,
  
  all_original_columns_unchanged =
    all(original_column_checks),
  
  all_added_trait_values_unchanged =
    added_trait_values_unchanged,
  
  frozen_core_missing_oil_supply_shock_z =
    missing_frozen_shock,
  
  frozen_core_missing_energy_exposure_lag1y_z =
    missing_frozen_exposure,
  
  mon_framework_storage_class =
    class(merged_panel$mon_framework_cat)[1L],
  
  mon_framework_reference_category =
    reference_category,
  
  monthly_category_support =
    category_support_text,
  
  standardization_status =
    "Not performed in this script",
  
  interaction_construction_status =
    "Not performed in this script",
  
  regression_status =
    "Not performed in this script",
  
  forward_standardization_rule =
    paste(
      "oil_supply_shock_z and energy_exposure_lag1y_z retain",
      "their frozen main-panel scales on every matched support.",
      "Each continuous rival will be standardized once on its",
      "pre-specified h=0 matched-support sample, with the same",
      "scale retained for h=0 through h=12.",
      "mon_framework_cat will not be standardized."
    ),
  
  merged_output_serialization_note =
    paste(
      "The merged CSV is newly serialized by readr::write_csv",
      "with blank fields representing missing values.",
      "All shared main-panel columns and all added trait values",
      "were verified as identical in memory before serialization.",
      "Future comparisons of shared columns must therefore be",
      "value-based rather than byte- or file-hash-based."
    ),
  
  merged_output_file =
    basename(merged_output_file),
  
  merged_output_sha256 =
    merged_output_sha256,
  
  gate_fields_interpretation =
    paste(
      "All source hashes, model-window checks, bidirectional",
      "key-support checks, row-preservation checks, original",
      "column checks, and trait-value checks passed before",
      "the merged output was written."
    )
)

readr::write_csv(
  audit_output,
  audit_output_file,
  na = ""
)

# ------------------------------------------------------------
# 17. Print audit
# ------------------------------------------------------------

cat(
  "\n============================================================\n",
  "R2.1 competing-traits panel merge completed\n",
  "============================================================\n",
  sep = ""
)

cat(
  "Merged panel: ",
  merged_output_file,
  "\n",
  sep = ""
)

cat(
  "Merged panel SHA-256: ",
  merged_output_sha256,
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
  "\nMerged monetary-framework category support:\n"
)

print(
  merged_category_support,
  width = Inf
)

cat(
  "\nMissing added traits by model-ready status:\n"
)

print(
  tibble::tibble(
    variable = added_trait_columns,
    
    missing_inside_model_ready =
      as.integer(ready_missing_counts),
    
    nonmissing_outside_model_ready =
      as.integer(outside_nonmissing_counts)
  ),
  width = Inf
)