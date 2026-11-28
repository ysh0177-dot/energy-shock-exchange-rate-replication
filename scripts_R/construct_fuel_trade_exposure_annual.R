# ============================================================
# R2_2_01_construct_fuel_trade_exposure_annual.R
#
# Construct the annual R2.2 fuel-trade exposure proxy:
#
#   fuel_trade_exposure_pct_gdp
#
# This is an author-constructed proxy based on:
# - WDI-reported fuel shares in merchandise trade;
# - WDI-reported merchandise trade values;
# - WDI-reported GDP in current US dollars.
#
# It is not:
# - a WDI-published net fuel-trade balance;
# - a crude-oil-specific exposure measure;
# - an exact national-accounts net-export measure.
#
# The frozen R2.2 route uses WDI fuel shares and merchandise
# trade values. An earlier JODI exploration did not reach a
# frozen denominator and produced no formal constructed
# variable or estimate. It is not part of this implementation.
#
# This script:
# - verifies five frozen source SHA-256 hashes;
# - reads the original WDI ZIP files without modifying them;
# - constructs 20-country annual data for 2000–2022;
# - retains all raw and constructed intermediate components;
# - does not interpolate, extrapolate, winsorize, or zero-fill;
# - does not standardize;
# - does not expand annual data to months;
# - does not merge the main panel;
# - does not create interactions;
# - does not run regressions.
# ============================================================

rm(list = ls())


# ------------------------------------------------------------
# 1. Packages
# ------------------------------------------------------------

required_packages <- c(
  "readr",
  "dplyr",
  "tidyr",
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
library(tidyr)

# tibble is accessed explicitly through tibble:: below.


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

script_rel <- "scripts_R/construct_fuel_trade_exposure_annual.R"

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
# 3. Frozen sample, tolerances, and output schema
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
    "Internal error: the expected country-year ",
    "count is not 460."
  )
}

share_range_tolerance <- 1e-10
construction_bridge_relative_tolerance <- 1e-12

expected_output_columns <- c(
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


# ------------------------------------------------------------
# 4. Frozen original files and SHA-256 hashes
# ------------------------------------------------------------

source_registry <- tibble::tribble(
  ~short_name,
  ~indicator_code,
  ~file_name,
  ~expected_sha256,
  
  "fuel_export_share_pct",
  "TX.VAL.FUEL.ZS.UN",
  "API_TX.VAL.FUEL.ZS.UN_DS2_en_csv_v2_33055.zip",
  "ea1a41b7611b92ff0aab45620382dddf18c54548b0233da85a7554e45e2ccf59",
  
  "fuel_import_share_pct",
  "TM.VAL.FUEL.ZS.UN",
  "API_TM.VAL.FUEL.ZS.UN_DS2_en_csv_v2_36140.zip",
  "e8a85b5a08b4e59f9c180edd33579bb4bbaccf19ae80a81928a4dac20c586ba9",
  
  "merchandise_exports_usd",
  "TX.VAL.MRCH.CD.WT",
  "API_TX.VAL.MRCH.CD.WT_DS2_en_csv_v2_319693.zip",
  "797273432c2716a991a3b5560e3ecc3376960f519a9fd68cfb68a21bcbf5b2b3",
  
  "merchandise_imports_usd",
  "TM.VAL.MRCH.CD.WT",
  "API_TM.VAL.MRCH.CD.WT_DS2_en_csv_v2_1867.zip",
  "5a1e2f0c2848dcfbe7267340490ee05f65c2b8358943ddcb05466495246fe1e4",
  
  "gdp_usd",
  "NY.GDP.MKTP.CD",
  "API_NY.GDP.MKTP.CD_DS2_en_csv_v2_234.zip",
  "1d84cc31fe10526953d5426cd590ced94cf578538f97dcb602d5844404f6f1ad"
)

all_data_files <- list.files(
  file.path(
    package_root,
    "data",
    "raw_data"
  ),
  recursive = TRUE,
  full.names = TRUE,
  all.files = FALSE
)


locate_exact_original <- function(
    file_name
) {
  matches <- all_data_files[
    basename(all_data_files) ==
      file_name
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
      paste(
        matches,
        collapse = "\n"
      )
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

source_sha256_checks_passed <-
  nrow(hash_failures) == 0L

if (!source_sha256_checks_passed) {
  print(
    hash_failures %>%
      select(
        file_name,
        expected_sha256,
        observed_sha256
      ),
    width = 160
  )
  
  stop(
    "At least one original WDI ZIP file failed ",
    "the frozen SHA-256 check."
  )
}

cat(
  "All five original WDI ZIP files passed ",
  "the frozen SHA-256 checks.\n",
  sep = ""
)


# ------------------------------------------------------------
# 5. Strict numeric conversion
# ------------------------------------------------------------

coerce_numeric_strict <- function(
    x,
    label
) {
  raw_character <- trimws(
    as.character(x)
  )
  
  raw_missing <-
    is.na(raw_character) |
    raw_character == ""
  
  converted <- suppressWarnings(
    as.numeric(raw_character)
  )
  
  conversion_failures <-
    !raw_missing &
    is.na(converted)
  
  if (any(conversion_failures)) {
    bad_values <- unique(
      raw_character[
        conversion_failures
      ]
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
# 6. Read one WDI indicator directly from its ZIP
# ------------------------------------------------------------

read_wdi_indicator <- function(
    zip_path,
    indicator_code,
    value_name
) {
  zip_members <- utils::unzip(
    zip_path,
    list = TRUE
  )$Name
  
  data_members <- zip_members[
    grepl(
      "\\.csv$",
      zip_members,
      ignore.case = TRUE
    ) &
      grepl(
        "^API_",
        basename(zip_members)
      ) &
      !grepl(
        "^Metadata_",
        basename(zip_members)
      )
  ]
  
  if (length(data_members) != 1L) {
    stop(
      "Expected exactly one WDI data CSV in ",
      basename(zip_path),
      ", but found ",
      length(data_members),
      ". Candidates: ",
      paste(
        data_members,
        collapse = " | "
      )
    )
  }
  
  data_member <- data_members[1L]
  
  connection <- unz(
    zip_path,
    data_member,
    open = "rt",
    encoding = "UTF-8"
  )
  
  all_lines <- tryCatch(
    readLines(
      connection,
      warn = FALSE,
      encoding = "UTF-8"
    ),
    finally = close(connection)
  )
  
  all_lines <- sub(
    "^\ufeff",
    "",
    all_lines
  )
  
  header_position <- which(
    grepl(
      '^"?Country Name"?\\s*,\\s*"?Country Code"?\\s*,',
      all_lines
    )
  )
  
  if (length(header_position) != 1L) {
    stop(
      "Could not identify a unique WDI header row in ",
      basename(zip_path),
      ". Header matches found: ",
      length(header_position)
    )
  }
  
  csv_text <- paste(
    all_lines[
      seq.int(
        from = header_position,
        to = length(all_lines)
      )
    ],
    collapse = "\n"
  )
  
  raw_data <- readr::read_csv(
    I(csv_text),
    col_types = cols(
      .default = col_character()
    ),
    na = c("", "NA"),
    show_col_types = FALSE,
    progress = FALSE,
    name_repair = "unique"
  )
  
  required_columns <- c(
    "Country Name",
    "Country Code",
    "Indicator Name",
    "Indicator Code",
    as.character(target_years)
  )
  
  missing_columns <- setdiff(
    required_columns,
    names(raw_data)
  )
  
  if (length(missing_columns) > 0L) {
    stop(
      "Missing required columns in ",
      basename(zip_path),
      ": ",
      paste(
        missing_columns,
        collapse = ", "
      )
    )
  }
  
  observed_indicator_codes <- sort(
    unique(
      raw_data$`Indicator Code`[
        !is.na(
          raw_data$`Indicator Code`
        )
      ]
    )
  )
  
  if (!identical(
    observed_indicator_codes,
    indicator_code
  )) {
    stop(
      "Unexpected indicator code set in ",
      basename(zip_path),
      ". Expected only ",
      indicator_code,
      "; observed: ",
      paste(
        observed_indicator_codes,
        collapse = " | "
      )
    )
  }
  
  selected_rows <- raw_data %>%
    filter(
      `Indicator Code` ==
        indicator_code,
      `Country Code` %in%
        target_iso3
    )
  
  missing_countries <- setdiff(
    target_iso3,
    selected_rows$`Country Code`
  )
  
  if (length(missing_countries) > 0L) {
    stop(
      "Missing target countries for ",
      indicator_code,
      ": ",
      paste(
        missing_countries,
        collapse = ", "
      )
    )
  }
  
  duplicate_countries <- selected_rows %>%
    count(
      `Country Code`,
      name = "n"
    ) %>%
    filter(
      n != 1L
    )
  
  if (nrow(duplicate_countries) > 0L) {
    print(
      duplicate_countries,
      width = 160
    )
    
    stop(
      "Expected exactly one source row per country for ",
      indicator_code,
      "."
    )
  }
  
  output <- selected_rows %>%
    select(
      iso3 = `Country Code`,
      all_of(
        as.character(target_years)
      )
    ) %>%
    pivot_longer(
      cols = all_of(
        as.character(target_years)
      ),
      names_to = "year",
      values_to = "raw_value"
    ) %>%
    mutate(
      year = as.integer(year),
      
      value = coerce_numeric_strict(
        raw_value,
        indicator_code
      )
    ) %>%
    select(
      iso3,
      year,
      value
    ) %>%
    arrange(
      iso3,
      year
    )
  
  if (nrow(output) !=
      expected_country_year_rows) {
    stop(
      "Expected ",
      expected_country_year_rows,
      " country-year rows for ",
      indicator_code,
      ", but found ",
      nrow(output),
      "."
    )
  }
  
  duplicate_keys <- output %>%
    count(
      iso3,
      year,
      name = "n"
    ) %>%
    filter(
      n != 1L
    )
  
  if (nrow(duplicate_keys) > 0L) {
    print(
      duplicate_keys,
      width = 160
    )
    
    stop(
      "Duplicate or non-unique iso3-year rows found for ",
      indicator_code,
      "."
    )
  }
  
  names(output)[
    names(output) == "value"
  ] <- value_name
  
  output
}


# ------------------------------------------------------------
# 7. Read all five frozen WDI indicators
# ------------------------------------------------------------

indicator_tables <- vector(
  mode = "list",
  length = nrow(source_registry)
)

names(indicator_tables) <-
  source_registry$short_name

for (
  source_index in
  seq_len(nrow(source_registry))
) {
  indicator_tables[[source_index]] <-
    read_wdi_indicator(
      zip_path =
        source_registry$file_path[
          source_index
        ],
      
      indicator_code =
        source_registry$indicator_code[
          source_index
        ],
      
      value_name =
        source_registry$short_name[
          source_index
        ]
    )
}


# ------------------------------------------------------------
# 8. Construct and verify the balanced country-year grid
# ------------------------------------------------------------

annual_grid <- tidyr::expand_grid(
  iso3 = target_iso3,
  year = target_years
)

annual_inputs <- annual_grid

for (
  table_name in
  names(indicator_tables)
) {
  annual_inputs <- annual_inputs %>%
    left_join(
      indicator_tables[[table_name]],
      by = c(
        "iso3",
        "year"
      )
    )
}

annual_inputs <- annual_inputs %>%
  arrange(
    iso3,
    year
  )

observed_duplicate_keys <-
  nrow(annual_inputs) -
  nrow(
    distinct(
      annual_inputs,
      iso3,
      year
    )
  )

if (nrow(annual_inputs) !=
    expected_country_year_rows) {
  stop(
    "The merged annual grid does not contain ",
    "exactly 460 rows."
  )
}

if (observed_duplicate_keys != 0L) {
  stop(
    "Duplicate iso3-year rows were found ",
    "after merging the five indicators."
  )
}

if (
  n_distinct(annual_inputs$iso3) !=
  length(target_iso3)
) {
  stop(
    "The merged annual grid does not contain ",
    "exactly 20 countries."
  )
}

if (
  n_distinct(annual_inputs$year) !=
  length(target_years)
) {
  stop(
    "The merged annual grid does not contain ",
    "exactly 23 years."
  )
}

expected_keys <- annual_grid %>%
  select(
    iso3,
    year
  )

observed_keys <- annual_inputs %>%
  select(
    iso3,
    year
  )

missing_expected_keys <- anti_join(
  expected_keys,
  observed_keys,
  by = c(
    "iso3",
    "year"
  )
)

unexpected_observed_keys <- anti_join(
  observed_keys,
  expected_keys,
  by = c(
    "iso3",
    "year"
  )
)

if (
  nrow(missing_expected_keys) > 0L ||
  nrow(unexpected_observed_keys) > 0L
) {
  stop(
    "The merged annual data do not match the ",
    "frozen 20-country 2000-2022 key grid."
  )
}


# ------------------------------------------------------------
# 9. Raw-input completeness and validity gates
# ------------------------------------------------------------

raw_input_columns <- c(
  "fuel_export_share_pct",
  "fuel_import_share_pct",
  "merchandise_exports_usd",
  "merchandise_imports_usd",
  "gdp_usd"
)

missing_raw_values <- annual_inputs %>%
  pivot_longer(
    cols = all_of(
      raw_input_columns
    ),
    names_to = "variable",
    values_to = "value"
  ) %>%
  filter(
    is.na(value)
  )

total_missing_raw_values <-
  nrow(missing_raw_values)

if (total_missing_raw_values > 0L) {
  print(
    missing_raw_values %>%
      arrange(
        variable,
        iso3,
        year
      ) %>%
      slice_head(
        n = 30L
      ),
    width = 160
  )
  
  stop(
    "Unexpected raw missing values were found. ",
    "All five frozen inputs must be complete for ",
    "the 20 countries over 2000-2022. ",
    "No values have been filled or replaced."
  )
}

raw_input_matrix <- as.matrix(
  annual_inputs[
    ,
    raw_input_columns,
    drop = FALSE
  ]
)

if (any(!is.finite(
  raw_input_matrix
))) {
  stop(
    "At least one raw WDI input is non-finite."
  )
}

share_below_zero_rows <- annual_inputs %>%
  filter(
    fuel_export_share_pct <
      -share_range_tolerance |
      fuel_import_share_pct <
      -share_range_tolerance
  )

share_above_100_rows <- annual_inputs %>%
  filter(
    fuel_export_share_pct >
      100 + share_range_tolerance |
      fuel_import_share_pct >
      100 + share_range_tolerance
  )

if (nrow(share_below_zero_rows) > 0L) {
  print(
    share_below_zero_rows %>%
      select(
        iso3,
        year,
        fuel_export_share_pct,
        fuel_import_share_pct
      ) %>%
      slice_head(
        n = 30L
      ),
    width = 160
  )
  
  stop(
    "At least one fuel-trade share is below 0 ",
    "beyond the allowed floating-point tolerance."
  )
}

if (nrow(share_above_100_rows) > 0L) {
  print(
    share_above_100_rows %>%
      select(
        iso3,
        year,
        fuel_export_share_pct,
        fuel_import_share_pct
      ) %>%
      slice_head(
        n = 30L
      ),
    width = 160
  )
  
  stop(
    "At least one fuel-trade share exceeds 100 ",
    "beyond the allowed floating-point tolerance."
  )
}

negative_trade_rows <- annual_inputs %>%
  filter(
    merchandise_exports_usd < 0 |
      merchandise_imports_usd < 0
  )

if (nrow(negative_trade_rows) > 0L) {
  print(
    negative_trade_rows %>%
      select(
        iso3,
        year,
        merchandise_exports_usd,
        merchandise_imports_usd
      ) %>%
      slice_head(
        n = 30L
      ),
    width = 160
  )
  
  stop(
    "Merchandise export and import values ",
    "must not be negative."
  )
}

nonpositive_gdp_rows <- annual_inputs %>%
  filter(
    gdp_usd <= 0
  )

if (nrow(nonpositive_gdp_rows) > 0L) {
  print(
    nonpositive_gdp_rows %>%
      select(
        iso3,
        year,
        gdp_usd
      ) %>%
      slice_head(
        n = 30L
      ),
    width = 160
  )
  
  stop(
    "GDP must be finite and strictly positive."
  )
}


# ------------------------------------------------------------
# 10. Frozen annual construction
# ------------------------------------------------------------

annual_constructed <- annual_inputs %>%
  mutate(
    fuel_exports_usd_constructed =
      fuel_export_share_pct /
      100 *
      merchandise_exports_usd,
    
    fuel_imports_usd_constructed =
      fuel_import_share_pct /
      100 *
      merchandise_imports_usd,
    
    net_fuel_trade_usd_constructed =
      fuel_exports_usd_constructed -
      fuel_imports_usd_constructed,
    
    fuel_trade_exposure_pct_gdp =
      100 *
      net_fuel_trade_usd_constructed /
      gdp_usd
  )

constructed_columns <- c(
  "fuel_exports_usd_constructed",
  "fuel_imports_usd_constructed",
  "net_fuel_trade_usd_constructed",
  "fuel_trade_exposure_pct_gdp"
)

constructed_matrix <- as.matrix(
  annual_constructed[
    ,
    constructed_columns,
    drop = FALSE
  ]
)

if (any(!is.finite(
  constructed_matrix
))) {
  stop(
    "At least one constructed fuel-trade value ",
    "is non-finite."
  )
}


# ------------------------------------------------------------
# 11. Algebraically equivalent construction bridge
# ------------------------------------------------------------

scaled_max_abs_error <- function(
    observed,
    expected
) {
  denominator <- pmax(
    1,
    abs(observed),
    abs(expected)
  )
  
  max(
    abs(
      observed -
        expected
    ) /
      denominator
  )
}

# This route algebraically cancels the two factors of 100:
#
# 100 * [
#   (export_share / 100 * exports)
#   -
#   (import_share / 100 * imports)
# ] / GDP
#
# =
#
# (
#   export_share * exports
#   -
#   import_share * imports
# ) / GDP
#
# It uses a different computational route from the staged
# construction and can detect an accidental repeated or omitted
# factor of 100. It remains a construction self-consistency
# check, not independent empirical validation.

expected_exposure_direct <-
  (
    annual_constructed$
      fuel_export_share_pct *
      annual_constructed$
      merchandise_exports_usd -
      annual_constructed$
      fuel_import_share_pct *
      annual_constructed$
      merchandise_imports_usd
  ) /
  annual_constructed$
  gdp_usd

exposure_direct_bridge_max_scaled_error <-
  scaled_max_abs_error(
    annual_constructed$
      fuel_trade_exposure_pct_gdp,
    expected_exposure_direct
  )

if (
  exposure_direct_bridge_max_scaled_error >
  construction_bridge_relative_tolerance
) {
  stop(
    "The algebraically equivalent exposure bridge failed. ",
    "Check for an incorrect multiplication or division by 100. ",
    "Maximum scaled error = ",
    format(
      exposure_direct_bridge_max_scaled_error,
      digits = 17
    )
  )
}


# ------------------------------------------------------------
# 12. Annual-only scope and forbidden-column gate
# ------------------------------------------------------------

forbidden_columns <- c(
  "oil_exposure",
  "crude_oil_exposure",
  "fuel_trade_exposure_z",
  "fuel_trade_exposure_pct_gdp_z",
  "fuel_trade_exposure_lag1y",
  "fuel_trade_exposure_lag1y_z",
  "source_year",
  "date"
)

# This check intentionally applies before the final select().
# It therefore catches any future addition of a forbidden
# monthly, lagged, or standardized variable in the construction
# block above.

forbidden_columns_present <- intersect(
  forbidden_columns,
  names(annual_constructed)
)

if (length(
  forbidden_columns_present
) > 0L) {
  stop(
    "Forbidden columns were constructed in the ",
    "annual-only script: ",
    paste(
      forbidden_columns_present,
      collapse = ", "
    )
  )
}


# ------------------------------------------------------------
# 13. Final annual output
# ------------------------------------------------------------

annual_output <- annual_constructed %>%
  select(
    all_of(
      expected_output_columns
    )
  ) %>%
  arrange(
    iso3,
    year
  )

if (!identical(
  names(annual_output),
  expected_output_columns
)) {
  stop(
    "The annual output column order does not match ",
    "the frozen schema."
  )
}

if (nrow(annual_output) !=
    expected_country_year_rows) {
  stop(
    "The final annual output does not contain ",
    "exactly 460 rows."
  )
}

final_duplicate_keys <-
  nrow(annual_output) -
  nrow(
    distinct(
      annual_output,
      iso3,
      year
    )
  )

if (final_duplicate_keys != 0L) {
  stop(
    "Duplicate iso3-year keys were found ",
    "in the final annual output."
  )
}


# ------------------------------------------------------------
# 14. Output paths
# ------------------------------------------------------------

annual_output_file <- file.path(
  package_root,
  "data",
  "clean_data",
  "fuel_trade_exposure_annual.csv"
)

audit_output_file <- file.path(
  package_root,
  "results",
  "tables",
  "fuel_trade_exposure_annual_audit.csv"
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
# 15. Write annual output after all hard gates
# ------------------------------------------------------------

readr::write_csv(
  annual_output,
  annual_output_file,
  na = ""
)

annual_output_sha256 <- tolower(
  digest::digest(
    file = annual_output_file,
    algo = "sha256"
  )
)


# ------------------------------------------------------------
# 16. Audit table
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
    "R2_2_01_construct_fuel_trade_exposure_annual.R",
  
  construction_stage =
    paste(
      "Annual raw-percentage construction only;",
      "no monthly mapping, standardization,",
      "panel merge, interaction construction,",
      "or regression"
    ),
  
  measurement_route_status =
    paste(
      "The frozen R2.2 implementation uses WDI-reported",
      "fuel shares and merchandise trade values.",
      "An earlier JODI exploration had no frozen denominator",
      "and produced no formal constructed variable or estimate;",
      "it is not part of this implementation."
    ),
  
  constructed_variable =
    "fuel_trade_exposure_pct_gdp",
  
  variable_definition =
    paste(
      "100 * (constructed fuel exports in USD -",
      "constructed fuel imports in USD) / GDP in current USD"
    ),
  
  variable_interpretation =
    paste(
      "Author-constructed fuel net-trade exposure",
      "as a percentage of GDP; positive values indicate",
      "net fuel-export exposure and negative values indicate",
      "net fuel-import exposure."
    ),
  
  source_description =
    paste(
      "Fuel trade exposure constructed from",
      "WDI-reported fuel shares and merchandise trade values."
    ),
  
  source_component_provenance =
    paste(
      "Fuel shares are reported through WDI from",
      "UN Comtrade/WITS; merchandise trade values are",
      "reported through WDI from the WTO."
    ),
  
  not_direct_official_balance =
    paste(
      "This variable is not a WDI-published net fuel-trade",
      "balance and must not be described as official",
      "directly reported net fuel exports."
    ),
  
  oil_specificity_boundary =
    paste(
      "The WDI fuel category is broader than crude oil.",
      "This constructed measure is a fuel-trade-based",
      "alternative to the manuscript's baseline exposure,",
      "which is sign-reversed net energy imports as a",
      "percentage of energy use, with higher values denoting",
      "greater net export capacity. It must not be described",
      "as crude-oil exposure."
    ),
  
  baseline_exposure_sign_convention =
    paste(
      "The manuscript baseline is energy_exposure =",
      "-net_energy_imports_pct, so positive values denote",
      "greater net energy-export capacity."
    ),
  
  fuel_trade_exposure_sign_convention =
    paste(
      "fuel_trade_exposure_pct_gdp is positive when",
      "constructed fuel exports exceed constructed fuel",
      "imports. No additional sign reversal is applied."
    ),
  
  sign_alignment_rule =
    paste(
      "The baseline and alternative exposure directions",
      "are aligned: positive values denote greater net",
      "export capacity in both measures. Downstream scripts",
      "must not reverse the sign of either exposure."
    ),
  
  denominator_comparability_boundary =
    paste(
      "The baseline exposure is a physical energy-use ratio,",
      "whereas fuel_trade_exposure_pct_gdp is a trade-value",
      "ratio to GDP. Their raw levels and one-unit magnitudes",
      "are not directly comparable. Later standardized",
      "coefficients represent different one-SD contrasts;",
      "interpretation should emphasize direction and path shape."
    ),
  
  trade_valuation_boundary =
    paste(
      "Merchandise exports are generally recorded FOB and",
      "imports generally CIF. The constructed difference is",
      "therefore not an exact national-accounts net-export measure."
    ),
  
  n_rows =
    nrow(annual_output),
  
  expected_country_year_rows =
    expected_country_year_rows,
  
  n_countries =
    n_distinct(
      annual_output$iso3
    ),
  
  n_years =
    n_distinct(
      annual_output$year
    ),
  
  first_year =
    min(
      annual_output$year
    ),
  
  last_year =
    max(
      annual_output$year
    ),
  
  duplicate_iso3_year_rows =
    final_duplicate_keys,
  
  missing_expected_keys =
    nrow(
      missing_expected_keys
    ),
  
  unexpected_observed_keys =
    nrow(
      unexpected_observed_keys
    ),
  
  total_missing_raw_values =
    total_missing_raw_values,
  
  fuel_share_range_tolerance =
    share_range_tolerance,
  
  share_rows_below_zero =
    nrow(
      share_below_zero_rows
    ),
  
  share_rows_above_100 =
    nrow(
      share_above_100_rows
    ),
  
  negative_merchandise_trade_rows =
    nrow(
      negative_trade_rows
    ),
  
  nonpositive_gdp_rows =
    nrow(
      nonpositive_gdp_rows
    ),
  
  nonfinite_constructed_values =
    sum(
      !is.finite(
        constructed_matrix
      )
    ),
  
  construction_bridge_relative_tolerance =
    construction_bridge_relative_tolerance,
  
  exposure_direct_bridge_max_scaled_error =
    exposure_direct_bridge_max_scaled_error,
  
  construction_identity_interpretation =
    paste(
      "The retained bridge uses an algebraically equivalent",
      "computational route to detect an accidental repeated",
      "or omitted factor of 100. It is a construction",
      "self-consistency check, not independent empirical validation."
    ),
  
  audit_write_rule =
    paste(
      "This script follows a success-only audit design.",
      "Any failed hard gate stops execution before the audit CSV",
      "is written. Consequently, zero failure counts and TRUE",
      "status fields in a saved audit are successful-state ledger",
      "entries, not independent evidence beyond the preceding gates."
    ),
  
  missing_value_rule =
    paste(
      "All five frozen WDI inputs must be present for every",
      "20-country 2000-2022 key. The script aborts on missing",
      "values; no interpolation, extrapolation, zero filling,",
      "or other replacement is permitted."
    ),
  
  transformation_rule =
    paste(
      "No winsorization, trimming, clipping, or other",
      "distributional transformation is performed."
    ),
  
  standardization_status =
    "Not performed in this annual construction script",
  
  monthly_mapping_status =
    "Not performed in this annual construction script",
  
  forward_monthly_mapping_rule =
    paste(
      "A later script will map annual source year y to all",
      "12 months of year y+1, so 2000-2022 annual values",
      "correspond to the 2001-01 through 2023-12 model window."
    ),
  
  no_second_lag_rule =
    paste(
      "After the y-to-y+1 monthly mapping, estimation scripts",
      "must use the mapped variable directly and must not apply",
      "an additional lag(..., 12)."
    ),
  
  forward_standardization_rule =
    paste(
      "A later script will standardize the mapped exposure once",
      "on the frozen h=0 matched-support sample and retain the",
      "same mean and sample SD for every horizon h=0:12."
    ),
  
  preconstruction_country_code_correction =
    paste(
      "An external read-only coverage check initially used PH",
      "instead of the frozen Philippines code PHL. That output",
      "was discarded before construction; the corrected check",
      "confirmed complete 20-country 2000-2022 coverage."
    ),
  
  source_sha256_checks_passed =
    source_sha256_checks_passed,
  
  source_hashes =
    source_hash_text,
  
  explicit_output_columns =
    paste(
      expected_output_columns,
      collapse = " | "
    ),
  
  forbidden_output_columns_present =
    if (
      length(
        forbidden_columns_present
      ) == 0L
    ) {
      "none"
    } else {
      paste(
        forbidden_columns_present,
        collapse = " | "
      )
    },
  
  annual_output_file =
    basename(
      annual_output_file
    ),
  
  annual_output_sha256 =
    annual_output_sha256,
  
  gate_fields_interpretation =
    paste(
      "All input-hash, key-grid, completeness, range,",
      "positivity, finiteness, bridge, schema, and",
      "annual-only scope checks passed before the",
      "saved annual output was accepted."
    )
)

readr::write_csv(
  audit_output,
  audit_output_file,
  na = ""
)


# ------------------------------------------------------------
# 17. Console report
# ------------------------------------------------------------

cat(
  "\n============================================================\n",
  "R2.2 annual fuel-trade exposure construction completed\n",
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
  "Annual output SHA-256: ",
  annual_output_sha256,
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
  "\nConstructed-variable summary:\n"
)

print(
  annual_output %>%
    summarise(
      fuel_trade_exposure_mean =
        mean(
          fuel_trade_exposure_pct_gdp
        ),
      
      fuel_trade_exposure_sd =
        sd(
          fuel_trade_exposure_pct_gdp
        ),
      
      fuel_trade_exposure_min =
        min(
          fuel_trade_exposure_pct_gdp
        ),
      
      fuel_trade_exposure_max =
        max(
          fuel_trade_exposure_pct_gdp
        ),
      
      net_export_country_years =
        sum(
          fuel_trade_exposure_pct_gdp > 0
        ),
      
      net_import_country_years =
        sum(
          fuel_trade_exposure_pct_gdp < 0
        ),
      
      exact_zero_country_years =
        sum(
          fuel_trade_exposure_pct_gdp == 0
        )
    ),
  width = 160
)

cat(
  "\nCountry-level annual exposure summaries:\n"
)

print(
  annual_output %>%
    group_by(
      iso3
    ) %>%
    summarise(
      n_years =
        n(),
      
      mean_fuel_trade_exposure_pct_gdp =
        mean(
          fuel_trade_exposure_pct_gdp
        ),
      
      min_fuel_trade_exposure_pct_gdp =
        min(
          fuel_trade_exposure_pct_gdp
        ),
      
      max_fuel_trade_exposure_pct_gdp =
        max(
          fuel_trade_exposure_pct_gdp
        ),
      
      .groups = "drop"
    ) %>%
    arrange(
      desc(
        mean_fuel_trade_exposure_pct_gdp
      )
    ),
  n = Inf,
  width = 160
)