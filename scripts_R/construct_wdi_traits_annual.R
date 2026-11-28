# ============================================================
# R2_1_01_construct_wdi_traits_annual.R
#
# Construct three annual WDI competing characteristics:
#   1. broad_comm
#   2. nonenergy_comm
#   3. reserve_buffer
#
# fuel_share is retained only as a bridge/audit component.
#
# This script:
# - reads the original WDI ZIP files without modifying them;
# - verifies their frozen SHA-256 hashes;
# - constructs annual country-year variables for 20 countries,
#   2000–2022;
# - aborts if the six frozen inputs contain missing values;
# - does not interpolate, extrapolate, or replace missing values;
# - does not standardize;
# - does not expand annual data to months;
# - does not merge the main panel;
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

project_root <- dirname(script_dir)
script_rel <- "scripts_R/construct_wdi_traits_annual.R"

canonical_script <- normalizePath(
  file.path(project_root, script_rel),
  winslash = "/",
  mustWork = TRUE
)

if (!identical(launch_script, canonical_script)) {
  stop("Launch file does not match canonical path.", call. = FALSE)
}

cat(
  "Package root: ",
  project_root,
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
  length(target_iso3) * length(target_years)

if (expected_country_year_rows != 460L) {
  stop(
    "Internal error: expected country-year count is not 460."
  )
}

# ------------------------------------------------------------
# 4. Frozen original files and SHA-256 hashes
# ------------------------------------------------------------

source_registry <- tibble::tribble(
  ~short_name,
  ~indicator_code,
  ~file_name,
  ~expected_sha256,
  
  "agri_share",
  "TX.VAL.AGRI.ZS.UN",
  "API_TX.VAL.AGRI.ZS.UN_DS2_en_csv_v2_33285.zip",
  "9c9f6d298779f6cf988d29158ef19a44c00a8d3e2a00e0fb4ee60d09cf096ed5",
  
  "food_share",
  "TX.VAL.FOOD.ZS.UN",
  "API_TX.VAL.FOOD.ZS.UN_DS2_en_csv_v2_42786.zip",
  "ecee7e694d5d13a048116086a67d095dc9e23855d808e1865ba6745ec689e160",
  
  "fuel_share",
  "TX.VAL.FUEL.ZS.UN",
  "API_TX.VAL.FUEL.ZS.UN_DS2_en_csv_v2_33055.zip",
  "ea1a41b7611b92ff0aab45620382dddf18c54548b0233da85a7554e45e2ccf59",
  
  "mmtl_share",
  "TX.VAL.MMTL.ZS.UN",
  "API_TX.VAL.MMTL.ZS.UN_DS2_en_csv_v2_35520.zip",
  "cf5fee2ce4f12dda3f0c75cab89900538fdb360426855585fec6d7b66a27ee56",
  
  "reserves_xgld_usd",
  "FI.RES.XGLD.CD",
  "API_FI.RES.XGLD.CD_DS2_en_csv_v2_33212.zip",
  "9c7fde74eb56fd1c5bc6efa5508ae08bf53f7dc51c5b106a85f467975d3736d9",
  
  "gdp_current_usd",
  "NY.GDP.MKTP.CD",
  "API_NY.GDP.MKTP.CD_DS2_en_csv_v2_234.zip",
  "1d84cc31fe10526953d5426cd590ced94cf578538f97dcb602d5844404f6f1ad"
)

# Search only within data/raw_data.
all_data_files <- list.files(
  file.path(project_root, "data", "raw_data"),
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
    observed_sha256 != tolower(expected_sha256)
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
    "At least one original WDI ZIP file failed ",
    "the frozen SHA-256 check."
  )
}

cat(
  "All six original WDI ZIP files passed ",
  "the frozen SHA-256 checks.\n",
  sep = ""
)

# ------------------------------------------------------------
# 5. Strict numeric conversion
# ------------------------------------------------------------

coerce_numeric_strict <- function(x, label) {
  raw_chr <- trimws(as.character(x))
  
  raw_missing <- is.na(raw_chr) | raw_chr == ""
  
  converted <- suppressWarnings(
    as.numeric(raw_chr)
  )
  
  bad <- !raw_missing & is.na(converted)
  
  if (any(bad)) {
    bad_values <- unique(raw_chr[bad])
    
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
      paste(bad_values, collapse = " | ")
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
      paste(data_members, collapse = " | ")
    )
  }
  
  data_member <- data_members[1L]
  
  # Read the ZIP member once using an explicitly managed connection.
  # readr never receives the connection object.
  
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
  
  # I() must contain one complete CSV string, not a character
  # vector whose interpretation can vary across readr versions.
  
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
    col_types = cols(.default = col_character()),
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
      paste(missing_columns, collapse = ", ")
    )
  }
  
  observed_indicator_codes <- unique(
    raw_data$`Indicator Code`
  )
  
  observed_indicator_codes <-
    observed_indicator_codes[
      !is.na(observed_indicator_codes)
    ]
  
  if (!indicator_code %in% observed_indicator_codes) {
    stop(
      "Expected indicator ",
      indicator_code,
      " was not found in ",
      basename(zip_path),
      ". Observed codes: ",
      paste(observed_indicator_codes, collapse = " | ")
    )
  }
  
  selected_rows <- raw_data %>%
    filter(
      `Indicator Code` == indicator_code,
      `Country Code` %in% target_iso3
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
      paste(missing_countries, collapse = ", ")
    )
  }
  
  duplicate_countries <- selected_rows %>%
    count(
      `Country Code`,
      name = "n"
    ) %>%
    filter(n != 1L)
  
  if (nrow(duplicate_countries) > 0L) {
    print(duplicate_countries)
    
    stop(
      "Expected exactly one source row per country for ",
      indicator_code,
      "."
    )
  }
  
  output <- selected_rows %>%
    select(
      iso3 = `Country Code`,
      all_of(as.character(target_years))
    ) %>%
    pivot_longer(
      cols = all_of(as.character(target_years)),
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
  
  if (nrow(output) != expected_country_year_rows) {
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
  
  if (
    nrow(output) !=
    nrow(distinct(output, iso3, year))
  ) {
    stop(
      "Duplicate iso3-year rows found for ",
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
# 7. Read all six frozen WDI indicators
# ------------------------------------------------------------

indicator_tables <- vector(
  mode = "list",
  length = nrow(source_registry)
)

names(indicator_tables) <-
  source_registry$short_name

for (i in seq_len(nrow(source_registry))) {
  indicator_tables[[i]] <- read_wdi_indicator(
    zip_path =
      source_registry$file_path[i],
    
    indicator_code =
      source_registry$indicator_code[i],
    
    value_name =
      source_registry$short_name[i]
  )
}

# ------------------------------------------------------------
# 8. Construct the balanced country-year grid
# ------------------------------------------------------------

annual_grid <- tidyr::expand_grid(
  iso3 = target_iso3,
  year = target_years
)

annual_traits <- annual_grid

for (table_name in names(indicator_tables)) {
  annual_traits <- annual_traits %>%
    left_join(
      indicator_tables[[table_name]],
      by = c("iso3", "year")
    )
}

annual_traits <- annual_traits %>%
  arrange(
    iso3,
    year
  )

if (nrow(annual_traits) != expected_country_year_rows) {
  stop(
    "The merged annual grid does not contain exactly 460 rows."
  )
}

if (
  nrow(annual_traits) !=
  nrow(distinct(annual_traits, iso3, year))
) {
  stop(
    "Duplicate iso3-year rows found after merging indicators."
  )
}

# ------------------------------------------------------------
# 9. Raw-input completeness and range checks
# ------------------------------------------------------------

raw_value_columns <- c(
  "agri_share",
  "food_share",
  "fuel_share",
  "mmtl_share",
  "reserves_xgld_usd",
  "gdp_current_usd"
)

missing_cells <- annual_traits %>%
  pivot_longer(
    cols = all_of(raw_value_columns),
    names_to = "variable",
    values_to = "value"
  ) %>%
  filter(
    is.na(value)
  )

if (nrow(missing_cells) > 0L) {
  print(
    missing_cells %>%
      arrange(
        variable,
        iso3,
        year
      ) %>%
      slice_head(n = 30L)
  )
  
  stop(
    "Unexpected raw missing values were found. ",
    "The six frozen inputs are expected to be complete ",
    "for the 20 countries over 2000-2022. ",
    "No values have been filled or replaced."
  )
}

share_columns <- c(
  "agri_share",
  "food_share",
  "fuel_share",
  "mmtl_share"
)

share_matrix <- as.matrix(
  annual_traits[, share_columns]
)

if (any(!is.finite(share_matrix))) {
  stop(
    "Non-finite values found in WDI merchandise-export shares."
  )
}

if (any(share_matrix < 0 | share_matrix > 100)) {
  stop(
    "At least one WDI merchandise-export share is outside [0, 100]."
  )
}

if (
  any(
    !is.finite(
      annual_traits$reserves_xgld_usd
    )
  ) ||
  any(
    annual_traits$reserves_xgld_usd < 0
  )
) {
  stop(
    "Invalid value found in FI.RES.XGLD.CD."
  )
}

if (
  any(
    !is.finite(
      annual_traits$gdp_current_usd
    )
  ) ||
  any(
    annual_traits$gdp_current_usd <= 0
  )
) {
  stop(
    "GDP must be finite and strictly positive."
  )
}

# ------------------------------------------------------------
# 10. Frozen constructions
# ------------------------------------------------------------

annual_traits <- annual_traits %>%
  mutate(
    nonenergy_comm =
      agri_share +
      food_share +
      mmtl_share,
    
    broad_comm =
      agri_share +
      food_share +
      fuel_share +
      mmtl_share,
    
    reserve_buffer =
      reserves_xgld_usd /
      gdp_current_usd
  )

constructed_columns <- c(
  "broad_comm",
  "nonenergy_comm",
  "reserve_buffer"
)

if (
  any(
    !is.finite(
      as.matrix(
        annual_traits[, constructed_columns]
      )
    )
  )
) {
  stop(
    "A constructed R2.1 variable contains a non-finite value."
  )
}

# This verifies only that the programmed constructions are
# algebraically self-consistent. It is not independent empirical
# evidence about the underlying WDI category definitions.

bridge_error <- max(
  abs(
    annual_traits$broad_comm -
      annual_traits$nonenergy_comm -
      annual_traits$fuel_share
  )
)

if (bridge_error > 1e-12) {
  stop(
    "The bridge construction self-consistency check failed: ",
    "broad_comm != nonenergy_comm + fuel_share. ",
    "Maximum absolute error = ",
    format(
      bridge_error,
      digits = 16
    )
  )
}

# This is a data-integrity bound implied by the frozen
# construction, not an empirical inclusion/exclusion threshold.

broad_upper_tolerance <- 1e-8

broad_above_100 <- annual_traits %>%
  filter(
    broad_comm >
      100 + broad_upper_tolerance
  ) %>%
  select(
    iso3,
    year,
    agri_share,
    food_share,
    fuel_share,
    mmtl_share,
    broad_comm
  )

n_broad_above_100 <-
  nrow(broad_above_100)

if (n_broad_above_100 > 0L) {
  print(broad_above_100)
  
  stop(
    "broad_comm exceeds 100 for ",
    n_broad_above_100,
    " country-year rows. ",
    "Check the WDI source values and category definitions ",
    "before writing any output."
  )
}

# ------------------------------------------------------------
# 11. Final annual output
# ------------------------------------------------------------

annual_output <- annual_traits %>%
  select(
    iso3,
    year,
    agri_share,
    food_share,
    fuel_share,
    mmtl_share,
    broad_comm,
    nonenergy_comm,
    reserves_xgld_usd,
    gdp_current_usd,
    reserve_buffer
  ) %>%
  arrange(
    iso3,
    year
  )

# No z-scores are constructed in this script.

forbidden_columns <- c(
  "broad_comm_z",
  "nonenergy_comm_z",
  "reserve_buffer_z"
)

if (
  any(
    forbidden_columns %in%
    names(annual_output)
  )
) {
  stop(
    "This script must not construct standardized variables."
  )
}

# ------------------------------------------------------------
# 12. Audit table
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
    "R2_1_01_construct_wdi_traits_annual.R",
  
  construction_stage =
    paste(
      "Annual construction only;",
      "no standardization, monthly expansion,",
      "panel merge, or regression"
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
  
  total_missing_raw_values =
    sum(
      is.na(
        as.matrix(
          annual_output[, raw_value_columns]
        )
      )
    ),
  
  total_missing_constructed_values =
    sum(
      is.na(
        as.matrix(
          annual_output[, constructed_columns]
        )
      )
    ),
  
  bridge_identity_max_abs_error =
    bridge_error,
  
  bridge_identity_interpretation =
    paste(
      "Construction self-consistency check only;",
      "not independent empirical evidence that the",
      "underlying WDI categories are mutually exclusive."
    ),
  
  n_broad_comm_above_100 =
    n_broad_above_100,
  
  broad_comm_bound_interpretation =
    paste(
      "Pre-write integrity gate: the script aborts if broad_comm",
      "exceeds 100 for any country-year, so this count is 0 by",
      "construction in any saved audit file."
    ),
  
  reserve_buffer_definition =
    paste(
      "FI.RES.XGLD.CD / NY.GDP.MKTP.CD;",
      "ratio; no multiplication by 100"
    ),
  
  commodity_definition =
    paste(
      "broad_comm = AGRI + FOOD + FUEL + MMTL;",
      "nonenergy_comm = AGRI + FOOD + MMTL"
    ),
  
  missing_value_rule =
    paste(
      "All six frozen WDI inputs are expected to be complete",
      "for the 20 countries over 2000-2022.",
      "The script aborts if any raw value is missing;",
      "no interpolation, extrapolation, or zero filling is performed."
    ),
  
  sha256_checks_passed =
    TRUE,
  
  source_hashes =
    source_hash_text
)

# ------------------------------------------------------------
# 13. Save paths
# ------------------------------------------------------------

annual_output_file <- file.path(
  project_root,
  "data",
  "clean_data",
  "wdi_competing_traits_annual.csv"
)

audit_output_file <- file.path(
  project_root,
  "results",
  "tables",
  "wdi_competing_traits_annual_audit.csv"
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
# 15. Print audit results
# ------------------------------------------------------------

cat(
  "\n============================================================\n",
  "R2.1 WDI annual competing traits completed\n",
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
  "\nVariable summaries:\n"
)

print(
  annual_output %>%
    summarise(
      across(
        c(
          broad_comm,
          nonenergy_comm,
          fuel_share,
          reserve_buffer
        ),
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