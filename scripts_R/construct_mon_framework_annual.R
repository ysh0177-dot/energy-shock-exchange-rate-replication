# ============================================================
# R2_1_04_construct_mon_framework_annual.R
#
# Construct annual mon_framework_cat from the frozen CMPF
# October 2024 workbook.
#
# Frozen four-category coding:
#   ERfix / ERTs -> exchange_rate_anchor
#   MTs          -> monetary_aggregate_target
#   ITs          -> inflation_targeting
#   MDC / MixedTs / UD / LSD / WSD / UASC -> other
#
# Frozen reference category:
#   inflation_targeting
#
# This script:
# - verifies the source SHA-256;
# - reads full menu and targvar from Excel cell A1 through the
#   complete used worksheet boundary;
# - constructs 20-country annual data for 2000–2022;
# - verifies targvar formulas, same-cell lineage and caches;
# - preserves the frozen CU stop rule;
# - does not perform monthly mapping, dummy encoding, panel
#   merging, standardization or regressions.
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
  "digest",
  "xml2"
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

script_rel <- "scripts_R/construct_mon_framework_annual.R"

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
# 3. Frozen sample, years and source-label crosswalk
# ------------------------------------------------------------

target_years <- 2000:2022

country_crosswalk <- tibble::tribble(
  ~iso3, ~source_country_normalized,
  "AUS", "Australia",
  "BRA", "Brazil",
  "CAN", "Canada",
  "CHL", "Chile",
  "COL", "Colombia",
  "GBR", "UK",
  "IDN", "Indonesia",
  "IND", "India",
  "JPN", "Japan",
  "KAZ", "Kazakhstan",
  "KOR", "Korea, Rep (south)",
  "MEX", "Mexico",
  "NOR", "Norway",
  "NZL", "New Zealand",
  "PER", "Peru",
  "PHL", "Philippines",
  "POL", "Poland",
  "THA", "Thailand",
  "TUR", "Turkey",
  "ZAF", "South Africa"
)

target_iso3 <- country_crosswalk$iso3

expected_country_year_rows <-
  length(target_iso3) *
  length(target_years)

if (expected_country_year_rows != 460L) {
  stop(
    "Internal error: expected country-year count is not 460."
  )
}

if (nrow(country_crosswalk) != 20L) {
  stop(
    "The frozen CMPF country crosswalk must contain ",
    "exactly 20 countries."
  )
}

if (anyDuplicated(country_crosswalk$iso3) > 0L) {
  stop(
    "Duplicate ISO3 codes were found in the CMPF crosswalk."
  )
}

if (
  anyDuplicated(
    country_crosswalk$source_country_normalized
  ) > 0L
) {
  stop(
    "Duplicate normalized source labels were found ",
    "in the CMPF crosswalk."
  )
}

# ------------------------------------------------------------
# 4. Frozen source file and SHA-256
# ------------------------------------------------------------

source_file_name <-
  "globalclassification_update_2024_1.xlsx"

expected_sha256 <- paste0(
  "7c4a8a41e5f6144d5d731d71",
  "fd93ef5f7176421238ab62eb",
  "2c79238789f334da"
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
    "Original CMPF workbook not found under data/raw_data: ",
    source_file_name
  )
}

if (length(source_matches) > 1L) {
  stop(
    "More than one copy of the CMPF workbook was found: ",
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
    "The CMPF workbook failed the frozen SHA-256 check.\n",
    "Expected: ",
    tolower(expected_sha256),
    "\nObserved: ",
    observed_sha256
  )
}

cat(
  "The CMPF workbook passed the frozen SHA-256 check.\n"
)

# ------------------------------------------------------------
# 5. Helper functions
# ------------------------------------------------------------

normalize_text <- function(x) {
  output <- trimws(
    as.character(x)
  )
  
  output[
    is.na(output) |
      output == ""
  ] <- NA_character_
  
  output
}

coerce_year_strict <- function(x, label) {
  raw_text <- normalize_text(x)
  
  converted <- suppressWarnings(
    as.numeric(raw_text)
  )
  
  bad <-
    !is.na(raw_text) &
    is.na(converted)
  
  if (any(bad)) {
    stop(
      "Numeric conversion failed for ",
      label,
      ". Example values: ",
      paste(
        head(
          unique(raw_text[bad]),
          5L
        ),
        collapse = " | "
      )
    )
  }
  
  noninteger <-
    !is.na(converted) &
    converted != floor(converted)
  
  if (any(noninteger)) {
    stop(
      "Non-integer values were found in ",
      label,
      "."
    )
  }
  
  as.integer(converted)
}

excel_column_letter <- function(column_number) {
  if (
    length(column_number) != 1L ||
    is.na(column_number) ||
    column_number < 1L
  ) {
    stop(
      "Invalid Excel column number."
    )
  }
  
  result <- ""
  n <- as.integer(column_number)
  
  while (n > 0L) {
    remainder <- (n - 1L) %% 26L
    
    result <- paste0(
      LETTERS[remainder + 1L],
      result
    )
    
    n <- (n - 1L) %/% 26L
  }
  
  result
}

same_character_value <- function(x, y) {
  (is.na(x) & is.na(y)) |
    (
      !is.na(x) &
        !is.na(y) &
        x == y
    )
}

# ------------------------------------------------------------
# 6. Frozen source-code crosswalk
# ------------------------------------------------------------

erfix_codes <- c(
  "PERF",
  "AERF",
  "PCB"
)

erts_codes <- c(
  "ACB",
  "FERT",
  "FCERT",
  "LERT",
  "LCERT"
)

mts_codes <- c(
  "FMT",
  "FCMT",
  "LMT",
  "LCMT"
)

its_codes <- c(
  "FIT",
  "FCIT",
  "LIT",
  "LCIT"
)

mixed_codes <- c(
  "MwERT",
  "ERwMT",
  "M&ERT",
  "MwIT",
  "IwMT",
  "M&IT",
  "IwERT",
  "ERwIT",
  "I&ERT",
  "ER&M&IT"
)

full_menu_to_targvar <- tibble::tibble(
  full_menu_code = c(
    erfix_codes,
    erts_codes,
    mts_codes,
    its_codes,
    "MDC",
    mixed_codes,
    "UD",
    "LSD",
    "WSD",
    "UASC",
    "X",
    "CU",
    "<blank>"
  ),
  
  targvar_expected = c(
    rep("ERfix", length(erfix_codes)),
    rep("ERTs", length(erts_codes)),
    rep("MTs", length(mts_codes)),
    rep("ITs", length(its_codes)),
    "MDC",
    rep("MixedTs", length(mixed_codes)),
    "UD",
    "LSD",
    "WSD",
    "UASC",
    NA_character_,
    NA_character_,
    NA_character_
  ),
  
  mon_framework_cat = c(
    rep(
      "exchange_rate_anchor",
      length(erfix_codes)
    ),
    rep(
      "exchange_rate_anchor",
      length(erts_codes)
    ),
    rep(
      "monetary_aggregate_target",
      length(mts_codes)
    ),
    rep(
      "inflation_targeting",
      length(its_codes)
    ),
    "other",
    rep(
      "other",
      length(mixed_codes)
    ),
    rep("other", 4L),
    NA_character_,
    NA_character_,
    NA_character_
  ),
  
  handling_rule = c(
    rep(
      "Mechanical CMPF target-variable aggregation",
      length(
        c(
          erfix_codes,
          erts_codes,
          mts_codes,
          its_codes,
          "MDC",
          mixed_codes,
          "UD",
          "LSD",
          "WSD",
          "UASC"
        )
      )
    ),
    "Source missing code; preserve as missing",
    paste(
      "Workbook exception:",
      "stop if targvar is blank and full menu is CU"
    ),
    "True blank; preserve as missing"
  )
)

if (
  anyDuplicated(
    full_menu_to_targvar$full_menu_code
  ) > 0L
) {
  stop(
    "Duplicate full menu codes were found ",
    "in the frozen crosswalk."
  )
}

derive_targvar <- function(full_menu_code) {
  code <- normalize_text(
    full_menu_code
  )
  
  if (is.na(code)) {
    return(NA_character_)
  }
  
  match_row <- match(
    code,
    full_menu_to_targvar$full_menu_code
  )
  
  if (is.na(match_row)) {
    stop(
      "An unregistered full menu code was encountered: ",
      code
    )
  }
  
  full_menu_to_targvar$targvar_expected[
    match_row
  ]
}

map_targvar_to_category <- function(targvar_value) {
  value <- normalize_text(
    targvar_value
  )
  
  if (is.na(value)) {
    return(NA_character_)
  }
  
  if (
    value %in%
    c(
      "ERfix",
      "ERTs"
    )
  ) {
    return(
      "exchange_rate_anchor"
    )
  }
  
  if (value == "MTs") {
    return(
      "monetary_aggregate_target"
    )
  }
  
  if (value == "ITs") {
    return(
      "inflation_targeting"
    )
  }
  
  if (
    value %in%
    c(
      "MDC",
      "MixedTs",
      "UD",
      "LSD",
      "WSD",
      "UASC"
    )
  ) {
    return(
      "other"
    )
  }
  
  stop(
    "An unregistered targvar value was encountered: ",
    value
  )
}

# ------------------------------------------------------------
# 7. Verify workbook sheets and tabular headers
# ------------------------------------------------------------

required_sheets <- c(
  "full menu",
  "targvar"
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
    "The CMPF workbook is missing required sheet(s): ",
    paste(missing_sheets, collapse = ", ")
  )
}

# Anchor at Excel cell A1 while leaving the lower-right
# boundary open. Therefore:
#
#   tibble row number == Excel worksheet row number
#
# The complete used worksheet is read before selecting A:AY.

open_ended_a1_range <- readxl::cell_limits(
  c(1L, 1L),
  c(NA_integer_, NA_integer_)
)

full_menu_sheet_raw <- readxl::read_excel(
  workbook_path,
  sheet = "full menu",
  range = open_ended_a1_range,
  col_names = FALSE,
  col_types = "text",
  .name_repair = "minimal"
)

targvar_sheet_raw <- readxl::read_excel(
  workbook_path,
  sheet = "targvar",
  range = open_ended_a1_range,
  col_names = FALSE,
  col_types = "text",
  .name_repair = "minimal"
)

if (ncol(full_menu_sheet_raw) < 51L) {
  stop(
    "The complete full menu sheet contains fewer than ",
    "the required 51 columns A:AY."
  )
}

if (ncol(targvar_sheet_raw) < 51L) {
  stop(
    "The complete targvar sheet contains fewer than ",
    "the required 51 columns A:AY."
  )
}

full_menu_raw <- full_menu_sheet_raw[
  ,
  1L:51L,
  drop = FALSE
]

targvar_raw <- targvar_sheet_raw[
  ,
  1L:51L,
  drop = FALSE
]

if (ncol(full_menu_raw) != 51L) {
  stop(
    "The full menu tabular extraction did not contain ",
    "exactly 51 columns."
  )
}

if (ncol(targvar_raw) != 51L) {
  stop(
    "The targvar tabular extraction did not contain ",
    "exactly 51 columns."
  )
}

if (
  normalize_text(
    full_menu_raw[[1L]][1L]
  ) != "country"
) {
  stop(
    "The full menu table header was not found at Excel cell A1."
  )
}

if (
  normalize_text(
    targvar_raw[[1L]][1L]
  ) != "country"
) {
  stop(
    "The targvar table header was not found at Excel cell A1."
  )
}

full_menu_years <- coerce_year_strict(
  unlist(
    full_menu_raw[
      1L,
      2L:51L
    ],
    use.names = FALSE
  ),
  "full menu year headers"
)

targvar_years <- coerce_year_strict(
  unlist(
    targvar_raw[
      1L,
      2L:51L
    ],
    use.names = FALSE
  ),
  "targvar year headers"
)

if (
  !identical(
    full_menu_years,
    1974:2023
  )
) {
  stop(
    "The full menu year headers are not exactly 1974–2023."
  )
}

if (
  !identical(
    targvar_years,
    1974:2023
  )
) {
  stop(
    "The targvar year headers are not exactly 1974–2023."
  )
}

if (
  !identical(
    full_menu_years,
    targvar_years
  )
) {
  stop(
    "The full menu and targvar year headers differ."
  )
}

target_year_columns <- match(
  target_years,
  full_menu_years
) + 1L

if (anyNA(target_year_columns)) {
  stop(
    "At least one target year is absent ",
    "from the CMPF workbook."
  )
}

# ------------------------------------------------------------
# 8. Resolve target-country rows
# ------------------------------------------------------------

full_menu_country_raw <- as.character(
  full_menu_raw[[1L]]
)

targvar_country_raw <- as.character(
  targvar_raw[[1L]]
)

full_menu_country_normalized <- normalize_text(
  full_menu_country_raw
)

targvar_country_normalized <- normalize_text(
  targvar_country_raw
)

find_unique_country_row <- function(
    normalized_names,
    required_label,
    sheet_name
) {
  matches <- which(
    normalized_names ==
      required_label
  )
  
  if (length(matches) == 0L) {
    stop(
      "Country label not found in ",
      sheet_name,
      ": ",
      required_label
    )
  }
  
  if (length(matches) > 1L) {
    stop(
      "Country label is not unique in ",
      sheet_name,
      ": ",
      required_label
    )
  }
  
  matches[1L]
}

country_rows <- country_crosswalk %>%
  rowwise() %>%
  mutate(
    full_menu_row =
      find_unique_country_row(
        full_menu_country_normalized,
        source_country_normalized,
        "full menu"
      ),
    
    targvar_row =
      find_unique_country_row(
        targvar_country_normalized,
        source_country_normalized,
        "targvar"
      ),
    
    full_menu_source_label =
      full_menu_country_raw[
        full_menu_row
      ],
    
    targvar_source_label =
      targvar_country_raw[
        targvar_row
      ]
  ) %>%
  ungroup()

row_position_mismatches <- country_rows %>%
  filter(
    full_menu_row != targvar_row
  )

if (nrow(row_position_mismatches) > 0L) {
  print(row_position_mismatches)
  
  stop(
    "At least one target country occupies different rows ",
    "in full menu and targvar; same-address formula checking ",
    "cannot proceed."
  )
}

normalized_label_mismatches <- country_rows %>%
  filter(
    normalize_text(
      full_menu_source_label
    ) != source_country_normalized |
      normalize_text(
        targvar_source_label
      ) != source_country_normalized
  )

if (nrow(normalized_label_mismatches) > 0L) {
  print(normalized_label_mismatches)
  
  stop(
    "At least one frozen CMPF country label failed ",
    "the exact normalized-label check."
  )
}

# ------------------------------------------------------------
# 9. Extract targvar formulas from the XLSX XML
# ------------------------------------------------------------

extract_sheet_formulas <- function(
    xlsx_path,
    sheet_name
) {
  extraction_dir <- tempfile(
    pattern = "cmpf_xlsx_"
  )
  
  dir.create(
    extraction_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  on.exit(
    unlink(
      extraction_dir,
      recursive = TRUE,
      force = TRUE
    ),
    add = TRUE
  )
  
  extracted_files <- utils::unzip(
    xlsx_path,
    exdir = extraction_dir
  )
  
  if (length(extracted_files) == 0L) {
    stop(
      "The CMPF XLSX archive could not be extracted."
    )
  }
  
  workbook_xml_path <- file.path(
    extraction_dir,
    "xl",
    "workbook.xml"
  )
  
  relationships_path <- file.path(
    extraction_dir,
    "xl",
    "_rels",
    "workbook.xml.rels"
  )
  
  if (
    !file.exists(workbook_xml_path) ||
    !file.exists(relationships_path)
  ) {
    stop(
      "Required XLSX workbook metadata files are missing."
    )
  }
  
  workbook_doc <- xml2::read_xml(
    workbook_xml_path
  )
  
  xml2::xml_ns_strip(
    workbook_doc
  )
  
  sheet_nodes <- xml2::xml_find_all(
    workbook_doc,
    ".//sheet"
  )
  
  sheet_names <- xml2::xml_attr(
    sheet_nodes,
    "name"
  )
  
  target_sheet_index <- which(
    sheet_names == sheet_name
  )
  
  if (length(target_sheet_index) != 1L) {
    stop(
      "Could not uniquely resolve the XLSX relationship ",
      "for sheet: ",
      sheet_name
    )
  }
  
  sheet_attributes <- xml2::xml_attrs(
    sheet_nodes[[target_sheet_index]]
  )
  
  relationship_id_candidates <-
    sheet_attributes[
      grepl(
        "(^|:)id$",
        names(sheet_attributes),
        ignore.case = TRUE
      )
    ]
  
  if (
    length(
      relationship_id_candidates
    ) != 1L
  ) {
    stop(
      "Could not uniquely identify the relationship ID ",
      "for sheet: ",
      sheet_name
    )
  }
  
  relationship_id <- unname(
    relationship_id_candidates[1L]
  )
  
  relationships_doc <- xml2::read_xml(
    relationships_path
  )
  
  xml2::xml_ns_strip(
    relationships_doc
  )
  
  relationship_nodes <- xml2::xml_find_all(
    relationships_doc,
    ".//Relationship"
  )
  
  matching_relationships <- relationship_nodes[
    xml2::xml_attr(
      relationship_nodes,
      "Id"
    ) == relationship_id
  ]
  
  if (length(matching_relationships) != 1L) {
    stop(
      "Could not uniquely resolve the worksheet XML ",
      "for sheet: ",
      sheet_name
    )
  }
  
  worksheet_target <- xml2::xml_attr(
    matching_relationships[[1L]],
    "Target"
  )
  
  if (
    is.na(worksheet_target) ||
    worksheet_target == ""
  ) {
    stop(
      "The worksheet relationship target is empty."
    )
  }
  
  worksheet_target <- sub(
    "^/",
    "",
    worksheet_target
  )
  
  if (
    grepl(
      "^xl/",
      worksheet_target
    )
  ) {
    worksheet_xml_path <- file.path(
      extraction_dir,
      worksheet_target
    )
  } else {
    worksheet_xml_path <- file.path(
      extraction_dir,
      "xl",
      worksheet_target
    )
  }
  
  if (!file.exists(worksheet_xml_path)) {
    stop(
      "Resolved worksheet XML file does not exist: ",
      worksheet_xml_path
    )
  }
  
  worksheet_doc <- xml2::read_xml(
    worksheet_xml_path
  )
  
  xml2::xml_ns_strip(
    worksheet_doc
  )
  
  formula_cells <- xml2::xml_find_all(
    worksheet_doc,
    ".//c[f]"
  )
  
  formula_nodes <- xml2::xml_find_first(
    formula_cells,
    "f"
  )
  
  formula_text <- xml2::xml_text(
    formula_nodes
  )
  
  formula_type_attribute <- xml2::xml_attr(
    formula_nodes,
    "t"
  )
  
  formula_status <- dplyr::case_when(
    formula_type_attribute == "shared" &
      formula_text == "" ~
      "formula_shared_stub",
    
    formula_type_attribute == "shared" &
      formula_text != "" ~
      "formula_shared_master",
    
    formula_text == "" ~
      "formula_empty_nonshared",
    
    TRUE ~
      "formula_inline"
  )
  
  tibble::tibble(
    cell_address = toupper(
      xml2::xml_attr(
        formula_cells,
        "r"
      )
    ),
    
    formula_type_attribute =
      ifelse(
        is.na(formula_type_attribute),
        "none",
        formula_type_attribute
      ),
    
    formula_status =
      formula_status,
    
    formula_text =
      formula_text
  )
}

targvar_formulas <- extract_sheet_formulas(
  workbook_path,
  "targvar"
)

if (
  anyDuplicated(
    targvar_formulas$cell_address
  ) > 0L
) {
  stop(
    "Duplicate targvar formula-cell addresses were found ",
    "in the XLSX XML."
  )
}

extract_full_menu_references <- function(
    formula_text
) {
  if (
    is.na(formula_text) ||
    formula_text == ""
  ) {
    return(
      character()
    )
  }
  
  reference_pattern <-
    "'full menu'!\\$?[A-Z]{1,3}\\$?[0-9]+"
  
  matches <- gregexpr(
    reference_pattern,
    formula_text,
    perl = TRUE
  )
  
  raw_references <- regmatches(
    formula_text,
    matches
  )[[1L]]
  
  toupper(
    gsub(
      "\\$",
      "",
      sub(
        "^'full menu'!",
        "",
        raw_references
      )
    )
  )
}

# ------------------------------------------------------------
# 10. Build 20-country × 2000–2022 lineage
# ------------------------------------------------------------

lineage_rows <- vector(
  "list",
  expected_country_year_rows
)

row_counter <- 0L

for (
  country_index in
  seq_len(
    nrow(country_rows)
  )
) {
  country_info <- country_rows[
    country_index,
  ]
  
  source_row <-
    country_info$targvar_row
  
  for (
    year_index in
    seq_along(target_years)
  ) {
    row_counter <- row_counter + 1L
    
    year_value <-
      target_years[year_index]
    
    column_number <-
      target_year_columns[year_index]
    
    cell_address <- paste0(
      excel_column_letter(
        column_number
      ),
      source_row
    )
    
    formula_match <- match(
      cell_address,
      targvar_formulas$cell_address
    )
    
    if (is.na(formula_match)) {
      formula_type_attribute <-
        NA_character_
      
      formula_status <-
        "formula_absent"
      
      formula_text <-
        NA_character_
    } else {
      formula_type_attribute <-
        targvar_formulas$formula_type_attribute[
          formula_match
        ]
      
      formula_status <-
        targvar_formulas$formula_status[
          formula_match
        ]
      
      formula_text <-
        targvar_formulas$formula_text[
          formula_match
        ]
    }
    
    full_menu_code <- normalize_text(
      full_menu_raw[
        source_row,
        column_number
      ][[1L]]
    )
    
    targvar_cached <- normalize_text(
      targvar_raw[
        source_row,
        column_number
      ][[1L]]
    )
    
    independent_targvar <- derive_targvar(
      full_menu_code
    )
    
    formula_references <-
      extract_full_menu_references(
        formula_text
      )
    
    formula_reference_passed <-
      length(formula_references) > 0L &&
      all(
        formula_references ==
          cell_address
      )
    
    cache_mapping_passed <-
      same_character_value(
        targvar_cached,
        independent_targvar
      )
    
    mon_framework_cat <-
      map_targvar_to_category(
        targvar_cached
      )
    
    lineage_rows[[row_counter]] <-
      tibble::tibble(
        iso3 =
          country_info$iso3,
        
        source_country =
          country_info$targvar_source_label,
        
        year =
          year_value,
        
        source_row =
          source_row,
        
        source_column =
          column_number,
        
        full_menu_cell =
          cell_address,
        
        targvar_cell =
          cell_address,
        
        full_menu_code =
          full_menu_code,
        
        targvar_cached =
          targvar_cached,
        
        independently_derived_targvar =
          independent_targvar,
        
        formula_type_attribute =
          formula_type_attribute,
        
        formula_status =
          formula_status,
        
        formula_text =
          formula_text,
        
        formula_reference_passed =
          formula_reference_passed,
        
        cache_mapping_passed =
          cache_mapping_passed,
        
        mon_framework_cat =
          mon_framework_cat
      )
  }
}

lineage_output <- bind_rows(
  lineage_rows
) %>%
  arrange(
    iso3,
    year
  )

if (
  nrow(lineage_output) !=
  expected_country_year_rows
) {
  stop(
    "The lineage table does not contain exactly 460 rows."
  )
}

# ------------------------------------------------------------
# 11. Formula, cache, code and CU guards
# ------------------------------------------------------------

formula_encoding_failures <- lineage_output %>%
  filter(
    formula_status !=
      "formula_inline"
  )

if (
  nrow(
    formula_encoding_failures
  ) > 0L
) {
  print(
    formula_encoding_failures %>%
      select(
        iso3,
        year,
        targvar_cell,
        formula_type_attribute,
        formula_status,
        formula_text
      ) %>%
      slice_head(
        n = 20L
      )
  )
  
  stop(
    "At least one target targvar cell does not contain ",
    "the ordinary inline formula encoding verified in the ",
    "frozen source workbook."
  )
}

formula_reference_failures <- lineage_output %>%
  filter(
    !formula_reference_passed
  )

if (
  nrow(
    formula_reference_failures
  ) > 0L
) {
  print(
    formula_reference_failures %>%
      select(
        iso3,
        year,
        targvar_cell,
        formula_text
      ) %>%
      slice_head(
        n = 20L
      )
  )
  
  stop(
    "At least one targvar formula does not refer exclusively ",
    "to the same-address full menu cell."
  )
}

cu_guard_failures <- lineage_output %>%
  filter(
    full_menu_code == "CU",
    is.na(targvar_cached)
  )

if (
  nrow(
    cu_guard_failures
  ) > 0L
) {
  print(
    cu_guard_failures %>%
      select(
        iso3,
        source_country,
        year,
        full_menu_cell,
        full_menu_code,
        targvar_cached
      )
  )
  
  stop(
    "CMPF workbook exception encountered: targvar is blank ",
    "while full menu is CU. Do not treat CU as an original ",
    "missing value and do not repair it automatically."
  )
}

cache_mapping_failures <- lineage_output %>%
  filter(
    !cache_mapping_passed
  )

if (
  nrow(
    cache_mapping_failures
  ) > 0L
) {
  print(
    cache_mapping_failures %>%
      select(
        iso3,
        year,
        full_menu_code,
        targvar_cached,
        independently_derived_targvar,
        targvar_cell
      ) %>%
      slice_head(
        n = 20L
      )
  )
  
  stop(
    "At least one targvar cached value does not agree with ",
    "the independently applied frozen full menu mapping."
  )
}

# ------------------------------------------------------------
# 12. Coverage and category checks
# ------------------------------------------------------------

missing_countries <- setdiff(
  target_iso3,
  unique(
    lineage_output$iso3
  )
)

if (length(missing_countries) > 0L) {
  stop(
    "Missing target countries in the CMPF output: ",
    paste(missing_countries, collapse = ", ")
  )
}

unexpected_countries <- setdiff(
  unique(
    lineage_output$iso3
  ),
  target_iso3
)

if (length(unexpected_countries) > 0L) {
  stop(
    "Unexpected countries were retained: ",
    paste(unexpected_countries, collapse = ", ")
  )
}

duplicate_keys <- lineage_output %>%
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
    "in the CMPF annual output."
  )
}

country_coverage <- lineage_output %>%
  count(
    iso3,
    name = "n_years"
  ) %>%
  filter(
    n_years !=
      length(target_years)
  )

if (nrow(country_coverage) > 0L) {
  print(country_coverage)
  
  stop(
    "At least one target country does not have ",
    "exactly 23 annual rows."
  )
}

year_coverage <- lineage_output %>%
  count(
    year,
    name = "n_countries"
  ) %>%
  filter(
    n_countries !=
      length(target_iso3)
  )

if (nrow(year_coverage) > 0L) {
  print(year_coverage)
  
  stop(
    "At least one target year does not contain ",
    "exactly 20 countries."
  )
}

if (anyNA(lineage_output$targvar_cached)) {
  print(
    lineage_output %>%
      filter(
        is.na(targvar_cached)
      ) %>%
      select(
        iso3,
        source_country,
        year,
        full_menu_code,
        targvar_cached
      )
  )
  
  stop(
    "Unexpected missing targvar values were found in the ",
    "frozen 20-country 2000–2022 input. Missing values were ",
    "not filled or inferred."
  )
}

if (anyNA(lineage_output$mon_framework_cat)) {
  print(
    lineage_output %>%
      filter(
        is.na(mon_framework_cat)
      ) %>%
      select(
        iso3,
        year,
        full_menu_code,
        targvar_cached
      )
  )
  
  stop(
    "At least one annual observation could not be mapped ",
    "to the frozen four-category framework."
  )
}

allowed_categories <- c(
  "exchange_rate_anchor",
  "monetary_aggregate_target",
  "inflation_targeting",
  "other"
)

unexpected_categories <- setdiff(
  unique(
    lineage_output$mon_framework_cat
  ),
  allowed_categories
)

if (length(unexpected_categories) > 0L) {
  stop(
    "Unexpected final categories were generated: ",
    paste(unexpected_categories, collapse = ", ")
  )
}

# ------------------------------------------------------------
# 13. Final annual output
# ------------------------------------------------------------

annual_output <- lineage_output %>%
  select(
    iso3,
    year,
    mon_framework_cat
  ) %>%
  arrange(
    iso3,
    year
  )

expected_output_columns <- c(
  "iso3",
  "year",
  "mon_framework_cat"
)

if (
  !identical(
    names(annual_output),
    expected_output_columns
  )
) {
  stop(
    "The final annual output columns do not exactly match ",
    "the frozen output schema."
  )
}

forbidden_columns <- c(
  "mon_framework_cat_z",
  "year_lagged",
  "date",
  "oil_supply_shock_z",
  "energy_exposure_lag1y_z"
)

if (
  any(
    forbidden_columns %in%
    names(annual_output)
  )
) {
  stop(
    "Standardization, monthly mapping, core variables, ",
    "or model fields entered the annual output."
  )
}

# ------------------------------------------------------------
# 14. Category-support table
# ------------------------------------------------------------

category_support_rows <- lapply(
  allowed_categories,
  function(category_value) {
    category_data <- annual_output %>%
      filter(
        mon_framework_cat ==
          category_value
      )
    
    category_countries <- sort(
      unique(
        category_data$iso3
      )
    )
    
    category_years <- sort(
      unique(
        category_data$year
      )
    )
    
    tibble::tibble(
      mon_framework_cat =
        category_value,
      
      n_countries_ever =
        length(category_countries),
      
      country_list =
        if (length(category_countries) == 0L) {
          "none"
        } else {
          paste(
            category_countries,
            collapse = " | "
          )
        },
      
      n_country_years =
        nrow(category_data),
      
      n_years_observed =
        length(category_years),
      
      first_year_observed =
        if (length(category_years) == 0L) {
          NA_integer_
        } else {
          min(category_years)
        },
      
      last_year_observed =
        if (length(category_years) == 0L) {
          NA_integer_
        } else {
          max(category_years)
        }
    )
  }
)

category_support_output <- bind_rows(
  category_support_rows
)

# Category imbalance is recorded only.
# It does not trigger recoding, merging, deletion,
# or a change of reference category.

# ------------------------------------------------------------
# 15. Audit summary
# ------------------------------------------------------------

audit_output <- tibble::tibble(
  script =
    "R2_1_04_construct_mon_framework_annual.R",
  
  construction_stage =
    paste(
      "Annual categorical construction and formula-lineage audit;",
      "no monthly mapping, dummy creation, panel merge,",
      "or regression"
    ),
  
  source_database =
    paste(
      "Cobham Comparative Monetary Policy Frameworks",
      "(CMPF)"
    ),
  
  source_version =
    "October 2024 update, covering 1974–2023",
  
  source_workbook =
    basename(workbook_path),
  
  source_full_menu_sheet =
    "full menu",
  
  source_targvar_sheet =
    "targvar",
  
  full_menu_complete_sheet_rows =
    nrow(full_menu_sheet_raw),
  
  full_menu_complete_sheet_columns =
    ncol(full_menu_sheet_raw),
  
  targvar_complete_sheet_rows =
    nrow(targvar_sheet_raw),
  
  targvar_complete_sheet_columns =
    ncol(targvar_sheet_raw),
  
  frozen_tabular_columns =
    51L,
  
  source_year_range =
    "1974–2023",
  
  construction_year_range =
    "2000–2022",
  
  source_read_anchor =
    paste(
      "A1 anchored with an open bottom-right boundary;",
      "tibble row numbers therefore equal Excel row numbers"
    ),
  
  country_mapping_rule =
    paste(
      "Frozen exact normalized source-label-to-ISO3 crosswalk;",
      "no fuzzy matching;",
      "ISO3 is the sole downstream join key"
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
  
  total_missing_targvar =
    sum(
      is.na(
        lineage_output$targvar_cached
      )
    ),
  
  total_missing_mon_framework_cat =
    sum(
      is.na(
        annual_output$mon_framework_cat
      )
    ),
  
  target_formula_cells =
    nrow(lineage_output),
  
  target_formula_inline =
    sum(
      lineage_output$formula_status ==
        "formula_inline"
    ),
  
  target_formula_shared_master =
    sum(
      lineage_output$formula_status ==
        "formula_shared_master"
    ),
  
  target_formula_shared_stub =
    sum(
      lineage_output$formula_status ==
        "formula_shared_stub"
    ),
  
  target_formula_absent =
    sum(
      lineage_output$formula_status ==
        "formula_absent"
    ),
  
  formula_encoding_failures =
    nrow(formula_encoding_failures),
  
  formula_reference_failures =
    nrow(formula_reference_failures),
  
  cache_mapping_failures =
    nrow(cache_mapping_failures),
  
  cu_guard_failures =
    nrow(cu_guard_failures),
  
  formula_lineage_passed =
    TRUE,
  
  cache_mapping_passed =
    TRUE,
  
  four_category_crosswalk =
    paste(
      "ERfix/ERTs=exchange_rate_anchor;",
      "MTs=monetary_aggregate_target;",
      "ITs=inflation_targeting;",
      "MDC/MixedTs/UD/LSD/WSD/UASC=other"
    ),
  
  reference_category =
    "inflation_targeting",
  
  reference_category_rule =
    paste(
      "Frozen on conceptual grounds before viewing",
      "the target-sample category distribution"
    ),
  
  other_category_interpretation =
    paste(
      "Residual category containing frameworks outside",
      "the three clearly defined target types;",
      "no single mechanism is assigned to other"
    ),
  
  exchange_rate_anchor_boundary =
    paste(
      "CMPF monetary-policy-framework category;",
      "not the excluded fx_regime exchange-rate-arrangement variable"
    ),
  
  category_size_rule =
    paste(
      "No automatic deletion, merging, or reference-category",
      "change based on category size or imbalance"
    ),
  
  missing_value_rule =
    paste(
      "Original missing values are preserved;",
      "no interpolation, extrapolation, inference, or filling;",
      "the frozen target input is expected to be complete"
    ),
  
  cu_exception_rule =
    paste(
      "If targvar is blank while full menu is CU,",
      "the script stops and performs no automatic repair"
    ),
  
  annual_mapping_status =
    paste(
      "Not performed in this script;",
      "CMPF year y will later be assigned to all 12 months of y+1"
    ),
  
  standardization_status =
    paste(
      "Not applicable;",
      "mon_framework_cat is categorical and will not be z-scored"
    ),
  
  dummy_encoding_status =
    paste(
      "Not performed in this script;",
      "later models must use inflation_targeting as reference"
    ),
  
  downstream_merge_selection_rule =
    paste(
      "Future merge must explicitly select",
      "iso3, year, and mon_framework_cat;",
      "selection or transformation by numeric column type is prohibited"
    ),
  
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
# 16. Output paths
# ------------------------------------------------------------

annual_output_file <- file.path(
  package_root,
  "data",
  "clean_data",
  "mon_framework_annual.csv"
)

lineage_output_file <- file.path(
  package_root,
  "results",
  "tables",
  "mon_framework_annual_lineage.csv"
)

crosswalk_output_file <- file.path(
  package_root,
  "results",
  "tables",
  "mon_framework_crosswalk.csv"
)

category_support_output_file <- file.path(
  package_root,
  "results",
  "tables",
  "mon_framework_annual_category_support.csv"
)

audit_output_file <- file.path(
  package_root,
  "results",
  "tables",
  "mon_framework_annual_audit.csv"
)

output_directories <- unique(
  dirname(
    c(
      annual_output_file,
      lineage_output_file,
      crosswalk_output_file,
      category_support_output_file,
      audit_output_file
    )
  )
)

for (output_directory in output_directories) {
  dir.create(
    output_directory,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# ------------------------------------------------------------
# 17. Write only after every check has passed
# ------------------------------------------------------------

readr::write_csv(
  annual_output,
  annual_output_file,
  na = ""
)

readr::write_csv(
  lineage_output,
  lineage_output_file,
  na = ""
)

readr::write_csv(
  full_menu_to_targvar,
  crosswalk_output_file,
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
# 18. Print results
# ------------------------------------------------------------

cat(
  "\n============================================================\n",
  "R2.1 annual mon_framework_cat construction completed\n",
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
  "Lineage output: ",
  lineage_output_file,
  "\n",
  sep = ""
)

cat(
  "Crosswalk output: ",
  crosswalk_output_file,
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
  "\nAnnual category support:\n"
)

print(
  category_support_output,
  width = Inf
)