# ============================================================================
# scripts_R/10_prepare_external_balance_monthly.R
#
# CURRENT STAGE: IN-MEMORY RECONSTRUCTION AND AUDIT ONLY
#
# Run from the replication package root.
#
# Construction:
#   - Fixed 20-country sample.
#   - Annual observations restricted to 2000-2023.
#   - Each annual observation mapped to 12 monthly rows.
#   - One-year lag matched by country, previous year, and same month.
#
# Boundaries:
#   - No interpolation, standardization, panel merge, or estimation.
#   - This script performs no explicit file writes, modifications, or deletions
#     inside the project or replication package.
#   - Dependency-managed session temporary files are not covered by this claim.
#   - No country-specific numeric or formatting adjustments.
#   - No claim about the software or operation order originally used.
#
# Dependencies: readr, digest
# No automatic package installation.
#
# Future disk-test location, if separately authorized:
#   tests/external_balance_rebuild/
# ============================================================================

main <- function() {
  
  # --------------------------------------------------------------------------
  # 1. Helpers and dependencies
  # --------------------------------------------------------------------------
  
  fail <- function(...) {
    stop(..., call. = FALSE)
  }
  
  for (pkg in c("readr", "digest")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      fail("Required package is not installed: ", pkg)
    }
  }
  
  csv_locale <- readr::locale(
    encoding = "UTF-8",
    decimal_mark = "."
  )
  
  sha256_file <- function(path) {
    digest::digest(
      object = path,
      algo = "sha256",
      serialize = FALSE,
      file = TRUE
    )
  }
  
  sha256_raw <- function(bytes) {
    digest::digest(
      object = bytes,
      algo = "sha256",
      serialize = FALSE
    )
  }
  
  read_csv_chars <- function(
    input,
    label,
    allow_one_empty_trailing_column = FALSE
  ) {
    
    x <- suppressWarnings(
      readr::read_csv(
        file = input,
        col_types = readr::cols(
          .default = readr::col_character()
        ),
        locale = csv_locale,
        na = character(),
        trim_ws = FALSE,
        name_repair = "minimal",
        show_col_types = FALSE,
        progress = FALSE
      )
    )
    
    parsing_problems <- readr::problems(x)
    
    if (nrow(parsing_problems) > 0L) {
      print(utils::head(parsing_problems, 10L))
      fail("CSV parsing problems in: ", label)
    }
    
    if (anyNA(names(x))) {
      fail("Missing column name in: ", label)
    }
    
    empty_names <- which(names(x) == "")
    
    if (length(empty_names) > 0L) {
      
      allowed_shape <-
        isTRUE(allow_one_empty_trailing_column) &&
        length(empty_names) == 1L &&
        empty_names == ncol(x)
      
      if (!allowed_shape) {
        fail(
          "Unexpected empty column name(s) in: ",
          label
        )
      }
      
      trailing_values <- x[[ncol(x)]]
      
      entirely_empty <- all(
        is.na(trailing_values) | trailing_values == ""
      )
      
      if (!entirely_empty) {
        fail(
          "Unnamed trailing column contains data in: ",
          label
        )
      }
      
      x <- x[, -ncol(x), drop = FALSE]
      
      cat(
        "Removed exactly one empty unnamed trailing column from: ",
        label, "\n",
        sep = ""
      )
    }
    
    if (anyDuplicated(names(x))) {
      fail("Duplicate column names in: ", label)
    }
    
    as.data.frame(x, stringsAsFactors = FALSE)
  }
  
  parse_numeric <- function(x, label, missing_tokens) {
    
    text <- trimws(as.character(x))
    
    if (!("" %in% missing_tokens) &&
        any(!is.na(text) & text == "")) {
      fail("Unexpected empty numeric field in: ", label)
    }
    
    missing <- is.na(text) | text %in% missing_tokens
    text[missing] <- NA_character_
    
    value <- suppressWarnings(
      readr::parse_double(
        text,
        na = character(),
        locale = csv_locale,
        trim_ws = FALSE
      )
    )
    
    parsing_problems <- readr::problems(value)
    
    if (nrow(parsing_problems) > 0L) {
      print(utils::head(parsing_problems, 10L))
      fail("Invalid numeric text in: ", label)
    }
    
    if (any(!is.na(value) & !is.finite(value))) {
      fail("Non-finite numeric value in: ", label)
    }
    
    value
  }
  
  same_numeric <- function(x, y) {
    
    if (length(x) != length(y)) {
      return(FALSE)
    }
    
    if (!identical(is.na(x), is.na(y))) {
      return(FALSE)
    }
    
    observed <- !is.na(x)
    
    all(x[observed] == y[observed])
  }
  
  numeric_diagnostic <- function(x, y, variable) {
    
    both_observed <- !is.na(x) & !is.na(y)
    
    mismatch <- xor(is.na(x), is.na(y))
    
    mismatch[both_observed] <-
      x[both_observed] != y[both_observed]
    
    data.frame(
      variable = variable,
      missing_pattern_equal = identical(is.na(x), is.na(y)),
      numeric_exact_equal = same_numeric(x, y),
      mismatched_rows = sum(mismatch),
      max_abs_difference = if (any(both_observed)) {
        max(abs(x[both_observed] - y[both_observed]))
      } else {
        NA_real_
      },
      stringsAsFactors = FALSE
    )
  }
  
  check_text <- function(x, label) {
    if (anyNA(x) || any(trimws(x) == "")) {
      fail("Missing or empty text in: ", label)
    }
  }
  
  make_key <- function(x) {
    paste(x$iso3, x$date, sep = "|")
  }
  
  encode_csv <- function(x) {
    
    # rawConnection is an in-memory connection, not a disk file.
    con <- rawConnection(raw(), open = "wb")
    on.exit(close(con), add = TRUE)
    
    readr::write_csv(
      x,
      file = con,
      na = "NA",
      append = FALSE,
      col_names = TRUE,
      quote = "needed",
      escape = "double",
      eol = "\n",
      num_threads = 1L,
      progress = FALSE
    )
    
    rawConnectionValue(con)
  }
  
  report_numeric_differences <- function(
    candidate,
    aligned_reference,
    value_columns,
    limit = 20L
  ) {
    
    parts <- lapply(
      value_columns,
      function(column) {
        
        reference_value <- parse_numeric(
          aligned_reference[[column]],
          label = paste0("difference report: ", column),
          missing_tokens = "NA"
        )
        
        candidate_value <- candidate[[column]]
        
        both_observed <-
          !is.na(reference_value) & !is.na(candidate_value)
        
        mismatch <- xor(
          is.na(reference_value),
          is.na(candidate_value)
        )
        
        mismatch[both_observed] <-
          reference_value[both_observed] !=
          candidate_value[both_observed]
        
        rows <- which(mismatch)
        
        data.frame(
          key = make_key(candidate)[rows],
          variable = rep(column, length(rows)),
          reference_text = aligned_reference[[column]][rows],
          reference_value = reference_value[rows],
          candidate_value = candidate_value[rows],
          absolute_difference = abs(
            reference_value[rows] - candidate_value[rows]
          ),
          stringsAsFactors = FALSE
        )
      }
    )
    
    details <- do.call(rbind, parts)
    rownames(details) <- NULL
    
    cat(
      "\nNumeric mismatches (variable-by-row count):",
      nrow(details),
      "\n"
    )
    
    if (nrow(details) > 0L) {
      cat(
        "First",
        min(limit, nrow(details)),
        "numeric mismatches:\n"
      )
      
      # Display precision only; this does not change values or CSV encoding.
      print(
        utils::head(details, limit),
        row.names = FALSE,
        digits = 17
      )
    }
    
    invisible(details)
  }
  
  report_byte_line_differences <- function(
    reference_bytes,
    candidate_bytes,
    limit = 20L
  ) {
    
    split_raw_lines <- function(bytes) {
      
      if (length(bytes) == 0L) {
        return(list())
      }
      
      # Include each LF byte in its physical line.
      # Preserve CR bytes, BOM bytes, and the presence/absence of final LF.
      ends <- which(bytes == as.raw(0x0a))
      
      if (length(ends) == 0L ||
          utils::tail(ends, 1L) < length(bytes)) {
        ends <- c(ends, length(bytes))
      }
      
      starts <- c(
        1L,
        utils::head(ends, -1L) + 1L
      )
      
      lapply(
        seq_along(ends),
        function(i) {
          bytes[seq.int(starts[i], ends[i])]
        }
      )
    }
    
    get_line <- function(lines, i) {
      if (i <= length(lines)) {
        lines[[i]]
      } else {
        NULL
      }
    }
    
    render_line <- function(bytes) {
      
      if (is.null(bytes)) {
        return("<NO LINE>")
      }
      
      text <- rawToChar(bytes)
      Encoding(text) <- "UTF-8"
      
      # Make a UTF-8 BOM visible in the console report.
      text <- sub(
        "^\ufeff",
        "<UTF-8-BOM>",
        text
      )
      
      # Show LF and CR explicitly as escaped text.
      encodeString(text, quote = "\"")
    }
    
    reference_lines <- split_raw_lines(reference_bytes)
    candidate_lines <- split_raw_lines(candidate_bytes)
    
    number_of_positions <- max(
      length(reference_lines),
      length(candidate_lines)
    )
    
    positions <- seq_len(number_of_positions)
    
    equal_lines <- vapply(
      positions,
      function(i) {
        identical(
          get_line(reference_lines, i),
          get_line(candidate_lines, i)
        )
      },
      logical(1)
    )
    
    different_lines <- positions[!equal_lines]
    shown_lines <- utils::head(different_lines, limit)
    
    examples <- data.frame(
      physical_line = shown_lines,
      reference_text = vapply(
        shown_lines,
        function(i) {
          render_line(get_line(reference_lines, i))
        },
        character(1)
      ),
      candidate_text = vapply(
        shown_lines,
        function(i) {
          render_line(get_line(candidate_lines, i))
        },
        character(1)
      ),
      stringsAsFactors = FALSE
    )
    
    cat("\nPhysical-line byte comparison (header included):\n")
    cat("Reference lines:", length(reference_lines), "\n")
    cat("Candidate lines:", length(candidate_lines), "\n")
    cat("Different line positions:", length(different_lines), "\n")
    cat("All different line numbers:", paste(different_lines, collapse = ", "), "\n")
    
    if (length(different_lines) > 0L) {
      cat(
        "First",
        length(shown_lines),
        "different line positions:\n"
      )
      
      print(
        examples,
        row.names = FALSE,
        right = FALSE
      )
    }
    
    invisible(list(
      reference_line_count = length(reference_lines),
      candidate_line_count = length(candidate_lines),
      different_line_count = length(different_lines),
      different_line_numbers = different_lines,
      examples = examples
    ))
  }
  
  # --------------------------------------------------------------------------
  # 2. Package-root configuration
  # --------------------------------------------------------------------------
  
  PROJECT_ROOT <- normalizePath(
    ".",
    winslash = "/",
    mustWork = TRUE
  )
  
  required_directories <- file.path(
    PROJECT_ROOT,
    c("data", "scripts_R")
  )
  
  if (!all(dir.exists(required_directories))) {
    fail("Run this script from the replication package root.")
  }
  
  RAW_FILE <- file.path(
    PROJECT_ROOT,
    "data", "raw_data",
    "world_bank_external_balance_raw.csv"
  )
  
  REFERENCE_FILE <- file.path(
    PROJECT_ROOT,
    "data", "clean_data",
    "external_balance_monthly.csv"
  )
  
  FROZEN_PANEL_FILE <- file.path(
    PROJECT_ROOT,
    "data", "model_data",
    "panel_monthly_main_20c.csv"
  )
  
  INDICATOR_CODE <- "NE.RSB.GNFS.ZS"
  YEARS <- 2000L:2023L
  
  COUNTRIES <- c(
    "AUS", "BRA", "CAN", "CHL", "COL",
    "GBR", "IDN", "IND", "JPN", "KAZ",
    "KOR", "MEX", "NOR", "NZL", "PER",
    "PHL", "POL", "THA", "TUR", "ZAF"
  )
  
  OUTPUT_COLUMNS <- c(
    "country_name",
    "iso3",
    "year",
    "external_balance_gs_pct_gdp",
    "month",
    "date",
    "external_balance_gs_pct_gdp_lag1y"
  )
  
  VALUE_COLUMNS <- c(
    "external_balance_gs_pct_gdp",
    "external_balance_gs_pct_gdp_lag1y"
  )
  
  # --------------------------------------------------------------------------
  # 3. Input existence and initial hashes
  # --------------------------------------------------------------------------
  
  input_paths <- c(
    raw = RAW_FILE,
    reference = REFERENCE_FILE,
    frozen_panel = FROZEN_PANEL_FILE
  )
  
  absent <- input_paths[!file.exists(input_paths)]
  
  if (length(absent) > 0L) {
    fail(
      "Input file(s) not found:\n",
      paste(absent, collapse = "\n")
    )
  }
  
  input_hash_before <- vapply(
    input_paths,
    sha256_file,
    character(1)
  )
  
  # --------------------------------------------------------------------------
  # 4. Read all raw lines and identify the header
  #
  # No dependency on read_csv(skip = ...) counting rules.
  # --------------------------------------------------------------------------
  
  raw_lines <- readLines(
    RAW_FILE,
    encoding = "UTF-8",
    warn = FALSE
  )
  
  if (length(raw_lines) == 0L) {
    fail("Raw CSV is empty.")
  }
  
  # Remove a possible BOM from the in-memory first line only.
  raw_lines[1L] <- sub("^\ufeff", "", raw_lines[1L])
  
  aliases <- list(
    country_name = c("Country Name", "country_name"),
    iso3 = c("Country Code", "iso3"),
    indicator_code = c("Indicator Code", "indicator_code")
  )
  
  inspected_lines <- seq_len(min(30L, length(raw_lines)))
  
  header_matches <- vapply(
    raw_lines[inspected_lines],
    function(line) {
      
      fields <- tryCatch(
        suppressWarnings(
          utils::read.csv(
            text = line,
            header = FALSE,
            colClasses = "character",
            check.names = FALSE,
            stringsAsFactors = FALSE,
            comment.char = "",
            na.strings = character()
          )
        ),
        error = function(e) NULL
      )
      
      if (is.null(fields) || nrow(fields) != 1L) {
        return(FALSE)
      }
      
      fields <- unlist(fields, use.names = FALSE)
      
      all(vapply(
        aliases,
        function(allowed) any(fields %in% allowed),
        logical(1)
      ))
    },
    logical(1)
  )
  
  header_rows <- inspected_lines[header_matches]
  
  if (length(header_rows) != 1L) {
    fail(
      "Expected one recognized header within the first 30 lines; found ",
      length(header_rows), "."
    )
  }
  
  header_row <- header_rows[[1L]]
  
  raw_csv_text <- paste0(
    paste(
      raw_lines[seq.int(header_row, length(raw_lines))],
      collapse = "\n"
    ),
    "\n"
  )
  
  raw_data <- read_csv_chars(
    I(raw_csv_text),
    label = "raw annual CSV",
    allow_one_empty_trailing_column = TRUE
  )
  
  resolved <- vapply(
    names(aliases),
    function(field) {
      
      hits <- intersect(
        aliases[[field]],
        names(raw_data)
      )
      
      if (length(hits) != 1L) {
        fail("Cannot uniquely resolve raw column: ", field)
      }
      
      hits
    },
    character(1)
  )
  
  year_columns <- vapply(
    YEARS,
    function(year) {
      
      allowed <- c(
        as.character(year),
        sprintf("%d [YR%d]", year, year)
      )
      
      hits <- intersect(allowed, names(raw_data))
      
      if (length(hits) != 1L) {
        fail("Missing or ambiguous raw year column: ", year)
      }
      
      hits
    },
    character(1)
  )
  
  # --------------------------------------------------------------------------
  # 5. Select the fixed sample and target indicator
  # --------------------------------------------------------------------------
  
  iso_text <- raw_data[[resolved[["iso3"]]]]
  
  indicator_text <-
    raw_data[[resolved[["indicator_code"]]]]
  
  selected <- raw_data[
    iso_text %in% COUNTRIES &
      indicator_text %in% INDICATOR_CODE,
    ,
    drop = FALSE
  ]
  
  selected_iso <- selected[[resolved[["iso3"]]]]
  
  if (!setequal(selected_iso, COUNTRIES)) {
    fail(
      "Raw target-indicator country set differs from the fixed sample. ",
      "Missing: ",
      paste(setdiff(COUNTRIES, selected_iso), collapse = ", ")
    )
  }
  
  if (nrow(selected) != length(COUNTRIES) ||
      anyDuplicated(selected_iso)) {
    fail("Expected exactly one target-indicator row per country.")
  }
  
  # --------------------------------------------------------------------------
  # 6. Build annual observations, preserving their original units
  # --------------------------------------------------------------------------
  
  annual_parts <- lapply(
    COUNTRIES,
    function(iso) {
      
      j <- match(iso, selected_iso)
      
      country_name <-
        selected[[resolved[["country_name"]]]][j]
      
      check_text(
        country_name,
        paste0("raw country name: ", iso)
      )
      
      annual_text <- unlist(
        selected[j, year_columns, drop = FALSE],
        use.names = FALSE
      )
      
      annual_value <- parse_numeric(
        annual_text,
        label = paste0("raw annual values: ", iso),
        missing_tokens = c("", "NA", "..")
      )
      
      data.frame(
        country_name = rep(country_name, length(YEARS)),
        iso3 = rep(iso, length(YEARS)),
        year = YEARS,
        external_balance_gs_pct_gdp = annual_value,
        stringsAsFactors = FALSE
      )
    }
  )
  
  annual <- do.call(rbind, annual_parts)
  rownames(annual) <- NULL
  
  if (anyDuplicated(paste(annual$iso3, annual$year))) {
    fail("Duplicate reconstructed country-year key.")
  }
  
  # --------------------------------------------------------------------------
  # 7. Map annual values to months and construct the one-year lag
  #
  # This is the declared reconstruction rule.
  # It is not evidence of the historical implementation order.
  # --------------------------------------------------------------------------
  
  monthly <- annual[
    rep(seq_len(nrow(annual)), each = 12L),
    ,
    drop = FALSE
  ]
  
  monthly$month <- rep(
    1L:12L,
    times = nrow(annual)
  )
  
  monthly$date <- as.Date(sprintf(
    "%04d-%02d-01",
    monthly$year,
    monthly$month
  ))
  
  monthly <- monthly[
    order(monthly$iso3, monthly$date, method = "radix"),
    ,
    drop = FALSE
  ]
  
  rownames(monthly) <- NULL
  
  current_key <- paste(
    monthly$iso3,
    monthly$year,
    monthly$month,
    sep = "|"
  )
  
  previous_year_key <- paste(
    monthly$iso3,
    monthly$year - 1L,
    monthly$month,
    sep = "|"
  )
  
  previous_index <- match(
    previous_year_key,
    current_key
  )
  
  monthly$external_balance_gs_pct_gdp_lag1y <-
    monthly$external_balance_gs_pct_gdp[previous_index]
  
  monthly <- monthly[
    ,
    OUTPUT_COLUMNS,
    drop = FALSE
  ]
  
  # --------------------------------------------------------------------------
  # 8. Construction checks and frozen-panel country comparison
  # --------------------------------------------------------------------------
  
  expected_dates <- seq(
    as.Date("2000-01-01"),
    as.Date("2023-12-01"),
    by = "month"
  )
  
  expected_rows <-
    length(COUNTRIES) * length(expected_dates)
  
  if (nrow(monthly) != expected_rows) {
    fail("Unexpected reconstructed monthly row count.")
  }
  
  if (anyDuplicated(make_key(monthly))) {
    fail("Duplicate reconstructed country-date key.")
  }
  
  for (iso in COUNTRIES) {
    
    observed_dates <-
      monthly$date[monthly$iso3 == iso]
    
    if (!identical(
      as.character(observed_dates),
      as.character(expected_dates)
    )) {
      fail("Incomplete or unordered monthly date grid: ", iso)
    }
  }
  
  first_year_lags <-
    monthly$external_balance_gs_pct_gdp_lag1y[
      monthly$year == min(YEARS)
    ]
  
  if (!all(is.na(first_year_lags))) {
    fail("First-year lag check failed.")
  }
  
  frozen_panel <- read_csv_chars(
    FROZEN_PANEL_FILE,
    label = "frozen panel"
  )
  
  if (!"iso3" %in% names(frozen_panel)) {
    fail("Frozen panel does not contain iso3.")
  }
  
  check_text(
    frozen_panel$iso3,
    "frozen-panel iso3"
  )
  
  if (!setequal(
    unique(monthly$iso3),
    unique(frozen_panel$iso3)
  )) {
    fail("Reconstructed and frozen-panel country sets differ.")
  }
  
  # --------------------------------------------------------------------------
  # 9. Read and align the reference by country-date key
  #
  # The special trailing-column allowance does not apply to this file.
  # --------------------------------------------------------------------------
  
  reference <- read_csv_chars(
    REFERENCE_FILE,
    label = "reference monthly CSV"
  )
  
  if (!identical(names(reference), OUTPUT_COLUMNS)) {
    fail("Reference column names/order differ from the expected schema.")
  }
  
  check_text(reference$iso3, "reference iso3")
  check_text(reference$date, "reference date")
  
  reference_key <- make_key(reference)
  monthly_key <- make_key(monthly)
  
  if (anyDuplicated(reference_key)) {
    fail("Reference contains duplicate country-date keys.")
  }
  
  if (nrow(reference) != nrow(monthly) ||
      !setequal(reference_key, monthly_key)) {
    fail("Reference and reconstructed country-date key sets differ.")
  }
  
  reference_order_equal <- identical(
    reference_key,
    monthly_key
  )
  
  aligned_reference <- reference[
    match(monthly_key, reference_key),
    ,
    drop = FALSE
  ]
  
  rownames(aligned_reference) <- NULL
  
  metadata_columns <- setdiff(
    OUTPUT_COLUMNS,
    VALUE_COLUMNS
  )
  
  metadata_equal <- vapply(
    metadata_columns,
    function(column) {
      identical(
        as.character(monthly[[column]]),
        aligned_reference[[column]]
      )
    },
    logical(1)
  )
  
  numeric_comparison <- do.call(
    rbind,
    lapply(
      VALUE_COLUMNS,
      function(column) {
        
        reference_value <- parse_numeric(
          aligned_reference[[column]],
          label = paste0("reference ", column),
          missing_tokens = "NA"
        )
        
        numeric_diagnostic(
          monthly[[column]],
          reference_value,
          variable = column
        )
      }
    )
  )
  
  # --------------------------------------------------------------------------
  # 10. Uniform in-memory serialization and read-back
  #
  # No precision tuning, rounding, or country-specific exceptions.
  # --------------------------------------------------------------------------
  
  candidate_bytes <- encode_csv(monthly)
  
  roundtrip <- read_csv_chars(
    I(rawToChar(candidate_bytes)),
    label = "in-memory candidate read-back"
  )
  
  if (!identical(names(roundtrip), OUTPUT_COLUMNS)) {
    fail("Candidate write/read schema check failed.")
  }
  
  if (!identical(make_key(roundtrip), monthly_key)) {
    fail("Candidate write/read key/order check failed.")
  }
  
  roundtrip_metadata_equal <- vapply(
    metadata_columns,
    function(column) {
      identical(
        as.character(monthly[[column]]),
        roundtrip[[column]]
      )
    },
    logical(1)
  )
  
  roundtrip_numeric_equal <- vapply(
    VALUE_COLUMNS,
    function(column) {
      
      value <- parse_numeric(
        roundtrip[[column]],
        label = paste0("candidate read-back ", column),
        missing_tokens = "NA"
      )
      
      same_numeric(monthly[[column]], value)
    },
    logical(1)
  )
  
  if (!all(roundtrip_metadata_equal) ||
      !all(roundtrip_numeric_equal)) {
    fail("Uniform candidate write/read value check failed.")
  }
  
  candidate_sha256 <- sha256_raw(candidate_bytes)
  
  reference_sha256 <-
    unname(input_hash_before[["reference"]])
  
  # Read the reference as bytes for physical-line diagnostics.
  reference_bytes <- readBin(
    REFERENCE_FILE,
    what = "raw",
    n = file.info(REFERENCE_FILE)$size
  )
  
  if (!identical(
    sha256_raw(reference_bytes),
    reference_sha256
  )) {
    fail(
      "Reference bytes differ from the initial reference hash; ",
      "stop and investigate."
    )
  }
  
  # Direct byte comparison, with SHA-256 reported separately.
  byte_equal <- identical(
    reference_bytes,
    candidate_bytes
  )
  
  # --------------------------------------------------------------------------
  # 11. Verify protected inputs remain unchanged
  # --------------------------------------------------------------------------
  
  input_hash_after <- vapply(
    input_paths,
    sha256_file,
    character(1)
  )
  
  if (!identical(input_hash_before, input_hash_after)) {
    fail("An input file changed during the audit; stop and investigate.")
  }
  
  # --------------------------------------------------------------------------
  # 12. Console report and in-memory return
  # --------------------------------------------------------------------------
  
  cat("\nExternal-balance reconstruction audit\n")
  cat("R version:", R.version.string, "\n")
  cat(
    "readr version:",
    as.character(utils::packageVersion("readr")),
    "\n"
  )
  cat(
    "digest version:",
    as.character(utils::packageVersion("digest")),
    "\n"
  )
  
  cat("Raw header physical line:", header_row, "\n")
  cat("Indicator:", INDICATOR_CODE, "\n")
  cat("Countries:", length(unique(monthly$iso3)), "\n")
  cat("Monthly rows:", nrow(monthly), "\n")
  cat(
    "Date range:",
    as.character(min(monthly$date)),
    "to",
    as.character(max(monthly$date)),
    "\n"
  )
  
  cat("\nMetadata equality after key alignment:\n")
  
  print(data.frame(
    field = names(metadata_equal),
    exact_equal = unname(metadata_equal),
    row.names = NULL
  ))
  
  cat("\nNumeric equality after key alignment:\n")
  print(numeric_comparison, row.names = FALSE)
  
  numeric_difference_details <- report_numeric_differences(
    candidate = monthly,
    aligned_reference = aligned_reference,
    value_columns = VALUE_COLUMNS,
    limit = 20L
  )
  
  cat(
    "\nReference row order equal:",
    reference_order_equal,
    "\n"
  )
  cat("Candidate write/read checks passed: TRUE\n")
  cat("Protected input hashes unchanged: TRUE\n")
  
  cat("\nReference SHA-256:", reference_sha256, "\n")
  cat("Candidate SHA-256:", candidate_sha256, "\n")
  cat("Byte equality:", byte_equal, "\n")
  
  byte_line_diagnostic <- NULL
  
  if (!byte_equal) {
    byte_line_diagnostic <- report_byte_line_differences(
      reference_bytes = reference_bytes,
      candidate_bytes = candidate_bytes,
      limit = 20L
    )
  }
  
  content_equal <-
    all(metadata_equal) &&
    all(numeric_comparison$numeric_exact_equal)
  
  cat(
    "\nContent equal after key alignment:",
    content_equal,
    "\n"
  )
  
  cat(
    "This script performed no explicit file writes, modifications, ",
    "or deletions inside the project or replication package.\n",
    sep = ""
  )
  
  if (!content_equal) {
    fail(
      "Reconstructed content differs from the reference. ",
      "Stop and investigate."
    )
  }
  
  if (!reference_order_equal) {
    cat(
      "Content agrees after key alignment, ",
      "but reference row order differs.\n",
      sep = ""
    )
  }
  
  if (!byte_equal) {
    cat(
      "Byte reproduction is not established. ",
      "Do not infer historical software or adjust individual values.\n",
      sep = ""
    )
  }
  
  invisible(list(
    monthly = monthly,
    candidate_bytes = candidate_bytes,
    metadata_equal = metadata_equal,
    numeric_comparison = numeric_comparison,
    reference_order_equal = reference_order_equal,
    content_equal = content_equal,
    byte_equal = byte_equal,
    reference_sha256 = reference_sha256,
    candidate_sha256 = candidate_sha256,
    input_hash_before = input_hash_before,
    input_hash_after = input_hash_after,
    numeric_difference_details = numeric_difference_details,
    byte_line_diagnostic = byte_line_diagnostic
  ))
}

# Execute only after separate authorization to run the audit.
main()