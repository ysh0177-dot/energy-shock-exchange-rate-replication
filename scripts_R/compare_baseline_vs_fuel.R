# ==============================================================================
# R2_2_08_compare_baseline_vs_fuel.R
#
# Formal R2.2 baseline-vs-fuel comparison.
#
# IMPORTANT:
#
#   This script performs DESCRIPTIVE COMPARISON ONLY.
#
#   It:
#
#   - reads frozen R2_2_06 baseline reproduction outputs;
#   - reads frozen R2_2_07 fuel estimation outputs;
#   - DOES NOT estimate or re-estimate any model;
#   - DOES NOT reconstruct coefficients;
#   - DOES NOT alter samples;
#   - DOES NOT re-standardize either exposure;
#   - DOES NOT select a reporting horizon from Fuel results;
#   - DOES NOT compute a model-difference p-value;
#   - DOES NOT combine baseline and fuel standard errors into a difference SE.
#
# ==============================================================================
#
# RESULT HIERARCHY — FROZEN BEFORE R2_2_08
#
# Primary R2.2 evidence:
#
#   Fuel B1
#
# Supplementary / exploratory:
#
#   Fuel B2
#   Fuel Exposure x GPT
#   Shock x Fuel Exposure x GPT
#
# Main evidence:
#
#   full h = 0:12 paths
#
# Pre-specified single-horizon summary:
#
#   h = 11
#
# Basis:
#
#   authoritative baseline B1 absolute-peak horizon,
#   frozen before inspecting / using Fuel as a horizon-selection device.
#
# h=11 applies to BOTH baseline and fuel summaries.
#
# Fuel's own absolute-peak horizon is descriptive only and MUST NOT replace h=11.
#
# ==============================================================================
#
# FROZEN INPUTS
#
# Baseline key terms:
#
#   baseline_reproduction_key_terms.csv
#
# SHA-256:
#
#   0bce1ebf19a8599192a57ca86403e239f207fd0337b907fab62007ca14025bc8
#
# Baseline audit:
#
#   baseline_reproduction_audit.csv
#
# SHA-256:
#
#   7c92546146614baf98116da86a774b93cb34b3c57e3f5369c21b524eff82d0b8
#
# Fuel key terms:
#
#   fuel_model_b_key_terms.csv
#
# SHA-256:
#
#   c89edc6c0c07ee5d9af8ef2691fd69709225e01bccfa208e0453b2144284a799
#
# Fuel audit:
#
#   fuel_model_b_audit.csv
#
# SHA-256:
#
#   995557bc8696573d99e1077502b5afa346e3cb0fb8fa8ffc54d6d5f30ad2b545
#
# ==============================================================================
#
# FIXED TERM MAPPING
#
# B1:
#
#   Shock x EnergyExposure
#       <->
#   Shock x FuelExposure
#
# B2:
#
#   Shock x EnergyExposure
#       <->
#   Shock x FuelExposure
#
#   EnergyExposure x GPT
#       <->
#   FuelExposure x GPT
#
#   Shock x EnergyExposure x GPT
#       <->
#   Shock x FuelExposure x GPT
#
# ==============================================================================
#
# ALLOWED DESCRIPTIVE METRICS
#
# At each mapped horizon:
#
#   - baseline estimate;
#   - baseline SE;
#   - baseline 95% CI;
#   - baseline p-value;
#   - fuel estimate;
#   - fuel SE;
#   - fuel 95% CI;
#   - fuel p-value;
#   - same sign, when both estimates are numerically away from zero;
#   - absolute coefficient difference;
#   - descriptive signed relative difference percentage with near-zero guard;
#   - whether each 95% CI excludes zero.
#
# At the 13-horizon path level:
#
#   - Pearson correlation of the two point-estimate paths;
#   - baseline absolute-peak horizon;
#   - fuel absolute-peak horizon;
#   - number of horizons where each 95% CI excludes zero.
#
# NO cross-model difference p-value is permitted.
#
# ==============================================================================
#
# RELATIVE-DIFFERENCE CONVENTION
#
# Numerical near-zero threshold:
#
#   sqrt(.Machine$double.eps)
#
# If:
#
#   abs(baseline_estimate) <= threshold
#
# then:
#
#   signed_relative_difference_pct = NA
#
# Otherwise:
#
#   100 *
#   (fuel_estimate - baseline_estimate) /
#   abs(baseline_estimate)
#
# This is a descriptive standardized-coefficient comparison only.
#
# ==============================================================================
#
# INTERPRETATION BOUNDARY
#
# Baseline exposure:
#
#   net energy imports / energy use
#
# Fuel exposure:
#
#   net fuel trade / GDP
#
# Both are standardized on the same frozen 5,520-row support, but they differ
# conceptually and in their raw denominator.
#
# Therefore R2_2_08 may compare:
#
#   - direction;
#   - dynamic shape;
#   - standardized response magnitude.
#
# It MUST NOT infer merely from a larger Fuel coefficient that:
#
#   - "the oil/fuel effect is stronger";
#   - the raw economic units are identical;
#   - one measurement is structurally larger than the other.
#
# Before R2.6 sign-convention harmonization, coefficient signs MUST NOT be
# translated into appreciation/depreciation or amplification/compression
# mechanism language.
#
# ==============================================================================
#
# FORMAL OUTPUTS
#
# 1. baseline_vs_fuel_path_comparison.csv
#      52 rows = 4 mapped paths x 13 horizons
#
# 2. baseline_vs_fuel_path_summary.csv
#      4 rows
#
# 3. baseline_vs_fuel_h11_summary.csv
#      4 rows
#
# 4. baseline_vs_fuel_check_summary.csv
#      1 row
#
# 5. baseline_vs_fuel_audit.csv
#
# ==============================================================================
#
# CSV SERIALIZATION
#
# Inherits the validated R2_2_06 / R2_2_07 contract:
#
#   ordinary double
#       -> sprintf("%.17g")
#       -> character tokenization
#       -> base::as.double()
#
# NaN and NA are distinguished.
#
# Frozen CSV read-back relative tolerance:
#
#   32 * .Machine$double.eps
#
# This tolerance is ONLY for CSV serialization/read-back.
# ==============================================================================


# ---- 0. Global settings ------------------------------------------------------

options(
  width = 160,
  stringsAsFactors = FALSE
)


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
    FUN.VALUE = logical(1),
    quietly = TRUE
  )
]


if (length(missing_packages) > 0L) {
  
  stop(
    paste0(
      "Missing required package(s): ",
      paste(
        missing_packages,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


# ---- 1. Frozen constants -----------------------------------------------------

HORIZONS <- 0L:12L

PRESELECTED_HORIZON <- 11L

EXPECTED_MAPPED_PATHS <- 4L

EXPECTED_SOURCE_KEY_ROWS <- 52L
EXPECTED_PATH_COMPARISON_ROWS <- 52L
EXPECTED_PATH_SUMMARY_ROWS <- 4L
EXPECTED_H11_ROWS <- 4L
EXPECTED_CHECK_SUMMARY_ROWS <- 1L


SERIALIZATION_REL_TOL <-
  32 * .Machine$double.eps


NEAR_ZERO_DENOMINATOR <-
  sqrt(
    .Machine$double.eps
  )


EXPECTED_BASELINE_KEY_SHA256 <-
  "0bce1ebf19a8599192a57ca86403e239f207fd0337b907fab62007ca14025bc8"


EXPECTED_BASELINE_AUDIT_SHA256 <-
  "7c92546146614baf98116da86a774b93cb34b3c57e3f5369c21b524eff82d0b8"


EXPECTED_FUEL_KEY_SHA256 <-
  "c89edc6c0c07ee5d9af8ef2691fd69709225e01bccfa208e0453b2144284a799"


EXPECTED_FUEL_AUDIT_SHA256 <-
  "995557bc8696573d99e1077502b5afa346e3cb0fb8fa8ffc54d6d5f30ad2b545"


BASELINE_B1_MODEL <-
  "Model_B1_oil_supply_x_energy_exposure_20c"

BASELINE_B2_MODEL <-
  "Model_B2_oil_supply_x_energy_exposure_x_GPT_20c"


FUEL_B1_MODEL <-
  "Model_B1_oil_supply_x_fuel_trade_exposure_20c"

FUEL_B2_MODEL <-
  "Model_B2_oil_supply_x_fuel_trade_exposure_x_GPT_20c"


BASELINE_CORE_TERM <-
  "oil_supply_z_x_exposure_lag1y_z"

BASELINE_EXPOSURE_X_GPT_TERM <-
  "exposure_lag1y_z_x_gpt_z"

BASELINE_TRIPLE_TERM <-
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z"


FUEL_CORE_TERM <-
  "oil_supply_z_x_fuel_trade_exposure_lag1y_z"

FUEL_EXPOSURE_X_GPT_TERM <-
  "fuel_trade_exposure_lag1y_z_x_gpt_z"

FUEL_TRIPLE_TERM <-
  "oil_supply_z_x_fuel_trade_exposure_lag1y_z_x_gpt_z"


# ---- 2. General helpers ------------------------------------------------------

sha256_file <- function(path) {
  
  if (!file.exists(path)) {
    
    stop(
      paste0(
        "Required file does not exist:\n",
        path
      ),
      call. = FALSE
    )
  }
  
  
  tolower(
    digest::digest(
      file = path,
      algo = "sha256"
    )
  )
}




format_bool <- function(x) {
  
  ifelse(
    isTRUE(x),
    "TRUE",
    "FALSE"
  )
}


format_number <- function(x) {
  
  format(
    x,
    scientific = TRUE,
    digits = 17
  )
}


make_audit_row <- function(
    audit_class,
    check_id,
    expected,
    observed,
    passed) {
  
  tibble::tibble(
    
    audit_class =
      as.character(
        audit_class
      ),
    
    check_id =
      as.character(
        check_id
      ),
    
    expected =
      as.character(
        expected
      ),
    
    observed =
      as.character(
        observed
      ),
    
    passed =
      isTRUE(
        passed
      )
  )
}


key_string <- function(
    data,
    key_columns) {
  
  pieces <- lapply(
    key_columns,
    function(column_name) {
      
      x <- data[[column_name]]
      
      
      if (inherits(
        x,
        "Date"
      )) {
        
        x <- format(
          x,
          "%Y-%m-%d"
        )
      }
      
      
      as.character(
        x
      )
    }
  )
  
  
  do.call(
    paste,
    c(
      pieces,
      sep = "||"
    )
  )
}


same_key_set <- function(
    x,
    y,
    key_columns) {
  
  x_key <- sort(
    key_string(
      x,
      key_columns
    )
  )
  
  
  y_key <- sort(
    key_string(
      y,
      key_columns
    )
  )
  
  
  identical(
    x_key,
    y_key
  )
}


numeric_identity_summary <- function(
    observed,
    reference,
    rel_tol = SERIALIZATION_REL_TOL) {
  
  if (
    !is.numeric(observed) ||
    !is.numeric(reference) ||
    length(observed) != length(reference)
  ) {
    
    return(
      list(
        passed = FALSE,
        max_relative_error = Inf
      )
    )
  }
  
  
  if (!identical(
    is.na(observed),
    is.na(reference)
  )) {
    
    return(
      list(
        passed = FALSE,
        max_relative_error = Inf
      )
    )
  }
  
  
  if (!identical(
    is.nan(observed),
    is.nan(reference)
  )) {
    
    return(
      list(
        passed = FALSE,
        max_relative_error = Inf
      )
    )
  }
  
  
  usable <- (
    !is.na(observed) &
      !is.na(reference)
  )
  
  
  if (!any(usable)) {
    
    return(
      list(
        passed = TRUE,
        max_relative_error = 0
      )
    )
  }
  
  
  x <- observed[usable]
  y <- reference[usable]
  
  
  if (
    any(!is.finite(x)) ||
    any(!is.finite(y))
  ) {
    
    return(
      list(
        passed = FALSE,
        max_relative_error = Inf
      )
    )
  }
  
  
  scale_value <- pmax(
    abs(x),
    abs(y)
  )
  
  
  difference <- abs(
    x - y
  )
  
  
  relative_error <- numeric(
    length(x)
  )
  
  
  zero_scale <- (
    scale_value == 0
  )
  
  
  relative_error[zero_scale] <- ifelse(
    difference[zero_scale] == 0,
    0,
    Inf
  )
  
  
  relative_error[!zero_scale] <- (
    difference[!zero_scale] /
      scale_value[!zero_scale]
  )
  
  
  max_relative_error <- max(
    relative_error
  )
  
  
  list(
    
    passed =
      is.finite(
        max_relative_error
      ) &&
      max_relative_error <=
      rel_tol,
    
    max_relative_error =
      max_relative_error
  )
}


parse_integer_strict <- function(
    x,
    field_name) {
  
  x_trim <- trimws(
    x
  )
  
  
  parsed <- suppressWarnings(
    base::as.double(
      x_trim
    )
  )
  
  
  invalid <- (
    is.na(x_trim) |
      is.na(parsed) |
      !is.finite(parsed) |
      parsed != floor(parsed)
  )
  
  
  if (any(invalid)) {
    
    stop(
      paste0(
        "Strict integer parsing failed for field: ",
        field_name
      ),
      call. = FALSE
    )
  }
  
  
  as.integer(
    parsed
  )
}


parse_double_strict <- function(
    x,
    field_name) {
  
  x_trim <- trimws(
    x
  )
  
  
  parsed <- suppressWarnings(
    base::as.double(
      x_trim
    )
  )
  
  
  invalid <- (
    is.na(x_trim) |
      is.na(parsed) |
      !is.finite(parsed)
  )
  
  
  if (any(invalid)) {
    
    stop(
      paste0(
        "Strict finite-double parsing failed for field: ",
        field_name
      ),
      call. = FALSE
    )
  }
  
  
  parsed
}


parse_date_strict <- function(
    x,
    field_name) {
  
  x_trim <- trimws(
    x
  )
  
  
  parsed <- suppressWarnings(
    as.Date(
      x_trim,
      format = "%Y-%m-%d"
    )
  )
  
  
  invalid <- (
    is.na(x_trim) |
      is.na(parsed)
  )
  
  
  if (any(invalid)) {
    
    stop(
      paste0(
        "Strict date parsing failed for field: ",
        field_name
      ),
      call. = FALSE
    )
  }
  
  
  parsed
}


parse_logical_strict <- function(
    x,
    field_name) {
  
  x_trim <- toupper(
    trimws(
      x
    )
  )
  
  
  invalid <- (
    is.na(x_trim) |
      !x_trim %in%
      c(
        "TRUE",
        "FALSE"
      )
  )
  
  
  if (any(invalid)) {
    
    stop(
      paste0(
        "Strict logical parsing failed for field: ",
        field_name
      ),
      call. = FALSE
    )
  }
  
  
  x_trim == "TRUE"
}


ci_excludes_zero <- function(
    lower,
    upper) {
  
  (
    lower > 0 |
      upper < 0
  )
}


get_peak_info <- function(
    horizon,
    estimate) {
  
  if (
    length(horizon) == 0L ||
    length(horizon) != length(estimate) ||
    anyNA(horizon) ||
    anyNA(estimate) ||
    any(!is.finite(estimate))
  ) {
    
    return(
      list(
        
        selected_horizon =
          NA_integer_,
        
        tie_count =
          NA_integer_,
        
        peak_abs_estimate =
          NA_real_,
        
        all_peak_horizons =
          NA_character_
      )
    )
  }
  
  
  absolute_estimate <- abs(
    estimate
  )
  
  
  peak_value <- max(
    absolute_estimate
  )
  
  
  peak_indices <- which(
    absolute_estimate ==
      peak_value
  )
  
  
  peak_horizons <- horizon[
    peak_indices
  ]
  
  
  list(
    
    selected_horizon =
      as.integer(
        min(
          peak_horizons
        )
      ),
    
    tie_count =
      as.integer(
        length(
          peak_horizons
        )
      ),
    
    peak_abs_estimate =
      peak_value,
    
    all_peak_horizons =
      paste(
        peak_horizons,
        collapse = ", "
      )
  )
}


safe_path_correlation <- function(
    x,
    y) {
  
  if (
    length(x) != length(y) ||
    length(x) < 2L ||
    anyNA(x) ||
    anyNA(y) ||
    any(!is.finite(x)) ||
    any(!is.finite(y))
  ) {
    
    return(
      NA_real_
    )
  }
  
  
  if (
    stats::sd(x) == 0 ||
    stats::sd(y) == 0
  ) {
    
    return(
      NA_real_
    )
  }
  
  
  stats::cor(
    x,
    y,
    method = "pearson"
  )
}


# ---- 3. Strict frozen-input readers -----------------------------------------

EXPECTED_KEY_SCHEMA <- c(
  "model",
  "horizon",
  "term",
  "estimate",
  "std_error",
  "conf_low_95",
  "conf_high_95",
  "p_value",
  "n_obs",
  "n_countries",
  "n_months",
  "first_date",
  "last_date"
)


read_key_terms_strict <- function(
    path,
    source_label) {
  
  raw <- readr::read_csv(
    path,
    
    col_types = readr::cols(
      .default =
        readr::col_character()
    ),
    
    na = "",
    
    lazy = FALSE,
    show_col_types = FALSE,
    progress = FALSE
  )
  
  
  problems <- readr::problems(
    raw
  )
  
  
  if (nrow(problems) != 0L) {
    
    print(
      problems,
      n = Inf,
      width = 160
    )
    
    
    stop(
      paste0(
        "Character tokenization failed for ",
        source_label,
        "."
      ),
      call. = FALSE
    )
  }
  
  
  if (!identical(
    names(raw),
    EXPECTED_KEY_SCHEMA
  )) {
    
    stop(
      paste0(
        "Unexpected schema for ",
        source_label,
        "."
      ),
      call. = FALSE
    )
  }
  
  
  data <- data.frame(
    
    model =
      as.character(
        raw$model
      ),
    
    horizon =
      parse_integer_strict(
        raw$horizon,
        paste0(
          source_label,
          ".horizon"
        )
      ),
    
    term =
      as.character(
        raw$term
      ),
    
    estimate =
      parse_double_strict(
        raw$estimate,
        paste0(
          source_label,
          ".estimate"
        )
      ),
    
    std_error =
      parse_double_strict(
        raw$std_error,
        paste0(
          source_label,
          ".std_error"
        )
      ),
    
    conf_low_95 =
      parse_double_strict(
        raw$conf_low_95,
        paste0(
          source_label,
          ".conf_low_95"
        )
      ),
    
    conf_high_95 =
      parse_double_strict(
        raw$conf_high_95,
        paste0(
          source_label,
          ".conf_high_95"
        )
      ),
    
    p_value =
      parse_double_strict(
        raw$p_value,
        paste0(
          source_label,
          ".p_value"
        )
      ),
    
    n_obs =
      parse_integer_strict(
        raw$n_obs,
        paste0(
          source_label,
          ".n_obs"
        )
      ),
    
    n_countries =
      parse_integer_strict(
        raw$n_countries,
        paste0(
          source_label,
          ".n_countries"
        )
      ),
    
    n_months =
      parse_integer_strict(
        raw$n_months,
        paste0(
          source_label,
          ".n_months"
        )
      ),
    
    first_date =
      parse_date_strict(
        raw$first_date,
        paste0(
          source_label,
          ".first_date"
        )
      ),
    
    last_date =
      parse_date_strict(
        raw$last_date,
        paste0(
          source_label,
          ".last_date"
        )
      ),
    
    stringsAsFactors = FALSE
  )
  
  
  list(
    
    data =
      data,
    
    problems =
      problems
  )
}


read_audit_strict <- function(
    path,
    source_label) {
  
  raw <- readr::read_csv(
    path,
    
    col_types = readr::cols(
      .default =
        readr::col_character()
    ),
    
    na = "",
    
    lazy = FALSE,
    show_col_types = FALSE,
    progress = FALSE
  )
  
  
  problems <- readr::problems(
    raw
  )
  
  
  if (nrow(problems) != 0L) {
    
    print(
      problems,
      n = Inf,
      width = 160
    )
    
    
    stop(
      paste0(
        "Audit tokenization failed for ",
        source_label,
        "."
      ),
      call. = FALSE
    )
  }
  
  
  expected_schema <- c(
    "audit_class",
    "check_id",
    "expected",
    "observed",
    "passed"
  )
  
  
  if (!identical(
    names(raw),
    expected_schema
  )) {
    
    stop(
      paste0(
        "Unexpected audit schema for ",
        source_label,
        "."
      ),
      call. = FALSE
    )
  }
  
  
  passed <- parse_logical_strict(
    raw$passed,
    paste0(
      source_label,
      ".passed"
    )
  )
  
  
  list(
    
    raw =
      raw,
    
    passed =
      passed,
    
    problems =
      problems,
    
    all_passed =
      isTRUE(
        length(passed) > 0L &&
          all(
            passed
          )
      )
  )
}


# ---- 4. Serialization helpers ------------------------------------------------

compare_serialized_column <- function(
    original,
    readback,
    rel_tol = SERIALIZATION_REL_TOL) {
  
  if (!identical(
    class(original),
    class(readback)
  )) {
    
    return(
      FALSE
    )
  }
  
  
  if (!identical(
    typeof(original),
    typeof(readback)
  )) {
    
    return(
      FALSE
    )
  }
  
  
  if (!identical(
    is.na(original),
    is.na(readback)
  )) {
    
    return(
      FALSE
    )
  }
  
  
  if (
    is.numeric(original) &&
    !identical(
      is.nan(original),
      is.nan(readback)
    )
  ) {
    
    return(
      FALSE
    )
  }
  
  
  ordinary_double <- (
    typeof(original) == "double" &&
      !inherits(
        original,
        "Date"
      )
  )
  
  
  if (!ordinary_double) {
    
    return(
      isTRUE(
        all.equal(
          original,
          readback,
          tolerance = 0,
          check.attributes = FALSE
        )
      )
    )
  }
  
  
  numeric_identity_summary(
    observed = readback,
    reference = original,
    rel_tol = rel_tol
  )$passed
}


compare_serialized_data_frames <- function(
    original,
    readback,
    rel_tol = SERIALIZATION_REL_TOL) {
  
  if (!identical(
    names(original),
    names(readback)
  )) {
    
    return(
      FALSE
    )
  }
  
  
  if (nrow(original) != nrow(readback)) {
    
    return(
      FALSE
    )
  }
  
  
  checks <- vapply(
    names(original),
    function(column_name) {
      
      compare_serialized_column(
        original[[column_name]],
        readback[[column_name]],
        rel_tol = rel_tol
      )
    },
    FUN.VALUE = logical(1)
  )
  
  
  all(
    checks
  )
}


restore_column_type <- function(
    text_value,
    original_value,
    column_name) {
  
  if (inherits(
    original_value,
    "Date"
  )) {
    
    parsed <- suppressWarnings(
      as.Date(
        text_value,
        format = "%Y-%m-%d"
      )
    )
    
    
    parse_failure <- (
      !is.na(text_value) &
        is.na(parsed)
    )
    
    
    if (any(parse_failure)) {
      
      stop(
        paste0(
          "Date read-back parsing failed for column: ",
          column_name
        ),
        call. = FALSE
      )
    }
    
    
    return(
      parsed
    )
  }
  
  
  if (is.logical(
    original_value
  )) {
    
    valid_tokens <- (
      is.na(text_value) |
        text_value %in%
        c(
          "TRUE",
          "FALSE"
        )
    )
    
    
    if (!all(valid_tokens)) {
      
      stop(
        paste0(
          "Logical read-back contains unexpected token(s) in column: ",
          column_name
        ),
        call. = FALSE
      )
    }
    
    
    parsed <- rep(
      NA,
      length(
        text_value
      )
    )
    
    
    parsed[
      !is.na(text_value) &
        text_value == "TRUE"
    ] <- TRUE
    
    
    parsed[
      !is.na(text_value) &
        text_value == "FALSE"
    ] <- FALSE
    
    
    return(
      parsed
    )
  }
  
  
  if (is.integer(
    original_value
  )) {
    
    parsed <- suppressWarnings(
      as.integer(
        text_value
      )
    )
    
    
    parse_failure <- (
      !is.na(text_value) &
        is.na(parsed)
    )
    
    
    if (any(parse_failure)) {
      
      stop(
        paste0(
          "Integer read-back parsing failed for column: ",
          column_name
        ),
        call. = FALSE
      )
    }
    
    
    return(
      parsed
    )
  }
  
  
  if (
    is.double(
      original_value
    ) &&
    !inherits(
      original_value,
      "Date"
    )
  ) {
    
    parsed <- suppressWarnings(
      base::as.double(
        text_value
      )
    )
    
    
    parse_failure <- (
      !is.na(text_value) &
        is.na(parsed)
    )
    
    
    if (any(parse_failure)) {
      
      stop(
        paste0(
          "Double read-back parsing failed for column: ",
          column_name
        ),
        call. = FALSE
      )
    }
    
    
    return(
      parsed
    )
  }
  
  
  if (is.character(
    original_value
  )) {
    
    return(
      as.character(
        text_value
      )
    )
  }
  
  
  stop(
    paste0(
      "Unsupported original column class for read-back: ",
      column_name
    ),
    call. = FALSE
  )
}


make_high_precision_write_data <- function(data) {
  
  data_for_write <- data
  
  
  ordinary_double_columns <- names(
    data_for_write
  )[
    vapply(
      data_for_write,
      function(x) {
        
        typeof(x) == "double" &&
          !inherits(
            x,
            "Date"
          )
      },
      FUN.VALUE = logical(1)
    )
  ]
  
  
  for (column_name in ordinary_double_columns) {
    
    x <- data_for_write[[column_name]]
    
    
    serialized_x <- rep(
      NA_character_,
      length(
        x
      )
    )
    
    
    finite_nonmissing <- (
      !is.na(x) &
        is.finite(x)
    )
    
    
    serialized_x[finite_nonmissing] <- sprintf(
      "%.17g",
      x[finite_nonmissing]
    )
    
    
    positive_inf <- (
      !is.na(x) &
        is.infinite(x) &
        x > 0
    )
    
    
    negative_inf <- (
      !is.na(x) &
        is.infinite(x) &
        x < 0
    )
    
    
    serialized_x[positive_inf] <- "Inf"
    
    serialized_x[negative_inf] <- "-Inf"
    
    
    data_for_write[[column_name]] <-
      serialized_x
  }
  
  
  data_for_write
}


read_back_with_original_schema <- function(
    path,
    original_data) {
  
  raw_character <- readr::read_csv(
    path,
    
    col_types = readr::cols(
      .default =
        readr::col_character()
    ),
    
    na = "",
    
    lazy = FALSE,
    show_col_types = FALSE,
    progress = FALSE
  )
  
  
  raw_problems <- readr::problems(
    raw_character
  )
  
  
  if (nrow(raw_problems) != 0L) {
    
    print(
      raw_problems,
      n = Inf,
      width = 160
    )
    
    
    stop(
      paste0(
        "Character-tokenization read-back failed for ",
        basename(
          path
        ),
        "."
      ),
      call. = FALSE
    )
  }
  
  
  if (!identical(
    names(raw_character),
    names(original_data)
  )) {
    
    stop(
      paste0(
        "Read-back column names differ for ",
        basename(
          path
        ),
        "."
      ),
      call. = FALSE
    )
  }
  
  
  if (nrow(raw_character) != nrow(original_data)) {
    
    stop(
      paste0(
        "Read-back row count differs for ",
        basename(
          path
        ),
        "."
      ),
      call. = FALSE
    )
  }
  
  
  ordinary_double_columns <- names(
    original_data
  )[
    vapply(
      original_data,
      function(x) {
        
        typeof(x) == "double" &&
          !inherits(
            x,
            "Date"
          )
      },
      FUN.VALUE = logical(1)
    )
  ]
  
  
  for (column_name in ordinary_double_columns) {
    
    original <- original_data[[column_name]]
    
    
    expected_text <- rep(
      NA_character_,
      length(
        original
      )
    )
    
    
    finite_nonmissing <- (
      !is.na(original) &
        is.finite(original)
    )
    
    
    expected_text[finite_nonmissing] <- sprintf(
      "%.17g",
      original[finite_nonmissing]
    )
    
    
    positive_inf <- (
      !is.na(original) &
        is.infinite(original) &
        original > 0
    )
    
    
    negative_inf <- (
      !is.na(original) &
        is.infinite(original) &
        original < 0
    )
    
    
    expected_text[positive_inf] <- "Inf"
    
    expected_text[negative_inf] <- "-Inf"
    
    
    observed_text <- raw_character[[column_name]]
    
    
    if (!identical(
      expected_text,
      observed_text
    )) {
      
      stop(
        paste0(
          "17-digit CSV token identity failed for column: ",
          column_name
        ),
        call. = FALSE
      )
    }
  }
  
  
  restored_columns <- lapply(
    names(
      original_data
    ),
    function(column_name) {
      
      restore_column_type(
        text_value =
          raw_character[[column_name]],
        
        original_value =
          original_data[[column_name]],
        
        column_name =
          column_name
      )
    }
  )
  
  
  names(
    restored_columns
  ) <- names(
    original_data
  )
  
  
  as.data.frame(
    restored_columns,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}


write_verified_temp <- function(
    data,
    final_path) {
  
  temp_path <- tempfile(
    pattern = paste0(
      ".",
      tools::file_path_sans_ext(
        basename(
          final_path
        )
      ),
      "_pending_"
    ),
    tmpdir = dirname(
      final_path
    ),
    fileext = ".csv"
  )
  
  
  data_for_write <- make_high_precision_write_data(
    data
  )
  
  
  readr::write_csv(
    data_for_write,
    temp_path,
    na = ""
  )
  
  
  if (!file.exists(
    temp_path
  )) {
    
    stop(
      paste0(
        "Temporary output was not created:\n",
        temp_path
      ),
      call. = FALSE
    )
  }
  
  
  readback <- read_back_with_original_schema(
    path =
      temp_path,
    
    original_data =
      data
  )
  
  
  roundtrip_pass <- compare_serialized_data_frames(
    data,
    readback,
    rel_tol =
      SERIALIZATION_REL_TOL
  )
  
  
  if (!roundtrip_pass) {
    
    stop(
      paste0(
        "Serialization read-back failed for ",
        basename(
          final_path
        ),
        "."
      ),
      call. = FALSE
    )
  }
  
  
  list(
    
    temp_path =
      temp_path,
    
    sha256 =
      sha256_file(
        temp_path
      )
  )
}


promote_verified_outputs <- function(
    temp_paths,
    final_paths,
    expected_hashes) {
  
  if (
    length(temp_paths) == 0L ||
    length(temp_paths) != length(final_paths) ||
    length(temp_paths) != length(expected_hashes)
  ) {
    
    stop(
      "Output-promotion vectors have inconsistent lengths.",
      call. = FALSE
    )
  }
  
  
  if (!all(
    file.exists(
      temp_paths
    )
  )) {
    
    stop(
      "At least one temporary output is missing.",
      call. = FALSE
    )
  }
  
  
  n_files <- length(
    final_paths
  )
  
  
  old_exists <- file.exists(
    final_paths
  )
  
  
  backup_paths <- vapply(
    seq_len(
      n_files
    ),
    function(i) {
      
      tempfile(
        pattern = paste0(
          ".R2_2_08_backup_",
          i,
          "_"
        ),
        tmpdir = dirname(
          final_paths[[i]]
        )
      )
    },
    FUN.VALUE = character(1)
  )
  
  
  backed_up <- rep(
    FALSE,
    n_files
  )
  
  
  promoted <- rep(
    FALSE,
    n_files
  )
  
  
  restore_previous <- function() {
    
    for (i in seq_len(
      n_files
    )) {
      
      if (
        promoted[[i]] &&
        file.exists(
          final_paths[[i]]
        )
      ) {
        
        file.remove(
          final_paths[[i]]
        )
      }
    }
    
    
    for (i in seq_len(
      n_files
    )) {
      
      if (
        backed_up[[i]] &&
        file.exists(
          backup_paths[[i]]
        )
      ) {
        
        restored <- file.rename(
          backup_paths[[i]],
          final_paths[[i]]
        )
        
        
        if (!restored) {
          
          stop(
            paste0(
              "Failed to restore previous output:\n",
              final_paths[[i]]
            ),
            call. = FALSE
          )
        }
      }
    }
    
    
    invisible(
      TRUE
    )
  }
  
  
  for (i in seq_len(
    n_files
  )) {
    
    if (old_exists[[i]]) {
      
      backed_up_ok <- file.rename(
        final_paths[[i]],
        backup_paths[[i]]
      )
      
      
      if (!backed_up_ok) {
        
        restore_previous()
        
        
        stop(
          paste0(
            "Could not back up existing output:\n",
            final_paths[[i]]
          ),
          call. = FALSE
        )
      }
      
      
      backed_up[[i]] <- TRUE
    }
  }
  
  
  for (i in seq_len(
    n_files
  )) {
    
    promoted_ok <- file.rename(
      temp_paths[[i]],
      final_paths[[i]]
    )
    
    
    if (!promoted_ok) {
      
      restore_previous()
      
      
      stop(
        paste0(
          "Could not promote temporary output:\n",
          final_paths[[i]]
        ),
        call. = FALSE
      )
    }
    
    
    promoted[[i]] <- TRUE
  }
  
  
  observed_hashes <- unname(
    vapply(
      final_paths,
      sha256_file,
      FUN.VALUE = character(1)
    )
  )
  
  
  if (!identical(
    observed_hashes,
    unname(
      expected_hashes
    )
  )) {
    
    restore_previous()
    
    
    stop(
      "Post-promotion SHA-256 verification failed.",
      call. = FALSE
    )
  }
  
  
  for (i in seq_len(
    n_files
  )) {
    
    if (
      backed_up[[i]] &&
      file.exists(
        backup_paths[[i]]
      )
    ) {
      
      cleanup_ok <- file.remove(
        backup_paths[[i]]
      )
      
      
      if (!cleanup_ok) {
        
        warning(
          paste0(
            "Verified output is valid, but backup cleanup failed: ",
            backup_paths[[i]]
          )
        )
      }
    }
  }
  
  
  observed_hashes
}


# ---- 5. Resolve project root -------------------------------------------------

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

script_rel <- "scripts_R/compare_baseline_vs_fuel.R"

canonical_script <- normalizePath(
  file.path(package_root, script_rel),
  winslash = "/",
  mustWork = TRUE
)

if (!identical(launch_script, canonical_script)) {
  stop("Launch file does not match canonical path.", call. = FALSE)
}

table_dir <- file.path(
  package_root,
  "results",
  "tables"
)


if (!dir.exists(
  table_dir
)) {
  
  stop(
    paste0(
      "Table directory does not exist:\n",
      table_dir
    ),
    call. = FALSE
  )
}


# ---- 6. Explicit paths -------------------------------------------------------

input_files <- c(
  
  baseline_key = file.path(
    table_dir,
    "baseline_reproduction_key_terms.csv"
  ),
  
  baseline_audit = file.path(
    table_dir,
    "baseline_reproduction_audit.csv"
  ),
  
  fuel_key = file.path(
    table_dir,
    "fuel_model_b_key_terms.csv"
  ),
  
  fuel_audit = file.path(
    table_dir,
    "fuel_model_b_audit.csv"
  )
)


output_files <- c(
  
  path_comparison = file.path(
    table_dir,
    "baseline_vs_fuel_path_comparison.csv"
  ),
  
  path_summary = file.path(
    table_dir,
    "baseline_vs_fuel_path_summary.csv"
  ),
  
  h11_summary = file.path(
    table_dir,
    "baseline_vs_fuel_h11_summary.csv"
  ),
  
  check_summary = file.path(
    table_dir,
    "baseline_vs_fuel_check_summary.csv"
  ),
  
  audit = file.path(
    table_dir,
    "baseline_vs_fuel_audit.csv"
  )
)


# ---- 7. Frozen hash gates ----------------------------------------------------

observed_hashes <- c(
  
  baseline_key =
    sha256_file(
      input_files[["baseline_key"]]
    ),
  
  baseline_audit =
    sha256_file(
      input_files[["baseline_audit"]]
    ),
  
  fuel_key =
    sha256_file(
      input_files[["fuel_key"]]
    ),
  
  fuel_audit =
    sha256_file(
      input_files[["fuel_audit"]]
    )
)


expected_hashes <- c(
  
  baseline_key =
    EXPECTED_BASELINE_KEY_SHA256,
  
  baseline_audit =
    EXPECTED_BASELINE_AUDIT_SHA256,
  
  fuel_key =
    EXPECTED_FUEL_KEY_SHA256,
  
  fuel_audit =
    EXPECTED_FUEL_AUDIT_SHA256
)


if (!identical(
  unname(
    observed_hashes
  ),
  unname(
    expected_hashes
  )
)) {
  
  mismatch <- names(
    observed_hashes
  )[
    observed_hashes !=
      expected_hashes
  ]
  
  
  stop(
    paste0(
      "Frozen input SHA-256 mismatch for: ",
      paste(
        mismatch,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


# ---- 8. Read frozen source files --------------------------------------------

baseline_key_result <- read_key_terms_strict(
  input_files[["baseline_key"]],
  "baseline_key"
)


fuel_key_result <- read_key_terms_strict(
  input_files[["fuel_key"]],
  "fuel_key"
)


baseline_audit_result <- read_audit_strict(
  input_files[["baseline_audit"]],
  "baseline_audit"
)


fuel_audit_result <- read_audit_strict(
  input_files[["fuel_audit"]],
  "fuel_audit"
)


baseline_key <-
  baseline_key_result$data


fuel_key <-
  fuel_key_result$data


# ---- 9. Frozen mapping -------------------------------------------------------

term_mapping <- tibble::tribble(
  
  ~comparison_id,
  ~model_block,
  ~evidence_role,
  ~baseline_model,
  ~baseline_term,
  ~fuel_model,
  ~fuel_term,
  
  "B1_core",
  "B1",
  "primary",
  BASELINE_B1_MODEL,
  BASELINE_CORE_TERM,
  FUEL_B1_MODEL,
  FUEL_CORE_TERM,
  
  "B2_core",
  "B2",
  "supplementary_exploratory",
  BASELINE_B2_MODEL,
  BASELINE_CORE_TERM,
  FUEL_B2_MODEL,
  FUEL_CORE_TERM,
  
  "B2_exposure_x_gpt",
  "B2",
  "supplementary_exploratory",
  BASELINE_B2_MODEL,
  BASELINE_EXPOSURE_X_GPT_TERM,
  FUEL_B2_MODEL,
  FUEL_EXPOSURE_X_GPT_TERM,
  
  "B2_triple",
  "B2",
  "supplementary_exploratory",
  BASELINE_B2_MODEL,
  BASELINE_TRIPLE_TERM,
  FUEL_B2_MODEL,
  FUEL_TRIPLE_TERM
)


# ---- 10. Expected frozen key structures -------------------------------------

expected_baseline_keys <- dplyr::bind_rows(
  lapply(
    seq_len(
      nrow(
        term_mapping
      )
    ),
    function(i) {
      
      map_row <- term_mapping[
        i,
        ,
        drop = FALSE
      ]
      
      
      tibble::tibble(
        
        model =
          map_row$baseline_model[[1]],
        
        horizon =
          HORIZONS,
        
        term =
          map_row$baseline_term[[1]]
      )
    }
  )
)


expected_fuel_keys <- dplyr::bind_rows(
  lapply(
    seq_len(
      nrow(
        term_mapping
      )
    ),
    function(i) {
      
      map_row <- term_mapping[
        i,
        ,
        drop = FALSE
      ]
      
      
      tibble::tibble(
        
        model =
          map_row$fuel_model[[1]],
        
        horizon =
          HORIZONS,
        
        term =
          map_row$fuel_term[[1]]
      )
    }
  )
)


baseline_key_structure_pass <- isTRUE(
  nrow(baseline_key) ==
    EXPECTED_SOURCE_KEY_ROWS &&
    anyDuplicated(
      key_string(
        baseline_key,
        c(
          "model",
          "horizon",
          "term"
        )
      )
    ) == 0L &&
    same_key_set(
      baseline_key,
      expected_baseline_keys,
      c(
        "model",
        "horizon",
        "term"
      )
    )
)


fuel_key_structure_pass <- isTRUE(
  nrow(fuel_key) ==
    EXPECTED_SOURCE_KEY_ROWS &&
    anyDuplicated(
      key_string(
        fuel_key,
        c(
          "model",
          "horizon",
          "term"
        )
      )
    ) == 0L &&
    same_key_set(
      fuel_key,
      expected_fuel_keys,
      c(
        "model",
        "horizon",
        "term"
      )
    )
)


# ---- 11. A-class frozen-source audit ----------------------------------------

audit_A <- dplyr::bind_rows(
  
  make_audit_row(
    "A_independent_cross_check",
    "baseline_key_sha256",
    EXPECTED_BASELINE_KEY_SHA256,
    observed_hashes[["baseline_key"]],
    identical(
      observed_hashes[["baseline_key"]],
      EXPECTED_BASELINE_KEY_SHA256
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "baseline_audit_sha256",
    EXPECTED_BASELINE_AUDIT_SHA256,
    observed_hashes[["baseline_audit"]],
    identical(
      observed_hashes[["baseline_audit"]],
      EXPECTED_BASELINE_AUDIT_SHA256
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "fuel_key_sha256",
    EXPECTED_FUEL_KEY_SHA256,
    observed_hashes[["fuel_key"]],
    identical(
      observed_hashes[["fuel_key"]],
      EXPECTED_FUEL_KEY_SHA256
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "fuel_audit_sha256",
    EXPECTED_FUEL_AUDIT_SHA256,
    observed_hashes[["fuel_audit"]],
    identical(
      observed_hashes[["fuel_audit"]],
      EXPECTED_FUEL_AUDIT_SHA256
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "baseline_key_readr_problems",
    "0",
    as.character(
      nrow(
        baseline_key_result$problems
      )
    ),
    nrow(
      baseline_key_result$problems
    ) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "fuel_key_readr_problems",
    "0",
    as.character(
      nrow(
        fuel_key_result$problems
      )
    ),
    nrow(
      fuel_key_result$problems
    ) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "baseline_audit_readr_problems",
    "0",
    as.character(
      nrow(
        baseline_audit_result$problems
      )
    ),
    nrow(
      baseline_audit_result$problems
    ) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "fuel_audit_readr_problems",
    "0",
    as.character(
      nrow(
        fuel_audit_result$problems
      )
    ),
    nrow(
      fuel_audit_result$problems
    ) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "baseline_audit_all_rows_passed",
    "TRUE",
    format_bool(
      baseline_audit_result$all_passed
    ),
    baseline_audit_result$all_passed
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "fuel_audit_all_rows_passed",
    "TRUE",
    format_bool(
      fuel_audit_result$all_passed
    ),
    fuel_audit_result$all_passed
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "baseline_key_structure",
    "52 frozen baseline key rows",
    paste0(
      nrow(
        baseline_key
      ),
      " rows"
    ),
    baseline_key_structure_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "fuel_key_structure",
    "52 frozen fuel key rows",
    paste0(
      nrow(
        fuel_key
      ),
      " rows"
    ),
    fuel_key_structure_pass
  )
)


if (!isTRUE(
  all(
    audit_A$passed
  )
)) {
  
  cat(
    "\n============================================================\n",
    "R2_2_08 FROZEN-SOURCE GATE FAILED\n",
    "============================================================\n",
    sep = ""
  )
  
  
  print(
    audit_A |>
      dplyr::filter(
        !passed
      ),
    n = Inf,
    width = 160
  )
  
  
  stop(
    "R2_2_08 stopped before comparison construction.",
    call. = FALSE
  )
}


# ---- 12. Construct 52-row mapped path comparison ----------------------------

comparison_rows <- lapply(
  seq_len(
    nrow(
      term_mapping
    )
  ),
  function(i) {
    
    map_row <- term_mapping[
      i,
      ,
      drop = FALSE
    ]
    
    
    baseline_sub <- baseline_key |>
      dplyr::filter(
        model ==
          map_row$baseline_model[[1]],
        term ==
          map_row$baseline_term[[1]]
      ) |>
      dplyr::arrange(
        horizon
      ) |>
      dplyr::rename(
        
        baseline_estimate =
          estimate,
        
        baseline_std_error =
          std_error,
        
        baseline_conf_low_95 =
          conf_low_95,
        
        baseline_conf_high_95 =
          conf_high_95,
        
        baseline_p_value =
          p_value,
        
        baseline_n_obs =
          n_obs,
        
        baseline_n_countries =
          n_countries,
        
        baseline_n_months =
          n_months,
        
        baseline_first_date =
          first_date,
        
        baseline_last_date =
          last_date
      ) |>
      dplyr::select(
        -model,
        -term
      )
    
    
    fuel_sub <- fuel_key |>
      dplyr::filter(
        model ==
          map_row$fuel_model[[1]],
        term ==
          map_row$fuel_term[[1]]
      ) |>
      dplyr::arrange(
        horizon
      ) |>
      dplyr::rename(
        
        fuel_estimate =
          estimate,
        
        fuel_std_error =
          std_error,
        
        fuel_conf_low_95 =
          conf_low_95,
        
        fuel_conf_high_95 =
          conf_high_95,
        
        fuel_p_value =
          p_value,
        
        fuel_n_obs =
          n_obs,
        
        fuel_n_countries =
          n_countries,
        
        fuel_n_months =
          n_months,
        
        fuel_first_date =
          first_date,
        
        fuel_last_date =
          last_date
      ) |>
      dplyr::select(
        -model,
        -term
      )
    
    
    joined <- dplyr::inner_join(
      baseline_sub,
      fuel_sub,
      by = "horizon"
    )
    
    
    joined |>
      dplyr::mutate(
        
        comparison_id =
          map_row$comparison_id[[1]],
        
        model_block =
          map_row$model_block[[1]],
        
        evidence_role =
          map_row$evidence_role[[1]],
        
        baseline_model =
          map_row$baseline_model[[1]],
        
        baseline_term =
          map_row$baseline_term[[1]],
        
        fuel_model =
          map_row$fuel_model[[1]],
        
        fuel_term =
          map_row$fuel_term[[1]],
        
        baseline_near_zero =
          abs(
            baseline_estimate
          ) <=
          NEAR_ZERO_DENOMINATOR,
        
        fuel_near_zero =
          abs(
            fuel_estimate
          ) <=
          NEAR_ZERO_DENOMINATOR,
        
        sign_comparison_defined =
          !baseline_near_zero &
          !fuel_near_zero,
        
        same_sign =
          dplyr::if_else(
            sign_comparison_defined,
            sign(
              baseline_estimate
            ) ==
              sign(
                fuel_estimate
              ),
            NA,
            missing = NA
          ),
        
        absolute_difference =
          abs(
            fuel_estimate -
              baseline_estimate
          ),
        
        relative_difference_defined =
          !baseline_near_zero,
        
        signed_relative_difference_pct =
          dplyr::if_else(
            relative_difference_defined,
            100 *
              (
                fuel_estimate -
                  baseline_estimate
              ) /
              abs(
                baseline_estimate
              ),
            NA_real_,
            missing = NA_real_
          ),
        
        baseline_ci_excludes_zero =
          ci_excludes_zero(
            baseline_conf_low_95,
            baseline_conf_high_95
          ),
        
        fuel_ci_excludes_zero =
          ci_excludes_zero(
            fuel_conf_low_95,
            fuel_conf_high_95
          ),
        
        sample_metadata_exact =
          baseline_n_obs ==
          fuel_n_obs &
          baseline_n_countries ==
          fuel_n_countries &
          baseline_n_months ==
          fuel_n_months &
          baseline_first_date ==
          fuel_first_date &
          baseline_last_date ==
          fuel_last_date
      ) |>
      dplyr::select(
        
        comparison_id,
        model_block,
        evidence_role,
        
        baseline_model,
        baseline_term,
        fuel_model,
        fuel_term,
        
        horizon,
        
        baseline_estimate,
        baseline_std_error,
        baseline_conf_low_95,
        baseline_conf_high_95,
        baseline_p_value,
        
        fuel_estimate,
        fuel_std_error,
        fuel_conf_low_95,
        fuel_conf_high_95,
        fuel_p_value,
        
        baseline_near_zero,
        fuel_near_zero,
        sign_comparison_defined,
        same_sign,
        
        absolute_difference,
        
        relative_difference_defined,
        signed_relative_difference_pct,
        
        baseline_ci_excludes_zero,
        fuel_ci_excludes_zero,
        
        baseline_n_obs,
        fuel_n_obs,
        
        baseline_n_countries,
        fuel_n_countries,
        
        baseline_n_months,
        fuel_n_months,
        
        baseline_first_date,
        fuel_first_date,
        
        baseline_last_date,
        fuel_last_date,
        
        sample_metadata_exact
      )
  }
)


path_comparison <- dplyr::bind_rows(
  comparison_rows
) |>
  dplyr::mutate(
    
    comparison_order =
      match(
        comparison_id,
        term_mapping$comparison_id
      )
  ) |>
  dplyr::arrange(
    comparison_order,
    horizon
  ) |>
  dplyr::select(
    -comparison_order
  )


# ---- 13. Path-level summary --------------------------------------------------

path_summary_rows <- lapply(
  term_mapping$comparison_id,
  function(current_id) {
    
    current <- path_comparison |>
      dplyr::filter(
        comparison_id ==
          current_id
      ) |>
      dplyr::arrange(
        horizon
      )
    
    
    baseline_peak <- get_peak_info(
      current$horizon,
      current$baseline_estimate
    )
    
    
    fuel_peak <- get_peak_info(
      current$horizon,
      current$fuel_estimate
    )
    
    
    path_correlation <- safe_path_correlation(
      current$baseline_estimate,
      current$fuel_estimate
    )
    
    
    tibble::tibble(
      
      comparison_id =
        current$comparison_id[[1]],
      
      model_block =
        current$model_block[[1]],
      
      evidence_role =
        current$evidence_role[[1]],
      
      baseline_term =
        current$baseline_term[[1]],
      
      fuel_term =
        current$fuel_term[[1]],
      
      n_horizons =
        as.integer(
          nrow(
            current
          )
        ),
      
      path_correlation =
        path_correlation,
      
      path_correlation_defined =
        !is.na(
          path_correlation
        ),
      
      baseline_abs_peak_horizon =
        baseline_peak$selected_horizon,
      
      baseline_abs_peak_all_horizons =
        baseline_peak$all_peak_horizons,
      
      baseline_abs_peak_tie_count =
        baseline_peak$tie_count,
      
      baseline_abs_peak_estimate =
        baseline_peak$peak_abs_estimate,
      
      fuel_abs_peak_horizon =
        fuel_peak$selected_horizon,
      
      fuel_abs_peak_all_horizons =
        fuel_peak$all_peak_horizons,
      
      fuel_abs_peak_tie_count =
        fuel_peak$tie_count,
      
      fuel_abs_peak_estimate =
        fuel_peak$peak_abs_estimate,
      
      baseline_ci_excludes_zero_n =
        as.integer(
          sum(
            current$baseline_ci_excludes_zero
          )
        ),
      
      fuel_ci_excludes_zero_n =
        as.integer(
          sum(
            current$fuel_ci_excludes_zero
          )
        ),
      
      same_sign_defined_n =
        as.integer(
          sum(
            current$sign_comparison_defined
          )
        ),
      
      same_sign_n =
        as.integer(
          sum(
            current$same_sign,
            na.rm = TRUE
          )
        ),
      
      relative_difference_defined_n =
        as.integer(
          sum(
            current$relative_difference_defined
          )
        ),
      
      preselected_single_horizon =
        PRESELECTED_HORIZON
    )
  }
)


path_summary <- dplyr::bind_rows(
  path_summary_rows
) |>
  dplyr::mutate(
    
    comparison_order =
      match(
        comparison_id,
        term_mapping$comparison_id
      )
  ) |>
  dplyr::arrange(
    comparison_order
  ) |>
  dplyr::select(
    -comparison_order
  )


# ---- 14. Frozen h=11 single-horizon summary ---------------------------------

h11_summary <- path_comparison |>
  dplyr::filter(
    horizon ==
      PRESELECTED_HORIZON
  ) |>
  dplyr::mutate(
    
    horizon_selection_basis =
      "Frozen authoritative baseline B1 absolute-peak horizon; not selected from Fuel results"
  ) |>
  dplyr::select(
    
    comparison_id,
    model_block,
    evidence_role,
    
    horizon,
    horizon_selection_basis,
    
    baseline_term,
    fuel_term,
    
    baseline_estimate,
    baseline_std_error,
    baseline_conf_low_95,
    baseline_conf_high_95,
    baseline_p_value,
    
    fuel_estimate,
    fuel_std_error,
    fuel_conf_low_95,
    fuel_conf_high_95,
    fuel_p_value,
    
    same_sign,
    
    absolute_difference,
    
    relative_difference_defined,
    signed_relative_difference_pct,
    
    baseline_ci_excludes_zero,
    fuel_ci_excludes_zero,
    
    baseline_n_obs,
    fuel_n_obs,
    
    sample_metadata_exact
  )


# ---- 15. Cross-check h=11 selection basis -----------------------------------

baseline_b1_path <- baseline_key |>
  dplyr::filter(
    model ==
      BASELINE_B1_MODEL,
    term ==
      BASELINE_CORE_TERM
  ) |>
  dplyr::arrange(
    horizon
  )


baseline_b1_peak <- get_peak_info(
  baseline_b1_path$horizon,
  baseline_b1_path$estimate
)


preselected_horizon_matches_frozen_baseline_peak <- isTRUE(
  PRESELECTED_HORIZON %in%
    baseline_b1_path$horizon[
      abs(
        baseline_b1_path$estimate
      ) ==
        max(
          abs(
            baseline_b1_path$estimate
          )
        )
    ]
)


# ---- 16. Structural comparison gates ----------------------------------------

comparison_row_count_pass <- (
  nrow(path_comparison) ==
    EXPECTED_PATH_COMPARISON_ROWS
)


comparison_key_unique_pass <- (
  anyDuplicated(
    key_string(
      path_comparison,
      c(
        "comparison_id",
        "horizon"
      )
    )
  ) == 0L
)


comparison_horizon_structure_pass <- isTRUE(
  all(
    vapply(
      term_mapping$comparison_id,
      function(current_id) {
        
        current_h <- path_comparison$horizon[
          path_comparison$comparison_id ==
            current_id
        ]
        
        
        identical(
          current_h,
          HORIZONS
        )
      },
      FUN.VALUE = logical(1)
    )
  )
)


sample_metadata_pass <- isTRUE(
  all(
    path_comparison$sample_metadata_exact
  )
)


source_numeric_complete_finite_pass <- isTRUE(
  all(
    vapply(
      c(
        "baseline_estimate",
        "baseline_std_error",
        "baseline_conf_low_95",
        "baseline_conf_high_95",
        "baseline_p_value",
        "fuel_estimate",
        "fuel_std_error",
        "fuel_conf_low_95",
        "fuel_conf_high_95",
        "fuel_p_value"
      ),
      function(column_name) {
        
        x <- path_comparison[[column_name]]
        
        
        !anyNA(x) &&
          all(
            is.finite(
              x
            )
          )
      },
      FUN.VALUE = logical(1)
    )
  )
)


ci_order_pass <- isTRUE(
  all(
    path_comparison$baseline_conf_low_95 <=
      path_comparison$baseline_estimate
  ) &&
    all(
      path_comparison$baseline_estimate <=
        path_comparison$baseline_conf_high_95
    ) &&
    all(
      path_comparison$fuel_conf_low_95 <=
        path_comparison$fuel_estimate
    ) &&
    all(
      path_comparison$fuel_estimate <=
        path_comparison$fuel_conf_high_95
    )
)


path_summary_shape_pass <- (
  nrow(path_summary) ==
    EXPECTED_PATH_SUMMARY_ROWS
)


h11_shape_pass <- (
  nrow(h11_summary) ==
    EXPECTED_H11_ROWS &&
    all(
      h11_summary$horizon ==
        PRESELECTED_HORIZON
    )
)


mapping_count_pass <- (
  nrow(term_mapping) ==
    EXPECTED_MAPPED_PATHS
)


# ---- 17. One-row check summary ----------------------------------------------

check_summary <- tibble::tibble(
  
  comparison_family =
    "R2.2 frozen baseline-vs-fuel descriptive comparison",
  
  baseline_source =
    basename(
      input_files[["baseline_key"]]
    ),
  
  baseline_source_sha256 =
    observed_hashes[["baseline_key"]],
  
  fuel_source =
    basename(
      input_files[["fuel_key"]]
    ),
  
  fuel_source_sha256 =
    observed_hashes[["fuel_key"]],
  
  models_reestimated =
    FALSE,
  
  horizons_compared =
    "0 to 12",
  
  primary_evidence =
    "Full h=0:12 Fuel B1 path",
  
  supplementary_evidence =
    "Fuel B2 core and GPT interaction paths are supplementary/exploratory",
  
  preselected_single_horizon =
    PRESELECTED_HORIZON,
  
  preselected_horizon_basis =
    "Authoritative baseline B1 absolute-peak horizon; not selected from Fuel results",
  
  baseline_b1_abs_peak_horizons =
    baseline_b1_peak$all_peak_horizons,
  
  baseline_b1_peak_contains_h11 =
    preselected_horizon_matches_frozen_baseline_peak,
  
  relative_difference_formula =
    "100 * (fuel_estimate - baseline_estimate) / abs(baseline_estimate)",
  
  near_zero_denominator_threshold =
    NEAR_ZERO_DENOMINATOR,
  
  near_zero_rule =
    "If abs(baseline_estimate) <= threshold, signed_relative_difference_pct is NA",
  
  path_correlation =
    "Pearson correlation across the 13 horizon point estimates",
  
  peak_horizon_rule =
    "Absolute-peak horizons are descriptive only and cannot replace preselected h=11",
  
  difference_inference =
    "No cross-model difference p-value or synthetic difference SE is computed",
  
  baseline_exposure_concept =
    "Net energy imports relative to energy use",
  
  fuel_exposure_concept =
    "Net fuel trade relative to GDP",
  
  comparability_boundary =
    paste0(
      "Both measures are standardized on the same frozen 5,520-row support, ",
      "but their concepts and raw denominators differ. ",
      "Direction, dynamic shape, and standardized response magnitude may be compared; ",
      "coefficient size alone must not be interpreted as proof that the fuel effect is economically stronger."
    ),
  
  sign_interpretation_boundary =
    paste0(
      "Before R2.6 sign-convention harmonization, positive/negative coefficients are not translated ",
      "into appreciation/depreciation or amplification/compression mechanism language."
    )
)


check_summary_shape_pass <- (
  nrow(check_summary) ==
    EXPECTED_CHECK_SUMMARY_ROWS
)


# ---- 18. B-class comparison audit -------------------------------------------

audit_B <- dplyr::bind_rows(
  
  make_audit_row(
    "B_comparison_self_consistency",
    "mapping_rows",
    as.character(
      EXPECTED_MAPPED_PATHS
    ),
    as.character(
      nrow(
        term_mapping
      )
    ),
    mapping_count_pass
  ),
  
  make_audit_row(
    "B_comparison_self_consistency",
    "path_comparison_rows",
    as.character(
      EXPECTED_PATH_COMPARISON_ROWS
    ),
    as.character(
      nrow(
        path_comparison
      )
    ),
    comparison_row_count_pass
  ),
  
  make_audit_row(
    "B_comparison_self_consistency",
    "comparison_key_unique",
    "TRUE",
    format_bool(
      comparison_key_unique_pass
    ),
    comparison_key_unique_pass
  ),
  
  make_audit_row(
    "B_comparison_self_consistency",
    "each_mapped_path_has_h0_to_h12",
    "TRUE",
    format_bool(
      comparison_horizon_structure_pass
    ),
    comparison_horizon_structure_pass
  ),
  
  make_audit_row(
    "B_comparison_self_consistency",
    "baseline_fuel_sample_metadata_exact",
    "TRUE for all 52 mapped rows",
    format_bool(
      sample_metadata_pass
    ),
    sample_metadata_pass
  ),
  
  make_audit_row(
    "B_comparison_self_consistency",
    "source_numeric_fields_complete_finite",
    "TRUE",
    format_bool(
      source_numeric_complete_finite_pass
    ),
    source_numeric_complete_finite_pass
  ),
  
  make_audit_row(
    "B_comparison_self_consistency",
    "source_ci_order",
    "lower <= estimate <= upper for baseline and fuel",
    format_bool(
      ci_order_pass
    ),
    ci_order_pass
  ),
  
  make_audit_row(
    "B_comparison_self_consistency",
    "path_summary_rows",
    as.character(
      EXPECTED_PATH_SUMMARY_ROWS
    ),
    as.character(
      nrow(
        path_summary
      )
    ),
    path_summary_shape_pass
  ),
  
  make_audit_row(
    "B_comparison_self_consistency",
    "h11_summary_rows",
    as.character(
      EXPECTED_H11_ROWS
    ),
    as.character(
      nrow(
        h11_summary
      )
    ),
    h11_shape_pass
  ),
  
  make_audit_row(
    "B_comparison_self_consistency",
    "preselected_h11_matches_frozen_baseline_b1_absolute_peak",
    "TRUE",
    paste0(
      "baseline B1 peak horizon(s): ",
      baseline_b1_peak$all_peak_horizons
    ),
    preselected_horizon_matches_frozen_baseline_peak
  ),
  
  make_audit_row(
    "B_comparison_self_consistency",
    "check_summary_rows",
    as.character(
      EXPECTED_CHECK_SUMMARY_ROWS
    ),
    as.character(
      nrow(
        check_summary
      )
    ),
    check_summary_shape_pass
  )
)


final_gate_passed <- isTRUE(
  all(
    c(
      audit_A$passed,
      audit_B$passed
    )
  )
)


if (!final_gate_passed) {
  
  cat(
    "\n============================================================\n",
    "R2_2_08 COMPARISON GATE FAILED\n",
    "============================================================\n",
    sep = ""
  )
  
  
  failed_audit <- dplyr::bind_rows(
    audit_A,
    audit_B
  ) |>
    dplyr::filter(
      !passed
    )
  
  
  print(
    failed_audit,
    n = Inf,
    width = 160
  )
  
  
  stop(
    paste0(
      "R2_2_08 comparison gate failed. ",
      "No formal R2_2_08 output file was written."
    ),
    call. = FALSE
  )
}


# ---- 19. C-class governance --------------------------------------------------

relative_suppressed_n <- sum(
  !path_comparison$relative_difference_defined
)


sign_suppressed_n <- sum(
  !path_comparison$sign_comparison_defined
)


correlation_undefined_n <- sum(
  !path_summary$path_correlation_defined
)


audit_C_base <- dplyr::bind_rows(
  
  make_audit_row(
    "C_successful_bookkeeping",
    "script",
    "R2_2_08_compare_baseline_vs_fuel.R",
    "R2_2_08_compare_baseline_vs_fuel.R",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "models_reestimated",
    "FALSE",
    "FALSE",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "baseline_source",
    "R2_2_06 frozen reproduction key terms",
    basename(
      input_files[["baseline_key"]]
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "fuel_source",
    "R2_2_07 frozen formal key terms",
    basename(
      input_files[["fuel_key"]]
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "primary_result_hierarchy",
    "Fuel B1 is primary R2.2 result",
    "Fuel B1 is primary R2.2 result",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "b2_result_hierarchy",
    "Fuel B2 and GPT interactions supplementary/exploratory",
    "Fuel B2 and GPT interactions supplementary/exploratory",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "main_evidence_horizon_rule",
    "full h=0:12 path",
    "full h=0:12 path",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "preselected_single_horizon",
    "11",
    as.character(
      PRESELECTED_HORIZON
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "fuel_peak_used_for_horizon_selection",
    "FALSE",
    "FALSE",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "near_zero_denominator_threshold",
    "sqrt(.Machine$double.eps)",
    format_number(
      NEAR_ZERO_DENOMINATOR
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "relative_difference_suppressed_rows",
    "descriptive count only",
    as.character(
      relative_suppressed_n
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "sign_comparison_suppressed_rows",
    "descriptive count only",
    as.character(
      sign_suppressed_n
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "undefined_path_correlations",
    "descriptive count only",
    as.character(
      correlation_undefined_n
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "cross_model_difference_p_value_computed",
    "FALSE",
    "FALSE",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "cross_model_difference_se_constructed",
    "FALSE",
    "FALSE",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "absolute_peak_horizon_role",
    "descriptive only",
    "descriptive only",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "economic_unit_equivalence_claim",
    "FALSE",
    "FALSE",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "pre_r2_6_sign_translation",
    "FALSE",
    "FALSE",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "csv_double_text_serialization",
    "ordinary doubles serialized as sprintf(\"%.17g\") with exact token identity enforced",
    "ordinary doubles serialized as sprintf(\"%.17g\") with exact token identity enforced",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "csv_numeric_readback_parser",
    "character tokenization + base::as.double() for ordinary doubles",
    "character tokenization + base::as.double() for ordinary doubles",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "csv_nan_na_identity_check",
    "NaN and NA remain distinguishable",
    "NaN and NA remain distinguishable",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "csv_serialization_relative_tolerance",
    format_number(
      SERIALIZATION_REL_TOL
    ),
    format_number(
      SERIALIZATION_REL_TOL
    ),
    TRUE
  )
)


# ---- 20. Verified formal-output writer --------------------------------------

write_formal_outputs <- function() {
  
  temp_paths <- character(0)
  
  
  on.exit(
    {
      
      existing_temp <- temp_paths[
        file.exists(
          temp_paths
        )
      ]
      
      
      if (length(
        existing_temp
      ) > 0L) {
        
        file.remove(
          existing_temp
        )
      }
    },
    add = TRUE
  )
  
  
  formal_data <- list(
    
    path_comparison =
      path_comparison,
    
    path_summary =
      path_summary,
    
    h11_summary =
      h11_summary,
    
    check_summary =
      check_summary
  )
  
  
  non_audit_names <- names(
    formal_data
  )
  
  
  verified_temp <- vector(
    "list",
    length(
      non_audit_names
    )
  )
  
  
  names(
    verified_temp
  ) <- non_audit_names
  
  
  for (output_name in non_audit_names) {
    
    verified_temp[[output_name]] <- write_verified_temp(
      
      data =
        formal_data[[output_name]],
      
      final_path =
        output_files[[output_name]]
    )
    
    
    temp_paths <- c(
      temp_paths,
      verified_temp[[output_name]]$temp_path
    )
  }
  
  
  non_audit_hashes <- vapply(
    non_audit_names,
    function(output_name) {
      
      verified_temp[[output_name]]$sha256
    },
    FUN.VALUE = character(1)
  )
  
  
  audit_C_outputs <- dplyr::bind_rows(
    
    make_audit_row(
      "C_successful_bookkeeping",
      "path_comparison_output_sha256",
      "verified pre-promotion SHA-256",
      non_audit_hashes[["path_comparison"]],
      TRUE
    ),
    
    make_audit_row(
      "C_successful_bookkeeping",
      "path_summary_output_sha256",
      "verified pre-promotion SHA-256",
      non_audit_hashes[["path_summary"]],
      TRUE
    ),
    
    make_audit_row(
      "C_successful_bookkeeping",
      "h11_summary_output_sha256",
      "verified pre-promotion SHA-256",
      non_audit_hashes[["h11_summary"]],
      TRUE
    ),
    
    make_audit_row(
      "C_successful_bookkeeping",
      "check_summary_output_sha256",
      "verified pre-promotion SHA-256",
      non_audit_hashes[["check_summary"]],
      TRUE
    )
  )
  
  
  audit_output <- dplyr::bind_rows(
    audit_A,
    audit_B,
    audit_C_base,
    audit_C_outputs
  )
  
  
  verified_audit <- write_verified_temp(
    
    data =
      audit_output,
    
    final_path =
      output_files[["audit"]]
  )
  
  
  temp_paths <- c(
    temp_paths,
    verified_audit$temp_path
  )
  
  
  all_output_names <- c(
    non_audit_names,
    "audit"
  )
  
  
  all_temp_paths <- c(
    
    vapply(
      non_audit_names,
      function(output_name) {
        
        verified_temp[[output_name]]$temp_path
      },
      FUN.VALUE = character(1)
    ),
    
    audit =
      verified_audit$temp_path
  )
  
  
  all_expected_hashes <- c(
    non_audit_hashes,
    audit =
      verified_audit$sha256
  )
  
  
  all_final_paths <- output_files[
    all_output_names
  ]
  
  
  promoted_hashes <- promote_verified_outputs(
    
    temp_paths =
      unname(
        all_temp_paths
      ),
    
    final_paths =
      unname(
        all_final_paths
      ),
    
    expected_hashes =
      unname(
        all_expected_hashes
      )
  )
  
  
  names(
    promoted_hashes
  ) <- all_output_names
  
  
  list(
    
    audit =
      audit_output,
    
    hashes =
      promoted_hashes
  )
}


formal_outputs <- write_formal_outputs()


# ---- 21. Final console report ------------------------------------------------

cat(
  "\n============================================================\n",
  "R2_2_08 BASELINE VS FUEL COMPARISON PASSED\n",
  "============================================================\n\n",
  sep = ""
)


cat(
  "Baseline source:\n",
  normalizePath(
    input_files[["baseline_key"]],
    winslash = "/",
    mustWork = TRUE
  ),
  "\nSHA-256: ",
  observed_hashes[["baseline_key"]],
  "\n\n",
  
  "Fuel source:\n",
  normalizePath(
    input_files[["fuel_key"]],
    winslash = "/",
    mustWork = TRUE
  ),
  "\nSHA-256: ",
  observed_hashes[["fuel_key"]],
  "\n\n",
  
  sep = ""
)


cat(
  "Mapped paths: ",
  nrow(
    term_mapping
  ),
  " / ",
  EXPECTED_MAPPED_PATHS,
  "\n",
  
  "Path-comparison rows: ",
  nrow(
    path_comparison
  ),
  " / ",
  EXPECTED_PATH_COMPARISON_ROWS,
  "\n",
  
  "Path-summary rows: ",
  nrow(
    path_summary
  ),
  " / ",
  EXPECTED_PATH_SUMMARY_ROWS,
  "\n",
  
  "h=11 summary rows: ",
  nrow(
    h11_summary
  ),
  " / ",
  EXPECTED_H11_ROWS,
  "\n\n",
  
  sep = ""
)


cat(
  "Final A/B comparison audit passed: ",
  final_gate_passed,
  "\n",
  
  "Models re-estimated: FALSE\n",
  
  "Cross-model difference p-value computed: FALSE\n",
  
  "Cross-model difference SE constructed: FALSE\n",
  
  "Preselected single-horizon summary: h=",
  PRESELECTED_HORIZON,
  "\n",
  
  "Frozen baseline B1 absolute-peak horizon(s): ",
  baseline_b1_peak$all_peak_horizons,
  "\n",
  
  "h=11 is contained in frozen baseline B1 absolute peak: ",
  preselected_horizon_matches_frozen_baseline_peak,
  "\n\n",
  
  sep = ""
)


cat(
  "===== PATH SUMMARY =====\n"
)


print(
  as.data.frame(
    path_summary
  ),
  row.names = FALSE
)


cat(
  "\n===== PRESELECTED h=11 SUMMARY =====\n"
)


print(
  as.data.frame(
    h11_summary
  ),
  row.names = FALSE
)


cat(
  "\n===== FORMAL OUTPUTS =====\n"
)


for (output_name in names(
  output_files
)) {
  
  cat(
    output_name,
    ":\n",
    
    normalizePath(
      output_files[[output_name]],
      winslash = "/",
      mustWork = TRUE
    ),
    
    "\nSHA-256: ",
    formal_outputs$hashes[[output_name]],
    "\n\n",
    
    sep = ""
  )
}


cat(
  "===== FULL AUDIT =====\n"
)


print(
  formal_outputs$audit,
  n = Inf,
  width = 160
)


cat(
  "\nR2_2_08 completed successfully.\n",
  "No model was estimated or re-estimated.\n",
  "The full h=0:12 paths remain the primary comparison evidence.\n",
  "Fuel B1 remains the primary R2.2 robustness result.\n",
  "Fuel B2 and GPT interactions remain supplementary/exploratory.\n",
  "h=11 is used only as the pre-specified single-horizon summary.\n",
  "Fuel-specific peak horizons are descriptive only and do not alter h=11.\n",
  "No cross-model difference p-value or synthetic difference SE was computed.\n",
  "The two standardized exposure measures are not treated as having identical raw economic units.\n",
  "No appreciation/depreciation or amplification/compression interpretation is imposed before R2.6.\n",
  sep = ""
)