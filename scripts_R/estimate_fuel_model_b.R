# ==============================================================================
# R2_2_07_estimate_fuel_model_b.R
#
# Formal R2.2 fuel-trade-exposure Model B estimation.
#
# Purpose:
#
#   Estimate the pre-frozen R2.2 alternative-exposure specifications:
#
#     Fuel B1:
#       Shock x FuelExposure
#
#     Fuel B2:
#       Shock x FuelExposure
#       FuelExposure x GPT
#       Shock x FuelExposure x GPT
#
#   using the SAME horizon construction, unified common-sample rule,
#   fixed effects, clustering rule, coefficient extraction convention,
#   and serialization governance frozen in R2_2_05 / R2_2_06.
#
# ------------------------------------------------------------------------------
# IMPORTANT GOVERNANCE
# ------------------------------------------------------------------------------
#
# This script:
#
#   - DOES NOT re-standardize fuel exposure;
#   - DOES NOT apply another 12-month lag;
#   - DOES NOT reconstruct frozen baseline Shock x Exposure columns;
#   - DOES NOT re-estimate the baseline Model B;
#   - DOES NOT change the sample after seeing fuel coefficients;
#   - DOES NOT change inference after seeing fuel coefficients;
#   - DOES NOT select horizons based on significance.
#
# The frozen standardized fuel variable is:
#
#   fuel_trade_exposure_lag1y_z
#
# The lag1y timing has already been completed upstream:
#
#   annual source year y -> calendar year y+1
#
# No additional lag is permitted.
#
# ------------------------------------------------------------------------------
# Frozen R2.2 standardized input
# ------------------------------------------------------------------------------
#
#   panel_fuel_trade_exposure_standardized.csv
#
# SHA-256:
#
#   b12a032f3295416bf9dd38fdf7f24dc595f556010ddfb1becb99676f275f1aac
#
# ------------------------------------------------------------------------------
# Frozen prerequisite: R2_2_05 common-sample/design output
# ------------------------------------------------------------------------------
#
#   design_common_sample_by_horizon.csv
#
# SHA-256:
#
#   c07234a9a261bf498817fa3bafb41e35f2f05b9b5b43d7a0cfb8016b39e86317
#
# R2_2_07 requires the frozen R2_2_05 design to show:
#
#   - horizons 0:12;
#   - common_n = 5520 - 20*h;
#   - natural Fuel B1 sample = common sample;
#   - natural Fuel B2 sample = common sample;
#   - all four natural key sets identical;
#   - constrained Fuel B1 / B2 key sets equal common;
#   - all constrained key sets equal common.
#
# ------------------------------------------------------------------------------
# Frozen prerequisite: R2_2_06 baseline reproduction audit
# ------------------------------------------------------------------------------
#
#   baseline_reproduction_audit.csv
#
# SHA-256:
#
#   7c92546146614baf98116da86a774b93cb34b3c57e3f5369c21b524eff82d0b8
#
# R2_2_07 requires the frozen audit to confirm:
#
#   - all R2_2_06 audit rows passed;
#   - 26 baseline estimations completed;
#   - 130 full coefficient rows reproduced;
#   - 52 key-term rows reproduced;
#   - fuel coefficients were NOT estimated in R2_2_06;
#   - fuel estimation permission was unlocked.
#
# ------------------------------------------------------------------------------
# Environment
# ------------------------------------------------------------------------------
#
# fixest MUST equal:
#
#   0.14.0
#
# No explicit SSC override.
#
# Formal inference:
#
#   vcov = ~ iso3 + date_fe
#
# i.e. country x month/date two-way clustering.
#
# ------------------------------------------------------------------------------
# LP construction
# ------------------------------------------------------------------------------
#
# FIRST:
#
#   model_ready_main == 1
#
# giving the frozen 5,520-row balanced panel.
#
# THEN, within each country:
#
#   ln_exr_lead_h = lead(ln_exr, h)
#
#   response_date = lead(date, h)
#
#   lp_response =
#       ln_exr_lead_h - ln_exr_lag1
#
# for h = 0:12.
#
# ------------------------------------------------------------------------------
# Unified common-sample contract
# ------------------------------------------------------------------------------
#
# At each horizon:
#
#   1. construct LP response inside the frozen 5,520-row sample;
#
#   2. construct baseline lower-order Exposure x GPT locally only for
#      common-sample determination;
#
#   3. construct the three NEW fuel interaction terms;
#
#   4. take complete cases over the SAME 15-variable union frozen in
#      R2_2_05, including response_date;
#
#   5. use exactly that SAME common_lp_data for Fuel B1 and Fuel B2.
#
# Expected:
#
#   N_h       = 5520 - 20*h
#   countries = 20
#   months    = 276 - h
#
# ------------------------------------------------------------------------------
# Fuel B1
# ------------------------------------------------------------------------------
#
# lp_response ~
#   oil_supply_z_x_fuel_trade_exposure_lag1y_z +
#   fuel_trade_exposure_lag1y_z +
#   dln_exr_lag1 +
#   dln_exr_lag2 |
#   iso3 + date_fe
#
# ------------------------------------------------------------------------------
# Fuel B2
# ------------------------------------------------------------------------------
#
# lp_response ~
#   oil_supply_z_x_fuel_trade_exposure_lag1y_z +
#   fuel_trade_exposure_lag1y_z_x_gpt_z +
#   oil_supply_z_x_fuel_trade_exposure_lag1y_z_x_gpt_z +
#   fuel_trade_exposure_lag1y_z +
#   dln_exr_lag1 +
#   dln_exr_lag2 |
#   iso3 + date_fe
#
# ------------------------------------------------------------------------------
# Formal output structure
# ------------------------------------------------------------------------------
#
# 1. fuel_model_b_all_coefficients.csv
#      130 rows
#
# 2. fuel_model_b_key_terms.csv
#      52 rows
#
# 3. fuel_model_b_horizon_sample.csv
#      13 rows
#
# 4. fuel_model_b_check_summary.csv
#      1 row
#
# 5. fuel_model_b_audit.csv
#
# Key terms:
#
#   Fuel B1:
#     Shock x FuelExposure
#
#   Fuel B2:
#     Shock x FuelExposure
#     FuelExposure x GPT
#     Shock x FuelExposure x GPT
#
# ------------------------------------------------------------------------------
# CSV serialization
# ------------------------------------------------------------------------------
#
# Inherits the formally validated R2_2_06 contract:
#
#   ordinary double
#       -> sprintf("%.17g")
#       -> CSV character tokenization
#       -> base::as.double()
#
# Every ordinary-double token must exactly equal sprintf("%.17g").
#
# NaN and NA are explicitly distinguished in serialization verification.
#
# Frozen read-back relative tolerance remains:
#
#   32 * .Machine$double.eps
#
# This is ONLY a CSV serialization/read-back tolerance.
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
  "digest",
  "fixest",
  "lubridate"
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

EXPECTED_FIXEST_VERSION <- "0.14.0"


HORIZONS <- 0L:12L


EXPECTED_TOTAL_ROWS <- 6220L
EXPECTED_MAIN_ROWS <- 5520L
EXPECTED_OUTSIDE_ROWS <- 700L

EXPECTED_COUNTRIES <- 20L
EXPECTED_MAIN_MONTHS <- 276L

EXPECTED_ESTIMATION_COUNT <- 26L
EXPECTED_ALL_COEFFICIENT_ROWS <- 130L
EXPECTED_KEY_TERM_ROWS <- 52L
EXPECTED_HORIZON_ROWS <- 13L
EXPECTED_CHECK_SUMMARY_ROWS <- 1L


MODEL_START_DATE <- as.Date(
  "2001-01-01"
)

MODEL_END_DATE <- as.Date(
  "2023-12-01"
)


MAIN_MONTHS <- seq.Date(
  MODEL_START_DATE,
  MODEL_END_DATE,
  by = "month"
)


SERIALIZATION_REL_TOL <-
  32 * .Machine$double.eps


REQUIRED_CI_METHOD <-
  "stats::confint(model, level = 0.95); S3 -> confint.fixest"

REQUIRED_NOBS_METHOD <-
  "stats::nobs"


FUEL_B1_MODEL <-
  "Model_B1_oil_supply_x_fuel_trade_exposure_20c"

FUEL_B2_MODEL <-
  "Model_B2_oil_supply_x_fuel_trade_exposure_x_GPT_20c"


FUEL_EXPOSURE <-
  "fuel_trade_exposure_lag1y_z"

FUEL_SHOCK_X_EXPOSURE <-
  "oil_supply_z_x_fuel_trade_exposure_lag1y_z"

FUEL_EXPOSURE_X_GPT <-
  "fuel_trade_exposure_lag1y_z_x_gpt_z"

FUEL_TRIPLE <-
  "oil_supply_z_x_fuel_trade_exposure_lag1y_z_x_gpt_z"


BASELINE_EXPOSURE_X_GPT_LOCAL <-
  "baseline_exposure_lag1y_z_x_gpt_z"


EXPECTED_PANEL_SHA256 <-
  "b12a032f3295416bf9dd38fdf7f24dc595f556010ddfb1becb99676f275f1aac"


EXPECTED_R2_2_05_HORIZON_SHA256 <-
  "c07234a9a261bf498817fa3bafb41e35f2f05b9b5b43d7a0cfb8016b39e86317"


EXPECTED_R2_2_06_AUDIT_SHA256 <-
  "7c92546146614baf98116da86a774b93cb34b3c57e3f5369c21b524eff82d0b8"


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
      as.character(audit_class),
    
    check_id =
      as.character(check_id),
    
    expected =
      as.character(expected),
    
    observed =
      as.character(observed),
    
    passed =
      isTRUE(passed)
  )
}


safe_min_date <- function(x) {
  
  if (
    length(x) == 0L ||
    all(is.na(x))
  ) {
    
    return(
      as.Date(NA)
    )
  }
  
  min(
    x,
    na.rm = TRUE
  )
}


safe_max_date <- function(x) {
  
  if (
    length(x) == 0L ||
    all(is.na(x))
  ) {
    
    return(
      as.Date(NA)
    )
  }
  
  max(
    x,
    na.rm = TRUE
  )
}


safe_nobs <- function(
    model,
    data_used) {
  
  n <- tryCatch(
    stats::nobs(
      model
    ),
    error = function(e) NA_real_
  )
  
  
  if (
    length(n) == 0L ||
    is.na(n[[1]]) ||
    !is.finite(n[[1]])
  ) {
    
    return(
      list(
        
        n_obs =
          as.integer(
            nrow(
              data_used
            )
          ),
        
        method =
          "nrow fallback after stats::nobs failure"
      )
    )
  }
  
  
  list(
    
    n_obs =
      as.integer(
        n[[1]]
      ),
    
    method =
      REQUIRED_NOBS_METHOD
  )
}


get_collin_vars <- function(model) {
  
  x <- model$collin.var
  
  
  if (
    is.null(x) ||
    length(x) == 0L
  ) {
    
    return(
      "none"
    )
  }
  
  
  paste(
    x,
    collapse = " | "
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
    as.double(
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


# ---- 3. Serialization helpers ------------------------------------------------
#
# Formal R2_2_06 serialization contract:
#
#   ordinary double
#       -> sprintf("%.17g")
#       -> character tokenization
#       -> base::as.double()
#
# NaN and NA are explicitly distinguished by verification.
#
# Frozen relative tolerance remains 32 * machine epsilon.
# ------------------------------------------------------------------------------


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
  
  
  column_checks <- vapply(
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
    column_checks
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
      column_name,
      " [",
      paste(
        class(
          original_value
        ),
        collapse = " | "
      ),
      "]"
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
          ".R2_2_07_backup_",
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


# ---- 4. Resolve project roots ------------------------------------------------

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

script_rel <- "scripts_R/estimate_fuel_model_b.R"

canonical_script <- normalizePath(
  file.path(package_root, script_rel),
  winslash = "/",
  mustWork = TRUE
)

if (!identical(launch_script, canonical_script)) {
  stop("Launch file does not match canonical path.", call. = FALSE)
}

panel_data_dir <- file.path(
  package_root,
  "data",
  "clean_data"
)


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
      "Output directory does not exist:\n",
      table_dir
    ),
    call. = FALSE
  )
}


# ---- 5. Explicit input/output paths -----------------------------------------

panel_file <- file.path(
  panel_data_dir,
  "panel_fuel_trade_exposure_standardized.csv"
)


prerequisite_files <- c(
  
  design_05 = file.path(
    table_dir,
    "design_common_sample_by_horizon.csv"
  ),
  
  baseline_audit_06 = file.path(
    table_dir,
    "baseline_reproduction_audit.csv"
  )
)


output_files <- c(
  
  all_coefficients = file.path(
    table_dir,
    "fuel_model_b_all_coefficients.csv"
  ),
  
  key_terms = file.path(
    table_dir,
    "fuel_model_b_key_terms.csv"
  ),
  
  horizon_sample = file.path(
    table_dir,
    "fuel_model_b_horizon_sample.csv"
  ),
  
  check_summary = file.path(
    table_dir,
    "fuel_model_b_check_summary.csv"
  ),
  
  audit = file.path(
    table_dir,
    "fuel_model_b_audit.csv"
  )
)


# ---- 6. Environment and frozen-hash gates -----------------------------------

current_fixest_version <-
  as.character(
    utils::packageVersion(
      "fixest"
    )
  )


if (!identical(
  current_fixest_version,
  EXPECTED_FIXEST_VERSION
)) {
  
  stop(
    paste0(
      "fixest version hard gate failed.\n",
      "Expected: ",
      EXPECTED_FIXEST_VERSION,
      "\nObserved: ",
      current_fixest_version
    ),
    call. = FALSE
  )
}


observed_panel_sha256 <- sha256_file(
  panel_file
)


if (!identical(
  observed_panel_sha256,
  EXPECTED_PANEL_SHA256
)) {
  
  stop(
    paste0(
      "Frozen standardized panel SHA-256 mismatch.\n",
      "Expected: ",
      EXPECTED_PANEL_SHA256,
      "\nObserved: ",
      observed_panel_sha256
    ),
    call. = FALSE
  )
}


observed_05_sha256 <- sha256_file(
  prerequisite_files[["design_05"]]
)


if (!identical(
  observed_05_sha256,
  EXPECTED_R2_2_05_HORIZON_SHA256
)) {
  
  stop(
    paste0(
      "Frozen R2_2_05 horizon-design SHA-256 mismatch.\n",
      "Expected: ",
      EXPECTED_R2_2_05_HORIZON_SHA256,
      "\nObserved: ",
      observed_05_sha256
    ),
    call. = FALSE
  )
}


observed_06_audit_sha256 <- sha256_file(
  prerequisite_files[["baseline_audit_06"]]
)


if (!identical(
  observed_06_audit_sha256,
  EXPECTED_R2_2_06_AUDIT_SHA256
)) {
  
  stop(
    paste0(
      "Frozen R2_2_06 audit SHA-256 mismatch.\n",
      "Expected: ",
      EXPECTED_R2_2_06_AUDIT_SHA256,
      "\nObserved: ",
      observed_06_audit_sha256
    ),
    call. = FALSE
  )
}


# ---- 7. Read frozen R2_2_05 design ------------------------------------------

design_05_raw <- readr::read_csv(
  prerequisite_files[["design_05"]],
  
  col_types = readr::cols(
    .default =
      readr::col_character()
  ),
  
  lazy = FALSE,
  show_col_types = FALSE,
  progress = FALSE
)


design_05_problems <- readr::problems(
  design_05_raw
)


required_design_05_columns <- c(
  "horizon",
  "common_n",
  "min_n_per_country",
  "first_base_date",
  "last_base_date",
  "natural_baseline_b1_n",
  "natural_baseline_b1_extra_vs_common",
  "natural_baseline_b2_n",
  "natural_baseline_b2_extra_vs_common",
  "natural_fuel_b1_n",
  "natural_fuel_b1_extra_vs_common",
  "natural_fuel_b2_n",
  "natural_fuel_b2_extra_vs_common",
  "natural_all_four_key_sets_identical",
  "constrained_fuel_b1_equals_common",
  "constrained_fuel_b2_equals_common",
  "all_constrained_key_sets_equal_common",
  "b1_rank",
  "b2_full_rank",
  "b2_increment_rank"
)


missing_design_05_columns <- setdiff(
  required_design_05_columns,
  names(
    design_05_raw
  )
)


if (length(
  missing_design_05_columns
) > 0L) {
  
  stop(
    paste0(
      "Frozen R2_2_05 design file is missing required column(s): ",
      paste(
        missing_design_05_columns,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


design_05 <- data.frame(
  
  horizon =
    parse_integer_strict(
      design_05_raw$horizon,
      "R2_2_05.horizon"
    ),
  
  common_n =
    parse_integer_strict(
      design_05_raw$common_n,
      "R2_2_05.common_n"
    ),
  
  min_n_per_country =
    parse_integer_strict(
      design_05_raw$min_n_per_country,
      "R2_2_05.min_n_per_country"
    ),
  
  first_base_date =
    parse_date_strict(
      design_05_raw$first_base_date,
      "R2_2_05.first_base_date"
    ),
  
  last_base_date =
    parse_date_strict(
      design_05_raw$last_base_date,
      "R2_2_05.last_base_date"
    ),
  
  natural_baseline_b1_n =
    parse_integer_strict(
      design_05_raw$natural_baseline_b1_n,
      "R2_2_05.natural_baseline_b1_n"
    ),
  
  natural_baseline_b1_extra_vs_common =
    parse_integer_strict(
      design_05_raw$natural_baseline_b1_extra_vs_common,
      "R2_2_05.natural_baseline_b1_extra_vs_common"
    ),
  
  natural_baseline_b2_n =
    parse_integer_strict(
      design_05_raw$natural_baseline_b2_n,
      "R2_2_05.natural_baseline_b2_n"
    ),
  
  natural_baseline_b2_extra_vs_common =
    parse_integer_strict(
      design_05_raw$natural_baseline_b2_extra_vs_common,
      "R2_2_05.natural_baseline_b2_extra_vs_common"
    ),
  
  natural_fuel_b1_n =
    parse_integer_strict(
      design_05_raw$natural_fuel_b1_n,
      "R2_2_05.natural_fuel_b1_n"
    ),
  
  natural_fuel_b1_extra_vs_common =
    parse_integer_strict(
      design_05_raw$natural_fuel_b1_extra_vs_common,
      "R2_2_05.natural_fuel_b1_extra_vs_common"
    ),
  
  natural_fuel_b2_n =
    parse_integer_strict(
      design_05_raw$natural_fuel_b2_n,
      "R2_2_05.natural_fuel_b2_n"
    ),
  
  natural_fuel_b2_extra_vs_common =
    parse_integer_strict(
      design_05_raw$natural_fuel_b2_extra_vs_common,
      "R2_2_05.natural_fuel_b2_extra_vs_common"
    ),
  
  natural_all_four_key_sets_identical =
    parse_logical_strict(
      design_05_raw$natural_all_four_key_sets_identical,
      "R2_2_05.natural_all_four_key_sets_identical"
    ),
  
  constrained_fuel_b1_equals_common =
    parse_logical_strict(
      design_05_raw$constrained_fuel_b1_equals_common,
      "R2_2_05.constrained_fuel_b1_equals_common"
    ),
  
  constrained_fuel_b2_equals_common =
    parse_logical_strict(
      design_05_raw$constrained_fuel_b2_equals_common,
      "R2_2_05.constrained_fuel_b2_equals_common"
    ),
  
  all_constrained_key_sets_equal_common =
    parse_logical_strict(
      design_05_raw$all_constrained_key_sets_equal_common,
      "R2_2_05.all_constrained_key_sets_equal_common"
    ),
  
  b1_rank =
    parse_integer_strict(
      design_05_raw$b1_rank,
      "R2_2_05.b1_rank"
    ),
  
  b2_full_rank =
    parse_integer_strict(
      design_05_raw$b2_full_rank,
      "R2_2_05.b2_full_rank"
    ),
  
  b2_increment_rank =
    parse_integer_strict(
      design_05_raw$b2_increment_rank,
      "R2_2_05.b2_increment_rank"
    ),
  
  stringsAsFactors = FALSE
)


design_05 <- design_05[
  order(
    design_05$horizon
  ),
  ,
  drop = FALSE
]


expected_horizon_n <- (
  EXPECTED_MAIN_ROWS -
    EXPECTED_COUNTRIES *
    HORIZONS
)


expected_horizon_months <- (
  EXPECTED_MAIN_MONTHS -
    HORIZONS
)


expected_last_base_dates <-
  MAIN_MONTHS[
    EXPECTED_MAIN_MONTHS -
      HORIZONS
  ]


design_05_structure_pass <- isTRUE(
  nrow(design_05) ==
    EXPECTED_HORIZON_ROWS &&
    identical(
      design_05$horizon,
      HORIZONS
    ) &&
    identical(
      design_05$common_n,
      as.integer(
        expected_horizon_n
      )
    ) &&
    identical(
      design_05$min_n_per_country,
      as.integer(
        expected_horizon_months
      )
    ) &&
    all(
      design_05$first_base_date ==
        MODEL_START_DATE
    ) &&
    identical(
      design_05$last_base_date,
      expected_last_base_dates
    )
)


design_05_natural_sample_pass <- isTRUE(
  all(
    design_05$natural_baseline_b1_n ==
      design_05$common_n
  ) &&
    all(
      design_05$natural_baseline_b2_n ==
        design_05$common_n
    ) &&
    all(
      design_05$natural_fuel_b1_n ==
        design_05$common_n
    ) &&
    all(
      design_05$natural_fuel_b2_n ==
        design_05$common_n
    ) &&
    all(
      design_05$natural_baseline_b1_extra_vs_common ==
        0L
    ) &&
    all(
      design_05$natural_baseline_b2_extra_vs_common ==
        0L
    ) &&
    all(
      design_05$natural_fuel_b1_extra_vs_common ==
        0L
    ) &&
    all(
      design_05$natural_fuel_b2_extra_vs_common ==
        0L
    ) &&
    all(
      design_05$natural_all_four_key_sets_identical
    )
)


design_05_constrained_sample_pass <- isTRUE(
  all(
    design_05$constrained_fuel_b1_equals_common
  ) &&
    all(
      design_05$constrained_fuel_b2_equals_common
    ) &&
    all(
      design_05$all_constrained_key_sets_equal_common
    )
)


design_05_rank_pass <- isTRUE(
  all(
    design_05$b1_rank ==
      2L
  ) &&
    all(
      design_05$b2_full_rank ==
        4L
    ) &&
    all(
      design_05$b2_increment_rank ==
        2L
    )
)


# ---- 8. Read frozen R2_2_06 baseline audit ----------------------------------

audit_06_raw <- readr::read_csv(
  prerequisite_files[["baseline_audit_06"]],
  
  col_types = readr::cols(
    .default =
      readr::col_character()
  ),
  
  lazy = FALSE,
  show_col_types = FALSE,
  progress = FALSE
)


audit_06_problems <- readr::problems(
  audit_06_raw
)


required_audit_06_columns <- c(
  "audit_class",
  "check_id",
  "expected",
  "observed",
  "passed"
)


missing_audit_06_columns <- setdiff(
  required_audit_06_columns,
  names(
    audit_06_raw
  )
)


if (length(
  missing_audit_06_columns
) > 0L) {
  
  stop(
    paste0(
      "Frozen R2_2_06 audit is missing required column(s): ",
      paste(
        missing_audit_06_columns,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


audit_06_passed <- parse_logical_strict(
  audit_06_raw$passed,
  "R2_2_06.passed"
)


audit_06_all_rows_pass <- isTRUE(
  length(
    audit_06_passed
  ) > 0L &&
    all(
      audit_06_passed
    )
)


get_audit_06_observed <- function(check_id_value) {
  
  index <- which(
    audit_06_raw$check_id ==
      check_id_value
  )
  
  
  if (length(index) != 1L) {
    
    stop(
      paste0(
        "Expected exactly one R2_2_06 audit row for check_id: ",
        check_id_value
      ),
      call. = FALSE
    )
  }
  
  
  audit_06_raw$observed[[index]]
}


audit_06_required_checks_present <- isTRUE(
  all(
    c(
      "estimation_count",
      "current_all_coefficients_rows",
      "current_key_term_rows",
      "fuel_coefficients_estimated",
      "fuel_estimation_permission"
    ) %in%
      audit_06_raw$check_id
  )
)


if (!audit_06_required_checks_present) {
  
  stop(
    "Frozen R2_2_06 audit does not contain all required unlock checks.",
    call. = FALSE
  )
}


audit_06_unlock_pass <- isTRUE(
  
  trimws(
    get_audit_06_observed(
      "estimation_count"
    )
  ) == "26" &&
    
    trimws(
      get_audit_06_observed(
        "current_all_coefficients_rows"
      )
    ) == "130" &&
    
    trimws(
      get_audit_06_observed(
        "current_key_term_rows"
      )
    ) == "52" &&
    
    toupper(
      trimws(
        get_audit_06_observed(
          "fuel_coefficients_estimated"
        )
      )
    ) == "FALSE" &&
    
    grepl(
      "all R2_2_06 A/B hard gates passed",
      get_audit_06_observed(
        "fuel_estimation_permission"
      ),
      fixed = TRUE
    )
)


# ---- 9. Read frozen standardized panel --------------------------------------

panel <- readr::read_csv(
  panel_file,
  
  col_types = readr::cols(
    
    .default =
      readr::col_guess(),
    
    date =
      readr::col_date(
        format = "%Y-%m-%d"
      ),
    
    iso3 =
      readr::col_character(),
    
    country =
      readr::col_character(),
    
    group =
      readr::col_character(),
    
    model_ready_main =
      readr::col_double(),
    
    ln_exr =
      readr::col_double(),
    
    ln_exr_lag1 =
      readr::col_double(),
    
    dln_exr_lag1 =
      readr::col_double(),
    
    dln_exr_lag2 =
      readr::col_double(),
    
    oil_supply_shock_z =
      readr::col_double(),
    
    gpt_z =
      readr::col_double(),
    
    energy_exposure_lag1y_z =
      readr::col_double(),
    
    oil_supply_z_x_exposure_lag1y_z =
      readr::col_double(),
    
    oil_supply_z_x_exposure_lag1y_z_x_gpt_z =
      readr::col_double(),
    
    fuel_trade_exposure_lag1y_z =
      readr::col_double()
  ),
  
  lazy = FALSE,
  show_col_types = FALSE,
  progress = FALSE
)


panel_problems <- readr::problems(
  panel
)


required_panel_columns <- c(
  "date",
  "iso3",
  "country",
  "group",
  "model_ready_main",
  "ln_exr",
  "ln_exr_lag1",
  "dln_exr_lag1",
  "dln_exr_lag2",
  "oil_supply_shock_z",
  "gpt_z",
  "energy_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z",
  "fuel_trade_exposure_lag1y_z"
)


missing_panel_columns <- setdiff(
  required_panel_columns,
  names(
    panel
  )
)


if (length(
  missing_panel_columns
) > 0L) {
  
  stop(
    paste0(
      "Frozen standardized panel is missing required column(s): ",
      paste(
        missing_panel_columns,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


generated_design_columns <- c(
  "ln_exr_lead_h",
  "response_date",
  "lp_response",
  "date_fe",
  BASELINE_EXPOSURE_X_GPT_LOCAL,
  FUEL_SHOCK_X_EXPOSURE,
  FUEL_EXPOSURE_X_GPT,
  FUEL_TRIPLE
)


preexisting_generated_columns <- intersect(
  generated_design_columns,
  names(
    panel
  )
)


if (length(
  preexisting_generated_columns
) > 0L) {
  
  stop(
    paste0(
      "Generated R2_2_07 design column(s) unexpectedly pre-exist: ",
      paste(
        preexisting_generated_columns,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


model_ready_valid <- (
  !anyNA(
    panel$model_ready_main
  ) &&
    all(
      panel$model_ready_main %in%
        c(
          0,
          1
        )
    )
)


if (!model_ready_valid) {
  
  stop(
    "model_ready_main is not a complete binary 0/1 field.",
    call. = FALSE
  )
}


panel <- panel |>
  dplyr::mutate(
    model_ready_main =
      as.integer(
        model_ready_main
      )
  )


main_sample <- panel |>
  dplyr::filter(
    model_ready_main == 1L
  ) |>
  dplyr::arrange(
    iso3,
    date
  )


main_key_unique <- (
  anyDuplicated(
    key_string(
      main_sample,
      c(
        "iso3",
        "date"
      )
    )
  ) == 0L
)


main_sample_balanced <- (
  nrow(main_sample) ==
    dplyr::n_distinct(
      main_sample$iso3
    ) *
    dplyr::n_distinct(
      main_sample$date
    )
)


fuel_support_missing <- sum(
  is.na(
    main_sample[[FUEL_EXPOSURE]]
  )
)


fuel_outside_nonmissing <- sum(
  !is.na(
    panel[[FUEL_EXPOSURE]][
      panel$model_ready_main == 0L
    ]
  )
)


# ---- 10. A-class prerequisite audit -----------------------------------------

audit_A <- dplyr::bind_rows(
  
  make_audit_row(
    "A_independent_cross_check",
    "fixest_version",
    EXPECTED_FIXEST_VERSION,
    current_fixest_version,
    identical(
      current_fixest_version,
      EXPECTED_FIXEST_VERSION
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "standardized_panel_sha256",
    EXPECTED_PANEL_SHA256,
    observed_panel_sha256,
    identical(
      observed_panel_sha256,
      EXPECTED_PANEL_SHA256
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "r2_2_05_horizon_design_sha256",
    EXPECTED_R2_2_05_HORIZON_SHA256,
    observed_05_sha256,
    identical(
      observed_05_sha256,
      EXPECTED_R2_2_05_HORIZON_SHA256
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "r2_2_06_baseline_audit_sha256",
    EXPECTED_R2_2_06_AUDIT_SHA256,
    observed_06_audit_sha256,
    identical(
      observed_06_audit_sha256,
      EXPECTED_R2_2_06_AUDIT_SHA256
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "r2_2_05_readr_problems",
    "0",
    as.character(
      nrow(
        design_05_problems
      )
    ),
    nrow(
      design_05_problems
    ) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "r2_2_05_frozen_horizon_structure",
    "13 horizons; common_n = 5520 - 20*h",
    paste(
      design_05$common_n,
      collapse = ", "
    ),
    design_05_structure_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "r2_2_05_natural_samples_equal_common",
    "TRUE",
    format_bool(
      design_05_natural_sample_pass
    ),
    design_05_natural_sample_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "r2_2_05_constrained_fuel_samples_equal_common",
    "TRUE",
    format_bool(
      design_05_constrained_sample_pass
    ),
    design_05_constrained_sample_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "r2_2_05_fuel_design_ranks",
    "B1=2; B2 full=4; B2 increment=2 at all horizons",
    paste0(
      "B1=",
      paste(
        unique(
          design_05$b1_rank
        ),
        collapse = "|"
      ),
      "; B2=",
      paste(
        unique(
          design_05$b2_full_rank
        ),
        collapse = "|"
      ),
      "; increment=",
      paste(
        unique(
          design_05$b2_increment_rank
        ),
        collapse = "|"
      )
    ),
    design_05_rank_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "r2_2_06_readr_problems",
    "0",
    as.character(
      nrow(
        audit_06_problems
      )
    ),
    nrow(
      audit_06_problems
    ) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "r2_2_06_all_audit_rows_passed",
    "TRUE",
    format_bool(
      audit_06_all_rows_pass
    ),
    audit_06_all_rows_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "r2_2_06_fuel_estimation_unlocked",
    "TRUE",
    format_bool(
      audit_06_unlock_pass
    ),
    audit_06_unlock_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "panel_readr_problems",
    "0",
    as.character(
      nrow(
        panel_problems
      )
    ),
    nrow(
      panel_problems
    ) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "panel_total_rows",
    as.character(
      EXPECTED_TOTAL_ROWS
    ),
    as.character(
      nrow(
        panel
      )
    ),
    nrow(
      panel
    ) ==
      EXPECTED_TOTAL_ROWS
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_sample_rows",
    as.character(
      EXPECTED_MAIN_ROWS
    ),
    as.character(
      nrow(
        main_sample
      )
    ),
    nrow(
      main_sample
    ) ==
      EXPECTED_MAIN_ROWS
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "outside_main_rows",
    as.character(
      EXPECTED_OUTSIDE_ROWS
    ),
    as.character(
      nrow(panel) -
        nrow(main_sample)
    ),
    nrow(panel) -
      nrow(main_sample) ==
      EXPECTED_OUTSIDE_ROWS
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_sample_country_count",
    as.character(
      EXPECTED_COUNTRIES
    ),
    as.character(
      dplyr::n_distinct(
        main_sample$iso3
      )
    ),
    dplyr::n_distinct(
      main_sample$iso3
    ) ==
      EXPECTED_COUNTRIES
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_sample_month_count",
    as.character(
      EXPECTED_MAIN_MONTHS
    ),
    as.character(
      dplyr::n_distinct(
        main_sample$date
      )
    ),
    dplyr::n_distinct(
      main_sample$date
    ) ==
      EXPECTED_MAIN_MONTHS
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_sample_key_unique",
    "TRUE",
    format_bool(
      main_key_unique
    ),
    main_key_unique
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_sample_balanced",
    "TRUE",
    format_bool(
      main_sample_balanced
    ),
    main_sample_balanced
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_sample_first_date",
    as.character(
      MODEL_START_DATE
    ),
    as.character(
      min(
        main_sample$date
      )
    ),
    identical(
      min(
        main_sample$date
      ),
      MODEL_START_DATE
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_sample_last_date",
    as.character(
      MODEL_END_DATE
    ),
    as.character(
      max(
        main_sample$date
      )
    ),
    identical(
      max(
        main_sample$date
      ),
      MODEL_END_DATE
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "fuel_z_support_missing",
    "0",
    as.character(
      fuel_support_missing
    ),
    fuel_support_missing ==
      0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "fuel_z_outside_support_nonmissing",
    "0",
    as.character(
      fuel_outside_nonmissing
    ),
    fuel_outside_nonmissing ==
      0L
  )
)


if (!isTRUE(
  all(
    audit_A$passed
  )
)) {
  
  cat(
    "\n============================================================\n",
    "R2_2_07 PRE-ESTIMATION A GATE FAILED\n",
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
    "R2_2_07 stopped before construction of formal estimation samples.",
    call. = FALSE
  )
}


# ---- 11. Frozen common-sample requirements ----------------------------------
#
# This is the SAME 15-variable common-union contract frozen in R2_2_05.
# response_date is included explicitly even though its terminal missingness
# coincides mechanically with the LP lead/response boundary.
# ------------------------------------------------------------------------------

COMMON_REQUIREMENTS <- c(
  "ln_exr_lag1",
  "response_date",
  "lp_response",
  "oil_supply_shock_z",
  "gpt_z",
  "energy_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z",
  BASELINE_EXPOSURE_X_GPT_LOCAL,
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z",
  FUEL_EXPOSURE,
  FUEL_SHOCK_X_EXPOSURE,
  FUEL_EXPOSURE_X_GPT,
  FUEL_TRIPLE,
  "dln_exr_lag1",
  "dln_exr_lag2"
)


make_common_lp_data <- function(
    main_sample_data,
    horizon) {
  
  main_sample_data |>
    dplyr::arrange(
      iso3,
      date
    ) |>
    dplyr::group_by(
      iso3
    ) |>
    dplyr::mutate(
      
      ln_exr_lead_h =
        dplyr::lead(
          ln_exr,
          horizon
        ),
      
      response_date =
        dplyr::lead(
          date,
          horizon
        ),
      
      lp_response =
        ln_exr_lead_h -
        ln_exr_lag1
    ) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      
      date_fe =
        lubridate::year(
          date
        ) *
        100L +
        lubridate::month(
          date
        ),
      
      baseline_exposure_lag1y_z_x_gpt_z =
        energy_exposure_lag1y_z *
        gpt_z,
      
      oil_supply_z_x_fuel_trade_exposure_lag1y_z =
        oil_supply_shock_z *
        fuel_trade_exposure_lag1y_z,
      
      fuel_trade_exposure_lag1y_z_x_gpt_z =
        fuel_trade_exposure_lag1y_z *
        gpt_z,
      
      oil_supply_z_x_fuel_trade_exposure_lag1y_z_x_gpt_z =
        oil_supply_shock_z *
        fuel_trade_exposure_lag1y_z *
        gpt_z
    ) |>
    dplyr::filter(
      model_ready_main == 1L
    ) |>
    dplyr::filter(
      dplyr::if_all(
        dplyr::all_of(
          COMMON_REQUIREMENTS
        ),
        ~ !is.na(.x)
      )
    )
}


# ---- 12. Build and audit all 13 common samples BEFORE estimation -------------

common_sample_list <- vector(
  "list",
  length(
    HORIZONS
  )
)


sample_pre_audit_rows <- vector(
  "list",
  length(
    HORIZONS
  )
)


for (horizon_index in seq_along(
  HORIZONS
)) {
  
  h <- HORIZONS[[horizon_index]]
  
  
  common_lp_data <- make_common_lp_data(
    main_sample,
    h
  )
  
  
  common_sample_list[[horizon_index]] <-
    common_lp_data
  
  
  frozen_05_row <- design_05[
    design_05$horizon == h,
    ,
    drop = FALSE
  ]
  
  
  if (nrow(
    frozen_05_row
  ) != 1L) {
    
    stop(
      paste0(
        "Frozen R2_2_05 horizon row is not unique for h=",
        h,
        "."
      ),
      call. = FALSE
    )
  }
  
  
  expected_n <- as.integer(
    EXPECTED_MAIN_ROWS -
      EXPECTED_COUNTRIES *
      h
  )
  
  
  expected_months <- as.integer(
    EXPECTED_MAIN_MONTHS -
      h
  )
  
  
  expected_last_date <-
    MAIN_MONTHS[
      EXPECTED_MAIN_MONTHS -
        h
    ]
  
  
  current_key_unique <- (
    anyDuplicated(
      key_string(
        common_lp_data,
        c(
          "iso3",
          "date"
        )
      )
    ) == 0L
  )
  
  
  per_country_n <- common_lp_data |>
    dplyr::count(
      iso3,
      name = "n"
    )
  
  
  current_min_per_country <- min(
    per_country_n$n
  )
  
  
  current_max_per_country <- max(
    per_country_n$n
  )
  
  
  fuel_core_identity <- numeric_identity_summary(
    
    observed =
      common_lp_data[[FUEL_SHOCK_X_EXPOSURE]],
    
    reference =
      common_lp_data$oil_supply_shock_z *
      common_lp_data[[FUEL_EXPOSURE]],
    
    rel_tol =
      SERIALIZATION_REL_TOL
  )
  
  
  fuel_exp_gpt_identity <- numeric_identity_summary(
    
    observed =
      common_lp_data[[FUEL_EXPOSURE_X_GPT]],
    
    reference =
      common_lp_data[[FUEL_EXPOSURE]] *
      common_lp_data$gpt_z,
    
    rel_tol =
      SERIALIZATION_REL_TOL
  )
  
  
  fuel_triple_identity <- numeric_identity_summary(
    
    observed =
      common_lp_data[[FUEL_TRIPLE]],
    
    reference =
      common_lp_data$oil_supply_shock_z *
      common_lp_data[[FUEL_EXPOSURE]] *
      common_lp_data$gpt_z,
    
    rel_tol =
      SERIALIZATION_REL_TOL
  )
  
  
  current_numeric_design_fields <- c(
    "lp_response",
    FUEL_EXPOSURE,
    FUEL_SHOCK_X_EXPOSURE,
    FUEL_EXPOSURE_X_GPT,
    FUEL_TRIPLE,
    "dln_exr_lag1",
    "dln_exr_lag2"
  )
  
  
  finite_design_pass <- isTRUE(
    all(
      vapply(
        current_numeric_design_fields,
        function(column_name) {
          
          x <- common_lp_data[[column_name]]
          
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
  
  
  sample_matches_05 <- isTRUE(
    nrow(common_lp_data) ==
      frozen_05_row$common_n[[1]] &&
      dplyr::n_distinct(
        common_lp_data$iso3
      ) ==
      EXPECTED_COUNTRIES &&
      dplyr::n_distinct(
        common_lp_data$date
      ) ==
      expected_months &&
      identical(
        safe_min_date(
          common_lp_data$date
        ),
        frozen_05_row$first_base_date[[1]]
      ) &&
      identical(
        safe_max_date(
          common_lp_data$date
        ),
        frozen_05_row$last_base_date[[1]]
      )
  )
  
  
  sample_pre_audit_rows[[horizon_index]] <- dplyr::bind_rows(
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_common_sample_n"
      ),
      as.character(
        expected_n
      ),
      as.character(
        nrow(
          common_lp_data
        )
      ),
      nrow(
        common_lp_data
      ) ==
        expected_n
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_common_sample_matches_frozen_r2_2_05"
      ),
      "TRUE",
      format_bool(
        sample_matches_05
      ),
      sample_matches_05
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_country_count"
      ),
      as.character(
        EXPECTED_COUNTRIES
      ),
      as.character(
        dplyr::n_distinct(
          common_lp_data$iso3
        )
      ),
      dplyr::n_distinct(
        common_lp_data$iso3
      ) ==
        EXPECTED_COUNTRIES
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_month_count"
      ),
      as.character(
        expected_months
      ),
      as.character(
        dplyr::n_distinct(
          common_lp_data$date
        )
      ),
      dplyr::n_distinct(
        common_lp_data$date
      ) ==
        expected_months
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_per_country_n_min"
      ),
      as.character(
        expected_months
      ),
      as.character(
        current_min_per_country
      ),
      current_min_per_country ==
        expected_months
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_per_country_n_max"
      ),
      as.character(
        expected_months
      ),
      as.character(
        current_max_per_country
      ),
      current_max_per_country ==
        expected_months
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_common_key_unique"
      ),
      "TRUE",
      format_bool(
        current_key_unique
      ),
      current_key_unique
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_finite_design_fields"
      ),
      "TRUE",
      format_bool(
        finite_design_pass
      ),
      finite_design_pass
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_first_base_date"
      ),
      as.character(
        MODEL_START_DATE
      ),
      as.character(
        safe_min_date(
          common_lp_data$date
        )
      ),
      identical(
        safe_min_date(
          common_lp_data$date
        ),
        MODEL_START_DATE
      )
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_last_base_date"
      ),
      as.character(
        expected_last_date
      ),
      as.character(
        safe_max_date(
          common_lp_data$date
        )
      ),
      identical(
        safe_max_date(
          common_lp_data$date
        ),
        expected_last_date
      )
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_fuel_shock_x_exposure_identity"
      ),
      paste0(
        "max relative error <= ",
        format_number(
          SERIALIZATION_REL_TOL
        )
      ),
      format_number(
        fuel_core_identity$max_relative_error
      ),
      fuel_core_identity$passed
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_fuel_exposure_x_gpt_identity"
      ),
      paste0(
        "max relative error <= ",
        format_number(
          SERIALIZATION_REL_TOL
        )
      ),
      format_number(
        fuel_exp_gpt_identity$max_relative_error
      ),
      fuel_exp_gpt_identity$passed
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_fuel_triple_identity"
      ),
      paste0(
        "max relative error <= ",
        format_number(
          SERIALIZATION_REL_TOL
        )
      ),
      format_number(
        fuel_triple_identity$max_relative_error
      ),
      fuel_triple_identity$passed
    )
  )
}


audit_B_pre <- dplyr::bind_rows(
  sample_pre_audit_rows
)


if (!isTRUE(
  all(
    audit_B_pre$passed
  )
)) {
  
  cat(
    "\n============================================================\n",
    "R2_2_07 PRE-ESTIMATION SAMPLE/DESIGN GATE FAILED\n",
    "============================================================\n",
    sep = ""
  )
  
  
  print(
    audit_B_pre |>
      dplyr::filter(
        !passed
      ),
    n = Inf,
    width = 160
  )
  
  
  stop(
    paste0(
      "R2_2_07 stopped before ANY Fuel B1/B2 coefficient estimation. ",
      "No formal output was written."
    ),
    call. = FALSE
  )
}


# ---- 13. Coefficient extraction ---------------------------------------------

get_coefficient_result <- function(
    model,
    model_name,
    horizon,
    data_used) {
  
  coefficient_table <- as.data.frame(
    fixest::coeftable(
      model
    )
  )
  
  
  coefficient_table$term <-
    rownames(
      coefficient_table
    )
  
  
  rownames(
    coefficient_table
  ) <- NULL
  
  
  p_column <- grep(
    "^Pr",
    names(
      coefficient_table
    ),
    value = TRUE
  )
  
  
  if (length(
    p_column
  ) == 0L) {
    
    coefficient_table$p_value <-
      NA_real_
    
  } else {
    
    coefficient_table$p_value <-
      coefficient_table[[p_column[[1]]]]
  }
  
  
  confidence_interval <- tryCatch(
    
    stats::confint(
      model,
      level = 0.95
    ),
    
    error = function(e) NULL
  )
  
  
  ci_method <-
    REQUIRED_CI_METHOD
  
  
  if (is.null(
    confidence_interval
  )) {
    
    ci_method <-
      "normal approximation after confint failure"
    
    
    confidence_interval <- cbind(
      
      coefficient_table$Estimate -
        1.96 *
        coefficient_table$`Std. Error`,
      
      coefficient_table$Estimate +
        1.96 *
        coefficient_table$`Std. Error`
    )
    
    
    rownames(
      confidence_interval
    ) <- coefficient_table$term
  }
  
  
  confidence_interval <-
    as.data.frame(
      confidence_interval
    )
  
  
  confidence_interval$term <-
    rownames(
      confidence_interval
    )
  
  
  rownames(
    confidence_interval
  ) <- NULL
  
  
  names(
    confidence_interval
  )[1:2] <- c(
    "conf_low_95",
    "conf_high_95"
  )
  
  
  nobs_result <- safe_nobs(
    model,
    data_used
  )
  
  
  output_table <- coefficient_table |>
    dplyr::left_join(
      
      confidence_interval |>
        dplyr::select(
          term,
          conf_low_95,
          conf_high_95
        ),
      
      by = "term"
    ) |>
    dplyr::transmute(
      
      model =
        model_name,
      
      horizon =
        as.integer(
          horizon
        ),
      
      term =
        term,
      
      estimate =
        Estimate,
      
      std_error =
        `Std. Error`,
      
      conf_low_95 =
        conf_low_95,
      
      conf_high_95 =
        conf_high_95,
      
      p_value =
        p_value,
      
      n_obs =
        nobs_result$n_obs,
      
      n_countries =
        as.integer(
          dplyr::n_distinct(
            data_used$iso3
          )
        ),
      
      n_months =
        as.integer(
          dplyr::n_distinct(
            data_used$date_fe
          )
        ),
      
      first_date =
        safe_min_date(
          data_used$date
        ),
      
      last_date =
        safe_max_date(
          data_used$date
        )
    )
  
  
  list(
    
    coefficient_table =
      output_table,
    
    nobs_method =
      nobs_result$method,
    
    ci_method =
      ci_method,
    
    collin_var =
      get_collin_vars(
        model
      )
  )
}


# ---- 14. Formal Fuel B1/B2 estimation ---------------------------------------

coefficient_rows <- vector(
  "list",
  EXPECTED_ESTIMATION_COUNT
)


run_audit_rows <- vector(
  "list",
  EXPECTED_ESTIMATION_COUNT
)


horizon_rows <- vector(
  "list",
  length(
    HORIZONS
  )
)


coefficient_index <- 0L

run_index <- 0L


for (horizon_index in seq_along(
  HORIZONS
)) {
  
  h <- HORIZONS[[horizon_index]]
  
  
  common_lp_data <-
    common_sample_list[[horizon_index]]
  
  
  # ---------------------------------------------------------------------------
  # Fuel B1
  # ---------------------------------------------------------------------------
  
  model_b1 <- fixest::feols(
    
    lp_response ~
      oil_supply_z_x_fuel_trade_exposure_lag1y_z +
      fuel_trade_exposure_lag1y_z +
      dln_exr_lag1 +
      dln_exr_lag2 |
      iso3 + date_fe,
    
    data =
      common_lp_data,
    
    vcov =
      ~ iso3 + date_fe
  )
  
  
  result_b1 <- get_coefficient_result(
    
    model =
      model_b1,
    
    model_name =
      FUEL_B1_MODEL,
    
    horizon =
      h,
    
    data_used =
      common_lp_data
  )
  
  
  coefficient_index <-
    coefficient_index + 1L
  
  
  coefficient_rows[[coefficient_index]] <-
    result_b1$coefficient_table
  
  
  run_index <-
    run_index + 1L
  
  
  run_audit_rows[[run_index]] <- tibble::tibble(
    
    model =
      FUEL_B1_MODEL,
    
    horizon =
      as.integer(
        h
      ),
    
    n_obs =
      as.integer(
        result_b1$coefficient_table$n_obs[[1]]
      ),
    
    nobs_method =
      result_b1$nobs_method,
    
    ci_method =
      result_b1$ci_method,
    
    collin_var =
      result_b1$collin_var
  )
  
  
  # ---------------------------------------------------------------------------
  # Fuel B2
  # ---------------------------------------------------------------------------
  
  model_b2 <- fixest::feols(
    
    lp_response ~
      oil_supply_z_x_fuel_trade_exposure_lag1y_z +
      fuel_trade_exposure_lag1y_z_x_gpt_z +
      oil_supply_z_x_fuel_trade_exposure_lag1y_z_x_gpt_z +
      fuel_trade_exposure_lag1y_z +
      dln_exr_lag1 +
      dln_exr_lag2 |
      iso3 + date_fe,
    
    data =
      common_lp_data,
    
    vcov =
      ~ iso3 + date_fe
  )
  
  
  result_b2 <- get_coefficient_result(
    
    model =
      model_b2,
    
    model_name =
      FUEL_B2_MODEL,
    
    horizon =
      h,
    
    data_used =
      common_lp_data
  )
  
  
  coefficient_index <-
    coefficient_index + 1L
  
  
  coefficient_rows[[coefficient_index]] <-
    result_b2$coefficient_table
  
  
  run_index <-
    run_index + 1L
  
  
  run_audit_rows[[run_index]] <- tibble::tibble(
    
    model =
      FUEL_B2_MODEL,
    
    horizon =
      as.integer(
        h
      ),
    
    n_obs =
      as.integer(
        result_b2$coefficient_table$n_obs[[1]]
      ),
    
    nobs_method =
      result_b2$nobs_method,
    
    ci_method =
      result_b2$ci_method,
    
    collin_var =
      result_b2$collin_var
  )
  
  
  horizon_rows[[horizon_index]] <- tibble::tibble(
    
    horizon =
      as.integer(
        h
      ),
    
    n_obs_lp_data =
      as.integer(
        nrow(
          common_lp_data
        )
      ),
    
    n_obs_model_b1 =
      as.integer(
        result_b1$coefficient_table$n_obs[[1]]
      ),
    
    n_obs_model_b2 =
      as.integer(
        result_b2$coefficient_table$n_obs[[1]]
      ),
    
    n_countries =
      as.integer(
        dplyr::n_distinct(
          common_lp_data$iso3
        )
      ),
    
    n_months =
      as.integer(
        dplyr::n_distinct(
          common_lp_data$date_fe
        )
      ),
    
    first_date =
      safe_min_date(
        common_lp_data$date
      ),
    
    last_date =
      safe_max_date(
        common_lp_data$date
      ),
    
    min_lp_response =
      min(
        common_lp_data$lp_response,
        na.rm = TRUE
      ),
    
    max_lp_response =
      max(
        common_lp_data$lp_response,
        na.rm = TRUE
      )
  )
}


all_coefficients <- dplyr::bind_rows(
  coefficient_rows
) |>
  dplyr::arrange(
    model,
    horizon,
    term
  )


run_audit <- dplyr::bind_rows(
  run_audit_rows
) |>
  dplyr::arrange(
    model,
    horizon
  )


horizon_sample <- dplyr::bind_rows(
  horizon_rows
) |>
  dplyr::arrange(
    horizon
  )


# ---- 15. Frozen expected coefficient/key structures --------------------------

all_model_term_spec <- tibble::tribble(
  
  ~model, ~term,
  
  FUEL_B1_MODEL,
  FUEL_SHOCK_X_EXPOSURE,
  
  FUEL_B1_MODEL,
  FUEL_EXPOSURE,
  
  FUEL_B1_MODEL,
  "dln_exr_lag1",
  
  FUEL_B1_MODEL,
  "dln_exr_lag2",
  
  FUEL_B2_MODEL,
  FUEL_SHOCK_X_EXPOSURE,
  
  FUEL_B2_MODEL,
  FUEL_EXPOSURE_X_GPT,
  
  FUEL_B2_MODEL,
  FUEL_TRIPLE,
  
  FUEL_B2_MODEL,
  FUEL_EXPOSURE,
  
  FUEL_B2_MODEL,
  "dln_exr_lag1",
  
  FUEL_B2_MODEL,
  "dln_exr_lag2"
)


expected_all_keys <- dplyr::bind_rows(
  lapply(
    HORIZONS,
    function(h) {
      
      all_model_term_spec |>
        dplyr::mutate(
          horizon =
            as.integer(
              h
            )
        ) |>
        dplyr::select(
          model,
          horizon,
          term
        )
    }
  )
)


key_term_spec <- tibble::tribble(
  
  ~model, ~term,
  
  FUEL_B1_MODEL,
  FUEL_SHOCK_X_EXPOSURE,
  
  FUEL_B2_MODEL,
  FUEL_SHOCK_X_EXPOSURE,
  
  FUEL_B2_MODEL,
  FUEL_EXPOSURE_X_GPT,
  
  FUEL_B2_MODEL,
  FUEL_TRIPLE
)


expected_key_keys <- dplyr::bind_rows(
  lapply(
    HORIZONS,
    function(h) {
      
      key_term_spec |>
        dplyr::mutate(
          horizon =
            as.integer(
              h
            )
        ) |>
        dplyr::select(
          model,
          horizon,
          term
        )
    }
  )
)


key_terms <- all_coefficients |>
  dplyr::inner_join(
    key_term_spec,
    by = c(
      "model",
      "term"
    )
  ) |>
  dplyr::arrange(
    model,
    term,
    horizon
  )


# ---- 16. Post-estimation hard gates -----------------------------------------

all_key_set_pass <- isTRUE(
  nrow(all_coefficients) ==
    EXPECTED_ALL_COEFFICIENT_ROWS &&
    anyDuplicated(
      key_string(
        all_coefficients,
        c(
          "model",
          "horizon",
          "term"
        )
      )
    ) == 0L &&
    same_key_set(
      all_coefficients,
      expected_all_keys,
      c(
        "model",
        "horizon",
        "term"
      )
    )
)


key_term_set_pass <- isTRUE(
  nrow(key_terms) ==
    EXPECTED_KEY_TERM_ROWS &&
    anyDuplicated(
      key_string(
        key_terms,
        c(
          "model",
          "horizon",
          "term"
        )
      )
    ) == 0L &&
    same_key_set(
      key_terms,
      expected_key_keys,
      c(
        "model",
        "horizon",
        "term"
      )
    )
)


numeric_result_columns <- c(
  "estimate",
  "std_error",
  "conf_low_95",
  "conf_high_95",
  "p_value"
)


coefficient_numeric_gate_pass <- isTRUE(
  all(
    vapply(
      numeric_result_columns,
      function(column_name) {
        
        x <- all_coefficients[[column_name]]
        
        length(x) ==
          nrow(all_coefficients) &&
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


confidence_interval_order_pass <- isTRUE(
  all(
    all_coefficients$conf_low_95 <=
      all_coefficients$estimate
  ) &&
    all(
      all_coefficients$estimate <=
        all_coefficients$conf_high_95
    )
)


estimation_count_pass <- (
  nrow(run_audit) ==
    EXPECTED_ESTIMATION_COUNT
)


nobs_method_pass <- isTRUE(
  all(
    run_audit$nobs_method ==
      REQUIRED_NOBS_METHOD
  )
)


ci_method_pass <- isTRUE(
  all(
    run_audit$ci_method ==
      REQUIRED_CI_METHOD
  )
)


collin_pass <- isTRUE(
  all(
    run_audit$collin_var ==
      "none"
  )
)


horizon_shape_pass <- isTRUE(
  nrow(horizon_sample) ==
    EXPECTED_HORIZON_ROWS &&
    identical(
      horizon_sample$horizon,
      HORIZONS
    )
)


horizon_expected_n_pass <- isTRUE(
  all(
    horizon_sample$n_obs_lp_data ==
      expected_horizon_n
  ) &&
    all(
      horizon_sample$n_obs_model_b1 ==
        expected_horizon_n
    ) &&
    all(
      horizon_sample$n_obs_model_b2 ==
        expected_horizon_n
    )
)


horizon_country_pass <- isTRUE(
  all(
    horizon_sample$n_countries ==
      EXPECTED_COUNTRIES
  )
)


horizon_month_pass <- isTRUE(
  all(
    horizon_sample$n_months ==
      expected_horizon_months
  )
)


horizon_date_pass <- isTRUE(
  all(
    horizon_sample$first_date ==
      MODEL_START_DATE
  ) &&
    identical(
      horizon_sample$last_date,
      expected_last_base_dates
    )
)


horizon_matches_05_pass <- isTRUE(
  identical(
    horizon_sample$horizon,
    design_05$horizon
  ) &&
    identical(
      horizon_sample$n_obs_lp_data,
      design_05$common_n
    ) &&
    identical(
      horizon_sample$n_obs_model_b1,
      design_05$common_n
    ) &&
    identical(
      horizon_sample$n_obs_model_b2,
      design_05$common_n
    ) &&
    identical(
      horizon_sample$first_date,
      design_05$first_base_date
    ) &&
    identical(
      horizon_sample$last_date,
      design_05$last_base_date
    )
)


# ---- 17. B-class formal estimation audit ------------------------------------

audit_B_estimation <- dplyr::bind_rows(
  
  make_audit_row(
    "B_estimation_self_consistency",
    "estimation_count",
    as.character(
      EXPECTED_ESTIMATION_COUNT
    ),
    as.character(
      nrow(
        run_audit
      )
    ),
    estimation_count_pass
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "all_coefficients_rows",
    as.character(
      EXPECTED_ALL_COEFFICIENT_ROWS
    ),
    as.character(
      nrow(
        all_coefficients
      )
    ),
    nrow(
      all_coefficients
    ) ==
      EXPECTED_ALL_COEFFICIENT_ROWS
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "key_terms_rows",
    as.character(
      EXPECTED_KEY_TERM_ROWS
    ),
    as.character(
      nrow(
        key_terms
      )
    ),
    nrow(
      key_terms
    ) ==
      EXPECTED_KEY_TERM_ROWS
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "all_coefficient_key_set",
    "exact frozen 130-row Fuel B1/B2 key set",
    format_bool(
      all_key_set_pass
    ),
    all_key_set_pass
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "key_term_key_set",
    "exact frozen 52-row Fuel key-term set",
    format_bool(
      key_term_set_pass
    ),
    key_term_set_pass
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "coefficient_numeric_fields_complete_finite",
    "TRUE",
    format_bool(
      coefficient_numeric_gate_pass
    ),
    coefficient_numeric_gate_pass
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "confidence_interval_order",
    "conf_low_95 <= estimate <= conf_high_95",
    format_bool(
      confidence_interval_order_pass
    ),
    confidence_interval_order_pass
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "stats_nobs_used_for_all_26_models",
    REQUIRED_NOBS_METHOD,
    paste(
      unique(
        run_audit$nobs_method
      ),
      collapse = " | "
    ),
    nobs_method_pass
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "required_ci_method_used_for_all_26_models",
    REQUIRED_CI_METHOD,
    paste(
      unique(
        run_audit$ci_method
      ),
      collapse = " | "
    ),
    ci_method_pass
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "no_collinear_terms_dropped",
    "none",
    paste(
      unique(
        run_audit$collin_var
      ),
      collapse = " | "
    ),
    collin_pass
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "horizon_sample_rows",
    as.character(
      EXPECTED_HORIZON_ROWS
    ),
    as.character(
      nrow(
        horizon_sample
      )
    ),
    horizon_shape_pass
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "horizon_n_equals_5520_minus_20h",
    "TRUE",
    format_bool(
      horizon_expected_n_pass
    ),
    horizon_expected_n_pass
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "horizon_country_count",
    as.character(
      EXPECTED_COUNTRIES
    ),
    paste(
      unique(
        horizon_sample$n_countries
      ),
      collapse = " | "
    ),
    horizon_country_pass
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "horizon_month_count",
    "276 - h",
    paste(
      horizon_sample$n_months,
      collapse = ", "
    ),
    horizon_month_pass
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "horizon_base_dates",
    "2001-01-01 through MAIN_MONTHS[276-h]",
    format_bool(
      horizon_date_pass
    ),
    horizon_date_pass
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "formal_estimation_sample_matches_frozen_r2_2_05",
    "TRUE",
    format_bool(
      horizon_matches_05_pass
    ),
    horizon_matches_05_pass
  )
)


substantive_gate_passed <- isTRUE(
  all(
    c(
      audit_A$passed,
      audit_B_pre$passed,
      audit_B_estimation$passed
    )
  )
)


if (!substantive_gate_passed) {
  
  cat(
    "\n============================================================\n",
    "R2_2_07 FORMAL ESTIMATION GATE FAILED\n",
    "============================================================\n\n",
    sep = ""
  )
  
  
  failed_B <- dplyr::bind_rows(
    audit_B_pre,
    audit_B_estimation
  ) |>
    dplyr::filter(
      !passed
    )
  
  
  print(
    failed_B,
    n = Inf,
    width = 160
  )
  
  
  cat(
    "\n===== 26 ESTIMATION METHOD CHECK =====\n"
  )
  
  
  print(
    as.data.frame(
      run_audit
    ),
    row.names = FALSE
  )
  
  
  cat(
    "\n===== HORIZON SAMPLE =====\n"
  )
  
  
  print(
    as.data.frame(
      horizon_sample
    ),
    row.names = FALSE
  )
  
  
  stop(
    paste0(
      "R2_2_07 hard gate failed. ",
      "No formal R2_2_07 output file was written."
    ),
    call. = FALSE
  )
}


# ---- 18. Formal one-row check summary + final B-class gates ------------------
#
# check_summary structure and exporter/importer classification are part of
# the formal B-class output-validation gate.
#
# There is intentionally NO earlier naked stop on check_summary row count.
# ------------------------------------------------------------------------------


n_exporters <- dplyr::n_distinct(
  main_sample$iso3[
    main_sample$group %in%
      "exporter"
  ]
)


n_importers <- dplyr::n_distinct(
  main_sample$iso3[
    main_sample$group %in%
      "importer"
  ]
)


group_values_valid <- isTRUE(
  all(
    unique(
      main_sample$group
    ) %in%
      c(
        "exporter",
        "importer"
      )
  )
)


country_group_unique <- isTRUE(
  main_sample |>
    dplyr::distinct(
      iso3,
      group
    ) |>
    dplyr::count(
      iso3,
      name = "n_group"
    ) |>
    dplyr::summarise(
      passed =
        all(
          n_group == 1L
        )
    ) |>
    dplyr::pull(
      passed
    )
)


exporter_importer_count_pass <- isTRUE(
  n_exporters +
    n_importers ==
    EXPECTED_COUNTRIES
)


check_summary <- tibble::tibble(
  
  input_file =
    basename(
      panel_file
    ),
  
  model_family =
    "Panel Local Projections: R2.2 Fuel Model B1/B2, 20-country balanced sample",
  
  dependent_variable =
    "lp_response = ln_exr_{i,t+h} - ln_exr_{i,t-1}",
  
  exchange_rate_definition =
    "Domestic currency per USD; positive response means local-currency depreciation",
  
  fixed_effects =
    "Country and month/date fixed effects: iso3 + date_fe",
  
  baseline_vcov =
    "Two-way clustered by iso3 and date_fe",
  
  confidence_interval =
    "95 percent confidence intervals from stats::confint(); S3 dispatch to confint.fixest",
  
  horizons_requested =
    "0 to 12",
  
  horizons_estimated =
    paste(
      horizon_sample$horizon,
      collapse = ", "
    ),
  
  n_horizons_estimated =
    as.integer(
      nrow(
        horizon_sample
      )
    ),
  
  main_sample_start =
    MODEL_START_DATE,
  
  main_sample_end =
    MODEL_END_DATE,
  
  n_main_sample_rows =
    as.integer(
      nrow(
        main_sample
      )
    ),
  
  n_countries =
    as.integer(
      dplyr::n_distinct(
        main_sample$iso3
      )
    ),
  
  n_exporters =
    as.integer(
      n_exporters
    ),
  
  n_importers =
    as.integer(
      n_importers
    ),
  
  is_balanced_main =
    main_sample_balanced,
  
  expected_balanced_rows =
    as.integer(
      EXPECTED_MAIN_ROWS
    ),
  
  fuel_exposure_variable =
    FUEL_EXPOSURE,
  
  fuel_exposure_direction =
    "Positive = stronger net fuel export capacity",
  
  identification_note =
    paste0(
      "R2.2 is an alternative-measure robustness exercise. ",
      "Fuel exposure changes the measurement of energy trade exposure; ",
      "it does not create a new causal identification claim."
    ),
  
  interaction_note =
    paste0(
      "Fuel B1/B2 fully replace the baseline exposure-dependent block. ",
      "Stored baseline interaction columns enter only the frozen common-sample requirement ",
      "and are not included as regressors in Fuel B1/B2."
    ),
  
  standardization_note =
    paste0(
      "fuel_trade_exposure_lag1y_z is read directly from the frozen R2_2_04 standardized panel. ",
      "No re-standardization is performed in R2_2_07."
    ),
  
  timing_note =
    paste0(
      "The annual y to calendar y+1 predetermined mapping was completed upstream. ",
      "No additional 12-month lag is applied in R2_2_07."
    ),
  
  sample_note =
    paste0(
      "At each h, Fuel B1 and Fuel B2 use one unified common_lp_data defined by complete cases ",
      "over the same 15-variable union of frozen baseline B2 and fuel B2 requirements used in R2_2_05."
    )
)


check_summary_shape_pass <- (
  nrow(check_summary) ==
    EXPECTED_CHECK_SUMMARY_ROWS
)


audit_B_summary <- dplyr::bind_rows(
  
  make_audit_row(
    "B_estimation_self_consistency",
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
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "group_values_valid",
    "exporter | importer only",
    paste(
      sort(
        unique(
          main_sample$group
        )
      ),
      collapse = " | "
    ),
    group_values_valid
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "country_group_unique",
    "one group per iso3",
    format_bool(
      country_group_unique
    ),
    country_group_unique
  ),
  
  make_audit_row(
    "B_estimation_self_consistency",
    "exporter_importer_country_count",
    as.character(
      EXPECTED_COUNTRIES
    ),
    paste0(
      n_exporters,
      " + ",
      n_importers,
      " = ",
      n_exporters +
        n_importers
    ),
    exporter_importer_count_pass
  )
)


final_gate_passed <- isTRUE(
  substantive_gate_passed &&
    all(
      audit_B_summary$passed
    )
)


if (!final_gate_passed) {
  
  cat(
    "\n============================================================\n",
    "R2_2_07 SUMMARY / CLASSIFICATION GATE FAILED\n",
    "============================================================\n",
    sep = ""
  )
  
  
  print(
    audit_B_summary |>
      dplyr::filter(
        !passed
      ),
    n = Inf,
    width = 160
  )
  
  
  stop(
    paste0(
      "R2_2_07 summary-structure/classification gate failed. ",
      "No formal output was written."
    ),
    call. = FALSE
  )
}


# ---- 19. C-class governance --------------------------------------------------

audit_C_base <- dplyr::bind_rows(
  
  make_audit_row(
    "C_successful_bookkeeping",
    "script",
    "R2_2_07_estimate_fuel_model_b.R",
    "R2_2_07_estimate_fuel_model_b.R",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "r_version",
    "record only",
    R.version.string,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "fixest_small_sample_correction",
    "fixest defaults; no explicit ssc override",
    "fixest defaults; no explicit ssc override",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "fixed_effects",
    "iso3 + date_fe",
    "iso3 + date_fe",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "vcov",
    "vcov = ~ iso3 + date_fe",
    "vcov = ~ iso3 + date_fe",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "fuel_b1_formula",
    paste0(
      FUEL_SHOCK_X_EXPOSURE,
      " + ",
      FUEL_EXPOSURE,
      " + dln_exr_lag1 + dln_exr_lag2 | iso3 + date_fe"
    ),
    paste0(
      FUEL_SHOCK_X_EXPOSURE,
      " + ",
      FUEL_EXPOSURE,
      " + dln_exr_lag1 + dln_exr_lag2 | iso3 + date_fe"
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "fuel_b2_formula",
    paste0(
      FUEL_SHOCK_X_EXPOSURE,
      " + ",
      FUEL_EXPOSURE_X_GPT,
      " + ",
      FUEL_TRIPLE,
      " + ",
      FUEL_EXPOSURE,
      " + dln_exr_lag1 + dln_exr_lag2 | iso3 + date_fe"
    ),
    paste0(
      FUEL_SHOCK_X_EXPOSURE,
      " + ",
      FUEL_EXPOSURE_X_GPT,
      " + ",
      FUEL_TRIPLE,
      " + ",
      FUEL_EXPOSURE,
      " + dln_exr_lag1 + dln_exr_lag2 | iso3 + date_fe"
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "unified_common_sample_rule",
    "same 15-variable union frozen in R2_2_05",
    "same 15-variable union frozen in R2_2_05",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "response_date_in_common_union",
    "TRUE",
    "TRUE",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "baseline_models_reestimated",
    "FALSE",
    "FALSE",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "stored_baseline_interaction_columns_reconstructed",
    "FALSE",
    "FALSE",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "fuel_exposure_restandardized",
    "FALSE",
    "FALSE",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "additional_12_month_lag_applied",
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
    "NaN and NA must remain distinguishable",
    "NaN and NA must remain distinguishable",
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
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "fuel_coefficients_estimated",
    "TRUE",
    "TRUE",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "result_dependent_specification_change",
    "FALSE",
    "FALSE",
    TRUE
  )
)


# ---- 20. Write verified formal outputs --------------------------------------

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
    
    all_coefficients =
      all_coefficients,
    
    key_terms =
      key_terms,
    
    horizon_sample =
      horizon_sample,
    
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
      "all_coefficients_output_sha256",
      "verified pre-promotion SHA-256",
      non_audit_hashes[["all_coefficients"]],
      TRUE
    ),
    
    make_audit_row(
      "C_successful_bookkeeping",
      "key_terms_output_sha256",
      "verified pre-promotion SHA-256",
      non_audit_hashes[["key_terms"]],
      TRUE
    ),
    
    make_audit_row(
      "C_successful_bookkeeping",
      "horizon_sample_output_sha256",
      "verified pre-promotion SHA-256",
      non_audit_hashes[["horizon_sample"]],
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
    audit_B_pre,
    audit_B_estimation,
    audit_B_summary,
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
  "R2_2_07 FUEL MODEL B FORMAL ESTIMATION PASSED\n",
  "============================================================\n\n",
  sep = ""
)


cat(
  "Frozen standardized input:\n",
  normalizePath(
    panel_file,
    winslash = "/",
    mustWork = TRUE
  ),
  "\n",
  
  "Input SHA-256: ",
  observed_panel_sha256,
  "\n\n",
  
  "Frozen R2_2_05 design SHA-256: ",
  observed_05_sha256,
  "\n",
  
  "Frozen R2_2_06 audit SHA-256: ",
  observed_06_audit_sha256,
  "\n\n",
  
  "fixest version: ",
  current_fixest_version,
  "\n",
  
  "R version: ",
  R.version.string,
  "\n\n",
  
  sep = ""
)


cat(
  "Estimations completed: ",
  nrow(
    run_audit
  ),
  " / ",
  EXPECTED_ESTIMATION_COUNT,
  "\n",
  
  "All coefficient rows: ",
  nrow(
    all_coefficients
  ),
  " / ",
  EXPECTED_ALL_COEFFICIENT_ROWS,
  "\n",
  
  "Key-term rows: ",
  nrow(
    key_terms
  ),
  " / ",
  EXPECTED_KEY_TERM_ROWS,
  "\n",
  
  "Horizon-sample rows: ",
  nrow(
    horizon_sample
  ),
  " / ",
  EXPECTED_HORIZON_ROWS,
  "\n\n",
  
  sep = ""
)


cat(
  "Core A/B estimation audit passed: ",
  substantive_gate_passed,
  "\n",
  
  "Final A/B audit including summary/classification gates passed: ",
  final_gate_passed,
  "\n",
  
  "Formal Fuel B1/B2 estimation completed: TRUE\n",
  
  "Baseline models re-estimated: FALSE\n",
  
  "Fuel exposure re-standardized: FALSE\n",
  
  "Additional 12-month lag applied: FALSE\n\n",
  
  sep = ""
)


cat(
  "===== HORIZON SAMPLE =====\n"
)


print(
  as.data.frame(
    horizon_sample
  ),
  row.names = FALSE
)


cat(
  "\n===== 26 ESTIMATION METHOD CHECK =====\n"
)


print(
  as.data.frame(
    run_audit
  ),
  row.names = FALSE
)


cat(
  "\n===== FUEL KEY TERMS =====\n"
)


print(
  as.data.frame(
    key_terms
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
  "\nR2_2_07 completed successfully.\n",
  "Fuel B1 and Fuel B2 were estimated for all horizons 0:12.\n",
  "Both fuel models use the unified common_lp_data frozen in R2_2_05.\n",
  "The same 15-variable R2_2_05 common-union contract, including response_date, was used.\n",
  "The formal horizon samples match the frozen R2_2_05 common sample.\n",
  "No baseline model was re-estimated.\n",
  "No fuel exposure was re-standardized or re-lagged.\n",
  "No result-dependent specification change was made.\n",
  "CSV ordinary-double tokens use exact 17-significant-digit serialization and base::as.double() read-back.\n",
  "NaN and NA are explicitly distinguished in serialization verification.\n",
  "The frozen 32-epsilon CSV serialization tolerance was not changed.\n",
  sep = ""
)