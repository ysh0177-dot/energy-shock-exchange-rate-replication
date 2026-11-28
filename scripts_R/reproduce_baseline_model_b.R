# ==============================================================================
# R2_2_06_reproduce_baseline_model_b.R
#
# Formal R2.2 baseline Model B numerical reproduction gate.
#
# Purpose:
#   Before ANY fuel-exposure coefficient estimation, reproduce the
#   authoritative baseline Model B1 / B2 results using the frozen R2.2
#   standardized panel.
#
# This script estimates:
#
#   13 horizons x 2 models = 26 estimations
#
# and reproduces:
#
#   - 130 authoritative reported coefficient rows;
#   - 52 authoritative key-term rows;
#   - horizon-by-horizon sample metadata;
#   - authoritative LP-response min/max diagnostics.
#
# ==============================================================================
#
# Frozen R2.2 input
#
#   <project_root>/data/clean_data/panel_fuel_trade_exposure_standardized.csv
#
# SHA-256:
#   b12a032f3295416bf9dd38fdf7f24dc595f556010ddfb1becb99676f275f1aac
#
# ------------------------------------------------------------------------------
# Authoritative reference family
#
# ALL are located under PROJECT ROOT / results / tables.
#
# Explicit filenames only:
#
#   panel_lp_model_b_20c_irf_key_terms.csv
#   panel_lp_model_b_20c_all_coefficients.csv
#   panel_lp_model_b_20c_check_summary.csv
#   panel_lp_model_b_20c_horizon_sample.csv
#
# DO NOT glob.
# DO NOT infer a generic "...key_terms.csv" filename.
# DO NOT substitute DK or wild-bootstrap outputs.
#
# Frozen reference SHA-256:
#
# key terms:
#   8f3731f6ead63795f85e87503d14d70dfbe307fedba78d0a8c34153dcccd6a78
#
# all coefficients:
#   5ea1578efb1dc365b312d89a0a006384efe05e63525cc48dd4cc8eec0fe6c2fa
#
# check summary:
#   efe60f51c3bca68b0e2961a06d89989b60799cd300c84bfc4c79729c08304f97
#
# horizon sample:
#   db5ab5c2fb9ee8d60d728f47b90554f90e048575c0f3917f0b07fdb72e2ccc29
#
# ------------------------------------------------------------------------------
# Environment gate
#
# fixest version MUST equal:
#
#   0.14.0
#
# No explicit SSC override:
#   fixest defaults are retained, matching the authoritative implementation.
#
# ------------------------------------------------------------------------------
# Numerical reproduction tolerances
#
# estimate:
#   absolute difference <= 1e-10
#
# std_error:
#   absolute difference <= 1e-10
#
# conf_low_95:
#   absolute difference <= 1e-8
#
# conf_high_95:
#   absolute difference <= 1e-8
#
# p_value:
#   absolute difference <= 1e-8
#
# LP-response horizon min/max:
#   absolute difference <= 1e-10
#
# These tolerances were frozen BEFORE the formal successful R2_2_06 run.
#
# Five coefficient-difference classes are reported separately.
#
# IMPORTANT:
#   The LP-response min/max gate checks reproduction of the authoritative
#   dependent-variable diagnostic. If this gate alone fails while coefficient
#   reproduction passes, first verify where the authoritative 08 script
#   calculated these extrema relative to complete-case filtering.
#
# ------------------------------------------------------------------------------
# CSV serialization contract
#
#   - ordinary double values are written as sprintf("%.17g");
#   - CSV tokenization read-back is performed as CHARACTER;
#   - original types are restored explicitly;
#   - ordinary double restoration uses base::as.double();
#   - every ordinary-double CSV token must equal sprintf("%.17g") exactly;
#   - read-back is compared against the original typed in-memory object;
#   - frozen relative tolerance remains:
#
#         32 * .Machine$double.eps
#
# Diagnostic basis:
#   In the current environment, a direct readr::col_double() decimal-to-binary
#   parse introduced additional rounding for some small coefficient values.
#   Character tokenization preserved all tested 17-digit tokens exactly, and
#   base::as.double() reproduced all tested doubles exactly.
#
# No statistical tolerance is changed.
#
# ------------------------------------------------------------------------------
# Model B1
#
# lp_response ~
#   oil_supply_z_x_exposure_lag1y_z +
#   energy_exposure_lag1y_z +
#   dln_exr_lag1 +
#   dln_exr_lag2 |
#   iso3 + date_fe
#
# vcov = ~ iso3 + date_fe
#
# ------------------------------------------------------------------------------
# Model B2
#
# lp_response ~
#   oil_supply_z_x_exposure_lag1y_z +
#   exposure_lag1y_z_x_gpt_z +
#   oil_supply_z_x_exposure_lag1y_z_x_gpt_z +
#   energy_exposure_lag1y_z +
#   dln_exr_lag1 +
#   dln_exr_lag2 |
#   iso3 + date_fe
#
# vcov = ~ iso3 + date_fe
#
# ------------------------------------------------------------------------------
# Legacy interaction governance
#
# STORED frozen baseline interaction columns are authoritative:
#
#   oil_supply_z_x_exposure_lag1y_z
#   oil_supply_z_x_exposure_lag1y_z_x_gpt_z
#
# They MUST NOT be reconstructed.
#
# ------------------------------------------------------------------------------
# B2 lower-order interaction naming map
#
# R2_2_05 diagnostic/local name:
#
#   baseline_exposure_lag1y_z_x_gpt_z
#
# Authoritative Model B coefficient term:
#
#   exposure_lag1y_z_x_gpt_z
#
# ------------------------------------------------------------------------------
# Gate consequence
#
# Fuel B1 / B2 estimation is NOT permitted unless every R2_2_06 hard gate
# passes.
#
# No fuel coefficient is estimated by this script.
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

MODEL_START_DATE <- as.Date("2001-01-01")
MODEL_END_DATE <- as.Date("2023-12-01")

MAIN_MONTHS <- seq.Date(
  MODEL_START_DATE,
  MODEL_END_DATE,
  by = "month"
)


ESTIMATE_TOLERANCE <- 1e-10
STD_ERROR_TOLERANCE <- 1e-10
CI_TOLERANCE <- 1e-8
P_VALUE_TOLERANCE <- 1e-8

SERIALIZATION_REL_TOL <-
  32 * .Machine$double.eps


REQUIRED_CI_METHOD <-
  "stats::confint(model, level = 0.95); S3 -> confint.fixest"

REQUIRED_NOBS_METHOD <-
  "stats::nobs"


B1_MODEL <-
  "Model_B1_oil_supply_x_energy_exposure_20c"

B2_MODEL <-
  "Model_B2_oil_supply_x_energy_exposure_x_GPT_20c"


CORE_TERM <-
  "oil_supply_z_x_exposure_lag1y_z"

BASELINE_EXPOSURE_X_GPT <-
  "baseline_exposure_lag1y_z_x_gpt_z"

AUTHORITATIVE_EXPOSURE_X_GPT <-
  "exposure_lag1y_z_x_gpt_z"

TRIPLE_TERM <-
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z"


EXPECTED_PANEL_SHA256 <-
  "b12a032f3295416bf9dd38fdf7f24dc595f556010ddfb1becb99676f275f1aac"


EXPECTED_REFERENCE_SHA256 <- c(
  
  key_terms =
    "8f3731f6ead63795f85e87503d14d70dfbe307fedba78d0a8c34153dcccd6a78",
  
  all_coefficients =
    "5ea1578efb1dc365b312d89a0a006384efe05e63525cc48dd4cc8eec0fe6c2fa",
  
  check_summary =
    "efe60f51c3bca68b0e2961a06d89989b60799cd300c84bfc4c79729c08304f97",
  
  horizon_sample =
    "db5ab5c2fb9ee8d60d728f47b90554f90e048575c0f3917f0b07fdb72e2ccc29"
)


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


safe_max_finite <- function(x) {
  
  if (
    length(x) == 0L ||
    anyNA(x) ||
    any(!is.finite(x))
  ) {
    
    return(
      Inf
    )
  }
  
  max(
    x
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


# ---- 3. Serialization helpers ------------------------------------------------
#
# CSV governance:
#
#   1. ordinary double values are serialized with 17 significant digits;
#   2. read-back tokenizes every CSV field as character;
#   3. original types are restored explicitly;
#   4. ordinary doubles are restored using base::as.double();
#   5. every ordinary-double CSV token must exactly equal sprintf("%.17g");
#   6. restored data are compared with the ORIGINAL typed in-memory object;
#   7. frozen relative tolerance remains 32 * .Machine$double.eps.
#
# No statistical tolerance is changed.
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
  
  
  readback <- as.data.frame(
    restored_columns,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  
  
  readback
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
          ".R2_2_06_backup_",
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


# ---- 4. Resolve roots --------------------------------------------------------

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

script_rel <- "scripts_R/reproduce_baseline_model_b.R"

canonical_script <- normalizePath(
  file.path(package_root, script_rel),
  winslash = "/",
  mustWork = TRUE
)

if (!identical(launch_script, canonical_script)) {
  stop("Launch file does not match canonical path.", call. = FALSE)
}

project_root <- package_root


panel_data_dir <- file.path(
  project_root,
  "data",
  "clean_data"
)


authoritative_table_dir <- file.path(
  project_root,
  "results",
  "tables"
)

output_table_dir <- authoritative_table_dir


if (!dir.exists(
  output_table_dir
)) {
  
  stop(
    paste0(
      "Output directory does not exist:\n",
      output_table_dir
    ),
    call. = FALSE
  )
}


# ---- 5. Explicit paths -------------------------------------------------------

panel_file <- file.path(
  panel_data_dir,
  "panel_fuel_trade_exposure_standardized.csv"
)


reference_files <- c(
  
  key_terms = file.path(
    authoritative_table_dir,
    "panel_lp_model_b_20c_irf_key_terms.csv"
  ),
  
  all_coefficients = file.path(
    authoritative_table_dir,
    "panel_lp_model_b_20c_all_coefficients.csv"
  ),
  
  check_summary = file.path(
    authoritative_table_dir,
    "panel_lp_model_b_20c_check_summary.csv"
  ),
  
  horizon_sample = file.path(
    authoritative_table_dir,
    "panel_lp_model_b_20c_horizon_sample.csv"
  )
)


output_files <- c(
  
  term_mapping = file.path(
    output_table_dir,
    "baseline_reproduction_term_mapping.csv"
  ),
  
  all_coefficients = file.path(
    output_table_dir,
    "baseline_reproduction_all_coefficients.csv"
  ),
  
  key_terms = file.path(
    output_table_dir,
    "baseline_reproduction_key_terms.csv"
  ),
  
  all_comparison = file.path(
    output_table_dir,
    "baseline_reproduction_all_coefficients_comparison.csv"
  ),
  
  key_comparison = file.path(
    output_table_dir,
    "baseline_reproduction_key_terms_comparison.csv"
  ),
  
  horizon_comparison = file.path(
    output_table_dir,
    "baseline_reproduction_horizon_sample_comparison.csv"
  ),
  
  audit = file.path(
    output_table_dir,
    "baseline_reproduction_audit.csv"
  )
)


# ---- 6. Pre-estimation environment and hash gates ----------------------------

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


if (!file.exists(
  panel_file
)) {
  
  stop(
    paste0(
      "Frozen R2.2 standardized panel is missing:\n",
      panel_file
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
      "Frozen R2.2 panel SHA-256 mismatch.\n",
      "Expected: ",
      EXPECTED_PANEL_SHA256,
      "\nObserved: ",
      observed_panel_sha256
    ),
    call. = FALSE
  )
}


observed_reference_sha256 <- unname(
  vapply(
    reference_files,
    sha256_file,
    FUN.VALUE = character(1)
  )
)


names(
  observed_reference_sha256
) <- names(
  reference_files
)


for (reference_name in names(
  reference_files
)) {
  
  if (!identical(
    observed_reference_sha256[[reference_name]],
    EXPECTED_REFERENCE_SHA256[[reference_name]]
  )) {
    
    stop(
      paste0(
        "Authoritative reference SHA-256 mismatch for ",
        reference_name,
        ".\nExpected: ",
        EXPECTED_REFERENCE_SHA256[[reference_name]],
        "\nObserved: ",
        observed_reference_sha256[[reference_name]]
      ),
      call. = FALSE
    )
  }
}


# ---- 7. Read frozen R2.2 panel ----------------------------------------------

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
  names(panel)
)


if (length(missing_panel_columns) > 0L) {
  
  stop(
    paste0(
      "Frozen R2.2 panel is missing required column(s): ",
      paste(
        missing_panel_columns,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


preexisting_local_design_columns <- intersect(
  c(
    BASELINE_EXPOSURE_X_GPT,
    AUTHORITATIVE_EXPOSURE_X_GPT,
    "ln_exr_lead_h",
    "lp_response",
    "date_fe"
  ),
  names(panel)
)


if (length(
  preexisting_local_design_columns
) > 0L) {
  
  stop(
    paste0(
      "Local Model B design column(s) unexpectedly pre-exist in frozen input: ",
      paste(
        preexisting_local_design_columns,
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


main_sample_balanced <- (
  nrow(main_sample) ==
    dplyr::n_distinct(
      main_sample$iso3
    ) *
    dplyr::n_distinct(
      main_sample$date
    )
)


# ---- 8. Read authoritative reference tables ---------------------------------

reference_result_col_types <- readr::cols(
  
  model =
    readr::col_character(),
  
  horizon =
    readr::col_integer(),
  
  term =
    readr::col_character(),
  
  estimate =
    readr::col_double(),
  
  std_error =
    readr::col_double(),
  
  conf_low_95 =
    readr::col_double(),
  
  conf_high_95 =
    readr::col_double(),
  
  p_value =
    readr::col_double(),
  
  n_obs =
    readr::col_integer(),
  
  n_countries =
    readr::col_integer(),
  
  n_months =
    readr::col_integer(),
  
  first_date =
    readr::col_date(
      format = "%Y-%m-%d"
    ),
  
  last_date =
    readr::col_date(
      format = "%Y-%m-%d"
    )
)


reference_key <- readr::read_csv(
  reference_files[["key_terms"]],
  col_types = reference_result_col_types,
  lazy = FALSE,
  show_col_types = FALSE,
  progress = FALSE
)


reference_all <- readr::read_csv(
  reference_files[["all_coefficients"]],
  col_types = reference_result_col_types,
  lazy = FALSE,
  show_col_types = FALSE,
  progress = FALSE
)


reference_horizon <- readr::read_csv(
  reference_files[["horizon_sample"]],
  
  col_types = readr::cols(
    
    horizon =
      readr::col_integer(),
    
    n_obs_lp_data =
      readr::col_integer(),
    
    n_obs_model_b1 =
      readr::col_integer(),
    
    n_obs_model_b2 =
      readr::col_integer(),
    
    n_countries =
      readr::col_integer(),
    
    n_months =
      readr::col_integer(),
    
    first_date =
      readr::col_date(
        format = "%Y-%m-%d"
      ),
    
    last_date =
      readr::col_date(
        format = "%Y-%m-%d"
      ),
    
    min_lp_response =
      readr::col_double(),
    
    max_lp_response =
      readr::col_double()
  ),
  
  lazy = FALSE,
  show_col_types = FALSE,
  progress = FALSE
)


reference_check <- readr::read_csv(
  reference_files[["check_summary"]],
  
  col_types = readr::cols(
    .default =
      readr::col_character()
  ),
  
  lazy = FALSE,
  show_col_types = FALSE,
  progress = FALSE
)


reference_key_problems <- readr::problems(
  reference_key
)

reference_all_problems <- readr::problems(
  reference_all
)

reference_horizon_problems <- readr::problems(
  reference_horizon
)

reference_check_problems <- readr::problems(
  reference_check
)


required_result_columns <- c(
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


required_horizon_columns <- c(
  "horizon",
  "n_obs_lp_data",
  "n_obs_model_b1",
  "n_obs_model_b2",
  "n_countries",
  "n_months",
  "first_date",
  "last_date",
  "min_lp_response",
  "max_lp_response"
)


required_check_columns <- c(
  "input_file",
  "model_family",
  "dependent_variable",
  "exchange_rate_definition",
  "fixed_effects",
  "baseline_vcov",
  "confidence_interval",
  "horizons_requested",
  "horizons_estimated",
  "n_horizons_estimated",
  "main_sample_start",
  "main_sample_end",
  "n_main_sample_rows",
  "n_countries",
  "n_exporters",
  "n_importers",
  "is_balanced_main",
  "expected_balanced_rows",
  "identification_note",
  "interaction_note",
  "standardization_note",
  "sample_note"
)


if (
  length(
    setdiff(
      required_result_columns,
      names(reference_key)
    )
  ) > 0L ||
  length(
    setdiff(
      required_result_columns,
      names(reference_all)
    )
  ) > 0L ||
  length(
    setdiff(
      required_horizon_columns,
      names(reference_horizon)
    )
  ) > 0L ||
  length(
    setdiff(
      required_check_columns,
      names(reference_check)
    )
  ) > 0L
) {
  
  stop(
    "At least one authoritative reference table has an unexpected schema.",
    call. = FALSE
  )
}


# ---- 9. Frozen term structures and naming map --------------------------------

term_mapping <- tibble::tribble(
  
  ~model, ~current_design_column, ~authoritative_term,
  
  B1_MODEL,
  CORE_TERM,
  CORE_TERM,
  
  B2_MODEL,
  CORE_TERM,
  CORE_TERM,
  
  B2_MODEL,
  BASELINE_EXPOSURE_X_GPT,
  AUTHORITATIVE_EXPOSURE_X_GPT,
  
  B2_MODEL,
  TRIPLE_TERM,
  TRIPLE_TERM
)


all_model_term_spec <- tibble::tribble(
  
  ~model, ~term,
  
  B1_MODEL,
  CORE_TERM,
  
  B1_MODEL,
  "energy_exposure_lag1y_z",
  
  B1_MODEL,
  "dln_exr_lag1",
  
  B1_MODEL,
  "dln_exr_lag2",
  
  B2_MODEL,
  CORE_TERM,
  
  B2_MODEL,
  AUTHORITATIVE_EXPOSURE_X_GPT,
  
  B2_MODEL,
  TRIPLE_TERM,
  
  B2_MODEL,
  "energy_exposure_lag1y_z",
  
  B2_MODEL,
  "dln_exr_lag1",
  
  B2_MODEL,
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


mapping_keys <- term_mapping |>
  dplyr::transmute(
    model,
    term =
      authoritative_term
  )


expected_key_keys <- dplyr::bind_rows(
  lapply(
    HORIZONS,
    function(h) {
      
      mapping_keys |>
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


reference_all_keys_pass <- (
  nrow(reference_all) ==
    EXPECTED_ALL_COEFFICIENT_ROWS &&
    anyDuplicated(
      key_string(
        reference_all,
        c(
          "model",
          "horizon",
          "term"
        )
      )
    ) == 0L &&
    same_key_set(
      reference_all,
      expected_all_keys,
      c(
        "model",
        "horizon",
        "term"
      )
    )
)


reference_key_keys_pass <- (
  nrow(reference_key) ==
    EXPECTED_KEY_TERM_ROWS &&
    anyDuplicated(
      key_string(
        reference_key,
        c(
          "model",
          "horizon",
          "term"
        )
      )
    ) == 0L &&
    same_key_set(
      reference_key,
      expected_key_keys,
      c(
        "model",
        "horizon",
        "term"
      )
    )
)


reference_horizon_keys_pass <- (
  nrow(reference_horizon) ==
    EXPECTED_HORIZON_ROWS &&
    anyDuplicated(
      reference_horizon$horizon
    ) == 0L &&
    identical(
      sort(
        reference_horizon$horizon
      ),
      HORIZONS
    )
)


mapping_reference_gate_pass <- (
  nrow(term_mapping) == 4L &&
    anyDuplicated(
      key_string(
        term_mapping,
        c(
          "model",
          "authoritative_term"
        )
      )
    ) == 0L &&
    same_key_set(
      mapping_keys,
      unique(
        reference_key[
          ,
          c(
            "model",
            "term"
          ),
          drop = FALSE
        ]
      ),
      c(
        "model",
        "term"
      )
    )
)


# ---- 9A. Parse authoritative check-summary structural fields -----------------

reference_check_one_row <- (
  nrow(reference_check) == 1L
)


if (reference_check_one_row) {
  
  check_n_horizons <- suppressWarnings(
    as.numeric(
      trimws(
        reference_check$n_horizons_estimated[[1]]
      )
    )
  )
  
  
  check_main_start <- suppressWarnings(
    as.Date(
      trimws(
        reference_check$main_sample_start[[1]]
      ),
      format = "%Y-%m-%d"
    )
  )
  
  
  check_main_end <- suppressWarnings(
    as.Date(
      trimws(
        reference_check$main_sample_end[[1]]
      ),
      format = "%Y-%m-%d"
    )
  )
  
  
  check_main_rows <- suppressWarnings(
    as.numeric(
      trimws(
        reference_check$n_main_sample_rows[[1]]
      )
    )
  )
  
  
  check_n_countries <- suppressWarnings(
    as.numeric(
      trimws(
        reference_check$n_countries[[1]]
      )
    )
  )
  
  
  check_is_balanced <- toupper(
    trimws(
      reference_check$is_balanced_main[[1]]
    )
  )
  
  
  check_expected_balanced_rows <- suppressWarnings(
    as.numeric(
      trimws(
        reference_check$expected_balanced_rows[[1]]
      )
    )
  )
  
  
} else {
  
  check_n_horizons <- NA_real_
  
  check_main_start <- as.Date(
    NA
  )
  
  check_main_end <- as.Date(
    NA
  )
  
  check_main_rows <- NA_real_
  
  check_n_countries <- NA_real_
  
  check_is_balanced <- NA_character_
  
  check_expected_balanced_rows <- NA_real_
}


reference_check_n_horizons_pass <- isTRUE(
  is.finite(
    check_n_horizons
  ) &&
    check_n_horizons ==
    length(
      HORIZONS
    )
)


reference_check_main_start_pass <- isTRUE(
  !is.na(
    check_main_start
  ) &&
    identical(
      check_main_start,
      MODEL_START_DATE
    )
)


reference_check_main_end_pass <- isTRUE(
  !is.na(
    check_main_end
  ) &&
    identical(
      check_main_end,
      MODEL_END_DATE
    )
)


reference_check_main_rows_pass <- isTRUE(
  is.finite(
    check_main_rows
  ) &&
    check_main_rows ==
    EXPECTED_MAIN_ROWS
)


reference_check_country_count_pass <- isTRUE(
  is.finite(
    check_n_countries
  ) &&
    check_n_countries ==
    EXPECTED_COUNTRIES
)


reference_check_balanced_pass <- isTRUE(
  identical(
    check_is_balanced,
    "TRUE"
  )
)


reference_check_expected_rows_pass <- isTRUE(
  is.finite(
    check_expected_balanced_rows
  ) &&
    check_expected_balanced_rows ==
    EXPECTED_MAIN_ROWS
)


reference_check_structural_pass <- isTRUE(
  reference_check_one_row &&
    all(
      c(
        reference_check_n_horizons_pass,
        reference_check_main_start_pass,
        reference_check_main_end_pass,
        reference_check_main_rows_pass,
        reference_check_country_count_pass,
        reference_check_balanced_pass,
        reference_check_expected_rows_pass
      )
    )
)


# ---- 10. A-class pre-estimation audit ---------------------------------------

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
    "r2_2_standardized_panel_sha256",
    EXPECTED_PANEL_SHA256,
    observed_panel_sha256,
    identical(
      observed_panel_sha256,
      EXPECTED_PANEL_SHA256
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "authoritative_key_terms_sha256",
    EXPECTED_REFERENCE_SHA256[["key_terms"]],
    observed_reference_sha256[["key_terms"]],
    identical(
      observed_reference_sha256[["key_terms"]],
      EXPECTED_REFERENCE_SHA256[["key_terms"]]
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "authoritative_all_coefficients_sha256",
    EXPECTED_REFERENCE_SHA256[["all_coefficients"]],
    observed_reference_sha256[["all_coefficients"]],
    identical(
      observed_reference_sha256[["all_coefficients"]],
      EXPECTED_REFERENCE_SHA256[["all_coefficients"]]
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "authoritative_check_summary_sha256",
    EXPECTED_REFERENCE_SHA256[["check_summary"]],
    observed_reference_sha256[["check_summary"]],
    identical(
      observed_reference_sha256[["check_summary"]],
      EXPECTED_REFERENCE_SHA256[["check_summary"]]
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "authoritative_horizon_sample_sha256",
    EXPECTED_REFERENCE_SHA256[["horizon_sample"]],
    observed_reference_sha256[["horizon_sample"]],
    identical(
      observed_reference_sha256[["horizon_sample"]],
      EXPECTED_REFERENCE_SHA256[["horizon_sample"]]
    )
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
    "reference_key_readr_problems",
    "0",
    as.character(
      nrow(
        reference_key_problems
      )
    ),
    nrow(
      reference_key_problems
    ) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "reference_all_readr_problems",
    "0",
    as.character(
      nrow(
        reference_all_problems
      )
    ),
    nrow(
      reference_all_problems
    ) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "reference_horizon_readr_problems",
    "0",
    as.character(
      nrow(
        reference_horizon_problems
      )
    ),
    nrow(
      reference_horizon_problems
    ) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "reference_check_readr_problems",
    "0",
    as.character(
      nrow(
        reference_check_problems
      )
    ),
    nrow(
      reference_check_problems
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
    "panel_main_rows",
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
    "panel_outside_rows",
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
    "main_country_count",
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
    "main_month_count",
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
    "reference_all_key_structure",
    "130 unique frozen model-horizon-term keys",
    paste0(
      nrow(
        reference_all
      ),
      " rows"
    ),
    reference_all_keys_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "reference_key_term_structure",
    "52 unique frozen model-horizon-term keys",
    paste0(
      nrow(
        reference_key
      ),
      " rows"
    ),
    reference_key_keys_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "reference_horizon_structure",
    "13 unique horizons 0:12",
    paste(
      reference_horizon$horizon,
      collapse = ", "
    ),
    reference_horizon_keys_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "reference_check_summary_structure",
    "1-row frozen 20-country 2001-01 to 2023-12 Model B summary",
    paste0(
      "rows=",
      nrow(
        reference_check
      )
    ),
    reference_check_structural_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "reference_check_n_horizons",
    as.character(
      length(
        HORIZONS
      )
    ),
    as.character(
      check_n_horizons
    ),
    reference_check_n_horizons_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "reference_check_main_sample_start",
    as.character(
      MODEL_START_DATE
    ),
    as.character(
      check_main_start
    ),
    reference_check_main_start_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "reference_check_main_sample_end",
    as.character(
      MODEL_END_DATE
    ),
    as.character(
      check_main_end
    ),
    reference_check_main_end_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "reference_check_main_sample_rows",
    as.character(
      EXPECTED_MAIN_ROWS
    ),
    as.character(
      check_main_rows
    ),
    reference_check_main_rows_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "reference_check_country_count",
    as.character(
      EXPECTED_COUNTRIES
    ),
    as.character(
      check_n_countries
    ),
    reference_check_country_count_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "reference_check_balanced_main",
    "TRUE",
    as.character(
      check_is_balanced
    ),
    reference_check_balanced_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "reference_check_expected_balanced_rows",
    as.character(
      EXPECTED_MAIN_ROWS
    ),
    as.character(
      check_expected_balanced_rows
    ),
    reference_check_expected_rows_pass
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "b2_term_mapping_matches_authoritative_key_terms",
    "TRUE",
    format_bool(
      mapping_reference_gate_pass
    ),
    mapping_reference_gate_pass
  )
)


if (!isTRUE(
  all(
    audit_A$passed
  )
)) {
  
  cat(
    "\n============================================================\n",
    "R2_2_06 PRE-ESTIMATION A GATE FAILED\n",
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
    "R2_2_06 stopped before any model estimation.",
    call. = FALSE
  )
}


# ---- 11. Authoritative LP-data construction ---------------------------------

make_lp_data <- function(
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
      
      exposure_lag1y_z_x_gpt_z =
        baseline_exposure_lag1y_z_x_gpt_z
    ) |>
    dplyr::filter(
      
      model_ready_main == 1L,
      
      !is.na(
        ln_exr_lag1
      ),
      
      !is.na(
        lp_response
      ),
      
      !is.na(
        oil_supply_shock_z
      ),
      
      !is.na(
        gpt_z
      ),
      
      !is.na(
        energy_exposure_lag1y_z
      ),
      
      !is.na(
        oil_supply_z_x_exposure_lag1y_z
      ),
      
      !is.na(
        exposure_lag1y_z_x_gpt_z
      ),
      
      !is.na(
        oil_supply_z_x_exposure_lag1y_z_x_gpt_z
      ),
      
      !is.na(
        dln_exr_lag1
      ),
      
      !is.na(
        dln_exr_lag2
      )
    )
}


# ---- 12. Coefficient extraction ---------------------------------------------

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


# ---- 13. Run frozen 26 baseline estimations ---------------------------------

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


alias_identity_passes <- logical(
  length(
    HORIZONS
  )
)


for (horizon_index in seq_along(
  HORIZONS
)) {
  
  horizon <- HORIZONS[[horizon_index]]
  
  
  lp_data <- make_lp_data(
    main_sample,
    horizon
  )
  
  
  alias_identity_passes[[horizon_index]] <- identical(
    lp_data$baseline_exposure_lag1y_z_x_gpt_z,
    lp_data$exposure_lag1y_z_x_gpt_z
  )
  
  
  # ---------------------------------------------------------------------------
  # B1
  # ---------------------------------------------------------------------------
  
  model_b1 <- fixest::feols(
    
    lp_response ~
      oil_supply_z_x_exposure_lag1y_z +
      energy_exposure_lag1y_z +
      dln_exr_lag1 +
      dln_exr_lag2 |
      iso3 + date_fe,
    
    data =
      lp_data,
    
    vcov =
      ~ iso3 + date_fe
  )
  
  
  result_b1 <- get_coefficient_result(
    model =
      model_b1,
    
    model_name =
      B1_MODEL,
    
    horizon =
      horizon,
    
    data_used =
      lp_data
  )
  
  
  coefficient_index <-
    coefficient_index + 1L
  
  
  coefficient_rows[[coefficient_index]] <-
    result_b1$coefficient_table
  
  
  run_index <-
    run_index + 1L
  
  
  run_audit_rows[[run_index]] <- tibble::tibble(
    
    model =
      B1_MODEL,
    
    horizon =
      as.integer(
        horizon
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
  # B2
  # ---------------------------------------------------------------------------
  
  model_b2 <- fixest::feols(
    
    lp_response ~
      oil_supply_z_x_exposure_lag1y_z +
      exposure_lag1y_z_x_gpt_z +
      oil_supply_z_x_exposure_lag1y_z_x_gpt_z +
      energy_exposure_lag1y_z +
      dln_exr_lag1 +
      dln_exr_lag2 |
      iso3 + date_fe,
    
    data =
      lp_data,
    
    vcov =
      ~ iso3 + date_fe
  )
  
  
  result_b2 <- get_coefficient_result(
    model =
      model_b2,
    
    model_name =
      B2_MODEL,
    
    horizon =
      horizon,
    
    data_used =
      lp_data
  )
  
  
  coefficient_index <-
    coefficient_index + 1L
  
  
  coefficient_rows[[coefficient_index]] <-
    result_b2$coefficient_table
  
  
  run_index <-
    run_index + 1L
  
  
  run_audit_rows[[run_index]] <- tibble::tibble(
    
    model =
      B2_MODEL,
    
    horizon =
      as.integer(
        horizon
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
  
  
  expected_n <- (
    EXPECTED_MAIN_ROWS -
      EXPECTED_COUNTRIES *
      horizon
  )
  
  
  expected_months <- (
    EXPECTED_MAIN_MONTHS -
      horizon
  )
  
  
  expected_last_date <-
    MAIN_MONTHS[
      EXPECTED_MAIN_MONTHS -
        horizon
    ]
  
  
  horizon_rows[[horizon_index]] <- tibble::tibble(
    
    horizon =
      as.integer(
        horizon
      ),
    
    expected_n =
      as.integer(
        expected_n
      ),
    
    expected_n_months =
      as.integer(
        expected_months
      ),
    
    n_obs_lp_data =
      as.integer(
        nrow(
          lp_data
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
          lp_data$iso3
        )
      ),
    
    n_months =
      as.integer(
        dplyr::n_distinct(
          lp_data$date_fe
        )
      ),
    
    first_date =
      safe_min_date(
        lp_data$date
      ),
    
    last_date =
      safe_max_date(
        lp_data$date
      ),
    
    expected_first_date =
      MODEL_START_DATE,
    
    expected_last_date =
      expected_last_date,
    
    min_lp_response =
      min(
        lp_data$lp_response,
        na.rm = TRUE
      ),
    
    max_lp_response =
      max(
        lp_data$lp_response,
        na.rm = TRUE
      )
  )
}


current_all <- dplyr::bind_rows(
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


current_horizon <- dplyr::bind_rows(
  horizon_rows
) |>
  dplyr::arrange(
    horizon
  )


mapping_match_keys <- term_mapping |>
  dplyr::transmute(
    model,
    term =
      authoritative_term
  )


current_key <- current_all |>
  dplyr::inner_join(
    mapping_match_keys,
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


# ---- 14. Current-result shape and method gates -------------------------------

current_all_key_set_pass <- (
  nrow(current_all) ==
    EXPECTED_ALL_COEFFICIENT_ROWS &&
    anyDuplicated(
      key_string(
        current_all,
        c(
          "model",
          "horizon",
          "term"
        )
      )
    ) == 0L &&
    same_key_set(
      current_all,
      reference_all,
      c(
        "model",
        "horizon",
        "term"
      )
    )
)


current_key_set_pass <- (
  nrow(current_key) ==
    EXPECTED_KEY_TERM_ROWS &&
    anyDuplicated(
      key_string(
        current_key,
        c(
          "model",
          "horizon",
          "term"
        )
      )
    ) == 0L &&
    same_key_set(
      current_key,
      reference_key,
      c(
        "model",
        "horizon",
        "term"
      )
    )
)


numeric_fields <- c(
  "estimate",
  "std_error",
  "conf_low_95",
  "conf_high_95",
  "p_value"
)


current_numeric_fields_pass <- isTRUE(
  all(
    vapply(
      numeric_fields,
      function(column_name) {
        
        x <- current_all[[column_name]]
        
        length(x) ==
          nrow(current_all) &&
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


nobs_method_gate_pass <- isTRUE(
  all(
    run_audit$nobs_method ==
      REQUIRED_NOBS_METHOD
  )
)


ci_method_gate_pass <- isTRUE(
  all(
    run_audit$ci_method ==
      REQUIRED_CI_METHOD
  )
)


collin_gate_pass <- isTRUE(
  all(
    run_audit$collin_var ==
      "none"
  )
)


alias_identity_gate_pass <- isTRUE(
  all(
    alias_identity_passes
  )
)


estimation_count_gate_pass <- (
  nrow(run_audit) ==
    EXPECTED_ESTIMATION_COUNT
)


# ---- 15. Compare current 130 rows with authoritative 130 rows ----------------

current_all_for_join <- current_all |>
  dplyr::rename(
    
    current_estimate =
      estimate,
    
    current_std_error =
      std_error,
    
    current_conf_low_95 =
      conf_low_95,
    
    current_conf_high_95 =
      conf_high_95,
    
    current_p_value =
      p_value,
    
    current_n_obs =
      n_obs,
    
    current_n_countries =
      n_countries,
    
    current_n_months =
      n_months,
    
    current_first_date =
      first_date,
    
    current_last_date =
      last_date
  )


reference_all_for_join <- reference_all |>
  dplyr::rename(
    
    reference_estimate =
      estimate,
    
    reference_std_error =
      std_error,
    
    reference_conf_low_95 =
      conf_low_95,
    
    reference_conf_high_95 =
      conf_high_95,
    
    reference_p_value =
      p_value,
    
    reference_n_obs =
      n_obs,
    
    reference_n_countries =
      n_countries,
    
    reference_n_months =
      n_months,
    
    reference_first_date =
      first_date,
    
    reference_last_date =
      last_date
  )


all_comparison <- current_all_for_join |>
  dplyr::left_join(
    reference_all_for_join,
    by = c(
      "model",
      "horizon",
      "term"
    )
  ) |>
  dplyr::mutate(
    
    estimate_abs_difference =
      abs(
        current_estimate -
          reference_estimate
      ),
    
    std_error_abs_difference =
      abs(
        current_std_error -
          reference_std_error
      ),
    
    conf_low_abs_difference =
      abs(
        current_conf_low_95 -
          reference_conf_low_95
      ),
    
    conf_high_abs_difference =
      abs(
        current_conf_high_95 -
          reference_conf_high_95
      ),
    
    p_value_abs_difference =
      abs(
        current_p_value -
          reference_p_value
      ),
    
    exact_sample_metadata =
      current_n_obs ==
      reference_n_obs &
      current_n_countries ==
      reference_n_countries &
      current_n_months ==
      reference_n_months &
      current_first_date ==
      reference_first_date &
      current_last_date ==
      reference_last_date
  ) |>
  dplyr::arrange(
    model,
    horizon,
    term
  )


all_metrics <- list(
  
  max_estimate_abs_difference =
    safe_max_finite(
      all_comparison$estimate_abs_difference
    ),
  
  max_std_error_abs_difference =
    safe_max_finite(
      all_comparison$std_error_abs_difference
    ),
  
  max_conf_low_abs_difference =
    safe_max_finite(
      all_comparison$conf_low_abs_difference
    ),
  
  max_conf_high_abs_difference =
    safe_max_finite(
      all_comparison$conf_high_abs_difference
    ),
  
  max_p_value_abs_difference =
    safe_max_finite(
      all_comparison$p_value_abs_difference
    ),
  
  sample_metadata_pass =
    isTRUE(
      all(
        all_comparison$exact_sample_metadata
      )
    )
)


# ---- 16. Compare current 52 key rows with authoritative 52 rows ---------------

current_key_for_join <- current_key |>
  dplyr::rename(
    
    current_estimate =
      estimate,
    
    current_std_error =
      std_error,
    
    current_conf_low_95 =
      conf_low_95,
    
    current_conf_high_95 =
      conf_high_95,
    
    current_p_value =
      p_value,
    
    current_n_obs =
      n_obs,
    
    current_n_countries =
      n_countries,
    
    current_n_months =
      n_months,
    
    current_first_date =
      first_date,
    
    current_last_date =
      last_date
  )


reference_key_for_join <- reference_key |>
  dplyr::rename(
    
    reference_estimate =
      estimate,
    
    reference_std_error =
      std_error,
    
    reference_conf_low_95 =
      conf_low_95,
    
    reference_conf_high_95 =
      conf_high_95,
    
    reference_p_value =
      p_value,
    
    reference_n_obs =
      n_obs,
    
    reference_n_countries =
      n_countries,
    
    reference_n_months =
      n_months,
    
    reference_first_date =
      first_date,
    
    reference_last_date =
      last_date
  )


key_comparison <- current_key_for_join |>
  dplyr::left_join(
    reference_key_for_join,
    by = c(
      "model",
      "horizon",
      "term"
    )
  ) |>
  dplyr::mutate(
    
    estimate_abs_difference =
      abs(
        current_estimate -
          reference_estimate
      ),
    
    std_error_abs_difference =
      abs(
        current_std_error -
          reference_std_error
      ),
    
    conf_low_abs_difference =
      abs(
        current_conf_low_95 -
          reference_conf_low_95
      ),
    
    conf_high_abs_difference =
      abs(
        current_conf_high_95 -
          reference_conf_high_95
      ),
    
    p_value_abs_difference =
      abs(
        current_p_value -
          reference_p_value
      ),
    
    exact_sample_metadata =
      current_n_obs ==
      reference_n_obs &
      current_n_countries ==
      reference_n_countries &
      current_n_months ==
      reference_n_months &
      current_first_date ==
      reference_first_date &
      current_last_date ==
      reference_last_date
  ) |>
  dplyr::arrange(
    model,
    term,
    horizon
  )


key_metrics <- list(
  
  max_estimate_abs_difference =
    safe_max_finite(
      key_comparison$estimate_abs_difference
    ),
  
  max_std_error_abs_difference =
    safe_max_finite(
      key_comparison$std_error_abs_difference
    ),
  
  max_conf_low_abs_difference =
    safe_max_finite(
      key_comparison$conf_low_abs_difference
    ),
  
  max_conf_high_abs_difference =
    safe_max_finite(
      key_comparison$conf_high_abs_difference
    ),
  
  max_p_value_abs_difference =
    safe_max_finite(
      key_comparison$p_value_abs_difference
    ),
  
  sample_metadata_pass =
    isTRUE(
      all(
        key_comparison$exact_sample_metadata
      )
    )
)


# ---- 17. Horizon-sample / LHS comparison ------------------------------------

current_horizon_for_join <- current_horizon |>
  dplyr::rename(
    
    current_expected_n =
      expected_n,
    
    current_expected_n_months =
      expected_n_months,
    
    current_n_obs_lp_data =
      n_obs_lp_data,
    
    current_n_obs_model_b1 =
      n_obs_model_b1,
    
    current_n_obs_model_b2 =
      n_obs_model_b2,
    
    current_n_countries =
      n_countries,
    
    current_n_months =
      n_months,
    
    current_first_date =
      first_date,
    
    current_last_date =
      last_date,
    
    current_expected_first_date =
      expected_first_date,
    
    current_expected_last_date =
      expected_last_date,
    
    current_min_lp_response =
      min_lp_response,
    
    current_max_lp_response =
      max_lp_response
  )


reference_horizon_for_join <- reference_horizon |>
  dplyr::rename(
    
    reference_n_obs_lp_data =
      n_obs_lp_data,
    
    reference_n_obs_model_b1 =
      n_obs_model_b1,
    
    reference_n_obs_model_b2 =
      n_obs_model_b2,
    
    reference_n_countries =
      n_countries,
    
    reference_n_months =
      n_months,
    
    reference_first_date =
      first_date,
    
    reference_last_date =
      last_date,
    
    reference_min_lp_response =
      min_lp_response,
    
    reference_max_lp_response =
      max_lp_response
  )


horizon_comparison <- current_horizon_for_join |>
  dplyr::left_join(
    reference_horizon_for_join,
    by = "horizon"
  ) |>
  dplyr::mutate(
    
    expected_structure_pass =
      current_n_obs_lp_data ==
      current_expected_n &
      current_n_obs_model_b1 ==
      current_expected_n &
      current_n_obs_model_b2 ==
      current_expected_n &
      current_n_countries ==
      EXPECTED_COUNTRIES &
      current_n_months ==
      current_expected_n_months &
      current_first_date ==
      current_expected_first_date &
      current_last_date ==
      current_expected_last_date,
    
    exact_reference_sample_metadata =
      current_n_obs_lp_data ==
      reference_n_obs_lp_data &
      current_n_obs_model_b1 ==
      reference_n_obs_model_b1 &
      current_n_obs_model_b2 ==
      reference_n_obs_model_b2 &
      current_n_countries ==
      reference_n_countries &
      current_n_months ==
      reference_n_months &
      current_first_date ==
      reference_first_date &
      current_last_date ==
      reference_last_date,
    
    min_lp_response_abs_difference =
      abs(
        current_min_lp_response -
          reference_min_lp_response
      ),
    
    max_lp_response_abs_difference =
      abs(
        current_max_lp_response -
          reference_max_lp_response
      )
  ) |>
  dplyr::arrange(
    horizon
  )


horizon_expected_structure_pass <- isTRUE(
  all(
    horizon_comparison$expected_structure_pass
  )
)


horizon_reference_metadata_pass <- isTRUE(
  all(
    horizon_comparison$exact_reference_sample_metadata
  )
)


max_min_lp_response_difference <-
  safe_max_finite(
    horizon_comparison$min_lp_response_abs_difference
  )


max_max_lp_response_difference <-
  safe_max_finite(
    horizon_comparison$max_lp_response_abs_difference
  )


horizon_min_lp_response_gate <- (
  max_min_lp_response_difference <=
    ESTIMATE_TOLERANCE
)


horizon_max_lp_response_gate <- (
  max_max_lp_response_difference <=
    ESTIMATE_TOLERANCE
)


# ---- 18. Numerical hard gates ------------------------------------------------

all_estimate_gate <- (
  all_metrics$max_estimate_abs_difference <=
    ESTIMATE_TOLERANCE
)


all_std_error_gate <- (
  all_metrics$max_std_error_abs_difference <=
    STD_ERROR_TOLERANCE
)


all_conf_low_gate <- (
  all_metrics$max_conf_low_abs_difference <=
    CI_TOLERANCE
)


all_conf_high_gate <- (
  all_metrics$max_conf_high_abs_difference <=
    CI_TOLERANCE
)


all_p_value_gate <- (
  all_metrics$max_p_value_abs_difference <=
    P_VALUE_TOLERANCE
)


key_estimate_gate <- (
  key_metrics$max_estimate_abs_difference <=
    ESTIMATE_TOLERANCE
)


key_std_error_gate <- (
  key_metrics$max_std_error_abs_difference <=
    STD_ERROR_TOLERANCE
)


key_conf_low_gate <- (
  key_metrics$max_conf_low_abs_difference <=
    CI_TOLERANCE
)


key_conf_high_gate <- (
  key_metrics$max_conf_high_abs_difference <=
    CI_TOLERANCE
)


key_p_value_gate <- (
  key_metrics$max_p_value_abs_difference <=
    P_VALUE_TOLERANCE
)


# ---- 19. B-class reproduction audit -----------------------------------------

audit_B <- dplyr::bind_rows(
  
  make_audit_row(
    "B_numerical_reproduction",
    "estimation_count",
    as.character(
      EXPECTED_ESTIMATION_COUNT
    ),
    as.character(
      nrow(
        run_audit
      )
    ),
    estimation_count_gate_pass
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "current_all_coefficients_rows",
    as.character(
      EXPECTED_ALL_COEFFICIENT_ROWS
    ),
    as.character(
      nrow(
        current_all
      )
    ),
    nrow(
      current_all
    ) ==
      EXPECTED_ALL_COEFFICIENT_ROWS
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "current_key_term_rows",
    as.character(
      EXPECTED_KEY_TERM_ROWS
    ),
    as.character(
      nrow(
        current_key
      )
    ),
    nrow(
      current_key
    ) ==
      EXPECTED_KEY_TERM_ROWS
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "all_coefficient_key_set_matches_reference",
    "TRUE",
    format_bool(
      current_all_key_set_pass
    ),
    current_all_key_set_pass
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "key_term_key_set_matches_reference",
    "TRUE",
    format_bool(
      current_key_set_pass
    ),
    current_key_set_pass
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "all_numeric_fields_complete_finite",
    "TRUE",
    format_bool(
      current_numeric_fields_pass
    ),
    current_numeric_fields_pass
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "stats_nobs_used_for_all_26_models",
    REQUIRED_NOBS_METHOD,
    paste(
      unique(
        run_audit$nobs_method
      ),
      collapse = " | "
    ),
    nobs_method_gate_pass
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "required_ci_method_used_for_all_26_models",
    REQUIRED_CI_METHOD,
    paste(
      unique(
        run_audit$ci_method
      ),
      collapse = " | "
    ),
    ci_method_gate_pass
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "no_collinear_terms_dropped",
    "none",
    paste(
      unique(
        run_audit$collin_var
      ),
      collapse = " | "
    ),
    collin_gate_pass
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "b2_lower_order_alias_identity_all_horizons",
    "TRUE",
    format_bool(
      alias_identity_gate_pass
    ),
    alias_identity_gate_pass
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "horizon_expected_structure",
    "TRUE",
    format_bool(
      horizon_expected_structure_pass
    ),
    horizon_expected_structure_pass
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "horizon_reference_sample_metadata",
    "TRUE",
    format_bool(
      horizon_reference_metadata_pass
    ),
    horizon_reference_metadata_pass
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "horizon_min_lp_response_max_abs_difference",
    paste0(
      "<= ",
      format_number(
        ESTIMATE_TOLERANCE
      )
    ),
    format_number(
      max_min_lp_response_difference
    ),
    horizon_min_lp_response_gate
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "horizon_max_lp_response_max_abs_difference",
    paste0(
      "<= ",
      format_number(
        ESTIMATE_TOLERANCE
      )
    ),
    format_number(
      max_max_lp_response_difference
    ),
    horizon_max_lp_response_gate
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "all_coefficients_sample_metadata",
    "TRUE",
    format_bool(
      all_metrics$sample_metadata_pass
    ),
    all_metrics$sample_metadata_pass
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "key_terms_sample_metadata",
    "TRUE",
    format_bool(
      key_metrics$sample_metadata_pass
    ),
    key_metrics$sample_metadata_pass
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "all_coefficients_max_estimate_abs_difference",
    paste0(
      "<= ",
      format_number(
        ESTIMATE_TOLERANCE
      )
    ),
    format_number(
      all_metrics$max_estimate_abs_difference
    ),
    all_estimate_gate
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "all_coefficients_max_std_error_abs_difference",
    paste0(
      "<= ",
      format_number(
        STD_ERROR_TOLERANCE
      )
    ),
    format_number(
      all_metrics$max_std_error_abs_difference
    ),
    all_std_error_gate
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "all_coefficients_max_conf_low_abs_difference",
    paste0(
      "<= ",
      format_number(
        CI_TOLERANCE
      )
    ),
    format_number(
      all_metrics$max_conf_low_abs_difference
    ),
    all_conf_low_gate
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "all_coefficients_max_conf_high_abs_difference",
    paste0(
      "<= ",
      format_number(
        CI_TOLERANCE
      )
    ),
    format_number(
      all_metrics$max_conf_high_abs_difference
    ),
    all_conf_high_gate
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "all_coefficients_max_p_value_abs_difference",
    paste0(
      "<= ",
      format_number(
        P_VALUE_TOLERANCE
      )
    ),
    format_number(
      all_metrics$max_p_value_abs_difference
    ),
    all_p_value_gate
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "key_terms_max_estimate_abs_difference",
    paste0(
      "<= ",
      format_number(
        ESTIMATE_TOLERANCE
      )
    ),
    format_number(
      key_metrics$max_estimate_abs_difference
    ),
    key_estimate_gate
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "key_terms_max_std_error_abs_difference",
    paste0(
      "<= ",
      format_number(
        STD_ERROR_TOLERANCE
      )
    ),
    format_number(
      key_metrics$max_std_error_abs_difference
    ),
    key_std_error_gate
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "key_terms_max_conf_low_abs_difference",
    paste0(
      "<= ",
      format_number(
        CI_TOLERANCE
      )
    ),
    format_number(
      key_metrics$max_conf_low_abs_difference
    ),
    key_conf_low_gate
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "key_terms_max_conf_high_abs_difference",
    paste0(
      "<= ",
      format_number(
        CI_TOLERANCE
      )
    ),
    format_number(
      key_metrics$max_conf_high_abs_difference
    ),
    key_conf_high_gate
  ),
  
  make_audit_row(
    "B_numerical_reproduction",
    "key_terms_max_p_value_abs_difference",
    paste0(
      "<= ",
      format_number(
        P_VALUE_TOLERANCE
      )
    ),
    format_number(
      key_metrics$max_p_value_abs_difference
    ),
    key_p_value_gate
  )
)


substantive_gate_passed <- isTRUE(
  all(
    c(
      audit_A$passed,
      audit_B$passed
    )
  )
)


# ---- 19A. Failure-focused diagnostics ---------------------------------------

all_comparison_failures <- all_comparison |>
  dplyr::filter(
    
    is.na(
      reference_estimate
    ) |
      
      is.na(
        reference_std_error
      ) |
      
      is.na(
        reference_conf_low_95
      ) |
      
      is.na(
        reference_conf_high_95
      ) |
      
      is.na(
        reference_p_value
      ) |
      
      is.na(
        estimate_abs_difference
      ) |
      
      estimate_abs_difference >
      ESTIMATE_TOLERANCE |
      
      is.na(
        std_error_abs_difference
      ) |
      
      std_error_abs_difference >
      STD_ERROR_TOLERANCE |
      
      is.na(
        conf_low_abs_difference
      ) |
      
      conf_low_abs_difference >
      CI_TOLERANCE |
      
      is.na(
        conf_high_abs_difference
      ) |
      
      conf_high_abs_difference >
      CI_TOLERANCE |
      
      is.na(
        p_value_abs_difference
      ) |
      
      p_value_abs_difference >
      P_VALUE_TOLERANCE |
      
      !dplyr::coalesce(
        exact_sample_metadata,
        FALSE
      )
  )


key_comparison_failures <- key_comparison |>
  dplyr::filter(
    
    is.na(
      reference_estimate
    ) |
      
      is.na(
        reference_std_error
      ) |
      
      is.na(
        reference_conf_low_95
      ) |
      
      is.na(
        reference_conf_high_95
      ) |
      
      is.na(
        reference_p_value
      ) |
      
      is.na(
        estimate_abs_difference
      ) |
      
      estimate_abs_difference >
      ESTIMATE_TOLERANCE |
      
      is.na(
        std_error_abs_difference
      ) |
      
      std_error_abs_difference >
      STD_ERROR_TOLERANCE |
      
      is.na(
        conf_low_abs_difference
      ) |
      
      conf_low_abs_difference >
      CI_TOLERANCE |
      
      is.na(
        conf_high_abs_difference
      ) |
      
      conf_high_abs_difference >
      CI_TOLERANCE |
      
      is.na(
        p_value_abs_difference
      ) |
      
      p_value_abs_difference >
      P_VALUE_TOLERANCE |
      
      !dplyr::coalesce(
        exact_sample_metadata,
        FALSE
      )
  )


horizon_comparison_failures <- horizon_comparison |>
  dplyr::filter(
    
    !dplyr::coalesce(
      expected_structure_pass,
      FALSE
    ) |
      
      !dplyr::coalesce(
        exact_reference_sample_metadata,
        FALSE
      ) |
      
      is.na(
        min_lp_response_abs_difference
      ) |
      
      min_lp_response_abs_difference >
      ESTIMATE_TOLERANCE |
      
      is.na(
        max_lp_response_abs_difference
      ) |
      
      max_lp_response_abs_difference >
      ESTIMATE_TOLERANCE
  )


if (!substantive_gate_passed) {
  
  cat(
    "\n============================================================\n",
    "R2_2_06 BASELINE NUMERICAL REPRODUCTION FAILED\n",
    "============================================================\n\n",
    sep = ""
  )
  
  
  print(
    audit_B |>
      dplyr::filter(
        !passed
      ),
    n = Inf,
    width = 160
  )
  
  
  cat(
    "\n===== FULL 130-ROW COMPARISON: FAILING ROWS ONLY =====\n",
    "Failing rows: ",
    nrow(
      all_comparison_failures
    ),
    " / ",
    nrow(
      all_comparison
    ),
    "\n",
    sep = ""
  )
  
  
  if (nrow(
    all_comparison_failures
  ) > 0L) {
    
    print(
      as.data.frame(
        all_comparison_failures |>
          dplyr::select(
            model,
            horizon,
            term,
            estimate_abs_difference,
            std_error_abs_difference,
            conf_low_abs_difference,
            conf_high_abs_difference,
            p_value_abs_difference,
            exact_sample_metadata
          )
      ),
      row.names = FALSE
    )
    
  } else {
    
    cat(
      "none\n"
    )
  }
  
  
  cat(
    "\n===== 52-ROW KEY-TERM COMPARISON: FAILING ROWS ONLY =====\n",
    "Failing rows: ",
    nrow(
      key_comparison_failures
    ),
    " / ",
    nrow(
      key_comparison
    ),
    "\n",
    sep = ""
  )
  
  
  if (nrow(
    key_comparison_failures
  ) > 0L) {
    
    print(
      as.data.frame(
        key_comparison_failures |>
          dplyr::select(
            model,
            horizon,
            term,
            estimate_abs_difference,
            std_error_abs_difference,
            conf_low_abs_difference,
            conf_high_abs_difference,
            p_value_abs_difference,
            exact_sample_metadata
          )
      ),
      row.names = FALSE
    )
    
  } else {
    
    cat(
      "none\n"
    )
  }
  
  
  cat(
    "\n===== HORIZON SAMPLE / LHS COMPARISON: FAILING ROWS ONLY =====\n",
    "Failing rows: ",
    nrow(
      horizon_comparison_failures
    ),
    " / ",
    nrow(
      horizon_comparison
    ),
    "\n",
    sep = ""
  )
  
  
  if (nrow(
    horizon_comparison_failures
  ) > 0L) {
    
    print(
      as.data.frame(
        horizon_comparison_failures |>
          dplyr::select(
            horizon,
            current_n_obs_lp_data,
            reference_n_obs_lp_data,
            current_n_obs_model_b1,
            reference_n_obs_model_b1,
            current_n_obs_model_b2,
            reference_n_obs_model_b2,
            current_n_countries,
            reference_n_countries,
            current_n_months,
            reference_n_months,
            current_first_date,
            reference_first_date,
            current_last_date,
            reference_last_date,
            min_lp_response_abs_difference,
            max_lp_response_abs_difference,
            expected_structure_pass,
            exact_reference_sample_metadata
          )
      ),
      row.names = FALSE
    )
    
  } else {
    
    cat(
      "none\n"
    )
  }
  
  
  stop(
    paste0(
      "R2_2_06 reproduction gate failed. ",
      "No formal R2_2_06 output file was written and fuel estimation remains blocked."
    ),
    call. = FALSE
  )
}


# ---- 20. C-class governance --------------------------------------------------

audit_C_base <- dplyr::bind_rows(
  
  make_audit_row(
    "C_successful_bookkeeping",
    "script",
    "R2_2_06_reproduce_baseline_model_b.R",
    "R2_2_06_reproduce_baseline_model_b.R",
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
    "legacy_baseline_interaction_usage",
    "stored frozen baseline interaction columns are used directly",
    "stored frozen baseline interaction columns are used directly",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "legacy_baseline_interactions_recomputed",
    "FALSE",
    "FALSE",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "b2_lower_order_mapping",
    paste0(
      BASELINE_EXPOSURE_X_GPT,
      " -> ",
      AUTHORITATIVE_EXPOSURE_X_GPT
    ),
    paste0(
      BASELINE_EXPOSURE_X_GPT,
      " -> ",
      AUTHORITATIVE_EXPOSURE_X_GPT
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "reference_filename_rule",
    "explicit named paths only; no globbing; no DK/wild substitution",
    "explicit named paths only; no globbing; no DK/wild substitution",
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
    "FALSE",
    "FALSE",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "fuel_estimation_permission",
    "allowed only after every R2_2_06 A/B hard gate passes",
    "all R2_2_06 A/B hard gates passed",
    TRUE
  )
)


# ---- 21. Write verified formal outputs only after all hard gates pass --------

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
    
    term_mapping =
      term_mapping,
    
    all_coefficients =
      current_all,
    
    key_terms =
      current_key,
    
    all_comparison =
      all_comparison,
    
    key_comparison =
      key_comparison,
    
    horizon_comparison =
      horizon_comparison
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
      "term_mapping_output_sha256",
      "verified pre-promotion SHA-256",
      non_audit_hashes[["term_mapping"]],
      TRUE
    ),
    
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
      "all_comparison_output_sha256",
      "verified pre-promotion SHA-256",
      non_audit_hashes[["all_comparison"]],
      TRUE
    ),
    
    make_audit_row(
      "C_successful_bookkeeping",
      "key_comparison_output_sha256",
      "verified pre-promotion SHA-256",
      non_audit_hashes[["key_comparison"]],
      TRUE
    ),
    
    make_audit_row(
      "C_successful_bookkeeping",
      "horizon_comparison_output_sha256",
      "verified pre-promotion SHA-256",
      non_audit_hashes[["horizon_comparison"]],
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


# ---- 22. Final console report ------------------------------------------------

cat(
  "\n============================================================\n",
  "R2_2_06 BASELINE MODEL B NUMERICAL REPRODUCTION PASSED\n",
  "============================================================\n\n",
  sep = ""
)


cat(
  "Frozen R2.2 input:\n",
  normalizePath(
    panel_file,
    winslash = "/",
    mustWork = TRUE
  ),
  "\n",
  
  "Input SHA-256: ",
  observed_panel_sha256,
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
    current_all
  ),
  " / ",
  EXPECTED_ALL_COEFFICIENT_ROWS,
  "\n",
  
  "Key-term rows: ",
  nrow(
    current_key
  ),
  " / ",
  EXPECTED_KEY_TERM_ROWS,
  "\n\n",
  
  sep = ""
)


cat(
  "===== FULL 130-ROW REPRODUCTION MAX ABSOLUTE DIFFERENCES =====\n",
  
  "estimate:   ",
  format_number(
    all_metrics$max_estimate_abs_difference
  ),
  "   tolerance=",
  format_number(
    ESTIMATE_TOLERANCE
  ),
  "\n",
  
  "std_error:  ",
  format_number(
    all_metrics$max_std_error_abs_difference
  ),
  "   tolerance=",
  format_number(
    STD_ERROR_TOLERANCE
  ),
  "\n",
  
  "conf_low:   ",
  format_number(
    all_metrics$max_conf_low_abs_difference
  ),
  "   tolerance=",
  format_number(
    CI_TOLERANCE
  ),
  "\n",
  
  "conf_high:  ",
  format_number(
    all_metrics$max_conf_high_abs_difference
  ),
  "   tolerance=",
  format_number(
    CI_TOLERANCE
  ),
  "\n",
  
  "p_value:    ",
  format_number(
    all_metrics$max_p_value_abs_difference
  ),
  "   tolerance=",
  format_number(
    P_VALUE_TOLERANCE
  ),
  "\n\n",
  
  sep = ""
)


cat(
  "===== 52-ROW KEY-TERM REPRODUCTION MAX ABSOLUTE DIFFERENCES =====\n",
  
  "estimate:   ",
  format_number(
    key_metrics$max_estimate_abs_difference
  ),
  "\n",
  
  "std_error:  ",
  format_number(
    key_metrics$max_std_error_abs_difference
  ),
  "\n",
  
  "conf_low:   ",
  format_number(
    key_metrics$max_conf_low_abs_difference
  ),
  "\n",
  
  "conf_high:  ",
  format_number(
    key_metrics$max_conf_high_abs_difference
  ),
  "\n",
  
  "p_value:    ",
  format_number(
    key_metrics$max_p_value_abs_difference
  ),
  "\n\n",
  
  sep = ""
)


cat(
  "===== LP-RESPONSE HORIZON EXTREMA REPRODUCTION =====\n",
  
  "min_lp_response max abs difference: ",
  format_number(
    max_min_lp_response_difference
  ),
  "   tolerance=",
  format_number(
    ESTIMATE_TOLERANCE
  ),
  "\n",
  
  "max_lp_response max abs difference: ",
  format_number(
    max_max_lp_response_difference
  ),
  "   tolerance=",
  format_number(
    ESTIMATE_TOLERANCE
  ),
  "\n\n",
  
  sep = ""
)


cat(
  "===== HORIZON SAMPLE COMPARISON =====\n"
)


print(
  as.data.frame(
    horizon_comparison |>
      dplyr::select(
        horizon,
        current_n_obs_lp_data,
        reference_n_obs_lp_data,
        current_n_obs_model_b1,
        reference_n_obs_model_b1,
        current_n_obs_model_b2,
        reference_n_obs_model_b2,
        current_n_countries,
        reference_n_countries,
        current_n_months,
        reference_n_months,
        current_first_date,
        reference_first_date,
        current_last_date,
        reference_last_date,
        min_lp_response_abs_difference,
        max_lp_response_abs_difference,
        exact_reference_sample_metadata
      )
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
  "Substantive A/B audit passed: ",
  substantive_gate_passed,
  "\n",
  
  "Fuel coefficients estimated: FALSE\n",
  
  "R2.2 fuel estimation permission: UNLOCKED only because every R2_2_06 hard gate passed.\n",
  
  sep = ""
)


cat(
  "\n===== FULL AUDIT =====\n"
)


print(
  formal_outputs$audit,
  n = Inf,
  width = 160
)


cat(
  "\nR2_2_06 completed successfully.\n",
  "The authoritative Model B full 130-row reported coefficient table was numerically reproduced.\n",
  "The authoritative 52-row key-term table was numerically reproduced.\n",
  "B1 and B2 horizon sample metadata match the authoritative reference exactly.\n",
  "The authoritative horizon LP-response min/max diagnostics were reproduced within the pre-frozen tolerance.\n",
  "CSV ordinary-double tokens were serialized with exact 17-significant-digit identity and restored with base::as.double().\n",
  "The frozen 32-epsilon serialization tolerance was not changed.\n",
  "Stored legacy baseline interaction columns were used directly.\n",
  "No fuel B1/B2 coefficient was estimated in this script.\n",
  sep = ""
)