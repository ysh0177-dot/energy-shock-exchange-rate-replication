# ============================================================
# R2_2_04_standardize_fuel_trade_exposure.R
#
# Purpose:
#   Standardize the frozen R2.2 WDI fuel-trade exposure on the
#   frozen original Model B h=0 support.
#
# Frozen input:
#   <package_root>/data/clean_data/panel_fuel_trade_exposure_merged.csv
#
# Frozen input SHA-256:
#   14c8b81bcea6852825351ab7cc626e1904b89b4f9deff43353780707a0817aec
#
# New standardized variable:
#   fuel_trade_exposure_lag1y_z
#
# IMPORTANT:
#   "lag1y" records the already-completed annual y -> y+1
#   mapping. This script MUST NOT apply lag(..., 12) again.
#
# Standardization contract:
#   - support = frozen model_ready_main == 1;
#   - support must contain exactly 5,520 country-month rows;
#   - support must equal 2001-01 through 2023-12;
#   - pooled mean across all 5,520 country-month observations;
#   - pooled stats::sd() sample standard deviation (n - 1);
#   - one mean / one SD only;
#   - same scale later used for h = 0:12;
#   - no country-specific standardization;
#   - no winsorization / trimming / outlier deletion;
#   - no interpolation / LOCF / extrapolation / zero filling;
#   - raw fuel_trade_exposure_pct_gdp remains unchanged;
#   - all existing input-panel columns remain unchanged;
#   - no existing standardized variable is recomputed;
#   - no interaction is constructed;
#   - no regression is run.
#
# ------------------------------------------------------------
# Important annual-vs-monthly SD audit
# ------------------------------------------------------------
#
# R2_2_02 maps each annual country-year value to 12 months.
# Therefore the pooled monthly sample SD is mechanically almost
# identical to the pooled annual country-year sample SD.
#
# With:
#   annual N  = 460
#   monthly N = 5,520
#   repeats   = 12
#
# the structural relationship is:
#
#   s_monthly / s_annual
#     = sqrt(12 * (460 - 1) / (5520 - 1))
#
#     ≈ 0.999
#
# Therefore an annual pooled SD around 7.64 and a monthly pooled
# SD around 7.63 are EXPECTED to be numerically very similar.
#
# This script records BOTH values and the replication identity.
# The annual SD is an audit/reference statistic only.
# It is NEVER used to construct the z-score.
#
# Outputs:
#   1. data/clean_data/panel_fuel_trade_exposure_standardized.csv
#   2. results/tables/fuel_trade_exposure_standardization_parameters.csv
#   3. results/tables/fuel_trade_exposure_standardization_audit.csv
#
# All outputs are written under temporary names, verified, then
# promoted together.
# ============================================================


# ------------------------------------------------------------
# 0. Global settings
# ------------------------------------------------------------

options(
  width = 160,
  stringsAsFactors = FALSE
)

required_packages <- c(
  "readr",
  "dplyr",
  "digest",
  "tibble"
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
      paste(missing_packages, collapse = ", ")
    ),
    call. = FALSE
  )
}


# ------------------------------------------------------------
# 1. Frozen constants
# ------------------------------------------------------------

EXPECTED_MERGED_SHA256 <- paste0(
  "14c8b81bcea6852825351ab7cc626e190",
  "4b89b4f9deff43353780707a0817aec"
)

EXPECTED_TOTAL_ROWS <- 6220L
EXPECTED_SUPPORT_ROWS <- 5520L
EXPECTED_OUTSIDE_ROWS <- 700L

EXPECTED_ANNUAL_COUNTRY_YEARS <- 460L
EXPECTED_MONTHS_PER_ANNUAL_VALUE <- 12L

MODEL_START_DATE <- as.Date("2001-01-01")
MODEL_END_DATE   <- as.Date("2023-12-01")

RAW_EXPOSURE <- "fuel_trade_exposure_pct_gdp"
STANDARDIZED_EXPOSURE <- "fuel_trade_exposure_lag1y_z"

EXPECTED_REQUIRED_COLUMNS <- c(
  "iso3",
  "date",
  "model_ready_main",
  "source_year",
  RAW_EXPOSURE
)

DOUBLE_SERIALIZATION_REL_TOL <-
  32 * .Machine$double.eps

Z_MOMENT_ABS_TOL <- 1e-12

STRUCTURE_ABS_TOL <- 1e-12

EXPECTED_MONTHLY_TO_ANNUAL_SD_RATIO <- sqrt(
  EXPECTED_MONTHS_PER_ANNUAL_VALUE *
    (EXPECTED_ANNUAL_COUNTRY_YEARS - 1) /
    (EXPECTED_SUPPORT_ROWS - 1)
)

OUTPUT_OVERWRITE_RULE <- paste0(
  "The script may replace only its own named R2_2_04 standardized-panel, ",
  "standardization-parameters, and standardization-audit outputs. ",
  "The frozen R2_2_03 merged input is never overwritten."
)

STANDARDIZATION_CONTRACT_NOTE <- paste0(
  "fuel_trade_exposure_lag1y_z is constructed once using the pooled mean ",
  "and stats::sd() sample standard deviation of fuel_trade_exposure_pct_gdp ",
  "over the frozen model_ready_main == 1 support of 5,520 country-months. ",
  "No country-specific scaling, winsorization, trimming, interpolation, ",
  "LOCF, extrapolation, zero filling, or additional 12-month lag is applied."
)

LAG_MAPPING_NOTE <- paste0(
  "The suffix lag1y records the already-completed annual y -> y+1 monthly ",
  "mapping from R2_2_02. No lag(..., 12) operation is performed in R2_2_04."
)

ANNUAL_SD_NOTE <- paste0(
  "The pooled annual country-year sample SD is computed only as an audit ",
  "reference. Because each annual value is copied to 12 months, the pooled ",
  "monthly sample SD is mechanically approximately 0.999 times the annual ",
  "sample SD. Numerical similarity therefore does not imply that the annual ",
  "SD was used for standardization."
)

FORMULA_CHECK_NOTE <- paste0(
  "Several B-class checks are construction or algebraic self-consistency ",
  "checks rather than independent evidence. support_z_formula_exact ",
  "re-expresses the same frozen pooled-mean/pooled-SD transformation after ",
  "vector assignment and column insertion. Likewise, once the A-class checks ",
  "establish 460 country-year groups, exactly 12 monthly replications per ",
  "group, and a constant exposure value within each iso3-source_year group, ",
  "monthly_mean_matches_annual_replication_reference and ",
  "monthly_to_annual_sd_ratio_matches_replication_identity are algebraic ",
  "implications of that replication structure; they verify numerical ",
  "implementation against the analytic identities rather than provide ",
  "additional independent data evidence. The z-score moment checks and CSV ",
  "serialization read-back provide separate downstream consistency checks."
)

SERIALIZATION_NOTE <- paste0(
  "CSV outputs are newly serialized by readr::write_csv(na = \"\"). ",
  "Existing columns must remain exactly unchanged in memory. During CSV ",
  "read-back, class/type/missingness/order remain exact requirements, while ",
  "finite ordinary double values may differ only within 32 * ",
  ".Machine$double.eps = ",
  format(
    DOUBLE_SERIALIZATION_REL_TOL,
    scientific = TRUE,
    digits = 17
  ),
  " in relative terms."
)


# ------------------------------------------------------------
# 2. Helper functions
# ------------------------------------------------------------

sha256_file <- function(path) {
  
  if (!file.exists(path)) {
    stop(
      paste0("File does not exist: ", path),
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


make_audit_row <- function(
    audit_class,
    check_id,
    expected,
    observed,
    passed) {
  
  tibble::tibble(
    audit_class = as.character(audit_class),
    check_id = as.character(check_id),
    expected = as.character(expected),
    observed = as.character(observed),
    passed = isTRUE(passed)
  )
}


stop_if_failed <- function(
    audit_tbl,
    stage_label) {
  
  failed <- audit_tbl |>
    dplyr::filter(!passed)
  
  if (nrow(failed) > 0L) {
    
    cat(
      "\n",
      paste(rep("=", 60), collapse = ""),
      "\n",
      stage_label,
      " FAILED\n",
      paste(rep("=", 60), collapse = ""),
      "\n\n",
      sep = ""
    )
    
    print(
      failed,
      n = Inf,
      width = 160
    )
    
    stop(
      paste0(
        stage_label,
        " failed. No further action taken."
      ),
      call. = FALSE
    )
  }
  
  invisible(TRUE)
}


# ------------------------------------------------------------
# Exact comparison helper
#
# Used for in-memory preservation and audit-table read-back.
# ------------------------------------------------------------

columns_equal_zero_tolerance <- function(
    x,
    y) {
  
  if (!identical(names(x), names(y))) {
    return(FALSE)
  }
  
  if (nrow(x) != nrow(y)) {
    return(FALSE)
  }
  
  checks <- vapply(
    names(x),
    function(nm) {
      
      isTRUE(
        all.equal(
          x[[nm]],
          y[[nm]],
          tolerance = 0,
          check.attributes = FALSE
        )
      )
    },
    FUN.VALUE = logical(1)
  )
  
  all(checks)
}


# ------------------------------------------------------------
# Serialization-aware single-column comparison
# ------------------------------------------------------------

compare_serialized_column <- function(
    original,
    readback,
    rel_tol = DOUBLE_SERIALIZATION_REL_TOL) {
  
  class_same <- identical(
    class(original),
    class(readback)
  )
  
  type_same <- identical(
    typeof(original),
    typeof(readback)
  )
  
  missingness_same <- identical(
    is.na(original),
    is.na(readback)
  )
  
  if (
    !class_same ||
    !type_same ||
    !missingness_same
  ) {
    
    return(
      list(
        passed = FALSE,
        class_same = class_same,
        type_same = type_same,
        missingness_same = missingness_same,
        zero_tolerance_mismatch_cells = NA_integer_,
        max_relative_error = Inf
      )
    )
  }
  
  
  ordinary_double <- (
    typeof(original) == "double" &&
      !inherits(original, "Date")
  )
  
  
  # ----------------------------------------------------------
  # Non-double / Date: exact round-trip
  # ----------------------------------------------------------
  
  if (!ordinary_double) {
    
    exact_equal <- isTRUE(
      all.equal(
        original,
        readback,
        tolerance = 0,
        check.attributes = FALSE
      )
    )
    
    return(
      list(
        passed = exact_equal,
        class_same = class_same,
        type_same = type_same,
        missingness_same = missingness_same,
        zero_tolerance_mismatch_cells =
          if (exact_equal) 0L else NA_integer_,
        max_relative_error =
          if (exact_equal) 0 else Inf
      )
    )
  }
  
  
  # ----------------------------------------------------------
  # Ordinary double: NaN pattern exact
  # ----------------------------------------------------------
  
  nan_same <- identical(
    is.nan(original),
    is.nan(readback)
  )
  
  if (!nan_same) {
    
    return(
      list(
        passed = FALSE,
        class_same = class_same,
        type_same = type_same,
        missingness_same = missingness_same,
        zero_tolerance_mismatch_cells = NA_integer_,
        max_relative_error = Inf
      )
    )
  }
  
  
  usable <- (
    !is.na(original) &
      !is.na(readback)
  )
  
  if (!any(usable)) {
    
    return(
      list(
        passed = TRUE,
        class_same = class_same,
        type_same = type_same,
        missingness_same = missingness_same,
        zero_tolerance_mismatch_cells = 0L,
        max_relative_error = 0
      )
    )
  }
  
  
  x <- original[usable]
  y <- readback[usable]
  
  finite_pattern_same <- identical(
    is.finite(x),
    is.finite(y)
  )
  
  if (!finite_pattern_same) {
    
    return(
      list(
        passed = FALSE,
        class_same = class_same,
        type_same = type_same,
        missingness_same = missingness_same,
        zero_tolerance_mismatch_cells = NA_integer_,
        max_relative_error = Inf
      )
    )
  }
  
  
  nonfinite <- !is.finite(x)
  
  if (any(nonfinite)) {
    
    nonfinite_equal <- all(
      x[nonfinite] ==
        y[nonfinite]
    )
    
    if (!nonfinite_equal) {
      
      return(
        list(
          passed = FALSE,
          class_same = class_same,
          type_same = type_same,
          missingness_same = missingness_same,
          zero_tolerance_mismatch_cells = NA_integer_,
          max_relative_error = Inf
        )
      )
    }
  }
  
  
  finite <- is.finite(x)
  
  if (!any(finite)) {
    
    return(
      list(
        passed = TRUE,
        class_same = class_same,
        type_same = type_same,
        missingness_same = missingness_same,
        zero_tolerance_mismatch_cells = 0L,
        max_relative_error = 0
      )
    )
  }
  
  
  x_fin <- x[finite]
  y_fin <- y[finite]
  
  absolute_difference <- abs(
    x_fin - y_fin
  )
  
  scale_value <- pmax(
    abs(x_fin),
    abs(y_fin)
  )
  
  relative_error <- numeric(
    length(x_fin)
  )
  
  zero_scale <- (
    scale_value == 0
  )
  
  relative_error[zero_scale] <- ifelse(
    absolute_difference[zero_scale] == 0,
    0,
    Inf
  )
  
  relative_error[!zero_scale] <- (
    absolute_difference[!zero_scale] /
      scale_value[!zero_scale]
  )
  
  max_relative_error <- max(
    relative_error
  )
  
  zero_tolerance_mismatch_cells <- sum(
    x_fin != y_fin
  )
  
  list(
    passed = (
      is.finite(max_relative_error) &&
        max_relative_error <= rel_tol
    ),
    class_same = class_same,
    type_same = type_same,
    missingness_same = missingness_same,
    zero_tolerance_mismatch_cells =
      zero_tolerance_mismatch_cells,
    max_relative_error =
      max_relative_error
  )
}


# ------------------------------------------------------------
# Serialization-aware data-frame comparison
# ------------------------------------------------------------

compare_serialized_data_frames <- function(
    original,
    readback,
    rel_tol = DOUBLE_SERIALIZATION_REL_TOL) {
  
  if (
    !identical(names(original), names(readback)) ||
    nrow(original) != nrow(readback)
  ) {
    
    return(
      list(
        passed = FALSE,
        detail = tibble::tibble(),
        zero_tolerance_mismatch_cells = NA_integer_,
        zero_tolerance_mismatch_columns = NA_character_,
        max_relative_error = Inf,
        class_type_missingness_preserved = FALSE
      )
    )
  }
  
  
  detail <- dplyr::bind_rows(
    lapply(
      names(original),
      function(nm) {
        
        result <- compare_serialized_column(
          original = original[[nm]],
          readback = readback[[nm]],
          rel_tol = rel_tol
        )
        
        tibble::tibble(
          column = nm,
          
          original_class = paste(
            class(original[[nm]]),
            collapse = "/"
          ),
          
          readback_class = paste(
            class(readback[[nm]]),
            collapse = "/"
          ),
          
          original_type =
            typeof(original[[nm]]),
          
          readback_type =
            typeof(readback[[nm]]),
          
          class_same =
            result$class_same,
          
          type_same =
            result$type_same,
          
          missingness_same =
            result$missingness_same,
          
          passed =
            result$passed,
          
          zero_tolerance_mismatch_cells =
            result$zero_tolerance_mismatch_cells,
          
          max_relative_error =
            result$max_relative_error
        )
      }
    )
  )
  
  
  mismatch_columns <- detail$column[
    !is.na(
      detail$zero_tolerance_mismatch_cells
    ) &
      detail$zero_tolerance_mismatch_cells > 0L
  ]
  
  
  total_mismatch_cells <- if (
    anyNA(
      detail$zero_tolerance_mismatch_cells
    )
  ) {
    NA_integer_
  } else {
    sum(
      detail$zero_tolerance_mismatch_cells
    )
  }
  
  
  overall_max_relative_error <- if (
    any(
      is.infinite(
        detail$max_relative_error
      )
    )
  ) {
    Inf
  } else {
    max(
      detail$max_relative_error,
      na.rm = TRUE
    )
  }
  
  
  class_type_missingness_preserved <- (
    all(detail$class_same) &&
      all(detail$type_same) &&
      all(detail$missingness_same)
  )
  
  
  list(
    passed = all(detail$passed),
    
    detail = detail,
    
    zero_tolerance_mismatch_cells =
      total_mismatch_cells,
    
    zero_tolerance_mismatch_columns = if (
      length(mismatch_columns) == 0L
    ) {
      "none"
    } else {
      paste(
        mismatch_columns,
        collapse = " | "
      )
    },
    
    max_relative_error =
      overall_max_relative_error,
    
    class_type_missingness_preserved =
      class_type_missingness_preserved
  )
}


# ------------------------------------------------------------
# Promote verified output set
# ------------------------------------------------------------

promote_verified_files <- function(
    temp_paths,
    final_paths,
    expected_hashes) {
  
  if (
    length(temp_paths) != length(final_paths) ||
    length(temp_paths) != length(expected_hashes)
  ) {
    stop(
      "Promotion vectors have inconsistent lengths.",
      call. = FALSE
    )
  }
  
  n_files <- length(temp_paths)
  
  if (!all(file.exists(temp_paths))) {
    stop(
      "At least one temporary output does not exist.",
      call. = FALSE
    )
  }
  
  
  old_exists <- file.exists(
    final_paths
  )
  
  backup_paths <- vapply(
    seq_len(n_files),
    function(i) {
      
      tempfile(
        pattern = paste0(
          ".R2_2_04_backup_",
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
    
    for (i in seq_len(n_files)) {
      
      if (
        promoted[[i]] &&
        file.exists(final_paths[[i]])
      ) {
        
        file.remove(
          final_paths[[i]]
        )
      }
    }
    
    
    restore_errors <- character(0)
    
    for (i in seq_len(n_files)) {
      
      if (
        backed_up[[i]] &&
        file.exists(backup_paths[[i]])
      ) {
        
        ok <- file.rename(
          backup_paths[[i]],
          final_paths[[i]]
        )
        
        if (!ok) {
          
          restore_errors <- c(
            restore_errors,
            paste0(
              "Failed to restore prior output: ",
              final_paths[[i]]
            )
          )
        }
      }
    }
    
    
    if (length(restore_errors) > 0L) {
      
      stop(
        paste(
          restore_errors,
          collapse = "\n"
        ),
        call. = FALSE
      )
    }
    
    invisible(TRUE)
  }
  
  
  # ----------------------------------------------------------
  # Back up existing formal outputs
  # ----------------------------------------------------------
  
  for (i in seq_len(n_files)) {
    
    if (old_exists[[i]]) {
      
      ok <- file.rename(
        final_paths[[i]],
        backup_paths[[i]]
      )
      
      if (!ok) {
        
        if (i > 1L) {
          
          for (j in seq_len(i - 1L)) {
            
            if (
              backed_up[[j]] &&
              file.exists(backup_paths[[j]])
            ) {
              
              file.rename(
                backup_paths[[j]],
                final_paths[[j]]
              )
            }
          }
        }
        
        stop(
          paste0(
            "Could not back up existing formal output:\n",
            final_paths[[i]]
          ),
          call. = FALSE
        )
      }
      
      backed_up[[i]] <- TRUE
    }
  }
  
  
  # ----------------------------------------------------------
  # Promote new outputs
  # ----------------------------------------------------------
  
  for (i in seq_len(n_files)) {
    
    ok <- file.rename(
      temp_paths[[i]],
      final_paths[[i]]
    )
    
    if (!ok) {
      
      restore_previous()
      
      stop(
        paste0(
          "Failed to promote temporary output:\n",
          final_paths[[i]]
        ),
        call. = FALSE
      )
    }
    
    promoted[[i]] <- TRUE
  }
  
  
  # ----------------------------------------------------------
  # Verify promoted hashes
  # ----------------------------------------------------------
  
  observed_hashes <- unname(
    vapply(
      final_paths,
      sha256_file,
      FUN.VALUE = character(1)
    )
  )
  
  expected_hashes <- unname(
    expected_hashes
  )
  
  if (!identical(
    observed_hashes,
    expected_hashes
  )) {
    
    restore_previous()
    
    stop(
      "Formal-output SHA-256 verification failed after promotion.",
      call. = FALSE
    )
  }
  
  
  # ----------------------------------------------------------
  # Successful promotion: remove backups
  # ----------------------------------------------------------
  
  for (i in seq_len(n_files)) {
    
    if (
      backed_up[[i]] &&
      file.exists(backup_paths[[i]])
    ) {
      
      file.remove(
        backup_paths[[i]]
      )
    }
  }
  
  
  observed_hashes
}


# ------------------------------------------------------------
# 3. Locate replication package root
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

script_rel <- "scripts_R/standardize_fuel_trade_exposure.R"

canonical_script <- normalizePath(
  file.path(package_root, script_rel),
  winslash = "/",
  mustWork = TRUE
)

if (!identical(launch_script, canonical_script)) {
  stop("Launch file does not match canonical path.", call. = FALSE)
}

cat(
  "\nResolved package root:\n",
  package_root,
  "\n\n",
  sep = ""
)


# ------------------------------------------------------------
# 4. Frozen paths
# ------------------------------------------------------------

input_file <- file.path(
  package_root,
  "data",
  "clean_data",
  "panel_fuel_trade_exposure_merged.csv"
)

standardized_output_file <- file.path(
  package_root,
  "data",
  "clean_data",
  "panel_fuel_trade_exposure_standardized.csv"
)

parameters_output_file <- file.path(
  package_root,
  "results",
  "tables",
  "fuel_trade_exposure_standardization_parameters.csv"
)

audit_output_file <- file.path(
  package_root,
  "results",
  "tables",
  "fuel_trade_exposure_standardization_audit.csv"
)


# ------------------------------------------------------------
# 5. Path gates
# ------------------------------------------------------------

if (!file.exists(input_file)) {
  
  stop(
    paste0(
      "Frozen R2_2_03 merged input does not exist:\n",
      input_file
    ),
    call. = FALSE
  )
}

for (
  output_dir in unique(
    dirname(
      c(
        standardized_output_file,
        parameters_output_file,
        audit_output_file
      )
    )
  )
) {
  
  if (!dir.exists(output_dir)) {
    
    stop(
      paste0(
        "Required output directory does not exist:\n",
        output_dir
      ),
      call. = FALSE
    )
  }
}


# ------------------------------------------------------------
# 6. Frozen merged-input SHA-256
# ------------------------------------------------------------

input_sha256 <- sha256_file(
  input_file
)


# ------------------------------------------------------------
# 7. Read frozen merged panel
# ------------------------------------------------------------

merged_panel <- readr::read_csv(
  input_file,
  
  col_types = readr::cols(
    .default = readr::col_guess(),
    
    iso3 =
      readr::col_character(),
    
    date =
      readr::col_date(
        format = "%Y-%m-%d"
      ),
    
    model_ready_main =
      readr::col_double(),
    
    source_year =
      readr::col_integer(),
    
    fuel_trade_exposure_pct_gdp =
      readr::col_double()
  ),
  
  lazy = FALSE,
  show_col_types = FALSE,
  progress = FALSE
)

input_problems <- readr::problems(
  merged_panel
)


# ------------------------------------------------------------
# 8. Prepare frozen-support properties
# ------------------------------------------------------------

missing_required_columns <- setdiff(
  EXPECTED_REQUIRED_COLUMNS,
  names(merged_panel)
)

z_already_exists <- (
  STANDARDIZED_EXPOSURE %in%
    names(merged_panel)
)

model_ready_valid <- (
  !anyNA(
    merged_panel$model_ready_main
  ) &&
    all(
      merged_panel$model_ready_main %in%
        c(0, 1)
    )
)

if (model_ready_valid) {
  
  support_flag <- (
    merged_panel$model_ready_main == 1
  )
  
} else {
  
  support_flag <- rep(
    FALSE,
    nrow(merged_panel)
  )
}

date_window_flag <- (
  merged_panel$date >= MODEL_START_DATE &
    merged_panel$date <= MODEL_END_DATE
)

main_key <- paste(
  trimws(
    as.character(
      merged_panel$iso3
    )
  ),
  format(
    merged_panel$date,
    "%Y-%m-%d"
  ),
  sep = "||"
)

# IMPORTANT:
# [[ stays lexically intact.
raw_exposure <- merged_panel[[RAW_EXPOSURE]]

support_raw_missing <- sum(
  is.na(
    raw_exposure[support_flag]
  )
)

outside_raw_nonmissing <- sum(
  !is.na(
    raw_exposure[!support_flag]
  )
)


# ------------------------------------------------------------
# 9. A-class frozen-input audit
# ------------------------------------------------------------

audit_A <- dplyr::bind_rows(
  
  make_audit_row(
    "A_independent_cross_check",
    "merged_input_named_path_exists",
    "TRUE",
    format_bool(
      file.exists(input_file)
    ),
    file.exists(input_file)
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "merged_input_sha256",
    EXPECTED_MERGED_SHA256,
    input_sha256,
    identical(
      input_sha256,
      EXPECTED_MERGED_SHA256
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "input_readr_problems",
    "0",
    as.character(
      nrow(input_problems)
    ),
    nrow(input_problems) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "required_columns_present",
    "TRUE",
    ifelse(
      length(missing_required_columns) == 0L,
      "TRUE",
      paste(
        missing_required_columns,
        collapse = " | "
      )
    ),
    length(missing_required_columns) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "standardized_column_not_preexisting",
    "TRUE",
    format_bool(
      !z_already_exists
    ),
    !z_already_exists
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "input_rows",
    as.character(
      EXPECTED_TOTAL_ROWS
    ),
    as.character(
      nrow(merged_panel)
    ),
    nrow(merged_panel) ==
      EXPECTED_TOTAL_ROWS
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "input_key_unique",
    "TRUE",
    format_bool(
      !anyDuplicated(main_key)
    ),
    !anyDuplicated(main_key)
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "model_ready_main_binary_nonmissing",
    "TRUE",
    format_bool(
      model_ready_valid
    ),
    model_ready_valid
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "h0_support_rows",
    as.character(
      EXPECTED_SUPPORT_ROWS
    ),
    as.character(
      sum(support_flag)
    ),
    sum(support_flag) ==
      EXPECTED_SUPPORT_ROWS
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "outside_support_rows",
    as.character(
      EXPECTED_OUTSIDE_ROWS
    ),
    as.character(
      sum(!support_flag)
    ),
    sum(!support_flag) ==
      EXPECTED_OUTSIDE_ROWS
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "h0_support_equals_frozen_date_window",
    "TRUE",
    format_bool(
      identical(
        as.logical(support_flag),
        as.logical(date_window_flag)
      )
    ),
    identical(
      as.logical(support_flag),
      as.logical(date_window_flag)
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "support_raw_exposure_missing",
    "0",
    as.character(
      support_raw_missing
    ),
    support_raw_missing == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "outside_support_raw_exposure_nonmissing",
    "0",
    as.character(
      outside_raw_nonmissing
    ),
    outside_raw_nonmissing == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "raw_exposure_numeric",
    "TRUE",
    format_bool(
      is.numeric(raw_exposure)
    ),
    is.numeric(raw_exposure)
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "support_raw_exposure_finite",
    "TRUE",
    format_bool(
      all(
        is.finite(
          raw_exposure[support_flag]
        )
      )
    ),
    all(
      is.finite(
        raw_exposure[support_flag]
      )
    )
  )
)

stop_if_failed(
  audit_A,
  "R2.2_04 frozen-input audit"
)


# ------------------------------------------------------------
# 10. Freeze input panel in memory
# ------------------------------------------------------------

original_merged_panel <- merged_panel

original_names <- names(
  original_merged_panel
)

original_ncol <- ncol(
  original_merged_panel
)


# ------------------------------------------------------------
# 11. Build annual replication reference
#
# Audit only.
#
# Each iso3/source_year pair must:
#   - appear exactly 12 times;
#   - contain exactly one raw exposure value.
#
# This produces 460 annual country-year values.
# ------------------------------------------------------------

annual_replication_reference <- merged_panel[
  support_flag,
  c(
    "iso3",
    "source_year",
    RAW_EXPOSURE
  ),
  drop = FALSE
] |>
  dplyr::group_by(
    iso3,
    source_year
  ) |>
  dplyr::summarise(
    n_months = dplyr::n(),
    
    n_distinct_exposure =
      dplyr::n_distinct(
        .data[[RAW_EXPOSURE]]
      ),
    
    annual_exposure =
      dplyr::first(
        .data[[RAW_EXPOSURE]]
      ),
    
    .groups = "drop"
  )

annual_reference_n <- nrow(
  annual_replication_reference
)

annual_each_12_months <- all(
  annual_replication_reference$n_months ==
    EXPECTED_MONTHS_PER_ANNUAL_VALUE
)

annual_constant_within_group <- all(
  annual_replication_reference$n_distinct_exposure == 1L
)

annual_reference_values <-
  annual_replication_reference$annual_exposure

annual_pooled_mean_reference <- mean(
  annual_reference_values
)

annual_pooled_sample_sd_reference <- stats::sd(
  annual_reference_values
)


# ------------------------------------------------------------
# 12. Compute ACTUAL monthly pooled standardization parameters
#
# These values, and ONLY these values, construct the z-score.
# ------------------------------------------------------------

support_values <- raw_exposure[
  support_flag
]

support_n <- length(
  support_values
)

pooled_mean <- mean(
  support_values
)

pooled_sample_sd <- stats::sd(
  support_values
)


# ------------------------------------------------------------
# 13. Annual/monthly structural relationship
# ------------------------------------------------------------

observed_monthly_to_annual_sd_ratio <- (
  pooled_sample_sd /
    annual_pooled_sample_sd_reference
)

monthly_annual_mean_difference <- (
  pooled_mean -
    annual_pooled_mean_reference
)

sd_ratio_difference <- (
  observed_monthly_to_annual_sd_ratio -
    EXPECTED_MONTHLY_TO_ANNUAL_SD_RATIO
)


# ------------------------------------------------------------
# 14. Parameter and replication gates
# ------------------------------------------------------------

audit_parameters_pre <- dplyr::bind_rows(
  
  make_audit_row(
    "A_independent_cross_check",
    "annual_country_year_reference_rows",
    as.character(
      EXPECTED_ANNUAL_COUNTRY_YEARS
    ),
    as.character(
      annual_reference_n
    ),
    annual_reference_n ==
      EXPECTED_ANNUAL_COUNTRY_YEARS
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "each_annual_value_replicated_12_months",
    "TRUE",
    format_bool(
      annual_each_12_months
    ),
    annual_each_12_months
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "raw_exposure_constant_within_iso3_source_year",
    "TRUE",
    format_bool(
      annual_constant_within_group
    ),
    annual_constant_within_group
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "standardization_support_n",
    as.character(
      EXPECTED_SUPPORT_ROWS
    ),
    as.character(
      support_n
    ),
    support_n ==
      EXPECTED_SUPPORT_ROWS
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "pooled_mean_finite",
    "TRUE",
    format_bool(
      is.finite(pooled_mean)
    ),
    is.finite(pooled_mean)
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "pooled_sample_sd_finite_positive",
    "TRUE",
    format_bool(
      is.finite(pooled_sample_sd) &&
        pooled_sample_sd > 0
    ),
    is.finite(pooled_sample_sd) &&
      pooled_sample_sd > 0
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "annual_reference_sample_sd_finite_positive",
    "TRUE",
    format_bool(
      is.finite(
        annual_pooled_sample_sd_reference
      ) &&
        annual_pooled_sample_sd_reference > 0
    ),
    is.finite(
      annual_pooled_sample_sd_reference
    ) &&
      annual_pooled_sample_sd_reference > 0
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "monthly_mean_matches_annual_replication_reference",
    paste0(
      "abs(difference) <= ",
      format(
        STRUCTURE_ABS_TOL,
        scientific = TRUE,
        digits = 17
      )
    ),
    format(
      monthly_annual_mean_difference,
      scientific = TRUE,
      digits = 17
    ),
    abs(
      monthly_annual_mean_difference
    ) <= STRUCTURE_ABS_TOL
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "monthly_to_annual_sd_ratio_matches_replication_identity",
    paste0(
      "expected ratio = ",
      format(
        EXPECTED_MONTHLY_TO_ANNUAL_SD_RATIO,
        scientific = TRUE,
        digits = 17
      )
    ),
    format(
      observed_monthly_to_annual_sd_ratio,
      scientific = TRUE,
      digits = 17
    ),
    abs(
      sd_ratio_difference
    ) <= STRUCTURE_ABS_TOL
  )
)

audit_A <- dplyr::bind_rows(
  audit_A,
  audit_parameters_pre |>
    dplyr::filter(
      audit_class ==
        "A_independent_cross_check"
    )
)

audit_B <- audit_parameters_pre |>
  dplyr::filter(
    audit_class ==
      "B_construction_self_consistency"
  )

stop_if_failed(
  audit_parameters_pre,
  "R2.2_04 parameter/replication audit"
)


# ------------------------------------------------------------
# 15. Construct standardized variable
#
# IMPORTANT:
#   Only pooled_mean and pooled_sample_sd from the 5,520
#   MONTHLY support observations are used here.
#
# Annual reference statistics do not enter this expression.
# ------------------------------------------------------------

z_vector <- rep(
  NA_real_,
  nrow(merged_panel)
)

z_vector[support_flag] <- (
  raw_exposure[support_flag] -
    pooled_mean
) /
  pooled_sample_sd


# No mutate data-mask ambiguity; use the frozen column-name constant.
standardized_panel <- merged_panel

standardized_panel[[STANDARDIZED_EXPOSURE]] <-
  z_vector


# ------------------------------------------------------------
# 16. In-memory post-standardization diagnostics
# ------------------------------------------------------------

z_support <-
  standardized_panel[[STANDARDIZED_EXPOSURE]][
    support_flag
  ]

z_outside <-
  standardized_panel[[STANDARDIZED_EXPOSURE]][
    !support_flag
  ]

z_support_missing <- sum(
  is.na(z_support)
)

z_outside_nonmissing <- sum(
  !is.na(z_outside)
)

z_pooled_mean <- mean(
  z_support
)

z_sample_sd <- stats::sd(
  z_support
)


# Construction self-consistency only.
z_formula_reference <- (
  support_values -
    pooled_mean
) /
  pooled_sample_sd

z_formula_exact <- isTRUE(
  all.equal(
    z_support,
    z_formula_reference,
    tolerance = 0,
    check.attributes = FALSE
  )
)


# ------------------------------------------------------------
# All pre-existing columns exact in memory
# ------------------------------------------------------------

input_columns_after_standardization <-
  standardized_panel[
    ,
    original_names,
    drop = FALSE
  ]

existing_columns_unchanged_in_memory <-
  columns_equal_zero_tolerance(
    input_columns_after_standardization,
    original_merged_panel
  )

appended_columns <- names(
  standardized_panel
)[
  seq.int(
    original_ncol + 1L,
    ncol(standardized_panel)
  )
]


# ------------------------------------------------------------
# 17. B-class construction audit
# ------------------------------------------------------------

audit_B_construction <- dplyr::bind_rows(
  
  make_audit_row(
    "B_construction_self_consistency",
    "rows_after_standardization",
    as.character(
      EXPECTED_TOTAL_ROWS
    ),
    as.character(
      nrow(standardized_panel)
    ),
    nrow(standardized_panel) ==
      EXPECTED_TOTAL_ROWS
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "column_count_after_standardization",
    as.character(
      original_ncol + 1L
    ),
    as.character(
      ncol(standardized_panel)
    ),
    ncol(standardized_panel) ==
      original_ncol + 1L
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "only_standardized_column_appended",
    STANDARDIZED_EXPOSURE,
    paste(
      appended_columns,
      collapse = " | "
    ),
    identical(
      appended_columns,
      STANDARDIZED_EXPOSURE
    )
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "all_input_columns_exactly_unchanged_in_memory",
    "TRUE",
    format_bool(
      existing_columns_unchanged_in_memory
    ),
    existing_columns_unchanged_in_memory
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "support_z_missing",
    "0",
    as.character(
      z_support_missing
    ),
    z_support_missing == 0L
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "outside_support_z_nonmissing",
    "0",
    as.character(
      z_outside_nonmissing
    ),
    z_outside_nonmissing == 0L
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "support_z_formula_exact",
    "TRUE",
    format_bool(
      z_formula_exact
    ),
    z_formula_exact
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "support_z_mean_approximately_zero",
    paste0(
      "abs(mean) <= ",
      format(
        Z_MOMENT_ABS_TOL,
        scientific = TRUE,
        digits = 17
      )
    ),
    format(
      z_pooled_mean,
      scientific = TRUE,
      digits = 17
    ),
    abs(
      z_pooled_mean
    ) <= Z_MOMENT_ABS_TOL
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "support_z_sample_sd_approximately_one",
    paste0(
      "abs(sd - 1) <= ",
      format(
        Z_MOMENT_ABS_TOL,
        scientific = TRUE,
        digits = 17
      )
    ),
    format(
      z_sample_sd,
      scientific = TRUE,
      digits = 17
    ),
    abs(
      z_sample_sd - 1
    ) <= Z_MOMENT_ABS_TOL
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "raw_exposure_support_missing_after_standardization",
    "0",
    as.character(
      sum(
        is.na(
          standardized_panel[[RAW_EXPOSURE]][
            support_flag
          ]
        )
      )
    ),
    sum(
      is.na(
        standardized_panel[[RAW_EXPOSURE]][
          support_flag
        ]
      )
    ) == 0L
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "raw_exposure_outside_support_nonmissing_after_standardization",
    "0",
    as.character(
      sum(
        !is.na(
          standardized_panel[[RAW_EXPOSURE]][
            !support_flag
          ]
        )
      )
    ),
    sum(
      !is.na(
        standardized_panel[[RAW_EXPOSURE]][
          !support_flag
        ]
      )
    ) == 0L
  )
)

audit_B <- dplyr::bind_rows(
  audit_B,
  audit_B_construction
)

stop_if_failed(
  audit_B_construction,
  "R2.2_04 construction audit"
)


# ------------------------------------------------------------
# 18. Standardization-parameters table
#
# source_panel_sha256 is intentionally included so this table
# can stand alone as a provenance artifact.
# ------------------------------------------------------------

parameters_output <- tibble::tibble(
  
  source_panel_sha256 =
    input_sha256,
  
  raw_variable =
    RAW_EXPOSURE,
  
  standardized_variable =
    STANDARDIZED_EXPOSURE,
  
  support_definition =
    "model_ready_main == 1",
  
  support_start =
    as.character(MODEL_START_DATE),
  
  support_end =
    as.character(MODEL_END_DATE),
  
  n_support_monthly =
    as.integer(support_n),
  
  n_annual_country_year_reference =
    as.integer(annual_reference_n),
  
  months_per_annual_value =
    as.integer(
      EXPECTED_MONTHS_PER_ANNUAL_VALUE
    ),
  
  pooled_monthly_mean =
    pooled_mean,
  
  pooled_monthly_sample_sd =
    pooled_sample_sd,
  
  annual_pooled_mean_reference =
    annual_pooled_mean_reference,
  
  annual_pooled_sample_sd_reference =
    annual_pooled_sample_sd_reference,
  
  expected_monthly_to_annual_sd_ratio =
    EXPECTED_MONTHLY_TO_ANNUAL_SD_RATIO,
  
  observed_monthly_to_annual_sd_ratio =
    observed_monthly_to_annual_sd_ratio,
  
  sd_definition =
    "stats::sd(); sample standard deviation; denominator n - 1",
  
  standardization_scope =
    "pooled across all 5,520 country-month observations",
  
  mapping_rule =
    "source year y mapped to calendar year y+1; no additional 12-month lag",
  
  annual_reference_sd_used_for_standardization =
    FALSE,
  
  winsorized =
    FALSE,
  
  trimmed =
    FALSE,
  
  country_specific_standardization =
    FALSE,
  
  imputed =
    FALSE
)


# ------------------------------------------------------------
# 19. C-class interpretation / bookkeeping
# ------------------------------------------------------------

audit_C <- dplyr::bind_rows(
  
  make_audit_row(
    "C_successful_bookkeeping",
    "standardization_contract",
    STANDARDIZATION_CONTRACT_NOTE,
    STANDARDIZATION_CONTRACT_NOTE,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "lag_mapping_contract",
    LAG_MAPPING_NOTE,
    LAG_MAPPING_NOTE,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "annual_sd_similarity_interpretation",
    ANNUAL_SD_NOTE,
    ANNUAL_SD_NOTE,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "support_z_formula_exact_interpretation",
    FORMULA_CHECK_NOTE,
    FORMULA_CHECK_NOTE,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "serialization_contract",
    SERIALIZATION_NOTE,
    SERIALIZATION_NOTE,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "output_overwrite_rule",
    OUTPUT_OVERWRITE_RULE,
    OUTPUT_OVERWRITE_RULE,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "existing_standardized_variables_recomputed",
    "FALSE",
    "FALSE",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "interaction_terms_constructed",
    "FALSE",
    "FALSE",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "regressions_run",
    "FALSE",
    "FALSE",
    TRUE
  )
)


# ------------------------------------------------------------
# 20. Temporary output paths
# ------------------------------------------------------------

standardized_temp_file <- tempfile(
  pattern = "R2_2_04_standardized_pending_",
  tmpdir = dirname(
    standardized_output_file
  ),
  fileext = ".csv"
)

parameters_temp_file <- tempfile(
  pattern = "R2_2_04_parameters_pending_",
  tmpdir = dirname(
    parameters_output_file
  ),
  fileext = ".csv"
)

audit_temp_file <- tempfile(
  pattern = "R2_2_04_audit_pending_",
  tmpdir = dirname(
    audit_output_file
  ),
  fileext = ".csv"
)

on.exit(
  {
    
    for (
      temp_file in c(
        standardized_temp_file,
        parameters_temp_file,
        audit_temp_file
      )
    ) {
      
      if (file.exists(temp_file)) {
        file.remove(temp_file)
      }
    }
  },
  add = TRUE
)


# ------------------------------------------------------------
# 21. Write temporary standardized panel
# ------------------------------------------------------------

readr::write_csv(
  standardized_panel,
  standardized_temp_file,
  na = ""
)

if (!file.exists(standardized_temp_file)) {
  
  stop(
    "Temporary standardized panel was not created.",
    call. = FALSE
  )
}

standardized_temp_sha256 <- sha256_file(
  standardized_temp_file
)


# ------------------------------------------------------------
# 22. Read-back standardized panel
# ------------------------------------------------------------

standardized_readback <- readr::read_csv(
  standardized_temp_file,
  
  col_types = readr::cols(
    .default = readr::col_guess(),
    
    iso3 =
      readr::col_character(),
    
    date =
      readr::col_date(
        format = "%Y-%m-%d"
      ),
    
    model_ready_main =
      readr::col_double(),
    
    source_year =
      readr::col_integer(),
    
    fuel_trade_exposure_pct_gdp =
      readr::col_double(),
    
    fuel_trade_exposure_lag1y_z =
      readr::col_double()
  ),
  
  lazy = FALSE,
  show_col_types = FALSE,
  progress = FALSE
)

standardized_readback_problems <-
  readr::problems(
    standardized_readback
  )


readback_existing_columns <-
  standardized_readback[
    ,
    original_names,
    drop = FALSE
  ]

existing_serialization_check <-
  compare_serialized_data_frames(
    original = original_merged_panel,
    readback = readback_existing_columns,
    rel_tol =
      DOUBLE_SERIALIZATION_REL_TOL
  )


# New z-column serialization check.
z_serialization_check <-
  compare_serialized_column(
    original =
      standardized_panel[[STANDARDIZED_EXPOSURE]],
    readback =
      standardized_readback[[STANDARDIZED_EXPOSURE]],
    rel_tol =
      DOUBLE_SERIALIZATION_REL_TOL
  )


readback_support_flag <- (
  standardized_readback$model_ready_main == 1
)

readback_z_support <-
  standardized_readback[[STANDARDIZED_EXPOSURE]][
    readback_support_flag
  ]

readback_z_outside <-
  standardized_readback[[STANDARDIZED_EXPOSURE]][
    !readback_support_flag
  ]


# ------------------------------------------------------------
# 23. B-class standardized-panel read-back audit
# ------------------------------------------------------------

audit_B_readback <- dplyr::bind_rows(
  
  make_audit_row(
    "B_construction_self_consistency",
    "standardized_readback_problems",
    "0",
    as.character(
      nrow(
        standardized_readback_problems
      )
    ),
    nrow(
      standardized_readback_problems
    ) == 0L
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "standardized_readback_rows",
    as.character(
      EXPECTED_TOTAL_ROWS
    ),
    as.character(
      nrow(
        standardized_readback
      )
    ),
    nrow(
      standardized_readback
    ) == EXPECTED_TOTAL_ROWS
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "standardized_readback_column_order",
    paste(
      names(standardized_panel),
      collapse = " | "
    ),
    paste(
      names(standardized_readback),
      collapse = " | "
    ),
    identical(
      names(standardized_panel),
      names(standardized_readback)
    )
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "existing_input_columns_serialization_safe",
    "TRUE",
    format_bool(
      existing_serialization_check$passed
    ),
    existing_serialization_check$passed
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "existing_input_class_type_missingness_preserved",
    "TRUE",
    format_bool(
      existing_serialization_check$
        class_type_missingness_preserved
    ),
    existing_serialization_check$
      class_type_missingness_preserved
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "new_z_serialization_safe",
    "TRUE",
    format_bool(
      z_serialization_check$passed
    ),
    z_serialization_check$passed
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "readback_support_z_missing",
    "0",
    as.character(
      sum(
        is.na(
          readback_z_support
        )
      )
    ),
    sum(
      is.na(
        readback_z_support
      )
    ) == 0L
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "readback_outside_support_z_nonmissing",
    "0",
    as.character(
      sum(
        !is.na(
          readback_z_outside
        )
      )
    ),
    sum(
      !is.na(
        readback_z_outside
      )
    ) == 0L
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "readback_z_mean_approximately_zero",
    paste0(
      "abs(mean) <= ",
      format(
        Z_MOMENT_ABS_TOL,
        scientific = TRUE,
        digits = 17
      )
    ),
    format(
      mean(
        readback_z_support
      ),
      scientific = TRUE,
      digits = 17
    ),
    abs(
      mean(
        readback_z_support
      )
    ) <= Z_MOMENT_ABS_TOL
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "readback_z_sample_sd_approximately_one",
    paste0(
      "abs(sd - 1) <= ",
      format(
        Z_MOMENT_ABS_TOL,
        scientific = TRUE,
        digits = 17
      )
    ),
    format(
      stats::sd(
        readback_z_support
      ),
      scientific = TRUE,
      digits = 17
    ),
    abs(
      stats::sd(
        readback_z_support
      ) - 1
    ) <= Z_MOMENT_ABS_TOL
  )
)

stop_if_failed(
  audit_B_readback,
  "R2.2_04 standardized-panel read-back audit"
)

audit_B <- dplyr::bind_rows(
  audit_B,
  audit_B_readback
)


# ------------------------------------------------------------
# 24. Write temporary parameter table
# ------------------------------------------------------------

readr::write_csv(
  parameters_output,
  parameters_temp_file,
  na = ""
)

if (!file.exists(parameters_temp_file)) {
  
  stop(
    "Temporary standardization-parameters file was not created.",
    call. = FALSE
  )
}

parameters_temp_sha256 <- sha256_file(
  parameters_temp_file
)


# ------------------------------------------------------------
# 25. Read-back parameter table
# ------------------------------------------------------------

parameters_readback <- readr::read_csv(
  parameters_temp_file,
  
  col_types = readr::cols(
    
    source_panel_sha256 =
      readr::col_character(),
    
    raw_variable =
      readr::col_character(),
    
    standardized_variable =
      readr::col_character(),
    
    support_definition =
      readr::col_character(),
    
    support_start =
      readr::col_character(),
    
    support_end =
      readr::col_character(),
    
    n_support_monthly =
      readr::col_integer(),
    
    n_annual_country_year_reference =
      readr::col_integer(),
    
    months_per_annual_value =
      readr::col_integer(),
    
    pooled_monthly_mean =
      readr::col_double(),
    
    pooled_monthly_sample_sd =
      readr::col_double(),
    
    annual_pooled_mean_reference =
      readr::col_double(),
    
    annual_pooled_sample_sd_reference =
      readr::col_double(),
    
    expected_monthly_to_annual_sd_ratio =
      readr::col_double(),
    
    observed_monthly_to_annual_sd_ratio =
      readr::col_double(),
    
    sd_definition =
      readr::col_character(),
    
    standardization_scope =
      readr::col_character(),
    
    mapping_rule =
      readr::col_character(),
    
    annual_reference_sd_used_for_standardization =
      readr::col_logical(),
    
    winsorized =
      readr::col_logical(),
    
    trimmed =
      readr::col_logical(),
    
    country_specific_standardization =
      readr::col_logical(),
    
    imputed =
      readr::col_logical()
  ),
  
  lazy = FALSE,
  show_col_types = FALSE,
  progress = FALSE
)

parameters_readback_problems <-
  readr::problems(
    parameters_readback
  )

parameter_serialization_check <-
  compare_serialized_data_frames(
    original = parameters_output,
    readback = parameters_readback,
    rel_tol =
      DOUBLE_SERIALIZATION_REL_TOL
  )


audit_B_parameters_readback <- dplyr::bind_rows(
  
  make_audit_row(
    "B_construction_self_consistency",
    "parameters_readback_problems",
    "0",
    as.character(
      nrow(
        parameters_readback_problems
      )
    ),
    nrow(
      parameters_readback_problems
    ) == 0L
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "parameters_serialization_safe",
    "TRUE",
    format_bool(
      parameter_serialization_check$passed
    ),
    parameter_serialization_check$passed
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "parameters_class_type_missingness_preserved",
    "TRUE",
    format_bool(
      parameter_serialization_check$
        class_type_missingness_preserved
    ),
    parameter_serialization_check$
      class_type_missingness_preserved
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "parameters_source_panel_sha256_preserved",
    EXPECTED_MERGED_SHA256,
    parameters_readback$source_panel_sha256[[1]],
    identical(
      parameters_readback$source_panel_sha256[[1]],
      EXPECTED_MERGED_SHA256
    )
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "annual_reference_sd_not_used_for_standardization",
    "FALSE",
    as.character(
      parameters_readback$
        annual_reference_sd_used_for_standardization[[1]]
    ),
    identical(
      parameters_readback$
        annual_reference_sd_used_for_standardization[[1]],
      FALSE
    )
  )
)

stop_if_failed(
  audit_B_parameters_readback,
  "R2.2_04 parameter-table read-back audit"
)

audit_B <- dplyr::bind_rows(
  audit_B,
  audit_B_parameters_readback
)


# ------------------------------------------------------------
# 26. Final substantive A/B gate
# ------------------------------------------------------------

substantive_audit <- dplyr::bind_rows(
  audit_A,
  audit_B
)

substantive_gate_passed <- all(
  substantive_audit$passed
)

if (!substantive_gate_passed) {
  
  stop(
    "Internal inconsistency: final substantive A/B gate is not TRUE.",
    call. = FALSE
  )
}


# ------------------------------------------------------------
# 27. Add C-class output bookkeeping
# ------------------------------------------------------------

audit_C <- dplyr::bind_rows(
  
  audit_C,
  
  make_audit_row(
    "C_successful_bookkeeping",
    "input_path",
    "frozen R2_2_03 merged panel",
    normalizePath(
      input_file,
      winslash = "/",
      mustWork = TRUE
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "input_sha256",
    EXPECTED_MERGED_SHA256,
    input_sha256,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "pooled_monthly_mean_used",
    "actual h=0 pooled monthly mean",
    format(
      pooled_mean,
      scientific = FALSE,
      digits = 17
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "pooled_monthly_sample_sd_used",
    "actual h=0 pooled monthly stats::sd()",
    format(
      pooled_sample_sd,
      scientific = FALSE,
      digits = 17
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "annual_pooled_sample_sd_reference_only",
    "audit/reference only; not used in z-score",
    format(
      annual_pooled_sample_sd_reference,
      scientific = FALSE,
      digits = 17
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "expected_monthly_to_annual_sd_ratio",
    "sqrt(12 * 459 / 5519)",
    format(
      EXPECTED_MONTHLY_TO_ANNUAL_SD_RATIO,
      scientific = TRUE,
      digits = 17
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "observed_monthly_to_annual_sd_ratio",
    "must satisfy replication-identity audit",
    format(
      observed_monthly_to_annual_sd_ratio,
      scientific = TRUE,
      digits = 17
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "standardized_output_path",
    "new R2_2_04 standardized panel",
    standardized_output_file,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "parameters_output_path",
    "new R2_2_04 standardization parameter table",
    parameters_output_file,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "audit_output_path",
    "new R2_2_04 standardization audit",
    audit_output_file,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "standardized_panel_temp_sha256",
    "verified pre-promotion SHA-256",
    standardized_temp_sha256,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "parameters_temp_sha256",
    "verified pre-promotion SHA-256",
    parameters_temp_sha256,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "existing_input_zero_tolerance_serialization_mismatch_cells",
    "informational only; must satisfy machine-scale tolerance",
    as.character(
      existing_serialization_check$
        zero_tolerance_mismatch_cells
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "existing_input_zero_tolerance_serialization_mismatch_columns",
    "informational only; must satisfy machine-scale tolerance",
    existing_serialization_check$
      zero_tolerance_mismatch_columns,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "new_z_zero_tolerance_serialization_mismatch_cells",
    "informational only; must satisfy machine-scale tolerance",
    as.character(
      z_serialization_check$
        zero_tolerance_mismatch_cells
    ),
    TRUE
  )
)


# ------------------------------------------------------------
# 28. Assemble audit table
# ------------------------------------------------------------

audit_output <- dplyr::bind_rows(
  audit_A,
  audit_B,
  audit_C
)


# ------------------------------------------------------------
# 29. Write temporary audit
# ------------------------------------------------------------

readr::write_csv(
  audit_output,
  audit_temp_file,
  na = ""
)

if (!file.exists(audit_temp_file)) {
  
  stop(
    "Temporary R2_2_04 audit file was not created.",
    call. = FALSE
  )
}

audit_temp_sha256 <- sha256_file(
  audit_temp_file
)


# ------------------------------------------------------------
# 30. Read-back temporary audit
# ------------------------------------------------------------

audit_readback <- readr::read_csv(
  audit_temp_file,
  
  col_types = readr::cols(
    audit_class =
      readr::col_character(),
    
    check_id =
      readr::col_character(),
    
    expected =
      readr::col_character(),
    
    observed =
      readr::col_character(),
    
    passed =
      readr::col_logical()
  ),
  
  lazy = FALSE,
  show_col_types = FALSE,
  progress = FALSE
)

audit_readback_problems <-
  readr::problems(
    audit_readback
  )

if (nrow(audit_readback_problems) != 0L) {
  
  print(
    audit_readback_problems,
    n = Inf,
    width = 160
  )
  
  stop(
    "Temporary R2_2_04 audit output has parsing problems.",
    call. = FALSE
  )
}

audit_roundtrip_equal <-
  columns_equal_zero_tolerance(
    audit_readback,
    audit_output
  )

if (!audit_roundtrip_equal) {
  
  stop(
    paste0(
      "Temporary R2_2_04 audit changed during write/read-back. ",
      "Formal outputs were not promoted."
    ),
    call. = FALSE
  )
}


# ------------------------------------------------------------
# 31. Promote all three verified outputs
# ------------------------------------------------------------

temp_paths <- c(
  standardized_temp_file,
  parameters_temp_file,
  audit_temp_file
)

final_paths <- c(
  standardized_output_file,
  parameters_output_file,
  audit_output_file
)

expected_hashes <- c(
  standardized_temp_sha256,
  parameters_temp_sha256,
  audit_temp_sha256
)

promotion_hashes <- promote_verified_files(
  temp_paths = temp_paths,
  final_paths = final_paths,
  expected_hashes = expected_hashes
)

standardized_output_sha256 <-
  promotion_hashes[[1]]

parameters_output_sha256 <-
  promotion_hashes[[2]]

audit_output_sha256 <-
  promotion_hashes[[3]]


# ------------------------------------------------------------
# 32. Final formal-output hash gate
# ------------------------------------------------------------

if (!all(
  file.exists(final_paths)
)) {
  
  stop(
    "At least one formal R2_2_04 output is missing after promotion.",
    call. = FALSE
  )
}

formal_hashes <- unname(
  vapply(
    final_paths,
    sha256_file,
    FUN.VALUE = character(1)
  )
)

if (!identical(
  formal_hashes,
  unname(promotion_hashes)
)) {
  
  stop(
    "At least one formal R2_2_04 SHA-256 changed after promotion.",
    call. = FALSE
  )
}


# ------------------------------------------------------------
# 33. Final console report
# ------------------------------------------------------------

cat(
  "\n",
  paste(rep("=", 60), collapse = ""),
  "\n",
  "R2.2_04 fuel-trade exposure standardization completed\n",
  paste(rep("=", 60), collapse = ""),
  "\n\n",
  sep = ""
)


cat(
  "Frozen merged input:\n",
  normalizePath(
    input_file,
    winslash = "/",
    mustWork = TRUE
  ),
  "\n",
  
  "Input SHA-256: ",
  input_sha256,
  "\n\n",
  
  sep = ""
)


cat(
  "Standardization support rows: ",
  support_n,
  "\n",
  
  "Rows outside support: ",
  sum(!support_flag),
  "\n\n",
  
  "Pooled MONTHLY mean used: ",
  format(
    pooled_mean,
    scientific = FALSE,
    digits = 17
  ),
  "\n",
  
  "Pooled MONTHLY stats::sd() sample SD used: ",
  format(
    pooled_sample_sd,
    scientific = FALSE,
    digits = 17
  ),
  "\n\n",
  
  "Annual country-year reference N: ",
  annual_reference_n,
  "\n",
  
  "Annual pooled sample SD — REFERENCE ONLY: ",
  format(
    annual_pooled_sample_sd_reference,
    scientific = FALSE,
    digits = 17
  ),
  "\n",
  
  "Expected monthly/annual SD ratio: ",
  format(
    EXPECTED_MONTHLY_TO_ANNUAL_SD_RATIO,
    scientific = TRUE,
    digits = 17
  ),
  "\n",
  
  "Observed monthly/annual SD ratio: ",
  format(
    observed_monthly_to_annual_sd_ratio,
    scientific = TRUE,
    digits = 17
  ),
  "\n\n",
  
  "Support z-score mean: ",
  format(
    z_pooled_mean,
    scientific = TRUE,
    digits = 17
  ),
  "\n",
  
  "Support z-score sample SD: ",
  format(
    z_sample_sd,
    scientific = TRUE,
    digits = 17
  ),
  "\n",
  
  "Support z-score missing: ",
  z_support_missing,
  "\n",
  
  "Outside-support z-score non-missing: ",
  z_outside_nonmissing,
  "\n\n",
  
  sep = ""
)


cat(
  "All pre-existing merged-panel columns EXACTLY unchanged in memory: ",
  existing_columns_unchanged_in_memory,
  "\n",
  
  "Existing columns serialization-safe after read-back: ",
  existing_serialization_check$passed,
  "\n",
  
  "Existing columns class/type/missingness preserved: ",
  existing_serialization_check$
    class_type_missingness_preserved,
  "\n",
  
  "New z-score serialization-safe: ",
  z_serialization_check$passed,
  "\n",
  
  "Frozen double serialization tolerance: ",
  format(
    DOUBLE_SERIALIZATION_REL_TOL,
    scientific = TRUE,
    digits = 17
  ),
  "\n\n",
  
  sep = ""
)


cat(
  "Standardized panel:\n",
  normalizePath(
    standardized_output_file,
    winslash = "/",
    mustWork = TRUE
  ),
  "\n",
  
  "Standardized panel SHA-256: ",
  standardized_output_sha256,
  "\n\n",
  
  "Standardization parameters:\n",
  normalizePath(
    parameters_output_file,
    winslash = "/",
    mustWork = TRUE
  ),
  "\n",
  
  "Standardization parameters SHA-256: ",
  parameters_output_sha256,
  "\n\n",
  
  "Standardization audit:\n",
  normalizePath(
    audit_output_file,
    winslash = "/",
    mustWork = TRUE
  ),
  "\n",
  
  "Standardization audit SHA-256: ",
  audit_output_sha256,
  "\n\n",
  
  sep = ""
)


cat(
  "Input readr problems: ",
  nrow(input_problems),
  "\n",
  
  "Standardized-panel read-back problems: ",
  nrow(standardized_readback_problems),
  "\n",
  
  "Parameters read-back problems: ",
  nrow(parameters_readback_problems),
  "\n",
  
  "Audit read-back problems: ",
  nrow(audit_readback_problems),
  "\n",
  
  "Audit serialization round-trip preserved: ",
  audit_roundtrip_equal,
  "\n",
  
  "Substantive A/B audit passed: ",
  substantive_gate_passed,
  "\n\n",
  
  sep = ""
)


print(
  parameters_output,
  n = Inf,
  width = 160
)

cat("\n")

print(
  audit_output,
  n = Inf,
  width = 160
)


cat(
  "\nR2_2_04 completed successfully.\n",
  "The pooled MONTHLY h=0 mean and stats::sd() sample SD were computed once on 5,520 observations and used for standardization.\n",
  "The annual pooled SD was computed only as an audit/reference statistic and was NOT used in the z-score.\n",
  "The expected near-equality of annual and monthly SDs was explicitly audited through the 12-month replication identity.\n",
  "No existing variable was re-standardized.\n",
  "No additional 12-month lag, winsorization, trimming, imputation, interaction construction, or regression was performed.\n",
  sep = ""
)