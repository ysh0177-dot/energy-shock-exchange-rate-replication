# ============================================================
# R2_2_03_merge_fuel_trade_exposure_panel.R
#
# Purpose:
#   Merge the frozen R2.2 WDI fuel-trade exposure monthly file
#   into the frozen original 20-country main panel.
#
# Frozen architecture:
#   project_root = replication package root
#
# Main panel:
#   <project_root>/data/model_data/panel_monthly_main_20c.csv
#
# R2.2 monthly exposure:
#   <project_root>/data/clean_data/fuel_trade_exposure_monthly.csv
#
# This script ONLY:
#   1. resolves the replication package root;
#   2. verifies named input paths and frozen SHA-256 hashes;
#   3. checks parsing, schema, keys and frozen support;
#   4. left-joins on iso3 + date;
#   5. requires all original panel columns/values/order to remain
#      EXACTLY unchanged in memory after the join;
#   6. verifies the 5,520 / 700 missingness structure;
#   7. writes the merged panel to a temporary CSV;
#   8. read-back verifies serialization integrity;
#   9. writes and verifies the audit under a temporary name;
#  10. promotes merged + audit outputs only after all gates pass.
#
# This script DOES NOT:
#   - standardize;
#   - create interactions;
#   - lag fuel_trade_exposure_pct_gdp again;
#   - impute / interpolate / LOCF / fill / extrapolate;
#   - drop the 700 observations outside model_ready_main;
#   - run regressions.
#
# ------------------------------------------------------------
# Serialization contract
# ------------------------------------------------------------
#
# The merged CSV is newly serialized by readr::write_csv().
# Therefore byte/text identity with the frozen source main-panel
# CSV is NOT expected.
#
# Examples of permitted textual changes:
#   source CSV: NA
#   merged CSV: ""
#
#   source CSV: 0.00392141097045772
#   merged CSV: 0.00392141097045771
#
# The substantive requirements are:
#
#   IN-MEMORY JOIN:
#     - all original columns/values/order EXACTLY unchanged;
#     - tolerance = 0.
#
#   CSV READ-BACK:
#     - class/type unchanged;
#     - missing-value positions unchanged;
#     - row/key/column order unchanged;
#     - non-double values unchanged exactly;
#     - Date values unchanged exactly;
#     - finite ordinary double values may differ only within:
#
#           32 * .Machine$double.eps
#
#       in relative terms.
#
# This is intentionally much tighter than all.equal()'s ordinary
# default tolerance.
#
# Read-back is a serialization-round-trip check. It does NOT by
# itself prove that an initial col_guess() was correct. Upstream
# safeguards remain:
#   - frozen source SHA-256;
#   - explicit critical-column types;
#   - lazy = FALSE;
#   - readr::problems() == 0.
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
      paste(
        missing_packages,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


# ------------------------------------------------------------
# 1. Frozen constants
# ------------------------------------------------------------

EXPECTED_MAIN_PANEL_SHA256 <- paste0(
  "63e4f97da912ca67e3e44f2312c3c737",
  "2baf4c054fb209c8203af72455dde68e"
)

EXPECTED_MONTHLY_EXPOSURE_SHA256 <- paste0(
  "f35083b97bb93a8c8df9246209a1f66",
  "ad3d803efcc1b2fa736aaecc90cc0808b"
)

EXPECTED_MAIN_ROWS <- 6220L
EXPECTED_MONTHLY_ROWS <- 5520L
EXPECTED_MODEL_READY_ROWS <- 5520L
EXPECTED_OUTSIDE_ROWS <- 700L

EXPECTED_COUNTRIES <- 20L
EXPECTED_MONTHS <- 276L

MODEL_START_DATE <- as.Date("2001-01-01")
MODEL_END_DATE   <- as.Date("2023-12-01")

EXPECTED_MONTHLY_COLUMNS <- c(
  "iso3",
  "date",
  "source_year",
  "fuel_trade_exposure_pct_gdp"
)

NEW_COLUMNS <- c(
  "source_year",
  "fuel_trade_exposure_pct_gdp"
)

DOUBLE_SERIALIZATION_REL_TOL <-
  32 * .Machine$double.eps

OUTPUT_OVERWRITE_RULE <- paste0(
  "The script may replace only its own named R2_2_03 merged-panel ",
  "and merge-audit outputs. Existing formal outputs are not replaced ",
  "until both newly generated temporary outputs have passed all ",
  "verification gates."
)

SERIALIZATION_NOTE <- paste0(
  "The merged CSV is newly serialized by readr::write_csv(na = \"\"). ",
  "Its textual/byte representation may therefore differ from the frozen ",
  "source main-panel CSV. Parsed original-column values, row order, ",
  "column order, class/type and missingness must be preserved. ",
  "Non-double values and Date values must round-trip exactly. ",
  "Finite ordinary double values may differ only within the pre-specified ",
  "relative tolerance 32 * .Machine$double.eps = ",
  format(
    DOUBLE_SERIALIZATION_REL_TOL,
    scientific = TRUE,
    digits = 17
  ),
  "."
)

READBACK_SCOPE_NOTE <- paste0(
  "Read-back verifies parsed serialization-round-trip integrity rather ",
  "than byte identity with the source CSV. Ordinary finite doubles use ",
  "the pre-specified relative tolerance 32 * .Machine$double.eps. ",
  "Class/type, missingness, dates, non-double values, keys, row order ",
  "and column order remain exact checks. This layer cannot by itself ",
  "detect an identical initial/read-back col_guess error; frozen SHA-256, ",
  "explicit critical-column types, lazy=FALSE and readr::problems()==0 ",
  "provide the upstream parsing safeguards."
)


# ------------------------------------------------------------
# 2. Helper functions
# ------------------------------------------------------------

sha256_file <- function(path) {
  
  if (!file.exists(path)) {
    stop(
      paste0(
        "File does not exist: ",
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


make_audit_row <- function(
    audit_class,
    check_id,
    expected,
    observed,
    passed) {
  
  tibble::tibble(
    audit_class = as.character(
      audit_class
    ),
    check_id = as.character(
      check_id
    ),
    expected = as.character(
      expected
    ),
    observed = as.character(
      observed
    ),
    passed = isTRUE(
      passed
    )
  )
}


stop_if_failed <- function(
    audit_tbl,
    stage_label) {
  
  failed <- audit_tbl |>
    dplyr::filter(
      !passed
    )
  
  if (nrow(failed) > 0L) {
    
    cat(
      "\n",
      paste(
        rep("=", 60),
        collapse = ""
      ),
      "\n",
      stage_label,
      " FAILED\n",
      paste(
        rep("=", 60),
        collapse = ""
      ),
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
  
  invisible(
    TRUE
  )
}


# ------------------------------------------------------------
# Exact comparison helper
#
# Used for:
#   - in-memory main-panel preservation;
#   - audit-table round-trip.
#
# This remains tolerance = 0.
# ------------------------------------------------------------

columns_equal_zero_tolerance <- function(
    x,
    y) {
  
  if (!identical(
    names(x),
    names(y)
  )) {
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
  
  all(
    checks
  )
}


# ------------------------------------------------------------
# Serialization-aware single-column comparison
#
# Only ordinary finite doubles may use the frozen machine-scale
# relative tolerance.
#
# Dates remain exact although their underlying storage is double.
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
      !inherits(
        original,
        "Date"
      )
  )
  
  
  # ----------------------------------------------------------
  # Non-double / Date:
  # exact round-trip required.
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
        zero_tolerance_mismatch_cells = if (
          exact_equal
        ) {
          0L
        } else {
          NA_integer_
        },
        max_relative_error = if (
          exact_equal
        ) {
          0
        } else {
          Inf
        }
      )
    )
  }
  
  
  # ----------------------------------------------------------
  # Ordinary double:
  # NaN pattern must also remain exact.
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
  
  
  x <- original[
    usable
  ]
  
  y <- readback[
    usable
  ]
  
  
  # ----------------------------------------------------------
  # Finite / non-finite pattern must remain exact.
  # ----------------------------------------------------------
  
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
  
  
  nonfinite <- !is.finite(
    x
  )
  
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
  
  
  finite <- is.finite(
    x
  )
  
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
  
  
  x_fin <- x[
    finite
  ]
  
  y_fin <- y[
    finite
  ]
  
  absolute_difference <- abs(
    x_fin - y_fin
  )
  
  scale_value <- pmax(
    abs(x_fin),
    abs(y_fin)
  )
  
  relative_error <- numeric(
    length(
      absolute_difference
    )
  )
  
  zero_scale <- (
    scale_value == 0
  )
  
  relative_error[
    zero_scale
  ] <- ifelse(
    absolute_difference[
      zero_scale
    ] == 0,
    0,
    Inf
  )
  
  relative_error[
    !zero_scale
  ] <- (
    absolute_difference[
      !zero_scale
    ] /
      scale_value[
        !zero_scale
      ]
  )
  
  max_relative_error <- if (
    length(relative_error) == 0L
  ) {
    0
  } else {
    max(
      relative_error
    )
  }
  
  zero_tolerance_mismatch_cells <- sum(
    x_fin != y_fin
  )
  
  passed <- (
    is.finite(
      max_relative_error
    ) &&
      max_relative_error <= rel_tol
  )
  
  list(
    passed = passed,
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
  
  if (!identical(
    names(original),
    names(readback)
  )) {
    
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
  
  if (nrow(original) != nrow(readback)) {
    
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
  
  
  detail_list <- lapply(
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
          class(
            original[[nm]]
          ),
          collapse = "/"
        ),
        
        readback_class = paste(
          class(
            readback[[nm]]
          ),
          collapse = "/"
        ),
        
        original_type = typeof(
          original[[nm]]
        ),
        
        readback_type = typeof(
          readback[[nm]]
        ),
        
        class_same = result$class_same,
        
        type_same = result$type_same,
        
        missingness_same =
          result$missingness_same,
        
        passed = result$passed,
        
        zero_tolerance_mismatch_cells =
          result$zero_tolerance_mismatch_cells,
        
        max_relative_error =
          result$max_relative_error
      )
    }
  )
  
  detail <- dplyr::bind_rows(
    detail_list
  )
  
  mismatch_columns <- detail$column[
    !is.na(
      detail$zero_tolerance_mismatch_cells
    ) &
      detail$zero_tolerance_mismatch_cells > 0L
  ]
  
  total_zero_tolerance_mismatches <- if (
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
  
  if (
    any(
      is.infinite(
        detail$max_relative_error
      )
    )
  ) {
    
    overall_max_relative_error <- Inf
    
  } else {
    
    overall_max_relative_error <- max(
      detail$max_relative_error,
      na.rm = TRUE
    )
  }
  
  class_type_missingness_preserved <- (
    all(
      detail$class_same
    ) &&
      all(
        detail$type_same
      ) &&
      all(
        detail$missingness_same
      )
  )
  
  list(
    passed = all(
      detail$passed
    ),
    
    detail = detail,
    
    zero_tolerance_mismatch_cells =
      total_zero_tolerance_mismatches,
    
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
# Promote verified merged/audit pair
# ------------------------------------------------------------

promote_verified_pair <- function(
    temp_merged_path,
    final_merged_path,
    expected_merged_sha256,
    temp_audit_path,
    final_audit_path,
    expected_audit_sha256) {
  
  if (!file.exists(temp_merged_path)) {
    stop(
      "Temporary merged output does not exist.",
      call. = FALSE
    )
  }
  
  if (!file.exists(temp_audit_path)) {
    stop(
      "Temporary audit output does not exist.",
      call. = FALSE
    )
  }
  
  backup_merged_path <- tempfile(
    pattern = ".R2_2_03_merged_backup_",
    tmpdir = dirname(
      final_merged_path
    )
  )
  
  backup_audit_path <- tempfile(
    pattern = ".R2_2_03_audit_backup_",
    tmpdir = dirname(
      final_audit_path
    )
  )
  
  old_merged_exists <- file.exists(
    final_merged_path
  )
  
  old_audit_exists <- file.exists(
    final_audit_path
  )
  
  merged_backed_up <- FALSE
  audit_backed_up <- FALSE
  
  new_merged_promoted <- FALSE
  new_audit_promoted <- FALSE
  
  
  restore_previous_outputs <- function() {
    
    if (
      new_merged_promoted &&
      file.exists(
        final_merged_path
      )
    ) {
      file.remove(
        final_merged_path
      )
    }
    
    if (
      new_audit_promoted &&
      file.exists(
        final_audit_path
      )
    ) {
      file.remove(
        final_audit_path
      )
    }
    
    restore_errors <- character(0)
    
    if (
      merged_backed_up &&
      file.exists(
        backup_merged_path
      )
    ) {
      
      ok <- file.rename(
        backup_merged_path,
        final_merged_path
      )
      
      if (!ok) {
        restore_errors <- c(
          restore_errors,
          paste0(
            "Failed to restore prior merged output from: ",
            backup_merged_path
          )
        )
      }
    }
    
    if (
      audit_backed_up &&
      file.exists(
        backup_audit_path
      )
    ) {
      
      ok <- file.rename(
        backup_audit_path,
        final_audit_path
      )
      
      if (!ok) {
        restore_errors <- c(
          restore_errors,
          paste0(
            "Failed to restore prior audit output from: ",
            backup_audit_path
          )
        )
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
    
    invisible(
      TRUE
    )
  }
  
  
  # ----------------------------------------------------------
  # Back up existing merged output
  # ----------------------------------------------------------
  
  if (old_merged_exists) {
    
    ok <- file.rename(
      final_merged_path,
      backup_merged_path
    )
    
    if (!ok) {
      stop(
        paste0(
          "Could not back up existing formal merged output:\n",
          final_merged_path
        ),
        call. = FALSE
      )
    }
    
    merged_backed_up <- TRUE
  }
  
  
  # ----------------------------------------------------------
  # Back up existing audit output
  # ----------------------------------------------------------
  
  if (old_audit_exists) {
    
    ok <- file.rename(
      final_audit_path,
      backup_audit_path
    )
    
    if (!ok) {
      
      if (
        merged_backed_up &&
        file.exists(
          backup_merged_path
        )
      ) {
        file.rename(
          backup_merged_path,
          final_merged_path
        )
      }
      
      stop(
        paste0(
          "Could not back up existing formal audit output:\n",
          final_audit_path
        ),
        call. = FALSE
      )
    }
    
    audit_backed_up <- TRUE
  }
  
  
  # ----------------------------------------------------------
  # Promote merged output
  # ----------------------------------------------------------
  
  ok_merged <- file.rename(
    temp_merged_path,
    final_merged_path
  )
  
  if (!ok_merged) {
    
    restore_previous_outputs()
    
    stop(
      "Failed to promote verified temporary merged output.",
      call. = FALSE
    )
  }
  
  new_merged_promoted <- TRUE
  
  
  # ----------------------------------------------------------
  # Promote audit output
  # ----------------------------------------------------------
  
  ok_audit <- file.rename(
    temp_audit_path,
    final_audit_path
  )
  
  if (!ok_audit) {
    
    restore_previous_outputs()
    
    stop(
      "Failed to promote verified temporary audit output.",
      call. = FALSE
    )
  }
  
  new_audit_promoted <- TRUE
  
  
  # ----------------------------------------------------------
  # Verify promoted hashes
  # ----------------------------------------------------------
  
  promoted_merged_sha256 <- sha256_file(
    final_merged_path
  )
  
  promoted_audit_sha256 <- sha256_file(
    final_audit_path
  )
  
  promotion_hash_ok <- (
    identical(
      promoted_merged_sha256,
      expected_merged_sha256
    ) &&
      identical(
        promoted_audit_sha256,
        expected_audit_sha256
      )
  )
  
  if (!promotion_hash_ok) {
    
    restore_previous_outputs()
    
    stop(
      paste0(
        "Formal output promotion SHA-256 verification failed.\n",
        "Merged expected: ",
        expected_merged_sha256,
        "\nMerged observed: ",
        promoted_merged_sha256,
        "\nAudit expected: ",
        expected_audit_sha256,
        "\nAudit observed: ",
        promoted_audit_sha256
      ),
      call. = FALSE
    )
  }
  
  
  # ----------------------------------------------------------
  # Promotion succeeded; delete backups
  # ----------------------------------------------------------
  
  if (
    merged_backed_up &&
    file.exists(
      backup_merged_path
    )
  ) {
    file.remove(
      backup_merged_path
    )
  }
  
  if (
    audit_backed_up &&
    file.exists(
      backup_audit_path
    )
  ) {
    file.remove(
      backup_audit_path
    )
  }
  
  list(
    merged_sha256 =
      promoted_merged_sha256,
    
    audit_sha256 =
      promoted_audit_sha256
  )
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

script_rel <- "scripts_R/merge_fuel_trade_exposure_panel.R"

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
  "\nResolved package root\n",
  "project_root:  ",
  project_root,
  "\n\n",
  sep = ""
)


# ------------------------------------------------------------
# 4. Frozen named paths
# ------------------------------------------------------------

main_panel_path <- file.path(
  project_root,
  "data",
  "model_data",
  "panel_monthly_main_20c.csv"
)

monthly_exposure_path <- file.path(
  project_root,
  "data",
  "clean_data",
  "fuel_trade_exposure_monthly.csv"
)

output_file <- file.path(
  project_root,
  "data",
  "clean_data",
  "panel_fuel_trade_exposure_merged.csv"
)

audit_output_file <- file.path(
  project_root,
  "results",
  "tables",
  "panel_fuel_trade_exposure_merge_audit.csv"
)


# ------------------------------------------------------------
# 5. Path existence gates
# ------------------------------------------------------------

if (!file.exists(main_panel_path)) {
  stop(
    paste0(
      "Frozen main panel does not exist at named path:\n",
      main_panel_path
    ),
    call. = FALSE
  )
}

if (!file.exists(monthly_exposure_path)) {
  stop(
    paste0(
      "Frozen R2.2 monthly exposure does not exist at named path:\n",
      monthly_exposure_path
    ),
    call. = FALSE
  )
}

if (!dir.exists(
  dirname(
    output_file
  )
)) {
  stop(
    paste0(
      "Merged-output directory does not exist:\n",
      dirname(
        output_file
      )
    ),
    call. = FALSE
  )
}

if (!dir.exists(
  dirname(
    audit_output_file
  )
)) {
  stop(
    paste0(
      "Audit-output directory does not exist:\n",
      dirname(
        audit_output_file
      )
    ),
    call. = FALSE
  )
}


# ------------------------------------------------------------
# 6. Frozen SHA-256 verification
# ------------------------------------------------------------

main_panel_sha256 <- sha256_file(
  main_panel_path
)

monthly_exposure_sha256 <- sha256_file(
  monthly_exposure_path
)


# ------------------------------------------------------------
# 7. Read frozen inputs
#
# Critical columns explicitly typed.
# Remaining columns retain the frozen-chain col_guess behavior.
# ------------------------------------------------------------

main_panel <- readr::read_csv(
  main_panel_path,
  
  col_types = readr::cols(
    .default = readr::col_guess(),
    
    iso3 = readr::col_character(),
    
    date = readr::col_date(
      format = "%Y-%m-%d"
    ),
    
    model_ready_main =
      readr::col_double()
  ),
  
  lazy = FALSE,
  show_col_types = FALSE,
  progress = FALSE
)

main_problems <- readr::problems(
  main_panel
)


monthly_exposure <- readr::read_csv(
  monthly_exposure_path,
  
  col_types = readr::cols(
    .default = readr::col_guess(),
    
    iso3 = readr::col_character(),
    
    date = readr::col_date(
      format = "%Y-%m-%d"
    ),
    
    source_year =
      readr::col_integer(),
    
    fuel_trade_exposure_pct_gdp =
      readr::col_double()
  ),
  
  lazy = FALSE,
  show_col_types = FALSE,
  progress = FALSE
)

monthly_problems <- readr::problems(
  monthly_exposure
)


# ------------------------------------------------------------
# 8. Prepare input properties
# ------------------------------------------------------------

required_main_columns <- c(
  "iso3",
  "date",
  "model_ready_main"
)

missing_main_columns <- setdiff(
  required_main_columns,
  names(
    main_panel
  )
)

preexisting_new_columns <- intersect(
  NEW_COLUMNS,
  names(
    main_panel
  )
)

main_iso3 <- trimws(
  as.character(
    main_panel$iso3
  )
)

fuel_iso3 <- trimws(
  as.character(
    monthly_exposure$iso3
  )
)

main_key <- paste(
  main_iso3,
  format(
    main_panel$date,
    "%Y-%m-%d"
  ),
  sep = "||"
)

fuel_key <- paste(
  fuel_iso3,
  format(
    monthly_exposure$date,
    "%Y-%m-%d"
  ),
  sep = "||"
)

model_ready_value_valid <- (
  !anyNA(
    main_panel$model_ready_main
  ) &&
    all(
      main_panel$model_ready_main %in%
        c(
          0,
          1
        )
    )
)

if (model_ready_value_valid) {
  
  model_ready_flag <- (
    main_panel$model_ready_main == 1
  )
  
} else {
  
  model_ready_flag <- rep(
    FALSE,
    nrow(
      main_panel
    )
  )
}

date_window_flag <- (
  main_panel$date >= MODEL_START_DATE &
    main_panel$date <= MODEL_END_DATE
)

fuel_source_year_expected <- as.integer(
  format(
    monthly_exposure$date,
    "%Y"
  )
) - 1L

fuel_value_finite <- (
  is.numeric(
    monthly_exposure$
      fuel_trade_exposure_pct_gdp
  ) &&
    !anyNA(
      monthly_exposure$
        fuel_trade_exposure_pct_gdp
    ) &&
    all(
      is.finite(
        monthly_exposure$
          fuel_trade_exposure_pct_gdp
      )
    )
)


# ------------------------------------------------------------
# 9. A-class audit:
#    independent frozen-input / support verification
# ------------------------------------------------------------

audit_A <- dplyr::bind_rows(
  
  make_audit_row(
    "A_independent_cross_check",
    "main_panel_named_path_exists",
    "TRUE",
    format_bool(
      file.exists(
        main_panel_path
      )
    ),
    file.exists(
      main_panel_path
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "monthly_exposure_named_path_exists",
    "TRUE",
    format_bool(
      file.exists(
        monthly_exposure_path
      )
    ),
    file.exists(
      monthly_exposure_path
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_panel_sha256",
    EXPECTED_MAIN_PANEL_SHA256,
    main_panel_sha256,
    identical(
      main_panel_sha256,
      EXPECTED_MAIN_PANEL_SHA256
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "monthly_exposure_sha256",
    EXPECTED_MONTHLY_EXPOSURE_SHA256,
    monthly_exposure_sha256,
    identical(
      monthly_exposure_sha256,
      EXPECTED_MONTHLY_EXPOSURE_SHA256
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_readr_problems",
    "0",
    as.character(
      nrow(
        main_problems
      )
    ),
    nrow(
      main_problems
    ) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "monthly_readr_problems",
    "0",
    as.character(
      nrow(
        monthly_problems
      )
    ),
    nrow(
      monthly_problems
    ) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_required_columns_present",
    "TRUE",
    ifelse(
      length(
        missing_main_columns
      ) == 0L,
      "TRUE",
      paste(
        missing_main_columns,
        collapse = " | "
      )
    ),
    length(
      missing_main_columns
    ) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_has_no_preexisting_r22_columns",
    "TRUE",
    ifelse(
      length(
        preexisting_new_columns
      ) == 0L,
      "TRUE",
      paste(
        preexisting_new_columns,
        collapse = " | "
      )
    ),
    length(
      preexisting_new_columns
    ) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_rows",
    as.character(
      EXPECTED_MAIN_ROWS
    ),
    as.character(
      nrow(
        main_panel
      )
    ),
    nrow(
      main_panel
    ) == EXPECTED_MAIN_ROWS
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "monthly_rows",
    as.character(
      EXPECTED_MONTHLY_ROWS
    ),
    as.character(
      nrow(
        monthly_exposure
      )
    ),
    nrow(
      monthly_exposure
    ) == EXPECTED_MONTHLY_ROWS
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "monthly_schema_exact",
    paste(
      EXPECTED_MONTHLY_COLUMNS,
      collapse = " | "
    ),
    paste(
      names(
        monthly_exposure
      ),
      collapse = " | "
    ),
    identical(
      names(
        monthly_exposure
      ),
      EXPECTED_MONTHLY_COLUMNS
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_iso3_nonmissing_nonblank",
    "TRUE",
    format_bool(
      !anyNA(
        main_iso3
      ) &&
        all(
          nzchar(
            main_iso3
          )
        )
    ),
    !anyNA(
      main_iso3
    ) &&
      all(
        nzchar(
          main_iso3
        )
      )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "monthly_iso3_nonmissing_nonblank",
    "TRUE",
    format_bool(
      !anyNA(
        fuel_iso3
      ) &&
        all(
          nzchar(
            fuel_iso3
          )
        )
    ),
    !anyNA(
      fuel_iso3
    ) &&
      all(
        nzchar(
          fuel_iso3
        )
      )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_date_nonmissing",
    "TRUE",
    format_bool(
      !anyNA(
        main_panel$date
      )
    ),
    !anyNA(
      main_panel$date
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "monthly_date_nonmissing",
    "TRUE",
    format_bool(
      !anyNA(
        monthly_exposure$date
      )
    ),
    !anyNA(
      monthly_exposure$date
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_key_unique",
    "TRUE",
    format_bool(
      !anyDuplicated(
        main_key
      )
    ),
    !anyDuplicated(
      main_key
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "monthly_key_unique",
    "TRUE",
    format_bool(
      !anyDuplicated(
        fuel_key
      )
    ),
    !anyDuplicated(
      fuel_key
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "model_ready_main_binary_nonmissing",
    "TRUE",
    format_bool(
      model_ready_value_valid
    ),
    model_ready_value_valid
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "model_ready_rows",
    as.character(
      EXPECTED_MODEL_READY_ROWS
    ),
    as.character(
      sum(
        model_ready_flag
      )
    ),
    sum(
      model_ready_flag
    ) == EXPECTED_MODEL_READY_ROWS
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "rows_outside_model_ready",
    as.character(
      EXPECTED_OUTSIDE_ROWS
    ),
    as.character(
      sum(
        !model_ready_flag
      )
    ),
    sum(
      !model_ready_flag
    ) == EXPECTED_OUTSIDE_ROWS
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "model_ready_equals_frozen_date_window",
    "TRUE",
    format_bool(
      identical(
        as.logical(
          model_ready_flag
        ),
        as.logical(
          date_window_flag
        )
      )
    ),
    identical(
      as.logical(
        model_ready_flag
      ),
      as.logical(
        date_window_flag
      )
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "monthly_country_count",
    as.character(
      EXPECTED_COUNTRIES
    ),
    as.character(
      length(
        unique(
          fuel_iso3
        )
      )
    ),
    length(
      unique(
        fuel_iso3
      )
    ) == EXPECTED_COUNTRIES
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "monthly_month_count",
    as.character(
      EXPECTED_MONTHS
    ),
    as.character(
      length(
        unique(
          monthly_exposure$date
        )
      )
    ),
    length(
      unique(
        monthly_exposure$date
      )
    ) == EXPECTED_MONTHS
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "monthly_min_date",
    as.character(
      MODEL_START_DATE
    ),
    as.character(
      min(
        monthly_exposure$date,
        na.rm = TRUE
      )
    ),
    isTRUE(
      min(
        monthly_exposure$date,
        na.rm = TRUE
      ) == MODEL_START_DATE
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "monthly_max_date",
    as.character(
      MODEL_END_DATE
    ),
    as.character(
      max(
        monthly_exposure$date,
        na.rm = TRUE
      )
    ),
    isTRUE(
      max(
        monthly_exposure$date,
        na.rm = TRUE
      ) == MODEL_END_DATE
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "monthly_source_year_nonmissing",
    "TRUE",
    format_bool(
      !anyNA(
        monthly_exposure$source_year
      )
    ),
    !anyNA(
      monthly_exposure$source_year
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "monthly_exposure_finite_nonmissing",
    "TRUE",
    format_bool(
      fuel_value_finite
    ),
    fuel_value_finite
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "monthly_source_year_equals_year_date_minus_1",
    "TRUE",
    format_bool(
      identical(
        monthly_exposure$source_year,
        fuel_source_year_expected
      )
    ),
    identical(
      monthly_exposure$source_year,
      fuel_source_year_expected
    )
  )
)

stop_if_failed(
  audit_A,
  "R2.2_03 input audit"
)


# ------------------------------------------------------------
# 10. Exact key-support cross-check
# ------------------------------------------------------------

model_ready_keys <- tibble::tibble(
  iso3 = main_iso3[
    model_ready_flag
  ],
  date = main_panel$date[
    model_ready_flag
  ]
)

fuel_keys <- tibble::tibble(
  iso3 = fuel_iso3,
  date = monthly_exposure$date
)

missing_from_fuel <- dplyr::anti_join(
  model_ready_keys,
  fuel_keys,
  by = c(
    "iso3",
    "date"
  )
)

extra_in_fuel <- dplyr::anti_join(
  fuel_keys,
  model_ready_keys,
  by = c(
    "iso3",
    "date"
  )
)

audit_A_support <- dplyr::bind_rows(
  
  make_audit_row(
    "A_independent_cross_check",
    "model_ready_keys_missing_from_monthly",
    "0",
    as.character(
      nrow(
        missing_from_fuel
      )
    ),
    nrow(
      missing_from_fuel
    ) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "monthly_keys_outside_model_ready",
    "0",
    as.character(
      nrow(
        extra_in_fuel
      )
    ),
    nrow(
      extra_in_fuel
    ) == 0L
  )
)

audit_A <- dplyr::bind_rows(
  audit_A,
  audit_A_support
)

stop_if_failed(
  audit_A_support,
  "R2.2_03 support audit"
)


# ------------------------------------------------------------
# 11. Preserve authoritative in-memory main panel
# ------------------------------------------------------------

original_main_panel <- main_panel

original_names <- names(
  original_main_panel
)

original_ncol <- ncol(
  original_main_panel
)


# ------------------------------------------------------------
# 12. Temporary join keys
#
# Original iso3/date columns themselves are never altered.
# ------------------------------------------------------------

main_for_join <- main_panel |>
  dplyr::mutate(
    .r22_join_iso3 = main_iso3,
    .r22_join_date = date
  )

fuel_for_join <- monthly_exposure |>
  dplyr::transmute(
    .r22_join_iso3 = fuel_iso3,
    .r22_join_date = date,
    
    source_year =
      source_year,
    
    fuel_trade_exposure_pct_gdp =
      fuel_trade_exposure_pct_gdp,
    
    .r22_match = TRUE
  )


# ------------------------------------------------------------
# 13. LEFT JOIN
# ------------------------------------------------------------

merged_with_flag <- main_for_join |>
  dplyr::left_join(
    fuel_for_join,
    by = c(
      ".r22_join_iso3",
      ".r22_join_date"
    )
  )

matched_rows <- sum(
  !is.na(
    merged_with_flag$.r22_match
  )
)

merged_panel <- merged_with_flag |>
  dplyr::select(
    -.r22_join_iso3,
    -.r22_join_date,
    -.r22_match
  )


# ------------------------------------------------------------
# 14. Post-merge quantities
# ------------------------------------------------------------

merged_model_ready <- (
  merged_panel$model_ready_main == 1
)

merged_window_flag <- (
  merged_panel$date >= MODEL_START_DATE &
    merged_panel$date <= MODEL_END_DATE
)

window_exposure_missing <- sum(
  is.na(
    merged_panel$
      fuel_trade_exposure_pct_gdp[
        merged_model_ready
      ]
  )
)

outside_exposure_nonmissing <- sum(
  !is.na(
    merged_panel$
      fuel_trade_exposure_pct_gdp[
        !merged_model_ready
      ]
  )
)

window_source_year_missing <- sum(
  is.na(
    merged_panel$source_year[
      merged_model_ready
    ]
  )
)

outside_source_year_nonmissing <- sum(
  !is.na(
    merged_panel$source_year[
      !merged_model_ready
    ]
  )
)

total_exposure_nonmissing <- sum(
  !is.na(
    merged_panel$
      fuel_trade_exposure_pct_gdp
  )
)

total_exposure_missing <- sum(
  is.na(
    merged_panel$
      fuel_trade_exposure_pct_gdp
  )
)

window_expected_source_year <- as.integer(
  format(
    merged_panel$date[
      merged_model_ready
    ],
    "%Y"
  )
) - 1L

window_observed_source_year <-
  merged_panel$source_year[
    merged_model_ready
  ]

original_columns_after_merge <- merged_panel[
  ,
  original_names,
  drop = FALSE
]

# IMPORTANT:
# exact zero-tolerance in-memory check remains frozen.
original_columns_unchanged <-
  columns_equal_zero_tolerance(
    original_columns_after_merge,
    original_main_panel
  )

appended_columns <- names(
  merged_panel
)[
  seq.int(
    original_ncol + 1L,
    ncol(
      merged_panel
    )
  )
]


# ------------------------------------------------------------
# 15. B-class audit:
#    in-memory merge construction / self-consistency
# ------------------------------------------------------------

audit_B <- dplyr::bind_rows(
  
  make_audit_row(
    "B_construction_self_consistency",
    "rows_after_merge",
    as.character(
      EXPECTED_MAIN_ROWS
    ),
    as.character(
      nrow(
        merged_panel
      )
    ),
    nrow(
      merged_panel
    ) == EXPECTED_MAIN_ROWS
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "matched_trait_rows",
    as.character(
      EXPECTED_MONTHLY_ROWS
    ),
    as.character(
      matched_rows
    ),
    matched_rows ==
      EXPECTED_MONTHLY_ROWS
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "column_count_after_merge",
    as.character(
      original_ncol +
        length(
          NEW_COLUMNS
        )
    ),
    as.character(
      ncol(
        merged_panel
      )
    ),
    ncol(
      merged_panel
    ) ==
      original_ncol +
      length(
        NEW_COLUMNS
      )
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "original_column_order_preserved",
    "TRUE",
    format_bool(
      identical(
        names(
          merged_panel
        )[
          seq_along(
            original_names
          )
        ],
        original_names
      )
    ),
    identical(
      names(
        merged_panel
      )[
        seq_along(
          original_names
        )
      ],
      original_names
    )
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "only_two_columns_appended",
    paste(
      NEW_COLUMNS,
      collapse = " | "
    ),
    paste(
      appended_columns,
      collapse = " | "
    ),
    identical(
      appended_columns,
      NEW_COLUMNS
    )
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "original_columns_and_values_unchanged_in_memory",
    "TRUE",
    format_bool(
      original_columns_unchanged
    ),
    original_columns_unchanged
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "model_ready_equals_frozen_date_window_after_merge",
    "TRUE",
    format_bool(
      identical(
        as.logical(
          merged_model_ready
        ),
        as.logical(
          merged_window_flag
        )
      )
    ),
    identical(
      as.logical(
        merged_model_ready
      ),
      as.logical(
        merged_window_flag
      )
    )
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "window_exposure_missing",
    "0",
    as.character(
      window_exposure_missing
    ),
    window_exposure_missing == 0L
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "outside_exposure_nonmissing",
    "0",
    as.character(
      outside_exposure_nonmissing
    ),
    outside_exposure_nonmissing == 0L
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "window_source_year_missing",
    "0",
    as.character(
      window_source_year_missing
    ),
    window_source_year_missing == 0L
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "outside_source_year_nonmissing",
    "0",
    as.character(
      outside_source_year_nonmissing
    ),
    outside_source_year_nonmissing == 0L
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "total_exposure_nonmissing",
    as.character(
      EXPECTED_MONTHLY_ROWS
    ),
    as.character(
      total_exposure_nonmissing
    ),
    total_exposure_nonmissing ==
      EXPECTED_MONTHLY_ROWS
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "total_exposure_missing",
    as.character(
      EXPECTED_OUTSIDE_ROWS
    ),
    as.character(
      total_exposure_missing
    ),
    total_exposure_missing ==
      EXPECTED_OUTSIDE_ROWS
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "source_year_equals_year_date_minus_1_after_merge",
    "TRUE",
    format_bool(
      identical(
        window_observed_source_year,
        window_expected_source_year
      )
    ),
    identical(
      window_observed_source_year,
      window_expected_source_year
    )
  )
)

stop_if_failed(
  audit_B,
  "R2.2_03 merge audit"
)


# ------------------------------------------------------------
# 16. Create temporary merged output
#
# Formal merged-output path is not touched yet.
# ------------------------------------------------------------

merged_temp_file <- tempfile(
  pattern = "R2_2_03_merged_pending_",
  tmpdir = dirname(
    output_file
  ),
  fileext = ".csv"
)

audit_temp_file <- tempfile(
  pattern = "R2_2_03_audit_pending_",
  tmpdir = dirname(
    audit_output_file
  ),
  fileext = ".csv"
)

on.exit(
  {
    
    if (file.exists(
      merged_temp_file
    )) {
      file.remove(
        merged_temp_file
      )
    }
    
    if (file.exists(
      audit_temp_file
    )) {
      file.remove(
        audit_temp_file
      )
    }
  },
  add = TRUE
)

readr::write_csv(
  merged_panel,
  merged_temp_file,
  na = ""
)

if (!file.exists(
  merged_temp_file
)) {
  stop(
    "Temporary merged output file was not created.",
    call. = FALSE
  )
}

merged_temp_sha256 <- sha256_file(
  merged_temp_file
)


# ------------------------------------------------------------
# 17. Read back TEMPORARY merged output
#
# Formal merged output still untouched.
# ------------------------------------------------------------

merged_readback <- readr::read_csv(
  merged_temp_file,
  
  col_types = readr::cols(
    .default = readr::col_guess(),
    
    iso3 = readr::col_character(),
    
    date = readr::col_date(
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

readback_problems <- readr::problems(
  merged_readback
)

readback_original_columns <- merged_readback[
  ,
  original_names,
  drop = FALSE
]


# ------------------------------------------------------------
# Serialization-aware comparison of original 34 columns
# ------------------------------------------------------------

readback_original_serialization_check <-
  compare_serialized_data_frames(
    original = original_main_panel,
    readback = readback_original_columns,
    rel_tol =
      DOUBLE_SERIALIZATION_REL_TOL
  )

readback_original_columns_serialization_safe <-
  readback_original_serialization_check$
  passed

readback_zero_tolerance_mismatch_cells <-
  readback_original_serialization_check$
  zero_tolerance_mismatch_cells

readback_zero_tolerance_mismatch_columns <-
  readback_original_serialization_check$
  zero_tolerance_mismatch_columns

readback_max_relative_error <-
  readback_original_serialization_check$
  max_relative_error

readback_class_type_missingness_preserved <-
  readback_original_serialization_check$
  class_type_missingness_preserved


# ------------------------------------------------------------
# New R2.2 columns remain exact read-back checks for now.
#
# If these ever fail, STOP and diagnose separately rather than
# silently extending the serialization tolerance to them.
# ------------------------------------------------------------

readback_new_columns_equal <- (
  isTRUE(
    all.equal(
      merged_readback$source_year,
      merged_panel$source_year,
      tolerance = 0,
      check.attributes = FALSE
    )
  ) &&
    isTRUE(
      all.equal(
        merged_readback$
          fuel_trade_exposure_pct_gdp,
        merged_panel$
          fuel_trade_exposure_pct_gdp,
        tolerance = 0,
        check.attributes = FALSE
      )
    )
)

readback_key <- paste(
  trimws(
    as.character(
      merged_readback$iso3
    )
  ),
  format(
    merged_readback$date,
    "%Y-%m-%d"
  ),
  sep = "||"
)


# ------------------------------------------------------------
# 18. B-class TEMPORARY read-back audit
# ------------------------------------------------------------

audit_B_readback <- dplyr::bind_rows(
  
  make_audit_row(
    "B_construction_self_consistency",
    "readback_readr_problems",
    "0",
    as.character(
      nrow(
        readback_problems
      )
    ),
    nrow(
      readback_problems
    ) == 0L
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "readback_rows",
    as.character(
      EXPECTED_MAIN_ROWS
    ),
    as.character(
      nrow(
        merged_readback
      )
    ),
    nrow(
      merged_readback
    ) ==
      EXPECTED_MAIN_ROWS
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "readback_column_names_and_order",
    paste(
      names(
        merged_panel
      ),
      collapse = " | "
    ),
    paste(
      names(
        merged_readback
      ),
      collapse = " | "
    ),
    identical(
      names(
        merged_readback
      ),
      names(
        merged_panel
      )
    )
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "readback_key_order_preserved",
    "TRUE",
    format_bool(
      identical(
        readback_key,
        main_key
      )
    ),
    identical(
      readback_key,
      main_key
    )
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "readback_original_class_type_and_missingness_preserved",
    "TRUE",
    format_bool(
      readback_class_type_missingness_preserved
    ),
    readback_class_type_missingness_preserved
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "readback_all_original_columns_serialization_safe",
    "TRUE",
    format_bool(
      readback_original_columns_serialization_safe
    ),
    readback_original_columns_serialization_safe
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "readback_max_double_relative_error",
    paste0(
      "<= ",
      format(
        DOUBLE_SERIALIZATION_REL_TOL,
        scientific = TRUE,
        digits = 17
      )
    ),
    format(
      readback_max_relative_error,
      scientific = TRUE,
      digits = 17
    ),
    is.finite(
      readback_max_relative_error
    ) &&
      readback_max_relative_error <=
      DOUBLE_SERIALIZATION_REL_TOL
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "readback_new_columns_unchanged",
    "TRUE",
    format_bool(
      readback_new_columns_equal
    ),
    readback_new_columns_equal
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "readback_total_exposure_nonmissing",
    as.character(
      EXPECTED_MONTHLY_ROWS
    ),
    as.character(
      sum(
        !is.na(
          merged_readback$
            fuel_trade_exposure_pct_gdp
        )
      )
    ),
    sum(
      !is.na(
        merged_readback$
          fuel_trade_exposure_pct_gdp
      )
    ) ==
      EXPECTED_MONTHLY_ROWS
  ),
  
  make_audit_row(
    "B_construction_self_consistency",
    "readback_total_exposure_missing",
    as.character(
      EXPECTED_OUTSIDE_ROWS
    ),
    as.character(
      sum(
        is.na(
          merged_readback$
            fuel_trade_exposure_pct_gdp
        )
      )
    ),
    sum(
      is.na(
        merged_readback$
          fuel_trade_exposure_pct_gdp
      )
    ) ==
      EXPECTED_OUTSIDE_ROWS
  )
)

stop_if_failed(
  audit_B_readback,
  "R2.2_03 temporary read-back audit"
)

audit_B <- dplyr::bind_rows(
  audit_B,
  audit_B_readback
)


# ------------------------------------------------------------
# 19. Final substantive A/B gate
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
    paste0(
      "Internal inconsistency: final substantive A/B gate is not TRUE."
    ),
    call. = FALSE
  )
}


# ------------------------------------------------------------
# 20. C-class bookkeeping / interpretation
#
# C rows are NOT independent correctness evidence.
# ------------------------------------------------------------

audit_C <- dplyr::bind_rows(
  
  make_audit_row(
    "C_successful_bookkeeping",
    "project_root",
    "resolved package root",
    normalizePath(
      project_root,
      winslash = "/",
      mustWork = TRUE
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "revision_root",
    "resolved package root (legacy audit key)",
    normalizePath(
      project_root,
      winslash = "/",
      mustWork = TRUE
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "main_panel_input_path",
    file.path(
      "data",
      "model_data",
      "panel_monthly_main_20c.csv"
    ),
    normalizePath(
      main_panel_path,
      winslash = "/",
      mustWork = TRUE
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "monthly_exposure_input_path",
    file.path(
      "data",
      "clean_data",
      "fuel_trade_exposure_monthly.csv"
    ),
    normalizePath(
      monthly_exposure_path,
      winslash = "/",
      mustWork = TRUE
    ),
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
    "merged_csv_serialization_contract",
    SERIALIZATION_NOTE,
    SERIALIZATION_NOTE,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "readback_comparison_scope",
    READBACK_SCOPE_NOTE,
    READBACK_SCOPE_NOTE,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "double_serialization_relative_tolerance",
    "32 * .Machine$double.eps",
    format(
      DOUBLE_SERIALIZATION_REL_TOL,
      scientific = TRUE,
      digits = 17
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "readback_zero_tolerance_double_mismatch_cells",
    paste0(
      "informational only; any mismatches must still satisfy ",
      "the frozen machine-scale relative-tolerance gate"
    ),
    as.character(
      readback_zero_tolerance_mismatch_cells
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "readback_zero_tolerance_double_mismatch_columns",
    paste0(
      "informational only; any listed columns must still satisfy ",
      "the frozen machine-scale relative-tolerance gate"
    ),
    readback_zero_tolerance_mismatch_columns,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "merged_output_path",
    file.path(
      "data",
      "clean_data",
      "panel_fuel_trade_exposure_merged.csv"
    ),
    output_file,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "merged_output_sha256",
    "SHA-256 of verified temporary merged file before pair promotion",
    merged_temp_sha256,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "formal_output_promotion_rule",
    paste0(
      "Merged and audit outputs are first written and verified ",
      "under temporary names and are promoted together only ",
      "after all substantive A/B and temporary-file verification ",
      "gates pass."
    ),
    paste0(
      "Merged and audit outputs are first written and verified ",
      "under temporary names and are promoted together only ",
      "after all substantive A/B and temporary-file verification ",
      "gates pass."
    ),
    TRUE
  )
)


# ------------------------------------------------------------
# 21. Assemble final audit table
#
# A = independent frozen-input / support checks
# B = merge construction + serialization read-back checks
# C = bookkeeping / interpretation only
# ------------------------------------------------------------

audit_output <- dplyr::bind_rows(
  audit_A,
  audit_B,
  audit_C
)


# ------------------------------------------------------------
# 22. Write TEMPORARY audit output
# ------------------------------------------------------------

readr::write_csv(
  audit_output,
  audit_temp_file,
  na = ""
)

if (!file.exists(
  audit_temp_file
)) {
  stop(
    "Temporary merge-audit output file was not created.",
    call. = FALSE
  )
}

audit_temp_sha256 <- sha256_file(
  audit_temp_file
)


# ------------------------------------------------------------
# 23. Verify TEMPORARY audit output
#
# Audit contents contain strings/logicals only, so exact
# zero-tolerance round-trip remains appropriate here.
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

audit_readback_problems <- readr::problems(
  audit_readback
)

if (nrow(
  audit_readback_problems
) != 0L) {
  
  print(
    audit_readback_problems,
    n = Inf,
    width = 160
  )
  
  stop(
    "Temporary audit output has readr parsing problems.",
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
      "Temporary audit output changed during write/read-back. ",
      "Formal outputs were not promoted."
    ),
    call. = FALSE
  )
}


# ------------------------------------------------------------
# 24. Promote VERIFIED merged/audit pair
#
# Only here may formal R2_2_03 outputs be replaced.
# ------------------------------------------------------------

promotion_result <- promote_verified_pair(
  
  temp_merged_path =
    merged_temp_file,
  
  final_merged_path =
    output_file,
  
  expected_merged_sha256 =
    merged_temp_sha256,
  
  temp_audit_path =
    audit_temp_file,
  
  final_audit_path =
    audit_output_file,
  
  expected_audit_sha256 =
    audit_temp_sha256
)

merged_output_sha256 <-
  promotion_result$
  merged_sha256

audit_output_sha256 <-
  promotion_result$
  audit_sha256


# ------------------------------------------------------------
# 25. Final formal-output existence/hash gate
# ------------------------------------------------------------

if (!file.exists(
  output_file
)) {
  stop(
    "Formal merged output is missing after promotion.",
    call. = FALSE
  )
}

if (!file.exists(
  audit_output_file
)) {
  stop(
    "Formal audit output is missing after promotion.",
    call. = FALSE
  )
}

if (!identical(
  sha256_file(
    output_file
  ),
  merged_output_sha256
)) {
  stop(
    "Formal merged output SHA-256 changed after promotion.",
    call. = FALSE
  )
}

if (!identical(
  sha256_file(
    audit_output_file
  ),
  audit_output_sha256
)) {
  stop(
    "Formal audit output SHA-256 changed after promotion.",
    call. = FALSE
  )
}


# ------------------------------------------------------------
# 26. Final console report
# ------------------------------------------------------------

cat(
  "\n",
  paste(
    rep("=", 60),
    collapse = ""
  ),
  "\n",
  "R2.2 fuel-trade exposure panel merge completed\n",
  paste(
    rep("=", 60),
    collapse = ""
  ),
  "\n\n",
  sep = ""
)

cat(
  "Project root: ",
  normalizePath(
    project_root,
    winslash = "/",
    mustWork = TRUE
  ),
  "\n\n",
  
  sep = ""
)

cat(
  "Frozen main-panel input:\n",
  normalizePath(
    main_panel_path,
    winslash = "/",
    mustWork = TRUE
  ),
  "\n",
  
  "SHA-256: ",
  main_panel_sha256,
  "\n\n",
  
  sep = ""
)

cat(
  "Frozen monthly exposure input:\n",
  normalizePath(
    monthly_exposure_path,
    winslash = "/",
    mustWork = TRUE
  ),
  "\n",
  
  "SHA-256: ",
  monthly_exposure_sha256,
  "\n\n",
  
  sep = ""
)

cat(
  "Merged output:\n",
  normalizePath(
    output_file,
    winslash = "/",
    mustWork = TRUE
  ),
  "\n",
  
  "Merged output SHA-256: ",
  merged_output_sha256,
  "\n\n",
  
  sep = ""
)

cat(
  "Audit output:\n",
  normalizePath(
    audit_output_file,
    winslash = "/",
    mustWork = TRUE
  ),
  "\n",
  
  "Audit output SHA-256: ",
  audit_output_sha256,
  "\n\n",
  
  sep = ""
)

cat(
  "Rows before merge: ",
  nrow(
    original_main_panel
  ),
  "\n",
  
  "Rows after merge: ",
  nrow(
    merged_panel
  ),
  "\n",
  
  "Matched R2.2 rows: ",
  matched_rows,
  "\n",
  
  "Model-ready rows: ",
  sum(
    merged_model_ready
  ),
  "\n",
  
  "Rows outside model-ready window: ",
  sum(
    !merged_model_ready
  ),
  "\n",
  
  "Window exposure missing: ",
  window_exposure_missing,
  "\n",
  
  "Outside exposure non-missing: ",
  outside_exposure_nonmissing,
  "\n",
  
  "Total exposure non-missing: ",
  total_exposure_nonmissing,
  "\n",
  
  "Total exposure missing: ",
  total_exposure_missing,
  "\n",
  
  "Main readr problems: ",
  nrow(
    main_problems
  ),
  "\n",
  
  "Monthly readr problems: ",
  nrow(
    monthly_problems
  ),
  "\n",
  
  "Merged read-back problems: ",
  nrow(
    readback_problems
  ),
  "\n",
  
  "Audit read-back problems: ",
  nrow(
    audit_readback_problems
  ),
  "\n",
  
  "Original columns EXACTLY preserved in memory after join: ",
  original_columns_unchanged,
  "\n",
  
  "Original columns serialization-safe after merged read-back: ",
  readback_original_columns_serialization_safe,
  "\n",
  
  "Class/type/missingness preserved after merged read-back: ",
  readback_class_type_missingness_preserved,
  "\n",
  
  "Zero-tolerance double mismatch cells after serialization: ",
  readback_zero_tolerance_mismatch_cells,
  "\n",
  
  "Zero-tolerance mismatch columns: ",
  readback_zero_tolerance_mismatch_columns,
  "\n",
  
  "Maximum double relative serialization error: ",
  format(
    readback_max_relative_error,
    scientific = TRUE,
    digits = 17
  ),
  "\n",
  
  "Frozen double serialization tolerance: ",
  format(
    DOUBLE_SERIALIZATION_REL_TOL,
    scientific = TRUE,
    digits = 17
  ),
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
  audit_output,
  n = Inf,
  width = 160
)

cat(
  "\nR2_2_03 completed successfully.\n",
  "Formal merged and audit outputs were promoted only after temporary-file verification.\n",
  "No standardization, interaction construction, additional lagging, imputation, or regression was performed.\n",
  sep = ""
)