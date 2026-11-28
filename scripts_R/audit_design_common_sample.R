# ============================================================
# R2_2_05_audit_design_common_sample.R
#
# Purpose:
#   Audit the R2.2 alternative fuel-trade exposure design BEFORE
#   any coefficient estimation.
#
# Frozen input:
#   <package_root>/data/clean_data/panel_fuel_trade_exposure_standardized.csv
#
# Frozen SHA-256:
#   b12a032f3295416bf9dd38fdf7f24dc595f556010ddfb1becb99676f275f1aac
#
# ------------------------------------------------------------
# Authoritative Model B design
# ------------------------------------------------------------
#
# 1. FIRST restrict to model_ready_main == 1.
#
# 2. THEN, within the frozen 5,520-row balanced sample:
#
#      arrange(iso3, date)
#      group_by(iso3)
#      lead(ln_exr, h)
#      lp_response = lead(ln_exr, h) - ln_exr_lag1
#
# 3. Original B1:
#
#    Shock x EnergyExposure
#    EnergyExposure
#    dln_exr_lag1
#    dln_exr_lag2
#
# 4. Original B2:
#
#    Shock x EnergyExposure
#    EnergyExposure x GPT
#    Shock x EnergyExposure x GPT
#    EnergyExposure
#    dln_exr_lag1
#    dln_exr_lag2
#
# ------------------------------------------------------------
# R2.2 fuel replacement
# ------------------------------------------------------------
#
# Fuel B1:
#
#    Shock x FuelExposure
#    FuelExposure
#    dln_exr_lag1
#    dln_exr_lag2
#
# Fuel B2:
#
#    Shock x FuelExposure
#    FuelExposure x GPT
#    Shock x FuelExposure x GPT
#    FuelExposure
#    dln_exr_lag1
#    dln_exr_lag2
#
# ------------------------------------------------------------
# Unified common-sample contract
# ------------------------------------------------------------
#
# For each h = 0:12:
#
#   model_ready_main == 1
#       ->
#   construct lead / lp_response inside the 5,520-row sample
#       ->
#   construct fuel interaction terms from the frozen
#   fuel_trade_exposure_lag1y_z
#       ->
#   take complete cases over the UNION of baseline B2 and fuel B2
#   requirements, while retaining the explicit nonmissing guards used
#   by the authoritative make_lp_data()
#       ->
#   create ONE common_lp_data
#       ->
#   baseline B1 / baseline B2 / fuel B1 / fuel B2 all use exactly
#   this common_lp_data.
#
# ------------------------------------------------------------
# Legacy baseline interactions
# ------------------------------------------------------------
#
# The following baseline interaction columns are inherited frozen
# inputs from the authoritative Model B panel:
#
#   oil_supply_z_x_exposure_lag1y_z
#   oil_supply_z_x_exposure_lag1y_z_x_gpt_z
#
# They may have experienced historical construction and CSV
# serialization separately from their component columns.
#
# Therefore:
#
#   stored interaction
#       versus
#   currently stored components multiplied again
#
# is NOT required to satisfy the tolerance designed for a single
# current write/read serialization round trip.
#
# Their recomputed-vs-stored discrepancies are recorded only as
# informational C-class diagnostics.
#
# Later baseline reproduction / estimation must use the STORED
# frozen baseline interaction columns directly and must NOT
# reconstruct them from their components.
#
# ------------------------------------------------------------
# Natural-sample diagnostic
# ------------------------------------------------------------
#
# Before imposing the unified common sample, this script computes
# formula-specific natural complete-case key sets for:
#
#   baseline B1
#   baseline B2
#   fuel B1
#   fuel B2
#
# Their N and their difference from common_lp_data are reported.
#
# IMPORTANT:
#   natural_sample == common_sample is NOT a hard requirement.
#
# If equal:
#   the unified-sample restriction is non-binding.
#
# If different:
#   the report records how many observations the unified-sample rule
#   removes from that formula-specific natural sample.
#
# No specification is changed in either case.
#
# ------------------------------------------------------------
# Expected horizon sample
# ------------------------------------------------------------
#
#   total N_h       = 5520 - 20*h
#   per-country N_h = 276 - h
#
# Base / response dates:
#
#   first base date     = 2001-01
#   last base date      = 2023-12 minus h months
#   first response date = 2001-01 plus h months
#   last response date  = 2023-12
#
# All dates are month-start dates.
#
# Expected dates are derived from a frozen base::seq.Date()
# monthly sequence.
#
# ------------------------------------------------------------
# Design-diagnostic conditioning sets
# ------------------------------------------------------------
#
# CORRELATIONS:
#
#   Fuel-design columns are residualized against:
#
#       country fixed effects + date fixed effects ONLY.
#
# RANK / CONDITION NUMBER:
#
#   Fuel B1 / B2 design columns are residualized against:
#
#       country FE
#       date FE
#       dln_exr_lag1
#       dln_exr_lag2
#
#   For the B2 incremental block, Fuel B1 design columns are
#   additionally included in the nuisance span.
#
# ------------------------------------------------------------
# Design thresholds
# ------------------------------------------------------------
#
# NO economic outcome coefficient is estimated.
#
# Hard gates:
#
#   DESIGN_QR_TOL            = 1e-10
#   MIN_REL_RESID_NORM       = 1e-8
#   MIN_WITHIN_COUNTRY_SD    = 1e-8
#
# R2.2-specific fragility labels:
#
#   |TWFE-residualized correlation| >= 0.95 -> high
#   |TWFE-residualized correlation| >= 0.99 -> severe
#
#   normalized condition number > 30  -> elevated
#   normalized condition number > 100 -> high
#
# Fragility flags NEVER authorize variable deletion or
# specification changes.
#
# ------------------------------------------------------------
# Inference
# ------------------------------------------------------------
#
# This script performs NO inference.
#
# Later R2.2 estimation is frozen to:
#
#     vcov = ~ iso3 + date_fe
#
# i.e. country x month two-way clustering.
#
# Manuscript wording conflict is deferred to R2.9.
#
# ------------------------------------------------------------
# Outputs
# ------------------------------------------------------------
#
# 1. results/tables/
#      design_common_sample_by_horizon.csv
#
# 2. results/tables/
#      design_common_sample_audit.csv
#
# No new model panel is written.
# No coefficient regression is run.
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
  "tibble",
  "digest",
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


# ------------------------------------------------------------
# 1. Frozen constants
# ------------------------------------------------------------

EXPECTED_INPUT_SHA256 <- paste0(
  "b12a032f3295416bf9dd38fdf7f24dc5",
  "95f556010ddfb1becb99676f275f1aac"
)

EXPECTED_TOTAL_ROWS <- 6220L
EXPECTED_MAIN_ROWS <- 5520L
EXPECTED_OUTSIDE_ROWS <- 700L

EXPECTED_COUNTRIES <- 20L
EXPECTED_MAIN_MONTHS <- 276L

MODEL_START_DATE <- as.Date(
  "2001-01-01"
)

MODEL_END_DATE <- as.Date(
  "2023-12-01"
)

MAIN_MONTHS <- seq.Date(
  from = MODEL_START_DATE,
  to = MODEL_END_DATE,
  by = "month"
)

HORIZONS <- 0:12


FUEL_EXPOSURE <-
  "fuel_trade_exposure_lag1y_z"

FUEL_SHOCK_X_EXPOSURE <-
  "oil_supply_z_x_fuel_trade_exposure_lag1y_z"

FUEL_EXPOSURE_X_GPT <-
  "fuel_trade_exposure_lag1y_z_x_gpt_z"

FUEL_TRIPLE <-
  "oil_supply_z_x_fuel_trade_exposure_lag1y_z_x_gpt_z"

BASELINE_EXPOSURE_X_GPT <-
  "baseline_exposure_lag1y_z_x_gpt_z"


FUEL_INTERACTION_COLUMNS <- c(
  FUEL_SHOCK_X_EXPOSURE,
  FUEL_EXPOSURE_X_GPT,
  FUEL_TRIPLE
)


GENERATED_DESIGN_COLUMNS <- c(
  "ln_exr_lead_h",
  "response_date_h",
  "lp_response",
  "date_fe",
  BASELINE_EXPOSURE_X_GPT,
  FUEL_INTERACTION_COLUMNS
)


REQUIRED_INPUT_COLUMNS <- c(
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
  FUEL_EXPOSURE
)


DESIGN_QR_TOL <- 1e-10

MIN_REL_RESID_NORM <- 1e-8

MIN_WITHIN_COUNTRY_SD <- 1e-8

HIGH_ABS_CORR_THRESHOLD <- 0.95

SEVERE_ABS_CORR_THRESHOLD <- 0.99

KAPPA_ELEVATED_THRESHOLD <- 30

KAPPA_HIGH_THRESHOLD <- 100

DOUBLE_COMPARISON_REL_TOL <-
  32 * .Machine$double.eps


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


numeric_identity_summary <- function(
    observed,
    reference,
    rel_tol = DOUBLE_COMPARISON_REL_TOL) {
  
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
  
  if (!identical(
    is.finite(x),
    is.finite(y)
  )) {
    
    return(
      list(
        passed = FALSE,
        max_relative_error = Inf
      )
    )
  }
  
  nonfinite <- !is.finite(x)
  
  if (
    any(nonfinite) &&
    !all(
      x[nonfinite] ==
      y[nonfinite]
    )
  ) {
    
    return(
      list(
        passed = FALSE,
        max_relative_error = Inf
      )
    )
  }
  
  finite <- is.finite(x)
  
  if (!any(finite)) {
    
    return(
      list(
        passed = TRUE,
        max_relative_error = 0
      )
    )
  }
  
  x <- x[finite]
  y <- y[finite]
  
  abs_diff <- abs(
    x - y
  )
  
  scale_value <- pmax(
    abs(x),
    abs(y)
  )
  
  rel_error <- numeric(
    length(x)
  )
  
  zero_scale <- (
    scale_value == 0
  )
  
  rel_error[zero_scale] <- ifelse(
    abs_diff[zero_scale] == 0,
    0,
    Inf
  )
  
  rel_error[!zero_scale] <- (
    abs_diff[!zero_scale] /
      scale_value[!zero_scale]
  )
  
  max_rel_error <- max(
    rel_error
  )
  
  list(
    passed = (
      is.finite(max_rel_error) &&
        max_rel_error <= rel_tol
    ),
    
    max_relative_error =
      max_rel_error
  )
}


residualize_matrix <- function(
    target_matrix,
    nuisance_matrix) {
  
  target_matrix <- as.matrix(
    target_matrix
  )
  
  nuisance_matrix <- as.matrix(
    nuisance_matrix
  )
  
  if (is.null(
    colnames(target_matrix)
  )) {
    
    colnames(target_matrix) <- paste0(
      "x",
      seq_len(
        ncol(target_matrix)
      )
    )
  }
  
  fit <- stats::lm.fit(
    x = nuisance_matrix,
    y = target_matrix
  )
  
  residuals <- fit$residuals
  
  if (is.null(
    dim(residuals)
  )) {
    
    residuals <- matrix(
      residuals,
      ncol = 1L
    )
  }
  
  colnames(residuals) <-
    colnames(target_matrix)
  
  residuals
}


relative_residual_norms <- function(
    original_matrix,
    residual_matrix) {
  
  original_matrix <- as.matrix(
    original_matrix
  )
  
  residual_matrix <- as.matrix(
    residual_matrix
  )
  
  original_norm <- sqrt(
    colSums(
      original_matrix^2
    )
  )
  
  residual_norm <- sqrt(
    colSums(
      residual_matrix^2
    )
  )
  
  out <- rep(
    0,
    length(original_norm)
  )
  
  positive <- (
    original_norm > 0
  )
  
  out[positive] <- (
    residual_norm[positive] /
      original_norm[positive]
  )
  
  names(out) <- colnames(
    original_matrix
  )
  
  out
}


incremental_relative_norms <- function(
    base_conditional_residual,
    incremental_residual) {
  
  base_conditional_residual <-
    as.matrix(
      base_conditional_residual
    )
  
  incremental_residual <-
    as.matrix(
      incremental_residual
    )
  
  denominator <- sqrt(
    colSums(
      base_conditional_residual^2
    )
  )
  
  numerator <- sqrt(
    colSums(
      incremental_residual^2
    )
  )
  
  out <- rep(
    0,
    length(denominator)
  )
  
  positive <- (
    denominator > 0
  )
  
  out[positive] <- (
    numerator[positive] /
      denominator[positive]
  )
  
  names(out) <- colnames(
    base_conditional_residual
  )
  
  out
}


matrix_rank_tol <- function(
    x,
    tol = DESIGN_QR_TOL) {
  
  x <- as.matrix(x)
  
  as.integer(
    qr(
      x,
      tol = tol
    )$rank
  )
}


normalized_condition_number <- function(
    x,
    rank_tol = DESIGN_QR_TOL) {
  
  x <- as.matrix(x)
  
  if (ncol(x) == 0L) {
    
    return(
      NA_real_
    )
  }
  
  col_norms <- sqrt(
    colSums(
      x^2
    )
  )
  
  if (
    any(
      !is.finite(col_norms)
    ) ||
    any(
      col_norms <= 0
    )
  ) {
    
    return(
      Inf
    )
  }
  
  x_norm <- sweep(
    x,
    2,
    col_norms,
    "/"
  )
  
  singular_values <- svd(
    x_norm,
    nu = 0,
    nv = 0
  )$d
  
  if (
    length(singular_values) == 0L ||
    !all(
      is.finite(
        singular_values
      )
    )
  ) {
    
    return(
      Inf
    )
  }
  
  largest <- max(
    singular_values
  )
  
  smallest <- min(
    singular_values
  )
  
  if (
    largest <= 0 ||
    smallest <=
    rank_tol * largest
  ) {
    
    return(
      Inf
    )
  }
  
  largest / smallest
}


safe_cor_matrix <- function(x) {
  
  x <- as.matrix(x)
  
  if (ncol(x) < 2L) {
    
    return(
      matrix(
        NA_real_,
        nrow = ncol(x),
        ncol = ncol(x),
        dimnames = list(
          colnames(x),
          colnames(x)
        )
      )
    )
  }
  
  sds <- apply(
    x,
    2,
    stats::sd
  )
  
  if (
    any(
      !is.finite(sds)
    ) ||
    any(
      sds <= 0
    )
  ) {
    
    return(
      matrix(
        NA_real_,
        nrow = ncol(x),
        ncol = ncol(x),
        dimnames = list(
          colnames(x),
          colnames(x)
        )
      )
    )
  }
  
  stats::cor(
    x
  )
}


get_corr <- function(
    corr_matrix,
    col_a,
    col_b) {
  
  if (
    !col_a %in% rownames(corr_matrix) ||
    !col_b %in% colnames(corr_matrix)
  ) {
    
    return(
      NA_real_
    )
  }
  
  as.numeric(
    corr_matrix[
      col_a,
      col_b
    ]
  )
}


max_abs_offdiag_corr <- function(
    corr_matrix) {
  
  if (
    length(corr_matrix) == 0L ||
    all(is.na(corr_matrix))
  ) {
    
    return(
      NA_real_
    )
  }
  
  corr_matrix <- as.matrix(
    corr_matrix
  )
  
  diag(corr_matrix) <- NA_real_
  
  values <- abs(
    corr_matrix[
      is.finite(
        corr_matrix
      )
    ]
  )
  
  if (length(values) == 0L) {
    
    return(
      NA_real_
    )
  }
  
  max(values)
}


correlation_flag <- function(
    max_abs_corr) {
  
  if (
    length(max_abs_corr) != 1L ||
    is.na(max_abs_corr)
  ) {
    
    return(
      "undefined"
    )
  }
  
  if (
    max_abs_corr >=
    SEVERE_ABS_CORR_THRESHOLD
  ) {
    
    return(
      "severe"
    )
  }
  
  if (
    max_abs_corr >=
    HIGH_ABS_CORR_THRESHOLD
  ) {
    
    return(
      "high"
    )
  }
  
  "none"
}


kappa_flag <- function(
    kappas) {
  
  if (
    any(
      !is.finite(kappas)
    )
  ) {
    
    return(
      "rank_failure_or_nonfinite"
    )
  }
  
  max_kappa <- max(
    kappas
  )
  
  if (
    max_kappa >
    KAPPA_HIGH_THRESHOLD
  ) {
    
    return(
      "high"
    )
  }
  
  if (
    max_kappa >
    KAPPA_ELEVATED_THRESHOLD
  ) {
    
    return(
      "elevated"
    )
  }
  
  "none"
}


key_vector <- function(data) {
  
  paste(
    data$iso3,
    format(
      data$date,
      "%Y-%m-%d"
    ),
    sep = "||"
  )
}


eligible_key_vector <- function(
    data,
    vars) {
  
  keep <- stats::complete.cases(
    data[
      ,
      vars,
      drop = FALSE
    ]
  )
  
  key_vector(
    data[
      keep,
      ,
      drop = FALSE
    ]
  )
}


binding_horizon_text <- function(
    natural_n,
    common_n,
    horizon) {
  
  binding_h <- horizon[
    natural_n > common_n
  ]
  
  if (length(binding_h) == 0L) {
    
    return(
      "none"
    )
  }
  
  paste(
    binding_h,
    collapse = ", "
  )
}


compare_serialized_column <- function(
    original,
    readback,
    rel_tol = DOUBLE_COMPARISON_REL_TOL) {
  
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
    
    return(FALSE)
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
  
  result <- numeric_identity_summary(
    observed = readback,
    reference = original,
    rel_tol = rel_tol
  )
  
  result$passed
}


compare_serialized_data_frames <- function(
    original,
    readback,
    rel_tol = DOUBLE_COMPARISON_REL_TOL) {
  
  if (
    !identical(
      names(original),
      names(readback)
    ) ||
    nrow(original) != nrow(readback)
  ) {
    
    return(FALSE)
  }
  
  checks <- vapply(
    names(original),
    function(nm) {
      
      compare_serialized_column(
        original = original[[nm]],
        readback = readback[[nm]],
        rel_tol = rel_tol
      )
    },
    FUN.VALUE = logical(1)
  )
  
  all(
    checks
  )
}


promote_verified_pair <- function(
    temp_paths,
    final_paths,
    expected_hashes) {
  
  if (
    length(temp_paths) != 2L ||
    length(final_paths) != 2L ||
    length(expected_hashes) != 2L
  ) {
    
    stop(
      "R2_2_05 promotion requires exactly two output files.",
      call. = FALSE
    )
  }
  
  if (!all(
    file.exists(
      temp_paths
    )
  )) {
    
    stop(
      "At least one temporary R2_2_05 output is missing.",
      call. = FALSE
    )
  }
  
  old_exists <- file.exists(
    final_paths
  )
  
  backup_paths <- c(
    tempfile(
      pattern = ".R2_2_05_horizon_backup_",
      tmpdir = dirname(
        final_paths[[1]]
      )
    ),
    tempfile(
      pattern = ".R2_2_05_audit_backup_",
      tmpdir = dirname(
        final_paths[[2]]
      )
    )
  )
  
  backed_up <- c(
    FALSE,
    FALSE
  )
  
  promoted <- c(
    FALSE,
    FALSE
  )
  
  
  restore_previous <- function() {
    
    restore_errors <- character(0)
    
    for (i in 1:2) {
      
      if (
        promoted[[i]] &&
        file.exists(
          final_paths[[i]]
        )
      ) {
        
        ok_remove <- file.remove(
          final_paths[[i]]
        )
        
        if (!ok_remove) {
          
          restore_errors <- c(
            restore_errors,
            paste0(
              "Could not remove partially promoted output: ",
              final_paths[[i]]
            )
          )
        }
      }
    }
    
    for (i in 1:2) {
      
      if (
        backed_up[[i]] &&
        file.exists(
          backup_paths[[i]]
        )
      ) {
        
        ok_restore <- file.rename(
          backup_paths[[i]],
          final_paths[[i]]
        )
        
        if (!ok_restore) {
          
          restore_errors <- c(
            restore_errors,
            paste0(
              "Could not restore prior output: ",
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
  
  
  for (i in 1:2) {
    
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
              file.exists(
                backup_paths[[j]]
              )
            ) {
              
              ok_restore <- file.rename(
                backup_paths[[j]],
                final_paths[[j]]
              )
              
              if (!ok_restore) {
                
                stop(
                  paste0(
                    "Backup failed and prior output could not be restored: ",
                    final_paths[[j]]
                  ),
                  call. = FALSE
                )
              }
            }
          }
        }
        
        stop(
          paste0(
            "Could not back up existing formal output: ",
            final_paths[[i]]
          ),
          call. = FALSE
        )
      }
      
      backed_up[[i]] <- TRUE
    }
  }
  
  
  for (i in 1:2) {
    
    ok <- file.rename(
      temp_paths[[i]],
      final_paths[[i]]
    )
    
    if (!ok) {
      
      restore_previous()
      
      stop(
        paste0(
          "Could not promote verified temporary output: ",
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
  
  expected_hashes <- unname(
    expected_hashes
  )
  
  if (!identical(
    observed_hashes,
    expected_hashes
  )) {
    
    restore_previous()
    
    stop(
      "R2_2_05 promoted output SHA-256 verification failed.",
      call. = FALSE
    )
  }
  
  
  for (i in 1:2) {
    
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
          "Verified outputs are valid, but backup cleanup failed: ",
          backup_paths[[i]]
        )
      }
    }
  }
  
  observed_hashes
}


# ------------------------------------------------------------
# 3. Resolve revision root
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

script_rel <- "scripts_R/audit_design_common_sample.R"

canonical_script <- normalizePath(
  file.path(package_root, script_rel),
  winslash = "/",
  mustWork = TRUE
)

if (!identical(launch_script, canonical_script)) {
  stop("Launch file does not match canonical path.", call. = FALSE)
}


# ------------------------------------------------------------
# 4. Frozen paths
# ------------------------------------------------------------

input_file <- file.path(
  package_root,
  "data",
  "clean_data",
  "panel_fuel_trade_exposure_standardized.csv"
)

horizon_output_file <- file.path(
  package_root,
  "results",
  "tables",
  "design_common_sample_by_horizon.csv"
)

audit_output_file <- file.path(
  package_root,
  "results",
  "tables",
  "design_common_sample_audit.csv"
)


# ------------------------------------------------------------
# 5. Path / hash gates
# ------------------------------------------------------------

if (!file.exists(
  input_file
)) {
  
  stop(
    paste0(
      "Frozen R2_2_04 standardized panel not found:\n",
      input_file
    ),
    call. = FALSE
  )
}

if (!dir.exists(
  dirname(
    horizon_output_file
  )
)) {
  
  stop(
    paste0(
      "Output directory does not exist:\n",
      dirname(
        horizon_output_file
      )
    ),
    call. = FALSE
  )
}

input_sha256 <- sha256_file(
  input_file
)


# ------------------------------------------------------------
# 6. Read frozen standardized panel
# ------------------------------------------------------------

panel <- readr::read_csv(
  input_file,
  
  col_types = readr::cols(
    .default = readr::col_guess(),
    
    date =
      readr::col_date(
        format = "%Y-%m-%d"
      ),
    
    iso3 =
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

input_problems <- readr::problems(
  panel
)


# ------------------------------------------------------------
# 7. Frozen-input properties
# ------------------------------------------------------------

missing_required_columns <- setdiff(
  REQUIRED_INPUT_COLUMNS,
  names(panel)
)

preexisting_generated_columns <- intersect(
  GENERATED_DESIGN_COLUMNS,
  names(panel)
)

model_ready_valid <- (
  !anyNA(
    panel$model_ready_main
  ) &&
    all(
      panel$model_ready_main %in%
        c(0, 1)
    )
)

if (model_ready_valid) {
  
  main_flag <- (
    panel$model_ready_main == 1
  )
  
} else {
  
  main_flag <- rep(
    FALSE,
    nrow(panel)
  )
}

main_sample <- panel[
  main_flag,
  ,
  drop = FALSE
] |>
  dplyr::arrange(
    iso3,
    date
  )

main_key <- key_vector(
  main_sample
)

main_is_balanced <- (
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
      !main_flag
    ]
  )
)


# ------------------------------------------------------------
# 8. A-class frozen-input audit
# ------------------------------------------------------------

audit_A <- dplyr::bind_rows(
  
  make_audit_row(
    "A_independent_cross_check",
    "input_named_path_exists",
    "TRUE",
    format_bool(
      file.exists(input_file)
    ),
    file.exists(input_file)
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "input_sha256",
    EXPECTED_INPUT_SHA256,
    input_sha256,
    identical(
      input_sha256,
      EXPECTED_INPUT_SHA256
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
      length(
        missing_required_columns
      ) == 0L,
      "TRUE",
      paste(
        missing_required_columns,
        collapse = " | "
      )
    ),
    length(
      missing_required_columns
    ) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "generated_design_columns_not_preexisting",
    "TRUE",
    ifelse(
      length(
        preexisting_generated_columns
      ) == 0L,
      "TRUE",
      paste(
        preexisting_generated_columns,
        collapse = " | "
      )
    ),
    length(
      preexisting_generated_columns
    ) == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_month_sequence_length",
    as.character(
      EXPECTED_MAIN_MONTHS
    ),
    as.character(
      length(
        MAIN_MONTHS
      )
    ),
    length(
      MAIN_MONTHS
    ) ==
      EXPECTED_MAIN_MONTHS
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_month_sequence_first_date",
    as.character(
      MODEL_START_DATE
    ),
    as.character(
      MAIN_MONTHS[[1]]
    ),
    identical(
      MAIN_MONTHS[[1]],
      MODEL_START_DATE
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_month_sequence_last_date",
    as.character(
      MODEL_END_DATE
    ),
    as.character(
      MAIN_MONTHS[[EXPECTED_MAIN_MONTHS]]
    ),
    identical(
      MAIN_MONTHS[[EXPECTED_MAIN_MONTHS]],
      MODEL_END_DATE
    )
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "total_rows",
    as.character(
      EXPECTED_TOTAL_ROWS
    ),
    as.character(
      nrow(panel)
    ),
    nrow(panel) ==
      EXPECTED_TOTAL_ROWS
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
    "main_sample_rows",
    as.character(
      EXPECTED_MAIN_ROWS
    ),
    as.character(
      nrow(main_sample)
    ),
    nrow(main_sample) ==
      EXPECTED_MAIN_ROWS
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "outside_main_rows",
    as.character(
      EXPECTED_OUTSIDE_ROWS
    ),
    as.character(
      sum(!main_flag)
    ),
    sum(!main_flag) ==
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
    "main_sample_balanced",
    "TRUE",
    format_bool(
      main_is_balanced
    ),
    main_is_balanced
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "main_sample_key_unique",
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
    fuel_support_missing == 0L
  ),
  
  make_audit_row(
    "A_independent_cross_check",
    "fuel_z_outside_support_nonmissing",
    "0",
    as.character(
      fuel_outside_nonmissing
    ),
    fuel_outside_nonmissing == 0L
  )
)

stop_if_failed(
  audit_A,
  "R2.2_05 frozen-input audit"
)


# ------------------------------------------------------------
# 9. Frozen LEGACY baseline interaction identity diagnostics
#
# IMPORTANT:
#
# These baseline interaction columns are legacy frozen inputs.
#
# They may have experienced earlier construction and CSV
# serialization independently from their component columns.
#
# Therefore, recomputing the products from the currently stored
# components and comparing them with the ONE-round-trip
# serialization tolerance is NOT a valid hard gate.
#
# These diagnostics are INFORMATIONAL ONLY.
#
# Later baseline reproduction / estimation must use the stored
# frozen interaction columns directly.
# ------------------------------------------------------------

baseline_b1_identity <-
  numeric_identity_summary(
    observed =
      main_sample$
      oil_supply_z_x_exposure_lag1y_z,
    
    reference =
      main_sample$
      oil_supply_shock_z *
      main_sample$
      energy_exposure_lag1y_z
  )

baseline_triple_identity <-
  numeric_identity_summary(
    observed =
      main_sample$
      oil_supply_z_x_exposure_lag1y_z_x_gpt_z,
    
    reference =
      main_sample$
      oil_supply_shock_z *
      main_sample$
      energy_exposure_lag1y_z *
      main_sample$
      gpt_z
  )


# No B-class hard gate is created for these legacy identities.

audit_B_global <- tibble::tibble(
  audit_class = character(),
  check_id = character(),
  expected = character(),
  observed = character(),
  passed = logical()
)


# ------------------------------------------------------------
# 10. Model variable sets
# ------------------------------------------------------------

baseline_b1_vars <- c(
  "lp_response",
  "oil_supply_z_x_exposure_lag1y_z",
  "energy_exposure_lag1y_z",
  "dln_exr_lag1",
  "dln_exr_lag2"
)

baseline_b2_vars <- c(
  "lp_response",
  "oil_supply_z_x_exposure_lag1y_z",
  BASELINE_EXPOSURE_X_GPT,
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z",
  "energy_exposure_lag1y_z",
  "dln_exr_lag1",
  "dln_exr_lag2"
)

fuel_b1_vars <- c(
  "lp_response",
  FUEL_SHOCK_X_EXPOSURE,
  FUEL_EXPOSURE,
  "dln_exr_lag1",
  "dln_exr_lag2"
)

fuel_b2_vars <- c(
  "lp_response",
  FUEL_SHOCK_X_EXPOSURE,
  FUEL_EXPOSURE_X_GPT,
  FUEL_TRIPLE,
  FUEL_EXPOSURE,
  "dln_exr_lag1",
  "dln_exr_lag2"
)


common_union_vars <- c(
  
  "response_date_h",
  "ln_exr_lag1",
  "lp_response",
  "oil_supply_shock_z",
  "gpt_z",
  
  "energy_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z",
  BASELINE_EXPOSURE_X_GPT,
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z",
  
  FUEL_EXPOSURE,
  FUEL_SHOCK_X_EXPOSURE,
  FUEL_EXPOSURE_X_GPT,
  FUEL_TRIPLE,
  
  "dln_exr_lag1",
  "dln_exr_lag2"
)


# ------------------------------------------------------------
# 11. Horizon loop
# ------------------------------------------------------------

horizon_rows <- vector(
  "list",
  length(HORIZONS)
)

horizon_audit_rows <- vector(
  "list",
  length(HORIZONS)
)


for (index in seq_along(
  HORIZONS
)) {
  
  h <- HORIZONS[[index]]
  
  
  expected_n <- (
    EXPECTED_MAIN_ROWS -
      EXPECTED_COUNTRIES * h
  )
  
  expected_n_per_country <- (
    EXPECTED_MAIN_MONTHS -
      h
  )
  
  expected_last_base_date <-
    MAIN_MONTHS[
      EXPECTED_MAIN_MONTHS - h
    ]
  
  expected_first_response_date <-
    MAIN_MONTHS[
      1L + h
    ]
  
  
  h_data <- main_sample |>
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
          h
        ),
      
      response_date_h =
        dplyr::lead(
          date,
          h
        ),
      
      lp_response =
        ln_exr_lead_h -
        ln_exr_lag1
      
    ) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      
      date_fe =
        lubridate::year(date) *
        100L +
        lubridate::month(date),
      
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
    )
  
  
  # ----------------------------------------------------------
  # NEW fuel interaction identities
  #
  # These are constructed in THIS script from CURRENT frozen
  # operands, so the pre-frozen machine-scale hard tolerance
  # remains applicable.
  # ----------------------------------------------------------
  
  fuel_b1_identity <-
    numeric_identity_summary(
      observed =
        h_data[[FUEL_SHOCK_X_EXPOSURE]],
      
      reference =
        h_data$
        oil_supply_shock_z *
        h_data[[FUEL_EXPOSURE]]
    )
  
  fuel_x_gpt_identity <-
    numeric_identity_summary(
      observed =
        h_data[[FUEL_EXPOSURE_X_GPT]],
      
      reference =
        h_data[[FUEL_EXPOSURE]] *
        h_data$gpt_z
    )
  
  fuel_triple_identity <-
    numeric_identity_summary(
      observed =
        h_data[[FUEL_TRIPLE]],
      
      reference =
        h_data$
        oil_supply_shock_z *
        h_data[[FUEL_EXPOSURE]] *
        h_data$gpt_z
    )
  
  
  # ----------------------------------------------------------
  # Natural formula-specific samples
  # ----------------------------------------------------------
  
  natural_baseline_b1_keys <- eligible_key_vector(
    h_data,
    baseline_b1_vars
  )
  
  natural_baseline_b2_keys <- eligible_key_vector(
    h_data,
    baseline_b2_vars
  )
  
  natural_fuel_b1_keys <- eligible_key_vector(
    h_data,
    fuel_b1_vars
  )
  
  natural_fuel_b2_keys <- eligible_key_vector(
    h_data,
    fuel_b2_vars
  )
  
  
  # ----------------------------------------------------------
  # ONE unified common sample
  # ----------------------------------------------------------
  
  common_complete <- stats::complete.cases(
    h_data[
      ,
      common_union_vars,
      drop = FALSE
    ]
  )
  
  common_lp_data <- h_data[
    common_complete,
    ,
    drop = FALSE
  ] |>
    dplyr::arrange(
      iso3,
      date
    )
  
  common_keys <- key_vector(
    common_lp_data
  )
  
  
  # ----------------------------------------------------------
  # Natural-vs-common diagnostics
  # ----------------------------------------------------------
  
  natural_baseline_b1_n <- length(
    natural_baseline_b1_keys
  )
  
  natural_baseline_b2_n <- length(
    natural_baseline_b2_keys
  )
  
  natural_fuel_b1_n <- length(
    natural_fuel_b1_keys
  )
  
  natural_fuel_b2_n <- length(
    natural_fuel_b2_keys
  )
  
  
  natural_baseline_b1_equals_common <- identical(
    natural_baseline_b1_keys,
    common_keys
  )
  
  natural_baseline_b2_equals_common <- identical(
    natural_baseline_b2_keys,
    common_keys
  )
  
  natural_fuel_b1_equals_common <- identical(
    natural_fuel_b1_keys,
    common_keys
  )
  
  natural_fuel_b2_equals_common <- identical(
    natural_fuel_b2_keys,
    common_keys
  )
  
  
  natural_baseline_b1_extra_vs_common <- length(
    setdiff(
      natural_baseline_b1_keys,
      common_keys
    )
  )
  
  natural_baseline_b2_extra_vs_common <- length(
    setdiff(
      natural_baseline_b2_keys,
      common_keys
    )
  )
  
  natural_fuel_b1_extra_vs_common <- length(
    setdiff(
      natural_fuel_b1_keys,
      common_keys
    )
  )
  
  natural_fuel_b2_extra_vs_common <- length(
    setdiff(
      natural_fuel_b2_keys,
      common_keys
    )
  )
  
  
  common_subset_of_all_natural_samples <- (
    all(
      common_keys %in%
        natural_baseline_b1_keys
    ) &&
      all(
        common_keys %in%
          natural_baseline_b2_keys
      ) &&
      all(
        common_keys %in%
          natural_fuel_b1_keys
      ) &&
      all(
        common_keys %in%
          natural_fuel_b2_keys
      )
  )
  
  
  natural_all_four_key_sets_identical <- (
    identical(
      natural_baseline_b1_keys,
      natural_baseline_b2_keys
    ) &&
      identical(
        natural_baseline_b1_keys,
        natural_fuel_b1_keys
      ) &&
      identical(
        natural_baseline_b1_keys,
        natural_fuel_b2_keys
      )
  )
  
  
  # ----------------------------------------------------------
  # Constrained checks inside common_lp_data
  # ----------------------------------------------------------
  
  constrained_baseline_b1_keys <- eligible_key_vector(
    common_lp_data,
    baseline_b1_vars
  )
  
  constrained_baseline_b2_keys <- eligible_key_vector(
    common_lp_data,
    baseline_b2_vars
  )
  
  constrained_fuel_b1_keys <- eligible_key_vector(
    common_lp_data,
    fuel_b1_vars
  )
  
  constrained_fuel_b2_keys <- eligible_key_vector(
    common_lp_data,
    fuel_b2_vars
  )
  
  
  constrained_baseline_b1_equals_common <- identical(
    constrained_baseline_b1_keys,
    common_keys
  )
  
  constrained_baseline_b2_equals_common <- identical(
    constrained_baseline_b2_keys,
    common_keys
  )
  
  constrained_fuel_b1_equals_common <- identical(
    constrained_fuel_b1_keys,
    common_keys
  )
  
  constrained_fuel_b2_equals_common <- identical(
    constrained_fuel_b2_keys,
    common_keys
  )
  
  
  all_constrained_key_sets_equal_common <- (
    constrained_baseline_b1_equals_common &&
      constrained_baseline_b2_equals_common &&
      constrained_fuel_b1_equals_common &&
      constrained_fuel_b2_equals_common
  )
  
  
  # ----------------------------------------------------------
  # Date / balance diagnostics
  # ----------------------------------------------------------
  
  country_counts <- common_lp_data |>
    dplyr::count(
      iso3,
      name = "n_country"
    )
  
  min_n_country <- min(
    country_counts$n_country
  )
  
  max_n_country <- max(
    country_counts$n_country
  )
  
  n_base_months <- dplyr::n_distinct(
    common_lp_data$date
  )
  
  n_response_months <- dplyr::n_distinct(
    common_lp_data$response_date_h
  )
  
  first_base_date <- min(
    common_lp_data$date
  )
  
  last_base_date <- max(
    common_lp_data$date
  )
  
  first_response_date <- min(
    common_lp_data$response_date_h
  )
  
  last_response_date <- max(
    common_lp_data$response_date_h
  )
  
  
  # ----------------------------------------------------------
  # Within-country variation
  # ----------------------------------------------------------
  
  within_country_sd <- common_lp_data |>
    dplyr::group_by(
      iso3
    ) |>
    dplyr::summarise(
      within_sd =
        stats::sd(
          .data[[FUEL_EXPOSURE]]
        ),
      .groups = "drop"
    )
  
  min_within_country_sd <- min(
    within_country_sd$within_sd
  )
  
  within_country_variation_pass <- (
    is.finite(
      min_within_country_sd
    ) &&
      min_within_country_sd >
      MIN_WITHIN_COUNTRY_SD
  )
  
  
  # ----------------------------------------------------------
  # Design matrices
  # ----------------------------------------------------------
  
  fuel_b1_design_cols <- c(
    FUEL_EXPOSURE,
    FUEL_SHOCK_X_EXPOSURE
  )
  
  fuel_b2_new_cols <- c(
    FUEL_EXPOSURE_X_GPT,
    FUEL_TRIPLE
  )
  
  fuel_b2_full_cols <- c(
    fuel_b1_design_cols,
    fuel_b2_new_cols
  )
  
  
  # Correlations:
  # country FE + date FE only.
  
  fe_matrix <- stats::model.matrix(
    ~ factor(iso3) +
      factor(date_fe),
    data = common_lp_data
  )
  
  
  # Rank / kappa:
  # country FE + date FE + baseline FX controls.
  
  fe_control_matrix <- stats::model.matrix(
    ~ factor(iso3) +
      factor(date_fe) +
      dln_exr_lag1 +
      dln_exr_lag2,
    data = common_lp_data
  )
  
  
  fuel_b2_full_matrix <- as.matrix(
    common_lp_data[
      ,
      fuel_b2_full_cols,
      drop = FALSE
    ]
  )
  
  fuel_b1_matrix <- fuel_b2_full_matrix[
    ,
    fuel_b1_design_cols,
    drop = FALSE
  ]
  
  fuel_b2_new_matrix <- fuel_b2_full_matrix[
    ,
    fuel_b2_new_cols,
    drop = FALSE
  ]
  
  
  # ----------------------------------------------------------
  # TWFE-only residualized correlations
  # ----------------------------------------------------------
  
  twfe_resid_full <- residualize_matrix(
    target_matrix =
      fuel_b2_full_matrix,
    
    nuisance_matrix =
      fe_matrix
  )
  
  twfe_corr <- safe_cor_matrix(
    twfe_resid_full
  )
  
  corr_twfe_fuel_shockxfuel <- get_corr(
    twfe_corr,
    FUEL_EXPOSURE,
    FUEL_SHOCK_X_EXPOSURE
  )
  
  corr_twfe_fuel_fuelxgpt <- get_corr(
    twfe_corr,
    FUEL_EXPOSURE,
    FUEL_EXPOSURE_X_GPT
  )
  
  corr_twfe_fuel_triple <- get_corr(
    twfe_corr,
    FUEL_EXPOSURE,
    FUEL_TRIPLE
  )
  
  corr_twfe_shockxfuel_fuelxgpt <- get_corr(
    twfe_corr,
    FUEL_SHOCK_X_EXPOSURE,
    FUEL_EXPOSURE_X_GPT
  )
  
  corr_twfe_shockxfuel_triple <- get_corr(
    twfe_corr,
    FUEL_SHOCK_X_EXPOSURE,
    FUEL_TRIPLE
  )
  
  corr_twfe_fuelxgpt_triple <- get_corr(
    twfe_corr,
    FUEL_EXPOSURE_X_GPT,
    FUEL_TRIPLE
  )
  
  max_abs_twfe_corr_b2 <- max_abs_offdiag_corr(
    twfe_corr
  )
  
  
  # ----------------------------------------------------------
  # Rank / kappa conditional on FE + FX controls
  # ----------------------------------------------------------
  
  conditional_resid_full <- residualize_matrix(
    target_matrix =
      fuel_b2_full_matrix,
    
    nuisance_matrix =
      fe_control_matrix
  )
  
  conditional_resid_b1 <- conditional_resid_full[
    ,
    fuel_b1_design_cols,
    drop = FALSE
  ]
  
  
  b1_relative_norms <- relative_residual_norms(
    original_matrix =
      fuel_b1_matrix,
    
    residual_matrix =
      conditional_resid_b1
  )
  
  b2_full_relative_norms <- relative_residual_norms(
    original_matrix =
      fuel_b2_full_matrix,
    
    residual_matrix =
      conditional_resid_full
  )
  
  
  b1_rank <- matrix_rank_tol(
    conditional_resid_b1
  )
  
  b2_full_rank <- matrix_rank_tol(
    conditional_resid_full
  )
  
  b1_kappa <- normalized_condition_number(
    conditional_resid_b1
  )
  
  b2_full_kappa <- normalized_condition_number(
    conditional_resid_full
  )
  
  
  # ----------------------------------------------------------
  # B2 incremental block beyond B1
  # ----------------------------------------------------------
  
  b2_increment_nuisance <- cbind(
    fe_control_matrix,
    fuel_b1_matrix
  )
  
  b2_increment_resid <- residualize_matrix(
    target_matrix =
      fuel_b2_new_matrix,
    
    nuisance_matrix =
      b2_increment_nuisance
  )
  
  conditional_new_before_b1 <- conditional_resid_full[
    ,
    fuel_b2_new_cols,
    drop = FALSE
  ]
  
  b2_increment_relative_norms <-
    incremental_relative_norms(
      base_conditional_residual =
        conditional_new_before_b1,
      
      incremental_residual =
        b2_increment_resid
    )
  
  b2_increment_rank <- matrix_rank_tol(
    b2_increment_resid
  )
  
  b2_increment_kappa <- normalized_condition_number(
    b2_increment_resid
  )
  
  
  # ----------------------------------------------------------
  # Hard design gates
  # ----------------------------------------------------------
  
  b1_min_relative_residual_norm <- min(
    b1_relative_norms
  )
  
  b2_full_min_relative_residual_norm <- min(
    b2_full_relative_norms
  )
  
  b2_increment_min_relative_residual_norm <- min(
    b2_increment_relative_norms
  )
  
  
  b1_nonzero_pass <- (
    is.finite(
      b1_min_relative_residual_norm
    ) &&
      b1_min_relative_residual_norm >
      MIN_REL_RESID_NORM
  )
  
  b2_full_nonzero_pass <- (
    is.finite(
      b2_full_min_relative_residual_norm
    ) &&
      b2_full_min_relative_residual_norm >
      MIN_REL_RESID_NORM
  )
  
  b2_increment_nonzero_pass <- (
    is.finite(
      b2_increment_min_relative_residual_norm
    ) &&
      b2_increment_min_relative_residual_norm >
      MIN_REL_RESID_NORM
  )
  
  
  b1_rank_pass <- (
    b1_rank == 2L
  )
  
  b2_full_rank_pass <- (
    b2_full_rank == 4L
  )
  
  b2_increment_rank_pass <- (
    b2_increment_rank == 2L
  )
  
  
  condition_numbers_finite <- all(
    is.finite(
      c(
        b1_kappa,
        b2_full_kappa,
        b2_increment_kappa
      )
    )
  )
  
  
  corr_fragility <- correlation_flag(
    max_abs_twfe_corr_b2
  )
  
  kappa_fragility <- kappa_flag(
    c(
      b1_kappa,
      b2_full_kappa,
      b2_increment_kappa
    )
  )
  
  
  # ----------------------------------------------------------
  # Horizon summary
  # ----------------------------------------------------------
  
  horizon_rows[[index]] <- tibble::tibble(
    
    horizon =
      as.numeric(h),
    
    expected_n =
      as.numeric(expected_n),
    
    common_n =
      as.numeric(
        nrow(common_lp_data)
      ),
    
    n_countries =
      as.numeric(
        dplyr::n_distinct(
          common_lp_data$iso3
        )
      ),
    
    expected_n_per_country =
      as.numeric(
        expected_n_per_country
      ),
    
    min_n_per_country =
      as.numeric(
        min_n_country
      ),
    
    max_n_per_country =
      as.numeric(
        max_n_country
      ),
    
    n_base_months =
      as.numeric(
        n_base_months
      ),
    
    n_response_months =
      as.numeric(
        n_response_months
      ),
    
    first_base_date =
      first_base_date,
    
    last_base_date =
      last_base_date,
    
    first_response_date =
      first_response_date,
    
    last_response_date =
      last_response_date,
    
    
    natural_baseline_b1_n =
      as.numeric(
        natural_baseline_b1_n
      ),
    
    natural_baseline_b2_n =
      as.numeric(
        natural_baseline_b2_n
      ),
    
    natural_fuel_b1_n =
      as.numeric(
        natural_fuel_b1_n
      ),
    
    natural_fuel_b2_n =
      as.numeric(
        natural_fuel_b2_n
      ),
    
    natural_baseline_b1_equals_common =
      natural_baseline_b1_equals_common,
    
    natural_baseline_b2_equals_common =
      natural_baseline_b2_equals_common,
    
    natural_fuel_b1_equals_common =
      natural_fuel_b1_equals_common,
    
    natural_fuel_b2_equals_common =
      natural_fuel_b2_equals_common,
    
    natural_baseline_b1_extra_vs_common =
      as.numeric(
        natural_baseline_b1_extra_vs_common
      ),
    
    natural_baseline_b2_extra_vs_common =
      as.numeric(
        natural_baseline_b2_extra_vs_common
      ),
    
    natural_fuel_b1_extra_vs_common =
      as.numeric(
        natural_fuel_b1_extra_vs_common
      ),
    
    natural_fuel_b2_extra_vs_common =
      as.numeric(
        natural_fuel_b2_extra_vs_common
      ),
    
    natural_all_four_key_sets_identical =
      natural_all_four_key_sets_identical,
    
    
    constrained_baseline_b1_equals_common =
      constrained_baseline_b1_equals_common,
    
    constrained_baseline_b2_equals_common =
      constrained_baseline_b2_equals_common,
    
    constrained_fuel_b1_equals_common =
      constrained_fuel_b1_equals_common,
    
    constrained_fuel_b2_equals_common =
      constrained_fuel_b2_equals_common,
    
    all_constrained_key_sets_equal_common =
      all_constrained_key_sets_equal_common,
    
    
    min_within_country_sd_fuel =
      as.numeric(
        min_within_country_sd
      ),
    
    b1_rank =
      as.numeric(
        b1_rank
      ),
    
    b1_expected_rank =
      2,
    
    b1_rel_norm_fuel =
      as.numeric(
        b1_relative_norms[
          FUEL_EXPOSURE
        ]
      ),
    
    b1_rel_norm_shock_x_fuel =
      as.numeric(
        b1_relative_norms[
          FUEL_SHOCK_X_EXPOSURE
        ]
      ),
    
    b1_min_relative_residual_norm =
      as.numeric(
        b1_min_relative_residual_norm
      ),
    
    b1_normalized_condition_number =
      as.numeric(
        b1_kappa
      ),
    
    b2_full_rank =
      as.numeric(
        b2_full_rank
      ),
    
    b2_expected_rank =
      4,
    
    b2_full_min_relative_residual_norm =
      as.numeric(
        b2_full_min_relative_residual_norm
      ),
    
    b2_normalized_condition_number =
      as.numeric(
        b2_full_kappa
      ),
    
    b2_increment_rank =
      as.numeric(
        b2_increment_rank
      ),
    
    b2_increment_expected_rank =
      2,
    
    b2_increment_rel_norm_fuel_x_gpt =
      as.numeric(
        b2_increment_relative_norms[
          FUEL_EXPOSURE_X_GPT
        ]
      ),
    
    b2_increment_rel_norm_triple =
      as.numeric(
        b2_increment_relative_norms[
          FUEL_TRIPLE
        ]
      ),
    
    b2_increment_min_relative_residual_norm =
      as.numeric(
        b2_increment_min_relative_residual_norm
      ),
    
    b2_increment_normalized_condition_number =
      as.numeric(
        b2_increment_kappa
      ),
    
    corr_twfe_fuel_shockxfuel =
      as.numeric(
        corr_twfe_fuel_shockxfuel
      ),
    
    corr_twfe_fuel_fuelxgpt =
      as.numeric(
        corr_twfe_fuel_fuelxgpt
      ),
    
    corr_twfe_fuel_triple =
      as.numeric(
        corr_twfe_fuel_triple
      ),
    
    corr_twfe_shockxfuel_fuelxgpt =
      as.numeric(
        corr_twfe_shockxfuel_fuelxgpt
      ),
    
    corr_twfe_shockxfuel_triple =
      as.numeric(
        corr_twfe_shockxfuel_triple
      ),
    
    corr_twfe_fuelxgpt_triple =
      as.numeric(
        corr_twfe_fuelxgpt_triple
      ),
    
    max_abs_twfe_corr_b2 =
      as.numeric(
        max_abs_twfe_corr_b2
      ),
    
    correlation_fragility_flag =
      corr_fragility,
    
    condition_number_fragility_flag =
      kappa_fragility
  )
  
  
  # ----------------------------------------------------------
  # Horizon HARD audit
  # ----------------------------------------------------------
  
  horizon_audit_rows[[index]] <- dplyr::bind_rows(
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_fuel_shock_x_exposure_identity"
      ),
      paste0(
        "max relative error <= ",
        format(
          DOUBLE_COMPARISON_REL_TOL,
          scientific = TRUE,
          digits = 17
        )
      ),
      format(
        fuel_b1_identity$
          max_relative_error,
        scientific = TRUE,
        digits = 17
      ),
      fuel_b1_identity$passed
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
        format(
          DOUBLE_COMPARISON_REL_TOL,
          scientific = TRUE,
          digits = 17
        )
      ),
      format(
        fuel_x_gpt_identity$
          max_relative_error,
        scientific = TRUE,
        digits = 17
      ),
      fuel_x_gpt_identity$passed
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
        format(
          DOUBLE_COMPARISON_REL_TOL,
          scientific = TRUE,
          digits = 17
        )
      ),
      format(
        fuel_triple_identity$
          max_relative_error,
        scientific = TRUE,
        digits = 17
      ),
      fuel_triple_identity$passed
    ),
    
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
        nrow(common_lp_data)
      ),
      nrow(common_lp_data) ==
        expected_n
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
        "_per_country_n_min"
      ),
      as.character(
        expected_n_per_country
      ),
      as.character(
        min_n_country
      ),
      min_n_country ==
        expected_n_per_country
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_per_country_n_max"
      ),
      as.character(
        expected_n_per_country
      ),
      as.character(
        max_n_country
      ),
      max_n_country ==
        expected_n_per_country
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_base_month_count"
      ),
      as.character(
        expected_n_per_country
      ),
      as.character(
        n_base_months
      ),
      n_base_months ==
        expected_n_per_country
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_response_month_count"
      ),
      as.character(
        expected_n_per_country
      ),
      as.character(
        n_response_months
      ),
      n_response_months ==
        expected_n_per_country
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
        !anyDuplicated(
          common_keys
        )
      ),
      !anyDuplicated(
        common_keys
      )
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_common_sample_subset_of_each_natural_sample"
      ),
      "TRUE",
      format_bool(
        common_subset_of_all_natural_samples
      ),
      common_subset_of_all_natural_samples
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_constrained_baseline_b1_equals_common"
      ),
      "TRUE",
      format_bool(
        constrained_baseline_b1_equals_common
      ),
      constrained_baseline_b1_equals_common
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_constrained_baseline_b2_equals_common"
      ),
      "TRUE",
      format_bool(
        constrained_baseline_b2_equals_common
      ),
      constrained_baseline_b2_equals_common
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_constrained_fuel_b1_equals_common"
      ),
      "TRUE",
      format_bool(
        constrained_fuel_b1_equals_common
      ),
      constrained_fuel_b1_equals_common
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_constrained_fuel_b2_equals_common"
      ),
      "TRUE",
      format_bool(
        constrained_fuel_b2_equals_common
      ),
      constrained_fuel_b2_equals_common
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_all_constrained_key_sets_equal_common"
      ),
      "TRUE",
      format_bool(
        all_constrained_key_sets_equal_common
      ),
      all_constrained_key_sets_equal_common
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
        first_base_date
      ),
      identical(
        first_base_date,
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
        expected_last_base_date
      ),
      as.character(
        last_base_date
      ),
      identical(
        last_base_date,
        expected_last_base_date
      )
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_first_response_date"
      ),
      as.character(
        expected_first_response_date
      ),
      as.character(
        first_response_date
      ),
      identical(
        first_response_date,
        expected_first_response_date
      )
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_last_response_date"
      ),
      as.character(
        MODEL_END_DATE
      ),
      as.character(
        last_response_date
      ),
      identical(
        last_response_date,
        MODEL_END_DATE
      )
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_fuel_within_country_variation"
      ),
      paste0(
        "minimum country SD > ",
        format(
          MIN_WITHIN_COUNTRY_SD,
          scientific = TRUE,
          digits = 17
        )
      ),
      format(
        min_within_country_sd,
        scientific = TRUE,
        digits = 17
      ),
      within_country_variation_pass
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_fuel_b1_rank"
      ),
      "2",
      as.character(
        b1_rank
      ),
      b1_rank_pass
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_fuel_b1_min_relative_residual_norm"
      ),
      paste0(
        "> ",
        format(
          MIN_REL_RESID_NORM,
          scientific = TRUE,
          digits = 17
        )
      ),
      format(
        b1_min_relative_residual_norm,
        scientific = TRUE,
        digits = 17
      ),
      b1_nonzero_pass
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_fuel_b2_full_rank"
      ),
      "4",
      as.character(
        b2_full_rank
      ),
      b2_full_rank_pass
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_fuel_b2_full_min_relative_residual_norm"
      ),
      paste0(
        "> ",
        format(
          MIN_REL_RESID_NORM,
          scientific = TRUE,
          digits = 17
        )
      ),
      format(
        b2_full_min_relative_residual_norm,
        scientific = TRUE,
        digits = 17
      ),
      b2_full_nonzero_pass
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_fuel_b2_increment_rank_beyond_b1"
      ),
      "2",
      as.character(
        b2_increment_rank
      ),
      b2_increment_rank_pass
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_fuel_b2_increment_min_relative_residual_norm"
      ),
      paste0(
        "> ",
        format(
          MIN_REL_RESID_NORM,
          scientific = TRUE,
          digits = 17
        )
      ),
      format(
        b2_increment_min_relative_residual_norm,
        scientific = TRUE,
        digits = 17
      ),
      b2_increment_nonzero_pass
    ),
    
    make_audit_row(
      "B_construction_self_consistency",
      paste0(
        "h",
        h,
        "_normalized_condition_numbers_finite"
      ),
      "TRUE",
      format_bool(
        condition_numbers_finite
      ),
      condition_numbers_finite
    )
  )
}


# ------------------------------------------------------------
# 12. Assemble horizon results
# ------------------------------------------------------------

horizon_output <- dplyr::bind_rows(
  horizon_rows
) |>
  dplyr::arrange(
    horizon
  )

audit_B_horizon <- dplyr::bind_rows(
  horizon_audit_rows
)

stop_if_failed(
  audit_B_horizon,
  "R2.2_05 horizon/sample/design audit"
)

audit_B <- dplyr::bind_rows(
  audit_B_global,
  audit_B_horizon
)


# ------------------------------------------------------------
# 13. Natural-sample binding summaries
# ------------------------------------------------------------

baseline_b1_binding_horizons <- binding_horizon_text(
  natural_n =
    horizon_output$natural_baseline_b1_n,
  
  common_n =
    horizon_output$common_n,
  
  horizon =
    horizon_output$horizon
)

baseline_b2_binding_horizons <- binding_horizon_text(
  natural_n =
    horizon_output$natural_baseline_b2_n,
  
  common_n =
    horizon_output$common_n,
  
  horizon =
    horizon_output$horizon
)

fuel_b1_binding_horizons <- binding_horizon_text(
  natural_n =
    horizon_output$natural_fuel_b1_n,
  
  common_n =
    horizon_output$common_n,
  
  horizon =
    horizon_output$horizon
)

fuel_b2_binding_horizons <- binding_horizon_text(
  natural_n =
    horizon_output$natural_fuel_b2_n,
  
  common_n =
    horizon_output$common_n,
  
  horizon =
    horizon_output$horizon
)


# ------------------------------------------------------------
# 14. C-class interpretation / governance
# ------------------------------------------------------------

audit_C <- dplyr::bind_rows(
  
  # ----------------------------------------------------------
  # Legacy baseline identity diagnostics
  # ----------------------------------------------------------
  
  make_audit_row(
    "C_successful_bookkeeping",
    "legacy_baseline_shock_x_exposure_identity_diagnostic",
    paste0(
      "informational only; frozen legacy interaction is read directly ",
      "and is not required to satisfy the one-round-trip serialization ",
      "tolerance"
    ),
    paste0(
      "recomputed-vs-stored max relative error = ",
      format(
        baseline_b1_identity$
          max_relative_error,
        scientific = TRUE,
        digits = 17
      )
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "legacy_baseline_triple_identity_diagnostic",
    paste0(
      "informational only; frozen legacy interaction is read directly ",
      "and is not required to satisfy the one-round-trip serialization ",
      "tolerance"
    ),
    paste0(
      "recomputed-vs-stored max relative error = ",
      format(
        baseline_triple_identity$
          max_relative_error,
        scientific = TRUE,
        digits = 17
      )
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "legacy_baseline_interaction_usage_rule",
    paste0(
      "Authoritative baseline Model B interactions are read from the frozen ",
      "input columns. They are not reconstructed from component columns for ",
      "R2.2 baseline reproduction or estimation."
    ),
    paste0(
      "Authoritative baseline Model B interactions are read from the frozen ",
      "input columns. They are not reconstructed from component columns for ",
      "R2.2 baseline reproduction or estimation."
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "legacy_baseline_identity_hard_gate",
    "FALSE",
    "FALSE",
    TRUE
  ),
  
  
  # ----------------------------------------------------------
  # Common-sample governance
  # ----------------------------------------------------------
  
  make_audit_row(
    "C_successful_bookkeeping",
    "common_sample_rule",
    paste0(
      "For each h, one common_lp_data is formed from the union of ",
      "baseline B2 and fuel B2 requirements plus the explicit guards ",
      "used in authoritative make_lp_data(); all four models use it."
    ),
    paste0(
      "For each h, one common_lp_data is formed from the union of ",
      "baseline B2 and fuel B2 requirements plus the explicit guards ",
      "used in authoritative make_lp_data(); all four models use it."
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "natural_sample_diagnostic_rule",
    paste0(
      "Formula-specific natural complete-case samples are computed on ",
      "h_data before the common-sample restriction. Their N, equality ",
      "to common, and extra-vs-common counts identify whether the common ",
      "restriction is binding. They cannot change the frozen design."
    ),
    paste0(
      "Formula-specific natural complete-case samples are computed on ",
      "h_data before the common-sample restriction. Their N, equality ",
      "to common, and extra-vs-common counts identify whether the common ",
      "restriction is binding. They cannot change the frozen design."
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "common_and_constrained_key_checks_interpretation",
    paste0(
      "common_sample_subset_of_each_natural_sample and the model-specific ",
      "eligible-key checks performed inside common_lp_data are construction ",
      "or set-inclusion self-consistency checks rather than independent ",
      "sample evidence. Because common_union_vars contains every model-specific ",
      "variable set, any row complete on the union must also be complete on ",
      "each subset. Whether the common restriction is actually binding is ",
      "identified only by the natural samples computed on h_data before the ",
      "union restriction, including their N, equality-to-common indicators, ",
      "and extra-vs-common counts."
    ),
    paste0(
      "common_sample_subset_of_each_natural_sample and the model-specific ",
      "eligible-key checks performed inside common_lp_data are construction ",
      "or set-inclusion self-consistency checks rather than independent ",
      "sample evidence. Because common_union_vars contains every model-specific ",
      "variable set, any row complete on the union must also be complete on ",
      "each subset. Whether the common restriction is actually binding is ",
      "identified only by the natural samples computed on h_data before the ",
      "union restriction, including their N, equality-to-common indicators, ",
      "and extra-vs-common counts."
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "natural_baseline_b1_binding_horizons",
    "informational only",
    baseline_b1_binding_horizons,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "natural_baseline_b2_binding_horizons",
    "informational only",
    baseline_b2_binding_horizons,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "natural_fuel_b1_binding_horizons",
    "informational only",
    fuel_b1_binding_horizons,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "natural_fuel_b2_binding_horizons",
    "informational only",
    fuel_b2_binding_horizons,
    TRUE
  ),
  
  
  # ----------------------------------------------------------
  # Timing / standardization governance
  # ----------------------------------------------------------
  
  make_audit_row(
    "C_successful_bookkeeping",
    "lead_construction_rule",
    "filter 5520 main-sample rows first, then compute country-specific lead",
    "filter 5520 main-sample rows first, then compute country-specific lead",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "expected_date_rule",
    "base::seq.Date monthly sequence; no lubridate period arithmetic",
    "base::seq.Date monthly sequence; no lubridate period arithmetic",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "fuel_standardization_rule",
    "read frozen fuel_trade_exposure_lag1y_z directly; do not recompute",
    "read frozen fuel_trade_exposure_lag1y_z directly; do not recompute",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "fuel_lag_rule",
    "lag1y already encoded by annual y -> calendar y+1; no new lag",
    "lag1y already encoded by annual y -> calendar y+1; no new lag",
    TRUE
  ),
  
  
  # ----------------------------------------------------------
  # Conditioning-set governance
  # ----------------------------------------------------------
  
  make_audit_row(
    "C_successful_bookkeeping",
    "correlation_conditioning_set",
    paste0(
      "Country fixed effects and date fixed effects only. ",
      "The reported correlation matrix is based on TWFE-residualized ",
      "fuel-design columns."
    ),
    paste0(
      "Country fixed effects and date fixed effects only. ",
      "The reported correlation matrix is based on TWFE-residualized ",
      "fuel-design columns."
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "rank_condition_number_conditioning_set",
    paste0(
      "Fuel B1/B2 rank and condition-number diagnostics condition on ",
      "country fixed effects, date fixed effects, dln_exr_lag1, and ",
      "dln_exr_lag2. The B2 incremental block additionally conditions ",
      "on the Fuel B1 design block."
    ),
    paste0(
      "Fuel B1/B2 rank and condition-number diagnostics condition on ",
      "country fixed effects, date fixed effects, dln_exr_lag1, and ",
      "dln_exr_lag2. The B2 incremental block additionally conditions ",
      "on the Fuel B1 design block."
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "correlation_threshold_scope",
    paste0(
      "R2.2-specific pre-frozen descriptive labels: high >= 0.95 and ",
      "severe >= 0.99. These thresholds are fragility labels only and ",
      "are not specification-selection rules."
    ),
    paste0(
      "R2.2-specific pre-frozen descriptive labels: high >= 0.95 and ",
      "severe >= 0.99. These thresholds are fragility labels only and ",
      "are not specification-selection rules."
    ),
    TRUE
  ),
  
  
  # ----------------------------------------------------------
  # Threshold governance
  # ----------------------------------------------------------
  
  make_audit_row(
    "C_successful_bookkeeping",
    "design_qr_tolerance",
    "pre-frozen before diagnostics",
    format(
      DESIGN_QR_TOL,
      scientific = TRUE,
      digits = 17
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "minimum_relative_residual_norm",
    "pre-frozen hard design gate",
    format(
      MIN_REL_RESID_NORM,
      scientific = TRUE,
      digits = 17
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "minimum_within_country_sd",
    "pre-frozen hard design gate",
    format(
      MIN_WITHIN_COUNTRY_SD,
      scientific = TRUE,
      digits = 17
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "high_abs_correlation_threshold",
    "fragility flag only; never changes specification",
    as.character(
      HIGH_ABS_CORR_THRESHOLD
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "severe_abs_correlation_threshold",
    "fragility flag only; never changes specification",
    as.character(
      SEVERE_ABS_CORR_THRESHOLD
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "condition_number_elevated_threshold",
    "fragility flag only; never changes specification",
    as.character(
      KAPPA_ELEVATED_THRESHOLD
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "condition_number_high_threshold",
    "fragility flag only; never changes specification",
    as.character(
      KAPPA_HIGH_THRESHOLD
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "correlation_interpretation",
    paste0(
      "TWFE-residualized correlations are descriptive fragility diagnostics. ",
      "High correlation does not authorize variable deletion, threshold ",
      "changes, or specification changes."
    ),
    paste0(
      "TWFE-residualized correlations are descriptive fragility diagnostics. ",
      "High correlation does not authorize variable deletion, threshold ",
      "changes, or specification changes."
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "condition_number_interpretation",
    paste0(
      "Normalized condition numbers are descriptive fragility diagnostics. ",
      "Only zero/near-zero conditional variation or rank deficiency is a ",
      "hard design failure."
    ),
    paste0(
      "Normalized condition numbers are descriptive fragility diagnostics. ",
      "Only zero/near-zero conditional variation or rank deficiency is a ",
      "hard design failure."
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "correlation_cross_project_comparison_boundary",
    paste0(
      "The R2.2 maximum correlation summarizes the internal dependence ",
      "among the four exposure-dependent Fuel B2 columns. It should not be ",
      "interpreted as numerically one-to-one comparable with a particular ",
      "pairwise interaction correlation from another design block."
    ),
    paste0(
      "The R2.2 maximum correlation summarizes the internal dependence ",
      "among the four exposure-dependent Fuel B2 columns. It should not be ",
      "interpreted as numerically one-to-one comparable with a particular ",
      "pairwise interaction correlation from another design block."
    ),
    TRUE
  ),
  
  
  # ----------------------------------------------------------
  # Inference / scope governance
  # ----------------------------------------------------------
  
  make_audit_row(
    "C_successful_bookkeeping",
    "inference_not_run",
    "TRUE",
    "TRUE",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "future_r22_vcov",
    "vcov = ~ iso3 + date_fe",
    "vcov = ~ iso3 + date_fe",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "manuscript_inference_wording_conflict",
    "deferred to R2.9; does not reopen R2.2 inference choice",
    "deferred to R2.9; does not reopen R2.2 inference choice",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "coefficients_estimated",
    "FALSE",
    "FALSE",
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "new_model_panel_written",
    "FALSE",
    "FALSE",
    TRUE
  )
)


# ------------------------------------------------------------
# 15. Final substantive A/B gate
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
    "Internal inconsistency: R2_2_05 substantive A/B gate is not TRUE.",
    call. = FALSE
  )
}


# ------------------------------------------------------------
# 16. Temporary output paths
# ------------------------------------------------------------

horizon_temp_file <- tempfile(
  pattern = "R2_2_05_horizon_pending_",
  tmpdir = dirname(
    horizon_output_file
  ),
  fileext = ".csv"
)

audit_temp_file <- tempfile(
  pattern = "R2_2_05_audit_pending_",
  tmpdir = dirname(
    audit_output_file
  ),
  fileext = ".csv"
)

on.exit(
  {
    
    if (file.exists(
      horizon_temp_file
    )) {
      
      file.remove(
        horizon_temp_file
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


# ------------------------------------------------------------
# 17. Write + read-back horizon output
# ------------------------------------------------------------

readr::write_csv(
  horizon_output,
  horizon_temp_file,
  na = ""
)

if (!file.exists(
  horizon_temp_file
)) {
  
  stop(
    "Temporary horizon output was not created.",
    call. = FALSE
  )
}

horizon_temp_sha256 <- sha256_file(
  horizon_temp_file
)

horizon_readback <- readr::read_csv(
  horizon_temp_file,
  
  col_types = readr::cols(
    
    .default =
      readr::col_double(),
    
    first_base_date =
      readr::col_date(
        format = "%Y-%m-%d"
      ),
    
    last_base_date =
      readr::col_date(
        format = "%Y-%m-%d"
      ),
    
    first_response_date =
      readr::col_date(
        format = "%Y-%m-%d"
      ),
    
    last_response_date =
      readr::col_date(
        format = "%Y-%m-%d"
      ),
    
    natural_baseline_b1_equals_common =
      readr::col_logical(),
    
    natural_baseline_b2_equals_common =
      readr::col_logical(),
    
    natural_fuel_b1_equals_common =
      readr::col_logical(),
    
    natural_fuel_b2_equals_common =
      readr::col_logical(),
    
    natural_all_four_key_sets_identical =
      readr::col_logical(),
    
    constrained_baseline_b1_equals_common =
      readr::col_logical(),
    
    constrained_baseline_b2_equals_common =
      readr::col_logical(),
    
    constrained_fuel_b1_equals_common =
      readr::col_logical(),
    
    constrained_fuel_b2_equals_common =
      readr::col_logical(),
    
    all_constrained_key_sets_equal_common =
      readr::col_logical(),
    
    correlation_fragility_flag =
      readr::col_character(),
    
    condition_number_fragility_flag =
      readr::col_character()
  ),
  
  lazy = FALSE,
  show_col_types = FALSE,
  progress = FALSE
)

horizon_readback_problems <- readr::problems(
  horizon_readback
)

horizon_roundtrip_safe <-
  compare_serialized_data_frames(
    original =
      horizon_output,
    
    readback =
      horizon_readback,
    
    rel_tol =
      DOUBLE_COMPARISON_REL_TOL
  )

if (
  nrow(
    horizon_readback_problems
  ) != 0L ||
  !horizon_roundtrip_safe
) {
  
  stop(
    paste0(
      "R2_2_05 horizon-output read-back verification failed. ",
      "Formal outputs were not promoted."
    ),
    call. = FALSE
  )
}


# ------------------------------------------------------------
# 18. Add output bookkeeping
# ------------------------------------------------------------

audit_C <- dplyr::bind_rows(
  
  audit_C,
  
  make_audit_row(
    "C_successful_bookkeeping",
    "input_path",
    "frozen R2_2_04 standardized panel",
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
    EXPECTED_INPUT_SHA256,
    input_sha256,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "horizon_output_path",
    "design_common_sample_by_horizon.csv",
    horizon_output_file,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "horizon_temp_sha256",
    "verified pre-promotion SHA-256",
    horizon_temp_sha256,
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "horizon_readback_problems",
    "0",
    as.character(
      nrow(
        horizon_readback_problems
      )
    ),
    TRUE
  ),
  
  make_audit_row(
    "C_successful_bookkeeping",
    "horizon_serialization_roundtrip_safe",
    "TRUE",
    format_bool(
      horizon_roundtrip_safe
    ),
    TRUE
  )
)

audit_output <- dplyr::bind_rows(
  audit_A,
  audit_B,
  audit_C
)


# ------------------------------------------------------------
# 19. Write + verify temporary audit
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
    "Temporary R2_2_05 audit output was not created.",
    call. = FALSE
  )
}

audit_temp_sha256 <- sha256_file(
  audit_temp_file
)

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

audit_roundtrip_safe <- (
  nrow(
    audit_readback_problems
  ) == 0L &&
    columns_equal_zero_tolerance(
      audit_readback,
      audit_output
    )
)

if (!audit_roundtrip_safe) {
  
  stop(
    paste0(
      "R2_2_05 audit-output read-back verification failed. ",
      "Formal outputs were not promoted."
    ),
    call. = FALSE
  )
}


# ------------------------------------------------------------
# 20. Promote verified output pair
# ------------------------------------------------------------

promotion_hashes <- promote_verified_pair(
  
  temp_paths = c(
    horizon_temp_file,
    audit_temp_file
  ),
  
  final_paths = c(
    horizon_output_file,
    audit_output_file
  ),
  
  expected_hashes = c(
    horizon_temp_sha256,
    audit_temp_sha256
  )
)

horizon_output_sha256 <-
  promotion_hashes[[1]]

audit_output_sha256 <-
  promotion_hashes[[2]]


# ------------------------------------------------------------
# 21. Compact console summaries
# ------------------------------------------------------------

natural_sample_console <- horizon_output |>
  dplyr::select(
    horizon,
    common_n,
    
    natural_baseline_b1_n,
    natural_baseline_b1_extra_vs_common,
    
    natural_baseline_b2_n,
    natural_baseline_b2_extra_vs_common,
    
    natural_fuel_b1_n,
    natural_fuel_b1_extra_vs_common,
    
    natural_fuel_b2_n,
    natural_fuel_b2_extra_vs_common,
    
    natural_all_four_key_sets_identical
  )


design_console <- horizon_output |>
  dplyr::select(
    horizon,
    common_n,
    min_n_per_country,
    
    b1_rank,
    b2_full_rank,
    b2_increment_rank,
    
    b1_min_relative_residual_norm,
    b2_increment_min_relative_residual_norm,
    
    b1_normalized_condition_number,
    b2_normalized_condition_number,
    b2_increment_normalized_condition_number,
    
    max_abs_twfe_corr_b2,
    
    correlation_fragility_flag,
    condition_number_fragility_flag
  )


# ------------------------------------------------------------
# 22. Final report
# ------------------------------------------------------------

cat(
  "\n",
  paste(
    rep("=", 60),
    collapse = ""
  ),
  "\n",
  "R2.2_05 design/common-sample audit completed\n",
  paste(
    rep("=", 60),
    collapse = ""
  ),
  "\n\n",
  sep = ""
)

cat(
  "Frozen input:\n",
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
  "Legacy baseline Shock x Exposure recomputed-vs-stored max relative error: ",
  format(
    baseline_b1_identity$
      max_relative_error,
    scientific = TRUE,
    digits = 17
  ),
  "\n",
  
  "Legacy baseline triple recomputed-vs-stored max relative error: ",
  format(
    baseline_triple_identity$
      max_relative_error,
    scientific = TRUE,
    digits = 17
  ),
  "\n",
  
  "Legacy baseline identity diagnostics are informational only.\n",
  "Later baseline reproduction uses stored frozen baseline interaction columns directly.\n\n",
  
  sep = ""
)

cat(
  "Horizon output:\n",
  normalizePath(
    horizon_output_file,
    winslash = "/",
    mustWork = TRUE
  ),
  "\n",
  
  "Horizon output SHA-256: ",
  horizon_output_sha256,
  "\n\n",
  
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
  "Horizons audited: ",
  min(HORIZONS),
  " to ",
  max(HORIZONS),
  "\n",
  
  "Expected h=0 N: ",
  EXPECTED_MAIN_ROWS,
  "\n",
  
  "Expected h=12 N: ",
  EXPECTED_MAIN_ROWS -
    EXPECTED_COUNTRIES * 12,
  "\n\n",
  
  "Natural baseline B1 common-sample binding horizons: ",
  baseline_b1_binding_horizons,
  "\n",
  
  "Natural baseline B2 common-sample binding horizons: ",
  baseline_b2_binding_horizons,
  "\n",
  
  "Natural fuel B1 common-sample binding horizons: ",
  fuel_b1_binding_horizons,
  "\n",
  
  "Natural fuel B2 common-sample binding horizons: ",
  fuel_b2_binding_horizons,
  "\n\n",
  
  sep = ""
)

cat(
  "Correlation conditioning set: country FE + date FE only\n",
  "Rank/kappa conditioning set: country FE + date FE + dln_exr_lag1 + dln_exr_lag2\n",
  "B2 incremental conditioning additionally includes Fuel B1 design block\n\n",
  
  "Hard QR tolerance: ",
  format(
    DESIGN_QR_TOL,
    scientific = TRUE,
    digits = 17
  ),
  "\n",
  
  "Hard minimum relative residual norm: ",
  format(
    MIN_REL_RESID_NORM,
    scientific = TRUE,
    digits = 17
  ),
  "\n",
  
  "Hard minimum within-country SD: ",
  format(
    MIN_WITHIN_COUNTRY_SD,
    scientific = TRUE,
    digits = 17
  ),
  "\n",
  
  "R2.2 high-correlation flag threshold: ",
  HIGH_ABS_CORR_THRESHOLD,
  "\n",
  
  "R2.2 severe-correlation flag threshold: ",
  SEVERE_ABS_CORR_THRESHOLD,
  "\n",
  
  "Elevated condition-number flag: > ",
  KAPPA_ELEVATED_THRESHOLD,
  "\n",
  
  "High condition-number flag: > ",
  KAPPA_HIGH_THRESHOLD,
  "\n\n",
  
  sep = ""
)

cat(
  "Input readr problems: ",
  nrow(
    input_problems
  ),
  "\n",
  
  "Horizon read-back problems: ",
  nrow(
    horizon_readback_problems
  ),
  "\n",
  
  "Audit read-back problems: ",
  nrow(
    audit_readback_problems
  ),
  "\n",
  
  "Horizon serialization round-trip safe: ",
  horizon_roundtrip_safe,
  "\n",
  
  "Audit serialization round-trip safe: ",
  audit_roundtrip_safe,
  "\n",
  
  "Substantive A/B audit passed: ",
  substantive_gate_passed,
  "\n\n",
  
  sep = ""
)


cat(
  "===== Natural vs unified common sample =====\n"
)

print(
  as.data.frame(
    natural_sample_console
  ),
  row.names = FALSE
)


cat(
  "\n===== Core design-matrix diagnostics =====\n"
)

print(
  as.data.frame(
    design_console
  ),
  row.names = FALSE
)


cat(
  "\n===== Full audit table =====\n"
)

print(
  audit_output,
  n = Inf,
  width = 160
)


cat(
  "\nR2_2_05 completed successfully.\n",
  "One unified common_lp_data was used at each horizon.\n",
  "Formula-specific natural samples were measured before imposing the common restriction.\n",
  "Natural/common differences are reported but cannot alter the frozen specification.\n",
  "Legacy baseline interaction identity discrepancies are informational only; stored frozen baseline interaction columns remain authoritative.\n",
  "New fuel interaction identities remain subject to the pre-frozen machine-scale hard gate.\n",
  "Reported design correlations use country FE + date FE residualization only.\n",
  "Rank and normalized-condition-number diagnostics additionally condition on the baseline FX controls.\n",
  "No fuel exposure was re-standardized or re-lagged.\n",
  "No coefficient model, standard error, confidence interval, or p-value was estimated.\n",
  "Correlation and normalized-condition-number flags are diagnostic only and cannot alter the frozen specification.\n",
  "Future R2.2 estimation remains fixed to vcov = ~ iso3 + date_fe.\n",
  sep = ""
)