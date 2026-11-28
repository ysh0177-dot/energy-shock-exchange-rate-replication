options(
  stringsAsFactors = FALSE,
  scipen = 999,
  width = 180
)

# ==============================================================================
# R2_4_01_estimate_nonlinearity.R
#
# R2.4 Linearity / nonlinearity robustness
#
# FROZEN DESIGN
# -------------
# Exact sample:
#   R2_9_00 horizon-specific keys, h = 0:12.
#
# Exposure:
#   energy_exposure_lag1y_z
#   frozen main-panel standardization; NO re-standardization.
#
# Shock:
#   oil_supply_shock_z
#   positive = adverse oil-supply contraction.
#
# Quintile cutoffs:
#   computed ONCE in R2_3_R2_4_00 on h=0 exact support,
#   5,520 country-month observations, quantile type = 7.
#   This producer READS the frozen cutoffs. It does NOT recompute them.
#
# Boundary rule:
#   Q1: x <= P20
#   Q2: P20 < x <= P40
#   Q3: P40 < x <= P60
#   Q4: P60 < x <= P80
#   Q5: x > P80
#
# Three R2.4 components
# -----------------------
#
# A. Descriptive quintile response differences
#
#   Shock×Q2 + Shock×Q3 + Shock×Q4 + Shock×Q5
#   + Q2 + Q3 + Q4 + Q5
#   + controls
#   + country FE + date FE
#
#   Q1 omitted reference.
#
#   Shock×Qj coefficients are response differentials relative to Q1.
#   Q1 = 0 in plot data is a REFERENCE NORMALIZATION,
#   not an estimated zero effect.
#
#
# B. Adapted nested Wald test for deviations from linear interaction
#
#   BASE:
#     Shock×Exposure
#     + Exposure
#     + Q2..Q5
#     + Exposure×Q2..Q5
#     + controls
#     + country FE + date FE
#
#   FULL adds EIGHT deviation terms:
#     Shock×Q2..Q5
#     Shock×Exposure×Q2..Q5
#
#   Primary H0:
#     all 8 deviation coefficients = 0.
#
#   Failure to reject means:
#     "no statistically detectable deviation from the linear
#      interaction specification"
#
#   It NEVER means:
#     "linearity is proven".
#
#
# C. Pooled exporter/importer split-slope model
#
#   Shock×Exposure
#   + Shock×Exporter
#   + Shock×Exposure×Exporter
#   + Exposure
#   + Exposure×Exporter
#   + controls
#   + country FE + date FE
#
#   Importer slope  = beta
#   Exporter slope  = beta + delta
#   Difference      = delta
#
#   DO NOT run separate 8-country / 12-country regressions.
#
#
# INFERENCE
# ---------
# All outcome regressions:
#   vcov = ~ iso3 + date_fe
#
# Direct coefficients:
#   fixest::coeftable()
#   stats::confint(level = 0.95)
#
# Linear combinations:
#   stored corrected fixest VCOV
#   + fixest clustered t degrees of freedom.
#
# Formal linearity test:
#   fixest::wald()
#   exact eight-deviation block
#   same two-way clustered VCOV.
#
# Frozen Wald reference distribution:
#   fixest 0.14.0 uses attr(cov.scaled, "df.t") when available.
#   Under the frozen two-way clustering and t.df="min",
#   df2 must equal min(number of clusters) - 1 = 20 - 1 = 19.
#
#   Three hard gates:
#     1. degrees_freedom(type="t") == 19
#     2. wald() df2 == clustered t df
#     3. returned Wald p == pf(stat, df1=8, df2=19)
#
#   If fixest silently falls back to n-K, this producer MUST STOP.
#
#
# COLLINEARITY CONTRACT
# ---------------------
# R2_3_R2_4_00 proved:
#
#   descriptive:
#     exactly one lower-order Q2-Q5 combination absorbed by country FE;
#     focal Shock×Q2..Q5 rank = 4/4.
#
#   formal base/full:
#     exactly one lower-order Q2-Q5 combination absorbed by country FE;
#     full eight-deviation block rank = 8/8.
#
#   split slope:
#     no rank deficiency;
#     triple added rank = 1/1.
#
# Therefore:
#
#   descriptive / formal base / formal full:
#     EXACTLY ONE deletion is allowed,
#     and it MUST be one of q2, q3, q4, q5.
#
#   split slope:
#     ZERO deletions allowed.
#
# ANY deletion of:
#   Shock×Qj
#   Shock×Exposure×Qj
#   Shock×Exposure
#   Shock×Exporter
#   Shock×Exposure×Exporter
#   Exposure×Qj
#   Exposure×Exporter
# causes STOP.
#
#
# VCOV / PSD PROVENANCE
# ---------------------
# Raw-versus-corrected two-way clustered VCOV is audited for ALL 52 fits,
# irrespective of whether fixest emits a warning.
#
# For every fit:
#   V_raw    = explicit vcov_fix = FALSE
#   V_stored = covariance used by fitted model
#   V_fixed  = explicit vcov_fix = TRUE
#
# correction_applied is determined from:
#
#   max|V_stored - V_raw| >
#       64 * machine epsilon * covariance scale
#
# Warning status is recorded separately.
# Silent corrections are therefore explicitly detectable.
#
# Formal inference always uses corrected/stored VCOV.
# Raw non-PSD VCOV is diagnostic only.
#
#
# GOVERNANCE
# ----------
# - R2.3 results do NOT redefine R2.4.
# - No change in cutoffs after observing outcomes.
# - No change in number of bins.
# - No horizon-specific cutoff recalculation.
# - No GPT / B2.
# - h=11 is reporting highlight only.
# - All h=0:12 paths are saved.
# - No manuscript modification.
# ==============================================================================


# ==============================================================================
# 0. Packages
# ==============================================================================

required_packages <- c(
  "readr",
  "dplyr",
  "tibble",
  "lubridate",
  "digest",
  "fixest"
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
    "Missing required package(s): ",
    paste(
      missing_packages,
      collapse = ", "
    ),
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tibble)
  library(lubridate)
  library(digest)
  library(fixest)
})


# ==============================================================================
# 1. Helpers
# ==============================================================================

stop_check <- function(
    condition,
    message_text) {
  
  if (!isTRUE(condition)) {
    stop(
      message_text,
      call. = FALSE
    )
  }
}


sha256_file <- function(path) {
  
  stop_check(
    file.exists(path),
    paste0(
      "Missing required file:\n",
      path
    )
  )
  
  tolower(
    digest::digest(
      file = path,
      algo = "sha256"
    )
  )
}


sha256_lines_lf <- function(lines) {
  
  stop_check(
    length(lines) > 0L,
    "Cannot hash an empty line sequence."
  )
  
  payload <- paste0(
    paste(
      enc2utf8(
        as.character(lines)
      ),
      collapse = "\n"
    ),
    "\n"
  )
  
  digest::digest(
    object = charToRaw(payload),
    algo = "sha256",
    serialize = FALSE
  )
}


write_csv_identity_safe <- function(
    x,
    path) {
  
  dir.create(
    dirname(path),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  tmp <- tempfile(
    pattern = ".identity_safe_",
    fileext = ".csv",
    tmpdir = dirname(path)
  )
  
  on.exit(
    {
      if (file.exists(tmp)) {
        unlink(
          tmp,
          force = TRUE
        )
      }
    },
    add = TRUE
  )
  
  readr::write_csv(
    x,
    tmp,
    na = ""
  )
  
  candidate_sha <- sha256_file(
    tmp
  )
  
  if (file.exists(path)) {
    
    existing_sha <- sha256_file(
      path
    )
    
    stop_check(
      identical(
        existing_sha,
        candidate_sha
      ),
      paste0(
        "Existing deterministic output differs.\n",
        "Refusing overwrite.\n",
        "Path: ",
        path,
        "\nExisting SHA256: ",
        existing_sha,
        "\nCandidate SHA256: ",
        candidate_sha
      )
    )
    
    return(
      existing_sha
    )
  }
  
  copied <- file.copy(
    from = tmp,
    to = path,
    overwrite = FALSE,
    copy.mode = TRUE
  )
  
  stop_check(
    copied,
    paste0(
      "Could not create output:\n",
      path
    )
  )
  
  final_sha <- sha256_file(
    path
  )
  
  stop_check(
    identical(
      final_sha,
      candidate_sha
    ),
    paste0(
      "Post-write SHA mismatch:\n",
      path
    )
  )
  
  final_sha
}


parse_month_date <- function(x) {
  
  if (inherits(
    x,
    "Date"
  )) {
    return(x)
  }
  
  x <- as.character(
    x
  )
  
  out <- suppressWarnings(
    as.Date(
      x
    )
  )
  
  need_month <- is.na(out) &
    grepl(
      "^\\d{4}-\\d{2}$",
      x
    )
  
  if (any(need_month)) {
    
    out[need_month] <- as.Date(
      paste0(
        x[need_month],
        "-01"
      )
    )
  }
  
  out
}


make_sample_key <- function(
    iso3,
    date) {
  
  paste0(
    as.character(
      iso3
    ),
    "|",
    format(
      date,
      "%Y-%m"
    )
  )
}


capture_conditions <- function(expr) {
  
  warning_text <- character(0)
  message_text <- character(0)
  
  value <- withCallingHandlers(
    expr,
    
    warning = function(w) {
      
      warning_text <<- c(
        warning_text,
        conditionMessage(w)
      )
      
      invokeRestart(
        "muffleWarning"
      )
    },
    
    message = function(m) {
      
      message_text <<- c(
        message_text,
        conditionMessage(m)
      )
      
      invokeRestart(
        "muffleMessage"
      )
    }
  )
  
  list(
    value = value,
    warnings = warning_text,
    messages = message_text
  )
}


get_collin_vars <- function(model) {
  
  fit_object <- model
  
  x <- fit_object$collin.var
  
  if (
    is.null(x) ||
    length(x) == 0L
  ) {
    return(
      character(0)
    )
  }
  
  sort(
    unique(
      as.character(x)
    )
  )
}


condition_mentions_vcov_psd <- function(
    warnings,
    messages) {
  
  txt <- paste(
    c(
      warnings,
      messages
    ),
    collapse = " || "
  )
  
  grepl(
    paste0(
      "VCOV|covariance|positive[ -]semi|",
      "positive definite|not positive"
    ),
    txt,
    ignore.case = TRUE
  )
}


extract_direct_terms <- function(
    model,
    model_name,
    horizon,
    data_used,
    terms,
    sample_key_sha256) {
  
  fit_object <- model
  
  coefficient_matrix <- as.matrix(
    fixest::coeftable(
      fit_object
    )
  )
  
  stop_check(
    ncol(
      coefficient_matrix
    ) >= 4L,
    paste0(
      "Unexpected coeftable shape for ",
      model_name,
      " h=",
      horizon
    )
  )
  
  stop_check(
    !is.null(
      rownames(
        coefficient_matrix
      )
    ),
    paste0(
      "Missing coefficient names for ",
      model_name,
      " h=",
      horizon
    )
  )
  
  coefficient_table <- tibble(
    term =
      rownames(
        coefficient_matrix
      ),
    
    estimate =
      as.numeric(
        coefficient_matrix[, 1]
      ),
    
    std_error =
      as.numeric(
        coefficient_matrix[, 2]
      ),
    
    t_value =
      as.numeric(
        coefficient_matrix[, 3]
      ),
    
    p_value =
      as.numeric(
        coefficient_matrix[, 4]
      )
  )
  
  
  missing_terms <- setdiff(
    terms,
    coefficient_table$term
  )
  
  stop_check(
    length(
      missing_terms
    ) == 0L,
    paste0(
      "Required coefficient missing.\n",
      "Model: ",
      model_name,
      "\nHorizon: ",
      horizon,
      "\nMissing: ",
      paste(
        missing_terms,
        collapse = " | "
      )
    )
  )
  
  
  confidence_matrix <- as.matrix(
    stats::confint(
      fit_object,
      level = 0.95
    )
  )
  
  stop_check(
    ncol(
      confidence_matrix
    ) >= 2L,
    paste0(
      "Unexpected confint shape for ",
      model_name,
      " h=",
      horizon
    )
  )
  
  stop_check(
    !is.null(
      rownames(
        confidence_matrix
      )
    ),
    paste0(
      "Missing confint term names for ",
      model_name,
      " h=",
      horizon
    )
  )
  
  confidence_table <- tibble(
    term =
      rownames(
        confidence_matrix
      ),
    
    conf_low_95 =
      as.numeric(
        confidence_matrix[, 1]
      ),
    
    conf_high_95 =
      as.numeric(
        confidence_matrix[, 2]
      )
  )
  
  
  n_obs_value <- as.integer(
    stats::nobs(
      fit_object
    )
  )
  
  
  out <- coefficient_table %>%
    filter(
      term %in%
        terms
    ) %>%
    left_join(
      confidence_table,
      by = "term"
    ) %>%
    mutate(
      model =
        model_name,
      
      horizon =
        as.integer(
          horizon
        ),
      
      n_obs =
        n_obs_value,
      
      n_countries =
        as.integer(
          n_distinct(
            data_used$iso3
          )
        ),
      
      n_months =
        as.integer(
          n_distinct(
            data_used$date_fe
          )
        ),
      
      first_date =
        min(
          data_used$date
        ),
      
      last_date =
        max(
          data_used$date
        ),
      
      sample_key_sha256 =
        sample_key_sha256,
      
      is_h11 =
        horizon == 11L
    ) %>%
    select(
      model,
      horizon,
      term,
      estimate,
      std_error,
      t_value,
      conf_low_95,
      conf_high_95,
      p_value,
      n_obs,
      n_countries,
      n_months,
      first_date,
      last_date,
      sample_key_sha256,
      is_h11
    )
  
  
  stop_check(
    nrow(
      out
    ) ==
      length(
        terms
      ),
    paste0(
      "Direct-term row count mismatch for ",
      model_name,
      " h=",
      horizon
    )
  )
  
  out
}


linear_combination <- function(
    model,
    model_name,
    horizon,
    data_used,
    label,
    weights,
    sample_key_sha256,
    expected_cluster_df) {
  
  fit_object <- model
  
  b <- stats::coef(
    fit_object
  )
  
  V <- stats::vcov(
    fit_object
  )
  
  required_terms <- names(
    weights
  )
  
  stop_check(
    all(
      required_terms %in%
        names(
          b
        )
    ),
    paste0(
      "Linear-combination coefficient missing.\n",
      "Model: ",
      model_name,
      "\nHorizon: ",
      horizon,
      "\nCombination: ",
      label
    )
  )
  
  stop_check(
    all(
      required_terms %in%
        rownames(
          V
        )
    ),
    paste0(
      "Linear-combination VCOV term missing.\n",
      "Model: ",
      model_name,
      "\nHorizon: ",
      horizon,
      "\nCombination: ",
      label
    )
  )
  
  
  w <- rep(
    0,
    length(
      b
    )
  )
  
  names(
    w
  ) <- names(
    b
  )
  
  w[
    required_terms
  ] <- as.numeric(
    weights
  )
  
  
  estimate_value <- sum(
    w *
      b
  )
  
  
  variance_value <- as.numeric(
    t(
      w
    ) %*%
      V %*%
      w
  )
  
  
  stop_check(
    is.finite(
      variance_value
    ) &&
      variance_value >=
      -1e-14,
    paste0(
      "Invalid linear-combination variance.\n",
      "Model: ",
      model_name,
      "\nHorizon: ",
      horizon,
      "\nCombination: ",
      label,
      "\nVariance: ",
      format(
        variance_value,
        scientific = TRUE
      )
    )
  )
  
  
  if (
    variance_value <
    0 &&
    variance_value >=
    -1e-14
  ) {
    variance_value <- 0
  }
  
  
  std_error_value <- sqrt(
    variance_value
  )
  
  
  df_t_value <- as.numeric(
    fixest::degrees_freedom(
      fit_object,
      type = "t",
      vcov = ~ iso3 + date_fe
    )
  )
  
  
  stop_check(
    length(
      df_t_value
    ) == 1L &&
      is.finite(
        df_t_value
      ) &&
      df_t_value >
      0,
    paste0(
      "Invalid clustered t degrees of freedom.\n",
      "Model: ",
      model_name,
      "\nHorizon: ",
      horizon
    )
  )
  
  
  stop_check(
    abs(
      df_t_value -
        expected_cluster_df
    ) <=
      1e-12,
    paste0(
      "Unexpected clustered t degrees of freedom.\n",
      "Model: ",
      model_name,
      "\nHorizon: ",
      horizon,
      "\nExpected: ",
      expected_cluster_df,
      "\nObserved: ",
      df_t_value
    )
  )
  
  
  if (
    std_error_value >
    0
  ) {
    
    t_value_result <- estimate_value /
      std_error_value
    
    p_value_result <- 2 *
      stats::pt(
        abs(
          t_value_result
        ),
        df =
          df_t_value,
        lower.tail =
          FALSE
      )
    
  } else {
    
    t_value_result <- NA_real_
    p_value_result <- NA_real_
  }
  
  
  critical_value <- stats::qt(
    0.975,
    df =
      df_t_value
  )
  
  
  n_obs_value <- as.integer(
    stats::nobs(
      fit_object
    )
  )
  
  
  tibble(
    model =
      model_name,
    
    horizon =
      as.integer(
        horizon
      ),
    
    estimand =
      label,
    
    estimate =
      estimate_value,
    
    variance =
      variance_value,
    
    std_error =
      std_error_value,
    
    t_value =
      t_value_result,
    
    df_t =
      df_t_value,
    
    conf_low_95 =
      estimate_value -
      critical_value *
      std_error_value,
    
    conf_high_95 =
      estimate_value +
      critical_value *
      std_error_value,
    
    p_value =
      p_value_result,
    
    n_obs =
      n_obs_value,
    
    n_countries =
      as.integer(
        n_distinct(
          data_used$iso3
        )
      ),
    
    n_months =
      as.integer(
        n_distinct(
          data_used$date_fe
        )
      ),
    
    first_date =
      min(
        data_used$date
      ),
    
    last_date =
      max(
        data_used$date
      ),
    
    sample_key_sha256 =
      sample_key_sha256,
    
    is_h11 =
      horizon == 11L
  )
}


validate_model_structure <- function(
    model,
    model_name,
    horizon,
    rhs_terms,
    expected_collin_count,
    allowed_collin_terms) {
  
  fit_object <- model
  
  collin_vars <- get_collin_vars(
    fit_object
  )
  
  
  stop_check(
    length(
      collin_vars
    ) ==
      expected_collin_count,
    paste0(
      "Unexpected collinearity-deletion count.\n",
      "Model: ",
      model_name,
      "\nHorizon: ",
      horizon,
      "\nExpected: ",
      expected_collin_count,
      "\nObserved: ",
      length(
        collin_vars
      ),
      "\nDeleted: ",
      if (
        length(
          collin_vars
        ) == 0L
      ) {
        "<none>"
      } else {
        paste(
          collin_vars,
          collapse = " | "
        )
      }
    )
  )
  
  
  if (
    expected_collin_count >
    0L
  ) {
    
    stop_check(
      all(
        collin_vars %in%
          allowed_collin_terms
      ),
      paste0(
        "Forbidden collinearity deletion.\n",
        "Model: ",
        model_name,
        "\nHorizon: ",
        horizon,
        "\nOnly lower-order q2-q5 deletion is allowed.\n",
        "Observed: ",
        paste(
          collin_vars,
          collapse = " | "
        )
      )
    )
  }
  
  
  estimated_terms <- names(
    stats::coef(
      fit_object
    )
  )
  
  
  required_after_allowed_deletion <- setdiff(
    rhs_terms,
    collin_vars
  )
  
  
  missing_required <- setdiff(
    required_after_allowed_deletion,
    estimated_terms
  )
  
  
  stop_check(
    length(
      missing_required
    ) == 0L,
    paste0(
      "Required RHS term not estimated.\n",
      "Model: ",
      model_name,
      "\nHorizon: ",
      horizon,
      "\nMissing: ",
      paste(
        missing_required,
        collapse = " | "
      )
    )
  )
  
  
  list(
    collin_vars =
      collin_vars,
    
    estimated_terms =
      estimated_terms
  )
}


make_model_diagnostic <- function(
    model,
    model_name,
    horizon,
    formula_text,
    data_used,
    sample_key_sha256,
    expected_collin_count,
    allowed_collin_terms,
    collin_vars,
    warnings,
    messages) {
  
  fit_object <- model
  
  psd_warning_flag <- condition_mentions_vcov_psd(
    warnings,
    messages
  )
  
  
  n_obs_value <- as.integer(
    stats::nobs(
      fit_object
    )
  )
  
  
  tibble(
    model =
      model_name,
    
    horizon =
      as.integer(
        horizon
      ),
    
    formula =
      formula_text,
    
    vcov =
      "two-way clustered by iso3 and date_fe",
    
    n_obs =
      n_obs_value,
    
    n_countries =
      as.integer(
        n_distinct(
          data_used$iso3
        )
      ),
    
    n_months =
      as.integer(
        n_distinct(
          data_used$date_fe
        )
      ),
    
    sample_key_sha256 =
      sample_key_sha256,
    
    expected_collin_count =
      expected_collin_count,
    
    observed_collin_count =
      length(
        collin_vars
      ),
    
    allowed_collin_terms =
      if (
        length(
          allowed_collin_terms
        ) == 0L
      ) {
        NA_character_
      } else {
        paste(
          allowed_collin_terms,
          collapse = "|"
        )
      },
    
    collin_vars =
      if (
        length(
          collin_vars
        ) == 0L
      ) {
        NA_character_
      } else {
        paste(
          collin_vars,
          collapse = "|"
        )
      },
    
    warning_count =
      length(
        warnings
      ),
    
    message_count =
      length(
        messages
      ),
    
    warning_text =
      if (
        length(
          warnings
        ) == 0L
      ) {
        NA_character_
      } else {
        paste(
          warnings,
          collapse = " || "
        )
      },
    
    message_text =
      if (
        length(
          messages
        ) == 0L
      ) {
        NA_character_
      } else {
        paste(
          messages,
          collapse = " || "
        )
      },
    
    condition_mentions_vcov_or_psd =
      psd_warning_flag,
    
    nobs_method =
      "stats::nobs",
    
    direct_ci_method =
      "stats::confint(fixest model, level=0.95)",
    
    fallback_used =
      FALSE
  )
}


build_psd_provenance <- function(
    model,
    model_name,
    horizon,
    audit_terms,
    warning_flag) {
  
  fit_object <- model
  
  stop_check(
    length(
      warning_flag
    ) == 1L &&
      !is.na(
        warning_flag
      ),
    paste0(
      "Invalid VCOV warning flag.\n",
      "Model: ",
      model_name,
      "\nHorizon: ",
      horizon
    )
  )
  
  
  V_stored <- stats::vcov(
    fit_object
  )
  
  
  V_raw <- suppressWarnings(
    stats::vcov(
      fit_object,
      vcov =
        ~ iso3 + date_fe,
      vcov_fix =
        FALSE,
      nthreads =
        1
    )
  )
  
  
  V_fixed_explicit <- suppressWarnings(
    stats::vcov(
      fit_object,
      vcov =
        ~ iso3 + date_fe,
      vcov_fix =
        TRUE,
      nthreads =
        1
    )
  )
  
  
  vcov_scale <- max(
    abs(
      V_raw
    ),
    abs(
      V_stored
    ),
    abs(
      V_fixed_explicit
    ),
    .Machine$double.xmin
  )
  
  
  correction_tolerance <-
    64 *
    .Machine$double.eps *
    vcov_scale
  
  
  max_abs_correction <- max(
    abs(
      V_stored -
        V_raw
    )
  )
  
  
  stored_fixed_diff <- max(
    abs(
      V_stored -
        V_fixed_explicit
    )
  )
  
  
  stop_check(
    stored_fixed_diff <=
      correction_tolerance,
    paste0(
      "Stored VCOV does not match explicit corrected VCOV.\n",
      "Model: ",
      model_name,
      "\nHorizon: ",
      horizon,
      "\nVCOV scale: ",
      format(
        vcov_scale,
        scientific = TRUE
      ),
      "\nTolerance: ",
      format(
        correction_tolerance,
        scientific = TRUE
      ),
      "\nMax abs diff: ",
      format(
        stored_fixed_diff,
        scientific = TRUE
      )
    )
  )
  
  
  correction_applied <-
    max_abs_correction >
    correction_tolerance
  
  
  silent_correction <-
    correction_applied &&
    !isTRUE(
      warning_flag
    )
  
  
  V_raw_sym <- (
    V_raw +
      t(
        V_raw
      )
  ) /
    2
  
  
  V_fixed_sym <- (
    V_stored +
      t(
        V_stored
      )
  ) /
    2
  
  
  raw_eigenvalues <- eigen(
    V_raw_sym,
    symmetric = TRUE,
    only.values = TRUE
  )$values
  
  
  fixed_eigenvalues <- eigen(
    V_fixed_sym,
    symmetric = TRUE,
    only.values = TRUE
  )$values
  
  
  raw_max_abs_element <- max(
    abs(
      V_raw
    )
  )
  
  
  matrix_row <- tibble(
    model =
      model_name,
    
    horizon =
      as.integer(
        horizon
      ),
    
    warning_flag =
      as.logical(
        warning_flag
      ),
    
    correction_applied =
      correction_applied,
    
    silent_correction =
      silent_correction,
    
    vcov_scale =
      vcov_scale,
    
    correction_tolerance =
      correction_tolerance,
    
    raw_min_eigenvalue =
      min(
        raw_eigenvalues
      ),
    
    fixed_min_eigenvalue =
      min(
        fixed_eigenvalues
      ),
    
    raw_max_abs_element =
      raw_max_abs_element,
    
    max_abs_correction =
      max_abs_correction,
    
    max_abs_correction_over_max_abs_raw =
      if (
        raw_max_abs_element >
        0
      ) {
        max_abs_correction /
          raw_max_abs_element
      } else {
        NA_real_
      },
    
    stored_vs_explicit_fixed_max_abs_diff =
      stored_fixed_diff,
    
    stored_vs_explicit_fixed_pass =
      stored_fixed_diff <=
      correction_tolerance
  )
  
  
  b <- stats::coef(
    fit_object
  )
  
  
  stop_check(
    all(
      audit_terms %in%
        names(
          b
        )
    ),
    paste0(
      "PSD audit coefficient term missing.\n",
      "Model: ",
      model_name,
      "\nHorizon: ",
      horizon,
      "\nMissing: ",
      paste(
        setdiff(
          audit_terms,
          names(
            b
          )
        ),
        collapse = " | "
      )
    )
  )
  
  
  stop_check(
    all(
      audit_terms %in%
        rownames(
          V_raw
        )
    ),
    paste0(
      "PSD raw-VCOV audit term missing.\n",
      "Model: ",
      model_name,
      "\nHorizon: ",
      horizon
    )
  )
  
  
  stop_check(
    all(
      audit_terms %in%
        rownames(
          V_stored
        )
    ),
    paste0(
      "PSD stored-VCOV audit term missing.\n",
      "Model: ",
      model_name,
      "\nHorizon: ",
      horizon
    )
  )
  
  
  term_rows <- lapply(
    audit_terms,
    function(term) {
      
      raw_variance <- V_raw[
        term,
        term
      ]
      
      fixed_variance <- V_stored[
        term,
        term
      ]
      
      
      raw_se <- if (
        is.finite(
          raw_variance
        ) &&
        raw_variance >=
        0
      ) {
        sqrt(
          raw_variance
        )
      } else {
        NA_real_
      }
      
      
      fixed_se <- if (
        is.finite(
          fixed_variance
        ) &&
        fixed_variance >=
        0
      ) {
        sqrt(
          fixed_variance
        )
      } else {
        NA_real_
      }
      
      
      tibble(
        model =
          model_name,
        
        horizon =
          as.integer(
            horizon
          ),
        
        term =
          term,
        
        warning_flag =
          as.logical(
            warning_flag
          ),
        
        correction_applied =
          correction_applied,
        
        silent_correction =
          silent_correction,
        
        estimate =
          unname(
            b[
              term
            ]
          ),
        
        raw_variance =
          raw_variance,
        
        fixed_variance =
          fixed_variance,
        
        raw_se =
          raw_se,
        
        fixed_se =
          fixed_se,
        
        se_pct_change =
          if (
            is.finite(
              raw_se
            ) &&
            raw_se >
            0
          ) {
            100 *
              (
                fixed_se /
                  raw_se -
                  1
              )
          } else {
            NA_real_
          },
        
        variance_pct_change =
          if (
            is.finite(
              raw_variance
            ) &&
            raw_variance !=
            0
          ) {
            100 *
              (
                fixed_variance /
                  raw_variance -
                  1
              )
          } else {
            NA_real_
          }
      )
    }
  )
  
  
  list(
    matrix =
      matrix_row,
    
    terms =
      bind_rows(
        term_rows
      )
  )
}


# ==============================================================================
# 2. Canonical producer
# ==============================================================================

SCRIPT_REL <- "scripts_R/estimate_nonlinearity.R"


file_args <- grep(
  "^--file=",
  commandArgs(trailingOnly = FALSE),
  value = TRUE
)

stop_check(
  length(file_args) == 1L,
  "Run this script with Rscript."
)

ACTUAL_SCRIPT_PATH <- normalizePath(
  sub("^--file=", "", file_args),
  winslash = "/",
  mustWork = TRUE
)

script_dir <- dirname(ACTUAL_SCRIPT_PATH)

stop_check(
  identical(basename(script_dir), "scripts_R"),
  "Script must be in scripts_R."
)

PROJECT_ROOT <- dirname(script_dir)


CANONICAL_SCRIPT_PATH <- normalizePath(
  file.path(
    PROJECT_ROOT,
    SCRIPT_REL
  ),
  winslash = "/",
  mustWork = TRUE
)


stop_check(
  identical(
    ACTUAL_SCRIPT_PATH,
    CANONICAL_SCRIPT_PATH
  ),
  paste0(
    "Producer was not launched from canonical path.\n",
    "Actual: ",
    ACTUAL_SCRIPT_PATH,
    "\nCanonical: ",
    CANONICAL_SCRIPT_PATH
  )
)


PRODUCER_SHA256 <- sha256_file(
  ACTUAL_SCRIPT_PATH
)


LAUNCH_MODE <- "Rscript"


cat(
  "\nR2.4 NONLINEARITY ESTIMATION\n",
  "============================\n",
  sep = ""
)


cat(
  "LAUNCH MODE | ",
  LAUNCH_MODE,
  "\n",
  sep = ""
)


cat(
  "PROJECT ROOT | ",
  PROJECT_ROOT,
  "\n",
  sep = ""
)


cat(
  "PRODUCER | ",
  SCRIPT_REL,
  "\n",
  sep = ""
)


cat(
  "PRODUCER SHA256 | ",
  PRODUCER_SHA256,
  "\n",
  sep = ""
)


# ==============================================================================
# 3. Frozen constants
# ==============================================================================

EXPECTED_FIXEST_VERSION <- "0.14.0"

HORIZONS <- 0L:12L

MAIN_REPORTING_HORIZON <- 11L

EXPECTED_MODEL_FITS <- 52L

EXPECTED_PSD_MATRIX_ROWS <- 52L

EXPECTED_PSD_TERM_ROWS <- 221L

EXPECTED_CLUSTER_T_DF <- 19

EXPECTED_WALD_DF1 <- 8


EXPECTED_EXPORTERS <- c(
  "AUS",
  "CAN",
  "COL",
  "IDN",
  "KAZ",
  "MEX",
  "NOR",
  "ZAF"
)

EXPECTED_N_EXPORTERS <- 8L
EXPECTED_N_IMPORTERS <- 12L


EXPECTED_Q1_COUNTRIES <- c(
  "CHL",
  "JPN",
  "KOR",
  "TUR"
)

EXPECTED_Q1_COUNTRY_SET_SHA256 <-
  "44384cdc38e8c7af93fe9d4bed00e7dff2d295e919b8deb01a373003d4a09043"


EXPECTED_CUTOFFS <- c(
  P20 =
    -0.59947728940759704,
  
  P40 =
    -0.4200718017132824,
  
  P60 =
    -0.20484768733206193,
  
  P80 =
    0.413934591108917
)


CUTOFF_TOLERANCE <- 1e-15

INTERACTION_TOLERANCE <- 1e-12


LOWER_Q_TERMS <- c(
  "q2",
  "q3",
  "q4",
  "q5"
)


DESCRIPTIVE_FOCAL_TERMS <- c(
  "shock_x_q2",
  "shock_x_q3",
  "shock_x_q4",
  "shock_x_q5"
)


EXPOSURE_Q_TERMS <- c(
  "exposure_x_q2",
  "exposure_x_q3",
  "exposure_x_q4",
  "exposure_x_q5"
)


FORMAL_DEVIATION_TERMS <- c(
  "dev_shock_q2",
  "dev_shock_q3",
  "dev_shock_q4",
  "dev_shock_q5",
  "dev_sxe_q2",
  "dev_sxe_q3",
  "dev_sxe_q4",
  "dev_sxe_q5"
)


FORMAL_FULL_REPORT_TERMS <- c(
  "shock_x_exposure",
  FORMAL_DEVIATION_TERMS
)


SPLIT_DIRECT_TERMS <- c(
  "shock_x_exposure",
  "shock_x_exporter",
  "shock_x_exposure_x_exporter"
)


CONTROL_TERMS <- c(
  "dln_exr_lag1",
  "dln_exr_lag2"
)


MODEL_DESCRIPTIVE <-
  "R2_4_descriptive_quintiles"

MODEL_FORMAL_BASE <-
  "R2_4_linearity_base"

MODEL_FORMAL_FULL <-
  "R2_4_linearity_full"

MODEL_SPLIT <-
  "R2_4_pooled_exporter_importer_split"


MODEL_ORDER <- c(
  MODEL_DESCRIPTIVE,
  MODEL_FORMAL_BASE,
  MODEL_FORMAL_FULL,
  MODEL_SPLIT
)


observed_fixest_version <- as.character(
  utils::packageVersion(
    "fixest"
  )
)


stop_check(
  identical(
    observed_fixest_version,
    EXPECTED_FIXEST_VERSION
  ),
  paste0(
    "fixest version mismatch.\n",
    "Expected: ",
    EXPECTED_FIXEST_VERSION,
    "\nObserved: ",
    observed_fixest_version
  )
)


# ==============================================================================
# 4. Frozen paths / identities
# ==============================================================================

IN_PANEL <- file.path(
  PROJECT_ROOT,
  "data/model_data/panel_monthly_main_20c.csv"
)


IN_R2_9_SAMPLE_CONTRACT <- file.path(
  PROJECT_ROOT,
  "results/tables/model_b_sample_contract.csv"
)


IN_R2_9_SAMPLE_KEYS <- file.path(
  PROJECT_ROOT,
  "results/tables/model_b_sample_keys.csv"
)


IN_R2_9_CLOSEOUT <- file.path(
  PROJECT_ROOT,
  "notes/model_b_sample_contract_technical_notes.md"
)


IN_PREFLIGHT_SCRIPT <- file.path(
  PROJECT_ROOT,
  "scripts_R/freeze_design_contract.R"
)


IN_R2_3_SCRIPT <- file.path(
  PROJECT_ROOT,
  "scripts_R/estimate_binary_vs_continuous.R"
)


IN_R2_3_AUDIT <- file.path(
  PROJECT_ROOT,
  "results/tables/binary_vs_continuous_audit.csv"
)


EXPECTED_FIXED_INPUTS <- c(
  
  post_panel =
    "63e4f97da912ca67e3e44f2312c3c7372baf4c054fb209c8203af72455dde68e",
  
  r2_9_sample_contract =
    "986a4d0dd5b92734557956ef7e7fa834e80eadc3dc8b0e28e4fe3be4933afad6",
  
  r2_9_sample_keys =
    "40931d24be9d2001b7aa48b389482c21d3676755cbf53c797fd00dd7234bcc17",
  
  r2_9_closeout_note =
    "a7b1a71a4d632dc8e2cd81accdbecbba8e131f5fdb3c21ec39da7cc4165983b2",
  
  r2_3_r2_4_preflight_script =
    "6d50a7d2a3117198bf7f03e8a9d5dee5d14676104857e05e9033e4b09ea5d2b0",
  
  r2_3_script =
    "cd11db72d4581bc7f7c16232e03640451950d49ff2a150b2b433057feb4d17ca"
)


FIXED_INPUT_PATHS <- c(
  
  post_panel =
    IN_PANEL,
  
  r2_9_sample_contract =
    IN_R2_9_SAMPLE_CONTRACT,
  
  r2_9_sample_keys =
    IN_R2_9_SAMPLE_KEYS,
  
  r2_9_closeout_note =
    IN_R2_9_CLOSEOUT,
  
  r2_3_r2_4_preflight_script =
    IN_PREFLIGHT_SCRIPT,
  
  r2_3_script =
    IN_R2_3_SCRIPT
)


fixed_input_identity <- tibble(
  object =
    names(
      EXPECTED_FIXED_INPUTS
    ),
  
  path =
    unname(
      FIXED_INPUT_PATHS[
        names(
          EXPECTED_FIXED_INPUTS
        )
      ]
    ),
  
  expected_sha256 =
    unname(
      EXPECTED_FIXED_INPUTS
    )
) %>%
  rowwise() %>%
  mutate(
    observed_sha256 =
      sha256_file(
        path
      ),
    
    pass =
      identical(
        observed_sha256,
        expected_sha256
      )
  ) %>%
  ungroup()


if (!all(
  fixed_input_identity$pass
)) {
  
  cat(
    "\nFROZEN INPUT SHA FAILURE\n",
    "========================\n",
    sep = ""
  )
  
  print(
    fixed_input_identity %>%
      filter(
        !pass
      ) %>%
      select(
        object,
        expected_sha256,
        observed_sha256,
        pass
      ),
    n = Inf,
    width = Inf
  )
  
  stop(
    "Frozen fixed-input SHA gate failed.",
    call. = FALSE
  )
}

observed_r2_3_audit_sha256 <- sha256_file(IN_R2_3_AUDIT)
r2_3_audit <- readr::read_csv(
  IN_R2_3_AUDIT,
  col_types = readr::cols(.default = readr::col_character()),
  name_repair = "minimal", trim_ws = FALSE,
  lazy = FALSE, show_col_types = FALSE, progress = FALSE
)
stop_check(
  identical(names(r2_3_audit), c("item", "value")) &&
    nrow(readr::problems(r2_3_audit)) == 0L,
  "Invalid R2.3 audit CSV structure or parsing."
)
expected_r2_3_audit_identity <- c(
  producer = "scripts_R/estimate_binary_vs_continuous.R",
  producer_sha256 = EXPECTED_FIXED_INPUTS[["r2_3_script"]],
  audit_schema = "R2_3_01_binary_vs_continuous_v2"
)
for (audit_identity_key in names(expected_r2_3_audit_identity)) {
  audit_identity_values <- r2_3_audit$value[
    which(r2_3_audit$item == audit_identity_key)
  ]
  stop_check(
    length(audit_identity_values) == 1L &&
      identical(audit_identity_values[[1]],
                expected_r2_3_audit_identity[[audit_identity_key]]),
    paste0("R2.3 audit identity mismatch: ", audit_identity_key)
  )
}


# ==============================================================================
# 5. Gate all 11 frozen joint-preflight outputs
# ==============================================================================

PREFLIGHT_DIR <- file.path(
  PROJECT_ROOT,
  "results/tables"
)


EXPECTED_PREFLIGHT_OUTPUTS <- c(
  
  model_b_preflight_design_contract_pre_reference.csv =
    "59eb78282cb5904c83eac63dac9afd2d0e13288785bb48ef6d5b27882fc7a584",
  
  model_b_preflight_exporter_mapping.csv =
    "208d56a3477959fe79125b69a902344ee2259c161a81105d27fae9fbf405d750",
  
  model_b_preflight_quintile_cutoffs.csv =
    "f2a83169a061e31d236642038045000b8349c358ccf60b5b326dd93307ca1da7",
  
  model_b_preflight_exact_sample_check.csv =
    "5e70cf981f4e982ba9ae26bd621796c2ce702cfce69fef0e4c029e5b2c3c908c",
  
  model_b_preflight_quintile_support.csv =
    "fcecdfd22244646d6776b753291f00f2fdcdd5981a3b3a290623d8718a3dbb99",
  
  model_b_preflight_country_quintile_support.csv =
    "5eb4e0c712b457c30033530a5651218af9e14c590439882d4579ee2de7891847",
  
  model_b_preflight_country_quintile_transitions.csv =
    "b0a89cfd8bcc3f6ed2a0c2c3bc179d1d9d94dd2cebbbbf3211b87f568f5e121f",
  
  model_b_preflight_quintile_exporter_crosswalk.csv =
    "a83ce7a8dc4bb9a92a350bae75f5f9cf82b3f9ece37fed137828a7288a4376a2",
  
  model_b_preflight_q1_country_fe_absorption.csv =
    "874bb90f96e23fc5a92f277fd3598dafc7d2f51bc470dad7c2724b0b91c87529",
  
  model_b_preflight_design_diagnostics.csv =
    "00c9d8ddd3988f78ae91db4bd3521b066966b6c97359171999f0f6501275878c",
  
  model_b_preflight_audit_pre_reference.csv =
    "7e83937c7943fd8d93aa3de88366cb68397eac5038f2ba6670d78f6e796ea191"
)


preflight_identity <- tibble(
  file =
    names(
      EXPECTED_PREFLIGHT_OUTPUTS
    ),
  
  path =
    file.path(
      PREFLIGHT_DIR,
      names(
        EXPECTED_PREFLIGHT_OUTPUTS
      )
    ),
  
  expected_sha256 =
    unname(
      EXPECTED_PREFLIGHT_OUTPUTS
    )
) %>%
  rowwise() %>%
  mutate(
    observed_sha256 =
      sha256_file(
        path
      ),
    
    pass =
      identical(
        observed_sha256,
        expected_sha256
      )
  ) %>%
  ungroup()


if (!all(
  preflight_identity$pass
)) {
  
  cat(
    "\nR2_3_R2_4_00 OUTPUT SHA FAILURE\n",
    "================================\n",
    sep = ""
  )
  
  print(
    preflight_identity %>%
      filter(
        !pass
      ) %>%
      select(
        file,
        expected_sha256,
        observed_sha256,
        pass
      ),
    n = Inf,
    width = Inf
  )
  
  stop(
    "R2_3_R2_4_00 frozen-output SHA gate failed.",
    call. = FALSE
  )
}


cat(
  "\nFROZEN INPUT IDENTITY GATES\n",
  "===========================\n",
  sep = ""
)

print(
  fixed_input_identity %>%
    select(
      object,
      observed_sha256,
      pass
    ),
  n = Inf,
  width = Inf
)


cat(
  "\nR2_3_R2_4_00 OUTPUT IDENTITY | 11/11 PASS\n"
)


# ==============================================================================
# 6. Read frozen cutoffs
# ==============================================================================

IN_CUTOFFS <- file.path(
  PREFLIGHT_DIR,
  "model_b_preflight_quintile_cutoffs.csv"
)


cutoff_table <- readr::read_csv(
  IN_CUTOFFS,
  show_col_types = FALSE,
  progress = FALSE
)


required_cutoff_cols <- c(
  "cutoff_name",
  "probability",
  "cutoff_value",
  "source_horizon",
  "source_unit",
  "source_n_obs",
  "quantile_type"
)


missing_cutoff_cols <- setdiff(
  required_cutoff_cols,
  names(
    cutoff_table
  )
)


stop_check(
  length(
    missing_cutoff_cols
  ) == 0L,
  paste0(
    "Frozen cutoff file missing column(s): ",
    paste(
      missing_cutoff_cols,
      collapse = " | "
    )
  )
)


cutoff_table <- cutoff_table %>%
  mutate(
    cutoff_name =
      as.character(
        cutoff_name
      ),
    
    cutoff_value =
      as.numeric(
        cutoff_value
      ),
    
    source_horizon =
      as.integer(
        source_horizon
      ),
    
    source_n_obs =
      as.integer(
        source_n_obs
      ),
    
    quantile_type =
      as.integer(
        quantile_type
      )
  )


stop_check(
  identical(
    cutoff_table$cutoff_name,
    names(
      EXPECTED_CUTOFFS
    )
  ),
  "Frozen cutoff names/order are not P20/P40/P60/P80."
)


cutoff_diffs <- abs(
  cutoff_table$cutoff_value -
    unname(
      EXPECTED_CUTOFFS
    )
)


stop_check(
  all(
    cutoff_diffs <=
      CUTOFF_TOLERANCE
  ),
  paste0(
    "Frozen quintile cutoff values changed. Max abs diff = ",
    format(
      max(
        cutoff_diffs
      ),
      scientific = TRUE
    )
  )
)


stop_check(
  all(
    cutoff_table$source_horizon ==
      0L
  ),
  "Frozen quintile cutoffs must come from h=0 support."
)


stop_check(
  all(
    cutoff_table$source_n_obs ==
      5520L
  ),
  "Frozen quintile cutoffs must come from 5520 country-month observations."
)


stop_check(
  all(
    cutoff_table$quantile_type ==
      7L
  ),
  "Frozen quintile cutoffs must use quantile type=7."
)


P20 <- EXPECTED_CUTOFFS[[
  "P20"
]]

P40 <- EXPECTED_CUTOFFS[[
  "P40"
]]

P60 <- EXPECTED_CUTOFFS[[
  "P60"
]]

P80 <- EXPECTED_CUTOFFS[[
  "P80"
]]


stop_check(
  P20 <
    P40 &&
    P40 <
    P60 &&
    P60 <
    P80,
  "Frozen quintile cutoffs are not strictly increasing."
)


cat(
  "\nFROZEN QUINTILE CUTOFFS\n",
  "=======================\n",
  sep = ""
)

cat(
  "P20 | ",
  format(
    P20,
    digits = 17
  ),
  "\n",
  sep = ""
)

cat(
  "P40 | ",
  format(
    P40,
    digits = 17
  ),
  "\n",
  sep = ""
)

cat(
  "P60 | ",
  format(
    P60,
    digits = 17
  ),
  "\n",
  sep = ""
)

cat(
  "P80 | ",
  format(
    P80,
    digits = 17
  ),
  "\n",
  sep = ""
)

cat(
  "SOURCE | h=0 exact support / 5520 country-month / type=7\n"
)

cat(
  "RECOMPUTED IN THIS PRODUCER | NO\n"
)


# ==============================================================================
# 7. Read panel / R2.9 exact-sample contract
# ==============================================================================

panel <- readr::read_csv(
  IN_PANEL,
  show_col_types = FALSE,
  progress = FALSE
) %>%
  mutate(
    date =
      parse_month_date(
        date
      ),
    
    model_ready_main =
      as.integer(
        model_ready_main
      ),
    
    exporter_dummy =
      as.integer(
        exporter_dummy
      ),
    
    date_fe =
      lubridate::year(
        date
      ) *
      100L +
      lubridate::month(
        date
      )
  )


required_panel_cols <- c(
  "iso3",
  "date",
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
  "exporter_dummy"
)


missing_panel_cols <- setdiff(
  required_panel_cols,
  names(
    panel
  )
)


stop_check(
  length(
    missing_panel_cols
  ) == 0L,
  paste0(
    "Required panel column(s) missing: ",
    paste(
      missing_panel_cols,
      collapse = " | "
    )
  )
)


stop_check(
  all(
    !is.na(
      panel$date
    )
  ),
  "At least one panel date could not be parsed."
)


main_sample <- panel %>%
  filter(
    model_ready_main == 1L
  ) %>%
  arrange(
    iso3,
    date
  )


stop_check(
  nrow(
    main_sample
  ) == 5520L,
  paste0(
    "Expected 5520 model_ready_main rows; observed ",
    nrow(
      main_sample
    )
  )
)


continuous_interaction_diff <- max(
  abs(
    main_sample$oil_supply_z_x_exposure_lag1y_z -
      main_sample$oil_supply_shock_z *
      main_sample$energy_exposure_lag1y_z
  )
)


stop_check(
  continuous_interaction_diff <=
    INTERACTION_TOLERANCE,
  paste0(
    "Frozen Shock_z × Exposure identity failed. Max abs diff = ",
    format(
      continuous_interaction_diff,
      scientific = TRUE
    )
  )
)


sample_contract <- readr::read_csv(
  IN_R2_9_SAMPLE_CONTRACT,
  show_col_types = FALSE,
  progress = FALSE
) %>%
  mutate(
    horizon =
      as.integer(
        horizon
      ),
    
    n_obs =
      as.integer(
        n_obs
      ),
    
    n_countries =
      as.integer(
        n_countries
      ),
    
    n_months =
      as.integer(
        n_months
      ),
    
    sample_key_sha256 =
      as.character(
        sample_key_sha256
      )
  ) %>%
  arrange(
    horizon
  )


required_contract_cols <- c(
  "horizon",
  "n_obs",
  "n_countries",
  "n_months",
  "sample_key_sha256"
)


stop_check(
  all(
    required_contract_cols %in%
      names(
        sample_contract
      )
  ),
  "R2_9 sample contract does not contain required columns."
)


sample_keys <- readr::read_csv(
  IN_R2_9_SAMPLE_KEYS,
  show_col_types = FALSE,
  progress = FALSE
)


required_sample_key_cols <- c(
  "horizon",
  "iso3",
  "date",
  "sample_key"
)


stop_check(
  all(
    required_sample_key_cols %in%
      names(
        sample_keys
      )
  ),
  "R2_9 sample-key file does not contain required columns."
)


sample_keys <- sample_keys %>%
  mutate(
    horizon =
      as.integer(
        horizon
      ),
    
    iso3 =
      as.character(
        iso3
      ),
    
    date =
      parse_month_date(
        date
      ),
    
    sample_key =
      as.character(
        sample_key
      )
  ) %>%
  arrange(
    horizon,
    iso3,
    date
  )


stop_check(
  all(
    !is.na(
      sample_keys$date
    )
  ),
  "At least one R2_9 sample-key date could not be parsed."
)


stop_check(
  identical(
    sample_contract$horizon,
    HORIZONS
  ),
  "R2_9 sample contract does not contain exactly h=0:12."
)


# ==============================================================================
# 8. Exporter mapping gate
# ==============================================================================

exporter_map <- main_sample %>%
  group_by(
    iso3
  ) %>%
  summarise(
    exporter_dummy =
      first(
        exporter_dummy
      ),
    
    n_distinct_dummy =
      n_distinct(
        exporter_dummy
      ),
    
    .groups =
      "drop"
  ) %>%
  arrange(
    iso3
  )


stop_check(
  all(
    exporter_map$n_distinct_dummy ==
      1L
  ),
  "exporter_dummy is not time-invariant within country."
)


observed_exporters <- exporter_map %>%
  filter(
    exporter_dummy == 1L
  ) %>%
  pull(
    iso3
  ) %>%
  sort()


stop_check(
  identical(
    observed_exporters,
    sort(
      EXPECTED_EXPORTERS
    )
  ),
  "Authoritative exporter mapping differs from frozen 8/12 mapping."
)


stop_check(
  sum(
    exporter_map$exporter_dummy ==
      1L
  ) ==
    EXPECTED_N_EXPORTERS,
  "Expected exactly 8 exporters."
)


stop_check(
  sum(
    exporter_map$exporter_dummy ==
      0L
  ) ==
    EXPECTED_N_IMPORTERS,
  "Expected exactly 12 importers."
)


zaf_row <- exporter_map %>%
  filter(
    iso3 == "ZAF"
  )


stop_check(
  nrow(
    zaf_row
  ) == 1L &&
    zaf_row$exporter_dummy[[1]] ==
    1L,
  "ZAF must be uniquely present and classified as exporter."
)


# ==============================================================================
# 9. Exact horizon samples + frozen R2.4 variables
# ==============================================================================

assign_quintile <- function(x) {
  
  dplyr::case_when(
    x <=
      P20 ~
      "Q1",
    
    x >
      P20 &
      x <=
      P40 ~
      "Q2",
    
    x >
      P40 &
      x <=
      P60 ~
      "Q3",
    
    x >
      P60 &
      x <=
      P80 ~
      "Q4",
    
    x >
      P80 ~
      "Q5",
    
    TRUE ~
      NA_character_
  )
}


make_horizon_sample <- function(
    main_data,
    horizon) {
  
  main_data %>%
    arrange(
      iso3,
      date
    ) %>%
    group_by(
      iso3
    ) %>%
    mutate(
      ln_exr_lead_h =
        dplyr::lead(
          ln_exr,
          n =
            horizon
        ),
      
      lp_response =
        ln_exr_lead_h -
        ln_exr_lag1
    ) %>%
    ungroup() %>%
    mutate(
      exposure_lag1y_z_x_gpt_z =
        energy_exposure_lag1y_z *
        gpt_z
    ) %>%
    filter(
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
      ),
      !is.na(
        exporter_dummy
      )
    ) %>%
    mutate(
      exposure_quintile =
        assign_quintile(
          energy_exposure_lag1y_z
        ),
      
      q1 =
        as.integer(
          exposure_quintile ==
            "Q1"
        ),
      
      q2 =
        as.integer(
          exposure_quintile ==
            "Q2"
        ),
      
      q3 =
        as.integer(
          exposure_quintile ==
            "Q3"
        ),
      
      q4 =
        as.integer(
          exposure_quintile ==
            "Q4"
        ),
      
      q5 =
        as.integer(
          exposure_quintile ==
            "Q5"
        ),
      
      shock_x_exposure =
        oil_supply_z_x_exposure_lag1y_z,
      
      shock_x_q2 =
        oil_supply_shock_z *
        q2,
      
      shock_x_q3 =
        oil_supply_shock_z *
        q3,
      
      shock_x_q4 =
        oil_supply_shock_z *
        q4,
      
      shock_x_q5 =
        oil_supply_shock_z *
        q5,
      
      exposure_x_q2 =
        energy_exposure_lag1y_z *
        q2,
      
      exposure_x_q3 =
        energy_exposure_lag1y_z *
        q3,
      
      exposure_x_q4 =
        energy_exposure_lag1y_z *
        q4,
      
      exposure_x_q5 =
        energy_exposure_lag1y_z *
        q5,
      
      dev_shock_q2 =
        shock_x_q2,
      
      dev_shock_q3 =
        shock_x_q3,
      
      dev_shock_q4 =
        shock_x_q4,
      
      dev_shock_q5 =
        shock_x_q5,
      
      dev_sxe_q2 =
        shock_x_exposure *
        q2,
      
      dev_sxe_q3 =
        shock_x_exposure *
        q3,
      
      dev_sxe_q4 =
        shock_x_exposure *
        q4,
      
      dev_sxe_q5 =
        shock_x_exposure *
        q5,
      
      shock_x_exporter =
        oil_supply_shock_z *
        exporter_dummy,
      
      exposure_x_exporter =
        energy_exposure_lag1y_z *
        exporter_dummy,
      
      shock_x_exposure_x_exporter =
        shock_x_exposure *
        exporter_dummy
    ) %>%
    arrange(
      iso3,
      date
    )
}


sample_by_h <- vector(
  "list",
  length(
    HORIZONS
  )
)

names(
  sample_by_h
) <- as.character(
  HORIZONS
)


sample_check_rows <- list()


for (h in HORIZONS) {
  
  d <- make_horizon_sample(
    main_sample,
    h
  )
  
  
  stop_check(
    !any(
      is.na(
        d$exposure_quintile
      )
    ),
    paste0(
      "Missing quintile assignment at h=",
      h
    )
  )
  
  
  stop_check(
    all(
      d$q1 +
        d$q2 +
        d$q3 +
        d$q4 +
        d$q5 ==
        1L
    ),
    paste0(
      "Quintile assignment is not mutually exclusive/exhaustive at h=",
      h
    )
  )
  
  
  actual_keys <- make_sample_key(
    d$iso3,
    d$date
  )
  
  
  actual_sha <- sha256_lines_lf(
    actual_keys
  )
  
  
  expected_key_rows <- sample_keys %>%
    filter(
      horizon == h
    ) %>%
    arrange(
      iso3,
      date
    )
  
  
  expected_keys_reconstructed <- make_sample_key(
    expected_key_rows$iso3,
    expected_key_rows$date
  )
  
  
  frozen_sample_key_strings <-
    expected_key_rows$sample_key
  
  
  contract_h <- sample_contract %>%
    filter(
      horizon == h
    )
  
  
  stop_check(
    nrow(
      contract_h
    ) == 1L,
    paste0(
      "R2_9 contract row not unique at h=",
      h
    )
  )
  
  
  stop_check(
    identical(
      expected_keys_reconstructed,
      frozen_sample_key_strings
    ),
    paste0(
      "Frozen sample_key string/file inconsistency at h=",
      h
    )
  )
  
  
  stop_check(
    identical(
      actual_keys,
      frozen_sample_key_strings
    ),
    paste0(
      "Literal frozen sample-key mismatch at h=",
      h
    )
  )
  
  
  stop_check(
    identical(
      actual_keys,
      expected_keys_reconstructed
    ),
    paste0(
      "Reconstructed frozen sample-key mismatch at h=",
      h
    )
  )
  
  
  stop_check(
    identical(
      actual_sha,
      contract_h$sample_key_sha256[[1]]
    ),
    paste0(
      "Frozen sample-key SHA mismatch at h=",
      h
    )
  )
  
  
  stop_check(
    nrow(
      d
    ) ==
      contract_h$n_obs[[1]],
    paste0(
      "n_obs mismatch at h=",
      h
    )
  )
  
  
  stop_check(
    n_distinct(
      d$iso3
    ) ==
      contract_h$n_countries[[1]],
    paste0(
      "n_countries mismatch at h=",
      h
    )
  )
  
  
  stop_check(
    n_distinct(
      d$date_fe
    ) ==
      contract_h$n_months[[1]],
    paste0(
      "n_months mismatch at h=",
      h
    )
  )
  
  
  sample_by_h[[
    as.character(
      h
    )
  ]] <- d
  
  
  sample_check_rows[[
    length(
      sample_check_rows
    ) +
      1L
  ]] <- tibble(
    horizon =
      h,
    
    n_obs =
      nrow(
        d
      ),
    
    n_countries =
      n_distinct(
        d$iso3
      ),
    
    n_months =
      n_distinct(
        d$date_fe
      ),
    
    first_date =
      min(
        d$date
      ),
    
    last_date =
      max(
        d$date
      ),
    
    sample_key_sha256 =
      actual_sha,
    
    literal_sample_key_match =
      TRUE,
    
    reconstructed_key_match =
      TRUE,
    
    exact_r2_9_key_match =
      TRUE
  )
}


sample_check <- bind_rows(
  sample_check_rows
) %>%
  arrange(
    horizon
  )


cat(
  "\nEXACT SAMPLE CONTRACT\n",
  "=====================\n",
  sep = ""
)

cat(
  "R2_9 literal/reconstructed/SHA keys | 13/13 PASS\n"
)


# ==============================================================================
# 10. h=0 quintile provenance gates
# ==============================================================================

h0_data <- sample_by_h[[
  "0"
]]


h0_quintile_counts <- h0_data %>%
  count(
    exposure_quintile,
    name =
      "n_obs"
  ) %>%
  arrange(
    exposure_quintile
  )


expected_h0_counts <- tibble(
  exposure_quintile =
    c(
      "Q1",
      "Q2",
      "Q3",
      "Q4",
      "Q5"
    ),
  
  n_obs =
    rep(
      1104L,
      5L
    )
)


stop_check(
  identical(
    h0_quintile_counts$exposure_quintile,
    expected_h0_counts$exposure_quintile
  ) &&
    identical(
      h0_quintile_counts$n_obs,
      expected_h0_counts$n_obs
    ),
  "h=0 quintile counts do not reproduce the frozen 1104×5 partition."
)


q1_country_audit <- h0_data %>%
  group_by(
    iso3
  ) %>%
  summarise(
    n_distinct_q1 =
      n_distinct(
        q1
      ),
    
    q1_value =
      first(
        q1
      ),
    
    .groups =
      "drop"
  ) %>%
  arrange(
    iso3
  )


stop_check(
  nrow(
    q1_country_audit
  ) ==
    20L &&
    all(
      q1_country_audit$n_distinct_q1 ==
        1L
    ),
  "Q1 membership is not time-invariant for all 20 countries."
)


observed_q1_countries <- q1_country_audit %>%
  filter(
    q1_value == 1L
  ) %>%
  pull(
    iso3
  ) %>%
  sort()


stop_check(
  identical(
    observed_q1_countries,
    sort(
      EXPECTED_Q1_COUNTRIES
    )
  ),
  paste0(
    "Frozen Q1 country set mismatch.\n",
    "Expected: ",
    paste(
      sort(
        EXPECTED_Q1_COUNTRIES
      ),
      collapse = "|"
    ),
    "\nObserved: ",
    paste(
      observed_q1_countries,
      collapse = "|"
    )
  )
)


observed_q1_sha <- sha256_lines_lf(
  observed_q1_countries
)


stop_check(
  identical(
    observed_q1_sha,
    EXPECTED_Q1_COUNTRY_SET_SHA256
  ),
  paste0(
    "Frozen Q1 country-set SHA mismatch.\n",
    "Expected: ",
    EXPECTED_Q1_COUNTRY_SET_SHA256,
    "\nObserved: ",
    observed_q1_sha
  )
)


stop_check(
  !identical(
    h0_data$q5,
    h0_data$exporter_dummy
  ),
  "Q5 must not be equivalent to exporter_dummy."
)


cat(
  "\nQ1 / COUNTRY-FE ABSORPTION PROVENANCE\n",
  "=====================================\n",
  sep = ""
)

cat(
  "Q1 MEMBERSHIP TIME-INVARIANT | 20/20 PASS\n"
)

cat(
  "COUNTRIES ALWAYS IN Q1 | ",
  paste(
    observed_q1_countries,
    collapse = "|"
  ),
  "\n",
  sep = ""
)

cat(
  "Q1 COUNTRY SET SHA256 | ",
  observed_q1_sha,
  "\n",
  sep = ""
)

cat(
  "EXPECTED LOWER-ORDER ABSORPTION | exactly one q2-q5 term per descriptive/formal fit\n"
)


# ==============================================================================
# 11. Frozen formulas
# ==============================================================================

FORMULA_DESCRIPTIVE <-
  lp_response ~
  shock_x_q2 +
  shock_x_q3 +
  shock_x_q4 +
  shock_x_q5 +
  q2 +
  q3 +
  q4 +
  q5 +
  dln_exr_lag1 +
  dln_exr_lag2 |
  iso3 + date_fe


FORMULA_FORMAL_BASE <-
  lp_response ~
  shock_x_exposure +
  energy_exposure_lag1y_z +
  q2 +
  q3 +
  q4 +
  q5 +
  exposure_x_q2 +
  exposure_x_q3 +
  exposure_x_q4 +
  exposure_x_q5 +
  dln_exr_lag1 +
  dln_exr_lag2 |
  iso3 + date_fe


FORMULA_FORMAL_FULL <-
  lp_response ~
  shock_x_exposure +
  energy_exposure_lag1y_z +
  q2 +
  q3 +
  q4 +
  q5 +
  exposure_x_q2 +
  exposure_x_q3 +
  exposure_x_q4 +
  exposure_x_q5 +
  dev_shock_q2 +
  dev_shock_q3 +
  dev_shock_q4 +
  dev_shock_q5 +
  dev_sxe_q2 +
  dev_sxe_q3 +
  dev_sxe_q4 +
  dev_sxe_q5 +
  dln_exr_lag1 +
  dln_exr_lag2 |
  iso3 + date_fe


FORMULA_SPLIT <-
  lp_response ~
  shock_x_exposure +
  shock_x_exporter +
  shock_x_exposure_x_exporter +
  energy_exposure_lag1y_z +
  exposure_x_exporter +
  dln_exr_lag1 +
  dln_exr_lag2 |
  iso3 + date_fe


FORMULA_TEXT <- c(
  
  R2_4_descriptive_quintiles =
    paste0(
      "lp_response ~ shock_x_q2 + shock_x_q3 + shock_x_q4 + shock_x_q5 + ",
      "q2 + q3 + q4 + q5 + dln_exr_lag1 + dln_exr_lag2 | iso3 + date_fe"
    ),
  
  R2_4_linearity_base =
    paste0(
      "lp_response ~ shock_x_exposure + energy_exposure_lag1y_z + ",
      "q2 + q3 + q4 + q5 + exposure_x_q2 + exposure_x_q3 + ",
      "exposure_x_q4 + exposure_x_q5 + dln_exr_lag1 + dln_exr_lag2 | ",
      "iso3 + date_fe"
    ),
  
  R2_4_linearity_full =
    paste0(
      "lp_response ~ shock_x_exposure + energy_exposure_lag1y_z + ",
      "q2 + q3 + q4 + q5 + exposure_x_q2 + exposure_x_q3 + ",
      "exposure_x_q4 + exposure_x_q5 + ",
      "dev_shock_q2 + dev_shock_q3 + dev_shock_q4 + dev_shock_q5 + ",
      "dev_sxe_q2 + dev_sxe_q3 + dev_sxe_q4 + dev_sxe_q5 + ",
      "dln_exr_lag1 + dln_exr_lag2 | iso3 + date_fe"
    ),
  
  R2_4_pooled_exporter_importer_split =
    paste0(
      "lp_response ~ shock_x_exposure + shock_x_exporter + ",
      "shock_x_exposure_x_exporter + energy_exposure_lag1y_z + ",
      "exposure_x_exporter + dln_exr_lag1 + dln_exr_lag2 | ",
      "iso3 + date_fe"
    )
)


RHS_DESCRIPTIVE <- c(
  DESCRIPTIVE_FOCAL_TERMS,
  LOWER_Q_TERMS,
  CONTROL_TERMS
)


RHS_FORMAL_BASE <- c(
  "shock_x_exposure",
  "energy_exposure_lag1y_z",
  LOWER_Q_TERMS,
  EXPOSURE_Q_TERMS,
  CONTROL_TERMS
)


RHS_FORMAL_FULL <- c(
  RHS_FORMAL_BASE,
  FORMAL_DEVIATION_TERMS
)


RHS_SPLIT <- c(
  "shock_x_exposure",
  "shock_x_exporter",
  "shock_x_exposure_x_exporter",
  "energy_exposure_lag1y_z",
  "exposure_x_exporter",
  CONTROL_TERMS
)


# ==============================================================================
# 12. Result collectors
# ==============================================================================

descriptive_rows <- list()
adjacent_rows <- list()

formal_base_rows <- list()
formal_full_rows <- list()
wald_rows <- list()

split_direct_rows <- list()
split_slope_rows <- list()

diagnostic_rows <- list()

psd_matrix_rows <- list()
psd_term_rows <- list()


# ==============================================================================
# 13. Estimate all four frozen model families
# ==============================================================================

for (h in HORIZONS) {
  
  d <- sample_by_h[[
    as.character(
      h
    )
  ]]
  
  
  sample_sha <- sample_check %>%
    filter(
      horizon == h
    ) %>%
    pull(
      sample_key_sha256
    )
  
  
  stop_check(
    length(
      sample_sha
    ) == 1L,
    paste0(
      "Sample SHA lookup failed at h=",
      h
    )
  )
  
  
  # ============================================================================
  # A. Descriptive quintile model
  # ============================================================================
  
  desc_fit_capture <- capture_conditions({
    
    fixest::feols(
      FORMULA_DESCRIPTIVE,
      data =
        d,
      vcov =
        ~ iso3 + date_fe,
      nthreads =
        1
    )
  })
  
  
  desc_fit <- desc_fit_capture$value
  
  
  desc_structure <- validate_model_structure(
    model =
      desc_fit,
    
    model_name =
      MODEL_DESCRIPTIVE,
    
    horizon =
      h,
    
    rhs_terms =
      RHS_DESCRIPTIVE,
    
    expected_collin_count =
      1L,
    
    allowed_collin_terms =
      LOWER_Q_TERMS
  )
  
  
  desc_extract_capture <- capture_conditions({
    
    direct <- extract_direct_terms(
      model =
        desc_fit,
      
      model_name =
        MODEL_DESCRIPTIVE,
      
      horizon =
        h,
      
      data_used =
        d,
      
      terms =
        DESCRIPTIVE_FOCAL_TERMS,
      
      sample_key_sha256 =
        sample_sha
    )
    
    
    adjacent <- bind_rows(
      
      linear_combination(
        model =
          desc_fit,
        
        model_name =
          MODEL_DESCRIPTIVE,
        
        horizon =
          h,
        
        data_used =
          d,
        
        label =
          "theta3_minus_theta2",
        
        weights =
          c(
            shock_x_q3 =
              1,
            shock_x_q2 =
              -1
          ),
        
        sample_key_sha256 =
          sample_sha,
        
        expected_cluster_df =
          EXPECTED_CLUSTER_T_DF
      ),
      
      
      linear_combination(
        model =
          desc_fit,
        
        model_name =
          MODEL_DESCRIPTIVE,
        
        horizon =
          h,
        
        data_used =
          d,
        
        label =
          "theta4_minus_theta3",
        
        weights =
          c(
            shock_x_q4 =
              1,
            shock_x_q3 =
              -1
          ),
        
        sample_key_sha256 =
          sample_sha,
        
        expected_cluster_df =
          EXPECTED_CLUSTER_T_DF
      ),
      
      
      linear_combination(
        model =
          desc_fit,
        
        model_name =
          MODEL_DESCRIPTIVE,
        
        horizon =
          h,
        
        data_used =
          d,
        
        label =
          "theta5_minus_theta4",
        
        weights =
          c(
            shock_x_q5 =
              1,
            shock_x_q4 =
              -1
          ),
        
        sample_key_sha256 =
          sample_sha,
        
        expected_cluster_df =
          EXPECTED_CLUSTER_T_DF
      )
    )
    
    
    list(
      direct =
        direct,
      
      adjacent =
        adjacent
    )
  })
  
  
  descriptive_rows[[
    length(
      descriptive_rows
    ) +
      1L
  ]] <- desc_extract_capture$value$direct
  
  
  adjacent_rows[[
    length(
      adjacent_rows
    ) +
      1L
  ]] <- desc_extract_capture$value$adjacent
  
  
  desc_warnings <- c(
    desc_fit_capture$warnings,
    desc_extract_capture$warnings
  )
  
  
  desc_messages <- c(
    desc_fit_capture$messages,
    desc_extract_capture$messages
  )
  
  
  desc_diag <- make_model_diagnostic(
    model =
      desc_fit,
    
    model_name =
      MODEL_DESCRIPTIVE,
    
    horizon =
      h,
    
    formula_text =
      FORMULA_TEXT[[
        MODEL_DESCRIPTIVE
      ]],
    
    data_used =
      d,
    
    sample_key_sha256 =
      sample_sha,
    
    expected_collin_count =
      1L,
    
    allowed_collin_terms =
      LOWER_Q_TERMS,
    
    collin_vars =
      desc_structure$collin_vars,
    
    warnings =
      desc_warnings,
    
    messages =
      desc_messages
  )
  
  
  diagnostic_rows[[
    length(
      diagnostic_rows
    ) +
      1L
  ]] <- desc_diag
  
  
  desc_psd <- build_psd_provenance(
    model =
      desc_fit,
    
    model_name =
      MODEL_DESCRIPTIVE,
    
    horizon =
      h,
    
    audit_terms =
      DESCRIPTIVE_FOCAL_TERMS,
    
    warning_flag =
      desc_diag$condition_mentions_vcov_or_psd[[1]]
  )
  
  
  psd_matrix_rows[[
    length(
      psd_matrix_rows
    ) +
      1L
  ]] <- desc_psd$matrix
  
  
  psd_term_rows[[
    length(
      psd_term_rows
    ) +
      1L
  ]] <- desc_psd$terms
  
  
  # ============================================================================
  # B1. Formal BASE model
  # ============================================================================
  
  base_fit_capture <- capture_conditions({
    
    fixest::feols(
      FORMULA_FORMAL_BASE,
      data =
        d,
      vcov =
        ~ iso3 + date_fe,
      nthreads =
        1
    )
  })
  
  
  base_fit <- base_fit_capture$value
  
  
  base_structure <- validate_model_structure(
    model =
      base_fit,
    
    model_name =
      MODEL_FORMAL_BASE,
    
    horizon =
      h,
    
    rhs_terms =
      RHS_FORMAL_BASE,
    
    expected_collin_count =
      1L,
    
    allowed_collin_terms =
      LOWER_Q_TERMS
  )
  
  
  base_extract_capture <- capture_conditions({
    
    extract_direct_terms(
      model =
        base_fit,
      
      model_name =
        MODEL_FORMAL_BASE,
      
      horizon =
        h,
      
      data_used =
        d,
      
      terms =
        "shock_x_exposure",
      
      sample_key_sha256 =
        sample_sha
    )
  })
  
  
  formal_base_rows[[
    length(
      formal_base_rows
    ) +
      1L
  ]] <- base_extract_capture$value
  
  
  base_warnings <- c(
    base_fit_capture$warnings,
    base_extract_capture$warnings
  )
  
  
  base_messages <- c(
    base_fit_capture$messages,
    base_extract_capture$messages
  )
  
  
  base_diag <- make_model_diagnostic(
    model =
      base_fit,
    
    model_name =
      MODEL_FORMAL_BASE,
    
    horizon =
      h,
    
    formula_text =
      FORMULA_TEXT[[
        MODEL_FORMAL_BASE
      ]],
    
    data_used =
      d,
    
    sample_key_sha256 =
      sample_sha,
    
    expected_collin_count =
      1L,
    
    allowed_collin_terms =
      LOWER_Q_TERMS,
    
    collin_vars =
      base_structure$collin_vars,
    
    warnings =
      base_warnings,
    
    messages =
      base_messages
  )
  
  
  diagnostic_rows[[
    length(
      diagnostic_rows
    ) +
      1L
  ]] <- base_diag
  
  
  base_psd <- build_psd_provenance(
    model =
      base_fit,
    
    model_name =
      MODEL_FORMAL_BASE,
    
    horizon =
      h,
    
    audit_terms =
      "shock_x_exposure",
    
    warning_flag =
      base_diag$condition_mentions_vcov_or_psd[[1]]
  )
  
  
  psd_matrix_rows[[
    length(
      psd_matrix_rows
    ) +
      1L
  ]] <- base_psd$matrix
  
  
  psd_term_rows[[
    length(
      psd_term_rows
    ) +
      1L
  ]] <- base_psd$terms
  
  
  # ============================================================================
  # B2. Formal FULL model + eight-deviation Wald
  # ============================================================================
  
  full_fit_capture <- capture_conditions({
    
    fixest::feols(
      FORMULA_FORMAL_FULL,
      data =
        d,
      vcov =
        ~ iso3 + date_fe,
      nthreads =
        1
    )
  })
  
  
  full_fit <- full_fit_capture$value
  
  
  full_structure <- validate_model_structure(
    model =
      full_fit,
    
    model_name =
      MODEL_FORMAL_FULL,
    
    horizon =
      h,
    
    rhs_terms =
      RHS_FORMAL_FULL,
    
    expected_collin_count =
      1L,
    
    allowed_collin_terms =
      LOWER_Q_TERMS
  )
  
  
  stop_check(
    all(
      FORMAL_DEVIATION_TERMS %in%
        names(
          stats::coef(
            full_fit
          )
        )
    ),
    paste0(
      "Formal eight-deviation block not fully estimated at h=",
      h
    )
  )
  
  
  full_extract_capture <- capture_conditions({
    
    direct <- extract_direct_terms(
      model =
        full_fit,
      
      model_name =
        MODEL_FORMAL_FULL,
      
      horizon =
        h,
      
      data_used =
        d,
      
      terms =
        FORMAL_FULL_REPORT_TERMS,
      
      sample_key_sha256 =
        sample_sha
    )
    
    
    wald_cluster_df_t <- as.numeric(
      fixest::degrees_freedom(
        full_fit,
        type = "t",
        vcov = ~ iso3 + date_fe
      )
    )
    
    
    stop_check(
      length(
        wald_cluster_df_t
      ) == 1L &&
        is.finite(
          wald_cluster_df_t
        ) &&
        abs(
          wald_cluster_df_t -
            EXPECTED_CLUSTER_T_DF
        ) <=
        1e-12,
      paste0(
        "Unexpected clustered t/Wald reference df at h=",
        h,
        ". Expected ",
        EXPECTED_CLUSTER_T_DF,
        "; observed ",
        wald_cluster_df_t
      )
    )
    
    
    wald_result <- fixest::wald(
      full_fit,
      keep =
        "^dev_",
      print =
        FALSE,
      vcov =
        ~ iso3 + date_fe,
      vcov_fix =
        TRUE,
      nthreads =
        1
    )
    
    
    stop_check(
      all(
        c(
          "stat",
          "p",
          "df1",
          "df2"
        ) %in%
          names(
            wald_result
          )
      ),
      paste0(
        "Unexpected fixest::wald return structure at h=",
        h
      )
    )
    
    
    stop_check(
      is.finite(
        wald_result[[
          "df1"
        ]]
      ) &&
        abs(
          wald_result[[
            "df1"
          ]] -
            EXPECTED_WALD_DF1
        ) <=
        1e-12,
      paste0(
        "Formal Wald test does not contain exactly 8 restrictions at h=",
        h,
        ". Observed df1 = ",
        wald_result[[
          "df1"
        ]]
      )
    )
    
    
    stop_check(
      is.finite(
        wald_result[[
          "df2"
        ]]
      ) &&
        abs(
          wald_result[[
            "df2"
          ]] -
            wald_cluster_df_t
        ) <=
        1e-12,
      paste0(
        "fixest::wald df2 does not match clustered t df at h=",
        h,
        ". Wald df2=",
        wald_result[[
          "df2"
        ]],
        "; clustered df=",
        wald_cluster_df_t
      )
    )
    
    
    stop_check(
      abs(
        wald_result[[
          "df2"
        ]] -
          EXPECTED_CLUSTER_T_DF
      ) <=
        1e-12,
      paste0(
        "Formal Wald df2 is not the frozen cluster reference df=19 at h=",
        h,
        ". Observed df2=",
        wald_result[[
          "df2"
        ]]
      )
    )
    
    
    stop_check(
      is.finite(
        wald_result[[
          "stat"
        ]]
      ) &&
        is.finite(
          wald_result[[
            "p"
          ]]
        ),
      paste0(
        "Formal Wald result contains non-finite values at h=",
        h
      )
    )
    
    
    wald_p_recomputed <- stats::pf(
      wald_result[[
        "stat"
      ]],
      df1 =
        EXPECTED_WALD_DF1,
      df2 =
        EXPECTED_CLUSTER_T_DF,
      lower.tail =
        FALSE
    )
    
    
    stop_check(
      abs(
        wald_p_recomputed -
          wald_result[[
            "p"
          ]]
      ) <=
        1e-12,
      paste0(
        "fixest Wald p-value/reference-distribution identity failed at h=",
        h,
        ". Returned p=",
        format(
          wald_result[[
            "p"
          ]],
          digits = 17
        ),
        "; recomputed F(8,19) p=",
        format(
          wald_p_recomputed,
          digits = 17
        )
      )
    )
    
    
    wald_row <- tibble(
      model =
        MODEL_FORMAL_FULL,
      
      horizon =
        h,
      
      null_hypothesis =
        paste(
          FORMAL_DEVIATION_TERMS,
          "= 0",
          collapse = "; "
        ),
      
      restriction_count =
        EXPECTED_WALD_DF1,
      
      statistic =
        as.numeric(
          wald_result[[
            "stat"
          ]]
        ),
      
      p_value =
        as.numeric(
          wald_result[[
            "p"
          ]]
        ),
      
      df1 =
        as.numeric(
          wald_result[[
            "df1"
          ]]
        ),
      
      df2 =
        as.numeric(
          wald_result[[
            "df2"
          ]]
        ),
      
      df2_cluster_reference =
        wald_cluster_df_t,
      
      p_value_recomputed_cluster_F =
        wald_p_recomputed,
      
      df2_matches_cluster_t_df =
        TRUE,
      
      p_value_cluster_F_identity =
        TRUE,
      
      vcov =
        "two-way clustered by iso3 and date_fe",
      
      test_engine =
        "fixest::wald",
      
      reference_distribution =
        "F(df1=8, df2=19)",
      
      interpretation_if_p_ge_0_05 =
        paste0(
          "No statistically detectable deviation from the linear ",
          "interaction specification; does not prove linearity."
        ),
      
      n_obs =
        as.integer(
          stats::nobs(
            full_fit
          )
        ),
      
      n_countries =
        as.integer(
          n_distinct(
            d$iso3
          )
        ),
      
      n_months =
        as.integer(
          n_distinct(
            d$date_fe
          )
        ),
      
      sample_key_sha256 =
        sample_sha,
      
      is_h11 =
        h ==
        MAIN_REPORTING_HORIZON
    )
    
    
    list(
      direct =
        direct,
      
      wald =
        wald_row
    )
  })
  
  
  formal_full_rows[[
    length(
      formal_full_rows
    ) +
      1L
  ]] <- full_extract_capture$value$direct
  
  
  wald_rows[[
    length(
      wald_rows
    ) +
      1L
  ]] <- full_extract_capture$value$wald
  
  
  full_warnings <- c(
    full_fit_capture$warnings,
    full_extract_capture$warnings
  )
  
  
  full_messages <- c(
    full_fit_capture$messages,
    full_extract_capture$messages
  )
  
  
  full_diag <- make_model_diagnostic(
    model =
      full_fit,
    
    model_name =
      MODEL_FORMAL_FULL,
    
    horizon =
      h,
    
    formula_text =
      FORMULA_TEXT[[
        MODEL_FORMAL_FULL
      ]],
    
    data_used =
      d,
    
    sample_key_sha256 =
      sample_sha,
    
    expected_collin_count =
      1L,
    
    allowed_collin_terms =
      LOWER_Q_TERMS,
    
    collin_vars =
      full_structure$collin_vars,
    
    warnings =
      full_warnings,
    
    messages =
      full_messages
  )
  
  
  diagnostic_rows[[
    length(
      diagnostic_rows
    ) +
      1L
  ]] <- full_diag
  
  
  full_psd <- build_psd_provenance(
    model =
      full_fit,
    
    model_name =
      MODEL_FORMAL_FULL,
    
    horizon =
      h,
    
    audit_terms =
      FORMAL_FULL_REPORT_TERMS,
    
    warning_flag =
      full_diag$condition_mentions_vcov_or_psd[[1]]
  )
  
  
  psd_matrix_rows[[
    length(
      psd_matrix_rows
    ) +
      1L
  ]] <- full_psd$matrix
  
  
  psd_term_rows[[
    length(
      psd_term_rows
    ) +
      1L
  ]] <- full_psd$terms
  
  
  # ============================================================================
  # C. Pooled exporter/importer split-slope model
  # ============================================================================
  
  split_fit_capture <- capture_conditions({
    
    fixest::feols(
      FORMULA_SPLIT,
      data =
        d,
      vcov =
        ~ iso3 + date_fe,
      nthreads =
        1
    )
  })
  
  
  split_fit <- split_fit_capture$value
  
  
  split_structure <- validate_model_structure(
    model =
      split_fit,
    
    model_name =
      MODEL_SPLIT,
    
    horizon =
      h,
    
    rhs_terms =
      RHS_SPLIT,
    
    expected_collin_count =
      0L,
    
    allowed_collin_terms =
      character(
        0
      )
  )
  
  
  split_extract_capture <- capture_conditions({
    
    direct <- extract_direct_terms(
      model =
        split_fit,
      
      model_name =
        MODEL_SPLIT,
      
      horizon =
        h,
      
      data_used =
        d,
      
      terms =
        SPLIT_DIRECT_TERMS,
      
      sample_key_sha256 =
        sample_sha
    )
    
    
    slopes <- bind_rows(
      
      linear_combination(
        model =
          split_fit,
        
        model_name =
          MODEL_SPLIT,
        
        horizon =
          h,
        
        data_used =
          d,
        
        label =
          "importer_slope_beta",
        
        weights =
          c(
            shock_x_exposure =
              1
          ),
        
        sample_key_sha256 =
          sample_sha,
        
        expected_cluster_df =
          EXPECTED_CLUSTER_T_DF
      ),
      
      
      linear_combination(
        model =
          split_fit,
        
        model_name =
          MODEL_SPLIT,
        
        horizon =
          h,
        
        data_used =
          d,
        
        label =
          "exporter_slope_beta_plus_delta",
        
        weights =
          c(
            shock_x_exposure =
              1,
            
            shock_x_exposure_x_exporter =
              1
          ),
        
        sample_key_sha256 =
          sample_sha,
        
        expected_cluster_df =
          EXPECTED_CLUSTER_T_DF
      ),
      
      
      linear_combination(
        model =
          split_fit,
        
        model_name =
          MODEL_SPLIT,
        
        horizon =
          h,
        
        data_used =
          d,
        
        label =
          "slope_difference_delta_exporter_minus_importer",
        
        weights =
          c(
            shock_x_exposure_x_exporter =
              1
          ),
        
        sample_key_sha256 =
          sample_sha,
        
        expected_cluster_df =
          EXPECTED_CLUSTER_T_DF
      )
    )
    
    
    list(
      direct =
        direct,
      
      slopes =
        slopes
    )
  })
  
  
  split_direct_rows[[
    length(
      split_direct_rows
    ) +
      1L
  ]] <- split_extract_capture$value$direct
  
  
  split_slope_rows[[
    length(
      split_slope_rows
    ) +
      1L
  ]] <- split_extract_capture$value$slopes
  
  
  split_warnings <- c(
    split_fit_capture$warnings,
    split_extract_capture$warnings
  )
  
  
  split_messages <- c(
    split_fit_capture$messages,
    split_extract_capture$messages
  )
  
  
  split_diag <- make_model_diagnostic(
    model =
      split_fit,
    
    model_name =
      MODEL_SPLIT,
    
    horizon =
      h,
    
    formula_text =
      FORMULA_TEXT[[
        MODEL_SPLIT
      ]],
    
    data_used =
      d,
    
    sample_key_sha256 =
      sample_sha,
    
    expected_collin_count =
      0L,
    
    allowed_collin_terms =
      character(
        0
      ),
    
    collin_vars =
      split_structure$collin_vars,
    
    warnings =
      split_warnings,
    
    messages =
      split_messages
  )
  
  
  diagnostic_rows[[
    length(
      diagnostic_rows
    ) +
      1L
  ]] <- split_diag
  
  
  split_psd <- build_psd_provenance(
    model =
      split_fit,
    
    model_name =
      MODEL_SPLIT,
    
    horizon =
      h,
    
    audit_terms =
      SPLIT_DIRECT_TERMS,
    
    warning_flag =
      split_diag$condition_mentions_vcov_or_psd[[1]]
  )
  
  
  psd_matrix_rows[[
    length(
      psd_matrix_rows
    ) +
      1L
  ]] <- split_psd$matrix
  
  
  psd_term_rows[[
    length(
      psd_term_rows
    ) +
      1L
  ]] <- split_psd$terms
}


# ==============================================================================
# 14. Assemble descriptive results
# ==============================================================================

descriptive_key_terms <- bind_rows(
  descriptive_rows
) %>%
  mutate(
    quintile =
      dplyr::recode(
        term,
        shock_x_q2 =
          "Q2",
        shock_x_q3 =
          "Q3",
        shock_x_q4 =
          "Q4",
        shock_x_q5 =
          "Q5"
      ),
    
    estimand =
      paste0(
        quintile,
        "_minus_Q1_shock_response_difference"
      ),
    
    reference_group =
      "Q1",
    
    reference_interpretation =
      "Q1 omitted reference; Q1=0 is normalization, not estimated zero effect."
  ) %>%
  arrange(
    horizon,
    quintile
  )


adjacent_contrasts <- bind_rows(
  adjacent_rows
) %>%
  arrange(
    horizon,
    estimand
  )


stop_check(
  nrow(
    descriptive_key_terms
  ) ==
    52L,
  "Descriptive quintile key-term table must contain 52 rows."
)


stop_check(
  nrow(
    adjacent_contrasts
  ) ==
    39L,
  "Adjacent-contrast table must contain 39 rows."
)


ordering_rows <- lapply(
  HORIZONS,
  function(h) {
    
    x <- descriptive_key_terms %>%
      filter(
        horizon == h
      ) %>%
      select(
        quintile,
        estimate
      )
    
    
    stop_check(
      nrow(
        x
      ) == 4L,
      paste0(
        "Expected four descriptive quintile coefficients at h=",
        h
      )
    )
    
    
    theta <- setNames(
      x$estimate,
      x$quintile
    )
    
    
    stop_check(
      all(
        c(
          "Q2",
          "Q3",
          "Q4",
          "Q5"
        ) %in%
          names(
            theta
          )
      ),
      paste0(
        "Missing descriptive quintile estimate at h=",
        h
      )
    )
    
    
    tibble(
      horizon =
        h,
      
      theta2 =
        unname(
          theta[[
            "Q2"
          ]]
        ),
      
      theta3 =
        unname(
          theta[[
            "Q3"
          ]]
        ),
      
      theta4 =
        unname(
          theta[[
            "Q4"
          ]]
        ),
      
      theta5 =
        unname(
          theta[[
            "Q5"
          ]]
        ),
      
      expected_linear_order =
        "theta2 >= theta3 >= theta4 >= theta5",
      
      weak_order_indicator =
        theta[[
          "Q2"
        ]] >=
        theta[[
          "Q3"
        ]] &&
        theta[[
          "Q3"
        ]] >=
        theta[[
          "Q4"
        ]] &&
        theta[[
          "Q4"
        ]] >=
        theta[[
          "Q5"
        ]],
      
      imposed_in_estimation =
        FALSE,
      
      is_h11 =
        h ==
        MAIN_REPORTING_HORIZON
    )
  }
)


descriptive_ordering <- bind_rows(
  ordering_rows
) %>%
  arrange(
    horizon
  )


stop_check(
  nrow(
    descriptive_ordering
  ) ==
    13L,
  "Descriptive ordering table must contain 13 rows."
)


q1_plot_rows <- sample_check %>%
  transmute(
    horizon,
    
    quintile =
      "Q1",
    
    term =
      "reference_normalization",
    
    estimand =
      "Q1_reference_normalization",
    
    estimate =
      0,
    
    std_error =
      NA_real_,
    
    conf_low_95 =
      NA_real_,
    
    conf_high_95 =
      NA_real_,
    
    p_value =
      NA_real_,
    
    estimate_percent_approx =
      0,
    
    conf_low_95_percent_approx =
      NA_real_,
    
    conf_high_95_percent_approx =
      NA_real_,
    
    reference_normalization =
      TRUE,
    
    interpretation =
      "Q1=0 is a reference normalization, not an estimated zero effect.",
    
    is_h11 =
      horizon ==
      MAIN_REPORTING_HORIZON
  )


q2_q5_plot_rows <- descriptive_key_terms %>%
  transmute(
    horizon,
    quintile,
    term,
    estimand,
    
    estimate,
    std_error,
    conf_low_95,
    conf_high_95,
    p_value,
    
    estimate_percent_approx =
      100 *
      estimate,
    
    conf_low_95_percent_approx =
      100 *
      conf_low_95,
    
    conf_high_95_percent_approx =
      100 *
      conf_high_95,
    
    reference_normalization =
      FALSE,
    
    interpretation =
      "Estimated shock-response differential relative to Q1.",
    
    is_h11
  )


descriptive_plot_data <- bind_rows(
  q1_plot_rows,
  q2_q5_plot_rows
) %>%
  mutate(
    quintile_order =
      match(
        quintile,
        c(
          "Q1",
          "Q2",
          "Q3",
          "Q4",
          "Q5"
        )
      )
  ) %>%
  arrange(
    horizon,
    quintile_order
  ) %>%
  select(
    -quintile_order
  )


stop_check(
  nrow(
    descriptive_plot_data
  ) ==
    65L,
  "Descriptive plot-data table must contain 65 rows."
)


# ==============================================================================
# 15. Assemble formal linearity test
# ==============================================================================

linearity_base_core <- bind_rows(
  formal_base_rows
) %>%
  mutate(
    term_role =
      "linear_Shock_x_Exposure_term_in_nested_base"
  ) %>%
  arrange(
    horizon
  )


linearity_full_key_terms <- bind_rows(
  formal_full_rows
) %>%
  mutate(
    term_role =
      case_when(
        term ==
          "shock_x_exposure" ~
          "linear_Shock_x_Exposure_term",
        
        grepl(
          "^dev_shock_q",
          term
        ) ~
          "Shock_x_quintile_deviation",
        
        grepl(
          "^dev_sxe_q",
          term
        ) ~
          "Shock_x_Exposure_x_quintile_slope_deviation",
        
        TRUE ~
          "unexpected"
      )
  ) %>%
  arrange(
    horizon,
    match(
      term,
      FORMAL_FULL_REPORT_TERMS
    )
  )


linearity_wald <- bind_rows(
  wald_rows
) %>%
  arrange(
    horizon
  )


stop_check(
  nrow(
    linearity_base_core
  ) ==
    13L,
  "Linearity-base core table must contain 13 rows."
)


stop_check(
  nrow(
    linearity_full_key_terms
  ) ==
    117L,
  "Linearity-full key-term table must contain 117 rows."
)


stop_check(
  nrow(
    linearity_wald
  ) ==
    13L &&
    all(
      linearity_wald$restriction_count ==
        EXPECTED_WALD_DF1
    ) &&
    all(
      abs(
        linearity_wald$df1 -
          EXPECTED_WALD_DF1
      ) <=
        1e-12
    ),
  "Eight-deviation Wald test failed its 13×8 restriction gate."
)


stop_check(
  all(
    abs(
      linearity_wald$df2 -
        EXPECTED_CLUSTER_T_DF
    ) <=
      1e-12
  ),
  "At least one formal Wald df2 is not equal to the frozen cluster df=19."
)


stop_check(
  all(
    abs(
      linearity_wald$df2_cluster_reference -
        EXPECTED_CLUSTER_T_DF
    ) <=
      1e-12
  ) &&
    all(
      linearity_wald$df2_matches_cluster_t_df
    ),
  "At least one formal Wald clustered-df identity gate failed."
)


stop_check(
  all(
    abs(
      linearity_wald$p_value -
        linearity_wald$p_value_recomputed_cluster_F
    ) <=
      1e-12
  ) &&
    all(
      linearity_wald$p_value_cluster_F_identity
    ),
  "At least one formal Wald F-reference p-value identity gate failed."
)


# ==============================================================================
# 16. Assemble pooled split-slope results
# ==============================================================================

split_key_terms <- bind_rows(
  split_direct_rows
) %>%
  mutate(
    term_role =
      case_when(
        term ==
          "shock_x_exposure" ~
          "importer_exposure_slope_beta",
        
        term ==
          "shock_x_exporter" ~
          "exporter_common_shock_response_difference",
        
        term ==
          "shock_x_exposure_x_exporter" ~
          "exporter_minus_importer_exposure_slope_difference_delta",
        
        TRUE ~
          "unexpected"
      ),
    
    expected_sign =
      "not_prespecified_in_contract"
  ) %>%
  arrange(
    horizon,
    match(
      term,
      SPLIT_DIRECT_TERMS
    )
  )


split_slopes <- bind_rows(
  split_slope_rows
) %>%
  mutate(
    expected_sign =
      "not_prespecified_in_contract"
  ) %>%
  arrange(
    horizon,
    match(
      estimand,
      c(
        "importer_slope_beta",
        "exporter_slope_beta_plus_delta",
        "slope_difference_delta_exporter_minus_importer"
      )
    )
  )


stop_check(
  nrow(
    split_key_terms
  ) ==
    39L,
  "Split direct-key-term table must contain 39 rows."
)


stop_check(
  nrow(
    split_slopes
  ) ==
    39L,
  "Split-slope linear-combination table must contain 39 rows."
)


# ==============================================================================
# 17. Model diagnostics / collinearity gates
# ==============================================================================

model_diagnostics <- bind_rows(
  diagnostic_rows
) %>%
  mutate(
    model_order =
      match(
        model,
        MODEL_ORDER
      )
  ) %>%
  arrange(
    model_order,
    horizon
  ) %>%
  select(
    -model_order
  )


stop_check(
  nrow(
    model_diagnostics
  ) ==
    EXPECTED_MODEL_FITS,
  paste0(
    "Expected 52 model fits; observed ",
    nrow(
      model_diagnostics
    )
  )
)


desc_diag_check <- model_diagnostics %>%
  filter(
    model ==
      MODEL_DESCRIPTIVE
  )


base_diag_check <- model_diagnostics %>%
  filter(
    model ==
      MODEL_FORMAL_BASE
  )


full_diag_check <- model_diagnostics %>%
  filter(
    model ==
      MODEL_FORMAL_FULL
  )


split_diag_check <- model_diagnostics %>%
  filter(
    model ==
      MODEL_SPLIT
  )


stop_check(
  nrow(
    desc_diag_check
  ) ==
    13L &&
    all(
      desc_diag_check$observed_collin_count ==
        1L
    ),
  "Descriptive model must have exactly one allowed lower-order Q deletion at every horizon."
)


stop_check(
  nrow(
    base_diag_check
  ) ==
    13L &&
    all(
      base_diag_check$observed_collin_count ==
        1L
    ),
  "Formal base must have exactly one allowed lower-order Q deletion at every horizon."
)


stop_check(
  nrow(
    full_diag_check
  ) ==
    13L &&
    all(
      full_diag_check$observed_collin_count ==
        1L
    ),
  "Formal full must have exactly one allowed lower-order Q deletion at every horizon."
)


stop_check(
  nrow(
    split_diag_check
  ) ==
    13L &&
    all(
      split_diag_check$observed_collin_count ==
        0L
    ),
  "Pooled split-slope model must have zero collinearity deletions at every horizon."
)


all_q_deletions <- c(
  desc_diag_check$collin_vars,
  base_diag_check$collin_vars,
  full_diag_check$collin_vars
)


stop_check(
  all(
    all_q_deletions %in%
      LOWER_Q_TERMS
  ),
  "At least one forbidden non-lower-order term was deleted."
)


# ==============================================================================
# 18. Persist VCOV / PSD provenance for ALL 52 fits
# ==============================================================================

vcov_psd_matrix_audit <- bind_rows(
  psd_matrix_rows
) %>%
  mutate(
    model_order =
      match(
        model,
        MODEL_ORDER
      )
  ) %>%
  arrange(
    model_order,
    horizon
  ) %>%
  select(
    -model_order
  )


vcov_psd_term_audit <- bind_rows(
  psd_term_rows
) %>%
  mutate(
    model_order =
      match(
        model,
        MODEL_ORDER
      )
  ) %>%
  arrange(
    model_order,
    horizon,
    term
  ) %>%
  select(
    -model_order
  )


stop_check(
  nrow(
    vcov_psd_matrix_audit
  ) ==
    EXPECTED_PSD_MATRIX_ROWS,
  paste0(
    "VCOV matrix provenance must contain 52 rows; observed ",
    nrow(
      vcov_psd_matrix_audit
    )
  )
)


stop_check(
  nrow(
    vcov_psd_term_audit
  ) ==
    EXPECTED_PSD_TERM_ROWS,
  paste0(
    "VCOV focal-term provenance must contain 221 rows; observed ",
    nrow(
      vcov_psd_term_audit
    )
  )
)


stop_check(
  all(
    vcov_psd_matrix_audit$stored_vs_explicit_fixed_pass
  ),
  "At least one fit's stored VCOV differs from explicit corrected VCOV beyond scale-aware tolerance."
)


stop_check(
  all(
    vcov_psd_matrix_audit$stored_vs_explicit_fixed_max_abs_diff <=
      vcov_psd_matrix_audit$correction_tolerance
  ),
  "Stored-vs-explicit-fixed VCOV tolerance gate failed."
)


n_warning_models <- sum(
  model_diagnostics$warning_count >
    0L
)


n_message_models <- sum(
  model_diagnostics$message_count >
    0L
)


n_vcov_warning_models <- sum(
  model_diagnostics$condition_mentions_vcov_or_psd
)


n_vcov_correction_models <- sum(
  vcov_psd_matrix_audit$correction_applied
)


n_vcov_silent_correction_models <- sum(
  vcov_psd_matrix_audit$silent_correction
)


stop_check(
  sum(
    vcov_psd_matrix_audit$warning_flag
  ) ==
    n_vcov_warning_models,
  paste0(
    "VCOV warning-flag count mismatch.\n",
    "Diagnostics count: ",
    n_vcov_warning_models,
    "\nMatrix-audit count: ",
    sum(
      vcov_psd_matrix_audit$warning_flag
    )
  )
)


stop_check(
  all(
    vcov_psd_matrix_audit$silent_correction ==
      (
        vcov_psd_matrix_audit$correction_applied &
          !vcov_psd_matrix_audit$warning_flag
      )
  ),
  "silent_correction identity failed."
)


# ==============================================================================
# 19. Final pre-write structural gates
# ==============================================================================

stop_check(
  all(
    sample_check$literal_sample_key_match
  ) &&
    all(
      sample_check$reconstructed_key_match
    ) &&
    all(
      sample_check$exact_r2_9_key_match
    ),
  "Exact-sample match field failed."
)


stop_check(
  all(
    !is.na(
      linearity_wald$p_value
    )
  ),
  "At least one formal Wald p-value is missing."
)


stop_check(
  all(
    abs(
      split_slopes$df_t -
        EXPECTED_CLUSTER_T_DF
    ) <=
      1e-12
  ),
  "At least one split-slope t df differs from 19."
)


stop_check(
  all(
    abs(
      adjacent_contrasts$df_t -
        EXPECTED_CLUSTER_T_DF
    ) <=
      1e-12
  ),
  "At least one adjacent-contrast t df differs from 19."
)


# ==============================================================================
# 20. Output paths
# ==============================================================================

OUT_DIR <- file.path(
  PROJECT_ROOT,
  "results/tables"
)


OUT_SAMPLE_CHECK <- file.path(
  OUT_DIR,
  "nonlinearity_sample_check.csv"
)


OUT_DESCRIPTIVE_KEY_TERMS <- file.path(
  OUT_DIR,
  "nonlinearity_quintile_key_terms.csv"
)


OUT_ADJACENT_CONTRASTS <- file.path(
  OUT_DIR,
  "nonlinearity_quintile_adjacent_contrasts.csv"
)


OUT_ORDERING <- file.path(
  OUT_DIR,
  "nonlinearity_quintile_ordering.csv"
)


OUT_PLOT_DATA <- file.path(
  OUT_DIR,
  "nonlinearity_quintile_plot_data.csv"
)


OUT_LINEARITY_BASE_CORE <- file.path(
  OUT_DIR,
  "nonlinearity_linearity_base_core.csv"
)


OUT_LINEARITY_FULL_KEY_TERMS <- file.path(
  OUT_DIR,
  "nonlinearity_linearity_full_key_terms.csv"
)


OUT_LINEARITY_WALD <- file.path(
  OUT_DIR,
  "nonlinearity_linearity_wald.csv"
)


OUT_SPLIT_KEY_TERMS <- file.path(
  OUT_DIR,
  "nonlinearity_split_key_terms.csv"
)


OUT_SPLIT_SLOPES <- file.path(
  OUT_DIR,
  "nonlinearity_split_slopes.csv"
)


OUT_MODEL_DIAGNOSTICS <- file.path(
  OUT_DIR,
  "nonlinearity_model_diagnostics.csv"
)


OUT_VCOV_PSD_MATRIX <- file.path(
  OUT_DIR,
  "nonlinearity_vcov_psd_matrix_audit.csv"
)


OUT_VCOV_PSD_TERMS <- file.path(
  OUT_DIR,
  "nonlinearity_vcov_psd_term_audit.csv"
)


OUT_AUDIT <- file.path(
  OUT_DIR,
  "nonlinearity_audit.csv"
)


# ==============================================================================
# 21. Deterministic non-audit writes
# ==============================================================================

sample_check_sha <- write_csv_identity_safe(
  sample_check,
  OUT_SAMPLE_CHECK
)


descriptive_key_terms_sha <- write_csv_identity_safe(
  descriptive_key_terms,
  OUT_DESCRIPTIVE_KEY_TERMS
)


adjacent_contrasts_sha <- write_csv_identity_safe(
  adjacent_contrasts,
  OUT_ADJACENT_CONTRASTS
)


ordering_sha <- write_csv_identity_safe(
  descriptive_ordering,
  OUT_ORDERING
)


plot_data_sha <- write_csv_identity_safe(
  descriptive_plot_data,
  OUT_PLOT_DATA
)


linearity_base_core_sha <- write_csv_identity_safe(
  linearity_base_core,
  OUT_LINEARITY_BASE_CORE
)


linearity_full_key_terms_sha <- write_csv_identity_safe(
  linearity_full_key_terms,
  OUT_LINEARITY_FULL_KEY_TERMS
)


linearity_wald_sha <- write_csv_identity_safe(
  linearity_wald,
  OUT_LINEARITY_WALD
)


split_key_terms_sha <- write_csv_identity_safe(
  split_key_terms,
  OUT_SPLIT_KEY_TERMS
)


split_slopes_sha <- write_csv_identity_safe(
  split_slopes,
  OUT_SPLIT_SLOPES
)


model_diagnostics_sha <- write_csv_identity_safe(
  model_diagnostics,
  OUT_MODEL_DIAGNOSTICS
)


vcov_psd_matrix_sha <- write_csv_identity_safe(
  vcov_psd_matrix_audit,
  OUT_VCOV_PSD_MATRIX
)


vcov_psd_terms_sha <- write_csv_identity_safe(
  vcov_psd_term_audit,
  OUT_VCOV_PSD_TERMS
)


# ==============================================================================
# 22. Persistent audit
# ==============================================================================

audit <- tibble(
  item = c(
    "audit_schema",
    "producer",
    "producer_sha256",
    "fixest_version",
    
    "post_panel_sha256",
    "r2_9_sample_contract_sha256",
    "r2_9_sample_keys_sha256",
    "r2_9_closeout_note_sha256",
    "r2_3_r2_4_preflight_script_sha256",
    "r2_3_script_sha256",
    "r2_3_audit_sha256",
    "r2_3_inputs_role",
    
    "preflight_outputs_11_of_11_sha_pass",
    
    "horizons",
    "exact_r2_9_key_13_of_13_pass",
    
    "quintile_cutoff_source",
    "quintile_cutoff_recomputed",
    "quantile_type",
    "P20",
    "P40",
    "P60",
    "P80",
    "quintile_boundary_rule",
    
    "q1_country_set",
    "q1_country_set_sha256",
    "q1_membership_time_invariant_20_of_20_pass",
    "q1_reference_interpretation",
    
    "exporter_mapping",
    "n_exporters",
    "n_importers",
    "zaf_classification",
    
    "model_fit_count",
    "descriptive_fit_count",
    "formal_base_fit_count",
    "formal_full_fit_count",
    "split_fit_count",
    
    "descriptive_formula",
    "formal_base_formula",
    "formal_full_formula",
    "split_formula",
    
    "fixed_effects",
    "vcov",
    "nobs_method",
    "direct_ci_method",
    "linear_combination_ci_method",
    
    "wald_method",
    "wald_restriction_count",
    "wald_expected_df2",
    "wald_df2_semantics",
    "wald_13_of_13_df2_equals_19_pass",
    "wald_13_of_13_cluster_F_p_identity_pass",
    "wald_nonrejection_interpretation",
    
    "inference_fallback",
    
    "descriptive_collinearity_contract",
    "formal_base_collinearity_contract",
    "formal_full_collinearity_contract",
    "split_collinearity_contract",
    
    "descriptive_13_of_13_expected_absorption_pass",
    "formal_base_13_of_13_expected_absorption_pass",
    "formal_full_13_of_13_expected_absorption_pass",
    "split_13_of_13_zero_deletion_pass",
    
    "formal_wald_13_of_13_df1_equals_8_pass",
    
    "warning_model_count",
    "message_model_count",
    "vcov_warning_model_count",
    "vcov_correction_applied_model_count",
    "vcov_silent_correction_model_count",
    "vcov_matrix_provenance_row_count",
    "vcov_term_provenance_row_count",
    "vcov_psd_provenance_persisted",
    
    "r2_3_results_used_to_define_r2_4",
    "h11_role",
    "gpt_b2",
    "manuscript_modified",
    
    "gate_fields_interpretation",
    
    "sample_check_sha256",
    "descriptive_key_terms_sha256",
    "adjacent_contrasts_sha256",
    "ordering_sha256",
    "plot_data_sha256",
    "linearity_base_core_sha256",
    "linearity_full_key_terms_sha256",
    "linearity_wald_sha256",
    "split_key_terms_sha256",
    "split_slopes_sha256",
    "model_diagnostics_sha256",
    "vcov_psd_matrix_sha256",
    "vcov_psd_terms_sha256",
    
    "status"
  ),
  
  value = c(
    "R2_4_01_nonlinearity_v2",
    SCRIPT_REL,
    PRODUCER_SHA256,
    observed_fixest_version,
    
    EXPECTED_FIXED_INPUTS[[
      "post_panel"
    ]],
    
    EXPECTED_FIXED_INPUTS[[
      "r2_9_sample_contract"
    ]],
    
    EXPECTED_FIXED_INPUTS[[
      "r2_9_sample_keys"
    ]],
    
    EXPECTED_FIXED_INPUTS[[
      "r2_9_closeout_note"
    ]],
    
    EXPECTED_FIXED_INPUTS[[
      "r2_3_r2_4_preflight_script"
    ]],
    
    EXPECTED_FIXED_INPUTS[[
      "r2_3_script"
    ]],
    
    observed_r2_3_audit_sha256,
    
    paste0(
      "Sequencing provenance only. R2.3 estimates/results are not used ",
      "to define R2.4 cutoffs, variables, samples, horizons, or specifications."
    ),
    
    "TRUE",
    
    "0:12",
    "TRUE",
    
    "R2_3_R2_4_00 frozen h=0 exact support / 5520 country-month observations",
    "NO",
    "7",
    
    format(
      P20,
      digits = 17
    ),
    
    format(
      P40,
      digits = 17
    ),
    
    format(
      P60,
      digits = 17
    ),
    
    format(
      P80,
      digits = 17
    ),
    
    paste0(
      "Q1 x<=P20; Q2 P20<x<=P40; Q3 P40<x<=P60; ",
      "Q4 P60<x<=P80; Q5 x>P80"
    ),
    
    paste(
      observed_q1_countries,
      collapse = "|"
    ),
    
    observed_q1_sha,
    
    "TRUE",
    
    "Q1=0 in plot data is a reference normalization, not an estimated zero effect.",
    
    "POST-panel exporter_dummy; 8 exporters / 12 importers",
    "8",
    "12",
    "exporter",
    
    as.character(
      EXPECTED_MODEL_FITS
    ),
    
    "13",
    "13",
    "13",
    "13",
    
    FORMULA_TEXT[[
      MODEL_DESCRIPTIVE
    ]],
    
    FORMULA_TEXT[[
      MODEL_FORMAL_BASE
    ]],
    
    FORMULA_TEXT[[
      MODEL_FORMAL_FULL
    ]],
    
    FORMULA_TEXT[[
      MODEL_SPLIT
    ]],
    
    "iso3 + date_fe",
    
    "two-way clustered by iso3 and date_fe",
    
    "stats::nobs",
    
    "stats::confint(fixest model, level=0.95)",
    
    paste0(
      "Stored corrected fixest VCOV; Student-t CI/p using ",
      "fixest::degrees_freedom(type='t', vcov=~iso3+date_fe); ",
      "cluster df hard-gated to 19."
    ),
    
    paste0(
      "fixest::wald(full_model, keep='^dev_', vcov=~iso3+date_fe, ",
      "vcov_fix=TRUE); exact 8-deviation joint-null test."
    ),
    
    as.character(
      EXPECTED_WALD_DF1
    ),
    
    as.character(
      EXPECTED_CLUSTER_T_DF
    ),
    
    paste0(
      "fixest 0.14.0 wald uses attr(cov.scaled,'df.t') when available; ",
      "under frozen two-way clustering and default t.df='min', df2 must equal ",
      "the minimum cluster count minus one. This producer hard-gates df2 to 19, ",
      "matches it to degrees_freedom(type='t'), and recomputes the returned ",
      "p-value as F(8,19)."
    ),
    
    "TRUE",
    
    "TRUE",
    
    paste0(
      "Failure to reject means no statistically detectable deviation ",
      "from the linear interaction specification; it does not prove linearity."
    ),
    
    "NONE",
    
    paste0(
      "Exactly one deletion allowed and required; deleted term must be ",
      "one of q2,q3,q4,q5. Any focal Shock×Qj deletion causes STOP."
    ),
    
    paste0(
      "Exactly one deletion allowed and required; deleted term must be ",
      "one of q2,q3,q4,q5."
    ),
    
    paste0(
      "Exactly one deletion allowed and required; deleted term must be ",
      "one of q2,q3,q4,q5. Any of the 8 deviation terms deleted => STOP."
    ),
    
    paste0(
      "Zero deletions allowed. Shock×Exposure, Shock×Exporter, ",
      "Shock×Exposure×Exporter and Exposure×Exporter must all remain."
    ),
    
    "TRUE",
    "TRUE",
    "TRUE",
    "TRUE",
    
    "TRUE",
    
    as.character(
      n_warning_models
    ),
    
    as.character(
      n_message_models
    ),
    
    as.character(
      n_vcov_warning_models
    ),
    
    as.character(
      n_vcov_correction_models
    ),
    
    as.character(
      n_vcov_silent_correction_models
    ),
    
    as.character(
      nrow(
        vcov_psd_matrix_audit
      )
    ),
    
    as.character(
      nrow(
        vcov_psd_term_audit
      )
    ),
    
    paste0(
      "Raw-vs-corrected VCOV comparison stored for all 52 fits; ",
      "warning flag recorded separately; silent corrections are explicitly ",
      "detectable. Matrix audit has 52 rows and pre-specified focal-term ",
      "audit has 221 rows. Formal inference uses corrected/stored VCOV only."
    ),
    
    "NO",
    
    "Existing manuscript reporting horizon; highlighted only, never a model-selection or survival gate.",
    
    "Excluded",
    
    "NO",
    
    paste0(
      "All *_pass / *_match fields and status are pre-write gates; ",
      "the script aborts before writing on failure."
    ),
    
    sample_check_sha,
    descriptive_key_terms_sha,
    adjacent_contrasts_sha,
    ordering_sha,
    plot_data_sha,
    linearity_base_core_sha,
    linearity_full_key_terms_sha,
    linearity_wald_sha,
    split_key_terms_sha,
    split_slopes_sha,
    model_diagnostics_sha,
    vcov_psd_matrix_sha,
    vcov_psd_terms_sha,
    
    "PASS"
  )
)


audit_sha <- write_csv_identity_safe(
  audit,
  OUT_AUDIT
)


# ==============================================================================
# 23. Console closeout
# ==============================================================================

cat(
  "\nR2.4 ESTIMATION CLOSEOUT\n",
  "========================\n",
  sep = ""
)


cat(
  "JOINT PREFLIGHT | CLOSED / PASS / FROZEN\n"
)


cat(
  "R2.3 FROZEN INPUT ROLE | sequencing provenance only\n"
)


cat(
  "R2.3 RESULTS USED TO DEFINE R2.4 | NO\n"
)


cat(
  "EXACT R2_9 SAMPLE KEYS | 13/13 PASS\n"
)


cat(
  "FROZEN QUINTILE CUTOFFS | PASS\n"
)


cat(
  "Q1 COUNTRY SET | CHL|JPN|KOR|TUR | PASS\n"
)


cat(
  "MODEL FITS | ",
  nrow(
    model_diagnostics
  ),
  " / 52\n",
  sep = ""
)


cat(
  "DESCRIPTIVE LOWER-ORDER ABSORPTION | 13/13 exactly one q2-q5 PASS\n"
)


cat(
  "FORMAL BASE LOWER-ORDER ABSORPTION | 13/13 exactly one q2-q5 PASS\n"
)


cat(
  "FORMAL FULL LOWER-ORDER ABSORPTION | 13/13 exactly one q2-q5 PASS\n"
)


cat(
  "SPLIT-SLOPE COLLINEARITY DELETIONS | 0/13 PASS\n"
)


cat(
  "FORMAL EIGHT-DEVIATION WALD | 13/13 df1=8 PASS\n"
)


cat(
  "FORMAL WALD CLUSTER DF2 | 13/13 df2=19 PASS\n"
)


cat(
  "FORMAL WALD F(8,19) P-VALUE IDENTITY | 13/13 PASS\n"
)


cat(
  "MODELS WITH WARNINGS | ",
  n_warning_models,
  "\n",
  sep = ""
)


cat(
  "MODELS WITH MESSAGES | ",
  n_message_models,
  "\n",
  sep = ""
)


cat(
  "MODELS WITH VCOV/PSD WARNING TEXT | ",
  n_vcov_warning_models,
  "\n",
  sep = ""
)


cat(
  "MODELS WITH ACTUAL VCOV CORRECTION | ",
  n_vcov_correction_models,
  "\n",
  sep = ""
)


cat(
  "MODELS WITH SILENT VCOV CORRECTION | ",
  n_vcov_silent_correction_models,
  "\n",
  sep = ""
)


cat(
  "VCOV MATRIX PROVENANCE ROWS | ",
  nrow(
    vcov_psd_matrix_audit
  ),
  " / 52\n",
  sep = ""
)


cat(
  "VCOV TERM PROVENANCE ROWS | ",
  nrow(
    vcov_psd_term_audit
  ),
  " / 221\n",
  sep = ""
)


cat(
  "VCOV/PSD PROVENANCE | raw-vs-corrected comparison for all 52 fits\n"
)


cat(
  "h=11 | REPORTING HIGHLIGHT ONLY\n"
)


cat(
  "Q1=0 | REFERENCE NORMALIZATION ONLY\n"
)


cat(
  "MANUSCRIPT | UNCHANGED\n"
)


cat(
  "STATUS | R2_4_01 ESTIMATION PASS\n"
)


cat(
  "\nH=11 DESCRIPTIVE QUINTILE DIFFERENTIALS\n",
  "=======================================\n",
  sep = ""
)


print(
  descriptive_plot_data %>%
    filter(
      horizon ==
        MAIN_REPORTING_HORIZON
    ) %>%
    select(
      quintile,
      reference_normalization,
      estimate,
      std_error,
      conf_low_95,
      conf_high_95,
      p_value
    ),
  n = Inf,
  width = Inf
)


cat(
  "\nH=11 FORMAL LINEARITY WALD\n",
  "==========================\n",
  sep = ""
)


print(
  linearity_wald %>%
    filter(
      horizon ==
        MAIN_REPORTING_HORIZON
    ) %>%
    select(
      horizon,
      restriction_count,
      statistic,
      p_value,
      df1,
      df2,
      df2_cluster_reference,
      p_value_recomputed_cluster_F
    ),
  n = Inf,
  width = Inf
)


cat(
  "\nH=11 POOLED SPLIT SLOPES\n",
  "========================\n",
  sep = ""
)


print(
  split_slopes %>%
    filter(
      horizon ==
        MAIN_REPORTING_HORIZON
    ) %>%
    select(
      estimand,
      estimate,
      std_error,
      conf_low_95,
      conf_high_95,
      p_value,
      df_t
    ),
  n = Inf,
  width = Inf
)


cat(
  "\nOUTPUT SHA256\n",
  "=============\n",
  sep = ""
)


cat(
  "sample_check | ",
  sample_check_sha,
  "\n",
  sep = ""
)


cat(
  "descriptive_key_terms | ",
  descriptive_key_terms_sha,
  "\n",
  sep = ""
)


cat(
  "adjacent_contrasts | ",
  adjacent_contrasts_sha,
  "\n",
  sep = ""
)


cat(
  "ordering | ",
  ordering_sha,
  "\n",
  sep = ""
)


cat(
  "plot_data | ",
  plot_data_sha,
  "\n",
  sep = ""
)


cat(
  "linearity_base_core | ",
  linearity_base_core_sha,
  "\n",
  sep = ""
)


cat(
  "linearity_full_key_terms | ",
  linearity_full_key_terms_sha,
  "\n",
  sep = ""
)


cat(
  "linearity_wald | ",
  linearity_wald_sha,
  "\n",
  sep = ""
)


cat(
  "split_key_terms | ",
  split_key_terms_sha,
  "\n",
  sep = ""
)


cat(
  "split_slopes | ",
  split_slopes_sha,
  "\n",
  sep = ""
)


cat(
  "model_diagnostics | ",
  model_diagnostics_sha,
  "\n",
  sep = ""
)


cat(
  "vcov_psd_matrix_audit | ",
  vcov_psd_matrix_sha,
  "\n",
  sep = ""
)


cat(
  "vcov_psd_term_audit | ",
  vcov_psd_terms_sha,
  "\n",
  sep = ""
)


cat(
  "audit | ",
  audit_sha,
  "\n",
  sep = ""
)