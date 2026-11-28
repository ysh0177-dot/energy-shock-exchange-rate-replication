# ============================================================
# R2_5_01_prepare_figure3_magnitude_data.R
#
# R2.5 Figure 3 — revision-specific magnitude-data producer
#
# Purpose
# -------
# Prepare auditable economic-magnitude data for:
#   1) revised Figure 3;
#   2) supplementary magnitude reporting.
#
# Scientific object
# -----------------
# Model B1 only:
#   oil_supply_z × energy_exposure_lag1y_z
#
# Reporting contract
# ------------------
# Main Figure 3:
#   IQR contrast + saved 95% CI
#
# Main text:
#   IQR contrast
#
# Supplementary reporting:
#   P10–P90 contrast
#
# Historical / auxiliary benchmark:
#   ±1 SD remains outside this producer.
#
# IMPORTANT
# ---------
# - No model is estimated here.
# - No legacy Figure 3 file is modified.
# - No absolute-value transformation is applied.
# - Saved B1 confidence limits are scaled directly.
# - 1.96 × SE is NEVER used to reconstruct confidence intervals.
# ============================================================


# ============================================================
# 0. Fixed identities and packages
# ============================================================

HISTORICAL_PRODUCER_REL <-
  "\u4FEE\u6539\u7A3F/R/R2_5_01_prepare_figure3_magnitude_data.R"

SCRIPT_REL <- "scripts_R/prepare_figure2_magnitude_data.R"

PANEL_REL <-
  "data/model_data/panel_monthly_main_20c.csv"

B1_REL <-
  "results/tables/panel_lp_model_b_20c_irf_key_terms.csv"


EXPECTED_PANEL_SHA256 <-
  "63e4f97da912ca67e3e44f2312c3c7372baf4c054fb209c8203af72455dde68e"

EXPECTED_B1_SHA256 <-
  "8f3731f6ead63795f85e87503d14d70dfbe307fedba78d0a8c34153dcccd6a78"


EXPECTED_P25 <-
  -0.530254435150869

EXPECTED_P75 <-
  0.17508512920189057

QUANTILE_TOL <-
  1e-12


required_packages <- c(
  "readr",
  "digest"
)

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0L) {
  stop(
    "Missing required package(s): ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}


# ============================================================
# 1. Helpers
# ============================================================

stop_check <- function(condition, message) {
  
  if (!isTRUE(condition)) {
    stop(
      message,
      call. = FALSE
    )
  }
}


sha256_file <- function(path) {
  
  stop_check(
    file.exists(path),
    paste0(
      "Cannot hash missing file: ",
      path
    )
  )
  
  tolower(
    digest::digest(
      file = path,
      algo = "sha256",
      serialize = FALSE
    )
  )
}


# ============================================================
# 2. Producer identity and project root
# ============================================================

file_args <- grep(
  "^--file=",
  commandArgs(trailingOnly = FALSE),
  value = TRUE
)

stop_check(
  length(file_args) == 1L,
  "Run this script with Rscript."
)

SCRIPT_PATH <- normalizePath(
  sub("^--file=", "", file_args),
  winslash = "/",
  mustWork = TRUE
)

script_dir <- dirname(SCRIPT_PATH)
stop_check(
  identical(basename(script_dir), "scripts_R"),
  "Script must be in scripts_R."
)

ROOT <- dirname(script_dir)
PRODUCER_RESOLUTION_METHOD <- "Rscript --file="


EXPECTED_PRODUCER_PATH <- normalizePath(
  file.path(
    ROOT,
    SCRIPT_REL
  ),
  winslash = "/",
  mustWork = TRUE
)


# Windows paths are case-insensitive.
# Compare normalized paths case-insensitively.

stop_check(
  identical(
    tolower(
      EXPECTED_PRODUCER_PATH
    ),
    tolower(
      SCRIPT_PATH
    )
  ),
  paste0(
    "SCRIPT_REL does not match the file actually being run.\n",
    "Canonical path: ",
    EXPECTED_PRODUCER_PATH,
    "\n",
    "Actual path:   ",
    SCRIPT_PATH
  )
)


# Only after producer-path identity passes do we hash the
# actual producer file.

PRODUCER_SHA256 <- sha256_file(
  SCRIPT_PATH
)


# ============================================================
# 2A. Canonical paths and outputs
# ============================================================

PANEL_FILE <- file.path(
  ROOT,
  PANEL_REL
)

B1_FILE <- file.path(
  ROOT,
  B1_REL
)

OUT_DIR <- file.path(
  ROOT,
  "results",
  "tables"
)

dir.create(
  OUT_DIR,
  recursive = TRUE,
  showWarnings = FALSE
)


OUT_DATA <- file.path(
  OUT_DIR,
  "figure2_magnitude_data.csv"
)

OUT_SCALING <- file.path(
  OUT_DIR,
  "figure2_scaling_summary.csv"
)

OUT_AUDIT <- file.path(
  OUT_DIR,
  "figure2_audit.csv"
)


# ============================================================
# 3. Frozen POST input identities
# ============================================================

OBSERVED_PANEL_SHA256 <- sha256_file(
  PANEL_FILE
)

OBSERVED_B1_SHA256 <- sha256_file(
  B1_FILE
)


stop_check(
  identical(
    OBSERVED_PANEL_SHA256,
    EXPECTED_PANEL_SHA256
  ),
  paste0(
    "POST panel SHA256 mismatch.\n",
    "File:     ",
    PANEL_REL,
    "\nExpected: ",
    EXPECTED_PANEL_SHA256,
    "\nObserved: ",
    OBSERVED_PANEL_SHA256
  )
)


stop_check(
  identical(
    OBSERVED_B1_SHA256,
    EXPECTED_B1_SHA256
  ),
  paste0(
    "POST B1 SHA256 mismatch.\n",
    "File:     ",
    B1_REL,
    "\nExpected: ",
    EXPECTED_B1_SHA256,
    "\nObserved: ",
    OBSERVED_B1_SHA256
  )
)


# ============================================================
# 4. Read canonical POST panel
# ============================================================

panel <- readr::read_csv(
  PANEL_FILE,
  show_col_types = FALSE,
  progress = FALSE
)


required_panel_cols <- c(
  "iso3",
  "date",
  "model_ready_main",
  "energy_exposure_lag1y_z"
)


missing_panel_cols <- setdiff(
  required_panel_cols,
  names(panel)
)


stop_check(
  length(missing_panel_cols) == 0L,
  paste0(
    "POST panel missing required column(s): ",
    paste(
      missing_panel_cols,
      collapse = ", "
    )
  )
)


# ============================================================
# 5. Frozen h = 0 support
# ============================================================

ready_numeric <- suppressWarnings(
  as.numeric(
    panel$model_ready_main
  )
)


stop_check(
  !anyNA(
    ready_numeric
  ),
  "model_ready_main contains missing or non-numeric values."
)


stop_check(
  all(
    ready_numeric %in% c(0, 1)
  ),
  "model_ready_main contains values other than 0 and 1."
)


main_sample <- panel[
  ready_numeric == 1,
  ,
  drop = FALSE
]


# ============================================================
# 5A. Hard support audit
# ============================================================

stop_check(
  nrow(main_sample) == 5520L,
  paste0(
    "Main-support row-count failure.\n",
    "Expected: 5520\n",
    "Observed: ",
    nrow(main_sample)
  )
)


iso3_chr <- trimws(
  as.character(
    main_sample$iso3
  )
)


stop_check(
  !any(
    is.na(iso3_chr) |
      iso3_chr == ""
  ),
  "iso3 contains missing or blank values on main support."
)


n_countries <- length(
  unique(
    iso3_chr
  )
)


stop_check(
  n_countries == 20L,
  paste0(
    "Country-count failure.\n",
    "Expected: 20\n",
    "Observed: ",
    n_countries
  )
)


date_value <- as.Date(
  main_sample$date
)


stop_check(
  !anyNA(
    date_value
  ),
  "date contains missing or unparseable values on main support."
)


month_chr <- format(
  date_value,
  "%Y-%m"
)


n_months <- length(
  unique(
    month_chr
  )
)


stop_check(
  n_months == 276L,
  paste0(
    "Month-count failure.\n",
    "Expected: 276\n",
    "Observed: ",
    n_months
  )
)


stop_check(
  min(month_chr) == "2001-01",
  paste0(
    "Main-support start failure.\n",
    "Expected: 2001-01\n",
    "Observed: ",
    min(month_chr)
  )
)


stop_check(
  max(month_chr) == "2023-12",
  paste0(
    "Main-support end failure.\n",
    "Expected: 2023-12\n",
    "Observed: ",
    max(month_chr)
  )
)


key <- paste(
  iso3_chr,
  month_chr,
  sep = "::"
)


n_duplicate_keys <- sum(
  duplicated(
    key
  )
)


stop_check(
  n_duplicate_keys == 0L,
  paste0(
    "Duplicate iso3-month key failure.\n",
    "Observed duplicate keys: ",
    n_duplicate_keys
  )
)


stop_check(
  length(
    unique(
      key
    )
  ) == 5520L,
  paste0(
    "Unique-key count failure.\n",
    "Expected: 5520\n",
    "Observed: ",
    length(
      unique(
        key
      )
    )
  )
)


country_month_counts <- table(
  iso3_chr
)


stop_check(
  length(
    country_month_counts
  ) == 20L &&
    all(
      as.integer(
        country_month_counts
      ) == 276L
    ),
  paste0(
    "Balanced-country support failure. ",
    "Each of the 20 countries must contribute exactly 276 months."
  )
)


month_country_counts <- table(
  month_chr
)


stop_check(
  length(
    month_country_counts
  ) == 276L &&
    all(
      as.integer(
        month_country_counts
      ) == 20L
    ),
  paste0(
    "Balanced-month support failure. ",
    "Each of the 276 months must contain exactly 20 countries."
  )
)


# ============================================================
# 5B. Exposure completeness audit
# ============================================================

exposure <- suppressWarnings(
  as.numeric(
    main_sample$energy_exposure_lag1y_z
  )
)


n_exposure_missing <- sum(
  is.na(
    exposure
  )
)


n_exposure_nonfinite <- sum(
  !is.na(
    exposure
  ) &
    !is.finite(
      exposure
    )
)


stop_check(
  n_exposure_missing == 0L,
  paste0(
    "energy_exposure_lag1y_z missing-value failure.\n",
    "Expected: 0\n",
    "Observed: ",
    n_exposure_missing
  )
)


stop_check(
  n_exposure_nonfinite == 0L,
  paste0(
    "energy_exposure_lag1y_z non-finite-value failure.\n",
    "Expected: 0\n",
    "Observed: ",
    n_exposure_nonfinite
  )
)


# ============================================================
# 6. Exposure quantiles
#
# Frozen support:
#   model_ready_main == 1
#
# Completeness is checked BEFORE quantiles.
#
# Therefore:
#   na.rm = FALSE
#
# Interpolation:
#   type = 7
#
# The old descriptive producer used na.rm = TRUE.
# With zero missing values, the two are numerically identical.
# ============================================================

quantiles <- stats::quantile(
  exposure,
  probs = c(
    0.10,
    0.25,
    0.75,
    0.90
  ),
  na.rm = FALSE,
  names = FALSE,
  type = 7
)


P10 <- as.numeric(
  quantiles[1]
)

P25 <- as.numeric(
  quantiles[2]
)

P75 <- as.numeric(
  quantiles[3]
)

P90 <- as.numeric(
  quantiles[4]
)


IQR_SPREAD <-
  P75 - P25

P10_P90_SPREAD <-
  P90 - P10


stop_check(
  all(
    is.finite(
      c(
        P10,
        P25,
        P75,
        P90,
        IQR_SPREAD,
        P10_P90_SPREAD
      )
    )
  ),
  "Exposure quantile calculation produced non-finite values."
)


stop_check(
  P10 <= P25 &&
    P25 <= P75 &&
    P75 <= P90,
  "Exposure quantile ordering failure."
)


stop_check(
  IQR_SPREAD > 0,
  "IQR spread must be strictly positive."
)


stop_check(
  P10_P90_SPREAD > 0,
  "P10-P90 spread must be strictly positive."
)


stop_check(
  abs(
    P25 - EXPECTED_P25
  ) <= QUANTILE_TOL,
  paste0(
    "P25 failed frozen descriptive cross-check.\n",
    "Expected: ",
    format(
      EXPECTED_P25,
      digits = 17
    ),
    "\nObserved: ",
    format(
      P25,
      digits = 17
    )
  )
)


stop_check(
  abs(
    P75 - EXPECTED_P75
  ) <= QUANTILE_TOL,
  paste0(
    "P75 failed frozen descriptive cross-check.\n",
    "Expected: ",
    format(
      EXPECTED_P75,
      digits = 17
    ),
    "\nObserved: ",
    format(
      P75,
      digits = 17
    )
  )
)


# ============================================================
# 7. Read and audit authoritative POST Model B1
# ============================================================

model_b <- readr::read_csv(
  B1_FILE,
  show_col_types = FALSE,
  progress = FALSE
)


required_b1_cols <- c(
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


missing_b1_cols <- setdiff(
  required_b1_cols,
  names(model_b)
)


stop_check(
  length(missing_b1_cols) == 0L,
  paste0(
    "POST Model B key-terms file missing required column(s): ",
    paste(
      missing_b1_cols,
      collapse = ", "
    )
  )
)


TARGET_MODEL <-
  "Model_B1_oil_supply_x_energy_exposure_20c"

TARGET_TERM <-
  "oil_supply_z_x_exposure_lag1y_z"


b1 <- model_b[
  model_b$model == TARGET_MODEL &
    model_b$term == TARGET_TERM,
  required_b1_cols,
  drop = FALSE
]


stop_check(
  nrow(b1) == 13L,
  paste0(
    "Exact B1 target-row failure.\n",
    "Expected: 13\n",
    "Observed: ",
    nrow(b1)
  )
)


numeric_cols <- c(
  "horizon",
  "estimate",
  "std_error",
  "conf_low_95",
  "conf_high_95",
  "p_value",
  "n_obs",
  "n_countries",
  "n_months"
)


for (nm in numeric_cols) {
  
  b1[[nm]] <- suppressWarnings(
    as.numeric(
      b1[[nm]]
    )
  )
}


stop_check(
  !anyNA(
    b1[
      ,
      numeric_cols,
      drop = FALSE
    ]
  ),
  paste0(
    "At least one required B1 numeric field ",
    "contains NA or could not be parsed."
  )
)


finite_b1_cols <- c(
  "estimate",
  "std_error",
  "conf_low_95",
  "conf_high_95",
  "p_value",
  "n_obs",
  "n_countries",
  "n_months"
)


stop_check(
  all(
    vapply(
      b1[
        ,
        finite_b1_cols,
        drop = FALSE
      ],
      function(x) {
        all(
          is.finite(
            x
          )
        )
      },
      logical(1)
    )
  ),
  "B1 contains non-finite required numeric values."
)


b1$horizon <- as.integer(
  b1$horizon
)


b1 <- b1[
  order(
    b1$horizon
  ),
  ,
  drop = FALSE
]


# ============================================================
# 7A. Exact B1 structure
# ============================================================

stop_check(
  identical(
    b1$horizon,
    0:12
  ),
  paste0(
    "B1 horizon-support failure.\n",
    "Expected: 0,1,...,12\n",
    "Observed: ",
    paste(
      b1$horizon,
      collapse = ","
    )
  )
)


stop_check(
  anyDuplicated(
    b1$horizon
  ) == 0L,
  "Duplicate B1 horizons detected."
)


expected_n_obs <-
  5520L - 20L * b1$horizon

expected_n_months <-
  276L - b1$horizon


stop_check(
  all(
    as.integer(
      b1$n_obs
    ) == expected_n_obs
  ),
  paste0(
    "B1 horizon sample-size rule failed. ",
    "Required: n_obs = 5520 - 20*h."
  )
)


stop_check(
  all(
    as.integer(
      b1$n_countries
    ) == 20L
  ),
  "B1 n_countries must equal 20 at every horizon."
)


stop_check(
  all(
    as.integer(
      b1$n_months
    ) == expected_n_months
  ),
  paste0(
    "B1 horizon month-count rule failed. ",
    "Required: n_months = 276 - h."
  )
)


# ============================================================
# 7B. Exact B1 date support
# ============================================================

first_dates <- as.Date(
  b1$first_date
)

last_dates <- as.Date(
  b1$last_date
)


stop_check(
  !anyNA(
    first_dates
  ),
  "B1 first_date contains missing or unparseable values."
)


stop_check(
  !anyNA(
    last_dates
  ),
  "B1 last_date contains missing or unparseable values."
)


stop_check(
  all(
    first_dates ==
      as.Date("2001-01-01")
  ),
  paste0(
    "B1 first_date rule failure. ",
    "Expected 2001-01-01 at every horizon."
  )
)


expected_last_dates <- seq.Date(
  from = as.Date("2023-12-01"),
  by = "-1 month",
  length.out = 13L
)


stop_check(
  identical(
    last_dates,
    expected_last_dates
  ),
  paste0(
    "B1 last_date rule failure.\n",
    "Expected: ",
    paste(
      format(
        expected_last_dates,
        "%Y-%m-%d"
      ),
      collapse = ","
    ),
    "\nObserved: ",
    paste(
      format(
        last_dates,
        "%Y-%m-%d"
      ),
      collapse = ","
    )
  )
)


# ============================================================
# 7C. B1 inference integrity
# ============================================================

stop_check(
  all(
    b1$std_error > 0
  ),
  "B1 std_error must be strictly positive at every horizon."
)


stop_check(
  all(
    b1$p_value >= 0 &
      b1$p_value <= 1
  ),
  "B1 p_value must lie in [0,1]."
)


stop_check(
  all(
    b1$conf_low_95 <=
      b1$conf_high_95
  ),
  "B1 saved 95% CI bounds are not ordered."
)


stop_check(
  all(
    b1$conf_low_95 <=
      b1$estimate &
      b1$estimate <=
      b1$conf_high_95
  ),
  paste0(
    "At least one B1 estimate lies outside ",
    "its saved 95% confidence interval."
  )
)


stop_check(
  all(
    b1$estimate < 0
  ),
  paste0(
    "POST B1 sign invariant failed. ",
    "All h=0:12 interaction estimates must be negative."
  )
)


# ============================================================
# 8. Construct signed magnitude data
#
# Delta_h(spread)
#   = beta_h × exposure_spread × 100
#
# SIGN IS PRESERVED.
#
# No absolute-value transformation.
#
# Saved confidence limits are scaled directly because both
# exposure spreads are strictly positive.
# ============================================================

magnitude_data <- data.frame(
  
  model =
    rep(
      TARGET_MODEL,
      13L
    ),
  
  term =
    rep(
      TARGET_TERM,
      13L
    ),
  
  horizon =
    b1$horizon,
  
  b1_estimate =
    b1$estimate,
  
  b1_std_error =
    b1$std_error,
  
  b1_conf_low_95 =
    b1$conf_low_95,
  
  b1_conf_high_95 =
    b1$conf_high_95,
  
  b1_p_value =
    b1$p_value,
  
  n_obs =
    as.integer(
      b1$n_obs
    ),
  
  n_countries =
    as.integer(
      b1$n_countries
    ),
  
  n_months =
    as.integer(
      b1$n_months
    ),
  
  first_date =
    format(
      first_dates,
      "%Y-%m-%d"
    ),
  
  last_date =
    format(
      last_dates,
      "%Y-%m-%d"
    ),
  
  # Main reporting contrast: IQR
  
  iqr_p25 =
    rep(
      P25,
      13L
    ),
  
  iqr_p75 =
    rep(
      P75,
      13L
    ),
  
  iqr_spread =
    rep(
      IQR_SPREAD,
      13L
    ),
  
  iqr_diff_pp_signed =
    b1$estimate *
    IQR_SPREAD *
    100,
  
  iqr_ci_low_95_pp_signed =
    b1$conf_low_95 *
    IQR_SPREAD *
    100,
  
  iqr_ci_high_95_pp_signed =
    b1$conf_high_95 *
    IQR_SPREAD *
    100,
  
  # Supplementary reporting contrast: P10–P90
  
  p10 =
    rep(
      P10,
      13L
    ),
  
  p90 =
    rep(
      P90,
      13L
    ),
  
  p10_p90_spread =
    rep(
      P10_P90_SPREAD,
      13L
    ),
  
  p10_p90_diff_pp_signed =
    b1$estimate *
    P10_P90_SPREAD *
    100,
  
  p10_p90_ci_low_95_pp_signed =
    b1$conf_low_95 *
    P10_P90_SPREAD *
    100,
  
  p10_p90_ci_high_95_pp_signed =
    b1$conf_high_95 *
    P10_P90_SPREAD *
    100,
  
  stringsAsFactors = FALSE
)


# ============================================================
# 8A. Signed-scaling integrity
# ============================================================

stop_check(
  all(
    magnitude_data$iqr_diff_pp_signed < 0
  ),
  "IQR signed differential changed sign unexpectedly."
)


stop_check(
  all(
    magnitude_data$p10_p90_diff_pp_signed < 0
  ),
  "P10-P90 signed differential changed sign unexpectedly."
)


stop_check(
  all(
    magnitude_data$iqr_ci_low_95_pp_signed <=
      magnitude_data$iqr_ci_high_95_pp_signed
  ),
  "Scaled IQR CI bounds are not ordered."
)


stop_check(
  all(
    magnitude_data$p10_p90_ci_low_95_pp_signed <=
      magnitude_data$p10_p90_ci_high_95_pp_signed
  ),
  "Scaled P10-P90 CI bounds are not ordered."
)


stop_check(
  all(
    magnitude_data$iqr_ci_low_95_pp_signed <=
      magnitude_data$iqr_diff_pp_signed &
      magnitude_data$iqr_diff_pp_signed <=
      magnitude_data$iqr_ci_high_95_pp_signed
  ),
  paste0(
    "At least one scaled IQR point estimate ",
    "lies outside its scaled CI."
  )
)


stop_check(
  all(
    magnitude_data$p10_p90_ci_low_95_pp_signed <=
      magnitude_data$p10_p90_diff_pp_signed &
      magnitude_data$p10_p90_diff_pp_signed <=
      magnitude_data$p10_p90_ci_high_95_pp_signed
  ),
  paste0(
    "At least one scaled P10-P90 point estimate ",
    "lies outside its scaled CI."
  )
)


# ============================================================
# 9. Scaling summary
#
# Producer SHA is dynamically computed from the ACTUAL
# producer file resolved at runtime.
# ============================================================

scaling_summary <- data.frame(
  
  producer =
    SCRIPT_REL,
  
  producer_resolution_method =
    PRODUCER_RESOLUTION_METHOD,
  
  producer_sha256 =
    PRODUCER_SHA256,
  
  panel_input =
    PANEL_REL,
  
  panel_sha256 =
    OBSERVED_PANEL_SHA256,
  
  b1_input =
    B1_REL,
  
  b1_sha256 =
    OBSERVED_B1_SHA256,
  
  support_definition =
    "model_ready_main == 1",
  
  support_start =
    "2001-01",
  
  support_end =
    "2023-12",
  
  support_n_rows =
    nrow(
      main_sample
    ),
  
  support_n_countries =
    n_countries,
  
  support_n_months =
    n_months,
  
  exposure_variable =
    "energy_exposure_lag1y_z",
  
  exposure_missing =
    n_exposure_missing,
  
  exposure_nonfinite =
    n_exposure_nonfinite,
  
  quantile_method =
    paste0(
      "R stats::quantile(type=7, na.rm=FALSE) after hard checks ",
      "confirm missing=0 and nonfinite=0; equivalent on this support ",
      "to legacy descriptive na.rm=TRUE"
    ),
  
  p10 =
    P10,
  
  p25 =
    P25,
  
  p75 =
    P75,
  
  p90 =
    P90,
  
  iqr_spread =
    IQR_SPREAD,
  
  p10_p90_spread =
    P10_P90_SPREAD,
  
  figure3_main_contrast =
    "IQR: P75 minus P25",
  
  main_text_contrast =
    "IQR: P75 minus P25",
  
  supplementary_contrast =
    "P90 minus P10",
  
  p10_p90_reporting_role =
    "supplementary appendix/table/response-letter evidence; not main Figure 3",
  
  differential_direction =
    "higher exposure minus lower exposure",
  
  sign_treatment =
    "signed; no absolute-value transformation",
  
  confidence_interval_treatment =
    paste0(
      "saved B1 conf_low_95/conf_high_95 scaled directly ",
      "by positive exposure spread"
    ),
  
  output_unit =
    paste0(
      "difference in exchange-rate responses; ",
      "100 x log approximation"
    ),
  
  stringsAsFactors = FALSE
)


# ============================================================
# 10. Audit table
# ============================================================

audit <- data.frame(
  
  check = c(
    
    "producer path consistency",
    "producer resolution method",
    "producer runtime SHA256",
    
    "POST panel file",
    "POST panel SHA256",
    
    "POST B1 file",
    "POST B1 SHA256",
    
    "main support rows",
    "main support countries",
    "main support months",
    "main support date window",
    
    "unique iso3-month keys",
    "country balance",
    "month balance",
    
    "exposure missing",
    "exposure non-finite",
    
    "quantile missing-value rule",
    "quantile interpolation type",
    
    "frozen P25 reproduction",
    "frozen P75 reproduction",
    
    "B1 exact model",
    "B1 exact term",
    
    "B1 row count",
    "B1 unique horizons",
    
    "B1 n_obs rule",
    "B1 n_countries rule",
    "B1 n_months rule",
    
    "B1 first_date rule",
    "B1 last_date rule",
    
    "B1 saved CI ordering",
    "B1 estimates inside saved CI",
    
    "B1 POST sign invariant",
    
    "IQR signed scaling",
    "IQR scaled CI ordering",
    
    "P10-P90 signed scaling",
    "P10-P90 scaled CI ordering",
    
    "CI reconstruction prohibition",
    "legacy Figure 3 protection"
  ),
  
  status =
    rep(
      "PASS",
      38L
    ),
  
  observed = c(
    
    SCRIPT_PATH,
    PRODUCER_RESOLUTION_METHOD,
    PRODUCER_SHA256,
    
    PANEL_REL,
    OBSERVED_PANEL_SHA256,
    
    B1_REL,
    OBSERVED_B1_SHA256,
    
    as.character(
      nrow(
        main_sample
      )
    ),
    
    as.character(
      n_countries
    ),
    
    as.character(
      n_months
    ),
    
    paste0(
      min(month_chr),
      " to ",
      max(month_chr)
    ),
    
    as.character(
      length(
        unique(
          key
        )
      )
    ),
    
    "20 countries x 276 months",
    
    "276 months x 20 countries",
    
    as.character(
      n_exposure_missing
    ),
    
    as.character(
      n_exposure_nonfinite
    ),
    
    "na.rm=FALSE after missing=0 and nonfinite=0 hard checks",
    
    "type=7",
    
    format(
      P25,
      digits = 17
    ),
    
    format(
      P75,
      digits = 17
    ),
    
    TARGET_MODEL,
    
    TARGET_TERM,
    
    as.character(
      nrow(
        b1
      )
    ),
    
    paste(
      b1$horizon,
      collapse = ","
    ),
    
    "5520 - 20*h",
    
    "20 at all horizons",
    
    "276 - h",
    
    "2001-01-01 at all horizons",
    
    paste(
      format(
        last_dates,
        "%Y-%m-%d"
      ),
      collapse = ","
    ),
    
    "saved lower <= saved upper",
    
    "saved lower <= estimate <= saved upper",
    
    "negative at every h=0:12",
    
    "signed higher-minus-lower exposure difference",
    
    "ordered after direct positive-spread scaling",
    
    "signed higher-minus-lower exposure difference",
    
    "ordered after direct positive-spread scaling",
    
    "saved CI scaled directly; no 1.96*SE reconstruction",
    
    "no legacy Figure 3 path is an output of this producer"
  ),
  
  expected = c(
    
    EXPECTED_PRODUCER_PATH,
    "resolved from Rscript --file=",
    "runtime-computed SHA256 of actual producer",
    
    PANEL_REL,
    EXPECTED_PANEL_SHA256,
    
    B1_REL,
    EXPECTED_B1_SHA256,
    
    "5520",
    "20",
    "276",
    "2001-01 to 2023-12",
    
    "5520",
    
    "20 countries x 276 months",
    
    "276 months x 20 countries",
    
    "0",
    "0",
    
    "na.rm=FALSE after hard completeness checks",
    
    "type=7",
    
    format(
      EXPECTED_P25,
      digits = 17
    ),
    
    format(
      EXPECTED_P75,
      digits = 17
    ),
    
    TARGET_MODEL,
    
    TARGET_TERM,
    
    "13",
    
    "0:12",
    
    "5520 - 20*h",
    
    "20",
    
    "276 - h",
    
    "2001-01-01",
    
    "2023-12-01 minus h months",
    
    "low <= high",
    
    "low <= estimate <= high",
    
    "all negative",
    
    "signed",
    
    "low <= high",
    
    "signed",
    
    "low <= high",
    
    "never reconstruct CI from 1.96*SE",
    
    "legacy outputs untouched"
  ),
  
  stringsAsFactors = FALSE
)


stop_check(
  nrow(
    audit
  ) == 38L,
  "Internal audit-row count mismatch."
)


stop_check(
  all(
    audit$status == "PASS"
  ),
  "At least one audit row is not PASS."
)


# ============================================================
# 11. Write revision-specific outputs
# ============================================================

readr::write_csv(
  magnitude_data,
  OUT_DATA,
  na = ""
)


readr::write_csv(
  scaling_summary,
  OUT_SCALING,
  na = ""
)


readr::write_csv(
  audit,
  OUT_AUDIT,
  na = ""
)


# ============================================================
# 12. Output identities
# ============================================================

OUT_DATA_SHA256 <- sha256_file(
  OUT_DATA
)

OUT_SCALING_SHA256 <- sha256_file(
  OUT_SCALING
)

OUT_AUDIT_SHA256 <- sha256_file(
  OUT_AUDIT
)


# ============================================================
# 13. Reporting-horizon checks
# ============================================================

h8 <- magnitude_data[
  magnitude_data$horizon == 8L,
  ,
  drop = FALSE
]


h11 <- magnitude_data[
  magnitude_data$horizon == 11L,
  ,
  drop = FALSE
]


stop_check(
  nrow(
    h8
  ) == 1L,
  "Internal reporting check failed: h=8 row not unique."
)


stop_check(
  nrow(
    h11
  ) == 1L,
  "Internal reporting check failed: h=11 row not unique."
)


# ============================================================
# 14. Console closeout report
# ============================================================

cat("\n")
cat("R2.5 Figure 3 magnitude-data producer\n")
cat("=====================================\n")


cat("\nPRODUCER IDENTITY\n")

cat(
  "PRODUCER | ",
  SCRIPT_REL,
  "\nHISTORICAL PRODUCER | ",
  HISTORICAL_PRODUCER_REL,
  "\n",
  sep = ""
)

cat(
  "RESOLUTION METHOD | ",
  PRODUCER_RESOLUTION_METHOD,
  "\n",
  sep = ""
)

cat(
  "PRODUCER SHA256 | ",
  PRODUCER_SHA256,
  "\n",
  sep = ""
)


cat("\nINPUT IDENTITY\n")

cat(
  "PANEL PASS | ",
  PANEL_REL,
  " | ",
  OBSERVED_PANEL_SHA256,
  "\n",
  sep = ""
)

cat(
  "B1 PASS | ",
  B1_REL,
  " | ",
  OBSERVED_B1_SHA256,
  "\n",
  sep = ""
)


cat("\nSUPPORT AUDIT\n")

cat(
  "SUPPORT PASS | rows=5520 | countries=20 | months=276 | ",
  "2001-01 to 2023-12\n",
  sep = ""
)

cat(
  "KEY PASS | 5520 unique iso3-month keys | balanced 20 x 276\n"
)

cat(
  "EXPOSURE PASS | missing=0 | nonfinite=0\n"
)


cat("\nEXPOSURE QUANTILES\n")

cat(
  paste0(
    "METHOD | stats::quantile(type=7, na.rm=FALSE) ",
    "after hard completeness checks\n"
  )
)

cat(
  sprintf(
    "P10 | %.15f\n",
    P10
  )
)

cat(
  sprintf(
    "P25 | %.15f\n",
    P25
  )
)

cat(
  sprintf(
    "P75 | %.15f\n",
    P75
  )
)

cat(
  sprintf(
    "P90 | %.15f\n",
    P90
  )
)

cat(
  sprintf(
    "IQR SPREAD | %.15f\n",
    IQR_SPREAD
  )
)

cat(
  sprintf(
    "P10-P90 SPREAD | %.15f\n",
    P10_P90_SPREAD
  )
)


cat("\nB1 STRUCTURE AUDIT\n")

cat(
  "B1 PASS | exact model + exact term | 13 rows | h=0:12\n"
)

cat(
  paste0(
    "B1 SAMPLE PASS | n_obs=5520-20*h | ",
    "n_months=276-h | n_countries=20\n"
  )
)

cat(
  "B1 CI PASS | saved conf_low_95/conf_high_95 scaled directly\n"
)

cat(
  "B1 SIGN PASS | all POST B1 estimates negative\n"
)


cat("\nREPORTING CHECKS\n")

cat(
  sprintf(
    paste0(
      "h=8  | IQR signed diff = %.6f | ",
      "IQR CI = [%.6f, %.6f] | ",
      "P10-P90 signed diff = %.6f | p=%.6f\n"
    ),
    h8$iqr_diff_pp_signed,
    h8$iqr_ci_low_95_pp_signed,
    h8$iqr_ci_high_95_pp_signed,
    h8$p10_p90_diff_pp_signed,
    h8$b1_p_value
  )
)

cat(
  sprintf(
    paste0(
      "h=11 | IQR signed diff = %.6f | ",
      "IQR CI = [%.6f, %.6f] | ",
      "P10-P90 signed diff = %.6f | p=%.6f\n"
    ),
    h11$iqr_diff_pp_signed,
    h11$iqr_ci_low_95_pp_signed,
    h11$iqr_ci_high_95_pp_signed,
    h11$p10_p90_diff_pp_signed,
    h11$b1_p_value
  )
)


cat("\nREPORTING ROLE\n")

cat(
  "FIGURE 3 MAIN | IQR signed differential + saved 95% CI\n"
)

cat(
  "MAIN TEXT | IQR is the primary economic-magnitude contrast\n"
)

cat(
  paste0(
    "SUPPLEMENT | P10-P90 retained for appendix/table/",
    "response-letter reporting\n"
  )
)

cat(
  "AUXILIARY | +/-1 SD is not generated by this producer\n"
)


cat("\nOUTPUTS\n")

cat(
  "OUTPUT | ",
  OUT_DATA,
  " | ",
  OUT_DATA_SHA256,
  "\n",
  sep = ""
)

cat(
  "OUTPUT | ",
  OUT_SCALING,
  " | ",
  OUT_SCALING_SHA256,
  "\n",
  sep = ""
)

cat(
  "OUTPUT | ",
  OUT_AUDIT,
  " | ",
  OUT_AUDIT_SHA256,
  "\n",
  sep = ""
)


cat("\nINTERPRETATION\n")

cat(
  "SIGNED DIFFERENTIAL | higher exposure minus lower exposure\n"
)

cat(
  paste0(
    "UNIT | difference in exchange-rate responses; ",
    "100 x log approximation\n"
  )
)

cat(
  "LEGACY FIGURE 3 | untouched\n"
)

cat(
  "STATUS | R2_5_01 PASS\n"
)
PRODUCER_SHA256 <- sha256_file(
  SCRIPT_PATH
)
PRODUCER_BYTES <- unname(
  file.info(SCRIPT_PATH)$size
)

stop_check(
  is.finite(PRODUCER_BYTES) &&
    PRODUCER_BYTES > 0,
  "Producer file on disk is empty. Save the script before running."
)

stop_check(
  !identical(
    PRODUCER_SHA256,
    "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
  ),
  "Producer SHA256 is the empty-file hash. Save the script before running."
)