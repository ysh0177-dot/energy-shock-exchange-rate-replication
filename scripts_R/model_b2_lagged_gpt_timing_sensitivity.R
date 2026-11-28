# ============================================================
# R2_10_01_lagged_gpt_timing_sensitivity.R
#
# Purpose
# -------
# Minimal POST refresh of the existing lagged-GPT timing
# sensitivity exercise.
#
# HARD CONTRACT
# -------------
# - Do NOT modify legacy:
#     scripts_R/08c_panel_lp_model_b_lagged_gpt.R
# - POST 20-country panel only
# - h = 0:12
# - GPT lags = 1, 3 months
# - exact R2_9_00 horizon iso3-date keys
# - same Model B2 lagged-GPT formula as legacy 08c
# - country + month FE
# - two-way clustered SE: country + month
# - no re-standardization of shock, exposure, or GPT
# - POST shock x exposure interaction reconstructed in-script
# - no wild bootstrap / DK for this supplementary timing check
#
# Outputs
# -------
# results/tables/
#   lagged_gpt_timing_key_terms.csv
#   lagged_gpt_timing_all_coefficients.csv
#   lagged_gpt_timing_sample_check.csv
#   lagged_gpt_timing_baseline_anchor_check.csv
#   lagged_gpt_timing_audit.csv
# ============================================================


suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(lubridate)
  library(fixest)
  library(digest)
})


# ============================================================
# 1. Paths / frozen constants
# ============================================================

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

ROOT <- dirname(script_dir)

SCRIPT_REL <- "scripts_R/model_b2_lagged_gpt_timing_sensitivity.R"

SCRIPT_PATH <- normalizePath(
  file.path(ROOT, SCRIPT_REL),
  winslash = "/",
  mustWork = TRUE
)

if (!identical(launch_script, SCRIPT_PATH)) {
  stop("Launch file does not match canonical path.", call. = FALSE)
}

POST_PANEL <- file.path(
  ROOT,
  "data/model_data/panel_monthly_main_20c.csv"
)

CONTRACT_FILE <- file.path(
  ROOT,
  "results/tables/model_b_sample_contract.csv"
)

KEYS_FILE <- file.path(
  ROOT,
  "results/tables/model_b_sample_keys.csv"
)

OUT_DIR <- file.path(
  ROOT,
  "results/tables"
)

dir.create(
  OUT_DIR,
  recursive = TRUE,
  showWarnings = FALSE
)


EXPECTED_CONTRACT_SHA256 <-
  "986a4d0dd5b92734557956ef7e7fa834e80eadc3dc8b0e28e4fe3be4933afad6"

EXPECTED_KEYS_SHA256 <-
  "40931d24be9d2001b7aa48b389482c21d3676755cbf53c797fd00dd7234bcc17"


HORIZONS <- 0:12
GPT_LAGS <- c(1L, 3L)

EXPECTED_H0_N <- 5520L
EXPECTED_COUNTRIES <- 20L
EXPECTED_H0_MONTHS <- 276L


# Frozen authoritative B1 anchors.
# These are NOT re-estimated targets chosen from this exercise.
# They were fixed by the authoritative POST baseline before
# the lagged-GPT refresh.
BASELINE_ANCHORS <- tibble(
  horizon = c(8L, 11L),
  expected_estimate = c(
    -0.0024566494082033123,
    -0.002756010661940544
  )
)

ANCHOR_TOL <- 1e-10
IDENTITY_TOL <- 1e-12


# ============================================================
# 2. Helpers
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
  digest::digest(
    file = path,
    algo = "sha256",
    serialize = FALSE
  )
}


write_csv_identity_safe <- function(x, path) {
  
  tmp <- tempfile(
    pattern = "R2_10_01_",
    fileext = ".csv"
  )
  
  readr::write_csv(
    x,
    tmp,
    na = ""
  )
  
  candidate_sha <- sha256_file(tmp)
  
  if (file.exists(path)) {
    
    existing_sha <- sha256_file(path)
    
    if (!identical(
      candidate_sha,
      existing_sha
    )) {
      unlink(tmp)
      
      stop(
        paste0(
          "Existing output differs from deterministic candidate.\n",
          "Refusing overwrite.\n",
          "Path: ",
          path,
          "\nExisting SHA256: ",
          existing_sha,
          "\nCandidate SHA256: ",
          candidate_sha
        ),
        call. = FALSE
      )
    }
    
    unlink(tmp)
    
    return(existing_sha)
  }
  
  moved <- file.rename(
    tmp,
    path
  )
  
  stop_check(
    moved,
    paste0(
      "Could not promote output: ",
      path
    )
  )
  
  final_sha <- sha256_file(path)
  
  stop_check(
    identical(
      final_sha,
      candidate_sha
    ),
    paste0(
      "Output SHA changed during promotion: ",
      path
    )
  )
  
  final_sha
}


extract_coef_table <- function(
    model,
    model_name,
    gpt_lag,
    horizon,
    n_obs,
    n_countries,
    n_months
) {
  
  ct <- as.data.frame(
    fixest::coeftable(model)
  )
  
  ct$term <- rownames(ct)
  rownames(ct) <- NULL
  
  ci <- as.data.frame(
    stats::confint(model)
  )
  
  ci$term <- rownames(ci)
  rownames(ci) <- NULL
  
  out <- tibble(
    term = ct$term,
    estimate = ct[[1]],
    std_error = ct[[2]],
    t_value = ct[[3]],
    p_value = ct[[4]]
  ) %>%
    left_join(
      tibble(
        term = ci$term,
        conf_low = ci[[1]],
        conf_high = ci[[2]]
      ),
      by = "term"
    ) %>%
    mutate(
      model = model_name,
      gpt_lag = as.integer(gpt_lag),
      horizon = as.integer(horizon),
      n_obs = as.integer(n_obs),
      n_countries = as.integer(n_countries),
      n_months = as.integer(n_months),
      .before = 1
    )
  
  out
}


# ============================================================
# 3. Input existence / frozen SHA gates
# ============================================================

for (f in c(
  POST_PANEL,
  CONTRACT_FILE,
  KEYS_FILE
)) {
  stop_check(
    file.exists(f),
    paste0(
      "Required file not found: ",
      f
    )
  )
}


observed_contract_sha <-
  sha256_file(CONTRACT_FILE)

observed_keys_sha <-
  sha256_file(KEYS_FILE)


stop_check(
  identical(
    observed_contract_sha,
    EXPECTED_CONTRACT_SHA256
  ),
  paste0(
    "R2_9_00 contract SHA mismatch.\n",
    "Expected: ",
    EXPECTED_CONTRACT_SHA256,
    "\nObserved: ",
    observed_contract_sha
  )
)


stop_check(
  identical(
    observed_keys_sha,
    EXPECTED_KEYS_SHA256
  ),
  paste0(
    "R2_9_00 sample-key SHA mismatch.\n",
    "Expected: ",
    EXPECTED_KEYS_SHA256,
    "\nObserved: ",
    observed_keys_sha
  )
)


# ============================================================
# 4. Read frozen contract / keys
# ============================================================

contract <- read_csv(
  CONTRACT_FILE,
  show_col_types = FALSE,
  progress = FALSE
) %>%
  mutate(
    horizon = as.integer(horizon)
  ) %>%
  arrange(horizon)


contract_keys <- read_csv(
  KEYS_FILE,
  show_col_types = FALSE,
  progress = FALSE
) %>%
  mutate(
    horizon = as.integer(horizon),
    iso3 = as.character(iso3),
    date = as.Date(date)
  ) %>%
  arrange(
    horizon,
    iso3,
    date
  )


required_contract_cols <- c(
  "horizon",
  "n_obs",
  "n_countries",
  "n_months",
  "sample_key_sha256"
)

required_key_cols <- c(
  "horizon",
  "iso3",
  "date",
  "sample_key"
)


stop_check(
  all(
    required_contract_cols %in%
      names(contract)
  ),
  "Frozen sample contract schema incomplete."
)


stop_check(
  all(
    required_key_cols %in%
      names(contract_keys)
  ),
  "Frozen sample-key schema incomplete."
)


stop_check(
  identical(
    contract$horizon,
    as.integer(HORIZONS)
  ),
  "Frozen contract horizons are not exactly 0:12."
)


stop_check(
  all(
    contract$n_obs ==
      EXPECTED_H0_N -
      EXPECTED_COUNTRIES *
      contract$horizon
  ),
  "Frozen contract does not satisfy N_h = 5520 - 20*h."
)


stop_check(
  all(
    contract$n_countries ==
      EXPECTED_COUNTRIES
  ),
  "Frozen contract does not retain 20 countries."
)


stop_check(
  all(
    contract$n_months ==
      EXPECTED_H0_MONTHS -
      contract$horizon
  ),
  "Frozen contract does not satisfy months_h = 276 - h."
)


# ============================================================
# 5. Read authoritative POST panel
# ============================================================

panel <- read_csv(
  POST_PANEL,
  show_col_types = FALSE,
  progress = FALSE
) %>%
  mutate(
    date = as.Date(date),
    iso3 = as.character(iso3),
    date_fe =
      year(date) * 100L +
      month(date)
  ) %>%
  arrange(
    iso3,
    date
  )


required_panel_vars <- c(
  "iso3",
  "date",
  "date_fe",
  "model_ready_main",
  "ln_exr",
  "ln_exr_lag1",
  "dln_exr_lag1",
  "dln_exr_lag2",
  "oil_supply_shock_z",
  "gpt_z",
  "energy_exposure_lag1y_z"
)


missing_panel_vars <- setdiff(
  required_panel_vars,
  names(panel)
)


stop_check(
  length(missing_panel_vars) == 0L,
  paste0(
    "POST panel missing required variables: ",
    paste(
      missing_panel_vars,
      collapse = ", "
    )
  )
)


dup_panel <- panel %>%
  count(
    iso3,
    date
  ) %>%
  filter(
    n != 1L
  )


stop_check(
  nrow(dup_panel) == 0L,
  "POST panel contains duplicate iso3-date keys."
)


# ============================================================
# 6. Create lagged GPT BEFORE main-sample filtering
# ============================================================
#
# This preserves GPT information from months prior to 2001-01.
# No re-standardization is performed. gpt_z is the frozen
# standardized GPT series from the POST panel.
# ============================================================

panel <- panel %>%
  group_by(iso3) %>%
  arrange(
    date,
    .by_group = TRUE
  ) %>%
  mutate(
    gpt_z_lag1 = lag(
      gpt_z,
      1L
    ),
    gpt_z_lag3 = lag(
      gpt_z,
      3L
    )
  ) %>%
  ungroup()


# ============================================================
# 7. POST interaction identity
# ============================================================
#
# Reconstruct from primitive POST variables rather than trusting
# any inherited interaction column.
# ============================================================

panel <- panel %>%
  mutate(
    shock_x_exposure_post =
      oil_supply_shock_z *
      energy_exposure_lag1y_z
  )


# If the POST panel contains the legacy-named interaction,
# it must be numerically identical to the reconstructed POST one.
if (
  "oil_supply_z_x_exposure_lag1y_z" %in%
  names(panel)
) {
  
  identity_data <- panel %>%
    filter(
      is.finite(
        oil_supply_z_x_exposure_lag1y_z
      ),
      is.finite(
        shock_x_exposure_post
      )
    )
  
  max_identity_residual <- max(
    abs(
      identity_data$
        oil_supply_z_x_exposure_lag1y_z -
        identity_data$
        shock_x_exposure_post
    )
  )
  
  stop_check(
    max_identity_residual <=
      IDENTITY_TOL,
    paste0(
      "Stored interaction in POST panel differs from ",
      "oil_supply_shock_z * energy_exposure_lag1y_z.\n",
      "Max residual: ",
      format(
        max_identity_residual,
        scientific = TRUE
      )
    )
  )
  
} else {
  
  max_identity_residual <- NA_real_
}


# ============================================================
# 8. Frozen main sample
# ============================================================

main_sample <- panel %>%
  filter(
    model_ready_main == 1L
  ) %>%
  arrange(
    iso3,
    date
  )


stop_check(
  nrow(main_sample) ==
    EXPECTED_H0_N,
  paste0(
    "POST main sample must contain 5,520 rows. Observed: ",
    nrow(main_sample)
  )
)


stop_check(
  n_distinct(
    main_sample$iso3
  ) ==
    EXPECTED_COUNTRIES,
  "POST main sample must contain exactly 20 countries."
)


stop_check(
  n_distinct(
    main_sample$date
  ) ==
    EXPECTED_H0_MONTHS,
  "POST main sample must contain exactly 276 months."
)


stop_check(
  min(main_sample$date) ==
    as.Date("2001-01-01") &&
    max(main_sample$date) ==
    as.Date("2023-12-01"),
  "POST main-sample month support must be 2001-01 through 2023-12."
)


# ============================================================
# 9. Exact horizon-data constructor
# ============================================================

make_horizon_data <- function(
    main_sample_data,
    h
) {
  
  lp_all <- main_sample_data %>%
    group_by(iso3) %>%
    arrange(
      date,
      .by_group = TRUE
    ) %>%
    mutate(
      lp_response =
        lead(
          ln_exr,
          n = h
        ) -
        ln_exr_lag1
    ) %>%
    ungroup()
  
  
  expected_keys_h <- contract_keys %>%
    filter(
      horizon == h
    ) %>%
    select(
      iso3,
      date
    ) %>%
    arrange(
      iso3,
      date
    )
  
  
  lp_data <- expected_keys_h %>%
    left_join(
      lp_all,
      by = c(
        "iso3",
        "date"
      )
    ) %>%
    arrange(
      iso3,
      date
    )
  
  
  # Exact key sequence gate.
  actual_keys <- lp_data %>%
    select(
      iso3,
      date
    )
  
  stop_check(
    identical(
      expected_keys_h,
      actual_keys
    ),
    paste0(
      "Exact key sequence mismatch at h=",
      h
    )
  )
  
  
  contract_h <- contract %>%
    filter(
      horizon == h
    )
  
  
  stop_check(
    nrow(contract_h) == 1L,
    paste0(
      "Contract row not unique at h=",
      h
    )
  )
  
  
  stop_check(
    nrow(lp_data) ==
      contract_h$n_obs[[1]],
    paste0(
      "n_obs mismatch at h=",
      h
    )
  )
  
  
  stop_check(
    n_distinct(
      lp_data$iso3
    ) ==
      contract_h$n_countries[[1]],
    paste0(
      "n_countries mismatch at h=",
      h
    )
  )
  
  
  stop_check(
    n_distinct(
      lp_data$date
    ) ==
      contract_h$n_months[[1]],
    paste0(
      "n_months mismatch at h=",
      h
    )
  )
  
  
  baseline_required <- c(
    "lp_response",
    "shock_x_exposure_post",
    "energy_exposure_lag1y_z",
    "dln_exr_lag1",
    "dln_exr_lag2",
    "date_fe"
  )
  
  
  for (v in baseline_required) {
    
    stop_check(
      !anyNA(
        lp_data[[v]]
      ),
      paste0(
        "Missing baseline variable ",
        v,
        " on frozen keys at h=",
        h
      )
    )
  }
  
  
  # Lagged GPT must also be available on the exact same keys.
  stop_check(
    !anyNA(
      lp_data$gpt_z_lag1
    ),
    paste0(
      "gpt_z_lag1 missing on frozen keys at h=",
      h
    )
  )
  
  stop_check(
    !anyNA(
      lp_data$gpt_z_lag3
    ),
    paste0(
      "gpt_z_lag3 missing on frozen keys at h=",
      h
    )
  )
  
  
  lp_data
}


# ============================================================
# 10. Construct / validate all 13 frozen samples
# ============================================================

lp_data_by_h <- setNames(
  lapply(
    HORIZONS,
    function(h) {
      make_horizon_data(
        main_sample,
        h
      )
    }
  ),
  as.character(
    HORIZONS
  )
)


sample_check <- bind_rows(
  lapply(
    HORIZONS,
    function(h) {
      
      d <- lp_data_by_h[[
        as.character(h)
      ]]
      
      expected <- contract %>%
        filter(
          horizon == h
        )
      
      tibble(
        horizon = as.integer(h),
        n_obs = nrow(d),
        expected_n_obs =
          expected$n_obs[[1]],
        n_countries =
          n_distinct(d$iso3),
        expected_n_countries =
          expected$n_countries[[1]],
        n_months =
          n_distinct(d$date),
        expected_n_months =
          expected$n_months[[1]],
        first_date =
          min(d$date),
        last_date =
          max(d$date),
        lag1_complete =
          !anyNA(d$gpt_z_lag1),
        lag3_complete =
          !anyNA(d$gpt_z_lag3),
        exact_sample_match = TRUE,
        status = "PASS"
      )
    }
  )
)


stop_check(
  nrow(sample_check) == 13L &&
    all(
      sample_check$status ==
        "PASS"
    ),
  "Not all 13 frozen horizon samples passed."
)


# ============================================================
# 11. Baseline POST anchor gate
# ============================================================
#
# This checks the combination:
#   POST shock sign
#   exposure scale
#   LP outcome
#   baseline formula
#   exact frozen support
#   two-way VCOV setup
#
# Only the coefficient is used as the scientific anchor.
# ============================================================

anchor_check <- bind_rows(
  lapply(
    seq_len(
      nrow(BASELINE_ANCHORS)
    ),
    function(i) {
      
      h <- BASELINE_ANCHORS$
        horizon[[i]]
      
      expected_est <- BASELINE_ANCHORS$
        expected_estimate[[i]]
      
      d <- lp_data_by_h[[
        as.character(h)
      ]]
      
      
      m <- feols(
        lp_response ~
          shock_x_exposure_post +
          energy_exposure_lag1y_z +
          dln_exr_lag1 +
          dln_exr_lag2 |
          iso3 + date_fe,
        data = d,
        vcov = ~ iso3 + date_fe
      )
      
      
      observed_est <-
        unname(
          coef(m)[[
            "shock_x_exposure_post"
          ]]
        )
      
      
      abs_error <-
        abs(
          observed_est -
            expected_est
        )
      
      
      stop_check(
        abs_error <=
          ANCHOR_TOL,
        paste0(
          "Baseline POST anchor failed at h=",
          h,
          ".\nExpected: ",
          format(
            expected_est,
            digits = 17
          ),
          "\nObserved: ",
          format(
            observed_est,
            digits = 17
          ),
          "\nAbsolute error: ",
          format(
            abs_error,
            scientific = TRUE
          )
        )
      )
      
      
      tibble(
        horizon = h,
        expected_estimate =
          expected_est,
        observed_estimate =
          observed_est,
        absolute_error =
          abs_error,
        tolerance =
          ANCHOR_TOL,
        status = "PASS"
      )
    }
  )
)


# ============================================================
# 12. Lagged-GPT Model B2 estimation
# ============================================================

all_results <- list()
sample_results <- list()

k <- 1L


for (gpt_lag in GPT_LAGS) {
  
  gpt_var <- paste0(
    "gpt_z_lag",
    gpt_lag
  )
  
  exposure_gpt_var <- paste0(
    "exposure_x_gpt_lag",
    gpt_lag
  )
  
  triple_var <- paste0(
    "shock_x_exposure_x_gpt_lag",
    gpt_lag
  )
  
  
  for (h in HORIZONS) {
    
    d <- lp_data_by_h[[
      as.character(h)
    ]] %>%
      mutate(
        !!exposure_gpt_var :=
          energy_exposure_lag1y_z *
          .data[[gpt_var]],
        
        !!triple_var :=
          shock_x_exposure_post *
          .data[[gpt_var]]
      )
    
    
    required_model_vars <- c(
      "lp_response",
      "shock_x_exposure_post",
      exposure_gpt_var,
      triple_var,
      "energy_exposure_lag1y_z",
      "dln_exr_lag1",
      "dln_exr_lag2",
      "iso3",
      "date_fe"
    )
    
    
    for (v in required_model_vars) {
      stop_check(
        !anyNA(
          d[[v]]
        ),
        paste0(
          "Missing model variable ",
          v,
          " for GPT lag ",
          gpt_lag,
          ", h=",
          h
        )
      )
    }
    
    
    fml <- as.formula(
      paste0(
        "lp_response ~ ",
        "shock_x_exposure_post + ",
        exposure_gpt_var,
        " + ",
        triple_var,
        " + ",
        "energy_exposure_lag1y_z + ",
        "dln_exr_lag1 + dln_exr_lag2 | ",
        "iso3 + date_fe"
      )
    )
    
    
    model <- feols(
      fml,
      data = d,
      vcov = ~ iso3 + date_fe
    )
    
    
    stop_check(
      nobs(model) ==
        nrow(d),
      paste0(
        "Fitted nobs differs from frozen sample for GPT lag ",
        gpt_lag,
        ", h=",
        h
      )
    )
    
    
    coef_all <- extract_coef_table(
      model = model,
      model_name =
        "Model_B2_lagged_GPT_timing_sensitivity_POST",
      gpt_lag = gpt_lag,
      horizon = h,
      n_obs = nrow(d),
      n_countries =
        n_distinct(d$iso3),
      n_months =
        n_distinct(d$date)
    )
    
    
    key_terms <- coef_all %>%
      filter(
        term %in% c(
          "shock_x_exposure_post",
          exposure_gpt_var,
          triple_var
        )
      ) %>%
      mutate(
        term_role = case_when(
          term ==
            "shock_x_exposure_post" ~
            "Shock_x_Exposure",
          
          term ==
            exposure_gpt_var ~
            "Exposure_x_Lagged_GPT",
          
          term ==
            triple_var ~
            "Shock_x_Exposure_x_Lagged_GPT",
          
          TRUE ~
            "OTHER"
        )
      )
    
    
    stop_check(
      nrow(key_terms) == 3L,
      paste0(
        "Expected exactly 3 key terms for GPT lag ",
        gpt_lag,
        ", h=",
        h
      )
    )
    
    
    all_results[[k]] <- list(
      all_coefficients = coef_all,
      key_terms = key_terms
    )
    
    
    sample_results[[k]] <- tibble(
      gpt_lag =
        as.integer(gpt_lag),
      horizon =
        as.integer(h),
      n_obs =
        nrow(d),
      expected_n_obs =
        contract$n_obs[
          contract$horizon == h
        ][[1]],
      n_countries =
        n_distinct(d$iso3),
      n_months =
        n_distinct(d$date),
      first_date =
        min(d$date),
      last_date =
        max(d$date),
      exact_R2_9_00_support =
        TRUE,
      vcov =
        "Two-way clustered by country and month",
      status =
        "PASS"
    )
    
    
    k <- k + 1L
  }
}


all_coefficients <- bind_rows(
  lapply(
    all_results,
    `[[`,
    "all_coefficients"
  )
) %>%
  arrange(
    gpt_lag,
    horizon,
    term
  )


key_terms <- bind_rows(
  lapply(
    all_results,
    `[[`,
    "key_terms"
  )
) %>%
  arrange(
    gpt_lag,
    horizon,
    term_role
  )


timing_sample_check <- bind_rows(
  sample_results
) %>%
  arrange(
    gpt_lag,
    horizon
  )


# ============================================================
# 13. Structural gates
# ============================================================

stop_check(
  nrow(timing_sample_check) ==
    length(GPT_LAGS) *
    length(HORIZONS),
  "Expected 26 lag-horizon sample rows."
)


stop_check(
  all(
    timing_sample_check$
      exact_R2_9_00_support
  ),
  "At least one lagged-GPT fit failed exact R2_9_00 support."
)


stop_check(
  all(
    timing_sample_check$n_obs ==
      timing_sample_check$
      expected_n_obs
  ),
  "At least one lagged-GPT n_obs differs from frozen contract."
)


stop_check(
  nrow(key_terms) ==
    length(GPT_LAGS) *
    length(HORIZONS) *
    3L,
  "Expected exactly 78 key-term rows."
)


stop_check(
  all(
    key_terms$n_countries ==
      20L
  ),
  "At least one lagged-GPT fit does not contain 20 countries."
)


# Explicit legacy-sample guard:
stop_check(
  !any(
    timing_sample_check$n_obs >
      5520L
  ),
  "Legacy extended-sample observations detected."
)


# h=10 must now be frozen-support N = 5320.
h10_n <- timing_sample_check %>%
  filter(
    horizon == 10L
  ) %>%
  pull(n_obs)


stop_check(
  length(h10_n) == 2L &&
    all(
      h10_n == 5320L
    ),
  paste0(
    "h=10 must contain 5,320 observations for both GPT lags. ",
    "Observed: ",
    paste(
      h10_n,
      collapse = ", "
    )
  )
)


# ============================================================
# 14. Audit
# ============================================================

post_panel_sha <-
  sha256_file(POST_PANEL)


audit <- tibble(
  audit_item = c(
    "producer",
    "post_panel",
    "post_panel_sha256",
    "sample_contract",
    "sample_contract_sha256",
    "sample_keys",
    "sample_keys_sha256",
    "horizons",
    "gpt_lags",
    "main_sample_h0",
    "exact_sample_gate",
    "baseline_anchor_gate",
    "shock_interaction_construction",
    "standardization",
    "fixed_effects",
    "vcov",
    "wild_bootstrap",
    "driscoll_kraay",
    "legacy_08c",
    "legacy_extended_sample",
    "interpretation"
  ),
  
  value = c(
    "\u4FEE\u6539\u7A3F/R/R2_10_01_lagged_gpt_timing_sensitivity.R",
    
    "data/model_data/panel_monthly_main_20c.csv",
    
    post_panel_sha,
    
    "\u4FEE\u6539\u7A3F/results/tables/R2_9_model_b_sample_contract.csv",
    
    EXPECTED_CONTRACT_SHA256,
    
    "\u4FEE\u6539\u7A3F/results/tables/R2_9_model_b_sample_keys.csv",
    
    EXPECTED_KEYS_SHA256,
    
    "0:12",
    
    "1, 3 months",
    
    "5520 observations; 20 countries; 276 months",
    
    "26/26 lag-horizon fits use exact R2_9_00 iso3-date support",
    
    paste0(
      "PASS at h=8 and h=11; tolerance=",
      format(
        ANCHOR_TOL,
        scientific = TRUE
      )
    ),
    
    paste0(
      "Reconstructed as oil_supply_shock_z * ",
      "energy_exposure_lag1y_z"
    ),
    
    paste0(
      "No re-standardization. Frozen POST oil shock, ",
      "exposure, and gpt_z scales are inherited from ",
      "panel_monthly_main_20c.csv."
    ),
    
    "Country fixed effects + full month fixed effects",
    
    "Two-way clustered by country and month",
    
    "Not run; supplementary GPT timing sensitivity only",
    
    "Not run; supplementary GPT timing sensitivity only",
    
    "scripts_R/08c_panel_lp_model_b_lagged_gpt.R remains unchanged",
    
    "Excluded; h=10 N is hard-gated to 5320 rather than legacy 5780",
    
    paste0(
      "Timing/sensitivity robustness only. ",
      "Does not solve GPT endogeneity and is not used ",
      "to strengthen the exploratory geopolitical-state claim."
    )
  )
)


# ============================================================
# 15. Output paths
# ============================================================

OUT_KEY_TERMS <- file.path(
  OUT_DIR,
  "lagged_gpt_timing_key_terms.csv"
)

OUT_ALL_COEF <- file.path(
  OUT_DIR,
  "lagged_gpt_timing_all_coefficients.csv"
)

OUT_SAMPLE <- file.path(
  OUT_DIR,
  "lagged_gpt_timing_sample_check.csv"
)

OUT_ANCHOR <- file.path(
  OUT_DIR,
  "lagged_gpt_timing_baseline_anchor_check.csv"
)

OUT_AUDIT <- file.path(
  OUT_DIR,
  "lagged_gpt_timing_audit.csv"
)


# ============================================================
# 16. Write deterministic outputs
# ============================================================

key_sha <- write_csv_identity_safe(
  key_terms,
  OUT_KEY_TERMS
)

all_sha <- write_csv_identity_safe(
  all_coefficients,
  OUT_ALL_COEF
)

sample_sha <- write_csv_identity_safe(
  timing_sample_check,
  OUT_SAMPLE
)

anchor_sha <- write_csv_identity_safe(
  anchor_check,
  OUT_ANCHOR
)

audit_sha <- write_csv_identity_safe(
  audit,
  OUT_AUDIT
)


# ============================================================
# 17. Console summary
# ============================================================

cat(
  "\n============================================================\n",
  "R2_10_01 LAGGED-GPT TIMING SENSITIVITY | POST REFRESH\n",
  "============================================================\n",
  sep = ""
)

cat(
  "POST PANEL | PASS\n",
  "R2_9_00 CONTRACT SHA | PASS\n",
  "R2_9_00 KEYS SHA | PASS\n",
  "EXACT SAMPLE SUPPORT | 26/26 PASS\n",
  "BASELINE POST ANCHORS | 2/2 PASS\n",
  "GPT LAGS | 1, 3\n",
  "HORIZONS | 0:12\n",
  "VCOV | COUNTRY + MONTH TWO-WAY\n",
  "LEGACY EXTENDED SAMPLE | NOT USED\n",
  "LEGACY 08c | UNCHANGED\n",
  sep = ""
)


cat(
  "\nBASELINE ANCHOR CHECK\n"
)

print(
  anchor_check,
  n = Inf,
  width = Inf
)


cat(
  "\nH=10 KEY TERMS\n"
)

print(
  key_terms %>%
    filter(
      horizon == 10L
    ) %>%
    select(
      gpt_lag,
      horizon,
      term_role,
      estimate,
      std_error,
      p_value,
      conf_low,
      conf_high,
      n_obs
    ),
  n = Inf,
  width = Inf
)


cat(
  "\nOUTPUT SHA256\n",
  "key_terms        | ", key_sha, "\n",
  "all_coefficients | ", all_sha, "\n",
  "sample_check     | ", sample_sha, "\n",
  "anchor_check     | ", anchor_sha, "\n",
  "audit            | ", audit_sha, "\n",
  sep = ""
)

cat(
  "\nR2_10_01 | PASS\n"
)