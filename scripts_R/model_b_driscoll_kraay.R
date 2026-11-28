# ============================================================
# model_b_driscoll_kraay.R
#
# Purpose:
#   Driscoll-Kraay inference for Model B1/B2.
#
# HARD CONTRACT
#   - POST 20-country panel unchanged
#   - h = 0:12 unchanged
#   - LP response unchanged
#   - B1/B2 formulas unchanged
#   - country + month FE unchanged
#   - exact R2_9_00 horizon samples unchanged
#   - baseline point estimates must reproduce 26/26
#   - only inference changes
#
# DK SPECIFICATION - FROZEN EX ANTE
#   time      = date
#   lag_h     = h + 1
#   K.adj     = TRUE
#   K.fixef   = "full"
#   G.adj     = TRUE
#   G.df      = "min"
#   t.df      = "min"
#   K.exact   = FALSE
#   vcov_fix  = FALSE
#   nthreads  = 1
#
# IMPORTANT
#   K.fixef = "full" is an ex-ante frozen choice and differs
#   from the fixest 0.14.0 default ("nonnested").
#
#   lag_h = h + 1 is an ex-ante frozen horizon-dependent
#   bandwidth rule and differs from the legacy PRE DK script.
#
# SAMPLE HASH CONTRACT
#   ISO3|YYYY-MM
#   joined by LF with one trailing LF.
#
# PSD RULE
#   min_eigenvalue >= -1e-8 * max_eigenvalue
#
# MODES
#   preflight:
#       identity/sample/contract checks only
#       no estimation
#       no DK inference
#       no output writing
#
#   final:
#       estimate B1/B2
#       apply DK inference
#       enforce all gates
#       write deterministic outputs
#
# Legacy 08d:
#   preserved and never overwritten.
# ============================================================


suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tibble)
  library(fixest)
  library(digest)
})


# ============================================================
# 1. Frozen constants
# ============================================================

SCRIPT_REL <- file.path(
  "scripts_R",
  "model_b_driscoll_kraay.R"
)

HORIZONS <- 0L:12L

EXPECTED_FIXEST_VERSION <- "0.14.0"

EXPECTED_POST_PANEL_SHA256 <-
  "63e4f97da912ca67e3e44f2312c3c7372baf4c054fb209c8203af72455dde68e"

EXPECTED_BASELINE_RESULTS_SHA256 <-
  "8f3731f6ead63795f85e87503d14d70dfbe307fedba78d0a8c34153dcccd6a78"

EXPECTED_R2_9_00_SCRIPT_SHA256 <-
  "0ec0fd8f6b1298d3a939a57c859ca3e7fe413aa7755bacfe82290f3e86190bff"

EXPECTED_SAMPLE_CONTRACT_SHA256 <-
  "986a4d0dd5b92734557956ef7e7fa834e80eadc3dc8b0e28e4fe3be4933afad6"

EXPECTED_SAMPLE_KEYS_SHA256 <-
  "40931d24be9d2001b7aa48b389482c21d3676755cbf53c797fd00dd7234bcc17"

EXPECTED_SAMPLE_CONTRACT_AUDIT_SHA256 <-
  "f8d041c3b2f24287376e894938b5382f5bcb2a39683ca309f685e85d9af0972d"

EXPECTED_COUNTRIES <- 20L
EXPECTED_MONTHS_H0 <- 276L
EXPECTED_N_H0 <- 5520L

BASELINE_TOL <- 1e-12
PSD_REL_TOL <- 1e-8

TERM_B1 <- "oil_supply_z_x_exposure_lag1y_z"

TERM_B2 <-
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z"

RUN_MODE <- tolower(
  Sys.getenv(
    "MODEL_B_DK_MODE",
    unset = "preflight"
  )
)

if (!RUN_MODE %in% c("preflight", "final")) {
  stop("MODEL_B_DK_MODE must be 'preflight' or 'final'.")
}


# ============================================================
# 2. Generic helpers
# ============================================================

sha256_file <- function(path) {
  
  if (!file.exists(path)) {
    stop("File does not exist: ", path)
  }
  
  tolower(
    digest::digest(
      file = path,
      algo = "sha256"
    )
  )
}


assert_file_sha <- function(path, expected_sha, label) {
  
  observed_sha <- sha256_file(path)
  
  if (!identical(
    observed_sha,
    tolower(expected_sha)
  )) {
    
    stop(
      label,
      " SHA-256 mismatch.\n",
      "Path:     ", path, "\n",
      "Expected: ", expected_sha, "\n",
      "Observed: ", observed_sha
    )
  }
  
  cat(
    "PASS | ",
    label,
    " | ",
    observed_sha,
    "\n",
    sep = ""
  )
  
  invisible(observed_sha)
}


# ============================================================
# 3. Frozen R2_9_00 sample-hash convention
# ============================================================

sha256_lines_lf <- function(lines) {
  
  lines <- enc2utf8(
    as.character(lines)
  )
  
  if (length(lines) == 0L) {
    stop("sha256_lines_lf received zero lines.")
  }
  
  payload <- paste0(
    paste(
      lines,
      collapse = "\n"
    ),
    "\n"
  )
  
  tolower(
    digest::digest(
      payload,
      algo = "sha256",
      serialize = FALSE
    )
  )
}


make_frozen_sample_key_hash <- function(data) {
  
  x <- data %>%
    transmute(
      iso3 = toupper(
        trimws(
          as.character(iso3)
        )
      ),
      date = as.Date(date)
    ) %>%
    arrange(
      iso3,
      date
    )
  
  if (
    anyNA(x$iso3) ||
    anyNA(x$date)
  ) {
    stop("Missing iso3/date in sample-key hash input.")
  }
  
  if (
    anyDuplicated(
      x[c("iso3", "date")]
    ) > 0L
  ) {
    stop("Duplicate iso3-date keys in sample-key hash input.")
  }
  
  key_lines <- paste0(
    x$iso3,
    "|",
    format(
      x$date,
      "%Y-%m"
    )
  )
  
  sha256_lines_lf(
    key_lines
  )
}


# ============================================================
# 4. Producer identity helpers
# ============================================================

get_active_script_path <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_args <- grep("^--file=", args, value = TRUE)

  if (length(file_args) != 1L) {
    stop("Run this script with Rscript.")
  }

  normalizePath(
    sub("^--file=", "", file_args),
    winslash = "/",
    mustWork = TRUE
  )
}


find_unique_file_by_sha <- function(
    search_dir,
    expected_sha,
    pattern
) {
  
  files <- list.files(
    search_dir,
    pattern = pattern,
    recursive = TRUE,
    full.names = TRUE
  )
  
  if (length(files) == 0L) {
    stop(
      "No candidate files found under: ",
      search_dir
    )
  }
  
  hits <- character(0)
  
  for (path in files) {
    
    observed <- tryCatch(
      sha256_file(path),
      error = function(e) NA_character_
    )
    
    if (
      !is.na(observed) &&
      identical(
        observed,
        tolower(expected_sha)
      )
    ) {
      hits <- c(hits, path)
    }
  }
  
  if (length(hits) != 1L) {
    
    stop(
      "Expected exactly one file with SHA ",
      expected_sha,
      " under ",
      search_dir,
      "; found ",
      length(hits),
      "."
    )
  }
  
  normalizePath(
    hits,
    winslash = "/",
    mustWork = TRUE
  )
}


# ============================================================
# 5. LP sample constructor
# ============================================================

make_lp_data <- function(
    main_sample_data,
    h
) {
  
  main_sample_data %>%
    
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
          h
        ),
      
      lp_response =
        ln_exr_lead_h -
        ln_exr_lag1
    ) %>%
    
    ungroup() %>%
    
    mutate(
      date_fe =
        as.integer(
          format(
            date,
            "%Y%m"
          )
        ),
      
      exposure_lag1y_z_x_gpt_z =
        energy_exposure_lag1y_z *
        gpt_z
    ) %>%
    
    filter(
      model_ready_main == 1L,
      !is.na(ln_exr_lag1),
      !is.na(lp_response),
      !is.na(oil_supply_shock_z),
      !is.na(gpt_z),
      !is.na(energy_exposure_lag1y_z),
      !is.na(oil_supply_z_x_exposure_lag1y_z),
      !is.na(exposure_lag1y_z_x_gpt_z),
      !is.na(
        oil_supply_z_x_exposure_lag1y_z_x_gpt_z
      ),
      !is.na(dln_exr_lag1),
      !is.na(dln_exr_lag2)
    )
}


# ============================================================
# 6. Deterministic CSV writer
# ============================================================

write_csv_deterministic <- function(
    data,
    path
) {
  
  dir.create(
    dirname(path),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  candidate <- tempfile(
    pattern = "r2_9_02_",
    tmpdir = dirname(path),
    fileext = ".csv"
  )
  
  readr::write_csv(
    data,
    candidate,
    na = ""
  )
  
  candidate_sha <- sha256_file(candidate)
  
  if (file.exists(path)) {
    
    existing_sha <- sha256_file(path)
    
    if (!identical(
      existing_sha,
      candidate_sha
    )) {
      
      unlink(candidate)
      
      stop(
        "Existing output differs from deterministic candidate.\n",
        "Refusing overwrite.\n",
        "Path:      ", path, "\n",
        "Existing:  ", existing_sha, "\n",
        "Candidate: ", candidate_sha
      )
    }
    
    unlink(candidate)
    
    return(existing_sha)
  }
  
  moved <- file.rename(
    candidate,
    path
  )
  
  if (!isTRUE(moved)) {
    stop(
      "Failed to move deterministic candidate to: ",
      path
    )
  }
  
  sha256_file(path)
}


# ============================================================
# 7. Relative PSD diagnostic
# ============================================================

get_vcov_eigen_diagnostics <- function(vcov_matrix) {
  
  symmetric_vcov <-
    (
      vcov_matrix +
        t(vcov_matrix)
    ) / 2
  
  eig_values <- eigen(
    symmetric_vcov,
    symmetric = TRUE,
    only.values = TRUE
  )$values
  
  if (
    length(eig_values) == 0L ||
    any(!is.finite(eig_values))
  ) {
    stop(
      "Non-finite or empty VCOV eigenvalue vector."
    )
  }
  
  min_eig <- min(eig_values)
  max_eig <- max(eig_values)
  
  if (
    !is.finite(max_eig) ||
    max_eig <= 0
  ) {
    stop(
      "DK covariance matrix has non-positive ",
      "maximum eigenvalue: ",
      format(
        max_eig,
        digits = 17
      )
    )
  }
  
  lower_bound <-
    -PSD_REL_TOL *
    max_eig
  
  ratio <-
    min_eig /
    max_eig
  
  passed <-
    min_eig >=
    lower_bound
  
  tibble(
    min_vcov_eigenvalue =
      min_eig,
    
    max_vcov_eigenvalue =
      max_eig,
    
    relative_psd_tolerance =
      PSD_REL_TOL,
    
    psd_lower_bound =
      lower_bound,
    
    min_to_max_eigen_ratio =
      ratio,
    
    psd_pass =
      passed
  )
}


# ============================================================
# 8. Producer / project-root self-consistency
# ============================================================

ACTUAL_SCRIPT_PATH <- get_active_script_path()

PROJECT_ROOT <- dirname(
  dirname(ACTUAL_SCRIPT_PATH)
)

EXPECTED_SCRIPT_PATH <-
  normalizePath(
    file.path(
      PROJECT_ROOT,
      SCRIPT_REL
    ),
    winslash = "/",
    mustWork = TRUE
  )

if (!identical(
  ACTUAL_SCRIPT_PATH,
  EXPECTED_SCRIPT_PATH
)) {
  
  stop(
    "Producer path self-consistency failure.\n",
    "Expected relative producer: ",
    SCRIPT_REL,
    "\n",
    "Expected absolute path: ",
    EXPECTED_SCRIPT_PATH,
    "\n",
    "Actual sourced file: ",
    ACTUAL_SCRIPT_PATH
  )
}

PRODUCER_SHA256 <-
  sha256_file(
    ACTUAL_SCRIPT_PATH
  )


# ============================================================
# 9. Project paths
# ============================================================

POST_PANEL_FILE <- file.path(
  PROJECT_ROOT,
  "data",
  "model_data",
  "panel_monthly_main_20c.csv"
)

BASELINE_RESULTS_FILE <- file.path(
  PROJECT_ROOT,
  "results",
  "tables",
  "panel_lp_model_b_20c_irf_key_terms.csv"
)

OUTPUT_DIR <- file.path(
  PROJECT_ROOT,
  "results",
  "tables"
)

if (!dir.exists(OUTPUT_DIR)) {
  stop(
    "Results table directory does not exist: ",
    OUTPUT_DIR
  )
}

if (!file.exists(POST_PANEL_FILE)) {
  stop(
    "POST panel not found under producer-derived project root."
  )
}


# ============================================================
# 10. Locate frozen R2_9_00 artifacts
# ============================================================

R2_9_00_SCRIPT <- file.path(
  PROJECT_ROOT,
  "scripts_R",
  "model_b_sample_contract.R"
)

SAMPLE_CONTRACT_FILE <-
  find_unique_file_by_sha(
    file.path(PROJECT_ROOT, "results", "tables"),
    EXPECTED_SAMPLE_CONTRACT_SHA256,
    "\\.csv$"
  )

SAMPLE_KEYS_FILE <-
  find_unique_file_by_sha(
    file.path(PROJECT_ROOT, "results", "tables"),
    EXPECTED_SAMPLE_KEYS_SHA256,
    "\\.csv$"
  )

SAMPLE_CONTRACT_AUDIT_FILE <-
  find_unique_file_by_sha(
    file.path(PROJECT_ROOT, "results", "tables"),
    EXPECTED_SAMPLE_CONTRACT_AUDIT_SHA256,
    "\\.csv$"
  )


# ============================================================
# 11. Formal output paths
# ============================================================

OUT_RESULTS <- file.path(
  OUTPUT_DIR,
  "model_b_driscoll_kraay.csv"
)

OUT_SAMPLE <- file.path(
  OUTPUT_DIR,
  "model_b_driscoll_kraay_sample_check.csv"
)

OUT_BASELINE <- file.path(
  OUTPUT_DIR,
  "model_b_driscoll_kraay_baseline_estimate_check.csv"
)

OUT_VCOV <- file.path(
  OUTPUT_DIR,
  "model_b_driscoll_kraay_vcov_diagnostics.csv"
)

OUT_CONDITIONS <- file.path(
  OUTPUT_DIR,
  "model_b_driscoll_kraay_conditions.csv"
)

OUT_AUDIT <- file.path(
  OUTPUT_DIR,
  "model_b_driscoll_kraay_audit.csv"
)


# ============================================================
# 12. Launch identity
# ============================================================

cat(
  "\nDRISCOLL-KRAAY LAUNCH / PRODUCER IDENTITY\n",
  "==================================\n",
  "RUN MODE | ",
  RUN_MODE,
  "\n",
  "PROJECT ROOT | ",
  normalizePath(
    PROJECT_ROOT,
    winslash = "/",
    mustWork = TRUE
  ),
  "\n",
  "PRODUCER RELATIVE PATH | ",
  SCRIPT_REL,
  "\n",
  "PRODUCER | ",
  ACTUAL_SCRIPT_PATH,
  "\n",
  "PRODUCER PATH SELF-CONSISTENCY | PASS\n",
  "PRODUCER SHA256 | ",
  PRODUCER_SHA256,
  "\n",
  sep = ""
)


# ============================================================
# 13. Frozen-file identity gates
# ============================================================

cat(
  "\nDRISCOLL-KRAAY IDENTITY GATES\n",
  "======================\n",
  sep = ""
)

assert_file_sha(
  POST_PANEL_FILE,
  EXPECTED_POST_PANEL_SHA256,
  "post_panel"
)

assert_file_sha(
  BASELINE_RESULTS_FILE,
  EXPECTED_BASELINE_RESULTS_SHA256,
  "baseline_results"
)

assert_file_sha(
  R2_9_00_SCRIPT,
  EXPECTED_R2_9_00_SCRIPT_SHA256,
  "r2_9_00_script"
)

assert_file_sha(
  SAMPLE_CONTRACT_FILE,
  EXPECTED_SAMPLE_CONTRACT_SHA256,
  "sample_contract"
)

assert_file_sha(
  SAMPLE_KEYS_FILE,
  EXPECTED_SAMPLE_KEYS_SHA256,
  "sample_keys"
)

assert_file_sha(
  SAMPLE_CONTRACT_AUDIT_FILE,
  EXPECTED_SAMPLE_CONTRACT_AUDIT_SHA256,
  "sample_contract_audit"
)


# ============================================================
# 14. fixest implementation gate
# ============================================================

FIXEST_VERSION <-
  as.character(
    packageVersion(
      "fixest"
    )
  )

if (!identical(
  FIXEST_VERSION,
  EXPECTED_FIXEST_VERSION
)) {
  
  stop(
    "fixest version mismatch.\n",
    "Expected: ",
    EXPECTED_FIXEST_VERSION,
    "\n",
    "Observed: ",
    FIXEST_VERSION
  )
}

fixest::setFixest_nthreads(1)

EFFECTIVE_FIXEST_NTHREADS <-
  as.integer(
    fixest::getFixest_nthreads()
  )

if (!identical(
  EFFECTIVE_FIXEST_NTHREADS,
  1L
)) {
  stop(
    "Could not freeze fixest nthreads at 1."
  )
}

cat(
  "\nPACKAGE IMPLEMENTATION GATE\n",
  "===========================\n",
  "PASS | fixest | ",
  FIXEST_VERSION,
  "\n",
  "PASS | fixest nthreads | ",
  EFFECTIVE_FIXEST_NTHREADS,
  "\n",
  sep = ""
)


# ============================================================
# 15. Frozen DK specification
# ============================================================

DK_SSC <- fixest::ssc(
  K.adj = TRUE,
  K.fixef = "full",
  G.adj = TRUE,
  G.df = "min",
  t.df = "min",
  K.exact = FALSE
)

cat(
  "\nFROZEN DK SPECIFICATION\n",
  "=======================\n",
  "TIME VARIABLE | date\n",
  "LAG RULE | L_h = h + 1\n",
  "LAG RULE STATUS | ex-ante frozen; differs from legacy/default-lag PRE DK\n",
  "LAGS | ",
  paste(
    HORIZONS + 1L,
    collapse = ","
  ),
  "\n",
  "K.adj | TRUE\n",
  "K.fixef | full\n",
  "K.fixef STATUS | ex-ante frozen; differs from fixest 0.14.0 default nonnested\n",
  "G.adj | TRUE\n",
  "G.df | min\n",
  "t.df | min\n",
  "K.exact | FALSE\n",
  "VCOV_FIX | FALSE\n",
  "PSD RULE | min_eig >= -1e-8 * max_eig\n",
  "NTHREADS | 1\n",
  "KERNEL PARAMETER | NOT USER-SELECTABLE IN fixest::vcov_DK\n",
  sep = ""
)


# ============================================================
# 16. Read POST panel
# ============================================================

panel <- readr::read_csv(
  POST_PANEL_FILE,
  show_col_types = FALSE
) %>%
  mutate(
    date =
      as.Date(date),
    
    iso3 =
      toupper(
        trimws(
          as.character(iso3)
        )
      ),
    
    model_ready_main =
      as.integer(
        model_ready_main
      )
  )

required_panel_columns <- c(
  "date",
  "iso3",
  "model_ready_main",
  "ln_exr",
  "ln_exr_lag1",
  "dln_exr_lag1",
  "dln_exr_lag2",
  "oil_supply_shock_z",
  "gpt_z",
  "energy_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z"
)

missing_panel_columns <- setdiff(
  required_panel_columns,
  names(panel)
)

if (length(missing_panel_columns) > 0L) {
  stop(
    "Required POST panel columns missing: ",
    paste(
      missing_panel_columns,
      collapse = ", "
    )
  )
}

main_sample <- panel %>%
  filter(
    model_ready_main == 1L
  ) %>%
  arrange(
    iso3,
    date
  )

if (nrow(main_sample) != EXPECTED_N_H0) {
  stop(
    "Frozen h=0 model-ready N mismatch: ",
    nrow(main_sample)
  )
}

if (
  n_distinct(main_sample$iso3) !=
  EXPECTED_COUNTRIES
) {
  stop(
    "Frozen country count is not 20."
  )
}

if (
  n_distinct(main_sample$date) !=
  EXPECTED_MONTHS_H0
) {
  stop(
    "Frozen month count is not 276."
  )
}

if (
  min(main_sample$date) != as.Date("2001-01-01") ||
  max(main_sample$date) != as.Date("2023-12-01")
) {
  stop(
    "Frozen model-ready date window mismatch."
  )
}

if (
  nrow(main_sample) !=
  n_distinct(main_sample$iso3) *
  n_distinct(main_sample$date)
) {
  stop(
    "Frozen h=0 model-ready panel is not balanced."
  )
}


# ============================================================
# 17. Read frozen sample contract
# ============================================================

sample_contract_raw <-
  readr::read_csv(
    SAMPLE_CONTRACT_FILE,
    show_col_types = FALSE
  )

required_contract_columns <- c(
  "horizon",
  "n_obs",
  "n_countries",
  "n_months",
  "sample_key_sha256"
)

missing_contract_columns <- setdiff(
  required_contract_columns,
  names(sample_contract_raw)
)

if (length(missing_contract_columns) > 0L) {
  stop(
    "Frozen R2_9_00 sample contract missing columns: ",
    paste(
      missing_contract_columns,
      collapse = ", "
    )
  )
}

sample_contract <- sample_contract_raw %>%
  transmute(
    horizon =
      as.integer(horizon),
    
    n_obs =
      as.integer(n_obs),
    
    n_countries =
      as.integer(n_countries),
    
    n_months =
      as.integer(n_months),
    
    sample_key_sha256 =
      tolower(
        trimws(
          as.character(
            sample_key_sha256
          )
        )
      )
  ) %>%
  arrange(
    horizon
  )

if (nrow(sample_contract) != 13L) {
  stop(
    "R2_9_00 sample contract must contain exactly 13 rows."
  )
}

if (
  anyDuplicated(
    sample_contract$horizon
  ) > 0L
) {
  stop(
    "Duplicate horizons in R2_9_00 sample contract."
  )
}

if (!identical(
  sample_contract$horizon,
  HORIZONS
)) {
  stop(
    "R2_9_00 sample contract horizons are not exactly 0:12."
  )
}


# ============================================================
# 18. Read frozen exact sample keys
# ============================================================

sample_keys_raw <-
  readr::read_csv(
    SAMPLE_KEYS_FILE,
    show_col_types = FALSE
  )

required_key_columns <- c(
  "horizon",
  "iso3",
  "date"
)

missing_key_columns <- setdiff(
  required_key_columns,
  names(sample_keys_raw)
)

if (length(missing_key_columns) > 0L) {
  stop(
    "Frozen R2_9_00 sample-key file missing columns: ",
    paste(
      missing_key_columns,
      collapse = ", "
    )
  )
}

sample_keys <- sample_keys_raw %>%
  transmute(
    horizon =
      as.integer(horizon),
    
    iso3 =
      toupper(
        trimws(
          as.character(iso3)
        )
      ),
    
    date =
      as.Date(date)
  ) %>%
  arrange(
    horizon,
    iso3,
    date
  )

if (!identical(
  sort(
    unique(
      sample_keys$horizon
    )
  ),
  HORIZONS
)) {
  stop(
    "Frozen sample-key horizons are not exactly 0:12."
  )
}

if (
  anyDuplicated(
    sample_keys[
      c(
        "horizon",
        "iso3",
        "date"
      )
    ]
  ) > 0L
) {
  stop(
    "Duplicate horizon-iso3-date keys in frozen sample-key file."
  )
}


# ============================================================
# 19. Reconstruct and audit all 13 horizon samples
# ============================================================

lp_by_horizon <- vector(
  "list",
  length(HORIZONS)
)

names(lp_by_horizon) <-
  as.character(HORIZONS)

sample_checks <- vector(
  "list",
  length(HORIZONS)
)

for (i in seq_along(HORIZONS)) {
  
  h <- HORIZONS[[i]]
  
  lp_data <- make_lp_data(
    main_sample,
    h
  )
  
  contract_h <- sample_contract %>%
    filter(
      horizon == h
    )
  
  if (nrow(contract_h) != 1L) {
    stop(
      "Expected exactly one contract row at h = ",
      h
    )
  }
  
  expected_keys_h <- sample_keys %>%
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
  
  actual_keys_h <- lp_data %>%
    transmute(
      iso3 =
        toupper(
          trimws(
            as.character(iso3)
          )
        ),
      
      date =
        as.Date(date)
    ) %>%
    arrange(
      iso3,
      date
    )
  
  exact_sequence_match <-
    identical(
      expected_keys_h,
      actual_keys_h
    )
  
  keyfile_hash <-
    make_frozen_sample_key_hash(
      expected_keys_h
    )
  
  actual_hash <-
    make_frozen_sample_key_hash(
      actual_keys_h
    )
  
  contract_hash <-
    contract_h$sample_key_sha256[[1]]
  
  expected_n_obs <-
    contract_h$n_obs[[1]]
  
  expected_n_countries <-
    contract_h$n_countries[[1]]
  
  expected_n_months <-
    contract_h$n_months[[1]]
  
  actual_n_obs <-
    nrow(lp_data)
  
  actual_n_countries <-
    n_distinct(
      lp_data$iso3
    )
  
  actual_n_months <-
    n_distinct(
      lp_data$date
    )
  
  keyfile_n_obs <-
    nrow(expected_keys_h)
  
  keyfile_n_countries <-
    n_distinct(
      expected_keys_h$iso3
    )
  
  keyfile_n_months <-
    n_distinct(
      expected_keys_h$date
    )
  
  contract_metadata_match_keyfile <-
    (
      expected_n_obs ==
        keyfile_n_obs
    ) &&
    (
      expected_n_countries ==
        keyfile_n_countries
    ) &&
    (
      expected_n_months ==
        keyfile_n_months
    )
  
  contract_metadata_match_actual <-
    (
      expected_n_obs ==
        actual_n_obs
    ) &&
    (
      expected_n_countries ==
        actual_n_countries
    ) &&
    (
      expected_n_months ==
        actual_n_months
    )
  
  contract_hash_match_keyfile <-
    identical(
      contract_hash,
      keyfile_hash
    )
  
  contract_hash_match_actual <-
    identical(
      contract_hash,
      actual_hash
    )
  
  keyfile_hash_match_actual <-
    identical(
      keyfile_hash,
      actual_hash
    )
  
  passed <-
    exact_sequence_match &&
    contract_metadata_match_keyfile &&
    contract_metadata_match_actual &&
    contract_hash_match_keyfile &&
    contract_hash_match_actual &&
    keyfile_hash_match_actual
  
  if (!isTRUE(passed)) {
    stop(
      "R2_9_00 sample contract/key mismatch at h = ",
      h
    )
  }
  
  sample_checks[[i]] <- tibble(
    horizon =
      h,
    
    n_obs_expected =
      expected_n_obs,
    
    n_obs_actual =
      actual_n_obs,
    
    n_countries_expected =
      expected_n_countries,
    
    n_countries_actual =
      actual_n_countries,
    
    n_months_expected =
      expected_n_months,
    
    n_months_actual =
      actual_n_months,
    
    first_date =
      min(lp_data$date),
    
    last_date =
      max(lp_data$date),
    
    expected_sample_key_sha256 =
      contract_hash,
    
    sample_keys_file_reconstructed_sha256 =
      keyfile_hash,
    
    actual_sample_key_sha256 =
      actual_hash,
    
    contract_metadata_match_keyfile =
      contract_metadata_match_keyfile,
    
    contract_metadata_match_actual =
      contract_metadata_match_actual,
    
    contract_hash_match_keyfile =
      contract_hash_match_keyfile,
    
    contract_hash_match_actual =
      contract_hash_match_actual,
    
    keyfile_hash_match_actual =
      keyfile_hash_match_actual,
    
    exact_key_sequence_match =
      exact_sequence_match,
    
    dk_lag =
      h + 1L,
    
    status =
      "PASS"
  )
  
  lp_by_horizon[[i]] <- lp_data
}


sample_check <- bind_rows(
  sample_checks
)

if (
  nrow(sample_check) != 13L ||
  !all(
    sample_check$status == "PASS"
  )
) {
  stop(
    "R2_9_00 exact sample gate failed."
  )
}

cat(
  "\nEXACT HORIZON SAMPLE / CONTRACT GATES\n",
  "=====================================\n",
  sep = ""
)

print(
  sample_check,
  n = Inf,
  width = 220
)


# ============================================================
# 20. Read authoritative baseline target coefficients
# ============================================================

baseline_raw <-
  readr::read_csv(
    BASELINE_RESULTS_FILE,
    show_col_types = FALSE
  )

required_baseline_columns <- c(
  "model",
  "horizon",
  "term",
  "estimate"
)

missing_baseline_columns <- setdiff(
  required_baseline_columns,
  names(baseline_raw)
)

if (length(missing_baseline_columns) > 0L) {
  stop(
    "Authoritative baseline output missing columns: ",
    paste(
      missing_baseline_columns,
      collapse = ", "
    )
  )
}

baseline_b1 <- baseline_raw %>%
  filter(
    grepl(
      "^Model_B1",
      model
    ),
    term == TERM_B1
  ) %>%
  select(
    model,
    horizon,
    term,
    estimate
  )

baseline_b2 <- baseline_raw %>%
  filter(
    grepl(
      "^Model_B2",
      model
    ),
    term == TERM_B2
  ) %>%
  select(
    model,
    horizon,
    term,
    estimate
  )

if (
  nrow(baseline_b1) != 13L ||
  nrow(baseline_b2) != 13L
) {
  stop(
    "Authoritative baseline target rows are not 13 B1 + 13 B2."
  )
}

if (
  !identical(
    sort(
      as.integer(
        baseline_b1$horizon
      )
    ),
    HORIZONS
  ) ||
  !identical(
    sort(
      as.integer(
        baseline_b2$horizon
      )
    ),
    HORIZONS
  )
) {
  stop(
    "Authoritative baseline horizons are not exactly 0:12."
  )
}

MODEL_NAME_B1 <-
  unique(
    baseline_b1$model
  )

MODEL_NAME_B2 <-
  unique(
    baseline_b2$model
  )

if (
  length(MODEL_NAME_B1) != 1L ||
  length(MODEL_NAME_B2) != 1L
) {
  stop(
    "Baseline model labels are not unique."
  )
}

baseline_targets <- bind_rows(
  baseline_b1,
  baseline_b2
) %>%
  mutate(
    horizon =
      as.integer(horizon)
  ) %>%
  arrange(
    model,
    horizon,
    term
  )

if (nrow(baseline_targets) != 26L) {
  stop(
    "Baseline target table must contain exactly 26 rows."
  )
}


# ============================================================
# 21. PREFLIGHT STOPS HERE
# ============================================================

if (identical(
  RUN_MODE,
  "preflight"
)) {
  
  cat(
    "\nDRISCOLL-KRAAY PREFLIGHT\n",
    "================================\n",
    "PRODUCER PATH SELF-CONSISTENCY | PASS\n",
    "PRODUCER SHA256 | ",
    PRODUCER_SHA256,
    "\n",
    "POST PANEL | PASS\n",
    "R2_9_00 CONTRACT FILE | PASS\n",
    "R2_9_00 CONTRACT ROW METADATA | 13/13 PASS\n",
    "R2_9_00 FROZEN SAMPLE HASH | 13/13 PASS\n",
    "R2_9_00 EXACT KEYS | 13/13 PASS\n",
    "BASELINE TARGET ROWS | 26/26 PASS\n",
    "HORIZONS | 0:12\n",
    "DK TIME | date\n",
    "DK LAG RULE | h + 1\n",
    "DK LAGS | 1:13\n",
    "DK K.fixef | full\n",
    "DK G.adj | TRUE\n",
    "DK t.df | min\n",
    "DK VCOV_FIX | FALSE\n",
    "PSD RULE | min_eig >= -1e-8 * max_eig\n",
    "FIXEST | ",
    FIXEST_VERSION,
    "\n",
    "NTHREADS | ",
    EFFECTIVE_FIXEST_NTHREADS,
    "\n",
    "MODEL ESTIMATION | NOT RUN\n",
    "DK INFERENCE | NOT RUN\n",
    "OUTPUT FILES | NOT WRITTEN\n",
    "LEGACY 08d | UNCHANGED\n",
    "BASELINE TWO-WAY VCOV WARNING AUDIT | NOT RUN HERE\n",
    "MANUSCRIPT | UNCHANGED\n",
    "STATUS | model_b_driscoll_kraay PREFLIGHT PASS\n",
    sep = ""
  )
  
  invisible(TRUE)
  
} else {
  
  
  # ============================================================
  # 22. FINAL MODE - frozen formulas
  # ============================================================
  
  FML_B1 <-
    lp_response ~
    oil_supply_z_x_exposure_lag1y_z +
    energy_exposure_lag1y_z +
    dln_exr_lag1 +
    dln_exr_lag2 |
    iso3 + date_fe
  
  FML_B2 <-
    lp_response ~
    oil_supply_z_x_exposure_lag1y_z +
    exposure_lag1y_z_x_gpt_z +
    oil_supply_z_x_exposure_lag1y_z_x_gpt_z +
    energy_exposure_lag1y_z +
    dln_exr_lag1 +
    dln_exr_lag2 |
    iso3 + date_fe
  
  
  # ============================================================
  # 23. FINAL MODE - condition log
  # ============================================================
  
  condition_log <- tibble(
    severity = character(),
    stage = character(),
    model = character(),
    horizon = integer(),
    term = character(),
    message = character()
  )
  
  log_warning <- function(
    stage,
    model_name,
    horizon,
    term,
    message
  ) {
    
    condition_log <<-
      bind_rows(
        condition_log,
        tibble(
          severity = "warning",
          stage = as.character(stage),
          model = as.character(model_name),
          horizon = as.integer(horizon),
          term = as.character(term),
          message = as.character(message)
        )
      )
  }
  
  
  # ============================================================
  # 24. FINAL MODE - target-statistic extractor
  #
  # fitted_nobs is passed as an ordinary integer.
  # No nobs() dispatch occurs here.
  # No model object is referenced outside function scope.
  # ============================================================
  
  extract_dk_target <- function(
    fitted_model,
    fitted_nobs,
    dk_request,
    model_name,
    horizon,
    target_term,
    lp_data,
    eigen_diag,
    dk_lag
  ) {
    
    if (!inherits(
      fitted_model,
      "fixest"
    )) {
      stop(
        "extract_dk_target received a non-fixest object."
      )
    }
    
    if (
      length(fitted_nobs) != 1L ||
      !is.finite(fitted_nobs)
    ) {
      stop(
        "extract_dk_target received invalid fitted_nobs."
      )
    }
    
    ct <- as.data.frame(
      fixest::coeftable(
        fitted_model,
        vcov = dk_request
      )
    )
    
    ct$term <- rownames(ct)
    rownames(ct) <- NULL
    
    target_row <- ct %>%
      filter(
        term == target_term
      )
    
    if (nrow(target_row) != 1L) {
      stop(
        "Target term missing/duplicated for ",
        model_name,
        " at h = ",
        horizon,
        ": ",
        target_term
      )
    }
    
    p_col <- grep(
      "^Pr",
      names(target_row),
      value = TRUE
    )
    
    t_col <- grep(
      "value$",
      names(target_row),
      value = TRUE
    )
    
    if (length(p_col) != 1L) {
      stop(
        "Could not identify DK p-value column for ",
        model_name,
        " h = ",
        horizon
      )
    }
    
    ci <- as.data.frame(
      stats::confint(
        fitted_model,
        parm = target_term,
        level = 0.95,
        vcov = dk_request
      )
    )
    
    if (
      nrow(ci) != 1L ||
      ncol(ci) != 2L
    ) {
      stop(
        "Unexpected DK confidence-interval structure for ",
        model_name,
        " h = ",
        horizon
      )
    }
    
    tibble(
      model =
        model_name,
      
      horizon =
        as.integer(horizon),
      
      term =
        target_term,
      
      estimate =
        as.numeric(
          target_row[["Estimate"]]
        ),
      
      dk_std_error =
        as.numeric(
          target_row[["Std. Error"]]
        ),
      
      dk_t_value =
        if (length(t_col) == 1L) {
          as.numeric(
            target_row[[t_col]]
          )
        } else {
          as.numeric(
            target_row[["Estimate"]] /
              target_row[["Std. Error"]]
          )
        },
      
      dk_p_value =
        as.numeric(
          target_row[[p_col]]
        ),
      
      dk_conf_low_95 =
        as.numeric(
          ci[[1]]
        ),
      
      dk_conf_high_95 =
        as.numeric(
          ci[[2]]
        ),
      
      dk_lag =
        as.integer(dk_lag),
      
      dk_time_variable =
        "date",
      
      dk_vcov_fix =
        FALSE,
      
      n_obs =
        as.integer(fitted_nobs),
      
      n_countries =
        n_distinct(
          lp_data$iso3
        ),
      
      n_months =
        n_distinct(
          lp_data$date
        ),
      
      first_date =
        min(lp_data$date),
      
      last_date =
        max(lp_data$date),
      
      min_vcov_eigenvalue =
        eigen_diag$min_vcov_eigenvalue[[1]],
      
      max_vcov_eigenvalue =
        eigen_diag$max_vcov_eigenvalue[[1]],
      
      psd_lower_bound =
        eigen_diag$psd_lower_bound[[1]],
      
      min_to_max_eigen_ratio =
        eigen_diag$min_to_max_eigen_ratio[[1]],
      
      psd_pass =
        eigen_diag$psd_pass[[1]]
    )
  }
  
  
  # ============================================================
  # 25. FINAL MODE - estimate one model at one horizon
  # ============================================================
  
  run_one_dk_model <- function(
    model_formula,
    model_name,
    target_term,
    lp_data,
    horizon,
    dk_lag,
    dk_request
  ) {
    
    fit_warnings <- character(0)
    
    fitted_model <- withCallingHandlers(
      
      fixest::feols(
        model_formula,
        data = lp_data,
        nthreads = 1,
        warn = TRUE,
        notes = FALSE
      ),
      
      warning = function(w) {
        
        fit_warnings <<-
          c(
            fit_warnings,
            conditionMessage(w)
          )
        
        invokeRestart(
          "muffleWarning"
        )
      }
    )
    
    
    # ----------------------------------------------------------
    # Fitted-model class gate
    # ----------------------------------------------------------
    
    if (!inherits(
      fitted_model,
      "fixest"
    )) {
      stop(
        "feols did not return a fixest object for ",
        model_name,
        " at h = ",
        horizon,
        ". Observed class: ",
        paste(
          class(fitted_model),
          collapse = ", "
        )
      )
    }
    
    
    # ----------------------------------------------------------
    # Fitted-model observation-count gate
    # ----------------------------------------------------------
    
    fitted_nobs <- fitted_model$nobs
    
    if (
      is.null(fitted_nobs) ||
      length(fitted_nobs) != 1L ||
      !is.finite(fitted_nobs)
    ) {
      stop(
        "Invalid or missing fitted_model$nobs for ",
        model_name,
        " at h = ",
        horizon
      )
    }
    
    fitted_nobs <-
      as.integer(fitted_nobs)
    
    if (
      fitted_nobs !=
      nrow(lp_data)
    ) {
      stop(
        "Fitted-model observation count differs from frozen LP sample for ",
        model_name,
        " at h = ",
        horizon,
        ".\n",
        "fitted_model$nobs = ",
        fitted_nobs,
        "\n",
        "nrow(lp_data) = ",
        nrow(lp_data)
      )
    }
    
    
    # ----------------------------------------------------------
    # Record feols warnings
    # ----------------------------------------------------------
    
    if (length(fit_warnings) > 0L) {
      
      for (msg in fit_warnings) {
        
        log_warning(
          stage = "feols",
          model_name = model_name,
          horizon = horizon,
          term = target_term,
          message = msg
        )
      }
    }
    
    
    # ----------------------------------------------------------
    # Driscoll-Kraay covariance matrix
    # ----------------------------------------------------------
    
    vcov_matrix <- withCallingHandlers(
      
      fixest::vcov_DK(
        fitted_model,
        time = ~ date,
        lag = dk_lag,
        ssc = DK_SSC,
        vcov_fix = FALSE
      ),
      
      warning = function(w) {
        
        log_warning(
          stage = "vcov_DK",
          model_name = model_name,
          horizon = horizon,
          term = target_term,
          message = conditionMessage(w)
        )
        
        invokeRestart(
          "muffleWarning"
        )
      }
    )
    
    
    # ----------------------------------------------------------
    # Relative PSD diagnostic
    # ----------------------------------------------------------
    
    eigen_diag <-
      get_vcov_eigen_diagnostics(
        vcov_matrix
      )
    
    if (!isTRUE(
      eigen_diag$psd_pass[[1]]
    )) {
      
      stop(
        "Materially non-PSD DK covariance matrix for ",
        model_name,
        " at h = ",
        horizon,
        ".\n",
        "min eigenvalue = ",
        format(
          eigen_diag$min_vcov_eigenvalue[[1]],
          digits = 17
        ),
        "\n",
        "max eigenvalue = ",
        format(
          eigen_diag$max_vcov_eigenvalue[[1]],
          digits = 17
        ),
        "\n",
        "allowed lower bound = ",
        format(
          eigen_diag$psd_lower_bound[[1]],
          digits = 17
        )
      )
    }
    
    
    # ----------------------------------------------------------
    # Extract target term
    # ----------------------------------------------------------
    
    result_row <- extract_dk_target(
      fitted_model = fitted_model,
      fitted_nobs = fitted_nobs,
      dk_request = dk_request,
      model_name = model_name,
      horizon = horizon,
      target_term = target_term,
      lp_data = lp_data,
      eigen_diag = eigen_diag,
      dk_lag = dk_lag
    )
    
    
    # ----------------------------------------------------------
    # VCOV diagnostic output row
    # ----------------------------------------------------------
    
    vcov_row <- tibble(
      model =
        model_name,
      
      horizon =
        as.integer(horizon),
      
      term =
        target_term,
      
      dk_lag =
        as.integer(dk_lag),
      
      n_obs =
        fitted_nobs,
      
      n_countries =
        n_distinct(
          lp_data$iso3
        ),
      
      n_months =
        n_distinct(
          lp_data$date
        ),
      
      min_vcov_eigenvalue =
        eigen_diag$min_vcov_eigenvalue[[1]],
      
      max_vcov_eigenvalue =
        eigen_diag$max_vcov_eigenvalue[[1]],
      
      relative_psd_tolerance =
        eigen_diag$relative_psd_tolerance[[1]],
      
      psd_lower_bound =
        eigen_diag$psd_lower_bound[[1]],
      
      min_to_max_eigen_ratio =
        eigen_diag$min_to_max_eigen_ratio[[1]],
      
      psd_pass =
        eigen_diag$psd_pass[[1]],
      
      materially_non_psd =
        !eigen_diag$psd_pass[[1]]
    )
    
    list(
      result = result_row,
      vcov_diag = vcov_row
    )
  }
  
  
  # ============================================================
  # 26. FINAL MODE - estimate all 13 horizons
  # ============================================================
  
  results_list <- vector(
    "list",
    2L * length(HORIZONS)
  )
  
  vcov_list <- vector(
    "list",
    2L * length(HORIZONS)
  )
  
  counter <- 1L
  
  
  for (h in HORIZONS) {
    
    # IMPORTANT:
    # Keep double-bracket indexing on one line.
    lp_data <- lp_by_horizon[[as.character(h)]]
    
    dk_lag <- h + 1L
    
    dk_request <- fixest::vcov_DK(
      time = ~ date,
      lag = dk_lag,
      ssc = DK_SSC,
      vcov_fix = FALSE
    )
    
    
    # ----------------------------------------------------------
    # B1
    # ----------------------------------------------------------
    
    b1_run <- run_one_dk_model(
      model_formula = FML_B1,
      model_name = MODEL_NAME_B1,
      target_term = TERM_B1,
      lp_data = lp_data,
      horizon = h,
      dk_lag = dk_lag,
      dk_request = dk_request
    )
    
    results_list[[counter]] <- b1_run$result
    vcov_list[[counter]] <- b1_run$vcov_diag
    
    counter <- counter + 1L
    
    
    # ----------------------------------------------------------
    # B2
    # ----------------------------------------------------------
    
    b2_run <- run_one_dk_model(
      model_formula = FML_B2,
      model_name = MODEL_NAME_B2,
      target_term = TERM_B2,
      lp_data = lp_data,
      horizon = h,
      dk_lag = dk_lag,
      dk_request = dk_request
    )
    
    results_list[[counter]] <- b2_run$result
    vcov_list[[counter]] <- b2_run$vcov_diag
    
    counter <- counter + 1L
  }
  
  
  dk_results <- bind_rows(
    results_list
  ) %>%
    arrange(
      model,
      horizon
    )
  
  vcov_diagnostics <- bind_rows(
    vcov_list
  ) %>%
    arrange(
      model,
      horizon
    )
  
  
  # ============================================================
  # 27. Structural output gates
  # ============================================================
  
  if (nrow(dk_results) != 26L) {
    stop(
      "DK result table must contain exactly 26 rows."
    )
  }
  
  if (nrow(vcov_diagnostics) != 26L) {
    stop(
      "VCOV diagnostics must contain exactly 26 rows."
    )
  }
  
  if (
    any(!is.finite(dk_results$estimate)) ||
    any(!is.finite(dk_results$dk_std_error)) ||
    any(!is.finite(dk_results$dk_p_value))
  ) {
    stop(
      "Non-finite DK estimate/SE/p-value detected."
    )
  }
  
  if (
    any(
      dk_results$dk_p_value < 0 |
      dk_results$dk_p_value > 1
    )
  ) {
    stop(
      "Invalid DK p-value outside [0,1]."
    )
  }
  
  if (
    any(
      !vcov_diagnostics$psd_pass
    )
  ) {
    stop(
      "At least one DK VCOV fails the relative PSD gate."
    )
  }
  
  
  # ============================================================
  # 28. Baseline point-estimate reproduction gate
  # ============================================================
  
  baseline_check <- dk_results %>%
    select(
      model,
      horizon,
      term,
      dk_estimate = estimate
    ) %>%
    left_join(
      baseline_targets %>%
        rename(
          baseline_estimate = estimate
        ),
      by = c(
        "model",
        "horizon",
        "term"
      )
    ) %>%
    mutate(
      absolute_difference =
        abs(
          dk_estimate -
            baseline_estimate
        ),
      
      tolerance =
        BASELINE_TOL,
      
      passed =
        !is.na(
          baseline_estimate
        ) &
        absolute_difference <=
        BASELINE_TOL
    ) %>%
    arrange(
      model,
      horizon
    )
  
  if (
    nrow(baseline_check) != 26L ||
    !all(
      baseline_check$passed
    )
  ) {
    stop(
      "26/26 authoritative baseline point-estimate reproduction failed."
    )
  }
  
  
  # ============================================================
  # 29. Fitted-model sample metadata gate
  # ============================================================
  
  sample_model_check <- dk_results %>%
    select(
      model,
      horizon,
      
      model_n_obs =
        n_obs,
      
      model_n_countries =
        n_countries,
      
      model_n_months =
        n_months
    ) %>%
    left_join(
      sample_check %>%
        select(
          horizon,
          
          expected_n_obs =
            n_obs_expected,
          
          expected_n_countries =
            n_countries_expected,
          
          expected_n_months =
            n_months_expected
        ),
      by = "horizon"
    ) %>%
    mutate(
      sample_metadata_exact =
        (
          model_n_obs ==
            expected_n_obs
        ) &
        (
          model_n_countries ==
            expected_n_countries
        ) &
        (
          model_n_months ==
            expected_n_months
        )
    )
  
  if (
    !all(
      sample_model_check$sample_metadata_exact
    )
  ) {
    stop(
      "Fitted-model sample metadata differs from R2_9_00 contract."
    )
  }
  
  
  # ============================================================
  # 30. Audit core
  # ============================================================
  
  audit_entries <- c(
    
    producer_relative_path =
      SCRIPT_REL,
    
    producer_absolute_path =
      ACTUAL_SCRIPT_PATH,
    
    producer_path_self_consistency =
      "PASS",
    
    producer_sha256 =
      PRODUCER_SHA256,
    
    post_panel_sha256 =
      EXPECTED_POST_PANEL_SHA256,
    
    baseline_results_sha256 =
      EXPECTED_BASELINE_RESULTS_SHA256,
    
    r2_9_00_script_sha256 =
      EXPECTED_R2_9_00_SCRIPT_SHA256,
    
    sample_contract_sha256 =
      EXPECTED_SAMPLE_CONTRACT_SHA256,
    
    sample_keys_sha256 =
      EXPECTED_SAMPLE_KEYS_SHA256,
    
    sample_contract_audit_sha256 =
      EXPECTED_SAMPLE_CONTRACT_AUDIT_SHA256,
    
    sample_key_hash_convention =
      "ISO3|YYYY-MM joined by LF with one trailing LF",
    
    sample_contract_row_metadata_gate =
      "13/13 PASS",
    
    sample_contract_hash_gate =
      "13/13 PASS",
    
    exact_sample_key_gate =
      "13/13 PASS",
    
    fixest_version =
      FIXEST_VERSION,
    
    horizons =
      "0:12",
    
    fitted_model_nobs_gate =
      "26/26 PASS",
    
    baseline_estimate_rows_passed =
      "26/26",
    
    dk_time_variable =
      "date",
    
    dk_lag_rule =
      "L_h = h + 1",
    
    dk_lag_rule_status =
      "ex-ante frozen specification; differs from legacy/default-lag PRE DK",
    
    dk_lags =
      paste(
        HORIZONS + 1L,
        collapse = ","
      ),
    
    dk_ssc_K_adj =
      "TRUE",
    
    dk_ssc_K_fixef =
      "full",
    
    dk_ssc_K_fixef_status =
      "ex-ante frozen choice; differs from fixest 0.14.0 default nonnested",
    
    dk_ssc_G_adj =
      "TRUE",
    
    dk_ssc_G_df =
      "min",
    
    dk_ssc_t_df =
      "min",
    
    dk_ssc_K_exact =
      "FALSE",
    
    dk_vcov_fix =
      "FALSE",
    
    dk_psd_rule =
      "min_eig >= -1e-8 * max_eig",
    
    dk_psd_relative_tolerance =
      format(
        PSD_REL_TOL,
        scientific = TRUE
      ),
    
    dk_psd_rows_passed =
      "26/26",
    
    nthreads =
      as.character(
        EFFECTIVE_FIXEST_NTHREADS
      ),
    
    recorded_warnings =
      as.character(
        nrow(condition_log)
      ),
    
    recorded_errors =
      "0",
    
    legacy_08d =
      "UNCHANGED",
    
    baseline_two_way_vcov_warning_audit =
      "OPEN / separate R2.9 task",
    
    manuscript =
      "UNCHANGED"
  )
  
  audit_core <- tibble::enframe(
    audit_entries,
    name = "audit_item",
    value = "value"
  )
  
  
  # ============================================================
  # 31. Deterministic outputs
  # ============================================================
  
  results_sha <-
    write_csv_deterministic(
      dk_results,
      OUT_RESULTS
    )
  
  sample_sha <-
    write_csv_deterministic(
      sample_check,
      OUT_SAMPLE
    )
  
  baseline_sha <-
    write_csv_deterministic(
      baseline_check,
      OUT_BASELINE
    )
  
  vcov_sha <-
    write_csv_deterministic(
      vcov_diagnostics,
      OUT_VCOV
    )
  
  conditions_sha <-
    write_csv_deterministic(
      condition_log,
      OUT_CONDITIONS
    )
  
  audit <- bind_rows(
    audit_core,
    tibble(
      audit_item = c(
        "dk_result_sha256",
        "sample_check_sha256",
        "baseline_check_sha256",
        "vcov_diagnostics_sha256",
        "condition_log_sha256"
      ),
      value = c(
        results_sha,
        sample_sha,
        baseline_sha,
        vcov_sha,
        conditions_sha
      )
    )
  )
  
  audit_sha <-
    write_csv_deterministic(
      audit,
      OUT_AUDIT
    )
  
  
  # ============================================================
  # 32. FINAL report
  # ============================================================
  
  cat(
    "\nDRISCOLL-KRAAY FINAL\n",
    "============================\n",
    "PRODUCER PATH SELF-CONSISTENCY | PASS\n",
    "PRODUCER SHA256 | ",
    PRODUCER_SHA256,
    "\n",
    "POST PANEL SHA256 | ",
    EXPECTED_POST_PANEL_SHA256,
    "\n",
    "SAMPLE CONTRACT SHA256 | ",
    EXPECTED_SAMPLE_CONTRACT_SHA256,
    "\n",
    "SAMPLE KEYS SHA256 | ",
    EXPECTED_SAMPLE_KEYS_SHA256,
    "\n",
    "CONTRACT ROW METADATA MATCH | 13/13 PASS\n",
    "FROZEN SAMPLE HASH MATCH | 13/13 PASS\n",
    "HORIZON EXACT-KEY MATCH | 13/13 PASS\n",
    "FITTED-MODEL NOBS MATCH | 26/26 PASS\n",
    "BASELINE POINT-ESTIMATE MATCH | 26/26 PASS\n",
    "DK TIME | date\n",
    "DK LAG RULE | h + 1\n",
    "DK LAGS | 1:13\n",
    "DK K.fixef | full\n",
    "DK SSC | K.adj=TRUE; K.fixef=full; G.adj=TRUE; G.df=min; t.df=min; K.exact=FALSE\n",
    "DK VCOV_FIX | FALSE\n",
    "PSD RULE | min_eig >= -1e-8 * max_eig\n",
    "PSD GATE | 26/26 PASS\n",
    "FIXEST | ",
    FIXEST_VERSION,
    "\n",
    "NTHREADS | ",
    EFFECTIVE_FIXEST_NTHREADS,
    "\n",
    "RECORDED WARNINGS | ",
    nrow(condition_log),
    "\n",
    "RECORDED ERRORS | 0\n",
    "DK RESULT SHA256 | ",
    results_sha,
    "\n",
    "SAMPLE CHECK SHA256 | ",
    sample_sha,
    "\n",
    "BASELINE CHECK SHA256 | ",
    baseline_sha,
    "\n",
    "VCOV DIAGNOSTICS SHA256 | ",
    vcov_sha,
    "\n",
    "CONDITION LOG SHA256 | ",
    conditions_sha,
    "\n",
    "AUDIT SHA256 | ",
    audit_sha,
    "\n",
    "LEGACY 08d | UNCHANGED\n",
    "BASELINE TWO-WAY VCOV WARNING AUDIT | separate / OPEN\n",
    "MANUSCRIPT | UNCHANGED\n",
    "STATUS | model_b_driscoll_kraay FINAL PASS - scientific review pending\n",
    sep = ""
  )
  
  cat(
    "\nKEY DK RESULTS\n",
    "==============\n",
    sep = ""
  )
  
  print(
    dk_results %>%
      select(
        model,
        horizon,
        term,
        estimate,
        dk_std_error,
        dk_p_value,
        dk_conf_low_95,
        dk_conf_high_95,
        dk_lag,
        n_obs
      ),
    n = Inf,
    width = 180
  )
  
  cat(
    "\nVCOV DIAGNOSTICS\n",
    "================\n",
    sep = ""
  )
  
  print(
    vcov_diagnostics,
    n = Inf,
    width = 200
  )
  
}