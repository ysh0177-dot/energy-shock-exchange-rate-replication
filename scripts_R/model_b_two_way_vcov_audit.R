# ============================================================
# model_b_two_way_vcov_audit.R
#
# Purpose
# -------
# Read-only provenance audit of the authoritative baseline
# Model B two-way clustered VCOV:
#
#     vcov = ~ iso3 + date_fe
#
# Scope
# -----
# This script audits ONLY the authoritative baseline Model B
# producer:
#
#     scripts_R/08_panel_lp_heterogeneity.R
#
# It does NOT modify:
#   - baseline script 08
#   - baseline results
#   - panel data
#   - model specification
#   - estimation sample
#   - sign convention
#   - standardization
#   - any R2.1 / R2.2 producer
#
# Model A is NOT estimated here.
# Its real producer is checked read-only only to establish scope:
#
#     scripts_R/07_panel_lp_baseline.R
#
# and its baseline VCOV is one-way:
#
#     vcov = ~ iso3
#
# Therefore Model A is not part of the two-way non-PD VCOV
# provenance audit conducted here.
#
# Questions answered
# ------------------
# 1. Are the exact R2_9_00 horizon samples reproduced?
#
# 2. Are all 52 saved baseline Model B inference rows
#    reproduced?
#       - coefficient
#       - standard error
#       - p-value
#       - 95% CI
#       - sample metadata
#
# 3. Which of the 26 Model B fits produces warning/message
#    conditions under the original two-way VCOV call?
#
# 4. Is the explicitly unregularized two-way VCOV non-PSD?
#
# 5. Does fixest vcov_fix=TRUE alter the VCOV?
#
# 6. Does the stored baseline VCOV equal the explicitly
#    vcov_fix=TRUE matrix?
#
# 7. How large is any regularization?
#
# Pre-write gate policy
# ---------------------
# ALL scientific/audit gates are evaluated BEFORE any output
# file is written.
#
# If a gate fails:
#   - relevant diagnostic rows are printed to the console;
#   - the script aborts;
#   - NO R2_9_03 output file is written.
#
# Thus *_pass / *_match / fixed_psd flags and status fields
# present in successfully written outputs are necessarily
# post-gate PASS values by construction.
#
# Modes
# -----
# MODEL_B_VCOV_AUDIT_MODE = "preflight"
#   - identity/schema/runtime/sample gates only
#   - NO model estimation
#   - NO output files
#
# MODEL_B_VCOV_AUDIT_MODE = "final"
#   - performs read-only audit
#   - writes deterministic outputs only after all gates PASS
#
# Default = preflight
# ============================================================


# ============================================================
# 0. Packages
# ============================================================

required_packages <- c(
  "readr",
  "dplyr",
  "lubridate",
  "tibble",
  "fixest",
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
    "Missing package(s): ",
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
  library(lubridate)
  library(tibble)
  library(fixest)
})


# ============================================================
# 1. Helpers
# ============================================================

stop_check <- function(
    condition,
    message
) {
  
  if (!isTRUE(condition)) {
    stop(
      message,
      call. = FALSE
    )
  }
}


print_gate_failure <- function(
    title,
    x
) {
  
  cat(
    "\n========================================\n",
    "model_b_two_way_vcov_audit GATE FAILURE\n",
    "========================================\n",
    sep = ""
  )
  
  cat(
    title,
    "\n",
    sep = ""
  )
  
  if (!is.null(x)) {
    
    if (
      inherits(
        x,
        "data.frame"
      )
    ) {
      
      print(
        x,
        n = Inf,
        width = Inf
      )
      
    } else {
      
      print(
        x
      )
    }
  }
  
  invisible(
    NULL
  )
}


read_bytes <- function(path) {
  
  stop_check(
    file.exists(path),
    paste0(
      "Missing file: ",
      path
    )
  )
  
  n <- file.size(path)
  
  stop_check(
    is.finite(n) &&
      n >= 0,
    paste0(
      "Invalid file size: ",
      path
    )
  )
  
  readBin(
    path,
    what = "raw",
    n = as.integer(n)
  )
}


sha256_file <- function(path) {
  
  tolower(
    digest::digest(
      read_bytes(path),
      algo = "sha256",
      serialize = FALSE
    )
  )
}


sha256_lines_lf <- function(lines) {
  
  stop_check(
    length(lines) > 0L,
    "Cannot hash an empty key sequence."
  )
  
  txt <- paste0(
    paste(
      lines,
      collapse = "\n"
    ),
    "\n"
  )
  
  tolower(
    digest::digest(
      charToRaw(
        enc2utf8(txt)
      ),
      algo = "sha256",
      serialize = FALSE
    )
  )
}


get_launch_context <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_args <- grep("^--file=", args, value = TRUE)

  stop_check(
    length(file_args) == 1L,
    "Run this script with Rscript."
  )

  script_path <- normalizePath(
    sub("^--file=", "", file_args),
    winslash = "/",
    mustWork = TRUE
  )

  stop_check(
    identical(basename(dirname(script_path)), "scripts_R") &&
      identical(basename(script_path), "model_b_two_way_vcov_audit.R"),
    "Launch scripts_R/model_b_two_way_vcov_audit.R with Rscript."
  )

  list(
    mode = "Rscript",
    file = script_path,
    root = dirname(dirname(script_path))
  )
}


write_csv_identity_safe <- function(
    x,
    path
) {
  
  dir.create(
    dirname(path),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  tmp <- tempfile(
    tmpdir = dirname(path),
    pattern = paste0(
      ".",
      basename(path),
      "_"
    ),
    fileext = ".tmp"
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
        "Existing output differs from deterministic candidate.\n",
        "Refusing overwrite.\n",
        "Path:      ",
        path,
        "\nExisting:  ",
        existing_sha,
        "\nCandidate: ",
        candidate_sha
      )
    )
    
    unlink(
      tmp
    )
    
    return(
      existing_sha
    )
  }
  
  moved <- file.rename(
    tmp,
    path
  )
  
  stop_check(
    isTRUE(
      moved
    ),
    paste0(
      "Could not promote temporary output: ",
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
      "Output SHA changed during promotion: ",
      path
    )
  )
  
  final_sha
}


formal_expr_text <- function(
    formal_list,
    name
) {
  
  stop_check(
    name %in%
      names(
        formal_list
      ),
    paste0(
      "Formal argument not found: ",
      name
    )
  )
  
  paste(
    deparse(
      formal_list[[name]],
      width.cutoff = 500L
    ),
    collapse = " "
  )
}


strip_ansi <- function(x) {
  
  gsub(
    "\033\\[[0-9;]*m",
    "",
    as.character(
      x
    ),
    perl = TRUE
  )
}


numeric_match <- function(
    x,
    y,
    tol
) {
  
  both_na <- (
    is.na(x) &
      is.na(y)
  )
  
  both_num <- (
    !is.na(x) &
      !is.na(y) &
      abs(
        x - y
      ) <= tol
  )
  
  both_na |
    both_num
}


matrix_max_abs <- function(x) {
  
  max(
    abs(
      as.numeric(
        x
      )
    ),
    na.rm = TRUE
  )
}


symmetrize <- function(x) {
  
  (
    x +
      t(x)
  ) / 2
}


eigen_values_sym <- function(x) {
  
  eigen(
    symmetrize(
      x
    ),
    symmetric = TRUE,
    only.values = TRUE
  )$values
}


# ============================================================
# 2. Launch / producer identity
# ============================================================

launch_context <- get_launch_context()

LAUNCH_MODE <- launch_context$mode


ROOT <- launch_context$root


SCRIPT_REL <- (
  "scripts_R/model_b_two_way_vcov_audit.R"
)


SCRIPT_PATH <- normalizePath(
  file.path(
    ROOT,
    SCRIPT_REL
  ),
  winslash = "/",
  mustWork = TRUE
)

stop_check(
  identical(launch_context$file, SCRIPT_PATH),
  paste0("Launch file does not match canonical producer: ", SCRIPT_PATH)
)

PRODUCER_SHA256 <- sha256_file(
  SCRIPT_PATH
)


RUN_MODE <- tolower(
  trimws(
    Sys.getenv(
      "MODEL_B_VCOV_AUDIT_MODE",
      unset = "preflight"
    )
  )
)


stop_check(
  RUN_MODE %in%
    c(
      "preflight",
      "final"
    ),
  paste0(
    "MODEL_B_VCOV_AUDIT_MODE must be 'preflight' or 'final'. ",
    "Observed: ",
    RUN_MODE
  )
)


cat(
  "\nmodel_b_two_way_vcov_audit LAUNCH / PRODUCER IDENTITY\n",
  "==================================\n",
  sep = ""
)

cat(
  "RUN MODE | ",
  RUN_MODE,
  "\n",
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
  ROOT,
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


# ============================================================
# 3. Frozen prerequisite identities
# ============================================================

BASELINE_SCRIPT_REL <- (
  "scripts_R/08_panel_lp_heterogeneity.R"
)

MODEL_A_SCRIPT_REL <- (
  "scripts_R/07_panel_lp_baseline.R"
)

PANEL_REL <- (
  "data/model_data/panel_monthly_main_20c.csv"
)

BASELINE_RESULT_REL <- (
  "results/tables/panel_lp_model_b_20c_irf_key_terms.csv"
)

R2_9_00_SCRIPT_REL <- (
  "scripts_R/model_b_sample_contract.R"
)

CONTRACT_REL <- (
  "results/tables/model_b_sample_contract.csv"
)

KEYS_REL <- (
  "results/tables/model_b_sample_keys.csv"
)

CONTRACT_AUDIT_REL <- (
  "results/tables/model_b_sample_contract_audit_pre_reference.csv"
)


EXPECTED_BASELINE_SCRIPT_SHA256 <- (
  "42b9f9f2c0e4562e03c0e101b26c5a44dea5747270cd4661443766ec8a10dde9"
)

EXPECTED_PANEL_SHA256 <- (
  "63e4f97da912ca67e3e44f2312c3c7372baf4c054fb209c8203af72455dde68e"
)

EXPECTED_BASELINE_RESULT_SHA256 <- (
  "8f3731f6ead63795f85e87503d14d70dfbe307fedba78d0a8c34153dcccd6a78"
)

EXPECTED_R2_9_00_SCRIPT_SHA256 <- (
  "0ec0fd8f6b1298d3a939a57c859ca3e7fe413aa7755bacfe82290f3e86190bff"
)

EXPECTED_CONTRACT_SHA256 <- (
  "986a4d0dd5b92734557956ef7e7fa834e80eadc3dc8b0e28e4fe3be4933afad6"
)

EXPECTED_KEYS_SHA256 <- (
  "40931d24be9d2001b7aa48b389482c21d3676755cbf53c797fd00dd7234bcc17"
)

EXPECTED_CONTRACT_AUDIT_SHA256 <- (
  "f8d041c3b2f24287376e894938b5382f5bcb2a39683ca309f685e85d9af0972d"
)


BASELINE_SCRIPT <- file.path(
  ROOT,
  BASELINE_SCRIPT_REL
)

MODEL_A_SCRIPT <- file.path(
  ROOT,
  MODEL_A_SCRIPT_REL
)

PANEL_FILE <- file.path(
  ROOT,
  PANEL_REL
)

BASELINE_RESULT_FILE <- file.path(
  ROOT,
  BASELINE_RESULT_REL
)

R2_9_00_SCRIPT <- file.path(
  ROOT,
  R2_9_00_SCRIPT_REL
)

CONTRACT_FILE <- file.path(
  ROOT,
  CONTRACT_REL
)

KEYS_FILE <- file.path(
  ROOT,
  KEYS_REL
)

CONTRACT_AUDIT_FILE <- file.path(
  ROOT,
  CONTRACT_AUDIT_REL
)


identity_gates <- list(
  
  baseline_script = c(
    path = BASELINE_SCRIPT,
    expected = EXPECTED_BASELINE_SCRIPT_SHA256
  ),
  
  post_panel = c(
    path = PANEL_FILE,
    expected = EXPECTED_PANEL_SHA256
  ),
  
  baseline_result = c(
    path = BASELINE_RESULT_FILE,
    expected = EXPECTED_BASELINE_RESULT_SHA256
  ),
  
  r2_9_00_script = c(
    path = R2_9_00_SCRIPT,
    expected = EXPECTED_R2_9_00_SCRIPT_SHA256
  ),
  
  sample_contract = c(
    path = CONTRACT_FILE,
    expected = EXPECTED_CONTRACT_SHA256
  ),
  
  sample_keys = c(
    path = KEYS_FILE,
    expected = EXPECTED_KEYS_SHA256
  ),
  
  sample_contract_audit = c(
    path = CONTRACT_AUDIT_FILE,
    expected = EXPECTED_CONTRACT_AUDIT_SHA256
  )
)


cat(
  "\nmodel_b_two_way_vcov_audit IDENTITY GATES\n",
  "======================\n",
  sep = ""
)


for (nm in names(
  identity_gates
)) {
  
  item <- identity_gates[[nm]]
  
  stop_check(
    file.exists(
      item[["path"]]
    ),
    paste0(
      "Missing prerequisite: ",
      item[["path"]]
    )
  )
  
  observed <- sha256_file(
    item[["path"]]
  )
  
  stop_check(
    identical(
      observed,
      item[["expected"]]
    ),
    paste0(
      nm,
      " SHA256 mismatch.\n",
      "Expected: ",
      item[["expected"]],
      "\nObserved: ",
      observed
    )
  )
  
  cat(
    "PASS | ",
    nm,
    " | ",
    observed,
    "\n",
    sep = ""
  )
}


# ============================================================
# 4. Read-only Model A scope check
#
# No Model A fit is estimated.
# This check exists solely to support the scope statement
# written to the final audit.
# ============================================================

MODEL_A_EXISTS <- file.exists(
  MODEL_A_SCRIPT
)


stop_check(
  MODEL_A_EXISTS,
  paste0(
    "Expected Model A producer not found: ",
    MODEL_A_SCRIPT_REL
  )
)


model_a_lines <- readLines(
  MODEL_A_SCRIPT,
  warn = FALSE,
  encoding = "UTF-8"
)


model_a_vcov_lines <- grep(
  "vcov\\s*=",
  model_a_lines,
  value = TRUE,
  perl = TRUE
)


MODEL_A_ONE_WAY_ISO3_DETECTED <- any(
  grepl(
    "vcov\\s*=\\s*~\\s*iso3\\b",
    model_a_vcov_lines,
    perl = TRUE
  ) &
    !grepl(
      "\\+",
      model_a_vcov_lines,
      perl = TRUE
    )
)


stop_check(
  MODEL_A_ONE_WAY_ISO3_DETECTED,
  paste0(
    "Could not verify one-way vcov = ~ iso3 in ",
    MODEL_A_SCRIPT_REL
  )
)


MODEL_A_SCRIPT_SHA256 <- sha256_file(
  MODEL_A_SCRIPT
)


cat(
  "\nMODEL A SCOPE CHECK\n",
  "===================\n",
  sep = ""
)

cat(
  "MODEL A PRODUCER | ",
  MODEL_A_SCRIPT_REL,
  "\n",
  sep = ""
)

cat(
  "MODEL A PRODUCER EXISTS | TRUE\n"
)

cat(
  "MODEL A PRODUCER SHA256 | ",
  MODEL_A_SCRIPT_SHA256,
  "\n",
  sep = ""
)

cat(
  "MODEL A ONE-WAY VCOV ~ iso3 | VERIFIED\n"
)

cat(
  "MODEL A ESTIMATION | NOT RUN\n"
)


# ============================================================
# 5. Package / runtime implementation
# ============================================================

EXPECTED_FIXEST_VERSION <- "0.14.0"


FIXEST_VERSION <- as.character(
  packageVersion(
    "fixest"
  )
)


stop_check(
  identical(
    FIXEST_VERSION,
    EXPECTED_FIXEST_VERSION
  ),
  paste0(
    "fixest version mismatch. Expected ",
    EXPECTED_FIXEST_VERSION,
    "; observed ",
    FIXEST_VERSION
  )
)


VCOV_FIXEST_METHOD <- utils::getS3method(
  "vcov",
  "fixest",
  optional = TRUE
)


SUMMARY_FIXEST_METHOD <- utils::getS3method(
  "summary",
  "fixest",
  optional = TRUE
)


stop_check(
  !is.null(
    VCOV_FIXEST_METHOD
  ),
  "Could not locate vcov.fixest."
)


stop_check(
  !is.null(
    SUMMARY_FIXEST_METHOD
  ),
  "Could not locate summary.fixest."
)


VCOV_FORMALS <- formals(
  VCOV_FIXEST_METHOD
)

SUMMARY_FORMALS <- formals(
  SUMMARY_FIXEST_METHOD
)

SSC_FORMALS <- formals(
  fixest::ssc
)


stop_check(
  "vcov_fix" %in%
    names(
      VCOV_FORMALS
    ),
  "vcov.fixest does not expose vcov_fix."
)


stop_check(
  "vcov_fix" %in%
    names(
      SUMMARY_FORMALS
    ),
  "summary.fixest does not expose vcov_fix."
)


VCOV_FIX_DEFAULT_TEXT <- formal_expr_text(
  VCOV_FORMALS,
  "vcov_fix"
)

SUMMARY_VCOV_FIX_DEFAULT_TEXT <- formal_expr_text(
  SUMMARY_FORMALS,
  "vcov_fix"
)


VCOV_FIX_RUNTIME_DEFAULT <- eval(
  VCOV_FORMALS[[
    "vcov_fix"
  ]],
  envir = environment(
    VCOV_FIXEST_METHOD
  )
)


SUMMARY_VCOV_FIX_RUNTIME_DEFAULT <- eval(
  SUMMARY_FORMALS[[
    "vcov_fix"
  ]],
  envir = environment(
    SUMMARY_FIXEST_METHOD
  )
)


stop_check(
  identical(
    VCOV_FIX_RUNTIME_DEFAULT,
    TRUE
  ),
  paste0(
    "vcov.fixest runtime vcov_fix default is not TRUE. ",
    "Observed formal: ",
    VCOV_FIX_DEFAULT_TEXT
  )
)


stop_check(
  identical(
    SUMMARY_VCOV_FIX_RUNTIME_DEFAULT,
    TRUE
  ),
  paste0(
    "summary.fixest runtime vcov_fix default is not TRUE. ",
    "Observed formal: ",
    SUMMARY_VCOV_FIX_DEFAULT_TEXT
  )
)


SSC_K_ADJ <- formal_expr_text(
  SSC_FORMALS,
  "K.adj"
)

SSC_K_FIXEF <- formal_expr_text(
  SSC_FORMALS,
  "K.fixef"
)

SSC_K_EXACT <- formal_expr_text(
  SSC_FORMALS,
  "K.exact"
)

SSC_G_ADJ <- formal_expr_text(
  SSC_FORMALS,
  "G.adj"
)

SSC_G_DF <- formal_expr_text(
  SSC_FORMALS,
  "G.df"
)

SSC_T_DF <- formal_expr_text(
  SSC_FORMALS,
  "t.df"
)


cat(
  "\nRUNTIME VCOV / SSC DEFAULTS\n",
  "===========================\n",
  sep = ""
)

cat(
  "fixest | ",
  FIXEST_VERSION,
  "\n",
  sep = ""
)

cat(
  "vcov.fixest vcov_fix | ",
  VCOV_FIX_DEFAULT_TEXT,
  "\n",
  sep = ""
)

cat(
  "summary.fixest vcov_fix | ",
  SUMMARY_VCOV_FIX_DEFAULT_TEXT,
  "\n",
  sep = ""
)

cat(
  "ssc K.adj | ",
  SSC_K_ADJ,
  "\n",
  sep = ""
)

cat(
  "ssc K.fixef | ",
  SSC_K_FIXEF,
  "\n",
  sep = ""
)

cat(
  "ssc K.exact | ",
  SSC_K_EXACT,
  "\n",
  sep = ""
)

cat(
  "ssc G.adj | ",
  SSC_G_ADJ,
  "\n",
  sep = ""
)

cat(
  "ssc G.df | ",
  SSC_G_DF,
  "\n",
  sep = ""
)

cat(
  "ssc t.df | ",
  SSC_T_DF,
  "\n",
  sep = ""
)


# ============================================================
# 6. Read frozen contract / baseline results
# ============================================================

contract <- readr::read_csv(
  CONTRACT_FILE,
  show_col_types = FALSE,
  progress = FALSE
)


contract_keys <- readr::read_csv(
  KEYS_FILE,
  show_col_types = FALSE,
  progress = FALSE
)


baseline_results <- readr::read_csv(
  BASELINE_RESULT_FILE,
  show_col_types = FALSE,
  progress = FALSE
)


HORIZONS <- 0:12


# Frozen comparison tolerances.
ESTIMATE_TOL <- 1e-12

SE_TOL <- 1e-12

P_CI_TOL <- 1e-10


required_contract_cols <- c(
  "horizon",
  "n_obs",
  "n_countries",
  "n_months",
  "first_date",
  "last_date",
  "sample_key_sha256"
)


required_key_cols <- c(
  "horizon",
  "iso3",
  "date",
  "sample_key"
)


required_baseline_cols <- c(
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


stop_check(
  all(
    required_contract_cols %in%
      names(
        contract
      )
  ),
  "R2_9_00 contract schema is incomplete."
)


stop_check(
  all(
    required_key_cols %in%
      names(
        contract_keys
      )
  ),
  "R2_9_00 sample-key schema is incomplete."
)


stop_check(
  all(
    required_baseline_cols %in%
      names(
        baseline_results
      )
  ),
  "Authoritative baseline result schema is incomplete."
)


stop_check(
  nrow(
    baseline_results
  ) == 52L,
  paste0(
    "Expected 52 authoritative baseline rows. Observed: ",
    nrow(
      baseline_results
    )
  )
)


stop_check(
  identical(
    sort(
      unique(
        as.integer(
          baseline_results$horizon
        )
      )
    ),
    as.integer(
      HORIZONS
    )
  ),
  "Baseline result horizons are not exactly 0:12."
)


EXPECTED_MODEL_B1 <- (
  "Model_B1_oil_supply_x_energy_exposure_20c"
)


EXPECTED_MODEL_B2 <- (
  "Model_B2_oil_supply_x_energy_exposure_x_GPT_20c"
)


stop_check(
  setequal(
    unique(
      baseline_results$model
    ),
    c(
      EXPECTED_MODEL_B1,
      EXPECTED_MODEL_B2
    )
  ),
  "Unexpected model names in authoritative baseline result."
)


EXPECTED_B1_TERMS <- c(
  "oil_supply_z_x_exposure_lag1y_z"
)


EXPECTED_B2_TERMS <- c(
  "oil_supply_z_x_exposure_lag1y_z",
  "exposure_lag1y_z_x_gpt_z",
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z"
)


for (h in HORIZONS) {
  
  b1_terms_h <- baseline_results %>%
    filter(
      model == EXPECTED_MODEL_B1,
      horizon == h
    ) %>%
    pull(
      term
    )
  
  
  b2_terms_h <- baseline_results %>%
    filter(
      model == EXPECTED_MODEL_B2,
      horizon == h
    ) %>%
    pull(
      term
    )
  
  
  stop_check(
    setequal(
      b1_terms_h,
      EXPECTED_B1_TERMS
    ),
    paste0(
      "Unexpected B1 baseline term set at h=",
      h
    )
  )
  
  
  stop_check(
    setequal(
      b2_terms_h,
      EXPECTED_B2_TERMS
    ),
    paste0(
      "Unexpected B2 baseline term set at h=",
      h
    )
  )
}


cat(
  "\nBASELINE RESULT GRID\n",
  "====================\n",
  sep = ""
)


print(
  baseline_results %>%
    count(
      model,
      horizon,
      name = "n_rows"
    ),
  n = Inf
)


# ============================================================
# 7. Read authoritative POST panel
# ============================================================

panel <- readr::read_csv(
  PANEL_FILE,
  show_col_types = FALSE,
  progress = FALSE
) %>%
  mutate(
    date = as.Date(
      date
    ),
    
    iso3 = as.factor(
      iso3
    ),
    
    model_ready_main = as.integer(
      model_ready_main
    ),
    
    date_fe =
      lubridate::year(
        date
      ) * 100L +
      lubridate::month(
        date
      )
  )


required_vars <- c(
  "date",
  "date_fe",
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


missing_required_vars <- setdiff(
  required_vars,
  names(
    panel
  )
)


stop_check(
  length(
    missing_required_vars
  ) == 0L,
  paste0(
    "Required panel variable(s) missing: ",
    paste(
      missing_required_vars,
      collapse = ", "
    )
  )
)


duplicate_keys <- panel %>%
  count(
    iso3,
    date,
    name = "n"
  ) %>%
  filter(
    n != 1L
  )


stop_check(
  nrow(
    duplicate_keys
  ) == 0L,
  "POST panel contains duplicate iso3-date keys."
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
    "Expected 5,520 main-sample rows. Observed: ",
    nrow(
      main_sample
    )
  )
)


stop_check(
  n_distinct(
    main_sample$iso3
  ) == 20L,
  "Expected exactly 20 countries."
)


# ============================================================
# 8. Exact Model-B horizon samples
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
          n = h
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
      !is.na(lp_response),
      !is.na(ln_exr_lag1),
      !is.na(oil_supply_shock_z),
      !is.na(gpt_z),
      !is.na(energy_exposure_lag1y_z),
      !is.na(oil_supply_z_x_exposure_lag1y_z),
      !is.na(exposure_lag1y_z_x_gpt_z),
      !is.na(oil_supply_z_x_exposure_lag1y_z_x_gpt_z),
      !is.na(dln_exr_lag1),
      !is.na(dln_exr_lag2)
    ) %>%
    arrange(
      iso3,
      date
    )
}


validate_horizon_sample <- function(
    lp_data,
    h
) {
  
  expected <- contract %>%
    filter(
      horizon == h
    )
  
  
  stop_check(
    nrow(
      expected
    ) == 1L,
    paste0(
      "Contract row is not unique for h=",
      h
    )
  )
  
  
  actual_keys <- paste0(
    as.character(
      lp_data$iso3
    ),
    "|",
    format(
      lp_data$date,
      "%Y-%m"
    )
  )
  
  
  actual_sha <- sha256_lines_lf(
    actual_keys
  )
  
  
  expected_keys <- contract_keys %>%
    filter(
      horizon == h
    ) %>%
    arrange(
      iso3,
      date
    ) %>%
    pull(
      sample_key
    )
  
  
  stop_check(
    nrow(
      lp_data
    ) ==
      as.integer(
        expected$n_obs[[1]]
      ),
    paste0(
      "n_obs mismatch at h=",
      h
    )
  )
  
  
  stop_check(
    n_distinct(
      lp_data$iso3
    ) ==
      as.integer(
        expected$n_countries[[1]]
      ),
    paste0(
      "n_countries mismatch at h=",
      h
    )
  )
  
  
  stop_check(
    n_distinct(
      lp_data$date_fe
    ) ==
      as.integer(
        expected$n_months[[1]]
      ),
    paste0(
      "n_months mismatch at h=",
      h
    )
  )
  
  
  stop_check(
    identical(
      actual_sha,
      expected$sample_key_sha256[[1]]
    ),
    paste0(
      "Sample-key SHA mismatch at h=",
      h
    )
  )
  
  
  stop_check(
    identical(
      actual_keys,
      expected_keys
    ),
    paste0(
      "Exact sample-key sequence mismatch at h=",
      h
    )
  )
  
  
  tibble(
    
    horizon =
      as.integer(
        h
      ),
    
    n_obs =
      nrow(
        lp_data
      ),
    
    n_countries =
      n_distinct(
        lp_data$iso3
      ),
    
    n_months =
      n_distinct(
        lp_data$date_fe
      ),
    
    first_date =
      min(
        lp_data$date
      ),
    
    last_date =
      max(
        lp_data$date
      ),
    
    sample_key_sha256 =
      actual_sha,
    
    exact_sample_match =
      TRUE
  )
}


lp_data_by_h <- lapply(
  HORIZONS,
  function(h) {
    
    make_lp_data(
      main_sample,
      h
    )
  }
)


names(
  lp_data_by_h
) <- as.character(
  HORIZONS
)


sample_checks <- bind_rows(
  lapply(
    HORIZONS,
    function(h) {
      
      validate_horizon_sample(
        lp_data_by_h[[
          as.character(
            h
          )
        ]],
        h
      )
    }
  )
)


stop_check(
  nrow(
    sample_checks
  ) == 13L &&
    all(
      sample_checks$exact_sample_match
    ),
  "Not all 13 exact-sample gates passed."
)


cat(
  "\nEXACT HORIZON SAMPLE GATES\n",
  "==========================\n",
  sep = ""
)


print(
  sample_checks,
  n = Inf
)


# ============================================================
# 9. Frozen baseline formulas
# ============================================================

FML_B1 <- as.formula(
  paste0(
    "lp_response ~ ",
    "oil_supply_z_x_exposure_lag1y_z + ",
    "energy_exposure_lag1y_z + ",
    "dln_exr_lag1 + dln_exr_lag2 | ",
    "iso3 + date_fe"
  )
)


FML_B2 <- as.formula(
  paste0(
    "lp_response ~ ",
    "oil_supply_z_x_exposure_lag1y_z + ",
    "exposure_lag1y_z_x_gpt_z + ",
    "oil_supply_z_x_exposure_lag1y_z_x_gpt_z + ",
    "energy_exposure_lag1y_z + ",
    "dln_exr_lag1 + dln_exr_lag2 | ",
    "iso3 + date_fe"
  )
)


model_specs <- list(
  
  list(
    model =
      EXPECTED_MODEL_B1,
    
    formula =
      FML_B1
  ),
  
  list(
    model =
      EXPECTED_MODEL_B2,
    
    formula =
      FML_B2
  )
)


# ============================================================
# 10. Preflight closeout
# ============================================================

if (identical(
  RUN_MODE,
  "preflight"
)) {
  
  cat(
    "\nmodel_b_two_way_vcov_audit BASELINE VCOV AUDIT PREFLIGHT\n",
    "======================================\n",
    sep = ""
  )
  
  cat(
    "BASELINE SCRIPT | PASS\n"
  )
  
  cat(
    "BASELINE RESULT | 52 ROWS / PASS\n"
  )
  
  cat(
    "BASELINE VCOV | ~ iso3 + date_fe\n"
  )
  
  cat(
    "FIXEST VERSION | ",
    FIXEST_VERSION,
    "\n",
    sep = ""
  )
  
  cat(
    "VCOV_FIX RUNTIME DEFAULT | TRUE\n"
  )
  
  cat(
    "R2_9_00 EXACT SAMPLE | 13/13 PASS\n"
  )
  
  cat(
    "MODELS TO AUDIT | 26\n"
  )
  
  cat(
    "BASELINE RESULT ROWS TO REPRODUCE | 52\n"
  )
  
  cat(
    "ESTIMATE TOLERANCE | 1e-12\n"
  )
  
  cat(
    "SE TOLERANCE | 1e-12\n"
  )
  
  cat(
    "P/CI TOLERANCE | 1e-10\n"
  )
  
  cat(
    "MODEL A PRODUCER | ",
    MODEL_A_SCRIPT_REL,
    "\n",
    sep = ""
  )
  
  cat(
    "MODEL A VCOV | ~ iso3 / ONE-WAY / OUT OF SCOPE\n"
  )
  
  cat(
    "MODEL A ESTIMATION | NOT RUN\n"
  )
  
  cat(
    "MODEL B ESTIMATION | NOT RUN\n"
  )
  
  cat(
    "OUTPUT FILES | NOT WRITTEN\n"
  )
  
  cat(
    "MANUSCRIPT | UNCHANGED\n"
  )
  
  cat(
    "STATUS | model_b_two_way_vcov_audit PREFLIGHT PASS\n"
  )
  
  
} else {
  
  
  # ============================================================
  # 11. FINAL MODE: condition provenance
  # ============================================================
  
  condition_records <- list()
  
  
  record_condition <- function(
    scope,
    severity,
    stage,
    model_name,
    h,
    message
  ) {
    
    condition_records[[
      length(
        condition_records
      ) + 1L
    ]] <<- tibble(
      
      scope =
        as.character(
          scope
        ),
      
      severity =
        as.character(
          severity
        ),
      
      stage =
        as.character(
          stage
        ),
      
      model =
        as.character(
          model_name
        ),
      
      horizon =
        as.integer(
          h
        ),
      
      message =
        strip_ansi(
          conditionMessage(
            message
          )
        )
    )
    
    invisible(
      NULL
    )
  }
  
  
  capture_conditions <- function(
    expr,
    scope,
    stage,
    model_name,
    h,
    allow_error = FALSE
  ) {
    
    tryCatch(
      
      withCallingHandlers(
        
        expr,
        
        warning = function(w) {
          
          record_condition(
            scope =
              scope,
            
            severity =
              "warning",
            
            stage =
              stage,
            
            model_name =
              model_name,
            
            h =
              h,
            
            message =
              w
          )
          
          invokeRestart(
            "muffleWarning"
          )
        },
        
        message = function(m) {
          
          record_condition(
            scope =
              scope,
            
            severity =
              "message",
            
            stage =
              stage,
            
            model_name =
              model_name,
            
            h =
              h,
            
            message =
              m
          )
          
          invokeRestart(
            "muffleMessage"
          )
        }
      ),
      
      error = function(e) {
        
        record_condition(
          scope =
            scope,
          
          severity =
            if (
              isTRUE(
                allow_error
              )
            ) {
              "handled_error"
            } else {
              "error"
            },
          
          stage =
            stage,
          
          model_name =
            model_name,
          
          h =
            h,
          
          message =
            e
        )
        
        if (
          isTRUE(
            allow_error
          )
        ) {
          
          return(
            NULL
          )
        }
        
        
        print_gate_failure(
          title =
            paste0(
              "Unhandled condition during ",
              stage,
              ": ",
              model_name,
              ", h=",
              h
            ),
          
          x =
            tibble(
              scope =
                scope,
              
              stage =
                stage,
              
              model =
                model_name,
              
              horizon =
                h,
              
              message =
                conditionMessage(
                  e
                )
            )
        )
        
        
        stop(
          e
        )
      }
    )
  }
  
  
  # ============================================================
  # 12. Inference extraction matching baseline implementation
  # ============================================================
  
  extract_inference <- function(
    mod,
    model_name,
    h,
    lp_data
  ) {
    
    est <- capture_conditions(
      
      coef(
        mod
      ),
      
      scope =
        "baseline_reproduction",
      
      stage =
        "coef_extract",
      
      model_name =
        model_name,
      
      h =
        h
    )
    
    
    se_vec <- capture_conditions(
      
      se(
        mod
      ),
      
      scope =
        "baseline_reproduction",
      
      stage =
        "se_extract",
      
      model_name =
        model_name,
      
      h =
        h
    )
    
    
    p_vec <- capture_conditions(
      
      pvalue(
        mod
      ),
      
      scope =
        "baseline_reproduction",
      
      stage =
        "pvalue_extract",
      
      model_name =
        model_name,
      
      h =
        h
    )
    
    
    ci_obj <- capture_conditions(
      
      stats::confint(
        mod,
        level = 0.95
      ),
      
      scope =
        "baseline_reproduction",
      
      stage =
        "confint_original",
      
      model_name =
        model_name,
      
      h =
        h,
      
      allow_error =
        TRUE
    )
    
    
    term_names <- names(
      est
    )
    
    
    if (
      is.null(
        ci_obj
      )
    ) {
      
      z <- stats::qnorm(
        0.975
      )
      
      
      ci_low <- as.numeric(
        est -
          z * se_vec
      )
      
      
      ci_high <- as.numeric(
        est +
          z * se_vec
      )
      
      
      names(
        ci_low
      ) <- term_names
      
      
      names(
        ci_high
      ) <- term_names
      
      
      ci_source <- (
        "normal_fallback_after_confint_error"
      )
      
    } else {
      
      
      ci_mat <- as.matrix(
        ci_obj
      )
      
      
      stop_check(
        !is.null(
          rownames(
            ci_mat
          )
        ),
        paste0(
          "confint() returned no coefficient row names for ",
          model_name,
          ", h=",
          h
        )
      )
      
      
      ci_idx <- match(
        term_names,
        rownames(
          ci_mat
        )
      )
      
      
      stop_check(
        !anyNA(
          ci_idx
        ),
        paste0(
          "Could not align confint rows for ",
          model_name,
          ", h=",
          h
        )
      )
      
      
      ci_low <- ci_mat[
        ci_idx,
        1
      ]
      
      
      ci_high <- ci_mat[
        ci_idx,
        2
      ]
      
      
      names(
        ci_low
      ) <- term_names
      
      
      names(
        ci_high
      ) <- term_names
      
      
      ci_source <- (
        "fixest_confint"
      )
    }
    
    
    tibble(
      
      model =
        model_name,
      
      horizon =
        as.integer(
          h
        ),
      
      term =
        term_names,
      
      estimate_reproduced =
        as.numeric(
          est
        ),
      
      std_error_reproduced =
        as.numeric(
          se_vec[
            term_names
          ]
        ),
      
      conf_low_95_reproduced =
        as.numeric(
          ci_low[
            term_names
          ]
        ),
      
      conf_high_95_reproduced =
        as.numeric(
          ci_high[
            term_names
          ]
        ),
      
      p_value_reproduced =
        as.numeric(
          p_vec[
            term_names
          ]
        ),
      
      n_obs_reproduced =
        as.integer(
          nobs(
            mod
          )
        ),
      
      n_countries_reproduced =
        as.integer(
          n_distinct(
            lp_data$iso3
          )
        ),
      
      n_months_reproduced =
        as.integer(
          n_distinct(
            lp_data$date_fe
          )
        ),
      
      first_date_reproduced =
        min(
          lp_data$date
        ),
      
      last_date_reproduced =
        max(
          lp_data$date
        ),
      
      ci_source =
        ci_source
    )
  }
  
  
  # ============================================================
  # 13. Original baseline fits + raw/fixed VCOV diagnostics
  # ============================================================
  
  reproduced_inference_list <- list()
  
  vcov_diagnostics_list <- list()
  
  term_vcov_list <- list()
  
  
  for (h in HORIZONS) {
    
    lp_data <- lp_data_by_h[[
      as.character(
        h
      )
    ]]
    
    
    for (spec in model_specs) {
      
      model_name <- spec$model
      
      formula_obj <- spec$formula
      
      
      # --------------------------------------------------------
      # 13.1 Original authoritative baseline implementation
      # --------------------------------------------------------
      
      mod <- capture_conditions(
        
        feols(
          formula_obj,
          data = lp_data,
          vcov = ~ iso3 + date_fe
        ),
        
        scope =
          "baseline_reproduction",
        
        stage =
          "feols_original_two_way_vcov",
        
        model_name =
          model_name,
        
        h =
          h
      )
      
      
      if (
        as.integer(
          nobs(
            mod
          )
        ) !=
        nrow(
          lp_data
        )
      ) {
        
        print_gate_failure(
          
          title =
            paste0(
              "Original baseline fit changed frozen support: ",
              model_name,
              ", h=",
              h
            ),
          
          x =
            tibble(
              model =
                model_name,
              
              horizon =
                h,
              
              expected_n_obs =
                nrow(
                  lp_data
                ),
              
              actual_n_obs =
                as.integer(
                  nobs(
                    mod
                  )
                )
            )
        )
        
        
        stop(
          "Baseline fit support gate failed.",
          call. = FALSE
        )
      }
      
      
      # --------------------------------------------------------
      # 13.2 Reproduce coefficient / SE / CI / p-value
      # --------------------------------------------------------
      
      reproduced_inference_list[[
        length(
          reproduced_inference_list
        ) + 1L
      ]] <- extract_inference(
        mod =
          mod,
        
        model_name =
          model_name,
        
        h =
          h,
        
        lp_data =
          lp_data
      )
      
      
      # --------------------------------------------------------
      # 13.3 Stored baseline VCOV
      # --------------------------------------------------------
      
      V_stored <- capture_conditions(
        
        stats::vcov(
          mod
        ),
        
        scope =
          "diagnostic",
        
        stage =
          "vcov_stored",
        
        model_name =
          model_name,
        
        h =
          h
      )
      
      
      # --------------------------------------------------------
      # 13.4 Explicit raw / unfixed two-way VCOV
      # --------------------------------------------------------
      
      V_raw <- capture_conditions(
        
        stats::vcov(
          mod,
          vcov = ~ iso3 + date_fe,
          vcov_fix = FALSE
        ),
        
        scope =
          "diagnostic",
        
        stage =
          "vcov_raw_vcov_fix_false",
        
        model_name =
          model_name,
        
        h =
          h
      )
      
      
      # --------------------------------------------------------
      # 13.5 Explicit fixed two-way VCOV
      # --------------------------------------------------------
      
      V_fixed <- capture_conditions(
        
        stats::vcov(
          mod,
          vcov = ~ iso3 + date_fe,
          vcov_fix = TRUE
        ),
        
        scope =
          "diagnostic",
        
        stage =
          "vcov_fixed_vcov_fix_true",
        
        model_name =
          model_name,
        
        h =
          h
      )
      
      
      V_stored <- as.matrix(
        V_stored
      )
      
      
      V_raw <- as.matrix(
        V_raw
      )
      
      
      V_fixed <- as.matrix(
        V_fixed
      )
      
      
      stop_check(
        identical(
          dim(
            V_stored
          ),
          dim(
            V_raw
          )
        ) &&
          identical(
            dim(
              V_raw
            ),
            dim(
              V_fixed
            )
          ),
        paste0(
          "VCOV dimension mismatch: ",
          model_name,
          ", h=",
          h
        )
      )
      
      
      stop_check(
        identical(
          rownames(
            V_stored
          ),
          rownames(
            V_raw
          )
        ) &&
          identical(
            rownames(
              V_raw
            ),
            rownames(
              V_fixed
            )
          ),
        paste0(
          "VCOV coefficient-name mismatch: ",
          model_name,
          ", h=",
          h
        )
      )
      
      
      # --------------------------------------------------------
      # 13.6 Eigen diagnostics
      # --------------------------------------------------------
      
      eig_raw <- eigen_values_sym(
        V_raw
      )
      
      
      eig_fixed <- eigen_values_sym(
        V_fixed
      )
      
      
      eig_stored <- eigen_values_sym(
        V_stored
      )
      
      
      raw_eig_scale <- max(
        abs(
          eig_raw
        )
      )
      
      
      fixed_eig_scale <- max(
        abs(
          eig_fixed
        )
      )
      
      
      raw_eig_tol <- (
        64 *
          .Machine$double.eps *
          max(
            1,
            raw_eig_scale
          )
      )
      
      
      fixed_eig_tol <- (
        64 *
          .Machine$double.eps *
          max(
            1,
            fixed_eig_scale
          )
      )
      
      
      raw_min_eig <- min(
        eig_raw
      )
      
      
      raw_max_eig <- max(
        eig_raw
      )
      
      
      fixed_min_eig <- min(
        eig_fixed
      )
      
      
      fixed_max_eig <- max(
        eig_fixed
      )
      
      
      stored_min_eig <- min(
        eig_stored
      )
      
      
      raw_non_pd <- (
        raw_min_eig <
          -raw_eig_tol
      )
      
      
      fixed_psd <- (
        fixed_min_eig >=
          -fixed_eig_tol
      )
      
      
      raw_near_singular <- (
        min(
          abs(
            eig_raw
          )
        ) <=
          raw_eig_tol
      )
      
      
      # --------------------------------------------------------
      # 13.7 Correction magnitude
      # --------------------------------------------------------
      
      correction_matrix <- (
        V_fixed -
          V_raw
      )
      
      
      stored_vs_fixed_matrix <- (
        V_stored -
          V_fixed
      )
      
      
      correction_max_abs <- matrix_max_abs(
        correction_matrix
      )
      
      
      raw_matrix_scale <- matrix_max_abs(
        V_raw
      )
      
      
      correction_relative <- (
        correction_max_abs /
          max(
            raw_matrix_scale,
            .Machine$double.xmin
          )
      )
      
      
      matrix_identity_tol <- (
        64 *
          .Machine$double.eps *
          max(
            1,
            raw_matrix_scale,
            matrix_max_abs(
              V_fixed
            )
          )
      )
      
      
      correction_applied <- (
        correction_max_abs >
          matrix_identity_tol
      )
      
      
      stored_vs_fixed_max_abs <- matrix_max_abs(
        stored_vs_fixed_matrix
      )
      
      
      stored_matches_fixed <- (
        stored_vs_fixed_max_abs <=
          matrix_identity_tol
      )
      
      
      # --------------------------------------------------------
      # 13.8 Pre-write gate: fixed VCOV must be PSD
      # --------------------------------------------------------
      
      if (!isTRUE(
        fixed_psd
      )) {
        
        print_gate_failure(
          
          title =
            paste0(
              "Explicit vcov_fix=TRUE matrix remains non-PSD: ",
              model_name,
              ", h=",
              h
            ),
          
          x =
            tibble(
              model =
                model_name,
              
              horizon =
                h,
              
              raw_min_eigenvalue =
                raw_min_eig,
              
              raw_eigen_tolerance =
                raw_eig_tol,
              
              fixed_min_eigenvalue =
                fixed_min_eig,
              
              fixed_eigen_tolerance =
                fixed_eig_tol,
              
              correction_applied =
                correction_applied,
              
              correction_max_abs =
                correction_max_abs,
              
              correction_relative_to_raw_max =
                correction_relative
            )
        )
        
        
        stop(
          "Fixed-VCOV PSD gate failed.",
          call. = FALSE
        )
      }
      
      
      # --------------------------------------------------------
      # 13.9 Pre-write gate:
      #      stored baseline VCOV must equal explicit fixed VCOV
      # --------------------------------------------------------
      
      if (!isTRUE(
        stored_matches_fixed
      )) {
        
        print_gate_failure(
          
          title =
            paste0(
              "Stored baseline VCOV does not match explicit ",
              "vcov_fix=TRUE matrix: ",
              model_name,
              ", h=",
              h
            ),
          
          x =
            tibble(
              model =
                model_name,
              
              horizon =
                h,
              
              stored_vs_fixed_max_abs =
                stored_vs_fixed_max_abs,
              
              matrix_identity_tolerance =
                matrix_identity_tol,
              
              raw_min_eigenvalue =
                raw_min_eig,
              
              fixed_min_eigenvalue =
                fixed_min_eig,
              
              correction_applied =
                correction_applied
            )
        )
        
        
        stop(
          "Stored-vs-fixed VCOV identity gate failed.",
          call. = FALSE
        )
      }
      
      
      sample_row <- sample_checks %>%
        filter(
          horizon == h
        )
      
      
      vcov_diagnostics_list[[
        length(
          vcov_diagnostics_list
        ) + 1L
      ]] <- tibble(
        
        model =
          model_name,
        
        horizon =
          as.integer(
            h
          ),
        
        n_obs =
          as.integer(
            nobs(
              mod
            )
          ),
        
        n_countries =
          as.integer(
            n_distinct(
              lp_data$iso3
            )
          ),
        
        n_months =
          as.integer(
            n_distinct(
              lp_data$date_fe
            )
          ),
        
        first_date =
          min(
            lp_data$date
          ),
        
        last_date =
          max(
            lp_data$date
          ),
        
        sample_key_sha256 =
          sample_row$sample_key_sha256[[1]],
        
        exact_sample_match =
          TRUE,
        
        n_coefficients =
          nrow(
            V_raw
          ),
        
        raw_min_eigenvalue =
          raw_min_eig,
        
        raw_max_eigenvalue =
          raw_max_eig,
        
        raw_min_to_max_ratio =
          raw_min_eig /
          max(
            abs(
              raw_max_eig
            ),
            .Machine$double.xmin
          ),
        
        raw_eigen_tolerance =
          raw_eig_tol,
        
        raw_negative_eigenvalues_strict =
          as.integer(
            sum(
              eig_raw < 0
            )
          ),
        
        raw_negative_eigenvalues_beyond_tolerance =
          as.integer(
            sum(
              eig_raw <
                -raw_eig_tol
            )
          ),
        
        raw_non_pd =
          raw_non_pd,
        
        raw_near_singular =
          raw_near_singular,
        
        fixed_min_eigenvalue =
          fixed_min_eig,
        
        fixed_max_eigenvalue =
          fixed_max_eig,
        
        fixed_min_to_max_ratio =
          fixed_min_eig /
          max(
            abs(
              fixed_max_eig
            ),
            .Machine$double.xmin
          ),
        
        fixed_negative_eigenvalues_beyond_tolerance =
          as.integer(
            sum(
              eig_fixed <
                -fixed_eig_tol
            )
          ),
        
        fixed_psd =
          fixed_psd,
        
        stored_min_eigenvalue =
          stored_min_eig,
        
        correction_applied =
          correction_applied,
        
        correction_max_abs =
          correction_max_abs,
        
        correction_relative_to_raw_max =
          correction_relative,
        
        correction_exceeds_1e_minus_8 =
          correction_max_abs >
          1e-8,
        
        stored_vs_fixed_max_abs =
          stored_vs_fixed_max_abs,
        
        stored_matches_explicit_fixed =
          stored_matches_fixed
      )
      
      
      # --------------------------------------------------------
      # 13.10 Term-level variance impact
      # --------------------------------------------------------
      
      coef_names <- rownames(
        V_raw
      )
      
      
      term_vcov_list[[
        length(
          term_vcov_list
        ) + 1L
      ]] <- tibble(
        
        model =
          model_name,
        
        horizon =
          as.integer(
            h
          ),
        
        term =
          coef_names,
        
        raw_variance =
          as.numeric(
            diag(
              V_raw
            )
          ),
        
        fixed_variance =
          as.numeric(
            diag(
              V_fixed
            )
          ),
        
        stored_variance =
          as.numeric(
            diag(
              V_stored
            )
          )
      ) %>%
        mutate(
          
          raw_se_if_defined =
            ifelse(
              raw_variance >= 0,
              sqrt(
                raw_variance
              ),
              NA_real_
            ),
          
          fixed_se_from_vcov =
            ifelse(
              fixed_variance >= 0,
              sqrt(
                fixed_variance
              ),
              NA_real_
            ),
          
          stored_se_from_vcov =
            ifelse(
              stored_variance >= 0,
              sqrt(
                stored_variance
              ),
              NA_real_
            ),
          
          variance_correction =
            fixed_variance -
            raw_variance
        )
    }
  }
  
  
  reproduced_inference <- bind_rows(
    reproduced_inference_list
  )
  
  
  vcov_diagnostics <- bind_rows(
    vcov_diagnostics_list
  )
  
  
  term_vcov <- bind_rows(
    term_vcov_list
  )
  
  
  # ============================================================
  # 14. Condition log
  # ============================================================
  
  if (
    length(
      condition_records
    ) == 0L
  ) {
    
    condition_log <- tibble(
      scope = character(),
      severity = character(),
      stage = character(),
      model = character(),
      horizon = integer(),
      message = character()
    )
    
  } else {
    
    condition_log <- bind_rows(
      condition_records
    )
  }
  
  
  if (
    nrow(
      condition_log
    ) > 0L
  ) {
    
    condition_log <- condition_log %>%
      mutate(
        
        condition_class = case_when(
          
          grepl(
            paste0(
              "positive.*definite|",
              "positive.*semi-definite|",
              "non[- ]?positive|",
              "VCOV.*fix|",
              "covariance.*fix|",
              "eigen"
            ),
            message,
            ignore.case = TRUE,
            perl = TRUE
          ) ~
            "PSD_correction_or_non_PD",
          
          grepl(
            "singular|collinear|rank",
            message,
            ignore.case = TRUE,
            perl = TRUE
          ) ~
            "singular_or_collinear",
          
          TRUE ~
            "other"
        )
      )
    
  } else {
    
    condition_log <- condition_log %>%
      mutate(
        condition_class =
          character()
      )
  }
  
  
  fatal_error_count <- sum(
    condition_log$severity ==
      "error"
  )
  
  
  if (
    fatal_error_count != 0L
  ) {
    
    print_gate_failure(
      
      title =
        "Unhandled errors were captured.",
      
      x =
        condition_log %>%
        filter(
          severity ==
            "error"
        )
    )
    
    
    stop(
      paste0(
        "model_b_two_way_vcov_audit encountered ",
        fatal_error_count,
        " unhandled error condition(s)."
      ),
      call. = FALSE
    )
  }
  
  
  # ============================================================
  # 15. Reproduce all 52 authoritative baseline rows
  # ============================================================
  
  baseline_for_check <- baseline_results %>%
    transmute(
      
      model =
        model,
      
      horizon =
        as.integer(
          horizon
        ),
      
      term =
        term,
      
      estimate_baseline =
        as.numeric(
          estimate
        ),
      
      std_error_baseline =
        as.numeric(
          std_error
        ),
      
      conf_low_95_baseline =
        as.numeric(
          conf_low_95
        ),
      
      conf_high_95_baseline =
        as.numeric(
          conf_high_95
        ),
      
      p_value_baseline =
        as.numeric(
          p_value
        ),
      
      n_obs_baseline =
        as.integer(
          n_obs
        ),
      
      n_countries_baseline =
        as.integer(
          n_countries
        ),
      
      n_months_baseline =
        as.integer(
          n_months
        ),
      
      first_date_baseline =
        as.character(
          first_date
        ),
      
      last_date_baseline =
        as.character(
          last_date
        )
    )
  
  
  reproduced_for_check <- reproduced_inference %>%
    filter(
      model %in%
        c(
          EXPECTED_MODEL_B1,
          EXPECTED_MODEL_B2
        )
    ) %>%
    transmute(
      
      model =
        model,
      
      horizon =
        horizon,
      
      term =
        term,
      
      estimate_reproduced =
        estimate_reproduced,
      
      std_error_reproduced =
        std_error_reproduced,
      
      conf_low_95_reproduced =
        conf_low_95_reproduced,
      
      conf_high_95_reproduced =
        conf_high_95_reproduced,
      
      p_value_reproduced =
        p_value_reproduced,
      
      n_obs_reproduced =
        n_obs_reproduced,
      
      n_countries_reproduced =
        n_countries_reproduced,
      
      n_months_reproduced =
        n_months_reproduced,
      
      first_date_reproduced =
        as.character(
          first_date_reproduced
        ),
      
      last_date_reproduced =
        as.character(
          last_date_reproduced
        ),
      
      ci_source =
        ci_source
    )
  
  
  result_check <- baseline_for_check %>%
    left_join(
      reproduced_for_check,
      by = c(
        "model",
        "horizon",
        "term"
      )
    ) %>%
    left_join(
      term_vcov,
      by = c(
        "model",
        "horizon",
        "term"
      )
    ) %>%
    mutate(
      
      estimate_abs_diff =
        abs(
          estimate_reproduced -
            estimate_baseline
        ),
      
      std_error_abs_diff =
        abs(
          std_error_reproduced -
            std_error_baseline
        ),
      
      conf_low_abs_diff =
        abs(
          conf_low_95_reproduced -
            conf_low_95_baseline
        ),
      
      conf_high_abs_diff =
        abs(
          conf_high_95_reproduced -
            conf_high_95_baseline
        ),
      
      p_value_abs_diff =
        abs(
          p_value_reproduced -
            p_value_baseline
        ),
      
      estimate_pass =
        numeric_match(
          estimate_reproduced,
          estimate_baseline,
          ESTIMATE_TOL
        ),
      
      std_error_pass =
        numeric_match(
          std_error_reproduced,
          std_error_baseline,
          SE_TOL
        ),
      
      conf_low_pass =
        numeric_match(
          conf_low_95_reproduced,
          conf_low_95_baseline,
          P_CI_TOL
        ),
      
      conf_high_pass =
        numeric_match(
          conf_high_95_reproduced,
          conf_high_95_baseline,
          P_CI_TOL
        ),
      
      p_value_pass =
        numeric_match(
          p_value_reproduced,
          p_value_baseline,
          P_CI_TOL
        ),
      
      n_obs_pass =
        n_obs_reproduced ==
        n_obs_baseline,
      
      n_countries_pass =
        n_countries_reproduced ==
        n_countries_baseline,
      
      n_months_pass =
        n_months_reproduced ==
        n_months_baseline,
      
      first_date_pass =
        first_date_reproduced ==
        first_date_baseline,
      
      last_date_pass =
        last_date_reproduced ==
        last_date_baseline,
      
      fixed_vcov_se_matches_reproduced =
        numeric_match(
          fixed_se_from_vcov,
          std_error_reproduced,
          SE_TOL
        ),
      
      stored_vcov_se_matches_reproduced =
        numeric_match(
          stored_se_from_vcov,
          std_error_reproduced,
          SE_TOL
        ),
      
      overall_pass =
        estimate_pass &
        std_error_pass &
        conf_low_pass &
        conf_high_pass &
        p_value_pass &
        n_obs_pass &
        n_countries_pass &
        n_months_pass &
        first_date_pass &
        last_date_pass &
        fixed_vcov_se_matches_reproduced &
        stored_vcov_se_matches_reproduced
    )
  
  
  if (
    nrow(
      result_check
    ) != 52L
  ) {
    
    print_gate_failure(
      
      title =
        "Authoritative result-check row count is not 52.",
      
      x =
        result_check %>%
        count(
          model,
          horizon,
          name = "n_rows"
        )
    )
    
    
    stop(
      paste0(
        "Expected 52 result-check rows. Observed: ",
        nrow(
          result_check
        )
      ),
      call. = FALSE
    )
  }
  
  
  if (
    !all(
      result_check$overall_pass
    )
  ) {
    
    print_gate_failure(
      
      title =
        "At least one authoritative baseline inference row failed reproduction.",
      
      x =
        result_check %>%
        filter(
          !overall_pass
        ) %>%
        select(
          model,
          horizon,
          term,
          estimate_abs_diff,
          std_error_abs_diff,
          conf_low_abs_diff,
          conf_high_abs_diff,
          p_value_abs_diff,
          estimate_pass,
          std_error_pass,
          conf_low_pass,
          conf_high_pass,
          p_value_pass,
          n_obs_pass,
          n_countries_pass,
          n_months_pass,
          first_date_pass,
          last_date_pass,
          fixed_vcov_se_matches_reproduced,
          stored_vcov_se_matches_reproduced,
          ci_source
        )
    )
    
    
    stop(
      "Authoritative 52-row result reproduction gate failed.",
      call. = FALSE
    )
  }
  
  
  # ============================================================
  # 16. Attach condition counts and classify 26 fits
  # ============================================================
  
  baseline_condition_counts <- condition_log %>%
    filter(
      scope ==
        "baseline_reproduction"
    ) %>%
    group_by(
      model,
      horizon
    ) %>%
    summarise(
      
      baseline_warning_count =
        sum(
          severity ==
            "warning"
        ),
      
      baseline_message_count =
        sum(
          severity ==
            "message"
        ),
      
      baseline_handled_error_count =
        sum(
          severity ==
            "handled_error"
        ),
      
      baseline_psd_condition_count =
        sum(
          condition_class ==
            "PSD_correction_or_non_PD"
        ),
      
      baseline_other_condition_count =
        sum(
          condition_class ==
            "other"
        ),
      
      .groups =
        "drop"
    )
  
  
  diagnostic_condition_counts <- condition_log %>%
    filter(
      scope ==
        "diagnostic"
    ) %>%
    group_by(
      model,
      horizon
    ) %>%
    summarise(
      
      diagnostic_warning_count =
        sum(
          severity ==
            "warning"
        ),
      
      diagnostic_message_count =
        sum(
          severity ==
            "message"
        ),
      
      diagnostic_psd_condition_count =
        sum(
          condition_class ==
            "PSD_correction_or_non_PD"
        ),
      
      .groups =
        "drop"
    )
  
  
  result_pass_by_fit <- result_check %>%
    group_by(
      model,
      horizon
    ) %>%
    summarise(
      
      n_authoritative_rows =
        n(),
      
      all_authoritative_rows_pass =
        all(
          overall_pass
        ),
      
      max_estimate_abs_diff =
        max(
          estimate_abs_diff,
          na.rm = TRUE
        ),
      
      max_se_abs_diff =
        max(
          std_error_abs_diff,
          na.rm = TRUE
        ),
      
      max_p_abs_diff =
        max(
          p_value_abs_diff,
          na.rm = TRUE
        ),
      
      max_ci_abs_diff =
        max(
          c(
            conf_low_abs_diff,
            conf_high_abs_diff
          ),
          na.rm = TRUE
        ),
      
      max_key_term_abs_se_change_raw_to_fixed =
        suppressWarnings(
          max(
            abs(
              fixed_se_from_vcov -
                raw_se_if_defined
            ),
            na.rm = TRUE
          )
        ),
      
      .groups =
        "drop"
    ) %>%
    mutate(
      
      max_key_term_abs_se_change_raw_to_fixed =
        ifelse(
          is.infinite(
            max_key_term_abs_se_change_raw_to_fixed
          ),
          NA_real_,
          max_key_term_abs_se_change_raw_to_fixed
        )
    )
  
  
  vcov_diagnostics <- vcov_diagnostics %>%
    left_join(
      baseline_condition_counts,
      by = c(
        "model",
        "horizon"
      )
    ) %>%
    left_join(
      diagnostic_condition_counts,
      by = c(
        "model",
        "horizon"
      )
    ) %>%
    left_join(
      result_pass_by_fit,
      by = c(
        "model",
        "horizon"
      )
    ) %>%
    mutate(
      
      across(
        c(
          baseline_warning_count,
          baseline_message_count,
          baseline_handled_error_count,
          baseline_psd_condition_count,
          baseline_other_condition_count,
          diagnostic_warning_count,
          diagnostic_message_count,
          diagnostic_psd_condition_count
        ),
        ~ ifelse(
          is.na(.x),
          0L,
          .x
        )
      ),
      
      provenance_class = case_when(
        
        raw_non_pd &
          correction_applied &
          baseline_psd_condition_count > 0 ~
          "PSD_correction_notified",
        
        raw_non_pd &
          correction_applied &
          baseline_psd_condition_count == 0 ~
          "PSD_correction_silent_in_baseline_capture",
        
        !raw_non_pd &
          correction_applied ~
          "correction_applied_raw_within_tolerance",
        
        raw_non_pd &
          !correction_applied ~
          "raw_non_PD_no_detectable_regularization",
        
        !raw_non_pd &
          raw_near_singular ~
          "singular_or_near_singular",
        
        (
          baseline_warning_count +
            baseline_message_count +
            baseline_handled_error_count
        ) > 0 ~
          "other_baseline_condition",
        
        TRUE ~
          "clean"
      ),
      
      point_estimate_or_sample_changed =
        !all_authoritative_rows_pass
    )
  
  
  if (
    nrow(
      vcov_diagnostics
    ) != 26L
  ) {
    
    print_gate_failure(
      
      title =
        "VCOV diagnostic grid is not 26 model-horizon fits.",
      
      x =
        vcov_diagnostics %>%
        count(
          model,
          horizon,
          name = "n"
        )
    )
    
    
    stop(
      paste0(
        "Expected 26 model-horizon VCOV diagnostics. Observed: ",
        nrow(
          vcov_diagnostics
        )
      ),
      call. = FALSE
    )
  }
  
  
  if (
    !all(
      vcov_diagnostics$exact_sample_match
    )
  ) {
    
    print_gate_failure(
      
      title =
        "At least one VCOV diagnostic fit failed exact-sample matching.",
      
      x =
        vcov_diagnostics %>%
        filter(
          !exact_sample_match
        ) %>%
        select(
          model,
          horizon,
          n_obs,
          n_countries,
          n_months,
          sample_key_sha256,
          exact_sample_match
        )
    )
    
    
    stop(
      "Exact-sample diagnostic gate failed.",
      call. = FALSE
    )
  }
  
  
  if (
    !all(
      vcov_diagnostics$all_authoritative_rows_pass
    )
  ) {
    
    print_gate_failure(
      
      title =
        "At least one model-horizon failed authoritative result reproduction.",
      
      x =
        vcov_diagnostics %>%
        filter(
          !all_authoritative_rows_pass
        ) %>%
        select(
          model,
          horizon,
          n_authoritative_rows,
          max_estimate_abs_diff,
          max_se_abs_diff,
          max_p_abs_diff,
          max_ci_abs_diff,
          all_authoritative_rows_pass
        )
    )
    
    
    stop(
      "Model-horizon authoritative reproduction gate failed.",
      call. = FALSE
    )
  }
  
  
  if (
    !all(
      vcov_diagnostics$stored_matches_explicit_fixed
    )
  ) {
    
    print_gate_failure(
      
      title =
        paste0(
          "At least one stored baseline VCOV does not match ",
          "explicit vcov_fix=TRUE."
        ),
      
      x =
        vcov_diagnostics %>%
        filter(
          !stored_matches_explicit_fixed
        ) %>%
        select(
          model,
          horizon,
          raw_min_eigenvalue,
          fixed_min_eigenvalue,
          correction_applied,
          correction_max_abs,
          stored_vs_fixed_max_abs,
          stored_matches_explicit_fixed
        )
    )
    
    
    stop(
      "Stored-vs-explicit-fixed VCOV gate failed.",
      call. = FALSE
    )
  }
  
  
  if (
    !all(
      vcov_diagnostics$fixed_psd
    )
  ) {
    
    print_gate_failure(
      
      title =
        "At least one explicit vcov_fix=TRUE matrix is not PSD.",
      
      x =
        vcov_diagnostics %>%
        filter(
          !fixed_psd
        ) %>%
        select(
          model,
          horizon,
          raw_min_eigenvalue,
          fixed_min_eigenvalue,
          correction_applied,
          correction_max_abs,
          fixed_psd
        )
    )
    
    
    stop(
      "Final fixed-VCOV PSD gate failed.",
      call. = FALSE
    )
  }
  
  
  # ============================================================
  # 17. CI-source counts
  # ============================================================
  
  n_rows_ci_fixest_confint <- sum(
    result_check$ci_source ==
      "fixest_confint"
  )
  
  
  n_rows_ci_normal_fallback <- sum(
    result_check$ci_source ==
      "normal_fallback_after_confint_error"
  )
  
  
  stop_check(
    (
      n_rows_ci_fixest_confint +
        n_rows_ci_normal_fallback
    ) ==
      52L,
    "CI-source counts do not sum to 52."
  )
  
  
  # ============================================================
  # 18. Output paths
  # ============================================================
  
  OUT_DIR <- file.path(
    ROOT,
    "results",
    "tables"
  )
  
  
  OUT_DIAGNOSTICS <- file.path(
    OUT_DIR,
    "model_b_baseline_two_way_vcov_diagnostics.csv"
  )
  
  
  OUT_RESULT_CHECK <- file.path(
    OUT_DIR,
    "model_b_baseline_two_way_result_check.csv"
  )
  
  
  OUT_CONDITIONS <- file.path(
    OUT_DIR,
    "model_b_baseline_two_way_conditions.csv"
  )
  
  
  OUT_AUDIT <- file.path(
    OUT_DIR,
    "model_b_baseline_two_way_vcov_audit.csv"
  )
  
  
  # ============================================================
  # 19. Pre-write audit summary
  # ============================================================
  
  n_baseline_warning <- sum(
    condition_log$scope ==
      "baseline_reproduction" &
      condition_log$severity ==
      "warning"
  )
  
  
  n_baseline_message <- sum(
    condition_log$scope ==
      "baseline_reproduction" &
      condition_log$severity ==
      "message"
  )
  
  
  n_baseline_psd_conditions <- sum(
    condition_log$scope ==
      "baseline_reproduction" &
      condition_log$condition_class ==
      "PSD_correction_or_non_PD"
  )
  
  
  n_raw_non_pd <- sum(
    vcov_diagnostics$raw_non_pd
  )
  
  
  n_regularized <- sum(
    vcov_diagnostics$correction_applied
  )
  
  
  n_notified_regularized <- sum(
    vcov_diagnostics$provenance_class ==
      "PSD_correction_notified"
  )
  
  
  n_silent_regularized <- sum(
    vcov_diagnostics$provenance_class ==
      "PSD_correction_silent_in_baseline_capture"
  )
  
  
  n_within_tol_regularized <- sum(
    vcov_diagnostics$provenance_class ==
      "correction_applied_raw_within_tolerance"
  )
  
  
  n_clean <- sum(
    vcov_diagnostics$provenance_class ==
      "clean"
  )
  
  
  # ============================================================
  # 20. Write deterministic outputs
  #
  # Reached ONLY after every scientific/audit gate above PASS.
  # ============================================================
  
  diagnostics_sha256 <- write_csv_identity_safe(
    vcov_diagnostics,
    OUT_DIAGNOSTICS
  )
  
  
  result_check_sha256 <- write_csv_identity_safe(
    result_check,
    OUT_RESULT_CHECK
  )
  
  
  conditions_sha256 <- write_csv_identity_safe(
    condition_log,
    OUT_CONDITIONS
  )
  
  
  # ============================================================
  # 21. Final audit file
  # ============================================================
  
  audit <- tibble(
    
    audit_schema =
      "R2_9_03_baseline_two_way_vcov_warning_provenance_v2",
    
    
    producer =
      SCRIPT_REL,
    
    producer_sha256 =
      PRODUCER_SHA256,
    
    
    baseline_script =
      BASELINE_SCRIPT_REL,
    
    baseline_script_sha256 =
      EXPECTED_BASELINE_SCRIPT_SHA256,
    
    
    post_panel =
      PANEL_REL,
    
    post_panel_sha256 =
      EXPECTED_PANEL_SHA256,
    
    
    baseline_result =
      BASELINE_RESULT_REL,
    
    baseline_result_sha256 =
      EXPECTED_BASELINE_RESULT_SHA256,
    
    
    r2_9_00_script =
      R2_9_00_SCRIPT_REL,
    
    r2_9_00_script_sha256 =
      EXPECTED_R2_9_00_SCRIPT_SHA256,
    
    
    sample_contract_sha256 =
      EXPECTED_CONTRACT_SHA256,
    
    
    sample_keys_sha256 =
      EXPECTED_KEYS_SHA256,
    
    
    sample_contract_audit_sha256 =
      EXPECTED_CONTRACT_AUDIT_SHA256,
    
    
    fixest_version =
      FIXEST_VERSION,
    
    
    authoritative_vcov =
      "two-way cluster: ~ iso3 + date_fe",
    
    
    authoritative_vcov_call =
      "feols(..., vcov = ~ iso3 + date_fe)",
    
    
    vcov_fix_runtime_default =
      VCOV_FIX_DEFAULT_TEXT,
    
    
    summary_vcov_fix_runtime_default =
      SUMMARY_VCOV_FIX_DEFAULT_TEXT,
    
    
    ssc_K_adj_default =
      SSC_K_ADJ,
    
    
    ssc_K_fixef_default =
      SSC_K_FIXEF,
    
    
    ssc_K_exact_default =
      SSC_K_EXACT,
    
    
    ssc_G_adj_default =
      SSC_G_ADJ,
    
    
    ssc_G_df_default =
      SSC_G_DF,
    
    
    ssc_t_df_default =
      SSC_T_DF,
    
    
    horizons =
      "0:12",
    
    
    n_model_horizon_fits =
      nrow(
        vcov_diagnostics
      ),
    
    
    estimate_tolerance =
      ESTIMATE_TOL,
    
    
    se_tolerance =
      SE_TOL,
    
    
    p_ci_tolerance =
      P_CI_TOL,
    
    
    exact_sample_gate =
      "26/26 fits use R2_9_00 exact horizon samples",
    
    
    authoritative_result_gate =
      paste0(
        "52/52 saved baseline rows reproduce estimate, SE, ",
        "95% CI, p-value, and sample metadata under frozen ",
        "field-specific tolerances"
      ),
    
    
    n_rows_ci_fixest_confint =
      as.integer(
        n_rows_ci_fixest_confint
      ),
    
    
    n_rows_ci_normal_fallback =
      as.integer(
        n_rows_ci_normal_fallback
      ),
    
    
    n_raw_non_pd_vcov =
      as.integer(
        n_raw_non_pd
      ),
    
    
    n_vcov_regularized =
      as.integer(
        n_regularized
      ),
    
    
    n_regularized_with_baseline_notification =
      as.integer(
        n_notified_regularized
      ),
    
    
    n_regularized_without_baseline_notification =
      as.integer(
        n_silent_regularized
      ),
    
    
    n_regularized_raw_within_tolerance =
      as.integer(
        n_within_tol_regularized
      ),
    
    
    n_clean_vcov =
      as.integer(
        n_clean
      ),
    
    
    n_baseline_warnings =
      as.integer(
        n_baseline_warning
      ),
    
    
    n_baseline_messages =
      as.integer(
        n_baseline_message
      ),
    
    
    n_baseline_psd_conditions =
      as.integer(
        n_baseline_psd_conditions
      ),
    
    
    stored_vcov_gate =
      paste0(
        "26/26 stored baseline VCOV matrices match explicit ",
        "vcov_fix=TRUE matrices within matrix floating-point tolerance"
      ),
    
    
    gate_fields_interpretation =
      paste0(
        "All *_gate strings, *_pass / *_match / fixed_psd flags ",
        "and status are pre-write gates; the script aborts on failure. ",
        "On gate failure relevant diagnostic rows are printed to the ",
        "console and no R2_9_03 output is written."
      ),
    
    
    coefficient_or_sample_changes_due_to_audit =
      "NONE; audit is read-only",
    
    
    model_a_scope =
      paste0(
        "Not included. Model A producer is ",
        "scripts_R/07_panel_lp_baseline.R with vcov = ~ iso3 ",
        "(one-way cluster); the two-way non-PSD correction path ",
        "audited here does not arise under one-way clustering. ",
        "No Model A fit was estimated by this script."
      ),
    
    
    model_a_producer_sha256 =
      MODEL_A_SCRIPT_SHA256,
    
    
    model_a_one_way_vcov_verified =
      MODEL_A_ONE_WAY_ISO3_DETECTED,
    
    
    scope_boundary =
      paste0(
        "This audit closes provenance only for authoritative baseline ",
        "Model B script 08. Separate R2.1/R2.2 warning-provenance ",
        "items, if still open, are not resolved by R2_9_03."
      ),
    
    
    output_diagnostics_sha256 =
      diagnostics_sha256,
    
    
    output_result_check_sha256 =
      result_check_sha256,
    
    
    output_conditions_sha256 =
      conditions_sha256,
    
    
    repeat_run_requirement =
      paste0(
        "Run FINAL twice without modifying producer or inputs; ",
        "all four output SHA256 values must be identical."
      ),
    
    
    status =
      "PASS"
  )
  
  
  audit_sha256 <- write_csv_identity_safe(
    audit,
    OUT_AUDIT
  )
  
  
  # ============================================================
  # 22. Final closeout
  # ============================================================
  
  cat(
    "\nmodel_b_two_way_vcov_audit BASELINE TWO-WAY VCOV AUDIT FINAL\n",
    "==========================================\n",
    sep = ""
  )
  
  
  cat(
    "PRODUCER SHA256 | ",
    PRODUCER_SHA256,
    "\n",
    sep = ""
  )
  
  
  cat(
    "BASELINE SCRIPT SHA256 | ",
    EXPECTED_BASELINE_SCRIPT_SHA256,
    "\n",
    sep = ""
  )
  
  
  cat(
    "BASELINE RESULT SHA256 | ",
    EXPECTED_BASELINE_RESULT_SHA256,
    "\n",
    sep = ""
  )
  
  
  cat(
    "MODEL A PRODUCER | ",
    MODEL_A_SCRIPT_REL,
    "\n",
    sep = ""
  )
  
  
  cat(
    "MODEL A VCOV | ~ iso3 / ONE-WAY / OUT OF SCOPE\n"
  )
  
  
  cat(
    "EXACT SAMPLE MATCH | 26/26 FITS PASS\n"
  )
  
  
  cat(
    "AUTHORITATIVE RESULT REPRODUCTION | 52/52 ROWS PASS\n"
  )
  
  
  cat(
    "CI VIA FIXEST CONFINT | ",
    n_rows_ci_fixest_confint,
    " / 52 ROWS\n",
    sep = ""
  )
  
  
  cat(
    "CI VIA NORMAL FALLBACK | ",
    n_rows_ci_normal_fallback,
    " / 52 ROWS\n",
    sep = ""
  )
  
  
  cat(
    "STORED VS EXPLICIT VCOV_FIX=TRUE | 26/26 PASS\n"
  )
  
  
  cat(
    "RAW NON-PD VCOV MATRICES | ",
    n_raw_non_pd,
    " / 26\n",
    sep = ""
  )
  
  
  cat(
    "VCOV REGULARIZATIONS DETECTED | ",
    n_regularized,
    " / 26\n",
    sep = ""
  )
  
  
  cat(
    "REGULARIZATIONS WITH BASELINE NOTIFICATION | ",
    n_notified_regularized,
    "\n",
    sep = ""
  )
  
  
  cat(
    "REGULARIZATIONS WITHOUT BASELINE NOTIFICATION | ",
    n_silent_regularized,
    "\n",
    sep = ""
  )
  
  
  cat(
    "REGULARIZATIONS WITH RAW EIGENVALUE WITHIN AUDIT TOLERANCE | ",
    n_within_tol_regularized,
    "\n",
    sep = ""
  )
  
  
  cat(
    "BASELINE WARNINGS CAPTURED | ",
    n_baseline_warning,
    "\n",
    sep = ""
  )
  
  
  cat(
    "BASELINE MESSAGES CAPTURED | ",
    n_baseline_message,
    "\n",
    sep = ""
  )
  
  
  cat(
    "BASELINE PSD/NON-PD CONDITIONS | ",
    n_baseline_psd_conditions,
    "\n",
    sep = ""
  )
  
  
  cat(
    "UNHANDLED ERRORS | ",
    fatal_error_count,
    "\n",
    sep = ""
  )
  
  
  cat(
    "DIAGNOSTICS SHA256 | ",
    diagnostics_sha256,
    "\n",
    sep = ""
  )
  
  
  cat(
    "RESULT CHECK SHA256 | ",
    result_check_sha256,
    "\n",
    sep = ""
  )
  
  
  cat(
    "CONDITIONS SHA256 | ",
    conditions_sha256,
    "\n",
    sep = ""
  )
  
  
  cat(
    "AUDIT SHA256 | ",
    audit_sha256,
    "\n",
    sep = ""
  )
  
  
  cat(
    "MANUSCRIPT | UNCHANGED\n"
  )
  
  
  cat(
    "REPEAT-RUN DETERMINISM | PENDING second unchanged FINAL run\n"
  )
  
  
  cat(
    "STATUS | model_b_two_way_vcov_audit FINAL PASS - repeat-run gate pending\n"
  )
  
  
  cat(
    "\nVCOV PROVENANCE CLASSIFICATION\n"
  )
  
  
  print(
    vcov_diagnostics %>%
      count(
        provenance_class,
        name = "n_fits"
      ),
    n = Inf
  )
  
  
  cat(
    "\nNON-CLEAN MODEL-HORIZON FITS\n"
  )
  
  
  print(
    vcov_diagnostics %>%
      filter(
        provenance_class !=
          "clean"
      ) %>%
      select(
        model,
        horizon,
        raw_min_eigenvalue,
        raw_max_eigenvalue,
        raw_negative_eigenvalues_strict,
        raw_negative_eigenvalues_beyond_tolerance,
        correction_applied,
        correction_max_abs,
        correction_relative_to_raw_max,
        baseline_warning_count,
        baseline_message_count,
        baseline_psd_condition_count,
        provenance_class
      ),
    n = Inf,
    width = Inf
  )
  
  
  cat(
    "\nBASELINE-REPRODUCTION CONDITIONS\n"
  )
  
  
  print(
    condition_log %>%
      filter(
        scope ==
          "baseline_reproduction"
      ),
    n = Inf,
    width = Inf
  )
  
}