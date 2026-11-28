# ============================================================
# model_b_wild_bootstrap.R
#
# Purpose
# -------
# Wild bootstrap inference:
# country-level wild cluster bootstrap for authoritative
# POST Model B, using exactly the same horizon-specific
# country-month observations as frozen baseline Model B.
#
# This is the authoritative POST wild-bootstrap producer.
#
# Historical PRE producer remains unchanged:
#   scripts_R/08b_panel_lp_model_b_wild_bootstrap.R
#
# Modes
# -----
# MODEL_B_WILD_BOOT_MODE = "preflight"
#   - identity gates
#   - package/default inspection
#   - exact sample gates
#   - NO estimation
#   - NO bootstrap
#   - NO outputs
#
# MODEL_B_WILD_BOOT_MODE = "final"
#   - final B = 9,999 wild cluster bootstrap
#
# Default = preflight
#
# Frozen scientific specification
# -------------------------------
# horizons       = 0:12
# B              = 9,999
# base RNG seed  = 20260501
# dqrng seed     = 20260501
# wild cluster   = iso3
# weights        = Rademacher
# sampling       = dqrng
# engine         = R
# nthreads       = 1
# conf_int       = FALSE
# FE             = iso3 + date_fe
#
# RNG governance
# --------------
# fwildclusterboot 0.14.3 uses dqrng sampling.
# Deterministic bootstrap-weight generation therefore requires:
#
#   set.seed(20260501)
#   dqrng::dqset.seed(20260501)
#
# Historical PRE 08b used only set.seed(). Its historical result
# is retained as provenance, but deterministic reproduction of
# that PRE bootstrap draw sequence is not guaranteed.
#
# CI governance
# -------------
# The project uses the wild-bootstrap p-values, not confidence
# intervals obtained by confidence inversion.
#
# conf_int = FALSE therefore disables an unused auxiliary
# calculation that previously generated CI-inversion messages.
# This does NOT change the requested wild-bootstrap hypothesis
# test or its p-value.
#
# Warning governance
# ------------------
# fwildclusterboot >= 0.13 can emit a seeding-migration warning
# explicitly marked as session-dependent.
#
# That package/session notice is excluded from deterministic
# warning logging. ALL OTHER warnings remain captured verbatim.
#
# Important inference distinction
# -------------------------------
# country_cluster_se / country_cluster_p produced here refer
# ONLY to the one-way country-clustered working model required
# by the wild bootstrap.
#
# They are NOT baseline Model B inference.
#
# Baseline Model B inference remains the authoritative two-way
# country x month clustered inference from script 08.
#
# Baseline two-way non-PD VCOV warning provenance is NOT
# audited by this script. It remains a separate R2.9 task.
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
  "fwildclusterboot",
  "dqrng",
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
  library(fwildclusterboot)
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

  launch_file <- normalizePath(
    sub("^--file=", "", file_args),
    winslash = "/",
    mustWork = TRUE
  )

  start_dir <- dirname(launch_file)
  stop_check(
    identical(basename(start_dir), "scripts_R"),
    "The producer must be launched from the package scripts_R directory."
  )

  list(
    mode = "Rscript",
    start_dir = start_dir,
    file = launch_file,
    root = dirname(start_dir)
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
    isTRUE(moved),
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
      names(formal_list),
    paste0(
      "boottest.fixest formal not found: ",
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


# ============================================================
# 2. Launch / producer identity
# ============================================================

launch_context <- get_launch_context()

LAUNCH_MODE <- launch_context$mode


ROOT <- launch_context$root


SCRIPT_REL <- (
  "scripts_R/model_b_wild_bootstrap.R"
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
      "MODEL_B_WILD_BOOT_MODE",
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
    "MODEL_B_WILD_BOOT_MODE must be 'preflight' or 'final'. ",
    "Observed: ",
    RUN_MODE
  )
)


cat(
  "\nR2.9-01 LAUNCH / PRODUCER IDENTITY\n",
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
# 3. Frozen identities
# ============================================================

BASELINE_SCRIPT_REL <- (
  "scripts_R/08_panel_lp_heterogeneity.R"
)

PRE_WILD_SCRIPT_REL <- (
  "scripts_R/08b_panel_lp_model_b_wild_bootstrap.R"
)

PANEL_REL <- (
  "data/model_data/panel_monthly_main_20c.csv"
)

BASELINE_RESULTS_REL <- (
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

EXPECTED_PRE_WILD_SCRIPT_SHA256 <- (
  "e7f0c027a0e53c949ad36790372fda4195090d59312ef3b69e8716be26197862"
)

EXPECTED_PANEL_SHA256 <- (
  "63e4f97da912ca67e3e44f2312c3c7372baf4c054fb209c8203af72455dde68e"
)

EXPECTED_BASELINE_RESULTS_SHA256 <- (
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


# Historical PRE result: provenance only.
PRE_WILD_RESULT_REL <- (
  "results/tables/panel_lp_model_b_20c_wild_bootstrap.csv"
)

RECORDED_PRE_WILD_RESULT_SHA256 <- (
  "ec68e8c722561cec580666d619485ee07d3104125c8fc19dd35ea7cade9eca8e"
)


BASELINE_SCRIPT <- file.path(
  ROOT,
  BASELINE_SCRIPT_REL
)

PRE_WILD_SCRIPT <- file.path(
  ROOT,
  PRE_WILD_SCRIPT_REL
)

PANEL_FILE <- file.path(
  ROOT,
  PANEL_REL
)

BASELINE_RESULTS_FILE <- file.path(
  ROOT,
  BASELINE_RESULTS_REL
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
  
  pre_wild_script = c(
    path = PRE_WILD_SCRIPT,
    expected = EXPECTED_PRE_WILD_SCRIPT_SHA256
  ),
  
  post_panel = c(
    path = PANEL_FILE,
    expected = EXPECTED_PANEL_SHA256
  ),
  
  baseline_results = c(
    path = BASELINE_RESULTS_FILE,
    expected = EXPECTED_BASELINE_RESULTS_SHA256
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
  "\nR2.9-01 IDENTITY GATES\n",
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
# 4. Package implementation gates
# ============================================================

EXPECTED_FIXEST_VERSION <- "0.14.0"

EXPECTED_FWILD_VERSION <- "0.14.3"

EXPECTED_DQRNG_VERSION <- "0.4.1"


FIXEST_VERSION <- as.character(
  packageVersion(
    "fixest"
  )
)

FWILD_VERSION <- as.character(
  packageVersion(
    "fwildclusterboot"
  )
)

DQRNG_VERSION <- as.character(
  packageVersion(
    "dqrng"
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


stop_check(
  identical(
    FWILD_VERSION,
    EXPECTED_FWILD_VERSION
  ),
  paste0(
    "fwildclusterboot version mismatch. Expected ",
    EXPECTED_FWILD_VERSION,
    "; observed ",
    FWILD_VERSION
  )
)


stop_check(
  identical(
    DQRNG_VERSION,
    EXPECTED_DQRNG_VERSION
  ),
  paste0(
    "dqrng version mismatch. Expected ",
    EXPECTED_DQRNG_VERSION,
    "; observed ",
    DQRNG_VERSION
  )
)


cat(
  "\nPACKAGE IMPLEMENTATION GATES\n",
  "============================\n",
  sep = ""
)

cat(
  "PASS | fixest | ",
  FIXEST_VERSION,
  "\n",
  sep = ""
)

cat(
  "PASS | fwildclusterboot | ",
  FWILD_VERSION,
  "\n",
  sep = ""
)

cat(
  "PASS | dqrng | ",
  DQRNG_VERSION,
  "\n",
  sep = ""
)


# ============================================================
# 5. Runtime inspection of boottest.fixest defaults
#
# Defaults are inspected for provenance.
# The authoritative producer below explicitly freezes:
#
#   sampling = "dqrng"
#   engine   = "R"
#   nthreads = 1
#   conf_int = FALSE
#
# Therefore the actual estimation no longer depends on
# session-level engine/thread defaults.
# ============================================================

BOOTTEST_FIXEST_METHOD <- utils::getS3method(
  "boottest",
  "fixest",
  optional = TRUE
)


stop_check(
  !is.null(
    BOOTTEST_FIXEST_METHOD
  ),
  "Could not locate boottest.fixest S3 method."
)


BOOTTEST_FIXEST_FORMALS <- formals(
  BOOTTEST_FIXEST_METHOD
)


REQUIRED_BOOTTEST_DEFAULTS <- c(
  "impose_null",
  "p_val_type",
  "bootstrap_type",
  "ssc",
  "engine",
  "nthreads",
  "sampling",
  "conf_int"
)


missing_boot_defaults <- setdiff(
  REQUIRED_BOOTTEST_DEFAULTS,
  names(
    BOOTTEST_FIXEST_FORMALS
  )
)


stop_check(
  length(
    missing_boot_defaults
  ) == 0L,
  paste0(
    "Expected boottest.fixest formal(s) not found: ",
    paste(
      missing_boot_defaults,
      collapse = ", "
    )
  )
)


BOOTTEST_DEFAULT_IMPOSE_NULL <- formal_expr_text(
  BOOTTEST_FIXEST_FORMALS,
  "impose_null"
)

BOOTTEST_DEFAULT_P_VAL_TYPE <- formal_expr_text(
  BOOTTEST_FIXEST_FORMALS,
  "p_val_type"
)

BOOTTEST_DEFAULT_BOOTSTRAP_TYPE <- formal_expr_text(
  BOOTTEST_FIXEST_FORMALS,
  "bootstrap_type"
)

BOOTTEST_DEFAULT_SSC <- formal_expr_text(
  BOOTTEST_FIXEST_FORMALS,
  "ssc"
)

BOOTTEST_DEFAULT_ENGINE <- formal_expr_text(
  BOOTTEST_FIXEST_FORMALS,
  "engine"
)

BOOTTEST_DEFAULT_NTHREADS <- formal_expr_text(
  BOOTTEST_FIXEST_FORMALS,
  "nthreads"
)

BOOTTEST_DEFAULT_SAMPLING_EXPR <- formal_expr_text(
  BOOTTEST_FIXEST_FORMALS,
  "sampling"
)

BOOTTEST_DEFAULT_CONF_INT <- formal_expr_text(
  BOOTTEST_FIXEST_FORMALS,
  "conf_int"
)


sampling_default_raw <- tryCatch(
  
  eval(
    BOOTTEST_FIXEST_FORMALS[[
      "sampling"
    ]],
    envir = environment(
      BOOTTEST_FIXEST_METHOD
    )
  ),
  
  error = function(e) {
    
    stop(
      paste0(
        "Could not evaluate boottest.fixest sampling default: ",
        conditionMessage(e)
      ),
      call. = FALSE
    )
  }
)


engine_default_raw <- tryCatch(
  
  eval(
    BOOTTEST_FIXEST_FORMALS[[
      "engine"
    ]],
    envir = environment(
      BOOTTEST_FIXEST_METHOD
    )
  ),
  
  error = function(e) {
    
    stop(
      paste0(
        "Could not evaluate boottest.fixest engine default: ",
        conditionMessage(e)
      ),
      call. = FALSE
    )
  }
)


nthreads_default_raw <- tryCatch(
  
  eval(
    BOOTTEST_FIXEST_FORMALS[[
      "nthreads"
    ]],
    envir = environment(
      BOOTTEST_FIXEST_METHOD
    )
  ),
  
  error = function(e) {
    
    stop(
      paste0(
        "Could not evaluate boottest.fixest nthreads default: ",
        conditionMessage(e)
      ),
      call. = FALSE
    )
  }
)


stop_check(
  is.character(
    sampling_default_raw
  ) &&
    length(
      sampling_default_raw
    ) >= 1L,
  "boottest.fixest sampling default is not a character value."
)


BOOTTEST_SAMPLING_EFFECTIVE_DEFAULT <- as.character(
  sampling_default_raw[[1]]
)


BOOTTEST_ENGINE_RUNTIME_DEFAULT <- as.character(
  engine_default_raw[[1]]
)


BOOTTEST_NTHREADS_RUNTIME_DEFAULT <- as.integer(
  nthreads_default_raw[[1]]
)


stop_check(
  identical(
    BOOTTEST_SAMPLING_EFFECTIVE_DEFAULT,
    "dqrng"
  ),
  paste0(
    "Loaded boottest.fixest implementation does not default ",
    "to dqrng sampling. Observed: ",
    BOOTTEST_SAMPLING_EFFECTIVE_DEFAULT
  )
)


stop_check(
  length(
    BOOTTEST_ENGINE_RUNTIME_DEFAULT
  ) == 1L &&
    !is.na(
      BOOTTEST_ENGINE_RUNTIME_DEFAULT
    ),
  "Could not identify runtime default boottest engine."
)


stop_check(
  length(
    BOOTTEST_NTHREADS_RUNTIME_DEFAULT
  ) == 1L &&
    !is.na(
      BOOTTEST_NTHREADS_RUNTIME_DEFAULT
    ),
  "Could not identify runtime default boottest nthreads."
)


# Authoritative frozen implementation choices.
BOOTTEST_ENGINE_FROZEN <- "R"

BOOTTEST_NTHREADS_FROZEN <- 1L

BOOTTEST_SAMPLING_FROZEN <- "dqrng"

BOOTTEST_CONF_INT_FROZEN <- FALSE


cat(
  "\nBOOTTEST.FIXEST RUNTIME DEFAULTS / FROZEN IMPLEMENTATION\n",
  "========================================================\n",
  sep = ""
)

cat(
  "impose_null formal default | ",
  BOOTTEST_DEFAULT_IMPOSE_NULL,
  "\n",
  sep = ""
)

cat(
  "p_val_type formal default | ",
  BOOTTEST_DEFAULT_P_VAL_TYPE,
  "\n",
  sep = ""
)

cat(
  "bootstrap_type formal default | ",
  BOOTTEST_DEFAULT_BOOTSTRAP_TYPE,
  "\n",
  sep = ""
)

cat(
  "ssc formal default | ",
  BOOTTEST_DEFAULT_SSC,
  "\n",
  sep = ""
)

cat(
  "engine formal default | ",
  BOOTTEST_DEFAULT_ENGINE,
  "\n",
  sep = ""
)

cat(
  "nthreads formal default | ",
  BOOTTEST_DEFAULT_NTHREADS,
  "\n",
  sep = ""
)

cat(
  "sampling formal default | ",
  BOOTTEST_DEFAULT_SAMPLING_EXPR,
  "\n",
  sep = ""
)

cat(
  "conf_int formal default | ",
  BOOTTEST_DEFAULT_CONF_INT,
  "\n",
  sep = ""
)

cat(
  "sampling effective default | ",
  BOOTTEST_SAMPLING_EFFECTIVE_DEFAULT,
  "\n",
  sep = ""
)

cat(
  "engine effective default | ",
  BOOTTEST_ENGINE_RUNTIME_DEFAULT,
  "\n",
  sep = ""
)

cat(
  "nthreads effective default | ",
  BOOTTEST_NTHREADS_RUNTIME_DEFAULT,
  "\n",
  sep = ""
)

cat(
  "engine frozen | ",
  BOOTTEST_ENGINE_FROZEN,
  "\n",
  sep = ""
)

cat(
  "nthreads frozen | ",
  BOOTTEST_NTHREADS_FROZEN,
  "\n",
  sep = ""
)

cat(
  "sampling frozen | ",
  BOOTTEST_SAMPLING_FROZEN,
  "\n",
  sep = ""
)

cat(
  "conf_int frozen | ",
  BOOTTEST_CONF_INT_FROZEN,
  "\n",
  sep = ""
)


# ============================================================
# 6. Frozen inference settings
# ============================================================

HORIZONS <- 0:12

B_BOOT <- 9999L

BOOT_SEED <- 20260501L

BASELINE_ESTIMATE_TOL <- 1e-12


# ============================================================
# 7. Read authoritative contract / baseline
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
  BASELINE_RESULTS_FILE,
  show_col_types = FALSE,
  progress = FALSE
)


required_contract_cols <- c(
  "horizon",
  "n_obs",
  "n_countries",
  "n_months",
  "first_date",
  "last_date",
  "sample_key_sha256"
)


stop_check(
  all(
    required_contract_cols %in%
      names(contract)
  ),
  "R2_9_00 contract schema is incomplete."
)


required_key_cols <- c(
  "horizon",
  "iso3",
  "date",
  "sample_key"
)


stop_check(
  all(
    required_key_cols %in%
      names(contract_keys)
  ),
  "R2_9_00 sample-key schema is incomplete."
)


required_baseline_cols <- c(
  "horizon",
  "term",
  "estimate"
)


stop_check(
  all(
    required_baseline_cols %in%
      names(baseline_results)
  ),
  paste0(
    "Baseline key-term result schema is incomplete. Required: ",
    paste(
      required_baseline_cols,
      collapse = ", "
    )
  )
)


stop_check(
  identical(
    as.integer(
      contract$horizon
    ),
    as.integer(
      HORIZONS
    )
  ),
  "Contract horizons are not exactly 0:12."
)


# ============================================================
# 8. Read authoritative POST panel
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
      lubridate::year(date) * 100L +
      lubridate::month(date)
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
  names(panel)
)


stop_check(
  length(
    missing_required_vars
  ) == 0L,
  paste0(
    "Required POST-panel variable(s) missing: ",
    paste(
      missing_required_vars,
      collapse = ", "
    )
  )
)


stop_check(
  !anyNA(
    panel$date
  ),
  "Date parsing generated NA values."
)


duplicate_panel_keys <- panel %>%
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
    duplicate_panel_keys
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
    "POST main sample must contain 5,520 observations. Observed: ",
    nrow(
      main_sample
    )
  )
)


stop_check(
  dplyr::n_distinct(
    main_sample$iso3
  ) == 20L,
  "POST main sample must contain exactly 20 countries."
)


# ============================================================
# 9. Exact Model-B LP support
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
      ln_exr_lead_h = dplyr::lead(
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


# ============================================================
# 10. Exact horizon-sample gate
# ============================================================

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
      "Contract row not unique for h=",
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
  
  
  actual_key_sha <- sha256_lines_lf(
    actual_keys
  )
  
  
  expected_keys_h <- contract_keys %>%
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
  
  
  n_obs_actual <- nrow(
    lp_data
  )
  
  n_countries_actual <- dplyr::n_distinct(
    lp_data$iso3
  )
  
  n_months_actual <- dplyr::n_distinct(
    lp_data$date_fe
  )
  
  
  stop_check(
    n_obs_actual ==
      as.integer(
        expected$n_obs[[1]]
      ),
    paste0(
      "h=",
      h,
      ": n_obs differs from frozen contract."
    )
  )
  
  
  stop_check(
    n_countries_actual ==
      as.integer(
        expected$n_countries[[1]]
      ),
    paste0(
      "h=",
      h,
      ": n_countries differs from frozen contract."
    )
  )
  
  
  stop_check(
    n_months_actual ==
      as.integer(
        expected$n_months[[1]]
      ),
    paste0(
      "h=",
      h,
      ": n_months differs from frozen contract."
    )
  )
  
  
  stop_check(
    identical(
      actual_key_sha,
      expected$sample_key_sha256[[1]]
    ),
    paste0(
      "h=",
      h,
      ": sample-key SHA256 differs from frozen contract.\n",
      "Expected: ",
      expected$sample_key_sha256[[1]],
      "\nObserved: ",
      actual_key_sha
    )
  )
  
  
  stop_check(
    identical(
      actual_keys,
      expected_keys_h
    ),
    paste0(
      "h=",
      h,
      ": exact iso3-month key sequence differs ",
      "from R2_9_00 key file."
    )
  )
  
  
  tibble(
    horizon =
      as.integer(
        h
      ),
    
    n_obs_expected =
      as.integer(
        expected$n_obs[[1]]
      ),
    
    n_obs_actual =
      as.integer(
        n_obs_actual
      ),
    
    n_countries_expected =
      as.integer(
        expected$n_countries[[1]]
      ),
    
    n_countries_actual =
      as.integer(
        n_countries_actual
      ),
    
    n_months_expected =
      as.integer(
        expected$n_months[[1]]
      ),
    
    n_months_actual =
      as.integer(
        n_months_actual
      ),
    
    expected_sample_key_sha256 =
      expected$sample_key_sha256[[1]],
    
    actual_sample_key_sha256 =
      actual_key_sha,
    
    exact_key_sequence_match =
      TRUE,
    
    status =
      "PASS"
  )
}


# ============================================================
# 11. Construct and validate all 13 samples BEFORE RNG
# ============================================================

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
      sample_checks$status ==
        "PASS"
    ),
  "Not all 13 horizon sample gates passed."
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
# 12. Frozen formulas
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


# ============================================================
# 13. Preflight closeout
# ============================================================

if (identical(
  RUN_MODE,
  "preflight"
)) {
  
  cat(
    "\nR2.9-01 WILD BOOTSTRAP PREFLIGHT\n",
    "================================\n",
    sep = ""
  )
  
  cat(
    "POST PANEL | PASS\n"
  )
  
  cat(
    "R2_9_00 CONTRACT | PASS\n"
  )
  
  cat(
    "R2_9_00 EXACT KEYS | 13/13 PASS\n"
  )
  
  cat(
    "HORIZONS | 0:12\n"
  )
  
  cat(
    "B | 9999\n"
  )
  
  cat(
    "BASE RNG SEED | 20260501\n"
  )
  
  cat(
    "DQRNG SEED | 20260501\n"
  )
  
  cat(
    "WILD CLUSTER | iso3\n"
  )
  
  cat(
    "WEIGHTS | rademacher\n"
  )
  
  cat(
    "BOOTTEST ENGINE | ",
    BOOTTEST_ENGINE_FROZEN,
    "\n",
    sep = ""
  )
  
  cat(
    "BOOTTEST NTHREADS | ",
    BOOTTEST_NTHREADS_FROZEN,
    "\n",
    sep = ""
  )
  
  cat(
    "BOOTTEST SAMPLING | ",
    BOOTTEST_SAMPLING_FROZEN,
    "\n",
    sep = ""
  )
  
  cat(
    "BOOTTEST CONF_INT | ",
    BOOTTEST_CONF_INT_FROZEN,
    "\n",
    sep = ""
  )
  
  cat(
    "SESSION-ONLY SEED NOTICE POLICY | EXCLUDED FROM DETERMINISTIC WARNING LOG\n"
  )
  
  cat(
    "MODEL ESTIMATION | NOT RUN\n"
  )
  
  cat(
    "WILD BOOTSTRAP | NOT RUN\n"
  )
  
  cat(
    "OUTPUT FILES | NOT WRITTEN\n"
  )
  
  cat(
    "BASELINE TWO-WAY VCOV WARNING AUDIT | NOT RUN HERE\n"
  )
  
  cat(
    "MANUSCRIPT | UNCHANGED\n"
  )
  
  cat(
    "STATUS | R2_9_01 PREFLIGHT PASS\n"
  )
  
  
} else {
  
  
  # ============================================================
  # 14. FINAL MODE
  # ============================================================
  
  
  # ============================================================
  # 15. Condition provenance
  # ============================================================
  
  condition_records <- list()
  
  
  record_condition <- function(
    severity,
    stage,
    model_name,
    h,
    term_name,
    message
  ) {
    
    condition_records[[
      length(
        condition_records
      ) + 1L
    ]] <<- tibble(
      severity =
        severity,
      
      stage =
        stage,
      
      model =
        model_name,
      
      horizon =
        as.integer(
          h
        ),
      
      term =
        term_name,
      
      message =
        as.character(
          message
        )
    )
    
    invisible(
      NULL
    )
  }
  
  
  # ============================================================
  # 16. Session-only fwildclusterboot warning classifier
  # ============================================================
  
  strip_ansi <- function(
    x
  ) {
    
    gsub(
      "\033\\[[0-9;]*m",
      "",
      x,
      perl = TRUE
    )
  }
  
  
  is_session_only_boottest_seed_notice <- function(
    message
  ) {
    
    msg <- strip_ansi(
      as.character(
        message
      )
    )
    
    has_seed_phrase <- grepl(
      "seeding behavior for random number",
      msg,
      fixed = TRUE
    )
    
    has_boottest_phrase <- grepl(
      "boottest()",
      msg,
      fixed = TRUE
    )
    
    has_session_phrase <- grepl(
      "displayed once per session",
      msg,
      fixed = TRUE
    )
    
    isTRUE(
      has_seed_phrase &&
        has_boottest_phrase &&
        has_session_phrase
    )
  }
  
  
  capture_warnings <- function(
    expr,
    stage,
    model_name,
    h,
    term_name
  ) {
    
    withCallingHandlers(
      expr,
      
      warning = function(w) {
        
        msg <- conditionMessage(
          w
        )
        
        # Known fwildclusterboot session-only migration notice.
        #
        # Exclude ONLY this package/session warning from the
        # deterministic warning log.
        #
        # Reproducibility is independently governed by:
        #   set.seed(BOOT_SEED)
        #   dqrng::dqset.seed(BOOT_SEED)
        #   sampling = "dqrng"
        #   engine   = "R"
        #   nthreads = 1
        # plus repeat-run byte identity.
        if (
          is_session_only_boottest_seed_notice(
            msg
          )
        ) {
          
          invokeRestart(
            "muffleWarning"
          )
        }
        
        # Every other warning is retained verbatim.
        record_condition(
          severity =
            "warning",
          
          stage =
            stage,
          
          model_name =
            model_name,
          
          h =
            h,
          
          term_name =
            term_name,
          
          message =
            msg
        )
        
        invokeRestart(
          "muffleWarning"
        )
      }
    )
  }
  
  
  # ============================================================
  # 17. Historical p-value extraction
  # ============================================================
  
  extract_boot_p <- function(
    boot_obj
  ) {
    
    if (
      "p_val" %in%
      names(
        boot_obj
      )
    ) {
      
      return(
        as.numeric(
          boot_obj$p_val[[1]]
        )
      )
    }
    
    
    if (
      "p.value" %in%
      names(
        boot_obj
      )
    ) {
      
      return(
        as.numeric(
          boot_obj$p.value[[1]]
        )
      )
    }
    
    
    if (
      "p_val" %in%
      names(
        attributes(
          boot_obj
        )
      )
    ) {
      
      return(
        as.numeric(
          attributes(
            boot_obj
          )$p_val[[1]]
        )
      )
    }
    
    
    NA_real_
  }
  
  
  # ============================================================
  # 18. Wild-bootstrap runner
  #
  # Scientific specification is unchanged.
  #
  # Implementation controls are now explicitly frozen:
  #   sampling = dqrng
  #   engine   = R
  #   nthreads = 1
  #   conf_int = FALSE
  #
  # conf_int=FALSE disables only unused confidence inversion.
  # ============================================================
  
  run_wild <- function(
    lp_data,
    h,
    model_name,
    term_name,
    formula_obj
  ) {
    
    stop_check(
      nrow(
        lp_data
      ) > 0L,
      paste0(
        "No LP observations for ",
        model_name,
        ", h=",
        h
      )
    )
    
    
    mod <- capture_warnings(
      
      feols(
        formula_obj,
        data = lp_data,
        cluster = ~ iso3
      ),
      
      stage =
        "feols_working_model",
      
      model_name =
        model_name,
      
      h =
        h,
      
      term_name =
        term_name
    )
    
    
    stop_check(
      term_name %in%
        names(
          coef(
            mod
          )
        ),
      paste0(
        "Required coefficient missing from fitted model: ",
        model_name,
        ", h=",
        h,
        ", term=",
        term_name
      )
    )
    
    
    stop_check(
      as.integer(
        nobs(
          mod
        )
      ) ==
        nrow(
          lp_data
        ),
      paste0(
        "feols altered the frozen estimation support for ",
        model_name,
        ", h=",
        h,
        "."
      )
    )
    
    
    boot_error <- NA_character_
    
    
    boot <- tryCatch(
      
      capture_warnings(
        
        boottest(
          mod,
          clustid = "iso3",
          param = term_name,
          B = B_BOOT,
          type = "rademacher",
          sampling = BOOTTEST_SAMPLING_FROZEN,
          engine = BOOTTEST_ENGINE_FROZEN,
          nthreads = BOOTTEST_NTHREADS_FROZEN,
          conf_int = BOOTTEST_CONF_INT_FROZEN
        ),
        
        stage =
          "boottest",
        
        model_name =
          model_name,
        
        h =
          h,
        
        term_name =
          term_name
      ),
      
      error = function(e) {
        
        boot_error <<- conditionMessage(
          e
        )
        
        record_condition(
          severity =
            "error",
          
          stage =
            "boottest",
          
          model_name =
            model_name,
          
          h =
            h,
          
          term_name =
            term_name,
          
          message =
            boot_error
        )
        
        NULL
      }
    )
    
    
    boot_p <- if (
      is.null(
        boot
      )
    ) {
      
      NA_real_
      
    } else {
      
      extract_boot_p(
        boot
      )
    }
    
    
    if (
      !is.null(
        boot
      ) &&
      is.na(
        boot_p
      )
    ) {
      
      record_condition(
        severity =
          "error",
        
        stage =
          "bootstrap_p_extraction",
        
        model_name =
          model_name,
        
        h =
          h,
        
        term_name =
          term_name,
        
        message =
          paste0(
            "boottest succeeded but bootstrap p-value ",
            "could not be extracted."
          )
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
        term_name,
      
      estimate =
        as.numeric(
          coef(
            mod
          )[
            term_name
          ]
        ),
      
      country_cluster_se =
        as.numeric(
          se(
            mod
          )[
            term_name
          ]
        ),
      
      country_cluster_p =
        as.numeric(
          pvalue(
            mod
          )[
            term_name
          ]
        ),
      
      wild_bootstrap_p =
        boot_p,
      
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
      
      B =
        B_BOOT,
      
      country_cluster_role =
        "diagnostic_only_not_baseline"
    )
  }
  
  
  # ============================================================
  # 19. Bootstrap RNG starts HERE
  #
  # No random call is permitted before this point.
  #
  # Preserve one global sequence:
  #   h0 B1 -> h0 B2 -> h1 B1 -> h1 B2 -> ... -> h12 B2
  #
  # Do NOT reset RNG separately by horizon/model.
  # ============================================================
  
  set.seed(
    BOOT_SEED
  )
  
  dqrng::dqset.seed(
    BOOT_SEED
  )
  
  
  # ============================================================
  # 20. Run h = 0:12
  # ============================================================
  
  results <- lapply(
    HORIZONS,
    function(h) {
      
      lp_data <- lp_data_by_h[[
        as.character(
          h
        )
      ]]
      
      
      res_b1 <- run_wild(
        lp_data =
          lp_data,
        
        h =
          h,
        
        model_name =
          "Model_B1_oil_supply_x_energy_exposure",
        
        term_name =
          "oil_supply_z_x_exposure_lag1y_z",
        
        formula_obj =
          FML_B1
      )
      
      
      res_b2_triple <- run_wild(
        lp_data =
          lp_data,
        
        h =
          h,
        
        model_name =
          "Model_B2_oil_supply_x_energy_exposure_x_GPT",
        
        term_name =
          "oil_supply_z_x_exposure_lag1y_z_x_gpt_z",
        
        formula_obj =
          FML_B2
      )
      
      
      bind_rows(
        res_b1,
        res_b2_triple
      )
    }
  )
  
  
  wild_results <- bind_rows(
    results
  ) %>%
    mutate(
      
      sig_country_cluster = case_when(
        country_cluster_p < 0.01 ~ "***",
        country_cluster_p < 0.05 ~ "**",
        country_cluster_p < 0.10 ~ "*",
        TRUE ~ ""
      ),
      
      sig_wild_bootstrap = case_when(
        wild_bootstrap_p < 0.01 ~ "***",
        wild_bootstrap_p < 0.05 ~ "**",
        wild_bootstrap_p < 0.10 ~ "*",
        TRUE ~ ""
      )
    ) %>%
    arrange(
      model,
      term,
      horizon
    )
  
  
  # ============================================================
  # 21. Final bootstrap completeness gates
  # ============================================================
  
  stop_check(
    nrow(
      wild_results
    ) == 26L,
    paste0(
      "Expected 26 key-term results; observed ",
      nrow(
        wild_results
      )
    )
  )
  
  
  stop_check(
    !anyNA(
      wild_results$estimate
    ),
    "At least one point estimate is missing."
  )
  
  
  stop_check(
    !anyNA(
      wild_results$wild_bootstrap_p
    ),
    paste0(
      "At least one wild-bootstrap p-value is missing. ",
      "Check condition log."
    )
  )
  
  
  stop_check(
    all(
      wild_results$B ==
        B_BOOT
    ),
    "Bootstrap replication count differs from B=9,999."
  )
  
  
  stop_check(
    all(
      wild_results$n_countries ==
        20L
    ),
    "At least one fitted model does not contain 20 countries."
  )
  
  
  # ============================================================
  # 22. Re-check fitted-model support against R2_9_00
  # ============================================================
  
  for (h in HORIZONS) {
    
    expected <- contract %>%
      filter(
        horizon == h
      )
    
    
    got <- wild_results %>%
      filter(
        horizon == h
      )
    
    
    stop_check(
      nrow(
        got
      ) == 2L,
      paste0(
        "Expected B1 and B2 result at h=",
        h
      )
    )
    
    
    stop_check(
      all(
        got$n_obs ==
          as.integer(
            expected$n_obs[[1]]
          )
      ),
      paste0(
        "Fitted n_obs differs from contract at h=",
        h
      )
    )
    
    
    stop_check(
      all(
        got$n_countries ==
          as.integer(
            expected$n_countries[[1]]
          )
      ),
      paste0(
        "Fitted n_countries differs from contract at h=",
        h
      )
    )
    
    
    stop_check(
      all(
        got$n_months ==
          as.integer(
            expected$n_months[[1]]
          )
      ),
      paste0(
        "Fitted n_months differs from contract at h=",
        h
      )
    )
  }
  
  
  # ============================================================
  # 23. Baseline point-estimate reproduction
  # ============================================================
  
  get_baseline_estimate <- function(
    h,
    term_name,
    model_marker
  ) {
    
    x <- baseline_results %>%
      filter(
        horizon == h,
        term == term_name
      )
    
    
    if (
      "model" %in%
      names(
        x
      )
    ) {
      
      x <- x %>%
        filter(
          grepl(
            model_marker,
            model,
            fixed = TRUE
          )
        )
    }
    
    
    vals <- unique(
      as.numeric(
        x$estimate[
          !is.na(
            x$estimate
          )
        ]
      )
    )
    
    
    stop_check(
      length(
        vals
      ) == 1L,
      paste0(
        "Could not identify a unique frozen baseline estimate for ",
        model_marker,
        ", h=",
        h,
        ", term=",
        term_name,
        "."
      )
    )
    
    
    vals[[1]]
  }
  
  
  baseline_compare <- wild_results %>%
    rowwise() %>%
    mutate(
      
      baseline_model_marker =
        ifelse(
          grepl(
            "Model_B1",
            model,
            fixed = TRUE
          ),
          "Model_B1",
          "Model_B2"
        ),
      
      baseline_estimate =
        get_baseline_estimate(
          h =
            horizon,
          
          term_name =
            term,
          
          model_marker =
            baseline_model_marker
        ),
      
      absolute_difference =
        abs(
          estimate -
            baseline_estimate
        ),
      
      tolerance =
        BASELINE_ESTIMATE_TOL,
      
      pass =
        absolute_difference <=
        tolerance
    ) %>%
    ungroup() %>%
    select(
      model,
      horizon,
      term,
      estimate,
      baseline_estimate,
      absolute_difference,
      tolerance,
      pass
    )
  
  
  stop_check(
    all(
      baseline_compare$pass
    ),
    paste0(
      "At least one wild working-model point estimate does not ",
      "reproduce authoritative baseline Model B within tolerance."
    )
  )
  
  
  # ============================================================
  # 24. Condition log
  #
  # Scope:
  #   - one-way country-cluster working-model warnings
  #   - boottest warnings/errors
  #
  # Excluded by explicit rule:
  #   - fwildclusterboot session-dependent seed migration warning
  #
  # conf_int=FALSE means unused CI inversion is not requested.
  #
  # Not covered here:
  #   - authoritative baseline two-way VCOV warning provenance
  # ============================================================
  
  if (
    length(
      condition_records
    ) == 0L
  ) {
    
    condition_log <- tibble(
      severity = character(),
      stage = character(),
      model = character(),
      horizon = integer(),
      term = character(),
      message = character()
    )
    
  } else {
    
    condition_log <- bind_rows(
      condition_records
    )
  }
  
  
  n_warning <- sum(
    condition_log$severity ==
      "warning"
  )
  
  
  n_error <- sum(
    condition_log$severity ==
      "error"
  )
  
  
  stop_check(
    n_error == 0L,
    paste0(
      "Final wild-bootstrap run contains ",
      n_error,
      " recorded error condition(s)."
    )
  )
  
  
  # ============================================================
  # 25. Output paths
  # ============================================================
  
  OUT_DIR <- file.path(
    ROOT,
    "results",
    "tables"
  )
  
  
  OUT_WILD <- file.path(
    OUT_DIR,
    "model_b_wild_bootstrap.csv"
  )
  
  
  OUT_SAMPLE_CHECK <- file.path(
    OUT_DIR,
    "model_b_wild_bootstrap_sample_check.csv"
  )
  
  
  OUT_BASELINE_CHECK <- file.path(
    OUT_DIR,
    "model_b_wild_bootstrap_baseline_estimate_check.csv"
  )
  
  
  OUT_CONDITIONS <- file.path(
    OUT_DIR,
    "model_b_wild_bootstrap_conditions.csv"
  )
  
  
  OUT_AUDIT <- file.path(
    OUT_DIR,
    "model_b_wild_bootstrap_audit.csv"
  )
  
  
  # ============================================================
  # 26. Write deterministic outputs
  # ============================================================
  
  wild_sha256 <- write_csv_identity_safe(
    wild_results,
    OUT_WILD
  )
  
  
  sample_check_sha256 <- write_csv_identity_safe(
    sample_checks,
    OUT_SAMPLE_CHECK
  )
  
  
  baseline_check_sha256 <- write_csv_identity_safe(
    baseline_compare,
    OUT_BASELINE_CHECK
  )
  
  
  conditions_sha256 <- write_csv_identity_safe(
    condition_log,
    OUT_CONDITIONS
  )
  
  
  # ============================================================
  # 27. Deterministic audit
  # ============================================================
  
  audit <- tibble(
    
    audit_schema =
      "R2_9_01_wild_bootstrap_post_v4_reproducible_engine_no_ci",
    
    
    producer =
      SCRIPT_REL,
    
    producer_sha256 =
      PRODUCER_SHA256,
    
    
    baseline_script =
      BASELINE_SCRIPT_REL,
    
    baseline_script_sha256 =
      EXPECTED_BASELINE_SCRIPT_SHA256,
    
    
    historical_pre_wild_script =
      PRE_WILD_SCRIPT_REL,
    
    historical_pre_wild_script_sha256 =
      EXPECTED_PRE_WILD_SCRIPT_SHA256,
    
    
    historical_pre_wild_result =
      PRE_WILD_RESULT_REL,
    
    historical_pre_wild_result_sha256 =
      RECORDED_PRE_WILD_RESULT_SHA256,
    
    
    historical_pre_reproducibility =
      "NOT GUARANTEED",
    
    historical_pre_rng_note =
      paste0(
        "Historical 08b set only base-R set.seed(). ",
        "The loaded fwildclusterboot 0.14.3 implementation ",
        "uses dqrng sampling, which also requires dqset.seed() ",
        "for deterministic bootstrap-weight generation."
      ),
    
    
    post_panel =
      PANEL_REL,
    
    post_panel_sha256 =
      EXPECTED_PANEL_SHA256,
    
    
    baseline_results =
      BASELINE_RESULTS_REL,
    
    baseline_results_sha256 =
      EXPECTED_BASELINE_RESULTS_SHA256,
    
    
    r2_9_00_script =
      R2_9_00_SCRIPT_REL,
    
    r2_9_00_script_sha256 =
      EXPECTED_R2_9_00_SCRIPT_SHA256,
    
    
    sample_contract =
      CONTRACT_REL,
    
    sample_contract_sha256 =
      EXPECTED_CONTRACT_SHA256,
    
    
    sample_keys =
      KEYS_REL,
    
    sample_keys_sha256 =
      EXPECTED_KEYS_SHA256,
    
    
    sample_contract_audit_sha256 =
      EXPECTED_CONTRACT_AUDIT_SHA256,
    
    
    horizons =
      "0:12",
    
    B =
      B_BOOT,
    
    
    base_r_seed =
      BOOT_SEED,
    
    dqrng_seed =
      BOOT_SEED,
    
    
    cluster =
      "iso3",
    
    wild_weights =
      "rademacher",
    
    
    working_model_vcov =
      "one-way country cluster: cluster = ~ iso3",
    
    working_model_vcov_role =
      "diagnostic_only_not_baseline",
    
    baseline_inference =
      "two-way country x month clustering from authoritative Model B",
    
    
    boottest_call =
      paste0(
        "boottest(mod, clustid='iso3', param=term, ",
        "B=9999, type='rademacher', sampling='dqrng', ",
        "engine='R', nthreads=1, conf_int=FALSE)"
      ),
    
    
    boottest_defaults_source =
      "formals(getS3method('boottest','fixest')) at runtime",
    
    
    boottest_default_impose_null =
      BOOTTEST_DEFAULT_IMPOSE_NULL,
    
    boottest_default_p_val_type =
      BOOTTEST_DEFAULT_P_VAL_TYPE,
    
    boottest_default_bootstrap_type =
      BOOTTEST_DEFAULT_BOOTSTRAP_TYPE,
    
    boottest_default_ssc =
      BOOTTEST_DEFAULT_SSC,
    
    boottest_default_engine =
      BOOTTEST_DEFAULT_ENGINE,
    
    boottest_default_nthreads =
      BOOTTEST_DEFAULT_NTHREADS,
    
    boottest_default_sampling_formal =
      BOOTTEST_DEFAULT_SAMPLING_EXPR,
    
    boottest_default_conf_int =
      BOOTTEST_DEFAULT_CONF_INT,
    
    
    boottest_runtime_default_engine =
      BOOTTEST_ENGINE_RUNTIME_DEFAULT,
    
    boottest_runtime_default_nthreads =
      BOOTTEST_NTHREADS_RUNTIME_DEFAULT,
    
    boottest_runtime_default_sampling =
      BOOTTEST_SAMPLING_EFFECTIVE_DEFAULT,
    
    
    boottest_engine_frozen =
      BOOTTEST_ENGINE_FROZEN,
    
    boottest_nthreads_frozen =
      BOOTTEST_NTHREADS_FROZEN,
    
    boottest_sampling_frozen =
      BOOTTEST_SAMPLING_FROZEN,
    
    boottest_conf_int_frozen =
      BOOTTEST_CONF_INT_FROZEN,
    
    
    boottest_session_seed_notice_policy =
      paste0(
        "fwildclusterboot session-dependent seeding migration ",
        "warning is excluded from deterministic warning logging; ",
        "reproducibility is governed by explicit sampling/engine/",
        "thread settings, set.seed(), dqrng::dqset.seed(), and ",
        "repeat-run output identity."
      ),
    
    
    ci_inversion_policy =
      paste0(
        "Wild-bootstrap confidence intervals are not used in this ",
        "project; conf_int=FALSE disables unused confidence inversion ",
        "while retaining the wild-bootstrap hypothesis test and p-value."
      ),
    
    
    fixest_version =
      FIXEST_VERSION,
    
    fwildclusterboot_version =
      FWILD_VERSION,
    
    dqrng_version =
      DQRNG_VERSION,
    
    
    exact_sample_gate =
      "13/13 horizons PASS against R2_9_00 exact iso3-month keys",
    
    
    baseline_estimate_gate =
      paste0(
        "26/26 point estimates reproduce authoritative baseline ",
        "within tolerance ",
        sprintf(
          "%.0e",
          BASELINE_ESTIMATE_TOL
        )
      ),
    
    
    condition_log_scope =
      paste0(
        "one-way country-cluster working-model and boottest ",
        "warnings/errors only; session-dependent fwildclusterboot ",
        "seed migration warning excluded; authoritative two-way ",
        "baseline VCOV warnings audited separately"
      ),
    
    
    baseline_two_way_vcov_warning_audit =
      "NOT COVERED BY R2_9_01; separate R2.9 task",
    
    
    repeat_run_requirement =
      paste0(
        "Run FINAL twice without changing producer or inputs; ",
        "all primary output SHA256 values and audit SHA256 ",
        "must be identical."
      ),
    
    
    n_recorded_warnings =
      as.integer(
        n_warning
      ),
    
    n_recorded_errors =
      as.integer(
        n_error
      ),
    
    
    output_wild_sha256 =
      wild_sha256,
    
    output_sample_check_sha256 =
      sample_check_sha256,
    
    output_baseline_check_sha256 =
      baseline_check_sha256,
    
    output_conditions_sha256 =
      conditions_sha256,
    
    
    status =
      "PASS"
  )
  
  
  audit_sha256 <- write_csv_identity_safe(
    audit,
    OUT_AUDIT
  )
  
  
  # ============================================================
  # 28. Final closeout
  # ============================================================
  
  cat(
    "\nR2.9-01 WILD BOOTSTRAP FINAL\n",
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
    "PRODUCER SHA256 | ",
    PRODUCER_SHA256,
    "\n",
    sep = ""
  )
  
  
  cat(
    "POST PANEL SHA256 | ",
    EXPECTED_PANEL_SHA256,
    "\n",
    sep = ""
  )
  
  
  cat(
    "SAMPLE CONTRACT SHA256 | ",
    EXPECTED_CONTRACT_SHA256,
    "\n",
    sep = ""
  )
  
  
  cat(
    "SAMPLE KEYS SHA256 | ",
    EXPECTED_KEYS_SHA256,
    "\n",
    sep = ""
  )
  
  
  cat(
    "HORIZON SAMPLE MATCH | 13/13 PASS\n"
  )
  
  
  cat(
    "BASELINE POINT-ESTIMATE MATCH | 26/26 PASS\n"
  )
  
  
  cat(
    "BOOTSTRAP REPLICATIONS | ",
    B_BOOT,
    "\n",
    sep = ""
  )
  
  
  cat(
    "BASE RNG SEED | ",
    BOOT_SEED,
    "\n",
    sep = ""
  )
  
  
  cat(
    "DQRNG SEED | ",
    BOOT_SEED,
    "\n",
    sep = ""
  )
  
  
  cat(
    "BOOTSTRAP CLUSTER | iso3\n"
  )
  
  
  cat(
    "BOOTSTRAP WEIGHTS | rademacher\n"
  )
  
  
  cat(
    "BOOTTEST SAMPLING | ",
    BOOTTEST_SAMPLING_FROZEN,
    "\n",
    sep = ""
  )
  
  
  cat(
    "BOOTTEST ENGINE | ",
    BOOTTEST_ENGINE_FROZEN,
    "\n",
    sep = ""
  )
  
  
  cat(
    "BOOTTEST NTHREADS | ",
    BOOTTEST_NTHREADS_FROZEN,
    "\n",
    sep = ""
  )
  
  
  cat(
    "BOOTTEST CONF_INT | ",
    BOOTTEST_CONF_INT_FROZEN,
    "\n",
    sep = ""
  )
  
  
  cat(
    "SESSION-ONLY SEED WARNING | excluded from deterministic warning log\n"
  )
  
  
  cat(
    "WORKING COUNTRY-CLUSTER SE/P | diagnostic only; NOT baseline inference\n"
  )
  
  
  cat(
    "BASELINE TWO-WAY VCOV WARNING AUDIT | separate R2.9 task\n"
  )
  
  
  cat(
    "RECORDED WARNINGS | ",
    n_warning,
    "\n",
    sep = ""
  )
  
  
  cat(
    "RECORDED ERRORS | ",
    n_error,
    "\n",
    sep = ""
  )
  
  
  cat(
    "WILD RESULT SHA256 | ",
    wild_sha256,
    "\n",
    sep = ""
  )
  
  
  cat(
    "SAMPLE CHECK SHA256 | ",
    sample_check_sha256,
    "\n",
    sep = ""
  )
  
  
  cat(
    "BASELINE CHECK SHA256 | ",
    baseline_check_sha256,
    "\n",
    sep = ""
  )
  
  
  cat(
    "CONDITION LOG SHA256 | ",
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
    "REPEAT-RUN DETERMINISM | PENDING second unchanged FINAL run\n"
  )
  
  
  cat(
    "MANUSCRIPT | UNCHANGED\n"
  )
  
  
  cat(
    "STATUS | model_b_wild_bootstrap FINAL PASS - repeat-run gate pending\n"
  )
  
  
  cat(
    "\nKEY RESULTS\n"
  )
  
  
  print(
    wild_results %>%
      select(
        model,
        horizon,
        term,
        estimate,
        wild_bootstrap_p,
        n_obs,
        n_countries,
        n_months,
        B
      ),
    n = Inf
  )
  
}