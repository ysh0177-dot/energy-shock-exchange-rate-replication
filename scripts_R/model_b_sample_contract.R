# ============================================================
# model_b_sample_contract.R
#
# Purpose
# -------
# Build and verify the authoritative horizon-by-horizon
# observation contract for baseline Model B.
#
# Launch mode
# -----------
#   - Rscript only
#
# This script DOES NOT:
#   - estimate Model B
#   - run wild cluster bootstrap
#   - run Driscoll-Kraay
#   - modify 08 / 08b / 08d
#   - modify manuscript text
#
# Scientific contract
# -------------------
# For h = 0:12:
#   - reproduce frozen Model B common B1/B2 support
#   - identify exact sorted iso3-date observations
#   - hash LF-delimited "ISO3|YYYY-MM" key sequence
#   - verify N = 5520 - 20*h
#   - verify countries = 20
#   - verify months = 276 - h
#   - verify balanced country support
#   - verify saved baseline Model B support
#
# HARD-GATED scientific prerequisites
# -----------------------------------
#   baseline Model B script
#   POST 20-country panel
#   frozen baseline Model B result file
#
# Historical PRE provenance only
# ------------------------------
#   08b wild PRE SHA
#   08d DK PRE SHA
#
# Frozen scientific outputs from first PASS
# -----------------------------------------
# contract:
#   986a4d0dd5b92734557956ef7e7fa834e80eadc3dc8b0e28e4fe3be4933afad6
#
# keys:
#   40931d24be9d2001b7aa48b389482c21d3676755cbf53c797fd00dd7234bcc17
#
# first-PASS audit:
#   32506dfe7d3d619e711a734da90133089efd248a866553386e8ce78a707d2f31
#
# first-PASS producer:
#   ddacfd4f1cad19066099d4fd38fb67fb6a8db1c39e85b9a00e7ce4cccf0b5126
#
# Audit migration rule
# --------------------
# The scientific contract and key files MUST remain byte-identical.
#
# Because this revision changes only launch/provenance handling,
# an existing first-PASS audit with the exact frozen SHA above may
# be archived once and replaced by the current producer's audit.
#
# Any other unexpected audit mismatch causes a hard stop.
# ============================================================


# ============================================================
# 0. Packages
# ============================================================

required_packages <- c(
  "readr",
  "dplyr",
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
  
  raw_bytes <- charToRaw(
    enc2utf8(txt)
  )
  
  tolower(
    digest::digest(
      raw_bytes,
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


write_audit_with_controlled_migration <- function(
    x,
    path,
    legacy_sha256,
    archive_path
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
  
  
  # ----------------------------------------------------------
  # No existing audit: normal promotion
  # ----------------------------------------------------------
  
  if (!file.exists(path)) {
    
    moved <- file.rename(
      tmp,
      path
    )
    
    stop_check(
      isTRUE(moved),
      paste0(
        "Could not promote audit output: ",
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
      "Audit SHA changed during promotion."
    )
    
    return(
      list(
        sha256 = final_sha,
        migration = "none"
      )
    )
  }
  
  
  existing_sha <- sha256_file(
    path
  )
  
  
  # ----------------------------------------------------------
  # Existing audit already equals current deterministic audit
  # ----------------------------------------------------------
  
  if (identical(
    existing_sha,
    candidate_sha
  )) {
    
    unlink(
      tmp
    )
    
    return(
      list(
        sha256 = existing_sha,
        migration = "none"
      )
    )
  }
  
  
  # ----------------------------------------------------------
  # Only the exact frozen first-PASS audit may be migrated
  # ----------------------------------------------------------
  
  stop_check(
    identical(
      existing_sha,
      legacy_sha256
    ),
    paste0(
      "Existing audit differs from both the current candidate ",
      "and the frozen first-PASS audit.\n",
      "Refusing migration.\n",
      "Path:        ",
      path,
      "\nExisting:    ",
      existing_sha,
      "\nLegacy PASS: ",
      legacy_sha256,
      "\nCandidate:   ",
      candidate_sha
    )
  )
  
  
  dir.create(
    dirname(archive_path),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  
  if (file.exists(archive_path)) {
    
    archive_sha <- sha256_file(
      archive_path
    )
    
    stop_check(
      identical(
        archive_sha,
        legacy_sha256
      ),
      paste0(
        "Existing archive copy has unexpected SHA256.\n",
        "Archive: ",
        archive_path,
        "\nObserved: ",
        archive_sha
      )
    )
    
  } else {
    
    copied <- file.copy(
      path,
      archive_path,
      overwrite = FALSE
    )
    
    stop_check(
      isTRUE(copied),
      paste0(
        "Could not archive frozen first-PASS audit: ",
        archive_path
      )
    )
    
    archive_sha <- sha256_file(
      archive_path
    )
    
    stop_check(
      identical(
        archive_sha,
        legacy_sha256
      ),
      paste0(
        "Archived first-PASS audit SHA mismatch.\n",
        "Expected: ",
        legacy_sha256,
        "\nObserved: ",
        archive_sha
      )
    )
  }
  
  
  removed <- file.remove(
    path
  )
  
  stop_check(
    isTRUE(removed),
    paste0(
      "Could not remove old audit after verified archive: ",
      path
    )
  )
  
  
  moved <- file.rename(
    tmp,
    path
  )
  
  if (!isTRUE(moved)) {
    
    restore_ok <- file.copy(
      archive_path,
      path,
      overwrite = FALSE
    )
    
    stop(
      paste0(
        "Could not promote new audit after archiving old audit.\n",
        "Recovery copy attempted: ",
        restore_ok
      ),
      call. = FALSE
    )
  }
  
  
  final_sha <- sha256_file(
    path
  )
  
  stop_check(
    identical(
      final_sha,
      candidate_sha
    ),
    "New audit SHA changed during controlled migration."
  )
  
  
  list(
    sha256 = final_sha,
    migration = "first_PASS_audit_archived_and_replaced"
  )
}


# ============================================================
# 2. Launch context / canonical producer identity
# ============================================================

launch_context <- get_launch_context()

LAUNCH_MODE <- launch_context$mode

LAUNCH_START_DIR <- launch_context$start_dir


ROOT <- launch_context$root


SCRIPT_REL <- (
  "scripts_R/model_b_sample_contract.R"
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
  file.exists(SCRIPT_PATH),
  paste0(
    "Canonical producer script not found: ",
    SCRIPT_PATH
  )
)

stop_check(
  identical(launch_context$file, SCRIPT_PATH),
  paste0("Launch file does not match canonical producer: ", SCRIPT_PATH)
)

PRODUCER_SHA256 <- sha256_file(
  SCRIPT_PATH
)


cat(
  "\nR2.9 LAUNCH / PRODUCER IDENTITY\n",
  "================================\n",
  sep = ""
)

cat(
  "LAUNCH MODE | ",
  LAUNCH_MODE,
  "\n",
  sep = ""
)

cat(
  "LAUNCH START DIR | ",
  LAUNCH_START_DIR,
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
  "CANONICAL PRODUCER | ",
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

PANEL_REL <- (
  "data/model_data/panel_monthly_main_20c.csv"
)

BASELINE_RESULTS_REL <- (
  "results/tables/panel_lp_model_b_20c_irf_key_terms.csv"
)


EXPECTED_BASELINE_SCRIPT_SHA256 <- (
  "42b9f9f2c0e4562e03c0e101b26c5a44dea5747270cd4661443766ec8a10dde9"
)

EXPECTED_PANEL_SHA256 <- (
  "63e4f97da912ca67e3e44f2312c3c7372baf4c054fb209c8203af72455dde68e"
)

EXPECTED_BASELINE_RESULTS_SHA256 <- (
  "8f3731f6ead63795f85e87503d14d70dfbe307fedba78d0a8c34153dcccd6a78"
)


# ------------------------------------------------------------
# Historical PRE identities only; NOT current hard gates
# ------------------------------------------------------------

WILD_PRE_SCRIPT_REL <- (
  "scripts_R/08b_panel_lp_model_b_wild_bootstrap.R"
)

DK_PRE_SCRIPT_REL <- (
  "scripts_R/08d_panel_lp_model_b_driscoll_kraay.R"
)

RECORDED_WILD_PRE_SCRIPT_SHA256 <- (
  "5bb4972c883532ba5763e0d911a39e18bb3270dd1143d96f906de62c8599d7d4"
)

RECORDED_DK_PRE_SCRIPT_SHA256 <- (
  "045d620ba5727c13faa7a70f43a4df7012c8b513585c6c7e74493df54f5a479f"
)


# ------------------------------------------------------------
# Frozen first-PASS R2_9_00 identities
# ------------------------------------------------------------

FIRST_PASS_PRODUCER_SHA256 <- (
  "ddacfd4f1cad19066099d4fd38fb67fb6a8db1c39e85b9a00e7ce4cccf0b5126"
)

EXPECTED_CONTRACT_SHA256 <- (
  "986a4d0dd5b92734557956ef7e7fa834e80eadc3dc8b0e28e4fe3be4933afad6"
)

EXPECTED_KEYS_SHA256 <- (
  "40931d24be9d2001b7aa48b389482c21d3676755cbf53c797fd00dd7234bcc17"
)

FIRST_PASS_AUDIT_SHA256 <- (
  "32506dfe7d3d619e711a734da90133089efd248a866553386e8ce78a707d2f31"
)


BASELINE_SCRIPT <- file.path(
  ROOT,
  BASELINE_SCRIPT_REL
)

PANEL_FILE <- file.path(
  ROOT,
  PANEL_REL
)

BASELINE_RESULTS_FILE <- file.path(
  ROOT,
  BASELINE_RESULTS_REL
)


identity_gates <- list(
  
  baseline_script = c(
    path = BASELINE_SCRIPT,
    expected = EXPECTED_BASELINE_SCRIPT_SHA256
  ),
  
  panel = c(
    path = PANEL_FILE,
    expected = EXPECTED_PANEL_SHA256
  ),
  
  baseline_results = c(
    path = BASELINE_RESULTS_FILE,
    expected = EXPECTED_BASELINE_RESULTS_SHA256
  )
)


cat(
  "\nR2.9 PREREQUISITE IDENTITY GATES\n",
  "================================\n",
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
  
  expected <- item[["expected"]]
  
  stop_check(
    identical(
      observed,
      expected
    ),
    paste0(
      nm,
      " SHA256 mismatch.\n",
      "Expected: ",
      expected,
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


cat(
  "\nHISTORICAL PRE IDENTITIES - RECORD ONLY, NOT GATES\n",
  "==================================================\n",
  sep = ""
)

cat(
  "08b wild PRE | ",
  RECORDED_WILD_PRE_SCRIPT_SHA256,
  "\n",
  sep = ""
)

cat(
  "08d DK PRE   | ",
  RECORDED_DK_PRE_SCRIPT_SHA256,
  "\n",
  sep = ""
)


# ============================================================
# 4. Frozen sample definition
# ============================================================

HORIZONS <- 0:12


EXPECTED_COUNTRIES <- sort(
  c(
    "AUS",
    "BRA",
    "CAN",
    "CHL",
    "COL",
    "GBR",
    "IDN",
    "IND",
    "JPN",
    "KAZ",
    "KOR",
    "MEX",
    "NOR",
    "NZL",
    "PER",
    "PHL",
    "POL",
    "THA",
    "TUR",
    "ZAF"
  )
)


EXPECTED_N_COUNTRIES <- 20L


EXPECTED_MAIN_MONTHS <- seq.Date(
  from = as.Date("2001-01-01"),
  to = as.Date("2023-12-01"),
  by = "month"
)


EXPECTED_MAIN_MONTH_IDS <- format(
  EXPECTED_MAIN_MONTHS,
  "%Y-%m"
)


EXPECTED_N_MONTHS <- 276L


EXPECTED_MAIN_ROWS <- (
  EXPECTED_N_COUNTRIES *
    EXPECTED_N_MONTHS
)


REQUIRED_COLUMNS <- c(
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
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z"
)


# ============================================================
# 5. Read authoritative POST panel
# ============================================================

panel_raw <- readr::read_csv(
  PANEL_FILE,
  show_col_types = FALSE,
  progress = FALSE
)


missing_columns <- setdiff(
  REQUIRED_COLUMNS,
  names(panel_raw)
)


stop_check(
  length(missing_columns) == 0L,
  paste0(
    "Required column(s) missing from POST panel: ",
    paste(
      missing_columns,
      collapse = ", "
    )
  )
)


panel <- panel_raw %>%
  mutate(
    iso3 = as.character(
      iso3
    ),
    date = as.Date(
      date
    ),
    model_ready_main = as.integer(
      model_ready_main
    )
  )


stop_check(
  !anyNA(
    panel$date
  ),
  "Date parsing produced NA values."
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
  nrow(duplicate_keys) == 0L,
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
  nrow(main_sample) ==
    EXPECTED_MAIN_ROWS,
  paste0(
    "Main sample row count mismatch.\n",
    "Expected: ",
    EXPECTED_MAIN_ROWS,
    "\nObserved: ",
    nrow(main_sample)
  )
)


observed_countries <- sort(
  unique(
    main_sample$iso3
  )
)


stop_check(
  identical(
    observed_countries,
    EXPECTED_COUNTRIES
  ),
  paste0(
    "Main sample country set mismatch.\n",
    "Observed: ",
    paste(
      observed_countries,
      collapse = ", "
    )
  )
)


observed_main_month_ids <- sort(
  unique(
    format(
      main_sample$date,
      "%Y-%m"
    )
  )
)


stop_check(
  identical(
    observed_main_month_ids,
    EXPECTED_MAIN_MONTH_IDS
  ),
  paste0(
    "Main sample month support mismatch.\n",
    "Expected 2001-01 through 2023-12."
  )
)


main_country_counts <- main_sample %>%
  count(
    iso3,
    name = "n"
  )


stop_check(
  all(
    main_country_counts$n ==
      EXPECTED_N_MONTHS
  ),
  paste0(
    "Main sample is not balanced at ",
    EXPECTED_N_MONTHS,
    " months per country."
  )
)


# ============================================================
# 6. Frozen Model B horizon support constructor
#
# Mirrors authoritative baseline Model B.
#
# Explicit !is.na(ln_exr_lag1) is retained even though
# !is.na(lp_response) already implies it, so that the support
# rule remains visibly aligned with the baseline script.
# ============================================================

make_model_b_sample <- function(
    main_sample_data,
    h
) {
  
  stop_check(
    h %in% HORIZONS,
    paste0(
      "Unexpected horizon: ",
      h
    )
  )
  
  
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
# 7. Build exact horizon contract
# ============================================================

contract_rows <- vector(
  "list",
  length(HORIZONS)
)


key_rows <- vector(
  "list",
  length(HORIZONS)
)


for (i in seq_along(
  HORIZONS
)) {
  
  h <- HORIZONS[[i]]
  
  
  lp_data <- make_model_b_sample(
    main_sample,
    h
  )
  
  
  expected_n_months <- (
    EXPECTED_N_MONTHS -
      h
  )
  
  
  expected_n_obs <- (
    EXPECTED_N_COUNTRIES *
      expected_n_months
  )
  
  
  expected_month_ids <- (
    EXPECTED_MAIN_MONTH_IDS[
      seq_len(
        expected_n_months
      )
    ]
  )
  
  
  # ----------------------------------------------------------
  # Exact sample gates
  # ----------------------------------------------------------
  
  stop_check(
    nrow(lp_data) ==
      expected_n_obs,
    paste0(
      "h=",
      h,
      ": n_obs mismatch.\n",
      "Expected: ",
      expected_n_obs,
      "\nObserved: ",
      nrow(lp_data)
    )
  )
  
  
  countries_h <- sort(
    unique(
      lp_data$iso3
    )
  )
  
  
  stop_check(
    identical(
      countries_h,
      EXPECTED_COUNTRIES
    ),
    paste0(
      "h=",
      h,
      ": country set mismatch."
    )
  )
  
  
  month_ids_h <- sort(
    unique(
      format(
        lp_data$date,
        "%Y-%m"
      )
    )
  )
  
  
  stop_check(
    identical(
      month_ids_h,
      expected_month_ids
    ),
    paste0(
      "h=",
      h,
      ": month support mismatch."
    )
  )
  
  
  counts_h <- lp_data %>%
    count(
      iso3,
      name = "n"
    )
  
  
  stop_check(
    all(
      counts_h$n ==
        expected_n_months
    ),
    paste0(
      "h=",
      h,
      ": unequal country row counts."
    )
  )
  
  
  duplicate_h <- lp_data %>%
    count(
      iso3,
      date,
      name = "n"
    ) %>%
    filter(
      n != 1L
    )
  
  
  stop_check(
    nrow(duplicate_h) == 0L,
    paste0(
      "h=",
      h,
      ": duplicate iso3-date key detected."
    )
  )
  
  
  # ----------------------------------------------------------
  # Canonical key rule
  #
  # sort iso3,date
  # key = ISO3|YYYY-MM
  # UTF-8
  # LF delimiter
  # final LF included
  # ----------------------------------------------------------
  
  sample_keys <- paste0(
    lp_data$iso3,
    "|",
    format(
      lp_data$date,
      "%Y-%m"
    )
  )
  
  
  sample_key_sha256 <- sha256_lines_lf(
    sample_keys
  )
  
  
  first_date <- min(
    lp_data$date
  )
  
  
  last_date <- max(
    lp_data$date
  )
  
  
  contract_rows[[i]] <- data.frame(
    
    horizon =
      as.integer(h),
    
    n_obs =
      as.integer(
        nrow(lp_data)
      ),
    
    n_countries =
      as.integer(
        length(countries_h)
      ),
    
    n_months =
      as.integer(
        length(month_ids_h)
      ),
    
    min_rows_per_country =
      as.integer(
        min(counts_h$n)
      ),
    
    max_rows_per_country =
      as.integer(
        max(counts_h$n)
      ),
    
    first_date =
      format(
        first_date,
        "%Y-%m-%d"
      ),
    
    last_date =
      format(
        last_date,
        "%Y-%m-%d"
      ),
    
    first_month =
      min(month_ids_h),
    
    last_month =
      max(month_ids_h),
    
    sample_key_sha256 =
      sample_key_sha256,
    
    stringsAsFactors = FALSE
  )
  
  
  key_rows[[i]] <- data.frame(
    
    horizon =
      as.integer(h),
    
    iso3 =
      lp_data$iso3,
    
    date =
      format(
        lp_data$date,
        "%Y-%m-%d"
      ),
    
    sample_key =
      sample_keys,
    
    stringsAsFactors = FALSE
  )
}


contract <- bind_rows(
  contract_rows
) %>%
  arrange(
    horizon
  )


sample_keys_long <- bind_rows(
  key_rows
) %>%
  arrange(
    horizon,
    iso3,
    date
  )


# ============================================================
# 8. Verify against frozen saved baseline Model B results
# ============================================================

baseline_results <- readr::read_csv(
  BASELINE_RESULTS_FILE,
  show_col_types = FALSE,
  progress = FALSE
)


required_baseline_result_columns <- c(
  "horizon",
  "n_obs"
)


missing_baseline_columns <- setdiff(
  required_baseline_result_columns,
  names(baseline_results)
)


stop_check(
  length(missing_baseline_columns) == 0L,
  paste0(
    "Frozen baseline result file lacks required columns: ",
    paste(
      missing_baseline_columns,
      collapse = ", "
    )
  )
)


for (h in HORIZONS) {
  
  expected_row <- contract %>%
    filter(
      horizon == h
    )
  
  
  baseline_h <- baseline_results %>%
    filter(
      horizon == h
    )
  
  
  stop_check(
    nrow(baseline_h) > 0L,
    paste0(
      "Frozen baseline results contain no row for h=",
      h
    )
  )
  
  
  saved_n_obs <- unique(
    as.integer(
      baseline_h$n_obs[
        !is.na(
          baseline_h$n_obs
        )
      ]
    )
  )
  
  
  stop_check(
    length(saved_n_obs) == 1L,
    paste0(
      "Frozen baseline results have non-unique n_obs at h=",
      h
    )
  )
  
  
  stop_check(
    identical(
      saved_n_obs[[1]],
      expected_row$n_obs[[1]]
    ),
    paste0(
      "Frozen baseline n_obs disagrees with reconstructed ",
      "exact support at h=",
      h,
      "."
    )
  )
  
  
  if (
    "n_months" %in%
    names(baseline_h)
  ) {
    
    saved_n_months <- unique(
      as.integer(
        baseline_h$n_months[
          !is.na(
            baseline_h$n_months
          )
        ]
      )
    )
    
    
    stop_check(
      length(saved_n_months) == 1L,
      paste0(
        "Frozen baseline results have non-unique n_months at h=",
        h
      )
    )
    
    
    stop_check(
      identical(
        saved_n_months[[1]],
        expected_row$n_months[[1]]
      ),
      paste0(
        "Frozen baseline n_months disagrees at h=",
        h,
        "."
      )
    )
  }
  
  
  if (
    "n_countries" %in%
    names(baseline_h)
  ) {
    
    saved_n_countries <- unique(
      as.integer(
        baseline_h$n_countries[
          !is.na(
            baseline_h$n_countries
          )
        ]
      )
    )
    
    
    stop_check(
      length(saved_n_countries) == 1L,
      paste0(
        "Frozen baseline results have non-unique n_countries at h=",
        h
      )
    )
    
    
    stop_check(
      identical(
        saved_n_countries[[1]],
        expected_row$n_countries[[1]]
      ),
      paste0(
        "Frozen baseline n_countries disagrees at h=",
        h,
        "."
      )
    )
  }
}


# ============================================================
# 9. Final global contract gates
# ============================================================

stop_check(
  identical(
    contract$horizon,
    as.integer(HORIZONS)
  ),
  "Contract horizons are not exactly 0:12."
)


stop_check(
  identical(
    contract$n_obs,
    as.integer(
      EXPECTED_MAIN_ROWS -
        EXPECTED_N_COUNTRIES *
        HORIZONS
    )
  ),
  "Contract n_obs sequence is not 5520 - 20*h."
)


stop_check(
  identical(
    contract$n_months,
    as.integer(
      EXPECTED_N_MONTHS -
        HORIZONS
    )
  ),
  "Contract n_months sequence is not 276 - h."
)


stop_check(
  all(
    contract$n_countries ==
      EXPECTED_N_COUNTRIES
  ),
  "Contract does not retain 20 countries at every horizon."
)


stop_check(
  all(
    contract$min_rows_per_country ==
      contract$max_rows_per_country
  ),
  "Contract is not balanced within at least one horizon."
)


stop_check(
  nrow(sample_keys_long) ==
    sum(contract$n_obs),
  paste0(
    "Long sample-key row count does not equal ",
    "sum of horizon n_obs."
  )
)


# ============================================================
# 10. Output paths
# ============================================================

OUT_DIR <- file.path(
  ROOT,
  "extensions",
  "results",
  "tables"
)


OUT_CONTRACT <- file.path(
  ROOT,
  "results/tables/model_b_sample_contract.csv"
)


OUT_KEYS <- file.path(
  ROOT,
  "results/tables/model_b_sample_keys.csv"
)


OUT_AUDIT <- file.path(
  ROOT,
  "results/tables/model_b_sample_contract_audit.csv"
)


LEGACY_AUDIT_ARCHIVE <- file.path(
  ROOT,
  "extensions",
  "archive",
  "R2_9_00_pre_source_compat",
  paste0(
    "R2_9_model_b_sample_contract_audit_",
    "PRE_32506dfe.csv"
  )
)


# ============================================================
# 11. Write / verify frozen scientific outputs
# ============================================================

contract_sha256 <- write_csv_identity_safe(
  contract,
  OUT_CONTRACT
)


keys_sha256 <- write_csv_identity_safe(
  sample_keys_long,
  OUT_KEYS
)


stop_check(
  identical(
    contract_sha256,
    EXPECTED_CONTRACT_SHA256
  ),
  paste0(
    "Scientific contract SHA changed.\n",
    "Expected: ",
    EXPECTED_CONTRACT_SHA256,
    "\nObserved: ",
    contract_sha256
  )
)


stop_check(
  identical(
    keys_sha256,
    EXPECTED_KEYS_SHA256
  ),
  paste0(
    "Scientific sample-key SHA changed.\n",
    "Expected: ",
    EXPECTED_KEYS_SHA256,
    "\nObserved: ",
    keys_sha256
  )
)


# ============================================================
# 12. Current audit
#
# Runtime environment is printed to console rather than placed
# inside this deterministic audit. This ensures that Rscript
# versus RStudio/source launch mode cannot alter the audit bytes.
# ============================================================

audit <- data.frame(
  
  audit_schema =
    "R2_9_00_source_compatible_v2",
  
  producer =
    SCRIPT_REL,
  
  producer_sha256 =
    PRODUCER_SHA256,
  
  
  first_pass_producer_sha256 =
    FIRST_PASS_PRODUCER_SHA256,
  
  
  baseline_script =
    BASELINE_SCRIPT_REL,
  
  baseline_script_sha256 =
    EXPECTED_BASELINE_SCRIPT_SHA256,
  
  
  authoritative_panel =
    PANEL_REL,
  
  authoritative_panel_sha256 =
    EXPECTED_PANEL_SHA256,
  
  
  frozen_baseline_results =
    BASELINE_RESULTS_REL,
  
  frozen_baseline_results_sha256 =
    EXPECTED_BASELINE_RESULTS_SHA256,
  
  
  wild_pre_script_historical =
    WILD_PRE_SCRIPT_REL,
  
  wild_pre_script_sha256_historical =
    RECORDED_WILD_PRE_SCRIPT_SHA256,
  
  
  dk_pre_script_historical =
    DK_PRE_SCRIPT_REL,
  
  dk_pre_script_sha256_historical =
    RECORDED_DK_PRE_SCRIPT_SHA256,
  
  
  historical_pre_identity_note =
    paste0(
      "08b/08d PRE hashes are provenance records only; ",
      "they are not contract hard gates."
    ),
  
  
  launch_compatibility_note =
    "Rscript launch required for the packaged producer.",
  
  
  support_rule =
    paste0(
      "model_ready_main==1; within-country lead; ",
      "explicit ln_exr_lag1 nonmissing check; ",
      "common B1/B2 complete-case support; horizons 0:12"
    ),
  
  
  key_rule =
    paste0(
      "sort iso3,date; key=ISO3|YYYY-MM; ",
      "UTF-8; LF-delimited; final LF included; SHA256"
    ),
  
  
  expected_main_rows =
    EXPECTED_MAIN_ROWS,
  
  expected_countries =
    EXPECTED_N_COUNTRIES,
  
  expected_months_h0 =
    EXPECTED_N_MONTHS,
  
  horizons =
    "0:12",
  
  
  contract_sha256 =
    contract_sha256,
  
  sample_keys_sha256 =
    keys_sha256,
  
  
  status =
    "PASS",
  
  stringsAsFactors = FALSE
)


audit_result <- write_audit_with_controlled_migration(
  x = audit,
  path = OUT_AUDIT,
  legacy_sha256 = FIRST_PASS_AUDIT_SHA256,
  archive_path = LEGACY_AUDIT_ARCHIVE
)


audit_sha256 <- audit_result$sha256

audit_migration <- audit_result$migration


# ============================================================
# 13. Closeout
# ============================================================

cat(
  "\nR2.9 MODEL B EXACT-SAMPLE CONTRACT\n"
)

cat(
  "=================================\n"
)


cat(
  "LAUNCH MODE | ",
  LAUNCH_MODE,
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


cat(
  "\nHARD-GATED PREREQUISITES\n"
)


cat(
  "BASELINE SCRIPT SHA256 | ",
  EXPECTED_BASELINE_SCRIPT_SHA256,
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
  "BASELINE RESULTS SHA256 | ",
  EXPECTED_BASELINE_RESULTS_SHA256,
  "\n",
  sep = ""
)


cat(
  "\nHISTORICAL PRE IDENTITIES - NOT GATES\n"
)


cat(
  "WILD PRE SCRIPT SHA256 | ",
  RECORDED_WILD_PRE_SCRIPT_SHA256,
  "\n",
  sep = ""
)


cat(
  "DK PRE SCRIPT SHA256 | ",
  RECORDED_DK_PRE_SCRIPT_SHA256,
  "\n",
  sep = ""
)


cat(
  "\nHORIZON CONTRACT\n"
)


for (i in seq_len(
  nrow(contract)
)) {
  
  cat(
    sprintf(
      paste0(
        "h=%02d | n_obs=%d | countries=%d | months=%d | ",
        "%s to %s | key_sha256=%s\n"
      ),
      contract$horizon[[i]],
      contract$n_obs[[i]],
      contract$n_countries[[i]],
      contract$n_months[[i]],
      contract$first_month[[i]],
      contract$last_month[[i]],
      contract$sample_key_sha256[[i]]
    )
  )
}


cat(
  "\nCONTRACT FILE SHA256 | ",
  contract_sha256,
  "\n",
  sep = ""
)


cat(
  "KEY FILE SHA256 | ",
  keys_sha256,
  "\n",
  sep = ""
)


cat(
  "AUDIT FILE SHA256 | ",
  audit_sha256,
  "\n",
  sep = ""
)


cat(
  "AUDIT MIGRATION | ",
  audit_migration,
  "\n",
  sep = ""
)


cat(
  "\nRUNTIME INFORMATION - NOT PART OF DETERMINISTIC AUDIT\n"
)


cat(
  "R VERSION | ",
  as.character(
    getRversion()
  ),
  "\n",
  sep = ""
)


cat(
  "readr VERSION | ",
  as.character(
    packageVersion(
      "readr"
    )
  ),
  "\n",
  sep = ""
)


cat(
  "dplyr VERSION | ",
  as.character(
    packageVersion(
      "dplyr"
    )
  ),
  "\n",
  sep = ""
)


cat(
  "digest VERSION | ",
  as.character(
    packageVersion(
      "digest"
    )
  ),
  "\n",
  sep = ""
)


cat(
  "\nBASELINE SAVED N/SUPPORT CHECK | PASS\n"
)


cat(
  "BALANCED HORIZON SUPPORT | PASS\n"
)


cat(
  "FROZEN CONTRACT SHA CHECK | PASS\n"
)


cat(
  "FROZEN KEY SHA CHECK | PASS\n"
)


cat(
  "08b/08d PRE HASHES | historical record only; NOT gates\n"
)


cat(
  "MODEL ESTIMATION | NOT RUN\n"
)


cat(
  "WILD BOOTSTRAP | NOT RUN\n"
)


cat(
  "DRISCOLL-KRAAY | NOT RUN\n"
)


cat(
  "MANUSCRIPT | UNCHANGED\n"
)


cat(
  "STATUS | model_b_sample_contract PASS\n"
)