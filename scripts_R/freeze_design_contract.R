options(
  stringsAsFactors = FALSE,
  scipen = 999
)

# ============================================================
# R2_3_R2_4_00_freeze_design_contract.R
#
# PURPOSE
# -------
# Ex-ante construction / identification preflight for:
#
#   R2.3 Binary vs continuous exposure
#   R2.4 Functional-form / nonlinearity checks
#
# IMPORTANT
# ---------
# This producer DOES NOT estimate any outcome regression.
#
# It freezes and audits:
#   1. authoritative POST panel identity;
#   2. exact R2_9_00 horizon-specific support;
#   3. panel-native exporter_dummy provenance;
#   4. legacy raw-shock exporter interaction provenance;
#   5. current standardized-shock interaction identities;
#   6. h=0 monthly quintile cutoffs;
#   7. quintile support and country transitions;
#   8. Q1 / country-FE lower-order absorption provenance;
#   9. R2.3 continuous / binary / both identification;
#  10. R2.4 descriptive quintile focal-block identification;
#  11. R2.4 eight-restriction targeted linearity design;
#  12. R2.4 pooled exporter/importer split-slope identification.
#
# EXPECTED R2.4 RANK STRUCTURE
# ----------------------------
# Because Q1 membership is time-invariant at the country level
# on the frozen support:
#
#   Q1 + Q2 + Q3 + Q4 + Q5 = 1
#
# and Q1 belongs to the span of country fixed effects.
# Therefore:
#
#   Q2 + Q3 + Q4 + Q5 = 1 - Q1
#
# generates exactly one lower-order linear dependence with
# country fixed effects.
#
# This is NOT a failure of the focal shock interactions.
#
# Required:
#
#   descriptive lower-order/full rank deficiency = 1
#   descriptive Shock×Q2-Q5 added rank           = 4
#
#   formal lower-order/full rank deficiency      = 1
#   formal eight-deviation added rank             = 8
#
# Any loss of rank in a focal interaction block is a STOP.
#
# NO:
#   - outcome regression;
#   - coefficient estimation;
#   - p-value estimation;
#   - result-driven regrouping;
#   - re-standardization;
#   - spline;
#   - GPT/B2 extension.
# ============================================================


# ============================================================
# 0. Packages
# ============================================================

required_packages <- c(
  "readr",
  "dplyr",
  "tibble",
  "lubridate",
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
})


# ============================================================
# 1. Helpers
# ============================================================

stop_check <- function(
    condition,
    message_text
) {
  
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
      "Missing file: ",
      path
    )
  )
  
  digest::digest(
    file = path,
    algo = "sha256"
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
    object = charToRaw(
      payload
    ),
    algo = "sha256",
    serialize = FALSE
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
      "Could not create output: ",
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
      "Post-write SHA mismatch for: ",
      path
    )
  )
  
  final_sha
}


detect_script_path <- function() {
  file_args <- grep(
    "^--file=",
    commandArgs(trailingOnly = FALSE),
    value = TRUE
  )
  stop_check(
    length(file_args) == 1L,
    "Run this script with Rscript."
  )
  normalizePath(
    sub("^--file=", "", file_args),
    winslash = "/",
    mustWork = TRUE
  )
}


find_project_root <- function(start_path) {
  script_dir <- dirname(start_path)
  stop_check(
    identical(basename(script_dir), "scripts_R"),
    "Script must be in scripts_R."
  )
  dirname(script_dir)
}


parse_month_date <- function(x) {
  
  if (inherits(
    x,
    "Date"
  )) {
    return(
      x
    )
  }
  
  x <- as.character(
    x
  )
  
  out <- suppressWarnings(
    as.Date(
      x
    )
  )
  
  need_month <- is.na(
    out
  ) &
    grepl(
      "^\\d{4}-\\d{2}$",
      x
    )
  
  if (any(
    need_month
  )) {
    
    out[
      need_month
    ] <- as.Date(
      paste0(
        x[
          need_month
        ],
        "-01"
      )
    )
  }
  
  out
}


make_sample_key <- function(
    iso3,
    date
) {
  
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


assign_quintile <- function(
    x,
    cutoffs
) {
  
  as.character(
    cut(
      x,
      breaks = c(
        -Inf,
        cutoffs,
        Inf
      ),
      labels = paste0(
        "Q",
        1:5
      ),
      right = TRUE,
      include.lowest = TRUE
    )
  )
}


fmt17 <- function(x) {
  
  sprintf(
    "%.17g",
    as.numeric(
      x
    )
  )
}


RANK_TOL <- 1e-10


matrix_rank <- function(x) {
  
  qr(
    x,
    tol = RANK_TOL
  )$rank
}


build_design_matrix <- function(
    df,
    numeric_cols
) {
  
  stop_check(
    all(
      numeric_cols %in%
        names(
          df
        )
    ),
    paste0(
      "Missing design variable(s): ",
      paste(
        setdiff(
          numeric_cols,
          names(
            df
          )
        ),
        collapse = ", "
      )
    )
  )
  
  dd <- as.data.frame(
    df[
      numeric_cols
    ],
    stringsAsFactors = FALSE
  )
  
  for (nm in numeric_cols) {
    
    stop_check(
      is.numeric(
        dd[[nm]]
      ),
      paste0(
        "Design variable is not numeric: ",
        nm
      )
    )
    
    stop_check(
      all(
        is.finite(
          dd[[nm]]
        )
      ),
      paste0(
        "Non-finite values in design variable: ",
        nm
      )
    )
  }
  
  dd$iso3_fe <- factor(
    df$iso3
  )
  
  dd$date_fe_fe <- factor(
    df$date_fe
  )
  
  mm <- stats::model.matrix(
    ~ .,
    data = dd
  )
  
  storage.mode(
    mm
  ) <- "double"
  
  mm
}


residualize_block <- function(
    block,
    nuisance
) {
  
  block <- as.matrix(
    block
  )
  
  if (is.null(
    dim(
      block
    )
  )) {
    
    block <- matrix(
      block,
      ncol = 1L
    )
  }
  
  qn <- qr(
    nuisance,
    tol = RANK_TOL
  )
  
  as.matrix(
    qr.resid(
      qn,
      block
    )
  )
}


block_rank <- function(x) {
  
  x <- as.matrix(
    x
  )
  
  if (ncol(
    x
  ) == 0L) {
    return(
      0L
    )
  }
  
  matrix_rank(
    x
  )
}


count_zero_sd_columns <- function(x) {
  
  x <- as.matrix(
    x
  )
  
  sum(
    vapply(
      seq_len(
        ncol(
          x
        )
      ),
      function(j) {
        
        s <- stats::sd(
          x[, j]
        )
        
        !is.finite(
          s
        ) ||
          s == 0
      },
      logical(1)
    )
  )
}


safe_cor <- function(
    x,
    y
) {
  
  sx <- stats::sd(
    x
  )
  
  sy <- stats::sd(
    y
  )
  
  if (
    !is.finite(
      sx
    ) ||
    !is.finite(
      sy
    ) ||
    sx == 0 ||
    sy == 0
  ) {
    
    return(
      NA_real_
    )
  }
  
  as.numeric(
    stats::cor(
      x,
      y
    )
  )
}


countries_with_within_variation <- function(df) {
  
  tmp <- df %>%
    group_by(
      iso3
    ) %>%
    summarise(
      exposure_sd_within_country =
        stats::sd(
          energy_exposure_lag1y_z
        ),
      .groups = "drop"
    )
  
  sum(
    is.finite(
      tmp$exposure_sd_within_country
    ) &
      tmp$exposure_sd_within_country >
      0
  )
}


diag_num <- function(
    module,
    horizon,
    metric,
    value
) {
  
  tibble(
    module =
      as.character(
        module
      ),
    
    horizon =
      as.integer(
        horizon
      ),
    
    metric =
      as.character(
        metric
      ),
    
    value_num =
      as.numeric(
        value
      ),
    
    value_chr =
      NA_character_
  )
}


diag_chr <- function(
    module,
    horizon,
    metric,
    value
) {
  
  tibble(
    module =
      as.character(
        module
      ),
    
    horizon =
      as.integer(
        horizon
      ),
    
    metric =
      as.character(
        metric
      ),
    
    value_num =
      NA_real_,
    
    value_chr =
      as.character(
        value
      )
  )
}


# ============================================================
# 2. Canonical producer / project root
# ============================================================

SCRIPT_REL <- "scripts_R/freeze_design_contract.R"

ACTUAL_SCRIPT_PATH <- detect_script_path()

PROJECT_ROOT <- find_project_root(
  ACTUAL_SCRIPT_PATH
)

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
    "Producer was not launched from the canonical path.\n",
    "Actual: ",
    ACTUAL_SCRIPT_PATH,
    "\nCanonical: ",
    CANONICAL_SCRIPT_PATH
  )
)

PRODUCER_SHA256 <- sha256_file(
  ACTUAL_SCRIPT_PATH
)

LAUNCH_MODE <- if (
  any(
    grepl(
      "^--file=",
      commandArgs(
        trailingOnly = FALSE
      )
    )
  )
) {
  "Rscript"
} else {
  "source_or_rstudio"
}

cat(
  "\nR2.3 / R2.4 DESIGN PREFLIGHT\n",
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


# ============================================================
# 3. Frozen input identities
# ============================================================

EXPECTED_PANEL_SHA256 <- (
  "63e4f97da912ca67e3e44f2312c3c7372baf4c054fb209c8203af72455dde68e"
)

EXPECTED_BASELINE_SCRIPT_SHA256 <- (
  "42b9f9f2c0e4562e03c0e101b26c5a44dea5747270cd4661443766ec8a10dde9"
)

EXPECTED_BASELINE_RESULT_SHA256 <- (
  "8f3731f6ead63795f85e87503d14d70dfbe307fedba78d0a8c34153dcccd6a78"
)

EXPECTED_R2_9_00_SCRIPT_SHA256 <- (
  "0ec0fd8f6b1298d3a939a57c859ca3e7fe413aa7755bacfe82290f3e86190bff"
)

EXPECTED_SAMPLE_CONTRACT_SHA256 <- (
  "986a4d0dd5b92734557956ef7e7fa834e80eadc3dc8b0e28e4fe3be4933afad6"
)

EXPECTED_SAMPLE_KEYS_SHA256 <- (
  "40931d24be9d2001b7aa48b389482c21d3676755cbf53c797fd00dd7234bcc17"
)

EXPECTED_SAMPLE_AUDIT_SHA256 <- (
  "f8d041c3b2f24287376e894938b5382f5bcb2a39683ca309f685e85d9af0972d"
)

EXPECTED_R2_9_CLOSEOUT_SHA256 <- (
  "a7b1a71a4d632dc8e2cd81accdbecbba8e131f5fdb3c21ec39da7cc4165983b2"
)


IN_PANEL <- file.path(
  PROJECT_ROOT,
  "data/model_data/panel_monthly_main_20c.csv"
)

IN_BASELINE_SCRIPT <- file.path(
  PROJECT_ROOT,
  "scripts_R/08_panel_lp_heterogeneity.R"
)

IN_BASELINE_RESULT <- file.path(
  PROJECT_ROOT,
  "results/tables/panel_lp_model_b_20c_irf_key_terms.csv"
)

IN_R2_9_00_SCRIPT <- file.path(
  PROJECT_ROOT,
  "scripts_R/model_b_sample_contract.R"
)

IN_SAMPLE_CONTRACT <- file.path(
  PROJECT_ROOT,
  "results/tables/model_b_sample_contract.csv"
)

IN_SAMPLE_KEYS <- file.path(
  PROJECT_ROOT,
  "results/tables/model_b_sample_keys.csv"
)

IN_SAMPLE_AUDIT <- file.path(
  PROJECT_ROOT,
  "results/tables/model_b_sample_contract_audit_pre_reference.csv"
)

IN_R2_9_CLOSEOUT <- file.path(
  PROJECT_ROOT,
  "notes/model_b_sample_contract_technical_notes.md"
)


input_identity <- tibble(
  object = c(
    "post_panel",
    "baseline_script_08",
    "baseline_result",
    "r2_9_00_script",
    "sample_contract",
    "sample_keys",
    "sample_contract_audit",
    "r2_9_closeout_note"
  ),
  
  path = c(
    IN_PANEL,
    IN_BASELINE_SCRIPT,
    IN_BASELINE_RESULT,
    IN_R2_9_00_SCRIPT,
    IN_SAMPLE_CONTRACT,
    IN_SAMPLE_KEYS,
    IN_SAMPLE_AUDIT,
    IN_R2_9_CLOSEOUT
  ),
  
  expected_sha256 = c(
    EXPECTED_PANEL_SHA256,
    EXPECTED_BASELINE_SCRIPT_SHA256,
    EXPECTED_BASELINE_RESULT_SHA256,
    EXPECTED_R2_9_00_SCRIPT_SHA256,
    EXPECTED_SAMPLE_CONTRACT_SHA256,
    EXPECTED_SAMPLE_KEYS_SHA256,
    EXPECTED_SAMPLE_AUDIT_SHA256,
    EXPECTED_R2_9_CLOSEOUT_SHA256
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
  input_identity$pass
)) {
  
  print(
    input_identity %>%
      filter(
        !pass
      ),
    n = Inf,
    width = Inf
  )
  
  stop(
    "Input identity gate failed.",
    call. = FALSE
  )
}


cat(
  "\nINPUT IDENTITY GATES\n",
  "====================\n",
  sep = ""
)

for (
  i in seq_len(
    nrow(
      input_identity
    )
  )
) {
  
  cat(
    "PASS | ",
    input_identity$object[[i]],
    " | ",
    input_identity$observed_sha256[[i]],
    "\n",
    sep = ""
  )
}


# ============================================================
# 4. Read POST panel / R2_9_00 contracts
# ============================================================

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
      ) * 100L +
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
  "oil_supply_shock",
  "oil_supply_shock_z",
  "gpt_z",
  "energy_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z",
  "exporter_dummy",
  "oil_supply_x_exporter"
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
  ) ==
    0L,
  paste0(
    "Required POST-panel column(s) missing: ",
    paste(
      missing_panel_cols,
      collapse = ", "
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


sample_contract <- readr::read_csv(
  IN_SAMPLE_CONTRACT,
  show_col_types = FALSE,
  progress = FALSE
)


required_contract_cols <- c(
  "horizon",
  "n_obs",
  "n_countries",
  "n_months",
  "sample_key_sha256"
)


missing_contract_cols <- setdiff(
  required_contract_cols,
  names(
    sample_contract
  )
)


stop_check(
  length(
    missing_contract_cols
  ) ==
    0L,
  paste0(
    "Sample contract missing column(s): ",
    paste(
      missing_contract_cols,
      collapse = ", "
    )
  )
)


sample_contract <- sample_contract %>%
  transmute(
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


sample_keys <- readr::read_csv(
  IN_SAMPLE_KEYS,
  show_col_types = FALSE,
  progress = FALSE
)


required_key_cols <- c(
  "horizon",
  "iso3",
  "date"
)


missing_key_cols <- setdiff(
  required_key_cols,
  names(
    sample_keys
  )
)


stop_check(
  length(
    missing_key_cols
  ) ==
    0L,
  paste0(
    "Sample-key file missing column(s): ",
    paste(
      missing_key_cols,
      collapse = ", "
    )
  )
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


HORIZONS <- 0:12

MAIN_REPORTING_HORIZON <- 11L


stop_check(
  identical(
    sample_contract$horizon,
    as.integer(
      HORIZONS
    )
  ),
  "R2_9_00 contract horizons are not exactly 0:12."
)


# ============================================================
# 5. Main estimation support
# ============================================================

main_sample <- panel %>%
  filter(
    model_ready_main ==
      1L
  ) %>%
  arrange(
    iso3,
    date
  )


stop_check(
  nrow(
    main_sample
  ) ==
    5520L,
  paste0(
    "Expected 5,520 model_ready_main rows; observed ",
    nrow(
      main_sample
    )
  )
)


stop_check(
  n_distinct(
    main_sample$iso3
  ) ==
    20L,
  "Expected exactly 20 countries in model_ready_main sample."
)


# ============================================================
# 6. Panel-native exporter classification
# ============================================================

stop_check(
  all(
    main_sample$exporter_dummy %in%
      c(
        0L,
        1L
      )
  ),
  "exporter_dummy contains values other than 0/1."
)


exporter_constancy <- main_sample %>%
  group_by(
    iso3
  ) %>%
  summarise(
    n_distinct_exporter_dummy =
      n_distinct(
        exporter_dummy
      ),
    
    .groups =
      "drop"
  )


stop_check(
  all(
    exporter_constancy$n_distinct_exporter_dummy ==
      1L
  ),
  "exporter_dummy is not time-invariant within at least one country."
)


exporter_mapping <- main_sample %>%
  group_by(
    iso3
  ) %>%
  summarise(
    exporter_dummy =
      first(
        exporter_dummy
      ),
    
    n_main_sample_rows =
      n(),
    
    .groups =
      "drop"
  ) %>%
  mutate(
    trade_role =
      if_else(
        exporter_dummy ==
          1L,
        "exporter",
        "importer"
      ),
    
    source_variable =
      "panel_monthly_main_20c.csv::exporter_dummy",
    
    source_panel_sha256 =
      EXPECTED_PANEL_SHA256
  ) %>%
  arrange(
    iso3
  )


N_EXPORTERS <- sum(
  exporter_mapping$exporter_dummy ==
    1L
)


N_IMPORTERS <- sum(
  exporter_mapping$exporter_dummy ==
    0L
)


stop_check(
  N_EXPORTERS ==
    8L,
  paste0(
    "Frozen POST panel is expected to contain 8 exporters; observed ",
    N_EXPORTERS
  )
)


stop_check(
  N_IMPORTERS ==
    12L,
  paste0(
    "Frozen POST panel is expected to contain 12 importers; observed ",
    N_IMPORTERS
  )
)


exporter_mapping_key_lines <- paste0(
  exporter_mapping$iso3,
  "|",
  exporter_mapping$exporter_dummy
)


EXPORTER_MAPPING_CONTENT_SHA256 <- sha256_lines_lf(
  exporter_mapping_key_lines
)


cat(
  "\nEXPORTER MAPPING\n",
  "================\n",
  sep = ""
)


cat(
  "SOURCE | panel_monthly_main_20c.csv::exporter_dummy\n"
)


cat(
  "TIME-INVARIANT | 20/20 PASS\n"
)


cat(
  "EXPORTERS | ",
  N_EXPORTERS,
  "\n",
  sep = ""
)


cat(
  "IMPORTERS | ",
  N_IMPORTERS,
  "\n",
  sep = ""
)


cat(
  "MAPPING CONTENT SHA256 | ",
  EXPORTER_MAPPING_CONTENT_SHA256,
  "\n",
  sep = ""
)


print(
  exporter_mapping %>%
    select(
      iso3,
      exporter_dummy,
      trade_role
    ),
  n = Inf,
  width = Inf
)


# ============================================================
# 7. Shock / interaction provenance
# ============================================================

INTERACTION_TOL <- 1e-12


interaction_cols_required_complete <- c(
  "oil_supply_shock",
  "oil_supply_shock_z",
  "energy_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z",
  "exporter_dummy",
  "oil_supply_x_exporter"
)


for (nm in interaction_cols_required_complete) {
  
  stop_check(
    all(
      is.finite(
        main_sample[[nm]]
      )
    ),
    paste0(
      "Non-finite value in model-ready interaction provenance column: ",
      nm
    )
  )
}


current_shock_exposure_diff <- max(
  abs(
    main_sample$oil_supply_shock_z *
      main_sample$energy_exposure_lag1y_z -
      main_sample$oil_supply_z_x_exposure_lag1y_z
  )
)


legacy_raw_exporter_diff <- max(
  abs(
    main_sample$oil_supply_shock *
      main_sample$exporter_dummy -
      main_sample$oil_supply_x_exporter
  )
)


stop_check(
  current_shock_exposure_diff <=
    INTERACTION_TOL,
  paste0(
    "Current standardized Shock×Exposure identity failed. Max abs diff = ",
    format(
      current_shock_exposure_diff,
      scientific = TRUE
    )
  )
)


stop_check(
  legacy_raw_exporter_diff <=
    INTERACTION_TOL,
  paste0(
    "Legacy raw Shock×Exporter identity failed. Max abs diff = ",
    format(
      legacy_raw_exporter_diff,
      scientific = TRUE
    )
  )
)


shock_monthly <- main_sample %>%
  group_by(
    date
  ) %>%
  summarise(
    n_distinct_raw =
      n_distinct(
        oil_supply_shock
      ),
    
    n_distinct_z =
      n_distinct(
        oil_supply_shock_z
      ),
    
    oil_supply_shock =
      first(
        oil_supply_shock
      ),
    
    oil_supply_shock_z =
      first(
        oil_supply_shock_z
      ),
    
    .groups =
      "drop"
  ) %>%
  arrange(
    date
  )


stop_check(
  all(
    shock_monthly$n_distinct_raw ==
      1L
  ),
  "oil_supply_shock is not common across countries within at least one month."
)


stop_check(
  all(
    shock_monthly$n_distinct_z ==
      1L
  ),
  "oil_supply_shock_z is not common across countries within at least one month."
)


z_var <- stats::var(
  shock_monthly$oil_supply_shock_z
)


stop_check(
  is.finite(
    z_var
  ) &&
    z_var >
    0,
  "oil_supply_shock_z has no usable monthly variation."
)


RAW_Z_SLOPE <- (
  stats::cov(
    shock_monthly$oil_supply_shock_z,
    shock_monthly$oil_supply_shock
  ) /
    z_var
)


RAW_Z_INTERCEPT <- (
  mean(
    shock_monthly$oil_supply_shock
  ) -
    RAW_Z_SLOPE *
    mean(
      shock_monthly$oil_supply_shock_z
    )
)


raw_z_fitted <- (
  RAW_Z_INTERCEPT +
    RAW_Z_SLOPE *
    shock_monthly$oil_supply_shock_z
)


RAW_Z_MAX_ABS_RESIDUAL <- max(
  abs(
    shock_monthly$oil_supply_shock -
      raw_z_fitted
  )
)


RAW_Z_CORRELATION <- stats::cor(
  shock_monthly$oil_supply_shock,
  shock_monthly$oil_supply_shock_z
)


stop_check(
  RAW_Z_MAX_ABS_RESIDUAL <=
    INTERACTION_TOL,
  paste0(
    "Raw/z shock affine identity is not exact within tolerance. ",
    "Max residual = ",
    format(
      RAW_Z_MAX_ABS_RESIDUAL,
      scientific = TRUE
    )
  )
)


cat(
  "\nSHOCK / INTERACTION PROVENANCE\n",
  "==============================\n",
  sep = ""
)


cat(
  "CURRENT Shock_z × Exposure identity | PASS | max diff = ",
  format(
    current_shock_exposure_diff,
    scientific = TRUE
  ),
  "\n",
  sep = ""
)


cat(
  "LEGACY raw Shock × Exporter identity | PASS | max diff = ",
  format(
    legacy_raw_exporter_diff,
    scientific = TRUE
  ),
  "\n",
  sep = ""
)


cat(
  "RAW SHOCK = intercept + slope × standardized shock\n"
)


cat(
  "AFFINE INTERCEPT | ",
  fmt17(
    RAW_Z_INTERCEPT
  ),
  "\n",
  sep = ""
)


cat(
  "AFFINE SLOPE | ",
  fmt17(
    RAW_Z_SLOPE
  ),
  "\n",
  sep = ""
)


cat(
  "AFFINE CORRELATION | ",
  fmt17(
    RAW_Z_CORRELATION
  ),
  "\n",
  sep = ""
)


cat(
  "AFFINE MAX ABS RESIDUAL | ",
  fmt17(
    RAW_Z_MAX_ABS_RESIDUAL
  ),
  "\n",
  sep = ""
)


cat(
  "REVISED Shock×Exporter | oil_supply_shock_z × exporter_dummy\n"
)


cat(
  "LEGACY oil_supply_x_exporter USED IN REVISED DESIGN | NO\n"
)


# ============================================================
# 8. Exact R2_9_00 sample constructor
#
# Legacy raw interaction is NOT a sample-selection variable.
# ============================================================

make_horizon_sample <- function(
    main_data,
    h
) {
  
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
      !is.na(
        lp_response
      ),
      !is.na(
        ln_exr_lag1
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


exact_sample_rows <- list()


for (h in HORIZONS) {
  
  df_h <- make_horizon_sample(
    main_sample,
    h
  )
  
  
  actual_keys <- make_sample_key(
    df_h$iso3,
    df_h$date
  )
  
  
  actual_key_sha <- sha256_lines_lf(
    actual_keys
  )
  
  
  expected_h <- sample_keys %>%
    filter(
      horizon ==
        h
    ) %>%
    arrange(
      iso3,
      date
    )
  
  
  expected_keys <- make_sample_key(
    expected_h$iso3,
    expected_h$date
  )
  
  
  contract_h <- sample_contract %>%
    filter(
      horizon ==
        h
    )
  
  
  stop_check(
    nrow(
      contract_h
    ) ==
      1L,
    paste0(
      "Contract row is not unique at h=",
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
  
  
  stop_check(
    identical(
      actual_key_sha,
      contract_h$sample_key_sha256[[1]]
    ),
    paste0(
      "Sample-key SHA mismatch at h=",
      h,
      "\nExpected: ",
      contract_h$sample_key_sha256[[1]],
      "\nObserved: ",
      actual_key_sha
    )
  )
  
  
  stop_check(
    nrow(
      df_h
    ) ==
      contract_h$n_obs[[1]],
    paste0(
      "n_obs mismatch at h=",
      h
    )
  )
  
  
  stop_check(
    n_distinct(
      df_h$iso3
    ) ==
      contract_h$n_countries[[1]],
    paste0(
      "n_countries mismatch at h=",
      h
    )
  )
  
  
  stop_check(
    n_distinct(
      df_h$date_fe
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
  ]] <- df_h
  
  
  exact_sample_rows[[
    length(
      exact_sample_rows
    ) +
      1L
  ]] <- tibble(
    horizon =
      as.integer(
        h
      ),
    
    n_obs =
      nrow(
        df_h
      ),
    
    n_countries =
      n_distinct(
        df_h$iso3
      ),
    
    n_months =
      n_distinct(
        df_h$date_fe
      ),
    
    first_date =
      min(
        df_h$date
      ),
    
    last_date =
      max(
        df_h$date
      ),
    
    sample_key_sha256 =
      actual_key_sha,
    
    exact_key_sequence_match =
      TRUE
  )
}


exact_sample_check <- bind_rows(
  exact_sample_rows
)


cat(
  "\nEXACT HORIZON SAMPLE GATES\n",
  "==========================\n",
  sep = ""
)


print(
  exact_sample_check,
  n = Inf,
  width = Inf
)


# ============================================================
# 9. Freeze quintile cutoffs
#
# Source:
#   R2_9_00 h=0 exact support
#   5,520 country-month observations
#
# No country-year de-duplication.
# stats::quantile(type = 7)
# Cutoffs must be strictly increasing.
# ============================================================

h0 <- sample_by_h[[
  "0"
]]


stop_check(
  nrow(
    h0
  ) ==
    5520L,
  "Quintile cutoff source must contain exactly 5,520 h=0 observations."
)


QUINTILE_PROBS <- c(
  0.20,
  0.40,
  0.60,
  0.80
)


QUINTILE_LABELS <- c(
  "P20",
  "P40",
  "P60",
  "P80"
)


quintile_cutoffs <- stats::quantile(
  h0$energy_exposure_lag1y_z,
  probs = QUINTILE_PROBS,
  type = 7,
  na.rm = FALSE,
  names = FALSE
)


names(
  quintile_cutoffs
) <- QUINTILE_LABELS


stop_check(
  all(
    is.finite(
      quintile_cutoffs
    )
  ),
  "At least one quintile cutoff is non-finite."
)


stop_check(
  all(
    diff(
      quintile_cutoffs
    ) >
      0
  ),
  paste0(
    "Quintile cutoffs are not strictly increasing: ",
    paste(
      fmt17(
        quintile_cutoffs
      ),
      collapse = " | "
    )
  )
)


quintile_cutoff_table <- tibble(
  cutoff_name =
    QUINTILE_LABELS,
  
  probability =
    QUINTILE_PROBS,
  
  cutoff_value =
    as.numeric(
      quintile_cutoffs
    ),
  
  cutoff_value_text =
    fmt17(
      quintile_cutoffs
    ),
  
  source_horizon =
    0L,
  
  source_unit =
    "country-month",
  
  source_n_obs =
    5520L,
  
  quantile_type =
    7L,
  
  full_boundary_rule =
    paste0(
      "Q1: x<=P20; ",
      "Q2: P20<x<=P40; ",
      "Q3: P40<x<=P60; ",
      "Q4: P60<x<=P80; ",
      "Q5: x>P80"
    )
)


cat(
  "\nFROZEN QUINTILE CUTOFFS\n",
  "=======================\n",
  sep = ""
)


print(
  quintile_cutoff_table,
  n = Inf,
  width = Inf
)


# ============================================================
# 10. Apply frozen design variables to every horizon
# ============================================================

augment_design_variables <- function(df) {
  
  df %>%
    mutate(
      exposure_quintile =
        assign_quintile(
          energy_exposure_lag1y_z,
          quintile_cutoffs
        ),
      
      q1 =
        as.numeric(
          exposure_quintile ==
            "Q1"
        ),
      
      q2 =
        as.numeric(
          exposure_quintile ==
            "Q2"
        ),
      
      q3 =
        as.numeric(
          exposure_quintile ==
            "Q3"
        ),
      
      q4 =
        as.numeric(
          exposure_quintile ==
            "Q4"
        ),
      
      q5 =
        as.numeric(
          exposure_quintile ==
            "Q5"
        ),
      
      # ----------------------------------------------------
      # Authoritative B1 interaction:
      # use the stored frozen interaction after identity gate
      # ----------------------------------------------------
      shock_x_exposure =
        oil_supply_z_x_exposure_lag1y_z,
      
      # ----------------------------------------------------
      # Revised binary interaction:
      # standardized shock × frozen exporter dummy
      # ----------------------------------------------------
      shock_x_exporter =
        oil_supply_shock_z *
        exporter_dummy,
      
      exposure_x_exporter =
        energy_exposure_lag1y_z *
        exporter_dummy,
      
      shock_x_exposure_x_exporter =
        oil_supply_z_x_exposure_lag1y_z *
        exporter_dummy,
      
      # ----------------------------------------------------
      # Quintile lower-order terms
      # ----------------------------------------------------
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
      
      # ----------------------------------------------------
      # Quintile shock-level deviations
      # ----------------------------------------------------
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
      
      # ----------------------------------------------------
      # Quintile shock-slope deviations
      # ----------------------------------------------------
      shock_x_exposure_x_q2 =
        oil_supply_z_x_exposure_lag1y_z *
        q2,
      
      shock_x_exposure_x_q3 =
        oil_supply_z_x_exposure_lag1y_z *
        q3,
      
      shock_x_exposure_x_q4 =
        oil_supply_z_x_exposure_lag1y_z *
        q4,
      
      shock_x_exposure_x_q5 =
        oil_supply_z_x_exposure_lag1y_z *
        q5
    )
}


sample_by_h <- lapply(
  sample_by_h,
  augment_design_variables
)


h0 <- sample_by_h[[
  "0"
]]


# ============================================================
# 11. Q1 / country-FE absorption provenance
#
# The diagnostic observed in the frozen h=0 support is:
#
#   Q1 membership is time-invariant within every country.
#
# Hence Q1 is in the span of country fixed effects.
#
# Because:
#
#   Q1 + Q2 + Q3 + Q4 + Q5 = 1
#
# one linear combination of Q2-Q5 is necessarily absorbed
# by country fixed effects.
#
# This is a lower-order nuisance redundancy.
# ============================================================

q1_country_fe_audit <- h0 %>%
  arrange(
    iso3,
    date
  ) %>%
  group_by(
    iso3
  ) %>%
  summarise(
    n_months =
      n(),
    
    q1_n_distinct =
      n_distinct(
        q1
      ),
    
    q1_ever =
      any(
        q1 ==
          1
      ),
    
    q1_always =
      all(
        q1 ==
          1
      ),
    
    quintiles_visited =
      paste(
        sort(
          unique(
            exposure_quintile
          )
        ),
        collapse = "|"
      ),
    
    .groups =
      "drop"
  ) %>%
  arrange(
    iso3
  )


Q1_TIME_INVARIANT_20_OF_20 <- all(
  q1_country_fe_audit$q1_n_distinct ==
    1L
)


stop_check(
  Q1_TIME_INVARIANT_20_OF_20,
  paste0(
    "Q1 membership is not time-invariant for all 20 countries. ",
    "The pre-registered lower-order FE absorption explanation no longer holds."
  )
)


Q1_ALWAYS_COUNTRIES <- q1_country_fe_audit %>%
  filter(
    q1_always
  ) %>%
  pull(
    iso3
  )


stop_check(
  length(
    Q1_ALWAYS_COUNTRIES
  ) >
    0L,
  "No country is always in Q1; cannot establish the expected FE absorption relation."
)


Q1_COUNTRY_SET_SHA256 <- sha256_lines_lf(
  Q1_ALWAYS_COUNTRIES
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
    Q1_ALWAYS_COUNTRIES,
    collapse = "|"
  ),
  "\n",
  sep = ""
)


cat(
  "N COUNTRIES ALWAYS IN Q1 | ",
  length(
    Q1_ALWAYS_COUNTRIES
  ),
  "\n",
  sep = ""
)


cat(
  "Q1 COUNTRY SET SHA256 | ",
  Q1_COUNTRY_SET_SHA256,
  "\n",
  sep = ""
)


cat(
  "EXPECTED LOWER-ORDER FE ABSORPTION | exactly 1 dimension\n"
)


# ============================================================
# 12. Quintile support diagnostics
# ============================================================

Q_LEVELS <- paste0(
  "Q",
  1:5
)


summarize_quintile_support <- function(
    df,
    h
) {
  
  all_dates <- sort(
    unique(
      df$date
    )
  )
  
  counts <- df %>%
    count(
      date,
      exposure_quintile,
      name =
        "n_countries"
    )
  
  
  grid <- expand.grid(
    date =
      all_dates,
    
    exposure_quintile =
      Q_LEVELS,
    
    stringsAsFactors =
      FALSE
  ) %>%
    as_tibble() %>%
    left_join(
      counts,
      by = c(
        "date",
        "exposure_quintile"
      )
    ) %>%
    mutate(
      n_countries =
        if_else(
          is.na(
            n_countries
          ),
          0L,
          as.integer(
            n_countries
          )
        )
    )
  
  
  totals <- df %>%
    group_by(
      exposure_quintile
    ) %>%
    summarise(
      n_obs =
        n(),
      
      n_countries =
        n_distinct(
          iso3
        ),
      
      n_months_with_positive_support =
        n_distinct(
          date
        ),
      
      .groups =
        "drop"
    )
  
  
  grid_summary <- grid %>%
    group_by(
      exposure_quintile
    ) %>%
    summarise(
      min_countries_per_month =
        min(
          n_countries
        ),
      
      max_countries_per_month =
        max(
          n_countries
        ),
      
      n_zero_support_months =
        sum(
          n_countries ==
            0L
        ),
      
      .groups =
        "drop"
    )
  
  
  tibble(
    exposure_quintile =
      Q_LEVELS
  ) %>%
    left_join(
      totals,
      by =
        "exposure_quintile"
    ) %>%
    left_join(
      grid_summary,
      by =
        "exposure_quintile"
    ) %>%
    mutate(
      horizon =
        as.integer(
          h
        ),
      
      n_obs =
        if_else(
          is.na(
            n_obs
          ),
          0L,
          as.integer(
            n_obs
          )
        ),
      
      n_countries =
        if_else(
          is.na(
            n_countries
          ),
          0L,
          as.integer(
            n_countries
          )
        ),
      
      n_months_with_positive_support =
        if_else(
          is.na(
            n_months_with_positive_support
          ),
          0L,
          as.integer(
            n_months_with_positive_support
          )
        ),
      
      min_countries_per_month =
        as.integer(
          min_countries_per_month
        ),
      
      max_countries_per_month =
        as.integer(
          max_countries_per_month
        ),
      
      n_zero_support_months =
        as.integer(
          n_zero_support_months
        )
    ) %>%
    select(
      horizon,
      exposure_quintile,
      n_obs,
      n_countries,
      n_months_with_positive_support,
      min_countries_per_month,
      max_countries_per_month,
      n_zero_support_months
    ) %>%
    arrange(
      exposure_quintile
    )
}


quintile_support <- bind_rows(
  lapply(
    HORIZONS,
    function(h) {
      
      summarize_quintile_support(
        sample_by_h[[
          as.character(
            h
          )
        ]],
        h
      )
    }
  )
) %>%
  arrange(
    horizon,
    exposure_quintile
  )


country_quintile_counts_observed <- h0 %>%
  count(
    iso3,
    exposure_quintile,
    name =
      "n_months"
  )


country_quintile_support <- expand.grid(
  iso3 =
    sort(
      unique(
        h0$iso3
      )
    ),
  
  exposure_quintile =
    Q_LEVELS,
  
  stringsAsFactors =
    FALSE
) %>%
  as_tibble() %>%
  left_join(
    country_quintile_counts_observed,
    by = c(
      "iso3",
      "exposure_quintile"
    )
  ) %>%
  left_join(
    exporter_mapping %>%
      select(
        iso3,
        exporter_dummy,
        trade_role
      ),
    by =
      "iso3"
  ) %>%
  mutate(
    n_months =
      if_else(
        is.na(
          n_months
        ),
        0L,
        as.integer(
          n_months
        )
      )
  ) %>%
  arrange(
    iso3,
    exposure_quintile
  )


country_quintile_transitions <- h0 %>%
  arrange(
    iso3,
    date
  ) %>%
  group_by(
    iso3
  ) %>%
  summarise(
    exporter_dummy =
      first(
        exporter_dummy
      ),
    
    trade_role =
      if_else(
        first(
          exporter_dummy
        ) ==
          1L,
        "exporter",
        "importer"
      ),
    
    n_months =
      n(),
    
    n_distinct_quintiles =
      n_distinct(
        exposure_quintile
      ),
    
    n_quintile_transitions =
      sum(
        exposure_quintile !=
          lag(
            exposure_quintile
          ),
        na.rm = TRUE
      ),
    
    first_quintile =
      first(
        exposure_quintile
      ),
    
    last_quintile =
      last(
        exposure_quintile
      ),
    
    quintiles_visited =
      paste(
        sort(
          unique(
            exposure_quintile
          )
        ),
        collapse = "|"
      ),
    
    .groups =
      "drop"
  ) %>%
  arrange(
    iso3
  )


quintile_exporter_observed <- h0 %>%
  mutate(
    trade_role =
      if_else(
        exporter_dummy ==
          1L,
        "exporter",
        "importer"
      )
  ) %>%
  group_by(
    exposure_quintile,
    trade_role
  ) %>%
  summarise(
    n_obs =
      n(),
    
    n_countries =
      n_distinct(
        iso3
      ),
    
    .groups =
      "drop"
  )


quintile_exporter_crosswalk <- expand.grid(
  exposure_quintile =
    Q_LEVELS,
  
  trade_role =
    c(
      "exporter",
      "importer"
    ),
  
  stringsAsFactors =
    FALSE
) %>%
  as_tibble() %>%
  left_join(
    quintile_exporter_observed,
    by = c(
      "exposure_quintile",
      "trade_role"
    )
  ) %>%
  mutate(
    n_obs =
      if_else(
        is.na(
          n_obs
        ),
        0L,
        as.integer(
          n_obs
        )
      ),
    
    n_countries =
      if_else(
        is.na(
          n_countries
        ),
        0L,
        as.integer(
          n_countries
        )
      )
  ) %>%
  arrange(
    exposure_quintile,
    trade_role
  )


Q5_EQUIVALENT_TO_EXPORTER <- identical(
  h0$exposure_quintile ==
    "Q5",
  h0$exporter_dummy ==
    1L
)


# ============================================================
# 13. Design identification diagnostics
# ============================================================

diagnostic_rows <- list()


add_diag <- function(x) {
  
  diagnostic_rows[[
    length(
      diagnostic_rows
    ) +
      1L
  ]] <<- x
}


for (h in HORIZONS) {
  
  df <- sample_by_h[[
    as.character(
      h
    )
  ]]
  
  
  # --------------------------------------------------------
  # R2.3 CONTINUOUS
  # --------------------------------------------------------
  
  continuous_cols <- c(
    "shock_x_exposure",
    "energy_exposure_lag1y_z",
    "dln_exr_lag1",
    "dln_exr_lag2"
  )
  
  
  mm_continuous <- build_design_matrix(
    df,
    continuous_cols
  )
  
  
  rank_continuous <- matrix_rank(
    mm_continuous
  )
  
  
  add_diag(
    bind_rows(
      diag_num(
        "R2_3_CONTINUOUS",
        h,
        "matrix_ncol",
        ncol(
          mm_continuous
        )
      ),
      
      diag_num(
        "R2_3_CONTINUOUS",
        h,
        "matrix_rank",
        rank_continuous
      ),
      
      diag_num(
        "R2_3_CONTINUOUS",
        h,
        "rank_deficiency",
        ncol(
          mm_continuous
        ) -
          rank_continuous
      )
    )
  )
  
  
  # --------------------------------------------------------
  # R2.3 BINARY
  # --------------------------------------------------------
  
  binary_cols <- c(
    "shock_x_exporter",
    "dln_exr_lag1",
    "dln_exr_lag2"
  )
  
  
  mm_binary <- build_design_matrix(
    df,
    binary_cols
  )
  
  
  rank_binary <- matrix_rank(
    mm_binary
  )
  
  
  add_diag(
    bind_rows(
      diag_num(
        "R2_3_BINARY",
        h,
        "matrix_ncol",
        ncol(
          mm_binary
        )
      ),
      
      diag_num(
        "R2_3_BINARY",
        h,
        "matrix_rank",
        rank_binary
      ),
      
      diag_num(
        "R2_3_BINARY",
        h,
        "rank_deficiency",
        ncol(
          mm_binary
        ) -
          rank_binary
      )
    )
  )
  
  
  # --------------------------------------------------------
  # R2.3 BOTH
  # --------------------------------------------------------
  
  both_base_cols <- c(
    "shock_x_exposure",
    "energy_exposure_lag1y_z",
    "dln_exr_lag1",
    "dln_exr_lag2"
  )
  
  
  both_full_cols <- c(
    both_base_cols,
    "shock_x_exporter"
  )
  
  
  mm_both_base <- build_design_matrix(
    df,
    both_base_cols
  )
  
  
  mm_both_full <- build_design_matrix(
    df,
    both_full_cols
  )
  
  
  rank_both_base <- matrix_rank(
    mm_both_base
  )
  
  
  rank_both_full <- matrix_rank(
    mm_both_full
  )
  
  
  both_common_nuisance <- build_design_matrix(
    df,
    c(
      "energy_exposure_lag1y_z",
      "dln_exr_lag1",
      "dln_exr_lag2"
    )
  )
  
  
  both_pair_block <- cbind(
    shock_x_exposure =
      df$shock_x_exposure,
    
    shock_x_exporter =
      df$shock_x_exporter
  )
  
  
  both_pair_residualized <- residualize_block(
    both_pair_block,
    both_common_nuisance
  )
  
  
  both_partial_corr <- safe_cor(
    both_pair_residualized[, 1],
    both_pair_residualized[, 2]
  )
  
  
  both_added_residualized <- residualize_block(
    matrix(
      df$shock_x_exporter,
      ncol = 1L
    ),
    mm_both_base
  )
  
  
  both_added_rank <- block_rank(
    both_added_residualized
  )
  
  
  add_diag(
    bind_rows(
      diag_num(
        "R2_3_BOTH",
        h,
        "base_matrix_ncol",
        ncol(
          mm_both_base
        )
      ),
      
      diag_num(
        "R2_3_BOTH",
        h,
        "base_matrix_rank",
        rank_both_base
      ),
      
      diag_num(
        "R2_3_BOTH",
        h,
        "base_rank_deficiency",
        ncol(
          mm_both_base
        ) -
          rank_both_base
      ),
      
      diag_num(
        "R2_3_BOTH",
        h,
        "full_matrix_ncol",
        ncol(
          mm_both_full
        )
      ),
      
      diag_num(
        "R2_3_BOTH",
        h,
        "full_matrix_rank",
        rank_both_full
      ),
      
      diag_num(
        "R2_3_BOTH",
        h,
        "full_rank_deficiency",
        ncol(
          mm_both_full
        ) -
          rank_both_full
      ),
      
      diag_num(
        "R2_3_BOTH",
        h,
        "added_rank_full_minus_base",
        rank_both_full -
          rank_both_base
      ),
      
      diag_num(
        "R2_3_BOTH",
        h,
        "added_residualized_rank",
        both_added_rank
      ),
      
      diag_num(
        "R2_3_BOTH",
        h,
        "partial_corr_shockXexposure_vs_shockXexporter",
        both_partial_corr
      )
    )
  )
  
  
  # --------------------------------------------------------
  # Exporter / importer continuous-exposure support
  # --------------------------------------------------------
  
  for (
    role in c(
      "exporter",
      "importer"
    )
  ) {
    
    role_dummy <- if (
      role ==
      "exporter"
    ) {
      1L
    } else {
      0L
    }
    
    
    dd <- df %>%
      filter(
        exporter_dummy ==
          role_dummy
      )
    
    
    add_diag(
      bind_rows(
        diag_num(
          paste0(
            "R2_3_GROUP_",
            toupper(
              role
            )
          ),
          h,
          "n_obs",
          nrow(
            dd
          )
        ),
        
        diag_num(
          paste0(
            "R2_3_GROUP_",
            toupper(
              role
            )
          ),
          h,
          "n_countries",
          n_distinct(
            dd$iso3
          )
        ),
        
        diag_num(
          paste0(
            "R2_3_GROUP_",
            toupper(
              role
            )
          ),
          h,
          "exposure_min",
          min(
            dd$energy_exposure_lag1y_z
          )
        ),
        
        diag_num(
          paste0(
            "R2_3_GROUP_",
            toupper(
              role
            )
          ),
          h,
          "exposure_max",
          max(
            dd$energy_exposure_lag1y_z
          )
        ),
        
        diag_num(
          paste0(
            "R2_3_GROUP_",
            toupper(
              role
            )
          ),
          h,
          "exposure_sd",
          stats::sd(
            dd$energy_exposure_lag1y_z
          )
        ),
        
        diag_num(
          paste0(
            "R2_3_GROUP_",
            toupper(
              role
            )
          ),
          h,
          "countries_with_positive_within_country_exposure_sd",
          countries_with_within_variation(
            dd
          )
        )
      )
    )
  }
  
  
  # --------------------------------------------------------
  # Shared lower-order quintile block
  #
  # Residualize Q2-Q5 on controls + country/date FE.
  #
  # Expected rank = 3 because one linear combination belongs
  # to the country-FE span through time-invariant Q1.
  # --------------------------------------------------------
  
  q_lower_nuisance <- build_design_matrix(
    df,
    c(
      "dln_exr_lag1",
      "dln_exr_lag2"
    )
  )
  
  
  q_lower_block <- as.matrix(
    df[
      c(
        "q2",
        "q3",
        "q4",
        "q5"
      )
    ]
  )
  
  
  q_lower_block_resid <- residualize_block(
    q_lower_block,
    q_lower_nuisance
  )
  
  
  q_lower_rank <- block_rank(
    q_lower_block_resid
  )
  
  
  q_lower_resid_sd <- apply(
    q_lower_block_resid,
    2,
    stats::sd
  )
  
  
  # --------------------------------------------------------
  # R2.4 DESCRIPTIVE QUINTILE MODEL
  #
  # Q2-Q5
  # Shock×Q2-Q5
  # controls
  # country/date FE
  #
  # Expected:
  #   base deficiency = 1
  #   full deficiency = 1
  #   focal added rank = 4
  # --------------------------------------------------------
  
  descriptive_base_cols <- c(
    "q2",
    "q3",
    "q4",
    "q5",
    "dln_exr_lag1",
    "dln_exr_lag2"
  )
  
  
  descriptive_deviation_cols <- c(
    "shock_x_q2",
    "shock_x_q3",
    "shock_x_q4",
    "shock_x_q5"
  )
  
  
  descriptive_full_cols <- c(
    descriptive_base_cols,
    descriptive_deviation_cols
  )
  
  
  mm_desc_base <- build_design_matrix(
    df,
    descriptive_base_cols
  )
  
  
  mm_desc_full <- build_design_matrix(
    df,
    descriptive_full_cols
  )
  
  
  rank_desc_base <- matrix_rank(
    mm_desc_base
  )
  
  
  rank_desc_full <- matrix_rank(
    mm_desc_full
  )
  
  
  desc_block <- as.matrix(
    df[
      descriptive_deviation_cols
    ]
  )
  
  
  desc_block_resid <- residualize_block(
    desc_block,
    mm_desc_base
  )
  
  
  desc_added_rank <- block_rank(
    desc_block_resid
  )
  
  
  add_diag(
    bind_rows(
      diag_num(
        "R2_4_DESCRIPTIVE_QUINTILE",
        h,
        "lower_order_q_block_residualized_rank",
        q_lower_rank
      ),
      
      diag_num(
        "R2_4_DESCRIPTIVE_QUINTILE",
        h,
        "q2_residual_sd_after_FE_controls",
        q_lower_resid_sd[[1]]
      ),
      
      diag_num(
        "R2_4_DESCRIPTIVE_QUINTILE",
        h,
        "q3_residual_sd_after_FE_controls",
        q_lower_resid_sd[[2]]
      ),
      
      diag_num(
        "R2_4_DESCRIPTIVE_QUINTILE",
        h,
        "q4_residual_sd_after_FE_controls",
        q_lower_resid_sd[[3]]
      ),
      
      diag_num(
        "R2_4_DESCRIPTIVE_QUINTILE",
        h,
        "q5_residual_sd_after_FE_controls",
        q_lower_resid_sd[[4]]
      ),
      
      diag_num(
        "R2_4_DESCRIPTIVE_QUINTILE",
        h,
        "base_matrix_ncol",
        ncol(
          mm_desc_base
        )
      ),
      
      diag_num(
        "R2_4_DESCRIPTIVE_QUINTILE",
        h,
        "base_matrix_rank",
        rank_desc_base
      ),
      
      diag_num(
        "R2_4_DESCRIPTIVE_QUINTILE",
        h,
        "base_rank_deficiency",
        ncol(
          mm_desc_base
        ) -
          rank_desc_base
      ),
      
      diag_num(
        "R2_4_DESCRIPTIVE_QUINTILE",
        h,
        "full_matrix_ncol",
        ncol(
          mm_desc_full
        )
      ),
      
      diag_num(
        "R2_4_DESCRIPTIVE_QUINTILE",
        h,
        "full_matrix_rank",
        rank_desc_full
      ),
      
      diag_num(
        "R2_4_DESCRIPTIVE_QUINTILE",
        h,
        "full_rank_deficiency",
        ncol(
          mm_desc_full
        ) -
          rank_desc_full
      ),
      
      diag_num(
        "R2_4_DESCRIPTIVE_QUINTILE",
        h,
        "focal_added_rank_full_minus_base",
        rank_desc_full -
          rank_desc_base
      ),
      
      diag_num(
        "R2_4_DESCRIPTIVE_QUINTILE",
        h,
        "shock_quintile_block_residualized_rank",
        desc_added_rank
      ),
      
      diag_num(
        "R2_4_DESCRIPTIVE_QUINTILE",
        h,
        "shock_quintile_block_zero_sd_raw",
        count_zero_sd_columns(
          desc_block
        )
      ),
      
      diag_num(
        "R2_4_DESCRIPTIVE_QUINTILE",
        h,
        "shock_quintile_block_zero_sd_residualized",
        count_zero_sd_columns(
          desc_block_resid
        )
      ),
      
      diag_chr(
        "R2_4_DESCRIPTIVE_QUINTILE",
        h,
        "expected_lower_order_absorption",
        paste0(
          "Exactly one lower-order quintile linear combination is absorbed ",
          "by country FE because Q1 membership is time-invariant."
        )
      )
    )
  )
  
  
  # --------------------------------------------------------
  # R2.4 FORMAL TARGETED LINEARITY-DEVIATION TEST
  #
  # BASE:
  #   Shock×Exposure
  #   Exposure
  #   Q2-Q5
  #   Exposure×Q2-Q5
  #   controls
  #   country/date FE
  #
  # FULL ADDS EIGHT focal deviations:
  #
  #   Shock×Q2-Q5
  #   Shock×Exposure×Q2-Q5
  #
  # Expected:
  #   base deficiency = 1
  #   full deficiency = 1
  #   focal added rank = 8
  # --------------------------------------------------------
  
  formal_base_cols <- c(
    "shock_x_exposure",
    "energy_exposure_lag1y_z",
    "q2",
    "q3",
    "q4",
    "q5",
    "exposure_x_q2",
    "exposure_x_q3",
    "exposure_x_q4",
    "exposure_x_q5",
    "dln_exr_lag1",
    "dln_exr_lag2"
  )
  
  
  formal_deviation_cols <- c(
    "shock_x_q2",
    "shock_x_q3",
    "shock_x_q4",
    "shock_x_q5",
    "shock_x_exposure_x_q2",
    "shock_x_exposure_x_q3",
    "shock_x_exposure_x_q4",
    "shock_x_exposure_x_q5"
  )
  
  
  formal_full_cols <- c(
    formal_base_cols,
    formal_deviation_cols
  )
  
  
  mm_formal_base <- build_design_matrix(
    df,
    formal_base_cols
  )
  
  
  mm_formal_full <- build_design_matrix(
    df,
    formal_full_cols
  )
  
  
  rank_formal_base <- matrix_rank(
    mm_formal_base
  )
  
  
  rank_formal_full <- matrix_rank(
    mm_formal_full
  )
  
  
  formal_block <- as.matrix(
    df[
      formal_deviation_cols
    ]
  )
  
  
  formal_block_resid <- residualize_block(
    formal_block,
    mm_formal_base
  )
  
  
  formal_added_rank <- block_rank(
    formal_block_resid
  )
  
  
  add_diag(
    bind_rows(
      diag_num(
        "R2_4_FORMAL_LINEARITY",
        h,
        "lower_order_q_block_residualized_rank",
        q_lower_rank
      ),
      
      diag_num(
        "R2_4_FORMAL_LINEARITY",
        h,
        "base_matrix_ncol",
        ncol(
          mm_formal_base
        )
      ),
      
      diag_num(
        "R2_4_FORMAL_LINEARITY",
        h,
        "base_matrix_rank",
        rank_formal_base
      ),
      
      diag_num(
        "R2_4_FORMAL_LINEARITY",
        h,
        "base_rank_deficiency",
        ncol(
          mm_formal_base
        ) -
          rank_formal_base
      ),
      
      diag_num(
        "R2_4_FORMAL_LINEARITY",
        h,
        "full_matrix_ncol",
        ncol(
          mm_formal_full
        )
      ),
      
      diag_num(
        "R2_4_FORMAL_LINEARITY",
        h,
        "full_matrix_rank",
        rank_formal_full
      ),
      
      diag_num(
        "R2_4_FORMAL_LINEARITY",
        h,
        "full_rank_deficiency",
        ncol(
          mm_formal_full
        ) -
          rank_formal_full
      ),
      
      diag_num(
        "R2_4_FORMAL_LINEARITY",
        h,
        "focal_added_rank_full_minus_base",
        rank_formal_full -
          rank_formal_base
      ),
      
      diag_num(
        "R2_4_FORMAL_LINEARITY",
        h,
        "eight_deviation_block_residualized_rank",
        formal_added_rank
      ),
      
      diag_num(
        "R2_4_FORMAL_LINEARITY",
        h,
        "eight_deviation_block_zero_sd_raw",
        count_zero_sd_columns(
          formal_block
        )
      ),
      
      diag_num(
        "R2_4_FORMAL_LINEARITY",
        h,
        "eight_deviation_block_zero_sd_residualized",
        count_zero_sd_columns(
          formal_block_resid
        )
      ),
      
      diag_chr(
        "R2_4_FORMAL_LINEARITY",
        h,
        "joint_null",
        paste0(
          "H0: Shock×Q2=Shock×Q3=Shock×Q4=Shock×Q5=0; ",
          "Shock×Exposure×Q2=Shock×Exposure×Q3=",
          "Shock×Exposure×Q4=Shock×Exposure×Q5=0"
        )
      ),
      
      diag_chr(
        "R2_4_FORMAL_LINEARITY",
        h,
        "expected_lower_order_absorption",
        paste0(
          "Exactly one lower-order quintile linear combination is absorbed ",
          "by country FE because Q1 membership is time-invariant."
        )
      )
    )
  )
  
  
  # --------------------------------------------------------
  # R2.4 POOLED SPLIT-SLOPE
  #
  # Shock×Exposure
  # Shock×Exporter
  # Shock×Exposure×Exporter
  # Exposure
  # Exposure×Exporter
  # controls
  # country/date FE
  # --------------------------------------------------------
  
  split_base_cols <- c(
    "shock_x_exposure",
    "shock_x_exporter",
    "energy_exposure_lag1y_z",
    "exposure_x_exporter",
    "dln_exr_lag1",
    "dln_exr_lag2"
  )
  
  
  split_full_cols <- c(
    split_base_cols,
    "shock_x_exposure_x_exporter"
  )
  
  
  mm_split_base <- build_design_matrix(
    df,
    split_base_cols
  )
  
  
  mm_split_full <- build_design_matrix(
    df,
    split_full_cols
  )
  
  
  rank_split_base <- matrix_rank(
    mm_split_base
  )
  
  
  rank_split_full <- matrix_rank(
    mm_split_full
  )
  
  
  split_block <- matrix(
    df$shock_x_exposure_x_exporter,
    ncol = 1L
  )
  
  
  split_block_resid <- residualize_block(
    split_block,
    mm_split_base
  )
  
  
  split_added_rank <- block_rank(
    split_block_resid
  )
  
  
  add_diag(
    bind_rows(
      diag_num(
        "R2_4_SPLIT_SLOPE",
        h,
        "base_matrix_ncol",
        ncol(
          mm_split_base
        )
      ),
      
      diag_num(
        "R2_4_SPLIT_SLOPE",
        h,
        "base_matrix_rank",
        rank_split_base
      ),
      
      diag_num(
        "R2_4_SPLIT_SLOPE",
        h,
        "base_rank_deficiency",
        ncol(
          mm_split_base
        ) -
          rank_split_base
      ),
      
      diag_num(
        "R2_4_SPLIT_SLOPE",
        h,
        "full_matrix_ncol",
        ncol(
          mm_split_full
        )
      ),
      
      diag_num(
        "R2_4_SPLIT_SLOPE",
        h,
        "full_matrix_rank",
        rank_split_full
      ),
      
      diag_num(
        "R2_4_SPLIT_SLOPE",
        h,
        "full_rank_deficiency",
        ncol(
          mm_split_full
        ) -
          rank_split_full
      ),
      
      diag_num(
        "R2_4_SPLIT_SLOPE",
        h,
        "focal_added_rank_full_minus_base",
        rank_split_full -
          rank_split_base
      ),
      
      diag_num(
        "R2_4_SPLIT_SLOPE",
        h,
        "triple_interaction_residualized_rank",
        split_added_rank
      ),
      
      diag_num(
        "R2_4_SPLIT_SLOPE",
        h,
        "triple_interaction_zero_sd_raw",
        count_zero_sd_columns(
          split_block
        )
      ),
      
      diag_num(
        "R2_4_SPLIT_SLOPE",
        h,
        "triple_interaction_zero_sd_residualized",
        count_zero_sd_columns(
          split_block_resid
        )
      ),
      
      diag_chr(
        "R2_4_SPLIT_SLOPE",
        h,
        "slope_definition",
        paste0(
          "Importer slope = beta; ",
          "Exporter slope = beta + delta; ",
          "SE/CI/p for beta+delta must use the full coefficient covariance matrix."
        )
      )
    )
  )
}


design_diagnostics <- bind_rows(
  diagnostic_rows
) %>%
  arrange(
    module,
    horizon,
    metric
  )


# ============================================================
# 14. Identification gates
#
# IMPORTANT:
#
# R2.4 descriptive and formal models are EXPECTED to have
# exactly one lower-order rank deficiency because one linear
# combination of Q2-Q5 is absorbed by country FE.
#
# This is accepted ONLY if:
#
#   - Q1 membership is time-invariant for all 20 countries;
#   - Q2-Q5 conditional rank after FE + controls is exactly 3;
#   - total base/full deficiency is exactly 1;
#   - all focal interaction dimensions remain identified.
#
# No other rank deficiency is accepted.
# ============================================================

get_metric <- function(
    module_name,
    metric_name
) {
  
  design_diagnostics %>%
    filter(
      module ==
        module_name,
      metric ==
        metric_name
    ) %>%
    arrange(
      horizon
    )
}


# ------------------------------------------------------------
# R2.3
# ------------------------------------------------------------

gate_r2_3_cont <- get_metric(
  "R2_3_CONTINUOUS",
  "rank_deficiency"
)


gate_r2_3_binary <- get_metric(
  "R2_3_BINARY",
  "rank_deficiency"
)


gate_r2_3_both_base_def <- get_metric(
  "R2_3_BOTH",
  "base_rank_deficiency"
)


gate_r2_3_both_full_def <- get_metric(
  "R2_3_BOTH",
  "full_rank_deficiency"
)


gate_r2_3_both_added <- get_metric(
  "R2_3_BOTH",
  "added_residualized_rank"
)


# ------------------------------------------------------------
# R2.4 descriptive
# ------------------------------------------------------------

gate_desc_q_lower_rank <- get_metric(
  "R2_4_DESCRIPTIVE_QUINTILE",
  "lower_order_q_block_residualized_rank"
)


gate_desc_base_def <- get_metric(
  "R2_4_DESCRIPTIVE_QUINTILE",
  "base_rank_deficiency"
)


gate_desc_full_def <- get_metric(
  "R2_4_DESCRIPTIVE_QUINTILE",
  "full_rank_deficiency"
)


gate_desc_added_delta <- get_metric(
  "R2_4_DESCRIPTIVE_QUINTILE",
  "focal_added_rank_full_minus_base"
)


gate_desc_added_resid <- get_metric(
  "R2_4_DESCRIPTIVE_QUINTILE",
  "shock_quintile_block_residualized_rank"
)


# ------------------------------------------------------------
# R2.4 formal
# ------------------------------------------------------------

gate_formal_q_lower_rank <- get_metric(
  "R2_4_FORMAL_LINEARITY",
  "lower_order_q_block_residualized_rank"
)


gate_formal_base_def <- get_metric(
  "R2_4_FORMAL_LINEARITY",
  "base_rank_deficiency"
)


gate_formal_full_def <- get_metric(
  "R2_4_FORMAL_LINEARITY",
  "full_rank_deficiency"
)


gate_formal_added_delta <- get_metric(
  "R2_4_FORMAL_LINEARITY",
  "focal_added_rank_full_minus_base"
)


gate_formal_added_resid <- get_metric(
  "R2_4_FORMAL_LINEARITY",
  "eight_deviation_block_residualized_rank"
)


# ------------------------------------------------------------
# R2.4 split slope
# ------------------------------------------------------------

gate_split_base_def <- get_metric(
  "R2_4_SPLIT_SLOPE",
  "base_rank_deficiency"
)


gate_split_full_def <- get_metric(
  "R2_4_SPLIT_SLOPE",
  "full_rank_deficiency"
)


gate_split_added_delta <- get_metric(
  "R2_4_SPLIT_SLOPE",
  "focal_added_rank_full_minus_base"
)


gate_split_added_resid <- get_metric(
  "R2_4_SPLIT_SLOPE",
  "triple_interaction_residualized_rank"
)


# ------------------------------------------------------------
# Evaluate all gates
# ------------------------------------------------------------

all_identified <- (
  
  # Q1 / country-FE provenance
  Q1_TIME_INVARIANT_20_OF_20 &&
    
    # R2.3 continuous
    nrow(
      gate_r2_3_cont
    ) ==
    13L &&
    all(
      gate_r2_3_cont$value_num ==
        0
    ) &&
    
    # R2.3 binary
    nrow(
      gate_r2_3_binary
    ) ==
    13L &&
    all(
      gate_r2_3_binary$value_num ==
        0
    ) &&
    
    # R2.3 BOTH
    nrow(
      gate_r2_3_both_base_def
    ) ==
    13L &&
    all(
      gate_r2_3_both_base_def$value_num ==
        0
    ) &&
    
    nrow(
      gate_r2_3_both_full_def
    ) ==
    13L &&
    all(
      gate_r2_3_both_full_def$value_num ==
        0
    ) &&
    
    nrow(
      gate_r2_3_both_added
    ) ==
    13L &&
    all(
      gate_r2_3_both_added$value_num ==
        1
    ) &&
    
    # R2.4 descriptive lower-order FE absorption
    nrow(
      gate_desc_q_lower_rank
    ) ==
    13L &&
    all(
      gate_desc_q_lower_rank$value_num ==
        3
    ) &&
    
    nrow(
      gate_desc_base_def
    ) ==
    13L &&
    all(
      gate_desc_base_def$value_num ==
        1
    ) &&
    
    nrow(
      gate_desc_full_def
    ) ==
    13L &&
    all(
      gate_desc_full_def$value_num ==
        1
    ) &&
    
    # R2.4 descriptive focal interactions
    nrow(
      gate_desc_added_delta
    ) ==
    13L &&
    all(
      gate_desc_added_delta$value_num ==
        4
    ) &&
    
    nrow(
      gate_desc_added_resid
    ) ==
    13L &&
    all(
      gate_desc_added_resid$value_num ==
        4
    ) &&
    
    # R2.4 formal lower-order FE absorption
    nrow(
      gate_formal_q_lower_rank
    ) ==
    13L &&
    all(
      gate_formal_q_lower_rank$value_num ==
        3
    ) &&
    
    nrow(
      gate_formal_base_def
    ) ==
    13L &&
    all(
      gate_formal_base_def$value_num ==
        1
    ) &&
    
    nrow(
      gate_formal_full_def
    ) ==
    13L &&
    all(
      gate_formal_full_def$value_num ==
        1
    ) &&
    
    # R2.4 formal focal interactions
    nrow(
      gate_formal_added_delta
    ) ==
    13L &&
    all(
      gate_formal_added_delta$value_num ==
        8
    ) &&
    
    nrow(
      gate_formal_added_resid
    ) ==
    13L &&
    all(
      gate_formal_added_resid$value_num ==
        8
    ) &&
    
    # R2.4 pooled split slope
    nrow(
      gate_split_base_def
    ) ==
    13L &&
    all(
      gate_split_base_def$value_num ==
        0
    ) &&
    
    nrow(
      gate_split_full_def
    ) ==
    13L &&
    all(
      gate_split_full_def$value_num ==
        0
    ) &&
    
    nrow(
      gate_split_added_delta
    ) ==
    13L &&
    all(
      gate_split_added_delta$value_num ==
        1
    ) &&
    
    nrow(
      gate_split_added_resid
    ) ==
    13L &&
    all(
      gate_split_added_resid$value_num ==
        1
    )
)


if (!all_identified) {
  
  cat(
    "\nIDENTIFICATION GATE FAILURE\n",
    "===========================\n",
    sep = ""
  )
  
  
  failed_gate_rows <- design_diagnostics %>%
    filter(
      
      # R2.3
      (
        module ==
          "R2_3_CONTINUOUS" &
          metric ==
          "rank_deficiency" &
          value_num !=
          0
      ) |
        
        (
          module ==
            "R2_3_BINARY" &
            metric ==
            "rank_deficiency" &
            value_num !=
            0
        ) |
        
        (
          module ==
            "R2_3_BOTH" &
            metric ==
            "base_rank_deficiency" &
            value_num !=
            0
        ) |
        
        (
          module ==
            "R2_3_BOTH" &
            metric ==
            "full_rank_deficiency" &
            value_num !=
            0
        ) |
        
        (
          module ==
            "R2_3_BOTH" &
            metric ==
            "added_residualized_rank" &
            value_num !=
            1
        ) |
        
        # R2.4 descriptive
        (
          module ==
            "R2_4_DESCRIPTIVE_QUINTILE" &
            metric ==
            "lower_order_q_block_residualized_rank" &
            value_num !=
            3
        ) |
        
        (
          module ==
            "R2_4_DESCRIPTIVE_QUINTILE" &
            metric ==
            "base_rank_deficiency" &
            value_num !=
            1
        ) |
        
        (
          module ==
            "R2_4_DESCRIPTIVE_QUINTILE" &
            metric ==
            "full_rank_deficiency" &
            value_num !=
            1
        ) |
        
        (
          module ==
            "R2_4_DESCRIPTIVE_QUINTILE" &
            metric ==
            "focal_added_rank_full_minus_base" &
            value_num !=
            4
        ) |
        
        (
          module ==
            "R2_4_DESCRIPTIVE_QUINTILE" &
            metric ==
            "shock_quintile_block_residualized_rank" &
            value_num !=
            4
        ) |
        
        # R2.4 formal
        (
          module ==
            "R2_4_FORMAL_LINEARITY" &
            metric ==
            "lower_order_q_block_residualized_rank" &
            value_num !=
            3
        ) |
        
        (
          module ==
            "R2_4_FORMAL_LINEARITY" &
            metric ==
            "base_rank_deficiency" &
            value_num !=
            1
        ) |
        
        (
          module ==
            "R2_4_FORMAL_LINEARITY" &
            metric ==
            "full_rank_deficiency" &
            value_num !=
            1
        ) |
        
        (
          module ==
            "R2_4_FORMAL_LINEARITY" &
            metric ==
            "focal_added_rank_full_minus_base" &
            value_num !=
            8
        ) |
        
        (
          module ==
            "R2_4_FORMAL_LINEARITY" &
            metric ==
            "eight_deviation_block_residualized_rank" &
            value_num !=
            8
        ) |
        
        # split slope
        (
          module ==
            "R2_4_SPLIT_SLOPE" &
            metric ==
            "base_rank_deficiency" &
            value_num !=
            0
        ) |
        
        (
          module ==
            "R2_4_SPLIT_SLOPE" &
            metric ==
            "full_rank_deficiency" &
            value_num !=
            0
        ) |
        
        (
          module ==
            "R2_4_SPLIT_SLOPE" &
            metric ==
            "focal_added_rank_full_minus_base" &
            value_num !=
            1
        ) |
        
        (
          module ==
            "R2_4_SPLIT_SLOPE" &
            metric ==
            "triple_interaction_residualized_rank" &
            value_num !=
            1
        )
    )
  
  
  print(
    failed_gate_rows,
    n = Inf,
    width = Inf
  )
  
  
  if (!Q1_TIME_INVARIANT_20_OF_20) {
    
    cat(
      "\nQ1 country-FE provenance failure:\n"
    )
    
    print(
      q1_country_fe_audit %>%
        filter(
          q1_n_distinct !=
            1L
        ),
      n = Inf,
      width = Inf
    )
  }
  
  
  stop(
    paste0(
      "R2.3/R2.4 identification gate failed. ",
      "Do not estimate outcome regressions. ",
      "Do not change cutoffs, bin count, exporter classification, ",
      "or model specifications in response to the failure."
    ),
    call. = FALSE
  )
}


# ============================================================
# 15. Frozen design contract
# ============================================================

design_contract <- bind_rows(
  
  tibble(
    section =
      "IDENTITY",
    
    item = c(
      "producer",
      "producer_sha256",
      "post_panel_sha256",
      "baseline_script_08_sha256",
      "baseline_result_sha256",
      "r2_9_00_script_sha256",
      "r2_9_sample_contract_sha256",
      "r2_9_sample_keys_sha256",
      "r2_9_sample_audit_sha256",
      "r2_9_closeout_note_sha256"
    ),
    
    value = c(
      SCRIPT_REL,
      PRODUCER_SHA256,
      EXPECTED_PANEL_SHA256,
      EXPECTED_BASELINE_SCRIPT_SHA256,
      EXPECTED_BASELINE_RESULT_SHA256,
      EXPECTED_R2_9_00_SCRIPT_SHA256,
      EXPECTED_SAMPLE_CONTRACT_SHA256,
      EXPECTED_SAMPLE_KEYS_SHA256,
      EXPECTED_SAMPLE_AUDIT_SHA256,
      EXPECTED_R2_9_CLOSEOUT_SHA256
    )
  ),
  
  
  tibble(
    section =
      "SHOCK_PROVENANCE",
    
    item = c(
      "authoritative_revised_shock",
      "authoritative_continuous_interaction",
      "current_continuous_interaction_identity_max_abs_diff",
      "legacy_binary_interaction",
      "legacy_binary_interaction_identity_max_abs_diff",
      "legacy_interaction_used_in_revised_models",
      "raw_to_z_affine_intercept",
      "raw_to_z_affine_slope",
      "raw_to_z_correlation",
      "raw_to_z_max_abs_residual"
    ),
    
    value = c(
      "oil_supply_shock_z",
      "oil_supply_z_x_exposure_lag1y_z",
      fmt17(
        current_shock_exposure_diff
      ),
      "oil_supply_x_exporter = oil_supply_shock × exporter_dummy",
      fmt17(
        legacy_raw_exporter_diff
      ),
      "NO",
      fmt17(
        RAW_Z_INTERCEPT
      ),
      fmt17(
        RAW_Z_SLOPE
      ),
      fmt17(
        RAW_Z_CORRELATION
      ),
      fmt17(
        RAW_Z_MAX_ABS_RESIDUAL
      )
    )
  ),
  
  
  tibble(
    section =
      "EXPORTER_BINARY",
    
    item = c(
      "binary_source",
      "binary_source_panel_sha256",
      "binary_time_invariant",
      "n_exporters",
      "n_importers",
      "exporter_mapping_content_sha256",
      "revised_binary_interaction"
    ),
    
    value = c(
      "panel_monthly_main_20c.csv::exporter_dummy",
      EXPECTED_PANEL_SHA256,
      "20/20 countries PASS on model_ready_main support",
      as.character(
        N_EXPORTERS
      ),
      as.character(
        N_IMPORTERS
      ),
      EXPORTER_MAPPING_CONTENT_SHA256,
      "oil_supply_shock_z × exporter_dummy"
    )
  ),
  
  
  tibble(
    section =
      "COMMON_SAMPLE",
    
    item = c(
      "horizons",
      "exact_sample_source",
      "sample_rule",
      "exposure_scale",
      "quintile_cutoff_support"
    ),
    
    value = c(
      "0:12",
      "R2_9_00 frozen exact horizon-specific keys",
      "Same exact country-month support across R2.3/R2.4 specifications within each horizon",
      "Frozen panel energy_exposure_lag1y_z scale; no re-standardization",
      "h=0 exact support, 5520 country-month observations"
    )
  ),
  
  
  tibble(
    section =
      "R2_3",
    
    item = c(
      "continuous_model",
      "binary_model",
      "both_model",
      "gpt_b2",
      "expected_continuous_sign",
      "survival_evaluation",
      "strong_survival",
      "marginal_survival",
      "point_estimate_survival",
      "h11_role",
      "magnitude_retention_threshold"
    ),
    
    value = c(
      "Shock_z×Exposure + Exposure + controls + country/date FE",
      "Shock_z×Exporter + controls + country/date FE",
      "Shock_z×Exposure + Shock_z×Exporter + Exposure + controls + country/date FE",
      "Excluded",
      "negative",
      "Evaluate sign, coefficient, CI and p-band at every h=0:12; h=11 highlighted only",
      "same expected sign and p < 0.05",
      "same expected sign and 0.05 <= p < 0.10",
      "same expected sign and p >= 0.10",
      "existing manuscript reporting horizon; not sole survival decision rule",
      "NONE"
    )
  ),
  
  
  tibble(
    section =
      "R2_4_QUINTILES",
    
    item = c(
      "cutoff_source",
      "cutoff_source_unit",
      "cutoff_source_n",
      "cutoff_method",
      "cutoff_rule",
      "cutoff_recalculation",
      "reference_group",
      "q1_country_fe_status",
      "q1_country_set",
      "q1_country_set_sha256",
      "expected_lower_order_rank_structure",
      "descriptive_estimand",
      "shape_reporting",
      "adjacent_contrast_inference",
      "spline"
    ),
    
    value = c(
      "R2_9_00 h=0 exact support",
      "country-month observations; no country-year de-duplication",
      "5520",
      "stats::quantile(type=7)",
      paste0(
        "Q1 x<=P20; ",
        "Q2 P20<x<=P40; ",
        "Q3 P40<x<=P60; ",
        "Q4 P60<x<=P80; ",
        "Q5 x>P80"
      ),
      "Never recompute by horizon or subgroup",
      "Q1",
      "Q1 membership is time-invariant within all 20 countries on frozen h=0 support",
      paste(
        Q1_ALWAYS_COUNTRIES,
        collapse = "|"
      ),
      Q1_COUNTRY_SET_SHA256,
      paste0(
        "Q2-Q5 conditional rank after controls and FE = 3; ",
        "exactly one lower-order dimension is absorbed by country FE"
      ),
      "Shock_z×Q2-Q5 are response differentials relative to Q1",
      paste0(
        "Report Q2-Q5 estimates and CIs; ",
        "theta3-theta2, theta4-theta3, theta5-theta4; ",
        "record whether theta2>=theta3>=theta4>=theta5"
      ),
      "All adjacent contrasts must use the full coefficient covariance matrix",
      "Excluded from primary R2.4 design"
    )
  ),
  
  
  tibble(
    section =
      "R2_4_DESCRIPTIVE_IDENTIFICATION",
    
    item = c(
      "expected_base_rank_deficiency",
      "expected_full_rank_deficiency",
      "required_focal_added_rank",
      "allowed_collinearity_source",
      "forbidden_collinearity"
    ),
    
    value = c(
      "1",
      "1",
      "4",
      paste0(
        "One lower-order Q2-Q5 linear combination absorbed by country FE ",
        "through time-invariant Q1 membership"
      ),
      "Any loss of rank among Shock_z×Q2-Q5"
    )
  ),
  
  
  tibble(
    section =
      "R2_4_FORMAL_LINEARITY",
    
    item = c(
      "test_type",
      "base_model",
      "eight_added_deviations",
      "joint_null",
      "expected_base_rank_deficiency",
      "expected_full_rank_deficiency",
      "required_focal_added_rank",
      "allowed_collinearity_source",
      "forbidden_collinearity",
      "if_not_rejected",
      "if_rejected",
      "rank_failure_rule"
    ),
    
    value = c(
      "adapted targeted nested Wald test for deviations from the linear exposure-shock interaction",
      paste0(
        "Shock_z×Exposure + Exposure + Q2-Q5 + Exposure×Q2-Q5 + ",
        "controls + country/date FE"
      ),
      "Shock_z×Q2-Q5 plus Shock_z×Exposure×Q2-Q5",
      "all 8 shock-response deviation coefficients jointly equal zero",
      "1",
      "1",
      "8",
      paste0(
        "One lower-order Q2-Q5 linear combination absorbed by country FE ",
        "through time-invariant Q1 membership"
      ),
      paste0(
        "Any loss of rank among Shock_z×Q2-Q5 or ",
        "Shock_z×Exposure×Q2-Q5"
      ),
      paste0(
        "No statistically detectable quintile-specific deviation from the ",
        "linear interaction; does not prove exact linearity"
      ),
      paste0(
        "Quintile structure contains shock-response heterogeneity not captured ",
        "by the constant-slope linear interaction"
      ),
      paste0(
        "If focal eight-deviation rank is below 8 at any horizon, stop; ",
        "do not change bins, cutoffs or test after observing results"
      )
    )
  ),
  
  
  tibble(
    section =
      "R2_4_SPLIT_SLOPE",
    
    item = c(
      "pooled_model",
      "identification_source",
      "importer_slope",
      "exporter_slope",
      "slope_difference",
      "linear_combination_inference"
    ),
    
    value = c(
      paste0(
        "Shock_z×Exposure + Shock_z×Exporter + ",
        "Shock_z×Exposure×Exporter + Exposure + Exposure×Exporter + ",
        "controls + country/date FE"
      ),
      paste0(
        "Exporter-specific slope is identified from within-exporter variation ",
        "in exposure interacted with the common standardized shock, ",
        "within the pooled 20-country model"
      ),
      "beta_h",
      "beta_h + delta_h",
      "delta_h",
      paste0(
        "SE/CI/p for beta_h + delta_h must use the full coefficient covariance, ",
        "including 2*Cov(beta_h,delta_h)"
      )
    )
  ),
  
  
  tibble(
    section =
      "FUTURE_ESTIMATION_COLLINEARITY_RULE",
    
    item = c(
      "descriptive_fixest_rule",
      "formal_fixest_rule",
      "focal_term_deletion_rule"
    ),
    
    value = c(
      paste0(
        "A single lower-order quintile-membership collinearity caused by ",
        "country-FE absorption is expected and permitted"
      ),
      paste0(
        "A single lower-order quintile-membership collinearity caused by ",
        "country-FE absorption is expected and permitted"
      ),
      paste0(
        "Any collinearity deletion or omission involving a focal ",
        "Shock×Qj or Shock×Exposure×Qj term requires STOP"
      )
    )
  ),
  
  
  tibble(
    section =
      "INFERENCE_AND_REPORTING",
    
    item = c(
      "future_vcov",
      "functional_form_vs_inference_robustness",
      "result_driven_redesign",
      "monotonicity_indicator",
      "outcome_regression_status",
      "manuscript_status"
    ),
    
    value = c(
      "two-way clustered by iso3 and date_fe",
      paste0(
        "R2.3/R2.4 answer functional-form/specification robustness; ",
        "R2.9 separately answers inference robustness"
      ),
      "PROHIBITED",
      "point-estimate ordering only; not a significance classification",
      "NOT RUN",
      "UNCHANGED"
    )
  )
)


# ============================================================
# 16. Summary diagnostics for audit
# ============================================================

h11_both_corr <- design_diagnostics %>%
  filter(
    module ==
      "R2_3_BOTH",
    horizon ==
      MAIN_REPORTING_HORIZON,
    metric ==
      "partial_corr_shockXexposure_vs_shockXexporter"
  ) %>%
  pull(
    value_num
  )


h11_desc_q_rank <- design_diagnostics %>%
  filter(
    module ==
      "R2_4_DESCRIPTIVE_QUINTILE",
    horizon ==
      MAIN_REPORTING_HORIZON,
    metric ==
      "lower_order_q_block_residualized_rank"
  ) %>%
  pull(
    value_num
  )


h11_desc_base_def <- design_diagnostics %>%
  filter(
    module ==
      "R2_4_DESCRIPTIVE_QUINTILE",
    horizon ==
      MAIN_REPORTING_HORIZON,
    metric ==
      "base_rank_deficiency"
  ) %>%
  pull(
    value_num
  )


h11_desc_full_def <- design_diagnostics %>%
  filter(
    module ==
      "R2_4_DESCRIPTIVE_QUINTILE",
    horizon ==
      MAIN_REPORTING_HORIZON,
    metric ==
      "full_rank_deficiency"
  ) %>%
  pull(
    value_num
  )


h11_desc_focal_rank <- design_diagnostics %>%
  filter(
    module ==
      "R2_4_DESCRIPTIVE_QUINTILE",
    horizon ==
      MAIN_REPORTING_HORIZON,
    metric ==
      "shock_quintile_block_residualized_rank"
  ) %>%
  pull(
    value_num
  )


h11_formal_base_def <- design_diagnostics %>%
  filter(
    module ==
      "R2_4_FORMAL_LINEARITY",
    horizon ==
      MAIN_REPORTING_HORIZON,
    metric ==
      "base_rank_deficiency"
  ) %>%
  pull(
    value_num
  )


h11_formal_full_def <- design_diagnostics %>%
  filter(
    module ==
      "R2_4_FORMAL_LINEARITY",
    horizon ==
      MAIN_REPORTING_HORIZON,
    metric ==
      "full_rank_deficiency"
  ) %>%
  pull(
    value_num
  )


h11_formal_rank <- design_diagnostics %>%
  filter(
    module ==
      "R2_4_FORMAL_LINEARITY",
    horizon ==
      MAIN_REPORTING_HORIZON,
    metric ==
      "eight_deviation_block_residualized_rank"
  ) %>%
  pull(
    value_num
  )


h11_split_rank <- design_diagnostics %>%
  filter(
    module ==
      "R2_4_SPLIT_SLOPE",
    horizon ==
      MAIN_REPORTING_HORIZON,
    metric ==
      "triple_interaction_residualized_rank"
  ) %>%
  pull(
    value_num
  )


# ============================================================
# 17. Output paths
# ============================================================

OUT_DIR <- file.path(
  PROJECT_ROOT,
  "results/tables"
)


OUT_CONTRACT <- file.path(
  OUT_DIR,
  "model_b_preflight_design_contract.csv"
)


OUT_EXPORTER_MAPPING <- file.path(
  OUT_DIR,
  "model_b_preflight_exporter_mapping.csv"
)


OUT_QUINTILE_CUTOFFS <- file.path(
  OUT_DIR,
  "model_b_preflight_quintile_cutoffs.csv"
)


OUT_EXACT_SAMPLE <- file.path(
  OUT_DIR,
  "model_b_preflight_exact_sample_check.csv"
)


OUT_QUINTILE_SUPPORT <- file.path(
  OUT_DIR,
  "model_b_preflight_quintile_support.csv"
)


OUT_COUNTRY_QUINTILE_SUPPORT <- file.path(
  OUT_DIR,
  "model_b_preflight_country_quintile_support.csv"
)


OUT_COUNTRY_TRANSITIONS <- file.path(
  OUT_DIR,
  "model_b_preflight_country_quintile_transitions.csv"
)


OUT_QUINTILE_EXPORTER <- file.path(
  OUT_DIR,
  "model_b_preflight_quintile_exporter_crosswalk.csv"
)


OUT_Q1_FE_AUDIT <- file.path(
  OUT_DIR,
  "model_b_preflight_q1_country_fe_absorption.csv"
)


OUT_DIAGNOSTICS <- file.path(
  OUT_DIR,
  "model_b_preflight_design_diagnostics.csv"
)


OUT_AUDIT <- file.path(
  OUT_DIR,
  "model_b_preflight_audit.csv"
)


# ============================================================
# 18. Write deterministic non-audit outputs first
# ============================================================

contract_sha <- write_csv_identity_safe(
  design_contract,
  OUT_CONTRACT
)


exporter_mapping_sha <- write_csv_identity_safe(
  exporter_mapping,
  OUT_EXPORTER_MAPPING
)


quintile_cutoffs_sha <- write_csv_identity_safe(
  quintile_cutoff_table,
  OUT_QUINTILE_CUTOFFS
)


exact_sample_sha <- write_csv_identity_safe(
  exact_sample_check,
  OUT_EXACT_SAMPLE
)


quintile_support_sha <- write_csv_identity_safe(
  quintile_support,
  OUT_QUINTILE_SUPPORT
)


country_quintile_support_sha <- write_csv_identity_safe(
  country_quintile_support,
  OUT_COUNTRY_QUINTILE_SUPPORT
)


country_transitions_sha <- write_csv_identity_safe(
  country_quintile_transitions,
  OUT_COUNTRY_TRANSITIONS
)


quintile_exporter_sha <- write_csv_identity_safe(
  quintile_exporter_crosswalk,
  OUT_QUINTILE_EXPORTER
)


q1_fe_audit_sha <- write_csv_identity_safe(
  q1_country_fe_audit,
  OUT_Q1_FE_AUDIT
)


diagnostics_sha <- write_csv_identity_safe(
  design_diagnostics,
  OUT_DIAGNOSTICS
)


# ============================================================
# 19. Persistent preflight audit
#
# Deliberately excludes:
#   - launch_mode
#   - absolute project_root
#
# source() vs Rscript therefore does not alter output identity.
# ============================================================

preflight_audit <- tibble(
  item = c(
    "audit_schema",
    "producer",
    "producer_sha256",
    "post_panel_sha256",
    "baseline_script_08_sha256",
    "baseline_result_sha256",
    "r2_9_00_sample_contract_sha256",
    "r2_9_00_sample_keys_sha256",
    "r2_9_closeout_note_sha256",
    
    "exact_horizon_support",
    
    "exporter_dummy_source",
    "exporter_mapping_content_sha256",
    "n_exporters",
    "n_importers",
    
    "authoritative_revised_shock",
    "authoritative_continuous_interaction",
    "current_shock_exposure_identity_max_abs_diff",
    "legacy_binary_interaction_definition",
    "legacy_binary_interaction_max_abs_diff",
    "legacy_binary_interaction_used_in_revised_models",
    
    "raw_to_z_affine_intercept",
    "raw_to_z_affine_slope",
    "raw_to_z_correlation",
    "raw_to_z_max_abs_residual",
    
    "quintile_source",
    "quintile_p20",
    "quintile_p40",
    "quintile_p60",
    "quintile_p80",
    "quintile_strictly_increasing",
    "q5_equivalent_to_exporter_dummy",
    
    "q1_membership_time_invariant_20_of_20",
    "q1_always_country_count",
    "q1_always_country_set",
    "q1_country_set_sha256",
    
    "expected_lower_order_q_rank_after_FE_controls",
    "expected_descriptive_base_rank_deficiency",
    "expected_descriptive_full_rank_deficiency",
    "required_descriptive_focal_rank",
    "expected_formal_base_rank_deficiency",
    "expected_formal_full_rank_deficiency",
    "required_formal_focal_rank",
    
    "h11_both_partial_correlation",
    "h11_lower_order_q_rank",
    "h11_descriptive_base_rank_deficiency",
    "h11_descriptive_full_rank_deficiency",
    "h11_descriptive_focal_rank",
    "h11_formal_base_rank_deficiency",
    "h11_formal_full_rank_deficiency",
    "h11_formal_eight_deviation_rank",
    "h11_split_slope_added_rank",
    
    "all_design_identification_gates",
    
    "design_contract_sha256",
    "exporter_mapping_sha256",
    "quintile_cutoffs_sha256",
    "exact_sample_check_sha256",
    "quintile_support_sha256",
    "country_quintile_support_sha256",
    "country_quintile_transitions_sha256",
    "quintile_exporter_crosswalk_sha256",
    "q1_country_fe_absorption_sha256",
    "design_diagnostics_sha256",
    
    "outcome_regression",
    "gate_interpretation",
    "status"
  ),
  
  value = c(
    "R2_3_R2_4_00_design_preflight_v4",
    SCRIPT_REL,
    PRODUCER_SHA256,
    EXPECTED_PANEL_SHA256,
    EXPECTED_BASELINE_SCRIPT_SHA256,
    EXPECTED_BASELINE_RESULT_SHA256,
    EXPECTED_SAMPLE_CONTRACT_SHA256,
    EXPECTED_SAMPLE_KEYS_SHA256,
    EXPECTED_R2_9_CLOSEOUT_SHA256,
    
    "13/13 exact R2_9_00 horizons PASS",
    
    "panel_monthly_main_20c.csv::exporter_dummy",
    EXPORTER_MAPPING_CONTENT_SHA256,
    as.character(
      N_EXPORTERS
    ),
    as.character(
      N_IMPORTERS
    ),
    
    "oil_supply_shock_z",
    "oil_supply_z_x_exposure_lag1y_z",
    fmt17(
      current_shock_exposure_diff
    ),
    "oil_supply_x_exporter = oil_supply_shock × exporter_dummy",
    fmt17(
      legacy_raw_exporter_diff
    ),
    "NO",
    
    fmt17(
      RAW_Z_INTERCEPT
    ),
    fmt17(
      RAW_Z_SLOPE
    ),
    fmt17(
      RAW_Z_CORRELATION
    ),
    fmt17(
      RAW_Z_MAX_ABS_RESIDUAL
    ),
    
    "h=0 exact monthly support; n=5520; stats::quantile(type=7)",
    fmt17(
      quintile_cutoffs[[1]]
    ),
    fmt17(
      quintile_cutoffs[[2]]
    ),
    fmt17(
      quintile_cutoffs[[3]]
    ),
    fmt17(
      quintile_cutoffs[[4]]
    ),
    "TRUE",
    as.character(
      Q5_EQUIVALENT_TO_EXPORTER
    ),
    
    "TRUE",
    as.character(
      length(
        Q1_ALWAYS_COUNTRIES
      )
    ),
    paste(
      Q1_ALWAYS_COUNTRIES,
      collapse = "|"
    ),
    Q1_COUNTRY_SET_SHA256,
    
    "3",
    "1",
    "1",
    "4",
    "1",
    "1",
    "8",
    
    fmt17(
      h11_both_corr
    ),
    as.character(
      as.integer(
        h11_desc_q_rank
      )
    ),
    as.character(
      as.integer(
        h11_desc_base_def
      )
    ),
    as.character(
      as.integer(
        h11_desc_full_def
      )
    ),
    as.character(
      as.integer(
        h11_desc_focal_rank
      )
    ),
    as.character(
      as.integer(
        h11_formal_base_def
      )
    ),
    as.character(
      as.integer(
        h11_formal_full_def
      )
    ),
    as.character(
      as.integer(
        h11_formal_rank
      )
    ),
    as.character(
      as.integer(
        h11_split_rank
      )
    ),
    
    "PASS",
    
    contract_sha,
    exporter_mapping_sha,
    quintile_cutoffs_sha,
    exact_sample_sha,
    quintile_support_sha,
    country_quintile_support_sha,
    country_transitions_sha,
    quintile_exporter_sha,
    q1_fe_audit_sha,
    diagnostics_sha,
    
    "NOT RUN",
    paste0(
      "R2.4 permits exactly one lower-order quintile/FE redundancy ",
      "because Q1 membership is country-time-invariant. ",
      "All focal shock-interaction dimensions must remain fully identified. ",
      "No outcome model has been estimated."
    ),
    "PASS"
  )
)


audit_sha <- write_csv_identity_safe(
  preflight_audit,
  OUT_AUDIT
)


# ============================================================
# 20. Console closeout
# ============================================================

cat(
  "\nR2.3 / R2.4 DESIGN PREFLIGHT CLOSEOUT\n",
  "======================================\n",
  sep = ""
)


cat(
  "POST PANEL | PASS\n"
)


cat(
  "R2_9_00 EXACT SAMPLE | 13/13 PASS\n"
)


cat(
  "R2_9 CLOSEOUT NOTE | PASS\n"
)


cat(
  "EXPORTER DUMMY SOURCE | frozen POST panel\n"
)


cat(
  "EXPORTERS / IMPORTERS | ",
  N_EXPORTERS,
  " / ",
  N_IMPORTERS,
  "\n",
  sep = ""
)


cat(
  "EXPORTER MAPPING CONTENT SHA256 | ",
  EXPORTER_MAPPING_CONTENT_SHA256,
  "\n",
  sep = ""
)


cat(
  "LEGACY oil_supply_x_exporter | raw shock × exporter_dummy | PASS\n"
)


cat(
  "LEGACY FIELD USED IN REVISED MODELS | NO\n"
)


cat(
  "CURRENT revised Shock×Exporter | standardized shock × exporter_dummy\n"
)


cat(
  "CURRENT Shock_z×Exposure identity max diff | ",
  fmt17(
    current_shock_exposure_diff
  ),
  "\n",
  sep = ""
)


cat(
  "LEGACY raw Shock×Exporter identity max diff | ",
  fmt17(
    legacy_raw_exporter_diff
  ),
  "\n",
  sep = ""
)


cat(
  "RAW/Z SHOCK affine max residual | ",
  fmt17(
    RAW_Z_MAX_ABS_RESIDUAL
  ),
  "\n",
  sep = ""
)


cat(
  "QUINTILE SOURCE | h=0 exact support / 5520 country-month rows\n"
)


cat(
  "P20 | ",
  fmt17(
    quintile_cutoffs[[1]]
  ),
  "\n",
  sep = ""
)


cat(
  "P40 | ",
  fmt17(
    quintile_cutoffs[[2]]
  ),
  "\n",
  sep = ""
)


cat(
  "P60 | ",
  fmt17(
    quintile_cutoffs[[3]]
  ),
  "\n",
  sep = ""
)


cat(
  "P80 | ",
  fmt17(
    quintile_cutoffs[[4]]
  ),
  "\n",
  sep = ""
)


cat(
  "QUINTILE CUTOFFS STRICTLY INCREASING | PASS\n"
)


cat(
  "Q5 EQUIVALENT TO EXPORTER DUMMY | ",
  Q5_EQUIVALENT_TO_EXPORTER,
  "\n",
  sep = ""
)


cat(
  "Q1 MEMBERSHIP TIME-INVARIANT | 20/20 PASS\n"
)


cat(
  "Q1 COUNTRY SET | ",
  paste(
    Q1_ALWAYS_COUNTRIES,
    collapse = "|"
  ),
  "\n",
  sep = ""
)


cat(
  "R2.3 CONTINUOUS IDENTIFICATION | 13/13 PASS\n"
)


cat(
  "R2.3 BINARY IDENTIFICATION | 13/13 PASS\n"
)


cat(
  "R2.3 BOTH ADDED RANK | 13/13 = 1 PASS\n"
)


cat(
  "R2.4 LOWER-ORDER Q BLOCK RANK | 13/13 = 3 PASS\n"
)


cat(
  "R2.4 DESCRIPTIVE BASE/FULL DEFICIENCY | 13/13 = 1/1 EXPECTED PASS\n"
)


cat(
  "R2.4 DESCRIPTIVE FOCAL ADDED RANK | 13/13 = 4 PASS\n"
)


cat(
  "R2.4 FORMAL BASE/FULL DEFICIENCY | 13/13 = 1/1 EXPECTED PASS\n"
)


cat(
  "R2.4 FORMAL EIGHT-DEVIATION RANK | 13/13 = 8 PASS\n"
)


cat(
  "R2.4 SPLIT-SLOPE ADDED RANK | 13/13 = 1 PASS\n"
)


cat(
  "h=11 BOTH PARTIAL CORRELATION | ",
  fmt17(
    h11_both_corr
  ),
  "\n",
  sep = ""
)


cat(
  "MODEL ESTIMATION | NOT RUN\n"
)


cat(
  "MANUSCRIPT | UNCHANGED\n"
)


cat(
  "STATUS | R2_3_R2_4_00 PREFLIGHT PASS\n"
)


cat(
  "\nOUTPUT SHA256\n",
  "=============\n",
  sep = ""
)


cat(
  "design_contract | ",
  contract_sha,
  "\n",
  sep = ""
)


cat(
  "exporter_mapping | ",
  exporter_mapping_sha,
  "\n",
  sep = ""
)


cat(
  "quintile_cutoffs | ",
  quintile_cutoffs_sha,
  "\n",
  sep = ""
)


cat(
  "exact_sample_check | ",
  exact_sample_sha,
  "\n",
  sep = ""
)


cat(
  "quintile_support | ",
  quintile_support_sha,
  "\n",
  sep = ""
)


cat(
  "country_quintile_support | ",
  country_quintile_support_sha,
  "\n",
  sep = ""
)


cat(
  "country_quintile_transitions | ",
  country_transitions_sha,
  "\n",
  sep = ""
)


cat(
  "quintile_exporter_crosswalk | ",
  quintile_exporter_sha,
  "\n",
  sep = ""
)


cat(
  "q1_country_fe_absorption | ",
  q1_fe_audit_sha,
  "\n",
  sep = ""
)


cat(
  "design_diagnostics | ",
  diagnostics_sha,
  "\n",
  sep = ""
)


cat(
  "preflight_audit | ",
  audit_sha,
  "\n",
  sep = ""
)