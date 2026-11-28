options(
  stringsAsFactors = FALSE,
  scipen = 999,
  width = 180
)

# ==============================================================================
# R2_3_01_estimate_binary_vs_continuous.R
#
# R2.3 Binary vs continuous energy-exposure robustness
#
# 3 specifications × 13 horizons = 39 model fits
#
# 1. Continuous only
#    Shock_z × Exposure + Exposure + controls + country/date FE
#
# 2. Binary only
#    Shock_z × Exporter + controls + country/date FE
#
# 3. Continuous + Binary
#    Shock_z × Exposure + Shock_z × Exporter
#    + Exposure + controls + country/date FE
#
# Inference:
#   vcov = ~ iso3 + date_fe
#
# IMPORTANT
# ---------
# Continuous-only B1 is re-estimated first and must reproduce
# the frozen authoritative B1 before Phase B is allowed.
#
# Earlier provisional 7/13 exporter classification is SUPERSEDED.
# Authoritative POST-panel classification:
#
#   AUS CAN COL IDN KAZ MEX NOR ZAF = exporters
#   8 exporters / 12 importers
#
# Legacy oil_supply_x_exporter uses RAW oil_supply_shock.
# It is NOT used here.
#
# Revised binary interaction:
#   oil_supply_shock_z × exporter_dummy
#
# h=11 is a reporting highlight only.
# No global post-hoc survival threshold.
# No cross-model difference test.
# No manuscript modification.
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
  
  x <- model$collin.var
  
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


extract_result_rows <- function(
    model,
    model_name,
    horizon,
    data_used,
    focal_terms,
    sample_key_sha256) {
  
  coefficient_matrix <- as.matrix(
    fixest::coeftable(
      model
    )
  )
  
  stop_check(
    ncol(coefficient_matrix) >= 4L,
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
  
  
  missing_focal <- setdiff(
    focal_terms,
    coefficient_table$term
  )
  
  stop_check(
    length(missing_focal) == 0L,
    paste0(
      "FOCAL TERM MISSING after estimation.\n",
      "Model: ",
      model_name,
      "\nHorizon: ",
      horizon,
      "\nMissing: ",
      paste(
        missing_focal,
        collapse = " | "
      )
    )
  )
  
  
  confidence_matrix <- as.matrix(
    stats::confint(
      model,
      level = 0.95
    )
  )
  
  stop_check(
    ncol(confidence_matrix) >= 2L,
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
  
  
  n_obs <- as.integer(
    stats::nobs(
      model
    )
  )
  
  
  out <- coefficient_table %>%
    filter(
      term %in%
        focal_terms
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
        n_obs,
      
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
    nrow(out) ==
      length(
        focal_terms
      ),
    paste0(
      "Focal-row count mismatch for ",
      model_name,
      " h=",
      horizon
    )
  )
  
  out
}


# ==============================================================================
# 2. Canonical producer
# ==============================================================================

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

SCRIPT_REL <- "scripts_R/estimate_binary_vs_continuous.R"

CANONICAL_SCRIPT_PATH <- normalizePath(
  file.path(PROJECT_ROOT, SCRIPT_REL),
  winslash = "/",
  mustWork = TRUE
)

stop_check(
  identical(
    ACTUAL_SCRIPT_PATH,
    CANONICAL_SCRIPT_PATH
  ),
  "Producer was not launched from canonical path."
)

PRODUCER_SHA256 <- sha256_file(
  ACTUAL_SCRIPT_PATH
)

LAUNCH_MODE <- "Rscript"


cat(
  "\nR2.3 BINARY VS CONTINUOUS ESTIMATION\n",
  "====================================\n",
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

EXPECTED_MODEL_FITS <- 39L

EXPECTED_FOCAL_ROWS <- 52L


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


B1_MODEL_AUTHORITATIVE <-
  "Model_B1_oil_supply_x_energy_exposure_20c"

CORE_TERM <-
  "oil_supply_z_x_exposure_lag1y_z"

BINARY_TERM <-
  "shock_x_exporter"


MODEL_CONTINUOUS <-
  "R2_3_continuous_only"

MODEL_BINARY <-
  "R2_3_binary_only"

MODEL_BOTH <-
  "R2_3_continuous_plus_binary"


INTERACTION_TOLERANCE <- 1e-12

# Same strict numerical reproduction tolerance demonstrated
# by the R2.9 baseline replication work.
ESTIMATE_TOLERANCE <- 1e-12
STD_ERROR_TOLERANCE <- 1e-12
CI_TOLERANCE <- 1e-12
P_VALUE_TOLERANCE <- 1e-12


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
# 4. Frozen input paths / SHAs
# ==============================================================================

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


EXPECTED_FIXED_INPUTS <- c(
  
  post_panel =
    "63e4f97da912ca67e3e44f2312c3c7372baf4c054fb209c8203af72455dde68e",
  
  baseline_script_08 =
    "42b9f9f2c0e4562e03c0e101b26c5a44dea5747270cd4661443766ec8a10dde9",
  
  baseline_result =
    "8f3731f6ead63795f85e87503d14d70dfbe307fedba78d0a8c34153dcccd6a78",
  
  r2_9_sample_contract =
    "986a4d0dd5b92734557956ef7e7fa834e80eadc3dc8b0e28e4fe3be4933afad6",
  
  r2_9_sample_keys =
    "40931d24be9d2001b7aa48b389482c21d3676755cbf53c797fd00dd7234bcc17",
  
  r2_9_closeout_note =
    "a7b1a71a4d632dc8e2cd81accdbecbba8e131f5fdb3c21ec39da7cc4165983b2",
  
  r2_3_r2_4_preflight_script =
    "6d50a7d2a3117198bf7f03e8a9d5dee5d14676104857e05e9033e4b09ea5d2b0"
)


FIXED_INPUT_PATHS <- c(
  
  post_panel =
    IN_PANEL,
  
  baseline_script_08 =
    IN_BASELINE_SCRIPT,
  
  baseline_result =
    IN_BASELINE_RESULT,
  
  r2_9_sample_contract =
    IN_R2_9_SAMPLE_CONTRACT,
  
  r2_9_sample_keys =
    IN_R2_9_SAMPLE_KEYS,
  
  r2_9_closeout_note =
    IN_R2_9_CLOSEOUT,
  
  r2_3_r2_4_preflight_script =
    IN_PREFLIGHT_SCRIPT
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


# ==============================================================================
# 5. Gate all 11 frozen R2_3_R2_4_00 outputs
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
# 6. Read frozen panel / R2.9 contracts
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
  "oil_supply_shock_z",
  "gpt_z",
  "energy_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z",
  "exporter_dummy"
)


missing_panel_cols <- setdiff(
  required_panel_cols,
  names(panel)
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


sample_contract <- readr::read_csv(
  IN_R2_9_SAMPLE_CONTRACT,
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
  ) == 0L,
  paste0(
    "R2_9 sample contract missing column(s): ",
    paste(
      missing_contract_cols,
      collapse = " | "
    )
  )
)


sample_contract <- sample_contract %>%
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


missing_sample_key_cols <- setdiff(
  required_sample_key_cols,
  names(
    sample_keys
  )
)


stop_check(
  length(
    missing_sample_key_cols
  ) == 0L,
  paste0(
    "R2_9 sample-key file missing column(s): ",
    paste(
      missing_sample_key_cols,
      collapse = " | "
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
# 7. Superseded 7/13 mapping gate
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
    
    .groups = "drop"
  ) %>%
  arrange(
    iso3
  )


stop_check(
  all(
    exporter_map$n_distinct_dummy == 1L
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
  paste0(
    "Authoritative exporter set mismatch.\n",
    "Expected: ",
    paste(
      sort(
        EXPECTED_EXPORTERS
      ),
      collapse = "|"
    ),
    "\nObserved: ",
    paste(
      observed_exporters,
      collapse = "|"
    )
  )
)


stop_check(
  sum(
    exporter_map$exporter_dummy == 1L
  ) == EXPECTED_N_EXPORTERS,
  "Expected exactly 8 exporters."
)


stop_check(
  sum(
    exporter_map$exporter_dummy == 0L
  ) == EXPECTED_N_IMPORTERS,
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
    zaf_row$exporter_dummy[[1]] == 1L,
  "ZAF must be uniquely present and classified as exporter."
)


cat(
  "\nEXPORTER CLASSIFICATION CONTRACT\n",
  "================================\n",
  sep = ""
)

cat(
  "EARLIER PROVISIONAL 7/13 | SUPERSEDED\n"
)

cat(
  "AUTHORITATIVE | POST-panel exporter_dummy\n"
)

cat(
  "EXPORTERS | ",
  paste(
    observed_exporters,
    collapse = "|"
  ),
  "\n",
  sep = ""
)

cat(
  "COUNT | 8 exporters / 12 importers\n"
)

cat(
  "ZAF | exporter\n"
)

cat(
  "TIMING | corrected before R2.3 outcome estimation\n"
)


# ==============================================================================
# 8. Frozen continuous-interaction identity
# ==============================================================================

interaction_diff <- max(
  abs(
    main_sample$oil_supply_z_x_exposure_lag1y_z -
      main_sample$oil_supply_shock_z *
      main_sample$energy_exposure_lag1y_z
  )
)


stop_check(
  interaction_diff <=
    INTERACTION_TOLERANCE,
  paste0(
    "Frozen continuous interaction identity failed. Max abs diff = ",
    format(
      interaction_diff,
      scientific = TRUE
    )
  )
)


# ==============================================================================
# 9. Exact horizon-specific R2.9 samples
# ==============================================================================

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
          n = horizon
        ),
      
      lp_response =
        ln_exr_lead_h -
        ln_exr_lag1
    ) %>%
    ungroup() %>%
    mutate(
      exposure_lag1y_z_x_gpt_z =
        energy_exposure_lag1y_z *
        gpt_z,
      
      shock_x_exporter =
        oil_supply_shock_z *
        exporter_dummy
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
      "Frozen R2_9 sample_key strings disagree with iso3/date fields at h=",
      h
    )
  )
  
  
  stop_check(
    identical(
      actual_keys,
      frozen_sample_key_strings
    ),
    paste0(
      "Exact literal R2_9 sample_key mismatch at h=",
      h
    )
  )
  
  
  stop_check(
    identical(
      actual_keys,
      expected_keys_reconstructed
    ),
    paste0(
      "Reconstructed R2_9 sample-key sequence mismatch at h=",
      h
    )
  )
  
  
  stop_check(
    identical(
      actual_sha,
      contract_h$sample_key_sha256[[1]]
    ),
    paste0(
      "R2_9 sample-key SHA mismatch at h=",
      h,
      "\nExpected: ",
      contract_h$sample_key_sha256[[1]],
      "\nObserved: ",
      actual_sha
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
    ) + 1L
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
  "R2_9_00 file SHA gates | contract + keys PASS\n"
)

cat(
  "R2_9_00 literal sample_key | 13/13 PASS\n"
)

cat(
  "R2_9_00 exact horizon keys | 13/13 PASS\n"
)


# ==============================================================================
# 10. Read authoritative frozen B1
# ==============================================================================

baseline_result <- readr::read_csv(
  IN_BASELINE_RESULT,
  show_col_types = FALSE,
  progress = FALSE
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


missing_baseline_cols <- setdiff(
  required_baseline_cols,
  names(
    baseline_result
  )
)


stop_check(
  length(
    missing_baseline_cols
  ) == 0L,
  paste0(
    "Authoritative baseline result missing column(s): ",
    paste(
      missing_baseline_cols,
      collapse = " | "
    )
  )
)


frozen_b1 <- baseline_result %>%
  mutate(
    horizon =
      as.integer(
        horizon
      ),
    
    first_date =
      parse_month_date(
        first_date
      ),
    
    last_date =
      parse_month_date(
        last_date
      )
  ) %>%
  filter(
    model ==
      B1_MODEL_AUTHORITATIVE,
    
    term ==
      CORE_TERM
  ) %>%
  arrange(
    horizon
  )


stop_check(
  nrow(
    frozen_b1
  ) == 13L,
  paste0(
    "Frozen B1 key-term row count must equal 13; observed ",
    nrow(
      frozen_b1
    )
  )
)


stop_check(
  identical(
    frozen_b1$horizon,
    HORIZONS
  ),
  "Frozen B1 horizons are not exactly 0:12."
)


stop_check(
  !anyDuplicated(
    frozen_b1$horizon
  ),
  "Frozen B1 contains duplicated horizon rows."
)


# ==============================================================================
# 11. Model formulas
# ==============================================================================

FORMULA_CONTINUOUS <-
  lp_response ~
  oil_supply_z_x_exposure_lag1y_z +
  energy_exposure_lag1y_z +
  dln_exr_lag1 +
  dln_exr_lag2 |
  iso3 + date_fe


FORMULA_BINARY <-
  lp_response ~
  shock_x_exporter +
  dln_exr_lag1 +
  dln_exr_lag2 |
  iso3 + date_fe


FORMULA_BOTH <-
  lp_response ~
  oil_supply_z_x_exposure_lag1y_z +
  shock_x_exporter +
  energy_exposure_lag1y_z +
  dln_exr_lag1 +
  dln_exr_lag2 |
  iso3 + date_fe


formula_text <- c(
  
  R2_3_continuous_only =
    paste0(
      "lp_response ~ oil_supply_z_x_exposure_lag1y_z + ",
      "energy_exposure_lag1y_z + dln_exr_lag1 + dln_exr_lag2 | ",
      "iso3 + date_fe"
    ),
  
  R2_3_binary_only =
    paste0(
      "lp_response ~ shock_x_exporter + ",
      "dln_exr_lag1 + dln_exr_lag2 | ",
      "iso3 + date_fe"
    ),
  
  R2_3_continuous_plus_binary =
    paste0(
      "lp_response ~ oil_supply_z_x_exposure_lag1y_z + ",
      "shock_x_exporter + energy_exposure_lag1y_z + ",
      "dln_exr_lag1 + dln_exr_lag2 | iso3 + date_fe"
    )
)


# ==============================================================================
# 12. Estimation helper
# ==============================================================================

estimate_one <- function(
    data_used,
    horizon,
    model_name,
    formula_object,
    focal_terms,
    sample_key_sha256) {
  
  captured <- capture_conditions({
    
    fit <- fixest::feols(
      formula_object,
      data = data_used,
      vcov = ~ iso3 + date_fe
    )
    
    rows <- extract_result_rows(
      model = fit,
      model_name = model_name,
      horizon = horizon,
      data_used = data_used,
      focal_terms = focal_terms,
      sample_key_sha256 = sample_key_sha256
    )
    
    list(
      fit = fit,
      rows = rows
    )
  })
  
  
  fit <- captured$value$fit
  rows <- captured$value$rows
  
  
  collin_vars <- get_collin_vars(
    fit
  )
  
  
  stop_check(
    length(
      collin_vars
    ) == 0L,
    paste0(
      "UNEXPECTED COLLINEARITY DELETION.\n",
      "Model: ",
      model_name,
      "\nHorizon: ",
      horizon,
      "\nDeleted: ",
      paste(
        collin_vars,
        collapse = " | "
      )
    )
  )
  
  
  estimated_terms <- names(
    stats::coef(
      fit
    )
  )
  
  
  missing_focal <- setdiff(
    focal_terms,
    estimated_terms
  )
  
  
  stop_check(
    length(
      missing_focal
    ) == 0L,
    paste0(
      "FOCAL TERM NOT ESTIMATED.\n",
      "Model: ",
      model_name,
      "\nHorizon: ",
      horizon,
      "\nMissing: ",
      paste(
        missing_focal,
        collapse = " | "
      )
    )
  )
  
  
  condition_text <- paste(
    c(
      captured$warnings,
      captured$messages
    ),
    collapse = " || "
  )
  
  
  diagnostic <- tibble(
    model =
      model_name,
    
    horizon =
      as.integer(
        horizon
      ),
    
    formula =
      unname(
        formula_text[
          model_name
        ]
      ),
    
    vcov =
      "two-way clustered by iso3 and date_fe",
    
    n_obs =
      as.integer(
        stats::nobs(
          fit
        )
      ),
    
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
    
    collin_var_count =
      length(
        collin_vars
      ),
    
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
        captured$warnings
      ),
    
    message_count =
      length(
        captured$messages
      ),
    
    warning_text =
      if (
        length(
          captured$warnings
        ) == 0L
      ) {
        NA_character_
      } else {
        paste(
          captured$warnings,
          collapse = " || "
        )
      },
    
    message_text =
      if (
        length(
          captured$messages
        ) == 0L
      ) {
        NA_character_
      } else {
        paste(
          captured$messages,
          collapse = " || "
        )
      },
    
    condition_mentions_vcov_or_psd =
      grepl(
        paste0(
          "VCOV|covariance|positive[ -]semi|",
          "positive definite|not positive"
        ),
        condition_text,
        ignore.case = TRUE
      )
  )
  
  
  list(
    rows = rows,
    diagnostic = diagnostic
  )
}


# ==============================================================================
# 13. PHASE A — reproduce continuous-only B1
# ==============================================================================

cat(
  "\nPHASE A — AUTHORITATIVE B1 REPRODUCTION LOCK\n",
  "=============================================\n",
  sep = ""
)


continuous_rows <- list()
continuous_diagnostics <- list()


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
  
  
  res <- estimate_one(
    data_used =
      d,
    
    horizon =
      h,
    
    model_name =
      MODEL_CONTINUOUS,
    
    formula_object =
      FORMULA_CONTINUOUS,
    
    focal_terms =
      CORE_TERM,
    
    sample_key_sha256 =
      sample_sha
  )
  
  
  continuous_rows[[
    length(
      continuous_rows
    ) + 1L
  ]] <- res$rows
  
  
  continuous_diagnostics[[
    length(
      continuous_diagnostics
    ) + 1L
  ]] <- res$diagnostic
}


continuous_results <- bind_rows(
  continuous_rows
) %>%
  arrange(
    horizon
  )


continuous_model_diagnostics <- bind_rows(
  continuous_diagnostics
) %>%
  arrange(
    horizon
  )


stop_check(
  nrow(
    continuous_results
  ) == 13L,
  "Continuous-only result must contain exactly 13 focal rows."
)


# ==============================================================================
# 14. Authoritative B1 reproduction gate
# ==============================================================================

baseline_reproduction <- continuous_results %>%
  transmute(
    horizon,
    
    sample_key_sha256,
    
    estimate_new =
      estimate,
    
    std_error_new =
      std_error,
    
    conf_low_95_new =
      conf_low_95,
    
    conf_high_95_new =
      conf_high_95,
    
    p_value_new =
      p_value,
    
    n_obs_new =
      n_obs,
    
    n_countries_new =
      n_countries,
    
    n_months_new =
      n_months,
    
    first_date_new =
      first_date,
    
    last_date_new =
      last_date
  ) %>%
  inner_join(
    frozen_b1 %>%
      transmute(
        horizon,
        
        estimate_old =
          estimate,
        
        std_error_old =
          std_error,
        
        conf_low_95_old =
          conf_low_95,
        
        conf_high_95_old =
          conf_high_95,
        
        p_value_old =
          p_value,
        
        n_obs_old =
          as.integer(
            n_obs
          ),
        
        n_countries_old =
          as.integer(
            n_countries
          ),
        
        n_months_old =
          as.integer(
            n_months
          ),
        
        first_date_old =
          first_date,
        
        last_date_old =
          last_date
      ),
    by = "horizon"
  ) %>%
  left_join(
    sample_contract %>%
      transmute(
        horizon =
          as.integer(
            horizon
          ),
        
        expected_sample_key_sha256 =
          as.character(
            sample_key_sha256
          )
      ),
    by = "horizon"
  ) %>%
  mutate(
    estimate_abs_diff =
      abs(
        estimate_new -
          estimate_old
      ),
    
    std_error_abs_diff =
      abs(
        std_error_new -
          std_error_old
      ),
    
    conf_low_95_abs_diff =
      abs(
        conf_low_95_new -
          conf_low_95_old
      ),
    
    conf_high_95_abs_diff =
      abs(
        conf_high_95_new -
          conf_high_95_old
      ),
    
    p_value_abs_diff =
      abs(
        p_value_new -
          p_value_old
      ),
    
    estimate_pass =
      estimate_abs_diff <=
      ESTIMATE_TOLERANCE,
    
    std_error_pass =
      std_error_abs_diff <=
      STD_ERROR_TOLERANCE,
    
    conf_low_95_pass =
      conf_low_95_abs_diff <=
      CI_TOLERANCE,
    
    conf_high_95_pass =
      conf_high_95_abs_diff <=
      CI_TOLERANCE,
    
    p_value_pass =
      p_value_abs_diff <=
      P_VALUE_TOLERANCE,
    
    n_obs_pass =
      n_obs_new ==
      n_obs_old,
    
    n_countries_pass =
      n_countries_new ==
      n_countries_old,
    
    n_months_pass =
      n_months_new ==
      n_months_old,
    
    first_date_pass =
      first_date_new ==
      first_date_old,
    
    last_date_pass =
      last_date_new ==
      last_date_old,
    
    sample_key_pass =
      sample_key_sha256 ==
      expected_sample_key_sha256,
    
    all_pass =
      estimate_pass &
      std_error_pass &
      conf_low_95_pass &
      conf_high_95_pass &
      p_value_pass &
      n_obs_pass &
      n_countries_pass &
      n_months_pass &
      first_date_pass &
      last_date_pass &
      sample_key_pass
  ) %>%
  arrange(
    horizon
  )


stop_check(
  nrow(
    baseline_reproduction
  ) == 13L,
  "Baseline reproduction join must contain exactly 13 horizons."
)


if (!isTRUE(
  all(
    baseline_reproduction$all_pass
  )
)) {
  
  cat(
    "\nAUTHORITATIVE B1 REPRODUCTION FAILURE DETAILS\n",
    "=============================================\n",
    sep = ""
  )
  
  print(
    baseline_reproduction %>%
      filter(
        !all_pass |
          is.na(
            all_pass
          )
      ) %>%
      select(
        horizon,
        ends_with(
          "_abs_diff"
        ),
        ends_with(
          "_pass"
        )
      ),
    n = Inf,
    width = Inf
  )
  
  stop(
    paste0(
      "AUTHORITATIVE B1 REPRODUCTION LOCK FAILED.\n",
      "Binary-only and BOTH models are NOT permitted."
    ),
    call. = FALSE
  )
}


cat(
  "B1 horizons reproduced | 13/13 PASS\n"
)

cat(
  "tolerance | estimate/SE/CI/p = 1e-12\n"
)

cat(
  "max |estimate diff| | ",
  format(
    max(
      baseline_reproduction$estimate_abs_diff
    ),
    scientific = TRUE,
    digits = 17
  ),
  "\n",
  sep = ""
)

cat(
  "max |SE diff| | ",
  format(
    max(
      baseline_reproduction$std_error_abs_diff
    ),
    scientific = TRUE,
    digits = 17
  ),
  "\n",
  sep = ""
)

cat(
  "max |CI bound diff| | ",
  format(
    max(
      c(
        baseline_reproduction$conf_low_95_abs_diff,
        baseline_reproduction$conf_high_95_abs_diff
      )
    ),
    scientific = TRUE,
    digits = 17
  ),
  "\n",
  sep = ""
)

cat(
  "max |p diff| | ",
  format(
    max(
      baseline_reproduction$p_value_abs_diff
    ),
    scientific = TRUE,
    digits = 17
  ),
  "\n",
  sep = ""
)

cat(
  "sample-key SHA | 13/13 PASS\n"
)


# ==============================================================================
# 15. PHASE B — binary-only and BOTH
# ==============================================================================

cat(
  "\nPHASE B — R2.3 NEW SPECIFICATIONS\n",
  "=================================\n",
  sep = ""
)


binary_rows <- list()
both_rows <- list()

binary_diagnostics <- list()
both_diagnostics <- list()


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
  
  
  binary_res <- estimate_one(
    data_used =
      d,
    
    horizon =
      h,
    
    model_name =
      MODEL_BINARY,
    
    formula_object =
      FORMULA_BINARY,
    
    focal_terms =
      BINARY_TERM,
    
    sample_key_sha256 =
      sample_sha
  )
  
  
  both_res <- estimate_one(
    data_used =
      d,
    
    horizon =
      h,
    
    model_name =
      MODEL_BOTH,
    
    formula_object =
      FORMULA_BOTH,
    
    focal_terms =
      c(
        CORE_TERM,
        BINARY_TERM
      ),
    
    sample_key_sha256 =
      sample_sha
  )
  
  
  binary_rows[[
    length(
      binary_rows
    ) + 1L
  ]] <- binary_res$rows
  
  
  both_rows[[
    length(
      both_rows
    ) + 1L
  ]] <- both_res$rows
  
  
  binary_diagnostics[[
    length(
      binary_diagnostics
    ) + 1L
  ]] <- binary_res$diagnostic
  
  
  both_diagnostics[[
    length(
      both_diagnostics
    ) + 1L
  ]] <- both_res$diagnostic
}


binary_results <- bind_rows(
  binary_rows
) %>%
  arrange(
    horizon
  )


both_results <- bind_rows(
  both_rows
) %>%
  arrange(
    horizon,
    match(
      term,
      c(
        CORE_TERM,
        BINARY_TERM
      )
    )
  )


binary_model_diagnostics <- bind_rows(
  binary_diagnostics
)


both_model_diagnostics <- bind_rows(
  both_diagnostics
)


# ==============================================================================
# 16. Combine / structural gates
# ==============================================================================

key_terms <- bind_rows(
  continuous_results,
  binary_results,
  both_results
) %>%
  mutate(
    model_order =
      match(
        model,
        c(
          MODEL_CONTINUOUS,
          MODEL_BINARY,
          MODEL_BOTH
        )
      ),
    
    term_order =
      match(
        term,
        c(
          CORE_TERM,
          BINARY_TERM
        )
      ),
    
    evidence_role =
      case_when(
        model ==
          MODEL_CONTINUOUS ~
          "authoritative_baseline_reproduction",
        
        model ==
          MODEL_BINARY ~
          "binary_only_robustness",
        
        model ==
          MODEL_BOTH &
          term ==
          CORE_TERM ~
          "continuous_in_both",
        
        model ==
          MODEL_BOTH &
          term ==
          BINARY_TERM ~
          "binary_in_both",
        
        TRUE ~
          "unexpected"
      ),
    
    expected_sign =
      case_when(
        term ==
          CORE_TERM ~
          "negative",
        
        term ==
          BINARY_TERM ~
          "not_prespecified_in_contract",
        
        TRUE ~
          "not_applicable"
      ),
    
    p_band =
      case_when(
        p_value <
          0.05 ~
          "p<0.05",
        
        p_value <
          0.10 ~
          "0.05<=p<0.10",
        
        TRUE ~
          "p>=0.10"
      )
  ) %>%
  arrange(
    model_order,
    horizon,
    term_order
  ) %>%
  select(
    -model_order,
    -term_order
  )


model_diagnostics <- bind_rows(
  continuous_model_diagnostics,
  binary_model_diagnostics,
  both_model_diagnostics
) %>%
  mutate(
    model_order =
      match(
        model,
        c(
          MODEL_CONTINUOUS,
          MODEL_BINARY,
          MODEL_BOTH
        )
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
    "Expected 39 model fits; observed ",
    nrow(
      model_diagnostics
    )
  )
)


stop_check(
  nrow(
    key_terms
  ) ==
    EXPECTED_FOCAL_ROWS,
  paste0(
    "Expected 52 focal coefficient rows; observed ",
    nrow(
      key_terms
    )
  )
)


stop_check(
  all(
    model_diagnostics$collin_var_count == 0L
  ),
  "At least one R2.3 model contains a collinearity deletion."
)


# ==============================================================================
# 17. Path comparison
# ==============================================================================

continuous_only_path <- key_terms %>%
  filter(
    model ==
      MODEL_CONTINUOUS,
    term ==
      CORE_TERM
  ) %>%
  transmute(
    horizon,
    
    continuous_only_estimate =
      estimate,
    
    continuous_only_std_error =
      std_error,
    
    continuous_only_p_value =
      p_value
  )


continuous_both_path <- key_terms %>%
  filter(
    model ==
      MODEL_BOTH,
    term ==
      CORE_TERM
  ) %>%
  transmute(
    horizon,
    
    continuous_both_estimate =
      estimate,
    
    continuous_both_std_error =
      std_error,
    
    continuous_both_p_value =
      p_value
  )


binary_only_path <- key_terms %>%
  filter(
    model ==
      MODEL_BINARY,
    term ==
      BINARY_TERM
  ) %>%
  transmute(
    horizon,
    
    binary_only_estimate =
      estimate,
    
    binary_only_std_error =
      std_error,
    
    binary_only_p_value =
      p_value
  )


binary_both_path <- key_terms %>%
  filter(
    model ==
      MODEL_BOTH,
    term ==
      BINARY_TERM
  ) %>%
  transmute(
    horizon,
    
    binary_both_estimate =
      estimate,
    
    binary_both_std_error =
      std_error,
    
    binary_both_p_value =
      p_value
  )


path_comparison <- continuous_only_path %>%
  inner_join(
    continuous_both_path,
    by = "horizon"
  ) %>%
  inner_join(
    binary_only_path,
    by = "horizon"
  ) %>%
  inner_join(
    binary_both_path,
    by = "horizon"
  ) %>%
  mutate(
    continuous_change_both_minus_only =
      continuous_both_estimate -
      continuous_only_estimate,
    
    continuous_abs_ratio_both_to_only =
      if_else(
        abs(
          continuous_only_estimate
        ) >
          1e-15,
        
        abs(
          continuous_both_estimate
        ) /
          abs(
            continuous_only_estimate
          ),
        
        NA_real_
      ),
    
    continuous_same_sign_as_baseline =
      sign(
        continuous_both_estimate
      ) ==
      sign(
        continuous_only_estimate
      ),
    
    continuous_expected_negative =
      continuous_both_estimate <
      0,
    
    continuous_survival_class =
      case_when(
        is.na(
          continuous_both_p_value
        ) ~
          "p_missing",
        
        continuous_both_estimate >=
          0 ~
          "sign_reverse_or_zero",
        
        continuous_both_p_value <
          0.05 ~
          "expected_negative_p<0.05",
        
        continuous_both_p_value <
          0.10 ~
          "expected_negative_0.05<=p<0.10",
        
        TRUE ~
          "expected_negative_p>=0.10"
      ),
    
    binary_change_both_minus_only =
      binary_both_estimate -
      binary_only_estimate,
    
    binary_abs_ratio_both_to_only =
      if_else(
        abs(
          binary_only_estimate
        ) >
          1e-15,
        
        abs(
          binary_both_estimate
        ) /
          abs(
            binary_only_estimate
          ),
        
        NA_real_
      ),
    
    is_h11 =
      horizon ==
      MAIN_REPORTING_HORIZON
  ) %>%
  arrange(
    horizon
  )


stop_check(
  nrow(
    path_comparison
  ) == 13L,
  "Path-comparison table must contain exactly 13 horizons."
)


# ==============================================================================
# 18. h=11 reporting highlight
# ==============================================================================

h11_summary <- key_terms %>%
  filter(
    horizon ==
      MAIN_REPORTING_HORIZON
  ) %>%
  arrange(
    match(
      model,
      c(
        MODEL_CONTINUOUS,
        MODEL_BINARY,
        MODEL_BOTH
      )
    ),
    match(
      term,
      c(
        CORE_TERM,
        BINARY_TERM
      )
    )
  )


stop_check(
  nrow(
    h11_summary
  ) == 4L,
  "h=11 summary must contain exactly 4 focal rows."
)


# ==============================================================================
# 19. Output paths
# ==============================================================================

OUT_DIR <- file.path(
  PROJECT_ROOT,
  "results/tables"
)


OUT_KEY_TERMS <- file.path(
  OUT_DIR,
  "binary_vs_continuous_key_terms.csv"
)


OUT_MODEL_DIAGNOSTICS <- file.path(
  OUT_DIR,
  "binary_vs_continuous_model_diagnostics.csv"
)


OUT_BASELINE_REPRODUCTION <- file.path(
  OUT_DIR,
  "binary_vs_continuous_baseline_reproduction.csv"
)


OUT_SAMPLE_CHECK <- file.path(
  OUT_DIR,
  "binary_vs_continuous_sample_check.csv"
)


OUT_PATH_COMPARISON <- file.path(
  OUT_DIR,
  "binary_vs_continuous_path_comparison.csv"
)


OUT_H11_SUMMARY <- file.path(
  OUT_DIR,
  "binary_vs_continuous_h11_summary.csv"
)


OUT_AUDIT <- file.path(
  OUT_DIR,
  "binary_vs_continuous_audit.csv"
)


# ==============================================================================
# 20. Write deterministic non-audit outputs
# ==============================================================================

key_terms_sha <- write_csv_identity_safe(
  key_terms,
  OUT_KEY_TERMS
)


model_diagnostics_sha <- write_csv_identity_safe(
  model_diagnostics,
  OUT_MODEL_DIAGNOSTICS
)


baseline_reproduction_sha <- write_csv_identity_safe(
  baseline_reproduction,
  OUT_BASELINE_REPRODUCTION
)


sample_check_sha <- write_csv_identity_safe(
  sample_check,
  OUT_SAMPLE_CHECK
)


path_comparison_sha <- write_csv_identity_safe(
  path_comparison,
  OUT_PATH_COMPARISON
)


h11_summary_sha <- write_csv_identity_safe(
  h11_summary,
  OUT_H11_SUMMARY
)


# ==============================================================================
# 21. Persistent audit
# ==============================================================================

n_warning_models <- sum(
  model_diagnostics$warning_count >
    0L
)


n_message_models <- sum(
  model_diagnostics$message_count >
    0L
)


n_vcov_psd_condition_models <- sum(
  model_diagnostics$condition_mentions_vcov_or_psd
)


audit <- tibble(
  item = c(
    "audit_schema",
    "producer",
    "producer_sha256",
    "fixest_version",
    
    "post_panel_sha256",
    "baseline_script_08_sha256",
    "authoritative_baseline_result_sha256",
    "r2_9_sample_contract_sha256",
    "r2_9_sample_keys_sha256",
    "r2_9_closeout_note_sha256",
    "r2_3_r2_4_preflight_script_sha256",
    "r2_3_r2_4_preflight_outputs_11_of_11_sha_pass",
    
    "earlier_provisional_exporter_mapping",
    "earlier_provisional_exporter_mapping_status",
    "authoritative_exporter_mapping",
    "authoritative_exporters",
    "n_exporters",
    "n_importers",
    "zaf_classification",
    "classification_correction_timing_and_basis",
    
    "authoritative_shock",
    "authoritative_continuous_interaction",
    "revised_binary_interaction",
    "legacy_oil_supply_x_exporter_used",
    
    "horizons",
    "model_fit_count",
    "focal_coefficient_row_count",
    
    "continuous_only_formula",
    "binary_only_formula",
    "both_formula",
    "fixed_effects",
    "vcov",
    
    "baseline_handling",
    "baseline_reproduction_estimate_tolerance",
    "baseline_reproduction_se_tolerance",
    "baseline_reproduction_ci_tolerance",
    "baseline_reproduction_p_tolerance",
    "baseline_reproduction_13_of_13_pass",
    "exact_literal_sample_key_13_of_13_pass",
    "exact_sample_key_13_of_13_pass",
    
    "r2_3_collinearity_rule",
    "observed_collinearity_deletion_count",
    
    "warning_model_count",
    "message_model_count",
    "condition_mentions_vcov_or_psd_model_count",
    
    "binary_expected_sign_contract",
    "cross_model_difference_inference",
    "h11_role",
    "global_survival_threshold",
    "gpt_b2",
    "manuscript_modified",
    
    "gate_fields_interpretation",
    
    "key_terms_sha256",
    "model_diagnostics_sha256",
    "baseline_reproduction_sha256",
    "sample_check_sha256",
    "path_comparison_sha256",
    "h11_summary_sha256",
    
    "status"
  ),
  
  value = c(
    "R2_3_01_binary_vs_continuous_v2",
    SCRIPT_REL,
    PRODUCER_SHA256,
    observed_fixest_version,
    
    EXPECTED_FIXED_INPUTS[[
      "post_panel"
    ]],
    
    EXPECTED_FIXED_INPUTS[[
      "baseline_script_08"
    ]],
    
    EXPECTED_FIXED_INPUTS[[
      "baseline_result"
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
    
    "TRUE",
    
    "7 exporters / 13 importers",
    "SUPERSEDED",
    "POST-panel exporter_dummy: 8 exporters / 12 importers",
    paste(
      observed_exporters,
      collapse = "|"
    ),
    as.character(
      EXPECTED_N_EXPORTERS
    ),
    as.character(
      EXPECTED_N_IMPORTERS
    ),
    "exporter",
    paste0(
      "Corrected before R2.3 outcome estimation using the frozen POST-panel ",
      "source field and pre-estimation legacy-interaction provenance; ",
      "not selected from regression results."
    ),
    
    "oil_supply_shock_z",
    CORE_TERM,
    "oil_supply_shock_z × exporter_dummy",
    "NO",
    
    "0:12",
    as.character(
      EXPECTED_MODEL_FITS
    ),
    as.character(
      EXPECTED_FOCAL_ROWS
    ),
    
    formula_text[[
      MODEL_CONTINUOUS
    ]],
    
    formula_text[[
      MODEL_BINARY
    ]],
    
    formula_text[[
      MODEL_BOTH
    ]],
    
    "iso3 + date_fe",
    "two-way clustered by iso3 and date_fe",
    
    paste0(
      "Continuous-only B1 is re-estimated first and must reproduce the ",
      "authoritative frozen B1 before binary-only or BOTH are permitted."
    ),
    
    format(
      ESTIMATE_TOLERANCE,
      scientific = TRUE
    ),
    
    format(
      STD_ERROR_TOLERANCE,
      scientific = TRUE
    ),
    
    format(
      CI_TOLERANCE,
      scientific = TRUE
    ),
    
    format(
      P_VALUE_TOLERANCE,
      scientific = TRUE
    ),
    
    "TRUE",
    "TRUE",
    "TRUE",
    
    paste0(
      "R2.3 preflight established full rank; any fixest collinearity ",
      "deletion, especially focal Shock×Exposure or Shock×Exporter, causes STOP."
    ),
    
    as.character(
      sum(
        model_diagnostics$collin_var_count
      )
    ),
    
    as.character(
      n_warning_models
    ),
    
    as.character(
      n_message_models
    ),
    
    as.character(
      n_vcov_psd_condition_models
    ),
    
    "not_prespecified_in_contract",
    
    paste0(
      "Estimate differences and absolute ratios are descriptive only; ",
      "no cross-model difference p-value or constructed SE."
    ),
    
    "Existing manuscript reporting horizon; highlighted only, not a survival gate",
    
    "NONE",
    
    "Excluded",
    
    "NO",
    
    paste0(
      "All *_pass / *_match fields and status are pre-write gates; ",
      "the script aborts before writing on failure."
    ),
    
    key_terms_sha,
    model_diagnostics_sha,
    baseline_reproduction_sha,
    sample_check_sha,
    path_comparison_sha,
    h11_summary_sha,
    
    "PASS"
  )
)


audit_sha <- write_csv_identity_safe(
  audit,
  OUT_AUDIT
)


# ==============================================================================
# 22. Console closeout
# ==============================================================================

cat(
  "\nR2.3 ESTIMATION CLOSEOUT\n",
  "========================\n",
  sep = ""
)


cat(
  "PREFLIGHT CONTRACT | CLOSED / PASS / FROZEN\n"
)


cat(
  "R2_9 SAMPLE CONTRACT SHA | PASS\n"
)


cat(
  "R2_9 SAMPLE KEYS SHA | PASS\n"
)


cat(
  "OLD 7/13 CLASSIFICATION | SUPERSEDED\n"
)


cat(
  "AUTHORITATIVE EXPORTER MAPPING | 8 / 12 | ZAF exporter\n"
)


cat(
  "EXACT LITERAL R2_9 sample_key | 13/13 PASS\n"
)


cat(
  "EXACT R2_9 SAMPLE KEYS | 13/13 PASS\n"
)


cat(
  "CONTINUOUS-ONLY B1 REPRODUCTION | 13/13 PASS\n"
)


cat(
  "B1 REPRODUCTION TOLERANCE | 1e-12\n"
)


cat(
  "MODEL FITS | ",
  nrow(
    model_diagnostics
  ),
  " / 39\n",
  sep = ""
)


cat(
  "FOCAL COEFFICIENT ROWS | ",
  nrow(
    key_terms
  ),
  " / 52\n",
  sep = ""
)


cat(
  "COLLINEARITY DELETIONS | ",
  sum(
    model_diagnostics$collin_var_count
  ),
  "\n",
  sep = ""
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
  "MODELS WITH VCOV/PSD-RELATED CONDITION TEXT | ",
  n_vcov_psd_condition_models,
  "\n",
  sep = ""
)


cat(
  "BINARY EXPECTED SIGN | not_prespecified_in_contract\n"
)


cat(
  "h=11 | REPORTING HIGHLIGHT ONLY\n"
)


cat(
  "CROSS-MODEL DIFFERENCE TEST | NOT CONSTRUCTED\n"
)


cat(
  "MANUSCRIPT | UNCHANGED\n"
)


cat(
  "STATUS | R2_3_01 ESTIMATION PASS\n"
)


cat(
  "\nH=11 FOCAL SUMMARY\n",
  "==================\n",
  sep = ""
)


print(
  h11_summary %>%
    select(
      model,
      term,
      expected_sign,
      estimate,
      std_error,
      conf_low_95,
      conf_high_95,
      p_value,
      n_obs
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
  "key_terms | ",
  key_terms_sha,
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
  "baseline_reproduction | ",
  baseline_reproduction_sha,
  "\n",
  sep = ""
)


cat(
  "sample_check | ",
  sample_check_sha,
  "\n",
  sep = ""
)


cat(
  "path_comparison | ",
  path_comparison_sha,
  "\n",
  sep = ""
)


cat(
  "h11_summary | ",
  h11_summary_sha,
  "\n",
  sep = ""
)


cat(
  "audit | ",
  audit_sha,
  "\n",
  sep = ""
)