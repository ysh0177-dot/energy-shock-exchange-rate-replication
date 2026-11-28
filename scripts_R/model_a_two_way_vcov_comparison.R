# ============================================================
# model_a_two_way_vcov_comparison.R
# Model A inference comparison: country clustering versus
# country x calendar-month two-way clustering
#
# Scientific contract
# -------------------
# - Reproduce the authoritative Model A design exactly.
# - Keep formulas, fixed effects, controls, horizons, lead
#   construction, and horizon-specific base keys unchanged.
# - Change only the covariance specification:
#       frozen baseline: vcov = ~ iso3
#       comparison:      vcov = ~ iso3 + date_fe
# - date_fe is a clustering dimension only. It is NOT added as
#   a fixed effect.
# - Do not estimate Driscoll-Kraay or wild-bootstrap inference.
# - Do not modify the authoritative producer or frozen outputs.
#
# Write policy
# ------------
# All scientific and provenance gates are evaluated before any
# formal output is promoted. Candidate CSV files are written to
# temporary paths only after every in-memory gate passes. Existing
# formal outputs are never overwritten when their bytes differ.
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
    "Missing required package(s): ",
    paste(missing_packages, collapse = ", "),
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
# 1. General helpers
# ============================================================

stop_check <- function(condition, message) {
  if (!isTRUE(condition)) {
    stop(message, call. = FALSE)
  }
}

get_launch_script <- function() {
  command_args <- commandArgs(trailingOnly = FALSE)
  file_args <- grep("^--file=", command_args, value = TRUE)
  stop_check(length(file_args) == 1L, "Run this script with Rscript.")

  script_path <- normalizePath(
    sub("^--file=", "", file_args),
    winslash = "/",
    mustWork = TRUE
  )
  stop_check(
    identical(basename(dirname(script_path)), "scripts_R"),
    "Launch the producer from the package scripts_R directory."
  )
  script_path
}

read_bytes <- function(path) {
  stop_check(file.exists(path), paste0("Missing file: ", path))
  n_bytes <- file.size(path)
  stop_check(is.finite(n_bytes) && n_bytes >= 0, paste0("Invalid file size: ", path))
  readBin(path, what = "raw", n = as.integer(n_bytes))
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
  stop_check(length(lines) > 0L, "Cannot hash an empty key sequence.")
  text_value <- paste0(paste(lines, collapse = "\n"), "\n")
  tolower(
    digest::digest(
      charToRaw(enc2utf8(text_value)),
      algo = "sha256",
      serialize = FALSE
    )
  )
}

relative_path <- function(path, root) {
  normalized_root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  normalized_path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  prefix <- paste0(normalized_root, "/")
  
  if (startsWith(normalized_path, prefix)) {
    substring(normalized_path, nchar(prefix) + 1L)
  } else {
    normalized_path
  }
}

safe_max_abs_difference <- function(x, y) {
  if (length(x) == 0L || length(y) == 0L || length(x) != length(y)) {
    return(Inf)
  }
  
  difference <- abs(x - y)
  if (all(is.na(difference))) {
    return(Inf)
  }
  
  max(difference, na.rm = TRUE)
}

matrix_max_abs <- function(x) {
  if (length(x) == 0L || all(is.na(x))) {
    return(Inf)
  }
  max(abs(x), na.rm = TRUE)
}

symmetrize <- function(x) {
  (x + t(x)) / 2
}

eigen_values_sym <- function(x) {
  eigen(
    symmetrize(x),
    symmetric = TRUE,
    only.values = TRUE
  )$values
}

add_calendar_months <- function(date_value, n_months) {
  date_value <- as.Date(date_value)
  year_value <- as.integer(format(date_value, "%Y"))
  month_value <- as.integer(format(date_value, "%m"))
  month_index <- year_value * 12L + (month_value - 1L) + n_months
  result_year <- month_index %/% 12L
  result_month <- month_index %% 12L + 1L
  as.Date(sprintf("%04d-%02d-01", result_year, result_month))
}

formal_expr_text <- function(formals_object, argument_name) {
  stop_check(
    argument_name %in% names(formals_object),
    paste0("Missing formal argument: ", argument_name)
  )
  paste(deparse(formals_object[[argument_name]]), collapse = " ")
}

read_csv_strict <- function(path) {
  result <- readr::read_csv(
    path,
    show_col_types = FALSE,
    progress = FALSE
  )
  
  problems_n <- nrow(readr::problems(result))
  stop_check(
    problems_n == 0L,
    paste0("readr parsing problem(s) in ", path, ": ", problems_n)
  )
  
  result
}

compare_roundtrip <- function(original, readback) {
  stop_check(
    nrow(original) == nrow(readback) && identical(names(original), names(readback)),
    "Round-trip structure mismatch."
  )
  
  mismatch_count <- 0L
  max_scaled_difference <- 0
  
  for (column_name in names(original)) {
    x <- original[[column_name]]
    y <- readback[[column_name]]
    
    if (is.numeric(x) || is.integer(x)) {
      x_numeric <- as.numeric(x)
      y_numeric <- suppressWarnings(as.numeric(y))
      
      same_missingness <- identical(is.na(x_numeric), is.na(y_numeric))
      if (!same_missingness) {
        mismatch_count <- mismatch_count + sum(is.na(x_numeric) != is.na(y_numeric))
        next
      }
      
      keep <- !is.na(x_numeric)
      if (any(keep)) {
        scale_value <- pmax(
          1,
          abs(x_numeric[keep]),
          abs(y_numeric[keep])
        )
        scaled_difference <-
          abs(x_numeric[keep] - y_numeric[keep]) / scale_value
        
        max_scaled_difference <- max(
          max_scaled_difference,
          max(scaled_difference)
        )
        
        mismatch_count <- mismatch_count + sum(
          scaled_difference > 32 * .Machine$double.eps
        )
      }
    } else {
      x_character <- as.character(x)
      y_character <- as.character(y)
      
      same_value <-
        (is.na(x_character) & is.na(y_character)) |
        (!is.na(x_character) & !is.na(y_character) & x_character == y_character)
      
      mismatch_count <- mismatch_count + sum(!same_value)
    }
  }
  
  list(
    passed = mismatch_count == 0L,
    mismatch_count = mismatch_count,
    max_scaled_difference = max_scaled_difference
  )
}

add_audit <- function(
    audit,
    audit_class,
    check_id,
    description,
    passed,
    observed,
    expected
) {
  dplyr::bind_rows(
    audit,
    tibble::tibble(
      audit_class = as.character(audit_class),
      check_id = as.character(check_id),
      description = as.character(description),
      passed = isTRUE(passed),
      observed = as.character(observed),
      expected = as.character(expected)
    )
  )
}

print_gate_failure <- function(title, object = NULL) {
  cat(
    "\n============================================================\n",
    "model_a_two_way_vcov_comparison GATE FAILURE\n",
    "============================================================\n",
    title,
    "\n",
    sep = ""
  )
  
  if (!is.null(object)) {
    if (inherits(object, "data.frame")) {
      print(object, n = Inf, width = Inf)
    } else {
      print(object)
    }
  }
  
  invisible(NULL)
}


# ============================================================
# 2. Launch context and paths
# ============================================================

launch_script <- get_launch_script()

ROOT <- dirname(dirname(launch_script))

project_path <- function(...) {
  file.path(ROOT, ...)
}

SCRIPT_REL <- "scripts_R/model_a_two_way_vcov_comparison.R"
SCRIPT_PATH <- project_path(SCRIPT_REL)

stop_check(
  file.exists(SCRIPT_PATH),
  paste0("This script must be saved at: ", SCRIPT_REL)
)

SCRIPT_PATH <- normalizePath(SCRIPT_PATH, winslash = "/", mustWork = TRUE)
stop_check(
  identical(launch_script, SCRIPT_PATH),
  paste0("Launch file does not match canonical producer: ", SCRIPT_PATH)
)

PRODUCER_SHA256 <- sha256_file(SCRIPT_PATH)

cat(
  "\nmodel_a_two_way_vcov_comparison | MODEL A TWO-WAY CLUSTERING\n",
  "===================================\n",
  "PROJECT ROOT | ", ROOT, "\n",
  "PRODUCER | ", SCRIPT_REL, "\n",
  "PRODUCER SHA256 | ", PRODUCER_SHA256, "\n",
  sep = ""
)


# ============================================================
# 3. Frozen identities
# ============================================================

MODEL_A_SCRIPT_REL <- "scripts_R/07_panel_lp_baseline.R"
SETUP_SCRIPT_REL <- "scripts_R/00_setup.R"
R2_9_03_SCRIPT_REL <- "scripts_R/model_b_two_way_vcov_audit.R"
PANEL_REL <- "data/model_data/panel_monthly_main_20c.csv"

FROZEN_KEY_REL <- "results/tables/panel_lp_model_a_20c_irf_key_terms.csv"
FROZEN_ALL_REL <- "results/tables/panel_lp_model_a_20c_all_coefficients.csv"
FROZEN_SUMMARY_REL <- "results/tables/panel_lp_model_a_20c_check_summary.csv"
FROZEN_HORIZON_REL <- "results/tables/panel_lp_model_a_20c_horizon_sample.csv"

EXPECTED_MODEL_A_SCRIPT_SHA256 <- "25390f65f59131092f6192f114d1159644d0ff7cc6eba2fbefeecea307055d18"
EXPECTED_SETUP_SCRIPT_SHA256 <- "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
EXPECTED_R2_9_03_SCRIPT_SHA256 <- "e6666e6fd04728b6d5680898c4896123931d499f83eb7931b41f503079953d09"
EXPECTED_PANEL_SHA256 <- "63e4f97da912ca67e3e44f2312c3c7372baf4c054fb209c8203af72455dde68e"

EXPECTED_FROZEN_KEY_SHA256 <- "375f2437251a3ebff70416ad43ad9ae5a463116be5700911eb5c1261b2004477"
EXPECTED_FROZEN_ALL_SHA256 <- "f6cdf0bc4568ca51ca240a10b85b17bfa6c63ee6ae0a327ae34f48c9b0eac7cf"
EXPECTED_FROZEN_SUMMARY_SHA256 <- "21fd9d9ebd1b19d8bdc6aafb31812622431d795f5777e4916a53805781a42dbf"
EXPECTED_FROZEN_HORIZON_SHA256 <- "b883828b0e22f53ef14fdb9b6f1690ef4c7aeb6200d556a5a0fef782bed5a042"

MODEL_A_SCRIPT <- project_path("scripts_R", "07_panel_lp_baseline.R")
SETUP_SCRIPT <- project_path("scripts_R", "00_setup.R")
R2_9_03_SCRIPT <- project_path(R2_9_03_SCRIPT_REL)
PANEL_FILE <- project_path("data", "model_data", "panel_monthly_main_20c.csv")

FROZEN_KEY_FILE <- project_path("results", "tables", "panel_lp_model_a_20c_irf_key_terms.csv")
FROZEN_ALL_FILE <- project_path("results", "tables", "panel_lp_model_a_20c_all_coefficients.csv")
FROZEN_SUMMARY_FILE <- project_path("results", "tables", "panel_lp_model_a_20c_check_summary.csv")
FROZEN_HORIZON_FILE <- project_path("results", "tables", "panel_lp_model_a_20c_horizon_sample.csv")

identity_contract <- tibble::tribble(
  ~identity_id, ~path, ~expected_sha256,
  "I01", MODEL_A_SCRIPT, EXPECTED_MODEL_A_SCRIPT_SHA256,
  "I02", SETUP_SCRIPT, EXPECTED_SETUP_SCRIPT_SHA256,
  "I03", R2_9_03_SCRIPT, EXPECTED_R2_9_03_SCRIPT_SHA256,
  "I04", PANEL_FILE, EXPECTED_PANEL_SHA256,
  "I05", FROZEN_KEY_FILE, EXPECTED_FROZEN_KEY_SHA256,
  "I06", FROZEN_ALL_FILE, EXPECTED_FROZEN_ALL_SHA256,
  "I07", FROZEN_SUMMARY_FILE, EXPECTED_FROZEN_SUMMARY_SHA256,
  "I08", FROZEN_HORIZON_FILE, EXPECTED_FROZEN_HORIZON_SHA256
)

identity_inventory <- identity_contract |>
  dplyr::mutate(
    exists = file.exists(path),
    observed_sha256 = vapply(
      path,
      function(x) if (file.exists(x)) sha256_file(x) else NA_character_,
      character(1)
    ),
    sha256_matches =
      exists &
      !is.na(observed_sha256) &
      observed_sha256 == expected_sha256
  )

if (!all(identity_inventory$sha256_matches)) {
  print_gate_failure(
    "Frozen input identity mismatch.",
    identity_inventory
  )
  stop("model_a_two_way_vcov_comparison input identity gate failed.", call. = FALSE)
}

stop_check(
  file.size(SETUP_SCRIPT) == 0,
  "scripts_R/00_setup.R is no longer empty. Review before estimating."
)


# ============================================================
# 4. Runtime implementation contract
# ============================================================

EXPECTED_FIXEST_VERSION <- "0.14.0"
FIXEST_VERSION <- as.character(utils::packageVersion("fixest"))

stop_check(
  identical(FIXEST_VERSION, EXPECTED_FIXEST_VERSION),
  paste0(
    "fixest version mismatch. Expected ",
    EXPECTED_FIXEST_VERSION,
    "; observed ",
    FIXEST_VERSION
  )
)

VCOV_FIXEST_METHOD <- utils::getS3method("vcov", "fixest", optional = TRUE)
SUMMARY_FIXEST_METHOD <- utils::getS3method("summary", "fixest", optional = TRUE)

stop_check(!is.null(VCOV_FIXEST_METHOD), "Could not locate vcov.fixest.")
stop_check(!is.null(SUMMARY_FIXEST_METHOD), "Could not locate summary.fixest.")

VCOV_FORMALS <- formals(VCOV_FIXEST_METHOD)
SUMMARY_FORMALS <- formals(SUMMARY_FIXEST_METHOD)
SSC_FORMALS <- formals(fixest::ssc)

stop_check("vcov_fix" %in% names(VCOV_FORMALS), "vcov.fixest lacks vcov_fix.")
stop_check("vcov_fix" %in% names(SUMMARY_FORMALS), "summary.fixest lacks vcov_fix.")

VCOV_FIX_DEFAULT <- eval(
  VCOV_FORMALS[["vcov_fix"]],
  envir = environment(VCOV_FIXEST_METHOD)
)

SUMMARY_VCOV_FIX_DEFAULT <- eval(
  SUMMARY_FORMALS[["vcov_fix"]],
  envir = environment(SUMMARY_FIXEST_METHOD)
)

stop_check(
  identical(VCOV_FIX_DEFAULT, TRUE),
  "vcov.fixest runtime default vcov_fix is not TRUE."
)

stop_check(
  identical(SUMMARY_VCOV_FIX_DEFAULT, TRUE),
  "summary.fixest runtime default vcov_fix is not TRUE."
)

SSC_K_ADJ <- formal_expr_text(SSC_FORMALS, "K.adj")
SSC_K_FIXEF <- formal_expr_text(SSC_FORMALS, "K.fixef")
SSC_K_EXACT <- formal_expr_text(SSC_FORMALS, "K.exact")
SSC_G_ADJ <- formal_expr_text(SSC_FORMALS, "G.adj")
SSC_G_DF <- formal_expr_text(SSC_FORMALS, "G.df")
SSC_T_DF <- formal_expr_text(SSC_FORMALS, "t.df")

ESTIMATE_TOL <- 1e-12
SE_TOL <- 1e-12
P_CI_TOL <- 1e-10
SAMPLE_NUMERIC_TOL <- 1e-12

cat(
  "\nRUNTIME CONTRACT\n",
  "================\n",
  "fixest | ", FIXEST_VERSION, "\n",
  "vcov.fixest vcov_fix | ", formal_expr_text(VCOV_FORMALS, "vcov_fix"), "\n",
  "summary.fixest vcov_fix | ", formal_expr_text(SUMMARY_FORMALS, "vcov_fix"), "\n",
  "ssc K.adj | ", SSC_K_ADJ, "\n",
  "ssc K.fixef | ", SSC_K_FIXEF, "\n",
  "ssc K.exact | ", SSC_K_EXACT, "\n",
  "ssc G.adj | ", SSC_G_ADJ, "\n",
  "ssc G.df | ", SSC_G_DF, "\n",
  "ssc t.df | ", SSC_T_DF, "\n",
  sep = ""
)


# ============================================================
# 5. Read and validate frozen inputs
# ============================================================

frozen_key <- read_csv_strict(FROZEN_KEY_FILE)
frozen_all <- read_csv_strict(FROZEN_ALL_FILE)
frozen_summary <- read_csv_strict(FROZEN_SUMMARY_FILE)
frozen_horizon <- read_csv_strict(FROZEN_HORIZON_FILE)
panel <- read_csv_strict(PANEL_FILE)

expected_result_columns <- c(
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
  "first_date",
  "last_date"
)

expected_horizon_columns <- c(
  "horizon",
  "n_obs_lp_data",
  "n_obs_model_a1",
  "n_obs_model_a2",
  "n_countries",
  "first_date",
  "last_date",
  "min_lp_response",
  "max_lp_response"
)

stop_check(
  nrow(frozen_key) == 52L && identical(names(frozen_key), expected_result_columns),
  "Frozen Model A key-term schema is not the expected 52-row structure."
)

stop_check(
  nrow(frozen_all) == 143L && identical(names(frozen_all), expected_result_columns),
  "Frozen Model A all-coefficient schema is not the expected 143-row structure."
)

stop_check(
  nrow(frozen_summary) == 1L,
  "Frozen Model A check-summary file must contain exactly one row."
)

stop_check(
  nrow(frozen_horizon) == 13L && identical(names(frozen_horizon), expected_horizon_columns),
  "Frozen Model A horizon-sample schema is not the expected 13-row structure."
)

frozen_key <- frozen_key |>
  dplyr::mutate(
    horizon = as.integer(horizon),
    first_date = as.Date(first_date),
    last_date = as.Date(last_date)
  )

frozen_all <- frozen_all |>
  dplyr::mutate(
    horizon = as.integer(horizon),
    first_date = as.Date(first_date),
    last_date = as.Date(last_date)
  )

frozen_horizon <- frozen_horizon |>
  dplyr::mutate(
    horizon = as.integer(horizon),
    first_date = as.Date(first_date),
    last_date = as.Date(last_date)
  )

required_panel_columns <- c(
  "date",
  "iso3",
  "group",
  "ln_exr",
  "ln_exr_lag1",
  "dln_exr_lag1",
  "dln_exr_lag2",
  "oil_supply_shock_z",
  "gpt_z",
  "energy_exposure_lag1y_z",
  "model_ready_main"
)

missing_panel_columns <- setdiff(required_panel_columns, names(panel))
stop_check(
  length(missing_panel_columns) == 0L,
  paste0("Missing panel columns: ", paste(missing_panel_columns, collapse = ", "))
)

panel <- panel |>
  dplyr::mutate(
    date = as.Date(date),
    model_ready_main = as.integer(model_ready_main),
    date_fe = lubridate::year(date) * 100L + lubridate::month(date)
  )

panel_duplicate_keys <- panel |>
  dplyr::count(iso3, date, name = "n") |>
  dplyr::filter(n > 1L)

stop_check(
  nrow(panel_duplicate_keys) == 0L,
  "The authoritative panel contains duplicate iso3-date keys."
)

main_sample <- panel |>
  dplyr::filter(model_ready_main == 1L)

stop_check(
  nrow(main_sample) == 5520L &&
    dplyr::n_distinct(main_sample$iso3) == 20L &&
    dplyr::n_distinct(main_sample$date) == 276L &&
    min(main_sample$date) == as.Date("2001-01-01") &&
    max(main_sample$date) == as.Date("2023-12-01"),
  "model_ready_main no longer reproduces the frozen 5,520-row base support."
)


# ============================================================
# 6. Reproduce horizon data exactly as authoritative 07
# ============================================================

make_model_a_data <- function(panel_data, h) {
  panel_data |>
    dplyr::arrange(iso3, date) |>
    dplyr::group_by(iso3) |>
    dplyr::mutate(
      response_date = dplyr::lead(date, h),
      ln_exr_lead_h = dplyr::lead(ln_exr, h),
      lp_response = ln_exr_lead_h - ln_exr_lag1
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(
      model_ready_main == 1L,
      !is.na(ln_exr_lag1),
      !is.na(lp_response),
      !is.na(oil_supply_shock_z),
      !is.na(gpt_z),
      !is.na(energy_exposure_lag1y_z),
      !is.na(dln_exr_lag1),
      !is.na(dln_exr_lag2)
    )
}

HORIZONS <- 0:12
lp_data_by_h <- list()
sample_rows <- list()

for (h in HORIZONS) {
  lp_data <- make_model_a_data(panel, h)
  
  key_lines <- paste(
    lp_data$iso3,
    format(lp_data$date, "%Y-%m-%d"),
    sep = "|"
  )
  
  key_sha256 <- sha256_lines_lf(sort(key_lines))
  
  sample_rows[[length(sample_rows) + 1L]] <- tibble::tibble(
    horizon = as.integer(h),
    n_obs = nrow(lp_data),
    n_countries = dplyr::n_distinct(lp_data$iso3),
    n_base_months = dplyr::n_distinct(lp_data$date),
    n_cluster_months = dplyr::n_distinct(lp_data$date_fe),
    first_date = min(lp_data$date),
    last_date = max(lp_data$date),
    response_first_date = min(lp_data$response_date),
    response_last_date = max(lp_data$response_date),
    min_lp_response = min(lp_data$lp_response),
    max_lp_response = max(lp_data$lp_response),
    duplicate_base_keys =
      nrow(lp_data) - dplyr::n_distinct(paste(lp_data$iso3, lp_data$date)),
    missing_date_fe = sum(is.na(lp_data$date_fe)),
    incorrect_response_month = sum(
      lp_data$response_date != add_calendar_months(lp_data$date, h),
      na.rm = TRUE
    ),
    sample_key_sha256 = key_sha256
  )
  
  lp_data_by_h[[as.character(h)]] <- lp_data
}

sample_audit <- dplyr::bind_rows(sample_rows) |>
  dplyr::arrange(horizon)

sample_gate <-
  nrow(sample_audit) == 13L &&
  all(sample_audit$n_obs == 5520L) &&
  all(sample_audit$n_countries == 20L) &&
  all(sample_audit$n_base_months == 276L) &&
  all(sample_audit$n_cluster_months == 276L) &&
  all(sample_audit$first_date == as.Date("2001-01-01")) &&
  all(sample_audit$last_date == as.Date("2023-12-01")) &&
  all(sample_audit$response_first_date == add_calendar_months(as.Date("2001-01-01"), HORIZONS)) &&
  all(sample_audit$response_last_date == add_calendar_months(as.Date("2023-12-01"), HORIZONS)) &&
  all(sample_audit$duplicate_base_keys == 0L) &&
  all(sample_audit$missing_date_fe == 0L) &&
  all(sample_audit$incorrect_response_month == 0L) &&
  dplyr::n_distinct(sample_audit$sample_key_sha256) == 1L

if (!isTRUE(sample_gate)) {
  print_gate_failure("Model A horizon-support gate failed.", sample_audit)
  stop("model_a_two_way_vcov_comparison sample gate failed.", call. = FALSE)
}

sample_comparison <- sample_audit |>
  dplyr::left_join(frozen_horizon, by = "horizon", suffix = c("_current", "_frozen")) |>
  dplyr::mutate(
    sample_metadata_match =
      n_obs == n_obs_lp_data &
      n_obs_model_a1 == n_obs_lp_data &
      n_obs_model_a2 == n_obs_lp_data &
      n_countries_current == n_countries_frozen &
      first_date_current == first_date_frozen &
      last_date_current == last_date_frozen,
    min_response_match =
      abs(min_lp_response_current - min_lp_response_frozen) <= SAMPLE_NUMERIC_TOL,
    max_response_match =
      abs(max_lp_response_current - max_lp_response_frozen) <= SAMPLE_NUMERIC_TOL
  )

if (!all(
  sample_comparison$sample_metadata_match &
  sample_comparison$min_response_match &
  sample_comparison$max_response_match
)) {
  print_gate_failure(
    "Current horizon samples do not reproduce the frozen Model A horizon file.",
    sample_comparison
  )
  stop("model_a_two_way_vcov_comparison frozen horizon reproduction failed.", call. = FALSE)
}


# ============================================================
# 7. Condition capture and inference extraction
# ============================================================

condition_log <- tibble::tibble(
  inference_method = character(),
  stage = character(),
  model = character(),
  horizon = integer(),
  condition_type = character(),
  condition_message = character()
)

capture_logged <- function(fun, inference_method, stage, model_name, horizon) {
  warnings <- character()
  messages <- character()
  
  value <- withCallingHandlers(
    fun(),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  
  if (length(warnings) > 0L) {
    condition_log <<- dplyr::bind_rows(
      condition_log,
      tibble::tibble(
        inference_method = inference_method,
        stage = stage,
        model = model_name,
        horizon = as.integer(horizon),
        condition_type = "warning",
        condition_message = warnings
      )
    )
  }
  
  if (length(messages) > 0L) {
    condition_log <<- dplyr::bind_rows(
      condition_log,
      tibble::tibble(
        inference_method = inference_method,
        stage = stage,
        model = model_name,
        horizon = as.integer(horizon),
        condition_type = "message",
        condition_message = messages
      )
    )
  }
  
  value
}

extract_inference <- function(mod, model_name, h, lp_data, inference_method) {
  estimate_vector <- capture_logged(
    function() stats::coef(mod),
    inference_method,
    "coef_extract",
    model_name,
    h
  )
  
  se_vector <- capture_logged(
    function() fixest::se(mod),
    inference_method,
    "se_extract",
    model_name,
    h
  )
  
  p_vector <- capture_logged(
    function() fixest::pvalue(mod),
    inference_method,
    "pvalue_extract",
    model_name,
    h
  )
  
  ci_object <- capture_logged(
    function() stats::confint(mod, level = 0.95),
    inference_method,
    "confint_fixest",
    model_name,
    h
  )
  
  term_names <- names(estimate_vector)
  ci_matrix <- as.matrix(ci_object)
  
  stop_check(
    !is.null(rownames(ci_matrix)),
    paste0("confint() returned no row names: ", model_name, ", h=", h)
  )
  
  ci_index <- match(term_names, rownames(ci_matrix))
  stop_check(
    !anyNA(ci_index),
    paste0("Could not align confint rows: ", model_name, ", h=", h)
  )
  
  tibble::tibble(
    model = model_name,
    horizon = as.integer(h),
    term = term_names,
    estimate = as.numeric(estimate_vector),
    std_error = as.numeric(se_vector[term_names]),
    conf_low_95 = as.numeric(ci_matrix[ci_index, 1]),
    conf_high_95 = as.numeric(ci_matrix[ci_index, 2]),
    p_value = as.numeric(p_vector[term_names]),
    n_obs = as.integer(stats::nobs(mod)),
    n_countries = as.integer(dplyr::n_distinct(lp_data$iso3)),
    n_months = as.integer(dplyr::n_distinct(lp_data$date_fe)),
    first_date = min(lp_data$date),
    last_date = max(lp_data$date),
    response_first_date = min(lp_data$response_date),
    response_last_date = max(lp_data$response_date),
    inference_method = inference_method,
    vcov_specification = if (identical(inference_method, "country_cluster")) {
      "~ iso3"
    } else {
      "~ iso3 + date_fe"
    },
    fixed_effects = "iso3",
    ci_source = "fixest_confint"
  )
}


# ============================================================
# 8. Frozen model specifications
# ============================================================

MODEL_A1 <- "Model_A1_average_oil_supply_shock_20c"
MODEL_A2 <- "Model_A2_oil_supply_shock_x_GPT_20c"

formula_a1 <- stats::as.formula(
  "lp_response ~ oil_supply_shock_z + gpt_z + energy_exposure_lag1y_z + dln_exr_lag1 + dln_exr_lag2 | iso3"
)

formula_a2 <- stats::as.formula(
  "lp_response ~ oil_supply_shock_z * gpt_z + energy_exposure_lag1y_z + dln_exr_lag1 + dln_exr_lag2 | iso3"
)

model_specs <- list(
  list(
    model = MODEL_A1,
    formula = formula_a1,
    expected_terms = c(
      "oil_supply_shock_z",
      "gpt_z",
      "energy_exposure_lag1y_z",
      "dln_exr_lag1",
      "dln_exr_lag2"
    ),
    key_terms = c("oil_supply_shock_z")
  ),
  list(
    model = MODEL_A2,
    formula = formula_a2,
    expected_terms = c(
      "oil_supply_shock_z",
      "gpt_z",
      "energy_exposure_lag1y_z",
      "dln_exr_lag1",
      "dln_exr_lag2",
      "oil_supply_shock_z:gpt_z"
    ),
    key_terms = c(
      "oil_supply_shock_z",
      "gpt_z",
      "oil_supply_shock_z:gpt_z"
    )
  )
)


# ============================================================
# 9. Estimate country and two-way inference
# ============================================================

country_results <- list()
twoway_results <- list()
vcov_diagnostics <- list()
fit_index <- 0L

for (h in HORIZONS) {
  lp_data <- lp_data_by_h[[as.character(h)]]
  
  for (spec in model_specs) {
    fit_index <- fit_index + 1L
    model_name <- spec$model
    formula_object <- spec$formula
    
    country_model <- capture_logged(
      function() {
        fixest::feols(
          formula_object,
          data = lp_data,
          vcov = ~ iso3
        )
      },
      "country_cluster",
      "feols",
      model_name,
      h
    )
    
    twoway_model <- capture_logged(
      function() {
        fixest::feols(
          formula_object,
          data = lp_data,
          vcov = ~ iso3 + date_fe
        )
      },
      "two_way_country_month",
      "feols",
      model_name,
      h
    )
    
    country_terms <- names(stats::coef(country_model))
    twoway_terms <- names(stats::coef(twoway_model))
    
    stop_check(
      setequal(country_terms, spec$expected_terms),
      paste0("Unexpected country-cluster terms: ", model_name, ", h=", h)
    )
    
    stop_check(
      setequal(twoway_terms, spec$expected_terms),
      paste0("Unexpected two-way terms: ", model_name, ", h=", h)
    )
    
    stop_check(
      length(country_model$collin.var) == 0L && length(twoway_model$collin.var) == 0L,
      paste0("Collinear term detected: ", model_name, ", h=", h)
    )
    
    stop_check(
      stats::nobs(country_model) == nrow(lp_data) &&
        stats::nobs(twoway_model) == nrow(lp_data),
      paste0("Model fit changed frozen support: ", model_name, ", h=", h)
    )
    
    country_result <- extract_inference(
      country_model,
      model_name,
      h,
      lp_data,
      "country_cluster"
    )
    
    twoway_result <- extract_inference(
      twoway_model,
      model_name,
      h,
      lp_data,
      "two_way_country_month"
    )
    
    country_results[[fit_index]] <- country_result
    twoway_results[[fit_index]] <- twoway_result
    
    stored_vcov <- capture_logged(
      function() stats::vcov(twoway_model),
      "two_way_country_month",
      "vcov_stored",
      model_name,
      h
    )
    
    raw_vcov <- capture_logged(
      function() {
        stats::vcov(
          twoway_model,
          vcov = ~ iso3 + date_fe,
          vcov_fix = FALSE
        )
      },
      "two_way_country_month",
      "vcov_raw_vcov_fix_false",
      model_name,
      h
    )
    
    fixed_vcov <- capture_logged(
      function() {
        stats::vcov(
          twoway_model,
          vcov = ~ iso3 + date_fe,
          vcov_fix = TRUE
        )
      },
      "two_way_country_month",
      "vcov_fixed_vcov_fix_true",
      model_name,
      h
    )
    
    stored_vcov <- as.matrix(stored_vcov)
    raw_vcov <- as.matrix(raw_vcov)
    fixed_vcov <- as.matrix(fixed_vcov)
    
    stop_check(
      identical(dim(stored_vcov), dim(raw_vcov)) &&
        identical(dim(raw_vcov), dim(fixed_vcov)),
      paste0("VCOV dimension mismatch: ", model_name, ", h=", h)
    )
    
    raw_eigen <- eigen_values_sym(raw_vcov)
    fixed_eigen <- eigen_values_sym(fixed_vcov)
    
    raw_scale <- max(abs(raw_eigen))
    fixed_scale <- max(abs(fixed_eigen))
    
    raw_eigen_tolerance <- 64 * .Machine$double.eps * max(1, raw_scale)
    fixed_eigen_tolerance <- 64 * .Machine$double.eps * max(1, fixed_scale)
    
    raw_min_eigenvalue <- min(raw_eigen)
    fixed_min_eigenvalue <- min(fixed_eigen)
    raw_non_psd <- raw_min_eigenvalue < -raw_eigen_tolerance
    fixed_psd <- fixed_min_eigenvalue >= -fixed_eigen_tolerance
    
    correction_max_abs <- matrix_max_abs(fixed_vcov - raw_vcov)
    raw_matrix_scale <- matrix_max_abs(raw_vcov)
    correction_relative <- correction_max_abs /
      max(raw_matrix_scale, .Machine$double.xmin)
    
    matrix_identity_tolerance <-
      64 * .Machine$double.eps *
      max(1, raw_matrix_scale, matrix_max_abs(fixed_vcov))
    
    correction_applied <- correction_max_abs > matrix_identity_tolerance
    stored_vs_fixed_max_abs <- matrix_max_abs(stored_vcov - fixed_vcov)
    stored_matches_fixed <- stored_vs_fixed_max_abs <= matrix_identity_tolerance
    
    stop_check(
      fixed_psd,
      paste0("Explicit vcov_fix=TRUE matrix remains non-PSD: ", model_name, ", h=", h)
    )
    
    stop_check(
      stored_matches_fixed,
      paste0("Stored VCOV differs from explicit vcov_fix=TRUE: ", model_name, ", h=", h)
    )
    
    vcov_diagnostics[[fit_index]] <- tibble::tibble(
      model = model_name,
      horizon = as.integer(h),
      raw_min_eigenvalue = raw_min_eigenvalue,
      raw_eigen_tolerance = raw_eigen_tolerance,
      raw_non_psd = raw_non_psd,
      fixed_min_eigenvalue = fixed_min_eigenvalue,
      fixed_eigen_tolerance = fixed_eigen_tolerance,
      fixed_psd = fixed_psd,
      correction_applied = correction_applied,
      correction_max_abs = correction_max_abs,
      correction_relative_to_raw_max = correction_relative,
      stored_vs_fixed_max_abs = stored_vs_fixed_max_abs,
      matrix_identity_tolerance = matrix_identity_tolerance,
      stored_matches_explicit_fixed = stored_matches_fixed
    )
  }
}

country_all <- dplyr::bind_rows(country_results) |>
  dplyr::arrange(model, horizon, term)

twoway_all <- dplyr::bind_rows(twoway_results) |>
  dplyr::arrange(model, horizon, term)

vcov_diagnostics <- dplyr::bind_rows(vcov_diagnostics) |>
  dplyr::arrange(model, horizon)

stop_check(nrow(country_all) == 143L, "Country reproduction did not produce 143 rows.")
stop_check(nrow(twoway_all) == 143L, "Two-way inference did not produce 143 rows.")
stop_check(nrow(vcov_diagnostics) == 26L, "VCOV diagnostics did not produce 26 rows.")

if (nrow(condition_log) > 0L) {
  condition_log <- condition_log |>
    dplyr::mutate(
      condition_class = dplyr::case_when(
        grepl(
          paste0(
            "positive.*definite|",
            "positive.*semi-definite|",
            "non[- ]?positive|",
            "VCOV.*fix|",
            "covariance.*fix|",
            "eigen"
          ),
          condition_message,
          ignore.case = TRUE,
          perl = TRUE
        ) ~ "PSD_correction_or_non_PD",
        grepl(
          "singular|collinear|rank",
          condition_message,
          ignore.case = TRUE,
          perl = TRUE
        ) ~ "singular_or_collinear",
        TRUE ~ "other"
      )
    )
} else {
  condition_log <- condition_log |>
    dplyr::mutate(condition_class = character())
}

unexpected_conditions <- condition_log |>
  dplyr::filter(condition_class != "PSD_correction_or_non_PD")

if (nrow(unexpected_conditions) > 0L) {
  print_gate_failure(
    "Unexpected warning/message condition(s) were captured.",
    unexpected_conditions
  )
  stop("model_a_two_way_vcov_comparison unexpected-condition gate failed.", call. = FALSE)
}


# ============================================================
# 10. Reproduction and invariance gates
# ============================================================

result_keys <- c("model", "horizon", "term")

country_comparison <- frozen_all |>
  dplyr::inner_join(
    country_all,
    by = result_keys,
    suffix = c("_frozen", "_country")
  )

stop_check(
  nrow(country_comparison) == 143L,
  "Country reproduction did not match all 143 frozen coefficient keys."
)

country_comparison <- country_comparison |>
  dplyr::mutate(
    estimate_difference = abs(estimate_country - estimate_frozen),
    se_difference = abs(std_error_country - std_error_frozen),
    conf_low_difference = abs(conf_low_95_country - conf_low_95_frozen),
    conf_high_difference = abs(conf_high_95_country - conf_high_95_frozen),
    p_value_difference = abs(p_value_country - p_value_frozen),
    metadata_match =
      n_obs_country == n_obs_frozen &
      n_countries_country == n_countries_frozen &
      first_date_country == first_date_frozen &
      last_date_country == last_date_frozen,
    reproduction_pass =
      estimate_difference <= ESTIMATE_TOL &
      se_difference <= SE_TOL &
      conf_low_difference <= P_CI_TOL &
      conf_high_difference <= P_CI_TOL &
      p_value_difference <= P_CI_TOL &
      metadata_match
  )

if (!all(country_comparison$reproduction_pass)) {
  print_gate_failure(
    "Country-cluster re-estimation failed to reproduce frozen Model A.",
    country_comparison |>
      dplyr::filter(!reproduction_pass)
  )
  stop("model_a_two_way_vcov_comparison country reproduction gate failed.", call. = FALSE)
}

method_comparison_all <- country_all |>
  dplyr::inner_join(
    twoway_all,
    by = result_keys,
    suffix = c("_country", "_twoway")
  ) |>
  dplyr::mutate(
    estimate_difference = abs(estimate_country - estimate_twoway),
    nobs_match = n_obs_country == n_obs_twoway,
    sample_metadata_match =
      n_countries_country == n_countries_twoway &
      n_months_country == n_months_twoway &
      first_date_country == first_date_twoway &
      last_date_country == last_date_twoway &
      response_first_date_country == response_first_date_twoway &
      response_last_date_country == response_last_date_twoway,
    point_estimate_invariance_pass = estimate_difference <= ESTIMATE_TOL,
    method_support_invariance_pass = nobs_match & sample_metadata_match
  )

if (!all(
  method_comparison_all$point_estimate_invariance_pass &
  method_comparison_all$method_support_invariance_pass
)) {
  print_gate_failure(
    "Changing only VCOV altered estimates or estimation support.",
    method_comparison_all |>
      dplyr::filter(
        !point_estimate_invariance_pass |
          !method_support_invariance_pass
      )
  )
  stop("model_a_two_way_vcov_comparison VCOV-only invariance gate failed.", call. = FALSE)
}

key_definition <- tibble::tribble(
  ~model, ~term,
  MODEL_A1, "oil_supply_shock_z",
  MODEL_A2, "oil_supply_shock_z",
  MODEL_A2, "gpt_z",
  MODEL_A2, "oil_supply_shock_z:gpt_z"
)

twoway_key <- twoway_all |>
  dplyr::inner_join(key_definition, by = c("model", "term")) |>
  dplyr::arrange(model, term, horizon)

stop_check(nrow(twoway_key) == 52L, "Two-way key-term output must contain 52 rows.")

frozen_key_for_comparison <- frozen_key |>
  dplyr::transmute(
    model,
    horizon,
    term,
    estimate_frozen = estimate,
    country_std_error_frozen = std_error,
    country_conf_low_95_frozen = conf_low_95,
    country_conf_high_95_frozen = conf_high_95,
    country_p_value_frozen = p_value,
    n_obs_frozen = n_obs
  )

country_key_for_comparison <- country_all |>
  dplyr::inner_join(key_definition, by = c("model", "term")) |>
  dplyr::transmute(
    model,
    horizon,
    term,
    estimate_country_reproduced = estimate,
    country_std_error_reproduced = std_error,
    country_conf_low_95_reproduced = conf_low_95,
    country_conf_high_95_reproduced = conf_high_95,
    country_p_value_reproduced = p_value,
    n_obs_country_reproduced = n_obs
  )

twoway_key_for_comparison <- twoway_key |>
  dplyr::transmute(
    model,
    horizon,
    term,
    estimate_twoway = estimate,
    twoway_std_error = std_error,
    twoway_conf_low_95 = conf_low_95,
    twoway_conf_high_95 = conf_high_95,
    twoway_p_value = p_value,
    n_obs_twoway = n_obs,
    n_countries,
    n_months,
    first_date,
    last_date,
    response_first_date,
    response_last_date
  )

comparison_key <- frozen_key_for_comparison |>
  dplyr::inner_join(
    country_key_for_comparison,
    by = result_keys
  ) |>
  dplyr::inner_join(
    twoway_key_for_comparison,
    by = result_keys
  ) |>
  dplyr::transmute(
    model,
    horizon,
    term,
    estimate_frozen = estimate_frozen,
    estimate_country_reproduced,
    estimate_twoway,
    country_std_error_frozen,
    country_std_error_reproduced,
    twoway_std_error,
    country_conf_low_95_frozen,
    country_conf_high_95_frozen,
    twoway_conf_low_95,
    twoway_conf_high_95,
    country_p_value_frozen,
    country_p_value_reproduced,
    twoway_p_value,
    n_obs_frozen = n_obs_frozen,
    n_obs_country_reproduced,
    n_obs_twoway,
    n_countries,
    n_months,
    first_date,
    last_date,
    response_first_date,
    response_last_date,
    estimate_country_reproduction_abs_diff =
      abs(estimate_country_reproduced - estimate_frozen),
    estimate_vcov_only_abs_diff =
      abs(estimate_twoway - estimate_country_reproduced),
    country_se_reproduction_abs_diff =
      abs(country_std_error_reproduced - country_std_error_frozen),
    country_ci_low_reproduction_abs_diff =
      abs(country_conf_low_95_reproduced - country_conf_low_95_frozen),
    country_ci_high_reproduction_abs_diff =
      abs(country_conf_high_95_reproduced - country_conf_high_95_frozen),
    country_p_reproduction_abs_diff =
      abs(country_p_value_reproduced - country_p_value_frozen),
    country_reproduction_pass =
      estimate_country_reproduction_abs_diff <= ESTIMATE_TOL &
      country_se_reproduction_abs_diff <= SE_TOL &
      country_ci_low_reproduction_abs_diff <= P_CI_TOL &
      country_ci_high_reproduction_abs_diff <= P_CI_TOL &
      country_p_reproduction_abs_diff <= P_CI_TOL,
    point_estimate_invariance_pass =
      estimate_vcov_only_abs_diff <= ESTIMATE_TOL,
    nobs_invariance_pass =
      n_obs_frozen == n_obs_country_reproduced &
      n_obs_country_reproduced == n_obs_twoway
  ) |>
  dplyr::arrange(model, term, horizon)

stop_check(
  nrow(comparison_key) == 52L &&
    all(comparison_key$country_reproduction_pass) &&
    all(comparison_key$point_estimate_invariance_pass) &&
    all(comparison_key$nobs_invariance_pass),
  "Key-term comparison failed its 52-row reproduction/invariance gate."
)


# ============================================================
# 11. Build the formal audit in memory
# ============================================================

audit <- tibble::tibble(
  audit_class = character(),
  check_id = character(),
  description = character(),
  passed = logical(),
  observed = character(),
  expected = character()
)

audit <- add_audit(
  audit,
  "A_identity",
  "A01",
  "All eight frozen input identities exist and match SHA-256",
  all(identity_inventory$sha256_matches),
  paste0("matched=", sum(identity_inventory$sha256_matches), "/8"),
  "8/8"
)

audit <- add_audit(
  audit,
  "A_identity",
  "A02",
  "00_setup.R is verified empty and has no runtime effect",
  file.size(SETUP_SCRIPT) == 0 &&
    sha256_file(SETUP_SCRIPT) == EXPECTED_SETUP_SCRIPT_SHA256,
  paste0("bytes=", file.size(SETUP_SCRIPT), "; sha256=", sha256_file(SETUP_SCRIPT)),
  paste0("bytes=0; sha256=", EXPECTED_SETUP_SCRIPT_SHA256)
)

audit <- add_audit(
  audit,
  "B_runtime",
  "B01",
  "fixest version matches the frozen R2_9_03 runtime",
  identical(FIXEST_VERSION, EXPECTED_FIXEST_VERSION),
  FIXEST_VERSION,
  EXPECTED_FIXEST_VERSION
)

audit <- add_audit(
  audit,
  "B_runtime",
  "B02",
  "Runtime defaults use vcov_fix=TRUE",
  identical(VCOV_FIX_DEFAULT, TRUE) && identical(SUMMARY_VCOV_FIX_DEFAULT, TRUE),
  paste0("vcov=", VCOV_FIX_DEFAULT, "; summary=", SUMMARY_VCOV_FIX_DEFAULT),
  "vcov=TRUE; summary=TRUE"
)

audit <- add_audit(
  audit,
  "C_design",
  "C01",
  "All 13 horizons reproduce the frozen 5,520-row base support",
  isTRUE(sample_gate),
  paste0(
    "rows=", paste(unique(sample_audit$n_obs), collapse = ","),
    "; base=", min(sample_audit$first_date), " to ", max(sample_audit$last_date),
    "; h12_response_end=", sample_audit$response_last_date[sample_audit$horizon == 12L]
  ),
  "5520 each; base 2001-01 to 2023-12; h12 response end 2024-12"
)

audit <- add_audit(
  audit,
  "C_design",
  "C02",
  "All horizons retain the same frozen iso3-date base keys",
  dplyr::n_distinct(sample_audit$sample_key_sha256) == 1L,
  paste(unique(sample_audit$sample_key_sha256), collapse = " | "),
  "one common key SHA-256"
)

audit <- add_audit(
  audit,
  "C_design",
  "C03",
  "date_fe is a complete one-to-one base-month cluster identifier",
  all(sample_audit$n_cluster_months == 276L) &&
    all(sample_audit$missing_date_fe == 0L),
  paste0(
    "months=", paste(unique(sample_audit$n_cluster_months), collapse = ","),
    "; missing=", sum(sample_audit$missing_date_fe)
  ),
  "276 each; missing=0"
)

audit <- add_audit(
  audit,
  "D_reproduction",
  "D01",
  "Country-cluster re-estimation reproduces all 143 frozen coefficient rows",
  all(country_comparison$reproduction_pass),
  paste0(
    "estimate_max=", format(max(country_comparison$estimate_difference), scientific = TRUE),
    "; se_max=", format(max(country_comparison$se_difference), scientific = TRUE),
    "; ci_max=", format(max(c(country_comparison$conf_low_difference, country_comparison$conf_high_difference)), scientific = TRUE),
    "; p_max=", format(max(country_comparison$p_value_difference), scientific = TRUE)
  ),
  "estimate/se <= 1e-12; CI/p <= 1e-10"
)

audit <- add_audit(
  audit,
  "D_reproduction",
  "D02",
  "Changing only VCOV leaves all 143 point estimates unchanged",
  all(method_comparison_all$point_estimate_invariance_pass),
  format(max(method_comparison_all$estimate_difference), scientific = TRUE),
  "<= 1e-12"
)

audit <- add_audit(
  audit,
  "D_reproduction",
  "D03",
  "Changing only VCOV leaves nobs and sample metadata unchanged",
  all(method_comparison_all$method_support_invariance_pass),
  paste0(
    "nobs_values=", paste(sort(unique(method_comparison_all$n_obs_twoway)), collapse = ","),
    "; failures=", sum(!method_comparison_all$method_support_invariance_pass)
  ),
  "nobs=5520; failures=0"
)

audit <- add_audit(
  audit,
  "E_vcov",
  "E01",
  "All 26 explicit vcov_fix=TRUE two-way matrices are PSD within tolerance",
  all(vcov_diagnostics$fixed_psd),
  paste0("passed=", sum(vcov_diagnostics$fixed_psd), "/26"),
  "26/26"
)

audit <- add_audit(
  audit,
  "E_vcov",
  "E02",
  "Stored two-way VCOV equals explicit vcov_fix=TRUE",
  all(vcov_diagnostics$stored_matches_explicit_fixed),
  paste0(
    "passed=", sum(vcov_diagnostics$stored_matches_explicit_fixed),
    "/26; max_abs=",
    format(max(vcov_diagnostics$stored_vs_fixed_max_abs), scientific = TRUE)
  ),
  "26/26"
)

audit <- add_audit(
  audit,
  "E_vcov",
  "E03",
  "VCOV correction incidence is recorded and no unexpected conditions occur",
  nrow(vcov_diagnostics) == 26L && nrow(unexpected_conditions) == 0L,
  paste0(
    "raw_non_psd=", sum(vcov_diagnostics$raw_non_psd),
    "; correction_applied=", sum(vcov_diagnostics$correction_applied),
    "; unexpected_conditions=", nrow(unexpected_conditions),
    "; max_relative_correction=",
    format(max(vcov_diagnostics$correction_relative_to_raw_max), scientific = TRUE)
  ),
  "26 diagnostics recorded; unexpected_conditions=0"
)

audit <- add_audit(
  audit,
  "F_output",
  "F01",
  "Two-way all-coefficient output has 143 unique keys",
  nrow(twoway_all) == 143L &&
    !anyDuplicated(twoway_all[result_keys]),
  paste0("rows=", nrow(twoway_all)),
  "143"
)

audit <- add_audit(
  audit,
  "F_output",
  "F02",
  "Two-way key-term output has 52 unique keys",
  nrow(twoway_key) == 52L &&
    !anyDuplicated(twoway_key[result_keys]),
  paste0("rows=", nrow(twoway_key)),
  "52"
)

audit <- add_audit(
  audit,
  "F_output",
  "F03",
  "VCOV comparison has 52 rows and all formal gates pass",
  nrow(comparison_key) == 52L &&
    all(comparison_key$country_reproduction_pass) &&
    all(comparison_key$point_estimate_invariance_pass) &&
    all(comparison_key$nobs_invariance_pass),
  paste0("rows=", nrow(comparison_key), "; failures=0"),
  "52 rows; failures=0"
)

stop_check(
  nrow(audit) == 16L && all(audit$passed),
  "model_a_two_way_vcov_comparison final in-memory audit did not pass 16/16 checks."
)


# ============================================================
# 12. Add provenance fields to formal results
# ============================================================

vcov_fit_summary <- vcov_diagnostics |>
  dplyr::select(
    model,
    horizon,
    raw_non_psd,
    correction_applied,
    correction_relative_to_raw_max,
    stored_matches_explicit_fixed
  )

twoway_all_output <- twoway_all |>
  dplyr::left_join(vcov_fit_summary, by = c("model", "horizon")) |>
  dplyr::mutate(
    producer = SCRIPT_REL,
    producer_sha256 = PRODUCER_SHA256,
    panel_sha256 = EXPECTED_PANEL_SHA256,
    authoritative_model_a_script_sha256 = EXPECTED_MODEL_A_SCRIPT_SHA256,
    fixest_version = FIXEST_VERSION
  ) |>
  dplyr::select(
    producer,
    producer_sha256,
    panel_sha256,
    authoritative_model_a_script_sha256,
    fixest_version,
    dplyr::everything()
  )

twoway_key_output <- twoway_key |>
  dplyr::left_join(vcov_fit_summary, by = c("model", "horizon")) |>
  dplyr::mutate(
    producer = SCRIPT_REL,
    producer_sha256 = PRODUCER_SHA256,
    panel_sha256 = EXPECTED_PANEL_SHA256,
    authoritative_model_a_script_sha256 = EXPECTED_MODEL_A_SCRIPT_SHA256,
    fixest_version = FIXEST_VERSION
  ) |>
  dplyr::select(
    producer,
    producer_sha256,
    panel_sha256,
    authoritative_model_a_script_sha256,
    fixest_version,
    dplyr::everything()
  )

comparison_output <- comparison_key |>
  dplyr::left_join(vcov_fit_summary, by = c("model", "horizon")) |>
  dplyr::mutate(
    producer = SCRIPT_REL,
    producer_sha256 = PRODUCER_SHA256,
    panel_sha256 = EXPECTED_PANEL_SHA256,
    authoritative_model_a_script_sha256 = EXPECTED_MODEL_A_SCRIPT_SHA256,
    frozen_country_key_terms_sha256 = EXPECTED_FROZEN_KEY_SHA256,
    fixest_version = FIXEST_VERSION,
    country_vcov = "~ iso3",
    twoway_vcov = "~ iso3 + date_fe",
    fixed_effects = "iso3"
  ) |>
  dplyr::select(
    producer,
    producer_sha256,
    panel_sha256,
    authoritative_model_a_script_sha256,
    frozen_country_key_terms_sha256,
    fixest_version,
    country_vcov,
    twoway_vcov,
    fixed_effects,
    dplyr::everything()
  )


# ============================================================
# 13. Deterministic temporary serialization and promotion
# ============================================================

OUTPUT_DIR <- project_path("results", "tables")

OUT_ALL <- file.path(OUTPUT_DIR, "model_a_two_way_vcov_all_coefficients.csv")
OUT_KEY <- file.path(OUTPUT_DIR, "model_a_two_way_vcov_key_terms.csv")
OUT_COMPARISON <- file.path(OUTPUT_DIR, "model_a_two_way_vcov_comparison.csv")
OUT_AUDIT <- file.path(OUTPUT_DIR, "model_a_two_way_vcov_audit.csv")

promote_outputs <- function() {
  dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
  
  temp_dir <- tempfile(pattern = "R2_9_04B_", tmpdir = OUTPUT_DIR)
  stop_check(
    dir.create(temp_dir),
    paste0("Could not create temporary directory: ", temp_dir)
  )
  
  on.exit(
    {
      if (dir.exists(temp_dir)) {
        unlink(temp_dir, recursive = TRUE, force = TRUE)
      }
    },
    add = TRUE
  )
  
  TEMP_ALL <- file.path(temp_dir, basename(OUT_ALL))
  TEMP_KEY <- file.path(temp_dir, basename(OUT_KEY))
  TEMP_COMPARISON <- file.path(temp_dir, basename(OUT_COMPARISON))
  TEMP_AUDIT <- file.path(temp_dir, basename(OUT_AUDIT))
  
  readr::write_csv(twoway_all_output, TEMP_ALL)
  readr::write_csv(twoway_key_output, TEMP_KEY)
  readr::write_csv(comparison_output, TEMP_COMPARISON)
  
  all_readback <- read_csv_strict(TEMP_ALL)
  key_readback <- read_csv_strict(TEMP_KEY)
  comparison_readback <- read_csv_strict(TEMP_COMPARISON)
  
  all_roundtrip <- compare_roundtrip(twoway_all_output, all_readback)
  key_roundtrip <- compare_roundtrip(twoway_key_output, key_readback)
  comparison_roundtrip <- compare_roundtrip(comparison_output, comparison_readback)
  
  stop_check(all_roundtrip$passed, "All-coefficient serialization read-back failed.")
  stop_check(key_roundtrip$passed, "Key-term serialization read-back failed.")
  stop_check(comparison_roundtrip$passed, "Comparison serialization read-back failed.")
  
  audit <- add_audit(
    audit,
    "F_output",
    "F04",
    "Three formal result CSV candidates pass strict read-back validation",
    all_roundtrip$passed && key_roundtrip$passed && comparison_roundtrip$passed,
    paste0(
      "mismatches=",
      all_roundtrip$mismatch_count +
        key_roundtrip$mismatch_count +
        comparison_roundtrip$mismatch_count,
      "; max_scaled_difference=",
      format(
        max(
          all_roundtrip$max_scaled_difference,
          key_roundtrip$max_scaled_difference,
          comparison_roundtrip$max_scaled_difference
        ),
        scientific = TRUE
      )
    ),
    "mismatches=0; numeric tolerance=32 machine epsilon"
  )
  
  stop_check(
    nrow(audit) == 17L && all(audit$passed),
    "model_a_two_way_vcov_comparison post-serialization audit did not pass 17/17 checks."
  )
  
  candidate_all_sha256 <- sha256_file(TEMP_ALL)
  candidate_key_sha256 <- sha256_file(TEMP_KEY)
  candidate_comparison_sha256 <- sha256_file(TEMP_COMPARISON)
  
  warning_summary <- if (nrow(condition_log) == 0L) {
    "none"
  } else {
    paste0(
      "conditions=", nrow(condition_log),
      "; warning_rows=", sum(condition_log$condition_type == "warning"),
      "; message_rows=", sum(condition_log$condition_type == "message")
    )
  }
  
  condition_messages <- if (nrow(condition_log) == 0L) {
    "none"
  } else {
    paste(
      unique(
        paste0(
          condition_log$model,
          "@h=",
          condition_log$horizon,
          " [",
          condition_log$stage,
          "] ",
          condition_log$condition_message
        )
      ),
      collapse = " || "
    )
  }
  
  audit_output <- audit |>
    dplyr::mutate(
      producer = SCRIPT_REL,
      producer_sha256 = PRODUCER_SHA256,
      panel_sha256 = EXPECTED_PANEL_SHA256,
      authoritative_model_a_script_sha256 = EXPECTED_MODEL_A_SCRIPT_SHA256,
      setup_sha256 = EXPECTED_SETUP_SCRIPT_SHA256,
      r2_9_03_provenance_script_sha256 = EXPECTED_R2_9_03_SCRIPT_SHA256,
      frozen_key_terms_sha256 = EXPECTED_FROZEN_KEY_SHA256,
      frozen_all_coefficients_sha256 = EXPECTED_FROZEN_ALL_SHA256,
      fixest_version = FIXEST_VERSION,
      estimate_tolerance = ESTIMATE_TOL,
      se_tolerance = SE_TOL,
      p_ci_tolerance = P_CI_TOL,
      ssc_k_adj = SSC_K_ADJ,
      ssc_k_fixef = SSC_K_FIXEF,
      ssc_k_exact = SSC_K_EXACT,
      ssc_g_adj = SSC_G_ADJ,
      ssc_g_df = SSC_G_DF,
      ssc_t_df = SSC_T_DF,
      condition_summary = warning_summary,
      condition_messages = condition_messages,
      n_raw_non_psd = sum(vcov_diagnostics$raw_non_psd),
      n_corrections_applied = sum(vcov_diagnostics$correction_applied),
      max_relative_vcov_correction = max(vcov_diagnostics$correction_relative_to_raw_max),
      output_all_coefficients_sha256 = candidate_all_sha256,
      output_key_terms_sha256 = candidate_key_sha256,
      output_vcov_comparison_sha256 = candidate_comparison_sha256
    ) |>
    dplyr::select(
      producer,
      producer_sha256,
      panel_sha256,
      authoritative_model_a_script_sha256,
      setup_sha256,
      r2_9_03_provenance_script_sha256,
      frozen_key_terms_sha256,
      frozen_all_coefficients_sha256,
      fixest_version,
      estimate_tolerance,
      se_tolerance,
      p_ci_tolerance,
      ssc_k_adj,
      ssc_k_fixef,
      ssc_k_exact,
      ssc_g_adj,
      ssc_g_df,
      ssc_t_df,
      condition_summary,
      condition_messages,
      n_raw_non_psd,
      n_corrections_applied,
      max_relative_vcov_correction,
      output_all_coefficients_sha256,
      output_key_terms_sha256,
      output_vcov_comparison_sha256,
      dplyr::everything()
    )
  
  readr::write_csv(audit_output, TEMP_AUDIT)
  audit_readback <- read_csv_strict(TEMP_AUDIT)
  
  stop_check(
    nrow(audit_readback) == 17L &&
      identical(names(audit_readback), names(audit_output)) &&
      all(audit_readback$passed),
    "Audit serialization read-back failed."
  )
  
  candidate_audit_sha256 <- sha256_file(TEMP_AUDIT)
  
  formal_targets <- c(OUT_ALL, OUT_KEY, OUT_COMPARISON, OUT_AUDIT)
  temporary_sources <- c(TEMP_ALL, TEMP_KEY, TEMP_COMPARISON, TEMP_AUDIT)
  
  target_conflicts <- vapply(
    seq_along(formal_targets),
    function(i) {
      file.exists(formal_targets[[i]]) &&
        sha256_file(formal_targets[[i]]) != sha256_file(temporary_sources[[i]])
    },
    logical(1)
  )
  
  if (any(target_conflicts)) {
    conflict_table <- tibble::tibble(
      target = formal_targets[target_conflicts],
      existing_sha256 = vapply(
        formal_targets[target_conflicts],
        sha256_file,
        character(1)
      ),
      candidate_sha256 = vapply(
        temporary_sources[target_conflicts],
        sha256_file,
        character(1)
      )
    )
    
    print_gate_failure(
      "Existing formal output differs from the deterministic candidate. No output was replaced.",
      conflict_table
    )
    stop("model_a_two_way_vcov_comparison output identity conflict.", call. = FALSE)
  }
  
  created_targets <- character()
  promotion_complete <- FALSE
  
  on.exit(
    {
      if (!promotion_complete && length(created_targets) > 0L) {
        unlink(created_targets, force = TRUE)
      }
    },
    add = TRUE
  )
  
  for (i in seq_along(formal_targets)) {
    if (file.exists(formal_targets[[i]])) {
      next
    }
    
    promoted <- file.rename(temporary_sources[[i]], formal_targets[[i]])
    
    if (!isTRUE(promoted)) {
      copied <- file.copy(temporary_sources[[i]], formal_targets[[i]], overwrite = FALSE)
      if (!isTRUE(copied)) {
        if (length(created_targets) > 0L) {
          unlink(created_targets, force = TRUE)
        }
        stop(
          paste0("Could not promote output: ", formal_targets[[i]]),
          call. = FALSE
        )
      }
      unlink(temporary_sources[[i]], force = TRUE)
    }
    
    created_targets <- c(created_targets, formal_targets[[i]])
  }
  
  final_output_sha256 <- vapply(formal_targets, sha256_file, character(1))
  
  expected_candidate_sha256 <- c(
    candidate_all_sha256,
    candidate_key_sha256,
    candidate_comparison_sha256,
    candidate_audit_sha256
  )
  
  if (!identical(unname(final_output_sha256), unname(expected_candidate_sha256))) {
    if (length(created_targets) > 0L) {
      unlink(created_targets, force = TRUE)
    }
    stop(
      "Final output SHA-256 values differ from validated candidates.",
      call. = FALSE
    )
  }
  
  promotion_complete <- TRUE
  
  list(
    final_output_sha256 = final_output_sha256,
    warning_summary = warning_summary
  )
}

promotion_result <- promote_outputs()
final_output_sha256 <- promotion_result$final_output_sha256
warning_summary <- promotion_result$warning_summary


# ============================================================
# 14. Terminal report
# ============================================================

cat(
  "\n============================================================\n",
  "model_a_two_way_vcov_comparison | MODEL A TWO-WAY CLUSTERING COMPLETED\n",
  "============================================================\n",
  "STATUS: PASS\n\n",
  "Scientific change: VCOV only\n",
  "Country baseline: ~ iso3\n",
  "Two-way comparison: ~ iso3 + date_fe\n",
  "Fixed effects in both: iso3 only\n",
  "Horizon support: 5,520 base rows at every h=0:12\n",
  "Response window at h=12 ends: 2024-12-01\n",
  "Country reproduction rows: 143/143\n",
  "Two-way all-coefficient rows: 143/143\n",
  "Two-way key-term rows: 52/52\n",
  "VCOV diagnostics: 26/26\n",
  "Raw non-PSD VCOV fits: ", sum(vcov_diagnostics$raw_non_psd), "\n",
  "VCOV corrections applied: ", sum(vcov_diagnostics$correction_applied), "\n",
  "Condition summary: ", warning_summary, "\n\n",
  sep = ""
)

output_report <- tibble::tibble(
  output = c(
    relative_path(OUT_ALL, ROOT),
    relative_path(OUT_KEY, ROOT),
    relative_path(OUT_COMPARISON, ROOT),
    relative_path(OUT_AUDIT, ROOT)
  ),
  sha256 = final_output_sha256
)

print(output_report, n = Inf, width = Inf)

cat("\nKey-term VCOV comparison:\n")
print(
  comparison_output |>
    dplyr::select(
      model,
      horizon,
      term,
      estimate_twoway,
      twoway_std_error,
      twoway_conf_low_95,
      twoway_conf_high_95,
      twoway_p_value,
      n_obs_twoway,
      raw_non_psd,
      correction_applied
    ),
  n = Inf,
  width = Inf
)

cat(
  "\nNo authoritative Model A result, panel, script, figure, or manuscript file was modified.\n",
  "Review the comparison before changing Figure 2 Panel A or Section 5.1.\n",
  sep = ""
)
