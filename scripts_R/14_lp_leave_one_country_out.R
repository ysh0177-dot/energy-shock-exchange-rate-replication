# scripts_R/14_lp_leave_one_country_out.R
# Leave-one-country-out diagnostics for Model B1.
# Baseline-aligned version:
#   dependent variable: lead(ln_exr, h) - ln_exr_lag1
#   controls: energy_exposure_lag1y_z + dln_exr_lag1 + dln_exr_lag2
#   fixed effects: iso3 + date_fe
#   inference: two-way clustered SE by iso3 and date_fe

file_args <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (length(file_args) != 1L) {
  stop("Run this script with Rscript.", call. = FALSE)
}

launch_script <- normalizePath(
  sub("^--file=", "", file_args), winslash = "/", mustWork = TRUE
)
script_dir <- dirname(launch_script)
if (!identical(basename(script_dir), "scripts_R")) {
  stop("Launch this script from the package scripts_R directory.", call. = FALSE)
}

ROOT <- dirname(script_dir)
SCRIPT_REL <- "scripts_R/14_lp_leave_one_country_out.R"
SCRIPT_PATH <- normalizePath(file.path(ROOT, SCRIPT_REL), winslash = "/", mustWork = TRUE)
if (!identical(launch_script, SCRIPT_PATH)) {
  stop("Launch file does not match the canonical script path.", call. = FALSE)
}

setwd(ROOT)

# ---- project root ------------------------------------------------------------

if (basename(getwd()) == "scripts_R") {
  setwd(normalizePath(file.path(getwd(), ".."), winslash = "/", mustWork = TRUE))
}

source("scripts_R/00_setup.R")

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(purrr)
  library(tibble)
  library(fixest)
  library(rlang)
})

# ---- config ------------------------------------------------------------------

INFILE <- "data/model_data/panel_monthly_main_20c.csv"

OUTFILE_FULL  <- "results/tables/panel_lp_model_b1_leave_one_country_out_full.csv"
OUTFILE_KEY   <- "results/tables/panel_lp_model_b1_leave_one_country_out_key_horizons.csv"
OUTFILE_RANGE <- "results/tables/panel_lp_model_b1_leave_one_country_out_influence_range.csv"
OUTFILE_CHECK <- "results/tables/panel_lp_model_b1_leave_one_country_out_check_summary.csv"

HORIZONS <- 0:12
KEY_HORIZONS <- c(0, 1, 8, 9, 10, 11, 12)
CONF_LEVEL <- 0.95

TERM_B1 <- "oil_supply_z_x_exposure_lag1y_z"
CONTROL_EXPOSURE <- "energy_exposure_lag1y_z"

SAMPLE_START <- as.Date("2001-01-01")
SAMPLE_END   <- as.Date("2023-12-01")

# ---- load and validate -------------------------------------------------------

if (!file.exists(INFILE)) {
  stop("Input file not found: ", INFILE)
}

panel <- readr::read_csv(INFILE, show_col_types = FALSE)

required_cols <- c(
  "iso3", "date", "model_ready_main",
  "ln_exr", "ln_exr_lag1",
  "dln_exr_lag1", "dln_exr_lag2",
  CONTROL_EXPOSURE,
  TERM_B1
)

missing_cols <- setdiff(required_cols, names(panel))

if (length(missing_cols) > 0) {
  stop(
    "Missing required columns in ", INFILE, ": ",
    paste(missing_cols, collapse = ", ")
  )
}

panel <- panel |>
  dplyr::mutate(
    date = as.Date(date),
    iso3 = as.character(iso3)
  )

if (!"date_fe" %in% names(panel)) {
  panel <- panel |>
    dplyr::mutate(date_fe = date)
}

sample_all <- panel |>
  dplyr::filter(
    model_ready_main == 1L,
    date >= SAMPLE_START,
    date <= SAMPLE_END
  ) |>
  dplyr::arrange(iso3, date)

if (nrow(sample_all) == 0) {
  stop("No usable rows after filtering model_ready_main == 1L and 2001-2023 sample.")
}

countries <- sort(unique(sample_all$iso3))

message("Leave-one-country-out diagnostics for Model B1:")
message("  Working directory: ", getwd())
message("  Input file: ", INFILE)
message("  Dependent variable: lead(ln_exr, h) - ln_exr_lag1")
message("  Controls: ", CONTROL_EXPOSURE, " + dln_exr_lag1 + dln_exr_lag2")
message("  Fixed effects: iso3 + date_fe")
message("  Inference: two-way clustered SE by iso3 and date_fe")
message("  Sample period: ", SAMPLE_START, " to ", SAMPLE_END)
message("  Countries: ", paste(countries, collapse = ", "))
message("  Number of countries: ", length(countries))
message("  Horizons: ", paste(HORIZONS, collapse = ", "))

# ---- helper functions --------------------------------------------------------

z_crit <- stats::qnorm(0.5 + CONF_LEVEL / 2)

safe_nobs <- function(model, fallback_df) {
  tryCatch(
    as.integer(stats::nobs(model)),
    error = function(e) nrow(fallback_df)
  )
}

add_cumulative_lp_outcomes <- function(df) {
  df |>
    dplyr::group_by(iso3) |>
    dplyr::arrange(date, .by_group = TRUE) |>
    dplyr::mutate(
      !!!setNames(
        lapply(
          HORIZONS,
          function(h) {
            rlang::expr(dplyr::lead(ln_exr, !!h) - ln_exr_lag1)
          }
        ),
        paste0("y_cum_h", HORIZONS)
      )
    ) |>
    dplyr::ungroup()
}

extract_b1 <- function(model, h, excluded_iso, df_h) {
  co <- fixest::coeftable(model)
  
  if (!TERM_B1 %in% rownames(co)) {
    return(tibble::tibble(
      excluded_iso = excluded_iso,
      horizon = h,
      term = TERM_B1,
      estimate = NA_real_,
      std_error = NA_real_,
      conf_low_95 = NA_real_,
      conf_high_95 = NA_real_,
      p_value = NA_real_,
      n_obs = nrow(df_h),
      n_countries = dplyr::n_distinct(df_h$iso3),
      n_months = dplyr::n_distinct(df_h$date_fe),
      first_date = format(min(df_h$date, na.rm = TRUE)),
      last_date = format(max(df_h$date, na.rm = TRUE)),
      dependent_variable = "lead(ln_exr, h) - ln_exr_lag1",
      fixed_effects = "iso3 + date_fe",
      controls = "energy_exposure_lag1y_z + dln_exr_lag1 + dln_exr_lag2",
      inference = "two-way clustered SE by iso3 and date_fe",
      note = "Coefficient unavailable, likely due to collinearity or dropped term."
    ))
  }
  
  est <- as.numeric(co[TERM_B1, "Estimate"])
  se  <- as.numeric(co[TERM_B1, "Std. Error"])
  p   <- as.numeric(co[TERM_B1, "Pr(>|t|)"])
  
  tibble::tibble(
    excluded_iso = excluded_iso,
    horizon = h,
    term = TERM_B1,
    estimate = est,
    std_error = se,
    conf_low_95 = est - z_crit * se,
    conf_high_95 = est + z_crit * se,
    p_value = p,
    n_obs = safe_nobs(model, df_h),
    n_countries = dplyr::n_distinct(df_h$iso3),
    n_months = dplyr::n_distinct(df_h$date_fe),
    first_date = format(min(df_h$date, na.rm = TRUE)),
    last_date = format(max(df_h$date, na.rm = TRUE)),
    dependent_variable = "lead(ln_exr, h) - ln_exr_lag1",
    fixed_effects = "iso3 + date_fe",
    controls = "energy_exposure_lag1y_z + dln_exr_lag1 + dln_exr_lag2",
    inference = "two-way clustered SE by iso3 and date_fe",
    note = "Leave-one-country-out Model B1 aligned with baseline cumulative LP specification."
  )
}

run_one_country <- function(excluded_iso) {
  message("Estimating leave-one-out: excluding ", excluded_iso, " ...")
  
  df_base <- sample_all |>
    dplyr::filter(iso3 != excluded_iso) |>
    add_cumulative_lp_outcomes()
  
  purrr::map_dfr(HORIZONS, function(h) {
    yvar <- paste0("y_cum_h", h)
    
    df_h <- df_base |>
      dplyr::filter(
        !is.na(.data[[yvar]]),
        !is.na(.data[[TERM_B1]]),
        !is.na(.data[[CONTROL_EXPOSURE]]),
        !is.na(dln_exr_lag1),
        !is.na(dln_exr_lag2),
        !is.na(date_fe)
      )
    
    if (nrow(df_h) == 0) {
      stop(
        "No usable observations for excluded_iso = ", excluded_iso,
        " at horizon h = ", h
      )
    }
    
    fml <- stats::as.formula(
      sprintf(
        "%s ~ %s + %s + dln_exr_lag1 + dln_exr_lag2 | iso3 + date_fe",
        yvar,
        TERM_B1,
        CONTROL_EXPOSURE
      )
    )
    
    model <- fixest::feols(
      fml,
      data = df_h,
      vcov = ~ iso3 + date_fe,
      notes = FALSE
    )
    
    extract_b1(model, h, excluded_iso, df_h)
  })
}

# ---- run ---------------------------------------------------------------------

res_full <- purrr::map_dfr(countries, run_one_country)

res_key <- res_full |>
  dplyr::filter(horizon %in% KEY_HORIZONS) |>
  dplyr::arrange(horizon, excluded_iso)

influence_range <- res_full |>
  dplyr::group_by(horizon) |>
  dplyr::summarise(
    min_estimate = min(estimate, na.rm = TRUE),
    max_estimate = max(estimate, na.rm = TRUE),
    range_estimate = max_estimate - min_estimate,
    median_estimate = median(estimate, na.rm = TRUE),
    mean_estimate = mean(estimate, na.rm = TRUE),
    sd_estimate = stats::sd(estimate, na.rm = TRUE),
    most_negative_exclusion = excluded_iso[which.min(estimate)],
    most_positive_exclusion = excluded_iso[which.max(estimate)],
    min_p_value = min(p_value, na.rm = TRUE),
    max_p_value = max(p_value, na.rm = TRUE),
    n_leave_one_out_runs = dplyr::n(),
    .groups = "drop"
  )

check_summary <- tibble::tibble(
  input_file = INFILE,
  output_full = OUTFILE_FULL,
  output_key = OUTFILE_KEY,
  output_range = OUTFILE_RANGE,
  n_baseline_countries = length(countries),
  countries = paste(countries, collapse = ", "),
  sample_start = format(min(sample_all$date, na.rm = TRUE)),
  sample_end = format(max(sample_all$date, na.rm = TRUE)),
  baseline_rows_model_ready = nrow(sample_all),
  horizons = paste(HORIZONS, collapse = ", "),
  key_horizons = paste(KEY_HORIZONS, collapse = ", "),
  term = TERM_B1,
  dependent_variable = "lead(ln_exr, h) - ln_exr_lag1",
  fixed_effects = "iso3 + date_fe",
  controls = "energy_exposure_lag1y_z + dln_exr_lag1 + dln_exr_lag2",
  inference = "two-way clustered SE by iso3 and date_fe",
  purpose = "Leave-one-country-out influence diagnostic for Model B1 exposure interaction.",
  note = paste(
    "This script aligns the leave-one-country-out specification with the baseline Model B1 cumulative LP.",
    "It uses the precomputed ln_exr_lag1 column instead of recomputing lags after sample filtering.",
    "It uses two-way clustered standard errors by country and date fixed effect."
  )
)

# ---- save --------------------------------------------------------------------

dir.create(dirname(OUTFILE_FULL), recursive = TRUE, showWarnings = FALSE)

readr::write_csv(res_full, OUTFILE_FULL)
readr::write_csv(res_key, OUTFILE_KEY)
readr::write_csv(influence_range, OUTFILE_RANGE)
readr::write_csv(check_summary, OUTFILE_CHECK)

cat(sprintf(
  "\nSaved baseline-aligned leave-one-country-out diagnostics:\n  Full: %s\n  Key horizons: %s\n  Influence range: %s\n  Check summary: %s\n",
  OUTFILE_FULL,
  OUTFILE_KEY,
  OUTFILE_RANGE,
  OUTFILE_CHECK
))

message("\nQuick summary at key horizons:")
print(
  res_key |>
    dplyr::select(excluded_iso, horizon, estimate, p_value, n_obs, n_countries) |>
    dplyr::arrange(horizon, estimate),
  n = Inf
)

message("\nInfluence range by horizon:")
print(influence_range, n = Inf)