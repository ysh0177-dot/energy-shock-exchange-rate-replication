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
SCRIPT_REL <- "scripts_R/09_mechanism_exr_volatility_lp.R"
SCRIPT_PATH <- normalizePath(file.path(ROOT, SCRIPT_REL), winslash = "/", mustWork = TRUE)
if (!identical(launch_script, SCRIPT_PATH)) {
  stop("Launch file does not match the canonical script path.", call. = FALSE)
}

setwd(ROOT)

source("scripts_R/00_setup.R")

library(readr)
library(dplyr)
library(fixest)
library(purrr)
library(tibble)
library(zoo)

# ============================================================
# 09_mechanism_exr_volatility_lp.R
# Purpose:
#   Mechanism LP using exchange-rate volatility as dependent variable.
#
# Input:
#   data/model_data/panel_monthly_main_20c.csv
#
# Output:
#   results/tables/panel_lp_mechanism_exr_volatility.csv
#   results/tables/panel_lp_mechanism_exr_volatility_check.csv
#
# Mechanism:
#   oil shock -> exchange-rate volatility -> exchange-rate dynamics
#
# Notes:
#   - exr_vol_36m = 36-month rolling SD of dln_exr.
#   - exr_vol_36m_z is pooled-standardized using rows with
#     model_ready_main == 1, to match the main model convention.
#   - Because exr_vol_36m is a rolling-window outcome, horizons h < 36
#     involve overlapping volatility windows. Interpret this as
#     risk/uncertainty-channel evidence, not formal causal mediation.
# ============================================================

infile   <- "data/model_data/panel_monthly_main_20c.csv"
outfile  <- "results/tables/panel_lp_mechanism_exr_volatility.csv"
outcheck <- "results/tables/panel_lp_mechanism_exr_volatility_check.csv"

dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)

if (!file.exists(infile)) {
  stop("Input file not found: ", infile)
}

zscore_pooled <- function(x, flag) {
  valid <- !is.na(x) & !is.na(flag) & flag == 1L
  mu <- mean(x[valid], na.rm = TRUE)
  sigma <- sd(x[valid], na.rm = TRUE)
  
  if (is.na(sigma) || sigma == 0) {
    return(rep(NA_real_, length(x)))
  }
  
  (x - mu) / sigma
}

panel <- read_csv(infile, show_col_types = FALSE) %>%
  mutate(
    date = as.Date(date),
    iso3 = as.factor(iso3),
    date_fe = as.factor(date)
  ) %>%
  arrange(iso3, date)

required_vars <- c(
  "date",
  "iso3",
  "model_ready_main",
  "dln_exr",
  "oil_supply_shock_z",
  "energy_exposure_lag1y_z",
  "gpt_z",
  "oil_supply_z_x_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z",
  "dln_exr_lag1",
  "dln_exr_lag2"
)

missing_vars <- setdiff(required_vars, names(panel))
if (length(missing_vars) > 0) {
  stop(
    "Missing required variables in panel_monthly_main_20c.csv: ",
    paste(missing_vars, collapse = ", ")
  )
}

# ------------------------------------------------------------
# Construct second-order exposure x GPT interaction if absent
# ------------------------------------------------------------
if (!"exposure_lag1y_z_x_gpt_z" %in% names(panel)) {
  panel <- panel %>%
    mutate(
      exposure_lag1y_z_x_gpt_z = energy_exposure_lag1y_z * gpt_z
    )
}

# ------------------------------------------------------------
# Construct 36-month rolling exchange-rate volatility
# ------------------------------------------------------------
panel <- panel %>%
  group_by(iso3) %>%
  arrange(date, .by_group = TRUE) %>%
  mutate(
    exr_vol_36m = zoo::rollapplyr(
      data = dln_exr,
      width = 36,
      FUN = sd,
      fill = NA_real_,
      na.rm = TRUE
    )
  ) %>%
  ungroup() %>%
  mutate(
    exr_vol_36m_z = zscore_pooled(exr_vol_36m, model_ready_main)
  )

horizons <- 0:12

make_lp_data_unfiltered <- function(df, h) {
  df %>%
    group_by(iso3) %>%
    arrange(date, .by_group = TRUE) %>%
    mutate(
      y_h = lead(exr_vol_36m_z, h)
    ) %>%
    ungroup() %>%
    filter(model_ready_main == 1)
}

make_lp_data <- function(df, h) {
  make_lp_data_unfiltered(df, h) %>%
    filter(
      !is.na(y_h),
      !is.na(oil_supply_shock_z),
      !is.na(energy_exposure_lag1y_z),
      !is.na(gpt_z),
      !is.na(exposure_lag1y_z_x_gpt_z),
      !is.na(oil_supply_z_x_exposure_lag1y_z),
      !is.na(oil_supply_z_x_exposure_lag1y_z_x_gpt_z),
      !is.na(dln_exr_lag1),
      !is.na(dln_exr_lag2)
    )
}

safe_coef_table <- function(model) {
  ct <- coeftable(model)
  
  ct_df <- as.data.frame(ct)
  ct_df$term <- rownames(ct_df)
  
  # fixest typically returns columns:
  # Estimate, Std. Error, t value / z value, Pr(>|t|) / Pr(>|z|)
  names(ct_df) <- names(ct_df) %>%
    gsub("Estimate", "estimate", ., fixed = TRUE) %>%
    gsub("Std. Error", "std_error", ., fixed = TRUE) %>%
    gsub("t value", "t_value", ., fixed = TRUE) %>%
    gsub("z value", "t_value", ., fixed = TRUE) %>%
    gsub("Pr\\(>\\|[tz]\\|\\)", "p_value", .)
  
  ct_df
}

run_one_h <- function(h) {
  data_h <- make_lp_data(panel, h)
  
  if (nrow(data_h) == 0) {
    warning("No usable observations at horizon h = ", h)
    
    return(tibble(
      horizon = h,
      term = NA_character_,
      estimate = NA_real_,
      std_error = NA_real_,
      t_value = NA_real_,
      p_value = NA_real_,
      n_obs = 0L,
      n_countries = 0L
    ))
  }
  
  model <- feols(
    y_h ~ oil_supply_shock_z +
      oil_supply_z_x_exposure_lag1y_z +
      exposure_lag1y_z_x_gpt_z +
      oil_supply_z_x_exposure_lag1y_z_x_gpt_z +
      dln_exr_lag1 + dln_exr_lag2 |
      iso3 + date_fe,
    data = data_h,
    cluster = ~ iso3
  )
  
  ct <- safe_coef_table(model)
  
  required_ct_cols <- c("term", "estimate", "std_error", "t_value", "p_value")
  missing_ct_cols <- setdiff(required_ct_cols, names(ct))
  
  if (length(missing_ct_cols) > 0) {
    print(names(ct))
    stop(
      "Coefficient table is missing expected columns: ",
      paste(missing_ct_cols, collapse = ", ")
    )
  }
  
  ct %>%
    transmute(
      horizon = h,
      term = term,
      estimate = estimate,
      std_error = std_error,
      t_value = t_value,
      p_value = p_value,
      n_obs = as.integer(nobs(model)),
      n_countries = n_distinct(data_h$iso3)
    )
}

results <- map_dfr(horizons, run_one_h)

key_terms <- results %>%
  filter(term %in% c(
    "oil_supply_shock_z",
    "oil_supply_z_x_exposure_lag1y_z",
    "exposure_lag1y_z_x_gpt_z",
    "oil_supply_z_x_exposure_lag1y_z_x_gpt_z"
  ))

check <- map_dfr(horizons, function(h) {
  data_h_unfiltered <- make_lp_data_unfiltered(panel, h)
  data_h <- make_lp_data(panel, h)
  
  tibble(
    horizon = h,
    n_obs_before_filter = nrow(data_h_unfiltered),
    n_obs = nrow(data_h),
    dropped_rows = nrow(data_h_unfiltered) - nrow(data_h),
    n_countries = n_distinct(data_h$iso3),
    first_date = ifelse(
      nrow(data_h) > 0,
      as.character(min(data_h$date)),
      NA_character_
    ),
    last_date = ifelse(
      nrow(data_h) > 0,
      as.character(max(data_h$date)),
      NA_character_
    ),
    missing_y_h_before_filter = sum(is.na(data_h_unfiltered$y_h)),
    missing_oil_supply_shock_z_before_filter =
      sum(is.na(data_h_unfiltered$oil_supply_shock_z)),
    missing_energy_exposure_lag1y_z_before_filter =
      sum(is.na(data_h_unfiltered$energy_exposure_lag1y_z)),
    missing_gpt_z_before_filter =
      sum(is.na(data_h_unfiltered$gpt_z)),
    missing_exposure_lag1y_z_x_gpt_z_before_filter =
      sum(is.na(data_h_unfiltered$exposure_lag1y_z_x_gpt_z)),
    missing_interaction_b1_before_filter =
      sum(is.na(data_h_unfiltered$oil_supply_z_x_exposure_lag1y_z)),
    missing_interaction_b2_before_filter =
      sum(is.na(data_h_unfiltered$oil_supply_z_x_exposure_lag1y_z_x_gpt_z)),
    missing_dln_exr_lag1_before_filter =
      sum(is.na(data_h_unfiltered$dln_exr_lag1)),
    missing_dln_exr_lag2_before_filter =
      sum(is.na(data_h_unfiltered$dln_exr_lag2)),
    note = "exr_vol_36m is a rolling-window dependent variable; horizons h < 36 involve overlapping volatility windows."
  )
})

write_csv(key_terms, outfile)
write_csv(check, outcheck)

message("Saved: ", outfile)
message("Saved: ", outcheck)
message(
  "Note: mechanism LP uses exr_vol_36m_z as dependent variable. ",
  "This is risk/uncertainty-channel evidence, not a formal mediation test."
)
message(
  "Note: exr_vol_36m is a rolling-window outcome; horizons h < 36 ",
  "involve overlapping volatility windows."
)
message("Exchange-rate volatility mechanism LP completed successfully.") 