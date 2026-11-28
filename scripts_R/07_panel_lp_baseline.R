# ============================================================
# 07_panel_lp_model_a.R
# Panel Local Projections: Model A average IRFs
# Project: Energy Economics
# Input: data/model_data/panel_monthly_main_20c.csv
# ============================================================

args <- commandArgs(trailingOnly = FALSE)
script_file <- grep("^--file=", args, value = TRUE)

if (length(script_file) != 1L) {
  stop("Run this script with Rscript.")
}

script_file <- sub("^--file=", "", script_file)

project_root <- dirname(dirname(normalizePath(
  script_file,
  winslash = "/",
  mustWork = TRUE
)))

setwd(project_root)
source("scripts_R/00_setup.R")

library(readr)
library(dplyr)
library(tidyr)
library(lubridate)
library(tibble)
library(fixest)

# =========================
# Paths
# =========================

in_panel <- "data/model_data/panel_monthly_main_20c.csv"

out_irf_key <- "results/tables/panel_lp_model_a_20c_irf_key_terms.csv"
out_coef_all <- "results/tables/panel_lp_model_a_20c_all_coefficients.csv"
out_model_check <- "results/tables/panel_lp_model_a_20c_check_summary.csv"
out_horizon_sample <- "results/tables/panel_lp_model_a_20c_horizon_sample.csv"

dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)

# =========================
# Settings
# =========================

horizons <- 0:12

# =========================
# Helper functions
# =========================

safe_min_date <- function(x) {
  if (length(x) == 0 || all(is.na(x))) return(as.Date(NA))
  min(x, na.rm = TRUE)
}

safe_max_date <- function(x) {
  if (length(x) == 0 || all(is.na(x))) return(as.Date(NA))
  max(x, na.rm = TRUE)
}

safe_nobs <- function(model, data_used) {
  n_obs <- tryCatch(
    stats::nobs(model),
    error = function(e) NA_integer_
  )
  
  if (length(n_obs) == 0 || is.null(n_obs) || is.na(n_obs)) {
    n_obs <- tryCatch(
      model[["nobs"]],
      error = function(e) NA_integer_
    )
  }
  
  if (length(n_obs) == 0 || is.null(n_obs) || is.na(n_obs)) {
    n_obs <- nrow(data_used)
  }
  
  as.integer(n_obs[1])
}

make_lp_data <- function(panel_data, h) {
  panel_data %>%
    arrange(iso3, date) %>%
    group_by(iso3) %>%
    mutate(
      ln_exr_lead_h = lead(ln_exr, h),
      lp_response = ln_exr_lead_h - ln_exr_lag1
    ) %>%
    ungroup() %>%
    filter(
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

get_coef_table <- function(model, model_name, horizon, data_used) {
  ct <- as.data.frame(coeftable(model))
  ct$term <- rownames(ct)
  rownames(ct) <- NULL
  
  p_col <- grep("^Pr", names(ct), value = TRUE)
  
  if (length(p_col) == 0) {
    ct$p_value <- NA_real_
  } else {
    ct$p_value <- ct[[p_col[1]]]
  }
  
  ci <- tryCatch(
    confint(model, level = 0.95),
    error = function(e) NULL
  )
  
  if (!is.null(ci)) {
    ci_df <- as.data.frame(ci)
    ci_df$term <- rownames(ci)
    rownames(ci_df) <- NULL
    names(ci_df)[1:2] <- c("conf_low_95", "conf_high_95")
    
    ct <- ct %>%
      left_join(
        ci_df %>%
          select(term, conf_low_95, conf_high_95),
        by = "term"
      )
  } else {
    warning(
      "confint() failed for ",
      model_name,
      " at horizon ",
      horizon,
      ". Falling back to normal approximation."
    )
    
    if (!"Std. Error" %in% names(ct)) {
      stop(
        "Unexpected coeftable column names: ",
        paste(names(ct), collapse = ", ")
      )
    }
    
    ct <- ct %>%
      mutate(
        conf_low_95 = Estimate - 1.96 * `Std. Error`,
        conf_high_95 = Estimate + 1.96 * `Std. Error`
      )
  }
  
  model_nobs <- safe_nobs(model, data_used)
  
  ct %>%
    transmute(
      model = model_name,
      horizon = horizon,
      term = term,
      estimate = Estimate,
      std_error = `Std. Error`,
      conf_low_95 = conf_low_95,
      conf_high_95 = conf_high_95,
      p_value = p_value,
      n_obs = model_nobs,
      n_countries = n_distinct(data_used$iso3),
      first_date = safe_min_date(data_used$date),
      last_date = safe_max_date(data_used$date)
    )
}

extract_key_terms <- function(coef_table, key_terms) {
  coef_table %>%
    filter(term %in% key_terms)
}

run_lp_one_horizon <- function(panel_data, h) {
  lp_data <- make_lp_data(panel_data, h)
  
  if (nrow(lp_data) == 0) {
    warning("No usable LP observations for horizon h = ", h, ". This horizon is skipped.")
    return(NULL)
  }
  
  model_a1 <- feols(
    lp_response ~ oil_supply_shock_z +
      gpt_z +
      energy_exposure_lag1y_z +
      dln_exr_lag1 +
      dln_exr_lag2 |
      iso3,
    data = lp_data,
    vcov = ~ iso3
  )
  
  coef_a1 <- get_coef_table(
    model = model_a1,
    model_name = "Model_A1_average_oil_supply_shock_20c",
    horizon = h,
    data_used = lp_data
  )
  
  key_a1 <- extract_key_terms(
    coef_a1,
    key_terms = c("oil_supply_shock_z")
  )
  
  model_a2 <- feols(
    lp_response ~ oil_supply_shock_z * gpt_z +
      energy_exposure_lag1y_z +
      dln_exr_lag1 +
      dln_exr_lag2 |
      iso3,
    data = lp_data,
    vcov = ~ iso3
  )
  
  coef_a2 <- get_coef_table(
    model = model_a2,
    model_name = "Model_A2_oil_supply_shock_x_GPT_20c",
    horizon = h,
    data_used = lp_data
  )
  
  key_a2 <- extract_key_terms(
    coef_a2,
    key_terms = c(
      "oil_supply_shock_z",
      "gpt_z",
      "oil_supply_shock_z:gpt_z"
    )
  )
  
  nobs_a1 <- safe_nobs(model_a1, lp_data)
  nobs_a2 <- safe_nobs(model_a2, lp_data)
  
  if (!identical(nobs_a1, nobs_a2)) {
    warning(
      "Model A1 and A2 use different nobs at horizon ",
      h,
      ": A1 = ", nobs_a1,
      ", A2 = ", nobs_a2
    )
  }
  
  list(
    all_coefficients = bind_rows(coef_a1, coef_a2),
    key_terms = bind_rows(key_a1, key_a2),
    sample_check = tibble(
      horizon = h,
      n_obs_lp_data = nrow(lp_data),
      n_obs_model_a1 = nobs_a1,
      n_obs_model_a2 = nobs_a2,
      n_countries = n_distinct(lp_data$iso3),
      first_date = safe_min_date(lp_data$date),
      last_date = safe_max_date(lp_data$date),
      min_lp_response = min(lp_data$lp_response, na.rm = TRUE),
      max_lp_response = max(lp_data$lp_response, na.rm = TRUE)
    )
  )
}

# =========================
# Read panel data
# =========================

if (!file.exists(in_panel)) {
  stop("Required input file not found: ", in_panel)
}

cat("Using panel file: ", in_panel, "\n", sep = "")

panel_raw <- read_csv(in_panel, show_col_types = FALSE)

required_cols <- c(
  "date", "iso3", "group",
  "ln_exr", "ln_exr_lag1", "dln_exr_lag1", "dln_exr_lag2",
  "oil_supply_shock_z", "gpt_z", "energy_exposure_lag1y_z",
  "model_ready_main"
)

missing_cols <- setdiff(required_cols, names(panel_raw))

if (length(missing_cols) > 0) {
  stop("Missing required columns in ", in_panel, ": ", paste(missing_cols, collapse = ", "))
}

panel <- panel_raw %>%
  mutate(
    date = as.Date(date),
    model_ready_main = as.integer(model_ready_main)
  )

main_sample <- panel %>%
  filter(model_ready_main == 1L)

if (nrow(main_sample) == 0) {
  stop("No rows with model_ready_main == 1.")
}

is_balanced_main <- nrow(main_sample) ==
  n_distinct(main_sample$iso3) * n_distinct(main_sample$date)

if (!isTRUE(is_balanced_main)) {
  warning("Main sample is not balanced. Check 05/06 outputs before interpreting Model A.")
}

# =========================
# Run LP models across horizons
# =========================

lp_results_raw <- lapply(horizons, function(h) {
  run_lp_one_horizon(panel, h)
})

lp_results <- Filter(Negate(is.null), lp_results_raw)

if (length(lp_results) == 0) {
  stop("No LP models were estimated. Check the panel data and horizon settings.")
}

all_coefficients <- bind_rows(lapply(lp_results, `[[`, "all_coefficients"))

irf_key_terms <- bind_rows(lapply(lp_results, `[[`, "key_terms")) %>%
  arrange(model, term, horizon)

horizon_sample <- bind_rows(lapply(lp_results, `[[`, "sample_check")) %>%
  arrange(horizon)

# =========================
# Overall check summary
# =========================

model_check_summary <- tibble(
  input_file = basename(in_panel),
  model_family = "Panel Local Projections: Model A, 20-country balanced sample",
  dependent_variable = "lp_response = ln_exr_{i,t+h} - ln_exr_{i,t-1}",
  exchange_rate_definition = "Domestic currency per USD; positive response means local-currency depreciation",
  fixed_effects = "Country fixed effects only; no full date fixed effects",
  baseline_vcov = "Country-clustered standard errors by iso3",
  confidence_interval = "95 percent confidence intervals from fixest::confint(); normal approximation used only if confint() fails",
  horizons_requested = paste0(min(horizons), " to ", max(horizons)),
  horizons_estimated = paste(horizon_sample$horizon, collapse = ", "),
  n_horizons_estimated = nrow(horizon_sample),
  main_sample_start = min(main_sample$date, na.rm = TRUE),
  main_sample_end = max(main_sample$date, na.rm = TRUE),
  n_main_sample_rows = nrow(main_sample),
  n_countries = n_distinct(main_sample$iso3),
  n_exporters = n_distinct(main_sample$iso3[main_sample$group %in% "exporter"]),
  n_importers = n_distinct(main_sample$iso3[main_sample$group %in% "importer"]),
  is_balanced_main = is_balanced_main,
  expected_balanced_rows = n_distinct(main_sample$iso3) * n_distinct(main_sample$date),
  note = "Model A estimates average oil-supply-shock IRFs without full date fixed effects. Z-scores were computed using model_ready_main == 1 observations in 05_merge_panel_data.R. Horizon-specific estimation samples are reported in panel_lp_model_a_20c_horizon_sample.csv."
)

# =========================
# Save outputs
# =========================

write_csv(irf_key_terms, out_irf_key)
write_csv(all_coefficients, out_coef_all)
write_csv(model_check_summary, out_model_check)
write_csv(horizon_sample, out_horizon_sample)

cat("\n===== Panel LP Model A completed =====\n")
cat("Input panel: ", in_panel, "\n", sep = "")
cat("IRF key terms: ", out_irf_key, "\n")
cat("All coefficients: ", out_coef_all, "\n")
cat("Model check summary: ", out_model_check, "\n")
cat("Horizon sample check: ", out_horizon_sample, "\n\n")

print(model_check_summary)
print(horizon_sample)
print(irf_key_terms)