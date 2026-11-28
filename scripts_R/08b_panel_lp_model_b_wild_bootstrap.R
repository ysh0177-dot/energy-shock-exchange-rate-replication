# ============================================================
# 08b_panel_lp_model_b_wild_bootstrap.R
# Wild cluster bootstrap for Model B, 20-country sample
# Project: Energy Economics
# ============================================================

# ============================================================
# Locate project root and load setup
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
library(lubridate)
library(tibble)
library(fixest)
library(fwildclusterboot)

# =========================
# Paths
# =========================
in_panel <- "data/model_data/panel_monthly_main.csv"

out_wild <- "results/tables/panel_lp_model_b_20c_wild_bootstrap.csv"

dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)

# =========================
# Settings
# =========================
horizons <- 0:12

# B_boot = 9999 for final submission.
# Set to 999 for faster debugging runs.
B_boot <- 9999

set.seed(20260501)

# =========================
# Read panel data
# =========================
if (!file.exists(in_panel)) {
  stop("Required input file not found: ", in_panel)
}

panel <- read_csv(in_panel, show_col_types = FALSE) %>%
  mutate(
    date = as.Date(date),
    iso3 = as.factor(iso3),
    date_fe = year(date) * 100L + month(date)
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

missing_required_vars <- setdiff(required_vars, names(panel))

if (length(missing_required_vars) > 0) {
  stop(
    "The following required variables are missing from panel_monthly_main.csv: ",
    paste(missing_required_vars, collapse = ", "),
    ". Please rerun 05_merge_panel_data.R."
  )
}

main_sample <- panel %>%
  filter(model_ready_main == 1) %>%
  arrange(iso3, date)

if (nrow(main_sample) == 0) {
  stop("No rows with model_ready_main == 1.")
}

# =========================
# Create LP data
# Same dependent variable as 08_panel_lp_heterogeneity.R:
# lp_response = ln_exr_{i,t+h} - ln_exr_{i,t-1}
# =========================
make_lp_data <- function(main_sample_data, h) {
  
  main_sample_data %>%
    arrange(iso3, date) %>%
    group_by(iso3) %>%
    mutate(
      ln_exr_lead_h = lead(ln_exr, h),
      lp_response = ln_exr_lead_h - ln_exr_lag1
    ) %>%
    ungroup() %>%
    mutate(
      exposure_lag1y_z_x_gpt_z =
        energy_exposure_lag1y_z * gpt_z
    ) %>%
    filter(
      !is.na(lp_response),
      !is.na(oil_supply_shock_z),
      !is.na(gpt_z),
      !is.na(energy_exposure_lag1y_z),
      !is.na(oil_supply_z_x_exposure_lag1y_z),
      !is.na(exposure_lag1y_z_x_gpt_z),
      !is.na(oil_supply_z_x_exposure_lag1y_z_x_gpt_z),
      !is.na(dln_exr_lag1),
      !is.na(dln_exr_lag2)
    )
}

# =========================
# Safe p-value extraction
# =========================
extract_boot_p <- function(boot_obj) {
  
  if ("p_val" %in% names(boot_obj)) {
    return(as.numeric(boot_obj$p_val[1]))
  }
  
  if ("p.value" %in% names(boot_obj)) {
    return(as.numeric(boot_obj$p.value[1]))
  }
  
  if ("p_val" %in% names(attributes(boot_obj))) {
    return(as.numeric(attributes(boot_obj)$p_val[1]))
  }
  
  warning("Could not extract bootstrap p-value from boottest object.")
  return(NA_real_)
}

# =========================
# Function: run wild bootstrap
# =========================
run_wild <- function(lp_data, h, model_name, term_name, formula_obj) {
  
  if (nrow(lp_data) == 0) {
    warning("No usable LP observations for horizon h = ", h, ".")
    
    return(
      tibble(
        model = model_name,
        horizon = h,
        term = term_name,
        estimate = NA_real_,
        country_cluster_se = NA_real_,
        country_cluster_p = NA_real_,
        wild_bootstrap_p = NA_real_,
        n_obs = 0L,
        n_countries = 0L,
        n_months = 0L,
        B = B_boot
      )
    )
  }
  
  mod <- feols(
    formula_obj,
    data = lp_data,
    cluster = ~ iso3
  )
  
  boot <- tryCatch(
    boottest(
      mod,
      clustid = "iso3",
      param = term_name,
      B = B_boot,
      type = "rademacher"
    ),
    error = function(e) {
      warning(
        "boottest failed for ",
        model_name,
        ", h = ",
        h,
        ", term = ",
        term_name,
        ": ",
        conditionMessage(e)
      )
      NULL
    }
  )
  
  boot_p <- if (is.null(boot)) {
    NA_real_
  } else {
    extract_boot_p(boot)
  }
  
  tibble(
    model = model_name,
    horizon = h,
    term = term_name,
    estimate = as.numeric(coef(mod)[term_name]),
    country_cluster_se = as.numeric(se(mod)[term_name]),
    country_cluster_p = as.numeric(pvalue(mod)[term_name]),
    wild_bootstrap_p = boot_p,
    n_obs = as.integer(nobs(mod)),
    n_countries = as.integer(n_distinct(lp_data$iso3)),
    n_months = as.integer(n_distinct(lp_data$date_fe)),
    B = B_boot
  )
}

# =========================
# Run across horizons
# =========================
results <- lapply(horizons, function(h) {
  
  lp_data <- make_lp_data(main_sample, h)
  
  # -------------------------
  # Model B1:
  # oil supply shock x lagged energy exposure
  # -------------------------
  fml_b1 <- as.formula(
    paste0(
      "lp_response ~ ",
      "oil_supply_z_x_exposure_lag1y_z + ",
      "energy_exposure_lag1y_z + ",
      "dln_exr_lag1 + dln_exr_lag2 | ",
      "iso3 + date_fe"
    )
  )
  
  res_b1 <- run_wild(
    lp_data = lp_data,
    h = h,
    model_name = "Model_B1_oil_supply_x_energy_exposure",
    term_name = "oil_supply_z_x_exposure_lag1y_z",
    formula_obj = fml_b1
  )
  
  # -------------------------
  # Model B2:
  # oil supply shock x lagged energy exposure x GPT
  # Only the triple interaction is retained as the key B2 term.
  # res_b2_double (oil_supply_z_x_exposure_lag1y_z within the B2 specification)
  # is not saved here. Add it back only if reviewers request bootstrap p-values
  # for the lower-order interaction term within Model B2.
  # -------------------------
  fml_b2 <- as.formula(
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
  
  res_b2_triple <- run_wild(
    lp_data = lp_data,
    h = h,
    model_name = "Model_B2_oil_supply_x_energy_exposure_x_GPT",
    term_name = "oil_supply_z_x_exposure_lag1y_z_x_gpt_z",
    formula_obj = fml_b2
  )
  
  bind_rows(res_b1, res_b2_triple)
})

# =========================
# Save results
# =========================
wild_results <- bind_rows(results) %>%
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
  arrange(model, term, horizon)

write_csv(wild_results, out_wild)

cat("\n============================================================\n")
cat("Wild cluster bootstrap for 20-country Model B completed.\n")
cat("Output saved to:\n")
cat(out_wild, "\n")
cat("Bootstrap replications B =", B_boot, "\n")
cat("============================================================\n\n")

print(wild_results)