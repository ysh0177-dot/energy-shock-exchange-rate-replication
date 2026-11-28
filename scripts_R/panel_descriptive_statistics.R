# ============================================================
# panel_descriptive_statistics.R
# Descriptive statistics for 20-country Energy Economics panel
# ============================================================

args <- commandArgs(trailingOnly = FALSE)
file_args <- grep("^--file=", args, value = TRUE)

if (length(file_args) != 1L) {
  stop("Run this script with Rscript.", call. = FALSE)
}

launch_script <- normalizePath(
  sub("^--file=", "", file_args),
  winslash = "/",
  mustWork = TRUE
)
script_dir <- dirname(launch_script)
if (!identical(basename(script_dir), "scripts_R")) {
  stop("Launch the producer from the package scripts_R directory.", call. = FALSE)
}

ROOT <- dirname(script_dir)
SCRIPT_REL <- "scripts_R/panel_descriptive_statistics.R"
SCRIPT_PATH <- normalizePath(
  file.path(ROOT, SCRIPT_REL),
  winslash = "/",
  mustWork = TRUE
)
if (!identical(launch_script, SCRIPT_PATH)) {
  stop("Launch file does not match the canonical producer path.", call. = FALSE)
}

setwd(ROOT)

source("scripts_R/00_setup.R")

library(readr)
library(dplyr)
library(tidyr)
library(lubridate)
library(stringr)
library(purrr)
library(tibble)

# ============================================================
# Paths
# ============================================================

infile <- "data/model_data/panel_monthly_main_20c.csv"

out_dir_tables <- "results/tables"
out_dir_figures <- "results/figures"

dir.create(out_dir_tables, recursive = TRUE, showWarnings = FALSE)
dir.create(out_dir_figures, recursive = TRUE, showWarnings = FALSE)

out_sample_summary      <- file.path(out_dir_tables, "descriptive_20c_sample_summary.csv")
out_country_summary     <- file.path(out_dir_tables, "descriptive_20c_country_summary.csv")
out_group_summary       <- file.path(out_dir_tables, "descriptive_20c_group_summary.csv")
out_variable_summary    <- file.path(out_dir_tables, "descriptive_20c_variable_summary.csv")
out_correlation_matrix  <- file.path(out_dir_tables, "descriptive_20c_correlation_matrix.csv")
out_exposure_ranking    <- file.path(out_dir_tables, "descriptive_20c_energy_exposure_ranking.csv")
out_missing_summary     <- file.path(out_dir_tables, "descriptive_20c_missing_summary.csv")
out_metadata            <- file.path(out_dir_tables, "descriptive_20c_metadata.csv")

# ============================================================
# Read data
# ============================================================

panel <- read_csv(infile, show_col_types = FALSE) %>%
  mutate(
    date = as.Date(date),
    year = as.integer(year),
    month = as.integer(month),
    country = as.character(country),
    iso3 = as.character(iso3),
    group = as.character(group),
    exporter_dummy = as.integer(exporter_dummy)
  )

# ============================================================
# Variable lists
# ============================================================

vars_desc <- c(
  "exr_usd",
  "ln_exr",
  "dln_exr",
  "oil_supply_shock",
  "oil_supply_shock_z",
  "gpr",
  "gpt",
  "gpa",
  "gpr_z",
  "gpt_z",
  "gpa_z",
  "energy_exposure",
  "energy_exposure_lag1y",
  "energy_exposure_z",
  "energy_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z",
  "oil_supply_z_x_exposure_lag1y_z_x_gpt_z"
)

vars_corr <- c(
  "dln_exr",
  "oil_supply_shock_z",
  "gpr_z",
  "gpt_z",
  "gpa_z",
  "energy_exposure_lag1y_z"
)

required_cols <- unique(c(
  "date", "year", "month", "country", "iso3", "group", "exporter_dummy",
  "model_ready_main",
  vars_desc,
  vars_corr
))

missing_required <- setdiff(required_cols, names(panel))

if (length(missing_required) > 0) {
  stop(
    "Missing required columns in panel_monthly_main_20c.csv: ",
    paste(missing_required, collapse = ", ")
  )
}

# ============================================================
# Main estimation sample
# ============================================================

main_sample <- panel %>%
  filter(model_ready_main == 1)

# ============================================================
# 1. Sample summary
# ============================================================

sample_summary <- tibble(
  input_file = infile,
  full_sample_start = min(panel$date, na.rm = TRUE),
  full_sample_end = max(panel$date, na.rm = TRUE),
  main_sample_start = min(main_sample$date, na.rm = TRUE),
  main_sample_end = max(main_sample$date, na.rm = TRUE),
  n_rows_full = nrow(panel),
  n_rows_main = nrow(main_sample),
  n_countries_full = n_distinct(panel$iso3),
  n_countries_main = n_distinct(main_sample$iso3),
  n_exporters_main = n_distinct(main_sample$iso3[
    main_sample$exporter_dummy == 1 & !is.na(main_sample$exporter_dummy)
  ]),
  n_importers_main = n_distinct(main_sample$iso3[
    main_sample$exporter_dummy == 0 & !is.na(main_sample$exporter_dummy)
  ]),
  n_months_main = n_distinct(main_sample$date),
  expected_balanced_rows_main = n_distinct(main_sample$iso3) * n_distinct(main_sample$date),
  is_balanced_main = nrow(main_sample) ==
    n_distinct(main_sample$iso3) * n_distinct(main_sample$date)
)

write_csv(sample_summary, out_sample_summary)

# ============================================================
# 2. Country-level coverage summary
# ============================================================

country_summary <- panel %>%
  group_by(iso3, country, group, exporter_dummy) %>%
  summarise(
    first_date_full = min(date, na.rm = TRUE),
    last_date_full = max(date, na.rm = TRUE),
    n_months_full = n(),
    n_ready_main = sum(model_ready_main == 1, na.rm = TRUE),
    first_ready = ifelse(
      any(model_ready_main == 1),
      as.character(min(date[model_ready_main == 1], na.rm = TRUE)),
      NA_character_
    ),
    last_ready = ifelse(
      any(model_ready_main == 1),
      as.character(max(date[model_ready_main == 1], na.rm = TRUE)),
      NA_character_
    ),
    missing_exr = sum(is.na(exr_usd)),
    missing_dln_exr = sum(is.na(dln_exr)),
    missing_oil_supply = sum(is.na(oil_supply_shock)),
    missing_gpt = sum(is.na(gpt)),
    missing_energy_exposure = sum(is.na(energy_exposure)),
    missing_energy_exposure_lag1y = sum(is.na(energy_exposure_lag1y)),
    .groups = "drop"
  ) %>%
  arrange(group, iso3)

write_csv(country_summary, out_country_summary)

# ============================================================
# 3. Group-level summary
# ============================================================

group_summary <- main_sample %>%
  group_by(group) %>%
  summarise(
    n_countries = n_distinct(iso3),
    n_rows = n(),
    first_date = min(date, na.rm = TRUE),
    last_date = max(date, na.rm = TRUE),
    mean_dln_exr = mean(dln_exr, na.rm = TRUE),
    sd_dln_exr = sd(dln_exr, na.rm = TRUE),
    mean_energy_exposure_lag1y = mean(energy_exposure_lag1y, na.rm = TRUE),
    sd_energy_exposure_lag1y = sd(energy_exposure_lag1y, na.rm = TRUE),
    mean_energy_exposure_lag1y_z = mean(energy_exposure_lag1y_z, na.rm = TRUE),
    sd_energy_exposure_lag1y_z = sd(energy_exposure_lag1y_z, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(group)

write_csv(group_summary, out_group_summary)

# ============================================================
# 4. Variable descriptive statistics
# ============================================================

make_desc <- function(x) {
  if (all(is.na(x))) {
    return(tibble(
      n = 0L,
      missing = length(x),
      mean = NA_real_,
      sd = NA_real_,
      min = NA_real_,
      p25 = NA_real_,
      median = NA_real_,
      p75 = NA_real_,
      max = NA_real_
    ))
  }
  
  tibble(
    n = sum(!is.na(x)),
    missing = sum(is.na(x)),
    mean = mean(x, na.rm = TRUE),
    sd = sd(x, na.rm = TRUE),
    min = min(x, na.rm = TRUE),
    p25 = quantile(x, 0.25, na.rm = TRUE, names = FALSE),
    median = median(x, na.rm = TRUE),
    p75 = quantile(x, 0.75, na.rm = TRUE, names = FALSE),
    max = max(x, na.rm = TRUE)
  )
}

variable_summary <- map(
  vars_desc,
  ~ make_desc(main_sample[[.x]]) %>% mutate(variable = .x)
) %>%
  list_rbind() %>%
  select(variable, everything())

write_csv(variable_summary, out_variable_summary)

# ============================================================
# 5. Correlation matrix
# Note: interaction terms are excluded to avoid mechanically induced
# correlations with their component variables.
# ============================================================

corr_matrix <- main_sample %>%
  select(all_of(vars_corr)) %>%
  cor(use = "pairwise.complete.obs") %>%
  as.data.frame() %>%
  rownames_to_column("variable")

write_csv(corr_matrix, out_correlation_matrix)

# ============================================================
# 6. Energy exposure ranking
# ============================================================

exposure_ranking <- main_sample %>%
  group_by(iso3, country, group, exporter_dummy) %>%
  summarise(
    mean_energy_exposure = mean(energy_exposure, na.rm = TRUE),
    mean_energy_exposure_lag1y = mean(energy_exposure_lag1y, na.rm = TRUE),
    mean_energy_exposure_lag1y_z = mean(energy_exposure_lag1y_z, na.rm = TRUE),
    min_energy_exposure_lag1y = min(energy_exposure_lag1y, na.rm = TRUE),
    max_energy_exposure_lag1y = max(energy_exposure_lag1y, na.rm = TRUE),
    sd_energy_exposure_lag1y = sd(energy_exposure_lag1y, na.rm = TRUE),
    n_obs = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_energy_exposure_lag1y))

write_csv(exposure_ranking, out_exposure_ranking)

# ============================================================
# 7. Missing-value summary
# ============================================================

missing_summary <- panel %>%
  summarise(
    across(
      all_of(required_cols),
      ~ sum(is.na(.x)),
      .names = "missing_{.col}"
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "n_missing"
  ) %>%
  mutate(
    variable = str_remove(variable, "^missing_"),
    n_total = nrow(panel),
    missing_share = n_missing / n_total
  ) %>%
  arrange(desc(n_missing), variable)

write_csv(missing_summary, out_missing_summary)

# ============================================================
# 8. Metadata / notes
# ============================================================

metadata <- tibble(
  item = c(
    "project",
    "script",
    "input_file",
    "main_sample_definition",
    "country_sample",
    "correlation_matrix_note",
    "model_a_note",
    "model_b_note",
    "energy_exposure_note",
    "energy_exposure_lag_note",
    "inference_note",
    "output_files"
  ),
  value = c(
    "Energy Economics 20-country panel: oil-market shocks, geopolitical threats, and exchange-rate divergence",
    "panel_descriptive_statistics.R",
    infile,
    "Rows with model_ready_main == 1 are used as the main estimation/descriptive sample.",
    "Broader 20-country cross-country sample. The former 10-country clean baseline is retained only as robustness/comparison if needed.",
    "The correlation matrix excludes constructed interaction terms to avoid mechanically induced correlations with their component variables.",
    "Model A should not include full date fixed effects because global oil shocks and geopolitical threat indices vary only over time.",
    "Model B can include country fixed effects and date fixed effects; interpretation should focus on oil shock × lagged exposure and oil shock × lagged exposure × GPT interactions.",
    "energy_exposure is based on annual energy exposure data expanded to the monthly panel. It is not an originally monthly exposure measure.",
    "energy_exposure_lag1y is the one-year lag of annual energy exposure after monthly expansion. Within a given year, monthly values are constant; identifying variation mainly comes from cross-country differences and annual changes.",
    "Because the panel has a moderate number of country clusters, later LP inference should report cluster-robust results together with wild cluster bootstrap and/or Driscoll-Kraay robustness.",
    paste(
      basename(out_sample_summary),
      basename(out_country_summary),
      basename(out_group_summary),
      basename(out_variable_summary),
      basename(out_correlation_matrix),
      basename(out_exposure_ranking),
      basename(out_missing_summary),
      sep = "; "
    )
  )
)

write_csv(metadata, out_metadata)

# ============================================================
# Console report
# ============================================================

cat("\n============================================================\n")
cat("06 descriptive statistics for 20-country panel completed.\n")
cat("Input file: ", infile, "\n", sep = "")
cat("Full sample: ", as.character(min(panel$date, na.rm = TRUE)),
    " to ", as.character(max(panel$date, na.rm = TRUE)), "\n", sep = "")
cat("Main sample: ", as.character(min(main_sample$date, na.rm = TRUE)),
    " to ", as.character(max(main_sample$date, na.rm = TRUE)), "\n", sep = "")
cat("Countries in main sample: ", n_distinct(main_sample$iso3), "\n", sep = "")
cat("Rows in main sample: ", nrow(main_sample), "\n", sep = "")
cat("Balanced main sample: ", sample_summary$is_balanced_main, "\n", sep = "")

if (!isTRUE(sample_summary$is_balanced_main)) {
  message("Note: main sample is unbalanced.")
}

cat("Outputs saved to: results/tables\n")
cat("============================================================\n")