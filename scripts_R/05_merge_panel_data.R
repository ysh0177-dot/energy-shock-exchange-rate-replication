# ============================================================
# 05_merge_panel_data.R
# 20-country panel + no duplicated lags + auto project root
# Clean final version
# Output: data/model_data/panel_monthly_main_20c.csv
# ============================================================

args <- commandArgs(trailingOnly = FALSE)
script_file <- grep("^--file=", args, value = TRUE)
if (length(script_file) != 1L) stop("Run this script with Rscript.")
script_file <- sub("^--file=", "", script_file)
project_root <- dirname(dirname(normalizePath(script_file, winslash = "/", mustWork = TRUE)))
setwd(project_root)
cat("Project root:", project_root, "\n")

if (file.exists("scripts_R/00_setup.R")) source("scripts_R/00_setup.R")

library(readr)
library(dplyr)
library(tidyr)
library(lubridate)
library(stringr)

pick_file <- function(candidates) {
  existing <- candidates[file.exists(candidates)]
  if (length(existing) == 0) {
    stop("None of these input files exist:\n", paste(candidates, collapse = "\n"))
  }
  if (length(existing) > 1) {
    message("Multiple candidate files found; using: ", existing[1])
  }
  existing[1]
}

fx_file <- pick_file("data/clean_data/exchange_rates_monthly_clean.csv")

oil_file <- pick_file(c(
  "data/clean_data/oil_shocks_monthly.csv",
  "data/clean_data/oil_shocks_clean.csv"
))

gpr_file <- pick_file(c(
  "data/clean_data/gpr_monthly.csv",
  "data/clean_data/gpr_gpt_gpa_monthly.csv",
  "data/clean_data/geopolitical_risk_monthly.csv"
))

exposure_file <- pick_file(c(
  "data/clean_data/energy_exposure_monthly.csv",
  "data/clean_data/energy_exposure_clean.csv",
  "data/clean_data/energy_exposure_annual.csv"
))

out_file <- "data/model_data/panel_monthly_main_20c.csv"

est_start_fixed <- as.Date("2001-01-01")
est_end_fixed   <- as.Date("2023-12-01")

sample20 <- tibble(
  iso3 = c(
    "AUS", "BRA", "CAN", "CHL", "COL",
    "GBR", "IDN", "IND", "JPN", "KAZ",
    "KOR", "MEX", "NOR", "NZL", "PER",
    "PHL", "POL", "THA", "TUR", "ZAF"
  ),
  country = c(
    "Australia", "Brazil", "Canada", "Chile", "Colombia",
    "United Kingdom", "Indonesia", "India", "Japan", "Kazakhstan",
    "South Korea", "Mexico", "Norway", "New Zealand", "Peru",
    "Philippines", "Poland", "Thailand", "Türkiye", "South Africa"
  )
)

to_month_date <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  out <- rep(as.Date(NA), length(x))
  
  for (i in seq_along(x)) {
    xi <- x[i]
    if (is.na(xi) || xi == "") {
      out[i] <- as.Date(NA)
    } else if (grepl("^\\d{4}-\\d{2}-\\d{2}$", xi)) {
      out[i] <- suppressWarnings(as.Date(xi))
    } else if (grepl("^\\d{4}-\\d{2}$", xi)) {
      out[i] <- suppressWarnings(as.Date(paste0(xi, "-01")))
    } else if (grepl("^\\d{4}M\\d{2}$", xi)) {
      out[i] <- suppressWarnings(as.Date(paste0(substr(xi, 1, 4), "-", substr(xi, 6, 7), "-01")))
    } else if (grepl("^\\d{4}-M\\d{2}$", xi)) {
      out[i] <- suppressWarnings(as.Date(paste0(substr(xi, 1, 4), "-", substr(xi, 7, 8), "-01")))
    } else if (grepl("^\\d{4}m\\d{2}$", xi)) {
      out[i] <- suppressWarnings(as.Date(paste0(substr(xi, 1, 4), "-", substr(xi, 6, 7), "-01")))
    } else if (grepl("^\\d{4}$", xi)) {
      out[i] <- suppressWarnings(as.Date(paste0(xi, "-01-01")))
    } else {
      out[i] <- suppressWarnings(lubridate::ymd(xi))
    }
  }
  out
}

standardize_date <- function(df) {
  names(df) <- tolower(names(df))
  
  if (!"date" %in% names(df)) {
    if ("month" %in% names(df)) df <- df %>% rename(date = month)
    else if ("time" %in% names(df)) df <- df %>% rename(date = time)
  }
  
  if (!"date" %in% names(df)) stop("Cannot find date/month/time column.")
  
  df %>%
    mutate(
      date = to_month_date(date),
      year = year(date),
      month = month(date)
    )
}

standardize_iso <- function(df) {
  names(df) <- tolower(names(df))
  
  if ("country_code" %in% names(df) && !"iso3" %in% names(df)) {
    df <- df %>% rename(iso3 = country_code)
  }
  if ("code" %in% names(df) && !"iso3" %in% names(df)) {
    df <- df %>% rename(iso3 = code)
  }
  if (!"iso3" %in% names(df)) stop("Cannot find iso3/country_code/code column.")
  
  df %>% mutate(iso3 = toupper(as.character(iso3)))
}

zscore_by_sample <- function(x, flag) {
  mu <- mean(x[!is.na(flag) & flag == 1L], na.rm = TRUE)
  sigma <- sd(x[!is.na(flag) & flag == 1L], na.rm = TRUE)
  if (is.na(sigma) || sigma == 0) return(rep(NA_real_, length(x)))
  as.numeric((x - mu) / sigma)
}

safe_min_date <- function(x) {
  if (length(x) == 0 || all(is.na(x))) return(as.Date(NA))
  min(x, na.rm = TRUE)
}

safe_max_date <- function(x) {
  if (length(x) == 0 || all(is.na(x))) return(as.Date(NA))
  max(x, na.rm = TRUE)
}

dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("data/model_data", recursive = TRUE, showWarnings = FALSE)

cat("\nInput files:\n")
cat("FX:       ", fx_file, "\n")
cat("Oil:      ", oil_file, "\n")
cat("GPR/GPT:  ", gpr_file, "\n")
cat("Exposure: ", exposure_file, "\n")

fx <- read_csv(fx_file, show_col_types = FALSE) %>%
  standardize_iso() %>%
  standardize_date()

if (!"exr_usd" %in% names(fx)) {
  fx_candidates <- c("value", "exchange_rate", "exr", "xr", "xdc_usd", "xrc_usd")
  fx_col <- fx_candidates[fx_candidates %in% names(fx)][1]
  if (is.na(fx_col)) stop("Cannot find FX value column.")
  fx <- fx %>% rename(exr_usd = all_of(fx_col))
}

fx <- fx %>%
  select(date, iso3, exr_usd) %>%
  filter(iso3 %in% sample20$iso3) %>%
  mutate(exr_usd = as.numeric(exr_usd))

oil <- read_csv(oil_file, show_col_types = FALSE) %>%
  standardize_date()

if (!"oil_supply_shock" %in% names(oil)) {
  oil_candidates <- c("supply_shock", "oil_supply", "oil_supply_shock_bh", "shock_supply")
  oil_col <- oil_candidates[oil_candidates %in% names(oil)][1]
  if (is.na(oil_col)) stop("Cannot find oil supply shock column.")
  oil <- oil %>% rename(oil_supply_shock = all_of(oil_col))
}

oil <- oil %>%
  select(date, oil_supply_shock) %>%
  mutate(oil_supply_shock = as.numeric(oil_supply_shock))

gpr <- read_csv(gpr_file, show_col_types = FALSE) %>%
  standardize_date()

needed_gpr <- c("gpr", "gpt", "gpa")
missing_gpr <- setdiff(needed_gpr, names(gpr))

if (length(missing_gpr) > 0) {
  stop("Missing GPR/GPT/GPA columns: ", paste(missing_gpr, collapse = ", "))
}

gpr <- gpr %>%
  select(date, gpr, gpt, gpa) %>%
  mutate(
    gpr = as.numeric(gpr),
    gpt = as.numeric(gpt),
    gpa = as.numeric(gpa)
  )

exposure <- read_csv(exposure_file, show_col_types = FALSE) %>%
  standardize_iso()

names(exposure) <- tolower(names(exposure))

if (!"net_energy_imports_pct" %in% names(exposure)) {
  exp_candidates <- c(
    "eg_imp_cons_zs",
    "net_energy_imports",
    "net_energy_imports_percent",
    "net_energy_imports_pct_of_energy_use"
  )
  exp_col <- exp_candidates[exp_candidates %in% names(exposure)][1]
  if (is.na(exp_col)) stop("Cannot find net energy imports exposure column.")
  exposure <- exposure %>% rename(net_energy_imports_pct = all_of(exp_col))
}

if ("date" %in% names(exposure) || "month" %in% names(exposure) || "time" %in% names(exposure)) {
  exposure <- exposure %>%
    standardize_date() %>%
    select(date, year, month, iso3, net_energy_imports_pct)
} else {
  if (!"year" %in% names(exposure)) stop("Exposure file needs either date or year column.")
  
  exposure <- exposure %>%
    mutate(year = as.integer(year)) %>%
    select(year, iso3, net_energy_imports_pct) %>%
    rowwise() %>%
    mutate(month = list(1:12)) %>%
    ungroup() %>%
    tidyr::unnest(month) %>%
    mutate(date = as.Date(sprintf("%04d-%02d-01", year, month))) %>%
    select(date, year, month, iso3, net_energy_imports_pct)
}

exposure <- exposure %>%
  filter(iso3 %in% sample20$iso3) %>%
  mutate(
    net_energy_imports_pct = as.numeric(net_energy_imports_pct),
    energy_exposure = -net_energy_imports_pct
  ) %>%
  select(date, iso3, net_energy_imports_pct, energy_exposure)

input_summary <- tibble(
  source = c("fx", "oil", "gpr", "exposure"),
  rows = c(nrow(fx), nrow(oil), nrow(gpr), nrow(exposure)),
  min_date = as.Date(c(
    safe_min_date(fx$date),
    safe_min_date(oil$date),
    safe_min_date(gpr$date),
    safe_min_date(exposure$date)
  )),
  max_date = as.Date(c(
    safe_max_date(fx$date),
    safe_max_date(oil$date),
    safe_max_date(gpr$date),
    safe_max_date(exposure$date)
  ))
)

print(input_summary)
write_csv(input_summary, "results/tables/merge_input_summary.csv")

date_min <- max(
  min(fx$date, na.rm = TRUE),
  min(oil$date, na.rm = TRUE),
  min(gpr$date, na.rm = TRUE),
  min(exposure$date, na.rm = TRUE)
)

date_max <- min(
  max(fx$date, na.rm = TRUE),
  max(oil$date, na.rm = TRUE),
  max(gpr$date, na.rm = TRUE),
  max(exposure$date, na.rm = TRUE)
)

if (is.na(date_min) || is.na(date_max) || date_min > date_max) {
  stop("Invalid overlapping date range across input files. Check results/tables/merge_input_summary.csv.")
}

panel <- expand_grid(
  date = seq.Date(date_min, date_max, by = "month"),
  iso3 = sample20$iso3
) %>%
  left_join(sample20, by = "iso3") %>%
  mutate(
    year = year(date),
    month = month(date)
  ) %>%
  left_join(fx, by = c("date", "iso3")) %>%
  left_join(oil, by = "date") %>%
  left_join(gpr, by = "date") %>%
  left_join(exposure, by = c("date", "iso3"))

panel <- panel %>%
  arrange(iso3, date) %>%
  group_by(iso3) %>%
  mutate(
    ln_exr = if_else(exr_usd > 0, log(exr_usd), NA_real_),
    dln_exr = ln_exr - lag(ln_exr, 1),
    ln_exr_lag1 = lag(ln_exr, 1),
    dln_exr_lag1 = lag(dln_exr, 1),
    dln_exr_lag2 = lag(dln_exr, 2),
    net_energy_imports_pct_lag1y = lag(net_energy_imports_pct, 12),
    energy_exposure_lag1y = lag(energy_exposure, 12)
  ) %>%
  ungroup()

panel <- panel %>%
  mutate(
    model_ready_pre = if_else(
      !is.na(dln_exr) &
        !is.na(dln_exr_lag1) &
        !is.na(dln_exr_lag2) &
        !is.na(oil_supply_shock) &
        !is.na(gpr) &
        !is.na(gpt) &
        !is.na(gpa) &
        !is.na(energy_exposure_lag1y) &
        date >= est_start_fixed &
        date <= est_end_fixed,
      1L,
      0L
    )
  )

ready_by_month <- panel %>%
  group_by(date) %>%
  summarise(
    ready_countries = sum(model_ready_pre == 1L, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(ready_by_month, "results/tables/merge_ready_by_month.csv")

missing_by_country <- panel %>%
  group_by(iso3, country) %>%
  summarise(
    total_months = n(),
    nonmissing_fx = sum(!is.na(exr_usd)),
    nonmissing_oil = sum(!is.na(oil_supply_shock)),
    nonmissing_gpr = sum(!is.na(gpr)),
    nonmissing_gpt = sum(!is.na(gpt)),
    nonmissing_gpa = sum(!is.na(gpa)),
    nonmissing_exposure = sum(!is.na(energy_exposure)),
    nonmissing_exposure_lag1y = sum(!is.na(energy_exposure_lag1y)),
    model_ready_pre_months = sum(model_ready_pre == 1L, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(model_ready_pre_months)

write_csv(missing_by_country, "results/tables/merge_missingness_by_country.csv")

cat("\nReady countries by month summary:\n")
print(summary(ready_by_month$ready_countries))

cat("\nMissingness by country:\n")
print(missing_by_country, n = 25)

est_start <- est_start_fixed
est_end <- est_end_fixed

cat("\nFixed baseline estimation window:\n")
cat("Start:", as.character(est_start), "\n")
cat("End:  ", as.character(est_end), "\n")

panel <- panel %>%
  mutate(
    model_ready_main = if_else(
      model_ready_pre == 1L,
      1L,
      0L
    )
  )

panel <- panel %>%
  mutate(
    oil_supply_shock_z = zscore_by_sample(oil_supply_shock, model_ready_main),
    gpr_z = zscore_by_sample(gpr, model_ready_main),
    gpt_z = zscore_by_sample(gpt, model_ready_main),
    gpa_z = zscore_by_sample(gpa, model_ready_main),
    energy_exposure_z = zscore_by_sample(energy_exposure, model_ready_main),
    energy_exposure_lag1y_z = zscore_by_sample(energy_exposure_lag1y, model_ready_main)
  )

group_assignment <- panel %>%
  filter(model_ready_main == 1L) %>%
  group_by(iso3) %>%
  summarise(
    mean_exposure_lag1y = mean(energy_exposure_lag1y, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    group = if_else(mean_exposure_lag1y >= 0, "exporter", "importer"),
    exporter_dummy = if_else(group == "exporter", 1L, 0L)
  ) %>%
  select(iso3, group, exporter_dummy)

panel <- panel %>%
  select(-any_of(c("group", "exporter_dummy"))) %>%
  left_join(group_assignment, by = "iso3")

panel <- panel %>%
  mutate(
    oil_supply_x_exposure_lag1y =
      oil_supply_shock * energy_exposure_lag1y,
    oil_supply_x_exposure_lag1y_x_gpt =
      oil_supply_shock * energy_exposure_lag1y * gpt,
    oil_supply_z_x_exposure_lag1y_z =
      oil_supply_shock_z * energy_exposure_lag1y_z,
    oil_supply_z_x_exposure_lag1y_z_x_gpt_z =
      oil_supply_shock_z * energy_exposure_lag1y_z * gpt_z,
    oil_supply_x_exporter =
      oil_supply_shock * exporter_dummy,
    oil_supply_x_exporter_x_gpt =
      oil_supply_shock * exporter_dummy * gpt
  )

panel <- panel %>%
  mutate(
    model_ready_main = if_else(
      date >= est_start &
        date <= est_end &
        !is.na(dln_exr) &
        !is.na(dln_exr_lag1) &
        !is.na(dln_exr_lag2) &
        !is.na(oil_supply_shock_z) &
        !is.na(gpt_z) &
        !is.na(energy_exposure_lag1y_z) &
        !is.na(oil_supply_z_x_exposure_lag1y_z) &
        !is.na(oil_supply_z_x_exposure_lag1y_z_x_gpt_z),
      1L,
      0L
    )
  )

ready_by_month_final <- panel %>%
  filter(date >= est_start, date <= est_end) %>%
  group_by(date) %>%
  summarise(
    ready_countries_final = sum(model_ready_main == 1L, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(ready_by_month_final, "results/tables/merge_ready_by_month_final.csv")

cat("\nFinal ready countries by month summary:\n")
print(summary(ready_by_month_final$ready_countries_final))

metadata <- tibble(
  item = c(
    "project_root",
    "fx_file",
    "oil_file",
    "gpr_file",
    "exposure_file",
    "output_file",
    "baseline_sample_definition",
    "exr_definition",
    "exposure_definition",
    "energy_exposure_frequency_note",
    "lagged_exposure_identification_note",
    "standardization_note",
    "estimation_start",
    "estimation_end"
  ),
  value = c(
    ".",
    fx_file,
    oil_file,
    gpr_file,
    exposure_file,
    out_file,
    "Balanced 20-country monthly panel from 2001-01 to 2023-12.",
    "Domestic currency per USD, end-of-period monthly rate (IMF IFS, XDC_USD.EOP_RT.M)",
    "Energy exposure = - net energy imports (% of energy use); annual data expanded monthly and lagged by 12 months",
    "Energy exposure is annual data expanded to monthly frequency; within each calendar year, all monthly values are identical.",
    "energy_exposure_lag1y uses the previous year's exposure value. It has annual, not genuine within-year monthly, variation. With date fixed effects, identification relies on cross-country differences and year-to-year changes in lagged exposure.",
    "Z-scores are computed using model_ready_main == 1 observations only; energy exposure is pooled-standardized, not country-standardized",
    as.character(est_start),
    as.character(est_end)
  )
)

write_csv(metadata, "results/tables/panel_monthly_metadata_20c.csv")

panel <- panel %>%
  select(-any_of("model_ready_pre")) %>%
  select(
    date, year, month,
    country, iso3, group, exporter_dummy,
    exr_usd, ln_exr, dln_exr,
    ln_exr_lag1, dln_exr_lag1, dln_exr_lag2,
    oil_supply_shock, oil_supply_shock_z,
    gpr, gpt, gpa,
    gpr_z, gpt_z, gpa_z,
    net_energy_imports_pct, energy_exposure,
    net_energy_imports_pct_lag1y, energy_exposure_lag1y,
    energy_exposure_z, energy_exposure_lag1y_z,
    oil_supply_x_exposure_lag1y,
    oil_supply_x_exposure_lag1y_x_gpt,
    oil_supply_z_x_exposure_lag1y_z,
    oil_supply_z_x_exposure_lag1y_z_x_gpt_z,
    oil_supply_x_exporter,
    oil_supply_x_exporter_x_gpt,
    model_ready_main
  ) %>%
  arrange(iso3, date)

write_csv(panel, out_file)

cat("\n============================================================\n")
cat("Saved merged panel:\n", out_file, "\n")
cat("Panel shape:", nrow(panel), "rows x", ncol(panel), "columns\n")
cat("Full panel date range:", as.character(min(panel$date)), "to", as.character(max(panel$date)), "\n")
cat("Estimation window:", as.character(est_start), "to", as.character(est_end), "\n")
cat("Countries:", n_distinct(panel$iso3), "\n")
cat("Model-ready rows:", sum(panel$model_ready_main == 1L, na.rm = TRUE), "\n")
cat("Expected balanced rows:", 20L * length(seq.Date(est_start, est_end, by = "month")), "\n")
cat("============================================================\n")

coverage <- panel %>%
  group_by(iso3, country, group) %>%
  summarise(
    first_date = min(date),
    last_date = max(date),
    model_ready_first = safe_min_date(date[model_ready_main == 1L]),
    model_ready_last = safe_max_date(date[model_ready_main == 1L]),
    total_months = n(),
    model_ready_months = sum(model_ready_main == 1L, na.rm = TRUE),
    missing_fx = sum(is.na(exr_usd)),
    missing_exposure_lag1y = sum(is.na(energy_exposure_lag1y)),
    mean_exposure_lag1y = mean(energy_exposure_lag1y[model_ready_main == 1L], na.rm = TRUE),
    .groups = "drop"
  )

print(coverage)
write_csv(coverage, "results/tables/panel_monthly_coverage_check_20c.csv")