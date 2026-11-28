# ============================================================
# 04_clean_energy_exposure.R
# Clean World Bank energy exposure data for 20-country candidate sample
# Output:
#   data/clean_data/energy_exposure_monthly.csv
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
library(stringr)
library(zoo)
library(tibble)

infile <- "data/raw_data/world_bank_net_energy_imports_raw.csv"
outfile <- "data/clean_data/energy_exposure_monthly.csv"

dir.create("data/clean_data", recursive = TRUE, showWarnings = FALSE)

target_countries <- tribble(
  ~iso3, ~country,          ~group,
  "AUS", "Australia",       "exporter",
  "BRA", "Brazil",          "exporter",
  "CAN", "Canada",          "exporter",
  "CHL", "Chile",           "exporter",
  "COL", "Colombia",        "exporter",
  "GBR", "United Kingdom",  "exporter",
  "IDN", "Indonesia",       "exporter",
  "KAZ", "Kazakhstan",      "exporter",
  "MEX", "Mexico",          "exporter",
  "NOR", "Norway",          "exporter",
  "IND", "India",           "importer",
  "JPN", "Japan",           "importer",
  "KOR", "South Korea",     "importer",
  "NZL", "New Zealand",     "importer",
  "PER", "Peru",            "importer",
  "PHL", "Philippines",     "importer",
  "POL", "Poland",          "importer",
  "THA", "Thailand",        "importer",
  "TUR", "Türkiye",         "importer",
  "ZAF", "South Africa",    "importer"
)

raw <- read_csv(infile, skip = 4, show_col_types = FALSE)

names(raw) <- names(raw) |>
  str_replace_all("\\s+", "_") |>
  str_replace_all("\\.", "_")

cat("Raw column names:\n")
print(names(raw)[1:min(10, length(names(raw)))])

iso_col <- names(raw)[
  str_detect(tolower(names(raw)), "country_code|countrycode|iso3|code")
][1]

if (is.na(iso_col)) {
  stop(
    "Cannot find country code column. Current columns are: ",
    paste(names(raw), collapse = ", ")
  )
}

year_cols <- names(raw)[str_detect(names(raw), "^X?\\d{4}$")]

if (length(year_cols) == 0) {
  stop("Cannot find year columns such as 2000, 2001, ...")
}

annual <- raw %>%
  rename(iso3 = all_of(iso_col)) %>%
  mutate(iso3 = as.character(iso3)) %>%
  filter(iso3 %in% target_countries$iso3) %>%
  select(iso3, all_of(year_cols)) %>%
  pivot_longer(
    cols = all_of(year_cols),
    names_to = "year",
    values_to = "net_energy_imports_pct"
  ) %>%
  mutate(
    year = as.integer(str_remove(year, "^X")),
    net_energy_imports_pct = as.numeric(net_energy_imports_pct),
    energy_exposure = -net_energy_imports_pct
  ) %>%
  arrange(iso3, year)

monthly_grid <- expand.grid(
  iso3 = target_countries$iso3,
  date = seq.Date(
    from = as.Date("2000-01-01"),
    to   = as.Date("2025-12-01"),
    by   = "month"
  ),
  stringsAsFactors = FALSE
) %>%
  as_tibble() %>%
  mutate(
    iso3 = as.character(iso3),
    year = year(date),
    month = month(date)
  ) %>%
  left_join(target_countries, by = "iso3")

monthly <- monthly_grid %>%
  left_join(annual, by = c("iso3", "year")) %>%
  group_by(iso3) %>%
  arrange(date, .by_group = TRUE) %>%
  mutate(
    net_energy_imports_pct = na.approx(net_energy_imports_pct, na.rm = FALSE),
    energy_exposure = na.approx(energy_exposure, na.rm = FALSE),
    net_energy_imports_pct = na.locf(net_energy_imports_pct, na.rm = FALSE),
    energy_exposure = na.locf(energy_exposure, na.rm = FALSE)
  ) %>%
  ungroup() %>%
  mutate(
    exposure_definition = "- net energy imports (% of energy use)",
    source_note = "World Bank EG.IMP.CONS.ZS; annual data expanded to monthly frequency; no backward filling for leading missing values"
  ) %>%
  select(
    date, year, month,
    country, iso3, group,
    net_energy_imports_pct,
    energy_exposure,
    exposure_definition,
    source_note
  ) %>%
  arrange(iso3, date)

check_iso <- monthly %>%
  distinct(iso3) %>%
  arrange(iso3) %>%
  pull(iso3)

cat("Countries in output:\n")
print(check_iso)
cat("Number of countries:", length(check_iso), "\n")
cat("Rows:", nrow(monthly), "\n")

missing_by_country <- monthly %>%
  group_by(iso3, country, group) %>%
  summarise(
    total_months = n(),
    missing_energy_exposure = sum(is.na(energy_exposure)),
    first_nonmissing = ifelse(
      all(is.na(energy_exposure)),
      NA,
      as.character(min(date[!is.na(energy_exposure)]))
    ),
    last_nonmissing = ifelse(
      all(is.na(energy_exposure)),
      NA,
      as.character(max(date[!is.na(energy_exposure)]))
    ),
    .groups = "drop"
  )

print(missing_by_country)

if (length(check_iso) != 20) {
  stop("Output is not 20 countries. Please check raw file and country codes.")
}

write_csv(monthly, outfile)

cat("Saved to:", outfile, "\n")