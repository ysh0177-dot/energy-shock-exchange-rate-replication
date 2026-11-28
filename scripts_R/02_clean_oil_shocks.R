# ============================================================
# 02_clean_oil_shocks.R
# Clean Baumeister-Hamilton oil-market shock data
# Project: Energy Economics
#
# Sign convention used in this paper:
# positive oil_supply_shock = adverse oil-supply contraction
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

library(readxl)
library(readr)
library(dplyr)
library(lubridate)
library(stringr)
library(tibble)

# =========================
# Paths
# =========================
infile <- "data/raw_data/oil_shocks_baumeister_hamilton_raw.xlsx"

out_clean <- "data/clean_data/oil_shocks_monthly.csv"
out_check <- "results/tables/oil_shocks_check_summary.csv"

dir.create("data/clean_data", recursive = TRUE, showWarnings = FALSE)
dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)

# =========================
# Sample period
# =========================
sample_start <- ymd("2000-01-01")
sample_end   <- ymd("2025-11-01")

# =========================
# Helper: convert Excel serial dates
# =========================
convert_excel_date <- function(x) {
  if (inherits(x, "Date")) {
    return(x)
  }
  if (inherits(x, "POSIXct") || inherits(x, "POSIXlt")) {
    return(as.Date(x))
  }
  x_num <- suppressWarnings(as.numeric(x))
  as.Date(x_num, origin = "1899-12-30")
}

# =========================
# Read workbook
# =========================
available_sheets <- excel_sheets(infile)

sheet_to_read <- if ("oil supply shocks" %in% available_sheets) {
  "oil supply shocks"
} else {
  available_sheets[1]
}

raw <- read_excel(
  infile,
  sheet = sheet_to_read,
  col_names = FALSE
)

# =========================
# Clean oil supply shocks
# In the uploaded file:
# Row 1-2 contain notes/source information.
# Data start from row 3.
# Column 1 = date
# Column 2 = oil supply shock
#
# Sign orientation:
# The published Baumeister-Hamilton oil-supply shock is multiplied by -1
# so that positive values denote adverse oil-supply contractions.
# This reorientation changes only the numerical sign convention.
# =========================
oil_shocks_clean <- raw %>%
  select(
    date_raw = 1,
    oil_supply_shock = 2
  ) %>%
  slice(-c(1, 2)) %>%
  mutate(
    date = convert_excel_date(date_raw),
    oil_supply_shock = -as.numeric(oil_supply_shock),
    source = "Baumeister and Hamilton oil supply shocks"
  ) %>%
  filter(
    !is.na(date),
    date >= sample_start,
    date <= sample_end
  ) %>%
  arrange(date) %>%
  select(
    date,
    oil_supply_shock,
    source
  )

# =========================
# Check output
# =========================
oil_shocks_check <- tibble(
  file = basename(infile),
  sheet = sheet_to_read,
  n_months = nrow(oil_shocks_clean),
  first_date = min(oil_shocks_clean$date, na.rm = TRUE),
  last_date = max(oil_shocks_clean$date, na.rm = TRUE),
  missing_oil_supply_shock = sum(is.na(oil_shocks_clean$oil_supply_shock)),
  min_oil_supply_shock = min(oil_shocks_clean$oil_supply_shock, na.rm = TRUE),
  max_oil_supply_shock = max(oil_shocks_clean$oil_supply_shock, na.rm = TRUE)
)

# =========================
# Save files
# =========================
write_csv(oil_shocks_clean, out_clean)
write_csv(oil_shocks_check, out_check)

cat("\n===== Baumeister-Hamilton oil supply shocks cleaned =====\n")
cat("Input file: ", infile, "\n")
cat("Sheet used: ", sheet_to_read, "\n")
cat("Clean file: ", out_clean, "\n")
cat("Check file: ", out_check, "\n\n")

print(oil_shocks_check)