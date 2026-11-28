# ============================================================
# 03_clean_geopolitical_risk.R
# Clean Caldara-Iacoviello GPR / GPT / GPA monthly data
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

library(readxl)
library(readr)
library(dplyr)
library(lubridate)
library(stringr)
library(tibble)

# =========================
# Paths
# =========================
# Recommended raw filename:
# data/raw_data/gpr_gpt_raw.xls
#
# The candidates below make the script robust if the file is saved as .xlsx
# or under the earlier longer name.

infile_candidates <- c(
  "data/raw_data/gpr_gpt_raw.xls",
  "data/raw_data/gpr_gpt_raw.xlsx",
  "data/raw_data/gpr_gpt_caldara_iacoviello_raw.xls",
  "data/raw_data/gpr_gpt_caldara_iacoviello_raw.xlsx"
)

infile <- infile_candidates[file.exists(infile_candidates)][1]

if (is.na(infile)) {
  stop(
    "Cannot find GPR/GPT raw file. Please save the downloaded file as: ",
    "data/raw_data/gpr_gpt_raw.xls"
  )
}

out_clean <- "data/clean_data/geopolitical_risk_monthly.csv"
out_check <- "results/tables/geopolitical_risk_check_summary.csv"

dir.create("data/clean_data", recursive = TRUE, showWarnings = FALSE)
dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)

# =========================
# Sample period
# Match oil shocks for the current baseline panel
# =========================
sample_start <- ymd("2000-01-01")
sample_end   <- ymd("2025-11-01")

# =========================
# Helper functions
# =========================
clean_colnames <- function(x) {
  x %>%
    str_trim() %>%
    str_to_lower() %>%
    str_replace_all("[^a-z0-9]+", "_") %>%
    str_replace_all("^_|_$", "")
}

find_col <- function(nms, candidates, label) {
  exact_hit <- intersect(candidates, nms)
  
  if (length(exact_hit) > 0) {
    return(exact_hit[1])
  }
  
  pattern <- paste(candidates, collapse = "|")
  fuzzy_hit <- nms[str_detect(nms, pattern)]
  
  if (length(fuzzy_hit) > 0) {
    return(fuzzy_hit[1])
  }
  
  stop(
    "Cannot identify column for ", label, ". Available columns are: ",
    paste(nms, collapse = ", ")
  )
}

parse_month_date <- function(df) {
  nms <- names(df)
  
  if ("year" %in% nms && "month" %in% nms) {
    return(ymd(sprintf(
      "%04d-%02d-01",
      as.integer(df$year),
      as.integer(df$month)
    )))
  }
  
  date_candidates <- c(
    "date",
    "month_date",
    "observation_date",
    "time",
    "period"
  )
  
  date_col <- intersect(date_candidates, nms)
  
  if (length(date_col) == 0 && "month" %in% nms) {
    date_col <- "month"
  }
  
  if (length(date_col) == 0) {
    stop(
      "Cannot identify date column. Available columns are: ",
      paste(nms, collapse = ", ")
    )
  }
  
  x <- df[[date_col[1]]]
  
  if (inherits(x, "Date")) {
    return(floor_date(x, unit = "month"))
  }
  
  if (inherits(x, "POSIXct") || inherits(x, "POSIXlt")) {
    return(floor_date(as.Date(x), unit = "month"))
  }
  
  if (is.numeric(x)) {
    if (all(x > 20000, na.rm = TRUE)) {
      return(floor_date(as.Date(x, origin = "1899-12-30"), unit = "month"))
    }
    
    x_chr <- as.character(as.integer(x))
    
    if (all(str_detect(x_chr[!is.na(x_chr)], "^\\d{6}$"))) {
      return(ymd(paste0(substr(x_chr, 1, 4), "-", substr(x_chr, 5, 6), "-01")))
    }
  }
  
  x_chr <- as.character(x) %>%
    str_trim() %>%
    str_replace_all("M", "-") %>%
    str_replace_all("m", "-") %>%
    str_replace_all("/", "-")
  
  x_chr <- case_when(
    str_detect(x_chr, "^\\d{4}-\\d{1,2}$") ~ paste0(x_chr, "-01"),
    str_detect(x_chr, "^\\d{4}-\\d{1,2}-\\d{1,2}$") ~ x_chr,
    TRUE ~ x_chr
  )
  
  floor_date(ymd(x_chr), unit = "month")
}

read_candidate <- function(sheet_name, skip_rows) {
  df <- read_excel(
    infile,
    sheet = sheet_name,
    skip = skip_rows,
    guess_max = 10000
  )
  
  names(df) <- clean_colnames(names(df))
  df
}

score_candidate <- function(df) {
  nms <- names(df)
  
  score <- 0
  
  score <- score + sum(c("gpr", "gprt", "gpt", "gpra", "gpa") %in% nms)
  score <- score + sum(str_detect(nms, "threat|act|risk"))
  score <- score + sum(c("date", "month", "year", "period", "time") %in% nms)
  
  score
}

# =========================
# Read workbook
# =========================
available_sheets <- excel_sheets(infile)

sheet_to_read <- available_sheets[
  str_detect(str_to_lower(available_sheets), "monthly|data|gpr")
][1]

if (is.na(sheet_to_read)) {
  sheet_to_read <- available_sheets[1]
}

candidate_skips <- 0:8

candidate_data <- lapply(candidate_skips, function(s) {
  tryCatch(
    read_candidate(sheet_to_read, s),
    error = function(e) NULL
  )
})

candidate_scores <- sapply(candidate_data, function(x) {
  if (is.null(x)) {
    return(-Inf)
  }
  score_candidate(x)
})

best_index <- which.max(candidate_scores)
raw <- candidate_data[[best_index]]
best_skip <- candidate_skips[best_index]

if (is.null(raw)) {
  stop("Failed to read GPR/GPT workbook.")
}

# =========================
# Identify columns
# =========================
nms <- names(raw)

gpr_col <- find_col(
  nms,
  c("gpr", "gpr_index", "overall_gpr", "geopolitical_risk"),
  "overall GPR"
)

gpt_col <- find_col(
  nms,
  c(
    "gpt",
    "gprt",
    "gpr_threat",
    "gpr_threats",
    "geopolitical_threat",
    "geopolitical_threats",
    "threat",
    "threats"
  ),
  "GPT / geopolitical threats"
)

gpa_col <- find_col(
  nms,
  c(
    "gpa",
    "gpra",
    "gpr_act",
    "gpr_acts",
    "geopolitical_act",
    "geopolitical_acts",
    "act",
    "acts"
  ),
  "GPA / geopolitical acts"
)

# =========================
# Clean GPR / GPT / GPA data
# =========================
geopolitical_risk_clean <- raw %>%
  mutate(
    date = parse_month_date(raw),
    gpr = as.numeric(.data[[gpr_col]]),
    gpt = as.numeric(.data[[gpt_col]]),
    gpa = as.numeric(.data[[gpa_col]]),
    source = "Caldara and Iacoviello Geopolitical Risk Index"
  ) %>%
  filter(
    !is.na(date),
    date >= sample_start,
    date <= sample_end
  ) %>%
  arrange(date) %>%
  select(
    date,
    gpr,
    gpt,
    gpa,
    source
  )

# =========================
# Check output
# =========================
geopolitical_risk_check <- tibble(
  file = basename(infile),
  sheet = sheet_to_read,
  skip_rows = best_skip,
  gpr_column = gpr_col,
  gpt_column = gpt_col,
  gpa_column = gpa_col,
  n_months = nrow(geopolitical_risk_clean),
  first_date = min(geopolitical_risk_clean$date, na.rm = TRUE),
  last_date = max(geopolitical_risk_clean$date, na.rm = TRUE),
  missing_gpr = sum(is.na(geopolitical_risk_clean$gpr)),
  missing_gpt = sum(is.na(geopolitical_risk_clean$gpt)),
  missing_gpa = sum(is.na(geopolitical_risk_clean$gpa)),
  min_gpr = min(geopolitical_risk_clean$gpr, na.rm = TRUE),
  max_gpr = max(geopolitical_risk_clean$gpr, na.rm = TRUE),
  min_gpt = min(geopolitical_risk_clean$gpt, na.rm = TRUE),
  max_gpt = max(geopolitical_risk_clean$gpt, na.rm = TRUE),
  min_gpa = min(geopolitical_risk_clean$gpa, na.rm = TRUE),
  max_gpa = max(geopolitical_risk_clean$gpa, na.rm = TRUE)
)

# =========================
# Save files
# =========================
write_csv(geopolitical_risk_clean, out_clean)
write_csv(geopolitical_risk_check, out_check)

cat("\n===== Caldara-Iacoviello GPR/GPT/GPA data cleaned =====\n")
cat("Input file: ", infile, "\n")
cat("Sheet used: ", sheet_to_read, "\n")
cat("Skipped rows: ", best_skip, "\n")
cat("Clean file: ", out_clean, "\n")
cat("Check file: ", out_check, "\n\n")

print(geopolitical_risk_check)