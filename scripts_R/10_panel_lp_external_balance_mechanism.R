# ============================================================
# 10_panel_lp_external_balance_mechanism.R
# Mechanism LP: Oil supply shocks and external balance
# ============================================================

source("scripts_R/00_setup.R")

cat("============================================================\n")
cat("Running external balance mechanism LP\n")
cat("============================================================\n")

panel_file <- "data/model_data/panel_monthly_main.csv"

if (!file.exists(panel_file)) {
  stop("Panel file not found: ", panel_file)
}

panel <- readr::read_csv(panel_file, show_col_types = FALSE) |>
  dplyr::mutate(
    date = as.Date(date),
    iso3 = as.character(iso3),
    country_fe = as.factor(iso3)
  )

required_vars <- c(
  "date",
  "iso3",
  "model_ready_balance",
  "external_balance_gs_pct_gdp_z",
  "oil_supply_shock_z",
  "dln_exr_lag1",
  "dln_exr_lag2"
)

missing_vars <- setdiff(required_vars, names(panel))

if (length(missing_vars) > 0) {
  stop("Missing required variables: ", paste(missing_vars, collapse = ", "))
}

horizons <- 0:12

make_lp_data <- function(data, h) {
  data |>
    dplyr::arrange(iso3, date) |>
    dplyr::group_by(iso3) |>
    dplyr::mutate(
      y_h = dplyr::lead(external_balance_gs_pct_gdp_z, n = h)
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(
      model_ready_balance == 1L,
      !is.na(y_h),
      !is.na(oil_supply_shock_z),
      !is.na(dln_exr_lag1),
      !is.na(dln_exr_lag2)
    )
}

run_lp_one_horizon <- function(data, h) {
  data_h <- make_lp_data(data, h)
  
  model <- fixest::feols(
    y_h ~ oil_supply_shock_z + dln_exr_lag1 + dln_exr_lag2 |
      country_fe,
    data = data_h,
    vcov = ~iso3
  )
  
  ci <- tryCatch(
    stats::confint(model, level = 0.95),
    error = function(e) NULL
  )
  
  ci_low <- if (!is.null(ci) && "oil_supply_shock_z" %in% rownames(ci)) {
    ci["oil_supply_shock_z", 1]
  } else if (!is.null(ci) && nrow(ci) >= 1) {
    ci[1, 1]
  } else {
    NA_real_
  }
  
  ci_high <- if (!is.null(ci) && "oil_supply_shock_z" %in% rownames(ci)) {
    ci["oil_supply_shock_z", 2]
  } else if (!is.null(ci) && nrow(ci) >= 1) {
    ci[1, 2]
  } else {
    NA_real_
  }
  
  coef_table <- broom::tidy(model) |>
    dplyr::filter(term == "oil_supply_shock_z") |>
    dplyr::mutate(
      conf_low_95 = dplyr::if_else(
        !is.na(ci_low),
        ci_low,
        estimate - 1.96 * std.error
      ),
      conf_high_95 = dplyr::if_else(
        !is.na(ci_high),
        ci_high,
        estimate + 1.96 * std.error
      ),
      horizon = h,
      n_obs = tryCatch(as.integer(nobs(model)), error = function(e) nrow(data_h)),
      n_countries = dplyr::n_distinct(data_h$iso3),
      first_date = min(data_h$date),
      last_date = max(data_h$date),
      dep_var = "external_balance_gs_pct_gdp_z",
      model = "Mechanism LP: oil supply shock to external balance",
      fe = "country FE",
      vcov_type = "country-clustered",
      note = paste0(
        "Date fixed effects are intentionally not included because ",
        "oil_supply_shock_z is a global time-series shock and would be absorbed ",
        "by date fixed effects. This specification estimates the average dynamic ",
        "response of external balance to oil supply shocks."
      )
    )
  
  coef_table
}

results <- purrr::map_dfr(horizons, \(h) run_lp_one_horizon(panel, h))

check_summary <- panel |>
  dplyr::filter(model_ready_balance == 1L) |>
  dplyr::summarise(
    n_rows = dplyr::n(),
    n_countries = dplyr::n_distinct(iso3),
    first_date = min(date),
    last_date = max(date),
    missing_external_balance_z = sum(is.na(external_balance_gs_pct_gdp_z)),
    missing_oil_supply_shock_z = sum(is.na(oil_supply_shock_z)),
    note = paste0(
      "External balance mechanism LP uses model_ready_balance == 1. ",
      "The mechanism sample is restricted to 2001-01 through 2023-12 because ",
      "external_balance_gs_pct_gdp is available through 2023 and lagged by 12 months. ",
      "Z-scores for external balance are computed within the mechanism sample only. ",
      "The LP includes country fixed effects but not date fixed effects, since the ",
      "global oil_supply_shock_z would be absorbed by date fixed effects."
    )
  )

print(results)
print(check_summary)

readr::write_csv(
  results,
  "results/tables/panel_lp_external_balance_mechanism_irf.csv"
)

readr::write_csv(
  check_summary,
  "results/tables/panel_lp_external_balance_mechanism_check_summary.csv"
)

cat("============================================================\n")
cat("External balance mechanism LP completed.\n")
cat("Results saved to:\n")
cat("- results/tables/panel_lp_external_balance_mechanism_irf.csv\n")
cat("- results/tables/panel_lp_external_balance_mechanism_check_summary.csv\n")
cat("============================================================\n")