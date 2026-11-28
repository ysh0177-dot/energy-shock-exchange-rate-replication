# config.R -- launcher configuration only; scientific settings stay in producers.

ROOT <- PACKAGE_ROOT
DIR_RAW <- file.path(ROOT, "data", "raw_data")
DIR_CLEAN <- file.path(ROOT, "data", "clean_data")
DIR_MODEL <- file.path(ROOT, "data", "model_data")
DIR_R <- file.path(ROOT, "scripts_R")
DIR_PY <- file.path(ROOT, "scripts_py")
DIR_TABLES <- file.path(ROOT, "results", "tables")
DIR_FIGURES <- file.path(ROOT, "results", "figures")

RSCRIPT <- file.path(
  R.home(), "bin",
  if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
)
PYTHON <- Sys.getenv("REPLICATION_PYTHON", unset = "")

# A stage is an explicit ordered list, not a request to rebuild frozen inputs.
STAGES <- list(
  design = c(
    "scripts_R/model_b_sample_contract.R",
    "scripts_R/freeze_design_contract.R"
  ),
  descriptive = "scripts_R/panel_descriptive_statistics.R",
  `model-a` = "scripts_R/model_a_two_way_vcov_comparison.R",
  magnitude = "scripts_R/prepare_figure2_magnitude_data.R",
  inference = c(
    "scripts_R/model_b_wild_bootstrap.R",
    "scripts_R/model_b_driscoll_kraay.R"
  ),
  mechanisms = c(
    "scripts_R/09_mechanism_exr_volatility_lp.R",
    "scripts_R/estimate_external_balance_mechanism_post.R"
  ),
  `functional-form` = c(
    "scripts_R/estimate_binary_vs_continuous.R",
    "scripts_R/estimate_nonlinearity.R"
  ),
  `lagged-gpt` = "scripts_R/model_b2_lagged_gpt_timing_sensitivity.R",
  russia = "scripts_R/model_b1_russia_addback.R",
  `competing-traits` = c(
    "scripts_R/construct_wdi_traits_annual.R",
    "scripts_R/construct_kaopen_annual.R",
    "scripts_R/construct_nfa_gdp_annual.R",
    "scripts_R/construct_mon_framework_annual.R",
    "scripts_R/construct_competing_traits_monthly.R",
    "scripts_R/merge_competing_traits_panel.R",
    "scripts_R/standardize_competing_traits.R",
    "scripts_R/audit_competing_traits_design.R",
    "scripts_R/estimate_competing_traits_horse_race.R",
    "scripts_R/prepare_horse_race_reporting.R"
  ),
  `fuel-exposure` = c(
    "scripts_R/construct_fuel_trade_exposure_annual.R",
    "scripts_R/map_fuel_trade_exposure_monthly.R",
    "scripts_R/merge_fuel_trade_exposure_panel.R",
    "scripts_R/standardize_fuel_trade_exposure.R",
    "scripts_R/audit_design_common_sample.R",
    "scripts_R/reproduce_baseline_model_b.R",
    "scripts_R/estimate_fuel_model_b.R",
    "scripts_R/compare_baseline_vs_fuel.R"
  ),
  figure1 = "scripts_py/plot_figure1_energy_exposure_ranking.py",
  figure2 = "scripts_py/plot_figure2_main_irfs.py",
  figure3 = "scripts_py/plot_figure3_iqr_magnitude.py",
  figure4 = "scripts_py/plot_figure4_auxiliary_mechanisms.py",
  figure5 = "scripts_py/plot_figure5_robustness_model_b.py",
  `figure-f1` = "scripts_py/plot_leave_one_out_model_b1_post.py",
  `figure-g1` = "scripts_py/plot_horse_race_paths.py"
)

STAGE_ENV <- list(
  inference = c(MODEL_B_WILD_BOOT_MODE = "final", MODEL_B_DK_MODE = "final")
)
DESIGN_REVIEW_STAGES <- c("functional-form", "figure3")
