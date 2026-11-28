# Replication Package

This package contains the data, code and result files for *Oil-Supply Shocks
and Exchange-Rate Divergence: The Role of Structural Energy Exposure*.


## 1. Software Requirements

- **R 4.5.2**, with the packages broom, data.table, digest, dplyr, dqrng,
  fixest, fwildclusterboot, lubridate, purrr, readr, readxl, rlang, stringr,
  tibble, tidyr, xml2 and zoo. Some R scripts enforce specific package
  versions: fixest 0.14.0, fwildclusterboot 0.14.3 and dqrng 0.4.1.
- **Python 3.14**, with NumPy 2.4.4, pandas 3.0.2 and Matplotlib 3.10.9,
  for the figures and the exchange-rate cleaning script.


## 2. Data and Folder Structure

| Folder | Contents |
|---|---|
| `data/raw_data/` | Original source files (five third-party files are not included; see Section 3) |
| `data/clean_data/` | Cleaned and derived data |
| `data/model_data/` | Estimation panel `panel_monthly_main_20c.csv` |
| `data/model_data/historical_reference/` | Earlier versions of the estimation panel, read by `estimate_external_balance_mechanism_post.R` |
| `results/tables/` | Result files (CSV) and reference files (`*_pre_reference.csv`) |
| `scripts_R/` | R scripts for data construction and estimation |
| `scripts_py/` | Python scripts for the figures and the exchange-rate data |
| `notes/` | Technical note read by the checks in three scripts |
| `00_master.R`, `config.R` | Launcher and its stage definitions |

Figure stages write to `results/figures/`. Several scripts verify the
SHA-256 checksums of their input files and of other scripts; do not edit
the supplied data or scripts by hand.


## 3. Data Sources

Use of each dataset is subject to the terms of its provider.

- **Exchange rates.** International Monetary Fund, Exchange Rates (ER)
  dataset, IMF.STA:ER(4.0.1), which includes the exchange-rate indicators
  formerly published in International Financial Statistics (IFS). Monthly
  end-of-period rates, `XDC_USD.EOP_RT.M` (domestic currency per US dollar).
  [Dataset](https://data.imf.org/en/datasets/IMF.STA:ER);
  [IMF terms of use](https://www.imf.org/en/About/copyright-and-terms).
  Supplied: `data/raw_data/exchange_rates_ifs_raw.csv` and
  `data/raw_data/IMF_ER_full_dataset_2026.csv`.
- **Oil supply shocks.** Baumeister, C. and Hamilton, J. D. (2019),
  *American Economic Review* 109(5), 1873-1910.
  [Data page](https://sites.google.com/site/cjsbaumeister/datasets).
  Cleaned series supplied: `data/clean_data/oil_shocks_monthly.csv`.
- **Geopolitical threats.** Caldara, D. and Iacoviello, M. (2022),
  "Measuring Geopolitical Risk," *American Economic Review* 112(4),
  1194-1225. GPRT series (GPT in the paper).
  [Data and CC BY license](https://www.matteoiacoviello.com/gpr.htm).
  Supplied: `data/raw_data/gpr_gpt_raw.xls`.
- **Energy exposure.** World Bank, World Development Indicators (WDI),
  `EG.IMP.CONS.ZS`.
  [Indicator page](https://data.worldbank.org/indicator/EG.IMP.CONS.ZS).
- **Fuel-trade exposure.** WDI, `TX.VAL.FUEL.ZS.UN`, `TM.VAL.FUEL.ZS.UN`,
  `TX.VAL.MRCH.CD.WT`, `TM.VAL.MRCH.CD.WT`, `NY.GDP.MKTP.CD`.
- **Competing country traits.** WDI, `FI.RES.XGLD.CD`, `NY.GDP.MKTP.CD`,
  `TX.VAL.AGRI.ZS.UN`, `TX.VAL.FOOD.ZS.UN`, `TX.VAL.FUEL.ZS.UN`,
  `TX.VAL.MMTL.ZS.UN`.
- **External balance.** WDI, `NE.RSB.GNFS.ZS`.
- **Capital openness.** Chinn, M. D. and Ito, H., Chinn-Ito KAOPEN index;
  Chinn and Ito (2006), *Journal of Development Economics* 81(1), 163-192.
  [Data page](https://web.pdx.edu/~ito/Chinn-Ito_website.htm).
- **External position.** Lane, P. R. and Milesi-Ferretti, G. M., External
  Wealth of Nations database.
  [Data page](https://www.brookings.edu/articles/the-external-wealth-of-nations-database/).
- **Monetary policy framework.** Cobham, D., Monetary Policy Frameworks
  classification. [Data page](https://monetaryframeworks.org/);
  methodology: <https://doi.org/10.1007/s10290-023-00517-1>.

The WDI series are supplied in `data/raw_data/` (`API_*.zip`,
`world_bank_net_energy_imports_raw.csv`, `world_bank_external_balance_raw.csv`).

### Files not included

The following five files are not included. To use them, download them from
the links below and save each one in `data/raw_data/` under the filename
shown.

| File | Download | SHA-256 of the version used |
|---|---|---|
| `oil_shocks_baumeister_hamilton_raw.xlsx` | [Baumeister data page](https://sites.google.com/site/cjsbaumeister/datasets) | `c39526d2acecadf15657a322b8a91e6cb80fcf8376942758fa963961c6bd198c` |
| `kaopen_2023.xls` | <https://web.pdx.edu/~ito/kaopen_2023.xls> | `f8001e50f44ddc0b61a39bae66813e22e2f5c6ef9ecd56f6792db649912b7367` |
| `Readme_kaopen2023.pdf` | <https://web.pdx.edu/~ito/Readme_kaopen2023.pdf> | `2152f7df72512e41156d9d3cedf79ae828db2162b791281448c7e74d03448e67` |
| `EWN-dataset-year-end-2024_4.9.26.xlsx` | <https://www.brookings.edu/wp-content/uploads/2026/02/EWN-dataset-year-end-2024_4.9.26.xlsx> | `616c3544225a08bb12441df602d08206d159e9db672a5dddc7a70e91c970f589` |
| `globalclassification_update_2024_1.xlsx` | <https://monetaryframeworks.org/wp-content/uploads/2025/01/globalclassification_update_2024_1.xlsx> | `7c4a8a41e5f6144d5d731d71fd93ef5f7176421238ab62eb2c79238789f334da` |

The two KAOPEN files, the EWN workbook and the Cobham workbook are read only
by the `competing-traits` stage, which stops if a file does not match the
SHA-256 above. The Baumeister-Hamilton workbook is read only by
`scripts_R/02_clean_oil_shocks.R`.


## 4. How to Reproduce

Run all commands from the package root folder. Several scripts overwrite
supplied files in `data/` and `results/tables/`; run them in a separate copy
of the package to keep the supplied files.

### Launcher

On Windows, if `LANG`, `LC_ALL` or `LC_CTYPE` is set to `C.UTF-8`, clear
these variables in the current PowerShell session before running R:

```
Remove-Item Env:LANG, Env:LC_ALL, Env:LC_CTYPE -ErrorAction SilentlyContinue
```

The launcher runs one stage per call; `--help` lists the stages.

```
Rscript --vanilla 00_master.R --help
Rscript --vanilla 00_master.R descriptive
```

Replace `descriptive` with any stage in the table below. R scripts are in
`scripts_R/`.

| Stage | Scripts (run in this order) |
|---|---|
| `design` | `model_b_sample_contract.R`, `freeze_design_contract.R` |
| `descriptive` | `panel_descriptive_statistics.R` |
| `model-a` | `model_a_two_way_vcov_comparison.R` |
| `magnitude` | `prepare_figure2_magnitude_data.R` |
| `inference` | `model_b_wild_bootstrap.R`, `model_b_driscoll_kraay.R` |
| `mechanisms` | `09_mechanism_exr_volatility_lp.R`, `estimate_external_balance_mechanism_post.R` |
| `functional-form` | `estimate_binary_vs_continuous.R`, `estimate_nonlinearity.R` |
| `lagged-gpt` | `model_b2_lagged_gpt_timing_sensitivity.R` |
| `russia` | `model_b1_russia_addback.R` |
| `competing-traits` | `construct_wdi_traits_annual.R`, `construct_kaopen_annual.R`, `construct_nfa_gdp_annual.R`, `construct_mon_framework_annual.R`, `construct_competing_traits_monthly.R`, `merge_competing_traits_panel.R`, `standardize_competing_traits.R`, `audit_competing_traits_design.R`, `estimate_competing_traits_horse_race.R`, `prepare_horse_race_reporting.R` |
| `fuel-exposure` | `construct_fuel_trade_exposure_annual.R`, `map_fuel_trade_exposure_monthly.R`, `merge_fuel_trade_exposure_panel.R`, `standardize_fuel_trade_exposure.R`, `audit_design_common_sample.R`, `reproduce_baseline_model_b.R`, `estimate_fuel_model_b.R`, `compare_baseline_vs_fuel.R` |
| `figure1`, `figure2`, `figure3`, `figure4`, `figure5`, `figure-f1`, `figure-g1` | the corresponding Python script in `scripts_py/` (see Section 5) |

Figure stages need `REPLICATION_PYTHON` set to the Python executable, for
example in PowerShell:

```
$env:REPLICATION_PYTHON = "C:/path/to/python.exe"
Rscript --vanilla 00_master.R figure1
```

### Scripts outside the launcher

The baseline Model B estimates and the leave-one-country-out estimates are
produced by the following scripts:

```
Rscript --vanilla scripts_R/08_panel_lp_heterogeneity.R
Rscript --vanilla scripts_R/14_lp_leave_one_country_out.R
```

The estimation panel is built from the raw data by the following scripts, in
this order. `02_clean_oil_shocks.R` requires
`oil_shocks_baumeister_hamilton_raw.xlsx` (see Section 3).

```
python scripts_py/01_clean_exchange_rates_ifs.py
Rscript --vanilla scripts_R/02_clean_oil_shocks.R
Rscript --vanilla scripts_R/03_clean_geopolitical_risk.R
Rscript --vanilla scripts_R/04_clean_energy_exposure.R
Rscript --vanilla scripts_R/05_merge_panel_data.R
```

`05_merge_panel_data.R` writes `data/model_data/panel_monthly_main_20c.csv`.
The supplied monthly external-balance series can be checked against an
in-memory reconstruction using `scripts_R/10_prepare_external_balance_monthly.R`.

### Figure 2

Figure 2 also requires `results/tables/model_a_two_way_vcov_key_terms.csv`,
which is not supplied. Run `model-a`, then `figure2`. To regenerate the
supplied `figure2_magnitude_data.csv`, run `magnitude` before `figure2`.
`model_a_two_way_vcov_key_terms_pre_reference.csv` is read by the Figure 2
script for a consistency check; do not rename it to replace the missing file.

### Stages `functional-form` and `figure3`

These stages require the flag `--design-reviewed`. Use it only after
completing the following comparison:

1. Run `Rscript --vanilla 00_master.R design`. It writes, among other files,
   `results/tables/model_b_preflight_design_contract.csv` and
   `results/tables/model_b_preflight_audit.csv`.
2. Compare them with `model_b_preflight_design_contract_pre_reference.csv`
   (90 keys) and `model_b_preflight_audit_pre_reference.csv` (65 keys) as
   CSV field strings, without numerical tolerance. All fields must be equal
   except four identity fields in each file (86 of 90 and 61 of 65 equal),
   whose expected values are:

   | Field | Expected value |
   |---|---|
   | `producer` (both files) | `scripts_R/freeze_design_contract.R` |
   | `producer_sha256` (both files) | `6d50a7d2a3117198bf7f03e8a9d5dee5d14676104857e05e9033e4b09ea5d2b0` |
   | `baseline_script_08_sha256` (both files) | `42b9f9f2c0e4562e03c0e101b26c5a44dea5747270cd4661443766ec8a10dde9` |
   | `r2_9_00_script_sha256` (design contract) | `0ec0fd8f6b1298d3a939a57c859ca3e7fe413aa7755bacfe82290f3e86190bff` |
   | `design_contract_sha256` (audit) | SHA-256 of the newly written `model_b_preflight_design_contract.csv` |

3. Run, for example:

   ```
   Rscript --vanilla 00_master.R functional-form --design-reviewed
   ```

### Inference

The `inference` stage runs `model_b_wild_bootstrap.R` and
`model_b_driscoll_kraay.R` in their final mode (`MODEL_B_WILD_BOOT_MODE=final`,
`MODEL_B_DK_MODE=final`). The wild cluster bootstrap uses 9,999
replications, clustering by `iso3`, Rademacher weights, an imposed null
hypothesis, seed 20260501 for both base R and dqrng, and one thread. The
paper reports the bootstrap p-values.


## 5. Tables and Figures

Each table and figure in the paper and the Online Appendix is listed below
with its source files and the script or stage that produces them. Files are
in `results/tables/` unless stated otherwise. All listed result files are
supplied, except where marked.

| Result | File(s) | Script or stage |
|---|---|---|
| Table 1 | none (variable definitions) | none |
| Table 2 | `descriptive_20c_variable_summary.csv` | stage `descriptive` |
| Table 3 | `panel_lp_model_b_20c_irf_key_terms.csv` | `scripts_R/08_panel_lp_heterogeneity.R` |
| Table 4 | `panel_lp_model_b_20c_irf_key_terms.csv`, `model_b_wild_bootstrap.csv`, `model_b_driscoll_kraay.csv` | `scripts_R/08_panel_lp_heterogeneity.R`; stage `inference` |
| Table A.1 | `panel_lp_model_b_20c_irf_key_terms.csv` | `scripts_R/08_panel_lp_heterogeneity.R` |
| Table B.1 | `panel_lp_model_b_20c_irf_key_terms.csv`, `model_b_wild_bootstrap.csv` | `scripts_R/08_panel_lp_heterogeneity.R`; stage `inference` |
| Table B.2 | `model_b_driscoll_kraay.csv` | stage `inference` |
| Table C.1 | `lagged_gpt_timing_key_terms.csv` | stage `lagged-gpt` |
| Table D.1 | `panel_lp_mechanism_exr_volatility.csv` | stage `mechanisms` |
| Table E.1 | `descriptive_20c_country_summary.csv` (sample start and end dates), `descriptive_20c_energy_exposure_ranking.csv` (mean lagged exposure) | stage `descriptive` |
| Table F.1 | `panel_lp_model_b1_leave_one_country_out_influence_range.csv`, `panel_lp_model_b1_leave_one_country_out_full.csv`, `panel_lp_model_b_20c_irf_key_terms.csv` | `scripts_R/14_lp_leave_one_country_out.R`; `scripts_R/08_panel_lp_heterogeneity.R` |
| Table F.2 | `russia_addback_B1_2001_2021_comparison.csv` | stage `russia` |
| Table G.1 | `horse_race_h11_core_reporting.csv` | stage `competing-traits` |
| Table H.1 | `baseline_vs_fuel_path_comparison.csv` | stage `fuel-exposure` |
| Table H.2 | `baseline_vs_fuel_path_comparison.csv` | stage `fuel-exposure` |
| Table I.1 | `nonlinearity_quintile_key_terms.csv` | stage `functional-form` |
| Table I.2 | `nonlinearity_quintile_adjacent_contrasts.csv` | stage `functional-form` |
| Table I.3 | `nonlinearity_linearity_wald.csv` | stage `functional-form` |
| Table I.4 | `nonlinearity_split_slopes.csv` | stage `functional-form` |
| Table J.1 | `binary_vs_continuous_key_terms.csv` | stage `functional-form` |
| Figure 1 | `descriptive_20c_energy_exposure_ranking.csv`, `data/model_data/panel_monthly_main_20c.csv` | `scripts_py/plot_figure1_energy_exposure_ranking.py`, stage `figure1` (inputs from `descriptive`) |
| Figure 2 | `model_a_two_way_vcov_key_terms.csv` (not supplied; run `model-a`), `model_a_two_way_vcov_key_terms_pre_reference.csv` (consistency check), `panel_lp_model_b_20c_irf_key_terms.csv`, `figure2_magnitude_data.csv` | `scripts_py/plot_figure2_main_irfs.py`, stage `figure2` (inputs from `model-a`, `magnitude` and `08_panel_lp_heterogeneity.R`) |
| Figure 3 | `binary_vs_continuous_path_comparison.csv`, `binary_vs_continuous_key_terms.csv`, `nonlinearity_quintile_key_terms.csv`, `data/model_data/panel_monthly_main_20c.csv` | `scripts_py/plot_figure3_iqr_magnitude.py`, stage `figure3` (inputs from `functional-form`) |
| Figure 4 | `external_balance_mechanism_post_irf.csv`, `panel_lp_mechanism_exr_volatility.csv` | `scripts_py/plot_figure4_auxiliary_mechanisms.py`, stage `figure4` (inputs from `mechanisms`) |
| Figure 5 | `panel_lp_model_b_20c_irf_key_terms.csv`, `model_b_wild_bootstrap.csv`, `model_b_driscoll_kraay.csv` | `scripts_py/plot_figure5_robustness_model_b.py`, stage `figure5` (inputs from `08_panel_lp_heterogeneity.R` and `inference`) |
| Figure F.1 | `panel_lp_model_b1_leave_one_country_out_full.csv`, `panel_lp_model_b1_leave_one_country_out_full_pre_reference.csv` (consistency check) | `scripts_py/plot_leave_one_out_model_b1_post.py`, stage `figure-f1` (inputs from `14_lp_leave_one_country_out.R`) |
| Figure G.1 | `horse_race_plot_data.csv` | `scripts_py/plot_horse_race_paths.py`, stage `figure-g1` (inputs from `competing-traits`) |
