# ============================================================
# R2_6_01_external_balance_mechanism_post.R
#
# FINAL AUDITED PRODUCER
#
# External-balance mechanism under POST shock convention:
#   positive oil_supply_shock_z
#   = adverse oil-supply contraction
#
# This producer establishes three independent gates:
#
# GATE 1
# Legacy mechanism PRE archive
#   -> PRE authoritative 20-country panel
#   * exact mechanism keys
#   * identical LP response
#   * identical FX controls
#   * shock differs only by deterministic affine transformation
#
# GATE 2
# PRE authoritative 20-country panel
#   -> POST authoritative 20-country panel
#   * exact shock unary minus
#   * FX controls unchanged
#
# GATE 3
# Legacy external-balance IRF
#   -> formal POST IRF
#   * scaling factor obtained ONLY from frozen input data
#   * coefficient / SE / statistic / p / CI mapping
#   * horizon-specific sample metadata identical
#
# No canonical legacy file is restored.
# No frozen input is modified.
# Outputs are written only under results/tables/.
# ============================================================


# ============================================================
# 0. FROZEN CONTRACT
# ============================================================

TOL <- 1e-12

EXPECTED_PRE_MECH_SHA256 <-
  "61eca2313f554b184e1bc048b74b09f655486caef3a39714b21117b6de542aa4"

EXPECTED_PRE_AUTH_SHA256 <-
  "05b0e6fe990e86d289cb06b8c1590361fffb671b8b1dd641a4db343ec0b54233"

EXPECTED_POST_AUTH_SHA256 <-
  "63e4f97da912ca67e3e44f2312c3c7372baf4c054fb209c8203af72455dde68e"

EXPECTED_BALANCE_SHA256 <-
  "edfc61426ef4665408a1cf88e0e2cd9e78d68a782cb729e2c390d6af0a190510"

EXPECTED_LEGACY_IRF_SHA256 <-
  "f549e00784c674c2081463b9ed34aca544858cf1f9d2f428474b311778c673bb"


# ============================================================
# 1. PACKAGES
# ============================================================

required_packages <- c(
  "readr",
  "dplyr",
  "purrr",
  "fixest",
  "broom",
  "tibble",
  "digest"
)

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0L) {
  stop(
    "Missing required package(s): ",
    paste(missing_packages, collapse = ", ")
  )
}


# ============================================================
# 2. PROJECT ROOT
# ============================================================

file_args <- grep(
  "^--file=",
  commandArgs(trailingOnly = FALSE),
  value = TRUE
)

if (length(file_args) != 1L) {
  stop("Run this script with Rscript.", call. = FALSE)
}

SCRIPT_PATH <- normalizePath(
  sub("^--file=", "", file_args),
  winslash = "/",
  mustWork = TRUE
)

script_dir <- dirname(SCRIPT_PATH)
if (!identical(basename(script_dir), "scripts_R")) {
  stop("Script must be in scripts_R.", call. = FALSE)
}

ROOT <- dirname(script_dir)
SCRIPT_REL <- "scripts_R/estimate_external_balance_mechanism_post.R"
CANONICAL_SCRIPT_PATH <- normalizePath(
  file.path(ROOT, SCRIPT_REL),
  winslash = "/",
  mustWork = TRUE
)

if (!identical(SCRIPT_PATH, CANONICAL_SCRIPT_PATH)) {
  stop("Launch file does not match canonical path.", call. = FALSE)
}

cat("============================================================\n")
cat("PROJECT ROOT\n")
cat("============================================================\n")
cat(ROOT, "\n")


# ============================================================
# 3. PATH CONTRACT
# ============================================================

HISTORICAL_PRODUCER_REL <-
  "\u4FEE\u6539\u7A3F/R/R2_6_01_external_balance_mechanism_post.R"

PRE_MECH_REL <-
  "data/model_data/historical_reference/panel_monthly_main.csv"

PRE_AUTH_REL <-
  "data/model_data/historical_reference/panel_monthly_main_20c.csv"

POST_AUTH_REL <-
  "data/model_data/panel_monthly_main_20c.csv"

BALANCE_REL <-
  "data/clean_data/external_balance_monthly.csv"

LEGACY_IRF_REL <-
  "results/tables/panel_lp_external_balance_mechanism_irf.csv"

LEGACY_SCRIPT_REL <-
  "scripts_R/10_panel_lp_external_balance_mechanism.R"

OUTPUT_IRF_REL <-
  "results/tables/external_balance_mechanism_post_irf.csv"

OUTPUT_AUDIT_REL <-
  "results/tables/external_balance_mechanism_post_audit.csv"


PRODUCER_FILE <- SCRIPT_PATH

PRE_MECH_FILE <-
  file.path(ROOT, PRE_MECH_REL)

PRE_AUTH_FILE <-
  file.path(ROOT, PRE_AUTH_REL)

POST_AUTH_FILE <-
  file.path(ROOT, POST_AUTH_REL)

BALANCE_FILE <-
  file.path(ROOT, BALANCE_REL)

LEGACY_IRF_FILE <-
  file.path(ROOT, LEGACY_IRF_REL)

LEGACY_SCRIPT_FILE <-
  file.path(ROOT, LEGACY_SCRIPT_REL)

OUTPUT_IRF <-
  file.path(ROOT, OUTPUT_IRF_REL)

OUTPUT_AUDIT <-
  file.path(ROOT, OUTPUT_AUDIT_REL)


required_files <- c(
  PRODUCER_FILE,
  PRE_MECH_FILE,
  PRE_AUTH_FILE,
  POST_AUTH_FILE,
  BALANCE_FILE,
  LEGACY_IRF_FILE,
  LEGACY_SCRIPT_FILE
)

missing_files <- required_files[
  !file.exists(required_files)
]

if (length(missing_files) > 0L) {
  stop(
    paste0(
      "Required file(s) missing:\n",
      paste(
        missing_files,
        collapse = "\n"
      )
    )
  )
}


# ============================================================
# 4. SHA256
# ============================================================

sha256_file <- function(path) {
  
  tolower(
    digest::digest(
      path,
      algo = "sha256",
      file = TRUE
    )
  )
}


assert_sha <- function(
    path,
    expected,
    label
) {
  
  actual <- sha256_file(
    path
  )
  
  if (!identical(actual, expected)) {
    stop(
      paste0(
        label,
        " SHA256 GATE FAILED.\n",
        "Expected: ",
        expected,
        "\nActual:   ",
        actual
      )
    )
  }
  
  actual
}


pre_mech_sha <- assert_sha(
  PRE_MECH_FILE,
  EXPECTED_PRE_MECH_SHA256,
  "Legacy mechanism PRE archive"
)

pre_auth_sha <- assert_sha(
  PRE_AUTH_FILE,
  EXPECTED_PRE_AUTH_SHA256,
  "PRE authoritative 20c"
)

post_auth_sha <- assert_sha(
  POST_AUTH_FILE,
  EXPECTED_POST_AUTH_SHA256,
  "POST authoritative 20c"
)

balance_sha <- assert_sha(
  BALANCE_FILE,
  EXPECTED_BALANCE_SHA256,
  "External balance"
)

legacy_irf_sha <- assert_sha(
  LEGACY_IRF_FILE,
  EXPECTED_LEGACY_IRF_SHA256,
  "Legacy external-balance IRF"
)

producer_sha <- sha256_file(
  PRODUCER_FILE
)

legacy_script_sha <- sha256_file(
  LEGACY_SCRIPT_FILE
)


cat("\n============================================================\n")
cat("INPUT IDENTITY GATE | PASS\n")
cat("============================================================\n")

cat("PRE mechanism SHA : ", pre_mech_sha, "\n", sep = "")
cat("PRE authority SHA : ", pre_auth_sha, "\n", sep = "")
cat("POST authority SHA: ", post_auth_sha, "\n", sep = "")
cat("Balance SHA       : ", balance_sha, "\n", sep = "")
cat("Legacy IRF SHA    : ", legacy_irf_sha, "\n", sep = "")
cat("Historical producer: ", HISTORICAL_PRODUCER_REL, "\n", sep = "")
cat("Producer SHA      : ", producer_sha, "\n", sep = "")
cat("Legacy script SHA : ", legacy_script_sha, "\n", sep = "")


# ============================================================
# 5. LEGACY MODEL-FORMULA GATE
# ============================================================

legacy_lines <- readLines(
  LEGACY_SCRIPT_FILE,
  warn = FALSE,
  encoding = "UTF-8"
)

legacy_compact <- paste0(
  gsub(
    "\\s+",
    "",
    legacy_lines
  ),
  collapse = ""
)

count_fixed <- function(
    x,
    pattern
) {
  
  m <- gregexpr(
    pattern,
    x,
    fixed = TRUE
  )[[1]]
  
  if (
    length(m) == 1L &&
    m[1] == -1L
  ) {
    0L
  } else {
    length(m)
  }
}


expected_formula_block <-
  paste0(
    "model<-fixest::feols(",
    "y_h~oil_supply_shock_z+dln_exr_lag1+dln_exr_lag2|",
    "country_fe,",
    "data=data_h,",
    "vcov=~iso3",
    ")"
  )

expected_lhs_block <-
  paste0(
    "y_h=dplyr::lead(",
    "external_balance_gs_pct_gdp_z,",
    "n=h",
    ")"
  )


formula_pass <-
  grepl(
    expected_formula_block,
    legacy_compact,
    fixed = TRUE
  )

lhs_pass <-
  grepl(
    expected_lhs_block,
    legacy_compact,
    fixed = TRUE
  )

single_feols_pass <-
  count_fixed(
    legacy_compact,
    "fixest::feols("
  ) == 1L

no_explicit_ssc_pass <-
  !grepl(
    "ssc=",
    legacy_compact,
    fixed = TRUE
  )


if (
  !formula_pass ||
  !lhs_pass ||
  !single_feols_pass ||
  !no_explicit_ssc_pass
) {
  stop(
    paste0(
      "LEGACY MODEL-FORMULA GATE FAILED.\n",
      "formula_pass = ",
      formula_pass,
      "\n",
      "lhs_pass = ",
      lhs_pass,
      "\n",
      "single_feols_pass = ",
      single_feols_pass,
      "\n",
      "no_explicit_ssc_pass = ",
      no_explicit_ssc_pass
    )
  )
}


cat("\nLEGACY MODEL-FORMULA GATE | PASS\n")
cat(
  "Formula: y_h ~ oil_supply_shock_z + ",
  "dln_exr_lag1 + dln_exr_lag2 | country_fe\n",
  sep = ""
)
cat("VCOV: ~iso3\n")
cat("Explicit ssc argument: none\n")


# ============================================================
# 6. READ INPUTS
# ============================================================

read_panel <- function(path) {
  
  readr::read_csv(
    path,
    show_col_types = FALSE
  ) |>
    dplyr::mutate(
      iso3 = as.character(iso3),
      date = as.Date(date)
    )
}


pre_mech <- read_panel(
  PRE_MECH_FILE
)

pre_auth <- read_panel(
  PRE_AUTH_FILE
)

post_auth <- read_panel(
  POST_AUTH_FILE
)

balance <- readr::read_csv(
  BALANCE_FILE,
  show_col_types = FALSE
) |>
  dplyr::mutate(
    iso3 = as.character(iso3),
    date = as.Date(date)
  ) |>
  dplyr::select(
    iso3,
    date,
    external_balance_gs_pct_gdp,
    external_balance_gs_pct_gdp_lag1y
  )


# ============================================================
# 7. REQUIRED COLUMNS / DUPLICATE KEYS
# ============================================================

require_cols <- function(
    x,
    cols,
    label
) {
  
  missing <- setdiff(
    cols,
    names(x)
  )
  
  if (length(missing) > 0L) {
    stop(
      label,
      " missing column(s): ",
      paste(
        missing,
        collapse = ", "
      )
    )
  }
}


require_cols(
  pre_mech,
  c(
    "iso3",
    "date",
    "model_ready_balance",
    "external_balance_gs_pct_gdp_z",
    "oil_supply_shock_z",
    "dln_exr_lag1",
    "dln_exr_lag2"
  ),
  "Legacy PRE mechanism panel"
)

require_cols(
  pre_auth,
  c(
    "iso3",
    "date",
    "oil_supply_shock_z",
    "dln_exr_lag1",
    "dln_exr_lag2"
  ),
  "PRE authoritative panel"
)

require_cols(
  post_auth,
  c(
    "iso3",
    "date",
    "model_ready_main",
    "oil_supply_shock_z",
    "dln_exr_lag1",
    "dln_exr_lag2"
  ),
  "POST authoritative panel"
)


duplicate_count <- function(x) {
  
  x |>
    dplyr::count(
      iso3,
      date
    ) |>
    dplyr::filter(
      n > 1L
    ) |>
    nrow()
}


dup_pre_mech <- duplicate_count(
  pre_mech
)

dup_pre_auth <- duplicate_count(
  pre_auth
)

dup_post_auth <- duplicate_count(
  post_auth
)

dup_balance <- duplicate_count(
  balance
)


if (
  any(
    c(
      dup_pre_mech,
      dup_pre_auth,
      dup_post_auth,
      dup_balance
    ) != 0L
  )
) {
  stop(
    paste0(
      "DUPLICATE KEY GATE FAILED.\n",
      "PRE mechanism = ",
      dup_pre_mech,
      "\nPRE authority = ",
      dup_pre_auth,
      "\nPOST authority = ",
      dup_post_auth,
      "\nBalance = ",
      dup_balance
    )
  )
}


cat("DUPLICATE KEY GATE | PASS\n")


# ============================================================
# 8. RECONSTRUCT POST MECHANISM INPUT IN MEMORY
# ============================================================

post_mech <- post_auth |>
  dplyr::select(
    -dplyr::any_of(
      c(
        "external_balance_gs_pct_gdp",
        "external_balance_gs_pct_gdp_lag1y",
        "external_balance_gs_pct_gdp_z",
        "external_balance_gs_pct_gdp_lag1y_z",
        "model_ready_balance",
        "country_fe"
      )
    )
  ) |>
  dplyr::left_join(
    balance,
    by = c(
      "iso3",
      "date"
    )
  ) |>
  dplyr::mutate(
    model_ready_balance =
      dplyr::if_else(
        model_ready_main == 1L &
          date <= as.Date("2023-12-01") &
          !is.na(
            external_balance_gs_pct_gdp
          ) &
          !is.na(
            external_balance_gs_pct_gdp_lag1y
          ),
        1L,
        0L
      )
  )


post_ready0 <- post_mech |>
  dplyr::filter(
    model_ready_balance == 1L
  )


if (nrow(post_ready0) != 5520L) {
  stop(
    "POST mechanism support expected 5520 rows; got ",
    nrow(post_ready0)
  )
}


balance_mean <- mean(
  post_ready0$external_balance_gs_pct_gdp
)

balance_sd <- stats::sd(
  post_ready0$external_balance_gs_pct_gdp
)

balance_lag_mean <- mean(
  post_ready0$external_balance_gs_pct_gdp_lag1y
)

balance_lag_sd <- stats::sd(
  post_ready0$external_balance_gs_pct_gdp_lag1y
)


if (
  !is.finite(balance_mean) ||
  !is.finite(balance_sd) ||
  balance_sd <= 0 ||
  !is.finite(balance_lag_mean) ||
  !is.finite(balance_lag_sd) ||
  balance_lag_sd <= 0
) {
  stop(
    "External-balance standardization moments invalid."
  )
}


post_mech <- post_mech |>
  dplyr::mutate(
    external_balance_gs_pct_gdp_z =
      dplyr::if_else(
        model_ready_balance == 1L,
        (
          external_balance_gs_pct_gdp -
            balance_mean
        ) /
          balance_sd,
        NA_real_
      ),
    
    external_balance_gs_pct_gdp_lag1y_z =
      dplyr::if_else(
        model_ready_balance == 1L,
        (
          external_balance_gs_pct_gdp_lag1y -
            balance_lag_mean
        ) /
          balance_lag_sd,
        NA_real_
      ),
    
    country_fe =
      as.factor(
        iso3
      )
  )


pre_mech <- pre_mech |>
  dplyr::mutate(
    country_fe =
      as.factor(
        iso3
      )
  )


# ============================================================
# 9. EXACT MECHANISM-KEY GATE
# ============================================================

pre_ready <- pre_mech |>
  dplyr::filter(
    model_ready_balance == 1L
  )

post_ready <- post_mech |>
  dplyr::filter(
    model_ready_balance == 1L
  )


if (
  nrow(pre_ready) != 5520L ||
  nrow(post_ready) != 5520L
) {
  stop(
    "Mechanism support must be 5520 rows on both sides."
  )
}


pre_keys <- pre_ready |>
  dplyr::select(
    iso3,
    date
  )

post_keys <- post_ready |>
  dplyr::select(
    iso3,
    date
  )


pre_only_keys <- dplyr::anti_join(
  pre_keys,
  post_keys,
  by = c(
    "iso3",
    "date"
  )
)

post_only_keys <- dplyr::anti_join(
  post_keys,
  pre_keys,
  by = c(
    "iso3",
    "date"
  )
)


if (
  nrow(pre_only_keys) != 0L ||
  nrow(post_only_keys) != 0L
) {
  stop(
    "MECHANISM KEY GATE FAILED."
  )
}


cat("MECHANISM KEY GATE | PASS\n")


# ============================================================
# 10. BUILD INPUT PROVENANCE COMPARISON
# ============================================================

mechanism_keys <- pre_keys


pre_auth_mech <- pre_auth |>
  dplyr::semi_join(
    mechanism_keys,
    by = c(
      "iso3",
      "date"
    )
  )


post_auth_mech <- post_auth |>
  dplyr::semi_join(
    mechanism_keys,
    by = c(
      "iso3",
      "date"
    )
  )


if (
  nrow(pre_auth_mech) != 5520L ||
  nrow(post_auth_mech) != 5520L
) {
  stop(
    "Authoritative panels do not contain all 5520 mechanism keys."
  )
}


cmp0 <- pre_ready |>
  dplyr::select(
    iso3,
    date,
    shock_pre_mech =
      oil_supply_shock_z,
    balance_z_pre_mech =
      external_balance_gs_pct_gdp_z,
    lag1_pre_mech =
      dln_exr_lag1,
    lag2_pre_mech =
      dln_exr_lag2
  ) |>
  dplyr::inner_join(
    pre_auth_mech |>
      dplyr::select(
        iso3,
        date,
        shock_pre_auth =
          oil_supply_shock_z,
        lag1_pre_auth =
          dln_exr_lag1,
        lag2_pre_auth =
          dln_exr_lag2
      ),
    by = c(
      "iso3",
      "date"
    )
  ) |>
  dplyr::inner_join(
    post_ready |>
      dplyr::select(
        iso3,
        date,
        balance_z_post =
          external_balance_gs_pct_gdp_z,
        shock_post_auth =
          oil_supply_shock_z,
        lag1_post_auth =
          dln_exr_lag1,
        lag2_post_auth =
          dln_exr_lag2
      ),
    by = c(
      "iso3",
      "date"
    )
  )


if (nrow(cmp0) != 5520L) {
  stop(
    "Three-way input comparison lost mechanism keys."
  )
}


design_vars <- setdiff(
  names(cmp0),
  c(
    "iso3",
    "date"
  )
)


if (
  !all(
    vapply(
      cmp0[design_vars],
      function(x) all(is.finite(x)),
      logical(1)
    )
  )
) {
  stop(
    "Non-finite value in mechanism design comparison."
  )
}


# ============================================================
# 11. GATE 1:
#     LEGACY MECHANISM PRE -> PRE AUTHORITATIVE
# ============================================================

old_mean <- mean(
  cmp0$shock_pre_mech
)

old_sd <- stats::sd(
  cmp0$shock_pre_mech
)

auth_mean <- mean(
  cmp0$shock_pre_auth
)

auth_sd <- stats::sd(
  cmp0$shock_pre_auth
)


if (
  !is.finite(old_sd) ||
  !is.finite(auth_sd) ||
  old_sd <= 0 ||
  auth_sd <= 0
) {
  stop(
    "Shock standard deviation gate failed."
  )
}


affine_b <-
  old_sd /
  auth_sd

affine_a <-
  old_mean -
  affine_b *
  auth_mean


if (
  !is.finite(affine_a) ||
  !is.finite(affine_b) ||
  affine_b <= 0
) {
  stop(
    "Invalid affine shock mapping."
  )
}


affine_residual <- max(
  abs(
    cmp0$shock_pre_mech -
      (
        affine_a +
          affine_b *
          cmp0$shock_pre_auth
      )
  )
)


balance_z_diff <- max(
  abs(
    cmp0$balance_z_pre_mech -
      cmp0$balance_z_post
  )
)


legacy_pre_lag1_diff <- max(
  abs(
    cmp0$lag1_pre_mech -
      cmp0$lag1_pre_auth
  )
)

legacy_pre_lag2_diff <- max(
  abs(
    cmp0$lag2_pre_mech -
      cmp0$lag2_pre_auth
  )
)


if (
  affine_residual > TOL ||
  balance_z_diff > TOL ||
  legacy_pre_lag1_diff > TOL ||
  legacy_pre_lag2_diff > TOL
) {
  stop(
    paste0(
      "GATE 1 FAILED.\n",
      "affine residual = ",
      affine_residual,
      "\n",
      "balance z diff = ",
      balance_z_diff,
      "\n",
      "lag1 diff = ",
      legacy_pre_lag1_diff,
      "\n",
      "lag2 diff = ",
      legacy_pre_lag2_diff
    )
  )
}


cat("\nGATE 1 | PASS\n")
cat(
  "legacy shock = a + b * PRE authoritative shock\n"
)
cat(
  "a = ",
  format(
    affine_a,
    digits = 17
  ),
  "\n",
  sep = ""
)
cat(
  "b = ",
  format(
    affine_b,
    digits = 17
  ),
  "\n",
  sep = ""
)
cat(
  "max affine residual = ",
  format(
    affine_residual,
    digits = 17
  ),
  "\n",
  sep = ""
)


# ============================================================
# 12. GATE 2:
#     PRE AUTHORITATIVE -> POST AUTHORITATIVE
# ============================================================

prepost_shock_diff <- max(
  abs(
    cmp0$shock_post_auth +
      cmp0$shock_pre_auth
  )
)

prepost_lag1_diff <- max(
  abs(
    cmp0$lag1_post_auth -
      cmp0$lag1_pre_auth
  )
)

prepost_lag2_diff <- max(
  abs(
    cmp0$lag2_post_auth -
      cmp0$lag2_pre_auth
  )
)


if (
  prepost_shock_diff > TOL ||
  prepost_lag1_diff > TOL ||
  prepost_lag2_diff > TOL
) {
  stop(
    paste0(
      "GATE 2 FAILED.\n",
      "shock sign residual = ",
      prepost_shock_diff,
      "\n",
      "lag1 diff = ",
      prepost_lag1_diff,
      "\n",
      "lag2 diff = ",
      prepost_lag2_diff
    )
  )
}


cat("\nGATE 2 | PASS\n")
cat("POST authoritative shock = exact negative of PRE authoritative shock\n")


# ============================================================
# 13. HORIZON INPUT CONTRACT
# ============================================================

make_pre_h <- function(
    h
) {
  
  pre_mech |>
    dplyr::arrange(
      iso3,
      date
    ) |>
    dplyr::group_by(
      iso3
    ) |>
    dplyr::mutate(
      y_h =
        dplyr::lead(
          external_balance_gs_pct_gdp_z,
          n = h
        )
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


make_post_h <- function(
    h
) {
  
  post_mech |>
    dplyr::arrange(
      iso3,
      date
    ) |>
    dplyr::group_by(
      iso3
    ) |>
    dplyr::mutate(
      y_h =
        dplyr::lead(
          external_balance_gs_pct_gdp_z,
          n = h
        )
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


audit_one_h <- function(
    h
) {
  
  pre_h <- make_pre_h(
    h
  )
  
  post_h <- make_post_h(
    h
  )
  
  
  pre_k <- pre_h |>
    dplyr::select(
      iso3,
      date
    )
  
  post_k <- post_h |>
    dplyr::select(
      iso3,
      date
    )
  
  
  pre_only <- dplyr::anti_join(
    pre_k,
    post_k,
    by = c(
      "iso3",
      "date"
    )
  )
  
  post_only <- dplyr::anti_join(
    post_k,
    pre_k,
    by = c(
      "iso3",
      "date"
    )
  )
  
  
  if (
    nrow(pre_only) != 0L ||
    nrow(post_only) != 0L
  ) {
    stop(
      "Horizon key mismatch at h = ",
      h
    )
  }
  
  
  cmp_h <- pre_h |>
    dplyr::select(
      iso3,
      date,
      y_pre = y_h,
      old_shock = oil_supply_shock_z,
      old_lag1 = dln_exr_lag1,
      old_lag2 = dln_exr_lag2
    ) |>
    dplyr::inner_join(
      post_h |>
        dplyr::select(
          iso3,
          date,
          y_post = y_h,
          post_shock = oil_supply_shock_z,
          post_lag1 = dln_exr_lag1,
          post_lag2 = dln_exr_lag2
        ),
      by = c(
        "iso3",
        "date"
      )
    ) |>
    dplyr::inner_join(
      pre_auth |>
        dplyr::select(
          iso3,
          date,
          pre_auth_shock =
            oil_supply_shock_z,
          pre_auth_lag1 =
            dln_exr_lag1,
          pre_auth_lag2 =
            dln_exr_lag2
        ),
      by = c(
        "iso3",
        "date"
      )
    )
  
  
  if (
    nrow(cmp_h) !=
    nrow(pre_h)
  ) {
    stop(
      "Horizon comparison lost rows at h = ",
      h
    )
  }
  
  
  numeric_cols <- setdiff(
    names(cmp_h),
    c(
      "iso3",
      "date"
    )
  )
  
  
  finite_pass <- all(
    vapply(
      cmp_h[numeric_cols],
      function(x) all(is.finite(x)),
      logical(1)
    )
  )
  
  
  b_h <-
    stats::sd(
      cmp_h$old_shock
    ) /
    stats::sd(
      cmp_h$pre_auth_shock
    )
  
  
  a_h <-
    mean(
      cmp_h$old_shock
    ) -
    b_h *
    mean(
      cmp_h$pre_auth_shock
    )
  
  
  tibble::tibble(
    horizon = h,
    
    n_obs =
      nrow(cmp_h),
    
    n_countries =
      dplyr::n_distinct(
        cmp_h$iso3
      ),
    
    first_date =
      min(
        cmp_h$date
      ),
    
    last_date =
      max(
        cmp_h$date
      ),
    
    pre_only_keys =
      nrow(pre_only),
    
    post_only_keys =
      nrow(post_only),
    
    max_lp_response_diff =
      max(
        abs(
          cmp_h$y_pre -
            cmp_h$y_post
        )
      ),
    
    max_old_pre_lag1_diff =
      max(
        abs(
          cmp_h$old_lag1 -
            cmp_h$pre_auth_lag1
        )
      ),
    
    max_old_pre_lag2_diff =
      max(
        abs(
          cmp_h$old_lag2 -
            cmp_h$pre_auth_lag2
        )
      ),
    
    max_pre_post_lag1_diff =
      max(
        abs(
          cmp_h$pre_auth_lag1 -
            cmp_h$post_lag1
        )
      ),
    
    max_pre_post_lag2_diff =
      max(
        abs(
          cmp_h$pre_auth_lag2 -
            cmp_h$post_lag2
        )
      ),
    
    max_prepost_sign_residual =
      max(
        abs(
          cmp_h$post_shock +
            cmp_h$pre_auth_shock
        )
      ),
    
    max_affine_residual =
      max(
        abs(
          cmp_h$old_shock -
            (
              a_h +
                b_h *
                cmp_h$pre_auth_shock
            )
        )
      ),
    
    b_h =
      b_h,
    
    finite_pass =
      finite_pass
  )
}


horizon_input_audit <- purrr::map_dfr(
  0:12,
  audit_one_h
)


expected_n <-
  5520L -
  20L *
  horizon_input_audit$horizon

expected_last <- seq.Date(
  from =
    as.Date("2023-12-01"),
  by =
    "-1 month",
  length.out =
    13L
)


horizon_gate_pass <-
  all(
    horizon_input_audit$n_obs ==
      expected_n
  ) &&
  all(
    horizon_input_audit$n_countries ==
      20L
  ) &&
  all(
    horizon_input_audit$first_date ==
      as.Date("2001-01-01")
  ) &&
  all(
    horizon_input_audit$last_date ==
      expected_last
  ) &&
  all(
    horizon_input_audit$pre_only_keys ==
      0L
  ) &&
  all(
    horizon_input_audit$post_only_keys ==
      0L
  ) &&
  max(
    horizon_input_audit$max_lp_response_diff
  ) <= TOL &&
  max(
    horizon_input_audit$max_old_pre_lag1_diff
  ) <= TOL &&
  max(
    horizon_input_audit$max_old_pre_lag2_diff
  ) <= TOL &&
  max(
    horizon_input_audit$max_pre_post_lag1_diff
  ) <= TOL &&
  max(
    horizon_input_audit$max_pre_post_lag2_diff
  ) <= TOL &&
  max(
    horizon_input_audit$max_prepost_sign_residual
  ) <= TOL &&
  max(
    horizon_input_audit$max_affine_residual
  ) <= TOL &&
  stats::sd(
    horizon_input_audit$b_h
  ) <= TOL &&
  all(
    horizon_input_audit$finite_pass
  )


if (!horizon_gate_pass) {
  print(
    horizon_input_audit,
    n = 13,
    width = Inf
  )
  
  stop(
    "HORIZON INPUT CONTRACT FAILED."
  )
}


cat("HORIZON INPUT CONTRACT | PASS\n")


# ============================================================
# 14. FORMAL POST ESTIMATION
# ============================================================

run_post_h <- function(
    h
) {
  
  data_h <- make_post_h(
    h
  )
  
  
  model <- fixest::feols(
    y_h ~
      oil_supply_shock_z +
      dln_exr_lag1 +
      dln_exr_lag2 |
      country_fe,
    data =
      data_h,
    vcov =
      ~iso3
  )
  
  
  ci <- stats::confint(
    model,
    level = 0.95
  )
  
  
  if (
    !"oil_supply_shock_z" %in%
    rownames(ci)
  ) {
    stop(
      "Shock CI missing at h = ",
      h
    )
  }
  
  
  out <- broom::tidy(
    model
  ) |>
    dplyr::filter(
      term ==
        "oil_supply_shock_z"
    )
  
  
  if (nrow(out) != 1L) {
    stop(
      "Expected one shock coefficient at h = ",
      h
    )
  }
  
  
  out |>
    dplyr::mutate(
      conf_low_95 =
        ci[
          "oil_supply_shock_z",
          1
        ],
      
      conf_high_95 =
        ci[
          "oil_supply_shock_z",
          2
        ],
      
      horizon =
        as.integer(h),
      
      n_obs =
        as.integer(
          stats::nobs(
            model
          )
        ),
      
      n_countries =
        dplyr::n_distinct(
          data_h$iso3
        ),
      
      first_date =
        min(
          data_h$date
        ),
      
      last_date =
        max(
          data_h$date
        ),
      
      dep_var =
        "external_balance_gs_pct_gdp_z",
      
      model =
        "Mechanism LP: oil supply shock to external balance",
      
      fe =
        "country FE",
      
      vcov_type =
        "country-clustered",
      
      shock_convention =
        paste0(
          "positive oil_supply_shock_z = ",
          "adverse oil-supply contraction"
        )
    )
}


results <- purrr::map_dfr(
  0:12,
  run_post_h
)


if (
  nrow(results) != 13L ||
  !identical(
    as.integer(
      results$horizon
    ),
    0:12
  )
) {
  stop(
    "Formal POST estimation did not return h=0:12."
  )
}


# ============================================================
# 15. READ FROZEN LEGACY IRF
# ============================================================

legacy <- readr::read_csv(
  LEGACY_IRF_FILE,
  show_col_types = FALSE
) |>
  dplyr::mutate(
    horizon =
      as.integer(
        horizon
      ),
    
    first_date =
      as.Date(
        first_date
      ),
    
    last_date =
      as.Date(
        last_date
      )
  ) |>
  dplyr::filter(
    term ==
      "oil_supply_shock_z"
  ) |>
  dplyr::arrange(
    horizon
  )


required_legacy_cols <- c(
  "horizon",
  "estimate",
  "std.error",
  "statistic",
  "p.value",
  "conf_low_95",
  "conf_high_95",
  "n_obs",
  "n_countries",
  "first_date",
  "last_date"
)


require_cols(
  legacy,
  required_legacy_cols,
  "Legacy IRF"
)


if (
  nrow(legacy) != 13L ||
  !identical(
    legacy$horizon,
    0:12
  )
) {
  stop(
    "Legacy IRF horizon contract failed."
  )
}


# ============================================================
# 16. GATE 3:
#     LEGACY RESULT -> FORMAL POST RESULT
# ============================================================
#
# Frozen input relationship:
#
#   shock_legacy = a + b * shock_PRE
#   shock_POST   = - shock_PRE
#
# Therefore:
#
#   shock_legacy = a - b * shock_POST
#
# Because the actual legacy regression estimates the shock
# MAIN EFFECT and includes country fixed effects, the constant
# term a is absorbed.
#
# Required result mapping:
#
#   beta_POST = -b * beta_legacy
#   SE_POST   =  b * SE_legacy
#   t_POST    = -t_legacy
#   p_POST    =  p_legacy
#
#   CI_low_POST  = -b * CI_high_legacy
#   CI_high_POST = -b * CI_low_legacy
#
# b is taken ONLY from frozen input data.
# ============================================================

post_cmp <- results |>
  dplyr::transmute(
    horizon,
    
    post_estimate =
      estimate,
    
    post_se =
      std.error,
    
    post_stat =
      statistic,
    
    post_p =
      p.value,
    
    post_ci_low =
      conf_low_95,
    
    post_ci_high =
      conf_high_95,
    
    post_n =
      n_obs,
    
    post_countries =
      n_countries,
    
    post_first =
      first_date,
    
    post_last =
      last_date
  )


legacy_cmp <- legacy |>
  dplyr::transmute(
    horizon,
    
    legacy_estimate =
      estimate,
    
    legacy_se =
      std.error,
    
    legacy_stat =
      statistic,
    
    legacy_p =
      p.value,
    
    legacy_ci_low =
      conf_low_95,
    
    legacy_ci_high =
      conf_high_95,
    
    legacy_n =
      n_obs,
    
    legacy_countries =
      n_countries,
    
    legacy_first =
      first_date,
    
    legacy_last =
      last_date
  )


result_gate <- dplyr::left_join(
  post_cmp,
  legacy_cmp,
  by = "horizon"
) |>
  dplyr::mutate(
    diff_estimate =
      abs(
        post_estimate +
          affine_b *
          legacy_estimate
      ),
    
    diff_se =
      abs(
        post_se -
          affine_b *
          legacy_se
      ),
    
    diff_stat =
      abs(
        post_stat +
          legacy_stat
      ),
    
    diff_p =
      abs(
        post_p -
          legacy_p
      ),
    
    diff_ci_low =
      abs(
        post_ci_low +
          affine_b *
          legacy_ci_high
      ),
    
    diff_ci_high =
      abs(
        post_ci_high +
          affine_b *
          legacy_ci_low
      ),
    
    n_match =
      post_n ==
      legacy_n,
    
    countries_match =
      post_countries ==
      legacy_countries,
    
    first_match =
      post_first ==
      legacy_first,
    
    last_match =
      post_last ==
      legacy_last,
    
    row_pass =
      diff_estimate <= TOL &
      diff_se <= TOL &
      diff_stat <= TOL &
      diff_p <= TOL &
      diff_ci_low <= TOL &
      diff_ci_high <= TOL &
      n_match &
      countries_match &
      first_match &
      last_match
  )


max_result_estimate_diff <-
  max(
    result_gate$diff_estimate
  )

max_result_se_diff <-
  max(
    result_gate$diff_se
  )

max_result_stat_diff <-
  max(
    result_gate$diff_stat
  )

max_result_p_diff <-
  max(
    result_gate$diff_p
  )

max_result_ci_low_diff <-
  max(
    result_gate$diff_ci_low
  )

max_result_ci_high_diff <-
  max(
    result_gate$diff_ci_high
  )


legacy_result_pass <- all(
  result_gate$row_pass
)


cat("\n============================================================\n")
cat("GATE 3: LEGACY RESULT -> FORMAL POST RESULT\n")
cat("============================================================\n")

cat(
  "b from frozen inputs = ",
  format(
    affine_b,
    digits = 17
  ),
  "\n",
  sep = ""
)

cat(
  "max estimate residual = ",
  format(
    max_result_estimate_diff,
    digits = 17
  ),
  "\n",
  sep = ""
)

cat(
  "max SE residual       = ",
  format(
    max_result_se_diff,
    digits = 17
  ),
  "\n",
  sep = ""
)

cat(
  "max statistic residual= ",
  format(
    max_result_stat_diff,
    digits = 17
  ),
  "\n",
  sep = ""
)

cat(
  "max p residual        = ",
  format(
    max_result_p_diff,
    digits = 17
  ),
  "\n",
  sep = ""
)

cat(
  "max CI-low residual   = ",
  format(
    max_result_ci_low_diff,
    digits = 17
  ),
  "\n",
  sep = ""
)

cat(
  "max CI-high residual  = ",
  format(
    max_result_ci_high_diff,
    digits = 17
  ),
  "\n",
  sep = ""
)


if (!legacy_result_pass) {
  
  print(
    result_gate |>
      dplyr::filter(
        !row_pass
      ),
    n = 13,
    width = Inf
  )
  
  stop(
    paste0(
      "GATE 3 FAILED.\n",
      "No formal revision output was written."
    )
  )
}


cat("GATE 3 | PASS\n")


# ============================================================
# 17. FORMAL h = 11 RESULT
# ============================================================

h11 <- results |>
  dplyr::filter(
    horizon == 11L
  ) |>
  dplyr::select(
    horizon,
    estimate,
    std.error,
    statistic,
    p.value,
    conf_low_95,
    conf_high_95,
    n_obs,
    n_countries,
    first_date,
    last_date
  )


cat("\n============================================================\n")
cat("FORMAL POST h = 11 RESULT\n")
cat("============================================================\n")

print(
  h11,
  width = Inf
)


# ============================================================
# 18. IDENTITY-SAFE WRITER
# ============================================================

prepare_csv_candidate <- function(
    x,
    target
) {
  
  dir.create(
    dirname(target),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  
  tmp <- tempfile(
    pattern =
      paste0(
        basename(target),
        ".candidate."
      ),
    tmpdir =
      dirname(target),
    fileext =
      ".tmp"
  )
  
  
  readr::write_csv(
    x,
    tmp
  )
  
  
  proposed_sha <- sha256_file(
    tmp
  )
  
  
  if (file.exists(target)) {
    
    existing_sha <- sha256_file(
      target
    )
    
    if (
      !identical(
        existing_sha,
        proposed_sha
      )
    ) {
      
      unlink(
        tmp
      )
      
      stop(
        paste0(
          "IDENTITY-SAFE WRITE REFUSED.\n",
          "Existing target differs from proposed output:\n",
          target,
          "\nExisting SHA: ",
          existing_sha,
          "\nProposed SHA: ",
          proposed_sha
        )
      )
    }
    
    
    return(
      list(
        target =
          target,
        tmp =
          tmp,
        sha =
          proposed_sha,
        exists =
          TRUE
      )
    )
  }
  
  
  list(
    target =
      target,
    tmp =
      tmp,
    sha =
      proposed_sha,
    exists =
      FALSE
  )
}


commit_candidate <- function(
    candidate
) {
  
  on.exit(
    {
      if (
        file.exists(
          candidate$tmp
        )
      ) {
        unlink(
          candidate$tmp
        )
      }
    },
    add = TRUE
  )
  
  
  if (candidate$exists) {
    
    final_sha <- sha256_file(
      candidate$target
    )
    
    if (
      !identical(
        final_sha,
        candidate$sha
      )
    ) {
      stop(
        "Existing output changed after preflight."
      )
    }
    
    
    return(
      list(
        action =
          "VERIFIED_EXISTING_IDENTICAL",
        sha =
          final_sha
      )
    )
  }
  
  
  ok <- file.rename(
    candidate$tmp,
    candidate$target
  )
  
  
  if (!isTRUE(ok)) {
    stop(
      "Could not create output: ",
      candidate$target
    )
  }
  
  
  final_sha <- sha256_file(
    candidate$target
  )
  
  
  if (
    !identical(
      final_sha,
      candidate$sha
    )
  ) {
    stop(
      "Post-write SHA verification failed."
    )
  }
  
  
  list(
    action =
      "CREATED_NEW",
    sha =
      final_sha
  )
}


# ============================================================
# 19. PREPARE FORMAL IRF
# ============================================================

irf_candidate <- prepare_csv_candidate(
  results,
  OUTPUT_IRF
)


# ============================================================
# 20. DETERMINISTIC AUDIT RECORD
# ============================================================

audit <- tibble::tibble(
  run_id =
    "R2_6_external_balance_mechanism_post",
  
  producer_file =
    SCRIPT_REL,
  
  producer_sha256 =
    producer_sha,
  
  R_version =
    paste0(
      R.version$major,
      ".",
      R.version$minor
    ),
  
  fixest_version =
    as.character(
      utils::packageVersion(
        "fixest"
      )
    ),
  
  legacy_script_file =
    LEGACY_SCRIPT_REL,
  
  legacy_script_sha256 =
    legacy_script_sha,
  
  legacy_formula =
    paste0(
      "y_h ~ oil_supply_shock_z + ",
      "dln_exr_lag1 + dln_exr_lag2 | country_fe"
    ),
  
  legacy_vcov =
    "~iso3",
  
  legacy_explicit_ssc =
    FALSE,
  
  pre_mechanism_file =
    PRE_MECH_REL,
  
  pre_mechanism_sha256 =
    pre_mech_sha,
  
  pre_authoritative_file =
    PRE_AUTH_REL,
  
  pre_authoritative_sha256 =
    pre_auth_sha,
  
  post_authoritative_file =
    POST_AUTH_REL,
  
  post_authoritative_sha256 =
    post_auth_sha,
  
  external_balance_file =
    BALANCE_REL,
  
  external_balance_sha256 =
    balance_sha,
  
  legacy_irf_file =
    LEGACY_IRF_REL,
  
  legacy_irf_sha256 =
    legacy_irf_sha,
  
  tolerance =
    TOL,
  
  mechanism_n =
    nrow(
      post_ready
    ),
  
  mechanism_n_countries =
    dplyr::n_distinct(
      post_ready$iso3
    ),
  
  mechanism_first_date =
    min(
      post_ready$date
    ),
  
  mechanism_last_date =
    max(
      post_ready$date
    ),
  
  affine_intercept_a =
    affine_a,
  
  affine_scale_b =
    affine_b,
  
  affine_max_residual =
    affine_residual,
  
  external_balance_z_max_diff =
    balance_z_diff,
  
  legacy_pre_lag1_max_diff =
    legacy_pre_lag1_diff,
  
  legacy_pre_lag2_max_diff =
    legacy_pre_lag2_diff,
  
  prepost_shock_sign_max_residual =
    prepost_shock_diff,
  
  prepost_lag1_max_diff =
    prepost_lag1_diff,
  
  prepost_lag2_max_diff =
    prepost_lag2_diff,
  
  horizon_max_lp_response_diff =
    max(
      horizon_input_audit$
        max_lp_response_diff
    ),
  
  horizon_max_affine_residual =
    max(
      horizon_input_audit$
        max_affine_residual
    ),
  
  horizon_b_min =
    min(
      horizon_input_audit$b_h
    ),
  
  horizon_b_max =
    max(
      horizon_input_audit$b_h
    ),
  
  horizon_b_sd =
    stats::sd(
      horizon_input_audit$b_h
    ),
  
  gate_1_input_provenance_pass =
    TRUE,
  
  gate_2_prepost_sign_pass =
    TRUE,
  
  gate_3_legacy_result_mapping_pass =
    legacy_result_pass,
  
  result_max_estimate_residual =
    max_result_estimate_diff,
  
  result_max_se_residual =
    max_result_se_diff,
  
  result_max_statistic_residual =
    max_result_stat_diff,
  
  result_max_p_residual =
    max_result_p_diff,
  
  result_max_ci_low_residual =
    max_result_ci_low_diff,
  
  result_max_ci_high_residual =
    max_result_ci_high_diff,
  
  output_irf_file =
    OUTPUT_IRF_REL,
  
  output_irf_sha256 =
    irf_candidate$sha,
  
  output_audit_file =
    OUTPUT_AUDIT_REL,
  
  output_audit_sha256_policy =
    paste0(
      "Final audit SHA256 is printed after write; ",
      "it is not embedded in the audit itself to avoid self-reference."
    )
)


audit_candidate <- prepare_csv_candidate(
  audit,
  OUTPUT_AUDIT
)


# ============================================================
# 21. COMMIT ONLY AFTER ALL GATES PASS
# ============================================================

irf_write <- commit_candidate(
  irf_candidate
)

audit_write <- commit_candidate(
  audit_candidate
)


# ============================================================
# 22. FINAL REPORT
# ============================================================

cat("\n============================================================\n")
cat("R2.6 EXTERNAL-BALANCE POST REFRESH | PASS\n")
cat("============================================================\n")

cat("Input identity gate             | PASS\n")
cat("Legacy model-formula gate       | PASS\n")
cat("Duplicate-key gate              | PASS\n")
cat("Gate 1 input provenance         | PASS\n")
cat("Gate 2 PRE->POST sign           | PASS\n")
cat("Horizon input contract          | PASS\n")
cat("Gate 3 legacy-result mapping    | PASS\n")

cat("\nAffine input mapping:\n")
cat(
  "a = ",
  format(
    affine_a,
    digits = 17
  ),
  "\n",
  sep = ""
)
cat(
  "b = ",
  format(
    affine_b,
    digits = 17
  ),
  "\n",
  sep = ""
)

cat("\nIRF write action:\n")
cat(
  irf_write$action,
  "\n"
)

cat(
  "IRF SHA256:\n",
  irf_write$sha,
  "\n",
  sep = ""
)

cat("\nAudit write action:\n")
cat(
  audit_write$action,
  "\n"
)

cat(
  "Audit SHA256:\n",
  audit_write$sha,
  "\n",
  sep = ""
)

cat("\nProducer SHA256:\n")
cat(
  producer_sha,
  "\n",
  sep = ""
)

cat(
  "fixest version:\n",
  as.character(
    utils::packageVersion(
      "fixest"
    )
  ),
  "\n",
  sep = ""
)

cat("============================================================\n")