# ============================================================
# 01_clean_exchange_rates_ifs.py
# Clean monthly exchange-rate data from IMF IFS
# Target series: XDC_USD.EOP_RT.M
# Input format: monthly columns like 2000-M01
# ============================================================

from pathlib import Path
import re
import pandas as pd
import numpy as np


PROJECT_ROOT = Path(__file__).resolve().parents[1]


RAW_FILE = PROJECT_ROOT / "data" / "raw_data" / "exchange_rates_ifs_raw.csv"
OUT_FILE = PROJECT_ROOT / "data" / "clean_data" / "exchange_rates_monthly_clean.csv"
COVERAGE_FILE = PROJECT_ROOT / "results" / "tables" / "exchange_rates_coverage_check.csv"

TARGET_SERIES_SUFFIX = "XDC_USD.EOP_RT.M"

TARGET_ISOS = [
    "AUS", "BRA", "CAN", "CHL", "COL",
    "GBR", "IDN", "IND", "JPN", "KAZ",
    "KOR", "MEX", "NOR", "NZL", "PER",
    "PHL", "POL", "THA", "TUR", "ZAF"
]

COUNTRY_MAP = {
    "AUS": "Australia",
    "BRA": "Brazil",
    "CAN": "Canada",
    "CHL": "Chile",
    "COL": "Colombia",
    "GBR": "United Kingdom",
    "IDN": "Indonesia",
    "IND": "India",
    "JPN": "Japan",
    "KAZ": "Kazakhstan",
    "KOR": "South Korea",
    "MEX": "Mexico",
    "NOR": "Norway",
    "NZL": "New Zealand",
    "PER": "Peru",
    "PHL": "Philippines",
    "POL": "Poland",
    "THA": "Thailand",
    "TUR": "Türkiye",
    "ZAF": "South Africa",
}


def main() -> None:
    OUT_FILE.parent.mkdir(parents=True, exist_ok=True)
    COVERAGE_FILE.parent.mkdir(parents=True, exist_ok=True)

    if not RAW_FILE.exists():
        raise FileNotFoundError(f"Raw file not found: {RAW_FILE}")

    df = pd.read_csv(RAW_FILE)
    df.columns = [str(c).strip() for c in df.columns]

    print("=" * 70)
    print("Reading raw file:")
    print(RAW_FILE)
    print(f"Raw shape: {df.shape}")
    print(f"Total columns: {len(df.columns)}")
    print("=" * 70)

    if "SERIES_CODE" not in df.columns:
        raise ValueError("Cannot find SERIES_CODE column in IFS raw file.")

    df["SERIES_CODE"] = df["SERIES_CODE"].astype(str).str.strip()

    df = df[df["SERIES_CODE"].str.endswith(TARGET_SERIES_SUFFIX)].copy()

    if df.empty:
        raise ValueError(f"No rows found for target series: {TARGET_SERIES_SUFFIX}")

    df["iso3"] = df["SERIES_CODE"].str.extract(r"^([A-Z]{3})\.", expand=False)
    df["country"] = df["iso3"].map(COUNTRY_MAP)

    df = df[df["iso3"].isin(TARGET_ISOS)].copy()

    missing_isos = sorted(set(TARGET_ISOS) - set(df["iso3"].dropna().unique()))
    if missing_isos:
        raise ValueError(f"Missing target countries in IFS raw data: {missing_isos}")

    print(f"Target series: {TARGET_SERIES_SUFFIX}")
    print(f"Target countries expected: {len(TARGET_ISOS)}")
    print(f"Rows after target-series and country filter: {len(df)}")
    print(f"Countries after filter: {df['iso3'].nunique()}")
    print("Countries:", sorted(df["iso3"].dropna().unique().tolist()))

    id_cols = ["iso3", "country", "SERIES_CODE"]

    date_cols = [
        c for c in df.columns
        if c not in id_cols and re.match(r"^\d{4}-M\d{2}$", str(c).strip())
    ]

    print(f"Detected monthly columns: {len(date_cols)}")
    print("First 10 date_cols:", date_cols[:10])
    print("Last 10 date_cols:", date_cols[-10:])

    if len(date_cols) == 0:
        raise ValueError(
            "No IMF IFS monthly columns detected. "
            "Expected column names like 2000-M01, 2000-M02, etc."
        )

    long_df = df.melt(
        id_vars=id_cols,
        value_vars=date_cols,
        var_name="date",
        value_name="exr_usd"
    )

    long_df["date"] = pd.to_datetime(
        long_df["date"].astype(str).str.replace("M", "", regex=False),
        format="%Y-%m",
        errors="coerce"
    )

    long_df["exr_usd"] = pd.to_numeric(long_df["exr_usd"], errors="coerce")

    sample_start = pd.Timestamp("2000-01-01")
    sample_end = pd.Timestamp("2025-12-01")

    long_df = long_df[
        (long_df["date"] >= sample_start) &
        (long_df["date"] <= sample_end)
    ].copy()

    long_df = long_df.sort_values(["iso3", "date"]).reset_index(drop=True)

    long_df["ln_exr"] = np.where(
        long_df["exr_usd"] > 0,
        np.log(long_df["exr_usd"]),
        np.nan
    )

    long_df["dln_exr"] = long_df.groupby("iso3")["ln_exr"].diff()

    long_df = long_df[[
        "date",
        "iso3",
        "country",
        "exr_usd",
        "ln_exr",
        "dln_exr"
    ]]

    coverage = (
        long_df.groupby(["iso3", "country"], as_index=False)
        .agg(
            n_months=("exr_usd", "size"),
            nonmissing_months=("exr_usd", "count"),
            missing_months=("exr_usd", lambda x: x.isna().sum())
        )
    )

    date_range = (
        long_df[long_df["exr_usd"].notna()]
        .groupby(["iso3", "country"], as_index=False)
        .agg(
            start_date=("date", "min"),
            end_date=("date", "max")
        )
    )

    coverage = coverage.merge(date_range, on=["iso3", "country"], how="left")

    n_expected = (
        (sample_end.year - sample_start.year) * 12
        + (sample_end.month - sample_start.month)
        + 1
    )

    coverage["expected_months"] = n_expected
    rate_col = f"coverage_rate_{sample_start.year}_{sample_end.year}"
    coverage[rate_col] = coverage["nonmissing_months"] / n_expected
    coverage = coverage.sort_values([rate_col, "iso3"])

    long_df.to_csv(OUT_FILE, index=False, encoding="utf-8-sig")
    coverage.to_csv(COVERAGE_FILE, index=False, encoding="utf-8-sig")

    print("=" * 70)
    print("Done.")
    print("Cleaned exchange-rate data saved to:")
    print(OUT_FILE)
    print("Coverage check saved to:")
    print(COVERAGE_FILE)
    print(f"Rows saved: {len(long_df)}")
    print(f"Countries saved: {long_df['iso3'].nunique()}")
    print(f"Sample window: {sample_start.date()} to {sample_end.date()}")
    print("=" * 70)


if __name__ == "__main__":
    main()