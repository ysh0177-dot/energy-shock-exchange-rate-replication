# -*- coding: utf-8 -*-

"""
R2.6 POST refresh of Supplementary Figure S05:
Leave-one-country-out stability envelope for Model B1.

IMPORTANT
---------
This script preserves the original manuscript figure style.

It does NOT:
- estimate or re-estimate any model;
- alter any coefficient;
- alter any standard error;
- smooth or interpolate any series;
- generate econometric data;
- redesign the original figure.

It reads the CURRENT authoritative leave-one-country-out result table:

    results/tables/
    panel_lp_model_b1_leave_one_country_out_full.csv

It verifies the R2.6 PRE -> POST sign mapping against:

    results/tables/
    panel_lp_model_b1_leave_one_country_out_full_pre_reference.csv

Outputs are written to:

    results/figures/
    figure_f1_leave_one_out_model_b1.*

The historical/original figure files are not overwritten.
"""

from pathlib import Path
import hashlib

import matplotlib

matplotlib.use("Agg")

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from matplotlib.ticker import FuncFormatter


# ============================================================
# 1. Project root
# ============================================================

ROOT = Path(__file__).resolve().parents[1]


# ============================================================
# 2. Frozen input paths
# ============================================================

CURRENT_LOO_FILE = (
    ROOT
    / "results"
    / "tables"
    / "panel_lp_model_b1_leave_one_country_out_full.csv"
)

PRE_LOO_FILE = (
    ROOT
    / "results"
    / "tables"
    / "panel_lp_model_b1_leave_one_country_out_full_pre_reference.csv"
)


# Frozen identities already independently verified
EXPECTED_CURRENT_SHA256 = (
    "9bc149040dd7597ec4fec5aea4f266ada5f4568782a1b4250e4563d53831232b"
)

EXPECTED_PRE_SHA256 = (
    "761e064c9041b13a393af96faba2c1ef7ea76fc73a9d5ee8a1cd59f0f664fb1d"
)


# ============================================================
# 3. Output
# ============================================================

OUT_DIR = ROOT / "results" / "figures"

OUT_DIR.mkdir(
    parents=True,
    exist_ok=True,
)

OUT_BASE = (
    OUT_DIR
    / "figure_f1_leave_one_out_model_b1"
)


TERM_B1 = "oil_supply_z_x_exposure_lag1y_z"
KEY_H = 11
DPI = 600


# ============================================================
# 4. Original manuscript typography
# ============================================================

plt.rcParams.update(
    {
        "font.family": "sans-serif",
        "font.sans-serif": [
            "Arial",
            "DejaVu Sans",
        ],
        "svg.fonttype": "none",
        "font.size": 7.15,
        "axes.labelsize": 7.65,
        "axes.titlesize": 8.0,
        "xtick.labelsize": 6.9,
        "ytick.labelsize": 6.9,
        "legend.fontsize": 6.35,
        "legend.frameon": False,
        "axes.linewidth": 0.65,
        "axes.unicode_minus": False,
        "pdf.fonttype": 42,
        "ps.fonttype": 42,
    }
)


# ============================================================
# 5. Original manuscript palette
#
# Exact values retained from the historical plotting script.
# ============================================================

COLORS = {
    "band": "#ffd3d4",
    "band_inner": "#f2a9ad",
    "band_edge": "#8bcaf5",
    "bar": "#d6edfd",
    "anchor": "#fff0f1",
    "median": "#4b94c7",
    "norway": "#c83e4b",
    "grid": "#e7eaef",
    "zero": "#777777",
    "text": "#222222",
    "muted": "#666666",
    "axis": "#3f3f3f",
    "label_bg": "#ffffff",
}


# ============================================================
# 6. SHA utilities
# ============================================================

def sha256_file(path: Path) -> str:
    h = hashlib.sha256()

    with path.open("rb") as f:
        for chunk in iter(
            lambda: f.read(1024 * 1024),
            b"",
        ):
            h.update(chunk)

    return h.hexdigest()


def verify_sha(
    path: Path,
    expected_sha: str,
    label: str,
) -> None:

    if not path.exists():
        raise FileNotFoundError(
            f"{label} not found:\n{path}"
        )

    observed = sha256_file(path)

    if observed.lower() != expected_sha.lower():
        raise RuntimeError(
            f"{label} SHA256 mismatch.\n"
            f"Expected: {expected_sha}\n"
            f"Observed: {observed}\n"
            f"Path: {path}"
        )

    print(
        f"{label} SHA256 | PASS"
    )

    print(
        observed
    )


# ============================================================
# 7. Data readers
# ============================================================

def read_raw_loo(
    path: Path,
) -> pd.DataFrame:

    if not path.exists():
        raise FileNotFoundError(path)

    df = pd.read_csv(path)

    required = [
        "excluded_iso",
        "horizon",
        "term",
        "estimate",
        "std_error",
    ]

    missing = [
        col
        for col in required
        if col not in df.columns
    ]

    if missing:
        raise ValueError(
            f"{path.name} missing columns: {missing}"
        )

    df = df.loc[
        df["term"].eq(TERM_B1),
        required,
    ].copy()

    df["excluded_iso"] = (
        df["excluded_iso"]
        .astype(str)
    )

    df["horizon"] = pd.to_numeric(
        df["horizon"],
        errors="coerce",
    )

    df["estimate"] = pd.to_numeric(
        df["estimate"],
        errors="coerce",
    )

    df["std_error"] = pd.to_numeric(
        df["std_error"],
        errors="coerce",
    )

    df = df.dropna(
        subset=[
            "excluded_iso",
            "horizon",
            "estimate",
            "std_error",
        ]
    ).copy()

    df["horizon"] = (
        df["horizon"]
        .astype(int)
    )

    df = (
        df
        .sort_values(
            [
                "excluded_iso",
                "horizon",
            ]
        )
        .reset_index(
            drop=True
        )
    )

    if df.empty:
        raise ValueError(
            f"No leave-one-out rows found for term: {TERM_B1}"
        )

    return df


def read_leave_one_out() -> pd.DataFrame:

    df = read_raw_loo(
        CURRENT_LOO_FILE
    )

    # Preserve the exact plotting columns used by the
    # historical producer.
    return df[
        [
            "excluded_iso",
            "horizon",
            "term",
            "estimate",
        ]
    ].copy()


# ============================================================
# 8. R2.6 PRE -> POST audit
# ============================================================

def audit_pre_post_sign_mapping(
    pre: pd.DataFrame,
    current: pd.DataFrame,
) -> None:

    keys = [
        "excluded_iso",
        "horizon",
        "term",
    ]

    pre_dup = int(
        pre.duplicated(
            keys
        ).sum()
    )

    cur_dup = int(
        current.duplicated(
            keys
        ).sum()
    )

    if pre_dup != 0:
        raise RuntimeError(
            f"PRE duplicate keys: {pre_dup}"
        )

    if cur_dup != 0:
        raise RuntimeError(
            f"CURRENT duplicate keys: {cur_dup}"
        )

    cmp = (
        pre[
            keys
            + [
                "estimate",
                "std_error",
            ]
        ]
        .rename(
            columns={
                "estimate": "pre_estimate",
                "std_error": "pre_std_error",
            }
        )
        .merge(
            current[
                keys
                + [
                    "estimate",
                    "std_error",
                ]
            ].rename(
                columns={
                    "estimate": "cur_estimate",
                    "std_error": "cur_std_error",
                }
            ),
            on=keys,
            how="outer",
            indicator=True,
        )
    )

    pre_only = int(
        (
            cmp["_merge"]
            == "left_only"
        ).sum()
    )

    current_only = int(
        (
            cmp["_merge"]
            == "right_only"
        ).sum()
    )

    both = (
        cmp.loc[
            cmp["_merge"]
            == "both"
        ]
        .copy()
    )

    both[
        "estimate_sign_residual"
    ] = (
        both["cur_estimate"]
        + both["pre_estimate"]
    )

    both[
        "se_residual"
    ] = (
        both["cur_std_error"]
        - both["pre_std_error"]
    )

    max_estimate_residual = float(
        both[
            "estimate_sign_residual"
        ]
        .abs()
        .max()
    )

    max_se_residual = float(
        both[
            "se_residual"
        ]
        .abs()
        .max()
    )

    print(
        "\n============================================================"
    )

    print(
        "LOO PRE -> CURRENT SIGN AUDIT"
    )

    print(
        "============================================================"
    )

    print(
        "PRE rows     |",
        len(pre),
    )

    print(
        "CURRENT rows |",
        len(current),
    )

    print(
        "MATCH rows   |",
        len(both),
    )

    print(
        "PRE only     |",
        pre_only,
    )

    print(
        "CURRENT only |",
        current_only,
    )

    print()

    print(
        "max |CURRENT estimate + PRE estimate| =",
        max_estimate_residual,
    )

    print(
        "max |CURRENT SE - PRE SE|             =",
        max_se_residual,
    )

    if pre_only != 0:
        raise RuntimeError(
            "R2.6 sign audit failed: PRE-only rows found."
        )

    if current_only != 0:
        raise RuntimeError(
            "R2.6 sign audit failed: CURRENT-only rows found."
        )

    if max_estimate_residual != 0.0:
        raise RuntimeError(
            "R2.6 sign audit failed: "
            "CURRENT estimate is not exact negative of PRE estimate."
        )

    if max_se_residual != 0.0:
        raise RuntimeError(
            "R2.6 sign audit failed: "
            "CURRENT SE differs from PRE SE."
        )

    print(
        "R2.6 LOO SIGN MAPPING | PASS"
    )

    print(
        "============================================================"
    )


# ============================================================
# 9. Historical figure calculations
# ============================================================

def build_envelope(
    loo: pd.DataFrame,
) -> pd.DataFrame:

    env = (
        loo
        .groupby(
            "horizon"
        )[
            "estimate"
        ]
        .agg(
            min_estimate="min",
            max_estimate="max",
            median_estimate="median",
            mean_estimate="mean",
            p10=lambda x: np.nanpercentile(
                x,
                10,
            ),
            p90=lambda x: np.nanpercentile(
                x,
                90,
            ),
        )
        .reset_index()
        .sort_values(
            "horizon"
        )
    )

    env[
        "range_estimate"
    ] = (
        env["max_estimate"]
        - env["min_estimate"]
    )

    return env


def yfmt(
    x,
    _pos,
):
    return f"{x:.4f}"


def padded_ylim(
    *series: pd.Series,
    pad_ratio: float = 0.14,
) -> tuple[float, float]:

    vals = pd.concat(
        [
            s.dropna()
            for s in series
            if not s.dropna().empty
        ]
    )

    lo = min(
        float(
            vals.min()
        ),
        0.0,
    )

    hi = max(
        float(
            vals.max()
        ),
        0.0,
    )

    span = hi - lo

    if span <= 0:
        span = max(
            abs(lo),
            abs(hi),
            0.001,
        )

    return (
        lo - span * pad_ratio,
        hi + span * pad_ratio,
    )


def style_axis(
    ax,
) -> None:

    ax.axhline(
        0,
        color=COLORS["zero"],
        linewidth=0.72,
        linestyle=(
            0,
            (
                3,
                2,
            ),
        ),
        zorder=0,
    )

    ax.grid(
        axis="y",
        color=COLORS["grid"],
        linewidth=0.52,
        zorder=0,
    )

    ax.grid(
        axis="x",
        visible=False,
    )

    for spine in [
        "top",
        "right",
    ]:
        ax.spines[
            spine
        ].set_visible(
            False
        )

    for spine in [
        "left",
        "bottom",
    ]:
        ax.spines[
            spine
        ].set_color(
            COLORS["axis"]
        )

        ax.spines[
            spine
        ].set_linewidth(
            0.68
        )

    ax.tick_params(
        axis="both",
        colors=COLORS["text"],
        width=0.65,
        length=2.8,
        pad=2,
    )

    ax.yaxis.set_major_formatter(
        FuncFormatter(
            yfmt
        )
    )


def add_direct_label(
    ax,
    x,
    y,
    text,
    color,
    dx=0.10,
    dy=0.0,
) -> None:

    ax.text(
        x + dx,
        y + dy,
        text,
        ha="left",
        va="center",
        fontsize=6.8,
        color=color,
        bbox={
            "boxstyle":
                "round,pad=0.13,rounding_size=0.02",
            "facecolor":
                COLORS["label_bg"],
            "edgecolor":
                "none",
            "alpha":
                0.82,
        },
        zorder=7,
    )


# ============================================================
# 10. Main
# ============================================================

def main() -> None:

    print(
        "============================================================"
    )

    print(
        "R2.6 SUPPLEMENTARY FIGURE S05 POST REFRESH"
    )

    print(
        "ORIGINAL MANUSCRIPT STYLE PRESERVED"
    )

    print(
        "============================================================"
    )

    print(
        "PROJECT ROOT |",
        ROOT,
    )

    print()

    # --------------------------------------------------------
    # Frozen input identity
    # --------------------------------------------------------

    verify_sha(
        CURRENT_LOO_FILE,
        EXPECTED_CURRENT_SHA256,
        "CURRENT LOO input",
    )

    verify_sha(
        PRE_LOO_FILE,
        EXPECTED_PRE_SHA256,
        "PRE LOO input",
    )

    # --------------------------------------------------------
    # PRE -> POST audit
    # --------------------------------------------------------

    current_raw = read_raw_loo(
        CURRENT_LOO_FILE
    )

    pre_raw = read_raw_loo(
        PRE_LOO_FILE
    )

    audit_pre_post_sign_mapping(
        pre_raw,
        current_raw,
    )

    # --------------------------------------------------------
    # Plotting data
    # --------------------------------------------------------

    loo = read_leave_one_out()

    envelope = build_envelope(
        loo
    )

    norway = (
        loo.loc[
            loo[
                "excluded_iso"
            ].eq(
                "NOR"
            )
        ]
        .sort_values(
            "horizon"
        )
        .copy()
    )

    # Exact original producer expected 20 exclusions x 13 horizons.
    if len(loo) != 260:
        raise RuntimeError(
            f"Expected 260 LOO rows; observed {len(loo)}."
        )

    horizon_counts = (
        loo
        .groupby(
            "horizon"
        )[
            "excluded_iso"
        ]
        .nunique()
    )

    if (
        horizon_counts.index.tolist()
        != list(range(13))
    ):
        raise RuntimeError(
            "LOO horizons are not exactly 0:12."
        )

    if not (
        horizon_counts
        == 20
    ).all():
        raise RuntimeError(
            "Each LOO horizon must contain exactly 20 excluded-country estimates."
        )

    print(
        "LOO plotting support | 20 countries x 13 horizons | PASS"
    )

    # --------------------------------------------------------
    # h = 11 diagnostics
    # --------------------------------------------------------

    h11 = (
        loo.loc[
            loo[
                "horizon"
            ].eq(
                KEY_H
            ),
            "estimate",
        ]
        .dropna()
    )

    if h11.empty:
        raise RuntimeError(
            f"No leave-one-out estimates found at h = {KEY_H}."
        )

    h11_range = float(
        h11.max()
        - h11.min()
    )

    h11_row = (
        envelope.loc[
            envelope[
                "horizon"
            ].eq(
                KEY_H
            )
        ]
        .iloc[
            0
        ]
    )

    # ========================================================
    # Original manuscript layout
    # ========================================================

    fig = plt.figure(
        figsize=(
            7.05,
            3.65,
        )
    )

    gs = fig.add_gridspec(
        1,
        2,
        width_ratios=[
            1.68,
            0.72,
        ],
        wspace=0.34,
    )

    ax = fig.add_subplot(
        gs[
            0,
            0,
        ]
    )

    ax_r = fig.add_subplot(
        gs[
            0,
            1,
        ]
    )

    style_axis(
        ax
    )

    # ========================================================
    # Panel A
    # ========================================================

    ax.axvspan(
        10.75,
        11.25,
        color=COLORS["anchor"],
        alpha=0.55,
        linewidth=0,
        zorder=0,
    )

    # Outer min-max envelope
    ax.fill_between(
        envelope[
            "horizon"
        ],
        envelope[
            "min_estimate"
        ],
        envelope[
            "max_estimate"
        ],
        color=COLORS["band"],
        alpha=0.42,
        linewidth=0,
        zorder=1,
    )

    # Inner P10-P90 envelope
    # EXACT original manuscript specification
    ax.fill_between(
        envelope[
            "horizon"
        ],
        envelope[
            "p10"
        ],
        envelope[
            "p90"
        ],
        color=COLORS["band_inner"],
        alpha=0.55,
        linewidth=0,
        zorder=2,
    )

    # Median path
    ax.plot(
        envelope[
            "horizon"
        ],
        envelope[
            "median_estimate"
        ],
        color=COLORS["median"],
        linewidth=1.85,
        solid_capstyle="round",
        zorder=3,
    )

    # Norway exclusion
    if not norway.empty:
        ax.plot(
            norway[
                "horizon"
            ],
            norway[
                "estimate"
            ],
            color=COLORS["norway"],
            linewidth=2.0,
            alpha=0.90,
            linestyle=(
                0,
                (
                    5.2,
                    3.0,
                ),
            ),
            solid_capstyle="round",
            dash_capstyle="round",
            zorder=4,
        )

    ax.axvline(
        KEY_H,
        color=COLORS["muted"],
        linewidth=0.78,
        linestyle=(
            0,
            (
                2,
                3,
            ),
        ),
        zorder=3,
    )

    ax.text(
        -0.11,
        1.08,
        "A",
        transform=ax.transAxes,
        ha="left",
        va="bottom",
        fontsize=7.8,
        fontweight="semibold",
        color=COLORS["text"],
    )

    ax.set_title(
        "Stability envelope",
        loc="left",
        fontsize=7.8,
        fontweight="semibold",
        pad=15,
    )

    ax.text(
        0,
        1.035,
        "Leave-one-country-out estimates for Model B1",
        transform=ax.transAxes,
        ha="left",
        va="bottom",
        fontsize=6.45,
        color=COLORS["muted"],
    )

    ax.set_xlabel(
        "Horizon (months)"
    )

    ax.set_ylabel(
        "Coefficient estimate"
    )

    ax.set_xlim(
        envelope[
            "horizon"
        ].min()
        - 0.25,
        envelope[
            "horizon"
        ].max()
        + 0.25,
    )

    ax.set_xticks(
        range(
            0,
            13,
            2,
        )
    )

    y_min, y_max = padded_ylim(
        envelope[
            "min_estimate"
        ],
        envelope[
            "max_estimate"
        ],
        norway[
            "estimate"
        ],
    )

    ax.set_ylim(
        y_min,
        y_max,
    )

    # Preserve original h=11 annotation logic
    ax.text(
        KEY_H - 1.15,
        h11_row[
            "max_estimate"
        ]
        + 0.00015,
        f"h = {KEY_H} range = {h11_range:.5f}",
        ha="left",
        va="center",
        fontsize=6.9,
        color="#5E5E5E",
        bbox={
            "boxstyle":
                "round,pad=0.16,rounding_size=0.02",
            "facecolor":
                COLORS["label_bg"],
            "edgecolor":
                "none",
            "alpha":
                0.86,
        },
        zorder=6,
    )

    median_last = (
        envelope.loc[
            envelope[
                "horizon"
            ].eq(
                12
            )
        ]
        .iloc[
            0
        ]
    )

    add_direct_label(
        ax,
        12,
        median_last[
            "median_estimate"
        ],
        "Leave-one-out median",
        COLORS["median"],
        dx=-2.0,
        dy=-0.00012,
    )

    if not norway.empty:

        nor_last = (
            norway.loc[
                norway[
                    "horizon"
                ].eq(
                    12
                )
            ]
            .iloc[
                0
            ]
        )

        add_direct_label(
            ax,
            12,
            nor_last[
                "estimate"
            ],
            "Excluding Norway",
            COLORS["norway"],
            dx=-2.1,
            dy=-0.00016,
        )

    # ========================================================
    # Panel B
    # ========================================================

    ax_r.axvline(
        0,
        color=COLORS["zero"],
        linewidth=0.72,
        linestyle=(
            0,
            (
                3,
                2,
            ),
        ),
        zorder=0,
    )

    ax_r.grid(
        axis="x",
        color=COLORS["grid"],
        linewidth=0.52,
        zorder=0,
    )

    ax_r.grid(
        axis="y",
        visible=False,
    )

    bar_colors = np.where(
        envelope[
            "horizon"
        ].eq(
            KEY_H
        ),
        COLORS["norway"],
        COLORS["bar"],
    )

    ax_r.barh(
        envelope[
            "horizon"
        ],
        envelope[
            "range_estimate"
        ],
        height=0.52,
        color=bar_colors,
        alpha=0.85,
        edgecolor="none",
        zorder=2,
    )

    ax_r.set_ylim(
        envelope[
            "horizon"
        ].max()
        + 0.65,
        envelope[
            "horizon"
        ].min()
        - 0.65,
    )

    ax_r.set_yticks(
        envelope[
            "horizon"
        ]
    )

    ax_r.set_yticklabels(
        []
    )

    ax_r.set_xlabel(
        "Min-max range"
    )

    ax_r.xaxis.set_major_formatter(
        FuncFormatter(
            yfmt
        )
    )

    ax_r.set_title(
        "Dispersion by horizon",
        loc="left",
        fontsize=7.8,
        fontweight="semibold",
        pad=15,
    )

    ax_r.text(
        -0.12,
        1.08,
        "B",
        transform=ax_r.transAxes,
        ha="left",
        va="bottom",
        fontsize=7.8,
        fontweight="semibold",
        color=COLORS["text"],
    )

    ax_r.text(
        0,
        1.035,
        "Smaller values indicate stronger cross-country stability",
        transform=ax_r.transAxes,
        ha="left",
        va="bottom",
        fontsize=6.45,
        color=COLORS["muted"],
    )

    ax_r.text(
        h11_range
        + 0.000012,
        KEY_H,
        "h = 11",
        ha="left",
        va="center",
        fontsize=6.75,
        color=COLORS["norway"],
    )

    ax_r.set_xlim(
        0,
        envelope[
            "range_estimate"
        ].max()
        * 1.18,
    )

    for spine in [
        "top",
        "right",
    ]:
        ax_r.spines[
            spine
        ].set_visible(
            False
        )

    for spine in [
        "left",
        "bottom",
    ]:
        ax_r.spines[
            spine
        ].set_color(
            COLORS["axis"]
        )

        ax_r.spines[
            spine
        ].set_linewidth(
            0.68
        )

    ax_r.tick_params(
        axis="both",
        colors=COLORS["text"],
        width=0.65,
        length=2.8,
        pad=2,
    )

    # ========================================================
    # Overall title / original layout
    # ========================================================

    fig.suptitle(
        "Cross-Country Stability of Exposure-Driven Transmission",
        x=0.105,
        y=0.98,
        ha="left",
        fontsize=8.4,
        fontweight="semibold",
        color=COLORS["text"],
    )

    fig.subplots_adjust(
        left=0.105,
        right=0.992,
        top=0.78,
        bottom=0.145,
    )

    # ========================================================
    # Save revision artifacts
    # ========================================================

    output_files = []

    for ext in [
        "png",
        "pdf",
        "svg",
    ]:

        path = OUT_BASE.with_suffix(
            f".{ext}"
        )

        if ext == "png":
            fig.savefig(
                path,
                dpi=DPI,
                bbox_inches="tight",
                pad_inches=0.03,
            )

        else:
            fig.savefig(
                path,
                bbox_inches="tight",
                pad_inches=0.03,
            )

        output_files.append(
            path
        )

    plt.close(
        fig
    )

    # ========================================================
    # Final output audit
    # ========================================================

    print(
        "\n============================================================"
    )

    print(
        "R2.6 SUPPLEMENTARY FIGURE S05 POST REFRESH | PASS"
    )

    print(
        "ORIGINAL MANUSCRIPT STYLE PRESERVED"
    )

    print(
        "============================================================"
    )

    print(
        f"h = {KEY_H} leave-one-out range = {h11_range:.6f}"
    )

    for path in output_files:

        print(
            f"\n{path}"
        )

        print(
            "SHA256:",
            sha256_file(
                path
            ),
        )

    print(
        "\n============================================================"
    )


if __name__ == "__main__":
    main()