# -*- coding: utf-8 -*-
"""Reproduce Figure 3 from frozen R2.3/R2.4 results and the frozen main panel."""

from __future__ import annotations

import hashlib
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from matplotlib.ticker import FuncFormatter, MaxNLocator




ROOT = Path(__file__).resolve().parents[1]
TABLE_DIR = ROOT / "results" / "tables"
PATH_FILE = TABLE_DIR / "binary_vs_continuous_path_comparison.csv"
KEY_FILE = TABLE_DIR / "binary_vs_continuous_key_terms.csv"
QUINTILE_FILE = TABLE_DIR / "nonlinearity_quintile_key_terms.csv"
PANEL_FILE = ROOT / "data" / "model_data" / "panel_monthly_main_20c.csv"
OUT_BASE = ROOT / "results" / "figures" / "figure3_iqr_magnitude"
DPI = 600

EXPECTED_SHA256 = {
    PATH_FILE: "d174a80a4f56c89e2e17f268057bb8665f310fd377e1231ddbdb5abed916c766",
    KEY_FILE: "9969c9b2b553c012b4c6a335898d197e5f391aa4b1ba2c50ddc7e0a1d9440851",
    QUINTILE_FILE: "83aa0f536d5326b2bf513e6f1fbbd776d322a90e5324517cfbb3d1e728b8d56c",
    PANEL_FILE: "63e4f97da912ca67e3e44f2312c3c7372baf4c054fb209c8203af72455dde68e",
}

COLORS = {
    "blue": "#6aa6cf",
    "pink": "#d95f79",
    "pink_fill": "#f6a6bd",
    "grid": "#e7eaef",
    "zero": "#777777",
    "axis": "#3f3f3f",
    "text": "#222222",
    "muted": "#666666",
}

plt.rcParams.update(
    {
        "font.family": "sans-serif",
        "font.sans-serif": ["Arial", "DejaVu Sans"],
        "font.size": 7.0,
        "axes.labelsize": 7.35,
        "axes.titlesize": 7.55,
        "xtick.labelsize": 6.25,
        "ytick.labelsize": 6.25,
        "legend.fontsize": 6.0,
        "axes.linewidth": 0.62,
        "axes.unicode_minus": False,
        "svg.fonttype": "none",
        "svg.hashsalt": "ENERGY-MECHANISM-FIGURE-3-R2.3-R2.4",
        "pdf.fonttype": 42,
        "ps.fonttype": 42,
    }
)


def sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as handle:
        for block in iter(lambda: handle.read(1024 * 1024), b""):
            digest.update(block)
    return digest.hexdigest().lower()


def verify_inputs() -> None:
    for path, expected in EXPECTED_SHA256.items():
        if not path.is_file():
            raise FileNotFoundError(path)
        observed = sha256(path)
        if observed != expected:
            raise RuntimeError(
                f"Input identity changed for {path.name}. Expected {expected}; observed {observed}."
            )


def load_exporter_importer_contrast() -> float:
    required = [
        "iso3",
        "date",
        "model_ready_main",
        "exporter_dummy",
        "energy_exposure_lag1y_z",
    ]
    panel = pd.read_csv(PANEL_FILE, usecols=required)
    panel["date"] = pd.to_datetime(panel["date"], errors="raise")
    panel = panel.loc[panel["model_ready_main"].eq(1)].copy()

    if len(panel) != 5520 or panel["iso3"].nunique() != 20:
        raise ValueError("Frozen main panel must contain 5,520 rows and 20 countries.")
    if panel["date"].min() != pd.Timestamp("2001-01-01") or panel["date"].max() != pd.Timestamp(
        "2023-12-01"
    ):
        raise ValueError("Frozen main panel must span 2001-01 through 2023-12.")
    if not panel.groupby("iso3").size().eq(276).all():
        raise ValueError("Every country must contribute exactly 276 monthly observations.")
    if panel[["exporter_dummy", "energy_exposure_lag1y_z"]].isna().any().any():
        raise ValueError("Frozen group contrast inputs contain missing values.")
    if not panel["exporter_dummy"].isin([0, 1]).all():
        raise ValueError("exporter_dummy must be binary.")
    if not panel.groupby("iso3")["exporter_dummy"].nunique().eq(1).all():
        raise ValueError("exporter_dummy must be time-invariant within country.")

    country_groups = panel[["iso3", "exporter_dummy"]].drop_duplicates()
    group_counts = country_groups.groupby("exporter_dummy")["iso3"].nunique()
    if group_counts.to_dict() != {0: 12, 1: 8}:
        raise ValueError("Frozen mapping must contain 8 exporters and 12 importers.")

    means = panel.groupby("exporter_dummy")["energy_exposure_lag1y_z"].mean()
    contrast = float(means.loc[1] - means.loc[0])
    if not np.isclose(contrast, 1.2916869845527146, rtol=0.0, atol=1e-12):
        raise ValueError(f"Unexpected exporter-importer exposure contrast: {contrast:.15f}")
    return contrast


def load_paths(exposure_contrast: float) -> pd.DataFrame:
    data = pd.read_csv(PATH_FILE)
    required = [
        "horizon",
        "continuous_only_estimate",
        "continuous_only_p_value",
        "binary_only_estimate",
        "binary_only_p_value",
    ]
    missing = [column for column in required if column not in data.columns]
    if missing:
        raise ValueError(f"{PATH_FILE.name} missing columns: {missing}")
    data = data.loc[:, required].sort_values("horizon").reset_index(drop=True)
    if data["horizon"].astype(int).tolist() != list(range(13)):
        raise ValueError("Panel A must contain horizons 0-12 once each.")
    if data[required].isna().any().any() or not np.isfinite(data[required].to_numpy()).all():
        raise ValueError("Panel A contains missing or non-finite values.")

    data["continuous_pp"] = (
        exposure_contrast * data["continuous_only_estimate"] * 100.0
    )
    data["binary_pp"] = data["binary_only_estimate"] * 100.0
    data["difference_pp"] = data["binary_pp"] - data["continuous_pp"]
    if not data["continuous_pp"].lt(0).all() or not data["binary_pp"].lt(0).all():
        raise ValueError("R2.3 continuous and binary paths must remain negative.")
    return data


def select_peak(
    data: pd.DataFrame,
    model: str,
    term: str,
    scale: float,
    label: str,
    color: str,
) -> dict[str, object]:
    required = ["model", "term", "horizon", "estimate", "p_value", "n_obs"]
    missing = [column for column in required if column not in data.columns]
    if missing:
        raise ValueError(f"Peak input missing columns: {missing}")
    selected = data.loc[data["model"].eq(model) & data["term"].eq(term), required].copy()
    selected = selected.sort_values("horizon").reset_index(drop=True)
    if selected["horizon"].astype(int).tolist() != list(range(13)):
        raise ValueError(f"{label} must contain horizons 0-12 once each.")
    if not selected["n_obs"].eq(5520 - 20 * selected["horizon"]).all():
        raise ValueError(f"{label} does not satisfy n_obs = 5520 - 20h.")
    significant = selected.loc[selected["p_value"].lt(0.10)].copy()
    if significant.empty:
        raise ValueError(f"{label} has no p < 0.10 horizon.")
    row = significant.loc[significant["estimate"].abs().idxmax()]
    return {
        "label": label,
        "value": float(row["estimate"]) * scale,
        "horizon": int(row["horizon"]),
        "p_value": float(row["p_value"]),
        "color": color,
    }


def load_peaks(exposure_contrast: float) -> pd.DataFrame:
    binary = pd.read_csv(KEY_FILE)
    quintile = pd.read_csv(QUINTILE_FILE)
    rows = [
        select_peak(
            binary,
            "R2_3_continuous_only",
            "oil_supply_z_x_exposure_lag1y_z",
            exposure_contrast * 100.0,
            "Continuous prediction",
            COLORS["blue"],
        ),
        select_peak(
            binary,
            "R2_3_binary_only",
            "shock_x_exporter",
            100.0,
            "Binary exporter–importer",
            COLORS["pink"],
        ),
        select_peak(
            quintile,
            "R2_4_descriptive_quintiles",
            "shock_x_q5",
            100.0,
            "Q5–Q1 quintile",
            COLORS["pink"],
        ),
    ]
    return pd.DataFrame(rows)


def point_tick(value: float, _position: int) -> str:
    if abs(value) < 0.0005:
        value = 0.0
    return f"{value:.1f}"


def style_axis(axis: plt.Axes) -> None:
    axis.spines[["top", "right"]].set_visible(False)
    axis.spines[["left", "bottom"]].set_color(COLORS["axis"])
    axis.spines[["left", "bottom"]].set_linewidth(0.62)
    axis.tick_params(axis="both", colors=COLORS["text"], width=0.56, length=2.5, pad=2)


def panel_label(axis: plt.Axes, label: str) -> None:
    axis.annotate(
        label,
        xy=(0, 1),
        xycoords="axes fraction",
        xytext=(-22, 17),
        textcoords="offset points",
        ha="left",
        va="bottom",
        fontsize=8.15,
        fontweight="bold",
        color=COLORS["text"],
    )


def main() -> None:
    verify_inputs()
    exposure_contrast = load_exporter_importer_contrast()
    paths = load_paths(exposure_contrast)
    peaks = load_peaks(exposure_contrast)

    figure = plt.figure(figsize=(7.15, 3.35), facecolor="white")
    grid = figure.add_gridspec(1, 2, width_ratios=[1.60, 1.05], wspace=0.38)
    axis_a = figure.add_subplot(grid[0, 0])
    axis_b = figure.add_subplot(grid[0, 1])

    horizon = paths["horizon"].to_numpy()
    continuous = paths["continuous_pp"].to_numpy()
    binary = paths["binary_pp"].to_numpy()
    difference = paths["difference_pp"].to_numpy()

    axis_a.axhline(0, color=COLORS["zero"], linewidth=0.62, linestyle=(0, (3, 2)), zorder=1)
    axis_a.bar(
        horizon,
        difference,
        width=0.62,
        color=COLORS["pink_fill"],
        edgecolor=COLORS["pink"],
        linewidth=0.38,
        alpha=0.18,
        label="Mechanical gap: binary - continuous",
        zorder=2,
    )
    axis_a.plot(
        horizon,
        continuous,
        color=COLORS["blue"],
        marker="o",
        markersize=2.7,
        markerfacecolor=COLORS["blue"],
        markeredgecolor="white",
        markeredgewidth=0.48,
        linewidth=1.30,
        label="Continuous model at group-mean contrast",
        zorder=4,
    )
    axis_a.plot(
        horizon,
        binary,
        color=COLORS["pink"],
        marker="o",
        markersize=2.7,
        markerfacecolor=COLORS["pink"],
        markeredgecolor="white",
        markeredgewidth=0.48,
        linewidth=1.38,
        label="Binary exporter-importer contrast",
        zorder=5,
    )
    axis_a.set_title("Exporter–importer response contrasts", loc="left", fontweight="semibold", pad=16)
    axis_a.text(
        0.0,
        1.015,
        "Both paths represent the same exporter–importer comparison",
        transform=axis_a.transAxes,
        ha="left",
        va="bottom",
        fontsize=5.45,
        color=COLORS["muted"],
    )
    axis_a.set_xlabel("Horizon (months)", labelpad=4)
    axis_a.set_ylabel("Exporter–importer divergence (percentage points)", labelpad=4)
    axis_a.set_xticks(horizon)
    axis_a.set_xlim(-0.6, 12.6)
    low = min(float(difference.min()), float(continuous.min()), float(binary.min()), 0.0)
    high = max(float(difference.max()), float(continuous.max()), float(binary.max()), 0.0)
    span = high - low
    axis_a.set_ylim(low - 0.12 * span, high + 0.13 * span)
    axis_a.yaxis.set_major_locator(MaxNLocator(nbins=5, min_n_ticks=4))
    axis_a.yaxis.set_major_formatter(FuncFormatter(point_tick))
    axis_a.grid(axis="y", color=COLORS["grid"], linewidth=0.44, zorder=0)
    style_axis(axis_a)
    panel_label(axis_a, "A")

    peak_index = int(np.nanargmin(binary))
    axis_a.text(
        horizon[peak_index],
        binary[peak_index] + 0.055,
        f"{binary[peak_index]:.2f} pp",
        ha="center",
        va="bottom",
        fontsize=5.8,
        color=COLORS["pink"],
    )

    y_positions = np.arange(len(peaks))
    axis_b.axvline(0, color=COLORS["zero"], linewidth=0.62, linestyle=(0, (3, 2)), zorder=1)
    axis_b.grid(False)
    for y_pos, row in peaks.iterrows():
        value = float(row["value"])
        color = str(row["color"])
        axis_b.hlines(y_pos, 0, value, color=color, linewidth=1.9, alpha=0.56, zorder=2)
        axis_b.scatter(value, y_pos, s=25, color=color, edgecolor="white", linewidth=0.58, zorder=4)

    axis_b.set_yticks(y_positions, peaks["label"].tolist())
    axis_b.invert_yaxis()
    axis_b.set_title("Selected contrasts at h = 11", loc="left", fontweight="semibold", pad=16)
    axis_b.text(
        0.0,
        1.015,
        "Segments show distance from zero, not confidence intervals",
        transform=axis_b.transAxes,
        ha="left",
        va="bottom",
        fontsize=5.45,
        color=COLORS["muted"],
    )
    axis_b.set_xlabel("Divergence (percentage points)", labelpad=4)
    axis_b.xaxis.set_major_locator(MaxNLocator(nbins=5, min_n_ticks=4))
    axis_b.xaxis.set_major_formatter(FuncFormatter(point_tick))
    values = peaks["value"].to_numpy(dtype=float)
    minimum = min(float(values.min()), 0.0)
    maximum = max(float(values.max()), 0.0)
    axis_b.set_xlim(minimum - 0.17, maximum + 0.18)
    axis_b.set_ylim(2.45, -0.45)
    style_axis(axis_b)
    panel_label(axis_b, "B")

    label_offsets = [-0.18, 0.18, -0.18]
    label_x_positions = [-0.45, -0.75, -1.05]
    for y_pos, row, y_offset, x_text in zip(
        y_positions,
        peaks.to_dict("records"),
        label_offsets,
        label_x_positions,
    ):
        value = float(row["value"])
        axis_b.text(
            x_text,
            y_pos + y_offset,
            f"{value:.2f} pp, h={int(row['horizon'])}",
            ha="center",
            va="center",
            fontsize=5.55,
            color=COLORS["muted"],
        )

    handles, labels = axis_a.get_legend_handles_labels()
    figure.legend(
        handles,
        labels,
        loc="lower left",
        bbox_to_anchor=(0.087, 0.022),
        ncol=2,
        frameon=False,
        handlelength=1.45,
        columnspacing=1.25,
        handletextpad=0.42,
    )
    figure.subplots_adjust(left=0.083, right=0.985, top=0.875, bottom=0.275)

    figure.canvas.draw()

    figure.savefig(
        OUT_BASE.with_suffix(".png"),
        dpi=DPI,
        facecolor="white",
        metadata={"Software": None},
    )
    figure.savefig(
        OUT_BASE.with_suffix(".pdf"),
        dpi=DPI,
        facecolor="white",
        metadata={"CreationDate": None, "ModDate": None},
    )
    figure.savefig(
        OUT_BASE.with_suffix(".svg"),
        facecolor="white",
        metadata={"Date": None},
    )
    plt.close(figure)


if __name__ == "__main__":
    main()
