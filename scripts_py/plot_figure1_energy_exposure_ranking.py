# -*- coding: utf-8 -*-
"""Reproduce Figure 1 from the frozen 20-country sample (2001-01 to 2023-12)."""

from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from matplotlib.colors import LinearSegmentedColormap, TwoSlopeNorm
from matplotlib.patches import Patch
from matplotlib.ticker import FuncFormatter


ROOT = Path(__file__).resolve().parents[1]
RANKING_FILE = ROOT / "results" / "tables" / "descriptive_20c_energy_exposure_ranking.csv"
PANEL_FILE = ROOT / "data" / "model_data" / "panel_monthly_main_20c.csv"
OUT_BASE = ROOT / "results" / "figures" / "figure1_energy_exposure_ranking"
START_DATE = pd.Timestamp("2001-01-01")
END_DATE = pd.Timestamp("2023-12-01")
DPI = 600

plt.rcParams.update(
    {
        "font.family": "sans-serif",
        "font.sans-serif": ["Arial", "DejaVu Sans"],
        "svg.fonttype": "none",
        "font.size": 7.2,
        "axes.labelsize": 7.8,
        "axes.titlesize": 8.25,
        "xtick.labelsize": 6.9,
        "ytick.labelsize": 6.8,
        "legend.fontsize": 6.8,
        "axes.linewidth": 0.65,
        "axes.unicode_minus": False,
        "pdf.fonttype": 42,
        "ps.fonttype": 42,
    }
)

COLORS = {
    "positive_bar": "#f6a6bd",
    "positive_edge": "#d95f79",
    "negative_bar": "#b8dcf4",
    "negative_edge": "#6aa6cf",
    "zero": "#777777",
    "grid": "#e7eaef",
    "text": "#222222",
    "muted": "#666666",
}
CMAP = LinearSegmentedColormap.from_list(
    "exposure_blue_pink", ["#1f8ed6", "#9fd1f0", "#f7b8c2", "#c83e4b"]
)


def load_and_validate() -> tuple[pd.DataFrame, pd.DataFrame]:
    ranking = pd.read_csv(RANKING_FILE)
    ranking_cols = [
        "iso3",
        "country",
        "mean_energy_exposure_lag1y",
        "mean_energy_exposure_lag1y_z",
    ]
    missing = [column for column in ranking_cols if column not in ranking.columns]
    if missing:
        raise ValueError(f"Ranking file missing columns: {missing}")
    ranking = ranking.dropna(subset=ranking_cols).sort_values(
        "mean_energy_exposure_lag1y_z", ascending=False
    )
    if len(ranking) != 20 or ranking["iso3"].nunique() != 20:
        raise ValueError("Ranking file must contain exactly 20 unique countries.")

    panel = pd.read_csv(
        PANEL_FILE,
        usecols=["iso3", "date", "energy_exposure_lag1y", "energy_exposure_lag1y_z"],
    )
    panel["date"] = pd.to_datetime(panel["date"], errors="raise")
    panel = panel.loc[
        panel["iso3"].isin(ranking["iso3"])
        & panel["date"].between(START_DATE, END_DATE)
    ].copy()
    if panel[["energy_exposure_lag1y", "energy_exposure_lag1y_z"]].isna().any().any():
        raise ValueError("The figure window contains missing exposure values.")
    if panel.duplicated(["iso3", "date"]).any():
        raise ValueError("The figure window contains duplicate country-month rows.")
    counts = panel.groupby("iso3").size().reindex(ranking["iso3"])
    if len(panel) != 5520 or not counts.eq(276).all():
        raise ValueError(f"Expected 5,520 rows and 276 months per country; got {counts.to_dict()}")

    means = panel.groupby("iso3")[["energy_exposure_lag1y", "energy_exposure_lag1y_z"]].mean()
    aligned = ranking.set_index("iso3").join(means, how="left")
    if not np.allclose(
        aligned["mean_energy_exposure_lag1y"], aligned["energy_exposure_lag1y"], atol=1e-10
    ) or not np.allclose(
        aligned["mean_energy_exposure_lag1y_z"], aligned["energy_exposure_lag1y_z"], atol=1e-10
    ):
        raise ValueError("Ranking CSV does not match means calculated from the frozen figure window.")

    order = ranking["iso3"].tolist()
    panel["iso3"] = pd.Categorical(panel["iso3"], categories=order, ordered=True)
    return ranking.reset_index(drop=True), panel.sort_values(["iso3", "date"])


def swarm_offsets(values: np.ndarray, width: float = 0.30, bins: int = 36) -> np.ndarray:
    edges = np.linspace(values.min(), values.max(), bins + 1)
    if np.allclose(edges[0], edges[-1]):
        return np.zeros(len(values))
    bin_ids = np.clip(np.digitize(values, edges) - 1, 0, bins - 1)
    offsets = np.zeros(len(values))
    for bin_id in range(bins):
        indices = np.where(bin_ids == bin_id)[0]
        if len(indices) <= 1:
            continue
        indices = indices[np.argsort(values[indices])]
        step = min(width / max((len(indices) - 1) / 2, 1), 0.028)
        pattern = [0.0]
        for position in range(1, len(indices)):
            level = (position + 1) // 2
            pattern.append((1 if position % 2 else -1) * level * step)
        offsets[indices] = pattern
    return np.clip(offsets, -width, width)


def tick_label(value: float, _position: int) -> str:
    return "0" if abs(value) < 1e-9 else f"{value:.1f}"


def main() -> None:
    ranking, panel = load_and_validate()
    order = ranking["iso3"].tolist()
    y_positions = np.arange(len(ranking))
    mean_z = ranking["mean_energy_exposure_lag1y_z"].to_numpy()
    raw_mean = ranking["mean_energy_exposure_lag1y"].to_numpy()

    fig = plt.figure(figsize=(5.25, 7.15))
    grid = fig.add_gridspec(2, 1, height_ratios=[1.0, 1.18], hspace=0.31)
    ax_bar = fig.add_subplot(grid[0, 0])
    ax_swarm = fig.add_subplot(grid[1, 0])

    bar_colors = np.where(mean_z >= 0, COLORS["positive_bar"], COLORS["negative_bar"])
    edge_colors = np.where(mean_z >= 0, COLORS["positive_edge"], COLORS["negative_edge"])
    ax_bar.barh(
        y_positions, mean_z, color=bar_colors, edgecolor=edge_colors,
        linewidth=0.55, height=0.58, alpha=0.70, zorder=3,
    )
    ax_bar.axvline(0, color=COLORS["zero"], linewidth=0.75, linestyle=(0, (3, 2)), zorder=2)
    ax_bar.grid(axis="x", color=COLORS["grid"], linewidth=0.55, zorder=0)
    ax_bar.set_yticks(y_positions, order)
    ax_bar.invert_yaxis()
    ax_bar.xaxis.set_major_formatter(FuncFormatter(tick_label))
    ax_bar.set_xlabel("Mean lagged energy exposure (z-score)", labelpad=5)
    ax_bar.text(-0.065, 1.125, "A", transform=ax_bar.transAxes, fontsize=10.5, fontweight="bold")
    ax_bar.set_title("Energy exposure ranking", loc="left", fontweight="semibold", pad=21)
    ax_bar.text(
        0, 1.030, "Bars report pooled z-scores; labels report raw mean lagged exposure",
        transform=ax_bar.transAxes, fontsize=6.45, color=COLORS["muted"],
    )
    x_min, x_max = min(mean_z.min(), 0), max(mean_z.max(), 0)
    x_pad = (x_max - x_min) * 0.055
    ax_bar.set_xlim(x_min - x_pad * 1.05, x_max + x_pad * 1.40)
    for y_pos, value, raw in zip(y_positions, mean_z, raw_mean):
        direction = 1 if value >= 0 else -1
        ax_bar.text(
            value + direction * x_pad * 0.08, y_pos, f"{raw:.1f}", va="center",
            ha="left" if value >= 0 else "right", fontsize=6.25, color=COLORS["muted"],
        )
    ax_bar.legend(
        handles=[
            Patch(facecolor=COLORS["positive_bar"], edgecolor=COLORS["positive_edge"], label="Above-sample exposure"),
            Patch(facecolor=COLORS["negative_bar"], edgecolor=COLORS["negative_edge"], label="Below-sample exposure"),
        ],
        loc="lower right", bbox_to_anchor=(1.0, -0.01), frameon=False,
        handlelength=1.0, handletextpad=0.35, borderaxespad=0,
    )

    values = panel["energy_exposure_lag1y_z"]
    # Cover the complete observed range so extreme values are not color-clipped.
    span = max(abs(float(values.min())), abs(float(values.max())))
    norm = TwoSlopeNorm(vmin=-span, vcenter=0, vmax=span)
    for y_pos, iso3 in enumerate(order):
        country_values = panel.loc[panel["iso3"] == iso3, "energy_exposure_lag1y_z"].to_numpy()
        ax_swarm.scatter(
            country_values, y_pos + swarm_offsets(country_values), c=country_values,
            cmap=CMAP, norm=norm, s=7.8, alpha=0.76, linewidths=0, zorder=3,
        )
    ax_swarm.axvline(0, color=COLORS["zero"], linewidth=0.75, linestyle=(0, (3, 2)), zorder=2)
    ax_swarm.grid(axis="x", color=COLORS["grid"], linewidth=0.55, zorder=0)
    ax_swarm.grid(axis="y", color="#f0f1f3", linewidth=0.45, zorder=0)
    ax_swarm.set_yticks(y_positions, order)
    ax_swarm.invert_yaxis()
    ax_swarm.xaxis.set_major_formatter(FuncFormatter(tick_label))
    ax_swarm.set_xlabel("Monthly lagged energy exposure (z-score)", labelpad=5)
    ax_swarm.text(-0.065, 1.125, "B", transform=ax_swarm.transAxes, fontsize=10.5, fontweight="bold")
    ax_swarm.set_title("Time-varying exposure distribution", loc="left", fontweight="semibold", pad=21)
    ax_swarm.text(
        0, 1.030, "Each dot is a country-month observation of lagged energy exposure",
        transform=ax_swarm.transAxes, fontsize=6.45, color=COLORS["muted"],
    )
    limit = max(abs(float(values.quantile(0.005))), abs(float(values.quantile(0.995))))
    ax_swarm.set_xlim(-limit * 1.08, limit * 1.08)

    color_axis = fig.add_axes([0.925, 0.165, 0.012, 0.275])
    scalar_map = plt.cm.ScalarMappable(cmap=CMAP, norm=norm)
    colorbar = fig.colorbar(scalar_map, cax=color_axis)
    colorbar.set_ticks([-span, -4, -3, -2, -1, 0, 1, 2, 3, 4, span])
    colorbar.set_ticklabels(
        [f"-{span:.1f}", "-4", "-3", "-2", "-1", "0", "1", "2", "3", "4", f"{span:.1f}"]
    )
    colorbar.set_label("Exposure z-score", fontsize=6.45, color=COLORS["muted"], labelpad=5)
    colorbar.ax.tick_params(labelsize=5.8, width=0.4, length=2, colors=COLORS["muted"])
    colorbar.outline.set_linewidth(0.35)

    for axis in (ax_bar, ax_swarm):
        axis.spines[["top", "right"]].set_visible(False)
        axis.spines[["left", "bottom"]].set_color("#3f3f3f")
        axis.spines[["left", "bottom"]].set_linewidth(0.7)
        axis.tick_params(axis="both", colors=COLORS["text"], width=0.65, length=2.8, pad=2)

    fig.subplots_adjust(left=0.145, right=0.895, top=0.935, bottom=0.080)
    for extension in ("png", "svg", "pdf"):
        fig.savefig(OUT_BASE.with_suffix(f".{extension}"), dpi=DPI, facecolor="white")
    plt.close(fig)


if __name__ == "__main__":
    main()
