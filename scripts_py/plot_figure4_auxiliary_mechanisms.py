# -*- coding: utf-8 -*-
"""Reproduce Figure 4 from the frozen POST mechanism results."""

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
BALANCE_FILE = ROOT / "results" / "tables" / "external_balance_mechanism_post_irf.csv"
VOLATILITY_FILE = ROOT / "results" / "tables" / "panel_lp_mechanism_exr_volatility.csv"
OUT_BASE = ROOT / "results" / "figures" / "figure4_auxiliary_mechanisms"
DPI = 600

EXPECTED_SHA256 = {
    BALANCE_FILE: "0956d613c1f69ed36c87da6a0448e93a0f452c00eafd6d6c56f91e81ace1ec7a",
    VOLATILITY_FILE: "0eed548ee0646003fd2262f0bc1d33a7bc4c851e357b56ca06681193620c41f3",
}

EXPOSURE_TERM = "oil_supply_z_x_exposure_lag1y_z"
GPT_TERM = "oil_supply_z_x_exposure_lag1y_z_x_gpt_z"

COLORS = {
    "blue": "#6AA6CF",
    "blue_fill": "#DCEFF8",
    "pink_light": "#E08FA5",
    "pink": "#B45F82",
    "pink_fill": "#F6D4DE",
    "pink_pale": "#EBD5E1",
    "grid": "#E7EAEF",
    "zero": "#8A8A8A",
    "axis": "#3F3F3F",
    "text": "#222222",
    "muted": "#6A6A6A",
}

plt.rcParams.update(
    {
        "font.family": "sans-serif",
        "font.sans-serif": ["Arial", "DejaVu Sans", "sans-serif"],
        "font.size": 6.0,
        "axes.labelsize": 6.35,
        "axes.titlesize": 6.65,
        "xtick.labelsize": 5.5,
        "ytick.labelsize": 5.5,
        "axes.linewidth": 0.50,
        "axes.unicode_minus": False,
        "svg.fonttype": "none",
        "svg.hashsalt": "ENERGY-MECHANISM-FIGURE-4-POST",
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


def require_columns(data: pd.DataFrame, required: list[str], source: Path) -> None:
    missing = [column for column in required if column not in data.columns]
    if missing:
        raise ValueError(f"{source.name} missing columns: {missing}")


def validate_horizons(data: pd.DataFrame, label: str) -> None:
    horizons = data["horizon"].astype(int).tolist()
    if horizons != list(range(13)):
        raise ValueError(f"{label} must contain horizons 0-12 exactly once.")


def load_balance() -> pd.DataFrame:
    data = pd.read_csv(BALANCE_FILE)
    required = [
        "horizon",
        "term",
        "estimate",
        "conf_low_95",
        "conf_high_95",
        "n_obs",
        "n_countries",
        "vcov_type",
    ]
    require_columns(data, required, BALANCE_FILE)
    data = (
        data.loc[data["term"].eq("oil_supply_shock_z"), required]
        .sort_values("horizon")
        .reset_index(drop=True)
    )
    validate_horizons(data, "Panel A")
    numeric = ["horizon", "estimate", "conf_low_95", "conf_high_95", "n_obs", "n_countries"]
    if data[numeric].isna().any().any() or not np.isfinite(data[numeric].to_numpy()).all():
        raise ValueError("Panel A contains missing or non-finite values.")
    if not data["n_obs"].eq(5520 - 20 * data["horizon"]).all():
        raise ValueError("Panel A must satisfy n_obs = 5520 - 20h.")
    if not data["n_countries"].eq(20).all():
        raise ValueError("Panel A must contain 20 countries at every horizon.")
    if not data["vcov_type"].eq("country-clustered").all():
        raise ValueError("Panel A must use country-clustered inference.")
    if not (data["conf_low_95"] <= data["estimate"]).all() or not (
        data["estimate"] <= data["conf_high_95"]
    ).all():
        raise ValueError("Panel A confidence interval ordering is invalid.")
    return data


def load_volatility_term(term: str, label: str) -> pd.DataFrame:
    data = pd.read_csv(VOLATILITY_FILE)
    required = [
        "horizon",
        "term",
        "estimate",
        "std_error",
        "p_value",
        "n_obs",
        "n_countries",
    ]
    require_columns(data, required, VOLATILITY_FILE)
    data = data.loc[data["term"].eq(term), required].sort_values("horizon").reset_index(drop=True)
    validate_horizons(data, label)
    numeric = ["horizon", "estimate", "std_error", "p_value", "n_obs", "n_countries"]
    if data[numeric].isna().any().any() or not np.isfinite(data[numeric].to_numpy()).all():
        raise ValueError(f"{label} contains missing or non-finite values.")
    if not data["std_error"].gt(0).all():
        raise ValueError(f"{label} standard errors must be positive.")
    if not data["n_countries"].eq(20).all():
        raise ValueError(f"{label} must contain 20 countries at every horizon.")

    # The frozen volatility CSV stores coefficient and clustered SE, not CI columns.
    # This reproduces the approved display convention without re-estimating the model.
    data["conf_low_95"] = data["estimate"] - 1.96 * data["std_error"]
    data["conf_high_95"] = data["estimate"] + 1.96 * data["std_error"]
    return data


def coefficient_tick(value: float, _position: int) -> str:
    if abs(value) < 0.0005:
        value = 0.0
    return f"{value:.0f}" if float(value).is_integer() else f"{value:.1f}"


def style_axis(axis: plt.Axes) -> None:
    axis.spines[["top", "right"]].set_visible(False)
    axis.spines[["left", "bottom"]].set_color(COLORS["axis"])
    axis.spines[["left", "bottom"]].set_linewidth(0.50)
    axis.tick_params(axis="both", colors=COLORS["text"], width=0.46, length=2.0, pad=1.8)
    axis.grid(axis="y", color=COLORS["grid"], linewidth=0.34, linestyle=(0, (1.2, 2.2)), zorder=0)
    axis.axhline(0, color=COLORS["zero"], linewidth=0.56, linestyle=(0, (3, 2)), zorder=2)
    axis.set_xticks(range(0, 13, 2))
    axis.set_xlim(-0.35, 12.35)
    axis.yaxis.set_major_locator(MaxNLocator(nbins=5, min_n_ticks=4))
    axis.yaxis.set_major_formatter(FuncFormatter(coefficient_tick))


def panel_label(axis: plt.Axes, label: str) -> None:
    axis.annotate(
        label,
        xy=(0, 1),
        xycoords="axes fraction",
        xytext=(-18, 12),
        textcoords="offset points",
        ha="left",
        va="bottom",
        fontsize=7.2,
        fontweight="bold",
        color=COLORS["text"],
    )


def draw_irf(
    axis: plt.Axes,
    data: pd.DataFrame,
    color: str,
    fill: str,
    title: str,
    subtitle: str,
    letter: str,
    ylabel: str,
) -> None:
    x = data["horizon"].to_numpy(dtype=float)
    estimate = data["estimate"].to_numpy(dtype=float) * 100.0
    lower = data["conf_low_95"].to_numpy(dtype=float) * 100.0
    upper = data["conf_high_95"].to_numpy(dtype=float) * 100.0

    axis.fill_between(x, lower, upper, color=fill, alpha=0.20, linewidth=0, zorder=1)
    axis.plot(x, lower, color=color, alpha=0.10, linewidth=0.26, zorder=2)
    axis.plot(x, upper, color=color, alpha=0.10, linewidth=0.26, zorder=2)
    axis.plot(
        x,
        estimate,
        color=color,
        linewidth=1.00,
        marker="o",
        markersize=1.95,
        markerfacecolor=color,
        markeredgecolor="white",
        markeredgewidth=0.34,
        zorder=4,
    )
    span = float(max(upper.max(), 0.0) - min(lower.min(), 0.0))
    axis.set_ylim(
        float(min(lower.min(), 0.0) - 0.09 * span),
        float(max(upper.max(), 0.0) + 0.09 * span),
    )
    style_axis(axis)
    axis.set_title(title, loc="left", fontweight="semibold", pad=13)
    axis.text(
        0.0,
        1.014,
        subtitle,
        transform=axis.transAxes,
        ha="left",
        va="bottom",
        fontsize=5.05,
        color=COLORS["muted"],
    )
    axis.set_xlabel("Horizon (months)", labelpad=4)
    axis.set_ylabel(ylabel, labelpad=4)
    panel_label(axis, letter)


def main() -> None:
    verify_inputs()
    balance = load_balance()
    volatility_exposure = load_volatility_term(EXPOSURE_TERM, "Panel B")
    volatility_gpt = load_volatility_term(GPT_TERM, "Panel C")

    if not volatility_exposure["n_obs"].equals(volatility_gpt["n_obs"]):
        raise ValueError("Panels B and C must share the same horizon-specific sample sizes.")

    figure = plt.figure(figsize=(7.15, 4.28), facecolor="white")
    grid = figure.add_gridspec(2, 2, height_ratios=[0.94, 1.0], hspace=0.37, wspace=0.22)
    axis_a = figure.add_subplot(grid[0, :])
    axis_b = figure.add_subplot(grid[1, 0])
    axis_c = figure.add_subplot(grid[1, 1])

    draw_irf(
        axis_a,
        balance,
        COLORS["blue"],
        COLORS["blue_fill"],
        "External-balance response",
        "Point estimate; country-clustered 95% CI",
        "A",
        "External-balance response × 100",
    )
    draw_irf(
        axis_b,
        volatility_exposure,
        COLORS["pink_light"],
        COLORS["pink_fill"],
        "Volatility responses: exposure interaction",
        "Shock × exposure coefficient; country-clustered 95% CI",
        "B",
        "Coefficient × 100",
    )
    draw_irf(
        axis_c,
        volatility_gpt,
        COLORS["pink"],
        COLORS["pink_pale"],
        "Volatility responses: GPT-conditioned interaction",
        "Shock × exposure × GPT coefficient; country-clustered 95% CI",
        "C",
        "Coefficient × 100",
    )

    bc_low = min(
        float(volatility_exposure["conf_low_95"].min()),
        float(volatility_gpt["conf_low_95"].min()),
    ) * 100.0
    bc_high = max(
        float(volatility_exposure["conf_high_95"].max()),
        float(volatility_gpt["conf_high_95"].max()),
    ) * 100.0
    bc_span = bc_high - bc_low
    shared_low = np.floor((bc_low - 0.05 * bc_span) * 2.0) / 2.0
    shared_high = np.ceil((bc_high + 0.05 * bc_span) * 2.0) / 2.0
    for axis in (axis_b, axis_c):
        axis.set_ylim(shared_low, shared_high)
        axis.set_yticks(np.arange(np.ceil(shared_low), np.floor(shared_high) + 1.0, 1.0))

    figure.subplots_adjust(left=0.086, right=0.989, top=0.91, bottom=0.105)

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
