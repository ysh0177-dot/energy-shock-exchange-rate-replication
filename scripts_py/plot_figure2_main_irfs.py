# -*- coding: utf-8 -*-
"""Reproduce Figure 2 with frozen two-way clustered Model A1 results."""

from __future__ import annotations

import csv
import hashlib
import io
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from matplotlib.ticker import FuncFormatter, MaxNLocator


ROOT = Path(__file__).resolve().parents[1]
TABLE_DIR = ROOT / "results" / "tables"
MODEL_A_FILE = TABLE_DIR / "model_a_two_way_vcov_key_terms.csv"
MODEL_A_REFERENCE_FILE = TABLE_DIR / "model_a_two_way_vcov_key_terms_pre_reference.csv"
MODEL_B_FILE = TABLE_DIR / "panel_lp_model_b_20c_irf_key_terms.csv"
IQR_FILE = TABLE_DIR / "figure2_magnitude_data.csv"
OUT_BASE = ROOT / "results" / "figures" / "figure2_main_irfs"
DPI = 600
PERCENT_SCALE = 100.0

EXPECTED_SHA256 = {
    MODEL_A_REFERENCE_FILE: "ab9e43902c893541f4eceb8a65122b206dbd93d9af57c8e7500bbc205a00737a",
    MODEL_B_FILE: "8f3731f6ead63795f85e87503d14d70dfbe307fedba78d0a8c34153dcccd6a78",
    IQR_FILE: "f87bf56dada1028700bfd2db0ea49c77be59d17d9d900005088152f8dd15365a",
}

MODEL_A_IDENTITY = {
    "producer": "scripts_R/model_a_two_way_vcov_comparison.R",
    "producer_sha256": "5ffb54d796ed49cade9fc4a3cfdd68e72c86a7b5b9bca3ed805f950a576c2033",
    "authoritative_model_a_script_sha256": "25390f65f59131092f6192f114d1159644d0ff7cc6eba2fbefeecea307055d18",
}

MODEL_A = "Model_A1_average_oil_supply_shock_20c"
TERM_A = "oil_supply_shock_z"
MODEL_B = "Model_B1_oil_supply_x_energy_exposure_20c"
TERM_B = "oil_supply_z_x_exposure_lag1y_z"

COLORS = {
    "blue": "#6aa6cf",
    "blue_fill": "#b8dcf4",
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
        "xtick.labelsize": 6.45,
        "ytick.labelsize": 6.45,
        "axes.linewidth": 0.62,
        "axes.unicode_minus": False,
        "svg.fonttype": "none",
        "svg.hashsalt": "ENERGY-MECHANISM-FIGURE-2-R2.6",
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
        if not path.exists():
            raise FileNotFoundError(path)
        observed = sha256(path)
        if observed != expected:
            raise RuntimeError(
                f"Input identity changed for {path.name}. Expected {expected}; observed {observed}."
            )


def read_verified_model_a() -> pd.DataFrame:
    reference_bytes = MODEL_A_REFERENCE_FILE.read_bytes()
    if hashlib.sha256(reference_bytes).hexdigest() != EXPECTED_SHA256[MODEL_A_REFERENCE_FILE]:
        raise RuntimeError("Model A historical reference SHA-256 mismatch.")
    current_bytes = MODEL_A_FILE.read_bytes()

    def records(payload: bytes):
        reader = csv.reader(io.StringIO(payload.decode("utf-8"), newline=""), strict=True)
        header = next(reader, [])
        if len(header) != 28 or len(set(header)) != 28 or not MODEL_A_IDENTITY.keys() <= set(header):
            raise ValueError("Model A CSV must have 28 unique columns including identity fields.")
        keyed = {}
        for values in reader:
            if len(values) != 28:
                raise ValueError("Model A CSV row width changed.")
            row = dict(zip(header, values))
            key = tuple(row[field] for field in ("model", "horizon", "term"))
            if not all(key) or key in keyed:
                raise ValueError(f"Model A CSV has a missing or duplicate key: {key}")
            keyed[key] = row
        if len(keyed) != 52:
            raise ValueError("Model A CSV must contain 52 unique result keys.")
        return header, keyed

    reference_header, reference = records(reference_bytes)
    header, current = records(current_bytes)
    if header != reference_header or current.keys() != reference.keys():
        raise ValueError("Model A columns or result key set changed.")
    fields = [field for field in header if field not in MODEL_A_IDENTITY]
    if len(fields) != 25:
        raise ValueError("Model A must compare all 25 non-identity fields.")
    for key, row in current.items():
        for field, expected in MODEL_A_IDENTITY.items():
            if row[field] != expected:
                raise ValueError(f"Model A current identity mismatch: {key}, {field}")
        for field in fields:
            if row[field] != reference[key][field]:
                raise ValueError(f"Model A raw field mismatch: {key}, {field}")
    return pd.read_csv(io.BytesIO(current_bytes))


def select_irf(path: Path, model: str, term: str, panel: str) -> pd.DataFrame:
    data = read_verified_model_a() if path == MODEL_A_FILE else pd.read_csv(path)
    required = [
        "model",
        "term",
        "horizon",
        "estimate",
        "conf_low_95",
        "conf_high_95",
        "n_obs",
    ]
    missing = [column for column in required if column not in data.columns]
    if missing:
        raise ValueError(f"{path.name} missing columns: {missing}")

    selected = data.loc[
        data["model"].eq(model) & data["term"].eq(term), required[2:]
    ].copy()
    selected = selected.sort_values("horizon").reset_index(drop=True)
    if selected["horizon"].tolist() != list(range(13)):
        raise ValueError(f"Panel {panel} must contain exactly horizons 0-12 once each.")
    if selected[["estimate", "conf_low_95", "conf_high_95", "n_obs"]].isna().any().any():
        raise ValueError(f"Panel {panel} contains missing plotting values.")
    if not (
        (selected["conf_low_95"] <= selected["estimate"])
        & (selected["estimate"] <= selected["conf_high_95"])
    ).all():
        raise ValueError(f"Panel {panel} has an estimate outside its confidence interval.")

    if panel == "A":
        model_rows = data.loc[data["model"].eq(model) & data["term"].eq(term)]
        if "inference_method" not in model_rows.columns or not model_rows["inference_method"].eq("two_way_country_month").all():
            raise ValueError("Panel A must use country x calendar-month two-way clustered inference.")
        if not selected["n_obs"].eq(5520).all():
            raise ValueError("Panel A does not match the frozen 5,520-observation results.")
    else:
        expected_n = 5520 - 20 * selected["horizon"]
        if not selected["n_obs"].eq(expected_n).all():
            raise ValueError("Panel B does not satisfy n_obs = 5520 - 20h.")

    for column in ("estimate", "conf_low_95", "conf_high_95"):
        selected[column] = selected[column] * PERCENT_SCALE
    return selected


def select_iqr() -> pd.DataFrame:
    data = pd.read_csv(IQR_FILE)
    required = [
        "model",
        "term",
        "horizon",
        "n_obs",
        "iqr_p25",
        "iqr_p75",
        "iqr_spread",
        "iqr_diff_pp_signed",
        "iqr_ci_low_95_pp_signed",
        "iqr_ci_high_95_pp_signed",
    ]
    missing = [column for column in required if column not in data.columns]
    if missing:
        raise ValueError(f"{IQR_FILE.name} missing columns: {missing}")
    data = data.loc[:, required].sort_values("horizon").reset_index(drop=True)
    if data["horizon"].tolist() != list(range(13)):
        raise ValueError("Panel c must contain exactly horizons 0-12 once each.")
    if not data["model"].eq(MODEL_B).all() or not data["term"].eq(TERM_B).all():
        raise ValueError("Panel c model or term identity changed.")
    if not data["n_obs"].eq(5520 - 20 * data["horizon"]).all():
        raise ValueError("Panel c does not satisfy n_obs = 5520 - 20h.")
    frozen = {
        "iqr_p25": -0.530254435150869,
        "iqr_p75": 0.17508512920189057,
        "iqr_spread": 0.7053395643527596,
    }
    for column, expected in frozen.items():
        if not np.allclose(data[column], expected, rtol=0.0, atol=1e-14):
            raise ValueError(f"Panel c frozen {column} changed.")
    data = data.rename(
        columns={
            "iqr_diff_pp_signed": "estimate",
            "iqr_ci_low_95_pp_signed": "conf_low_95",
            "iqr_ci_high_95_pp_signed": "conf_high_95",
        }
    )
    if not (
        (data["conf_low_95"] <= data["estimate"])
        & (data["estimate"] <= data["conf_high_95"])
    ).all():
        raise ValueError("Panel c has an estimate outside its saved 95% CI.")
    if not data["estimate"].lt(0).all():
        raise ValueError("Panel c signed IQR differential must remain negative.")
    return data


def percent_tick(value: float, _position: int) -> str:
    if abs(value) < 0.0005:
        value = 0.0
    return f"{value:.1f}%"


def style_axis(axis: plt.Axes) -> None:
    axis.axhline(0, color=COLORS["zero"], linewidth=0.62, linestyle=(0, (3, 2)), zorder=1)
    axis.grid(axis="y", color=COLORS["grid"], linewidth=0.44, zorder=0)
    axis.grid(axis="x", visible=False)
    axis.spines[["top", "right"]].set_visible(False)
    axis.spines[["left", "bottom"]].set_color(COLORS["axis"])
    axis.spines[["left", "bottom"]].set_linewidth(0.62)
    axis.tick_params(axis="both", colors=COLORS["text"], width=0.56, length=2.5, pad=2)
    axis.set_xlim(-0.25, 12.25)
    axis.set_xticks(range(0, 13, 2))
    axis.yaxis.set_major_locator(MaxNLocator(nbins=5, min_n_ticks=4))
    axis.yaxis.set_major_formatter(FuncFormatter(percent_tick))
    axis.set_xlabel("Horizon (months)", labelpad=4.5)


def padded_limits(data: pd.DataFrame) -> tuple[float, float]:
    low = min(float(data["conf_low_95"].min()), 0.0)
    high = max(float(data["conf_high_95"].max()), 0.0)
    span = high - low
    return low - 0.12 * span, high + 0.12 * span


def draw_panel(
    axis: plt.Axes,
    data: pd.DataFrame,
    color: str,
    fill: str,
    label: str,
    title: str,
    subtitle: str,
    ylabel: str,
    label_xytext: tuple[float, float] = (-23, 23),
) -> None:
    horizon = data["horizon"].to_numpy()
    estimate = data["estimate"].to_numpy()
    low = data["conf_low_95"].to_numpy()
    high = data["conf_high_95"].to_numpy()

    axis.fill_between(horizon, low, high, color=fill, alpha=0.16, linewidth=0, zorder=2)
    axis.plot(
        horizon,
        estimate,
        color=color,
        linewidth=1.32,
        marker="o",
        markersize=2.45,
        markerfacecolor=color,
        markeredgecolor=color,
        markeredgewidth=0.72,
        solid_capstyle="round",
        solid_joinstyle="round",
        zorder=4,
    )

    style_axis(axis)
    axis.set_ylim(*padded_limits(data))
    axis.set_ylabel(ylabel, labelpad=3.5)
    axis.set_title(title, loc="left", fontweight="semibold", pad=15, color=COLORS["text"])
    axis.text(
        0,
        1.02,
        subtitle,
        transform=axis.transAxes,
        ha="left",
        va="bottom",
        fontsize=5.35,
        color=COLORS["muted"],
    )
    axis.annotate(
        label,
        xy=(0, 1),
        xycoords="axes fraction",
        xytext=label_xytext,
        textcoords="offset points",
        ha="left",
        va="bottom",
        fontsize=8.15,
        fontweight="bold",
        color=COLORS["text"],
    )


def draw_iqr_summary(axis: plt.Axes, data: pd.DataFrame, label: str) -> None:
    row = data.loc[data["horizon"].eq(11)]
    if len(row) != 1:
        raise ValueError("Panel C requires exactly one frozen h=11 IQR result.")
    row = row.iloc[0]
    estimate = float(row["estimate"])
    low = float(row["conf_low_95"])
    high = float(row["conf_high_95"])
    if not (low < estimate < high and low < 0 < high):
        raise ValueError("Panel C h=11 estimate/CI changed or no longer crosses zero.")
    def signed(value: float) -> str:
        return f"{value:.2f}".replace("-", "−")

    axis.axvline(0, color=COLORS["zero"], linewidth=0.62, linestyle=(0, (3, 2)), zorder=1)
    axis.grid(axis="x", visible=False)
    axis.grid(axis="y", visible=False)
    axis.hlines(0, low, high, color=COLORS["pink"], linewidth=1.5, zorder=3)
    axis.plot(
        estimate,
        0,
        marker="o",
        markersize=5.0,
        markerfacecolor=COLORS["pink"],
        markeredgecolor="white",
        markeredgewidth=0.8,
        zorder=4,
    )

    axis.set_xlim(-0.50, 0.08)
    axis.set_ylim(-0.55, 0.55)
    axis.set_yticks([0], ["P75 − P25"])
    axis.set_xticks([-0.50, -0.25, 0.00])
    axis.xaxis.set_major_formatter(FuncFormatter(lambda value, _pos: f"{value:.2f}"))
    axis.set_xlabel("Response differential (percentage points)", labelpad=4.5)
    axis.spines[["top", "right", "left"]].set_visible(False)
    axis.spines["bottom"].set_color(COLORS["axis"])
    axis.spines["bottom"].set_linewidth(0.62)
    axis.tick_params(axis="x", colors=COLORS["text"], width=0.56, length=2.5, pad=2)
    axis.tick_params(axis="y", colors=COLORS["text"], width=0, length=0, pad=5)
    axis.set_title("IQR economic magnitude", loc="left", fontweight="semibold", pad=15, color=COLORS["text"])
    axis.text(
        0,
        1.02,
        "h = 11; P75 − P25 contrast with two-way clustered 95% CI",
        transform=axis.transAxes,
        ha="left",
        va="bottom",
        fontsize=5.35,
        color=COLORS["muted"],
    )
    axis.text(
        estimate,
        0.24,
        f"{signed(estimate)} pp\n95% CI [{signed(low)}, {signed(high)}]",
        ha="center",
        va="bottom",
        fontsize=5.8,
        color=COLORS["muted"],
        linespacing=1.25,
    )
    axis.annotate(
        label,
        xy=(0, 1),
        xycoords="axes fraction",
        xytext=(-23, 23),
        textcoords="offset points",
        ha="left",
        va="bottom",
        fontsize=8.15,
        fontweight="bold",
        color=COLORS["text"],
    )


def validate_panel_geometry(figure: plt.Figure, axis_a: plt.Axes, axis_b: plt.Axes, axis_c: plt.Axes) -> None:
    figure.canvas.draw()
    a, b, c = (axis.get_position() for axis in (axis_a, axis_b, axis_c))
    x_tolerance = 1.5 / (72 * figure.get_figwidth())
    y_tolerance = 1.5 / (72 * figure.get_figheight())
    if not (abs(a.x0 - b.x0) <= x_tolerance and abs(a.x1 - c.x1) <= x_tolerance):
        raise ValueError("Figure 2 panel outer edges are misaligned.")
    if not (abs(b.y0 - c.y0) <= y_tolerance and abs(b.y1 - c.y1) <= y_tolerance):
        raise ValueError("Figure 2 lower panels are misaligned.")


def main() -> None:
    verify_inputs()
    average = select_irf(MODEL_A_FILE, MODEL_A, TERM_A, "A")
    differential = select_irf(MODEL_B_FILE, MODEL_B, TERM_B, "B")
    iqr = select_iqr()
    if not differential["estimate"].lt(0).all():
        raise ValueError("Panel B estimates must be negative at all 13 horizons.")

    figure = plt.figure(figsize=(7.20, 4.05), facecolor="white")
    grid = figure.add_gridspec(2, 2, height_ratios=[1.14, 1.0], hspace=0.78, wspace=0.27)
    axis_a = figure.add_subplot(grid[0, :])
    axis_b = figure.add_subplot(grid[1, 0])
    axis_c = figure.add_subplot(grid[1, 1])
    draw_panel(
        axis_a,
        average,
        COLORS["blue"],
        COLORS["blue_fill"],
        "A",
        "Average oil-supply response",
        "Average response; shaded area = two-way clustered 95% CI",
        "Exchange-rate response (%)",
    )
    draw_panel(
        axis_b,
        differential,
        COLORS["pink"],
        COLORS["pink_fill"],
        "B",
        "Exposure heterogeneity",
        "Shock × exposure coefficient; shaded area = two-way clustered 95% CI",
        "Response differential (percentage points)",
        label_xytext=(-23, 33),
    )
    axis_b.yaxis.set_major_formatter(FuncFormatter(lambda value, _pos: f"{value:.1f}"))
    draw_iqr_summary(axis_c, iqr, "C")
    figure.subplots_adjust(left=0.092, right=0.978, top=0.89, bottom=0.125)

    validate_panel_geometry(figure, axis_a, axis_b, axis_c)

    metadata = {"Date": None}
    figure.savefig(OUT_BASE.with_suffix(".png"), dpi=DPI, facecolor="white", metadata={"Software": None})
    figure.savefig(
        OUT_BASE.with_suffix(".pdf"),
        dpi=DPI,
        facecolor="white",
        metadata={"CreationDate": None, "ModDate": None},
    )
    figure.savefig(OUT_BASE.with_suffix(".svg"), facecolor="white", metadata=metadata)
    plt.close(figure)


if __name__ == "__main__":
    main()
