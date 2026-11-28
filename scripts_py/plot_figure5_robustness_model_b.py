from __future__ import annotations

import hashlib
from pathlib import Path

import matplotlib as mpl
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from matplotlib.colors import to_rgb
from matplotlib.patches import Patch, Rectangle




ROOT = Path(__file__).resolve().parents[1]
MAIN_CSV = ROOT / "results" / "tables" / "panel_lp_model_b_20c_irf_key_terms.csv"
WILD_CSV = ROOT / "results" / "tables" / "model_b_wild_bootstrap.csv"
DK_CSV = ROOT / "results" / "tables" / "model_b_driscoll_kraay.csv"
OUTDIR = ROOT / "results" / "figures"
OUTBASE = OUTDIR / "figure5_robustness_model_b"

EXPECTED_HASHES = {
    MAIN_CSV: "8f3731f6ead63795f85e87503d14d70dfbe307fedba78d0a8c34153dcccd6a78",
    WILD_CSV: "789dc4b34678a055b97b14e0dbc12c9179f79c018e6cae9e8ccf414a0e5f6803",
    DK_CSV: "d0b9eac6465372a5a36564258ef3e69d589385e09da423b570d2f35e701ac394",
}

MODEL_SPECS = {
    "B1": {
        "title": "B1 exposure heterogeneity",
        "term": "oil_supply_z_x_exposure_lag1y_z",
        "main_model": "Model_B1_oil_supply_x_energy_exposure_20c",
        "wild_model": "Model_B1_oil_supply_x_energy_exposure",
        "dk_model": "Model_B1_oil_supply_x_energy_exposure_20c",
    },
    "B2": {
        "title": "B2 GPT-conditioned exposure",
        "term": "oil_supply_z_x_exposure_lag1y_z_x_gpt_z",
        "main_model": "Model_B2_oil_supply_x_energy_exposure_x_GPT_20c",
        "wild_model": "Model_B2_oil_supply_x_energy_exposure_x_GPT",
        "dk_model": "Model_B2_oil_supply_x_energy_exposure_x_GPT_20c",
    },
}

PINK = "#E4869C"
BLUE = "#78ACCF"
NEUTRAL = "#FAFAFA"
GRID = "#E4E6E8"
TEXT = "#26282A"
MUTED = "#6E7378"


def sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as handle:
        for block in iter(lambda: handle.read(1 << 20), b""):
            digest.update(block)
    return digest.hexdigest()


def stars(p_value: float) -> str:
    if p_value < 0.01:
        return "***"
    if p_value < 0.05:
        return "**"
    if p_value < 0.10:
        return "*"
    return ""


def blend_with_white(color: str, strength: float) -> tuple[float, float, float]:
    rgb = np.asarray(to_rgb(color))
    return tuple(1.0 - float(strength) * (1.0 - rgb))


def select_path(frame: pd.DataFrame, model: str, term: str, label: str) -> pd.DataFrame:
    selected = frame.loc[frame["model"].eq(model) & frame["term"].eq(term)].copy()
    selected = selected.sort_values("horizon").reset_index(drop=True)
    expected_horizons = np.arange(13)
    if len(selected) != 13 or not np.array_equal(selected["horizon"].to_numpy(), expected_horizons):
        raise RuntimeError(f"{label} must contain exactly one row for each horizon 0-12.")
    if selected["horizon"].duplicated().any():
        raise RuntimeError(f"{label} contains duplicate horizons.")
    return selected


def load_and_validate() -> dict[str, dict[str, np.ndarray]]:
    for path, expected_hash in EXPECTED_HASHES.items():
        if sha256(path).lower() != expected_hash:
            raise RuntimeError(f"Frozen input changed: {path.name}")

    main = pd.read_csv(MAIN_CSV)
    wild = pd.read_csv(WILD_CSV)
    dk = pd.read_csv(DK_CSV)

    required_main = {"model", "horizon", "term", "estimate", "p_value"}
    required_wild = {"model", "horizon", "term", "estimate", "wild_bootstrap_p"}
    required_dk = {"model", "horizon", "term", "estimate", "dk_p_value"}
    for name, frame, required in [
        ("main", main, required_main),
        ("wild", wild, required_wild),
        ("DK", dk, required_dk),
    ]:
        missing = required.difference(frame.columns)
        if missing:
            raise RuntimeError(f"{name} file is missing columns: {sorted(missing)}")

    if "country_cluster_role" in wild.columns:
        roles = set(wild["country_cluster_role"].astype("string").fillna(""))
        if roles != {"diagnostic_only_not_baseline"}:
            raise RuntimeError("Wild-bootstrap country-cluster diagnostic role is not frozen as expected.")

    output: dict[str, dict[str, np.ndarray]] = {}
    for panel, spec in MODEL_SPECS.items():
        main_path = select_path(main, spec["main_model"], spec["term"], f"{panel} main")
        wild_path = select_path(wild, spec["wild_model"], spec["term"], f"{panel} wild")
        dk_path = select_path(dk, spec["dk_model"], spec["term"], f"{panel} DK")

        estimates = main_path["estimate"].to_numpy(float)
        if not np.allclose(estimates, wild_path["estimate"].to_numpy(float), rtol=0, atol=5e-12):
            raise RuntimeError(f"{panel} estimates differ between main and wild files.")
        if not np.allclose(estimates, dk_path["estimate"].to_numpy(float), rtol=0, atol=5e-12):
            raise RuntimeError(f"{panel} estimates differ between main and DK files.")

        p_matrix = np.vstack(
            [
                main_path["p_value"].to_numpy(float),
                wild_path["wild_bootstrap_p"].to_numpy(float),
                dk_path["dk_p_value"].to_numpy(float),
            ]
        )
        if not np.isfinite(estimates).all() or not np.isfinite(p_matrix).all():
            raise RuntimeError(f"{panel} contains missing or non-finite estimates/p-values.")
        if ((p_matrix < 0) | (p_matrix > 1)).any():
            raise RuntimeError(f"{panel} contains p-values outside [0, 1].")

        output[panel] = {"estimate": estimates, "p": p_matrix}
    return output


def draw_panel(
    ax: plt.Axes,
    estimates: np.ndarray,
    p_values: np.ndarray,
    title: str,
) -> None:
    row_labels = ["Two-way\ncluster", "Wild cluster\nbootstrap", "Driscoll-\nKraay"]
    for row in range(3):
        for horizon in range(13):
            estimate = float(estimates[horizon])
            p_value = float(p_values[row, horizon])
            mark = stars(p_value)
            base = PINK if estimate > 0 else BLUE if estimate < 0 else NEUTRAL
            strength = {"": 0.08, "*": 0.17, "**": 0.27, "***": 0.39}[mark]
            face = blend_with_white(base, strength) if estimate != 0 else NEUTRAL
            ax.add_patch(
                Rectangle(
                    (horizon + 0.03, row + 0.06),
                    0.94,
                    0.86,
                    facecolor=face,
                    edgecolor=GRID,
                    linewidth=0.65,
                )
            )
            sign = "+" if estimate > 0 else "\u2212" if estimate < 0 else "0"
            ax.text(
                horizon + 0.5,
                row + 0.49,
                f"{sign}{mark}",
                ha="center",
                va="center",
                fontsize=6.5,
                color=TEXT,
            )

    ax.set_xlim(0, 13)
    ax.set_ylim(3, 0)
    ax.set_xticks(np.arange(13) + 0.5, [str(i) for i in range(13)])
    ax.set_yticks(np.arange(3) + 0.49, row_labels)
    ax.set_xlabel("Horizon (months)", labelpad=4)
    ax.tick_params(axis="x", length=2.5, width=0.55, pad=2)
    ax.tick_params(axis="y", length=0, pad=6)
    for spine in ax.spines.values():
        spine.set_visible(False)
    ax.set_title(title, loc="left", fontsize=8.0, fontweight="bold", color=TEXT, pad=6)


def build_figure(data: dict[str, dict[str, np.ndarray]]) -> plt.Figure:
    mpl.rcParams.update(
        {
            "font.family": "sans-serif",
            "font.sans-serif": ["Arial", "Helvetica", "DejaVu Sans", "sans-serif"],
            "font.size": 6.5,
            "axes.labelsize": 6.6,
            "xtick.labelsize": 5.8,
            "ytick.labelsize": 6.0,
            "legend.fontsize": 6.0,
            "svg.fonttype": "none",
            "pdf.fonttype": 42,
            "axes.unicode_minus": True,
        }
    )

    fig = plt.figure(figsize=(7.05, 3.65), facecolor="white")
    grid = fig.add_gridspec(
        2,
        1,
        left=0.16,
        right=0.985,
        top=0.91,
        bottom=0.22,
        hspace=0.73,
    )
    ax_a = fig.add_subplot(grid[0, 0])
    ax_b = fig.add_subplot(grid[1, 0])
    draw_panel(ax_a, data["B1"]["estimate"], data["B1"]["p"], MODEL_SPECS["B1"]["title"])
    draw_panel(ax_b, data["B2"]["estimate"], data["B2"]["p"], MODEL_SPECS["B2"]["title"])

    fig.canvas.draw()
    for label, ax in [("A", ax_a), ("B", ax_b)]:
        bbox = ax.get_position()
        fig.text(
            0.025,
            bbox.y1 + 0.012,
            label,
            fontsize=8.5,
            fontweight="bold",
            ha="left",
            va="bottom",
            color=TEXT,
        )

    fig.text(
        0.985,
        0.105,
        "Cell intensity reflects significance level; cell text reports estimate sign and stars",
        ha="right",
        va="center",
        fontsize=5.5,
        color=MUTED,
    )
    handles = [
        Patch(facecolor=blend_with_white(PINK, 0.33), edgecolor=GRID, label="positive estimate"),
        Patch(facecolor=blend_with_white(BLUE, 0.33), edgecolor=GRID, label="negative estimate"),
    ]
    fig.legend(
        handles=handles,
        loc="lower left",
        bbox_to_anchor=(0.16, 0.055),
        ncol=2,
        frameon=False,
        handlelength=1.25,
        columnspacing=2.1,
        borderaxespad=0,
    )
    return fig


def main() -> None:
    data = load_and_validate()
    fig = build_figure(data)
    fig.canvas.draw()
    fig.savefig(OUTBASE.with_suffix(".png"), dpi=600, facecolor="white")
    fig.savefig(OUTBASE.with_suffix(".svg"), facecolor="white")
    fig.savefig(OUTBASE.with_suffix(".pdf"), facecolor="white")
    plt.close(fig)


if __name__ == "__main__":
    main()
