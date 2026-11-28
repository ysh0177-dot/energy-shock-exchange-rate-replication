# -*- coding: utf-8 -*-
"""
R2_1_11_plot_horse_race_paths.py

Authoritative producer for the frozen R2.1 competing-characteristics
horse-race paths.

Input:
    results/tables/horse_race_plot_data.csv

The input is already the frozen POST-sign plotting dataset.

This script:
    - verifies the frozen POST input SHA-256
    - verifies the exact 8 × 2 × 13 structure
    - verifies plotting scale and h=11 reporting rule
    - does NOT re-estimate models
    - does NOT reverse signs
    - does NOT reconstruct confidence intervals
    - does NOT smooth or alter paths

Visual convention:
    Baseline B1:
        muted blue dashed line
        solid blue circular markers at every horizon
        light-blue 95% CI

    Augmented model:
        muted pink solid line
        solid pink circular markers at every horizon
        light-pink 95% CI

    h=11:
        the vertical dotted line identifies the frozen
        reporting horizon;
        points remain solid and are only slightly enlarged.

The augmented path is drawn first.
The baseline path is drawn above it so that near-overlap,
especially in Panel F, remains visible without altering data.

Outputs:
    results/figures/
    figure_g1_competing_traits_core_paths_20c.*

Formats:
    PNG
    PDF
    SVG
"""

from __future__ import annotations

import hashlib
from pathlib import Path

import matplotlib

matplotlib.use("Agg")

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from matplotlib.lines import Line2D
from matplotlib.ticker import FuncFormatter, MaxNLocator


# ============================================================
# 1. Locate replication package root
# ============================================================

ROOT = Path(__file__).resolve().parents[1]

TABLE_DIR = (
    ROOT
    / "results"
    / "tables"
)

FIGURE_DIR = ROOT / "results" / "figures"

INPUT_FILE = (
    TABLE_DIR
    / "horse_race_plot_data.csv"
)

OUTPUT_NAME = (
    "figure_g1_competing_traits_core_paths_20c"
)

OUTPUT_BASE = (
    FIGURE_DIR
    / OUTPUT_NAME
)


# ============================================================
# 2. Frozen POST input identity
# ============================================================

EXPECTED_INPUT_SHA256 = (
    "89e68ecb5dc4fcec2aefb4ff797d3ee88c9242550f188731e7af3aada136aba5"
)

REPORTING_HORIZON = 11

HORIZONS = list(
    range(13)
)

EXPECTED_ROWS = (
    8
    * 2
    * 13
)

DPI = 600


# ============================================================
# 3. Frozen schema
# ============================================================

EXPECTED_COLUMNS = [
    "facet_order",
    "facet_model_id",
    "facet_label",
    "reporting_group",
    "model_class",
    "joint_design",
    "horizon",
    "reporting_horizon",
    "n_obs",
    "same_sign_at_horizon",
    "augmented_minus_baseline",
    "augmented_minus_baseline_x100",
    "series_order",
    "series_id",
    "series_label",
    "estimate",
    "std_error",
    "conf_low_95",
    "conf_high_95",
    "p_value",
    "estimate_x100",
    "std_error_x100",
    "conf_low_95_x100",
    "conf_high_95_x100",
    "confidence_interval",
    "plotting_scale",
    "reporting_horizon_rule",
]


FACETS = [
    {
        "order": 1,
        "model_id": "HR_broad_comm",
        "source_label": "Broad commodity dependence",
        "title": "Broad commodity dependence",
        "reporting_group": "Individual",
        "model_class": "individual",
        "joint_design": "",
    },
    {
        "order": 2,
        "model_id": "HR_nonenergy_comm",
        "source_label": "Non-energy commodity dependence",
        "title": "Non-energy commodity dependence",
        "reporting_group": "Individual: discriminant",
        "model_class": "individual_discriminant",
        "joint_design": "",
    },
    {
        "order": 3,
        "model_id": "HR_reserve_buffer",
        "source_label": "Reserve buffer",
        "title": "Reserve buffer",
        "reporting_group": "Individual",
        "model_class": "individual",
        "joint_design": "",
    },
    {
        "order": 4,
        "model_id": "HR_kaopen",
        "source_label": "Capital-account openness",
        "title": "Capital-account openness",
        "reporting_group": "Individual",
        "model_class": "individual",
        "joint_design": "",
    },
    {
        "order": 5,
        "model_id": "HR_nfa_gdp",
        "source_label": "Net foreign assets / GDP",
        "title": "Net foreign assets / GDP",
        "reporting_group": "Individual",
        "model_class": "individual",
        "joint_design": "",
    },
    {
        "order": 6,
        "model_id": "HR_mon_framework",
        "source_label": (
            "Monetary framework: other vs inflation targeting"
        ),
        "title": "Monetary framework: other vs IT",
        "reporting_group": "Individual",
        "model_class": "individual",
        "joint_design": "",
    },
    {
        "order": 7,
        "model_id": "HR_joint_primary",
        "source_label": "Joint model: broad commodity measure",
        "title": "Joint: broad commodity measure",
        "reporting_group": "Joint",
        "model_class": "joint",
        "joint_design": "primary",
    },
    {
        "order": 8,
        "model_id": "HR_joint_discriminant",
        "source_label": (
            "Joint model: non-energy commodity measure"
        ),
        "title": "Joint: non-energy commodity measure",
        "reporting_group": "Joint",
        "model_class": "joint",
        "joint_design": "discriminant",
    },
]


EXPECTED_CONFIDENCE_INTERVAL = (
    "Two-sided 95% from fixest::confint"
)

EXPECTED_PLOTTING_SCALE = (
    "Raw log-point coefficient multiplied by 100 for display"
)

EXPECTED_REPORTING_HORIZON_RULE = (
    "h=11 frozen from the authoritative baseline before "
    "horse-race estimation"
)

EXPECTED_SERIES_LABELS = {
    "baseline": "Baseline B1",
    "augmented": "Augmented model",
}


# ============================================================
# 4. Visual style
# ============================================================

plt.rcParams.update(
    {
        "font.family": "sans-serif",
        "font.sans-serif": [
            "Inter",
            "Helvetica Neue",
            "Arial",
            "DejaVu Sans",
        ],

        "font.size": 7.1,
        "axes.labelsize": 7.5,
        "axes.titlesize": 8.0,
        "xtick.labelsize": 6.7,
        "ytick.labelsize": 6.7,
        "legend.fontsize": 6.6,

        "axes.linewidth": 0.65,
        "axes.unicode_minus": False,

        "svg.fonttype": "none",
        "svg.hashsalt": "ENEECO-R2-1-HORSE-RACE-R2.6",

        "pdf.fonttype": 42,
        "ps.fonttype": 42,
    }
)


COLORS = {
    # Baseline
    "baseline_line": "#6AA6CF",
    "baseline_line_dark": "#5B91B8",
    "baseline_band": "#DCEFF8",
    "baseline_band_edge": "#B8DCF4",

    # Augmented
    "augmented_line": "#E58FA3",
    "augmented_line_dark": "#C65C78",
    "augmented_band": "#F6C8D3",
    "augmented_band_edge": "#EAB5C2",

    # Neutral
    "zero": "#C8CDD2",
    "h11": "#A7A7A7",
    "grid": "#E2E4E7",
    "axis": "#BFC3C8",
    "text": "#2B2E33",
    "muted": "#6B7077",
    "white": "#FFFFFF",
}


AUGMENTED_LINEWIDTH = 1.80
BASELINE_LINEWIDTH = 1.60

# Clearly visible SOLID dots.
AUGMENTED_MARKER_SIZE = 3.45
BASELINE_MARKER_SIZE = 3.20

# Slightly larger SOLID dots at h=11.
H11_AUGMENTED_AREA = 29
H11_BASELINE_AREA = 24

BASELINE_CI_ALPHA = 0.29
AUGMENTED_CI_ALPHA = 0.32

BASELINE_CI_EDGE_ALPHA = 0.44
AUGMENTED_CI_EDGE_ALPHA = 0.44


# ============================================================
# 5. Deterministic metadata
# ============================================================

PNG_METADATA = {
    "Software": None,
}

PDF_METADATA = {
    "CreationDate": None,
    "ModDate": None,
}

SVG_METADATA = {
    "Date": None,
}


# ============================================================
# 6. Validation helpers
# ============================================================

def sha256_file(
    path: Path,
) -> str:

    digest = hashlib.sha256()

    with path.open("rb") as handle:
        for block in iter(
            lambda: handle.read(
                1024 * 1024
            ),
            b"",
        ):
            digest.update(block)

    return (
        digest
        .hexdigest()
        .lower()
    )


def parse_boolean_strict(
    series: pd.Series,
    label: str,
) -> pd.Series:

    normalized = (
        series
        .astype("string")
        .str.strip()
        .str.upper()
    )

    invalid = (
        normalized.isna()
        | ~normalized.isin(
            [
                "TRUE",
                "FALSE",
            ]
        )
    )

    if invalid.any():

        bad = sorted(
            normalized.loc[
                invalid
            ]
            .dropna()
            .unique()
            .tolist()
        )

        raise ValueError(
            f"{label} contains missing "
            f"or invalid values: {bad}"
        )

    return normalized.eq(
        "TRUE"
    )


def normalize_optional_text(
    series: pd.Series,
) -> pd.Series:

    return (
        series
        .astype("string")
        .fillna("")
        .str.strip()
    )


def assert_unique_text(
    df: pd.DataFrame,
    column: str,
    expected: str,
) -> None:

    observed = (
        normalize_optional_text(
            df[column]
        )
        .unique()
        .tolist()
    )

    if observed != [
        expected
    ]:
        raise ValueError(
            f"Unexpected {column}. "
            f"Expected {expected!r}; "
            f"observed {observed!r}."
        )


def assert_close(
    observed: pd.Series,
    expected: pd.Series,
    label: str,
    tolerance: float = 1e-12,
) -> None:

    observed_values = (
        observed
        .to_numpy(
            dtype=float
        )
    )

    expected_values = (
        expected
        .to_numpy(
            dtype=float
        )
    )

    if not np.allclose(
        observed_values,
        expected_values,
        rtol=0.0,
        atol=tolerance,
        equal_nan=False,
    ):

        maximum_error = np.max(
            np.abs(
                observed_values
                - expected_values
            )
        )

        raise ValueError(
            f"{label} differs from its frozen counterpart; "
            f"maximum absolute error = "
            f"{maximum_error:.17g}."
        )


# ============================================================
# 7. Load and validate frozen POST plotting data
# ============================================================

def load_and_validate_input(
) -> tuple[pd.DataFrame, str]:

    if not INPUT_FILE.exists():
        raise FileNotFoundError(
            f"Required input does not exist: "
            f"{INPUT_FILE}"
        )

    observed_hash = sha256_file(
        INPUT_FILE
    )

    if observed_hash != EXPECTED_INPUT_SHA256:
        raise ValueError(
            f"SHA-256 mismatch for "
            f"{INPUT_FILE.name}. "
            f"Expected {EXPECTED_INPUT_SHA256}; "
            f"observed {observed_hash}."
        )

    df = pd.read_csv(
        INPUT_FILE,
        float_precision="round_trip",
    )

    if (
        df.columns.tolist()
        != EXPECTED_COLUMNS
    ):

        missing = [
            column
            for column in EXPECTED_COLUMNS
            if column not in df.columns
        ]

        unexpected = [
            column
            for column in df.columns
            if column not in EXPECTED_COLUMNS
        ]

        raise ValueError(
            "Unexpected plot-data schema or column order. "
            f"Missing: {missing}; "
            f"unexpected: {unexpected}; "
            f"actual order: {df.columns.tolist()}."
        )

    if len(df) != EXPECTED_ROWS:
        raise ValueError(
            f"Expected {EXPECTED_ROWS} plot rows; "
            f"observed {len(df)}."
        )

    integer_columns = [
        "facet_order",
        "horizon",
        "n_obs",
        "series_order",
    ]

    numeric_columns = [
        "estimate",
        "std_error",
        "conf_low_95",
        "conf_high_95",
        "p_value",
        "estimate_x100",
        "std_error_x100",
        "conf_low_95_x100",
        "conf_high_95_x100",
    ]

    for column in (
        integer_columns
        + numeric_columns
    ):

        converted = pd.to_numeric(
            df[column],
            errors="coerce",
        )

        if (
            converted.isna().any()
            or not np.isfinite(
                converted
            ).all()
        ):
            raise ValueError(
                f"{column} contains missing, "
                "nonnumeric, or nonfinite values."
            )

        df[column] = converted

    for column in integer_columns:

        if not np.equal(
            df[column],
            np.floor(
                df[column]
            ),
        ).all():
            raise ValueError(
                f"{column} contains a noninteger value."
            )

        df[column] = (
            df[column]
            .astype(int)
        )

    df[
        "reporting_horizon"
    ] = parse_boolean_strict(
        df[
            "reporting_horizon"
        ],
        "reporting_horizon",
    )

    df[
        "joint_design"
    ] = normalize_optional_text(
        df[
            "joint_design"
        ]
    )

    assert_unique_text(
        df,
        "confidence_interval",
        EXPECTED_CONFIDENCE_INTERVAL,
    )

    assert_unique_text(
        df,
        "plotting_scale",
        EXPECTED_PLOTTING_SCALE,
    )

    assert_unique_text(
        df,
        "reporting_horizon_rule",
        EXPECTED_REPORTING_HORIZON_RULE,
    )

    expected_model_ids = [
        facet[
            "model_id"
        ]
        for facet in FACETS
    ]

    if set(
        df[
            "facet_model_id"
        ]
    ) != set(
        expected_model_ids
    ):
        raise ValueError(
            "The plot data do not contain exactly "
            "the frozen eight augmented models."
        )

    for facet in FACETS:

        part = df.loc[
            df[
                "facet_model_id"
            ].eq(
                facet[
                    "model_id"
                ]
            )
        ].copy()

        if len(part) != 26:
            raise ValueError(
                f"{facet['model_id']} must contain 26 rows; "
                f"observed {len(part)}."
            )

        identity_expectations = {
            "facet_order": facet["order"],
            "facet_label": facet["source_label"],
            "reporting_group": facet["reporting_group"],
            "model_class": facet["model_class"],
            "joint_design": facet["joint_design"],
        }

        for (
            column,
            expected,
        ) in identity_expectations.items():

            observed = (
                part[
                    column
                ]
                .unique()
                .tolist()
            )

            if observed != [
                expected
            ]:
                raise ValueError(
                    f"Unexpected {column} for "
                    f"{facet['model_id']}. "
                    f"Expected {expected!r}; "
                    f"observed {observed!r}."
                )

    key_counts = (
        df.groupby(
            [
                "facet_model_id",
                "series_id",
                "horizon",
            ],
            dropna=False,
        )
        .size()
        .reset_index(
            name="n"
        )
    )

    if (
        len(key_counts)
        != EXPECTED_ROWS
        or not key_counts[
            "n"
        ].eq(1).all()
    ):
        raise ValueError(
            "The facet-model, series, and horizon key "
            "is not complete and unique."
        )

    if set(
        df[
            "series_id"
        ]
    ) != {
        "baseline",
        "augmented",
    }:
        raise ValueError(
            "series_id must contain only baseline and augmented."
        )

    expected_series_order = (
        df[
            "series_id"
        ]
        .map(
            {
                "baseline": 1,
                "augmented": 2,
            }
        )
    )

    if not df[
        "series_order"
    ].eq(
        expected_series_order
    ).all():
        raise ValueError(
            "series_order does not match "
            "the frozen series registry."
        )

    expected_series_labels = (
        df[
            "series_id"
        ]
        .map(
            EXPECTED_SERIES_LABELS
        )
    )

    if not df[
        "series_label"
    ].eq(
        expected_series_labels
    ).all():
        raise ValueError(
            "series_label does not match "
            "the frozen series registry."
        )

    if set(
        df[
            "horizon"
        ]
    ) != set(
        HORIZONS
    ):
        raise ValueError(
            "The plot data do not contain all and only "
            "horizons 0 through 12."
        )

    if not df[
        "reporting_horizon"
    ].eq(
        df[
            "horizon"
        ].eq(
            REPORTING_HORIZON
        )
    ).all():
        raise ValueError(
            "reporting_horizon must identify "
            "h=11 and no other horizon."
        )

    expected_n_obs = (
        5520
        - 20
        * df[
            "horizon"
        ]
    )

    if not df[
        "n_obs"
    ].eq(
        expected_n_obs
    ).all():
        raise ValueError(
            "n_obs violates the frozen "
            "5520 - 20h sample-size rule."
        )

    if not (
        df[
            "conf_low_95"
        ].le(
            df[
                "estimate"
            ]
        ).all()
        and
        df[
            "estimate"
        ].le(
            df[
                "conf_high_95"
            ]
        ).all()
        and
        df[
            "conf_low_95_x100"
        ].le(
            df[
                "estimate_x100"
            ]
        ).all()
        and
        df[
            "estimate_x100"
        ].le(
            df[
                "conf_high_95_x100"
            ]
        ).all()
    ):
        raise ValueError(
            "At least one frozen confidence interval "
            "is internally unordered."
        )

    for (
        raw_column,
        display_column,
    ) in [
        (
            "estimate",
            "estimate_x100",
        ),
        (
            "std_error",
            "std_error_x100",
        ),
        (
            "conf_low_95",
            "conf_low_95_x100",
        ),
        (
            "conf_high_95",
            "conf_high_95_x100",
        ),
    ]:

        assert_close(
            df[
                display_column
            ],
            df[
                raw_column
            ]
            * 100.0,
            (
                f"{display_column} versus "
                f"100 * {raw_column}"
            ),
        )

    baseline = df.loc[
        df[
            "series_id"
        ].eq(
            "baseline"
        )
    ].copy()

    augmented = df.loc[
        df[
            "series_id"
        ].eq(
            "augmented"
        )
    ].copy()

    baseline_only_missing_columns = [
        "same_sign_at_horizon",
        "augmented_minus_baseline",
        "augmented_minus_baseline_x100",
    ]

    if not baseline[
        baseline_only_missing_columns
    ].isna().all().all():
        raise ValueError(
            "Baseline rows must not carry augmented-minus-baseline "
            "or sign fields."
        )

    if augmented[
        baseline_only_missing_columns
    ].isna().any().any():
        raise ValueError(
            "Augmented rows must carry their frozen "
            "difference and sign fields."
        )

    baseline_value_columns = [
        "estimate_x100",
        "std_error_x100",
        "conf_low_95_x100",
        "conf_high_95_x100",
        "p_value",
        "n_obs",
    ]

    baseline_reference = (
        baseline.loc[
            baseline[
                "facet_model_id"
            ].eq(
                FACETS[0][
                    "model_id"
                ]
            )
        ]
        .sort_values(
            "horizon"
        )
        .reset_index(
            drop=True
        )
    )

    for facet in FACETS[1:]:

        comparison = (
            baseline.loc[
                baseline[
                    "facet_model_id"
                ].eq(
                    facet[
                        "model_id"
                    ]
                )
            ]
            .sort_values(
                "horizon"
            )
            .reset_index(
                drop=True
            )
        )

        if comparison[
            "horizon"
        ].tolist() != HORIZONS:
            raise ValueError(
                "Incomplete baseline horizon path for "
                f"{facet['model_id']}."
            )

        for column in baseline_value_columns:

            assert_close(
                comparison[
                    column
                ],
                baseline_reference[
                    column
                ],
                (
                    f"Repeated baseline "
                    f"{column} for "
                    f"{facet['model_id']}"
                ),
                tolerance=1e-15,
            )

    return (
        df.sort_values(
            [
                "facet_order",
                "series_order",
                "horizon",
            ]
        )
        .reset_index(
            drop=True
        ),
        observed_hash,
    )


# ============================================================
# 8. Plot helpers
# ============================================================

def y_tick_format(
    value: float,
    _position: int,
) -> str:

    if abs(value) < 5e-10:
        return "0"

    return f"{value:.2f}"


def common_y_limits(
    df: pd.DataFrame,
) -> tuple[float, float]:

    lower = min(
        float(
            df[
                "conf_low_95_x100"
            ].min()
        ),
        0.0,
    )

    upper = max(
        float(
            df[
                "conf_high_95_x100"
            ].max()
        ),
        0.0,
    )

    span = (
        upper
        - lower
    )

    padding = max(
        0.06,
        span * 0.09,
    )

    lower_limit = (
        np.floor(
            (
                lower
                - padding
            )
            * 10.0
        )
        / 10.0
    )

    upper_limit = (
        np.ceil(
            (
                upper
                + padding
            )
            * 10.0
        )
        / 10.0
    )

    return (
        float(
            lower_limit
        ),
        float(
            upper_limit
        ),
    )


def set_common_axis_style(
    ax: plt.Axes,
    y_limits: tuple[float, float],
) -> None:

    ax.axhline(
        0,
        color=COLORS["zero"],
        linewidth=0.70,
        linestyle=(
            0,
            (
                3,
                2,
            ),
        ),
        zorder=0,
    )

    ax.axvline(
        REPORTING_HORIZON,
        color=COLORS["h11"],
        linewidth=0.70,
        linestyle=(
            0,
            (
                1.5,
                2.2,
            ),
        ),
        zorder=0,
    )

    ax.set_axisbelow(
        True
    )

    ax.grid(
        axis="y",
        color=COLORS["grid"],
        linewidth=0.50,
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
            0.60
        )

    ax.tick_params(
        axis="both",
        colors=COLORS["muted"],
        width=0.60,
        length=2.6,
        pad=2,
    )

    ax.set_xlim(
        -0.25,
        12.25,
    )

    ax.set_xticks(
        range(
            0,
            13,
            2,
        )
    )

    ax.set_ylim(
        *y_limits
    )

    ax.yaxis.set_major_locator(
        MaxNLocator(
            nbins=5
        )
    )

    ax.yaxis.set_major_formatter(
        FuncFormatter(
            y_tick_format
        )
    )


def draw_confidence_band(
    ax: plt.Axes,
    data: pd.DataFrame,
    fill_color: str,
    edge_color: str,
    fill_alpha: float,
    edge_alpha: float,
    zorder: int,
) -> None:

    ordered = (
        data
        .sort_values(
            "horizon"
        )
    )

    x = (
        ordered[
            "horizon"
        ]
        .to_numpy(
            dtype=float
        )
    )

    lower = (
        ordered[
            "conf_low_95_x100"
        ]
        .to_numpy(
            dtype=float
        )
    )

    upper = (
        ordered[
            "conf_high_95_x100"
        ]
        .to_numpy(
            dtype=float
        )
    )

    ax.fill_between(
        x,
        lower,
        upper,
        color=fill_color,
        alpha=fill_alpha,
        linewidth=0,
        zorder=zorder,
    )

    ax.plot(
        x,
        lower,
        color=edge_color,
        linewidth=0.40,
        alpha=edge_alpha,
        zorder=zorder + 1,
    )

    ax.plot(
        x,
        upper,
        color=edge_color,
        linewidth=0.40,
        alpha=edge_alpha,
        zorder=zorder + 1,
    )


def draw_augmented_path(
    ax: plt.Axes,
    data: pd.DataFrame,
) -> None:

    ordered = (
        data
        .sort_values(
            "horizon"
        )
    )

    x = (
        ordered[
            "horizon"
        ]
        .to_numpy(
            dtype=float
        )
    )

    estimate = (
        ordered[
            "estimate_x100"
        ]
        .to_numpy(
            dtype=float
        )
    )

    # Pink solid line + fully solid pink dots.
    ax.plot(
        x,
        estimate,
        color=COLORS[
            "augmented_line"
        ],
        linewidth=(
            AUGMENTED_LINEWIDTH
        ),
        linestyle="-",
        marker="o",
        markersize=(
            AUGMENTED_MARKER_SIZE
        ),
        markerfacecolor=COLORS[
            "augmented_line"
        ],
        markeredgecolor=COLORS[
            "augmented_line"
        ],
        markeredgewidth=0,
        solid_capstyle="round",
        solid_joinstyle="round",
        zorder=5,
    )


def draw_baseline_path(
    ax: plt.Axes,
    data: pd.DataFrame,
) -> None:

    ordered = (
        data
        .sort_values(
            "horizon"
        )
    )

    x = (
        ordered[
            "horizon"
        ]
        .to_numpy(
            dtype=float
        )
    )

    estimate = (
        ordered[
            "estimate_x100"
        ]
        .to_numpy(
            dtype=float
        )
    )

    # Blue dashed line + fully solid blue dots.
    # Drawn second so overlap remains identifiable.
    ax.plot(
        x,
        estimate,
        color=COLORS[
            "baseline_line"
        ],
        linewidth=(
            BASELINE_LINEWIDTH
        ),
        linestyle=(
            0,
            (
                4.2,
                2.4,
            ),
        ),
        marker="o",
        markersize=(
            BASELINE_MARKER_SIZE
        ),
        markerfacecolor=COLORS[
            "baseline_line"
        ],
        markeredgecolor=COLORS[
            "baseline_line"
        ],
        markeredgewidth=0,
        solid_capstyle="round",
        solid_joinstyle="round",
        zorder=6,
    )


def draw_h11_markers(
    ax: plt.Axes,
    baseline: pd.DataFrame,
    augmented: pd.DataFrame,
) -> None:

    baseline_y = float(
        baseline.loc[
            baseline[
                "horizon"
            ].eq(
                REPORTING_HORIZON
            ),
            "estimate_x100",
        ].iloc[0]
    )

    augmented_y = float(
        augmented.loc[
            augmented[
                "horizon"
            ].eq(
                REPORTING_HORIZON
            ),
            "estimate_x100",
        ].iloc[0]
    )

    # h=11 augmented:
    # still a pure SOLID pink dot, only slightly larger.
    ax.scatter(
        [
            REPORTING_HORIZON
        ],
        [
            augmented_y
        ],
        s=H11_AUGMENTED_AREA,
        facecolor=COLORS[
            "augmented_line"
        ],
        edgecolor=COLORS[
            "augmented_line"
        ],
        linewidth=0,
        zorder=9,
    )

    # h=11 baseline:
    # still a pure SOLID blue dot, slightly smaller and on top.
    ax.scatter(
        [
            REPORTING_HORIZON
        ],
        [
            baseline_y
        ],
        s=H11_BASELINE_AREA,
        facecolor=COLORS[
            "baseline_line"
        ],
        edgecolor=COLORS[
            "baseline_line"
        ],
        linewidth=0,
        zorder=10,
    )


def draw_facet(
    ax: plt.Axes,
    df: pd.DataFrame,
    facet: dict,
    panel_letter: str,
    y_limits: tuple[float, float],
) -> None:

    facet_data = (
        df.loc[
            df[
                "facet_model_id"
            ].eq(
                facet[
                    "model_id"
                ]
            )
        ]
    )

    baseline = (
        facet_data.loc[
            facet_data[
                "series_id"
            ].eq(
                "baseline"
            )
        ]
    )

    augmented = (
        facet_data.loc[
            facet_data[
                "series_id"
            ].eq(
                "augmented"
            )
        ]
    )

    # Confidence bands
    draw_confidence_band(
        ax=ax,
        data=baseline,
        fill_color=COLORS[
            "baseline_band"
        ],
        edge_color=COLORS[
            "baseline_band_edge"
        ],
        fill_alpha=(
            BASELINE_CI_ALPHA
        ),
        edge_alpha=(
            BASELINE_CI_EDGE_ALPHA
        ),
        zorder=1,
    )

    draw_confidence_band(
        ax=ax,
        data=augmented,
        fill_color=COLORS[
            "augmented_band"
        ],
        edge_color=COLORS[
            "augmented_band_edge"
        ],
        fill_alpha=(
            AUGMENTED_CI_ALPHA
        ),
        edge_alpha=(
            AUGMENTED_CI_EDGE_ALPHA
        ),
        zorder=3,
    )

    # Augmented first, baseline second.
    draw_augmented_path(
        ax,
        augmented,
    )

    draw_baseline_path(
        ax,
        baseline,
    )

    # h=11 remains SOLID.
    draw_h11_markers(
        ax,
        baseline,
        augmented,
    )

    set_common_axis_style(
        ax,
        y_limits,
    )

    ax.set_title(
        facet[
            "title"
        ],
        loc="left",
        fontweight="semibold",
        color=COLORS[
            "text"
        ],
        pad=7,
    )

    ax.text(
        -0.085,
        1.105,
        panel_letter,
        transform=ax.transAxes,
        ha="left",
        va="top",
        fontsize=9.3,
        fontweight="bold",
        color=COLORS[
            "text"
        ],
    )


# ============================================================
# 9. Save helpers
# ============================================================

def save_output_family(
    fig: plt.Figure,
    output_base: Path,
) -> list[Path]:

    output_base.parent.mkdir(
        parents=True,
        exist_ok=True,
    )

    png_file = (
        output_base
        .with_suffix(
            ".png"
        )
    )

    pdf_file = (
        output_base
        .with_suffix(
            ".pdf"
        )
    )

    svg_file = (
        output_base
        .with_suffix(
            ".svg"
        )
    )

    fig.savefig(
        png_file,
        dpi=DPI,
        facecolor="white",
        metadata=PNG_METADATA,
    )

    fig.savefig(
        pdf_file,
        dpi=DPI,
        facecolor="white",
        metadata=PDF_METADATA,
    )

    fig.savefig(
        svg_file,
        facecolor="white",
        metadata=SVG_METADATA,
    )

    return [
        png_file,
        pdf_file,
        svg_file,
    ]


# ============================================================
# 10. Main
# ============================================================

def main() -> None:

    producer = (
        Path(__file__)
        .resolve()
    )

    print(
        "PRODUCER | "
        f"{producer}"
    )

    print(
        "PRODUCER SHA256 | "
        f"{sha256_file(producer)}"
    )

    plot_data, input_hash = (
        load_and_validate_input()
    )

    print(
        "INPUT PASS | "
        f"{INPUT_FILE.name} | "
        f"{input_hash}"
    )

    print(
        "STRUCTURE PASS | "
        "8 facets × 2 series × "
        "13 horizons = 208 rows"
    )

    y_limits = (
        common_y_limits(
            plot_data
        )
    )

    fig, axes = plt.subplots(
        4,
        2,
        figsize=(
            7.05,
            8.15,
        ),
        sharex=True,
        sharey=True,
        facecolor="white",
    )

    for (
        index,
        (
            ax,
            facet,
        ),
    ) in enumerate(
        zip(
            axes.flat,
            FACETS,
        )
    ):

        draw_facet(
            ax,
            plot_data,
            facet,
            chr(
                ord("A")
                + index
            ),
            y_limits,
        )

    for row_index in range(4):

        for column_index in range(2):

            ax = axes[
                row_index,
                column_index,
            ]

            if column_index == 1:
                ax.tick_params(
                    labelleft=False
                )

            if row_index < 3:
                ax.tick_params(
                    labelbottom=False
                )

    # ========================================================
    # Legend: SOLID colored dots
    # ========================================================

    legend_handles = [
        Line2D(
            [0],
            [0],
            color=COLORS[
                "baseline_line"
            ],
            linewidth=(
                BASELINE_LINEWIDTH
            ),
            linestyle=(
                0,
                (
                    4.2,
                    2.4,
                ),
            ),
            marker="o",
            markersize=3.8,
            markerfacecolor=COLORS[
                "baseline_line"
            ],
            markeredgecolor=COLORS[
                "baseline_line"
            ],
            markeredgewidth=0,
            label=EXPECTED_SERIES_LABELS[
                "baseline"
            ],
        ),
        Line2D(
            [0],
            [0],
            color=COLORS[
                "augmented_line"
            ],
            linewidth=(
                AUGMENTED_LINEWIDTH
            ),
            linestyle="-",
            marker="o",
            markersize=4.0,
            markerfacecolor=COLORS[
                "augmented_line"
            ],
            markeredgecolor=COLORS[
                "augmented_line"
            ],
            markeredgewidth=0,
            label=EXPECTED_SERIES_LABELS[
                "augmented"
            ],
        ),
        Line2D(
            [0],
            [0],
            color=COLORS[
                "h11"
            ],
            linewidth=0.75,
            linestyle=(
                0,
                (
                    1.5,
                    2.2,
                ),
            ),
            label=(
                "Pre-specified h=11"
            ),
        ),
    ]

    fig.legend(
        handles=legend_handles,
        loc="upper center",
        bbox_to_anchor=(
            0.54,
            0.987,
        ),
        ncol=3,
        frameon=False,
        handlelength=2.15,
        handletextpad=0.42,
        columnspacing=1.15,
        fontsize=6.6,
    )

    # ========================================================
    # Shared labels
    # ========================================================

    fig.text(
        0.018,
        0.505,
        (
            "Core Shock × Exposure "
            "coefficient (×100)"
        ),
        ha="center",
        va="center",
        rotation="vertical",
        fontsize=7.5,
        color=COLORS[
            "text"
        ],
    )

    fig.text(
        0.54,
        0.040,
        "Horizon (months)",
        ha="center",
        va="center",
        fontsize=7.5,
        color=COLORS[
            "text"
        ],
    )

    fig.text(
        0.985,
        0.014,
        (
            "Shaded areas are two-sided 95% CIs. "
            "The vertical dotted line identifies the "
            "pre-specified h=11. "
            "IT = inflation targeting."
        ),
        ha="right",
        va="bottom",
        fontsize=5.55,
        color=COLORS[
            "muted"
        ],
    )

    fig.subplots_adjust(
        left=0.105,
        right=0.985,
        top=0.945,
        bottom=0.080,
        hspace=0.42,
        wspace=0.20,
    )

    # ========================================================
    # Formal figure outputs
    # ========================================================

    output_files = (
        save_output_family(
            fig,
            OUTPUT_BASE,
        )
    )

    plt.close(
        fig
    )

    print(
        "R2.1 horse-race figure completed"
    )

    print(
        "================================"
    )

    print(
        "FORMAL OUTPUTS"
    )

    for output_file in output_files:

        print(
            "OUTPUT | "
            f"{output_file} | "
            f"{sha256_file(output_file)}"
        )


if __name__ == "__main__":
    main()