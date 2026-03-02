#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.9"
# dependencies = [
#     "click",
#     "loguru",
#     "matplotlib",
#     "rich",
# ]
# ///
"""Generate benchmark comparison charts from tasty-bench CSV output.

Expects CSV produced by: stack bench --benchmark-arguments='--csv FILE'
Format: Name,Mean (ps),2*Stdev (ps),Allocated,Copied,Peak Memory

Produces a two-panel SVG showing per-operation performance ratios
relative to a baseline implementation (default: hashtables-basic).
"""

from __future__ import annotations

import csv
import sys
from collections import defaultdict
from pathlib import Path

import click
import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
from loguru import logger
from rich.console import Console
from rich.table import Table

# ── Constants ───────────────────────────────────────────────────────

IMPL_DISPLAY: dict[str, str] = {
    "hashtables-basic": "HT-Basic",
    "hashtables-cuckoo": "HT-Cuckoo",
    "hashtables-linear": "HT-Linear",
    "elastic-funnel": "Funnel",
    "elastic-elastic": "Elastic",
}

# Bar order top-to-bottom within each operation group
IMPL_ORDER: list[str] = [
    "elastic-elastic",
    "elastic-funnel",
    "hashtables-cuckoo",
    "hashtables-linear",
]

COLORS: dict[str, str] = {
    "elastic-elastic": "#2ecc71",
    "elastic-funnel": "#9b59b6",
    "hashtables-cuckoo": "#3498db",
    "hashtables-linear": "#e67e22",
}

OPERATIONS: list[str] = ["insert", "lookup-hit", "lookup-miss", "delete"]

LOG_LEVELS: list[str] = [
    "TRACE",
    "DEBUG",
    "INFO",
    "SUCCESS",
    "WARNING",
    "ERROR",
    "CRITICAL",
]

PS_PER_US = 1_000_000


# ── Parsing ─────────────────────────────────────────────────────────


def parse_csv(path: Path) -> dict[int, dict[str, dict[str, float]]]:
    """Parse tasty-bench CSV into {n_size: {impl: {op: time_us}}}.

    Each row name is dot-separated: All.N=10000.hashtables-basic.insert
    Mean is in picoseconds.
    """
    results: dict[int, dict[str, dict[str, float]]] = defaultdict(
        lambda: defaultdict(dict)
    )

    with path.open(newline="", encoding="utf-8") as f:
        reader = csv.DictReader(f)
        for row in reader:
            name = row["Name"]
            mean_ps = int(row["Mean (ps)"])
            mean_us = mean_ps / PS_PER_US

            # Parse dot-separated path: All.N=10000.hashtables-basic.insert
            parts = name.split(".")
            if len(parts) < 4:
                logger.warning("Skipping malformed row: {}", name)
                continue

            # Extract N from "N=10000"
            size_part = parts[1]
            if not size_part.startswith("N="):
                logger.warning("Skipping row without N= prefix: {}", name)
                continue
            n_size = int(size_part[2:])

            impl = parts[2]
            op = parts[3]

            if impl not in IMPL_DISPLAY:
                logger.debug("Skipping unknown impl: {}", impl)
                continue

            results[n_size][impl][op] = mean_us
            logger.trace("{}.{}.{} = {:.1f} μs", size_part, impl, op, mean_us)

    total = sum(len(ops) for size in results.values() for ops in size.values())
    logger.info("Parsed {} data points across {} size groups", total, len(results))
    return dict(results)


# ── Summary table ───────────────────────────────────────────────────


def print_summary(
    console: Console,
    results: dict[int, dict[str, dict[str, float]]],
    baseline: str,
) -> None:
    """Print a rich table showing ratios vs baseline."""
    for n_size in sorted(results):
        base = results[n_size].get(baseline, {})
        if not base:
            logger.warning("Baseline '{}' not found for N={}", baseline, n_size)
            continue

        tbl = Table(
            title=f"N={n_size:,} \u2014 ratio vs {IMPL_DISPLAY.get(baseline, baseline)}"
        )
        tbl.add_column("Operation", style="bold")
        impls = [i for i in IMPL_ORDER if i in results[n_size]]
        for impl in impls:
            tbl.add_column(IMPL_DISPLAY[impl], justify="right")

        for op in OPERATIONS:
            bt = base.get(op)
            if bt is None:
                continue
            row: list[str] = [op]
            for impl in impls:
                t = results[n_size][impl].get(op)
                if t is None:
                    row.append("\u2014")
                else:
                    r = t / bt
                    color = "green" if r < 1.0 else "red" if r > 1.5 else "yellow"
                    row.append(f"[{color}]{r:.2f}x[/{color}]")
            tbl.add_row(*row)

        console.print(tbl)
        console.print()


# ── Chart generation ────────────────────────────────────────────────


def generate_chart(
    results: dict[int, dict[str, dict[str, float]]],
    baseline: str,
    output: Path,
) -> None:
    """Generate a two-panel normalized ratio chart."""
    sizes = sorted(results.keys())
    n_panels = len(sizes)

    all_impls = {impl for size_data in results.values() for impl in size_data}
    impls = [i for i in IMPL_ORDER if i in all_impls and i != baseline]
    n_impls = len(impls)

    logger.info("Plotting {} implementations across {} panels", n_impls, n_panels)

    fig, axes = plt.subplots(1, n_panels, figsize=(7 * n_panels, 5), sharey=True)
    if n_panels == 1:
        axes = [axes]

    fig.suptitle(
        f"Performance vs {IMPL_DISPLAY.get(baseline, baseline)}",
        fontsize=14,
        fontweight="bold",
    )

    bar_h = 0.75 / n_impls

    for ax, n_size in zip(axes, sizes):
        base = results[n_size].get(baseline, {})
        if not base:
            logger.error("No baseline data for N={}", n_size)
            continue

        # Plot grouped horizontal bars
        for i, impl in enumerate(impls):
            impl_data = results[n_size].get(impl, {})
            ratios = [
                impl_data.get(op, 0) / base[op]
                for op in OPERATIONS
                if base.get(op)
            ]
            offsets = [
                y + (i - (n_impls - 1) / 2) * bar_h for y in range(len(OPERATIONS))
            ]

            bars = ax.barh(
                offsets,
                ratios,
                height=bar_h * 0.88,
                label=IMPL_DISPLAY[impl] if ax is axes[0] else "_",
                color=COLORS.get(impl, "#bdc3c7"),
                edgecolor="white",
                linewidth=0.5,
                zorder=3,
            )

            # Ratio labels to the right of each bar
            for bar, ratio in zip(bars, ratios):
                ax.text(
                    bar.get_width() + 0.04,
                    bar.get_y() + bar.get_height() / 2,
                    f"{ratio:.2f}\u00d7",
                    va="center",
                    fontsize=7.5,
                    color="#333333",
                )

        # Baseline reference line
        ax.axvline(1.0, color="#2c3e50", ls="--", lw=1.2, alpha=0.7, zorder=5)

        # Subtle faster/slower shading
        x_max = ax.get_xlim()[1] * 1.15
        ax.set_xlim(0, x_max)
        ax.axvspan(0, 1.0, alpha=0.04, color="#2ecc71", zorder=0)
        ax.axvspan(1.0, x_max, alpha=0.04, color="#e74c3c", zorder=0)

        # Axis styling
        ax.set_yticks(range(len(OPERATIONS)))
        ax.set_yticklabels(OPERATIONS, fontsize=10)
        ax.invert_yaxis()
        ax.set_xlabel("ratio (lower is better)", fontsize=9)
        ax.set_title(f"N = {n_size:,}", fontsize=12, fontweight="bold")
        ax.grid(axis="x", alpha=0.15, zorder=0)
        ax.spines["top"].set_visible(False)
        ax.spines["right"].set_visible(False)

        # Directional hints
        ax.text(
            0.25, 1.02, "\u2190 faster",
            transform=ax.transAxes, fontsize=8, color="#27ae60", ha="center",
        )
        ax.text(
            0.75, 1.02, "slower \u2192",
            transform=ax.transAxes, fontsize=8, color="#c0392b", ha="center",
        )

    # Shared legend at bottom
    handles, labels = axes[0].get_legend_handles_labels()
    fig.legend(
        handles,
        labels,
        loc="lower center",
        ncol=n_impls,
        fontsize=9,
        frameon=False,
        bbox_to_anchor=(0.5, -0.02),
    )

    fmt = "png" if output.suffix.lower() == ".png" else "svg"
    fig.savefig(output, format=fmt, bbox_inches="tight", dpi=150)
    logger.success("Saved chart to {}", output)
    plt.close(fig)


# ── CLI ─────────────────────────────────────────────────────────────


@click.command()
@click.argument("bench_csv", type=click.Path(exists=True, path_type=Path))
@click.option(
    "-o",
    "--output",
    type=click.Path(path_type=Path),
    default=Path("bench/results.svg"),
    show_default=True,
    help="Output chart file (.svg or .png).",
)
@click.option(
    "-b",
    "--baseline",
    default="hashtables-basic",
    show_default=True,
    help="Baseline implementation for normalization.",
)
@click.option(
    "--log-level",
    type=click.Choice(LOG_LEVELS, case_sensitive=False),
    default="INFO",
    show_default=True,
    help="Minimum log level.",
)
def main(
    bench_csv: Path,
    output: Path,
    baseline: str,
    log_level: str,
) -> None:
    """Generate benchmark comparison chart from tasty-bench CSV.

    BENCH_CSV is the CSV file produced by:
    stack bench --benchmark-arguments='--csv FILE'
    """
    logger.remove()
    logger.add(sys.stderr, level=log_level.upper())

    results = parse_csv(bench_csv)

    if not results:
        logger.error("No benchmark data found in {}", bench_csv)
        raise SystemExit(1)

    console = Console()
    print_summary(console, results, baseline)

    output.parent.mkdir(parents=True, exist_ok=True)
    generate_chart(results, baseline, output)

    console.print(f"[bold green]\u2713[/] Chart written to {output}")


if __name__ == "__main__":
    main()
