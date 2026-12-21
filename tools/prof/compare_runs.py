#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""compare_runs.py - Cross-console, cross-GPU A/B regression gate for xspe.

Compares baseline vs candidate runtime ``--stats`` logs by reusing
``analyze_stats.py``'s parser directly (no duplicated regex logic) and flags
regressions in average frame time, slow frames, or dispatch skips against
configurable thresholds.

Outputs text, GitHub-ready markdown, or structured JSON scorecards.

Exit codes:
  0  PASS (within all thresholds)
  1  REGRESSION (one or more thresholds exceeded)
  2  Invalid input, missing file, or empty/unparseable log
"""

from __future__ import annotations

import argparse
import json
import sys
from pathlib import Path
from typing import Any

_THIS_DIR = Path(__file__).resolve().parent
if str(_THIS_DIR) not in sys.path:
    sys.path.insert(0, str(_THIS_DIR))

import analyze_stats  # noqa: E402

_COUNTER_ALIASES: dict[str, str] = {
    "dispatches": "dispatches",
    "dispatch_count": "dispatches",
    "dispatch_skipped": "dispatch_skipped",
    "dispatches_skipped": "dispatch_skipped",
    "skipped": "dispatch_skipped",
    "uploads": "uploads",
    "upload_count": "uploads",
    "waits": "waits",
    "wait_count": "waits",
}


def _extract_counters(text: str) -> dict[str, int]:
    """Sum integer counters using analyze_stats's shared key=value regex."""
    totals: dict[str, int] = {
        "dispatches": 0,
        "dispatch_skipped": 0,
        "uploads": 0,
        "waits": 0,
    }
    for line in text.splitlines():
        stripped = line.strip()
        if not stripped:
            continue
        low = stripped.lower()
        if not (
            low.startswith("prof:")
            or low.startswith("stats:")
            or "prof:" in low
            or "stats:" in low
            or "frame_ms=" in low
            or "dt=" in low
        ):
            continue
        for m in analyze_stats._KV_MS_RE.finditer(stripped):
            unit = m.group(3)
            if unit == "ms":
                continue
            canon = _COUNTER_ALIASES.get(m.group(1).lower())
            if canon is not None:
                totals[canon] += int(float(m.group(2)))
    return totals


def _summarize_metrics(report: dict[str, Any], counters: dict[str, int]) -> dict[str, Any]:
    frames = report["frames"]
    avg_ms = float(frames["avg_ms"])
    max_ms = float(frames["max_ms"])
    fps = round(1000.0 / avg_ms, 2) if avg_ms > 0.0 else 0.0
    phases = report["phase_totals_ms"]
    return {
        "label": report["label"],
        "console": report["console"],
        "gpu": report["gpu"],
        "frame_count": int(frames["count"]),
        "avg_frame_ms": round(avg_ms, 4),
        "max_frame_ms": round(max_ms, 4),
        "fps": fps,
        "slow_frames": int(frames["slow_count"]),
        "dispatches": int(counters["dispatches"]),
        "dispatch_skipped": int(counters["dispatch_skipped"]),
        "uploads": int(counters["uploads"]),
        "waits": int(counters["waits"]),
        "phase_totals_ms": {
            "finish_ms": float(phases.get("finish_ms", 0.0)),
            "wait_ms": float(phases.get("wait_ms", 0.0)),
            "upload_ms": float(phases.get("upload_ms", 0.0)),
            "dispatch_ms": float(phases.get("dispatch_ms", 0.0)),
        },
    }


def _metric_delta(base: float, cand: float, *, as_int: bool = False) -> dict[str, Any]:
    delta = cand - base
    pct: float | None = None
    if base != 0.0:
        pct = round((delta / base) * 100.0, 2)
    return {
        "baseline": int(base) if as_int else round(base, 4),
        "candidate": int(cand) if as_int else round(cand, 4),
        "delta": int(delta) if as_int else round(delta, 4),
        "delta_pct": pct,
    }


def compare_logs(
    base_text: str,
    cand_text: str,
    *,
    base_label: str = "baseline",
    cand_label: str = "candidate",
    label: str | None = None,
    slow_ms: float = 16.67,
    max_frame_regression_pct: float = 5.0,
    max_slow_delta: int = 0,
    max_skip_regression_pct: float = 10.0,
) -> dict[str, Any]:
    """Parse two logs via analyze_stats and evaluate regression thresholds."""
    base_report = analyze_stats.analyze_text(base_text, label=base_label, slow_ms=slow_ms)
    cand_report = analyze_stats.analyze_text(cand_text, label=cand_label, slow_ms=slow_ms)

    if base_report["matched_lines"] == 0 or base_report["frames"]["count"] == 0:
        raise ValueError(f"Empty or unparseable baseline log: {base_label}")
    if cand_report["matched_lines"] == 0 or cand_report["frames"]["count"] == 0:
        raise ValueError(f"Empty or unparseable candidate log: {cand_label}")

    base_metrics = _summarize_metrics(base_report, _extract_counters(base_text))
    cand_metrics = _summarize_metrics(cand_report, _extract_counters(cand_text))

    deltas: dict[str, dict[str, Any]] = {
        "avg_frame_ms": _metric_delta(base_metrics["avg_frame_ms"], cand_metrics["avg_frame_ms"]),
        "max_frame_ms": _metric_delta(base_metrics["max_frame_ms"], cand_metrics["max_frame_ms"]),
        "fps": _metric_delta(base_metrics["fps"], cand_metrics["fps"]),
        "slow_frames": _metric_delta(base_metrics["slow_frames"], cand_metrics["slow_frames"], as_int=True),
        "dispatches": _metric_delta(base_metrics["dispatches"], cand_metrics["dispatches"], as_int=True),
        "dispatch_skipped": _metric_delta(base_metrics["dispatch_skipped"], cand_metrics["dispatch_skipped"], as_int=True),
        "uploads": _metric_delta(base_metrics["uploads"], cand_metrics["uploads"], as_int=True),
        "waits": _metric_delta(base_metrics["waits"], cand_metrics["waits"], as_int=True),
    }

    regressions: list[str] = []

    frame_pct = deltas["avg_frame_ms"]["delta_pct"]
    if frame_pct is not None and frame_pct > max_frame_regression_pct:
        regressions.append(
            f"avg frame time regressed by {frame_pct:+.2f}% "
            f"({base_metrics['avg_frame_ms']:.3f}ms -> {cand_metrics['avg_frame_ms']:.3f}ms, "
            f"max allowed +{max_frame_regression_pct:.2f}%)"
        )

    slow_delta = deltas["slow_frames"]["delta"]
    if slow_delta > max_slow_delta:
        regressions.append(
            f"slow frames increased by {slow_delta:+d} "
            f"({base_metrics['slow_frames']} -> {cand_metrics['slow_frames']}, "
            f"max allowed +{max_slow_delta})"
        )

    skip_base = base_metrics["dispatch_skipped"]
    skip_cand = cand_metrics["dispatch_skipped"]
    skip_pct = deltas["dispatch_skipped"]["delta_pct"]
    if skip_base == 0 and skip_cand > 0:
        regressions.append(
            f"dispatch skipped increased from 0 to {skip_cand} "
            f"(max allowed +{max_skip_regression_pct:.2f}%)"
        )
    elif skip_pct is not None and skip_pct > max_skip_regression_pct:
        regressions.append(
            f"dispatch skipped regressed by {skip_pct:+.2f}% "
            f"({skip_base} -> {skip_cand}, "
            f"max allowed +{max_skip_regression_pct:.2f}%)"
        )

    return {
        "verdict": "regression" if regressions else "pass",
        "label": label or f"{base_metrics['console']}/{base_metrics['gpu']} -> {cand_metrics['console']}/{cand_metrics['gpu']}",
        "thresholds": {
            "slow_ms": slow_ms,
            "max_frame_regression_pct": max_frame_regression_pct,
            "max_slow_delta": max_slow_delta,
            "max_skip_regression_pct": max_skip_regression_pct,
        },
        "regressions": regressions,
        "baseline": base_metrics,
        "candidate": cand_metrics,
        "deltas": deltas,
    }


def _fmt_pct(pct: float | None) -> str:
    return "n/a" if pct is None else f"{pct:+.2f}%"


def _table_rows(result: dict[str, Any]) -> list[tuple[str, str, str, str, str]]:
    d = result["deltas"]
    return [
        (
            "avg_frame_ms",
            f"{d['avg_frame_ms']['baseline']:.3f}",
            f"{d['avg_frame_ms']['candidate']:.3f}",
            f"{d['avg_frame_ms']['delta']:+.3f}",
            _fmt_pct(d["avg_frame_ms"]["delta_pct"]),
        ),
        (
            "max_frame_ms",
            f"{d['max_frame_ms']['baseline']:.3f}",
            f"{d['max_frame_ms']['candidate']:.3f}",
            f"{d['max_frame_ms']['delta']:+.3f}",
            _fmt_pct(d["max_frame_ms"]["delta_pct"]),
        ),
        (
            "fps",
            f"{d['fps']['baseline']:.2f}",
            f"{d['fps']['candidate']:.2f}",
            f"{d['fps']['delta']:+.2f}",
            _fmt_pct(d["fps"]["delta_pct"]),
        ),
        (
            "slow_frames",
            f"{d['slow_frames']['baseline']}",
            f"{d['slow_frames']['candidate']}",
            f"{d['slow_frames']['delta']:+d}",
            _fmt_pct(d["slow_frames"]["delta_pct"]),
        ),
        (
            "dispatches",
            f"{d['dispatches']['baseline']}",
            f"{d['dispatches']['candidate']}",
            f"{d['dispatches']['delta']:+d}",
            _fmt_pct(d["dispatches"]["delta_pct"]),
        ),
        (
            "dispatch_skipped",
            f"{d['dispatch_skipped']['baseline']}",
            f"{d['dispatch_skipped']['candidate']}",
            f"{d['dispatch_skipped']['delta']:+d}",
            _fmt_pct(d["dispatch_skipped"]["delta_pct"]),
        ),
        (
            "uploads",
            f"{d['uploads']['baseline']}",
            f"{d['uploads']['candidate']}",
            f"{d['uploads']['delta']:+d}",
            _fmt_pct(d["uploads"]["delta_pct"]),
        ),
        (
            "waits",
            f"{d['waits']['baseline']}",
            f"{d['waits']['candidate']}",
            f"{d['waits']['delta']:+d}",
            _fmt_pct(d["waits"]["delta_pct"]),
        ),
    ]


def format_text(result: dict[str, Any]) -> str:
    b, c = result["baseline"], result["candidate"]
    verdict = result["verdict"].upper()
    lines = [
        f"Profile comparison: {result['label']}",
        f"  baseline : {b['label']} (console={b['console']}, gpu={b['gpu']}, frames={b['frame_count']})",
        f"  candidate: {c['label']} (console={c['console']}, gpu={c['gpu']}, frames={c['frame_count']})",
        "",
        f"{'Metric':<18} {'Baseline':>10} {'Candidate':>10} {'Delta':>10} {'% Delta':>10}",
        f"{'-' * 18} {'-' * 10} {'-' * 10} {'-' * 10} {'-' * 10}",
    ]
    for metric, bv, cv, dv, pv in _table_rows(result):
        lines.append(f"{metric:<18} {bv:>10} {cv:>10} {dv:>10} {pv:>10}")
    lines.append("")
    lines.append(f"VERDICT: {verdict}")
    for reason in result["regressions"]:
        lines.append(f"  - {reason}")
    return "\n".join(lines)


def format_markdown(result: dict[str, Any]) -> str:
    b, c = result["baseline"], result["candidate"]
    verdict = result["verdict"].upper()
    lines = [
        f"### Profile Comparison: {result['label']}",
        "",
        f"- **Baseline:** `{b['label']}` (`{b['console']}/{b['gpu']}`, {b['frame_count']} frames)",
        f"- **Candidate:** `{c['label']}` (`{c['console']}/{c['gpu']}`, {c['frame_count']} frames)",
        f"- **Verdict:** **{verdict}**",
        "",
        "| Metric | Baseline | Candidate | Delta | % Delta |",
        "| :--- | ---: | ---: | ---: | ---: |",
    ]
    for metric, bv, cv, dv, pv in _table_rows(result):
        lines.append(f"| `{metric}` | {bv} | {cv} | {dv} | {pv} |")
    if result["regressions"]:
        lines.append("")
        lines.append("**Regressions:**")
        for reason in result["regressions"]:
            lines.append(f"- {reason}")
    return "\n".join(lines)


def build_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(
        description="Compare baseline vs candidate xspe --stats logs and gate on regressions."
    )
    p.add_argument("baseline", help="Path to baseline runtime log")
    p.add_argument("candidate", help="Path to candidate runtime log")
    p.add_argument(
        "--max-frame-regression-pct",
        type=float,
        default=5.0,
        help="Max allowed avg frame time regression in %% (default: 5.0)",
    )
    p.add_argument(
        "--max-slow-delta",
        type=int,
        default=0,
        help="Max allowed increase in slow frame count (default: 0)",
    )
    p.add_argument(
        "--max-skip-regression-pct",
        type=float,
        default=10.0,
        help="Max allowed dispatch_skipped increase in %% (default: 10.0)",
    )
    p.add_argument(
        "--slow-ms",
        type=float,
        default=16.67,
        help="Slow-frame threshold in ms (default: 16.67)",
    )
    p.add_argument(
        "--format",
        choices=("text", "markdown", "json"),
        default="text",
        help="Output format (default: text)",
    )
    p.add_argument("--label", help="Optional label for the comparison report")
    return p


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    base_path = Path(args.baseline)
    cand_path = Path(args.candidate)

    try:
        base_text = base_path.read_text(encoding="utf-8", errors="replace")
        cand_text = cand_path.read_text(encoding="utf-8", errors="replace")
    except OSError as exc:
        print(f"error: {exc}", file=sys.stderr)
        return 2

    try:
        result = compare_logs(
            base_text,
            cand_text,
            base_label=base_path.name,
            cand_label=cand_path.name,
            label=args.label,
            slow_ms=args.slow_ms,
            max_frame_regression_pct=args.max_frame_regression_pct,
            max_slow_delta=args.max_slow_delta,
            max_skip_regression_pct=args.max_skip_regression_pct,
        )
    except ValueError as exc:
        print(f"error: {exc}", file=sys.stderr)
        return 2

    if args.format == "json":
        print(json.dumps(result, indent=2))
    elif args.format == "markdown":
        print(format_markdown(result))
    else:
        print(format_text(result))

    return 1 if result["verdict"] == "regression" else 0


if __name__ == "__main__":
    raise SystemExit(main())
