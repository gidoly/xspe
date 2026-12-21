#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""analyze_stats.py - Cross-console, cross-GPU runtime stats & log analyzer for xspe.

Parses xspe runtime logs (``prof:`` ``--stats`` lines, ``--log 1..4`` frame/phase
lines, and ScarletNX-style ``--stats`` lines) for any console target (nx, ps3,
wii, gc, n64, ps1, psp, gba, dos, ...) and any host GPU backend (vk, dx12, mtl, sw).

Supports:
  - Single-log summary (frame-time percentiles, slow-frame %, phase totals, top sites)
  - A/B comparison mode (``--compare baseline.log candidate.log``) with ms & % deltas
  - Machine-readable JSON output (``--json``)
"""

from __future__ import annotations

import argparse
import json
import math
import re
import sys
from collections import defaultdict
from pathlib import Path
from typing import Any

KNOWN_CONSOLES = ("nx", "ounce", "ps3", "ps2", "ps1", "psp", "wii", "gc", "n64", "nds", "gba", "gb", "snes", "nes", "dos")
KNOWN_BACKENDS = ("vk", "vulkan", "dx12", "d3d12", "mtl", "metal", "sw", "soft", "gl")

PHASE_KEYS = ("finish", "wait", "upload", "dispatch", "present", "compile", "submit", "draw", "copy", "fence")

# Key=value numeric timings in ms, e.g. frame_ms=16.42, dt=12.3ms, upload_ms=0.8
_KV_MS_RE = re.compile(r"\b([a-zA-Z][a-zA-Z0-9_.-]*)\s*=\s*([0-9]+(?:\.[0-9]+)?)\s*(ms)?\b")
# Key=value in microseconds, e.g. upload_us=450
_KV_US_RE = re.compile(r"\b([a-zA-Z][a-zA-Z0-9_.-]*?)_us\s*=\s*([0-9]+(?:\.[0-9]+)?)\b")
# Positional prof: phase/site timing, e.g. "prof: draw_indexed 1.25ms" or "prof: upload 0.42 ms"
_PROF_PAIR_RE = re.compile(r"\bprof:\s+([a-zA-Z0-9_.:/-]+)\s+([0-9]+(?:\.[0-9]+)?)\s*ms\b")
# --log frame timing, e.g. "frame 12: 16.5ms" or "[frame 12] 16.5 ms"
_LOG_FRAME_RE = re.compile(r"(?:\[?\bframe\s+#?(\d+)\]?\s*[:=]?\s*)([0-9]+(?:\.[0-9]+)?)\s*ms\b", re.IGNORECASE)
# Explicit target/backend metadata hints in logs
_CONSOLE_HINT_RE = re.compile(r"\b(?:console|target|sys|machine)\s*[=:]\s*([a-zA-Z0-9_-]+)", re.IGNORECASE)
_BACKEND_HINT_RE = re.compile(r"\b(?:gpu|backend|renderer)\s*[=:]\s*([a-zA-Z0-9_-]+)", re.IGNORECASE)
# Named site/phase marker on a line
_SITE_RE = re.compile(r"\b(?:site|phase|pass|hook)\s*=\s*([a-zA-Z0-9_.:/-]+)")


def _normalize_backend(raw: str | None) -> str | None:
    if not raw:
        return None
    low = raw.lower()
    if low == "vulkan":
        return "vk"
    if low == "d3d12":
        return "dx12"
    if low == "metal":
        return "mtl"
    if low == "soft":
        return "sw"
    return low


def _percentile(sorted_vals: list[float], pct: float) -> float:
    """Linear-interpolated percentile on a non-empty sorted list."""
    if not sorted_vals:
        return 0.0
    if len(sorted_vals) == 1:
        return sorted_vals[0]
    rank = (pct / 100.0) * (len(sorted_vals) - 1)
    lo = math.floor(rank)
    hi = math.ceil(rank)
    if lo == hi:
        return sorted_vals[lo]
    frac = rank - lo
    return sorted_vals[lo] + (sorted_vals[hi] - sorted_vals[lo]) * frac


def _frame_stats(frames_ms: list[float], slow_ms: float) -> dict[str, Any]:
    if not frames_ms:
        return {
            "count": 0,
            "avg_ms": 0.0,
            "p50_ms": 0.0,
            "p95_ms": 0.0,
            "p99_ms": 0.0,
            "min_ms": 0.0,
            "max_ms": 0.0,
            "slow_count": 0,
            "slow_frame_pct": 0.0,
            "slow_threshold_ms": round(slow_ms, 4),
        }
    vals = sorted(frames_ms)
    count = len(vals)
    slow_count = sum(1 for v in vals if v > slow_ms)
    return {
        "count": count,
        "avg_ms": round(sum(vals) / count, 4),
        "p50_ms": round(_percentile(vals, 50.0), 4),
        "p95_ms": round(_percentile(vals, 95.0), 4),
        "p99_ms": round(_percentile(vals, 99.0), 4),
        "min_ms": round(vals[0], 4),
        "max_ms": round(vals[-1], 4),
        "slow_count": slow_count,
        "slow_frame_pct": round((slow_count / count) * 100.0, 2),
        "slow_threshold_ms": round(slow_ms, 4),
    }


def _detect_metadata(lines: list[str], console_override: str | None, gpu_override: str | None) -> tuple[str, str]:
    console = console_override.lower() if console_override else None
    backend = _normalize_backend(gpu_override)
    for line in lines:
        if console is None:
            m = _CONSOLE_HINT_RE.search(line)
            if m:
                cand = m.group(1).lower()
                if cand in KNOWN_CONSOLES or cand.startswith("kit."):
                    console = cand
        if backend is None:
            m = _BACKEND_HINT_RE.search(line)
            if m:
                cand = _normalize_backend(m.group(1))
                if cand in KNOWN_BACKENDS:
                    backend = cand
        if console and backend:
            break
    return console or "unknown", backend or "unknown"


def _add_phase(totals: dict[str, float], counts: dict[str, int], site_totals: dict[str, float],
               site_counts: dict[str, int], key: str, ms: float, site: str | None = None) -> None:
    totals[key] += ms
    counts[key] += 1
    target_site = site or key
    site_totals[target_site] += ms
    site_counts[target_site] += 1


def analyze_text(
    text: str,
    *,
    label: str = "<input>",
    slow_ms: float = 16.67,
    top_n: int = 10,
    console: str | None = None,
    gpu: str | None = None,
) -> dict[str, Any]:
    """Parse runtime log text and return a structured summary dictionary."""
    lines = text.splitlines()
    detected_console, detected_gpu = _detect_metadata(lines, console, gpu)

    frames_ms: list[float] = []
    phase_totals: dict[str, float] = defaultdict(float)
    phase_counts: dict[str, int] = defaultdict(int)
    site_totals: dict[str, float] = defaultdict(float)
    site_counts: dict[str, int] = defaultdict(int)
    matched_lines = 0

    for line in lines:
        stripped = line.strip()
        if not stripped:
            continue
        low = stripped.lower()
        is_relevant = (
            low.startswith("prof:")
            or low.startswith("stats:")
            or "prof:" in low
            or "stats:" in low
            or "frame_ms=" in low
            or "dt=" in low
            or bool(_LOG_FRAME_RE.search(stripped))
        )
        if not is_relevant:
            continue

        matched_this_line = False
        site_match = _SITE_RE.search(stripped)
        site_name = site_match.group(1) if site_match else None

        # 1. Positional "prof: <name> <val>ms"
        prof_pair = _PROF_PAIR_RE.search(stripped)
        if prof_pair:
            name = prof_pair.group(1)
            val = float(prof_pair.group(2))
            if name.lower() in ("frame", "dt", "frame_time"):
                frames_ms.append(val)
            else:
                norm_name = name.lower().removesuffix("_ms")
                _add_phase(phase_totals, phase_counts, site_totals, site_counts, norm_name, val, site=site_name or name)
            matched_this_line = True

        # 2. Key=value timings in ms
        for m in _KV_MS_RE.finditer(stripped):
            raw_key = m.group(1).lower()
            raw_val = float(m.group(2))
            unit = m.group(3)
            if raw_key in ("frame", "fps", "count", "calls", "draws", "passes", "id", "tid"):
                continue
            is_frame = raw_key in ("frame_ms", "framems", "frame_time_ms") or (raw_key == "dt" and (unit == "ms" or True))
            if is_frame:
                frames_ms.append(raw_val)
                matched_this_line = True
                continue
            if raw_key.endswith("_ms"):
                key = raw_key[:-3]
                _add_phase(phase_totals, phase_counts, site_totals, site_counts, key, raw_val, site=site_name)
                matched_this_line = True
            elif unit == "ms":
                _add_phase(phase_totals, phase_counts, site_totals, site_counts, raw_key, raw_val, site=site_name)
                matched_this_line = True

        # 3. Key=value timings in microseconds -> convert to ms
        for m in _KV_US_RE.finditer(stripped):
            raw_key = m.group(1).lower()
            raw_val_ms = float(m.group(2)) / 1000.0
            if raw_key in ("frame", "frame_time", "dt"):
                frames_ms.append(raw_val_ms)
            else:
                _add_phase(phase_totals, phase_counts, site_totals, site_counts, raw_key, raw_val_ms, site=site_name)
            matched_this_line = True

        # 4. --log frame lines when no key=value frame metric was already added
        if not matched_this_line:
            lm = _LOG_FRAME_RE.search(stripped)
            if lm:
                frames_ms.append(float(lm.group(2)))
                matched_this_line = True

        if matched_this_line:
            matched_lines += 1

    # Always expose the canonical rollup keys even if zero
    totals_out: dict[str, float] = {}
    for k in ("finish", "wait", "upload", "dispatch"):
        totals_out[f"{k}_ms"] = round(phase_totals.get(k, 0.0), 4)
    for k in sorted(phase_totals):
        if f"{k}_ms" not in totals_out:
            totals_out[f"{k}_ms"] = round(phase_totals[k], 4)

    top_sites = [
        {
            "name": name,
            "total_ms": round(total, 4),
            "count": site_counts[name],
            "avg_ms": round(total / site_counts[name], 4),
        }
        for name, total in sorted(site_totals.items(), key=lambda kv: (-kv[1], kv[0]))[:top_n]
    ]

    return {
        "label": label,
        "console": detected_console,
        "gpu": detected_gpu,
        "matched_lines": matched_lines,
        "frames": _frame_stats(frames_ms, slow_ms),
        "phase_totals_ms": totals_out,
        "top_sites": top_sites,
    }


def _delta_entry(base: float, cand: float) -> dict[str, float | None]:
    delta = cand - base
    pct: float | None = None
    if base != 0.0:
        pct = round((delta / base) * 100.0, 2)
    return {
        "baseline": round(base, 4),
        "candidate": round(cand, 4),
        "delta_ms": round(delta, 4),
        "delta_pct": pct,
    }


def compare_reports(baseline: dict[str, Any], candidate: dict[str, Any], top_n: int = 10) -> dict[str, Any]:
    """Compute exact ms and % deltas between two analyze_text() reports."""
    frame_keys = ("avg_ms", "p50_ms", "p95_ms", "p99_ms", "min_ms", "max_ms", "slow_frame_pct")
    frame_deltas = {
        k: _delta_entry(float(baseline["frames"][k]), float(candidate["frames"][k]))
        for k in frame_keys
    }

    all_phases = sorted(set(baseline["phase_totals_ms"]) | set(candidate["phase_totals_ms"]))
    phase_deltas = {
        k: _delta_entry(
            float(baseline["phase_totals_ms"].get(k, 0.0)),
            float(candidate["phase_totals_ms"].get(k, 0.0)),
        )
        for k in all_phases
    }

    base_sites = {s["name"]: s["total_ms"] for s in baseline["top_sites"]}
    cand_sites = {s["name"]: s["total_ms"] for s in candidate["top_sites"]}
    all_sites = set(base_sites) | set(cand_sites)
    site_deltas = []
    for name in all_sites:
        entry = _delta_entry(float(base_sites.get(name, 0.0)), float(cand_sites.get(name, 0.0)))
        site_deltas.append({"name": name, **entry})
    site_deltas.sort(key=lambda d: -abs(float(d["delta_ms"])))

    return {
        "mode": "compare",
        "baseline": {
            "label": baseline["label"],
            "console": baseline["console"],
            "gpu": baseline["gpu"],
            "frame_count": baseline["frames"]["count"],
        },
        "candidate": {
            "label": candidate["label"],
            "console": candidate["console"],
            "gpu": candidate["gpu"],
            "frame_count": candidate["frames"]["count"],
        },
        "frame_deltas": frame_deltas,
        "phase_deltas_ms": phase_deltas,
        "site_deltas": site_deltas[:top_n],
    }


def _fmt_pct(pct: float | None) -> str:
    return "n/a" if pct is None else f"{pct:+.2f}%"


def format_report(report: dict[str, Any]) -> str:
    f = report["frames"]
    lines = [
        f"Stats report: {report['label']} (console={report['console']}, gpu={report['gpu']}, lines={report['matched_lines']})",
        f"Frames: count={f['count']} avg={f['avg_ms']:.3f}ms p50={f['p50_ms']:.3f}ms "
        f"p95={f['p95_ms']:.3f}ms p99={f['p99_ms']:.3f}ms min={f['min_ms']:.3f}ms "
        f"max={f['max_ms']:.3f}ms slow(>{f['slow_threshold_ms']:.2f}ms)={f['slow_frame_pct']:.2f}%",
        "Phase totals (ms):",
    ]
    for k, v in report["phase_totals_ms"].items():
        if v > 0 or k in ("finish_ms", "wait_ms", "upload_ms", "dispatch_ms"):
            lines.append(f"  {k:<16} {v:10.3f} ms")
    if report["top_sites"]:
        lines.append("Top slow phases/sites:")
        for s in report["top_sites"]:
            lines.append(f"  {s['name']:<24} total={s['total_ms']:9.3f}ms  count={s['count']:5d}  avg={s['avg_ms']:8.3f}ms")
    return "\n".join(lines)


def format_compare(diff: dict[str, Any]) -> str:
    b, c = diff["baseline"], diff["candidate"]
    lines = [
        f"A/B comparison:",
        f"  baseline : {b['label']} (console={b['console']}, gpu={b['gpu']}, frames={b['frame_count']})",
        f"  candidate: {c['label']} (console={c['console']}, gpu={c['gpu']}, frames={c['frame_count']})",
        "Frame deltas (candidate - baseline):",
    ]
    for k, d in diff["frame_deltas"].items():
        unit = "%" if k == "slow_frame_pct" else "ms"
        lines.append(
            f"  {k:<16} {d['baseline']:9.3f} -> {d['candidate']:9.3f}  delta={d['delta_ms']:+9.3f}{unit} ({_fmt_pct(d['delta_pct'])})"
        )
    lines.append("Phase total deltas (ms):")
    for k, d in diff["phase_deltas_ms"].items():
        if d["baseline"] == 0.0 and d["candidate"] == 0.0 and k not in ("finish_ms", "wait_ms", "upload_ms", "dispatch_ms"):
            continue
        lines.append(
            f"  {k:<16} {d['baseline']:9.3f} -> {d['candidate']:9.3f}  delta={d['delta_ms']:+9.3f}ms ({_fmt_pct(d['delta_pct'])})"
        )
    if diff["site_deltas"]:
        lines.append("Top changed sites:")
        for s in diff["site_deltas"]:
            lines.append(
                f"  {s['name']:<24} {s['baseline']:9.3f} -> {s['candidate']:9.3f}  delta={s['delta_ms']:+9.3f}ms ({_fmt_pct(s['delta_pct'])})"
            )
    return "\n".join(lines)


def build_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(description="Analyze xspe runtime stats logs across consoles and GPU backends.")
    p.add_argument("log", nargs="?", help="Path to runtime log file (omit when using --compare)")
    p.add_argument("--compare", nargs=2, metavar=("BASELINE", "CANDIDATE"), help="Compare two log files (A/B diff)")
    p.add_argument("--slow-ms", type=float, default=16.67, help="Slow-frame threshold in ms (default: 16.67)")
    p.add_argument("--top", type=int, default=10, help="Number of top slow phases/sites to display (default: 10)")
    p.add_argument("--console", help="Override detected console/target name (e.g. nx, wii, gc, ps3)")
    p.add_argument("--gpu", help="Override detected GPU backend (e.g. vk, dx12, mtl, sw)")
    p.add_argument("--json", action="store_true", help="Emit JSON output")
    return p


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    if args.compare:
        base_path, cand_path = Path(args.compare[0]), Path(args.compare[1])
        base_report = analyze_text(
            base_path.read_text(encoding="utf-8", errors="replace"),
            label=str(base_path),
            slow_ms=args.slow_ms,
            top_n=args.top,
            console=args.console,
            gpu=args.gpu,
        )
        cand_report = analyze_text(
            cand_path.read_text(encoding="utf-8", errors="replace"),
            label=str(cand_path),
            slow_ms=args.slow_ms,
            top_n=args.top,
            console=args.console,
            gpu=args.gpu,
        )
        diff = compare_reports(base_report, cand_report, top_n=args.top)
        print(json.dumps(diff, indent=2) if args.json else format_compare(diff))
        return 0

    if not args.log:
        build_parser().error("Provide a log path or --compare BASELINE CANDIDATE")

    log_path = Path(args.log)
    report = analyze_text(
        log_path.read_text(encoding="utf-8", errors="replace"),
        label=str(log_path),
        slow_ms=args.slow_ms,
        top_n=args.top,
        console=args.console,
        gpu=args.gpu,
    )
    print(json.dumps(report, indent=2) if args.json else format_report(report))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
