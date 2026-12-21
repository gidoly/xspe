#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
# Copyright 2026 the xspe contributors
"""Generalized cross-GPU-backend frame budget analyzer for xspe.

Parses xspe `prof:` `--stats` reports and GPU pass/finish/upload/dispatch logs
across Vulkan (vk), Direct3D 12 (dx12), Metal (mtl), and software (sw) backends,
compares measured timings against a target FPS frame budget, and flags common
bottlenecks.

Examples:
    python3 tools/prof/gpu_budget.py --target-fps 60 run.log
    python3 tools/prof/gpu_budget.py --target-fps 30 --json vk.log dx12.log
"""

from __future__ import annotations

import argparse
import json
import re
import sys
from dataclasses import asdict, dataclass, field
from pathlib import Path
from typing import Sequence

BACKENDS = ("vk", "dx12", "mtl", "sw")

_BACKEND_ALIASES: dict[str, str] = {
    "vk": "vk",
    "vulkan": "vk",
    "dx12": "dx12",
    "d3d12": "dx12",
    "mtl": "mtl",
    "metal": "mtl",
    "sw": "sw",
    "soft": "sw",
    "software": "sw",
    "cpu": "sw",
}

_UNIT_TO_MIB: dict[str, float] = {
    "gib": 1024.0,
    "gb": 1000.0 * 1000.0 * 1000.0 / (1024.0 * 1024.0),
    "mib": 1.0,
    "mb": 1000.0 * 1000.0 / (1024.0 * 1024.0),
    "kib": 1.0 / 1024.0,
    "kb": 1000.0 / (1024.0 * 1024.0),
    "b": 1.0 / (1024.0 * 1024.0),
    "bytes": 1.0 / (1024.0 * 1024.0),
}

_BACKEND_RE = re.compile(
    r"(?:\bbackend[=:\s]+|\[\s*|\bprof:\s*)(vulkan|vk|d3d12|dx12|metal|mtl|software|soft|sw|cpu)\b",
    re.IGNORECASE,
)
_FRAME_AVG_RE = re.compile(
    r"\b(?:frame(?:_time|_ms)?|avg(?:_frame)?|mean(?:_frame)?)[=:\s]+([\d.]+)\s*ms\b",
    re.IGNORECASE,
)
_FRAME_P95_RE = re.compile(r"\bp95[=:\s]+([\d.]+)\s*ms\b", re.IGNORECASE)
_FRAME_P99_RE = re.compile(r"\bp99[=:\s]+([\d.]+)\s*ms\b", re.IGNORECASE)
_FRAME_MAX_RE = re.compile(r"\bmax(?:_frame)?[=:\s]+([\d.]+)\s*ms\b", re.IGNORECASE)
_FRAMES_COUNT_RE = re.compile(r"\bframes?[=:\s]+(\d+)\b", re.IGNORECASE)
_SLOW_FRAC_RE = re.compile(r"\bslow(?:_frames)?[=:\s]+(\d+)\s*/\s*(\d+)\b", re.IGNORECASE)
_SLOW_PCT_RE = re.compile(r"\bslow(?:_frames)?[=:\s]+([\d.]+)\s*%", re.IGNORECASE)
_SLOW_COUNT_RE = re.compile(r"\bslow(?:_frames)?[=:\s]+(\d+)(?!\s*[%/\d.])", re.IGNORECASE)
_FINISH_MS_RE = re.compile(r"\bfinish(?:es|ed|_time|_ms)?[=:\s]+([\d.]+)\s*ms\b", re.IGNORECASE)
_FINISH_COUNT_RE = re.compile(r"\bfinish(?:es)?[=:\s]+(\d+)(?!\s*ms|\s*[\d.])", re.IGNORECASE)
_PASS_COUNT_RE = re.compile(r"\bpass(?:es)?[=:\s]+(\d+)\b", re.IGNORECASE)
_PASS_MS_RE = re.compile(r"\bpass(?:_time|_ms)?[=:\s]+([\d.]+)\s*ms\b", re.IGNORECASE)
_UPLOAD_RE = re.compile(
    r"\buploads?[=:\s]+([\d.]+)\s*(GiB|GB|MiB|MB|KiB|KB|bytes|B)\b",
    re.IGNORECASE,
)
_SKIPPED_DISPATCH_RE = re.compile(r"\bskipped[_\s]*dispatch(?:es)?[=:\s]+(\d+)\b", re.IGNORECASE)
_DISPATCH_COUNT_RE = re.compile(r"(?<!skipped[_\s])\bdispatch(?:es)?[=:\s]+(\d+)\b", re.IGNORECASE)
_DESC_HITS_RE = re.compile(r"\bdesc(?:riptor)?[_\s]*(?:cache[_\s]*)?hits?[=:\s]+(\d+)\b", re.IGNORECASE)
_DESC_MISSES_RE = re.compile(r"\bdesc(?:riptor)?[_\s]*(?:cache[_\s]*)?miss(?:es)?[=:\s]+(\d+)\b", re.IGNORECASE)


@dataclass
class BackendStats:
    backend: str
    lines_matched: int = 0
    frame_samples_ms: list[float] = field(default_factory=list)
    p95_ms: float | None = None
    p99_ms: float | None = None
    max_ms: float | None = None
    frames_total: int = 0
    slow_frames: int = 0
    slow_frame_pct_explicit: float | None = None
    finish_ms_samples: list[float] = field(default_factory=list)
    finish_count: int = 0
    pass_count: int = 0
    pass_ms_total: float = 0.0
    upload_mib_total: float = 0.0
    upload_windows: int = 0
    dispatch_count: int = 0
    skipped_dispatches: int = 0
    desc_hits: int = 0
    desc_misses: int = 0


def detect_backend(line: str, current: str) -> str:
    """Detect GPU backend marker on a log line, falling back to `current`."""
    match = _BACKEND_RE.search(line)
    if match:
        token = match.group(1).lower()
        return _BACKEND_ALIASES.get(token, current)
    return current


def parse_logs(text: str, default_backend: str = "auto") -> dict[str, BackendStats]:
    """Parse one or more backend sections from xspe prof/GPU log text."""
    results: dict[str, BackendStats] = {}
    forced = None if default_backend == "auto" else default_backend
    current = forced or "unknown"

    def bucket(name: str) -> BackendStats:
        if name not in results:
            results[name] = BackendStats(backend=name)
        return results[name]

    for raw_line in text.splitlines():
        line = raw_line.strip()
        if not line:
            continue
        if forced is None:
            current = detect_backend(line, current)

        matched = False
        stats = bucket(current)

        for m in _FRAME_AVG_RE.finditer(line):
            stats.frame_samples_ms.append(float(m.group(1)))
            matched = True
        m_p95 = _FRAME_P95_RE.search(line)
        if m_p95:
            val = float(m_p95.group(1))
            stats.p95_ms = val if stats.p95_ms is None else max(stats.p95_ms, val)
            matched = True
        m_p99 = _FRAME_P99_RE.search(line)
        if m_p99:
            val = float(m_p99.group(1))
            stats.p99_ms = val if stats.p99_ms is None else max(stats.p99_ms, val)
            matched = True
        m_max = _FRAME_MAX_RE.search(line)
        if m_max:
            val = float(m_max.group(1))
            stats.max_ms = val if stats.max_ms is None else max(stats.max_ms, val)
            matched = True

        m_slow_frac = _SLOW_FRAC_RE.search(line)
        if m_slow_frac:
            stats.slow_frames += int(m_slow_frac.group(1))
            stats.frames_total = max(stats.frames_total, int(m_slow_frac.group(2)))
            matched = True
        else:
            m_slow_pct = _SLOW_PCT_RE.search(line)
            if m_slow_pct:
                stats.slow_frame_pct_explicit = float(m_slow_pct.group(1))
                matched = True
            else:
                m_slow = _SLOW_COUNT_RE.search(line)
                if m_slow:
                    stats.slow_frames += int(m_slow.group(1))
                    matched = True

        m_frames = _FRAMES_COUNT_RE.search(line)
        if m_frames:
            stats.frames_total += int(m_frames.group(1))
            matched = True

        for m in _FINISH_MS_RE.finditer(line):
            stats.finish_ms_samples.append(float(m.group(1)))
            matched = True
        m_fin_cnt = _FINISH_COUNT_RE.search(line)
        if m_fin_cnt:
            stats.finish_count += int(m_fin_cnt.group(1))
            matched = True

        m_pass_cnt = _PASS_COUNT_RE.search(line)
        if m_pass_cnt:
            stats.pass_count += int(m_pass_cnt.group(1))
            matched = True
        for m in _PASS_MS_RE.finditer(line):
            stats.pass_ms_total += float(m.group(1))
            matched = True

        for m in _UPLOAD_RE.finditer(line):
            amount = float(m.group(1))
            unit = m.group(2).lower()
            stats.upload_mib_total += amount * _UNIT_TO_MIB[unit]
            stats.upload_windows += 1
            matched = True

        m_skip = _SKIPPED_DISPATCH_RE.search(line)
        if m_skip:
            stats.skipped_dispatches += int(m_skip.group(1))
            matched = True
        m_disp = _DISPATCH_COUNT_RE.search(line)
        if m_disp:
            stats.dispatch_count += int(m_disp.group(1))
            matched = True

        m_hits = _DESC_HITS_RE.search(line)
        if m_hits:
            stats.desc_hits += int(m_hits.group(1))
            matched = True
        m_miss = _DESC_MISSES_RE.search(line)
        if m_miss:
            stats.desc_misses += int(m_miss.group(1))
            matched = True

        if matched:
            stats.lines_matched += 1

    # Drop empty placeholder buckets created before any metric line appeared.
    return {k: v for k, v in results.items() if v.lines_matched > 0}


def evaluate_backend(
    stats: BackendStats,
    target_fps: float,
    *,
    finish_pct_limit: float = 25.0,
    upload_limit_mib: float = 16.0,
    slow_frame_pct_limit: float = 5.0,
) -> dict[str, object]:
    """Compute budget metrics and bottleneck flags for one backend."""
    budget_ms = 1000.0 / target_fps
    avg_frame_ms = (
        sum(stats.frame_samples_ms) / len(stats.frame_samples_ms)
        if stats.frame_samples_ms
        else None
    )
    avg_finish_ms = (
        sum(stats.finish_ms_samples) / len(stats.finish_ms_samples)
        if stats.finish_ms_samples
        else None
    )

    denom_ms = avg_frame_ms if (avg_frame_ms and avg_frame_ms > 0) else budget_ms
    finish_pct = (avg_finish_ms / denom_ms * 100.0) if avg_finish_ms is not None else None

    if stats.slow_frame_pct_explicit is not None:
        slow_pct: float | None = stats.slow_frame_pct_explicit
    elif stats.frames_total > 0:
        slow_pct = stats.slow_frames / stats.frames_total * 100.0
    else:
        slow_pct = None

    upload_per_window_mib = (
        stats.upload_mib_total / stats.upload_windows if stats.upload_windows > 0 else 0.0
    )

    desc_total = stats.desc_hits + stats.desc_misses
    desc_hit_pct = (stats.desc_hits / desc_total * 100.0) if desc_total > 0 else None

    flags: list[str] = []
    if avg_frame_ms is not None and avg_frame_ms > budget_ms:
        flags.append(f"over_budget ({avg_frame_ms:.2f} > {budget_ms:.2f} ms)")
    if finish_pct is not None and finish_pct > finish_pct_limit:
        flags.append(f"finishes_high ({finish_pct:.1f}% > {finish_pct_limit:.1f}%)")
    if upload_per_window_mib > upload_limit_mib:
        flags.append(f"uploads_high ({upload_per_window_mib:.2f} > {upload_limit_mib:.2f} MiB)")
    if stats.skipped_dispatches > 0:
        flags.append(f"skipped_dispatches ({stats.skipped_dispatches})")
    if slow_pct is not None and slow_pct > slow_frame_pct_limit:
        flags.append(f"slow_frames_high ({slow_pct:.1f}% > {slow_frame_pct_limit:.1f}%)")

    return {
        "backend": stats.backend,
        "target_fps": target_fps,
        "budget_ms": round(budget_ms, 4),
        "avg_frame_ms": round(avg_frame_ms, 4) if avg_frame_ms is not None else None,
        "p95_ms": round(stats.p95_ms, 4) if stats.p95_ms is not None else None,
        "p99_ms": round(stats.p99_ms, 4) if stats.p99_ms is not None else None,
        "max_ms": round(stats.max_ms, 4) if stats.max_ms is not None else None,
        "frames_total": stats.frames_total,
        "slow_frames": stats.slow_frames,
        "slow_frame_pct": round(slow_pct, 2) if slow_pct is not None else None,
        "avg_finish_ms": round(avg_finish_ms, 4) if avg_finish_ms is not None else None,
        "finish_pct_of_frame": round(finish_pct, 2) if finish_pct is not None else None,
        "finish_count": stats.finish_count,
        "pass_count": stats.pass_count,
        "pass_ms_total": round(stats.pass_ms_total, 4),
        "upload_mib_total": round(stats.upload_mib_total, 4),
        "upload_mib_per_window": round(upload_per_window_mib, 4),
        "dispatch_count": stats.dispatch_count,
        "skipped_dispatches": stats.skipped_dispatches,
        "desc_hits": stats.desc_hits,
        "desc_misses": stats.desc_misses,
        "desc_hit_pct": round(desc_hit_pct, 2) if desc_hit_pct is not None else None,
        "flags": flags,
        "ok": len(flags) == 0,
        "raw": asdict(stats),
    }


def _fmt_opt(val: object, suffix: str = "", digits: int = 2) -> str:
    if val is None:
        return "-"
    return f"{float(val):.{digits}f}{suffix}"


def format_table(reports: list[dict[str, object]], target_fps: float) -> str:
    """Format a human-readable budget comparison table."""
    budget_ms = 1000.0 / target_fps
    header = (
        f"GPU Budget Analysis (target={target_fps:g} fps, budget={budget_ms:.2f} ms/frame)"
    )
    if not reports:
        return f"{header}\n  (no matching prof/GPU metrics found)"

    cols = (
        f"{'BACKEND':<8} {'AVG ms':>8} {'FIN ms':>8} {'FIN %':>7} "
        f"{'UPL MiB':>8} {'SKIP':>5} {'SLOW %':>7} {'DESC %':>7}  FLAGS"
    )
    sep = "-" * max(len(cols), 78)
    lines = [header, sep, cols, sep]
    for r in reports:
        flags = r["flags"]
        flag_str = "OK" if not flags else "; ".join(str(f) for f in flags)
        lines.append(
            f"{str(r['backend']):<8} "
            f"{_fmt_opt(r['avg_frame_ms']):>8} "
            f"{_fmt_opt(r['avg_finish_ms']):>8} "
            f"{_fmt_opt(r['finish_pct_of_frame'], '%', 1):>7} "
            f"{float(r['upload_mib_per_window']):>8.2f} "
            f"{int(r['skipped_dispatches']):>5d} "
            f"{_fmt_opt(r['slow_frame_pct'], '%', 1):>7} "
            f"{_fmt_opt(r['desc_hit_pct'], '%', 1):>7}  "
            f"{flag_str}"
        )
    lines.append(sep)
    return "\n".join(lines)


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        prog="gpu_budget.py",
        description="Cross-GPU-backend (vk/dx12/mtl/sw) frame budget analyzer for xspe.",
    )
    parser.add_argument(
        "inputs",
        nargs="*",
        help="Log file paths to analyze (reads stdin if omitted or '-').",
    )
    parser.add_argument(
        "--target-fps",
        type=float,
        default=60.0,
        help="Target frame rate for budget comparison (e.g. 30, 60, 120; default: 60).",
    )
    parser.add_argument(
        "--backend",
        choices=("auto", *BACKENDS),
        default="auto",
        help="Force a single backend name instead of auto-detecting from logs.",
    )
    parser.add_argument(
        "--finish-pct",
        type=float,
        default=25.0,
        help="Flag finishes exceeding this %% of frame time (default: 25.0).",
    )
    parser.add_argument(
        "--upload-limit-mib",
        type=float,
        default=16.0,
        help="Flag uploads exceeding this MiB/window (default: 16.0).",
    )
    parser.add_argument(
        "--slow-frame-pct",
        type=float,
        default=5.0,
        help="Flag slow frame rate exceeding this %% (default: 5.0).",
    )
    parser.add_argument(
        "--json",
        action="store_true",
        help="Emit structured JSON output.",
    )
    parser.add_argument(
        "--strict",
        action="store_true",
        help="Exit 1 if any backend has flagged bottlenecks.",
    )
    return parser


def main(argv: Sequence[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    if args.target_fps <= 0:
        print("gpu_budget: error: --target-fps must be > 0", file=sys.stderr)
        return 2

    chunks: list[str] = []
    if not args.inputs:
        chunks.append(sys.stdin.read())
    else:
        for item in args.inputs:
            if item == "-":
                chunks.append(sys.stdin.read())
            else:
                path = Path(item)
                if not path.is_file():
                    print(f"gpu_budget: error: file not found: {path}", file=sys.stderr)
                    return 2
                chunks.append(path.read_text(encoding="utf-8", errors="replace"))

    parsed = parse_logs("\n".join(chunks), default_backend=args.backend)
    reports = [
        evaluate_backend(
            parsed[name],
            args.target_fps,
            finish_pct_limit=args.finish_pct,
            upload_limit_mib=args.upload_limit_mib,
            slow_frame_pct_limit=args.slow_frame_pct,
        )
        for name in sorted(parsed.keys())
    ]

    if args.json:
        payload = {
            "target_fps": args.target_fps,
            "budget_ms": round(1000.0 / args.target_fps, 4),
            "backends": [
                {k: v for k, v in r.items() if k != "raw"}
                for r in reports
            ],
            "any_flagged": any(not r["ok"] for r in reports),
        }
        print(json.dumps(payload, indent=2))
    else:
        print(format_table(reports, args.target_fps))

    if args.strict and any(not r["ok"] for r in reports):
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
