#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""profile_run.py - Cross-platform benchmark & profiling runner for xspe.

Runs any xspe kit binary (``kit.<machine>.<mode>``), any host GPU backend
(``--gpu vk|dx12|mtl|sw``), and any console image or test command.

Features:
  - A/B/B/A interleaved measurement schedule (``--runs N --interleave --compare-bin``)
  - Wall time, CPU time, and peak RSS capture (POSIX ``resource`` / Windows ``ctypes``)
  - Automatic summarization of ``prof:`` / ``--stats`` output via ``analyze_stats.py``
  - ``--dry-run`` preview mode for CI and unit tests (no game dump required)
"""

from __future__ import annotations

import argparse
import ctypes
import json
import os
import platform
import shlex
import statistics
import subprocess
import sys
import time
from pathlib import Path
from typing import Any

HERE = Path(__file__).resolve().parent
if str(HERE) not in sys.path:
    sys.path.insert(0, str(HERE))

import analyze_stats  # noqa: E402

VALID_GPUS = ("vk", "dx12", "mtl", "sw")


def infer_console_from_kit(kit: str) -> str:
    """Extract console/machine name from a kit identifier like kit.nx.lle."""
    parts = Path(kit).name.split(".")
    if len(parts) >= 2 and parts[0] == "kit":
        return parts[1].lower()
    return "unknown"


def build_schedule(runs: int, has_candidate: bool, interleave: bool) -> list[str]:
    """Generate the run label sequence ('A' baseline, 'B' candidate).

    With ``interleave=True`` and a candidate binary, produces strict A/B/B/A
    pairs to cancel linear thermal/clock drift across repeated measurements.
    """
    if runs < 1:
        raise ValueError("--runs must be >= 1")
    if not has_candidate:
        return ["A"] * runs
    if not interleave:
        return (["A"] * runs) + (["B"] * runs)
    schedule: list[str] = []
    for i in range(runs):
        if i % 2 == 0:
            schedule.extend(("A", "B"))
        else:
            schedule.extend(("B", "A"))
    return schedule


def build_command(
    binary: str,
    *,
    gpu: str | None = None,
    image: str | None = None,
    stats: bool = True,
    extra_args: list[str] | None = None,
) -> list[str]:
    cmd = [binary]
    if gpu:
        cmd.extend(["--gpu", gpu])
    if stats:
        cmd.append("--stats")
    if image:
        cmd.append(image)
    if extra_args:
        cmd.extend(extra_args)
    return cmd


def _windows_peak_rss_bytes(proc_handle: int) -> int | None:
    """Best-effort peak working set query on Windows using ctypes."""
    if os.name != "nt":
        return None
    try:
        class PROCESS_MEMORY_COUNTERS(ctypes.Structure):
            _fields_ = [
                ("cb", ctypes.c_ulong),
                ("PageFaultCount", ctypes.c_ulong),
                ("PeakWorkingSetSize", ctypes.c_size_t),
                ("WorkingSetSize", ctypes.c_size_t),
                ("QuotaPeakPagedPoolUsage", ctypes.c_size_t),
                ("QuotaPagedPoolUsage", ctypes.c_size_t),
                ("QuotaPeakNonPagedPoolUsage", ctypes.c_size_t),
                ("QuotaNonPagedPoolUsage", ctypes.c_size_t),
                ("PagefileUsage", ctypes.c_size_t),
                ("PeakPagefileUsage", ctypes.c_size_t),
            ]

        pmc = PROCESS_MEMORY_COUNTERS()
        pmc.cb = ctypes.sizeof(pmc)
        psapi = ctypes.windll.psapi
        if psapi.GetProcessMemoryInfo(ctypes.c_void_p(proc_handle), ctypes.byref(pmc), pmc.cb):
            return int(pmc.PeakWorkingSetSize)
    except (AttributeError, OSError, ValueError):
        return None
    return None


def _posix_child_rusage() -> tuple[float, int] | None:
    """Return (cpu_seconds, peak_rss_bytes) for waited POSIX children."""
    try:
        import resource

        usage = resource.getrusage(resource.RUSAGE_CHILDREN)
        cpu_s = float(usage.ru_utime + usage.ru_stime)
        rss = int(usage.ru_maxrss)
        # macOS reports ru_maxrss in bytes; Linux reports KiB.
        if platform.system() != "Darwin":
            rss *= 1024
        return cpu_s, rss
    except (ImportError, OSError):
        return None


def run_once(cmd: list[str], *, slow_ms: float, console: str, gpu: str | None) -> dict[str, Any]:
    """Execute one run and capture timing, RSS, return code, and stats summary."""
    before_posix = _posix_child_rusage() if os.name != "nt" else None
    t0 = time.perf_counter()
    c0 = time.process_time()

    proc = subprocess.Popen(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
    peak_rss: int | None = None
    try:
        stdout, stderr = proc.communicate()
    finally:
        if os.name == "nt":
            handle = getattr(proc, "_handle", None)
            if handle is not None:
                peak_rss = _windows_peak_rss_bytes(int(handle))

    wall_s = time.perf_counter() - t0
    cpu_s = time.process_time() - c0
    if os.name != "nt":
        after_posix = _posix_child_rusage()
        if before_posix is not None and after_posix is not None:
            cpu_s = max(0.0, after_posix[0] - before_posix[0])
            peak_rss = after_posix[1]

    combined = "\n".join(part for part in (stdout, stderr) if part)
    stats = analyze_stats.analyze_text(
        combined,
        label=shlex.join(cmd),
        slow_ms=slow_ms,
        console=console,
        gpu=gpu,
    )
    return {
        "command": cmd,
        "returncode": proc.returncode,
        "wall_s": round(wall_s, 6),
        "cpu_s": round(cpu_s, 6),
        "peak_rss_bytes": peak_rss,
        "stats": stats,
    }


def _summarize_variant(entries: list[dict[str, Any]]) -> dict[str, Any]:
    walls = [e["wall_s"] for e in entries]
    cpus = [e["cpu_s"] for e in entries]
    rss_vals = [e["peak_rss_bytes"] for e in entries if e["peak_rss_bytes"] is not None]
    frame_avgs = [e["stats"]["frames"]["avg_ms"] for e in entries if e["stats"]["frames"]["count"] > 0]
    return {
        "runs": len(entries),
        "wall_median_s": round(statistics.median(walls), 6) if walls else 0.0,
        "wall_min_s": round(min(walls), 6) if walls else 0.0,
        "wall_max_s": round(max(walls), 6) if walls else 0.0,
        "cpu_median_s": round(statistics.median(cpus), 6) if cpus else 0.0,
        "peak_rss_max_bytes": max(rss_vals) if rss_vals else None,
        "frame_avg_median_ms": round(statistics.median(frame_avgs), 4) if frame_avgs else None,
        "failures": sum(1 for e in entries if e["returncode"] != 0),
    }


def format_dry_run(plan: dict[str, Any]) -> str:
    lines = [
        f"Dry-run profile plan (console={plan['console']}, gpu={plan['gpu']}, "
        f"interleave={plan['interleave']}, total_runs={len(plan['schedule'])})",
        f"Sequence: {' '.join(plan['sequence'])}",
    ]
    for item in plan["schedule"]:
        lines.append(f"  [{item['index']:02d}] {item['variant']}: {' '.join(item['command'])}")
    return "\n".join(lines)


def format_results(payload: dict[str, Any]) -> str:
    lines = [
        f"Profile summary (console={payload['console']}, gpu={payload['gpu']}, "
        f"interleave={payload['interleave']}, sequence={' '.join(payload['sequence'])})"
    ]
    for variant in ("A", "B"):
        if variant not in payload["summary"]:
            continue
        s = payload["summary"][variant]
        rss_mb = f"{s['peak_rss_max_bytes'] / (1024 * 1024):.1f} MiB" if s["peak_rss_max_bytes"] is not None else "n/a"
        favg = f"{s['frame_avg_median_ms']:.3f} ms" if s["frame_avg_median_ms"] is not None else "n/a"
        lines.append(
            f"  Variant {variant}: runs={s['runs']} failures={s['failures']} "
            f"wall_med={s['wall_median_s']:.4f}s (min={s['wall_min_s']:.4f}s max={s['wall_max_s']:.4f}s) "
            f"cpu_med={s['cpu_median_s']:.4f}s peak_rss={rss_mb} frame_avg_med={favg}"
        )
    if "comparison" in payload:
        comp = payload["comparison"]
        pct = f"{comp['wall_delta_pct']:+.2f}%" if comp["wall_delta_pct"] is not None else "n/a"
        lines.append(f"  Delta (B - A): wall={comp['wall_delta_s']:+.4f}s ({pct})")
    return "\n".join(lines)


def build_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(description="Cross-platform A/B/B/A profiling runner for xspe.")
    p.add_argument("--kit", required=True, help="Baseline xspe kit binary path or name (e.g. kit.nx.lle)")
    p.add_argument("--compare-bin", help="Candidate xspe kit binary path or name for A/B(/B/A) comparison")
    p.add_argument("--console", help="Console target name (defaults to inferring from --kit)")
    p.add_argument("--gpu", choices=VALID_GPUS, default="vk", help="Host GPU backend (default: vk)")
    p.add_argument("--image", help="Guest image/ROM/test path passed to the kit")
    p.add_argument("--runs", type=int, default=2, help="Runs per variant (default: 2 -> A B B A with --interleave)")
    p.add_argument("--interleave", action="store_true", help="Use A/B/B/A interleaved schedule to reduce drift")
    p.add_argument("--no-stats", action="store_true", help="Do not pass --stats to the kit")
    p.add_argument("--slow-ms", type=float, default=16.67, help="Slow-frame threshold passed to analyze_stats")
    p.add_argument("--dry-run", action="store_true", help="Print the scheduled commands without executing")
    p.add_argument("--json", action="store_true", help="Emit JSON output")
    p.add_argument("extra_args", nargs=argparse.REMAINDER, help="Extra arguments forwarded after '--'")
    return p


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    extra = list(args.extra_args)
    if extra and extra[0] == "--":
        extra = extra[1:]

    console = (args.console or infer_console_from_kit(args.kit)).lower()
    sequence = build_schedule(args.runs, bool(args.compare_bin), args.interleave)
    cmd_map = {
        "A": build_command(args.kit, gpu=args.gpu, image=args.image, stats=not args.no_stats, extra_args=extra),
    }
    if args.compare_bin:
        cmd_map["B"] = build_command(
            args.compare_bin, gpu=args.gpu, image=args.image, stats=not args.no_stats, extra_args=extra
        )

    schedule = [{"index": i + 1, "variant": v, "command": cmd_map[v]} for i, v in enumerate(sequence)]

    if args.dry_run:
        plan = {
            "dry_run": True,
            "console": console,
            "gpu": args.gpu,
            "interleave": bool(args.interleave),
            "runs_per_variant": args.runs,
            "sequence": sequence,
            "schedule": schedule,
        }
        print(json.dumps(plan, indent=2) if args.json else format_dry_run(plan))
        return 0

    results: list[dict[str, Any]] = []
    by_variant: dict[str, list[dict[str, Any]]] = {"A": []}
    if args.compare_bin:
        by_variant["B"] = []

    for item in schedule:
        res = run_once(item["command"], slow_ms=args.slow_ms, console=console, gpu=args.gpu)
        res["index"] = item["index"]
        res["variant"] = item["variant"]
        results.append(res)
        by_variant[item["variant"]].append(res)

    summary = {v: _summarize_variant(entries) for v, entries in by_variant.items()}
    payload: dict[str, Any] = {
        "dry_run": False,
        "console": console,
        "gpu": args.gpu,
        "interleave": bool(args.interleave),
        "sequence": sequence,
        "summary": summary,
        "results": results,
    }
    if "B" in summary:
        wa = summary["A"]["wall_median_s"]
        wb = summary["B"]["wall_median_s"]
        delta = wb - wa
        pct = round((delta / wa) * 100.0, 2) if wa > 0 else None
        payload["comparison"] = {"wall_delta_s": round(delta, 6), "wall_delta_pct": pct}

    print(json.dumps(payload, indent=2) if args.json else format_results(payload))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
