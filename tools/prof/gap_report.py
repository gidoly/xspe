#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""gap_report.py - Unified GPU gap & CPU hotspot diagnosis report for xspe.

Parses outputs emitted by:
  - ``tools/ctil/resolute/common/gpuprof_gap.h`` (``xspe_gpuprof_stats_dump``)
  - ``tools/ctil/resolute/common/prof_sampler.h`` (``xspe_prof_sampler_dump``)

Optionally symbolizes guest PC and caller addresses using ``tools/prof/symbols.py``
and classifies the primary bottleneck across all consoles and GPU backends
(``vk``, ``dx12``, ``mtl``, ``sw``).

Usage:
  python3 tools/prof/gap_report.py [--gpu-log <gpuprof.txt>] [--cpu-log <profile.txt>]
      [--elf <guest.elf>] [--base <hex>] [--top N] [--json]
"""

from __future__ import annotations

import argparse
import json
import re
import sys
from pathlib import Path
from typing import Any

_THIS_DIR = Path(__file__).resolve().parent
if str(_THIS_DIR) not in sys.path:
    sys.path.insert(0, str(_THIS_DIR))

import symbols as elf_symbols  # noqa: E402

_GPUPROF_RE = re.compile(
    r"gpuprof\[(?P<backend>[^\]]+)\]:\s+"
    r"submits=(?P<submits>\d+)\s+"
    r"busy=(?P<busy_ms>[0-9]+(?:\.[0-9]+)?)ms\s+"
    r"\((?P<busy_pct>[0-9]+(?:\.[0-9]+)?)%\)\s+"
    r"idle\[before=(?P<before_ms>[0-9]+(?:\.[0-9]+)?)ms\s+"
    r"queued=(?P<queued_ms>[0-9]+(?:\.[0-9]+)?)ms\s+"
    r"fill=(?P<fill_ms>[0-9]+(?:\.[0-9]+)?)ms\]\s+"
    r"max_gap=(?P<max_gap_ms>[0-9]+(?:\.[0-9]+)?)ms"
)

_PROF_HEADER_RE = re.compile(
    r"xspe profile:\s+(?P<total_samples>\d+)\s+samples,\s+"
    r"(?P<slots_used>\d+)\s+thread slots used,\s+"
    r"(?P<idle_skipped>\d+)\s+idle skipped,\s+"
    r"(?P<unplaced>\d+)\s+not placed"
)

_THREAD_ENTRY_RE = re.compile(
    r"(?P<name>.+?)\s+(?P<pct>[0-9]+(?:\.[0-9]+)?)%"
)

_PROF_ENTRY_RE = re.compile(
    r"^\s*(?P<pct>[0-9]+(?:\.[0-9]+)?)%\s+"
    r"(?P<samples>\d+)\s+"
    r"(?P<thread>.+?)\s+"
    r"(?P<pc>0[xX][0-9a-fA-F]+)"
    r"(?:\s+<-\s+(?P<caller>0[xX][0-9a-fA-F]+)\s+\((?P<caller_count>\d+)\))?\s*$"
)


def parse_gpuprof(text: str) -> list[dict[str, Any]]:
    """Parse ``xspe_gpuprof_stats_dump`` lines into structured dicts."""
    blocks: list[dict[str, Any]] = []
    for line in text.splitlines():
        m = _GPUPROF_RE.search(line)
        if not m:
            continue
        blocks.append(
            {
                "backend": m.group("backend"),
                "submits": int(m.group("submits")),
                "busy_ms": float(m.group("busy_ms")),
                "busy_pct": float(m.group("busy_pct")),
                "before_ms": float(m.group("before_ms")),
                "queued_ms": float(m.group("queued_ms")),
                "fill_ms": float(m.group("fill_ms")),
                "max_gap_ms": float(m.group("max_gap_ms")),
            }
        )
    return blocks


def parse_profile_txt(text: str) -> dict[str, Any]:
    """Parse ``xspe_prof_sampler_dump`` output into summary, threads, and hot PCs."""
    result: dict[str, Any] = {
        "total_samples": 0,
        "slots_used": 0,
        "idle_skipped": 0,
        "unplaced": 0,
        "threads": [],
        "entries": [],
    }

    for line in text.splitlines():
        hm = _PROF_HEADER_RE.search(line)
        if hm:
            result["total_samples"] = int(hm.group("total_samples"))
            result["slots_used"] = int(hm.group("slots_used"))
            result["idle_skipped"] = int(hm.group("idle_skipped"))
            result["unplaced"] = int(hm.group("unplaced"))
            continue

        stripped = line.strip()
        if stripped.startswith("threads by samples:"):
            tail = stripped.split(":", 1)[1].strip()
            if tail:
                for part in tail.split(","):
                    tm = _THREAD_ENTRY_RE.match(part.strip())
                    if tm:
                        result["threads"].append(
                            {
                                "name": tm.group("name").strip(),
                                "pct": float(tm.group("pct")),
                            }
                        )
            continue

        em = _PROF_ENTRY_RE.match(line)
        if em:
            pc_raw = em.group("pc")
            caller_raw = em.group("caller")
            caller_count_raw = em.group("caller_count")
            entry: dict[str, Any] = {
                "pct": float(em.group("pct")),
                "samples": int(em.group("samples")),
                "thread": em.group("thread").strip(),
                "pc": pc_raw.lower(),
                "pc_int": int(pc_raw, 16),
                "caller": caller_raw.lower() if caller_raw else None,
                "caller_int": int(caller_raw, 16) if caller_raw else None,
                "caller_count": int(caller_count_raw) if caller_count_raw is not None else None,
            }
            result["entries"].append(entry)

    return result


def _symbolize_addr(
    addr_int: int | None,
    syms: list[elf_symbols.Symbol] | None,
    load_base: int,
) -> str | None:
    if addr_int is None or not syms:
        return None
    resolved = elf_symbols.resolve_address(syms, addr_int, load_base=load_base)
    if resolved is None:
        return None
    return str(resolved["formatted"])


def diagnose(
    gpu_blocks: list[dict[str, Any]],
    cpu_profile: dict[str, Any] | None = None,
    *,
    syms: list[elf_symbols.Symbol] | None = None,
    load_base: int = 0,
    top: int = 10,
) -> dict[str, Any]:
    """Classify bottleneck from gpuprof blocks and optional CPU sampler profile."""
    hints: list[str] = []
    gpu_summary: dict[str, Any] | None = None
    backends: list[str] = []

    if gpu_blocks:
        backends = [b["backend"] for b in gpu_blocks]
        total_submits = sum(b["submits"] for b in gpu_blocks)
        busy_ms = sum(b["busy_ms"] for b in gpu_blocks)
        before_ms = sum(b["before_ms"] for b in gpu_blocks)
        queued_ms = sum(b["queued_ms"] for b in gpu_blocks)
        fill_ms = sum(b["fill_ms"] for b in gpu_blocks)
        max_gap_ms = max(b["max_gap_ms"] for b in gpu_blocks)
        idle_ms = before_ms + queued_ms

        if len(gpu_blocks) == 1:
            busy_pct = float(gpu_blocks[0]["busy_pct"])
        else:
            denom = busy_ms + idle_ms
            busy_pct = (100.0 * busy_ms / denom) if denom > 0.0 else 0.0

        gpu_summary = {
            "submits": total_submits,
            "busy_ms": round(busy_ms, 3),
            "busy_pct": round(busy_pct, 1),
            "before_ms": round(before_ms, 3),
            "queued_ms": round(queued_ms, 3),
            "fill_ms": round(fill_ms, 3),
            "idle_ms": round(idle_ms, 3),
            "max_gap_ms": round(max_gap_ms, 3),
        }

        if busy_pct >= 80.0:
            bottleneck = "gpu-bound"
            hints.append(
                "GPU is heavily utilized; optimize shaders, overdraw, resolution, or heavy render passes."
            )
        elif idle_ms > 0.0 and before_ms > queued_ms:
            bottleneck = "cpu-starved"
            hints.append(
                "GPU idles waiting for CPU submissions (before_ms dominates); "
                "optimize CPU submission path, translation, or draw-call overhead."
            )
        elif idle_ms > 0.0 and queued_ms > before_ms:
            bottleneck = "queue-bound"
            hints.append(
                "Submissions wait in queue before GPU execution (queued_ms dominates); "
                "check queue scheduling, barriers, or host GPU driver latency."
            )
        else:
            bottleneck = "mixed"
            hints.append(
                "Neither GPU busy time nor a single idle-gap bucket clearly dominates; "
                "inspect both CPU hotspots and GPU command submission cadence."
            )

        if fill_ms > 0.0 and (
            (before_ms > 0.0 and fill_ms >= 0.5 * before_ms)
            or (idle_ms > 0.0 and fill_ms >= 0.3 * idle_ms)
        ):
            hints.append(
                f"High command-buffer fill time detected (fill_ms={fill_ms:.3f}ms); "
                "consider mid-frame flush / command-buffer splitting to overlap CPU recording with GPU execution."
            )
    else:
        bottleneck = "unknown"
        hints.append("No gpuprof blocks found; provide --gpu-log for GPU/CPU gap classification.")

    cpu_summary: dict[str, Any] | None = None
    if cpu_profile is not None:
        threads = list(cpu_profile.get("threads", []))
        entries = list(cpu_profile.get("entries", []))
        entries.sort(key=lambda e: (-e["samples"], -e["pct"], e["thread"], e["pc_int"]))
        top_threads = threads[:top] if top > 0 else threads
        raw_top_pcs = entries[:top] if top > 0 else entries

        top_pcs: list[dict[str, Any]] = []
        for entry in raw_top_pcs:
            item = dict(entry)
            item["symbol"] = _symbolize_addr(item.get("pc_int"), syms, load_base)
            item["caller_symbol"] = _symbolize_addr(item.get("caller_int"), syms, load_base)
            top_pcs.append(item)

        cpu_summary = {
            "total_samples": int(cpu_profile.get("total_samples", 0)),
            "slots_used": int(cpu_profile.get("slots_used", 0)),
            "idle_skipped": int(cpu_profile.get("idle_skipped", 0)),
            "unplaced": int(cpu_profile.get("unplaced", 0)),
            "top_threads": top_threads,
            "top_pcs": top_pcs,
        }

    return {
        "bottleneck": bottleneck,
        "recommendation": " ".join(hints),
        "hints": hints,
        "backends": backends,
        "gpu": gpu_summary,
        "gpu_blocks": gpu_blocks,
        "cpu": cpu_summary,
    }


def format_report_text(report: dict[str, Any]) -> str:
    """Render a human-readable bottleneck diagnosis report."""
    lines: list[str] = []
    lines.append(f"Bottleneck: {report['bottleneck']}")
    if report.get("recommendation"):
        lines.append(f"Recommendation: {report['recommendation']}")

    gpu = report.get("gpu")
    if gpu is not None:
        backends = ",".join(report.get("backends", [])) or "unknown"
        lines.append(
            f"GPU [{backends}]: submits={gpu['submits']} "
            f"busy={gpu['busy_ms']:.3f}ms ({gpu['busy_pct']:.1f}%) "
            f"idle[before={gpu['before_ms']:.3f}ms queued={gpu['queued_ms']:.3f}ms "
            f"fill={gpu['fill_ms']:.3f}ms] max_gap={gpu['max_gap_ms']:.3f}ms"
        )
        blocks = report.get("gpu_blocks", [])
        if len(blocks) > 1:
            for b in blocks:
                lines.append(
                    f"  - {b['backend']}: submits={b['submits']} "
                    f"busy={b['busy_ms']:.3f}ms ({b['busy_pct']:.1f}%) "
                    f"before={b['before_ms']:.3f}ms queued={b['queued_ms']:.3f}ms "
                    f"fill={b['fill_ms']:.3f}ms max_gap={b['max_gap_ms']:.3f}ms"
                )

    cpu = report.get("cpu")
    if cpu is not None:
        lines.append(
            f"CPU profile: {cpu['total_samples']} samples, "
            f"{cpu['slots_used']} thread slots, "
            f"{cpu['idle_skipped']} idle skipped, "
            f"{cpu['unplaced']} not placed"
        )
        if cpu["top_threads"]:
            thread_str = ", ".join(f"{t['name']} {t['pct']:.1f}%" for t in cpu["top_threads"])
            lines.append(f"Top threads: {thread_str}")
        if cpu["top_pcs"]:
            lines.append("Top PCs:")
            for item in cpu["top_pcs"]:
                pc_disp = item["pc"]
                if item.get("symbol"):
                    pc_disp = f"{pc_disp} <{item['symbol']}>"
                line = f"  {item['pct']:6.2f}% {item['samples']:8d}  {item['thread']:<20s} {pc_disp}"
                if item.get("caller"):
                    caller_disp = item["caller"]
                    if item.get("caller_symbol"):
                        caller_disp = f"{caller_disp} <{item['caller_symbol']}>"
                    line += f" <- {caller_disp} ({item['caller_count']})"
                lines.append(line)

    return "\n".join(lines)


def _parse_int_auto(raw: str) -> int:
    text = raw.strip()
    if text.lower().startswith("0x"):
        return int(text, 16)
    return int(text, 16) if any(c in "abcdefABCDEF" for c in text) else int(text, 10)


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Unified GPU gap & CPU hotspot diagnosis report for xspe."
    )
    parser.add_argument("--gpu-log", help="Path to gpuprof_gap.h output log")
    parser.add_argument("--cpu-log", help="Path to prof_sampler.h profile.txt output")
    parser.add_argument("--elf", help="Optional guest ELF binary for symbolization")
    parser.add_argument("--base", default="0", help="Optional ELF load base address (hex or dec)")
    parser.add_argument("--top", type=int, default=10, help="Number of top threads/PCs (default: 10)")
    parser.add_argument("--json", action="store_true", dest="as_json", help="Emit JSON report")
    args = parser.parse_args(argv)

    if not args.gpu_log and not args.cpu_log:
        print("error: provide at least one of --gpu-log or --cpu-log", file=sys.stderr)
        return 2

    gpu_blocks: list[dict[str, Any]] = []
    if args.gpu_log:
        gpu_path = Path(args.gpu_log)
        if not gpu_path.is_file():
            print(f"error: gpu log not found: {gpu_path}", file=sys.stderr)
            return 2
        gpu_blocks = parse_gpuprof(gpu_path.read_text(encoding="utf-8", errors="replace"))

    cpu_profile: dict[str, Any] | None = None
    if args.cpu_log:
        cpu_path = Path(args.cpu_log)
        if not cpu_path.is_file():
            print(f"error: cpu log not found: {cpu_path}", file=sys.stderr)
            return 2
        cpu_profile = parse_profile_txt(cpu_path.read_text(encoding="utf-8", errors="replace"))

    syms: list[elf_symbols.Symbol] | None = None
    load_base = 0
    if args.elf:
        elf_path = Path(args.elf)
        if not elf_path.is_file():
            print(f"error: elf not found: {elf_path}", file=sys.stderr)
            return 2
        load_base = _parse_int_auto(args.base)
        syms = elf_symbols.load_elf_symbols(elf_path)

    report = diagnose(gpu_blocks, cpu_profile, syms=syms, load_base=load_base, top=args.top)
    if args.as_json:
        print(json.dumps(report, indent=2))
    else:
        print(format_report_text(report))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
