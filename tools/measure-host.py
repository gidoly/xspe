#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""measure-host.py - one-command host cost measurement driver for xspe.

Runs (or previews with --dry-run) all host cost measurements for the current
machine by reusing xspe's existing standalone measurement tools:

  1. pool      tools/ctil/tests/poolbench.c     -> src/core/cost/pool.lisp row
  2. vkcost    tools/vkcost (N shuffled seeds)  -> aggregate.py + fit.py -> reference/
  3. platform  tests/hostisa/platprobe.c        -> src/hostisa/platform/<os>-<slug>.lisp
  4. isameas   tools/isameas (target isameas)   -> src/isa/<isa>/cost/<model>.lisp

Writes a single SUMMARY.md in --out with every ready-to-paste S-expression row,
suggested tools/vkcost/results/... destination, and the exact next-step cost_gen
regeneration command. Zero third-party Python dependencies (pure stdlib Python 3).

Usage:
  python3 tools/measure-host.py [options]
  python3 tools/measure-host.py --dry-run
  python3 tools/measure-host.py --only pool,platform --out /tmp/host-cost
  python3 tools/measure-host.py --only vkcost --seeds 5 --device 0000:0c:00.0
"""

from __future__ import annotations

import argparse
import datetime
import os
import platform
import re
import shlex
import shutil
import statistics
import subprocess
import sys
from pathlib import Path
from typing import Any

sys.dont_write_bytecode = True

ALL_STEPS = ("pool", "vkcost", "platform", "isameas")
REPO_ROOT = Path(__file__).resolve().parents[1]


def slugify(text: str) -> str:
    s = re.sub(r"[^a-z0-9]+", "-", text.lower()).strip("-")
    return s or "host"


def fmt_cmd(cmd: list[str]) -> str:
    if os.name == "nt":
        return subprocess.list2cmdline(cmd)
    return " ".join(shlex.quote(c) for c in cmd)


def detect_os_kind() -> str:
    sysname = platform.system().lower()
    if sysname.startswith("linux"):
        return "linux"
    if sysname == "darwin":
        return "macos"
    if sysname == "windows":
        return "windows"
    if "freebsd" in sysname:
        return "freebsd"
    return sysname or "unknown"


def detect_os_label(os_kind: str) -> str:
    rel = platform.release()
    if os_kind == "linux":
        return f"Linux {rel}"
    if os_kind == "freebsd":
        short = rel.split("-")[0] if rel else ""
        return f"FreeBSD {short}".strip()
    if os_kind == "macos":
        ver = platform.mac_ver()[0] or rel
        return f"macOS {ver}".strip()
    if os_kind == "windows":
        return f"Windows {rel}".strip()
    return f"{platform.system()} {rel}".strip()


def detect_isa() -> str:
    m = platform.machine().lower()
    if m in ("x86_64", "amd64", "x64"):
        return "x86"
    if m in ("aarch64", "arm64"):
        return "a64"
    if m in ("riscv64",):
        return "rv64"
    return m or "unknown"


def detect_cpu_brand(os_kind: str) -> str:
    try:
        if os_kind == "linux" and Path("/proc/cpuinfo").exists():
            for line in Path("/proc/cpuinfo").read_text(encoding="utf-8", errors="replace").splitlines():
                if line.lower().startswith(("model name", "hardware")):
                    parts = line.split(":", 1)
                    if len(parts) == 2 and parts[1].strip():
                        return parts[1].strip()
        elif os_kind == "macos":
            out = subprocess.check_output(["sysctl", "-n", "machdep.cpu.brand_string"], text=True, stderr=subprocess.DEVNULL).strip()
            if out:
                return out
        elif os_kind == "freebsd":
            out = subprocess.check_output(["sysctl", "-n", "hw.model"], text=True, stderr=subprocess.DEVNULL).strip()
            if out:
                return out
        elif os_kind == "windows":
            proc = platform.processor().strip()
            if proc:
                return proc
    except Exception:
        pass
    return platform.processor().strip() or platform.machine() or "unknown CPU"


def find_c_compiler(override: str | None = None) -> tuple[str | None, str]:
    candidates = [override] if override else ["clang", "cc", "gcc", "cl"]
    for c in candidates:
        if not c:
            continue
        found = shutil.which(c)
        if found:
            ver_label = Path(found).name
            try:
                p = subprocess.run([found, "--version"], capture_output=True, text=True, timeout=5)
                first = (p.stdout or p.stderr).splitlines()[0].strip() if (p.stdout or p.stderr) else ""
                m = re.search(r"(clang|gcc)\s+version\s+([0-9]+(?:\.[0-9]+)*)", first, re.I)
                if m:
                    ver_label = f"{m.group(1).lower()} {m.group(2)}"
                else:
                    m2 = re.search(r"\b(gcc|clang)\b.*?([0-9]+\.[0-9]+(?:\.[0-9]+)?)", first, re.I)
                    if m2:
                        ver_label = f"{m2.group(1).lower()} {m2.group(2)}"
            except Exception:
                pass
            return found, ver_label
    return None, "unknown"


def load_cpu_costauto_map(repo_root: Path) -> dict[str, str]:
    """Read xspe_cost_cpu_gcc from cmake/costauto.cmake without duplicating the table."""
    path = repo_root / "cmake" / "costauto.cmake"
    mapping: dict[str, str] = {}
    if not path.exists():
        return mapping
    text = path.read_text(encoding="utf-8", errors="replace")
    m = re.search(r"set\s*\(\s*xspe_cost_cpu_gcc\b(.*?)\)", text, re.S)
    if not m:
        return mapping
    for tok in m.group(1).split():
        if "=" in tok and not tok.startswith("#"):
            k, v = tok.split("=", 1)
            mapping[k.strip()] = v.strip()
    return mapping


def is_msvc_cl(cc: str | None) -> bool:
    if not cc:
        return False
    return Path(cc).stem.lower() == "cl"


def detect_march_native(cc: str | None) -> str | None:
    if not cc or is_msvc_cl(cc):
        return None
    # Clang: -march=native -E -### -x c - prints "-target-cpu" "<name>"
    try:
        p = subprocess.run([cc, "-march=native", "-E", "-###", "-x", "c", "-"],
                           input="", capture_output=True, text=True, timeout=5)
        m = re.search(r'"-target-cpu"\s+"([^"]+)"', p.stderr)
        if m:
            return m.group(1)
    except Exception:
        pass
    # GCC: -march=native -Q --help=target prints "-march= <name>"
    try:
        p = subprocess.run([cc, "-march=native", "-Q", "--help=target"],
                           capture_output=True, text=True, timeout=5)
        m = re.search(r"^\s*-march=\s+(\S+)", p.stdout, re.M)
        if m:
            return m.group(1)
    except Exception:
        pass
    return None


def existing_cpu_cost_models(repo_root: Path, isa: str) -> set[str]:
    models: set[str] = set()
    if isa == "x86":
        d = repo_root / "src" / "isa" / "x86" / "cost"
        if d.exists():
            for p in d.glob("*.lisp"):
                if p.stem != "xclass":
                    models.add(p.stem.lower())
    elif isa == "a64":
        d = repo_root / "src" / "isa" / "a64" / "model"
        if d.exists():
            for p in d.glob("*.lisp"):
                if p.stem != "el0":
                    models.add(p.stem.lower())
    return models


def existing_pool_models(repo_root: Path) -> set[str]:
    path = repo_root / "src" / "core" / "cost" / "pool.lisp"
    if not path.exists():
        return set()
    text = path.read_text(encoding="utf-8", errors="replace")
    return {m.group(1).upper() for m in re.finditer(r'\("([A-Za-z0-9_-]+)"\s+:threads\b', text)}


def parse_vulkaninfo_summary(text: str) -> list[dict[str, str]]:
    """Parse `vulkaninfo --summary` Devices section into a list of GPU dicts."""
    gpus: list[dict[str, str]] = []
    cur: dict[str, str] | None = None
    for raw in text.splitlines():
        line = raw.strip()
        if re.match(r"^GPU\d+\s*:", line):
            if cur:
                gpus.append(cur)
            cur = {"index": line.split(":", 1)[0].strip()}
            continue
        if cur is None:
            continue
        if "=" in line:
            k, v = [x.strip() for x in line.split("=", 1)]
            if k in ("vendorID", "deviceID", "deviceType", "deviceName", "driverID", "driverName", "driverInfo"):
                cur[k] = v
    if cur:
        gpus.append(cur)
    return gpus


def detect_vulkan_gpus(repo_root: Path) -> list[dict[str, str]]:
    vkinfo = shutil.which("vulkaninfo")
    if not vkinfo:
        return []
    try:
        p = subprocess.run([vkinfo, "--summary"], capture_output=True, text=True, timeout=10)
        if p.returncode != 0 and not p.stdout:
            return []
        gpus = parse_vulkaninfo_summary(p.stdout)
    except Exception:
        return []
    # Annotate chip/family via tools/vkcost/aggregate.py when available
    vk_dir = str(repo_root / "tools" / "vkcost")
    try:
        if vk_dir not in sys.path:
            sys.path.insert(0, vk_dir)
        import aggregate as vk_agg  # type: ignore

        table = vk_agg.gpu_table(str(repo_root / "src" / "isa" / "vk" / "gpus.lisp"))
        for g in gpus:
            try:
                vid = int(g.get("vendorID", "0"), 0)
                did = int(g.get("deviceID", "0"), 0)
                chip = vk_agg.chip_of(vid, did, g.get("deviceName", ""), table)
                if chip:
                    g["chip"] = chip.lower()
                    g["family"] = table["chips"][chip][1].lower()
            except Exception:
                pass
    except Exception:
        pass
    return gpus


def detect_host(repo_root: Path, cc_override: str | None = None) -> dict[str, Any]:
    os_kind = detect_os_kind()
    isa = detect_isa()
    cpu_brand = detect_cpu_brand(os_kind)
    cc, cc_label = find_c_compiler(cc_override)
    march = detect_march_native(cc)
    cpu_map = load_cpu_costauto_map(repo_root)
    cpu_model = cpu_map.get(march, "generic") if march else "generic"
    known_cpu = existing_cpu_cost_models(repo_root, isa)
    has_cpu_model = cpu_model != "generic" and cpu_model.lower() in known_cpu
    pool_models = existing_pool_models(repo_root)
    has_pool_row = cpu_model.upper() in pool_models
    gpus = detect_vulkan_gpus(repo_root)
    return {
        "os_kind": os_kind,
        "os_label": detect_os_label(os_kind),
        "isa": isa,
        "cpu_brand": cpu_brand,
        "cpus": os.cpu_count() or 1,
        "cc": cc,
        "cc_label": cc_label,
        "march": march,
        "cpu_model": cpu_model,
        "has_cpu_model": has_cpu_model,
        "has_pool_row": has_pool_row,
        "known_cpu_models": sorted(known_cpu),
        "gpus": gpus,
        "date": datetime.date.today().isoformat(),
    }


# ---- Parsers & Formatters (pure functions, unit-tested without GPU/compiler) ----

def parse_poolbench_output(text: str) -> dict[str, Any]:
    """Parse stdout of tools/ctil/tests/poolbench.c."""
    out: dict[str, Any] = {}
    m = re.search(r"threads\s+(\d+)\s+\(with the caller:\s+(\d+)\)", text)
    if m:
        out["workers"] = int(m.group(1))
        out["threads"] = int(m.group(2))
    m = re.search(r"clock\s+([0-9.]+)\s+cycles/ns", text)
    if m:
        out["clock_ghz"] = float(m.group(1))
    for key in ("make", "start", "item", "call"):
        m = re.search(rf"^{key}\s+([0-9.]+)\s+ns\s*=\s*([0-9.]+)\s+cycles", text, re.M)
        if m:
            out[f"{key}_ns"] = float(m.group(1))
            out[f"{key}_cycles"] = float(m.group(2))
    required = ("threads", "clock_ghz", "start_cycles", "item_cycles", "call_cycles")
    missing = [k for k in required if k not in out]
    if missing:
        raise ValueError(f"poolbench output missing fields: {', '.join(missing)}")
    return out


def format_pool_entry(parsed: dict[str, Any], model_name: str, host: dict[str, Any]) -> str:
    """Format a ready-to-paste S-expression row for src/core/cost/pool.lisp."""
    model_upper = model_name.upper()
    start_c = int(round(parsed["start_cycles"]))
    item_c = int(round(parsed["item_cycles"]))
    call_c = int(round(parsed["call_cycles"]))
    clock = parsed["clock_ghz"]
    threads = parsed["threads"]
    cpu = host["cpu_brand"]
    os_label = host["os_label"]
    cc_label = host["cc_label"]
    date = host["date"]
    return (
        f";; {cpu} ({threads} threads), {os_label}, {cc_label}, {date}:\n"
        f";; clock {clock:.2f} cycles/ns (start {parsed['start_cycles']:.0f}, "
        f"item {parsed['item_cycles']:.1f}, call {parsed['call_cycles']:.1f})\n"
        f'("{model_upper}" :threads {threads} :start {start_c} :item {item_c} :call {call_c}\n'
        f' :machine "{cpu}, {os_label}, {cc_label}, tools/ctil/tests/poolbench.c {date}")'
    )


def parse_platprobe_output(text: str) -> dict[str, dict[str, int]]:
    """Parse one run of tests/hostisa/platprobe.c."""
    res: dict[str, dict[str, int]] = {}
    m = re.search(r"\(helper-handoff\s+:latency\s+(\d+)\s+:mad\s+(\d+)\s+:p99\s+(\d+)\)", text)
    if m:
        res["helper-handoff"] = {"latency": int(m.group(1)), "mad": int(m.group(2)), "p99": int(m.group(3))}
    m = re.search(r"\(mux-wait\s+:late\s+(\d+)\s+:mad\s+(\d+)\s+:p99\s+(\d+)\)", text)
    if m:
        res["mux-wait"] = {"late": int(m.group(1)), "mad": int(m.group(2)), "p99": int(m.group(3))}
    m = re.search(r"\(kernel-wait\s+:cpu\s+(\d+)\)", text)
    if m:
        res["kernel-wait"] = {"cpu": int(m.group(1))}
    for req in ("helper-handoff", "mux-wait", "kernel-wait"):
        if req not in res:
            raise ValueError(f"platprobe output missing {req}")
    return res


def aggregate_platprobe_runs(runs: list[dict[str, dict[str, int]]]) -> dict[str, Any]:
    """Median of medians and median of p99s across N runs (matching android-tensor-g4.lisp)."""
    if not runs:
        raise ValueError("no platprobe runs to aggregate")
    hh_vals = [r["helper-handoff"]["latency"] for r in runs]
    hh_p99s = [r["helper-handoff"]["p99"] for r in runs]
    mw_vals = [r["mux-wait"]["late"] for r in runs]
    mw_p99s = [r["mux-wait"]["p99"] for r in runs]
    kw_vals = [r["kernel-wait"]["cpu"] for r in runs]
    return {
        "nruns": len(runs),
        "helper-handoff": {
            "runs": hh_vals,
            "median": int(round(statistics.median(hh_vals))),
            "p99": int(round(statistics.median(hh_p99s))),
            "p99_max": max(hh_p99s),
        },
        "mux-wait": {
            "runs": mw_vals,
            "median": int(round(statistics.median(mw_vals))),
            "p99": int(round(statistics.median(mw_p99s))),
            "p99_max": max(mw_p99s),
        },
        "kernel-wait": {
            "runs": kw_vals,
            "median": int(round(statistics.median(kw_vals))),
        },
    }


def format_platform_lisp(agg: dict[str, Any], host: dict[str, Any], device_slug: str) -> tuple[str, str]:
    """Return (suggested_repo_path, lisp_source) for src/hostisa/platform/<platform>-<device>.lisp."""
    plat = "unix" if host["os_kind"] in ("linux", "freebsd", "macos") else host["os_kind"]
    rel_path = f"src/hostisa/platform/{plat}-{device_slug}.lisp"
    hh = agg["helper-handoff"]
    mw = agg["mux-wait"]
    kw = agg["kernel-wait"]
    n = agg["nruns"]
    body = (
        f";;;; {plat}-{device_slug}.lisp - {host['cpu_brand']} rows for {plat}'s threads and waits.\n"
        f";;;; SPDX-License-Identifier: GPL-3.0-or-later\n"
        f";;;;\n"
        f";;;; docs/hostisa.md. XSPE_HOSTISA_DEVICE={device_slug} loads this after platform/{plat}.lisp.\n"
        f";;;; tests/hostisa/platprobe.c on {host['cpu_brand']} ({host['os_label']}), {host['date']}, ns.\n"
        f";;;; {n} run(s); each row is the median across runs, :p99 the median of the runs' p99s:\n"
        f";;;;   helper-handoff  runs={' '.join(str(x) for x in hh['runs'])}  median={hh['median']}  p99={hh['p99']} (max {hh['p99_max']})\n"
        f";;;;   mux-wait        runs={' '.join(str(x) for x in mw['runs'])}  median={mw['median']}  p99={mw['p99']} (max {mw['p99_max']})\n"
        f";;;;   kernel-wait     runs={' '.join(str(x) for x in kw['runs'])}  median={kw['median']}\n\n"
        f"(in-package :isel)\n\n"
        f"(defhostcmd {plat} helper-handoff\n"
        f"  :kind :issue :cost (:cpu {hh['median']} :p99 {hh['p99']}))  ; pthread_cond_signal to the other thread's wake\n\n"
        f"(defhostcmd {plat} mux-wait\n"
        f"  :kind :wait :on :kernel\n"
        f"  :late {mw['median']} :p99 {mw['p99']})                   ; ppoll on the fds with a deadline: its lateness\n\n"
        f"(defhostcmd {plat} kernel-wait\n"
        f"  :kind :wait :on :kernel\n"
        f"  :cost (:cpu {kw['median']}))                         ; a sleep's and its wake's CPU on the waiting thread\n"
    )
    return rel_path, body


def parse_aggregate_destination(stdout: str) -> str | None:
    """Extract the tools/vkcost/results/<...> folder printed by tools/vkcost/aggregate.py."""
    m = re.search(r"its folder in tools/vkcost/results:\s+(\S+)", stdout)
    if m and not m.group(1).startswith("not"):
        return f"tools/vkcost/results/{m.group(1)}"
    return None


# ---- Step runners ----

def run_cmd(cmd: list[str], cwd: Path | None = None, capture: bool = False) -> subprocess.CompletedProcess[str]:
    return subprocess.run(cmd, cwd=str(cwd) if cwd else None, capture_output=capture, text=True, check=True)


def run_step_pool(repo_root: Path, out_dir: Path, host: dict[str, Any], args: argparse.Namespace) -> dict[str, Any]:
    src = repo_root / "tools" / "ctil" / "tests" / "poolbench.c"
    inc = repo_root / "tools" / "ctil" / "resolute" / "common"
    bin_path = out_dir / "bin" / ("poolbench.exe" if host["os_kind"] == "windows" else "poolbench")
    raw_path = out_dir / "pool" / "poolbench.txt"
    cc = host["cc"]
    if host["os_kind"] == "windows" and (not cc or is_msvc_cl(cc)):
        return {
            "status": "unsupported",
            "reason": "poolbench.c uses POSIX pthreads/clock_gettime; run under MSYS2/MinGW or a POSIX host",
            "commands": [],
        }
    if not cc:
        return {"status": "failed", "reason": "no C compiler found (pass --cc)", "commands": []}

    compile_cmd = [cc, "-O2", "-pthread", f"-I{inc}", str(src), "-o", str(bin_path)]
    bench_cmd = [str(bin_path)] + ([str(args.pool_threads)] if args.pool_threads else [])
    model_name = host["cpu_model"] if host["cpu_model"] != "generic" else (host["march"] or slugify(host["cpu_brand"]))

    if args.dry_run:
        return {"status": "dry-run", "commands": [fmt_cmd(compile_cmd), fmt_cmd(bench_cmd)], "model": model_name.upper()}

    bin_path.parent.mkdir(parents=True, exist_ok=True)
    raw_path.parent.mkdir(parents=True, exist_ok=True)
    run_cmd(compile_cmd, cwd=repo_root)
    p = run_cmd(bench_cmd, cwd=repo_root, capture=True)
    raw_path.write_text(p.stdout, encoding="utf-8")
    parsed = parse_poolbench_output(p.stdout)
    sexp = format_pool_entry(parsed, model_name, host)
    (out_dir / "pool" / "pool-entry.lisp").write_text(sexp + "\n", encoding="utf-8")
    return {
        "status": "measured",
        "commands": [fmt_cmd(compile_cmd), fmt_cmd(bench_cmd)],
        "parsed": parsed,
        "sexp": sexp,
        "raw_path": str(raw_path),
        "model": model_name.upper(),
    }


def find_vkcost_binary(build_dir: Path | None, vk_build: Path, os_kind: str) -> Path | None:
    exe = "vkcost.exe" if os_kind == "windows" else "vkcost"
    candidates: list[Path] = []
    if build_dir:
        candidates.extend([
            build_dir / "tools" / "vkcost" / exe,
            build_dir / "tools" / "vkcost" / "Release" / exe,
            build_dir / exe,
        ])
    candidates.extend([vk_build / exe, vk_build / "Release" / exe])
    for c in candidates:
        if c.exists():
            return c
    return None


def run_step_vkcost(repo_root: Path, out_dir: Path, host: dict[str, Any], args: argparse.Namespace) -> dict[str, Any]:
    vk_src = repo_root / "tools" / "vkcost"
    vk_build = out_dir / "vkcost-build"
    vk_out = out_dir / "vkcost"
    ref_dir = vk_out / "reference"
    cmake = shutil.which("cmake") or "cmake"
    py = sys.executable

    existing_bin = find_vkcost_binary(Path(args.build_dir) if args.build_dir else None, vk_build, host["os_kind"])
    exe_name = "vkcost.exe" if host["os_kind"] == "windows" else "vkcost"
    vk_bin = existing_bin or (vk_build / exe_name)

    cmds: list[list[str]] = []
    need_build = existing_bin is None
    if need_build:
        cfg = [cmake, "-S", str(vk_src), "-B", str(vk_build)]
        if shutil.which("ninja") and host["os_kind"] != "windows":
            cfg.extend(["-G", "Ninja"])
        cmds.append(cfg)
        cmds.append([cmake, "--build", str(vk_build), "--target", "vkcost"])

    extra_tokens: list[str] = []
    if args.device:
        extra_tokens.extend(["--device", args.device])
    if args.vkcost_extra:
        extra_tokens.extend(shlex.split(args.vkcost_extra))

    seed_dirs: list[Path] = []
    seed_cmds: list[list[str]] = []
    for seed in range(1, args.seeds + 1):
        sdir = vk_out / f"seed-{seed}"
        seed_dirs.append(sdir)
        seed_args = ["--seed", str(seed)] + extra_tokens
        if host["os_kind"] == "windows":
            ps = shutil.which("powershell") or "powershell"
            seed_cmds.append([
                ps, "-ExecutionPolicy", "Bypass", "-File", str(vk_src / "run.ps1"),
                "-Bin", str(vk_bin), "-Out", str(sdir), "-Extra", " ".join(seed_args),
            ])
        else:
            seed_cmds.append(["sh", str(vk_src / "run.sh"), str(vk_bin), str(sdir)] + seed_args)

    agg_cmd = [py, str(vk_src / "aggregate.py"), str(ref_dir)] + [str(d) for d in seed_dirs]
    fit_cmd = [py, str(vk_src / "fit.py"), str(ref_dir)]
    all_cmds = cmds + seed_cmds + [agg_cmd, fit_cmd]

    if args.dry_run:
        return {"status": "dry-run", "commands": [fmt_cmd(c) for c in all_cmds], "reference_dir": str(ref_dir)}

    if need_build:
        if not shutil.which("cmake"):
            return {"status": "failed", "reason": "cmake not found on PATH", "commands": [fmt_cmd(c) for c in all_cmds]}
        for c in cmds:
            run_cmd(c, cwd=repo_root)
        found = find_vkcost_binary(None, vk_build, host["os_kind"])
        if found:
            vk_bin = found
            # Refresh binary path in seed_cmds if MSVC placed it under Release/
            for sc in seed_cmds:
                for i, tok in enumerate(sc):
                    if tok == str(vk_build / exe_name):
                        sc[i] = str(vk_bin)

    vk_out.mkdir(parents=True, exist_ok=True)
    for sc in seed_cmds:
        run_cmd(sc, cwd=repo_root)
    agg_p = run_cmd(agg_cmd, cwd=repo_root, capture=True)
    (vk_out / "aggregate.txt").write_text(agg_p.stdout, encoding="utf-8")
    dest = parse_aggregate_destination(agg_p.stdout)
    run_cmd(fit_cmd, cwd=repo_root)
    return {
        "status": "measured",
        "commands": [fmt_cmd(c) for c in all_cmds],
        "reference_dir": str(ref_dir),
        "suggested_dest": dest,
        "aggregate_stdout": agg_p.stdout.strip(),
        "fits_md": str(ref_dir / "fits.md"),
    }


def run_step_platform(repo_root: Path, out_dir: Path, host: dict[str, Any], args: argparse.Namespace) -> dict[str, Any]:
    src = repo_root / "tests" / "hostisa" / "platprobe.c"
    if host["os_kind"] not in ("linux", "freebsd"):
        return {
            "status": "unsupported",
            "reason": f"tests/hostisa/platprobe.c uses POSIX ppoll/clock_nanosleep (Linux/FreeBSD); "
                      f"on {host['os_kind']} see src/hostisa/platform/",
            "commands": [],
        }
    cc = host["cc"]
    if not cc:
        return {"status": "failed", "reason": "no C compiler found (pass --cc)", "commands": []}

    bin_path = out_dir / "bin" / "platprobe"
    raw_path = out_dir / "platform" / "platprobe.txt"
    compile_cmd = [cc, "-O2", "-pthread", str(src), "-o", str(bin_path)]
    run_one_cmd = [str(bin_path)]
    device_slug = slugify(host["cpu_model"] if host["cpu_model"] != "generic" else (host["march"] or host["cpu_brand"]))

    if args.dry_run:
        return {
            "status": "dry-run",
            "commands": [fmt_cmd(compile_cmd), f"{fmt_cmd(run_one_cmd)}  (x{args.platform_runs} runs)"],
            "suggested_path": f"src/hostisa/platform/unix-{device_slug}.lisp",
        }

    bin_path.parent.mkdir(parents=True, exist_ok=True)
    raw_path.parent.mkdir(parents=True, exist_ok=True)
    run_cmd(compile_cmd, cwd=repo_root)
    runs: list[dict[str, dict[str, int]]] = []
    raw_chunks: list[str] = []
    for idx in range(1, args.platform_runs + 1):
        p = run_cmd(run_one_cmd, cwd=repo_root, capture=True)
        raw_chunks.append(f"# run {idx}\n{p.stdout.strip()}\n")
        runs.append(parse_platprobe_output(p.stdout))
    raw_path.write_text("\n".join(raw_chunks), encoding="utf-8")
    agg = aggregate_platprobe_runs(runs)
    rel_path, lisp_src = format_platform_lisp(agg, host, device_slug)
    lisp_out = out_dir / "platform" / Path(rel_path).name
    lisp_out.write_text(lisp_src, encoding="utf-8")
    return {
        "status": "measured",
        "commands": [fmt_cmd(compile_cmd), f"{fmt_cmd(run_one_cmd)}  (x{args.platform_runs} runs)"],
        "aggregated": agg,
        "suggested_path": rel_path,
        "lisp_source": lisp_src,
        "lisp_out": str(lisp_out),
        "raw_path": str(raw_path),
    }


def run_step_isameas(repo_root: Path, out_dir: Path, host: dict[str, Any], args: argparse.Namespace) -> dict[str, Any]:
    isa = host["isa"]
    if host["os_kind"] != "linux" or isa not in ("x86", "a64"):
        return {
            "status": "unsupported",
            "reason": f"tools/isameas target runs on Linux x86-64 / AArch64 hosts (detected {host['os_kind']}/{isa}); "
                      "see tools/isameas/README.md for Amberlith cross-platform measurement",
            "commands": [],
        }
    name = args.isameas_name or host["march"] or slugify(host["cpu_brand"])
    base = args.isameas_base or ("znver4" if isa == "x86" else "a78c")
    doc = f"{host['cpu_brand']} ({host['os_label']}, tools/isameas {host['date']})"
    bld = Path(args.build_dir) if args.build_dir else (out_dir / "isameas-build")
    cmake = shutil.which("cmake") or "cmake"

    cfg_cmd = [
        cmake, "-S", str(repo_root), "-B", str(bld),
        f"-DXSPE_ISAMEAS_NAME={name}",
        f"-DXSPE_ISAMEAS_BASE={base}",
        f"-DXSPE_ISAMEAS_DOC={doc}",
        f"-DXSPE_ISAMEAS_CPU={args.isameas_cpu}",
    ]
    if shutil.which("ninja"):
        cfg_cmd.extend(["-G", "Ninja"])
    bld_cmd = [cmake, "--build", str(bld), "--target", "isameas"]
    out_file = f"src/isa/{isa}/cost/{name}.lisp" if isa == "x86" else f"src/isa/arm/a64/model/{name}.lisp"

    if args.dry_run:
        return {"status": "dry-run", "commands": [fmt_cmd(cfg_cmd), fmt_cmd(bld_cmd)], "output_file": out_file}

    if not args.build_dir:
        return {
            "status": "skipped",
            "reason": "no --build-dir provided (pass --build-dir BUILD to build and run the isameas target automatically)",
            "commands": [fmt_cmd(cfg_cmd), fmt_cmd(bld_cmd)],
            "output_file": out_file,
        }

    run_cmd(cfg_cmd, cwd=repo_root)
    run_cmd(bld_cmd, cwd=repo_root)
    return {"status": "measured", "commands": [fmt_cmd(cfg_cmd), fmt_cmd(bld_cmd)], "output_file": out_file}


# ---- Summary writer ----

def render_summary_md(host: dict[str, Any], results: dict[str, dict[str, Any]], out_dir: Path) -> str:
    lines: list[str] = []
    lines.append("# Host Cost Measurement Summary")
    lines.append("")
    lines.append(f"Generated by `tools/measure-host.py` on {host['date']}.")
    lines.append("")
    lines.append("## Detected Host")
    lines.append("")
    lines.append("| Field | Value |")
    lines.append("|---|---|")
    lines.append(f"| OS | {host['os_label']} (`{host['os_kind']}`) |")
    lines.append(f"| ISA | `{host['isa']}` |")
    lines.append(f"| CPU | {host['cpu_brand']} ({host['cpus']} online CPUs) |")
    lines.append(f"| C Compiler | `{host['cc_label']}` (`{host['cc'] or 'none'}`) |")
    lines.append(f"| `-march=native` / Cost Model | `{host['march'] or 'unknown'}` -> `{host['cpu_model']}` "
                 f"(CPU model committed: {'yes' if host['has_cpu_model'] else 'no'}, "
                 f"pool row committed: {'yes' if host['has_pool_row'] else 'no'}) |")
    if host["gpus"]:
        for g in host["gpus"]:
            chip_info = f" -> chip `{g['chip']}` ({g['family']})" if "chip" in g else ""
            lines.append(f"| Vulkan {g.get('index', 'GPU')} | {g.get('deviceName', '?')} "
                         f"(`{g.get('vendorID', '?')}:{g.get('deviceID', '?')}`, "
                         f"driver `{g.get('driverName', '?')}`){chip_info} |")
    else:
        lines.append("| Vulkan GPU | none detected via `vulkaninfo --summary` |")
    lines.append("")

    lines.append("## Step Status")
    lines.append("")
    lines.append("| Step | Status | Details |")
    lines.append("|---|---|---|")
    for step in ALL_STEPS:
        r = results.get(step, {"status": "skipped", "reason": "not selected"})
        detail = r.get("reason") or r.get("suggested_dest") or r.get("suggested_path") or r.get("output_file") or ""
        lines.append(f"| `{step}` | `{r['status']}` | {detail} |")
    lines.append("")

    # Pool section
    pr = results.get("pool")
    if pr:
        lines.append("## 1. Thread Pool Costs (`src/core/cost/pool.lisp`)")
        lines.append("")
        if pr["status"] == "measured":
            lines.append("Paste into `*pool-costs*` in `src/core/cost/pool.lisp`:")
            lines.append("")
            lines.append("```lisp")
            lines.append(pr["sexp"])
            lines.append("```")
        elif pr.get("commands"):
            lines.append("Commands:")
            lines.append("```sh")
            lines.extend(pr["commands"])
            lines.append("```")
        elif pr.get("reason"):
            lines.append(f"Skipped: {pr['reason']}")
        lines.append("")

    # vkcost section
    vr = results.get("vkcost")
    if vr:
        lines.append("## 2. Vulkan Command Costs (`tools/vkcost/results/`)")
        lines.append("")
        if vr["status"] == "measured":
            dest = vr.get("suggested_dest") or "tools/vkcost/results/<vendor>/<family>/<chip>/<device>/<driver>/v<N>/reference"
            lines.append(f"- Aggregated reference folder: `{vr['reference_dir']}`")
            lines.append(f"- Suggested repository destination: `{dest}`")
            lines.append("")
            lines.append("```sh")
            lines.append(f"mkdir -p {Path(dest).parent}")
            lines.append(f"cp -r {vr['reference_dir']} {dest}")
            lines.append("```")
        elif vr.get("commands"):
            lines.append("Commands:")
            lines.append("```sh")
            lines.extend(vr["commands"])
            lines.append("```")
        elif vr.get("reason"):
            lines.append(f"Skipped: {vr['reason']}")
        lines.append("")

    # Platform section
    plr = results.get("platform")
    if plr:
        lines.append("## 3. Platform Threads & Waits (`src/hostisa/platform/`)")
        lines.append("")
        if plr["status"] == "measured":
            lines.append(f"Suggested file: `{plr['suggested_path']}` (also written to `{plr['lisp_out']}`):")
            lines.append("")
            lines.append("```lisp")
            lines.append(plr["lisp_source"].rstrip())
            lines.append("```")
        elif plr.get("commands"):
            lines.append("Commands:")
            lines.append("```sh")
            lines.extend(plr["commands"])
            lines.append("```")
        elif plr.get("reason"):
            lines.append(f"Skipped: {plr['reason']}")
        lines.append("")

    # isameas section
    ir = results.get("isameas")
    if ir:
        lines.append("## 4. CPU ISA Microarchitecture Costs (`tools/isameas`)")
        lines.append("")
        if ir.get("reason"):
            lines.append(f"Note: {ir['reason']}")
            lines.append("")
        if ir.get("commands"):
            lines.append(f"Target output: `{ir.get('output_file', 'src/isa/<isa>/cost/<model>.lisp')}`")
            lines.append("")
            lines.append("```sh")
            lines.extend(ir["commands"])
            lines.append("```")
            lines.append("")

    lines.append("## Next Steps (Regenerate & Verify)")
    lines.append("")
    lines.append("After copying any new `tools/vkcost/results/.../reference` folder or updating `tools/costgen/costgen.c`, regenerate and verify the committed cost tables:")
    lines.append("")
    lines.append("```sh")
    lines.append("cmake -S . -B build -DXSPE_REGEN=ON -DXSPE_UCAS_DIR=$HOME/ucas")
    lines.append("cmake --build build --target cost_gen")
    lines.append("ctest --test-dir build -R '^(cost_auto|cost_auto_table|cost_regen|vk_gpus)$' --output-on-failure")
    lines.append("```")
    lines.append("")
    lines.append(f"All raw measurement logs were written under `{out_dir}`.")
    lines.append("")
    return "\n".join(lines)


def select_steps(host: dict[str, Any], only: str | None, skip: str | None) -> list[str]:
    def parse_list(val: str, flag: str) -> list[str]:
        items = [x.strip().lower() for x in val.split(",") if x.strip()]
        bad = [x for x in items if x not in ALL_STEPS]
        if bad:
            raise SystemExit(f"measure-host.py: unknown step(s) in {flag}: {', '.join(bad)} "
                             f"(valid: {', '.join(ALL_STEPS)})")
        return items

    if only:
        chosen = parse_list(only, "--only")
    else:
        # Default: pool + vkcost + platform, plus isameas automatically when CPU model is missing
        chosen = ["pool", "vkcost", "platform"]
        if not host["has_cpu_model"]:
            chosen.append("isameas")
    if skip:
        skipped = set(parse_list(skip, "--skip"))
        chosen = [s for s in chosen if s not in skipped]
    return chosen


def build_arg_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(
        prog="measure-host.py",
        description="One-command host cost measurement driver for xspe (pool, vkcost, platform, isameas).",
    )
    p.add_argument("--out", default="measure-host-out",
                   help="Output directory for raw measurements and SUMMARY.md (default: measure-host-out)")
    p.add_argument("--seeds", type=int, default=5,
                   help="Number of shuffled vkcost runs (--seed 1..N, default: 5)")
    p.add_argument("--only", default=None,
                   help="Comma-separated subset of steps to run: pool,vkcost,platform,isameas")
    p.add_argument("--skip", default=None,
                   help="Comma-separated subset of steps to skip: pool,vkcost,platform,isameas")
    p.add_argument("--device", default=None,
                   help="PCI bus address DDDD:BB:DD.F passed to vkcost --device")
    p.add_argument("--dry-run", action="store_true",
                   help="Print detected host info and exact commands without executing measurements")
    p.add_argument("--build-dir", default=None,
                   help="Existing xspe CMake build directory (reused for vkcost binary and isameas target)")
    p.add_argument("--cc", default=None,
                   help="C compiler override for poolbench.c and platprobe.c")
    p.add_argument("--pool-threads", type=int, default=None,
                   help="Explicit thread count passed to poolbench (default: online CPUs)")
    p.add_argument("--platform-runs", type=int, default=5,
                   help="Number of platprobe runs to aggregate (default: 5)")
    p.add_argument("--vkcost-extra", default=None,
                   help="Extra flags forwarded to vkcost (e.g. '--missing-from ...')")
    p.add_argument("--isameas-name", default=None,
                   help="Model name passed as -DXSPE_ISAMEAS_NAME=<name>")
    p.add_argument("--isameas-base", default=None,
                   help="Base model passed as -DXSPE_ISAMEAS_BASE=<base>")
    p.add_argument("--isameas-cpu", type=int, default=0,
                   help="CPU core index passed as -DXSPE_ISAMEAS_CPU=<N> (default: 0)")
    return p


def main(argv: list[str] | None = None) -> int:
    parser = build_arg_parser()
    args = parser.parse_args(argv)
    if args.seeds < 1:
        raise SystemExit("measure-host.py: --seeds must be >= 1")
    if args.platform_runs < 1:
        raise SystemExit("measure-host.py: --platform-runs must be >= 1")

    host = detect_host(REPO_ROOT, cc_override=args.cc)
    steps = select_steps(host, args.only, args.skip)
    out_dir = Path(args.out).resolve()

    print(f"measure-host: {host['os_label']} ({host['isa']}) | CPU: {host['cpu_brand']} "
          f"| march={host['march'] or 'unknown'} -> model={host['cpu_model']} | cc={host['cc_label']}")
    if host["gpus"]:
        for g in host["gpus"]:
            chip_s = f" [{g['chip']}/{g['family']}]" if "chip" in g else ""
            print(f"measure-host: Vulkan {g.get('index', 'GPU')}: {g.get('deviceName', '?')} "
                  f"({g.get('vendorID', '?')}:{g.get('deviceID', '?')}){chip_s}")
    print(f"measure-host: steps={','.join(steps) or 'none'} out={out_dir} dry_run={args.dry_run}")

    runners = {
        "pool": run_step_pool,
        "vkcost": run_step_vkcost,
        "platform": run_step_platform,
        "isameas": run_step_isameas,
    }
    results: dict[str, dict[str, Any]] = {}
    rc = 0
    for step in ALL_STEPS:
        if step not in steps:
            reason = "skipped by --only/--skip"
            if step == "isameas" and not args.only and host["has_cpu_model"]:
                reason = f"CPU model '{host['cpu_model']}' already committed (use --only isameas to force)"
            results[step] = {"status": "skipped", "reason": reason}
            continue
        print(f"\n==> [{step}]")
        try:
            res = runners[step](REPO_ROOT, out_dir, host, args)
        except subprocess.CalledProcessError as exc:
            res = {"status": "failed", "reason": f"command exited with code {exc.returncode}", "commands": []}
            rc = 1
        except Exception as exc:
            res = {"status": "failed", "reason": str(exc), "commands": []}
            rc = 1
        results[step] = res
        print(f"    status: {res['status']}" + (f" ({res['reason']})" if res.get("reason") else ""))
        for c in res.get("commands", []):
            print(f"    cmd:    {c}")

    summary = render_summary_md(host, results, out_dir)
    if not args.dry_run:
        out_dir.mkdir(parents=True, exist_ok=True)
        summary_path = out_dir / "SUMMARY.md"
        summary_path.write_text(summary, encoding="utf-8")
        print(f"\nWrote {summary_path}")
    else:
        print("\n--- SUMMARY.md (dry-run preview) ---")
        print(summary)
    return rc


if __name__ == "__main__":
    raise SystemExit(main())
