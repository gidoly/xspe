# SPDX-License-Identifier: GPL-3.0-or-later
"""Summarize vkcost.csv: one price per case, the compound medians, the pairs and the extension rows.

usage: python summarize.py RESULTS_DIR   -> RESULTS_DIR/prices.csv and RESULTS_DIR/summary.md
"""
import csv
import statistics
import sys
from collections import OrderedDict

d = sys.argv[1]
rows = list(csv.DictReader(open(f"{d}/vkcost.csv", newline="")))

cases = OrderedDict()
for r in rows:
    key = (r["command"], r["variant"], r["pipeline"])
    c = cases.setdefault(key, {"size": r["size"], "gpu": {}, "cpu_record": {}, "gpu_slope": {}, "cpu": {}})
    c[r["metric"]][int(r["n"])] = r


def f(x):
    return float(x) if x not in ("", None) else float("nan")


prices = []
for (cmd, var, pipe), c in cases.items():
    p = {"command": cmd, "variant": var, "pipeline": pipe, "size": c["size"]}
    if c["gpu"]:
        nmax = max(c["gpu"])
        g = c["gpu"][nmax]
        p.update(n_max=nmax, gpu_ns=f(g["median_ns"]), gpu_p5=f(g["p5_ns"]), gpu_p95=f(g["p95_ns"]),
                 gpu_n1=f(c["gpu"][1]["median_ns"]),
                 slope_ns=f(c["gpu_slope"][nmax]["median_ns"]) if nmax in c["gpu_slope"] else float("nan"),
                 cpu_record_ns=f(c["cpu_record"][nmax]["median_ns"]))
    if c["cpu"]:
        n = max(c["cpu"])
        r = c["cpu"][n]
        p.update(n_max=n, cpu_ns=f(r["median_ns"]), cpu_p5=f(r["p5_ns"]), cpu_p95=f(r["p95_ns"]))
    prices.append(p)

cols = ["command", "variant", "pipeline", "size", "n_max", "gpu_ns", "gpu_p5", "gpu_p95", "gpu_n1", "slope_ns",
        "cpu_record_ns", "cpu_ns", "cpu_p5", "cpu_p95"]
with open(f"{d}/prices.csv", "w", newline="") as o:
    w = csv.DictWriter(o, cols)
    w.writeheader()
    for p in prices:
        w.writerow({k: (f"{v:.1f}" if isinstance(v, float) else v) for k, v in p.items()})

by = {(p["command"], p["variant"], p["pipeline"]): p for p in prices}


def get(cmd, var, pipe=""):
    return by.get((cmd, var, pipe))


def ns(x):
    if x != x:
        return "-"
    if abs(x) >= 1e6:
        return f"{x / 1e6:.2f} ms"
    if abs(x) >= 1e4:
        return f"{x / 1e3:.1f} us"
    return f"{x:.0f} ns" if abs(x) >= 10 else f"{x:.1f} ns"


out = []
w = out.append


def table(title, sel, extra=None):
    w(f"\n## {title}\n")
    w("| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |")
    w("|---|---|---|---|---|---|---|---|")
    for p in prices:
        if "gpu_ns" in p and sel(p):
            w(f"| {p['command']} | {p['variant']} | {p['pipeline']} | {ns(p['gpu_ns'])} (N={p['n_max']}) | "
              f"{ns(p['gpu_p5'])}..{ns(p['gpu_p95'])} | {ns(p['gpu_n1'])} | {ns(p['slope_ns'])} | "
              f"{ns(p['cpu_record_ns'])} |")


compound = lambda p: p["command"] in ("vkCmdDraw", "vkCmdDispatch") and ", blend" in p["pipeline"] or (
    p["command"] == "vkCmdDispatch" and p["pipeline"] in ("trivial", "medium", "heavy") and "alone" not in p["variant"])
is_pair = lambda p: p["command"].startswith(("pair", "reorder"))
table("Sync", lambda p: "Barrier" in p["command"] or "Event" in p["command"])
table("Copies", lambda p: p["command"] in ("vkCmdCopyBuffer", "vkCmdCopyBufferToImage"))
table("Clears and blits", lambda p: "Clear" in p["command"] or "Blit" in p["command"])
table("Binds and dynamic state (alone, and with a 3-vertex draw in one pixel)",
      lambda p: p["command"].startswith(("vkCmdBind", "vkCmdPush", "vkCmdSet")) and "Event" not in p["command"]
      or "baseline" in p["variant"])
table("Rendering begin and end", lambda p: "Render" in p["command"])
table("Other draws and dispatches", lambda p: p["command"] in ("vkCmdDrawIndexed", "vkCmdDrawIndirect",
                                                               "vkCmdDrawIndexedIndirect", "vkCmdDispatchIndirect"))

# compound prices: a draw with its pipeline
w("\n## Compound: a draw with the pipeline it runs (GPU ns per draw, at the largest N)\n")
draws = [p for p in prices if p["command"] == "vkCmdDraw" and ", blend" in p["pipeline"]]
variants = sorted(OrderedDict.fromkeys(p["variant"] for p in draws),
                  key=lambda v: (int(v.split()[0]), "1px" not in v))
pipes = sorted(OrderedDict.fromkeys(p["pipeline"] for p in draws),
               key=lambda q: (["trivial", "medium", "heavy"].index(q.split(",")[0]), q))
w("| pipeline | " + " | ".join(variants) + " |")
w("|---|" + "---|" * len(variants))
for pp in pipes:
    w(f"| {pp} | " + " | ".join(ns(by[("vkCmdDraw", v, pp)]["gpu_ns"]) for v in variants) + " |")
w("| **median** | " + " | ".join(ns(statistics.median(by[("vkCmdDraw", v, pp)]["gpu_ns"] for pp in pipes))
                                for v in variants) + " |")
w(f"\nMedian over every draw case: {ns(statistics.median(p['gpu_ns'] for p in draws))}.")

w("\n## Compound: a dispatch with its pipeline (GPU ns per dispatch)\n")
disp = [p for p in prices if p["command"] == "vkCmdDispatch" and p["pipeline"] in ("trivial", "medium", "heavy")
        and "alone" not in p["variant"]]
dv = sorted(OrderedDict.fromkeys(p["variant"] for p in disp), key=lambda v: int(v.split()[0]))
w("| pipeline | " + " | ".join(dv) + " |")
w("|---|" + "---|" * len(dv))
for pp in ("trivial", "medium", "heavy"):
    w(f"| {pp} | " + " | ".join(ns(by[("vkCmdDispatch", v, pp)]["gpu_ns"]) for v in dv) + " |")
w("| **median** | " + " | ".join(ns(statistics.median(by[("vkCmdDispatch", v, pp)]["gpu_ns"]
                                                    for pp in ("trivial", "medium", "heavy"))) for v in dv) + " |")
w(f"\nMedian over every dispatch case: {ns(statistics.median(p['gpu_ns'] for p in disp))}.")

table("Pairs, merges and reorders", is_pair)

# CPU
w("\n## CPU time (no GPU timestamps)\n")
w("| call | variant | n | median | p5..p95 |")
w("|---|---|---|---|---|")
for p in prices:
    if "cpu_ns" in p:
        w(f"| {p['command']} | {p['variant']} | {p['n_max']} | {ns(p['cpu_ns'])} | "
          f"{ns(p['cpu_p5'])}..{ns(p['cpu_p95'])} |")

open(f"{d}/summary.md", "w", encoding="utf-8").write("\n".join(out) + "\n")
print(f"{len(prices)} cases -> {d}/prices.csv, {d}/summary.md")
