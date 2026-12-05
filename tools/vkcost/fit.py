# SPDX-License-Identifier: GPL-3.0-or-later
"""Fit cost = A + B1*C1 + B2*C2 + ... to vkcost.csv.

A is the base cost of a command, each Bi the price of one instance of a category Ci
(bytes, pixels, attachments, barriers in one call, vertices, groups, command buffers
in a submit ...). The points are the medians of the cases of one group, each at its
largest N (the throughput price, vkcost.c); the fit is least squares weighted by
1/y^2 (relative error: the sizes span six orders of magnitude). A group of one case
gives A alone, its error a sigma from the spread: of the run medians when the file joins
several runs (aggregate.py: (run_hi - run_lo) / d2(nruns)), else of the runs inside the one
run ((p95 - p5) / 3.29).

usage: python fit.py RESULTS_DIR   -> RESULTS_DIR/fits.csv, RESULTS_DIR/fits.md
fits.csv: metric, command, group, param (A or the category), value_ns, stderr_ns,
          points, max_rel_resid (the worst |fit - median| / median of the group)
"""
import csv
import math
import re
import sys
from collections import OrderedDict

d = sys.argv[1]
rows = list(csv.DictReader(open(f"{d}/vkcost.csv", newline="")))

# the price of each case and metric: the row at the largest n
best = OrderedDict()
for r in rows:
    if r["metric"] not in ("gpu", "cpu_record", "cpu"):
        continue
    key = (r["metric"], r["command"], r["variant"], r["pipeline"])
    if key not in best or int(r["n"]) >= int(best[key]["n"]):
        best[key] = r

FMT_BYTES = {"rgba8": 4, "rgba16f": 8, "rgba32f": 16, "d32": 4}
MIB = 1024 * 1024


def size_bytes(s):
    m = re.match(r"(\d+)(B|KiB|MiB)$", s)
    return int(m.group(1)) * {"B": 1, "KiB": 1024, "MiB": MIB}[m.group(2)]


def draw_pixels(verts, point):
    """the pixels a grid of tri.vert covers: half the 1024x1024 target, or none (one pixel)"""
    if point:
        return 0.0
    t = max(verts // 3, 1)
    r = math.ceil(math.sqrt(t))
    cell = 1024.0 / r
    return t * cell * cell / 2


def classify(cmd, var, pipe, cmdname_n):
    """-> (group, {category: count}) or None (the case is not in a fit)"""
    if cmd == "vkCmdCopyBuffer" and var.startswith("buffer->buffer"):
        m = re.match(r"buffer->buffer (\S+), src (.+)", var)
        return f"src {m.group(2)}", {"bytes": size_bytes(m.group(1))}
    if cmd == "vkCmdCopyBufferToImage":
        m = re.match(r"buffer->image rgba8 (\d+)x(\d+) \((\S+)\), src (.+)", var)
        return f"rgba8, src {m.group(4)}", {"bytes": size_bytes(m.group(3))}
    if cmd == "pair copy+copy":
        m = re.match(r"copy (\S+); copy \S+ \((.+)\)", var)
        return m.group(2), {"bytes": 2 * size_bytes(m.group(1))}
    if cmd == "vkCmdClearColorImage":
        m = re.match(r"color (\w+) (\d+)x(\d+)", var)
        return "color", {"bytes": FMT_BYTES[m.group(1)] * int(m.group(2)) * int(m.group(3))}
    if cmd == "vkCmdClearAttachments":
        m = re.match(r"(color|depth) \w+, (?:full )?(\d+)x(\d+)", var)
        return m.group(1) + ", in pass", {"pixels": int(m.group(2)) * int(m.group(3))}
    if cmd == "vkCmdBlitImage":
        m = re.match(r"(\S+) 1024->(\d+)", var)
        fmt = m.group(1)
        return f"{fmt}, {var.split(', ')[-1]}", {"dst pixels": int(m.group(2)) ** 2}
    if cmd in ("vkCmdBeginRendering+End", "vkCmdBeginRenderPass+End"):
        m = re.match(r"(\d+) color rgba8 1024, (\w+)/(\w+)", var)
        if m:
            return f"{m.group(2)}/{m.group(3)}", {"color attachments": int(m.group(1))}
        return var, {}
    if cmd == "vkCmdPipelineBarrier2" and " in one call" in var:
        m = re.match(r"(\d+) (buffer|image) barriers", var)
        return f"{m.group(2)} barriers", {f"{m.group(2)} barriers": int(m.group(1))}
    if cmd == "vkCmdBindDescriptorSets" and "alternate two groups" in var:
        m = re.match(r"(\d+) set", var)
        return ("+draw" if "+draw" in var else "alone"), {"sets": int(m.group(1))}
    if cmd == "vkCmdPushConstants":
        m = re.match(r"(\d+) B", var)
        return ("+draw" if "+draw" in var else "alone"), {"bytes": int(m.group(1))}
    if cmd == "vkCmdDraw" and ", blend" in pipe:
        m = re.match(r"(\d+) vertices, (.+)", var)
        v = int(m.group(1))
        return pipe, {"vertices": v, "pixels": draw_pixels(v, "1px" in m.group(2))}
    if cmd in ("vkCmdDrawIndirect", "vkCmdDrawIndexedIndirect"):
        m = re.match(r"drawCount (\d+), 3 vertices each, (.+)", var)
        return m.group(2), {"draws": int(m.group(1))}
    if cmd == "vkCmdDispatch" and pipe in ("trivial", "medium", "heavy") and "alone" not in var:
        m = re.match(r"(\d+) groups", var)
        return pipe, {"groups of 64": int(m.group(1))}
    if cmd in ("vkQueueSubmit", "vkQueueSubmit2") and "command buffers" in var:
        m = re.match(r"(\d+) command buffers (\w+)", var)
        return m.group(2), {"command buffers": int(m.group(1))}
    return var + (f" [{pipe}]" if pipe else ""), {}


D2 = {2: 1.128, 3: 1.693, 4: 2.059, 5: 2.326, 6: 2.534, 7: 2.704, 8: 2.847}  # range / sigma of n normal draws


def spread(r):
    """a sigma of one median: from the run medians (aggregate.py), else from the runs of one vkcost run"""
    n = int(r.get("nruns") or 1)
    if n > 1:
        return (float(r["run_hi_ns"]) - float(r["run_lo_ns"])) / D2.get(n, 3.0)
    return (float(r["p95_ns"]) - float(r["p5_ns"])) / 3.29 if r["p95_ns"] else float("nan")


def solve(X, y, w):
    """weighted least squares: -> (coefficients, standard errors)"""
    k = len(X[0])
    a = [[sum(w[i] * X[i][p] * X[i][q] for i in range(len(y))) for q in range(k)] for p in range(k)]
    b = [sum(w[i] * X[i][p] * y[i] for i in range(len(y))) for p in range(k)]
    # invert a (k <= 3) by Gauss-Jordan
    inv = [[float(p == q) for q in range(k)] for p in range(k)]
    m = [row[:] for row in a]
    for c in range(k):
        piv = max(range(c, k), key=lambda r: abs(m[r][c]))
        if abs(m[piv][c]) < 1e-300:
            return None, None
        m[c], m[piv] = m[piv], m[c]
        inv[c], inv[piv] = inv[piv], inv[c]
        f = m[c][c]
        m[c] = [x / f for x in m[c]]
        inv[c] = [x / f for x in inv[c]]
        for r in range(k):
            if r != c:
                g = m[r][c]
                m[r] = [x - g * yv for x, yv in zip(m[r], m[c])]
                inv[r] = [x - g * yv for x, yv in zip(inv[r], inv[c])]
    beta = [sum(inv[p][q] * b[q] for q in range(k)) for p in range(k)]
    n = len(y)
    if n > k:
        s2 = sum(w[i] * (y[i] - sum(beta[p] * X[i][p] for p in range(k))) ** 2 for i in range(n)) / (n - k)
        se = [math.sqrt(max(s2 * inv[p][p], 0.0)) for p in range(k)]
    else:
        se = [float("nan")] * k
    return beta, se


groups = OrderedDict()
for (metric, cmd, var, pipe), r in best.items():
    g, cats = classify(cmd, var, pipe, None)
    groups.setdefault((metric, cmd, g), []).append((cats, r))

out = []
md = ["| metric | command | group | A | per category | points | worst residual |", "|---|---|---|---|---|---|---|"]


def fmt(v, e):
    if v != v:
        return "-"
    es = "" if e != e else f" ± {e:.3g}"
    return f"{v:.4g}{es}"


for (metric, cmd, g), pts in groups.items():
    names = []
    for cats, _ in pts:
        for c in cats:
            if c not in names:
                names.append(c)
    # a category that does not vary in the group cannot be fitted apart from A
    names = [c for c in names if len({cats.get(c, 0) for cats, _ in pts}) > 1]
    y = [float(r["median_ns"]) for _, r in pts]
    if not names or len(pts) < 2:
        if len(pts) != 1:
            # several cases with nothing that varies: report each alone
            for cats, r in pts:
                v = float(r["median_ns"])
                e = spread(r)
                gg = f"{g} | {r['variant']}"
                out.append([metric, cmd, gg, "A", v, e, 1, 0.0])
                md.append(f"| {metric} | {cmd} | {gg} | {fmt(v, e)} | | 1 | |")
            continue
        r = pts[0][1]
        v = y[0]
        e = spread(r)
        out.append([metric, cmd, g, "A", v, e, 1, 0.0])
        md.append(f"| {metric} | {cmd} | {g} | {fmt(v, e)} | | 1 | |")
        continue
    X = [[1.0] + [float(cats.get(c, 0)) for c in names] for cats, _ in pts]
    w = [1.0 / max(abs(v), 1e-3) ** 2 for v in y]
    beta, se = solve(X, y, w)
    if beta is None:
        continue
    fitted = [sum(b * x for b, x in zip(beta, row)) for row in X]
    worst = max(abs(f - v) / max(abs(v), 1e-3) for f, v in zip(fitted, y))
    out.append([metric, cmd, g, "A", beta[0], se[0], len(y), worst])
    for c, b, e in zip(names, beta[1:], se[1:]):
        out.append([metric, cmd, g, c, b, e, len(y), worst])
    per = "; ".join(f"{c}: {fmt(b, e)}" for c, b, e in zip(names, beta[1:], se[1:]))
    md.append(f"| {metric} | {cmd} | {g} | {fmt(beta[0], se[0])} | {per} | {len(y)} | {worst:.0%} |")

with open(f"{d}/fits.csv", "w", newline="") as o:
    wr = csv.writer(o)
    wr.writerow(["metric", "command", "group", "param", "value_ns", "stderr_ns", "points", "max_rel_resid"])
    for row in out:
        wr.writerow(row[:4] + [f"{row[4]:.6g}", "" if row[5] != row[5] else f"{row[5]:.3g}", row[6],
                               f"{row[7]:.3f}"])
open(f"{d}/fits.md", "w", encoding="utf-8").write("\n".join(md) + "\n")
print(f"{len(out)} coefficients in {len(groups)} groups -> {d}/fits.csv, {d}/fits.md")
