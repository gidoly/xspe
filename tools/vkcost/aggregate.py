# SPDX-License-Identifier: GPL-3.0-or-later
"""Join the vkcost.csv of several runs (each its own process, its own case order: vkcost --seed).

One run's p5..p95 is the spread inside that run; the state a case inherits from the case
before it (the L2, the clocks) moves its median from run to run by more than that. The
price is the median over the runs of the runs' medians; run_lo and run_hi are the lowest
and highest run median.

usage: python aggregate.py OUT_DIR RUN_DIR...   -> OUT_DIR/vkcost.csv
columns: those of vkcost.csv (median_ns the median of the run medians, p5_ns and p95_ns the
         medians of the runs' p5 and p95), then run_lo_ns, run_hi_ns, nruns
"""
import csv
import os
import statistics
import sys
from collections import OrderedDict

out, runs = sys.argv[1], sys.argv[2:]
rows = OrderedDict()
for d in runs:
    for r in csv.DictReader(open(os.path.join(d, "vkcost.csv"), newline="")):
        key = (r["command"], r["variant"], r["size"], r["pipeline"], r["metric"], int(r["n"]))
        rows.setdefault(key, []).append(r)

# keep the rows that at least half the runs have (a sweep can stop at a different N)
keys = [k for k, v in rows.items() if 2 * len(v) >= len(runs)]
os.makedirs(out, exist_ok=True)
with open(os.path.join(out, "vkcost.csv"), "w", newline="") as o:
    w = csv.writer(o, quoting=csv.QUOTE_MINIMAL)
    w.writerow(["command", "variant", "size", "pipeline", "metric", "n", "median_ns", "p5_ns", "p95_ns", "runs",
                "run_lo_ns", "run_hi_ns", "nruns"])
    for k in keys:
        v = rows[k]
        med = [float(r["median_ns"]) for r in v]

        def m(col):
            x = [float(r[col]) for r in v if r[col] != ""]
            return f"{statistics.median(x):.2f}" if x else ""

        w.writerow(list(k[:5]) + [k[5], f"{statistics.median(med):.2f}", m("p5_ns"), m("p95_ns"),
                                  sum(int(r["runs"]) for r in v), f"{min(med):.2f}", f"{max(med):.2f}", len(v)])
print(f"{len(keys)} rows from {len(runs)} runs -> {out}/vkcost.csv")
