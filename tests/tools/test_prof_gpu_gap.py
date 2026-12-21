#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Standalone C11 unit test for tools/ctil/resolute/common/gpuprof_gap.h."""

from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
HEADER_DIR = REPO_ROOT / "tools" / "ctil" / "resolute" / "common"

HARNESS_C = r"""
#include <assert.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include "gpuprof_gap.h"

static void test_timestamp_wraparound(void) {
    /* valid_bits == 0 and non-positive period_ns */
    assert(xspe_gpuprof_ticks(0, 100, 200) == 0);
    assert(xspe_gpuprof_ns(0, 100, 200, 1.0) == 0);
    assert(xspe_gpuprof_ns(32, 100, 200, 0.0) == 0);
    assert(xspe_gpuprof_ns(32, 100, 200, -2.5) == 0);

    /* 32-bit counter: forward, wrap-past-max, inverted/negative */
    assert(xspe_gpuprof_ticks(32, 1000, 1250) == 250);
    assert(xspe_gpuprof_ns(32, 1000, 1250, 4.0) == 1000);
    assert(xspe_gpuprof_ticks(32, 0xFFFFFFF0ULL, 0x00000010ULL) == 32);
    assert(xspe_gpuprof_ns(32, 0xFFFFFFF0ULL, 0x00000010ULL, 2.5) == 80);
    assert(xspe_gpuprof_ticks(32, 0x00000010ULL, 0xFFFFFFF0ULL) == -32);
    assert(xspe_gpuprof_ns(32, 0x00000010ULL, 0xFFFFFFF0ULL, 2.5) == 0);
    assert(xspe_gpuprof_ns(32, 500, 500, 1.0) == 0);

    /* 36-bit counter: forward, wrap-past-max, inverted/negative */
    const uint64_t mask36 = (1ULL << 36) - 1ULL;
    assert(xspe_gpuprof_ticks(36, 100, 600) == 500);
    assert(xspe_gpuprof_ticks(36, mask36 - 9ULL, 10ULL) == 20);
    assert(xspe_gpuprof_ns(36, mask36 - 9ULL, 10ULL, 10.0) == 200);
    assert(xspe_gpuprof_ticks(36, 10ULL, mask36 - 9ULL) == -20);
    assert(xspe_gpuprof_ns(36, 10ULL, mask36 - 9ULL, 10.0) == 0);

    /* 64-bit counter: forward, wrap-past-max, inverted/negative */
    assert(xspe_gpuprof_ticks(64, 1000000ULL, 1000500ULL) == 500);
    assert(xspe_gpuprof_ticks(64, ~0ULL - 49ULL, 50ULL) == 100);
    assert(xspe_gpuprof_ns(64, ~0ULL - 49ULL, 50ULL, 1.5) == 150);
    assert(xspe_gpuprof_ticks(64, 50ULL, ~0ULL - 49ULL) == -100);
    assert(xspe_gpuprof_ns(64, 50ULL, ~0ULL - 49ULL, 1.5) == 0);
}

static void test_gap_decomposition(void) {
    XspeGpuProfGap g;

    /* First submission (last_end == 0) -> no gap */
    g = xspe_gpuprof_gap(0, 10, 20, 30, 50);
    assert(g.before == 0 && g.queued == 0 && g.fill == 0);

    /* Overlapping / back-to-back submission (gpu_begin <= last_end) */
    g = xspe_gpuprof_gap(100, 90, 95, 100, 140);
    assert(g.before == 0 && g.queued == 0 && g.fill == 0);
    g = xspe_gpuprof_gap(100, 80, 85, 95, 140);
    assert(g.before == 0 && g.queued == 0 && g.fill == 0);

    /* Pure CPU starvation gap (submit arrives at gpu_begin) */
    g = xspe_gpuprof_gap(100, 120, 200, 200, 400);
    assert(g.before == 100 && g.queued == 0 && g.fill == 80);

    /* Pure queue-wait gap (submitted before last_end) */
    g = xspe_gpuprof_gap(100, 50, 90, 160, 260);
    assert(g.before == 0 && g.queued == 60 && g.fill == 0);

    /* Mixed gap: before = 40, queued = 60, raw fill = 30 (uncapped by dur=50) */
    g = xspe_gpuprof_gap(100, 110, 140, 200, 250);
    assert(g.before == 40 && g.queued == 60 && g.fill == 30);

    /* Fill clamped to GPU execution duration (gpu_end - gpu_begin) */
    g = xspe_gpuprof_gap(100, 110, 190, 200, 225);
    assert(g.before == 90 && g.queued == 10 && g.fill == 25);

    /* Zero/inverted GPU duration forces fill to 0 */
    g = xspe_gpuprof_gap(100, 110, 190, 200, 200);
    assert(g.before == 90 && g.queued == 10 && g.fill == 0);
}

static void test_stats_and_dump(void) {
    XspeGpuProfStats s;
    xspe_gpuprof_stats_init(&s);

    /* Submit 1: 1.0ms -> 3.0ms (busy = 2.0ms, no gap) */
    xspe_gpuprof_stats_record(&s, 500000ULL, 800000ULL, 1000000ULL, 3000000ULL);
    /* Submit 2: 3.0ms -> 5.0ms gap (before = 1.2ms, queued = 0.8ms, fill = 0.7ms),
       runs 5.0ms -> 6.0ms (busy = 1.0ms) */
    xspe_gpuprof_stats_record(&s, 3500000ULL, 4200000ULL, 5000000ULL, 6000000ULL);
    /* Submit 3: 6.0ms -> 7.0ms gap (before = 0.0ms, queued = 1.0ms, fill = 0.0ms),
       runs 7.0ms -> 9.0ms (busy = 2.0ms) */
    xspe_gpuprof_stats_record(&s, 5800000ULL, 5900000ULL, 7000000ULL, 9000000ULL);

    assert(s.submits == 3);
    assert(s.busy_ns == 5000000ULL);
    assert(s.before_ns == 1200000ULL);
    assert(s.queued_ns == 1800000ULL);
    assert(s.fill_ns == 700000ULL);
    assert(s.max_gap_ns == 2000000ULL);
    assert(s.window_begin == 1000000ULL);
    assert(s.window_end == 9000000ULL);
    assert(s.last_end == 9000000ULL);

    char buf[512];
    FILE *fp = tmpfile();
    assert(fp != NULL);
    xspe_gpuprof_stats_dump(&s, fp, "vk");
    rewind(fp);
    size_t n = fread(buf, 1, sizeof(buf) - 1, fp);
    buf[n] = '\0';
    fclose(fp);

    const char *expected =
        "gpuprof[vk]: submits=3 busy=5.000ms (62.5%) "
        "idle[before=1.200ms queued=1.800ms fill=0.700ms] max_gap=2.000ms\n";
    assert(strcmp(buf, expected) == 0);
}

int main(void) {
    test_timestamp_wraparound();
    test_gap_decomposition();
    test_stats_and_dump();
    puts("OK");
    return 0;
}
"""


def _find_compiler() -> str | None:
    for name in ("gcc", "clang", "cc"):
        found = shutil.which(name)
        if found:
            return found
    return None


class TestGpuProfGap(unittest.TestCase):
    def test_c11_harness(self) -> None:
        cc = _find_compiler()
        if cc is None:
            self.skipTest("No C compiler (gcc/clang/cc) found on PATH")

        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "test_gpuprof_gap.c"
            exe = Path(tmp) / "test_gpuprof_gap.exe"
            src.write_text(HARNESS_C, encoding="utf-8", newline="\n")

            build = subprocess.run(
                [
                    cc,
                    "-Wall",
                    "-Wextra",
                    "-Werror",
                    "-std=c11",
                    f"-I{HEADER_DIR}",
                    str(src),
                    "-o",
                    str(exe),
                ],
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(
                build.returncode,
                0,
                msg=f"Compile failed ({cc}):\nSTDOUT:\n{build.stdout}\nSTDERR:\n{build.stderr}",
            )

            run = subprocess.run(
                [str(exe)],
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(
                run.returncode,
                0,
                msg=f"Harness failed:\nSTDOUT:\n{run.stdout}\nSTDERR:\n{run.stderr}",
            )
            self.assertEqual(run.stdout.strip(), "OK")


if __name__ == "__main__":
    unittest.main()
