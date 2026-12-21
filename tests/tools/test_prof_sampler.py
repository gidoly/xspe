#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
# Copyright 2026 the xspe contributors
"""Unit test for tools/ctil/resolute/common/prof_sampler.h."""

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
#include "prof_sampler.h"

static XspeProfSampler g_sampler;

int main(void) {
    int cpu_slot, gpu_slot, rc;
    char dump_buf[8192];
    FILE *fp;
    size_t n;
    char *pos_hot, *pos_cold, *pos_gpu;

    xspe_prof_sampler_init(&g_sampler);
    assert(g_sampler.total_samples == 0);
    assert(g_sampler.slots_used == 0);

    cpu_slot = xspe_prof_sampler_register_slot(&g_sampler, "cpu_main");
    gpu_slot = xspe_prof_sampler_register_slot(&g_sampler, "gpu_worker");
    assert(cpu_slot == 0);
    assert(gpu_slot == 1);
    assert(g_sampler.slots_used == 2);

    /* Invalid slot is rejected. */
    assert(xspe_prof_sampler_record(&g_sampler, 99, 0x1000, 0, 100) == 0);
    assert(g_sampler.total_samples == 0);

    /* First sample with cycle count 1000 is recorded. */
    rc = xspe_prof_sampler_record(&g_sampler, cpu_slot, 0x401000, 0x400500, 1000);
    assert(rc == 1);
    assert(g_sampler.total_samples == 1);
    assert(g_sampler.idle_skipped == 0);

    /* Same cycle count => idle thread, skipped. */
    rc = xspe_prof_sampler_record(&g_sampler, cpu_slot, 0x401000, 0x400500, 1000);
    assert(rc == 0);
    assert(g_sampler.total_samples == 1);
    assert(g_sampler.idle_skipped == 1);

    /* Advancing cycle count => recorded. */
    assert(xspe_prof_sampler_record(&g_sampler, cpu_slot, 0x401000, 0x400500, 2000) == 1);
    assert(xspe_prof_sampler_record(&g_sampler, cpu_slot, 0x401000, 0x400500, 3000) == 1);
    assert(xspe_prof_sampler_record(&g_sampler, cpu_slot, 0x401000, 0x400600, 4000) == 1);
    assert(xspe_prof_sampler_record(&g_sampler, cpu_slot, 0x402000, 0, 5000) == 1);

    /* GPU thread samples with cycles == 0 (bypass cycle filter). */
    assert(xspe_prof_sampler_record(&g_sampler, gpu_slot, 0x501000, 0x500100, 0) == 1);
    assert(xspe_prof_sampler_record(&g_sampler, gpu_slot, 0x501000, 0x500100, 0) == 1);

    assert(g_sampler.total_samples == 7);
    assert(g_sampler.slot_samples[cpu_slot] == 5);
    assert(g_sampler.slot_samples[gpu_slot] == 2);
    assert(g_sampler.unplaced == 0);
    assert(g_sampler.pairs_unplaced == 0);

    fp = tmpfile();
    assert(fp != NULL);
    xspe_prof_sampler_dump(&g_sampler, fp, 10);
    rewind(fp);
    n = fread(dump_buf, 1, sizeof(dump_buf) - 1, fp);
    fclose(fp);
    dump_buf[n] = '\0';

    /* Verify header, thread ordering, bucket sorting, and top caller attribution. */
    assert(strstr(dump_buf, "xspe profile: 7 samples, 2 thread slots used, 1 idle skipped, 0 not placed") != NULL);
    assert(strstr(dump_buf, "0x401000 <- 0x400500 (3)") != NULL);
    assert(strstr(dump_buf, "0x501000 <- 0x500100 (2)") != NULL);

    pos_hot = strstr(dump_buf, "0x401000");
    pos_cold = strstr(dump_buf, "0x402000");
    pos_gpu = strstr(dump_buf, "0x501000");
    assert(pos_hot != NULL && pos_cold != NULL && pos_gpu != NULL);
    assert(pos_hot < pos_cold);
    assert(pos_cold < pos_gpu);

    /* Reset clears all counters while keeping registered slots. */
    xspe_prof_sampler_reset(&g_sampler);
    assert(g_sampler.total_samples == 0);
    assert(g_sampler.idle_skipped == 0);
    assert(g_sampler.unplaced == 0);
    assert(g_sampler.pairs_unplaced == 0);
    assert(g_sampler.slot_samples[cpu_slot] == 0);
    assert(g_sampler.slot_samples[gpu_slot] == 0);
    assert(g_sampler.last_cycles[cpu_slot] == 0);
    assert(g_sampler.slots_used == 2);

    /* After reset, previously idle cycle count 1000 records again. */
    assert(xspe_prof_sampler_record(&g_sampler, cpu_slot, 0x401000, 0, 1000) == 1);
    assert(g_sampler.total_samples == 1);

    printf("OK\n");
    return 0;
}
"""


def find_c_compiler() -> str | None:
    for candidate in ("cc", "gcc", "clang"):
        path = shutil.which(candidate)
        if path:
            return path
    return None


class TestProfSamplerHeader(unittest.TestCase):
    def test_compile_and_run_c11(self) -> None:
        cc = find_c_compiler()
        if cc is None:
            self.skipTest("no C compiler (cc/gcc/clang) found on PATH")

        self.assertTrue((HEADER_DIR / "prof_sampler.h").is_file())
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            src = tmp_path / "test_prof_sampler.c"
            exe = tmp_path / "test_prof_sampler.exe"
            src.write_text(HARNESS_C, encoding="utf-8", newline="\n")

            compile_cmd = [
                cc,
                "-Wall",
                "-Wextra",
                "-Werror",
                "-std=c11",
                f"-I{HEADER_DIR}",
                str(src),
                "-o",
                str(exe),
            ]
            comp = subprocess.run(compile_cmd, capture_output=True, text=True, check=False)
            self.assertEqual(
                comp.returncode,
                0,
                f"compile failed:\ncmd: {compile_cmd}\nstdout: {comp.stdout}\nstderr: {comp.stderr}",
            )

            run = subprocess.run([str(exe)], capture_output=True, text=True, check=False)
            self.assertEqual(
                run.returncode,
                0,
                f"harness failed:\nstdout: {run.stdout}\nstderr: {run.stderr}",
            )
            self.assertIn("OK", run.stdout)


if __name__ == "__main__":
    unittest.main()
