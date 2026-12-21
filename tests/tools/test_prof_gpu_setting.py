#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Standalone C11 unit test for tools/ctil/resolute/common/gpuprof_setting.h."""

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

#include "gpuprof_setting.h"

static void test_effective_gates(void) {
    char say[512];
    const XspeGpuProfCaps vk_ok = {1, 0, 0, "vulkan", "NVIDIA RTX 4090"};
    const XspeGpuProfCaps dx12_ok = {1, 0, 0, "dx12", "AMD RX 7900 XTX"};
    const XspeGpuProfCaps mtl_ok = {1, 0, 0, "metal", "Apple M3 Max"};
    const XspeGpuProfCaps vk_notsc = {0, 0, 0, "vulkan", "Old Mobile GPU"};
    const XspeGpuProfCaps dx12_notsc = {0, 0, 0, "dx12", "WARP"};
    const XspeGpuProfCaps vk_mvk = {1, 1, 0, "vulkan", "Apple M2 (MoltenVK)"};
    const XspeGpuProfCaps sw_caps = {0, 0, 1, "sw", "llvmpipe"};
    const XspeGpuProfCaps sw_with_ts = {1, 0, 1, "sw", "softpipe"};
    const XspeGpuProfCaps null_fields = {0, 0, 0, NULL, NULL};

    /* asked <= 0 or NULL caps -> returns 0 with empty say */
    strcpy(say, "stale");
    assert(xspe_gpuprof_effective(0, "gpu_profile=1", &vk_ok, say, sizeof(say)) == 0);
    assert(say[0] == '\0');

    strcpy(say, "stale");
    assert(xspe_gpuprof_effective(-2, "gpu_profile=-2", &dx12_ok, say, sizeof(say)) == 0);
    assert(say[0] == '\0');

    strcpy(say, "stale");
    assert(xspe_gpuprof_effective(1, "gpu_profile=1", NULL, say, sizeof(say)) == 0);
    assert(say[0] == '\0');

    /* Supported hardware backends preserve asked with empty diagnostic */
    strcpy(say, "stale");
    assert(xspe_gpuprof_effective(1, "gpu_profile=1", &vk_ok, say, sizeof(say)) == 1);
    assert(say[0] == '\0');
    assert(xspe_gpuprof_effective(2, "log=3", &dx12_ok, say, sizeof(say)) == 2);
    assert(say[0] == '\0');
    assert(xspe_gpuprof_effective(1, "gpu_profile=1", &mtl_ok, say, sizeof(say)) == 1);
    assert(say[0] == '\0');

    /* Software backend is gated even if has_timestamps is set */
    assert(xspe_gpuprof_effective(1, "gpu_profile=1", &sw_caps, say, sizeof(say)) == 0);
    assert(strstr(say, "sw:") != NULL);
    assert(strstr(say, "llvmpipe") != NULL);
    assert(strstr(say, "software") != NULL);
    assert(strstr(say, "timestamps") != NULL);

    assert(xspe_gpuprof_effective(1, "log=3", &sw_with_ts, say, sizeof(say)) == 0);
    assert(strstr(say, "softpipe") != NULL);
    assert(strstr(say, "software") != NULL);

    /* Missing graphics queue timestamps */
    assert(xspe_gpuprof_effective(1, "gpu_profile=1", &vk_notsc, say, sizeof(say)) == 0);
    assert(strstr(say, "vulkan:") != NULL);
    assert(strstr(say, "gpu_profile=1") != NULL);
    assert(strstr(say, "Old Mobile GPU") != NULL);
    assert(strstr(say, "graphics queue timestamps") != NULL);

    assert(xspe_gpuprof_effective(1, "log=3", &dx12_notsc, say, sizeof(say)) == 0);
    assert(strstr(say, "dx12:") != NULL);
    assert(strstr(say, "WARP") != NULL);

    /* Portability driver (MoltenVK) warning */
    assert(xspe_gpuprof_effective(1, "gpu_profile=1", &vk_mvk, say, sizeof(say)) == 0);
    assert(strstr(say, "vulkan:") != NULL);
    assert(strstr(say, "portability") != NULL);
    assert(strstr(say, "10x") != NULL);
    assert(strstr(say, "MTL_HUD_ENABLED=1") != NULL);
    assert(strstr(say, "Metal") != NULL);

    /* NULL/zero-length say and NULL string fields are safe */
    assert(xspe_gpuprof_effective(1, NULL, &vk_notsc, NULL, 0) == 0);
    assert(xspe_gpuprof_effective(1, NULL, &vk_mvk, say, 0) == 0);
    assert(xspe_gpuprof_effective(1, NULL, &null_fields, say, sizeof(say)) == 0);
    assert(strstr(say, "gpu:") != NULL);
    assert(strstr(say, "gpu_profile") != NULL);
    assert(strstr(say, "unknown device") != NULL);
}

static void test_parse_setting(void) {
    uint32_t ms = 999U;

    /* Disabled values */
    assert(xspe_gpuprof_parse_setting(NULL, &ms) == 0 && ms == 0U);
    ms = 999U;
    assert(xspe_gpuprof_parse_setting("", &ms) == 0 && ms == 0U);
    ms = 999U;
    assert(xspe_gpuprof_parse_setting("0", &ms) == 0 && ms == 0U);
    ms = 999U;
    assert(xspe_gpuprof_parse_setting("off", &ms) == 0 && ms == 0U);
    ms = 999U;
    assert(xspe_gpuprof_parse_setting("false", &ms) == 0 && ms == 0U);

    /* Enabled defaults */
    ms = 0U;
    assert(xspe_gpuprof_parse_setting("1", &ms) == 1 && ms == 1000U);
    ms = 0U;
    assert(xspe_gpuprof_parse_setting("on", &ms) == 1 && ms == 1000U);
    ms = 0U;
    assert(xspe_gpuprof_parse_setting("true", &ms) == 1 && ms == 1000U);

    /* Explicit seconds and milliseconds */
    ms = 0U;
    assert(xspe_gpuprof_parse_setting("5", &ms) == 1 && ms == 5000U);
    ms = 0U;
    assert(xspe_gpuprof_parse_setting("250ms", &ms) == 1 && ms == 250U);

    /* Invalid / zero / negative / overflow */
    ms = 999U;
    assert(xspe_gpuprof_parse_setting("0ms", &ms) == 0 && ms == 0U);
    ms = 999U;
    assert(xspe_gpuprof_parse_setting("-1", &ms) == 0 && ms == 0U);
    ms = 999U;
    assert(xspe_gpuprof_parse_setting("abc", &ms) == 0 && ms == 0U);
    ms = 999U;
    assert(xspe_gpuprof_parse_setting("5s", &ms) == 0 && ms == 0U);
    ms = 999U;
    assert(xspe_gpuprof_parse_setting("12msx", &ms) == 0 && ms == 0U);
    ms = 999U;
    assert(xspe_gpuprof_parse_setting("5000000", &ms) == 0 && ms == 0U);
    ms = 999U;
    assert(xspe_gpuprof_parse_setting("4294967296ms", &ms) == 0 && ms == 0U);

    /* NULL period_ms pointer safety */
    assert(xspe_gpuprof_parse_setting("250ms", NULL) == 1);
    assert(xspe_gpuprof_parse_setting("off", NULL) == 0);
}

int main(void) {
    test_effective_gates();
    test_parse_setting();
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


class TestGpuProfSetting(unittest.TestCase):
    def test_c11_harness(self) -> None:
        cc = _find_compiler()
        if cc is None:
            self.skipTest("No C compiler (gcc/clang/cc) found on PATH")

        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "test_gpuprof_setting.c"
            exe = Path(tmp) / "test_gpuprof_setting.exe"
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
