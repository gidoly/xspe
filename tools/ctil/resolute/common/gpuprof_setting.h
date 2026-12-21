/* SPDX-License-Identifier: GPL-3.0-or-later
   Copyright 2026 the xspe contributors */
/* Backend-neutral GPU profiler capability gate and declarative setting parser
   (port of ScarletNX's gpuprof_setting.h).
   Works identically for Vulkan, DX12, Metal, and software backends with zero
   GPU API, OS, or environment-variable dependencies. */
#ifndef XSPE_GPUPROF_SETTING_H
#define XSPE_GPUPROF_SETTING_H

#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

typedef struct {
    int has_timestamps;
    int is_portability;
    int is_software;
    const char *backend;
    const char *device;
} XspeGpuProfCaps;

/* Returns the effective profiler level for the given device capabilities.
   When the requested level cannot run, writes a diagnostic into say (when
   say != NULL && n > 0) and returns 0. When asked <= 0 or caps == NULL,
   clears say and returns 0 silently. Otherwise returns asked with say empty. */
static inline int xspe_gpuprof_effective(int asked,
                                         const char *by,
                                         const XspeGpuProfCaps *caps,
                                         char *say,
                                         size_t n) {
    if (say && n > 0) {
        say[0] = '\0';
    }
    if (asked <= 0 || !caps) {
        return 0;
    }

    const char *backend = (caps->backend && caps->backend[0]) ? caps->backend : "gpu";
    const char *device = (caps->device && caps->device[0]) ? caps->device : "unknown device";
    const char *setting = (by && by[0]) ? by : "gpu_profile";

    if (caps->is_software) {
        if (say && n > 0) {
            snprintf(say, n,
                     "%s: %s asks for GPU pass timing, which runs as 0 on %s: "
                     "software rasterizer has no hardware GPU timestamps",
                     backend, setting, device);
        }
        return 0;
    }
    if (!caps->has_timestamps) {
        if (say && n > 0) {
            snprintf(say, n,
                     "%s: %s asks for GPU pass timing, which runs as 0 on %s: "
                     "device has no graphics queue timestamps",
                     backend, setting, device);
        }
        return 0;
    }
    if (caps->is_portability) {
        if (say && n > 0) {
            snprintf(say, n,
                     "%s: %s asks for GPU pass timing, which runs as 0 on %s, "
                     "a portability driver (VK_KHR_portability_subset): each "
                     "timestamp takes a separate encoder, adding ~10x overhead "
                     "and unreliable timestamps (MoltenVK issues 1585 and "
                     "2378). Use the native Metal backend or MTL_HUD_ENABLED=1 "
                     "instead",
                     backend, setting, device);
        }
        return 0;
    }
    return asked;
}

/* Parses a declarative host GPU profiler setting value (no env reads):
   - NULL, "", "0", "off", "false" -> returns 0 (*period_ms = 0)
   - "1", "on", "true"             -> returns 1 (*period_ms = 1000)
   - positive integer "<N>"        -> returns 1 (*period_ms = N * 1000)
   - positive integer "<N>ms"      -> returns 1 (*period_ms = N)
   - invalid, zero, negative, or overflowing values -> returns 0 (*period_ms = 0) */
static inline int xspe_gpuprof_parse_setting(const char *val,
                                             uint32_t *period_ms) {
    if (period_ms) {
        *period_ms = 0;
    }
    if (!val || val[0] == '\0') {
        return 0;
    }
    if (strcmp(val, "0") == 0 || strcmp(val, "off") == 0 ||
        strcmp(val, "false") == 0) {
        return 0;
    }
    if (strcmp(val, "1") == 0 || strcmp(val, "on") == 0 ||
        strcmp(val, "true") == 0) {
        if (period_ms) {
            *period_ms = 1000U;
        }
        return 1;
    }

    uint64_t num = 0;
    const char *p = val;
    if (*p < '0' || *p > '9') {
        return 0;
    }
    while (*p >= '0' && *p <= '9') {
        const uint64_t digit = (uint64_t)(*p - '0');
        if (num > (UINT32_MAX - digit) / 10ULL) {
            return 0;
        }
        num = num * 10ULL + digit;
        p++;
    }
    if (num == 0) {
        return 0;
    }

    if (p[0] == '\0') {
        if (num > (uint64_t)UINT32_MAX / 1000ULL) {
            return 0;
        }
        if (period_ms) {
            *period_ms = (uint32_t)(num * 1000ULL);
        }
        return 1;
    }
    if (strcmp(p, "ms") == 0) {
        if (period_ms) {
            *period_ms = (uint32_t)num;
        }
        return 1;
    }
    return 0;
}

#endif
