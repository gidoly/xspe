/* SPDX-License-Identifier: GPL-3.0-or-later
   Copyright 2026 the xspe contributors */
/* Backend-neutral GPU timestamp wraparound math and 3-way queue gap
   decomposition (port of ScarletNX's gpuprof_time.h / gpuprof_gap.h).
   Works identically for Vulkan, DX12, Metal, and software backends. */
#ifndef XSPE_GPUPROF_GAP_H
#define XSPE_GPUPROF_GAP_H

#include <stdint.h>
#include <stdio.h>

/* Signed tick difference (to - from) handling counter wraparound at valid_bits
   (1..64). Returns 0 when valid_bits == 0; uses full 64-bit mask when
   valid_bits >= 64. */
static inline int64_t xspe_gpuprof_ticks(uint32_t valid_bits,
                                         uint64_t from,
                                         uint64_t to) {
    if (valid_bits == 0) {
        return 0;
    }
    const uint64_t mask =
        valid_bits >= 64 ? ~0ULL : ((1ULL << valid_bits) - 1ULL);
    const uint64_t d = (to - from) & mask;
    return d > (mask >> 1) ? -(int64_t)((from - to) & mask) : (int64_t)d;
}

/* Elapsed nanoseconds from one timestamp to a later one, where one tick is
   period_ns nanoseconds. Returns 0 when to is not after from or when
   period_ns <= 0.0 (avoiding wraparound appearing as the full counter). */
static inline uint64_t xspe_gpuprof_ns(uint32_t valid_bits,
                                       uint64_t from,
                                       uint64_t to,
                                       double period_ns) {
    if (period_ns <= 0.0) {
        return 0;
    }
    const int64_t d = xspe_gpuprof_ticks(valid_bits, from, to);
    return d > 0 ? (uint64_t)((double)d * period_ns) : 0;
}

/* 3-way decomposition of an idle gap on a GPU queue, on the CPU clock:
   - before: GPU starved between last_end and submission (nothing queued)
   - queued: submit-to-GPU-start latency (driver/semaphores/recording thread)
   - fill:   portion of before after recording began, capped at GPU execution
             duration (gpu_end - gpu_begin) */
typedef struct {
    uint64_t before;
    uint64_t queued;
    uint64_t fill;
} XspeGpuProfGap;

/* Decompose the gap before a submission that began recording at cpu0, was
   submitted at cpu, and ran on the GPU from gpu_begin to gpu_end, given the
   previous submission ended at last_end. Returns all zeroes when last_end is
   0 or when gpu_begin <= last_end (no gap / overlap). */
static inline XspeGpuProfGap xspe_gpuprof_gap(uint64_t last_end,
                                              uint64_t cpu0,
                                              uint64_t cpu,
                                              uint64_t gpu_begin,
                                              uint64_t gpu_end) {
    XspeGpuProfGap g = {0, 0, 0};
    if (!last_end || gpu_begin <= last_end) {
        return g;
    }
    const uint64_t cut =
        cpu < last_end ? last_end : (cpu > gpu_begin ? gpu_begin : cpu);
    const uint64_t from = cpu0 > last_end ? cpu0 : last_end;
    g.before = cut - last_end;
    g.queued = gpu_begin - cut;
    g.fill = cut > from ? cut - from : 0;
    if (gpu_end > gpu_begin) {
        const uint64_t dur = gpu_end - gpu_begin;
        if (g.fill > dur) {
            g.fill = dur;
        }
    } else {
        g.fill = 0;
    }
    return g;
}

/* Accumulated GPU queue busy and idle-gap statistics across submissions. */
typedef struct {
    uint64_t submits;
    uint64_t busy_ns;
    uint64_t before_ns;
    uint64_t queued_ns;
    uint64_t fill_ns;
    uint64_t max_gap_ns;
    uint64_t last_end;
    uint64_t window_begin;
    uint64_t window_end;
} XspeGpuProfStats;

static inline void xspe_gpuprof_stats_init(XspeGpuProfStats *s) {
    if (!s) {
        return;
    }
    s->submits = 0;
    s->busy_ns = 0;
    s->before_ns = 0;
    s->queued_ns = 0;
    s->fill_ns = 0;
    s->max_gap_ns = 0;
    s->last_end = 0;
    s->window_begin = 0;
    s->window_end = 0;
}

static inline void xspe_gpuprof_stats_record(XspeGpuProfStats *s,
                                             uint64_t cpu0,
                                             uint64_t cpu_submit,
                                             uint64_t gpu_begin,
                                             uint64_t gpu_end) {
    if (!s) {
        return;
    }
    const XspeGpuProfGap g =
        xspe_gpuprof_gap(s->last_end, cpu0, cpu_submit, gpu_begin, gpu_end);
    const uint64_t gap_ns = g.before + g.queued;

    s->submits++;
    if (gpu_end > gpu_begin) {
        s->busy_ns += gpu_end - gpu_begin;
    }
    s->before_ns += g.before;
    s->queued_ns += g.queued;
    s->fill_ns += g.fill;
    if (gap_ns > s->max_gap_ns) {
        s->max_gap_ns = gap_ns;
    }
    if (s->window_begin == 0 || (gpu_begin != 0 && gpu_begin < s->window_begin)) {
        s->window_begin = gpu_begin;
    }
    if (gpu_end > s->window_end) {
        s->window_end = gpu_end;
    }
    if (gpu_end > s->last_end) {
        s->last_end = gpu_end;
    }
}

static inline void xspe_gpuprof_stats_dump(const XspeGpuProfStats *s,
                                           FILE *out,
                                           const char *backend_name) {
    if (!s || !out) {
        return;
    }
    const char *name =
        (backend_name && backend_name[0]) ? backend_name : "unknown";
    const uint64_t span_ns =
        s->window_end > s->window_begin ? s->window_end - s->window_begin : 0;
    const uint64_t denom_ns =
        span_ns > 0 ? span_ns : (s->busy_ns + s->before_ns + s->queued_ns);
    const double busy_pct =
        denom_ns > 0 ? (100.0 * (double)s->busy_ns / (double)denom_ns) : 0.0;

    fprintf(out,
            "gpuprof[%s]: submits=%llu busy=%.3fms (%.1f%%) "
            "idle[before=%.3fms queued=%.3fms fill=%.3fms] max_gap=%.3fms\n",
            name,
            (unsigned long long)s->submits,
            (double)s->busy_ns / 1e6,
            busy_pct,
            (double)s->before_ns / 1e6,
            (double)s->queued_ns / 1e6,
            (double)s->fill_ns / 1e6,
            (double)s->max_gap_ns / 1e6);
}

#endif /* XSPE_GPUPROF_GAP_H */
