/* prof_sampler.h - console-neutral, GPU-neutral host CPU sampling profiler.
 * SPDX-License-Identifier: GPL-3.0-or-later
 * Copyright 2026 the xspe contributors
 *
 * Fixed-size, header-only C99/C11 sampling profiler ported from ScarletNX's
 * host profiler design (idle-thread cycle filtering, open-addressed PC bucket
 * table, caller-pair attribution, and deterministic profile.txt-style output).
 *
 * Zero global mutable state: callers own an XspeProfSampler instance (static
 * or heap allocated). Core API is fully portable across Windows, Linux, and
 * macOS; on Windows, xspe_prof_sampler_sample_win32_thread() provides live
 * thread sampling via QueryThreadCycleTime/SuspendThread/GetThreadContext.
 */
#ifndef CTIL_PROF_SAMPLER_H
#define CTIL_PROF_SAMPLER_H

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef _WIN32
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#endif

#ifndef XSPE_PROF_THREADS
#define XSPE_PROF_THREADS 256
#endif

#ifndef XSPE_PROF_BUCKETS
#define XSPE_PROF_BUCKETS 16384 /* must be a power of two */
#endif

#ifndef XSPE_PROF_PAIRS
#define XSPE_PROF_PAIRS 4096 /* must be a power of two */
#endif

#ifndef XSPE_PROF_NAME_LEN
#define XSPE_PROF_NAME_LEN 32
#endif

#ifndef XSPE_PROF_MAX_PROBE
#define XSPE_PROF_MAX_PROBE 64
#endif

#define XSPE_PROF_SLOT_SHIFT 52
#define XSPE_PROF_ADDR_MASK  ((UINT64_C(1) << XSPE_PROF_SLOT_SHIFT) - UINT64_C(1))

typedef struct {
    uint64_t key;   /* ((slot + 1) << 52) | (pc & ADDR_MASK); 0 marks a free bucket */
    uint32_t count;
    uint32_t pad;
} XspeProfBucket;

typedef struct {
    uint64_t key;   /* same packed key as XspeProfBucket; 0 marks a free pair */
    uint64_t caller;
    uint32_t count;
    uint32_t pad;
} XspeProfPair;

typedef struct {
    uint64_t total_samples;
    uint64_t idle_skipped;
    uint64_t unplaced;
    uint64_t pairs_unplaced;
    int32_t  slots_used;
    uint32_t pad;
    uint64_t last_cycles[XSPE_PROF_THREADS];
    uint64_t slot_samples[XSPE_PROF_THREADS];
    char     slot_names[XSPE_PROF_THREADS][XSPE_PROF_NAME_LEN];
    XspeProfBucket buckets[XSPE_PROF_BUCKETS];
    XspeProfPair   pairs[XSPE_PROF_PAIRS];
} XspeProfSampler;

static inline uint64_t xspe_prof_make_key(int slot, uint64_t pc) {
    return (pc & XSPE_PROF_ADDR_MASK) | ((uint64_t)(slot + 1) << XSPE_PROF_SLOT_SHIFT);
}

static inline uint32_t xspe_prof_hash_key(uint64_t key) {
    return (uint32_t)(((key >> 4) ^ ((key >> XSPE_PROF_SLOT_SHIFT) * UINT32_C(0x85EBCA6B)))
                      * UINT32_C(0x9E3779B1))
           & (uint32_t)(XSPE_PROF_BUCKETS - 1);
}

static inline uint32_t xspe_prof_hash_pair(uint64_t key, uint64_t caller) {
    return (uint32_t)(((key >> 4) * UINT32_C(0x9E3779B1))
                      ^ ((caller >> 4) * UINT32_C(0x85EBCA6B)))
           & (uint32_t)(XSPE_PROF_PAIRS - 1);
}

static inline void xspe_prof_sampler_init(XspeProfSampler *s) {
    if (!s) return;
    memset(s, 0, sizeof(*s));
}

/* Clears all recorded counters, cycle baselines, buckets, and caller pairs
 * while preserving registered thread slots and their names. */
static inline void xspe_prof_sampler_reset(XspeProfSampler *s) {
    if (!s) return;
    s->total_samples = 0;
    s->idle_skipped = 0;
    s->unplaced = 0;
    s->pairs_unplaced = 0;
    memset(s->last_cycles, 0, sizeof(s->last_cycles));
    memset(s->slot_samples, 0, sizeof(s->slot_samples));
    memset(s->buckets, 0, sizeof(s->buckets));
    memset(s->pairs, 0, sizeof(s->pairs));
}

static inline int xspe_prof_sampler_register_slot(XspeProfSampler *s, const char *name) {
    int slot;
    size_t len;
    if (!s || s->slots_used < 0 || s->slots_used >= XSPE_PROF_THREADS) return -1;
    slot = s->slots_used++;
    s->last_cycles[slot] = 0;
    s->slot_samples[slot] = 0;
    if (!name || !name[0]) {
        name = "?";
    }
    len = strlen(name);
    if (len >= XSPE_PROF_NAME_LEN) len = XSPE_PROF_NAME_LEN - 1;
    memcpy(s->slot_names[slot], name, len);
    s->slot_names[slot][len] = '\0';
    return slot;
}

/* Records a sample for SLOT at PC with optional CALLER (0 to omit).
 * If CYCLES != 0 and equals the thread's previous recorded cycle count, the
 * thread is treated as idle and skipped (returns 0). Returns 1 if recorded. */
static inline int xspe_prof_sampler_record(XspeProfSampler *s,
                                           int slot,
                                           uint64_t pc,
                                           uint64_t caller,
                                           uint64_t cycles) {
    uint64_t key;
    uint32_t i, probe;
    int placed = 0;

    if (!s || slot < 0 || slot >= s->slots_used || slot >= XSPE_PROF_THREADS) return 0;
    if (cycles != 0 && cycles == s->last_cycles[slot]) {
        s->idle_skipped++;
        return 0;
    }
    if (cycles != 0) s->last_cycles[slot] = cycles;

    s->total_samples++;
    s->slot_samples[slot]++;

    key = xspe_prof_make_key(slot, pc);
    i = xspe_prof_hash_key(key);
    for (probe = 0; probe < XSPE_PROF_MAX_PROBE; probe++, i = (i + 1u) & (uint32_t)(XSPE_PROF_BUCKETS - 1)) {
        if (s->buckets[i].key == key || !s->buckets[i].key) {
            s->buckets[i].key = key;
            s->buckets[i].count++;
            placed = 1;
            break;
        }
    }
    if (!placed) s->unplaced++;

    if (caller != 0) {
        int pair_placed = 0;
        i = xspe_prof_hash_pair(key, caller);
        for (probe = 0; probe < XSPE_PROF_MAX_PROBE; probe++, i = (i + 1u) & (uint32_t)(XSPE_PROF_PAIRS - 1)) {
            if ((s->pairs[i].key == key && s->pairs[i].caller == caller) || !s->pairs[i].key) {
                s->pairs[i].key = key;
                s->pairs[i].caller = caller;
                s->pairs[i].count++;
                pair_placed = 1;
                break;
            }
        }
        if (!pair_placed) s->pairs_unplaced++;
    }

    return 1;
}

static inline int xspe_prof_bucket_cmp_desc(const void *a, const void *b) {
    const XspeProfBucket *ba = (const XspeProfBucket *)a;
    const XspeProfBucket *bb = (const XspeProfBucket *)b;
    if (ba->count != bb->count) return ba->count > bb->count ? -1 : 1;
    if (ba->key != bb->key) return ba->key < bb->key ? -1 : 1;
    return 0;
}

static inline uint64_t xspe_prof_top_caller(const XspeProfSampler *s,
                                            uint64_t key,
                                            uint32_t *out_count) {
    uint64_t best_caller = 0;
    uint32_t best_count = 0;
    uint32_t i;
    for (i = 0; i < XSPE_PROF_PAIRS; i++) {
        if (s->pairs[i].key != key) continue;
        if (s->pairs[i].count > best_count
            || (s->pairs[i].count == best_count && s->pairs[i].caller < best_caller)) {
            best_count = s->pairs[i].count;
            best_caller = s->pairs[i].caller;
        }
    }
    if (out_count) *out_count = best_count;
    return best_caller;
}

/* Writes a deterministic profile summary grouped by thread (descending by
 * thread samples, then descending by bucket count; top_n == 0 dumps all). */
static inline void xspe_prof_sampler_dump(const XspeProfSampler *s, FILE *out, uint32_t top_n) {
    int order[XSPE_PROF_THREADS];
    int used, i, j, t;
    XspeProfBucket *buf;

    if (!s || !out) return;
    used = s->slots_used;
    if (used < 0) used = 0;
    if (used > XSPE_PROF_THREADS) used = XSPE_PROF_THREADS;

    fprintf(out,
            "xspe profile: %llu samples, %d thread slots used, %llu idle skipped, %llu not placed\n",
            (unsigned long long)s->total_samples,
            used,
            (unsigned long long)s->idle_skipped,
            (unsigned long long)s->unplaced);

    for (i = 0; i < used; i++) order[i] = i;
    for (i = 1; i < used; i++) {
        int cur = order[i];
        j = i;
        while (j > 0 && s->slot_samples[cur] > s->slot_samples[order[j - 1]]) {
            order[j] = order[j - 1];
            j--;
        }
        order[j] = cur;
    }

    fprintf(out, "threads by samples:");
    for (i = 0; i < used && i < 16 && s->slot_samples[order[i]] > 0; i++) {
        int slot = order[i];
        double pct = s->total_samples
                         ? 100.0 * (double)s->slot_samples[slot] / (double)s->total_samples
                         : 0.0;
        fprintf(out, "%s %s %.1f%%",
                i ? "," : "",
                s->slot_names[slot][0] ? s->slot_names[slot] : "?",
                pct);
    }
    fprintf(out, "\n");

    buf = (XspeProfBucket *)malloc(sizeof(*buf) * (size_t)XSPE_PROF_BUCKETS);
    if (!buf) return;

    for (t = 0; t < used; t++) {
        int slot = order[t];
        uint32_t n = 0, limit, k;
        const char *who;

        if (s->slot_samples[slot] == 0) continue;
        who = s->slot_names[slot][0] ? s->slot_names[slot] : "?";

        for (k = 0; k < XSPE_PROF_BUCKETS; k++) {
            int bslot;
            if (!s->buckets[k].key) continue;
            bslot = (int)(s->buckets[k].key >> XSPE_PROF_SLOT_SHIFT) - 1;
            if (bslot == slot) buf[n++] = s->buckets[k];
        }
        if (n == 0) continue;
        qsort(buf, (size_t)n, sizeof(*buf), xspe_prof_bucket_cmp_desc);

        limit = (top_n == 0 || top_n > n) ? n : top_n;
        for (k = 0; k < limit; k++) {
            uint64_t pc = buf[k].key & XSPE_PROF_ADDR_MASK;
            double pct = s->total_samples
                             ? 100.0 * (double)buf[k].count / (double)s->total_samples
                             : 0.0;
            uint32_t caller_count = 0;
            uint64_t caller = xspe_prof_top_caller(s, buf[k].key, &caller_count);
            if (caller != 0) {
                fprintf(out, "%6.2f%% %8u  %-24s 0x%llx <- 0x%llx (%u)\n",
                        pct,
                        buf[k].count,
                        who,
                        (unsigned long long)pc,
                        (unsigned long long)caller,
                        caller_count);
            } else {
                fprintf(out, "%6.2f%% %8u  %-24s 0x%llx\n",
                        pct,
                        buf[k].count,
                        who,
                        (unsigned long long)pc);
            }
        }
    }

    free(buf);
}

#ifdef _WIN32
/* Samples a live Win32 thread into SLOT. Skips idle threads whose cycle count
 * has not advanced since the previous sample, and performs no allocations or
 * locks while the target thread is suspended. */
static inline int xspe_prof_sampler_sample_win32_thread(XspeProfSampler *s, int slot, HANDLE hThread) {
    ULONG64 cycles = 0;
    CONTEXT ctx;
    uint64_t pc = 0;

    if (!s || !hThread || slot < 0 || slot >= s->slots_used || slot >= XSPE_PROF_THREADS) return 0;
    if (!QueryThreadCycleTime(hThread, &cycles)) return 0;
    if (cycles != 0 && cycles == s->last_cycles[slot]) {
        s->idle_skipped++;
        return 0;
    }
    if (SuspendThread(hThread) == (DWORD)-1) return 0;
    memset(&ctx, 0, sizeof(ctx));
    ctx.ContextFlags = CONTEXT_CONTROL;
    if (GetThreadContext(hThread, &ctx)) {
#if defined(_M_ARM64) || defined(__aarch64__)
        pc = (uint64_t)ctx.Pc;
#elif defined(_M_IX86) || defined(__i386__)
        pc = (uint64_t)ctx.Eip;
#else
        pc = (uint64_t)ctx.Rip;
#endif
    }
    ResumeThread(hThread);
    if (pc == 0) return 0;
    return xspe_prof_sampler_record(s, slot, pc, 0, (uint64_t)cycles);
}
#endif /* _WIN32 */

#endif /* CTIL_PROF_SAMPLER_H */
