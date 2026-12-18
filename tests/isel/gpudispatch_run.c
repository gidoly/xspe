/* gpudispatch_run.c - runnable Vulkan end-to-end test for ctil_gpu_for + lower.c GRVKERN kernels.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#if !defined(__FreeBSD__) && !defined(_POSIX_C_SOURCE)
#define _POSIX_C_SOURCE 200809L
#endif
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "gpudisp.h"

void kit_trap(const char *what, const char *where)
{
	fprintf(stderr, "ctil trap: %s (%s)\n", what, where);
	exit(2);
}

static void (*g_pre_cpu_fallback_fn)(void) = NULL;
static uint8_t g_mid_expect_u8 = 0;
static uint16_t g_mid_expect_u16 = 0;
static uint64_t g_mid_expect_fb = 0;
static uint64_t g_mid_expect_gpu_disp = 0;
static int g_mid_pre_check_ok = 0;

void ctil_engine_par_for(void (*fn)(void *, uint32_t), void *ctx, uint32_t n)
{
	uint32_t i;
	if (g_pre_cpu_fallback_fn) {
		void (*cb)(void) = g_pre_cpu_fallback_fn;
		g_pre_cpu_fallback_fn = NULL;
		cb();
	}
	for (i = 0; i < n; i++)
		fn(ctx, i);
}

#include "kernels.c"

void kit_host_par_for(ctil_par_fn fn, void *ctx, uint32_t n)
{
	ctil_engine_par_for(fn, ctx, n);
}

static uint32_t ref_u32(uint32_t i)
{
	uint32_t x = i + 1u;
	uint32_t r;
	for (r = 0; r < 64u; r++)
		x = x * UINT32_C(2654435761) + r;
	return x;
}

static void ref_wide(uint32_t i, uint8_t in8, uint8_t *out8, uint16_t *out16)
{
	uint32_t x = i + (uint32_t)in8 + 1u;
	uint32_t r;
	for (r = 0; r < 64u; r++)
		x = x * UINT32_C(2654435761) + r;
	*out8 = (uint8_t)(x & 0xFFu);
	*out16 = (uint16_t)((x >> 8) & 0xFFFFu);
}

static uint32_t ref_ro(uint32_t i, uint32_t tbl_val)
{
	uint32_t x = tbl_val;
	uint32_t r;
	for (r = 0; r < 32u; r++)
		x = x * UINT32_C(2654435761) + r + i;
	return x;
}

static void noop_fn(void *ctx, uint32_t i)
{
	(void)ctx;
	(void)i;
}

static void verify_midbatch_pre_cpu(void)
{
	struct ctil_gpu_stats st;
	uint32_t i;
	ctil_gpu_get_stats(&st);
	if (st.cpu_fallbacks != g_mid_expect_fb || st.gpu_dispatches != g_mid_expect_gpu_disp)
		return;
	for (i = 0; i < 100000u; i++) {
		if (kit_get_u8_out(i) != g_mid_expect_u8 || kit_get_u16_out(i) != g_mid_expect_u16 ||
		    kit_get_u32(i) != ref_u32(i))
			return;
	}
	g_mid_pre_check_ok = 1;
}

static int is_real_gpu_backend(const char *b)
{
	return b && (strcmp(b, "vk") == 0 || strcmp(b, "amdgpu") == 0 || strcmp(b, "d3dkmt_nv") == 0);
}

static int has_viable_vk_compute(void)
{
	struct ctil_gpu_slot slots[CTIL_GPU_SLOTS_MAX];
	struct ctil_gpu_probe probes[CTIL_GPU_SLOTS_MAX];
	uint32_t ns = ctil_gpu_discover(slots, CTIL_GPU_SLOTS_MAX);
	uint32_t np, i, j;
	if (ns == 0)
		return 0;
	np = ctil_gpu_probe(UINT32_MAX, probes, CTIL_GPU_SLOTS_MAX);
	for (i = 0; i < np; i++) {
		if (!probes[i].ok || probes[i].op_fs == 0)
			continue;
		for (j = 0; j < ns; j++) {
			if (slots[j].index == probes[i].index && !slots[j].shadowed && slots[j].compute_queues > 0)
				return 1;
		}
	}
	return 0;
}

static int mock_launch(void *handle, const struct ctil_gpu_launch_req *req)
{
	(void)handle;
	(void)req;
	return 1;
}

static const struct ctil_gpu_backend_ops g_mock_backend = {
	"test-mock",
	NULL,
	mock_launch,
	NULL,
	NULL,
	NULL
};

int main(void)
{
	struct ctil_gpu_stats st;
	uint32_t i;

	if (!ctil_gpu_find_backend("vk") || !ctil_gpu_register_backend(&g_mock_backend) ||
	    ctil_gpu_find_backend("test-mock") != &g_mock_backend) {
		fprintf(stderr, "FAIL: backend registry check failed\n");
		return 1;
	}

	if (!has_viable_vk_compute()) {
		printf("SKIP: no Vulkan compute device\n");
		return 0;
	}

	/* (a) Small n = 16: stays on CPU (gpu_dispatches == 0: below the cascade's GPU count, or a priced skip of the
	 * dispatcher), exact CPU parity */
	kit_fill_u32(100000u, UINT32_C(0x11223344));
	ctil_gpu_reset_stats();
	kit_run_u32(16u);
	ctil_gpu_get_stats(&st);
	if (st.gpu_dispatches != 0 || st.cpu_fallbacks != 0 || st.last_backend != NULL) {
		fprintf(stderr, "FAIL(a): expected the CPU on n=16, got gpu=%llu fb=%llu skips=%llu\n",
		        (unsigned long long)st.gpu_dispatches, (unsigned long long)st.cpu_fallbacks,
		        (unsigned long long)st.cpu_priced_skips);
		return 1;
	}
	for (i = 0; i < 16u; i++) {
		uint32_t got = kit_get_u32(i), want = ref_u32(i);
		if (got != want) {
			fprintf(stderr, "FAIL(a): mismatch at %u: got 0x%08x want 0x%08x\n", i, got, want);
			return 1;
		}
	}
	if (kit_get_u32(16u) != UINT32_C(0x11223344)) {
		fprintf(stderr, "FAIL(a): out-of-range write at 16: 0x%08x\n", kit_get_u32(16u));
		return 1;
	}

	/* (b) Large n = 100000: runs on GPU with exec_counter == groups_x and word-for-word parity */
	kit_fill_u32(100000u, 0u);
	ctil_gpu_reset_stats();
	kit_run_u32(100000u);
	ctil_gpu_get_stats(&st);
	if (st.gpu_dispatches == 0 || st.cpu_fallbacks != 0 || st.last_groups_x == 0 ||
	    st.last_exec_counter != st.last_groups_x || !is_real_gpu_backend(st.last_backend)) {
		fprintf(stderr, "FAIL(b): gpu=%llu fb=%llu groups=%u exec=%u backend=%s\n",
		        (unsigned long long)st.gpu_dispatches,
		        (unsigned long long)st.cpu_fallbacks, st.last_groups_x, st.last_exec_counter,
		        st.last_backend ? st.last_backend : "(null)");
		return 1;
	}
	for (i = 0; i < 100000u; i++) {
		uint32_t got = kit_get_u32(i), want = ref_u32(i);
		if (got != want) {
			fprintf(stderr, "FAIL(b): parity mismatch at %u: got 0x%08x want 0x%08x\n", i, got, want);
			return 1;
		}
	}

	/* (c) Widened writable u8/u16 array loop + read-only packed u8 input: GPU dispatch + parity */
	for (i = 0; i < 100000u; i++)
		kit_set_u8_in(i, (uint8_t)((i * 7u + 3u) & 0xFFu));
	kit_fill_wide(100000u, 0u, 0u);
	ctil_gpu_reset_stats();
	kit_run_wide(100000u);
	ctil_gpu_get_stats(&st);
	if (st.gpu_dispatches == 0 || st.cpu_fallbacks != 0 || st.last_exec_counter != st.last_groups_x ||
	    !is_real_gpu_backend(st.last_backend)) {
		fprintf(stderr, "FAIL(c): gpu=%llu fb=%llu groups=%u exec=%u backend=%s\n",
		        (unsigned long long)st.gpu_dispatches, (unsigned long long)st.cpu_fallbacks,
		        st.last_groups_x, st.last_exec_counter,
		        st.last_backend ? st.last_backend : "(null)");
		return 1;
	}
	for (i = 0; i < 100000u; i++) {
		uint8_t w8 = 0, g8 = kit_get_u8_out(i);
		uint16_t w16 = 0, g16 = kit_get_u16_out(i);
		ref_wide(i, (uint8_t)((i * 7u + 3u) & 0xFFu), &w8, &w16);
		if (g8 != w8 || g16 != w16) {
			fprintf(stderr, "FAIL(c): mismatch at %u: u8=(%u vs %u) u16=(%u vs %u)\n",
			        i, g8, w8, g16, w16);
			return 1;
		}
	}

	/* (d) Forced launch failure: prefill 0xA5A5A5A5, cpu_fallbacks == 1, zero partial writes, parity */
	kit_fill_u32(100000u, UINT32_C(0xA5A5A5A5));
	ctil_gpu_reset_stats();
	ctil_gpu_force_fail(1);
	kit_run_u32(100000u);
	ctil_gpu_force_fail(0);
	ctil_gpu_get_stats(&st);
	if (st.cpu_fallbacks != 1u || st.gpu_dispatches != 0 || st.last_backend != NULL) {
		fprintf(stderr, "FAIL(d): expected cpu_fallbacks=1 gpu=0, got fb=%llu gpu=%llu\n",
		        (unsigned long long)st.cpu_fallbacks, (unsigned long long)st.gpu_dispatches);
		return 1;
	}
	for (i = 0; i < 100000u; i++) {
		uint32_t got = kit_get_u32(i), want = ref_u32(i);
		if (got != want) {
			fprintf(stderr, "FAIL(d): fallback parity mismatch at %u: got 0x%08x want 0x%08x\n", i, got, want);
			return 1;
		}
	}
	{
		static const uint32_t dummy_spv[1] = {0x07230203u};
		uint32_t *guard = (uint32_t *)malloc(100000u * sizeof(uint32_t));
		struct ctil_gpu_buf_desc bd;
		struct ctil_gpu_kernel_blob kb;
		struct ctil_gpu_kernel_desc kd;
		if (!guard)
			return 1;
		for (i = 0; i < 100000u; i++)
			guard[i] = UINT32_C(0xA5A5A5A5);
		memset(&bd, 0, sizeof bd);
		bd.host_ptr = guard;
		bd.len = 100000u;
		bd.elem_bytes = 4u;
		bd.flags = CTIL_GPU_BUF_WRITE;
		memset(&kb, 0, sizeof kb);
		kb.backend = "vk";
		kb.code = dummy_spv;
		kb.code_bytes = (uint32_t)sizeof dummy_spv;
		kb.ban_opsrem_ok = 1u;
		memset(&kd, 0, sizeof kd);
		kd.bufs = &bd;
		kd.nbufs = 1u;
		kd.ops_per_item = 256u;
		kd.has_exec_counter = 1u;
		kd.ban_opsrem_ok = 1u;
		kd.blobs = &kb;
		kd.nblobs = 1u;
		ctil_gpu_force_fail(1);
		ctil_gpu_for(noop_fn, NULL, 100000u, &kd, 0, 0, 0);
		ctil_gpu_force_fail(0);
		ctil_gpu_get_stats(&st);
		if (st.cpu_fallbacks != 2u) {
			free(guard);
			fprintf(stderr, "FAIL(d2): expected cpu_fallbacks=2, got %llu\n",
			        (unsigned long long)st.cpu_fallbacks);
			return 1;
		}
		for (i = 0; i < 100000u; i++) {
			if (guard[i] != UINT32_C(0xA5A5A5A5)) {
				uint32_t got = guard[i];
				free(guard);
				fprintf(stderr, "FAIL(d2): partial write at %u: 0x%08x\n", i, got);
				return 1;
			}
		}
		free(guard);
	}

	/* (e) Ineligible f64 loop runs on CPU without error */
	{
		double f64_out = kit_run_f64();
		if (fabs(f64_out - 2.25) > 1e-12) {
			fprintf(stderr, "FAIL(e): f64 loop returned %g want 2.25\n", f64_out);
			return 1;
		}
	}

	/* (f) Mid-batch forced CPU fallback (both post-launch/pre-commit and pre-launch):
	 *     seed non-zero values, run step 1 on GPU, force fallback on step 2, and prove host
	 *     arrays are unchanged before CPU runs + parity + counters. */
	kit_fill_u32(100000u, UINT32_C(0xCAFEBABE));
	for (i = 0; i < 100000u; i++)
		kit_set_u8_in(i, (uint8_t)((i * 13u + 5u) & 0xFFu));
	kit_fill_wide(100000u, 0x5Au, 0xBEEFu);
	ctil_gpu_reset_stats();
	kit_run_u32(100000u);
	ctil_gpu_get_stats(&st);
	if (st.gpu_dispatches != 1u || st.cpu_fallbacks != 0 || !is_real_gpu_backend(st.last_backend)) {
		fprintf(stderr, "FAIL(f1): step 1 expected gpu=1 fb=0, got gpu=%llu fb=%llu\n",
		        (unsigned long long)st.gpu_dispatches, (unsigned long long)st.cpu_fallbacks);
		return 1;
	}

	g_mid_expect_u8 = 0x5Au;
	g_mid_expect_u16 = 0xBEEFu;
	g_mid_expect_fb = 1u;
	g_mid_expect_gpu_disp = 1u;
	g_mid_pre_check_ok = 0;
	g_pre_cpu_fallback_fn = verify_midbatch_pre_cpu;
	ctil_gpu_force_fail(2);
	kit_run_wide(100000u);
	ctil_gpu_force_fail(0);
	g_pre_cpu_fallback_fn = NULL;
	ctil_gpu_get_stats(&st);
	if (!g_mid_pre_check_ok || st.cpu_fallbacks != 1u || st.gpu_dispatches != 1u) {
		fprintf(stderr, "FAIL(f2): post-launch mid-batch fallback pre_ok=%d fb=%llu gpu=%llu\n",
		        g_mid_pre_check_ok, (unsigned long long)st.cpu_fallbacks,
		        (unsigned long long)st.gpu_dispatches);
		return 1;
	}
	for (i = 0; i < 100000u; i++) {
		uint8_t w8 = 0, g8 = kit_get_u8_out(i);
		uint16_t w16 = 0, g16 = kit_get_u16_out(i);
		ref_wide(i, (uint8_t)((i * 13u + 5u) & 0xFFu), &w8, &w16);
		if (g8 != w8 || g16 != w16 || kit_get_u32(i) != ref_u32(i)) {
			fprintf(stderr, "FAIL(f2): parity mismatch at %u: u8=(%u vs %u) u16=(%u vs %u)\n",
			        i, g8, w8, g16, w16);
			return 1;
		}
	}

	for (i = 0; i < 100000u; i++)
		kit_set_u8_in(i, (uint8_t)((i * 17u + 9u) & 0xFFu));
	kit_fill_wide(100000u, 0xA5u, 0x5A5Au);
	g_mid_expect_u8 = 0xA5u;
	g_mid_expect_u16 = 0x5A5Au;
	g_mid_expect_fb = 2u;
	g_mid_expect_gpu_disp = 1u;
	g_mid_pre_check_ok = 0;
	g_pre_cpu_fallback_fn = verify_midbatch_pre_cpu;
	ctil_gpu_force_fail(1);
	kit_run_wide(100000u);
	ctil_gpu_force_fail(0);
	g_pre_cpu_fallback_fn = NULL;
	ctil_gpu_get_stats(&st);
	if (!g_mid_pre_check_ok || st.cpu_fallbacks != 2u || st.gpu_dispatches != 1u) {
		fprintf(stderr, "FAIL(f3): pre-launch mid-batch fallback pre_ok=%d fb=%llu gpu=%llu\n",
		        g_mid_pre_check_ok, (unsigned long long)st.cpu_fallbacks,
		        (unsigned long long)st.gpu_dispatches);
		return 1;
	}
	for (i = 0; i < 100000u; i++) {
		uint8_t w8 = 0, g8 = kit_get_u8_out(i);
		uint16_t w16 = 0, g16 = kit_get_u16_out(i);
		ref_wide(i, (uint8_t)((i * 17u + 9u) & 0xFFu), &w8, &w16);
		if (g8 != w8 || g16 != w16 || kit_get_u32(i) != ref_u32(i)) {
			fprintf(stderr, "FAIL(f3): parity mismatch at %u: u8=(%u vs %u) u16=(%u vs %u)\n",
			        i, g8, w8, g16, w16);
			return 1;
		}
	}

	/* (g) Calibrated gl/gp/cal_lat_fs passed to ctil_gpu_for are honored (not ignored):
	 *     even when the runtime ALU probe would prefer GPU for 100000 items, an expensive calibrated
	 *     per-kernel price (gp > cp, or cal_lat_fs >= n * cp) skips GPU via cpu_priced_skips. */
	{
		struct ctil_gpu_stats gst;
		static const uint32_t dummy_spv[1] = {0x07230203u};
		struct ctil_gpu_kernel_blob kb;
		struct ctil_gpu_kernel_desc kd;
		memset(&kb, 0, sizeof kb);
		kb.backend = "vk";
		kb.code = dummy_spv;
		kb.code_bytes = (uint32_t)sizeof dummy_spv;
		kb.ban_opsrem_ok = 1u;
		memset(&kd, 0, sizeof kd);
		kd.ops_per_item = 256u;
		kd.has_exec_counter = 1u;
		kd.ban_opsrem_ok = 1u;
		kd.blobs = &kb;
		kd.nblobs = 1u;

		ctil_gpu_reset_stats();
		/* gp = 200 ns/item > cp = 100 ns/item -> must skip GPU by price */
		ctil_gpu_for(noop_fn, NULL, 100000u, &kd, UINT64_C(1000000), UINT64_C(200000000), UINT64_C(100000000));
		ctil_gpu_get_stats(&gst);
		if (gst.gpu_dispatches != 0 || gst.cpu_fallbacks != 0 || gst.cpu_priced_skips != 1u) {
			fprintf(stderr, "FAIL(g1): calibrated gp>cp expected priced skip, got gpu=%llu fb=%llu skips=%llu\n",
			        (unsigned long long)gst.gpu_dispatches, (unsigned long long)gst.cpu_fallbacks,
			        (unsigned long long)gst.cpu_priced_skips);
			return 1;
		}

		/* cal_lat_fs = 50 ms >= n * cp (10 ms) -> must skip GPU by calibrated lane floor */
		kd.cal_lat_fs = UINT64_C(50000000000000);
		ctil_gpu_reset_stats();
		ctil_gpu_for(noop_fn, NULL, 100000u, &kd, UINT64_C(1000000), UINT64_C(1000), UINT64_C(100000000));
		ctil_gpu_get_stats(&gst);
		if (gst.gpu_dispatches != 0 || gst.cpu_fallbacks != 0 || gst.cpu_priced_skips != 1u) {
			fprintf(stderr, "FAIL(g2): calibrated cal_lat_fs expected priced skip, got gpu=%llu fb=%llu skips=%llu\n",
			        (unsigned long long)gst.gpu_dispatches, (unsigned long long)gst.cpu_fallbacks,
			        (unsigned long long)gst.cpu_priced_skips);
			return 1;
		}
	}

	/* (h) Active-slice transfer (CTIL_GPU_BUF_SLICE_N): run_u32(50000) on GPU over a 100000-element
	 *     array must compute [0..49999] identically and leave [50000..99999] untouched. */
	{
		struct ctil_gpu_stats hst;
		kit_fill_u32(100000u, UINT32_C(0xDEADBEEF));
		ctil_gpu_reset_stats();
		ctil_gpu_force_gpu(1);
		kit_run_u32(50000u);
		ctil_gpu_force_gpu(0);
		ctil_gpu_get_stats(&hst);
		if (hst.gpu_dispatches != 1u || hst.cpu_fallbacks != 0) {
			fprintf(stderr, "FAIL(h): expected gpu=1 fb=0, got gpu=%llu fb=%llu\n",
			        (unsigned long long)hst.gpu_dispatches, (unsigned long long)hst.cpu_fallbacks);
			return 1;
		}
		for (i = 0; i < 50000u; i++) {
			uint32_t got = kit_get_u32(i), want = ref_u32(i);
			if (got != want) {
				fprintf(stderr, "FAIL(h): mismatch at %u: got 0x%08x want 0x%08x\n", i, got, want);
				return 1;
			}
		}
		for (i = 50000u; i < 100000u; i++) {
			if (kit_get_u32(i) != UINT32_C(0xDEADBEEF)) {
				fprintf(stderr, "FAIL(h): out-of-slice write at %u: 0x%08x\n", i, kit_get_u32(i));
				return 1;
			}
		}
	}

	/* (i) Runtime dynamic passplan selection (ctil_passplan_pick) & runtime calibration cache
	 *     (ctil_gpu_load_cal): verifies serial -> workers -> GPU progression and runtime
	 *     per-kernel calibration rerouting a slow kernel back to CPU workers. */
	{
		static const uint32_t dummy_spv2[5] = {0x07230203u, 0x00010000u, 0u, 1u, 0u};
		struct ctil_gpu_kernel_blob kb;
		struct ctil_gpu_kernel_desc kd;
		uint64_t kkey = ctil_gpu_kernel_key(dummy_spv2, 5u);
		const char *cal_path = "gpudispatch_rt_cal.tmp";
		FILE *cf;
		int p_small, p_wrk, p_gpu, p_slow;

		memset(&kb, 0, sizeof kb);
		kb.backend = "vk";
		kb.code = dummy_spv2;
		kb.code_bytes = (uint32_t)sizeof dummy_spv2;
		kb.ban_opsrem_ok = 1u;
		memset(&kd, 0, sizeof kd);
		kd.ops_per_item = 1000u;
		kd.has_exec_counter = 1u;
		kd.ban_opsrem_ok = 1u;
		kd.blobs = &kb;
		kd.nblobs = 1u;

		/* Write a fast-GPU runtime calibration file (cpu=200000 fs/cy, slot 0 fast GPU) */
		cf = fopen(cal_path, "w");
		if (!cf) {
			fprintf(stderr, "FAIL(i): cannot create %s\n", cal_path);
			return 1;
		}
		fprintf(cf, "cpu 200000\nwg 64\nstep 20000000000\n");
		fprintf(cf, "slot 0 60000000000 500 5000000 10000 1 64 16 15 0 0 0 0 : synth fast gpu\n");
		fclose(cf);
		if (!ctil_gpu_load_cal(cal_path)) {
			remove(cal_path);
			fprintf(stderr, "FAIL(i): ctil_gpu_load_cal failed\n");
			return 1;
		}

		/* Small n=2: CPU 1-thread (2 * 500k mc = 1M mc) < workers (50M + 2 * 100k) < GPU launch */
		p_small = ctil_passplan_pick(2u, &kd, UINT64_C(500000), UINT64_C(50000000), UINT64_C(100000), 1u);
		/* Medium n=200: CPU workers (50M + 20M = 70M mc = 14 us) < CPU 1-thread (100M mc) < GPU launch (60 us) */
		p_wrk = ctil_passplan_pick(200u, &kd, UINT64_C(500000), UINT64_C(50000000), UINT64_C(100000), 1u);
		/* Large n=20000: GPU (60 us + 10 ms = 10.06 ms) < CPU workers (400 ms) */
		p_gpu = ctil_passplan_pick(20000u, &kd, UINT64_C(500000), UINT64_C(50000000), UINT64_C(100000), 1u);
		if (p_small != CTIL_PLAN_SERIAL || p_wrk != CTIL_PLAN_WORKERS || p_gpu != CTIL_PLAN_GPU) {
			remove(cal_path);
			fprintf(stderr, "FAIL(i1): expected serial=0/workers=1/gpu=2, got %d/%d/%d\n", p_small, p_wrk, p_gpu);
			return 1;
		}

		/* Now supply a runtime per-kernel calibration showing this kernel is slow/divergent on slot 0 */
		cf = fopen(cal_path, "w");
		if (!cf) {
			remove(cal_path);
			return 1;
		}
		fprintf(cf, "cpu 200000\nwg 64\nstep 20000000000\n");
		fprintf(cf, "slot 0 60000000000 500 5000000 10000 1 64 16 15 0 0 0 0 : synth fast gpu\n");
		fprintf(cf, "kernel 0 %016llx 500000000000000 50000000000 20000 : slow divergent kernel\n",
		        (unsigned long long)kkey);
		fclose(cf);
		if (!ctil_gpu_load_cal(cal_path)) {
			remove(cal_path);
			fprintf(stderr, "FAIL(i2): ctil_gpu_load_cal reload failed\n");
			return 1;
		}
		p_slow = ctil_passplan_pick(20000u, &kd, UINT64_C(500000), UINT64_C(50000000), UINT64_C(100000), 1u);
		remove(cal_path);
		if (p_slow != CTIL_PLAN_WORKERS) {
			fprintf(stderr, "FAIL(i2): slow kernel calibration expected workers=1, got %d\n", p_slow);
			return 1;
		}
	}

	/* (j) Epoch-resident read-only GPU pool + mutation negative test + honest passplan transfer pricing:
	 *     1) Cold run uploads the 1 MiB read-only table once (ro_resident_uploads=1, ro_resident_hits=0).
	 *     2) Warm run hits VRAM-resident cache (ro_resident_uploads=1, ro_resident_hits=1, xfer < 64 KiB).
	 *     3) Mutating an entry via kit_set_ro_tbl bumps the compiler-emitted epoch counter, triggering an
	 *        immediate re-upload (ro_resident_uploads=2) and bit-exact updated output!
	 *     4) ctil_passplan_pick honestly charges 0 transfer bytes for a resident pool and full upload when dirty. */
	{
		struct ctil_gpu_stats jst;
		uint32_t n_ro = 24576u;
		uint32_t mut_i = 123u;
		uint32_t mut_idx = (mut_i * 17u) & 262143u;
		uint32_t mut_val = UINT32_C(0x13579BDF);

		for (i = 0; i < 262144u; i++)
			kit_set_ro_tbl(i, i * 3u + 7u);

		ctil_gpu_reset_stats();
		ctil_gpu_force_gpu(1);
		kit_run_ro(n_ro);
		ctil_gpu_force_gpu(0);
		ctil_gpu_get_stats(&jst);
		if (jst.gpu_dispatches != 1u || jst.ro_resident_uploads != 1u || jst.ro_resident_hits != 0u ||
		    jst.last_xfer_bytes < (UINT64_C(1) << 20)) {
			fprintf(stderr,
			        "FAIL(j1): cold ro run got disp=%llu up=%llu hits=%llu xfer=%llu\n",
			        (unsigned long long)jst.gpu_dispatches, (unsigned long long)jst.ro_resident_uploads,
			        (unsigned long long)jst.ro_resident_hits, (unsigned long long)jst.last_xfer_bytes);
			return 1;
		}
		for (i = 0; i < n_ro; i++) {
			uint32_t idx = (i * 17u) & 262143u;
			uint32_t want = ref_ro(i, idx * 3u + 7u), got = kit_get_ro_out(i);
			if (got != want) {
				fprintf(stderr, "FAIL(j1): parity mismatch at %u: got 0x%08x want 0x%08x\n", i, got, want);
				return 1;
			}
		}

		/* Warm run: no mutation -> must hit resident VRAM pool with 0 bytes transferred for the 1 MiB table */
		ctil_gpu_force_gpu(1);
		kit_run_ro(n_ro);
		ctil_gpu_force_gpu(0);
		ctil_gpu_get_stats(&jst);
		if (jst.gpu_dispatches != 2u || jst.ro_resident_uploads != 1u || jst.ro_resident_hits != 1u ||
		    jst.last_xfer_bytes >= UINT64_C(262144)) {
			fprintf(stderr,
			        "FAIL(j2): warm ro run expected hit & xfer<256KiB, got disp=%llu up=%llu hits=%llu xfer=%llu\n",
			        (unsigned long long)jst.gpu_dispatches, (unsigned long long)jst.ro_resident_uploads,
			        (unsigned long long)jst.ro_resident_hits, (unsigned long long)jst.last_xfer_bytes);
			return 1;
		}
		for (i = 0; i < n_ro; i++) {
			uint32_t idx = (i * 17u) & 262143u;
			uint32_t want = ref_ro(i, idx * 3u + 7u), got = kit_get_ro_out(i);
			if (got != want) {
				fprintf(stderr, "FAIL(j2): warm parity mismatch at %u: got 0x%08x want 0x%08x\n", i, got, want);
				return 1;
			}
		}

		/* Negative/mutation test: mutate one entry -> compiler-emitted epoch bumps -> immediate re-upload! */
		kit_set_ro_tbl(mut_idx, mut_val);
		ctil_gpu_force_gpu(1);
		kit_run_ro(n_ro);
		ctil_gpu_force_gpu(0);
		ctil_gpu_get_stats(&jst);
		if (jst.gpu_dispatches != 3u || jst.ro_resident_uploads != 2u || jst.ro_resident_hits != 1u ||
		    jst.last_xfer_bytes < (UINT64_C(1) << 20)) {
			fprintf(stderr,
			        "FAIL(j3): mutated ro run expected re-upload, got disp=%llu up=%llu hits=%llu xfer=%llu\n",
			        (unsigned long long)jst.gpu_dispatches, (unsigned long long)jst.ro_resident_uploads,
			        (unsigned long long)jst.ro_resident_hits, (unsigned long long)jst.last_xfer_bytes);
			return 1;
		}
		for (i = 0; i < n_ro; i++) {
			uint32_t idx = (i * 17u) & 262143u;
			uint32_t tv = (idx == mut_idx) ? mut_val : (idx * 3u + 7u);
			uint32_t want = ref_ro(i, tv), got = kit_get_ro_out(i);
			if (got != want) {
				fprintf(stderr, "FAIL(j3): mutated parity mismatch at %u: got 0x%08x want 0x%08x\n", i, got, want);
				return 1;
			}
		}

		/* Honest transfer pricing in ctil_passplan_pick: 1 MiB resident pool costs 0 bytes on warm slot */
		{
			static const uint32_t dummy_spv3[5] = {0x07230203u, 0x00010000u, 0u, 2u, 0u};
			struct ctil_gpu_kernel_blob kb;
			struct ctil_gpu_kernel_desc kd;
			struct ctil_gpu_buf_desc bd;
			const char *cal_path = "gpudispatch_ro_cal.tmp";
			FILE *cf;
			uint64_t fake_ep = 1u;
			int p_cold, p_warm;

			memset(&kb, 0, sizeof kb);
			kb.backend = "vk";
			kb.code = dummy_spv3;
			kb.code_bytes = (uint32_t)sizeof dummy_spv3;
			kb.ban_opsrem_ok = 1u;

			/* Point bd at *gd-ro-tbl* (already resident on jst.last_slot with its real epoch!) */
			memset(&bd, 0, sizeof bd);
			bd.host_ptr = (void *)g_core__Sgd_ro_tblS;
			bd.len = 262144u;
			bd.elem_bytes = 4u;
			bd.flags = CTIL_GPU_BUF_READ;
			bd.epoch_ptr = &ctil_ep_g_core__Sgd_ro_tblS;

			memset(&kd, 0, sizeof kd);
			kd.bufs = &bd;
			kd.nbufs = 1u;
			kd.ops_per_item = 200u;
			kd.has_exec_counter = 1u;
			kd.ban_opsrem_ok = 1u;
			kd.blobs = &kb;
			kd.nblobs = 1u;

			/* Calibration: slot = jst.last_slot, 1000 MB/s link -> 1 MiB upload = 1.05 ms;
			 * CPU workers for n=512: 50M + 512 * 500k = 306M mc = 61 us * 10 = 610 us (< 1.05 ms, > 60 us GPU launch!) */
			cf = fopen(cal_path, "w");
			if (!cf)
				return 1;
			fprintf(cf, "cpu 200000\nwg 64\nstep 20000000000\n");
			fprintf(cf, "slot %u 60000000000 500 5000000 1000 1 64 16 15 0 0 0 0 : synth 1GB/s gpu\n",
			        jst.last_slot);
			fclose(cf);
			if (!ctil_gpu_load_cal(cal_path)) {
				remove(cal_path);
				return 1;
			}
			remove(cal_path);

			/* Warm (resident on jst.last_slot): 0-byte upload -> GPU (~60 us + ~50 us = 110 us) beats CPU workers */
			p_warm = ctil_passplan_pick(512u, &kd, UINT64_C(2000000), UINT64_C(50000000), UINT64_C(500000), 1u);
			/* Cold/dirty (different epoch pointer): 1 MiB upload (~1.05 ms) -> CPU workers beats GPU! */
			bd.epoch_ptr = &fake_ep;
			p_cold = ctil_passplan_pick(512u, &kd, UINT64_C(2000000), UINT64_C(50000000), UINT64_C(500000), 1u);
			if (p_warm != CTIL_PLAN_GPU || p_cold != CTIL_PLAN_WORKERS) {
				fprintf(stderr, "FAIL(j4): expected warm=GPU(2) cold=WORKERS(1), got warm=%d cold=%d\n",
				        p_warm, p_cold);
				return 1;
			}
		}
	}

	/* (k) Multi-silicon backend verification: explicitly execute both Vulkan ("vk") and raw RDNA2
	 *     ("amdgpu", zero Mesa/libdrm/Vulkan/ROCm) when present, verifying bit-exact parity vs CPU
	 *     plus epoch-resident read-only pool hit & mutation re-upload on raw AMDGPU silicon! */
	{
		struct ctil_gpu_slot slots[CTIL_GPU_SLOTS_MAX];
		uint32_t ns = ctil_gpu_discover(slots, CTIL_GPU_SLOTS_MAX);
		uint32_t vk_slot = UINT32_MAX, amd_slot = UINT32_MAX, si;
		for (si = 0; si < ns; si++) {
			if (slots[si].backend && strcmp(slots[si].backend, "vk") == 0 && !slots[si].shadowed &&
			    vk_slot == UINT32_MAX)
				vk_slot = slots[si].index;
			if (slots[si].backend && strcmp(slots[si].backend, "amdgpu") == 0 && !slots[si].shadowed &&
			    amd_slot == UINT32_MAX)
				amd_slot = slots[si].index;
		}
		if (vk_slot != UINT32_MAX) {
			struct ctil_gpu_stats kst;
			kit_fill_u32(100000u, UINT32_C(0x11223344));
			ctil_gpu_reset_stats();
			ctil_gpu_force_slot(vk_slot);
			ctil_gpu_force_gpu(1);
			kit_run_u32(100000u);
			ctil_gpu_force_gpu(0);
			ctil_gpu_force_slot(UINT32_MAX);
			ctil_gpu_get_stats(&kst);
			if (kst.gpu_dispatches != 1u || !kst.last_backend || strcmp(kst.last_backend, "vk") != 0) {
				fprintf(stderr, "FAIL(k-vk): expected vk dispatch, got disp=%llu backend=%s\n",
				        (unsigned long long)kst.gpu_dispatches,
				        kst.last_backend ? kst.last_backend : "(null)");
				return 1;
			}
			for (i = 0; i < 100000u; i++) {
				if (kit_get_u32(i) != ref_u32(i)) {
					fprintf(stderr, "FAIL(k-vk): parity mismatch at %u\n", i);
					return 1;
				}
			}
		}
		if (amd_slot != UINT32_MAX) {
			struct ctil_gpu_stats ast;
			uint32_t n_ro = 24576u, mut_i = 77u;
			uint32_t mut_idx = (mut_i * 17u) & 262143u;
			uint32_t mut_val = UINT32_C(0xCAFE1234);

			/* 1. Compute parity on raw RDNA2 AMDGPU (u32 + wide u8/u16) */
			kit_fill_u32(100000u, UINT32_C(0x55667788));
			for (i = 0; i < 100000u; i++)
				kit_set_u8_in(i, (uint8_t)((i * 19u + 3u) & 0xFFu));
			kit_fill_wide(100000u, 0u, 0u);
			ctil_gpu_reset_stats();
			ctil_gpu_force_slot(amd_slot);
			ctil_gpu_force_gpu(1);
			kit_run_u32(100000u);
			kit_run_wide(100000u);
			ctil_gpu_force_gpu(0);
			ctil_gpu_force_slot(UINT32_MAX);
			ctil_gpu_get_stats(&ast);
			if (ast.gpu_dispatches != 2u || ast.cpu_fallbacks != 0 || !ast.last_backend ||
			    strcmp(ast.last_backend, "amdgpu") != 0) {
				fprintf(stderr, "FAIL(k-amd1): expected 2 amdgpu dispatches, got disp=%llu fb=%llu backend=%s\n",
				        (unsigned long long)ast.gpu_dispatches, (unsigned long long)ast.cpu_fallbacks,
				        ast.last_backend ? ast.last_backend : "(null)");
				return 1;
			}
			for (i = 0; i < 100000u; i++) {
				uint8_t w8 = 0;
				uint16_t w16 = 0;
				ref_wide(i, (uint8_t)((i * 19u + 3u) & 0xFFu), &w8, &w16);
				if (kit_get_u32(i) != ref_u32(i) || kit_get_u8_out(i) != w8 || kit_get_u16_out(i) != w16) {
					fprintf(stderr, "FAIL(k-amd1): parity mismatch at %u\n", i);
					return 1;
				}
			}

			/* 2. Epoch-resident read-only pool + mutation test directly on raw RDNA2 AMDGPU */
			for (i = 0; i < 262144u; i++)
				kit_set_ro_tbl(i, i * 5u + 11u);
			ctil_gpu_reset_stats();
			ctil_gpu_force_slot(amd_slot);
			ctil_gpu_force_gpu(1);
			kit_run_ro(n_ro);
			kit_run_ro(n_ro);
			ctil_gpu_get_stats(&ast);
			if (ast.gpu_dispatches != 2u || ast.ro_resident_uploads != 1u || ast.ro_resident_hits != 1u ||
			    ast.last_xfer_bytes >= UINT64_C(262144)) {
				ctil_gpu_force_gpu(0);
				ctil_gpu_force_slot(UINT32_MAX);
				fprintf(stderr, "FAIL(k-amd2): warm hit on amdgpu failed: disp=%llu up=%llu hits=%llu xfer=%llu\n",
				        (unsigned long long)ast.gpu_dispatches, (unsigned long long)ast.ro_resident_uploads,
				        (unsigned long long)ast.ro_resident_hits, (unsigned long long)ast.last_xfer_bytes);
				return 1;
			}
			kit_set_ro_tbl(mut_idx, mut_val);
			kit_run_ro(n_ro);
			ctil_gpu_force_gpu(0);
			ctil_gpu_force_slot(UINT32_MAX);
			ctil_gpu_get_stats(&ast);
			if (ast.gpu_dispatches != 3u || ast.ro_resident_uploads != 2u) {
				fprintf(stderr, "FAIL(k-amd3): mutation re-upload on amdgpu failed: disp=%llu up=%llu\n",
				        (unsigned long long)ast.gpu_dispatches, (unsigned long long)ast.ro_resident_uploads);
				return 1;
			}
			for (i = 0; i < n_ro; i++) {
				uint32_t idx = (i * 17u) & 262143u;
				uint32_t tv = (idx == mut_idx) ? mut_val : (idx * 5u + 11u);
				if (kit_get_ro_out(i) != ref_ro(i, tv)) {
					fprintf(stderr, "FAIL(k-amd3): mutated parity mismatch at %u\n", i);
					return 1;
				}
			}
			printf("PASS: raw RDNA2 (amdgpu) silicon backend verified on slot %u\n", amd_slot);
		}
	}

	/* (l) Raw Windows NVIDIA D3DKMT (d3dkmt_nv) SM89 compute backend alongside Vulkan */
	{
		struct ctil_gpu_slot nv_slots[CTIL_GPU_SLOTS_MAX];
		uint32_t n_slots = ctil_gpu_discover(nv_slots, CTIL_GPU_SLOTS_MAX);
		uint32_t si, nv_slot = UINT32_MAX;
		for (si = 0; si < n_slots; si++) {
			if (nv_slots[si].backend && strcmp(nv_slots[si].backend, "d3dkmt_nv") == 0 &&
			    !nv_slots[si].shadowed && nv_slots[si].compute_queues > 0) {
				nv_slot = nv_slots[si].index;
				break;
			}
		}
		if (nv_slot != UINT32_MAX) {
			/* sm89grv test kernel (GPRs=16, 40 insns = 160 dwords):
			 * gid = group_id.x * 64 + local_id.x;
			 * if (gid < p0) b0[gid] = ((b0[p1 + gid] ^ p3) + p4) ^ b0[p2 + (gid & 255)]. */
			static const uint32_t nv_sm89_test[] = {
				UINT32_C(0x534D3839), 16u, UINT32_C(0x00067A02), UINT32_C(0x00000000),
				UINT32_C(0x00000F00), UINT32_C(0x000E1E00), UINT32_C(0x00077A02), UINT32_C(0x00000100),
				UINT32_C(0x00000F00), UINT32_C(0x000E1E00), UINT32_C(0x00087919), UINT32_C(0x00000000),
				UINT32_C(0x00002100), UINT32_C(0x000E1E00), UINT32_C(0x00097919), UINT32_C(0x00000000),
				UINT32_C(0x00002500), UINT32_C(0x000E1E00), UINT32_C(0x000A7A02), UINT32_C(0x00001000),
				UINT32_C(0x00000F00), UINT32_C(0x000E1E00), UINT32_C(0x000B7A02), UINT32_C(0x00001100),
				UINT32_C(0x00000F00), UINT32_C(0x000E1E00), UINT32_C(0x000C7A02), UINT32_C(0x00001200),
				UINT32_C(0x00000F00), UINT32_C(0x000E1E00), UINT32_C(0x000D7A02), UINT32_C(0x00001300),
				UINT32_C(0x00000F00), UINT32_C(0x000E1E00), UINT32_C(0x000E7A02), UINT32_C(0x00001400),
				UINT32_C(0x00000F00), UINT32_C(0x000E1E00), UINT32_C(0x00047802), UINT32_C(0x00000006),
				UINT32_C(0x00000F00), UINT32_C(0x000FCC00), UINT32_C(0x090F7219), UINT32_C(0x00000004),
				UINT32_C(0x000004FF), UINT32_C(0x001FCC00), UINT32_C(0x0F097210), UINT32_C(0x00000008),
				UINT32_C(0x07FFE0FF), UINT32_C(0x000FCC00), UINT32_C(0x0900720C), UINT32_C(0x0000000A),
				UINT32_C(0x03F21070), UINT32_C(0x000FD000), UINT32_C(0x00007945), UINT32_C(0x00000180),
				UINT32_C(0x03800000), UINT32_C(0x000FCC00), UINT32_C(0x00007947), UINT32_C(0x00000170),
				UINT32_C(0x04800000), UINT32_C(0x000FDE00), UINT32_C(0x0B087210), UINT32_C(0x00000009),
				UINT32_C(0x07FFE0FF), UINT32_C(0x000FCC00), UINT32_C(0x00047802), UINT32_C(0x00000002),
				UINT32_C(0x00000F00), UINT32_C(0x000FCC00), UINT32_C(0x080A7219), UINT32_C(0x00000004),
				UINT32_C(0x000004FF), UINT32_C(0x000FCC00), UINT32_C(0x06007210), UINT32_C(0x0000000A),
				UINT32_C(0x07F1E0FF), UINT32_C(0x000FC800), UINT32_C(0x07017210), UINT32_C(0x000000FF),
				UINT32_C(0x07FE04FF), UINT32_C(0x000FCC00), UINT32_C(0x00087981), UINT32_C(0x0000003F),
				UINT32_C(0x0C1F4900), UINT32_C(0x000E1E00), UINT32_C(0x00047802), UINT32_C(0x000000FF),
				UINT32_C(0x00000F00), UINT32_C(0x000FCC00), UINT32_C(0x090A7212), UINT32_C(0x00000004),
				UINT32_C(0x078EC0FF), UINT32_C(0x000FCC00), UINT32_C(0x0C0B7210), UINT32_C(0x0000000A),
				UINT32_C(0x07FFE0FF), UINT32_C(0x000FCC00), UINT32_C(0x00047802), UINT32_C(0x00000002),
				UINT32_C(0x00000F00), UINT32_C(0x000FCC00), UINT32_C(0x0B0A7219), UINT32_C(0x00000004),
				UINT32_C(0x000004FF), UINT32_C(0x000FCC00), UINT32_C(0x06007210), UINT32_C(0x0000000A),
				UINT32_C(0x07F1E0FF), UINT32_C(0x000FC800), UINT32_C(0x07017210), UINT32_C(0x000000FF),
				UINT32_C(0x07FE04FF), UINT32_C(0x000FCC00), UINT32_C(0x000B7981), UINT32_C(0x0000003F),
				UINT32_C(0x0C1F4900), UINT32_C(0x000E1E00), UINT32_C(0x080A7212), UINT32_C(0x0000000D),
				UINT32_C(0x078E3CFF), UINT32_C(0x001FCC00), UINT32_C(0x0A087210), UINT32_C(0x0000000E),
				UINT32_C(0x07FFE0FF), UINT32_C(0x000FCC00), UINT32_C(0x080A7212), UINT32_C(0x0000000B),
				UINT32_C(0x078E3CFF), UINT32_C(0x000FCC00), UINT32_C(0x00047802), UINT32_C(0x00000002),
				UINT32_C(0x00000F00), UINT32_C(0x000FCC00), UINT32_C(0x09087219), UINT32_C(0x00000004),
				UINT32_C(0x000004FF), UINT32_C(0x000FCC00), UINT32_C(0x06007210), UINT32_C(0x00000008),
				UINT32_C(0x07F1E0FF), UINT32_C(0x000FC800), UINT32_C(0x07017210), UINT32_C(0x000000FF),
				UINT32_C(0x07FE04FF), UINT32_C(0x000FCC00), UINT32_C(0x00007986), UINT32_C(0x0000000A),
				UINT32_C(0x0C11493F), UINT32_C(0x0001DE00), UINT32_C(0x00007947), UINT32_C(0x00000000),
				UINT32_C(0x03800000), UINT32_C(0x000FCC00), UINT32_C(0x00007941), UINT32_C(0x00000000),
				UINT32_C(0x03800000), UINT32_C(0x000FDE00), UINT32_C(0x0000794D), UINT32_C(0x00000000),
				UINT32_C(0x03800000), UINT32_C(0x000FDE00)
			};
			struct ctil_gpu_probe np;
			const struct ctil_gpu_backend_ops *nv_ops;
			struct ctil_gpu_kernel_blob nv_blob;
			struct ctil_gpu_ro_upload nv_ro;
			struct ctil_gpu_launch_req req;
			uint32_t u0[5];
			uint32_t tbl[256];
			const uint32_t n_items = 16384u;
			uint32_t *buf_words;
			void *h = NULL;

			memset(&np, 0, sizeof np);
			if (ctil_gpu_probe(nv_slot, &np, 1u) != 1u || !np.ok || np.index != nv_slot ||
			    np.wg_size == 0 || np.launch_fs == 0 || np.op_fs == 0) {
				fprintf(stderr, "FAIL(l-probe): d3dkmt_nv probe failed on slot %u\n", nv_slot);
				return 1;
			}
			nv_ops = ctil_gpu_find_backend("d3dkmt_nv");
			if (!nv_ops) {
				fprintf(stderr, "FAIL(l-ops): d3dkmt_nv backend ops not registered\n");
				return 1;
			}
			buf_words = (uint32_t *)calloc((size_t)(n_items * 2u + 256u), sizeof(uint32_t));
			if (!buf_words) {
				fprintf(stderr, "FAIL(l-alloc): calloc failed\n");
				return 1;
			}
			for (i = 0; i < n_items; i++)
				buf_words[n_items + i] = i * UINT32_C(2654435761) + UINT32_C(0x13579BDF);
			for (i = 0; i < 256u; i++)
				tbl[i] = i * UINT32_C(0x01010101) ^ UINT32_C(0xA5A55A5A);

			memset(&nv_blob, 0, sizeof nv_blob);
			nv_blob.backend = "d3dkmt_nv";
			nv_blob.code = nv_sm89_test;
			nv_blob.code_bytes = (uint32_t)sizeof nv_sm89_test;
			nv_blob.ban_opsrem_ok = 1u;
			nv_blob.max_u0_params = 16u;

			/* 1. Cold dispatch + RO upload (>128 KiB total SSBO) + partial readback */
			u0[0] = n_items;
			u0[1] = n_items;
			u0[2] = n_items * 2u;
			u0[3] = UINT32_C(0x12345678);
			u0[4] = UINT32_C(0x00001001);
			memset(&nv_ro, 0, sizeof nv_ro);
			nv_ro.host_ptr = tbl;
			nv_ro.eff_len = 256u;
			nv_ro.elem_bytes = 4u;
			nv_ro.vram_word_off = n_items * 2u;
			nv_ro.word_count = 256u;
			nv_ro.epoch = 1u;

			memset(&req, 0, sizeof req);
			req.slot_index = nv_slot;
			req.blob = &nv_blob;
			req.wg_size = 64u;
			req.u0_words = u0;
			req.u0_word_count = 5u;
			req.buf_words = buf_words;
			req.buf_word_count = n_items * 2u;
			req.readback_word_count = n_items;
			req.ssbo_min_words = n_items * 2u + 256u;
			req.ro_uploads = &nv_ro;
			req.nro_uploads = 1u;
			req.groups_x = n_items / 64u;
			req.groups_y = 1u;
			req.groups_z = 1u;

			if (!nv_ops->upload(&h, &req) || !nv_ops->launch(h, &req) || !nv_ops->readback(h, &req)) {
				nv_ops->finish(h);
				free(buf_words);
				fprintf(stderr, "FAIL(l-run1): d3dkmt_nv cold dispatch failed\n");
				return 1;
			}
			nv_ops->finish(h);
			h = NULL;
			for (i = 0; i < n_items; i++) {
				uint32_t exp = ((buf_words[n_items + i] ^ u0[3]) + u0[4]) ^ tbl[i & 255u];
				if (buf_words[i] != exp) {
					fprintf(stderr, "FAIL(l-run1): mismatch at %u (got 0x%08X exp 0x%08X)\n",
					        i, buf_words[i], exp);
					free(buf_words);
					return 1;
				}
			}

			/* 2. Warm RO hit: change scalars, poison host buf_words at RO offset, omit ro_uploads */
			u0[3] = UINT32_C(0x9E3779B9);
			u0[4] = UINT32_C(0x00000042);
			for (i = 0; i < n_items; i++)
				buf_words[i] = UINT32_C(0xDEADBEEF);
			for (i = 0; i < 256u; i++)
				buf_words[n_items * 2u + i] = UINT32_C(0xBAD0BEEF);
			req.ro_uploads = NULL;
			req.nro_uploads = 0u;
			if (!nv_ops->upload(&h, &req) || !nv_ops->launch(h, &req) || !nv_ops->readback(h, &req)) {
				nv_ops->finish(h);
				free(buf_words);
				fprintf(stderr, "FAIL(l-run2): d3dkmt_nv warm RO dispatch failed\n");
				return 1;
			}
			nv_ops->finish(h);
			h = NULL;
			for (i = 0; i < n_items; i++) {
				uint32_t exp = ((buf_words[n_items + i] ^ u0[3]) + u0[4]) ^ tbl[i & 255u];
				if (buf_words[i] != exp) {
					free(buf_words);
					fprintf(stderr, "FAIL(l-run2): warm RO mismatch at %u\n", i);
					return 1;
				}
			}
			if (buf_words[n_items * 2u] != UINT32_C(0xBAD0BEEF)) {
				free(buf_words);
				fprintf(stderr, "FAIL(l-run2): partial readback overwrote beyond readback_word_count\n");
				return 1;
			}

			/* 3. RO mutation: update tbl[77] and re-upload */
			tbl[77u] = UINT32_C(0xCAFE1234);
			nv_ro.epoch = 2u;
			req.ro_uploads = &nv_ro;
			req.nro_uploads = 1u;
			if (!nv_ops->upload(&h, &req) || !nv_ops->launch(h, &req) || !nv_ops->readback(h, &req)) {
				nv_ops->finish(h);
				free(buf_words);
				fprintf(stderr, "FAIL(l-run3): d3dkmt_nv mutated RO dispatch failed\n");
				return 1;
			}
			nv_ops->finish(h);
			for (i = 0; i < n_items; i++) {
				uint32_t exp = ((buf_words[n_items + i] ^ u0[3]) + u0[4]) ^ tbl[i & 255u];
				if (buf_words[i] != exp) {
					free(buf_words);
					fprintf(stderr, "FAIL(l-run3): mutated RO mismatch at %u\n", i);
					return 1;
				}
			}
			free(buf_words);
			printf("PASS: raw NVIDIA (d3dkmt_nv) silicon backend verified on slot %u\n", nv_slot);
		}
	}

	printf("PASS: gpudispatch_run (a)-(k) verified on %s slot %u\n",
	       st.last_backend ? st.last_backend : "unknown", st.last_slot);
	return 0;
}
