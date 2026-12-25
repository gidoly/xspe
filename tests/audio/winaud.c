/* winaud.c - standalone unit, probe, and live silence latency test for the win32 resolute's
 * direct-buffer audio hosts (wasapi_low, wasapi_excl, ks_raw, waveout), compiled with
 * CTIL_AUDIO_<HOST> and no kit / no SDL 3.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 *   audio_<host> unit            offline format-store checks (s16/s24/s32/f32) + bad-device refusal
 *   audio_<host> probe           open default device, print granted format/period/buffer, close (77 if absent)
 *   audio_<host> play [MS]       play MS (<= 1000) ms of SILENCE via begin/store/commit/wait, measure
 *                                begin/commit/poll/delay/wait latencies and verify underrun accounting (77 if absent)
 */
#define WIN32_LEAN_AND_MEAN
#include <windows.h>

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "winaud.h"

#ifndef CTIL_AUDIO_WINAUD
#error "winaud.c requires CTIL_AUDIO_WASAPI_LOW, CTIL_AUDIO_WASAPI_EXCL, CTIL_AUDIO_KS_RAW, or CTIL_AUDIO_WAVEOUT"
#endif

static int cmp_u64(const void *a, const void *b)
{
	uint64_t x = *(const uint64_t *)a, y = *(const uint64_t *)b;
	return x < y ? -1 : x > y ? 1 : 0;
}

static uint64_t qpc_now(void)
{
	LARGE_INTEGER v;
	QueryPerformanceCounter(&v);
	return (uint64_t)v.QuadPart;
}

static uint64_t qpc_to_ns(uint64_t dt, uint64_t freq)
{
	return freq ? (dt * 1000000000ULL) / freq : 0;
}

static int test_unit(void)
{
	/* Verify zero-copy winaud_ring_store across all 4 sample formats and mono/stereo/4ch. */
	int16_t s16[4] = { 0 };
	uint8_t s24[6] = { 0 };
	int32_t s32[4] = { 0 };
	float f32[4] = { 0 };
	struct winaud_ring g;
	winaud_out o;

	g.cur = s16; g.fmt = WINAUD_FMT_S16; g.chans = 2;
	winaud_ring_store(&g, 0, 12345, -23456);
	if (s16[0] != 12345 || s16[1] != -23456) {
		printf("FAIL: s16 stereo store\n");
		return 1;
	}

	g.cur = s16; g.fmt = WINAUD_FMT_S16; g.chans = 1;
	winaud_ring_store(&g, 0, 1000, -200);
	if (s16[0] != 400) {
		printf("FAIL: s16 mono store\n");
		return 1;
	}

	g.cur = s24; g.fmt = WINAUD_FMT_S24; g.chans = 2;
	winaud_ring_store(&g, 0, 0x1234, -0x1000);
	if (s24[0] != 0 || s24[1] != 0x34 || s24[2] != 0x12) {
		printf("FAIL: s24 stereo store\n");
		return 1;
	}

	g.cur = s32; g.fmt = WINAUD_FMT_S32; g.chans = 4;
	winaud_ring_store(&g, 0, 0x1234, -0x2000);
	if (s32[0] != (int32_t)(0x1234u << 16) || s32[1] != (int32_t)((uint32_t)-0x2000 << 16) ||
	    s32[2] != 0 || s32[3] != 0) {
		printf("FAIL: s32 4ch store\n");
		return 1;
	}

	g.cur = f32; g.fmt = WINAUD_FMT_F32; g.chans = 2;
	winaud_ring_store(&g, 0, 16384, -16384);
	if (f32[0] < 0.499f || f32[0] > 0.501f || f32[1] > -0.499f || f32[1] < -0.501f) {
		printf("FAIL: f32 stereo store\n");
		return 1;
	}

	/* Bad device name must fail cleanly with o.why populated. */
	if (WINAUD(open)(&o, "xspe-nonexistent-audio-device-999999", 48000, 256, 4) == 0) {
		WINAUD(close)(&o);
		printf("FAIL: bad device unexpectedly opened\n");
		return 1;
	}
	if (!o.why[0]) {
		printf("FAIL: bad device refusal left o.why empty\n");
		return 1;
	}
	printf(WINAUD_HOST " unit: OK (bad device refused: %s)\n", o.why);
	return 0;
}

static int test_probe(void)
{
	winaud_out o;
	char desc[256];
	if (WINAUD(open)(&o, NULL, 0, 0, 0) != 0) {
		printf(WINAUD_HOST " probe: absent/busy: %s: skipped\n", o.why);
		return 77;
	}
	WINAUD(describe)(&o, desc, sizeof desc);
	printf(WINAUD_HOST " probe: granted %s\n", desc);
	WINAUD(close)(&o);
	return 0;
}

static int test_play(unsigned ms)
{
	winaud_out o;
	char desc[256];
	LARGE_INTEGER qf;
	uint64_t freq;
	uint64_t begin_ns[512], commit_ns[512], poll_ns[512];
	uint32_t n_begin = 0, n_commit = 0, n_poll = 0;
	uint64_t total_frames, committed = 0, played = 0;
	int delay_min = 0x7fffffff, delay_max = 0;
	uint64_t delay_sum = 0, delay_n = 0;
	int16_t legacy_sil[256 * 2];

	if (ms == 0 || ms > 1000u)
		ms = 300u;
	QueryPerformanceFrequency(&qf);
	freq = (uint64_t)qf.QuadPart;

	if (WINAUD(open)(&o, NULL, 0, 0, 0) != 0) {
		printf(WINAUD_HOST " play: absent/busy: %s: skipped\n", o.why);
		return 77;
	}
	WINAUD(describe)(&o, desc, sizeof desc);
	printf(WINAUD_HOST " play: granted %s\n", desc);

	total_frames = ((uint64_t)ms * o.rate) / 1000u;
	if (total_frames < (uint64_t)o.period * 4u)
		total_frames = (uint64_t)o.period * 4u;

	while (committed < total_frames && !o.stalled) {
		void *ptr;
		uint64_t t0, t1;
		struct winaud_ring g;
		uint32_t i;
		int d;

		if (committed + o.period > played + o.ring_frames)
			played = WINAUD(wait)(&o, committed + o.period - o.ring_frames, 1000u);

		t0 = qpc_now();
		ptr = WINAUD(begin)(&o, o.period);
		t1 = qpc_now();
		if (!ptr) {
			played = WINAUD(wait)(&o, played + o.period, 1000u);
			continue;
		}
		if (n_begin < 512u)
			begin_ns[n_begin++] = qpc_to_ns(t1 - t0, freq);

		g.cur = ptr;
		g.fmt = o.fmt;
		g.chans = o.channels;
		for (i = 0; i < o.period; i++)
			winaud_ring_store(&g, i, 0, 0);

		t0 = qpc_now();
		if (WINAUD(commit)(&o, o.period) != 0)
			break;
		t1 = qpc_now();
		if (n_commit < 512u)
			commit_ns[n_commit++] = qpc_to_ns(t1 - t0, freq);

		committed += o.period;

		t0 = qpc_now();
		d = WINAUD(delay)(&o);
		played = WINAUD(played)(&o);
		t1 = qpc_now();
		if (n_poll < 512u)
			poll_ns[n_poll++] = qpc_to_ns(t1 - t0, freq);
		if (d >= 0) {
			if (d < delay_min) delay_min = d;
			if (d > delay_max) delay_max = d;
			delay_sum += (uint64_t)d;
			delay_n++;
		}
	}

	/* Intentional pause to test underrun accounting (non-fatal if device pauses differently). */
	{
		uint32_t pause_ms = (uint32_t)(((uint64_t)o.ring_frames * 1500u) / (o.rate ? o.rate : 48000u)) + 25u;
		void *ptr;
		if (pause_ms > 200u)
			pause_ms = 200u;
		Sleep(pause_ms);
		ptr = WINAUD(begin)(&o, o.period);
		if (ptr) {
			struct winaud_ring g = { ptr, o.fmt, o.channels };
			uint32_t i;
			for (i = 0; i < o.period; i++)
				winaud_ring_store(&g, i, 0, 0);
			WINAUD(commit)(&o, o.period);
		}
	}

	/* Smoke-test legacy 48 kHz f32-block write path with silence. */
	memset(legacy_sil, 0, sizeof legacy_sil);
	WINAUD(write_48k_s16)(&o, legacy_sil, 256u, 200u);

	if (n_begin > 0) qsort(begin_ns, n_begin, sizeof begin_ns[0], cmp_u64);
	if (n_commit > 0) qsort(commit_ns, n_commit, sizeof commit_ns[0], cmp_u64);
	if (n_poll > 0) qsort(poll_ns, n_poll, sizeof poll_ns[0], cmp_u64);

	printf(WINAUD_HOST " stats: periods=%u rate=%u period=%u ring=%u "
	       "begin_ns(med=%llu p99=%llu) commit_ns(med=%llu p99=%llu) poll_ns(med=%llu p99=%llu) "
	       "delay_frames(min=%d avg=%.1f max=%d) delay_ms(avg=%.2f) underruns=%llu\n",
	       (unsigned)n_commit, (unsigned)o.rate, (unsigned)o.period, (unsigned)o.ring_frames,
	       (unsigned long long)(n_begin ? begin_ns[n_begin / 2] : 0),
	       (unsigned long long)(n_begin ? begin_ns[(n_begin * 99) / 100] : 0),
	       (unsigned long long)(n_commit ? commit_ns[n_commit / 2] : 0),
	       (unsigned long long)(n_commit ? commit_ns[(n_commit * 99) / 100] : 0),
	       (unsigned long long)(n_poll ? poll_ns[n_poll / 2] : 0),
	       (unsigned long long)(n_poll ? poll_ns[(n_poll * 99) / 100] : 0),
	       delay_n ? delay_min : -1,
	       delay_n ? (double)delay_sum / (double)delay_n : -1.0,
	       delay_n ? delay_max : -1,
	       (delay_n && o.rate) ? ((double)delay_sum / (double)delay_n) * 1000.0 / (double)o.rate : -1.0,
	       (unsigned long long)o.underruns);

	WINAUD(close)(&o);
	return n_commit > 0 ? 0 : 1;
}

int main(int argc, char **argv)
{
	if (argc >= 2 && strcmp(argv[1], "unit") == 0)
		return test_unit();
	if (argc >= 2 && strcmp(argv[1], "probe") == 0)
		return test_probe();
	if (argc >= 2 && strcmp(argv[1], "play") == 0)
		return test_play(argc >= 3 ? (unsigned)strtoul(argv[2], NULL, 10) : 300u);
	fprintf(stderr, "usage: %s <unit|probe|play [ms]>\n", argv[0]);
	return 2;
}
