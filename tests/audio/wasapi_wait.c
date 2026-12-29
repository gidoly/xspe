/* wasapi_wait.c - unit tests for WASAPI stall/timeout termination (wasapi.c) and
 * non-blocking async pump ring accounting (audstretch.h).
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#define COBJMACROS
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <audioclient.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include "wasapi.h"
#include "audstretch.h"

struct fake_audio_client {
	IAudioClient iface;
	UINT32 pad;
	UINT32 step_drain;
};

static HRESULT STDMETHODCALLTYPE fake_get_padding(IAudioClient *self, UINT32 *out)
{
	struct fake_audio_client *f = (struct fake_audio_client *)self;
	*out = f->pad;
	if (f->step_drain > 0u)
		f->pad = f->pad > f->step_drain ? f->pad - f->step_drain : 0u;
	return S_OK;
}

static IAudioClientVtbl fake_vtbl = {
	.GetCurrentPadding = fake_get_padding,
};

static int test_stalled_immediate(void)
{
	struct fake_audio_client fc = { { &fake_vtbl }, 1920u, 0u };
	struct wasapi_out o;
	uint64_t got;
	memset(&o, 0, sizeof o);
	o.client = &fc.iface;
	o.rate = 48000u;
	o.period = 480u;
	o.buf_frames = 1920u;
	o.written = 1920u;
	o.stalled = 1;
	got = wasapi_wait(&o, 2400u, 200u);
	/* Must return committed (written + dropped) with zero phantom drops beyond committed. */
	if (got != 1920u || o.dropped != 0u || o.played != 1920u) {
		fprintf(stderr, "FAIL stalled_immediate: got=%llu played=%llu dropped=%llu\n",
			(unsigned long long)got, (unsigned long long)o.played, (unsigned long long)o.dropped);
		return 1;
	}
	return 0;
}

static int test_timeout_zero_no_stall(void)
{
	struct fake_audio_client fc = { { &fake_vtbl }, 1920u, 0u };
	struct wasapi_out o;
	uint64_t got;
	memset(&o, 0, sizeof o);
	o.client = &fc.iface;
	o.rate = 48000u;
	o.period = 480u;
	o.buf_frames = 1920u;
	o.written = 1920u;
	got = wasapi_wait(&o, 480u, 0u);
	if (got != 0u || o.stalled != 0 || o.dropped != 0u) {
		fprintf(stderr, "FAIL timeout_zero_no_stall: got=%llu stalled=%d dropped=%llu\n",
			(unsigned long long)got, o.stalled, (unsigned long long)o.dropped);
		return 1;
	}
	return 0;
}

static int test_progress_resets_timeout(void)
{
	/* 12 steps * ~10 ms (~120 ms total) > 45 ms timeout_ms: only succeeds if start resets on progress. */
	struct fake_audio_client fc = { { &fake_vtbl }, 1920u, 40u };
	struct wasapi_out o;
	uint64_t got;
	memset(&o, 0, sizeof o);
	o.client = &fc.iface;
	o.rate = 48000u;
	o.period = 480u;
	o.buf_frames = 1920u;
	o.written = 1920u;
	got = wasapi_wait(&o, 480u, 45u);
	if (o.stalled != 0 || got < 480u || o.dropped != 0u) {
		fprintf(stderr, "FAIL progress_resets_timeout: stalled=%d got=%llu dropped=%llu\n",
			o.stalled, (unsigned long long)got, (unsigned long long)o.dropped);
		return 1;
	}
	return 0;
}

static int test_timeout_marks_stalled(void)
{
	struct fake_audio_client fc = { { &fake_vtbl }, 1920u, 0u };
	struct wasapi_out o;
	uint64_t got;
	memset(&o, 0, sizeof o);
	o.client = &fc.iface;
	o.rate = 48000u;
	o.period = 480u;
	o.buf_frames = 1920u;
	o.written = 1920u;
	got = wasapi_wait(&o, 480u, 25u);
	if (!o.stalled || got != 1920u || o.dropped != 0u || !o.why[0]) {
		fprintf(stderr, "FAIL timeout_marks_stalled: stalled=%d got=%llu dropped=%llu why='%s'\n",
			o.stalled, (unsigned long long)got, (unsigned long long)o.dropped, o.why);
		return 1;
	}
	/* Repeat call on stalled endpoint must return committed without adding phantom drops. */
	got = wasapi_wait(&o, 9600u, 200u);
	if (got != 1920u || o.dropped != 0u) {
		fprintf(stderr, "FAIL stalled_repeat: got=%llu dropped=%llu\n",
			(unsigned long long)got, (unsigned long long)o.dropped);
		return 1;
	}
	return 0;
}

static int test_pump_ring_accounting(void)
{
	static struct aud_stretch st;
	int16_t pcm[480 * 2];
	int16_t out[480 * 2];
	uint64_t comm = 0, av, p;
	uint32_t i;
	memset(pcm, 0, sizeof pcm);
	aud_stretch_init(&st, 48000u, 480u, 1920u);
	/* Push 3 full periods (1440) + 128 extra frames -> 1568 queued, leaving 352 room (< 480). */
	for (i = 0; i < 3; i++) {
		aud_stretch_push(&st, pcm, 480u);
		comm += 480u;
	}
	aud_stretch_push(&st, pcm, 128u);
	comm += 128u;
	/* Whole-period check must reject a 480-frame period when room is only 352 (no mid-period tear). */
	av = aud_stretch_avail(&st);
	if (av != 1568u || av + 480u <= (uint64_t)st.max_buf) {
		fprintf(stderr, "FAIL pump_ring_whole_period: av=%llu max_buf=%u\n",
			(unsigned long long)av, (unsigned)st.max_buf);
		return 1;
	}
	aud_stretch_pull(&st, out, 480u);
	av = aud_stretch_avail(&st);
	p = comm > av ? comm - av : 0u;
	if (av != 1088u || p != 480u) {
		fprintf(stderr, "FAIL pump_ring_pull: av=%llu p=%llu\n",
			(unsigned long long)av, (unsigned long long)p);
		return 1;
	}
	return 0;
}

int main(void)
{
	if (test_stalled_immediate() != 0)
		return 1;
	if (test_timeout_zero_no_stall() != 0)
		return 1;
	if (test_progress_resets_timeout() != 0)
		return 1;
	if (test_timeout_marks_stalled() != 0)
		return 1;
	if (test_pump_ring_accounting() != 0)
		return 1;
	puts("wasapi_wait unit: OK");
	return 0;
}
