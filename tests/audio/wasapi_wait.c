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
	const IAudioClientVtbl *lpVtbl;
	UINT32 pad;
};

static HRESULT STDMETHODCALLTYPE fake_get_padding(IAudioClient *self, UINT32 *out)
{
	struct fake_audio_client *f = (struct fake_audio_client *)self;
	*out = f->pad;
	return S_OK;
}

static const IAudioClientVtbl fake_vtbl = {
	.GetCurrentPadding = fake_get_padding,
};

static int test_stalled_immediate(void)
{
	struct fake_audio_client fc = { &fake_vtbl, 1920u };
	struct wasapi_out o;
	uint64_t got;
	memset(&o, 0, sizeof o);
	o.client = &fc;
	o.rate = 48000u;
	o.period = 480u;
	o.buf_frames = 1920u;
	o.written = 1920u;
	o.stalled = 1;
	got = wasapi_wait(&o, 2400u, 200u);
	if (got < 2400u || o.dropped < 480u) {
		fprintf(stderr, "FAIL stalled_immediate: got=%llu dropped=%llu\n",
			(unsigned long long)got, (unsigned long long)o.dropped);
		return 1;
	}
	return 0;
}

static int test_timeout_marks_stalled(void)
{
	struct fake_audio_client fc = { &fake_vtbl, 1920u };
	struct wasapi_out o;
	ULONGLONG t0, dt;
	uint64_t got;
	memset(&o, 0, sizeof o);
	o.client = &fc;
	o.rate = 48000u;
	o.period = 480u;
	o.buf_frames = 1920u;
	o.written = 1920u;
	t0 = GetTickCount64();
	got = wasapi_wait(&o, 480u, 30u);
	dt = GetTickCount64() - t0;
	if (!o.stalled || got < 480u || dt > 500u || !o.why[0]) {
		fprintf(stderr, "FAIL timeout_marks_stalled: stalled=%d got=%llu dt=%llu why='%s'\n",
			o.stalled, (unsigned long long)got, (unsigned long long)dt, o.why);
		return 1;
	}
	/* Second call on stalled endpoint must return immediately >= want. */
	t0 = GetTickCount64();
	got = wasapi_wait(&o, 9600u, 200u);
	dt = GetTickCount64() - t0;
	if (got < 9600u || dt > 50u) {
		fprintf(stderr, "FAIL stalled_repeat: got=%llu dt=%llu\n",
			(unsigned long long)got, (unsigned long long)dt);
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
	for (i = 0; i < 6; i++) {
		aud_stretch_push(&st, pcm, 480u);
		comm += 480u;
	}
	/* 4 periods accepted (1920), 2 dropped (960): committed - avail == 960 (non-blocking drop-on-full). */
	av = aud_stretch_avail(&st);
	p = comm > av ? comm - av : 0u;
	if (av != 1920u || p != 960u) {
		fprintf(stderr, "FAIL pump_ring_full: av=%llu p=%llu\n",
			(unsigned long long)av, (unsigned long long)p);
		return 1;
	}
	aud_stretch_pull(&st, out, 480u);
	av = aud_stretch_avail(&st);
	p = comm > av ? comm - av : 0u;
	if (av != 1440u || p != 1440u) {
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
	if (test_timeout_marks_stalled() != 0)
		return 1;
	if (test_pump_ring_accounting() != 0)
		return 1;
	printf("wasapi_wait unit: OK\n");
	return 0;
}
