/* waveout.c - Windows Multimedia waveOut audio host (XSPE_AUDIO_HOST=waveout).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Minimal winmm ring/double buffers (waveOutOpen + CALLBACK_EVENT + waveOutPrepareHeader +
 * waveOutWrite + waveOutGetPosition). Works on Windows 95/98 (XSPE_PLATFORM=win32 floor)
 * through Windows 11 with zero extra copies and no SDL 3 / COM dependency (links winmm alone).
 * References: [MS-WAVEOUT] in docs/refs.md.
 */
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <mmsystem.h>

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "waveout.h"

static void wo_reap(struct waveout_out *o)
{
	WAVEHDR *hdrs;
	uint32_t i;
	if (!o || !o->hdrs)
		return;
	hdrs = (WAVEHDR *)o->hdrs;
	for (i = 0; i < o->periods; i++) {
		if (o->slot_busy[i] && (hdrs[i].dwFlags & WHDR_DONE)) {
			o->slot_busy[i] = 0;
			if (o->in_flight > 0)
				o->in_flight--;
			o->played += o->slot_frames[i];
		}
	}
}

void waveout_close(struct waveout_out *o)
{
	if (!o)
		return;
	if (o->hwo) {
		HWAVEOUT hwo = (HWAVEOUT)o->hwo;
		waveOutReset(hwo);
		if (o->hdrs) {
			WAVEHDR *hdrs = (WAVEHDR *)o->hdrs;
			uint32_t i;
			for (i = 0; i < o->periods; i++) {
				if (hdrs[i].dwFlags & WHDR_PREPARED)
					waveOutUnprepareHeader(hwo, &hdrs[i], sizeof(WAVEHDR));
			}
		}
		waveOutClose(hwo);
		o->hwo = NULL;
	}
	free(o->hdrs);
	o->hdrs = NULL;
	free(o->buf);
	o->buf = NULL;
	if (o->ev) {
		CloseHandle((HANDLE)o->ev);
		o->ev = NULL;
	}
	o->started = 0;
	o->in_flight = 0;
}

int waveout_open(struct waveout_out *o, const char *dev, uint32_t want_rate,
		 uint32_t want_period, uint32_t want_periods)
{
	UINT dev_id = WAVE_MAPPER;
	WAVEFORMATEX wfx;
	HWAVEOUT hwo = NULL;
	HANDLE ev = NULL;
	WAVEHDR *hdrs = NULL;
	MMRESULT mr;
	uint32_t rate, period, periods, i;

	memset(o, 0, sizeof *o);

	if (dev && *dev) {
		char *end = NULL;
		unsigned long id = strtoul(dev, &end, 10);
		if (*end || id >= waveOutGetNumDevs()) {
			snprintf(o->why, sizeof o->why, "waveOut device %s not found (%u available)",
				 dev, (unsigned)waveOutGetNumDevs());
			return -1;
		}
		dev_id = (UINT)id;
	}

	rate = want_rate ? want_rate : 48000u;
	period = want_period ? want_period : 256u;
	if (period < 16u)
		period = 16u;
	if (period > 8192u)
		period = 8192u;
	periods = want_periods ? want_periods : 4u;
	if (periods < 2u)
		periods = 2u;
	if (periods > WAVEOUT_MAX_PERIODS)
		periods = WAVEOUT_MAX_PERIODS;

	ev = CreateEventA(NULL, FALSE, FALSE, NULL);
	if (!ev) {
		snprintf(o->why, sizeof o->why, "CreateEventA: error %lu", (unsigned long)GetLastError());
		return -1;
	}

	memset(&wfx, 0, sizeof wfx);
	wfx.wFormatTag = WAVE_FORMAT_PCM;
	wfx.nChannels = 2;
	wfx.nSamplesPerSec = rate;
	wfx.wBitsPerSample = 16;
	wfx.nBlockAlign = 4;
	wfx.nAvgBytesPerSec = rate * 4u;

	mr = waveOutOpen(&hwo, dev_id, &wfx, (DWORD_PTR)ev, 0, CALLBACK_EVENT);
	if (mr != MMSYSERR_NOERROR && rate != 44100u && !want_rate) {
		/* Legacy Win9x hardware fallback: 44100 Hz */
		rate = 44100u;
		wfx.nSamplesPerSec = rate;
		wfx.nAvgBytesPerSec = rate * 4u;
		mr = waveOutOpen(&hwo, dev_id, &wfx, (DWORD_PTR)ev, 0, CALLBACK_EVENT);
	}
	if (mr != MMSYSERR_NOERROR || !hwo) {
		snprintf(o->why, sizeof o->why, "waveOutOpen: MMRESULT %u", (unsigned)mr);
		CloseHandle(ev);
		return -1;
	}

	o->hwo = (void *)hwo;
	o->ev = (void *)ev;
	o->rate = rate;
	o->channels = 2u;
	o->fmt = WINAUD_FMT_S16;
	o->bpf = 4u;
	o->period = period;
	o->periods = periods;
	o->ring_frames = period * periods;
	o->buf_frames = o->ring_frames;

	o->buf = (uint8_t *)calloc((size_t)o->ring_frames, o->bpf);
	hdrs = (WAVEHDR *)calloc(periods, sizeof(WAVEHDR));
	o->hdrs = (void *)hdrs;
	if (!o->buf || !hdrs) {
		snprintf(o->why, sizeof o->why, "out of memory allocating waveOut ring");
		waveout_close(o);
		return -1;
	}

	for (i = 0; i < periods; i++) {
		hdrs[i].lpData = (LPSTR)(o->buf + (size_t)i * period * o->bpf);
		hdrs[i].dwBufferLength = period * o->bpf;
		mr = waveOutPrepareHeader(hwo, &hdrs[i], sizeof(WAVEHDR));
		if (mr != MMSYSERR_NOERROR) {
			snprintf(o->why, sizeof o->why, "waveOutPrepareHeader[%u]: MMRESULT %u",
				 (unsigned)i, (unsigned)mr);
			waveout_close(o);
			return -1;
		}
	}
	return 0;
}

void *waveout_begin(struct waveout_out *o, uint32_t frames)
{
	WAVEHDR *hdrs;
	if (!o || !o->hwo || o->stalled || o->begun || frames == 0 || frames > o->period)
		return NULL;
	wo_reap(o);
	if (o->started && o->in_flight == 0 && o->written > 0)
		o->underruns++;
	if (o->in_flight >= o->periods)
		return NULL;
	if (o->slot_busy[o->next_slot])
		return NULL;
	hdrs = (WAVEHDR *)o->hdrs;
	o->begun = 1;
	o->begun_slot = o->next_slot;
	return (void *)hdrs[o->begun_slot].lpData;
}

int waveout_commit(struct waveout_out *o, uint32_t frames)
{
	WAVEHDR *hdr;
	MMRESULT mr;
	if (!o || !o->hwo || !o->begun)
		return -1;
	hdr = &((WAVEHDR *)o->hdrs)[o->begun_slot];
	o->begun = 0;
	if (frames == 0 || frames > o->period)
		return -1;
	hdr->dwBufferLength = frames * o->bpf;
	hdr->dwFlags &= ~(DWORD)WHDR_DONE;
	mr = waveOutWrite((HWAVEOUT)o->hwo, hdr, sizeof(WAVEHDR));
	if (mr != MMSYSERR_NOERROR) {
		o->stalled = 1;
		snprintf(o->why, sizeof o->why, "waveOutWrite: MMRESULT %u", (unsigned)mr);
		return -1;
	}
	o->slot_busy[o->begun_slot] = 1;
	o->slot_frames[o->begun_slot] = frames;
	o->in_flight++;
	o->written += frames;
	o->next_slot = (o->begun_slot + 1u) % o->periods;
	o->started = 1;
	return 0;
}

uint64_t waveout_played(struct waveout_out *o)
{
	if (!o || !o->hwo)
		return 0;
	wo_reap(o);
	return o->played + o->dropped;
}

uint64_t waveout_wait(struct waveout_out *o, uint64_t want_frames, uint32_t timeout_ms)
{
	DWORD start, now;
	uint64_t cur;
	if (!o || !o->hwo || o->stalled)
		return waveout_played(o);
	cur = waveout_played(o);
	if (cur >= want_frames)
		return cur;
	start = GetTickCount();
	for (;;) {
		DWORD elapsed, rem;
		now = GetTickCount();
		elapsed = now - start;
		if (elapsed >= timeout_ms)
			break;
		rem = timeout_ms - elapsed;
		WaitForSingleObject((HANDLE)o->ev, rem < 20u ? rem : 20u);
		cur = waveout_played(o);
		if (cur >= want_frames || o->stalled)
			break;
	}
	return cur;
}

int waveout_delay(struct waveout_out *o)
{
	MMTIME mmt;
	if (!o || !o->hwo || o->stalled)
		return -1;
	wo_reap(o);
	memset(&mmt, 0, sizeof mmt);
	mmt.wType = TIME_SAMPLES;
	if (waveOutGetPosition((HWAVEOUT)o->hwo, &mmt, sizeof mmt) == MMSYSERR_NOERROR &&
	    mmt.wType == TIME_SAMPLES) {
		uint64_t pos = (uint64_t)mmt.u.sample;
		if (o->written >= pos) {
			uint64_t d = o->written - pos;
			if (d <= o->ring_frames)
				return (int)d;
		}
	}
	return (int)(o->written > o->played ? o->written - o->played : 0);
}

static uint32_t wo_write_native_s16(struct waveout_out *o, const int16_t *pcm, uint32_t frames)
{
	uint32_t done = 0;
	while (done < frames) {
		uint32_t take = frames - done;
		void *dst;
		if (take > o->period)
			take = o->period;
		dst = waveout_begin(o, take);
		if (!dst) {
			o->dropped += frames - done;
			return done;
		}
		memcpy(dst, pcm + (size_t)done * 2u, (size_t)take * 4u);
		if (waveout_commit(o, take) != 0) {
			o->dropped += frames - done;
			return done;
		}
		done += take;
	}
	return done;
}

uint32_t waveout_write_48k_s16(struct waveout_out *o, const int16_t *pcm, uint32_t frames,
			       uint32_t max_queued_ms)
{
	if (!o || !o->hwo || o->stalled || frames == 0)
		return 0;
	if (max_queued_ms > 0) {
		int d = waveout_delay(o);
		uint64_t max_f = ((uint64_t)o->rate * max_queued_ms) / 1000u;
		if (d >= 0 && max_f > 0 && (uint64_t)d >= max_f)
			return 0;
	}
	if (o->rate == 48000u)
		return wo_write_native_s16(o, pcm, frames);
	{
		int16_t tmp[512 * 2];
		uint32_t step = (uint32_t)((((uint64_t)48000u << 16) + o->rate / 2u) / o->rate);
		uint32_t total_out = 0, limit = frames << 16, phase = o->rs_phase, n_out = 0;
		while (phase < limit) {
			uint32_t idx = phase >> 16, frac = phase & 0xFFFFu;
			int32_t l0, r0, l1, r1;
			if (idx == 0) {
				l0 = o->rs_have_prev ? o->rs_prev[0] : pcm[0];
				r0 = o->rs_have_prev ? o->rs_prev[1] : pcm[1];
				l1 = pcm[0];
				r1 = pcm[1];
			} else {
				l0 = pcm[2u * (idx - 1u)];
				r0 = pcm[2u * (idx - 1u) + 1u];
				l1 = pcm[2u * idx];
				r1 = pcm[2u * idx + 1u];
			}
			tmp[2u * n_out] = (int16_t)(l0 + (((l1 - l0) * (int32_t)frac) >> 16));
			tmp[2u * n_out + 1u] = (int16_t)(r0 + (((r1 - r0) * (int32_t)frac) >> 16));
			n_out++;
			phase += step;
			if (n_out == 512u) {
				total_out += wo_write_native_s16(o, tmp, n_out);
				n_out = 0;
			}
		}
		if (n_out > 0)
			total_out += wo_write_native_s16(o, tmp, n_out);
		o->rs_phase = phase - limit;
		o->rs_prev[0] = pcm[2u * (frames - 1u)];
		o->rs_prev[1] = pcm[2u * (frames - 1u) + 1u];
		o->rs_have_prev = 1;
		return total_out;
	}
}

void waveout_describe(const struct waveout_out *o, char *s, size_t n)
{
	if (!o || !s || n == 0)
		return;
	snprintf(s, n, "%u Hz %uch s16le, ring %ux%u frames (winmm waveOut CALLBACK_EVENT)",
		 (unsigned)o->rate, (unsigned)o->channels,
		 (unsigned)o->periods, (unsigned)o->period);
}
