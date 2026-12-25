/* wasapi_low.h - Windows WASAPI low-latency shared-mode audio host (IAudioClient3::InitializeSharedAudioStream
 * + AUDCLNT_STREAMFLAGS_EVENTCALLBACK + MMCSS "Pro Audio"), zero-copy direct store into IAudioRenderClient::GetBuffer.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * No kit header here: tests/audio/winaud.c builds wasapi_low.c alone.
 */
#ifndef XSPE_WASAPI_LOW_H
#define XSPE_WASAPI_LOW_H

#include <stddef.h>
#include <stdint.h>

#include "winaudput.h"

struct wasapi_low_out {
	void *client;           /* IAudioClient3 * */
	void *render;           /* IAudioRenderClient * */
	void *ev;               /* HANDLE (auto-reset event for AUDCLNT_STREAMFLAGS_EVENTCALLBACK) */
	void *mmcss;            /* HANDLE from AvSetMmThreadCharacteristicsW("Pro Audio") */
	uint32_t rate;          /* granted mix format sample rate (Hz) */
	uint32_t channels;      /* granted channel count */
	uint32_t fmt;           /* WINAUD_FMT_* */
	uint32_t def_period;    /* endpoint default shared period (frames) */
	uint32_t fund_period;   /* endpoint fundamental period (frames) */
	uint32_t min_period;    /* endpoint minimum shared period (frames) */
	uint32_t max_period;    /* endpoint maximum shared period (frames) */
	uint32_t period;        /* granted shared-mode period (frames) */
	uint32_t periods;       /* periods in the ring */
	uint32_t ring_frames;   /* ring size (frames) */
	uint32_t buf_frames;    /* IAudioClient3 buffer size (frames) */
	int com_init;           /* 1 if CoInitializeEx must be paired with CoUninitialize */
	int started;            /* 1 if IAudioClient3::Start succeeded */
	int stalled;            /* 1 if device was invalidated / stopped */
	int begun;              /* 1 if GetBuffer is currently active */
	uint32_t begun_frames;  /* frames currently locked in GetBuffer */
	uint64_t written;       /* frames committed to IAudioRenderClient */
	uint64_t played;        /* monotonic frames consumed */
	uint64_t dropped;       /* frames dropped when stalled or non-blocking */
	uint64_t underruns;     /* underruns observed (padding reached 0 while running) */
	uint32_t rs_phase;      /* 16.16 resampler phase for legacy 48 kHz f32 blocks */
	int16_t rs_prev[2];
	int rs_have_prev;
	char why[256];
};

int wasapi_low_open(struct wasapi_low_out *o, const char *dev, uint32_t want_rate,
		    uint32_t want_period, uint32_t want_periods);
void *wasapi_low_begin(struct wasapi_low_out *o, uint32_t frames);
int wasapi_low_commit(struct wasapi_low_out *o, uint32_t frames);
uint64_t wasapi_low_played(struct wasapi_low_out *o);
uint64_t wasapi_low_wait(struct wasapi_low_out *o, uint64_t want_frames, uint32_t timeout_ms);
int wasapi_low_delay(struct wasapi_low_out *o);
uint32_t wasapi_low_write_48k_s16(struct wasapi_low_out *o, const int16_t *pcm, uint32_t frames,
				  uint32_t max_queued_ms);
void wasapi_low_describe(const struct wasapi_low_out *o, char *s, size_t n);
void wasapi_low_close(struct wasapi_low_out *o);

#endif
