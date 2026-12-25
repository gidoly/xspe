/* wasapi_excl.h - Windows WASAPI exclusive event-driven audio host (AUDCLNT_SHAREMODE_EXCLUSIVE +
 * AUDCLNT_STREAMFLAGS_EVENTCALLBACK + MMCSS "Pro Audio"), bypassing the Windows Audio Engine mixer
 * and writing directly into the hardware DMA half-buffers via IAudioRenderClient::GetBuffer.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * No kit header here: tests/audio/winaud.c builds wasapi_excl.c alone.
 */
#ifndef XSPE_WASAPI_EXCL_H
#define XSPE_WASAPI_EXCL_H

#include <stddef.h>
#include <stdint.h>

#include "winaudput.h"

struct wasapi_excl_out {
	void *client;           /* IAudioClient * */
	void *render;           /* IAudioRenderClient * */
	void *clock;            /* IAudioClock * (optional, for hardware play cursor) */
	void *ev;               /* HANDLE (auto-reset event for AUDCLNT_STREAMFLAGS_EVENTCALLBACK) */
	void *mmcss;            /* HANDLE from AvSetMmThreadCharacteristicsW("Pro Audio") */
	uint64_t clock_freq;    /* IAudioClock::GetFrequency value (0 if unavailable) */
	uint32_t rate;          /* negotiated hardware sample rate (Hz) */
	uint32_t channels;      /* negotiated channel count */
	uint32_t fmt;           /* WINAUD_FMT_* */
	uint32_t period;        /* hardware DMA half-buffer size (frames) */
	uint32_t periods;       /* always 2 in exclusive event-driven double-buffering */
	uint32_t ring_frames;   /* 2 * period */
	uint32_t buf_frames;    /* IAudioClient::GetBufferSize (frames) */
	int com_init;
	int started;
	int stalled;
	int begun;
	uint32_t begun_frames;
	uint64_t written;       /* frames committed to hardware DMA buffer */
	uint64_t played;        /* monotonic frames consumed by hardware */
	uint64_t dropped;
	uint64_t underruns;     /* underruns observed via clock/deadline overrun */
	uint64_t last_commit_qpc;
	uint64_t qpc_freq;
	uint32_t rs_phase;
	int16_t rs_prev[2];
	int rs_have_prev;
	char why[256];
};

int wasapi_excl_open(struct wasapi_excl_out *o, const char *dev, uint32_t want_rate,
		     uint32_t want_period, uint32_t want_periods);
void *wasapi_excl_begin(struct wasapi_excl_out *o, uint32_t frames);
int wasapi_excl_commit(struct wasapi_excl_out *o, uint32_t frames);
uint64_t wasapi_excl_played(struct wasapi_excl_out *o);
uint64_t wasapi_excl_wait(struct wasapi_excl_out *o, uint64_t want_frames, uint32_t timeout_ms);
int wasapi_excl_delay(struct wasapi_excl_out *o);
uint32_t wasapi_excl_write_48k_s16(struct wasapi_excl_out *o, const int16_t *pcm, uint32_t frames,
				   uint32_t max_queued_ms);
void wasapi_excl_describe(const struct wasapi_excl_out *o, char *s, size_t n);
void wasapi_excl_close(struct wasapi_excl_out *o);

#endif
