/* wasapi.h - the win32 resolute's WASAPI shared-mode audio host (wasapi.c): plays both the
 * audio state's ring and f32 blocks through IMMDevice / IAudioClient / IAudioRenderClient
 * with no SDL 3 dependency (links ole32 alone).
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef XSPE_WASAPI_H
#define XSPE_WASAPI_H

#include <stddef.h>
#include <stdint.h>

enum wasapi_fmt {
	WASAPI_FMT_F32 = 0,
	WASAPI_FMT_S16 = 1,
	WASAPI_FMT_S32 = 2
};

struct wasapi_out {
	void *client;           /* IAudioClient * */
	void *render;           /* IAudioRenderClient * */
	void *ev;               /* HANDLE (auto-reset event for AUDCLNT_STREAMFLAGS_EVENTCALLBACK) */
	uint32_t rate;          /* mix format sample rate (Hz) */
	uint32_t channels;      /* mix format channel count */
	uint32_t buf_frames;    /* IAudioClient buffer size (frames) */
	uint32_t period;        /* ring period (frames) */
	uint32_t ring_frames;   /* ring size (frames, exact multiple of period) */
	int fmt;                /* enum wasapi_fmt */
	int event_driven;       /* 1 if AUDCLNT_STREAMFLAGS_EVENTCALLBACK is active */
	int com_init;           /* 1 if CoInitializeEx succeeded and must be paired with CoUninitialize */
	int started;            /* 1 if IAudioClient::Start succeeded */
	int stalled;            /* 1 if device was invalidated / stopped */
	uint64_t written;       /* frames written to IAudioRenderClient */
	uint64_t played;        /* monotonic frames consumed by WASAPI (written - padding) */
	uint64_t dropped;       /* frames dropped when non-blocking or stalled */
	/* 48 kHz -> mix-rate linear resampler state for f32 block playback when rate != 48000 */
	uint32_t rs_phase;      /* fixed-point 16.16 phase in 48 kHz input frames */
	int16_t rs_prev[2];     /* previous 48 kHz stereo sample */
	int rs_have_prev;
	char why[256];
};

/* Open the default Windows render endpoint in shared mode.
 * want_period: requested period in frames (0 for the endpoint's default period).
 * Returns 0 on success, -1 on failure with o->why filled. */
int wasapi_open(struct wasapi_out *o, uint32_t want_period);

/* Close the stream and release all COM objects and event handle. Safe on zeroed or closed struct. */
void wasapi_close(struct wasapi_out *o);

/* Human-readable summary of the granted format, rate, channels and buffer size. */
void wasapi_describe(const struct wasapi_out *o, char *s, size_t n);

/* Write `frames` interleaved stereo s16le frames at the stream's native rate.
 * If block != 0, waits for buffer space up to a bounded timeout; if block == 0, drops frames that do not fit.
 * Returns the number of frames written to WASAPI (remaining frames are counted in o->dropped). */
uint32_t wasapi_write_s16(struct wasapi_out *o, const int16_t *pcm, uint32_t frames, int block);

/* Write `frames` interleaved stereo s16le frames at 48000 Hz (used by f32 block playback),
 * resampling linearly to o->rate if needed, without blocking past max_queued_ms. */
uint32_t wasapi_write_48k_s16(struct wasapi_out *o, const int16_t *pcm, uint32_t frames, uint32_t max_queued_ms);

/* Total frames given back so far (monotonic played + dropped). */
uint64_t wasapi_played(struct wasapi_out *o);

/* Wait until wasapi_played(o) >= want_frames, up to timeout_ms milliseconds. Returns wasapi_played(o). */
uint64_t wasapi_wait(struct wasapi_out *o, uint64_t want_frames, uint32_t timeout_ms);

#endif
