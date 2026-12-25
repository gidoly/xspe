/* waveout.h - Windows Multimedia waveOut audio host (XSPE_AUDIO_HOST=waveout):
 * minimal winmm ring/double buffers with CALLBACK_EVENT for legacy XSPE_PLATFORM=win32 floor
 * (Windows 95/98+) and desktop Windows. Links winmm alone; no SDL 3, no COM.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * No kit header here: tests/audio/winaud.c builds waveout.c alone.
 */
#ifndef XSPE_WAVEOUT_H
#define XSPE_WAVEOUT_H

#include <stddef.h>
#include <stdint.h>

#include "winaudput.h"

#define WAVEOUT_MAX_PERIODS 16

struct waveout_out {
	void *hwo;              /* HWAVEOUT */
	void *ev;               /* HANDLE (auto-reset CALLBACK_EVENT) */
	void *hdrs;             /* WAVEHDR[periods] */
	uint8_t *buf;           /* contiguous ring memory (periods * period * bpf) */
	uint32_t rate;          /* granted sample rate (Hz) */
	uint32_t channels;      /* 2 */
	uint32_t fmt;           /* WINAUD_FMT_S16 */
	uint32_t bpf;           /* 4 bytes/frame */
	uint32_t period;        /* frames per WAVEHDR */
	uint32_t periods;       /* number of WAVEHDR slots in ring (2..WAVEOUT_MAX_PERIODS) */
	uint32_t ring_frames;   /* period * periods */
	uint32_t buf_frames;    /* ring_frames */
	uint32_t next_slot;
	uint32_t in_flight;     /* WAVEHDRs currently owned by waveOut */
	uint32_t slot_frames[WAVEOUT_MAX_PERIODS];
	uint8_t slot_busy[WAVEOUT_MAX_PERIODS];
	int started;
	int stalled;
	int begun;
	uint32_t begun_slot;
	uint64_t written;
	uint64_t played;
	uint64_t dropped;
	uint64_t underruns;
	uint32_t rs_phase;
	int16_t rs_prev[2];
	int rs_have_prev;
	char why[256];
};

int waveout_open(struct waveout_out *o, const char *dev, uint32_t want_rate,
		 uint32_t want_period, uint32_t want_periods);
void *waveout_begin(struct waveout_out *o, uint32_t frames);
int waveout_commit(struct waveout_out *o, uint32_t frames);
uint64_t waveout_played(struct waveout_out *o);
uint64_t waveout_wait(struct waveout_out *o, uint64_t want_frames, uint32_t timeout_ms);
int waveout_delay(struct waveout_out *o);
uint32_t waveout_write_48k_s16(struct waveout_out *o, const int16_t *pcm, uint32_t frames,
			       uint32_t max_queued_ms);
void waveout_describe(const struct waveout_out *o, char *s, size_t n);
void waveout_close(struct waveout_out *o);

#endif
