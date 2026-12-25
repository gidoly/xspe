/* ks_raw.h - Windows WDM Kernel Streaming raw audio host (XSPE_AUDIO_HOST=ks_raw):
 * SetupDi KSCATEGORY_RENDER discovery + IOCTL_KS_PROPERTY pin negotiation + KsCreatePin +
 * overlapped IOCTL_KS_WRITE_STREAM direct ring streaming. No SDL 3, no ole32.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * No kit header here: tests/audio/winaud.c builds ks_raw.c alone.
 */
#ifndef XSPE_KS_RAW_H
#define XSPE_KS_RAW_H

#include <stddef.h>
#include <stdint.h>

#include "winaudput.h"

#define KS_RAW_MAX_PERIODS 16

struct ks_raw_slot {
	void *buf;              /* aligned period PCM buffer handed directly to host_audio_store */
	void *hdr;              /* KSSTREAM_HEADER * (allocated alongside) */
	void *ev;               /* HANDLE (manual-reset OVERLAPPED event) */
	uint8_t ov[64];         /* OVERLAPPED storage (no windows.h in header) */
	uint32_t frames;        /* frames submitted in this slot */
	int pending;            /* 1 if IOCTL_KS_WRITE_STREAM is in flight */
};

struct ks_raw_out {
	void *filter;           /* HANDLE to KS audio filter */
	void *pin;              /* HANDLE to KS render sink pin */
	uint32_t pin_id;        /* matched KSPIN_DATAFLOW_IN pin index */
	uint32_t rate;          /* negotiated sample rate (Hz) */
	uint32_t channels;      /* negotiated channels */
	uint32_t fmt;           /* WINAUD_FMT_* */
	uint32_t bpf;           /* bytes per frame */
	uint32_t period;        /* period size (frames) */
	uint32_t periods;       /* number of ring slots (2..KS_RAW_MAX_PERIODS) */
	uint32_t ring_frames;   /* period * periods */
	uint32_t buf_frames;    /* ring_frames */
	uint32_t next_slot;     /* next ring slot index */
	uint32_t active;        /* slots currently in flight in kernel */
	int started;            /* 1 if KSSTATE_RUN set */
	int stalled;
	int begun;
	uint32_t begun_slot;
	uint32_t begun_frames;
	uint64_t written;
	uint64_t played;
	uint64_t dropped;
	uint64_t underruns;
	struct ks_raw_slot slots[KS_RAW_MAX_PERIODS];
	uint32_t rs_phase;
	int16_t rs_prev[2];
	int rs_have_prev;
	char dev_name[128];
	char why[256];
};

int ks_raw_open(struct ks_raw_out *o, const char *dev, uint32_t want_rate,
		uint32_t want_period, uint32_t want_periods);
void *ks_raw_begin(struct ks_raw_out *o, uint32_t frames);
int ks_raw_commit(struct ks_raw_out *o, uint32_t frames);
uint64_t ks_raw_played(struct ks_raw_out *o);
uint64_t ks_raw_wait(struct ks_raw_out *o, uint64_t want_frames, uint32_t timeout_ms);
int ks_raw_delay(struct ks_raw_out *o);
uint32_t ks_raw_write_48k_s16(struct ks_raw_out *o, const int16_t *pcm, uint32_t frames,
			      uint32_t max_queued_ms);
void ks_raw_describe(const struct ks_raw_out *o, char *s, size_t n);
void ks_raw_close(struct ks_raw_out *o);

#endif
