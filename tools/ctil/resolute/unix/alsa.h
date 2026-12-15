/* alsa.h - the unix resolute's ALSA audio device (alsa.c): a PCM of alsa-lib, configured for a small period, each
 * period of the ring stored by the mixer into the area snd_pcm_mmap_begin gives, its play position tracked. The calls
 * keep pcmhost.h's contracts for a host that keeps the ring.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * No kit header here: tests/audio/pcm.c builds alsa.c alone.
 */
#ifndef XSPE_ALSA_H
#define XSPE_ALSA_H

#include <poll.h>
#include <stddef.h>
#include <stdint.h>

/* the ring's sample formats (codes of src/core/audio/audio.lisp's AUD-FORMAT, as oss.h's) */
#define ALSA_FMT_S16LE 0
#define ALSA_FMT_S16BE 1
#define ALSA_FMT_S8 2
#define ALSA_FMT_U8 3

struct alsa_out {
	void *pcm;              /* snd_pcm_t, NULL: closed */
	char name[96];          /* the PCM's name as opened */
	unsigned rate;          /* granted */
	unsigned channels;      /* 2 */
	unsigned fmt;           /* granted: an ALSA_FMT_ */
	unsigned bpf;           /* bytes a frame */
	unsigned frag;          /* the ring's period: ALSA's period, bytes */
	unsigned frags;         /* the ring's periods: ALSA's buffer's */
	unsigned bytes;         /* frag * frags: ALSA's buffer */
	unsigned long period;   /* ALSA's period, frames */
	unsigned long buffer;   /* ALSA's buffer, frames */
	int mmap_access;        /* 1: SND_PCM_ACCESS_MMAP_INTERLEAVED (mmap_begin/commit), 0: writei */
	int started;
	int stalled;
	uint8_t *cur;           /* the period begun: its place in ALSA's buffer (snd_pcm_mmap_begin's area) */
	unsigned long off;      /* its offset there, frames */
	unsigned long pad;      /* frames of silence committed to bring ALSA's place back onto a period */
	uint8_t *own;           /* write() with writei: a period of our own */
	uint64_t underruns;     /* xruns recovered (snd_pcm_recover after -EPIPE) */
	char why[160];
};

int alsa_open(struct alsa_out *o, const char *dev, unsigned fmt, unsigned rate, unsigned period, unsigned periods);
int alsa_set_rate(struct alsa_out *o, unsigned rate);
void *alsa_begin(struct alsa_out *o, unsigned bytes);
int alsa_commit(struct alsa_out *o, unsigned bytes);
int alsa_start(struct alsa_out *o);
uint64_t alsa_taken(struct alsa_out *o, uint64_t committed);
uint64_t alsa_wait(struct alsa_out *o, uint64_t want, uint64_t committed, unsigned timeout_ms);
int alsa_write(struct alsa_out *o, const void *p, size_t n);
int alsa_delay(struct alsa_out *o);
/* the descriptors HOST-AUDIO-WAIT's wait blocks on, at most MAX, with their poll events: a frame loop may wait on
 * them with its other events (one kevent or poll, its own deadline), then ask taken() -> how many; 0: the wait is
 * a timer (the frames still to go at the rate) */
int alsa_wait_fds(struct alsa_out *o, struct pollfd *p, int max);
int alsa_driver_underruns(struct alsa_out *o);
void alsa_describe(const struct alsa_out *o, char *s, size_t n);
void alsa_close(struct alsa_out *o);

#endif
