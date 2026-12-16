/* oss.h - the unix resolute's OSS audio device (oss.c): /dev/dsp, configured,
 * its buffer mapped where the caller asks, its play position tracked.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * No kit header here: tests/audio/oss.c builds oss.c alone.
 */
#ifndef XSPE_OSS_H
#define XSPE_OSS_H

#ifndef _WIN32
#include <poll.h>
#else
struct pollfd;
#endif
#include <stddef.h>
#include <stdint.h>

/* the ring's sample formats the mixer writes (codes of src/core/audio/audio.lisp's AUD-FORMAT) */
#define OSS_FMT_S16LE 0
#define OSS_FMT_S16BE 1
#define OSS_FMT_S8 2
#define OSS_FMT_U8 3

struct oss_out {
	int fd;                 /* -1: closed */
	int unit;               /* the pcm unit (FreeBSD), -1 when unknown */
	unsigned rate;          /* granted */
	unsigned channels;      /* granted (2) */
	unsigned fmt;           /* granted: an OSS_FMT_ */
	unsigned bpf;           /* bytes a frame */
	unsigned frag;          /* bytes a fragment: the ring's period */
	unsigned frags;         /* fragments: the ring's periods */
	unsigned bytes;         /* frag * frags: the ring */
	unsigned native_rate;   /* the rate the device mixes at (FreeBSD: its vchans' rate), 0 unknown */
	unsigned caps;          /* SNDCTL_DSP_GETCAPS */
	int mapped;             /* 1: the ring is the device's buffer (mmap), 0: write() */
	int started;            /* the trigger is on (mmap) */
	int stalled;            /* the device stopped taking frames: no more waits */
	uint8_t *buf;           /* mapped: the buffer */
	unsigned last_ptr;      /* GETOPTR's ptr at the last look */
	uint64_t last_us;       /* the monotonic clock then */
	uint64_t taken;         /* bytes the device took since the trigger */
	int64_t shift;          /* the writer's count less the device's: whole rings (underruns, a state load), bytes */
	uint64_t underruns;     /* times the device ran past the writer */
	char why[160];          /* the reason the last call failed, or mmap was not taken */
};

/* open DEV (NULL: /dev/dsp) for output and configure it: stereo, format FMT (OSS_FMT_), RATE (0: the device's
 * own, where it says one), fragments of PERIOD frames, PERIODS of them -> 0, or -1 with O->why */
int oss_open(struct oss_out *o, const char *dev, unsigned fmt, unsigned rate, unsigned period, unsigned periods);

/* the rate changed to RATE after the open (the ring at a machine's own rate): asked, and the fragments asked again
 * as granted before -> 0 when the ring is as before, 1 when its rate or size changed (O updated), -1 */
int oss_set_rate(struct oss_out *o, unsigned rate);

/* the device's buffer mapped at AT (NULL: anywhere; else MAP_FIXED over the caller's pages: page-aligned, O->bytes
 * whole pages), filled with silence -> 0 (O->buf, O->mapped), or -1 with O->why: the caller writes instead */
int oss_map(struct oss_out *o, void *at);

/* a state load mapped guest memory again over AT: the device's buffer mapped there once more -> 0; -1 (said in
 * O->why; the pages are anonymous again, O->stalled set, the device no longer mapped) */
int oss_remap(struct oss_out *o, void *at);

/* mapped: the device started on its buffer, at the ring's start, (SETTRIGGER off, then on) -> 0, or -1 */
int oss_start(struct oss_out *o);

/* mapped: the bytes the device took, in the writer's count: after an underrun (the device read past COMMITTED, the
 * bytes the writer gave it) the count skips whole rings and the bytes between it and COMMITTED are made silence,
 * so it never passes COMMITTED; a writer more than a ring ahead (its count restored by a state load) moves it on by
 * whole rings too, so it is never more than a ring behind */
uint64_t oss_taken(struct oss_out *o, uint64_t committed);

/* mapped: wait until oss_taken reaches WANT (the device started first, when it is not) -> what it is; a device that takes nothing for TIMEOUT_MS sets
 * O->stalled and answers COMMITTED */
uint64_t oss_wait(struct oss_out *o, uint64_t want, uint64_t committed, unsigned timeout_ms);

/* not mapped: N bytes written whole (blocking: the device paces) -> 0, or -1 */
int oss_write(struct oss_out *o, const void *p, size_t n);

/* bytes queued and not yet taken by the device's own mixing (GETODELAY), -1 when it does not say */
int oss_delay(struct oss_out *o);

/* the driver's play underruns (GETERROR), -1 when it does not say */
/* the descriptors HOST-AUDIO-WAIT's wait blocks on, at most MAX, with their poll events: a frame loop may wait on
 * them with its other events (one kevent or poll, its own deadline), then ask taken() -> how many; 0: the wait is
 * a timer (the frames still to go at the rate) */
int oss_wait_fds(struct oss_out *o, struct pollfd *p, int max);
int oss_driver_underruns(struct oss_out *o);

/* a line that says what was granted, into S */
void oss_describe(const struct oss_out *o, char *s, size_t n);

void oss_close(struct oss_out *o);

#endif
