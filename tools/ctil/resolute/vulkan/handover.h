/* handover.h - a frame handed to the thread that shows it, the latest winning.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Showing a frame in a window waits for the display (a FIFO swapchain gives
 * its next image at a vertical blank), and whoever ends a frame holds the
 * machine lock of src/core/sched. So the frame's thread only says that a new frame
 * is there (handover_put, which never waits for the display), and a thread of
 * the presenter's own takes it and does the waiting (handover_take). Frames
 * put while that thread still shows one are one frame to it, the latest: the
 * picture they share (present.c's P.show) holds the last one drawn. */
#ifndef CTIL_VULKAN_HANDOVER_H
#define CTIL_VULKAN_HANDOVER_H

#include <pthread.h>

struct handover {
	pthread_mutex_t lock;
	pthread_cond_t there;
	unsigned long put, taken;   /* frames put; the count at the last take */
	int stop;
};

static inline void handover_init(struct handover *h)
{
	pthread_mutex_init(&h->lock, NULL);
	pthread_cond_init(&h->there, NULL);
	h->put = h->taken = 0;
	h->stop = 0;
}

/* a new frame is there */
static inline void handover_put(struct handover *h)
{
	pthread_mutex_lock(&h->lock);
	h->put++;
	pthread_cond_signal(&h->there);
	pthread_mutex_unlock(&h->lock);
}

/* wait for a frame not taken yet -> how many were put since the last take (1 or
   more: they are one frame to show), or 0 once the hand-over is stopped */
static inline unsigned long handover_take(struct handover *h)
{
	unsigned long n;
	pthread_mutex_lock(&h->lock);
	while (!h->stop && h->put == h->taken)
		pthread_cond_wait(&h->there, &h->lock);
	n = h->stop ? 0 : h->put - h->taken;
	h->taken = h->put;
	pthread_mutex_unlock(&h->lock);
	return n;
}

/* T when the hand-over is stopped (for a taker that waits elsewhere, in turns) */
static inline int handover_stopped(struct handover *h)
{
	int s;
	pthread_mutex_lock(&h->lock);
	s = h->stop;
	pthread_mutex_unlock(&h->lock);
	return s;
}

/* no more frames: a waiting take returns 0, and every later one */
static inline void handover_stop(struct handover *h)
{
	pthread_mutex_lock(&h->lock);
	h->stop = 1;
	pthread_cond_broadcast(&h->there);
	pthread_mutex_unlock(&h->lock);
}

static inline void handover_destroy(struct handover *h)
{
	pthread_cond_destroy(&h->there);
	pthread_mutex_destroy(&h->lock);
}

#endif
