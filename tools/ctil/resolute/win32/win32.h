/* win32.h - the win32 resolute: host interfaces on Windows.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The interface is the one every resolute gives: the declarations and inline
 * memory accessors of ../unix/unix.h. win32.c implements the host functions
 * over the Win32 API (VirtualAlloc demand-paged guest memory, console, clocks).
 *
 * With the ASIO audio host (XSPE_AUDIO_HOST=asio: CTIL_AUDIO_ASIO; asio.c) the
 * audio state's ring is the driver's buffers, and HOST-AUDIO-STORE is the
 * mixer's write into them, inline (asioput.h: no Windows header in the kit); HOST-AUDIO-BEGIN is nothing, the
 * halves moved at each commit.
 */
#ifndef CTIL_WIN32_H
#define CTIL_WIN32_H

#if defined(CTIL_AUDIO_ASIO) || defined(CTIL_AUDIO_WASAPI_LOW) || defined(CTIL_AUDIO_WASAPI_EXCL) || \
	defined(CTIL_AUDIO_KS_RAW) || defined(CTIL_AUDIO_WAVEOUT)
#define CTIL_AUDIO_STORE 1
#endif

#include "unix.h"

#ifdef CTIL_AUDIO_ASIO
#include "asioput.h"
/* the halves of the driver's buffers the period being filled goes to (win32.c) */
extern struct asio_ring CTIL_N(asio_ring);
/* a period begun: its halves are those asio.c moved to at the last commit (or the open), nothing to take */
static inline void CTIL_N(host_audio_begin)(uint32_t at, uint32_t frames)
{
	(void)at;
	(void)frames;
}
static inline void CTIL_N(host_audio_store)(uint32_t i, int32_t l, int32_t r)
{
	asio_ring_store(&CTIL_N(asio_ring), i, l, r);
}
#elif defined(CTIL_AUDIO_WASAPI_LOW) || defined(CTIL_AUDIO_WASAPI_EXCL) || defined(CTIL_AUDIO_KS_RAW) || \
	defined(CTIL_AUDIO_WAVEOUT)
#include "winaudput.h"
/* active period buffer handed out directly by host_audio_begin (win32.c) */
extern struct winaud_ring CTIL_N(winaud_ring);
void CTIL_N(host_audio_begin)(uint32_t at, uint32_t frames);
static inline void CTIL_N(host_audio_store)(uint32_t i, int32_t l, int32_t r)
{
	winaud_ring_store(&CTIL_N(winaud_ring), i, l, r);
}
#endif

/* the abstract window state (tools/ctil/resolute/window; window.c is this resolute's C file's) */
#include "../window/window.h"

#endif
