/* winaud.h - compile-time selector for the win32 resolute's direct-buffer audio hosts
 * (wasapi_low, wasapi_excl, ks_raw, waveout). One host is compiled per build (XSPE_AUDIO_HOST,
 * cmake/switch.cmake): zero runtime dispatch, zero function pointers, no SDL 3.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef XSPE_WINAUD_H
#define XSPE_WINAUD_H

#if defined(CTIL_AUDIO_WASAPI_LOW)
#include "wasapi_low.h"
#define WINAUD(f) wasapi_low_##f
#define WINAUD_HOST "wasapi_low"
typedef struct wasapi_low_out winaud_out;
#elif defined(CTIL_AUDIO_WASAPI_EXCL)
#include "wasapi_excl.h"
#define WINAUD(f) wasapi_excl_##f
#define WINAUD_HOST "wasapi_excl"
typedef struct wasapi_excl_out winaud_out;
#elif defined(CTIL_AUDIO_KS_RAW)
#include "ks_raw.h"
#define WINAUD(f) ks_raw_##f
#define WINAUD_HOST "ks_raw"
typedef struct ks_raw_out winaud_out;
#elif defined(CTIL_AUDIO_WAVEOUT)
#include "waveout.h"
#define WINAUD(f) waveout_##f
#define WINAUD_HOST "waveout"
typedef struct waveout_out winaud_out;
#endif

#ifdef WINAUD_HOST
#define CTIL_AUDIO_WINAUD 1
#endif

#endif
