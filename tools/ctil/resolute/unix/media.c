/* media.c - the platform's media layer (src/lib/media.lisp): the abstract media state (../media/media.c) and the
 * build's back end (XSPE_MEDIA_HOST, cmake/switch.cmake; docs/media.md), in this one file every platform build
 * and test compiles.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * lisp (CTIL_MEDIA_LISP): handled in pure static Lisp (src/lib/media/backend.lisp), no C codec library.
 * ffmpeg (CTIL_MEDIA_FFMPEG): ../media/medffm.c, FFmpeg's libavcodec and libswscale.
 * i915 (CTIL_MEDIA_I915): ../media/medmfx.c, H.264 and JPEG on the GPU's video engine (gen/mfxcmd.h, gen/mfmt.h), no
 * library. none: media.c's own, every open answering HOST-MEDIA-UNBUILT, nothing of FFmpeg compiled or linked (the lowered tests too).
 */
#ifdef CTIL_MEDIA_I915
#define _XOPEN_SOURCE 700 /* medmfx.c's O_CLOEXEC under -std=c99 (glibc): before the first system header */
#endif
#include "unix.h"

#include "../media/media.h"

#if (defined(CTIL_MEDIA_FFMPEG) + defined(CTIL_MEDIA_I915) + defined(CTIL_MEDIA_LISP) + defined(CTIL_MEDIA_D3D12VIDEO) + defined(CTIL_MEDIA_VKVIDEO) + defined(CTIL_MEDIA_VT)) > 1
#error one media back end a build (XSPE_MEDIA_HOST)
#endif
#ifdef CTIL_MEDIA_FFMPEG
#include "../media/medffm.c"
#endif
#ifdef CTIL_MEDIA_I915
#include "../media/medmfx.c"
#endif
#ifdef CTIL_MEDIA_D3D12VIDEO
#include "../media/meddx12.c"
#endif
#ifdef CTIL_MEDIA_VKVIDEO
#include "../media/medvk.c"
#endif
#include "../media/media.c"
