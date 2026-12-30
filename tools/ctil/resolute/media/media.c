/* media.c - the abstract media state (media.h; src/lib/media.lisp, docs/media.md): the host-media- interface on
 * the state, the none back end.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included by unix/media.c after the build's back end (XSPE_MEDIA_HOST: CTIL_MEDIA_FFMPEG medffm.c, CTIL_MEDIA_I915 medmfx.c), whose
 * mediab_ functions it calls directly; without one, the none back end below: every open answers
 * HOST-MEDIA-UNBUILT. The interface's platform part (guest memory: mem_span, mem_copy_from, mem_copy_to) is the
 * platform header's, included before.
 */
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include "media.h"

struct ctil_media_state CTIL_N(media);

static int media_live(uint32_t h)
{
	return h < CTIL_MEDIA_MAX && CTIL_N(media).codec[h] != 0;
}

/* the last decode's description cleared: nothing given yet */
static void media_clear_output(uint32_t h)
{
	struct ctil_media_state *s = &CTIL_N(media);
	int p;
	s->layout[h] = CTIL_ML_NONE;
	s->color[h] = s->components[h] = s->siting[h] = s->range[h] = s->matrix[h] = 0;
	s->width[h] = s->height[h] = s->samples[h] = s->channels[h] = s->rate[h] = 0;
	for (p = 0; p < CTIL_MEDIA_PLANES; p++) {
		s->plane[p][h] = NULL;
		s->pitch[p][h] = 0;
		s->out_ea[p][h] = 0;
	}
	s->gpu_tex[h] = NULL;
	s->gpu_subres[h] = 0;
	s->gpu_fence_val[h] = 0;
}

#if !defined(CTIL_MEDIA_FFMPEG) && !defined(CTIL_MEDIA_I915) && !defined(CTIL_MEDIA_D3D12VIDEO) && !defined(CTIL_MEDIA_VKVIDEO) && !defined(CTIL_MEDIA_VT)
/* ---- the none back end: no decoder is built (XSPE_MEDIA_HOST=none) */
int32_t CTIL_N(mediab_open)(uint32_t h, uint32_t codec, const uint8_t *extra, uint32_t n, uint32_t align,
			    uint32_t channels, uint32_t rate)
{
	(void)h;
	(void)codec;
	(void)extra;
	(void)n;
	(void)align;
	(void)channels;
	(void)rate;
	return CTIL_MEDIA_UNBUILT;
}

void CTIL_N(mediab_close)(uint32_t h)
{
	(void)h;
}

uint8_t *CTIL_N(mediab_room)(uint32_t h, uint32_t n)
{
	(void)h;
	(void)n;
	return NULL;
}

int32_t CTIL_N(mediab_decode)(uint32_t h, uint32_t n)
{
	(void)h;
	(void)n;
	return CTIL_MEDIA_INVALID;
}

/* no decoder holds anything to drain: refused as unbuilt, never "nothing left" */
int32_t CTIL_N(mediab_flush)(uint32_t h)
{
	(void)h;
	return CTIL_MEDIA_UNBUILT;
}

int32_t CTIL_N(mediab_convert)(uint32_t h, uint8_t *dst, uint32_t pitch, uint32_t format)
{
	(void)h;
	(void)dst;
	(void)pitch;
	(void)format;
	return CTIL_MEDIA_INVALID;
}
#endif

/* a stream of CODEC; EXTRA (N bytes) its configuration, ALIGN its block size, CHANNELS and RATE when not 0 */
static int32_t media_open(uint32_t codec, const uint8_t *extra, uint32_t n, uint32_t align,
			  uint32_t channels, uint32_t rate)
{
	uint32_t h;
	int32_t r;
	if (codec == 0 || codec >= CTIL_MEDIA_CODECS) {
#ifdef CTIL_MEDIA_FFMPEG
		return CTIL_MEDIA_UNKNOWN;
#else
		return CTIL_MEDIA_UNBUILT;
#endif
	}
	for (h = 0; h < CTIL_MEDIA_MAX && CTIL_N(media).codec[h]; h++)
		;
	if (h == CTIL_MEDIA_MAX)
		return CTIL_MEDIA_FULL;
	media_clear_output(h);
	r = CTIL_N(mediab_open)(h, codec, extra, n, align, channels, rate);
	if (r < 0)
		return r;
	CTIL_N(media).codec[h] = (uint8_t)codec;
	CTIL_N(media).draining[h] = 0;
	CTIL_N(media).pts[h] = -1;
	CTIL_N(media).packets[h] = CTIL_N(media).frames[h] = 0;
	/* the copies counted from the stream's open */
	{
		int p;
		for (p = 0; p < CTIL_MEDIA_PATHS; p++) {
			CTIL_N(media).copies[p][h] = 0;
			CTIL_N(media).copied[p][h] = 0;
		}
	}
	return (int32_t)h;
}

int32_t CTIL_N(host_media_open)(uint32_t codec)
{
	return media_open(codec, NULL, 0, 0, 0, 0);
}

int32_t CTIL_N(host_media_open_config)(uint32_t codec, uint32_t ea, uint32_t n, uint32_t align,
				       uint32_t channels, uint32_t rate)
{
	uint8_t cfg[256];
	if (n > 256 || (n && n > ((uint64_t)1 << 32) - ea))
		return CTIL_MEDIA_INVALID;
	if (n)
		CTIL_N(mem_copy_from)(cfg, ea, n);
	return media_open(codec, n ? cfg : NULL, n, align, channels, rate);
}

void CTIL_N(host_media_close)(uint32_t h)
{
	if (!media_live(h))
		return;
	CTIL_N(mediab_close)(h);
	media_clear_output(h);
	CTIL_N(media).codec[h] = 0;
	CTIL_N(media).kind[h] = CTIL_MEDIA_KIND_NONE;
	CTIL_N(media).draining[h] = 0;
	CTIL_N(media).in[h] = NULL;
	CTIL_N(media).in_size[h] = 0;
	CTIL_N(media).target_ea[h] = CTIL_N(media).target_bytes[h] = 0;
}

/* H's staging with room for N bytes -> its memory, or NULL. Asked of the back end at each write: the decoder
 * may still hold the staging it was given (a packet it has not finished), which is then not written over */
static uint8_t *media_room(uint32_t h, uint32_t n)
{
	if (n > CTIL_MEDIA_IN_MAX)
		return NULL;
	return CTIL_N(mediab_room)(h, n);
}

void CTIL_N(host_media_put)(uint32_t h, uint32_t i, uint32_t b)
{
	uint8_t *in;
	if (!media_live(h) || i >= CTIL_MEDIA_IN_MAX)
		return;
	in = media_room(h, i + 1);
	if (in) {
		in[i] = (uint8_t)b;
		ctil_media_count(h, CTIL_MEDIA_COPY_STAGE, 1);
	}
}

int32_t CTIL_N(host_media_input)(uint32_t h, uint32_t ea, uint32_t n)
{
	uint8_t *in;
	if (!media_live(h) || n > ((uint64_t)1 << 32) - ea)
		return CTIL_MEDIA_INVALID;
	in = media_room(h, n);
	if (!in)
		return CTIL_MEDIA_INVALID;
	CTIL_N(mem_copy_from)(in, ea, n);
	ctil_media_count(h, CTIL_MEDIA_COPY_STAGE, n);
	return (int32_t)n;
}

/* A picture the decoder did not decode into the guest's target (the build or the codec would not let it, the
 * target was too small, not one span, or held): its planes copied into the target as they are, each plane's
 * rows its pitch apart, each plane from a 64-byte boundary after the one before (the layout a direct decode has,
 * but the picture's own height) -> 0, or -1 when the target is too small */
static int32_t media_to_target(uint32_t h)
{
	struct ctil_media_state *s = &CTIL_N(media);
	const struct ctil_media_layout *l = &ctil_media_layouts[s->layout[h] < CTIL_ML_COUNT ? s->layout[h] : 0];
	uint64_t at = 0, bytes = 0;
	uint32_t p, y;
	if (s->layout[h] == CTIL_ML_OTHER || !l->planes)
		return -1;
#ifdef CTIL_MEDIA_D3D12VIDEO
	if (!s->plane[0][h] && s->gpu_tex[h]) {
		if (CTIL_N(meddx12_readback)(h) < 0)
			return -1;
	}
#endif
#ifdef CTIL_MEDIA_GPU_MAP
	if (!s->plane[0][h]) {
		if (CTIL_N(mediab_map)(h) < 0)
			return -1;
	}
#endif
	for (p = 0; p < l->planes; p++) {
		uint32_t rows = p == 0 || p == 3 ? s->height[h] : (s->height[h] + (1u << l->log2_sy) - 1) >> l->log2_sy;
		uint32_t row_bytes = p == 0 || p == 3 ? s->width[h] * l->bytes
				   : ((s->width[h] + (1u << l->log2_sx) - 1) >> l->log2_sx) * l->bytes * (s->layout[h] == CTIL_ML_NV12 ? 2u : 1u);
		if (!s->plane[p][h] || s->pitch[p][h] < 0 || (uint32_t)s->pitch[p][h] < row_bytes)
			return -1;
		at = (at + 63) & ~(uint64_t)63;
		if (at + (uint64_t)s->pitch[p][h] * rows > s->target_bytes[h])
			return -1;
		for (y = 0; y < rows; y++)
			CTIL_N(mem_copy_to)((uint32_t)(s->target_ea[h] + at + (uint64_t)y * (uint32_t)s->pitch[p][h]),
					     s->plane[p][h] + (size_t)y * (uint32_t)s->pitch[p][h], row_bytes);
		s->out_ea[p][h] = (uint32_t)(s->target_ea[h] + at);
		at += (uint64_t)s->pitch[p][h] * rows;
		bytes += (uint64_t)row_bytes * rows;
	}
	ctil_media_count(h, CTIL_MEDIA_COPY_PLANES, bytes);
	return 0;
}

/* a decode's or a flush's answer R for H: an output counted, a picture put into the guest's target when it was
 * not decoded there -> R, or CTIL_MEDIA_INVALID when the target is too small */
static int32_t media_given(uint32_t h, int32_t r)
{
	struct ctil_media_state *s = &CTIL_N(media);
	if (r > 0)
		s->frames[h]++;
	if (r > 0 && s->kind[h] == CTIL_MEDIA_KIND_PICTURE && s->target_ea[h] && !s->out_ea[0][h] && media_to_target(h) < 0)
		return CTIL_MEDIA_INVALID;
	return r;
}

/* a packet while the stream drains is refused: the drain's outputs would mix with the new packet's */
int32_t CTIL_N(host_media_decode)(uint32_t h, uint32_t n)
{
	int32_t r;
	if (!media_live(h) || n == 0 || n > CTIL_N(media).in_size[h] || CTIL_N(media).draining[h])
		return CTIL_MEDIA_INVALID;
	memset(CTIL_N(media).in[h] + n, 0, CTIL_MEDIA_PAD);
	r = CTIL_N(mediab_decode)(h, n);
	CTIL_N(media).packets[h]++;
	return media_given(h, r);
}

/* The end of H's stream (host-media-flush): what the decoder still holds (H.264's pictures kept for output
 * order) given one output a call, described and put into the guest's target as a decode's -> samples a channel
 * or 1, 0 when nothing is left (the output then described as none, and the stream takes packets again), or a
 * CTIL_MEDIA_ answer. From the first call until one answers 0 the stream drains: a decode is refused */
int32_t CTIL_N(host_media_flush)(uint32_t h)
{
	struct ctil_media_state *s = &CTIL_N(media);
	int32_t r;
	int p;
	if (!media_live(h))
		return CTIL_MEDIA_INVALID;
	r = CTIL_N(mediab_flush)(h);
	s->draining[h] = r != 0;
	if (r == 0) {
		s->width[h] = s->height[h] = s->samples[h] = 0;
		s->gpu_tex[h] = NULL;
		s->gpu_subres[h] = 0;
		s->gpu_fence_val[h] = 0;
		for (p = 0; p < CTIL_MEDIA_PLANES; p++) {
			s->plane[p][h] = NULL;
			s->pitch[p][h] = 0;
			s->out_ea[p][h] = 0;
		}
	}
	return media_given(h, r);
}

uint32_t CTIL_N(host_media_channels)(uint32_t h)
{
	return media_live(h) && CTIL_N(media).kind[h] == CTIL_MEDIA_KIND_AUDIO && CTIL_N(media).samples[h]
		? CTIL_N(media).channels[h] : 0;
}

static int32_t media_s16f(float f)
{
	float s = f * 32768.0f;
	return s >= 32767.0f ? 32767 : s <= -32768.0f ? -32768 : (int32_t)s;
}

static uint8_t media_picture_byte(const struct ctil_media_state *s, uint32_t h, uint32_t ch, uint32_t i)
{
	const struct ctil_media_layout *l = &ctil_media_layouts[s->layout[h] < CTIL_ML_COUNT ? s->layout[h] : 0];
	uint32_t w = s->width[h], hgt = s->height[h];
	if (ch == 8) {
		uint32_t cw = (w + 1u) >> 1, chh = (hgt + 1u) >> 1, nv_w = cw * 2u, y, x;
		if (!nv_w || !chh || (uint64_t)i >= (uint64_t)nv_w * chh)
			return 0;
		y = i / nv_w;
		x = i % nv_w;
		if (s->layout[h] == CTIL_ML_NV12)
			return s->plane[1][h] ? s->plane[1][h][(size_t)y * (size_t)s->pitch[1][h] + x] : 0;
		{
			const uint8_t *src = s->plane[1u + (x & 1u)][h];
			int32_t pitch = s->pitch[1u + (x & 1u)][h];
			uint32_t px = x >> 1, sy = l->log2_sy == 0 ? (y << 1) : y, sx = l->log2_sx == 0 ? (px << 1) : px;
			return src && pitch >= 0 ? src[(size_t)sy * (size_t)pitch + sx] : 0;
		}
	}
	if (ch < l->planes && s->plane[ch][h] && s->pitch[ch][h] >= 0) {
		uint32_t pw = (ch == 0 || ch == 3)
				      ? w * l->bytes
				      : ((w + (1u << l->log2_sx) - 1u) >> l->log2_sx) *
						(s->layout[h] == CTIL_ML_NV12 ? 2u : l->bytes);
		uint32_t ph = (ch == 0 || ch == 3) ? hgt : (hgt + (1u << l->log2_sy) - 1u) >> l->log2_sy;
		if (pw && ph && (uint64_t)i < (uint64_t)pw * ph)
			return s->plane[ch][h][(size_t)(i / pw) * (size_t)s->pitch[ch][h] + (i % pw)];
	}
	return 0;
}

/* sample I of channel CH (audio: -32768..32767; picture: ch 0..2 byte I of plane CH, ch 4..6 four packed LE
 * bytes of plane CH-4 starting at byte 4*I, ch 8 four packed LE NV12 chroma bytes starting at byte 4*I) */
int32_t CTIL_N(host_media_sample)(uint32_t h, uint32_t ch, uint32_t i)
{
	const struct ctil_media_state *s = &CTIL_N(media);
	const struct ctil_media_layout *l;
	const uint8_t *p;
	size_t at;
	if (!media_live(h))
		return 0;
	if (s->kind[h] == CTIL_MEDIA_KIND_PICTURE) {
		if (!s->width[h] || !s->height[h])
			return 0;
#ifdef CTIL_MEDIA_D3D12VIDEO
		if (!s->plane[0][h] && s->gpu_tex[h]) {
			if (CTIL_N(meddx12_readback)(h) < 0)
				return 0;
		}
#endif
#ifdef CTIL_MEDIA_GPU_MAP
		if (!s->plane[0][h]) {
			if (CTIL_N(mediab_map)(h) < 0)
				return 0;
		}
#endif
		if (ch <= 2)
			return (int32_t)media_picture_byte(s, h, ch, i);
		if ((ch >= 4 && ch <= 6) || ch == 8) {
			uint32_t pch = ch == 8 ? 8u : ch - 4u, k;
			uint64_t base = (uint64_t)i * 4u;
			uint32_t v = 0, w = s->width[h], hgt = s->height[h];
			const struct ctil_media_layout *ml =
				&ctil_media_layouts[s->layout[h] < CTIL_ML_COUNT ? s->layout[h] : 0];
			if (pch == 8u) {
				uint32_t cw = (w + 1u) >> 1, chh = (hgt + 1u) >> 1, nv_w = cw * 2u;
				if (nv_w && chh && base + 4u <= (uint64_t)nv_w * chh) {
					uint32_t y = (uint32_t)(base / nv_w), x = (uint32_t)(base % nv_w);
					if (x + 4u <= nv_w) {
						if (s->layout[h] == CTIL_ML_NV12) {
							const uint8_t *q;
							if (!s->plane[1][h] || s->pitch[1][h] < 0)
								return 0;
							q = s->plane[1][h] + (size_t)y * (size_t)s->pitch[1][h] + x;
							v = (uint32_t)q[0] | ((uint32_t)q[1] << 8) |
							    ((uint32_t)q[2] << 16) | ((uint32_t)q[3] << 24);
							return (int32_t)v;
						}
						if ((x & 1u) == 0 && s->plane[1][h] && s->plane[2][h] &&
						    s->pitch[1][h] >= 0 && s->pitch[2][h] >= 0) {
							uint32_t px = x >> 1;
							uint32_t sy = ml->log2_sy == 0 ? (y << 1) : y;
							uint32_t sx0 = ml->log2_sx == 0 ? (px << 1) : px;
							uint32_t sx1 = ml->log2_sx == 0 ? ((px + 1u) << 1) : (px + 1u);
							const uint8_t *pu = s->plane[1][h] + (size_t)sy * (size_t)s->pitch[1][h];
							const uint8_t *pv = s->plane[2][h] + (size_t)sy * (size_t)s->pitch[2][h];
							v = (uint32_t)pu[sx0] | ((uint32_t)pv[sx0] << 8) |
							    ((uint32_t)pu[sx1] << 16) | ((uint32_t)pv[sx1] << 24);
							return (int32_t)v;
						}
					}
				}
			} else if (pch < ml->planes && s->plane[pch][h] && s->pitch[pch][h] >= 0) {
				uint32_t pw = (pch == 0 || pch == 3)
						      ? w * ml->bytes
						      : ((w + (1u << ml->log2_sx) - 1u) >> ml->log2_sx) *
								(s->layout[h] == CTIL_ML_NV12 ? 2u : ml->bytes);
				uint32_t ph = (pch == 0 || pch == 3) ? hgt : (hgt + (1u << ml->log2_sy) - 1u) >> ml->log2_sy;
				if (pw && ph && base + 4u <= (uint64_t)pw * ph) {
					uint32_t y = (uint32_t)(base / pw), x = (uint32_t)(base % pw);
					if (x + 4u <= pw) {
						const uint8_t *q =
							s->plane[pch][h] + (size_t)y * (size_t)s->pitch[pch][h] + x;
						v = (uint32_t)q[0] | ((uint32_t)q[1] << 8) |
						    ((uint32_t)q[2] << 16) | ((uint32_t)q[3] << 24);
						return (int32_t)v;
					}
				}
			}
			for (k = 0; k < 4; k++) {
				if (base + k <= UINT32_MAX)
					v |= (uint32_t)media_picture_byte(s, h, pch, (uint32_t)(base + k)) << (8u * k);
			}
			return (int32_t)v;
		}
		return 0;
	}
	if (s->kind[h] != CTIL_MEDIA_KIND_AUDIO || i >= s->samples[h] || ch >= s->channels[h])
		return 0;
	l = &ctil_media_layouts[s->layout[h]];
	if (l->planes) {
		if (ch >= CTIL_MEDIA_PLANES)
			return 0;
		p = s->plane[ch][h];
		at = i;
	} else {
		p = s->plane[0][h];
		at = (size_t)i * s->channels[h] + ch;
	}
	if (!p)
		return 0;
	CTIL_N(media).copies[CTIL_MEDIA_COPY_SAMPLE][h]++;
	CTIL_N(media).copied[CTIL_MEDIA_COPY_SAMPLE][h] += 2;
	switch (s->layout[h]) {
	case CTIL_ML_S16:
	case CTIL_ML_S16P:
		return ((const int16_t *)p)[at];
	case CTIL_ML_S32:
	case CTIL_ML_S32P:
		return ((const int32_t *)p)[at] >> 16;
	case CTIL_ML_FLT:
	case CTIL_ML_FLTP:
		return media_s16f(((const float *)p)[at]);
	default:
		return 0;
	}
}

static int media_picture(uint32_t h)
{
	return media_live(h) && CTIL_N(media).kind[h] == CTIL_MEDIA_KIND_PICTURE && CTIL_N(media).width[h];
}

uint32_t CTIL_N(host_media_width)(uint32_t h)
{
	return media_picture(h) ? CTIL_N(media).width[h] : 0;
}

uint32_t CTIL_N(host_media_height)(uint32_t h)
{
	return media_picture(h) ? CTIL_N(media).height[h] : 0;
}

uint32_t CTIL_N(host_media_components)(uint32_t h)
{
	return media_picture(h) ? CTIL_N(media).components[h] : 0;
}

uint32_t CTIL_N(host_media_color)(uint32_t h)
{
	return media_picture(h) ? CTIL_N(media).color[h] : 0;
}

/* the picture as it is, where the format asked is a plane of it: grey (MEDIA-PIXEL-GREY) from a full-range Y
 * (a JPEG's: its luma is BT.601's of the full-range colour) -> 1 when done so */
static int media_plain(uint32_t h, uint8_t *dst, uint32_t pitch, uint32_t format)
{
	const struct ctil_media_state *s = &CTIL_N(media);
	uint32_t y, w = s->width[h];
	const uint8_t *src;
	uint8_t l = s->layout[h];
#ifdef CTIL_MEDIA_GPU_MAP
	if (!s->plane[0][h]) {
		if (CTIL_N(mediab_map)(h) < 0)
			return 0;
	}
#endif
	src = s->plane[0][h];
	if (format != 4 || s->range[h] != CTIL_MEDIA_RANGE_FULL || !src ||
	    !(l == CTIL_ML_GRAY8 || (l >= CTIL_ML_YUV420P && l <= CTIL_ML_YUV411P) || l == CTIL_ML_NV12))
		return 0;
	for (y = 0; y < s->height[h]; y++)
		memcpy(dst + (size_t)y * pitch, src + (ptrdiff_t)y * s->pitch[0][h], w);
	ctil_media_count(h, CTIL_MEDIA_COPY_PLAIN, (uint64_t)w * s->height[h]);
	return 1;
}

/* the bounce buffer: a converted picture on its way to guest memory that is not one span on the host; one,
 * grown to the largest picture, for every stream */
static uint8_t *media_bounce;
static size_t media_bounce_size;

int32_t CTIL_N(host_media_image)(uint32_t h, uint32_t ea, uint32_t pitch, uint32_t format)
{
	uint32_t bytes = format == 3 ? 3u : format == 4 ? 1u : 4u; /* a pixel's */
	uint32_t w, hgt, row_bytes;
	uint64_t span;
	uint8_t *p;
	int32_t r;
	if (!media_picture(h) || format < 1 || format > 4)
		return CTIL_MEDIA_INVALID;
	w = CTIL_N(media).width[h];
	hgt = CTIL_N(media).height[h];
	row_bytes = bytes * w;
	span = (uint64_t)pitch * (uint64_t)(hgt - 1) + row_bytes;
	if (pitch < row_bytes || (uint64_t)ea + span > ((uint64_t)1 << 32) || span > 0xFFFFFFFFull)
		return CTIL_MEDIA_INVALID;
	p = CTIL_N(mem_span)(ea, (uint32_t)span);
	if (p) {
		if (media_plain(h, p, pitch, format))
			return 0;
		r = CTIL_N(mediab_convert)(h, p, pitch, format);
		if (r == 0)
			ctil_media_count(h, CTIL_MEDIA_COPY_CONVERT, span);
		return r;
	}
	if (span > SIZE_MAX)
		return CTIL_MEDIA_INVALID;
	if (media_bounce_size < span) {
		uint8_t *b = realloc(media_bounce, (size_t)span);
		if (!b)
			return CTIL_MEDIA_INVALID;
		media_bounce = b;
		media_bounce_size = (size_t)span;
	}
	if (!media_plain(h, media_bounce, pitch, format)) {
		r = CTIL_N(mediab_convert)(h, media_bounce, pitch, format);
		if (r != 0)
			return r;
		ctil_media_count(h, CTIL_MEDIA_COPY_CONVERT, span);
	}
	{
		uint32_t y;
		for (y = 0; y < hgt; y++)
			CTIL_N(mem_copy_to)((uint32_t)(ea + (uint64_t)y * pitch), media_bounce + (size_t)y * pitch, row_bytes);
		ctil_media_count(h, CTIL_MEDIA_COPY_BOUNCE, (uint64_t)row_bytes * hgt);
	}
	return 0;
}

/* The guest's target for H's pictures: BYTES at EA, where it wants them as planar Y'CbCr (docs/media.md,
 * "Decoding into guest memory"); 0 bytes: none. The next decodes put each picture there, decoded into it where
 * the build lets the codec (media.h, ctil_media_direct_ok), else decoded into a slot and its planes copied ->
 * 0, or a CTIL_MEDIA_ answer */
int32_t CTIL_N(host_media_target)(uint32_t h, uint32_t ea, uint32_t bytes)
{
	if (!media_live(h) || CTIL_N(media).kind[h] != CTIL_MEDIA_KIND_PICTURE || (bytes && (ea == 0 || bytes > ((uint64_t)1 << 32) - ea)))
		return CTIL_MEDIA_INVALID;
	CTIL_N(media).target_ea[h] = bytes ? ea : 0;
	CTIL_N(media).target_bytes[h] = bytes;
	return 0;
}

/* plane P of H's output picture: its guest address, 0 when it is not in guest memory (no target) */
uint32_t CTIL_N(host_media_plane)(uint32_t h, uint32_t p)
{
	return media_live(h) && p < CTIL_MEDIA_PLANES ? CTIL_N(media).out_ea[p][h] : 0;
}

/* its rows' distance in bytes */
uint32_t CTIL_N(host_media_pitch)(uint32_t h, uint32_t p)
{
	return media_live(h) && p < CTIL_MEDIA_PLANES && CTIL_N(media).pitch[p][h] > 0 ? (uint32_t)CTIL_N(media).pitch[p][h] : 0;
}
