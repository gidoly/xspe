/* winaudput.h - zero-copy inline sample store for the win32 resolute's direct-buffer audio hosts
 * (wasapi_low, wasapi_excl, ks_raw, waveout). No Windows headers here so win32.h can inline
 * HOST-AUDIO-STORE directly into the kit's C with zero overhead and zero extra buffer copies.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#ifndef XSPE_WINAUDPUT_H
#define XSPE_WINAUDPUT_H

#include <stdint.h>

#define WINAUD_FMT_S16 0   /* interleaved little-endian signed 16-bit PCM */
#define WINAUD_FMT_S24 1   /* interleaved little-endian packed 24-bit PCM (3 bytes/sample) */
#define WINAUD_FMT_S32 2   /* interleaved little-endian signed 32-bit PCM (s16 << 16) */
#define WINAUD_FMT_F32 3   /* interleaved little-endian IEEE 754 float32 (-1.0 .. 1.0) */

struct winaud_ring {
	void *cur;         /* active period buffer pointer handed out by host_audio_begin */
	uint32_t fmt;      /* WINAUD_FMT_* */
	uint32_t chans;    /* granted channel count (1, 2, or >2 with L/R in ch 0/1) */
};

static inline void winaud_ring_store(struct winaud_ring *g, uint32_t i, int32_t l, int32_t r)
{
	uint32_t ch = g->chans;
	uint32_t c;
	if (!g->cur)
		return;
	if (g->fmt == WINAUD_FMT_S16) {
		int16_t *p = (int16_t *)g->cur;
		if (ch == 2u) {
			p[2u * i] = (int16_t)l;
			p[2u * i + 1u] = (int16_t)r;
		} else if (ch == 1u) {
			p[i] = (int16_t)((l + r) >> 1);
		} else {
			p[i * ch] = (int16_t)l;
			p[i * ch + 1u] = (int16_t)r;
			for (c = 2u; c < ch; c++)
				p[i * ch + c] = 0;
		}
	} else if (g->fmt == WINAUD_FMT_F32) {
		float *p = (float *)g->cur;
		const float scale = 1.0f / 32768.0f;
		if (ch == 2u) {
			p[2u * i] = (float)l * scale;
			p[2u * i + 1u] = (float)r * scale;
		} else if (ch == 1u) {
			p[i] = (float)((l + r) >> 1) * scale;
		} else {
			p[i * ch] = (float)l * scale;
			p[i * ch + 1u] = (float)r * scale;
			for (c = 2u; c < ch; c++)
				p[i * ch + c] = 0.0f;
		}
	} else if (g->fmt == WINAUD_FMT_S32) {
		int32_t *p = (int32_t *)g->cur;
		if (ch == 2u) {
			p[2u * i] = (int32_t)((uint32_t)l << 16);
			p[2u * i + 1u] = (int32_t)((uint32_t)r << 16);
		} else if (ch == 1u) {
			p[i] = (int32_t)((uint32_t)((l + r) >> 1) << 16);
		} else {
			p[i * ch] = (int32_t)((uint32_t)l << 16);
			p[i * ch + 1u] = (int32_t)((uint32_t)r << 16);
			for (c = 2u; c < ch; c++)
				p[i * ch + c] = 0;
		}
	} else {
		/* WINAUD_FMT_S24: packed 3-byte little-endian PCM, s16 placed in high 16 bits */
		uint8_t *p = (uint8_t *)g->cur + (size_t)i * ch * 3u;
		if (ch == 1u) {
			uint32_t u = (uint32_t)((l + r) >> 1) << 8;
			p[0] = (uint8_t)u;
			p[1] = (uint8_t)(u >> 8);
			p[2] = (uint8_t)(u >> 16);
		} else {
			uint32_t ul = (uint32_t)l << 8;
			uint32_t ur = (uint32_t)r << 8;
			p[0] = (uint8_t)ul;
			p[1] = (uint8_t)(ul >> 8);
			p[2] = (uint8_t)(ul >> 16);
			p[3] = (uint8_t)ur;
			p[4] = (uint8_t)(ur >> 8);
			p[5] = (uint8_t)(ur >> 16);
			for (c = 2u; c < ch; c++) {
				p[3u * c] = 0;
				p[3u * c + 1u] = 0;
				p[3u * c + 2u] = 0;
			}
		}
	}
}

#endif
