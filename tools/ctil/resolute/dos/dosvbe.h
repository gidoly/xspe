/* dosvbe.h - VESA VBE ModeInfoBlock RGB field parsing and pixel packing.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Parses the 256-byte VBE ModeInfoBlock [VBE3] RGB mask sizes and field positions
 * (LinRedMaskSize..LinBlueFieldPosition at +52..+57 for VBE 3.0+ linear framebuffers
 * when non-zero, else RedMaskSize..BlueFieldPosition at +31..+36; standard defaults
 * only when the BIOS reports 0/0/0 mask sizes) and packs RGBA (R in low byte) pixels
 * for 15-, 16-, 24-, and 32-bpp direct-colour modes.
 */
#ifndef CTIL_DOSVBE_H
#define CTIL_DOSVBE_H

#include <stddef.h>
#include <stdint.h>

enum {
	DOSVBE_OFF_BPP = 25,
	DOSVBE_OFF_RED_SIZE = 31,
	DOSVBE_OFF_RED_POS = 32,
	DOSVBE_OFF_GREEN_SIZE = 33,
	DOSVBE_OFF_GREEN_POS = 34,
	DOSVBE_OFF_BLUE_SIZE = 35,
	DOSVBE_OFF_BLUE_POS = 36,
	DOSVBE_OFF_LIN_RED_SIZE = 52,
	DOSVBE_OFF_LIN_RED_POS = 53,
	DOSVBE_OFF_LIN_GREEN_SIZE = 54,
	DOSVBE_OFF_LIN_GREEN_POS = 55,
	DOSVBE_OFF_LIN_BLUE_SIZE = 56,
	DOSVBE_OFF_LIN_BLUE_POS = 57
};

struct dosvbe_chan {
	uint8_t pos;
	uint8_t rshift;
	uint8_t lshift;
	uint8_t size;
	uint32_t mask;
};

struct dosvbe_fmt {
	uint32_t bpp;
	uint32_t bytes;
	struct dosvbe_chan r;
	struct dosvbe_chan g;
	struct dosvbe_chan b;
};

static inline void dosvbe_chan_set(struct dosvbe_chan *c, uint8_t size, uint8_t pos)
{
	uint8_t avail, bits;
	if (size == 0 || pos >= 32u) {
		c->pos = 0;
		c->rshift = 0;
		c->lshift = 0;
		c->size = 0;
		c->mask = 0;
		return;
	}
	avail = (uint8_t)(32u - pos);
	bits = size < avail ? size : avail;
	c->pos = pos;
	c->size = bits;
	if (bits <= 8u) {
		c->rshift = (uint8_t)(8u - bits);
		c->lshift = 0;
	} else {
		c->rshift = 0;
		c->lshift = (uint8_t)(bits - 8u);
	}
	c->mask = bits >= 32u ? 0xFFFFFFFFu : ((1u << bits) - 1u);
}

static inline void dosvbe_fmt_set(struct dosvbe_fmt *fmt, uint32_t bpp,
				  uint8_t r_size, uint8_t r_pos,
				  uint8_t g_size, uint8_t g_pos,
				  uint8_t b_size, uint8_t b_pos)
{
	fmt->bpp = bpp ? bpp : 32u;
	fmt->bytes = fmt->bpp == 32u ? 4u : (fmt->bpp == 24u ? 3u : 2u);
	dosvbe_chan_set(&fmt->r, r_size, r_pos);
	dosvbe_chan_set(&fmt->g, g_size, g_pos);
	dosvbe_chan_set(&fmt->b, b_size, b_pos);
}

/* Parse a 256-byte VBE ModeInfoBlock into FMT. Uses VBE 3.0 Lin* fields (+52..+57)
 * when LINEAR is non-zero, VBE_VER >= 0x0300, and their mask sizes are non-zero;
 * otherwise uses +31..+36. Falls back to standard RGB555/RGB565/BGRX888 defaults
 * only when the selected RGB mask sizes are 0/0/0. */
static inline void dosvbe_mode_fmt(struct dosvbe_fmt *fmt, const uint8_t *mode_info,
				   uint32_t bpp, uint16_t vbe_ver, int linear)
{
	uint8_t r_size = 0, r_pos = 0, g_size = 0, g_pos = 0, b_size = 0, b_pos = 0;

	if (mode_info != NULL) {
		if (bpp == 0)
			bpp = mode_info[DOSVBE_OFF_BPP];
		if (linear && vbe_ver >= 0x0300u &&
		    (mode_info[DOSVBE_OFF_LIN_RED_SIZE] |
		     mode_info[DOSVBE_OFF_LIN_GREEN_SIZE] |
		     mode_info[DOSVBE_OFF_LIN_BLUE_SIZE]) != 0) {
			r_size = mode_info[DOSVBE_OFF_LIN_RED_SIZE];
			r_pos = mode_info[DOSVBE_OFF_LIN_RED_POS];
			g_size = mode_info[DOSVBE_OFF_LIN_GREEN_SIZE];
			g_pos = mode_info[DOSVBE_OFF_LIN_GREEN_POS];
			b_size = mode_info[DOSVBE_OFF_LIN_BLUE_SIZE];
			b_pos = mode_info[DOSVBE_OFF_LIN_BLUE_POS];
		} else {
			r_size = mode_info[DOSVBE_OFF_RED_SIZE];
			r_pos = mode_info[DOSVBE_OFF_RED_POS];
			g_size = mode_info[DOSVBE_OFF_GREEN_SIZE];
			g_pos = mode_info[DOSVBE_OFF_GREEN_POS];
			b_size = mode_info[DOSVBE_OFF_BLUE_SIZE];
			b_pos = mode_info[DOSVBE_OFF_BLUE_POS];
		}
	}
	if ((r_size | g_size | b_size) == 0) {
		if (bpp == 15u) {
			r_size = 5u; r_pos = 10u;
			g_size = 5u; g_pos = 5u;
			b_size = 5u; b_pos = 0u;
		} else if (bpp == 16u) {
			r_size = 5u; r_pos = 11u;
			g_size = 6u; g_pos = 5u;
			b_size = 5u; b_pos = 0u;
		} else {
			r_size = 8u; r_pos = 16u;
			g_size = 8u; g_pos = 8u;
			b_size = 8u; b_pos = 0u;
		}
	}
	dosvbe_fmt_set(fmt, bpp, r_size, r_pos, g_size, g_pos, b_size, b_pos);
}

static inline uint32_t dosvbe_pack_chan(uint32_t val8, const struct dosvbe_chan *c)
{
	return ((((val8 >> c->rshift) << c->lshift) & c->mask) << c->pos);
}

static inline uint32_t dosvbe_pack(const struct dosvbe_fmt *fmt, uint32_t rgba)
{
	return dosvbe_pack_chan(rgba & 0xFFu, &fmt->r) |
	       dosvbe_pack_chan((rgba >> 8) & 0xFFu, &fmt->g) |
	       dosvbe_pack_chan((rgba >> 16) & 0xFFu, &fmt->b);
}

static inline void dosvbe_store(uint8_t *q, const struct dosvbe_fmt *fmt, uint32_t rgba)
{
	uint32_t px = dosvbe_pack(fmt, rgba);
	if (fmt->bytes == 4u) {
		*(uint32_t *)q = px;
	} else if (fmt->bytes == 3u) {
		q[0] = (uint8_t)px;
		q[1] = (uint8_t)(px >> 8);
		q[2] = (uint8_t)(px >> 16);
	} else {
		*(uint16_t *)q = (uint16_t)px;
	}
}

#endif
