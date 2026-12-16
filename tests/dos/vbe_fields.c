/* vbe_fields.c - unit tests for VESA VBE ModeInfoBlock RGB field parsing and pixel packing.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Covers dosvbe.h and screen.h (CTIL_DOS_VBE) for 15-, 16-, 24-, and 32-bpp modes:
 * standard RGB555/RGB565, BGR555/BGR565, 15-bit format in 16-bpp mode, asymmetric/custom
 * mask positions, VBE 3.0 Lin* fields vs banked/VBE 2.0 base fields, 0/0/0 BIOS mask
 * fallback, and out-of-range mask/position guards.
 */
#include <stdio.h>
#include <string.h>

#define CTIL_DOS_VBE 1
#define CTIL_SCREENS 1
#define CTIL_PREFIX t_

#include "dosvbe.h"
#include "screen.h"

struct ctil_screen CTIL_N(scr);

void CTIL_N(scr_put_far)(uint32_t i, uint32_t rgba)
{
	(void)i;
	(void)rgba;
}

static int fails;

static void check_u32(const char *name, uint32_t got, uint32_t want)
{
	if (got != want) {
		printf("FAIL %s: got 0x%08X, want 0x%08X\n", name, got, want);
		fails++;
	}
}

static void check_u8(const char *name, uint8_t got, uint8_t want)
{
	if (got != want) {
		printf("FAIL %s: got 0x%02X, want 0x%02X\n", name, got, want);
		fails++;
	}
}

static void set_base_fields(uint8_t info[256], uint8_t bpp,
			    uint8_t rs, uint8_t rp, uint8_t gs, uint8_t gp, uint8_t bs, uint8_t bp)
{
	memset(info, 0, 256);
	info[DOSVBE_OFF_BPP] = bpp;
	info[DOSVBE_OFF_RED_SIZE] = rs;
	info[DOSVBE_OFF_RED_POS] = rp;
	info[DOSVBE_OFF_GREEN_SIZE] = gs;
	info[DOSVBE_OFF_GREEN_POS] = gp;
	info[DOSVBE_OFF_BLUE_SIZE] = bs;
	info[DOSVBE_OFF_BLUE_POS] = bp;
}

static void set_lin_fields(uint8_t info[256],
			   uint8_t rs, uint8_t rp, uint8_t gs, uint8_t gp, uint8_t bs, uint8_t bp)
{
	info[DOSVBE_OFF_LIN_RED_SIZE] = rs;
	info[DOSVBE_OFF_LIN_RED_POS] = rp;
	info[DOSVBE_OFF_LIN_GREEN_SIZE] = gs;
	info[DOSVBE_OFF_LIN_GREEN_POS] = gp;
	info[DOSVBE_OFF_LIN_BLUE_SIZE] = bs;
	info[DOSVBE_OFF_LIN_BLUE_POS] = bp;
}

/* RGBA helper: R in low byte, G in byte 1, B in byte 2, A in high byte */
static uint32_t rgba(uint8_t r, uint8_t g, uint8_t b, uint8_t a)
{
	return (uint32_t)r | ((uint32_t)g << 8) | ((uint32_t)b << 16) | ((uint32_t)a << 24);
}

int main(void)
{
	uint8_t info[256];
	struct dosvbe_fmt fmt;
	uint8_t fb[16];
	uint32_t px;

	/* 1. Standard RGB555: 5:5:5 @ 10/5/0 */
	set_base_fields(info, 15, 5, 10, 5, 5, 5, 0);
	dosvbe_mode_fmt(&fmt, info, 15, 0x0200, 1);
	check_u32("rgb555 bytes", fmt.bytes, 2u);
	px = rgba(0xF8, 0xA8, 0x38, 0xFF); /* R=31 (0x1F), G=21 (0x15), B=7 (0x07) */
	check_u32("rgb555 pack", dosvbe_pack(&fmt, px), (0x1Fu << 10) | (0x15u << 5) | 0x07u);

	/* 2. Standard RGB565: 5:6:5 @ 11/5/0 */
	set_base_fields(info, 16, 5, 11, 6, 5, 5, 0);
	dosvbe_mode_fmt(&fmt, info, 16, 0x0200, 1);
	check_u32("rgb565 bytes", fmt.bytes, 2u);
	px = rgba(0xF8, 0xFC, 0x38, 0xFF); /* R=31 (0x1F), G=63 (0x3F), B=7 (0x07) */
	check_u32("rgb565 pack", dosvbe_pack(&fmt, px), (0x1Fu << 11) | (0x3Fu << 5) | 0x07u);

	/* 3. BIOS reports bpp=16 with 5:5:5 @ 10/5/0 (15-bit colour inside 16-bpp pixels) */
	set_base_fields(info, 16, 5, 10, 5, 5, 5, 0);
	dosvbe_mode_fmt(&fmt, info, 16, 0x0200, 1);
	check_u32("16bpp-as-555 bytes", fmt.bytes, 2u);
	check_u32("16bpp-as-555 red", dosvbe_pack(&fmt, rgba(0xFF, 0x00, 0x00, 0xFF)), 0x1Fu << 10);
	check_u32("16bpp-as-555 green", dosvbe_pack(&fmt, rgba(0x00, 0xFF, 0x00, 0xFF)), 0x1Fu << 5);
	check_u32("16bpp-as-555 blue", dosvbe_pack(&fmt, rgba(0x00, 0x00, 0xFF, 0xFF)), 0x1Fu);

	/* 4. BGR555: 5:5:5 @ 0/5/10 */
	set_base_fields(info, 15, 5, 0, 5, 5, 5, 10);
	dosvbe_mode_fmt(&fmt, info, 15, 0x0200, 1);
	check_u32("bgr555 pack", dosvbe_pack(&fmt, rgba(0xF8, 0xA8, 0x38, 0xFF)), (0x07u << 10) | (0x15u << 5) | 0x1Fu);

	/* 5. BGR565: 5:6:5 @ 0/5/11 */
	set_base_fields(info, 16, 5, 0, 6, 5, 5, 11);
	dosvbe_mode_fmt(&fmt, info, 16, 0x0200, 1);
	check_u32("bgr565 pack", dosvbe_pack(&fmt, rgba(0xF8, 0xFC, 0x38, 0xFF)), (0x07u << 11) | (0x3Fu << 5) | 0x1Fu);

	/* 6. Asymmetric / custom mask positions */
	/* 5:5:6 @ 11/6/0 (6-bit blue at low bits) */
	set_base_fields(info, 16, 5, 11, 5, 6, 6, 0);
	dosvbe_mode_fmt(&fmt, info, 16, 0x0200, 1);
	check_u32("556 custom pack", dosvbe_pack(&fmt, rgba(0x80, 0x40, 0xFC, 0xFF)),
		  (0x10u << 11) | (0x08u << 6) | 0x3Fu);

	/* 6:5:5 @ 10/5/0 (6-bit red) */
	set_base_fields(info, 16, 6, 10, 5, 5, 5, 0);
	dosvbe_mode_fmt(&fmt, info, 16, 0x0200, 1);
	check_u32("655 custom pack", dosvbe_pack(&fmt, rgba(0xFC, 0x80, 0x08, 0xFF)),
		  (0x3Fu << 10) | (0x10u << 5) | 0x01u);

	/* 4:4:4 @ 8/4/0 */
	set_base_fields(info, 16, 4, 8, 4, 4, 4, 0);
	dosvbe_mode_fmt(&fmt, info, 16, 0x0200, 1);
	check_u32("444 custom pack", dosvbe_pack(&fmt, rgba(0xA0, 0xB0, 0xC0, 0xFF)),
		  (0xAu << 8) | (0xBu << 4) | 0xCu);

	/* 7. VBE 3.0 Lin* fields (+52..+57) vs base (+31..+36) */
	set_base_fields(info, 16, 5, 11, 6, 5, 5, 0); /* banked: RGB565 */
	set_lin_fields(info, 5, 0, 5, 5, 5, 10);      /* LFB: BGR555 */
	/* VBE 3.0 linear -> uses Lin* (BGR555) */
	dosvbe_mode_fmt(&fmt, info, 16, 0x0300, 1);
	check_u32("vbe3 linear uses Lin*", dosvbe_pack(&fmt, rgba(0xFF, 0x00, 0x00, 0xFF)), 0x1Fu);
	/* VBE 3.0 banked -> uses base (RGB565) */
	dosvbe_mode_fmt(&fmt, info, 16, 0x0300, 0);
	check_u32("vbe3 banked uses base", dosvbe_pack(&fmt, rgba(0xFF, 0x00, 0x00, 0xFF)), 0x1Fu << 11);
	/* VBE 2.0 linear -> ignores +52..+57 and uses base (RGB565) */
	dosvbe_mode_fmt(&fmt, info, 16, 0x0200, 1);
	check_u32("vbe2 linear ignores Lin*", dosvbe_pack(&fmt, rgba(0xFF, 0x00, 0x00, 0xFF)), 0x1Fu << 11);
	/* VBE 3.0 linear with 0/0/0 Lin* -> falls back to base (+31..+36) */
	set_lin_fields(info, 0, 0, 0, 0, 0, 0);
	set_base_fields(info, 16, 5, 0, 6, 5, 5, 11);
	dosvbe_mode_fmt(&fmt, info, 16, 0x0300, 1);
	check_u32("vbe3 zero Lin* falls back to base", dosvbe_pack(&fmt, rgba(0xFF, 0x00, 0x00, 0xFF)), 0x1Fu);

	/* 8. 0/0/0 BIOS mask fallback for 15, 16, 24, 32 bpp and NULL ModeInfoBlock */
	set_base_fields(info, 15, 0, 0, 0, 0, 0, 0);
	dosvbe_mode_fmt(&fmt, info, 15, 0x0200, 1);
	check_u32("zero-mask 15bpp fallback", dosvbe_pack(&fmt, rgba(0xF8, 0xA8, 0x38, 0xFF)),
		  (0x1Fu << 10) | (0x15u << 5) | 0x07u);

	set_base_fields(info, 16, 0, 0, 0, 0, 0, 0);
	dosvbe_mode_fmt(&fmt, info, 16, 0x0200, 1);
	check_u32("zero-mask 16bpp fallback", dosvbe_pack(&fmt, rgba(0xF8, 0xFC, 0x38, 0xFF)),
		  (0x1Fu << 11) | (0x3Fu << 5) | 0x07u);

	set_base_fields(info, 32, 0, 0, 0, 0, 0, 0);
	dosvbe_mode_fmt(&fmt, info, 32, 0x0200, 1);
	check_u32("zero-mask 32bpp fallback", dosvbe_pack(&fmt, rgba(0x12, 0x34, 0x56, 0xFF)), 0x00123456u);

	dosvbe_mode_fmt(&fmt, NULL, 16, 0, 1);
	check_u32("null info 16bpp fallback", dosvbe_pack(&fmt, rgba(0xF8, 0xFC, 0x38, 0xFF)),
		  (0x1Fu << 11) | (0x3Fu << 5) | 0x07u);

	/* 9. 24-bpp and 32-bpp custom field positions + byte stores */
	set_base_fields(info, 32, 8, 0, 8, 8, 8, 16); /* RGBX (R low) */
	dosvbe_mode_fmt(&fmt, info, 32, 0x0200, 1);
	check_u32("32bpp bytes", fmt.bytes, 4u);
	check_u32("32bpp rgbx pack", dosvbe_pack(&fmt, rgba(0x12, 0x34, 0x56, 0xFF)), 0x00563412u);

	set_base_fields(info, 32, 8, 24, 8, 16, 8, 8); /* XBGR in LE word */
	dosvbe_mode_fmt(&fmt, info, 32, 0x0200, 1);
	check_u32("32bpp xbgr pack", dosvbe_pack(&fmt, rgba(0x12, 0x34, 0x56, 0xFF)), 0x12345600u);

	set_base_fields(info, 24, 8, 0, 8, 8, 8, 16); /* 24-bpp RGB */
	dosvbe_mode_fmt(&fmt, info, 24, 0x0200, 1);
	check_u32("24bpp bytes", fmt.bytes, 3u);
	memset(fb, 0xAA, sizeof fb);
	dosvbe_store(fb, &fmt, rgba(0x12, 0x34, 0x56, 0xFF));
	check_u8("24bpp byte 0", fb[0], 0x12u);
	check_u8("24bpp byte 1", fb[1], 0x34u);
	check_u8("24bpp byte 2", fb[2], 0x56u);
	check_u8("24bpp sentinel byte 3", fb[3], 0xAAu);

	/* 10. Out-of-range mask/position safety (no UB) */
	set_base_fields(info, 32, 8, 32, 8, 28, 32, 0);
	dosvbe_mode_fmt(&fmt, info, 32, 0x0200, 1);
	check_u32("oob pos>=32 & clamped size", dosvbe_pack(&fmt, rgba(0xFF, 0xA0, 0x05, 0xFF)),
		  (0x0Au << 28) | (0x05u << 24));

	/* 11. End-to-end screen.h host_scr_put with BGR565 format */
	memset(&CTIL_N(scr), 0, sizeof CTIL_N(scr));
	memset(fb, 0, sizeof fb);
	set_base_fields(info, 16, 5, 0, 6, 5, 5, 11);
	dosvbe_mode_fmt(&CTIL_N(scr).vbe, info, 16, 0x0200, 1);
	CTIL_N(scr).split = 1;
	CTIL_N(scr).width = 2;
	CTIL_N(scr).height = 2;
	CTIL_N(scr).bpp = 16;
	CTIL_N(scr).span[0].x = 0;
	CTIL_N(scr).span[0].y = 0;
	CTIL_N(scr).span[0].w = 2;
	CTIL_N(scr).span[0].h = 2;
	CTIL_N(scr).span[0].pitch = 4;
	CTIL_N(scr).span[0].dst = fb;
	CTIL_N(host_scr_put)(0, rgba(0xF8, 0x00, 0x00, 0xFF)); /* red -> 0x001F */
	CTIL_N(host_scr_put)(3, rgba(0x00, 0x00, 0xF8, 0xFF)); /* blue -> 0xF800 */
	check_u32("screen.h put(0) bgr565", (uint32_t)(fb[0] | ((uint32_t)fb[1] << 8)), 0x001Fu);
	check_u32("screen.h put(3) bgr565", (uint32_t)(fb[6] | ((uint32_t)fb[7] << 8)), 0xF800u);

	printf("dos_vbe_fields: %s\n", fails ? "FAIL" : "PASS");
	return fails != 0;
}
