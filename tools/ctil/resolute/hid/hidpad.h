/* hidpad.h - shared USB HID 1.11 gamepad axis, trigger, hat, and button mapping helpers [HID-111] [HID-UT].
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Shared by raw HID input back ends across operating systems (Linux unix/hidraw.c, macOS unix/iokit.c,
 * and Windows win32/hidraw.c) so vendor button layouts, hat switch decoding, and signed/unsigned axis
 * scaling live in one place.
 */
#ifndef CTIL_HIDPAD_H
#define CTIL_HIDPAD_H

#include <stdint.h>

#include "hid.h"

static inline int32_t ctil_hid_sign_extend(uint32_t raw, uint8_t bit_size, int32_t lmin)
{
	if (lmin < 0 && bit_size > 0 && bit_size < 32) {
		uint32_t sign = 1u << (bit_size - 1u);
		if (raw & sign)
			raw |= ~(sign - 1u);
	}
	return (int32_t)raw;
}

static inline int64_t ctil_hid_effective_max(int32_t lmin, int32_t lmax, uint8_t bit_size)
{
	if (lmin >= 0 && lmax < lmin && bit_size > 0 && bit_size <= 31)
		return (int64_t)((1u << bit_size) - 1u);
	if (lmin == 0 && lmax == -1 && bit_size == 32)
		return 0xFFFFFFFFLL;
	return (int64_t)lmax;
}

static inline int16_t ctil_hid_scale_axis_i64(int64_t v, int64_t lmin, int64_t lmax)
{
	int64_t span = lmax - lmin;
	int64_t scaled;
	if (span <= 0)
		return 0;
	if (v < lmin)
		v = lmin;
	if (v > lmax)
		v = lmax;
	scaled = ((v - lmin) * 65535LL + span / 2) / span - 32768LL;
	if (scaled < -32768LL)
		scaled = -32768LL;
	if (scaled > 32767LL)
		scaled = 32767LL;
	return (int16_t)scaled;
}

static inline int16_t ctil_hid_scale_trigger_i64(int64_t v, int64_t lmin, int64_t lmax)
{
	int64_t span = lmax - lmin;
	int64_t scaled;
	if (span <= 0)
		return 0;
	if (v < lmin)
		v = lmin;
	if (v > lmax)
		v = lmax;
	scaled = ((v - lmin) * 32767LL) / span;
	if (scaled < 0)
		scaled = 0;
	if (scaled > 32767LL)
		scaled = 32767LL;
	return (int16_t)scaled;
}

static inline int16_t ctil_hid_scale_axis(uint32_t raw, int32_t lmin, int32_t lmax, uint8_t bit_size)
{
	int64_t emax = ctil_hid_effective_max(lmin, lmax, bit_size);
	int64_t v = (lmin < 0) ? (int64_t)ctil_hid_sign_extend(raw, bit_size, lmin) : (int64_t)raw;
	return ctil_hid_scale_axis_i64(v, (int64_t)lmin, emax);
}

static inline int16_t ctil_hid_scale_trigger(uint32_t raw, int32_t lmin, int32_t lmax, uint8_t bit_size)
{
	int64_t emax = ctil_hid_effective_max(lmin, lmax, bit_size);
	int64_t v = (lmin < 0) ? (int64_t)ctil_hid_sign_extend(raw, bit_size, lmin) : (int64_t)raw;
	return ctil_hid_scale_trigger_i64(v, (int64_t)lmin, emax);
}

static inline uint32_t ctil_hid_map_hat(int32_t v, int32_t lmin, int32_t lmax)
{
	static const uint32_t dir8[8] = {
		CTIL_HID_UP,
		CTIL_HID_UP | CTIL_HID_RIGHT,
		CTIL_HID_RIGHT,
		CTIL_HID_DOWN | CTIL_HID_RIGHT,
		CTIL_HID_DOWN,
		CTIL_HID_DOWN | CTIL_HID_LEFT,
		CTIL_HID_LEFT,
		CTIL_HID_UP | CTIL_HID_LEFT,
	};
	static const uint32_t dir4[4] = {
		CTIL_HID_UP, CTIL_HID_RIGHT, CTIL_HID_DOWN, CTIL_HID_LEFT,
	};
	int32_t span = lmax - lmin;
	if (v < lmin || v > lmax)
		return 0;
	if (span == 7)
		return dir8[v - lmin];
	if (span == 3)
		return dir4[v - lmin];
	return 0;
}

/* Which order a pad numbers its Button usages in. Three are known:
   SONY     Square Cross Circle Triangle first, by the maker's vendor id.
   ANDROID  fifteen in a row, A B C X Y Z L1 R1 L2 R2 SELECT START MODE L3 R3. A Game Pad's usage n is Linux's key
            BTN_GAMEPAD + n - 1 [LINUX-HIDINPUT], and Android names those keys in this order [ANDROID-KL]; its
            compatibility document asks usages 1, 2, 4, 5, 7, 8, 14 and 15 for A, B, X, Y, L1, R1, L3 and R3
            [ANDROID-CDD]. Taken when a Game Pad declares exactly the usages 1 to 15.
   GENERIC  every other pad. */
enum { CTIL_HID_ORDER_GENERIC, CTIL_HID_ORDER_SONY, CTIL_HID_ORDER_ANDROID };

/* SEEN, the Button usages a pad declares (bit n - 1 for usage n, bit 15 for any above 15), with PAGE:USAGE added */
static inline uint16_t ctil_hid_button_seen(uint16_t seen, uint16_t page, uint16_t usage)
{
	if (page != 0x09u || usage == 0u)
		return seen;
	return (uint16_t)(seen | (1u << (usage <= 15u ? usage - 1u : 15u)));
}

/* the order of a pad of VID; GAMEPAD: its application collection is Game Pad (01h:05h); SEEN as above */
static inline int ctil_hid_button_order(uint16_t vid, int gamepad, uint16_t seen)
{
	if (vid == 0x054Cu)
		return CTIL_HID_ORDER_SONY;
	return gamepad && seen == 0x7FFFu ? CTIL_HID_ORDER_ANDROID : CTIL_HID_ORDER_GENERIC;
}

static inline uint32_t ctil_hid_button_mask(int order, uint16_t page, uint16_t usage)
{
	static const uint32_t map[3][15] = {
		[CTIL_HID_ORDER_GENERIC] = {
			CTIL_HID_SOUTH, CTIL_HID_EAST, CTIL_HID_WEST, CTIL_HID_NORTH,
			CTIL_HID_L1, CTIL_HID_R1, CTIL_HID_L2, CTIL_HID_R2,
			CTIL_HID_SELECT, CTIL_HID_START, CTIL_HID_L3, CTIL_HID_R3,
			CTIL_HID_HOME, CTIL_HID_MISC1, 0,
		},
		[CTIL_HID_ORDER_SONY] = {
			CTIL_HID_WEST, CTIL_HID_SOUTH, CTIL_HID_EAST, CTIL_HID_NORTH,
			CTIL_HID_L1, CTIL_HID_R1, CTIL_HID_L2, CTIL_HID_R2,
			CTIL_HID_SELECT, CTIL_HID_START, CTIL_HID_L3, CTIL_HID_R3,
			CTIL_HID_HOME, CTIL_HID_MISC1, 0,
		},
		[CTIL_HID_ORDER_ANDROID] = {
			CTIL_HID_SOUTH, CTIL_HID_EAST, 0, CTIL_HID_WEST, CTIL_HID_NORTH, 0,
			CTIL_HID_L1, CTIL_HID_R1, CTIL_HID_L2, CTIL_HID_R2,
			CTIL_HID_SELECT, CTIL_HID_START, CTIL_HID_HOME, CTIL_HID_L3, CTIL_HID_R3,
		},
	};
	if (page == 0x09u && usage >= 1u && usage <= 15u)
		return map[order][usage - 1u];
	if (page == 0x01u) {
		if (usage == 0x90u) return CTIL_HID_UP;
		if (usage == 0x91u) return CTIL_HID_DOWN;
		if (usage == 0x92u) return CTIL_HID_RIGHT;
		if (usage == 0x93u) return CTIL_HID_LEFT;
	}
	if (page == 0x0Cu) {
		if (usage == 0x223u) return CTIL_HID_HOME;
		if (usage == 0x224u) return CTIL_HID_SELECT;
	}
	return 0;
}

#endif
