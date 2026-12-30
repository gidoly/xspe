/* hidwin32.c - unit tests for Win32 rawinput, direct-linked XInput, and dynamic-DLL XInput.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#ifndef CTIL_PREFIX
#define CTIL_PREFIX t_
#endif
#include "ctilrt.h"
#include "hid.h"
#include "../window/window.h"

static uint64_t mock_now = 1000000ull;
static unsigned mock_now_calls;

uint64_t CTIL_N(win_now_ns)(void)
{
	mock_now_calls++;
	return mock_now;
}

void *CTIL_N(win_native)(uint32_t w, uint32_t what)
{
	(void)w;
	(void)what;
	return NULL;
}

int CTIL_N(win_point)(uint32_t w, uint32_t x, uint32_t y, uint32_t ww, uint32_t wh, uint32_t *nx, uint32_t *ny)
{
	(void)w;
	(void)x;
	(void)y;
	(void)ww;
	(void)wh;
	(void)nx;
	(void)ny;
	return -1;
}

#ifndef CTIL_INPUT_EXTERN
#define CTIL_INPUT_EXTERN
#endif

#if !defined(TEST_LINK_XINPUT)
#include "../win32/hidraw.c"
#ifdef CTIL_XINPUT
#include "../win32/hidxinput.c"
#endif
#endif
#include "../hid/hid.c"

static int failed;
#define CHECK(c, ...) do { if (!(c)) { printf("FAIL %s:%d: ", __FILE__, __LINE__); printf(__VA_ARGS__); \
	printf("\n"); failed++; } } while (0)

#if defined(TEST_RAW_ONLY)

int main(void)
{
	uint32_t d = 0;
	int16_t ax[6];
	uint64_t sample;

	CTIL_N(hidb_pump)();
	CHECK(mock_now_calls == 0, "rawinput pump called win_now_ns (%u times)", mock_now_calls);
	CHECK(CTIL_N(hidb_pad)(0, &d, ax) == 0 && d == 0, "rawinput slot 0 failed");
	CHECK(CTIL_N(hidb_pad)(1, &d, ax) == -1 && d == 0, "rawinput slot 1 connected");
	CHECK(CTIL_N(hidb_pad)(4, &d, ax) == -1 && d == 0, "rawinput slot 4 connected");

	/* Slot 0 uses keyboard-as-pad and keyboard timestamp only. */
	kb_down[0x28] = 1;
	kb_down[0x1A] = 1;
	__atomic_store_n(&stamp, 2500000ull, __ATOMIC_RELEASE);
	sample = CTIL_N(host_hid_sample)(0);
	CHECK((sample >> 32 & 1) == 1 && (sample & 0xFFFFFFFFu) == CTIL_HID_START,
	      "rawinput sample(0) = 0x%llx", (unsigned long long)sample);
	CHECK(CTIL_N(host_hid_axis)(0, 1) == -32768, "rawinput ax1 = %d", CTIL_N(host_hid_axis)(0, 1));
	CHECK(CTIL_N(host_hid_stamp)(0) == 2500000ull, "rawinput stamp(0) = %llu",
	      (unsigned long long)CTIL_N(host_hid_stamp)(0));
	CHECK(CTIL_N(hidb_stamp)(1) == 0, "rawinput stamp(1) nonzero");
	kb_down[0x28] = 0;
	kb_down[0x1A] = 0;

	/* Pointer kind: mouse vs touch signature (GetMessageExtraInfo / RAWMOUSE.ulExtraInformation) and WM_POINTER. */
	CHECK(win_extra_is_touch(0u) == 0, "mouse extra 0 misclassified as touch");
	CHECK(win_extra_is_touch(0xFF515700u) == 0, "pen extra misclassified as touch");
	CHECK(win_extra_is_touch(0xFF515780u) == 1, "touch extra 0xFF515780 not detected");
	CHECK(win_extra_is_touch(0xFF515781u) == 1, "touch extra 0xFF515781 not detected");

	win_mouse_button_update(0, 1, 0u, 3000000ull);
	CHECK(buttons == 1u && touch_buttons == 0u, "mouse click set touch_buttons=0x%x", touch_buttons);
	win_mouse_button_update(0, 0, 0u, 3100000ull);
	CHECK(buttons == 0u && touch_buttons == 0u, "mouse release left buttons=0x%x", buttons);

	win_mouse_button_update(0, 1, 0xFF515781u, 3200000ull);
	CHECK(buttons == 1u && touch_buttons == 1u, "touch extra did not set touch_buttons");
	win_mouse_button_update(0, 0, 0xFF515781u, 3300000ull);
	CHECK(buttons == 0u && touch_buttons == 0u, "touch extra release left state dirty");

	CTIL_N(winraw_pointer)(42u, 1, 1, 3400000ull);
	CHECK(buttons == 1u && touch_buttons == 1u && touch_pid == 42u, "WM_POINTER touch down failed");
	CTIL_N(winraw_pointer)(42u, 0, 1, 3500000ull);
	CHECK(buttons == 0u && touch_buttons == 0u && touch_pid == 0u, "WM_POINTER touch up failed");

	/* Lost focus (WM_KILLFOCUS -> winraw_blur) releases held mouse buttons, touch contacts, and keys. */
	{
		uint32_t ev = 0, got_a = 0, got_shift = 0;
		while (CTIL_N(hidb_key_event)(&ev) == 0)
			;
		win_mouse_button_update(0, 1, 0u, 4000000ull);
		win_mouse_button_update(1, 1, 0u, 4000000ull);
		key(0x04, 1, 4000000ull); /* A */
		key(0xE1, 1, 4000000ull); /* Left Shift */
		while (CTIL_N(hidb_key_event)(&ev) == 0)
			;
		CHECK(buttons == 3u && kb_down[0x04] == 1 && kb_down[0xE1] == 1 && kb_mods == 2u,
		      "pre-blur state wrong: b=%u a=%u sh=%u mods=%u", buttons, kb_down[0x04], kb_down[0xE1], kb_mods);
		CTIL_N(winraw_blur)(4500000ull);
		CHECK(buttons == 0u && touch_buttons == 0u && touch_pid == 0u,
		      "blur left buttons=%u touch=%u pid=%u", buttons, touch_buttons, touch_pid);
		CHECK(kb_down[0x04] == 0 && kb_down[0xE1] == 0 && kb_mods == 0u,
		      "blur left keys held: a=%u sh=%u mods=%u", kb_down[0x04], kb_down[0xE1], kb_mods);
		while (CTIL_N(hidb_key_event)(&ev) == 0) {
			CHECK(((ev >> 16) & 1u) == 0u, "blur queued key-down event 0x%x", ev);
			if ((ev & 0xFFFFu) == 0x04u)
				got_a++;
			if ((ev & 0xFFFFu) == 0xE1u)
				got_shift++;
		}
		CHECK(got_a == 1u && got_shift == 1u, "blur release events: a=%u shift=%u", got_a, got_shift);
	}

	/* Single-window centering in cursor monitor's work area (primary, secondary +/-, oversized clamp). */
	{
		int32_t cx = 0, cy = 0;
		ctil_win_center_in_work_area(0, 0, 1920, 1040, 1296, 759, &cx, &cy);
		CHECK(cx == 312 && cy == 140, "primary center got (%d,%d), want (312,140)", cx, cy);
		ctil_win_center_in_work_area(1920, 0, 3840, 1040, 1280, 720, &cx, &cy);
		CHECK(cx == 2240 && cy == 160, "right monitor center got (%d,%d), want (2240,160)", cx, cy);
		ctil_win_center_in_work_area(-1920, 0, 0, 1080, 1280, 720, &cx, &cy);
		CHECK(cx == -1600 && cy == 180, "left monitor center got (%d,%d), want (-1600,180)", cx, cy);
		ctil_win_center_in_work_area(100, 50, 900, 650, 1280, 720, &cx, &cy);
		CHECK(cx == 100 && cy == 50, "oversized window clamp got (%d,%d), want (100,50)", cx, cy);
	}

	printf("hid_win32_rawinput: %s\n", failed ? "FAILED" : "ok");
	return failed != 0;
}

#elif defined(TEST_RAWINPUT_HID)

static HIDP_VALUE_CAPS make_vcap(USAGE page, USAGE usage, LONG lmin, LONG lmax, USHORT bits)
{
	HIDP_VALUE_CAPS vc;
	memset(&vc, 0, sizeof vc);
	vc.UsagePage = page;
	vc.IsRange = FALSE;
	vc.NotRange.Usage = usage;
	vc.LogicalMin = lmin;
	vc.LogicalMax = lmax;
	vc.BitSize = bits;
	return vc;
}

static HIDP_BUTTON_CAPS make_bcap_range(USAGE page, USAGE umin, USAGE umax)
{
	HIDP_BUTTON_CAPS bc;
	memset(&bc, 0, sizeof bc);
	bc.UsagePage = page;
	bc.IsRange = TRUE;
	bc.Range.UsageMin = umin;
	bc.Range.UsageMax = umax;
	return bc;
}

static HIDP_BUTTON_CAPS make_bcap_single(USAGE page, USAGE usage)
{
	HIDP_BUTTON_CAPS bc;
	memset(&bc, 0, sizeof bc);
	bc.UsagePage = page;
	bc.IsRange = FALSE;
	bc.NotRange.Usage = usage;
	return bc;
}

int main(void)
{
	uint32_t d = 0;
	int16_t ax[6];
	uint64_t sample;

	/* Empty state: hidb_pump does no polling, slot 0 is keyboard-as-pad, slots 1..7 disconnected. */
	CTIL_N(hidb_pump)();
	CHECK(mock_now_calls == 0, "rawinput_hid pump called win_now_ns (%u)", mock_now_calls);
	CHECK(CTIL_N(hidb_pad)(0, &d, ax) == 0 && d == 0, "rawinput_hid empty slot 0 failed");
	CHECK(CTIL_N(hidb_pad)(1, &d, ax) == -1 && d == 0, "rawinput_hid empty slot 1 connected");

	/* Axis normalization: unsigned 8-bit, unsigned 16-bit (including signed lmax=-1), signed 8/16-bit. */
	CHECK(rawhid_scale_axis(0, 0, 255, 8) == -32768, "u8 min got %d", rawhid_scale_axis(0, 0, 255, 8));
	CHECK(rawhid_scale_axis(255, 0, 255, 8) == 32767, "u8 max got %d", rawhid_scale_axis(255, 0, 255, 8));
	CHECK(rawhid_scale_axis(0, 0, -1, 16) == -32768, "u16(lmax=-1) min got %d", rawhid_scale_axis(0, 0, -1, 16));
	CHECK(rawhid_scale_axis(32768, 0, -1, 16) == 0, "u16(lmax=-1) mid got %d", rawhid_scale_axis(32768, 0, -1, 16));
	CHECK(rawhid_scale_axis(65535, 0, -1, 16) == 32767, "u16(lmax=-1) max got %d", rawhid_scale_axis(65535, 0, -1, 16));
	CHECK(rawhid_scale_axis(0x80u, -128, 127, 8) == -32768, "s8 min got %d", rawhid_scale_axis(0x80u, -128, 127, 8));
	CHECK(rawhid_scale_axis(0x7Fu, -128, 127, 8) == 32767, "s8 max got %d", rawhid_scale_axis(0x7Fu, -128, 127, 8));
	CHECK(rawhid_scale_axis(0x8000u, -32768, 32767, 16) == -32768, "s16 min");
	CHECK(rawhid_scale_axis(0u, -32768, 32767, 16) == 0, "s16 zero");
	CHECK(rawhid_scale_axis(0x7FFFu, -32768, 32767, 16) == 32767, "s16 max");

	/* Trigger scaling: 0..255 and 0..1023 -> 0..32767. */
	CHECK(rawhid_scale_trigger(0, 0, 255, 8) == 0, "trig u8 0");
	CHECK(rawhid_scale_trigger(127, 0, 255, 8) == 16319, "trig u8 127 got %d", rawhid_scale_trigger(127, 0, 255, 8));
	CHECK(rawhid_scale_trigger(128, 0, 255, 8) == 16447, "trig u8 128 got %d", rawhid_scale_trigger(128, 0, 255, 8));
	CHECK(rawhid_scale_trigger(255, 0, 255, 8) == 32767, "trig u8 255");
	CHECK(rawhid_scale_trigger(1023, 0, 1023, 10) == 32767, "trig u10 max");

	/* Hat switch: 8-way (0..7 and 1..8), null/out-of-range, and 4-way (0..3). */
	CHECK(rawhid_map_hat(0, 0, 7) == CTIL_HID_UP, "hat8 N");
	CHECK(rawhid_map_hat(1, 0, 7) == (CTIL_HID_UP | CTIL_HID_RIGHT), "hat8 NE");
	CHECK(rawhid_map_hat(2, 0, 7) == CTIL_HID_RIGHT, "hat8 E");
	CHECK(rawhid_map_hat(3, 0, 7) == (CTIL_HID_DOWN | CTIL_HID_RIGHT), "hat8 SE");
	CHECK(rawhid_map_hat(4, 0, 7) == CTIL_HID_DOWN, "hat8 S");
	CHECK(rawhid_map_hat(5, 0, 7) == (CTIL_HID_DOWN | CTIL_HID_LEFT), "hat8 SW");
	CHECK(rawhid_map_hat(6, 0, 7) == CTIL_HID_LEFT, "hat8 W");
	CHECK(rawhid_map_hat(7, 0, 7) == (CTIL_HID_UP | CTIL_HID_LEFT), "hat8 NW");
	CHECK(rawhid_map_hat(8, 0, 7) == 0, "hat8 null");
	CHECK(rawhid_map_hat(1, 1, 8) == CTIL_HID_UP && rawhid_map_hat(0, 1, 8) == 0, "hat8 1..8");
	CHECK(rawhid_map_hat(0, 0, 3) == CTIL_HID_UP && rawhid_map_hat(2, 0, 3) == CTIL_HID_DOWN, "hat4");

	/* Button order & mapping via shared hidpad.h: Sony (0x054C), 14-button generic, 15-button Android Game Pad,
	   16-button generic, and 15-button Joystick (stays generic). */
	{
		struct rawhid_dev dev;
		HIDP_BUTTON_CAPS bc14[1] = { make_bcap_range(HID_USAGE_PAGE_BUTTON, 1, 14) };
		HIDP_BUTTON_CAPS bc15[1] = { make_bcap_range(HID_USAGE_PAGE_BUTTON, 1, 15) };
		HIDP_BUTTON_CAPS bc15_split[2] = {
			make_bcap_range(HID_USAGE_PAGE_BUTTON, 1, 14),
			make_bcap_single(HID_USAGE_PAGE_BUTTON, 15),
		};
		HIDP_BUTTON_CAPS bc16[1] = { make_bcap_range(HID_USAGE_PAGE_BUTTON, 1, 16) };
		USAGE sony_u[] = {1, 2, 13, 14}; /* Square, Cross, PS, Touchpad */
		USAGE nint_u[] = {1, 2, 9, 10};  /* B, A, Minus, Plus */
		USAGE andr_u[] = {4, 12, 15};    /* X, START, R3 */
		USAGE andr_cz[] = {3, 6};        /* C, Z -> unmapped (0) */
		static const uint32_t android_want[15] = {
			CTIL_HID_SOUTH, CTIL_HID_EAST, 0, CTIL_HID_WEST, CTIL_HID_NORTH, 0,
			CTIL_HID_L1, CTIL_HID_R1, CTIL_HID_L2, CTIL_HID_R2,
			CTIL_HID_SELECT, CTIL_HID_START, CTIL_HID_HOME, CTIL_HID_L3, CTIL_HID_R3,
		};
		USAGE u;

		/* Sony DualSense (0x054C): stays Sony order even with 15 buttons. */
		memset(&dev, 0, sizeof dev);
		dev.vid = 0x054Cu;
		dev.caps.UsagePage = HID_USAGE_PAGE_GENERIC;
		dev.caps.Usage = HID_USAGE_GENERIC_GAMEPAD;
		rawhid_classify_button_caps(&dev, bc15, 1);
		CHECK(dev.button_order == CTIL_HID_ORDER_SONY && dev.button_count == 15,
		      "sony 15-btn order=%u cnt=%u", dev.button_order, dev.button_count);
		CHECK(rawhid_map_buttons(dev.button_order, sony_u, 4) ==
		      (CTIL_HID_WEST | CTIL_HID_SOUTH | CTIL_HID_HOME | CTIL_HID_MISC1),
		      "sony button map got 0x%x", rawhid_map_buttons(dev.button_order, sony_u, 4));

		/* Standard 14-button Game Pad (e.g. Switch Pro 0x057E): generic order. */
		memset(&dev, 0, sizeof dev);
		dev.vid = 0x057Eu;
		dev.caps.UsagePage = HID_USAGE_PAGE_GENERIC;
		dev.caps.Usage = HID_USAGE_GENERIC_GAMEPAD;
		rawhid_classify_button_caps(&dev, bc14, 1);
		CHECK(dev.button_order == CTIL_HID_ORDER_GENERIC && dev.button_count == 14,
		      "14-btn gamepad order=%u cnt=%u", dev.button_order, dev.button_count);
		CHECK(rawhid_map_buttons(dev.button_order, nint_u, 4) ==
		      (CTIL_HID_SOUTH | CTIL_HID_EAST | CTIL_HID_SELECT | CTIL_HID_START),
		      "switch pro button map got 0x%x", rawhid_map_buttons(dev.button_order, nint_u, 4));

		/* 15-button Game Pad (Android order, single range 1..15). */
		memset(&dev, 0, sizeof dev);
		dev.vid = 0x2DC8u;
		dev.caps.UsagePage = HID_USAGE_PAGE_GENERIC;
		dev.caps.Usage = HID_USAGE_GENERIC_GAMEPAD;
		rawhid_classify_button_caps(&dev, bc15, 1);
		CHECK(dev.button_order == CTIL_HID_ORDER_ANDROID && dev.button_count == 15,
		      "15-btn gamepad order=%u cnt=%u", dev.button_order, dev.button_count);
		for (u = 1; u <= 15; u++) {
			uint32_t got = rawhid_map_buttons(dev.button_order, &u, 1);
			CHECK(got == android_want[u - 1], "android btn %u got 0x%x, want 0x%x",
			      (unsigned)u, got, android_want[u - 1]);
		}
		CHECK(rawhid_map_buttons(dev.button_order, andr_u, 3) ==
		      (CTIL_HID_WEST | CTIL_HID_START | CTIL_HID_R3),
		      "android chord got 0x%x", rawhid_map_buttons(dev.button_order, andr_u, 3));
		CHECK(rawhid_map_buttons(dev.button_order, andr_cz, 2) == 0u,
		      "android C/Z mapped to 0x%x", rawhid_map_buttons(dev.button_order, andr_cz, 2));

		/* 15-button Game Pad split across range 1..14 + single usage 15: also Android order. */
		memset(&dev, 0, sizeof dev);
		dev.vid = 0x2DC8u;
		dev.caps.UsagePage = HID_USAGE_PAGE_GENERIC;
		dev.caps.Usage = HID_USAGE_GENERIC_GAMEPAD;
		rawhid_classify_button_caps(&dev, bc15_split, 2);
		CHECK(dev.button_order == CTIL_HID_ORDER_ANDROID && dev.button_count == 15,
		      "15-btn split gamepad order=%u cnt=%u", dev.button_order, dev.button_count);

		/* 16-button Game Pad: stays generic order. */
		memset(&dev, 0, sizeof dev);
		dev.vid = 0x2DC8u;
		dev.caps.UsagePage = HID_USAGE_PAGE_GENERIC;
		dev.caps.Usage = HID_USAGE_GENERIC_GAMEPAD;
		rawhid_classify_button_caps(&dev, bc16, 1);
		CHECK(dev.button_order == CTIL_HID_ORDER_GENERIC && dev.button_count == 16,
		      "16-btn gamepad order=%u cnt=%u", dev.button_order, dev.button_count);

		/* 15-button Joystick (01h:04h, not Game Pad 01h:05h): stays generic order. */
		memset(&dev, 0, sizeof dev);
		dev.vid = 0x2DC8u;
		dev.caps.UsagePage = HID_USAGE_PAGE_GENERIC;
		dev.caps.Usage = HID_USAGE_GENERIC_JOYSTICK;
		rawhid_classify_button_caps(&dev, bc15, 1);
		CHECK(dev.button_order == CTIL_HID_ORDER_GENERIC && dev.button_count == 15,
		      "15-btn joystick order=%u cnt=%u", dev.button_order, dev.button_count);
	}

	/* Value-cap classification: DualSense (X/Y, Z/Rz, Rx/Ry, Hat), Sim triggers, and DirectInput (X/Y, Z/Rz). */
	{
		struct rawhid_dev dev;
		HIDP_VALUE_CAPS ds_caps[7] = {
			make_vcap(HID_USAGE_PAGE_GENERIC, HID_USAGE_GENERIC_X, 0, 255, 8),
			make_vcap(HID_USAGE_PAGE_GENERIC, HID_USAGE_GENERIC_Y, 0, 255, 8),
			make_vcap(HID_USAGE_PAGE_GENERIC, HID_USAGE_GENERIC_Z, 0, 255, 8),
			make_vcap(HID_USAGE_PAGE_GENERIC, HID_USAGE_GENERIC_RZ, 0, 255, 8),
			make_vcap(HID_USAGE_PAGE_GENERIC, HID_USAGE_GENERIC_RX, 0, 255, 8),
			make_vcap(HID_USAGE_PAGE_GENERIC, HID_USAGE_GENERIC_RY, 0, 255, 8),
			make_vcap(HID_USAGE_PAGE_GENERIC, HID_USAGE_GENERIC_HATSWITCH, 0, 7, 4),
		};
		memset(&dev, 0, sizeof dev);
		dev.vid = 0x054Cu;
		rawhid_classify_value_caps(&dev, ds_caps, 7);
		CHECK(dev.axis[0].usage == HID_USAGE_GENERIC_X && dev.axis[1].usage == HID_USAGE_GENERIC_Y, "DS left stick");
		CHECK(dev.axis[2].usage == HID_USAGE_GENERIC_Z && dev.axis[3].usage == HID_USAGE_GENERIC_RZ, "DS right stick");
		CHECK(dev.axis[4].usage == HID_USAGE_GENERIC_RX && dev.axis[5].usage == HID_USAGE_GENERIC_RY, "DS triggers");
		CHECK(dev.hat.present && dev.hat.logical_max == 7, "DS hat");

		HIDP_VALUE_CAPS sim_caps[6] = {
			make_vcap(HID_USAGE_PAGE_GENERIC, HID_USAGE_GENERIC_X, 0, 65535, 16),
			make_vcap(HID_USAGE_PAGE_GENERIC, HID_USAGE_GENERIC_Y, 0, 65535, 16),
			make_vcap(HID_USAGE_PAGE_GENERIC, HID_USAGE_GENERIC_RX, 0, 65535, 16),
			make_vcap(HID_USAGE_PAGE_GENERIC, HID_USAGE_GENERIC_RY, 0, 65535, 16),
			make_vcap(HID_USAGE_PAGE_SIMULATION, 0xC5u, 0, 1023, 10),
			make_vcap(HID_USAGE_PAGE_SIMULATION, 0xC4u, 0, 1023, 10),
		};
		memset(&dev, 0, sizeof dev);
		dev.vid = 0x1234u;
		rawhid_classify_value_caps(&dev, sim_caps, 6);
		CHECK(dev.axis[2].usage == HID_USAGE_GENERIC_RX && dev.axis[3].usage == HID_USAGE_GENERIC_RY, "Sim right stick");
		CHECK(dev.axis[4].usage == 0xC5u && dev.axis[5].usage == 0xC4u, "Sim brake/accel triggers");
	}

	/* Seqlock publish + multi-slot read + slot-0 keyboard overlay via host_hid_sample. */
	{
		int16_t a0[6] = {-12000, 18000, 5000, -6000, 32767, 0};
		int16_t a1[6] = {4000, -4000, 0, 0, 0, 20000};
		rawhid_devs[0].hdevice = (HANDLE)(uintptr_t)0x1001;
		rawhid_commit(&rawhid_devs[0], CTIL_HID_SOUTH | CTIL_HID_L2, a0, 5000000ull);
		rawhid_devs[1].hdevice = (HANDLE)(uintptr_t)0x1002;
		rawhid_commit(&rawhid_devs[1], CTIL_HID_EAST | CTIL_HID_R2, a1, 6000000ull);

		kb_down[0x28] = 1; /* Enter -> START */
		sample = CTIL_N(host_hid_sample)(0);
		CHECK((sample >> 32 & 1) == 1 &&
		      (sample & 0xFFFFFFFFu) == (CTIL_HID_SOUTH | CTIL_HID_L2 | CTIL_HID_START),
		      "rawinput_hid slot 0 sample = 0x%llx", (unsigned long long)sample);
		CHECK(CTIL_N(host_hid_axis)(0, 0) == -12000 && CTIL_N(host_hid_axis)(0, 4) == 32767,
		      "rawinput_hid slot 0 axes");
		CHECK(CTIL_N(host_hid_stamp)(0) == 5000000ull, "rawinput_hid slot 0 stamp");
		kb_down[0x28] = 0;

		sample = CTIL_N(host_hid_sample)(1);
		CHECK((sample >> 32 & 1) == 1 && (sample & 0xFFFFFFFFu) == (CTIL_HID_EAST | CTIL_HID_R2),
		      "rawinput_hid slot 1 sample = 0x%llx", (unsigned long long)sample);
		CHECK(CTIL_N(host_hid_axis)(1, 5) == 20000 && CTIL_N(host_hid_stamp)(1) == 6000000ull,
		      "rawinput_hid slot 1 axis/stamp");
		CHECK(CTIL_N(hidb_pad)(2, &d, ax) == -1, "rawinput_hid slot 2 connected unexpectedly");
	}

	printf("hid_win32_rawinput_hid: %s\n", failed ? "FAILED" : "ok");
	return failed != 0;
}

#elif defined(TEST_RAWINPUT_HID_XINPUT)

static struct xinput_state mock_slots[XINPUT_SLOTS];
static uint8_t mock_present[XINPUT_SLOTS];

static DWORD WINAPI mock_xinput_get_state(DWORD idx, struct xinput_state *out)
{
	if (idx >= XINPUT_SLOTS || !mock_present[idx])
		return ERROR_DEVICE_NOT_CONNECTED;
	*out = mock_slots[idx];
	return ERROR_SUCCESS;
}

int main(void)
{
	uint32_t d = 0;
	int16_t ax[6];
	uint64_t sample;
	int16_t hid_ax[6] = {9000, -9000, 0, 0, 0, 0};

	xinput_inited = 1;
	xinput_get_state = mock_xinput_get_state;
	CTIL_N(ctil_xinput_enable)();

	/* XInput device-name filter detects IG_xx (case-insensitive) and leaves DualSense/Switch Pro alone. */
	CHECK(rawhid_is_xinput_name("\\\\?\\HID#VID_045E&PID_028E&IG_00#7&1234#") == 1, "IG_00 not detected");
	CHECK(rawhid_is_xinput_name("\\\\?\\HID#VID_045E&PID_02FF&ig_01#7&5678#") == 1, "ig_01 not detected");
	CHECK(rawhid_is_xinput_name("\\\\?\\HID#VID_054C&PID_0CE6#7&abcd#") == 0, "DualSense false positive");
	CHECK(rawhid_is_xinput_name("\\\\?\\HID#VID_057E&PID_2009#7&ef01#") == 0, "Switch Pro false positive");

	/* An IG_ device marked is_xinput_ig is skipped on the HID path; a non-IG HID pad takes slot 0 when XInput is empty. */
	rawhid_devs[0].hdevice = (HANDLE)(uintptr_t)0x2001;
	rawhid_devs[0].is_xinput_ig = 1;
	rawhid_devs[1].hdevice = (HANDLE)(uintptr_t)0x2002;
	rawhid_commit(&rawhid_devs[1], CTIL_HID_WEST | CTIL_HID_HOME, hid_ax, 7000000ull);

	CTIL_N(hidb_pump)();
	CHECK(mock_now_calls >= 1, "composed pump did not call win_now_ns");
	CHECK(CTIL_N(hidb_pad)(0, &d, ax) == 0 && d == (CTIL_HID_WEST | CTIL_HID_HOME) && ax[0] == 9000,
	      "no-XInput composed slot 0 got d=0x%x ax0=%d", d, ax[0]);
	CHECK(CTIL_N(hidb_stamp)(0) == 7000000ull, "no-XInput composed slot 0 stamp");
	CHECK(CTIL_N(hidb_pad)(1, &d, ax) == -1, "no-XInput composed slot 1 connected unexpectedly");

	/* Connect an XInput controller on slot 0: XInput owns slot 0, and the non-XInput HID pad shifts to slot 1. */
	mock_now = 8000000ull;
	mock_present[0] = 1;
	mock_slots[0].packet_number = 1;
	mock_slots[0].gamepad.buttons = 0x1000u | 0x0400u; /* A + Guide */
	mock_slots[0].gamepad.thumb_lx = -15000;
	pad_probe_ns[0] = 0;

	sample = CTIL_N(host_hid_sample)(0);
	CHECK((sample >> 32 & 1) == 1 && (sample & 0xFFFFFFFFu) == (CTIL_HID_SOUTH | CTIL_HID_HOME),
	      "composed slot 0 (XInput) sample = 0x%llx", (unsigned long long)sample);
	CHECK(CTIL_N(host_hid_axis)(0, 0) == -15000 && CTIL_N(host_hid_stamp)(0) == 8000000ull,
	      "composed slot 0 (XInput) axis/stamp");

	sample = CTIL_N(host_hid_sample)(1);
	CHECK((sample >> 32 & 1) == 1 && (sample & 0xFFFFFFFFu) == (CTIL_HID_WEST | CTIL_HID_HOME),
	      "composed slot 1 (HID) sample = 0x%llx", (unsigned long long)sample);
	CHECK(CTIL_N(host_hid_axis)(1, 0) == 9000 && CTIL_N(host_hid_stamp)(1) == 7000000ull,
	      "composed slot 1 (HID) axis/stamp");
	CHECK(CTIL_N(hidb_pad)(2, &d, ax) == -1, "composed slot 2 connected unexpectedly");

	printf("hid_win32_rawinput_hid_xinput: %s\n", failed ? "FAILED" : "ok");
	return failed != 0;
}

#elif defined(TEST_LINK_XINPUT)

void CTIL_N(ctil_xinput_enable)(void);

int main(void)
{
	uint32_t d = 0;
	int16_t ax[6];
	uint64_t sample;

	/* Headless mode before ctil_xinput_enable() skips XInput polling. */
	CTIL_N(hidb_pump)();
	CHECK(mock_now_calls == 0, "headless xinput pump called win_now_ns (%u times)", mock_now_calls);

	/* Separate-TU direct-linked XInput (hidraw.c + hidxinput.c + linked XInput import lib). */
	CTIL_N(ctil_xinput_enable)();
	CTIL_N(hidb_pump)();
	CHECK(mock_now_calls >= 1, "direct xinput pump did not call win_now_ns");
	CHECK(CTIL_N(hidb_pad)(0, &d, ax) == 0, "direct xinput slot 0 failed");
	CHECK(CTIL_N(hidb_pad)(4, &d, ax) == -1 && d == 0, "direct xinput slot 4 connected");
	sample = CTIL_N(host_hid_sample)(0);
	CHECK((sample >> 32 & 1) == 1, "direct xinput sample(0) disconnected");
	CHECK(CTIL_N(hidb_stamp)(4) == 0, "direct xinput slot 4 stamp nonzero");

	printf("hid_win32_xinput: %s\n", failed ? "FAILED" : "ok");
	return failed != 0;
}

#else /* CTIL_XINPUT + CTIL_XINPUT_DLL */

static struct xinput_state mock_slots[XINPUT_SLOTS];
static uint8_t mock_present[XINPUT_SLOTS];
static uint32_t mock_xinput_calls[XINPUT_SLOTS];
static uint32_t mock_xinput_total;

static DWORD WINAPI mock_xinput_get_state(DWORD idx, struct xinput_state *out)
{
	mock_xinput_total++;
	if (idx < XINPUT_SLOTS)
		mock_xinput_calls[idx]++;
	if (idx >= XINPUT_SLOTS || !mock_present[idx])
		return ERROR_DEVICE_NOT_CONNECTED;
	*out = mock_slots[idx];
	return ERROR_SUCCESS;
}

int main(void)
{
	uint32_t d = 0;
	int16_t ax[6];
	uint64_t sample;
	int i;

	xinput_inited = 1;
	xinput_get_state = mock_xinput_get_state;

	/* Headless mode (before ctil_xinput_enable): 100 pumps do 0 XInputGetState and 0 win_now_ns calls. */
	for (i = 0; i < 100; i++) {
		mock_now += 16000000ull;
		CTIL_N(hidb_pump)();
	}
	CHECK(mock_xinput_total == 0, "headless pump called XInputGetState (%u times)", mock_xinput_total);
	CHECK(mock_now_calls == 0, "headless pump called win_now_ns (%u times)", mock_now_calls);
	CHECK(CTIL_N(hidb_pad)(0, &d, ax) == 0 && d == 0, "disconnected slot 0 failed");
	CHECK(CTIL_N(hidb_pad)(1, &d, ax) == -1 && d == 0, "disconnected slot 1 connected");
	CHECK(CTIL_N(hidb_pad)(3, &d, ax) == -1 && d == 0, "disconnected slot 3 connected");
	CHECK(CTIL_N(hidb_pad)(4, &d, ax) == -1 && d == 0, "slot 4 out of range connected");

	/* Windowed startup: 1st pump probes all 4 slots; next 50 pumps (< 5.0s) do 0 extra calls. */
	mock_now = 1000000000ull;
	CTIL_N(ctil_xinput_enable)();
	CTIL_N(hidb_pump)();
	CHECK(mock_xinput_total == 4, "startup probe calls=%u, want 4", mock_xinput_total);
	for (i = 0; i < 50; i++) {
		mock_now += 50000000ull; /* +2.5s total (< 5.0s fallback) */
		CTIL_N(hidb_pump)();
	}
	CHECK(mock_xinput_total == 4, "debounce calls=%u, want 4", mock_xinput_total);

	/* Hotplug WM_DEVICECHANGE: slot 0 connects immediately on next pump, slots 1..3 remain debounced. */
	mock_present[0] = 1;
	mock_slots[0].packet_number = 1;
	mock_slots[0].gamepad.buttons = 0x1000u; /* A */
	CTIL_N(winraw_device_change)();
	mock_now += 16000000ull;
	CTIL_N(hidb_pump)();
	CHECK(mock_xinput_total == 8, "hotplug calls=%u, want 8", mock_xinput_total);
	CHECK(CTIL_N(ctil_xinput_pad)(0, &d, ax) == 0 && (d & CTIL_HID_SOUTH), "hotplug slot 0 not active");

	/* Connected slot 0 polled every tick; disconnected slots 1..3 stay debounced until 5.0s fallback. */
	for (i = 0; i < 10; i++) {
		mock_now += 16000000ull;
		CTIL_N(hidb_pump)();
	}
	CHECK(mock_xinput_calls[0] == 12 && mock_xinput_calls[1] == 2 &&
	      mock_xinput_calls[2] == 2 && mock_xinput_calls[3] == 2,
	      "connected/debounced poll counts=%u,%u,%u,%u",
	      mock_xinput_calls[0], mock_xinput_calls[1], mock_xinput_calls[2], mock_xinput_calls[3]);

	mock_now += 5000000000ull;
	CTIL_N(hidb_pump)();
	CHECK(mock_xinput_calls[0] == 13 && mock_xinput_calls[1] == 3 &&
	      mock_xinput_calls[2] == 3 && mock_xinput_calls[3] == 3,
	      "5s fallback poll counts=%u,%u,%u,%u",
	      mock_xinput_calls[0], mock_xinput_calls[1], mock_xinput_calls[2], mock_xinput_calls[3]);

	/* Reset slot state for mapping and packet-number timestamp tests below. */
	mock_present[0] = 0;
	pad_connected[0] = 0;
	pad_probe_ns[0] = pad_probe_ns[1] = pad_probe_ns[2] = pad_probe_ns[3] = 0;
	pad_stamp[0] = pad_stamp[1] = pad_stamp[2] = pad_stamp[3] = 0;
	mock_now = 1000000ull;
	mock_now_calls = 0;

	/* Individual XInput button mapping, including Guide (0x0400) -> CTIL_HID_HOME. */
	for (size_t i = 0; i < sizeof xinput_buttons / sizeof xinput_buttons[0]; i++) {
		struct xinput_gamepad g;
		memset(&g, 0, sizeof g);
		g.buttons = xinput_buttons[i].mask;
		d = 0;
		memset(ax, 0, sizeof ax);
		xinput_map(&g, &d, ax);
		CHECK(d == xinput_buttons[i].bit, "mask 0x%04x mapped to 0x%x, want 0x%x",
		      xinput_buttons[i].mask, d, xinput_buttons[i].bit);
	}

	/* Stick Y-axis inversion (with safe -32768 clamp) and trigger scaling (0..255 -> 0..32767). */
	{
		struct xinput_gamepad g = {0};
		g.thumb_lx = -32768;
		g.thumb_ly = -32768; /* full down in XInput -> +32767 in hid (y down) */
		g.thumb_rx = 12345;
		g.thumb_ry = 32767;  /* full up in XInput -> -32767 in hid */
		g.left_trigger = 127;  /* 16319 <= 16384 -> L2 off */
		g.right_trigger = 128; /* 16447 > 16384 -> R2 on */
		d = 0;
		memset(ax, 0, sizeof ax);
		xinput_map(&g, &d, ax);
		CHECK(ax[0] == -32768 && ax[1] == 32767 && ax[2] == 12345 && ax[3] == -32767,
		      "sticks got (%d,%d,%d,%d)", ax[0], ax[1], ax[2], ax[3]);
		CHECK(ax[4] == 16319 && ax[5] == 16447, "triggers got (%d,%d)", ax[4], ax[5]);
		CHECK((d & (CTIL_HID_L2 | CTIL_HID_R2)) == CTIL_HID_R2, "trigger digital 0x%x", d);

		g.left_trigger = 255;
		g.right_trigger = 0;
		d = 0;
		xinput_map(&g, &d, ax);
		CHECK(ax[4] == 32767 && ax[5] == 0, "full triggers got (%d,%d)", ax[4], ax[5]);
		CHECK((d & (CTIL_HID_L2 | CTIL_HID_R2)) == CTIL_HID_L2, "full trigger digital 0x%x", d);
	}

	/* Connect slot 0 with dwPacketNumber=0 and slot 2 with dwPacketNumber=5; verify stamp updates only on change. */
	mock_now = 2000000ull;
	mock_now_calls = 0;
	mock_present[0] = 1;
	mock_slots[0].packet_number = 0;
	mock_slots[0].gamepad.buttons = 0x1001u; /* A + DPAD_UP */
	mock_present[2] = 1;
	mock_slots[2].packet_number = 5;
	mock_slots[2].gamepad.buttons = 0x2010u; /* B + START */
	mock_slots[2].gamepad.thumb_ry = -1000;

	CTIL_N(hidb_pump)();
	CHECK(mock_now_calls == 1, "connect pump called win_now_ns %u times, want 1", mock_now_calls);
	CHECK(CTIL_N(hidb_stamp)(0) == 2000000ull, "slot 0 initial stamp %llu",
	      (unsigned long long)CTIL_N(hidb_stamp)(0));
	CHECK(CTIL_N(hidb_stamp)(2) == 2000000ull, "slot 2 initial stamp %llu",
	      (unsigned long long)CTIL_N(hidb_stamp)(2));

	/* Re-pump with unchanged packet_number must not bump stamps. */
	mock_now = 3000000ull;
	CTIL_N(hidb_pump)();
	CHECK(CTIL_N(hidb_stamp)(0) == 2000000ull && CTIL_N(hidb_stamp)(2) == 2000000ull,
	      "unchanged pump modified stamps");

	/* Slot 2 queries independently of slot 0; slot 1 stays disconnected. */
	CHECK(CTIL_N(hidb_pad)(1, &d, ax) == -1, "slot 1 connected unexpectedly");
	CHECK(CTIL_N(hidb_pad)(2, &d, ax) == 0 && d == (CTIL_HID_EAST | CTIL_HID_START) && ax[3] == 1000,
	      "slot 2 pad failed (d=0x%x ax3=%d)", d, ax[3]);

	/* Keyboard-as-pad on slot 0 merges buttons (Enter=0x28 -> START) and left-stick key (W=0x1A -> up). */
	kb_down[0x28] = 1;
	kb_down[0x1A] = 1;
	CHECK(CTIL_N(hidb_pad)(0, &d, ax) == 0, "slot 0 failed");
	CHECK(d == (CTIL_HID_SOUTH | CTIL_HID_UP | CTIL_HID_START) && ax[1] == -32768,
	      "slot 0 merge got d=0x%x ax1=%d", d, ax[1]);
	kb_down[0x28] = 0;
	kb_down[0x1A] = 0;

	/* Slot 0 stamp takes max(keyboard stamp, pad_stamp[0]). */
	__atomic_store_n(&stamp, 2500000ull, __ATOMIC_RELEASE);
	CHECK(CTIL_N(hidb_stamp)(0) == 2500000ull, "slot 0 stamp should reflect newer kbd stamp");

	/* Changing dwPacketNumber on slot 0 updates pad_stamp[0] beyond kbd stamp and shows in host_hid_sample. */
	mock_now = 4000000ull;
	mock_slots[0].packet_number = 1;
	mock_slots[0].gamepad.buttons = 0x8000u; /* Y -> NORTH */
	mock_slots[0].gamepad.left_trigger = 255;
	sample = CTIL_N(host_hid_sample)(0);
	CHECK((sample >> 32 & 1) == 1 && (sample & 0xFFFFFFFFu) == (CTIL_HID_NORTH | CTIL_HID_L2),
	      "host_hid_sample(0) = 0x%llx", (unsigned long long)sample);
	CHECK(CTIL_N(host_hid_stamp)(0) == 4000000ull, "host_hid_stamp(0) = %llu",
	      (unsigned long long)CTIL_N(host_hid_stamp)(0));

	/* Disconnecting slot 2 hides it on subsequent pump + sample. */
	mock_present[2] = 0;
	sample = CTIL_N(host_hid_sample)(2);
	CHECK(sample == 0, "disconnected slot 2 sample = 0x%llx", (unsigned long long)sample);

	printf("hid_win32_xinput_dll: %s\n", failed ? "FAILED" : "ok");
	return failed != 0;
}

#endif
