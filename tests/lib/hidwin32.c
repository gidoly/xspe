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

	printf("hid_win32_rawinput: %s\n", failed ? "FAILED" : "ok");
	return failed != 0;
}

#elif defined(TEST_LINK_XINPUT)

int main(void)
{
	uint32_t d = 0;
	int16_t ax[6];
	uint64_t sample;

	/* Separate-TU direct-linked XInput (hidraw.c + hidxinput.c + linked XInput import lib). */
	CTIL_N(hidb_pump)();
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

	xinput_inited = 1;
	xinput_get_state = mock_xinput_get_state;

	/* No XInput devices: slot 0 still connects via keyboard-as-pad; slots 1..4 report disconnected. */
	CTIL_N(hidb_pump)();
	CHECK(mock_now_calls == 0, "idle pump called win_now_ns (%u times)", mock_now_calls);
	CHECK(CTIL_N(hidb_pad)(0, &d, ax) == 0 && d == 0, "disconnected slot 0 failed");
	CHECK(CTIL_N(hidb_pad)(1, &d, ax) == -1 && d == 0, "disconnected slot 1 connected");
	CHECK(CTIL_N(hidb_pad)(3, &d, ax) == -1 && d == 0, "disconnected slot 3 connected");
	CHECK(CTIL_N(hidb_pad)(4, &d, ax) == -1 && d == 0, "slot 4 out of range connected");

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

	/* Re-pump with unchanged packet_number must not bump stamps or call win_now_ns. */
	mock_now = 3000000ull;
	CTIL_N(hidb_pump)();
	CHECK(mock_now_calls == 1, "unchanged pump called win_now_ns (%u)", mock_now_calls);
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
