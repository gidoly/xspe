/* hidxinput.c - Win32 XInput gamepad polling for rawinput_xinput and rawinput_xinput_dll (docs/hid.md).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Compiled with hidraw.c when CTIL_XINPUT is defined:
 *   rawinput_xinput      (CTIL_XINPUT_DLL not defined): includes <xinput.h> and calls XInputGetState directly
 *                        against the linked XInput import library (zero LoadLibraryA / GetProcAddress).
 *   rawinput_xinput_dll  (CTIL_XINPUT_DLL defined): loads xinput1_4.dll -> xinput1_3.dll -> xinput9_1_0.dll
 *                        at run time via LoadLibraryA / GetProcAddress, trying ordinal 100 (XInputGetStateEx)
 *                        first for the Guide button (CTIL_HID_HOME) and falling back to XInputGetState.
 */
#include <stddef.h>
#include <stdint.h>

#include <windows.h>

#ifndef CTIL_XINPUT_DLL
#include <xinput.h>
#endif

#include "../hid/hid.h"
#include "../window/window.h"

void CTIL_N(ctil_xinput_pump)(void);
void CTIL_N(ctil_xinput_enable)(void);
void CTIL_N(ctil_xinput_on_device_change)(void);
int CTIL_N(ctil_xinput_pad)(uint32_t slot, uint32_t *digital, int16_t axis[6]);
uint64_t CTIL_N(ctil_xinput_stamp)(uint32_t slot);

enum { XINPUT_SLOTS = 4 };

struct xinput_gamepad {
	uint16_t buttons;
	uint8_t left_trigger;
	uint8_t right_trigger;
	int16_t thumb_lx;
	int16_t thumb_ly;
	int16_t thumb_rx;
	int16_t thumb_ry;
};

struct xinput_state {
	uint32_t packet_number;
	struct xinput_gamepad gamepad;
};

static uint8_t pad_connected[XINPUT_SLOTS];
static uint32_t pad_packet[XINPUT_SLOTS];
static struct xinput_gamepad pad_state[XINPUT_SLOTS];
static uint64_t pad_stamp[XINPUT_SLOTS];

#ifdef CTIL_XINPUT_DLL
typedef DWORD (WINAPI *xinput_get_state_fn)(DWORD, struct xinput_state *);

static xinput_get_state_fn xinput_get_state;
static int xinput_inited;

static void xinput_init(void)
{
	static const char *const dlls[] = {"xinput1_4.dll", "xinput1_3.dll", "xinput9_1_0.dll"};
	size_t i;
	if (xinput_inited)
		return;
	xinput_inited = 1;
	for (i = 0; i < sizeof dlls / sizeof dlls[0]; i++) {
		HMODULE mod = LoadLibraryA(dlls[i]);
		FARPROC fn;
		if (!mod)
			continue;
		/* Ordinal 100 is XInputGetStateEx (same layout, includes Guide bit 0x0400 in xinput1_4 / xinput1_3). */
		fn = GetProcAddress(mod, (LPCSTR)(uintptr_t)100);
		if (!fn)
			fn = GetProcAddress(mod, "XInputGetState");
		if (fn) {
			xinput_get_state = (xinput_get_state_fn)(void (*)(void))fn;
			return;
		}
		FreeLibrary(mod);
	}
}

static DWORD xinput_read(DWORD idx, struct xinput_state *out)
{
	xinput_init();
	if (!xinput_get_state)
		return ERROR_DEVICE_NOT_CONNECTED;
	return xinput_get_state(idx, out);
}
#else
static DWORD xinput_read(DWORD idx, struct xinput_state *out)
{
	XINPUT_STATE st;
	DWORD rc = XInputGetState(idx, &st);
	if (rc != 0)
		return rc;
	out->packet_number = (uint32_t)st.dwPacketNumber;
	out->gamepad.buttons = (uint16_t)st.Gamepad.wButtons;
	out->gamepad.left_trigger = (uint8_t)st.Gamepad.bLeftTrigger;
	out->gamepad.right_trigger = (uint8_t)st.Gamepad.bRightTrigger;
	out->gamepad.thumb_lx = (int16_t)st.Gamepad.sThumbLX;
	out->gamepad.thumb_ly = (int16_t)st.Gamepad.sThumbLY;
	out->gamepad.thumb_rx = (int16_t)st.Gamepad.sThumbRX;
	out->gamepad.thumb_ry = (int16_t)st.Gamepad.sThumbRY;
	return 0;
}
#endif

static const struct { uint16_t mask; uint32_t bit; } xinput_buttons[] = {
	{0x0001u, CTIL_HID_UP},
	{0x0002u, CTIL_HID_DOWN},
	{0x0004u, CTIL_HID_LEFT},
	{0x0008u, CTIL_HID_RIGHT},
	{0x0010u, CTIL_HID_START},
	{0x0020u, CTIL_HID_SELECT},
	{0x0040u, CTIL_HID_L3},
	{0x0080u, CTIL_HID_R3},
	{0x0100u, CTIL_HID_L1},
	{0x0200u, CTIL_HID_R1},
	{0x0400u, CTIL_HID_HOME},
	{0x1000u, CTIL_HID_SOUTH},
	{0x2000u, CTIL_HID_EAST},
	{0x4000u, CTIL_HID_WEST},
	{0x8000u, CTIL_HID_NORTH},
};

static int16_t xinput_invert_y(int16_t y)
{
	int32_t v = -(int32_t)y;
	return (int16_t)(v > 32767 ? 32767 : v);
}

static void xinput_map(const struct xinput_gamepad *g, uint32_t *digital, int16_t axis[6])
{
	uint32_t d = *digital;
	size_t i;
	for (i = 0; i < sizeof xinput_buttons / sizeof xinput_buttons[0]; i++)
		if (g->buttons & xinput_buttons[i].mask)
			d |= xinput_buttons[i].bit;
	axis[0] = g->thumb_lx;
	axis[1] = xinput_invert_y(g->thumb_ly);
	axis[2] = g->thumb_rx;
	axis[3] = xinput_invert_y(g->thumb_ry);
	axis[4] = (int16_t)((uint32_t)g->left_trigger * 32767u / 255u);
	axis[5] = (int16_t)((uint32_t)g->right_trigger * 32767u / 255u);
	if (axis[4] > 16384)
		d |= CTIL_HID_L2;
	if (axis[5] > 16384)
		d |= CTIL_HID_R2;
	*digital = d;
}

/* Lazy fallback interval (5.0s) for disconnected XInput slots when no WM_DEVICECHANGE arrived.
 * Disconnected XInputGetState() calls trigger synchronous PnP device-interface scans inside
 * xinput1_4.dll (CM_Get_Device_Interface_ListW / DeviceIoControl), so hotplug rescanning is
 * driven primarily by WM_DEVICECHANGE and skipped completely in headless mode. */
#define XINPUT_DISCONNECTED_FALLBACK_NS 5000000000ULL

static uint64_t pad_probe_ns[XINPUT_SLOTS];
static volatile LONG xinput_windowed;
static volatile LONG xinput_rescan;

void CTIL_N(ctil_xinput_enable)(void)
{
	InterlockedExchange(&xinput_rescan, 1);
	InterlockedExchange(&xinput_windowed, 1);
}

void CTIL_N(ctil_xinput_on_device_change)(void)
{
	InterlockedExchange(&xinput_rescan, 1);
}

void CTIL_N(ctil_xinput_pump)(void)
{
	DWORD i;
	uint64_t now;
	LONG rescan;
	if (!InterlockedCompareExchange(&xinput_windowed, 0, 0))
		return;
	now = CTIL_N(win_now_ns)();
	rescan = InterlockedExchange(&xinput_rescan, 0);
	for (i = 0; i < XINPUT_SLOTS; i++) {
		struct xinput_state st;
		if (!pad_connected[i] && !rescan && pad_probe_ns[i] != 0 &&
		    (now - pad_probe_ns[i]) < XINPUT_DISCONNECTED_FALLBACK_NS)
			continue;
		if (xinput_read(i, &st) == 0) {
			if (!pad_connected[i] || st.packet_number != pad_packet[i]) {
				pad_connected[i] = 1;
				pad_packet[i] = st.packet_number;
				pad_stamp[i] = now;
			}
			pad_probe_ns[i] = 0;
			pad_state[i] = st.gamepad;
		} else {
			pad_connected[i] = 0;
			pad_probe_ns[i] = now;
		}
	}
}

int CTIL_N(ctil_xinput_pad)(uint32_t slot, uint32_t *digital, int16_t axis[6])
{
	if (slot >= XINPUT_SLOTS || !pad_connected[slot])
		return -1;
	xinput_map(&pad_state[slot], digital, axis);
	return 0;
}

uint64_t CTIL_N(ctil_xinput_stamp)(uint32_t slot)
{
	return slot < XINPUT_SLOTS ? pad_stamp[slot] : 0;
}
