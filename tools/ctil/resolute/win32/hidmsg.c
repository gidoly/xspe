/* hidmsg.c - the winmm input back end (XSPE_INPUT_HOST=winmm, docs/hid.md "The winmm back end"): the abstract HID
 * state (tools/ctil/resolute/hid) from a Win32 window's keyboard and mouse messages and winmm's joysticks, the calls of
 * Windows 95: Windows 98's input, with the win_gdi or win_raw window host.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The keyboard: WM_KEYDOWN, WM_KEYUP, WM_SYSKEYDOWN and WM_SYSKEYUP reach winwin.c's window procedure on its pump
 * thread, which hands each here (winmsg_key) and then to DefWindowProc (Alt+F4 and the window menu stay). The
 * message's lParam holds the key's set-1 make code (bits 16-23) and the E0h prefix (bit 24, "extended")
 * [W32-KEYMSG]; hidset1.h (the dos and rawinput back ends' table, [KEYCODEMAPDB]) gives its usage. Two keys are
 * not as set 1 has them: Pause comes as make code 45h, not extended (set 1: E1h 1Dh 45h), and Num Lock as 45h
 * extended (set 1: 45h); they are taken by their virtual keys. A key held repeats WM_KEYDOWN (bit 30, the previous
 * state, set): a repeat is not a new press and is not queued. The state and the queue are hidwin.h's, as
 * hidraw.c's.
 *
 * The mouse as the touch panels: WM_LBUTTONDOWN/UP (panel 0) and WM_RBUTTONDOWN/UP (1), the place hidwin.h's.
 *
 * The joysticks: winmm's joyGetPosEx [W32-JOY], polled at each pump for JOYSTICKID1 and JOYSTICKID2 as slots 0 and
 * 1 (slot 0 also the keyboard's pad). An axis is scaled from joyGetDevCaps's range (wXmin to wXmax, ...) to -32768
 * to 32767: X and Y the left stick, Z and R the right (a throttle and a rudder where the stick has them). Buttons 1
 * to 4 are the south, east, west and north face buttons (the dos back end's 4axis form), 5 to 8 L1, R1, Select and
 * Start; the point of view hat (JOY_RETURNPOV, hundredths of a degree) is the pad's directions. A joystick that
 * joyGetPosEx calls unplugged is no pad; it is asked again each second, not at each pump (the call is slow then).
 */
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include <windows.h>
#include <mmsystem.h>

#include "../hid/hid.h"
#include "../window/window.h"
#include "../dos/hidset1.h"
#include "hidwin.h"

void CTIL_N(winmsg_key)(WPARAM wp, LPARAM lp, uint64_t ns);
void CTIL_N(winmsg_button)(uint32_t panel, int down, uint64_t ns);
void CTIL_N(winmsg_blur)(uint64_t ns);
void CTIL_N(winmsg_pointer)(uint32_t pid, int down, int is_touch, uint64_t ns);


enum { JOYS = 2 };
static struct {
	int on, asked;                          /* a pad; its caps read */
	JOYCAPSA caps;
	uint64_t next_ns;                       /* an unplugged one: when it is asked again */
	uint32_t digital;
	int16_t axis[4];
	uint64_t stamp;
} joy[JOYS];

void CTIL_N(winmsg_key)(WPARAM wp, LPARAM lp, uint64_t ns)
{
	unsigned code = (unsigned)(lp >> 16) & 0x7F;
	int e0 = (int)(lp >> 24) & 1, up = (int)((uint32_t)lp >> 31), held = (int)(lp >> 30) & 1;
	if (!up && held)
		return; /* the key's repeat */
	if (wp == VK_PAUSE)
		key(0x48, !up, ns);
	else if (wp == VK_NUMLOCK)
		key(0x53, !up, ns);
	else
		key(e0 ? hid_set1_e0[code] : hid_set1[code], !up, ns);
}

void CTIL_N(winmsg_button)(uint32_t panel, int down, uint64_t ns)
{
	win_mouse_button_update(panel, down, (uint32_t)GetMessageExtraInfo(), ns);
}

void CTIL_N(winmsg_blur)(uint64_t ns)
{
	win_release_all(ns);
}

void CTIL_N(winmsg_pointer)(uint32_t pid, int down, int is_touch, uint64_t ns)
{
	if (is_touch)
		win_pointer_touch(pid, down, ns);
}

/* RAW in LO..HI -> -32768..32767 */
static int16_t joy_scale(DWORD raw, UINT lo, UINT hi)
{
	int64_t v;
	if (hi <= lo)
		return 0;
	v = ((int64_t)raw - (int64_t)lo) * 65535 / (int64_t)(hi - lo) - 32768;
	return (int16_t)(v < -32768 ? -32768 : v > 32767 ? 32767 : v);
}

static void joy_poll(uint32_t j, uint64_t ns)
{
	static const uint32_t face[8] = {CTIL_HID_SOUTH, CTIL_HID_EAST, CTIL_HID_WEST, CTIL_HID_NORTH,
					 CTIL_HID_L1,    CTIL_HID_R1,   CTIL_HID_SELECT, CTIL_HID_START};
	JOYINFOEX ji;
	uint32_t d = 0, k;
	int16_t ax[4];
	if (!joy[j].on && ns < joy[j].next_ns)
		return;
	memset(&ji, 0, sizeof ji);
	ji.dwSize = sizeof ji;
	ji.dwFlags = JOY_RETURNALL;
	if (joyGetPosEx(JOYSTICKID1 + j, &ji) != JOYERR_NOERROR) {
		joy[j].on = 0;
		joy[j].next_ns = ns + 1000000000u;
		return;
	}
	if (!joy[j].asked) {
		if (joyGetDevCapsA(JOYSTICKID1 + j, &joy[j].caps, sizeof joy[j].caps) != JOYERR_NOERROR)
			memset(&joy[j].caps, 0, sizeof joy[j].caps);
		joy[j].asked = 1;
	}
	joy[j].on = 1;
	for (k = 0; k < 8; k++)
		if (ji.dwButtons >> k & 1)
			d |= face[k];
	if ((joy[j].caps.wCaps & JOYCAPS_HASPOV) && ji.dwPOV != JOY_POVCENTERED && ji.dwPOV < 36000) {
		/* eight sectors of 45 degrees centred on the four directions and the diagonals */
		uint32_t s = (ji.dwPOV + 2250) / 4500 % 8;
		static const uint32_t dir[8] = {CTIL_HID_UP, CTIL_HID_UP | CTIL_HID_RIGHT, CTIL_HID_RIGHT,
						CTIL_HID_RIGHT | CTIL_HID_DOWN, CTIL_HID_DOWN, CTIL_HID_DOWN | CTIL_HID_LEFT,
						CTIL_HID_LEFT, CTIL_HID_LEFT | CTIL_HID_UP};
		d |= dir[s];
	}
	ax[0] = joy_scale(ji.dwXpos, joy[j].caps.wXmin, joy[j].caps.wXmax);
	ax[1] = joy_scale(ji.dwYpos, joy[j].caps.wYmin, joy[j].caps.wYmax);
	ax[2] = joy[j].caps.wCaps & JOYCAPS_HASZ ? joy_scale(ji.dwZpos, joy[j].caps.wZmin, joy[j].caps.wZmax) : 0;
	ax[3] = joy[j].caps.wCaps & JOYCAPS_HASR ? joy_scale(ji.dwRpos, joy[j].caps.wRmin, joy[j].caps.wRmax) : 0;
	if (d != joy[j].digital || memcmp(ax, joy[j].axis, sizeof ax))
		joy[j].stamp = ns;
	joy[j].digital = d;
	memcpy(joy[j].axis, ax, sizeof ax);
}

void CTIL_N(hidb_pump)(void)
{
	uint64_t ns = CTIL_N(win_now_ns)();
	uint32_t j;
	for (j = 0; j < JOYS; j++)
		joy_poll(j, ns);
}

int CTIL_N(hidb_pad)(uint32_t slot, uint32_t *digital, int16_t axis[6])
{
	uint32_t d = 0;
	int i;
	int on = slot == 0;
	for (i = 0; i < 6; i++)
		axis[i] = 0;
	if (slot < JOYS && joy[slot].on) {
		d = joy[slot].digital;
		for (i = 0; i < 4; i++)
			axis[i] = joy[slot].axis[i];
		on = 1;
	}
	if (slot == 0)
		ctil_hid_keypad(kb_down, &d, axis);
	*digital = d;
	return on ? 0 : -1;
}

uint64_t CTIL_N(hidb_stamp)(uint32_t slot)
{
	uint64_t k = slot == 0 ? __atomic_load_n(&stamp, __ATOMIC_ACQUIRE) : 0;
	uint64_t p = slot < JOYS ? joy[slot].stamp : 0;
	return k > p ? k : p;
}
