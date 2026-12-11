/* hidraw.c - the rawinput input back end (XSPE_INPUT_HOST=rawinput, docs/hid.md "The rawinput back end"): the
 * abstract HID state (tools/ctil/resolute/hid) from Win32's raw input, with the win_raw window host.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Compiled only in a build whose input host is rawinput (cmake/kit.cmake, CTIL_INPUT_RAWINPUT, CTIL_INPUT_EXTERN);
 * its window host must be win_raw (cmake/switch.cmake refuses another): the WM_INPUT messages reach winwin.c's
 * window procedure on its pump thread, which hands each one here (winraw_input) [W32-RAW].
 *
 * The devices are registered for window 0 (RegisterRawInputDevices, usage page 01h: 06h the keyboard, 02h the mouse)
 * with neither RIDEV_INPUTSINK nor RIDEV_NOLEGACY: the input is the run's while one of its windows has the focus, as
 * SDL's is (INPUTSINK would take it from other programs' windows too), and the legacy messages stay, so that the
 * window menu, Alt+F4 and the mouse's place (WM_MOUSEMOVE, GetCursorPos) still work.
 *
 * Gamepads (slots 0..3): polled in hidb_pump through XInput (xinput1_4.dll, then xinput1_3.dll, then
 * xinput9_1_0.dll, loaded once via LoadLibraryA; ordinal 100 XInputGetStateEx first for the Guide button, then
 * XInputGetState). Y axes are inverted from XInput's Y-up to the abstract state's Y-down (clamping -32768), triggers
 * scale 0..255 -> 0..32767 (with > 16384 asserting L2/R2), and each slot's dwPacketNumber advances its hidb_stamp.
 * Slot 0 merges the keyboard-as-pad table (ctil_hid_keypad) on top of any connected controller.
 *
 * The keyboard: RAWKEYBOARD's MakeCode is the set-1 make code, with RI_KEY_E0 / RI_KEY_E1 for its prefixes and
 * RI_KEY_BREAK for a release; hidset1.h (the dos back end's table, [KEYCODEMAPDB]) gives its usage, which is written
 * straight into kb_down, the state's key array, read in place, and queued for host_key_event. The pump thread writes,
 * the run's thread reads: the queue is one writer and one reader, its counts stored with release order and loaded
 * with acquire order.
 *
 * The mouse as the touch panels: its left button (panel 0) or right button (1), from RAWMOUSE's button flags; the
 * place is the cursor's in the window under it, through window.c win_point (the screen under the cursor).
 */
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include <windows.h>

#include "../hid/hid.h"
#include "../window/window.h"
#include "../dos/hidset1.h"

void CTIL_N(winraw_register)(HWND hwnd);
void CTIL_N(winraw_input)(HWND hwnd, LPARAM lparam, uint64_t ns);

static unsigned char kb_down[CTIL_HID_KEYS];
static uint32_t kb_queue[256];
static uint32_t kb_put, kb_take;               /* the pump thread's count, the run's */
static uint32_t kb_mods;
static int kb_e1;                               /* Pause: E1h 1Dh 45h, the 1Dh seen */
static uint64_t stamp;
static uint32_t buttons;                        /* the mouse's: bit 0 left, bit 1 right */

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

typedef DWORD (WINAPI *xinput_get_state_fn)(DWORD, struct xinput_state *);

static xinput_get_state_fn xinput_get_state;
static int xinput_inited;
static uint8_t pad_connected[XINPUT_SLOTS];
static uint32_t pad_packet[XINPUT_SLOTS];
static struct xinput_gamepad pad_state[XINPUT_SLOTS];
static uint64_t pad_stamp[XINPUT_SLOTS];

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

void CTIL_N(winraw_register)(HWND hwnd)
{
	RAWINPUTDEVICE d[2];
	d[0].usUsagePage = 0x01;
	d[0].usUsage = 0x06;
	d[0].dwFlags = 0;
	d[0].hwndTarget = hwnd;
	d[1] = d[0];
	d[1].usUsage = 0x02;
	if (!RegisterRawInputDevices(d, 2, sizeof d[0]))
		fprintf(stderr, "input: RegisterRawInputDevices: error %lu\n", (unsigned long)GetLastError());
}

static void key(uint32_t usage, int down, uint64_t ns)
{
	uint32_t put;
	if (usage == 0 || usage >= CTIL_HID_KEYS)
		return;
	if (usage >= 0xE0 && usage <= 0xE7)
		kb_mods = down ? kb_mods | 1u << (usage - 0xE0) : kb_mods & ~(1u << (usage - 0xE0));
	kb_down[usage] = (unsigned char)(down != 0);
	put = kb_put;
	if (put - __atomic_load_n(&kb_take, __ATOMIC_ACQUIRE) < 256) {
		kb_queue[put & 255] = usage | (down ? 1u << 16 : 0) | kb_mods << 24;
		__atomic_store_n(&kb_put, put + 1, __ATOMIC_RELEASE);
	}
	__atomic_store_n(&stamp, ns, __ATOMIC_RELEASE);
}

void CTIL_N(winraw_input)(HWND hwnd, LPARAM lparam, uint64_t ns)
{
	RAWINPUT ri;
	UINT size = sizeof ri;
	(void)hwnd;
	if (GetRawInputData((HRAWINPUT)lparam, RID_INPUT, &ri, &size, sizeof ri.header) == (UINT)-1)
		return;
	if (ri.header.dwType == RIM_TYPEKEYBOARD) {
		const RAWKEYBOARD *k = &ri.data.keyboard;
		unsigned code = k->MakeCode & 0x7F;
		int down = !(k->Flags & RI_KEY_BREAK);
		if (k->Flags & RI_KEY_E1) {
			kb_e1 = code == 0x1D;
			return;
		}
		if (kb_e1) {
			kb_e1 = 0;
			if (code == 0x45)
				key(0x48, down, ns); /* Pause */
			return;
		}
		/* E0h 2Ah / AAh, Print Screen's fake shifts, have no usage in the E0h table */
		key(k->Flags & RI_KEY_E0 ? hid_set1_e0[code] : hid_set1[code], down, ns);
	} else if (ri.header.dwType == RIM_TYPEMOUSE) {
		USHORT f = ri.data.mouse.usButtonFlags;
		uint32_t b = __atomic_load_n(&buttons, __ATOMIC_RELAXED);
		if (f & RI_MOUSE_LEFT_BUTTON_DOWN)
			b |= 1;
		if (f & RI_MOUSE_LEFT_BUTTON_UP)
			b &= ~1u;
		if (f & RI_MOUSE_RIGHT_BUTTON_DOWN)
			b |= 2;
		if (f & RI_MOUSE_RIGHT_BUTTON_UP)
			b &= ~2u;
		__atomic_store_n(&buttons, b, __ATOMIC_RELEASE);
		if (f)
			__atomic_store_n(&stamp, ns, __ATOMIC_RELEASE);
	}
}

void CTIL_N(hidb_pump)(void)
{
	DWORD i;
	uint64_t now = 0;
	int have_now = 0;
	xinput_init();
	if (!xinput_get_state)
		return;
	for (i = 0; i < XINPUT_SLOTS; i++) {
		struct xinput_state st;
		if (xinput_get_state(i, &st) == 0) {
			if (!pad_connected[i] || st.packet_number != pad_packet[i]) {
				if (!have_now) {
					now = CTIL_N(win_now_ns)();
					have_now = 1;
				}
				pad_connected[i] = 1;
				pad_packet[i] = st.packet_number;
				pad_stamp[i] = now;
			}
			pad_state[i] = st.gamepad;
		} else {
			pad_connected[i] = 0;
		}
	}
}

int CTIL_N(hidb_pad)(uint32_t slot, uint32_t *digital, int16_t axis[6])
{
	uint32_t d = 0;
	int i;
	int on = slot == 0;
	for (i = 0; i < 6; i++)
		axis[i] = 0;
	if (slot < XINPUT_SLOTS && pad_connected[slot]) {
		xinput_map(&pad_state[slot], &d, axis);
		on = 1;
	}
	if (slot == 0)
		ctil_hid_keypad(kb_down, &d, axis);
	*digital = d;
	return on ? 0 : -1;
}

const unsigned char *CTIL_N(hidb_keys)(void)
{
	return kb_down;
}

int CTIL_N(hidb_key_event)(uint32_t *event)
{
	uint32_t take = kb_take;
	if (take == __atomic_load_n(&kb_put, __ATOMIC_ACQUIRE))
		return -1;
	*event = kb_queue[take & 255];
	__atomic_store_n(&kb_take, take + 1, __ATOMIC_RELEASE);
	return 0;
}

int CTIL_N(hidb_pointer)(uint32_t panel, uint32_t *x, uint32_t *y)
{
	POINT p;
	RECT r;
	HWND under;
	uint32_t k;
	if (panel > 1 || !(__atomic_load_n(&buttons, __ATOMIC_ACQUIRE) & (1u << panel)) || !GetCursorPos(&p))
		return -1;
	under = WindowFromPoint(p);
	for (k = 0; k < CTIL_WIN_N; k++)
		if (under && CTIL_N(win_native)(k, CTIL_WIN_NATIVE_HWND) == (void *)under)
			break;
	if (k == CTIL_WIN_N || !ScreenToClient(under, &p) || !GetClientRect(under, &r) || p.x < 0 || p.y < 0)
		return -1;
	return CTIL_N(win_point)(k, (uint32_t)p.x, (uint32_t)p.y, (uint32_t)r.right, (uint32_t)r.bottom, x, y);
}

uint64_t CTIL_N(hidb_now)(void)
{
	return CTIL_N(win_now_ns)();
}

uint64_t CTIL_N(hidb_stamp)(uint32_t slot)
{
	uint64_t p = slot < XINPUT_SLOTS ? pad_stamp[slot] : 0;
	uint64_t k = slot == 0 ? __atomic_load_n(&stamp, __ATOMIC_ACQUIRE) : 0;
	return k > p ? k : p;
}
