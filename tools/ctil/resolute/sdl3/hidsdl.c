/* hidsdl.c - the sdl3 input back end (XSPE_INPUT_HOST=sdl3): the abstract HID state (tools/ctil/resolute/hid)
 * from SDL 3's gamepads, keyboard and mouse.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Compiled only in a build whose input host is sdl3 (cmake/kit.cmake, CTIL_INPUT_SDL3). Its functions are
 * hid.h's back end side; the window's events come here from sdl3.c's poll (sdl3_hid_event).
 *
 * In place, with no copy of an event: the keyboard's state is SDL's own array (SDL_GetKeyboardState, indexed
 * by scancode, which is the key's USB HID usage, page 07h [SDL3PAD] [HID-UT]); a gamepad's buttons and axes
 * are read from SDL's state of the device (SDL_GetGamepadButton, SDL_GetGamepadAxis) at the guest's sample,
 * after SDL_PumpEvents has read the devices. The events serve only for their stamps (SDL_CommonEvent's
 * timestamp, SDL_GetTicksNS's clock) and for the key events' order, which a guest keyboard's FIFO keeps.
 *
 * Slots: slot 0 is the first gamepad and, while the window has focus, the keyboard as a pad; slot k the
 * (k+1)th gamepad, in the order SDL found them.
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#include <SDL3/SDL.h>

#include "sdl3.h"
#include "../hid/hid.h"
#include "../window/window.h"

#ifdef CTIL_WINRAW_KB
void CTIL_N(ctil_winraw_keypad)(uint32_t *digital, int16_t axis[6]);
uint64_t CTIL_N(ctil_winraw_stamp)(void);
uint64_t CTIL_N(win_now_ns)(void);
#endif

static uint64_t sdl_to_hid_stamp(uint64_t ev_ts)
{
#ifdef CTIL_WINRAW_KB
	uint64_t now_win = CTIL_N(win_now_ns)();
	uint64_t now_sdl = SDL_GetTicksNS();
	if (ev_ts <= now_sdl) {
		uint64_t age = now_sdl - ev_ts;
		return age <= now_win ? now_win - age : 0;
	}
	return now_win;
#else
	return ev_ts;
#endif
}

static SDL_Gamepad *pads[CTIL_HID_SLOTS];
static uint64_t pad_stamp[CTIL_HID_SLOTS];
static int input_ready;

/* the window's key events, for hidb_key_event: oldest first */
static uint32_t keys_queued[256];
static unsigned keys_at, keys_n;

/* SDL's modifiers as the HID boot report's byte: left Ctrl, Shift, Alt, GUI, then the right ones */
static uint32_t hid_mods(SDL_Keymod m)
{
	return (m & SDL_KMOD_LCTRL ? 0x01u : 0) | (m & SDL_KMOD_LSHIFT ? 0x02u : 0) | (m & SDL_KMOD_LALT ? 0x04u : 0) |
	       (m & SDL_KMOD_LGUI ? 0x08u : 0) | (m & SDL_KMOD_RCTRL ? 0x10u : 0) | (m & SDL_KMOD_RSHIFT ? 0x20u : 0) |
	       (m & SDL_KMOD_RALT ? 0x40u : 0) | (m & SDL_KMOD_RGUI ? 0x80u : 0);
}

static int slot_of(SDL_JoystickID id)
{
	int i;
	for (i = 0; i < CTIL_HID_SLOTS; i++)
		if (pads[i] && SDL_GetGamepadID(pads[i]) == id)
			return i;
	return -1;
}

static void pad_open(SDL_JoystickID id)
{
	int i;
	if (slot_of(id) >= 0)
		return;
	for (i = 0; i < CTIL_HID_SLOTS; i++)
		if (!pads[i]) {
			pads[i] = SDL_OpenGamepad(id);
			return;
		}
}

/* an event of the window's poll (sdl3.c): a key queued, a gamepad opened or closed, a stamp kept */
void CTIL_N(sdl3_hid_event)(const SDL_Event *e)
{
	int s;
	switch (e->type) {
	case SDL_EVENT_KEY_DOWN:
	case SDL_EVENT_KEY_UP:
		pad_stamp[0] = e->key.timestamp;
		/* an SDL scancode is the key's USB HID usage (page 7); those past the keyboard page's E7h are not keys */
		if (e->key.scancode == SDL_SCANCODE_UNKNOWN || (unsigned)e->key.scancode > 0xE7 || keys_n == 256)
			return;
		keys_queued[(keys_at + keys_n++) & 255] =
			(uint32_t)e->key.scancode | (e->key.down ? 1u << 16 : 0) | hid_mods(e->key.mod) << 24;
		return;
	case SDL_EVENT_GAMEPAD_ADDED:
		pad_open(e->gdevice.which);
		return;
	case SDL_EVENT_GAMEPAD_REMOVED:
		s = slot_of(e->gdevice.which);
		if (s >= 0) {
			SDL_CloseGamepad(pads[s]);
			pads[s] = NULL;
		}
		return;
	case SDL_EVENT_GAMEPAD_BUTTON_DOWN:
	case SDL_EVENT_GAMEPAD_BUTTON_UP:
		s = slot_of(e->gbutton.which);
		if (s >= 0)
			pad_stamp[s] = sdl_to_hid_stamp(e->gbutton.timestamp);
		return;
	case SDL_EVENT_GAMEPAD_AXIS_MOTION:
		s = slot_of(e->gaxis.which);
		if (s >= 0)
			pad_stamp[s] = sdl_to_hid_stamp(e->gaxis.timestamp);
		return;
	default:
		return;
	}
}

static int input_open(void)
{
	if (!input_ready) {
#ifdef CTIL_WINRAW_KB
		/* Preserve console Ctrl+C handling (win_raw does not link winsdl.c) and allow SDL3 HIDAPI/gamepad
		   events when the foreground window is win_raw's HWND rather than an SDL_Window. */
		SDL_SetHint(SDL_HINT_NO_SIGNAL_HANDLERS, "1");
		SDL_SetHint(SDL_HINT_JOYSTICK_ALLOW_BACKGROUND_EVENTS, "1");
#endif
		input_ready = SDL_InitSubSystem(SDL_INIT_GAMEPAD) ? 1 : -1;
		if (input_ready > 0) {
			int n = 0, i;
			SDL_JoystickID *ids = SDL_GetGamepads(&n);
			for (i = 0; ids && i < n; i++)
				pad_open(ids[i]);
			SDL_free(ids);
		}
	}
	return input_ready > 0;
}

/* A guest reads every slot it has, and most are empty: they look for a pad plugged in this often. */
#define EMPTY_SLOT_PUMP_NS 16000000ull

static uint64_t last_pump_ns;

static void hidb_pump_now(void)
{
	if (!input_open())
		return;
	last_pump_ns = SDL_GetTicksNS();
#ifdef CTIL_WINRAW_KB
	{
		SDL_Event ev;
		while (SDL_PollEvent(&ev))
			CTIL_N(sdl3_hid_event)(&ev);
	}
#else
	SDL_PumpEvents();
	CTIL_N(sdl3_poll)();
#endif
}

/* for the slots with no device; a slot that has one pumps in hidb_pad at each read, for the guest waits on its state */
void CTIL_N(hidb_pump)(void)
{
	if (last_pump_ns == 0 || SDL_GetTicksNS() - last_pump_ns >= EMPTY_SLOT_PUMP_NS)
		hidb_pump_now();
}

/* SLOT has a device: its gamepad, or the window's keyboard as slot 0 */
static int slot_has_device(uint32_t slot)
{
	if (slot >= CTIL_HID_SLOTS)
		return 0;
#ifndef CTIL_WINRAW_KB
	if (slot == 0 && CTIL_N(sdl3_window)())
		return 1;
#endif
	return pads[slot] != NULL;
}

enum { SELECT = CTIL_HID_SELECT, L3 = CTIL_HID_L3, R3 = CTIL_HID_R3, START = CTIL_HID_START, UP = CTIL_HID_UP,
       RIGHT = CTIL_HID_RIGHT, DOWN = CTIL_HID_DOWN, LEFT = CTIL_HID_LEFT, L2 = CTIL_HID_L2, R2 = CTIL_HID_R2,
       L1 = CTIL_HID_L1, R1 = CTIL_HID_R1, TRIANGLE = CTIL_HID_NORTH, CIRCLE = CTIL_HID_EAST, CROSS = CTIL_HID_SOUTH,
       SQUARE = CTIL_HID_WEST, HOME = CTIL_HID_HOME, MISC1 = CTIL_HID_MISC1 };

/* SDL's standard gamepad, by place [SDL3PAD] */
static const struct { SDL_GamepadButton b; unsigned bit; } buttons[] = {
	{SDL_GAMEPAD_BUTTON_DPAD_UP, UP}, {SDL_GAMEPAD_BUTTON_DPAD_DOWN, DOWN},
	{SDL_GAMEPAD_BUTTON_DPAD_LEFT, LEFT}, {SDL_GAMEPAD_BUTTON_DPAD_RIGHT, RIGHT},
	{SDL_GAMEPAD_BUTTON_SOUTH, CROSS}, {SDL_GAMEPAD_BUTTON_EAST, CIRCLE},
	{SDL_GAMEPAD_BUTTON_WEST, SQUARE}, {SDL_GAMEPAD_BUTTON_NORTH, TRIANGLE},
	{SDL_GAMEPAD_BUTTON_LEFT_SHOULDER, L1}, {SDL_GAMEPAD_BUTTON_RIGHT_SHOULDER, R1},
	{SDL_GAMEPAD_BUTTON_LEFT_STICK, L3}, {SDL_GAMEPAD_BUTTON_RIGHT_STICK, R3},
	{SDL_GAMEPAD_BUTTON_START, START}, {SDL_GAMEPAD_BUTTON_BACK, SELECT},
	{SDL_GAMEPAD_BUTTON_GUIDE, HOME}, {SDL_GAMEPAD_BUTTON_MISC1, MISC1},
};

int CTIL_N(hidb_pad)(uint32_t slot, uint32_t *digital, int16_t axis[6])
{
	uint32_t d = 0;
	SDL_Gamepad *g;
#ifndef CTIL_WINRAW_KB
	SDL_Window *window = CTIL_N(sdl3_window)();
#endif
	size_t i;
	if (slot_has_device(slot))
		hidb_pump_now();
	g = slot < CTIL_HID_SLOTS ? pads[slot] : NULL; /* after the pump, which closes a pad that was unplugged */
	for (i = 0; i < 6; i++)
		axis[i] = 0;
	if (g) {
		for (i = 0; i < sizeof buttons / sizeof buttons[0]; i++)
			if (SDL_GetGamepadButton(g, buttons[i].b))
				d |= buttons[i].bit;
		axis[0] = SDL_GetGamepadAxis(g, SDL_GAMEPAD_AXIS_LEFTX);
		axis[1] = SDL_GetGamepadAxis(g, SDL_GAMEPAD_AXIS_LEFTY);
		axis[2] = SDL_GetGamepadAxis(g, SDL_GAMEPAD_AXIS_RIGHTX);
		axis[3] = SDL_GetGamepadAxis(g, SDL_GAMEPAD_AXIS_RIGHTY);
		axis[4] = SDL_GetGamepadAxis(g, SDL_GAMEPAD_AXIS_LEFT_TRIGGER);
		axis[5] = SDL_GetGamepadAxis(g, SDL_GAMEPAD_AXIS_RIGHT_TRIGGER);
		if (axis[4] > 16384)
			d |= L2;
		if (axis[5] > 16384)
			d |= R2;
	}
#ifdef CTIL_WINRAW_KB
	if (slot == 0)
		CTIL_N(ctil_winraw_keypad)(&d, axis);
#else
	if (slot == 0 && window)
		ctil_hid_keypad((const unsigned char *)SDL_GetKeyboardState(NULL), &d, axis);
#endif
	*digital = d;
	return slot == 0 || g ? 0 : -1;
}

#ifndef CTIL_WINRAW_KB
/* SDL's own array of the keys down, by scancode = usage: the state's keyboard, read in place */
const unsigned char *CTIL_N(hidb_keys)(void)
{
	return CTIL_N(sdl3_window)() ? (const unsigned char *)SDL_GetKeyboardState(NULL) : NULL;
}

int CTIL_N(hidb_key_event)(uint32_t *event)
{
	if (!CTIL_N(sdl3_window)())
		return -1;
	if (!keys_n)
		hidb_pump_now();
	if (!keys_n)
		return -1;
	*event = keys_queued[keys_at];
	keys_at = (keys_at + 1) & 255;
	keys_n--;
	return 0;
}

/* the window's mouse as touch panel PANEL: its left button (PANEL 0) or its right button (1) held over a window ->
   0 with X and Y its place in the machine's picture, 0..65535 across it from the top left (window.c win_point: the
   screen under the mouse, in whichever window the multiplexer or the layout put it) */
int CTIL_N(hidb_pointer)(uint32_t panel, uint32_t *x, uint32_t *y)
{
	float fx = 0, fy = 0;
	int w = 0, h = 0;
	uint32_t k;
	SDL_MouseButtonFlags b;
	SDL_Window *focus;
	if (!CTIL_N(sdl3_window)() || panel > 1)
		return -1;
	SDL_PumpEvents();
	b = SDL_GetMouseState(&fx, &fy);
	focus = SDL_GetMouseFocus();
	if (!(b & (panel ? SDL_BUTTON_RMASK : SDL_BUTTON_LMASK)) || !focus || !SDL_GetWindowSize(focus, &w, &h) ||
	    w <= 0 || h <= 0)
		return -1;
	for (k = 0; k < CTIL_WIN_N; k++)
		if (CTIL_N(win_native)(k, CTIL_WIN_NATIVE_SDL) == (void *)focus)
			break;
	if (k == CTIL_WIN_N)
		return -1;
	fx = fx < 0 ? 0 : fx > (float)(w - 1) ? (float)(w - 1) : fx;
	fy = fy < 0 ? 0 : fy > (float)(h - 1) ? (float)(h - 1) : fy;
	return CTIL_N(win_point)(k, (uint32_t)fx, (uint32_t)fy, (uint32_t)w, (uint32_t)h, x, y);
}

uint64_t CTIL_N(hidb_now)(void)
{
	return SDL_GetTicksNS();
}
#endif

uint64_t CTIL_N(hidb_stamp)(uint32_t slot)
{
	uint64_t p = slot < CTIL_HID_SLOTS ? pad_stamp[slot] : 0;
#ifdef CTIL_WINRAW_KB
	uint64_t k = slot == 0 ? CTIL_N(ctil_winraw_stamp)() : 0;
	return k > p ? k : p;
#else
	return p;
#endif
}
