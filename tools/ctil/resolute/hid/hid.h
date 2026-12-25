/* hid.h - the abstract HID state (src/lib/hid.lisp, docs/hid.md): its arrays, read in place.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Not a resolute of its own name: the platform resolutes (unix, win32, dos) include this header from theirs
 * and hid.c from their C file, so that every build and every test that compiles a platform has it.
 *
 * The state is a structure of arrays, written in place by the build's input back end (XSPE_INPUT_HOST:
 * CTIL_INPUT_SDL3 the sdl3 resolute's hidsdl.c, and so on, each with CTIL_INPUT_EXTERN; else none, hid.c's
 * own) and by the pad script's layer, at the guest's sample point (host_hid_sample). The description's
 * reads of an axis, a key or a stamp are the loads below, inline.
 */
#ifndef CTIL_HID_H
#define CTIL_HID_H

#include <stdint.h>

#include "ctilrt.h"

enum { CTIL_HID_SLOTS = 8, CTIL_HID_AXES = 8, CTIL_HID_KEYS = 512 };

struct ctil_hid_state {
	uint32_t buttons[CTIL_HID_SLOTS];               /* the abstract buttons (src/lib/hid.lisp *HID-CONTROLS*) */
	int16_t axis[CTIL_HID_AXES][CTIL_HID_SLOTS];    /* lx ly rx ry (y down), lt rt (0..32767), by axis then slot */
	uint8_t connected[CTIL_HID_SLOTS];
	uint64_t stamp_ns[CTIL_HID_SLOTS];              /* the host's newest input event of the slot (0: none) */
	uint64_t read_ns[CTIL_HID_SLOTS];               /* the guest's last sample */
	const unsigned char *keys;                      /* the back end's keys down by usage, CTIL_HID_KEYS of them */
	unsigned char script_keys[CTIL_HID_KEYS];       /* the script's keys down */
	uint8_t devices_off;                            /* 1: the host's devices are not read (host_hid_devices) */
};
extern struct ctil_hid_state CTIL_N(hid);

/* ON 0: the back end is never asked from here on (src/lib/hid.lisp HOST-HID-DEVICES) */
void CTIL_N(host_hid_devices)(uint32_t on);

/* sample SLOT now (src/lib/hid.lisp HOST-HID-SAMPLE) -> its buttons, bit 32 when it is connected */
uint64_t CTIL_N(host_hid_sample)(uint32_t slot);

static inline int32_t CTIL_N(host_hid_axis)(uint32_t slot, uint32_t axis)
{
	return slot < CTIL_HID_SLOTS && axis < CTIL_HID_AXES ? CTIL_N(hid).axis[axis][slot] : 0;
}

static inline uint8_t CTIL_N(host_hid_key)(uint32_t usage)
{
	if (usage >= CTIL_HID_KEYS)
		return 0;
	return (uint8_t)((CTIL_N(hid).keys && CTIL_N(hid).keys[usage]) | CTIL_N(hid).script_keys[usage]);
}

static inline uint64_t CTIL_N(host_hid_stamp)(uint32_t slot)
{
	return slot < CTIL_HID_SLOTS ? CTIL_N(hid).stamp_ns[slot] : 0;
}

/* the interfaces of src/lib/hosts.lisp, on the abstract state */
uint64_t CTIL_N(host_pad_state)(uint32_t port);
uint32_t CTIL_N(host_pad_axes)(uint32_t port);
uint64_t CTIL_N(host_pointer)(uint32_t panel);
uint32_t CTIL_N(host_key_event)(void);
void CTIL_N(host_pad_script_step)(uint64_t frame);

/* the host keyboard's raw stream (src/lib/hidpath.lisp, docs/hid.md "Paths"): the next byte, 0x100 when none waits
   (only the dos back end has one: the 8042's set-1 bytes); and a byte into the back end's own decoder, the tests'
   injection (a no-op without one) */
uint32_t CTIL_N(host_kbd_byte)(void);
void CTIL_N(host_kbd_feed)(uint32_t b);

/* ---- a back end's side (the none back end is hid.c's own) ----
 * pump: the host's input now (events read, their stamps kept); pad: SLOT's buttons and axes as the host has
 * them -> 0, or -1 when the slot has no device; keys: the keys down by usage (CTIL_HID_KEYS bytes, the
 * back end's own array, read in place), or NULL; key_event: the next key event, oldest first, as
 * host_key_event gives it -> 0, or -1 for none; pointer: touch panel PANEL as host_pointer's x and y -> 0 for mouse
 * or unknown, 1 for a finger/touch, or -1 when not touched; now: the back end's monotonic clock, nanoseconds (its stamps' clock); stamp: the
 * newest event of SLOT's device on that clock */
void CTIL_N(hidb_pump)(void);
int CTIL_N(hidb_pad)(uint32_t slot, uint32_t *buttons, int16_t axis[6]);
const unsigned char *CTIL_N(hidb_keys)(void);
int CTIL_N(hidb_key_event)(uint32_t *event);
int CTIL_N(hidb_pointer)(uint32_t panel, uint32_t *x, uint32_t *y);
uint64_t CTIL_N(hidb_now)(void);
uint64_t CTIL_N(hidb_stamp)(uint32_t slot);

/* the platform's monotonic clock, nanoseconds (unix.c, win32.c, dos.c): the none back end's */
uint64_t CTIL_N(hid_clock_ns)(void);

/* the measured latency (docs/hid.md, "Latency"): for every sample that found a newer host event than the
 * slot's last sample did, the time from the event to the sample, in nanoseconds: the count, the sum, the
 * least and the most */
struct ctil_hid_latency {
	uint64_t n, sum_ns, min_ns, max_ns;
};
extern struct ctil_hid_latency CTIL_N(hid_latency);

/* ---- what back ends share ---- */
/* the abstract buttons (src/lib/hid.lisp *HID-CONTROLS*: CellPadData's digital1 | digital2 << 8) */
enum {
	CTIL_HID_SELECT = 0x01, CTIL_HID_L3 = 0x02, CTIL_HID_R3 = 0x04, CTIL_HID_START = 0x08, CTIL_HID_UP = 0x10,
	CTIL_HID_RIGHT = 0x20, CTIL_HID_DOWN = 0x40, CTIL_HID_LEFT = 0x80, CTIL_HID_L2 = 0x100, CTIL_HID_R2 = 0x200,
	CTIL_HID_L1 = 0x400, CTIL_HID_R1 = 0x800, CTIL_HID_NORTH = 0x1000, CTIL_HID_EAST = 0x2000,
	CTIL_HID_SOUTH = 0x4000, CTIL_HID_WEST = 0x8000, CTIL_HID_HOME = 0x10000, CTIL_HID_MISC1 = 0x20000
};

#include "hidkeypad.h"

/* the keyboard as slot 0's pad (docs/hid.md, "The keyboard as a pad"): K the keys down by usage ([HID-UT] page
   07h); the table solved at build time from the keys' places (hidkeypad.h, src/lib/hidkeys.lisp). A button's key
   ORs its bit into *D; a stick axis's key alone sets it to its end over AX's (the device's) */
static inline void ctil_hid_keypad(const unsigned char *k, uint32_t *d, int16_t ax[6])
{
	unsigned i, minus = 0, plus = 0;
	for (i = 0; i < sizeof ctil_hid_keypad_keys / sizeof ctil_hid_keypad_keys[0]; i++) {
		if (!k[ctil_hid_keypad_keys[i].usage])
			continue;
		if (ctil_hid_keypad_keys[i].kind == 0)
			*d |= 1u << ctil_hid_keypad_keys[i].index;
		else if (ctil_hid_keypad_keys[i].kind == 1)
			minus |= 1u << ctil_hid_keypad_keys[i].index;
		else
			plus |= 1u << ctil_hid_keypad_keys[i].index;
	}
	for (i = 0; i < 4; i++)
		if ((minus ^ plus) >> i & 1)
			ax[i] = minus >> i & 1 ? -32768 : 32767;
}

/* a PC gameport's axis from its one-shot's time (src/lib/hid.lisp HID-GAMEPORT-AXIS, the same function):
   RAW, LO, MID, HI in one unit -> -32768 at LO, 0 at MID, 32767 at HI, each half linear; 0 for RAW 0 */
static inline int16_t ctil_hid_gameport_axis(uint64_t raw, uint64_t lo, uint64_t mid, uint64_t hi)
{
	uint64_t q;
	if (raw == 0 || lo >= mid || hi <= mid)
		return 0;
	if (raw < mid) {
		q = (mid - (raw > lo ? raw : lo)) * 32768u / (mid - lo);
		return (int16_t)-(int32_t)(q < 32768u ? q : 32768u);
	}
	q = ((raw < hi ? raw : hi) - mid) * 32767u / (hi - mid);
	return (int16_t)(q < 32767u ? q : 32767u);
}
/* the ends from the centre alone (HID-GAMEPORT-LO, -HI): the pot's model, 24.2 us and 1124.2 us about 574.2 */
static inline uint64_t ctil_hid_gameport_lo(uint64_t mid) { return mid * 242u / 5742u; }
static inline uint64_t ctil_hid_gameport_hi(uint64_t mid) { return mid * 11242u / 5742u; }

#endif
