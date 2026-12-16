/* hidmsgtest.c - the winmm input back end (tools/ctil/resolute/win32/hidmsg.c) on a win_gdi window (window/winwin.c),
 * run on the Windows it is for: keystroke and mouse button messages posted to the window as the system sends them,
 * read back through the back end's calls. Each case prints "ok NAME" or "FAIL NAME: what"; the last line is
 * "hidmsgtest: N failed", the exit status N.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The cases:
 *   key        A down (make code 1Eh): usage 04h down, a queued event (usage, down); A up: up, an event
 *   repeat     A down twice, the second with bit 30 (the key's repeat): one event
 *   extended   Up (E0h 48h, bit 24) -> usage 52h, not keypad 8 (48h -> 60h)
 *   pause      VK_PAUSE with make code 45h -> usage 48h; VK_NUMLOCK with 45h extended -> 53h [W32-KEYMSG]
 *   modifier   Left Shift down (2Ah) -> the event's modifiers bit 1 (usage E1h)
 *   sys        Alt (38h) by WM_SYSKEYDOWN -> usage E2h down
 *   pad        slot 0 is the keyboard's pad: on; slot 1 (JOYSTICKID2, none on the test's machine) is not
 *   button     WM_LBUTTONDOWN -> panel 0 held where the cursor is over the window, else -1 said; WM_LBUTTONUP
 *              -> released
 * Built with backend.cmake's win_gdi flags plus CTIL_INPUT_WINMM (tests/win32/tests.cmake).
 * Compile: i686-w64-mingw32-gcc -std=c99 -O1 -mcrtdll=msvcrt-os -D_WIN32_WINDOWS=0x0410 -DWINVER=0x0410
 *          -D_WIN32_WINNT=0x0400 -DCTIL_WIN32_9X -DCTIL_PREFIX=t_ -DCTIL_WIN_N=1 '-DCTIL_WINDOW_HOST="win_gdi"'
 *          -DCTIL_WINDOW_WIN -DCTIL_WINDOW_GDI -DCTIL_WINDOW_NO_VULKAN -DKIT_MODEL_WINDOW_DYNAMIC=1
 *          -DCTIL_INPUT_WINMM -DCTIL_INPUT_EXTERN -I tools/ctil/resolute/common -I tools/ctil/resolute/window
 *          tests/win32/hidmsgtest.c tools/ctil/resolute/window/window.c tools/ctil/resolute/window/winwin.c
 *          tools/ctil/resolute/win32/hidmsg.c -luser32 -lgdi32 -lwinmm -o HIDMSG.EXE */
#include <stdint.h>
#include <stdio.h>

#include <windows.h>

#include "../../tools/ctil/resolute/hid/hid.h"
#include "../../tools/ctil/resolute/window/window.h"
#include "framenone.h"

/* the platform's clock (unix.c's): window.c's none back end reads it */
uint64_t CTIL_N(host_real_usec)(void) { return 1; }

uint64_t CTIL_N(hidb_now)(void);
void CTIL_N(hidb_pump)(void);
int CTIL_N(hidb_pad)(uint32_t slot, uint32_t *digital, int16_t axis[6]);
const unsigned char *CTIL_N(hidb_keys)(void);
int CTIL_N(hidb_key_event)(uint32_t *event);
int CTIL_N(hidb_pointer)(uint32_t panel, uint32_t *x, uint32_t *y);

static int failed;
static HWND hwnd;

#define CHECK(name, cond, ...)                                                                                       \
	do {                                                                                                         \
		if (cond) {                                                                                          \
			printf("ok %s\n", name);                                                                     \
		} else {                                                                                             \
			printf("FAIL %s: ", name);                                                                   \
			printf(__VA_ARGS__);                                                                         \
			printf("\n");                                                                                \
			failed++;                                                                                    \
		}                                                                                                    \
	} while (0)

/* a keystroke message as the system makes it: the repeat count 1, the make code, E0h, the previous state, up */
static void post_key(UINT msg, WPARAM vk, unsigned code, int e0, int prev, int up)
{
	LPARAM lp = (LPARAM)(1u | (uint32_t)code << 16 | (uint32_t)e0 << 24 | (uint32_t)prev << 30 | (uint32_t)up << 31);
	PostMessageA(hwnd, msg, vk, lp);
}

/* the messages handled by the pump thread: a round trip to it */
static void settle(void)
{
	SendMessageA(hwnd, WM_NULL, 0, 0);
	Sleep(20);
}

/* the queued events now, into E (at most N) -> how many */
static int events(uint32_t *e, int n)
{
	int k = 0;
	uint32_t v;
	while (CTIL_N(hidb_key_event)(&v) == 0)
		if (k < n)
			e[k++] = v;
	return k;
}

int main(void)
{
	const unsigned char *keys;
	uint32_t e[16], d, x, y;
	int16_t ax[6];
	int n;
	setvbuf(stdout, NULL, _IONBF, 0);
	if (CTIL_N(win_open)(0, 320, 240, 0) != 0) {
		printf("FAIL open: no window\nhidmsgtest: 1 failed\n");
		return 1;
	}
	hwnd = (HWND)CTIL_N(win_native)(0, CTIL_WIN_NATIVE_HWND);
	keys = CTIL_N(hidb_keys)();
	events(e, 16);

	post_key(WM_KEYDOWN, 'A', 0x1E, 0, 0, 0);
	settle();
	n = events(e, 16);
	CHECK("key-down", keys[0x04] && n == 1 && (e[0] & 0xFFFF) == 0x04 && (e[0] >> 16 & 1),
	      "usage 04h %u, %d events, the first %08x", keys[0x04], n, n ? e[0] : 0);
	post_key(WM_KEYDOWN, 'A', 0x1E, 0, 1, 0);
	settle();
	n = events(e, 16);
	CHECK("repeat", keys[0x04] && n == 0, "a repeat queued %d events", n);
	post_key(WM_KEYUP, 'A', 0x1E, 0, 1, 1);
	settle();
	n = events(e, 16);
	CHECK("key-up", !keys[0x04] && n == 1 && (e[0] & 0xFFFF) == 0x04 && !(e[0] >> 16 & 1),
	      "usage 04h %u, %d events, the first %08x", keys[0x04], n, n ? e[0] : 0);

	post_key(WM_KEYDOWN, VK_UP, 0x48, 1, 0, 0);
	settle();
	CHECK("extended", keys[0x52] && !keys[0x60], "Up 52h %u, keypad 8 60h %u", keys[0x52], keys[0x60]);
	post_key(WM_KEYUP, VK_UP, 0x48, 1, 1, 1);

	post_key(WM_KEYDOWN, VK_PAUSE, 0x45, 0, 0, 0);
	post_key(WM_KEYDOWN, VK_NUMLOCK, 0x45, 1, 0, 0);
	settle();
	CHECK("pause", keys[0x48] && keys[0x53], "Pause 48h %u, Num Lock 53h %u", keys[0x48], keys[0x53]);
	post_key(WM_KEYUP, VK_PAUSE, 0x45, 0, 1, 1);
	post_key(WM_KEYUP, VK_NUMLOCK, 0x45, 1, 1, 1);
	settle();
	events(e, 16);

	post_key(WM_KEYDOWN, VK_SHIFT, 0x2A, 0, 0, 0);
	settle();
	n = events(e, 16);
	CHECK("modifier", keys[0xE1] && n == 1 && (e[0] >> 24 & 2), "Left Shift E1h %u, %d events, the first %08x",
	      keys[0xE1], n, n ? e[0] : 0);
	post_key(WM_KEYUP, VK_SHIFT, 0x2A, 0, 1, 1);

	post_key(WM_SYSKEYDOWN, VK_MENU, 0x38, 0, 0, 0);
	settle();
	CHECK("sys", keys[0xE2], "Left Alt E2h %u", keys[0xE2]);
	post_key(WM_SYSKEYUP, VK_MENU, 0x38, 0, 1, 1);
	settle();
	events(e, 16);

	CTIL_N(hidb_pump)();
	CHECK("pad", CTIL_N(hidb_pad)(0, &d, ax) == 0 && CTIL_N(hidb_pad)(1, &d, ax) == -1,
	      "slot 0 on, slot 1 (no joystick) off");

	{
		RECT r;
		POINT c;
		int held, released;
		GetClientRect(hwnd, &r);
		c.x = r.right / 2;
		c.y = r.bottom / 2;
		ClientToScreen(hwnd, &c);
		SetForegroundWindow(hwnd);
		SetCursorPos(c.x, c.y);
		PostMessageA(hwnd, WM_LBUTTONDOWN, MK_LBUTTON, MAKELPARAM(r.right / 2, r.bottom / 2));
		settle();
		held = CTIL_N(hidb_pointer)(0, &x, &y);
		PostMessageA(hwnd, WM_LBUTTONUP, 0, MAKELPARAM(r.right / 2, r.bottom / 2));
		settle();
		released = CTIL_N(hidb_pointer)(0, &x, &y);
		CHECK("button", held == 0 && released == -1, "held %d (at %u, %u), released %d", held, x, y, released);
	}

	CTIL_N(win_close)(0);
	printf("hidmsgtest: %d failed\n", failed);
	return failed;
}
