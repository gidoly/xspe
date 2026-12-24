/* hidlat.c - the input latency of the sdl3 back end (docs/hid.md, "Latency"): a press to the guest's read.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * A virtual gamepad of SDL's own (SDL_AttachVirtualJoystick, no device and no window) stands for the user's:
 * its south button is pressed and released N times. After each change the guest reads at once, as a machine
 * does at its sample point: host_hid_sample (hid.c: the back end's pump, SDL's state of the pad read in place),
 * then the GameCube's button word by GC-PAD's transform (the expression gc_hidpad proves). Measured:
 *
 *   press to read  from the change (SDL_SetJoystickVirtualButton returned) to the guest's word holding it;
 *   event to read  from the event's stamp (SDL_GamepadButtonEvent's timestamp, set when SDL's pump read the
 *                  device) to the same read: hid.c's latency count;
 *   queued         reads that did not see the change at the first sample after it (must be 0: nothing is
 *                  queued between the host and the guest);
 *   empty slot     the same number of reads of a slot with no device, and the pumps that they cost: one each
 *                  16 ms is enough to find a pad plugged in.
 *
 * Exit status 0 when every change was seen at once and the empty slot did not pump more often than that, 1
 * otherwise. The times are printed, not checked.
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <SDL3/SDL.h>

#include "../../tools/ctil/resolute/hid/hid.h"

uint64_t CTIL_N(hid_clock_ns)(void)
{
	return SDL_GetTicksNS();
}

#ifdef CTIL_WINRAW_KB
/* Offset win_now_ns() by +1000s relative to SDL_GetTicksNS() so this test exercises two distinct clock domains
   (matching Windows QPC uptime vs SDL init ticks) and fails if pad stamps are not translated into win_now_ns(). */
#define HIDLAT_WIN_CLOCK_OFFSET_NS 1000000000000ULL
uint64_t CTIL_N(win_now_ns)(void)
{
	return SDL_GetTicksNS() + HIDLAT_WIN_CLOCK_OFFSET_NS;
}
#endif

/* the window layer the kit links beside hidsdl.c (window.c, winsdl.c), for its mouse as a pointer: this test opens
   no window, so there is none whose picture a click could fall in */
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

#include "../../tools/ctil/resolute/hid/hid.c"

/* GC-PAD's button transform (tests/golden/gc_hidpad.out), from the sample's word */
static uint32_t gc_buttons(uint64_t b)
{
	return (uint32_t)(((b & 2176) >> 7) | ((b & 49152) >> 6) | ((b & 608) >> 4) | ((b & 8192) >> 3) |
			  ((b & 256) >> 2) | ((b & 4112) >> 1) | ((b & 8) << 9));
}

static int cmp_u64(const void *a, const void *b)
{
	uint64_t x = *(const uint64_t *)a, y = *(const uint64_t *)b;
	return x < y ? -1 : x > y;
}

/* SDL asks a virtual gamepad for its state each time that it pumps, twice in one pump of the back end (SDL_PumpEvents,
   then sdl3.c's poll of the queue) */
static unsigned pumps;
static void SDLCALL count_pump(void *userdata)
{
	(void)userdata;
	pumps++;
}

int main(int argc, char **argv)
{
	int n = argc > 1 ? atoi(argv[1]) : 2000, i, queued = 0;
	uint64_t *d = calloc((size_t)n, sizeof *d), sum = 0, empty_ns;
	unsigned empty_pumps;
	SDL_VirtualJoystickDesc desc;
	SDL_JoystickID id;
	SDL_Joystick *js;
	struct ctil_hid_latency *l = &CTIL_N(hid_latency);
	SDL_SetHint(SDL_HINT_NO_SIGNAL_HANDLERS, "1");
	/* the virtual pad alone (it has no ids): a real one on this machine would take slot 0 */
	SDL_SetHint(SDL_HINT_GAMECONTROLLER_IGNORE_DEVICES_EXCEPT, "0x0000/0x0000");
	if (!d || !SDL_Init(SDL_INIT_GAMEPAD)) {
		fprintf(stderr, "hidlat: SDL_Init: %s\n", SDL_GetError());
		return 2;
	}
	SDL_INIT_INTERFACE(&desc);
	desc.type = SDL_JOYSTICK_TYPE_GAMEPAD;
	desc.naxes = SDL_GAMEPAD_AXIS_COUNT;
	desc.nbuttons = SDL_GAMEPAD_BUTTON_COUNT;
	desc.name = "hidlat virtual pad";
	desc.Update = count_pump;
	id = SDL_AttachVirtualJoystick(&desc);
	js = id ? SDL_OpenJoystick(id) : NULL;
	if (!js) {
		fprintf(stderr, "hidlat: a virtual gamepad: %s\n", SDL_GetError());
		return 2;
	}
	CTIL_N(host_hid_sample)(0);     /* the back end opens the gamepads there are: the virtual one, slot 0 */
	CTIL_N(host_hid_sample)(0);
	memset(l, 0, sizeof *l);
	for (i = 0; i < n; i++) {
		int down = !(i & 1);
		uint64_t t0, t1, s;
		SDL_SetJoystickVirtualButton(js, SDL_GAMEPAD_BUTTON_SOUTH, down);
		t0 = SDL_GetTicksNS();
		s = CTIL_N(host_hid_sample)(0);
		t1 = SDL_GetTicksNS();
		if (!!(gc_buttons(s) & 0x100) != down)
			queued++;
		d[i] = t1 - t0;
		sum += d[i];
	}
	pumps = 0;
	empty_ns = SDL_GetTicksNS();
	for (i = 0; i < n; i++)
		CTIL_N(host_hid_sample)(1);
	empty_ns = SDL_GetTicksNS() - empty_ns;
	empty_pumps = pumps;
	qsort(d, (size_t)n, sizeof *d, cmp_u64);
	printf("hidlat: SDL %d.%d.%d, %d changes of a virtual gamepad's button\n", SDL_MAJOR_VERSION, SDL_MINOR_VERSION,
	       SDL_MICRO_VERSION, n);
	printf("press to read: min %.1f us, median %.1f us, p99 %.1f us, max %.1f us, mean %.1f us\n", d[0] / 1e3,
	       d[n / 2] / 1e3, d[n * 99 / 100] / 1e3, d[n - 1] / 1e3, (double)sum / n / 1e3);
	printf("event to read: %llu reads after a newer event: min %.1f us, mean %.1f us, max %.1f us\n",
	       (unsigned long long)l->n, l->min_ns / 1e3, l->n ? (double)l->sum_ns / (double)l->n / 1e3 : 0.0,
	       l->max_ns / 1e3);
	printf("empty slot: %d reads in %.1f us, %u pumps\n", n, empty_ns / 1e3, empty_pumps);
	printf("queued: %d changes not seen at the first read after them\n", queued);
#ifdef CTIL_WINRAW_KB
	{
		uint64_t stamp0 = CTIL_N(hidb_stamp)(0);
		if (stamp0 < HIDLAT_WIN_CLOCK_OFFSET_NS || l->n == 0 || l->max_ns >= HIDLAT_WIN_CLOCK_OFFSET_NS / 2) {
			fprintf(stderr, "hidlat: clock mismatch (stamp=%llu, n=%llu, max_ns=%llu)\n",
				(unsigned long long)stamp0, (unsigned long long)l->n,
				(unsigned long long)l->max_ns);
			queued++;
		}
	}
#endif
	SDL_CloseJoystick(js);
	SDL_DetachVirtualJoystick(id);
	SDL_Quit();
	free(d);
	return queued || empty_pumps > 2 * (empty_ns / 16000000 + 1) ? 1 : 0;
}
