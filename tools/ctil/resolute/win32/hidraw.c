/* hidraw.c - the rawinput input back end (XSPE_INPUT_HOST=rawinput*, docs/hid.md "The rawinput back end"): the
 * abstract HID state (tools/ctil/resolute/hid) from Win32's raw input, with the win_raw window host.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Compiled in a build whose input host is rawinput, rawinput_hid, rawinput_hid_xinput, rawinput_xinput, or
 * rawinput_xinput_dll (cmake/kit.cmake, CTIL_INPUT_RAWINPUT, CTIL_INPUT_EXTERN); its window host must be win_raw
 * (cmake/switch.cmake refuses another): the WM_INPUT messages reach winwin.c's window procedure on its pump thread,
 * which hands each one here (winraw_input) [W32-RAW].
 *
 * The keyboard (usage page 01h, usage 06h) and mouse (02h) are registered for window 0 with neither RIDEV_INPUTSINK
 * nor RIDEV_NOLEGACY: the input is the run's while one of its windows has the focus, and legacy messages stay so
 * the window menu, Alt+F4 and the cursor's place still work. When CTIL_RAWINPUT_HID is defined (rawinput_hid or
 * rawinput_hid_xinput), HID gamepads (01h: 05h) and joysticks (01h: 04h) are also registered with RIDEV_INPUTSINK
 * and parsed directly from RIM_TYPEHID report bytes via hidparse (HidP_GetCaps, HidP_GetButtonCaps,
 * HidP_GetValueCaps, HidP_GetUsages, HidP_GetUsageValue) [W32-HIDP] on the win_raw pump thread.
 *
 * When CTIL_XINPUT is defined (rawinput_xinput, rawinput_xinput_dll, or rawinput_hid_xinput), Xbox XInput
 * gamepads in slots 0..3 are polled by hidxinput.c through ctil_xinput_pump / ctil_xinput_pad / ctil_xinput_stamp.
 * When both CTIL_RAWINPUT_HID and CTIL_XINPUT are defined, raw HID devices whose RIDI_DEVICENAME contains "IG_"
 * (XInput interfaces) are skipped on the HID path so Xbox pads are not double-counted, and non-XInput USB/BT HID
 * pads (DualSense, Switch Pro, DirectInput HID pads) fill the remaining slots. Slot 0 always connects via the
 * keyboard-as-pad table (ctil_hid_keypad), merged on top of any controller.
 *
 * The keyboard: RAWKEYBOARD's MakeCode is the set-1 make code, with RI_KEY_E0 / RI_KEY_E1 for its prefixes and
 * RI_KEY_BREAK for a release; hidset1.h (the dos back end's table, [KEYCODEMAPDB]) gives its usage, into the state
 * and queue that hidwin.h keeps (shared with hidmsg.c, the winmm back end).
 *
 * The mouse as the touch panels: its left button (panel 0) or right button (1), from RAWMOUSE's button flags; the
 * place is the cursor's in the window under it, through window.c win_point (the screen under the cursor).
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <windows.h>
#ifdef CTIL_RAWINPUT_HID
#include <hidsdi.h>
#endif

#include "../hid/hid.h"
#ifdef CTIL_RAWINPUT_HID
#include "../hid/hidpad.h"
#endif
#include "../window/window.h"
#include "../dos/hidset1.h"
#include "hidwin.h"

/* the window (window/winwin.c) registers the devices and passes WM_INPUT on in a build that says one of these: without them
   this file would hear no key, and nothing would say so */
#if !defined(CTIL_INPUT_RAWINPUT) && !defined(CTIL_WINRAW_KB)
#error "hidraw.c: the build gives neither CTIL_INPUT_RAWINPUT (cmake/inputhost.cmake) nor CTIL_WINRAW_KB (cmake/kit.cmake)"
#endif

void CTIL_N(winraw_register)(HWND hwnd);
void CTIL_N(winraw_input)(HWND hwnd, LPARAM lparam, uint64_t ns);
void CTIL_N(winraw_blur)(uint64_t ns);
void CTIL_N(winraw_pointer)(uint32_t pid, int down, int is_touch, uint64_t ns);
void CTIL_N(winraw_device_change)(void);
#ifdef CTIL_XINPUT
void CTIL_N(ctil_xinput_pump)(void);
void CTIL_N(ctil_xinput_enable)(void);
void CTIL_N(ctil_xinput_on_device_change)(void);
int CTIL_N(ctil_xinput_pad)(uint32_t slot, uint32_t *digital, int16_t axis[6]);
uint64_t CTIL_N(ctil_xinput_stamp)(uint32_t slot);
#endif

static int kb_e1;                               /* Pause: E1h 1Dh 45h, the 1Dh seen */

#ifdef CTIL_RAWINPUT_HID
enum { RAWHID_MAX_BUTTONS = 64 };

struct rawhid_axis {
	uint8_t present;
	USAGE usage_page;
	USAGE usage;
	uint16_t link_collection;
	int32_t logical_min;
	int32_t logical_max;
	uint16_t bit_size;
};

struct rawhid_hat {
	uint8_t present;
	USAGE usage_page;
	USAGE usage;
	uint16_t link_collection;
	int32_t logical_min;
	int32_t logical_max;
};

struct rawhid_dev {
	HANDLE hdevice;
	uint8_t active;
	uint8_t is_xinput_ig;
	uint16_t vid;
	uint16_t pid;
	PHIDP_PREPARSED_DATA preparsed;
	HIDP_CAPS caps;
	USAGE button_page;
	uint16_t button_count;
	uint8_t button_order;                   /* CTIL_HID_ORDER_* */
	struct rawhid_axis axis[6];             /* 0=lx, 1=ly, 2=rx, 3=ry, 4=lt, 5=rt */
	struct rawhid_hat hat;
	uint32_t seq;                           /* seqlock: odd while pump thread writes */
	uint32_t digital;
	int16_t axes[6];
	uint64_t stamp_ns;
};

static struct rawhid_dev rawhid_devs[CTIL_HID_SLOTS];

static int32_t rawhid_sign_extend(uint32_t raw, uint16_t bit_size, int32_t lmin)
{
	if (lmin < 0 && bit_size > 0 && bit_size < 32) {
		uint32_t sign = 1u << (bit_size - 1);
		if (raw & sign)
			raw |= ~(sign - 1);
	}
	return (int32_t)raw;
}

static int64_t rawhid_effective_max(int32_t lmin, int32_t lmax, uint16_t bit_size)
{
	if (lmin >= 0 && lmax < lmin && bit_size > 0 && bit_size <= 31)
		return (int64_t)((1u << bit_size) - 1u);
	if (lmin == 0 && lmax == -1 && bit_size == 32)
		return 0xFFFFFFFFLL;
	return (int64_t)lmax;
}

static int16_t rawhid_scale_axis(uint32_t raw, int32_t lmin, int32_t lmax, uint16_t bit_size)
{
	int64_t emax = rawhid_effective_max(lmin, lmax, bit_size);
	int64_t span = emax - (int64_t)lmin;
	int64_t v = (lmin < 0) ? (int64_t)rawhid_sign_extend(raw, bit_size, lmin) : (int64_t)raw;
	int64_t scaled;
	if (span <= 0)
		return 0;
	if (v < lmin)
		v = lmin;
	if (v > emax)
		v = emax;
	scaled = ((v - (int64_t)lmin) * 65535LL + span / 2) / span - 32768LL;
	if (scaled < -32768LL)
		scaled = -32768LL;
	if (scaled > 32767LL)
		scaled = 32767LL;
	return (int16_t)scaled;
}

static int16_t rawhid_scale_trigger(uint32_t raw, int32_t lmin, int32_t lmax, uint16_t bit_size)
{
	int64_t emax = rawhid_effective_max(lmin, lmax, bit_size);
	int64_t span = emax - (int64_t)lmin;
	int64_t v = (lmin < 0) ? (int64_t)rawhid_sign_extend(raw, bit_size, lmin) : (int64_t)raw;
	int64_t scaled;
	if (span <= 0)
		return 0;
	if (v < lmin)
		v = lmin;
	if (v > emax)
		v = emax;
	scaled = ((v - (int64_t)lmin) * 32767LL) / span;
	if (scaled < 0)
		scaled = 0;
	if (scaled > 32767LL)
		scaled = 32767LL;
	return (int16_t)scaled;
}

static uint32_t rawhid_map_hat(uint32_t raw, int32_t lmin, int32_t lmax)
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
	int32_t v = (int32_t)raw;
	int32_t span = lmax - lmin;
	if (v < lmin || v > lmax)
		return 0;
	if (span == 7)
		return dir8[v - lmin];
	if (span == 3)
		return dir4[v - lmin];
	return 0;
}

static uint32_t rawhid_map_buttons(int order, const USAGE *usages, ULONG count)
{
	uint32_t d = 0;
	ULONG i;
	for (i = 0; i < count; i++)
		d |= ctil_hid_button_mask(order, HID_USAGE_PAGE_BUTTON, usages[i]);
	return d;
}

static void rawhid_classify_button_caps(struct rawhid_dev *dev, const HIDP_BUTTON_CAPS *bcaps, USHORT nb)
{
	int gamepad = dev->caps.UsagePage == HID_USAGE_PAGE_GENERIC && dev->caps.Usage == HID_USAGE_GENERIC_GAMEPAD;
	uint16_t seen = 0;
	USHORT j;

	dev->button_page = 0;
	dev->button_count = 0;
	for (j = 0; j < nb; j++) {
		const HIDP_BUTTON_CAPS *bc = &bcaps[j];
		USAGE umin = bc->IsRange ? bc->Range.UsageMin : bc->NotRange.Usage;
		USAGE umax = bc->IsRange ? bc->Range.UsageMax : bc->NotRange.Usage;
		USAGE u;
		if (bc->UsagePage == HID_USAGE_PAGE_BUTTON) {
			uint16_t cnt = (bc->IsRange && umax >= umin) ? (uint16_t)(umax - umin + 1u) : 1u;
			dev->button_page = bc->UsagePage;
			dev->button_count = (uint16_t)(dev->button_count + cnt);
		}
		if (umax < umin)
			continue;
		for (u = umin; u <= umax; u++) {
			seen = ctil_hid_button_seen(seen, bc->UsagePage, u);
			if (u == 0xFFFFu)
				break;
		}
	}
	dev->button_order = (uint8_t)ctil_hid_button_order(dev->vid, gamepad, seen);
}

static void rawhid_set_axis(struct rawhid_axis *dst, const HIDP_VALUE_CAPS *vc, USAGE usage)
{
	dst->present = 1;
	dst->usage_page = vc->UsagePage;
	dst->usage = usage;
	dst->link_collection = vc->LinkCollection;
	dst->logical_min = (int32_t)vc->LogicalMin;
	dst->logical_max = (int32_t)vc->LogicalMax;
	dst->bit_size = vc->BitSize;
}

static void rawhid_classify_value_caps(struct rawhid_dev *dev, const HIDP_VALUE_CAPS *vcaps, USHORT nv)
{
	struct rawhid_axis ax_x = {0}, ax_y = {0}, ax_z = {0}, ax_rx = {0}, ax_ry = {0}, ax_rz = {0};
	struct rawhid_axis ax_brake = {0}, ax_accel = {0};
	USHORT i;

	memset(dev->axis, 0, sizeof dev->axis);
	memset(&dev->hat, 0, sizeof dev->hat);

	for (i = 0; i < nv; i++) {
		const HIDP_VALUE_CAPS *vc = &vcaps[i];
		USAGE umin = vc->IsRange ? vc->Range.UsageMin : vc->NotRange.Usage;
		USAGE umax = vc->IsRange ? vc->Range.UsageMax : vc->NotRange.Usage;
		USAGE u;
		for (u = umin; u <= umax; u++) {
			if (vc->UsagePage == HID_USAGE_PAGE_GENERIC) {
				if (u == HID_USAGE_GENERIC_X && !ax_x.present)
					rawhid_set_axis(&ax_x, vc, u);
				else if (u == HID_USAGE_GENERIC_Y && !ax_y.present)
					rawhid_set_axis(&ax_y, vc, u);
				else if (u == HID_USAGE_GENERIC_Z && !ax_z.present)
					rawhid_set_axis(&ax_z, vc, u);
				else if (u == HID_USAGE_GENERIC_RX && !ax_rx.present)
					rawhid_set_axis(&ax_rx, vc, u);
				else if (u == HID_USAGE_GENERIC_RY && !ax_ry.present)
					rawhid_set_axis(&ax_ry, vc, u);
				else if (u == HID_USAGE_GENERIC_RZ && !ax_rz.present)
					rawhid_set_axis(&ax_rz, vc, u);
				else if (u == HID_USAGE_GENERIC_HATSWITCH && !dev->hat.present) {
					dev->hat.present = 1;
					dev->hat.usage_page = vc->UsagePage;
					dev->hat.usage = u;
					dev->hat.link_collection = vc->LinkCollection;
					dev->hat.logical_min = (int32_t)vc->LogicalMin;
					dev->hat.logical_max = (int32_t)vc->LogicalMax;
				}
			} else if (vc->UsagePage == HID_USAGE_PAGE_SIMULATION) {
				if (u == 0xC5u && !ax_brake.present)
					rawhid_set_axis(&ax_brake, vc, u);
				else if (u == 0xC4u && !ax_accel.present)
					rawhid_set_axis(&ax_accel, vc, u);
			}
			if (u == 0xFFFFu)
				break;
		}
	}

	dev->axis[0] = ax_x;
	dev->axis[1] = ax_y;
	if (dev->vid == 0x054Cu || (ax_z.present && ax_rz.present && ax_rx.present && ax_ry.present)) {
		/* DualSense / DualShock 4 / Sony HID layout: Z/Rz right stick, Rx/Ry triggers. */
		dev->axis[2] = ax_z;
		dev->axis[3] = ax_rz;
		dev->axis[4] = ax_rx;
		dev->axis[5] = ax_ry;
	} else if (ax_rx.present && ax_ry.present) {
		/* Standard Rx/Ry right stick + Brake/Accel or Z/Rz triggers. */
		dev->axis[2] = ax_rx;
		dev->axis[3] = ax_ry;
		dev->axis[4] = ax_brake.present ? ax_brake : ax_z;
		dev->axis[5] = ax_accel.present ? ax_accel : ax_rz;
	} else {
		/* Classic DirectInput / Switch Pro HID layout: Z/Rz right stick, optional Sim triggers. */
		dev->axis[2] = ax_z;
		dev->axis[3] = ax_rz;
		dev->axis[4] = ax_brake;
		dev->axis[5] = ax_accel;
	}
}

#ifdef CTIL_XINPUT
static int rawhid_is_xinput_name(const char *name)
{
	size_t i;
	if (!name)
		return 0;
	for (i = 0; name[i] && name[i + 1] && name[i + 2]; i++) {
		char a = name[i], b = name[i + 1], c = name[i + 2];
		if ((a == 'I' || a == 'i') && (b == 'G' || b == 'g') && c == '_')
			return 1;
	}
	return 0;
}
#endif

static void rawhid_commit(struct rawhid_dev *dev, uint32_t digital, const int16_t axes[6], uint64_t ns)
{
	uint32_t s = dev->seq;
	int i;
	__atomic_store_n(&dev->seq, s + 1, __ATOMIC_RELEASE);
	dev->digital = digital;
	for (i = 0; i < 6; i++)
		dev->axes[i] = axes[i];
	dev->stamp_ns = ns;
	__atomic_store_n(&dev->seq, s + 2, __ATOMIC_RELEASE);
	__atomic_store_n(&dev->active, 1, __ATOMIC_RELEASE);
}

static struct rawhid_dev *rawhid_lookup(HANDLE hdev)
{
	int i, free_idx = -1;
	UINT sz;
	RID_DEVICE_INFO info;
	PHIDP_PREPARSED_DATA ppd;
	HIDP_CAPS caps;
	USHORT nb, nv;
	struct rawhid_dev *dev;

	for (i = 0; i < CTIL_HID_SLOTS; i++) {
		if (rawhid_devs[i].hdevice == hdev)
			return rawhid_devs[i].is_xinput_ig ? NULL : &rawhid_devs[i];
		if (free_idx < 0 && rawhid_devs[i].hdevice == NULL)
			free_idx = i;
	}
	if (free_idx < 0)
		return NULL;

	dev = &rawhid_devs[free_idx];
	memset(dev, 0, sizeof *dev);
	dev->hdevice = hdev;

#ifdef CTIL_XINPUT
	{
		char name[256];
		sz = (UINT)sizeof name;
		if (GetRawInputDeviceInfoA(hdev, RIDI_DEVICENAME, name, &sz) != (UINT)-1) {
			name[sizeof name - 1] = '\0';
			if (rawhid_is_xinput_name(name)) {
				dev->is_xinput_ig = 1;
				return NULL;
			}
		}
	}
#endif

	memset(&info, 0, sizeof info);
	info.cbSize = sizeof info;
	sz = sizeof info;
	if (GetRawInputDeviceInfoA(hdev, RIDI_DEVICEINFO, &info, &sz) != (UINT)-1 &&
	    info.dwType == RIM_TYPEHID) {
		dev->vid = (uint16_t)info.hid.dwVendorId;
		dev->pid = (uint16_t)info.hid.dwProductId;
	}

	sz = 0;
	if (GetRawInputDeviceInfoA(hdev, RIDI_PREPARSEDDATA, NULL, &sz) != 0 || sz == 0) {
		dev->hdevice = NULL;
		return NULL;
	}
	ppd = (PHIDP_PREPARSED_DATA)malloc(sz);
	if (!ppd) {
		dev->hdevice = NULL;
		return NULL;
	}
	if (GetRawInputDeviceInfoA(hdev, RIDI_PREPARSEDDATA, ppd, &sz) == (UINT)-1 ||
	    HidP_GetCaps(ppd, &caps) != HIDP_STATUS_SUCCESS) {
		free(ppd);
		dev->hdevice = NULL;
		return NULL;
	}

	dev->preparsed = ppd;
	dev->caps = caps;
	dev->button_order = (uint8_t)ctil_hid_button_order(dev->vid, 0, 0);

	nb = caps.NumberInputButtonCaps;
	if (nb > 0) {
		HIDP_BUTTON_CAPS *bcaps = (HIDP_BUTTON_CAPS *)malloc((size_t)nb * sizeof *bcaps);
		if (bcaps) {
			if (HidP_GetButtonCaps(HidP_Input, bcaps, &nb, ppd) == HIDP_STATUS_SUCCESS)
				rawhid_classify_button_caps(dev, bcaps, nb);
			free(bcaps);
		}
	}

	nv = caps.NumberInputValueCaps;
	if (nv > 0) {
		HIDP_VALUE_CAPS *vcaps = (HIDP_VALUE_CAPS *)malloc((size_t)nv * sizeof *vcaps);
		if (vcaps) {
			if (HidP_GetValueCaps(HidP_Input, vcaps, &nv, ppd) == HIDP_STATUS_SUCCESS)
				rawhid_classify_value_caps(dev, vcaps, nv);
			free(vcaps);
		}
	}
	return dev;
}

static void rawhid_parse_report(struct rawhid_dev *dev, const uint8_t *report, uint32_t report_len, uint64_t ns)
{
	uint32_t digital = 0;
	int16_t axes[6] = {0, 0, 0, 0, 0, 0};
	int i;

	if (!dev->preparsed || !report || report_len == 0)
		return;

	if (dev->button_page != 0 && dev->button_count > 0) {
		USAGE usages[RAWHID_MAX_BUTTONS];
		ULONG ulen = dev->button_count < RAWHID_MAX_BUTTONS ? dev->button_count : RAWHID_MAX_BUTTONS;
		if (HidP_GetUsages(HidP_Input, dev->button_page, 0, usages, &ulen, dev->preparsed,
				   (PCHAR)(uintptr_t)report, (ULONG)report_len) == HIDP_STATUS_SUCCESS)
			digital |= rawhid_map_buttons(dev->button_order, usages, ulen);
	}

	for (i = 0; i < 6; i++) {
		ULONG val = 0;
		if (!dev->axis[i].present)
			continue;
		if (HidP_GetUsageValue(HidP_Input, dev->axis[i].usage_page, dev->axis[i].link_collection,
				       dev->axis[i].usage, &val, dev->preparsed,
				       (PCHAR)(uintptr_t)report, (ULONG)report_len) != HIDP_STATUS_SUCCESS)
			continue;
		if (i < 4)
			axes[i] = rawhid_scale_axis((uint32_t)val, dev->axis[i].logical_min,
						    dev->axis[i].logical_max, dev->axis[i].bit_size);
		else
			axes[i] = rawhid_scale_trigger((uint32_t)val, dev->axis[i].logical_min,
						       dev->axis[i].logical_max, dev->axis[i].bit_size);
	}
	if (axes[4] > 16384)
		digital |= CTIL_HID_L2;
	if (axes[5] > 16384)
		digital |= CTIL_HID_R2;

	if (dev->hat.present) {
		ULONG val = 0;
		if (HidP_GetUsageValue(HidP_Input, dev->hat.usage_page, dev->hat.link_collection,
				       dev->hat.usage, &val, dev->preparsed,
				       (PCHAR)(uintptr_t)report, (ULONG)report_len) == HIDP_STATUS_SUCCESS)
			digital |= rawhid_map_hat((uint32_t)val, dev->hat.logical_min, dev->hat.logical_max);
	}

	rawhid_commit(dev, digital, axes, ns);
}

static struct rawhid_dev *rawhid_dev_at(uint32_t idx)
{
	uint32_t seen = 0;
	int i;
	for (i = 0; i < CTIL_HID_SLOTS; i++) {
		if (rawhid_devs[i].is_xinput_ig || !__atomic_load_n(&rawhid_devs[i].active, __ATOMIC_ACQUIRE))
			continue;
		if (seen == idx)
			return &rawhid_devs[i];
		seen++;
	}
	return NULL;
}

static int rawhid_read_pad(uint32_t idx, uint32_t *digital, int16_t axis[6])
{
	struct rawhid_dev *dev = rawhid_dev_at(idx);
	uint32_t s1, s2, d;
	int16_t ax[6];
	int i;
	if (!dev)
		return -1;
	for (;;) {
		s1 = __atomic_load_n(&dev->seq, __ATOMIC_ACQUIRE);
		if (s1 & 1u)
			continue;
		d = dev->digital;
		for (i = 0; i < 6; i++)
			ax[i] = dev->axes[i];
		__atomic_thread_fence(__ATOMIC_ACQUIRE);
		s2 = __atomic_load_n(&dev->seq, __ATOMIC_ACQUIRE);
		if (s1 == s2)
			break;
	}
	*digital = d;
	for (i = 0; i < 6; i++)
		axis[i] = ax[i];
	return 0;
}

static uint64_t rawhid_read_stamp(uint32_t idx)
{
	struct rawhid_dev *dev = rawhid_dev_at(idx);
	uint32_t s1, s2;
	uint64_t ts;
	if (!dev)
		return 0;
	for (;;) {
		s1 = __atomic_load_n(&dev->seq, __ATOMIC_ACQUIRE);
		if (s1 & 1u)
			continue;
		ts = dev->stamp_ns;
		__atomic_thread_fence(__ATOMIC_ACQUIRE);
		s2 = __atomic_load_n(&dev->seq, __ATOMIC_ACQUIRE);
		if (s1 == s2)
			break;
	}
	return ts;
}
#endif

void CTIL_N(winraw_device_change)(void)
{
#ifdef CTIL_XINPUT
	CTIL_N(ctil_xinput_on_device_change)();
#endif
}

void CTIL_N(winraw_register)(HWND hwnd)
{
#ifdef CTIL_XINPUT
	CTIL_N(ctil_xinput_enable)();
#endif
#ifdef CTIL_RAWINPUT_HID
	RAWINPUTDEVICE d[4];
	UINT count = 4;
#else
	RAWINPUTDEVICE d[2];
	UINT count = 2;
#endif
	d[0].usUsagePage = 0x01;
	d[0].usUsage = 0x06;
	d[0].dwFlags = 0;
	d[0].hwndTarget = hwnd;
	d[1] = d[0];
	d[1].usUsage = 0x02;
#ifdef CTIL_RAWINPUT_HID
	d[2].usUsagePage = 0x01;
	d[2].usUsage = 0x05;                    /* HID_USAGE_GENERIC_GAMEPAD */
	d[2].dwFlags = RIDEV_INPUTSINK;
	d[2].hwndTarget = hwnd;
	d[3] = d[2];
	d[3].usUsage = 0x04;                    /* HID_USAGE_GENERIC_JOYSTICK */
#endif
	if (!RegisterRawInputDevices(d, count, sizeof d[0]))
		fprintf(stderr, "input: RegisterRawInputDevices: error %lu\n", (unsigned long)GetLastError());
}

void CTIL_N(winraw_input)(HWND hwnd, LPARAM lparam, uint64_t ns)
{
#ifdef CTIL_RAWINPUT_HID
	union {
		RAWINPUT ri;
		uint8_t buf[512];
	} stack_u;
	RAWINPUT *pri = &stack_u.ri;
	uint8_t *heap_buf = NULL;
	UINT size = sizeof stack_u;
	(void)hwnd;
	if (GetRawInputData((HRAWINPUT)lparam, RID_INPUT, pri, &size, sizeof(RAWINPUTHEADER)) == (UINT)-1) {
		if (GetLastError() != ERROR_INSUFFICIENT_BUFFER)
			return;
		if (GetRawInputData((HRAWINPUT)lparam, RID_INPUT, NULL, &size, sizeof(RAWINPUTHEADER)) != 0 || size == 0)
			return;
		heap_buf = (uint8_t *)malloc(size);
		if (!heap_buf)
			return;
		pri = (RAWINPUT *)heap_buf;
		if (GetRawInputData((HRAWINPUT)lparam, RID_INPUT, pri, &size, sizeof(RAWINPUTHEADER)) == (UINT)-1) {
			free(heap_buf);
			return;
		}
	}
#else
	RAWINPUT ri;
	RAWINPUT *pri = &ri;
	UINT size = sizeof ri;
	(void)hwnd;
	if (GetRawInputData((HRAWINPUT)lparam, RID_INPUT, pri, &size, sizeof pri->header) == (UINT)-1)
		return;
#endif
	if (pri->header.dwType == RIM_TYPEKEYBOARD) {
		const RAWKEYBOARD *k = &pri->data.keyboard;
		unsigned code = k->MakeCode & 0x7F;
		int down = !(k->Flags & RI_KEY_BREAK);
		if (k->Flags & RI_KEY_E1) {
			kb_e1 = code == 0x1D;
			goto done;
		}
		if (kb_e1) {
			kb_e1 = 0;
			if (code == 0x45)
				key(0x48, down, ns); /* Pause */
			goto done;
		}
		/* E0h 2Ah / AAh, Print Screen's fake shifts, have no usage in the E0h table */
		key(k->Flags & RI_KEY_E0 ? hid_set1_e0[code] : hid_set1[code], down, ns);
	} else if (pri->header.dwType == RIM_TYPEMOUSE) {
		USHORT f = pri->data.mouse.usButtonFlags;
		uint32_t extra = (uint32_t)pri->data.mouse.ulExtraInformation;
		if (f & RI_MOUSE_LEFT_BUTTON_DOWN)
			win_mouse_button_update(0, 1, extra, ns);
		if (f & RI_MOUSE_LEFT_BUTTON_UP)
			win_mouse_button_update(0, 0, extra, ns);
		if (f & RI_MOUSE_RIGHT_BUTTON_DOWN)
			win_mouse_button_update(1, 1, extra, ns);
		if (f & RI_MOUSE_RIGHT_BUTTON_UP)
			win_mouse_button_update(1, 0, extra, ns);
		if (f)
			__atomic_store_n(&stamp, ns, __ATOMIC_RELEASE);
#ifdef CTIL_RAWINPUT_HID
	} else if (pri->header.dwType == RIM_TYPEHID) {
		struct rawhid_dev *dev = rawhid_lookup(pri->header.hDevice);
		if (dev && pri->data.hid.dwSizeHid > 0 && pri->data.hid.dwCount > 0) {
			DWORD c;
			for (c = 0; c < pri->data.hid.dwCount; c++)
				rawhid_parse_report(dev,
						    pri->data.hid.bRawData + (size_t)c * pri->data.hid.dwSizeHid,
						    pri->data.hid.dwSizeHid, ns);
		}
#endif
	}
done:
#ifdef CTIL_RAWINPUT_HID
	free(heap_buf);
#else
	(void)0;
#endif
}

void CTIL_N(winraw_blur)(uint64_t ns)
{
	win_release_all(ns);
}

void CTIL_N(winraw_pointer)(uint32_t pid, int down, int is_touch, uint64_t ns)
{
	if (is_touch)
		win_pointer_touch(pid, down, ns);
}

#ifdef CTIL_WINRAW_KB
/* Paired with sdl3/hidsdl.c on win_raw: hidraw.c provides WM_INPUT keyboard/mouse (hidwin.h) and
 * exports the slot-0 keypad overlay + keyboard stamp for hidsdl.c to merge with SDL3 gamepads. */
void CTIL_N(ctil_winraw_keypad)(uint32_t *digital, int16_t axis[6])
{
	ctil_hid_keypad(kb_down, digital, axis);
}

uint64_t CTIL_N(ctil_winraw_stamp)(void)
{
	return __atomic_load_n(&stamp, __ATOMIC_ACQUIRE);
}
#else
#if defined(CTIL_RAWINPUT_HID) && defined(CTIL_XINPUT)
static uint32_t rawhid_slot_index(uint32_t slot)
{
	uint32_t i, idx = 0, dummy_d;
	int16_t dummy_ax[6];
	for (i = 0; i < slot; i++)
		if (CTIL_N(ctil_xinput_pad)(i, &dummy_d, dummy_ax) != 0)
			idx++;
	return idx;
}
#endif

void CTIL_N(hidb_pump)(void)
{
#ifdef CTIL_XINPUT
	CTIL_N(ctil_xinput_pump)();
#endif
}

int CTIL_N(hidb_pad)(uint32_t slot, uint32_t *digital, int16_t axis[6])
{
	uint32_t d = 0;
	int i;
	int on = slot == 0;
	int got_pad = 0;
	for (i = 0; i < 6; i++)
		axis[i] = 0;
#ifdef CTIL_XINPUT
	if (CTIL_N(ctil_xinput_pad)(slot, &d, axis) == 0) {
		on = 1;
		got_pad = 1;
	}
#endif
#ifdef CTIL_RAWINPUT_HID
	if (!got_pad) {
#ifdef CTIL_XINPUT
		uint32_t hidx = rawhid_slot_index(slot);
#else
		uint32_t hidx = slot;
#endif
		if (rawhid_read_pad(hidx, &d, axis) == 0) {
			on = 1;
			got_pad = 1;
		}
	}
#endif
	(void)got_pad;
	if (slot == 0)
		ctil_hid_keypad(kb_down, &d, axis);
	*digital = d;
	return on ? 0 : -1;
}

uint64_t CTIL_N(hidb_stamp)(uint32_t slot)
{
	uint64_t p = 0;
	int got_xinput = 0;
#ifdef CTIL_XINPUT
	{
		uint32_t dummy_d = 0;
		int16_t dummy_ax[6];
		if (CTIL_N(ctil_xinput_pad)(slot, &dummy_d, dummy_ax) == 0) {
			p = CTIL_N(ctil_xinput_stamp)(slot);
			got_xinput = 1;
		}
	}
#endif
#ifdef CTIL_RAWINPUT_HID
	if (!got_xinput) {
#ifdef CTIL_XINPUT
		uint32_t hidx = rawhid_slot_index(slot);
#else
		uint32_t hidx = slot;
#endif
		p = rawhid_read_stamp(hidx);
	}
#endif
	(void)got_xinput;
	uint64_t k = slot == 0 ? __atomic_load_n(&stamp, __ATOMIC_ACQUIRE) : 0;
	return k > p ? k : p;
}
#endif
