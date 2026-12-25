/* ainput.c - the ainput back end (XSPE_INPUT_HOST=ainput: an app, API 21 and later): the abstract HID state
 * (tools/ctil/resolute/hid) from the activity's AInputQueue [NDK-INPUT] (docs/hid.md, "Back ends"; docs/android.md,
 * "Input").
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The queue is app.c's (onInputQueueCreated); the pump takes every event it holds without a wait
 * (AInputQueue_hasEvents, AInputQueue_getEvent), lets the IME have it first (AInputQueue_preDispatchEvent) and
 * answers it at once (AInputQueue_finishEvent): no looper and no thread between. Events reach the queue batched to
 * the display's frame by the view's input receiver unless the decor view asks for them unbuffered: from API 30
 * View.requestUnbufferedDispatch(int source) is called once, through JNI, for the gamepad, joystick, keyboard and
 * touch screen sources [ANDROID-VIEW]; below 30 the events come a frame at a time (docs/android.md says the cost).
 *
 * In place: the keys down are the array down[] by HID usage, written by each key event (its Android key code by
 * the table below, by name [NDK-KEYCODES] [HID-UT]). A gamepad's buttons and axes are kept by slot as the events
 * leave them (AMotionEvent_getAxisValue: API 13 and later, so always here); the slot is the device's, in the order
 * its first event came. The touch screen is panel 0: its first pointer, scaled by the window's size.
 *
 * Built only with XSPE_INPUT_HOST=ainput (CTIL_INPUT_AINPUT); links libandroid.
 */
#include <android/input.h>
#include <android/keycodes.h>
#include <android/native_activity.h>
#include <android/native_window.h>
#include <jni.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <time.h>

#include "app.h"
#include "../hid/hid.h"

/* the Android key codes 0 to 255 (by name, android/keycodes.h) as USB HID usages, page 07h (0: none) */
static const uint8_t ain_usage[256] = {
	[AKEYCODE_0] = 0x27, [AKEYCODE_1] = 0x1E, [AKEYCODE_2] = 0x1F, [AKEYCODE_3] = 0x20, [AKEYCODE_4] = 0x21,
	[AKEYCODE_5] = 0x22, [AKEYCODE_6] = 0x23, [AKEYCODE_7] = 0x24, [AKEYCODE_8] = 0x25, [AKEYCODE_9] = 0x26,
	[AKEYCODE_A] = 0x04, [AKEYCODE_B] = 0x05, [AKEYCODE_C] = 0x06, [AKEYCODE_D] = 0x07, [AKEYCODE_E] = 0x08,
	[AKEYCODE_F] = 0x09, [AKEYCODE_G] = 0x0A, [AKEYCODE_H] = 0x0B, [AKEYCODE_I] = 0x0C, [AKEYCODE_J] = 0x0D,
	[AKEYCODE_K] = 0x0E, [AKEYCODE_L] = 0x0F, [AKEYCODE_M] = 0x10, [AKEYCODE_N] = 0x11, [AKEYCODE_O] = 0x12,
	[AKEYCODE_P] = 0x13, [AKEYCODE_Q] = 0x14, [AKEYCODE_R] = 0x15, [AKEYCODE_S] = 0x16, [AKEYCODE_T] = 0x17,
	[AKEYCODE_U] = 0x18, [AKEYCODE_V] = 0x19, [AKEYCODE_W] = 0x1A, [AKEYCODE_X] = 0x1B, [AKEYCODE_Y] = 0x1C,
	[AKEYCODE_Z] = 0x1D, [AKEYCODE_COMMA] = 0x36, [AKEYCODE_PERIOD] = 0x37, [AKEYCODE_ALT_LEFT] = 0xE2,
	[AKEYCODE_ALT_RIGHT] = 0xE6, [AKEYCODE_SHIFT_LEFT] = 0xE1, [AKEYCODE_SHIFT_RIGHT] = 0xE5, [AKEYCODE_TAB] = 0x2B,
	[AKEYCODE_SPACE] = 0x2C, [AKEYCODE_ENTER] = 0x28, [AKEYCODE_DEL] = 0x2A, [AKEYCODE_GRAVE] = 0x35,
	[AKEYCODE_MINUS] = 0x2D, [AKEYCODE_EQUALS] = 0x2E, [AKEYCODE_LEFT_BRACKET] = 0x2F,
	[AKEYCODE_RIGHT_BRACKET] = 0x30, [AKEYCODE_BACKSLASH] = 0x31, [AKEYCODE_SEMICOLON] = 0x33,
	[AKEYCODE_APOSTROPHE] = 0x34, [AKEYCODE_SLASH] = 0x38, [AKEYCODE_PAGE_UP] = 0x4B, [AKEYCODE_PAGE_DOWN] = 0x4E,
	[AKEYCODE_ESCAPE] = 0x29, [AKEYCODE_FORWARD_DEL] = 0x4C, [AKEYCODE_CTRL_LEFT] = 0xE0,
	[AKEYCODE_CTRL_RIGHT] = 0xE4, [AKEYCODE_CAPS_LOCK] = 0x39, [AKEYCODE_SCROLL_LOCK] = 0x47,
	[AKEYCODE_META_LEFT] = 0xE3, [AKEYCODE_META_RIGHT] = 0xE7, [AKEYCODE_SYSRQ] = 0x46, [AKEYCODE_BREAK] = 0x48,
	[AKEYCODE_MOVE_HOME] = 0x4A, [AKEYCODE_MOVE_END] = 0x4D, [AKEYCODE_INSERT] = 0x49, [AKEYCODE_F1] = 0x3A,
	[AKEYCODE_F2] = 0x3B, [AKEYCODE_F3] = 0x3C, [AKEYCODE_F4] = 0x3D, [AKEYCODE_F5] = 0x3E, [AKEYCODE_F6] = 0x3F,
	[AKEYCODE_F7] = 0x40, [AKEYCODE_F8] = 0x41, [AKEYCODE_F9] = 0x42, [AKEYCODE_F10] = 0x43, [AKEYCODE_F11] = 0x44,
	[AKEYCODE_F12] = 0x45, [AKEYCODE_NUM_LOCK] = 0x53, [AKEYCODE_NUMPAD_0] = 0x62, [AKEYCODE_NUMPAD_1] = 0x59,
	[AKEYCODE_NUMPAD_2] = 0x5A, [AKEYCODE_NUMPAD_3] = 0x5B, [AKEYCODE_NUMPAD_4] = 0x5C, [AKEYCODE_NUMPAD_5] = 0x5D,
	[AKEYCODE_NUMPAD_6] = 0x5E, [AKEYCODE_NUMPAD_7] = 0x5F, [AKEYCODE_NUMPAD_8] = 0x60, [AKEYCODE_NUMPAD_9] = 0x61,
	[AKEYCODE_NUMPAD_DIVIDE] = 0x54, [AKEYCODE_NUMPAD_MULTIPLY] = 0x55, [AKEYCODE_NUMPAD_SUBTRACT] = 0x56,
	[AKEYCODE_NUMPAD_ADD] = 0x57, [AKEYCODE_NUMPAD_DOT] = 0x63, [AKEYCODE_NUMPAD_ENTER] = 0x58,
	[AKEYCODE_NUMPAD_EQUALS] = 0x67, [AKEYCODE_DPAD_UP] = 0x52, [AKEYCODE_DPAD_DOWN] = 0x51,
	[AKEYCODE_DPAD_LEFT] = 0x50, [AKEYCODE_DPAD_RIGHT] = 0x4F,
};

/* the abstract buttons (src/lib/hid.lisp *HID-CONTROLS*), as hidsdl.c's */
enum { SELECT = 0x01, L3 = 0x02, R3 = 0x04, START = 0x08, UP = 0x10, RIGHT = 0x20, DOWN = 0x40, LEFT = 0x80,
       L2 = 0x100, R2 = 0x200, L1 = 0x400, R1 = 0x800, TRIANGLE = 0x1000, CIRCLE = 0x2000, CROSS = 0x4000,
       SQUARE = 0x8000, HOME = 0x10000 };

/* Android's gamepad buttons by place [NDK-KEYCODES]: A south, B east, X west, Y north */
static const struct { int code; uint32_t bit; } ain_buttons[] = {
	{AKEYCODE_BUTTON_A, CROSS}, {AKEYCODE_BUTTON_B, CIRCLE}, {AKEYCODE_BUTTON_X, SQUARE},
	{AKEYCODE_BUTTON_Y, TRIANGLE}, {AKEYCODE_BUTTON_L1, L1}, {AKEYCODE_BUTTON_R1, R1}, {AKEYCODE_BUTTON_L2, L2},
	{AKEYCODE_BUTTON_R2, R2}, {AKEYCODE_BUTTON_THUMBL, L3}, {AKEYCODE_BUTTON_THUMBR, R3},
	{AKEYCODE_BUTTON_START, START}, {AKEYCODE_BUTTON_SELECT, SELECT}, {AKEYCODE_BUTTON_MODE, HOME},
	{AKEYCODE_DPAD_UP, UP}, {AKEYCODE_DPAD_DOWN, DOWN}, {AKEYCODE_DPAD_LEFT, LEFT}, {AKEYCODE_DPAD_RIGHT, RIGHT},
};

/* the keyboard as slot 0's pad, as hidsdl.c's (usages) */
static const struct { uint8_t usage; uint32_t bit; } ain_keypad[] = {
	{0x52, UP}, {0x51, DOWN}, {0x50, LEFT}, {0x4F, RIGHT}, {0x1B, CROSS}, {0x06, CIRCLE}, {0x1D, SQUARE},
	{0x19, TRIANGLE}, {0x14, L1}, {0x08, R1}, {0x1E, L2}, {0x20, R2}, {0x09, L3}, {0x0B, R3}, {0x28, START},
	{0x2A, SELECT},
};

#define AIN_TOUCH_MAX 4

static struct {
	int32_t device[CTIL_HID_SLOTS];         /* the slot's device id, 0: none */
	uint32_t buttons[CTIL_HID_SLOTS];
	int16_t axis[CTIL_HID_SLOTS][6];
	uint64_t stamp[CTIL_HID_SLOTS];
	unsigned char down[CTIL_HID_KEYS];
	uint32_t key_q[256];
	unsigned key_at, key_n;
	int touch_n;
	float tx[AIN_TOUCH_MAX], ty[AIN_TOUCH_MAX];
	int unbuffered;                         /* requestUnbufferedDispatch asked (1), or not there (-1) */
} ain;

static int ain_slot(int32_t dev)
{
	int i;
	for (i = 0; i < CTIL_HID_SLOTS; i++)
		if (ain.device[i] == dev)
			return i;
	for (i = 0; i < CTIL_HID_SLOTS; i++)
		if (!ain.device[i]) {
			ain.device[i] = dev;
			return i;
		}
	return -1;
}

/* from API 30: the decor view's events unbatched, by source (JNI, on the kit's thread attached to the VM: the
   call only sets a field of the view's root, read on the UI thread) */
static void ain_unbuffered(void)
{
	ANativeActivity *a = ctil_android_app.activity;
	JNIEnv *env;
	jclass ac, wc, vc;
	jmethodID gw, gd, ru;
	jobject w, v;
	if (ain.unbuffered)
		return;
	ain.unbuffered = -1;
	if (!a || ctil_android_app.api < 30 || (*a->vm)->AttachCurrentThread(a->vm, &env, NULL) != JNI_OK)
		return;
	ac = (*env)->GetObjectClass(env, a->clazz);
	gw = (*env)->GetMethodID(env, ac, "getWindow", "()Landroid/view/Window;");
	w = gw ? (*env)->CallObjectMethod(env, a->clazz, gw) : NULL;
	wc = w ? (*env)->GetObjectClass(env, w) : NULL;
	gd = wc ? (*env)->GetMethodID(env, wc, "getDecorView", "()Landroid/view/View;") : NULL;
	v = gd ? (*env)->CallObjectMethod(env, w, gd) : NULL;
	vc = v ? (*env)->GetObjectClass(env, v) : NULL;
	ru = vc ? (*env)->GetMethodID(env, vc, "requestUnbufferedDispatch", "(I)V") : NULL;
	if (ru) {
		(*env)->CallVoidMethod(env, v, ru, (jint)(AINPUT_SOURCE_GAMEPAD | AINPUT_SOURCE_JOYSTICK |
							  AINPUT_SOURCE_KEYBOARD | AINPUT_SOURCE_TOUCHSCREEN));
		ain.unbuffered = 1;
	}
	if ((*env)->ExceptionCheck(env)) {
		(*env)->ExceptionClear(env);
		ain.unbuffered = -1;
	}
}

static void ain_key(const AInputEvent *e)
{
	int32_t code = AKeyEvent_getKeyCode(e), act = AKeyEvent_getAction(e), src = AInputEvent_getSource(e);
	uint64_t ns = (uint64_t)AKeyEvent_getEventTime(e);
	int down = act == AKEY_EVENT_ACTION_DOWN;
	size_t b;
	if (act == AKEY_EVENT_ACTION_MULTIPLE)
		return;
	if ((src & AINPUT_SOURCE_GAMEPAD) == AINPUT_SOURCE_GAMEPAD || (src & AINPUT_SOURCE_DPAD) == AINPUT_SOURCE_DPAD) {
		int s = ain_slot(AInputEvent_getDeviceId(e));
		for (b = 0; s >= 0 && b < sizeof ain_buttons / sizeof ain_buttons[0]; b++)
			if (ain_buttons[b].code == code) {
				ain.buttons[s] = down ? ain.buttons[s] | ain_buttons[b].bit : ain.buttons[s] & ~ain_buttons[b].bit;
				ain.stamp[s] = ns;
				return;
			}
	}
	if (code >= 0 && code < 256 && ain_usage[code] && AKeyEvent_getRepeatCount(e) == 0) {
		uint8_t u = ain_usage[code];
		ain.down[u] = (unsigned char)down;
		ain.stamp[0] = ns;
		if (ain.key_n < 256) {
			uint32_t mods = 0;
			unsigned m;
			for (m = 0; m < 8; m++)
				mods |= ain.down[0xE0 + m] ? 1u << m : 0;
			ain.key_q[(ain.key_at + ain.key_n++) & 255] = u | (down ? 1u << 16 : 0) | mods << 24;
		}
	}
}

static int16_t ain_stick(float v)
{
	return (int16_t)(v <= -1.0f ? -32768 : v >= 1.0f ? 32767 : v * 32767.0f);
}

static int16_t ain_trigger(float v)
{
	return (int16_t)(v <= 0.0f ? 0 : v >= 1.0f ? 32767 : v * 32767.0f);
}

static void ain_motion(const AInputEvent *e)
{
	int32_t src = AInputEvent_getSource(e);
	uint64_t ns = (uint64_t)AMotionEvent_getEventTime(e);
	if ((src & AINPUT_SOURCE_JOYSTICK) == AINPUT_SOURCE_JOYSTICK) {
		int s = ain_slot(AInputEvent_getDeviceId(e));
		float hx, hy, lt, rt;
		if (s < 0)
			return;
		ain.axis[s][0] = ain_stick(AMotionEvent_getAxisValue(e, AMOTION_EVENT_AXIS_X, 0));
		ain.axis[s][1] = ain_stick(AMotionEvent_getAxisValue(e, AMOTION_EVENT_AXIS_Y, 0));
		ain.axis[s][2] = ain_stick(AMotionEvent_getAxisValue(e, AMOTION_EVENT_AXIS_Z, 0));
		ain.axis[s][3] = ain_stick(AMotionEvent_getAxisValue(e, AMOTION_EVENT_AXIS_RZ, 0));
		lt = AMotionEvent_getAxisValue(e, AMOTION_EVENT_AXIS_LTRIGGER, 0);
		rt = AMotionEvent_getAxisValue(e, AMOTION_EVENT_AXIS_RTRIGGER, 0);
		if (lt == 0.0f)
			lt = AMotionEvent_getAxisValue(e, AMOTION_EVENT_AXIS_BRAKE, 0);
		if (rt == 0.0f)
			rt = AMotionEvent_getAxisValue(e, AMOTION_EVENT_AXIS_GAS, 0);
		ain.axis[s][4] = ain_trigger(lt);
		ain.axis[s][5] = ain_trigger(rt);
		hx = AMotionEvent_getAxisValue(e, AMOTION_EVENT_AXIS_HAT_X, 0);
		hy = AMotionEvent_getAxisValue(e, AMOTION_EVENT_AXIS_HAT_Y, 0);
		ain.buttons[s] = (ain.buttons[s] & ~(uint32_t)(UP | DOWN | LEFT | RIGHT)) | (hx < -0.5f ? LEFT : 0) |
				 (hx > 0.5f ? RIGHT : 0) | (hy < -0.5f ? UP : 0) | (hy > 0.5f ? DOWN : 0);
		ain.stamp[s] = ns;
	} else if ((src & AINPUT_SOURCE_TOUCHSCREEN) == AINPUT_SOURCE_TOUCHSCREEN) {
		int32_t raw_act = AMotionEvent_getAction(e);
		int32_t act = raw_act & AMOTION_EVENT_ACTION_MASK;
		int32_t up_idx = act == AMOTION_EVENT_ACTION_POINTER_UP
			? (raw_act & AMOTION_EVENT_ACTION_POINTER_INDEX_MASK) >> AMOTION_EVENT_ACTION_POINTER_INDEX_SHIFT
			: -1;
		ANativeWindow *w = atomic_load_explicit(&ctil_android_app.window, memory_order_acquire);
		float ww = w ? (float)ANativeWindow_getWidth(w) : 0, wh = w ? (float)ANativeWindow_getHeight(w) : 0;
		/* the picture's rectangle when the window shows it with bars (its aspect kept), else the window */
		float px = (float)atomic_load_explicit(&ctil_android_app.pic_rect[0], memory_order_relaxed), py = (float)atomic_load_explicit(&ctil_android_app.pic_rect[1], memory_order_relaxed);
		float pw = (float)atomic_load_explicit(&ctil_android_app.pic_rect[2], memory_order_relaxed), ph = (float)atomic_load_explicit(&ctil_android_app.pic_rect[3], memory_order_relaxed);
		if (pw <= 0 || ph <= 0)
			px = 0, py = 0, pw = ww, ph = wh;
		ain.touch_n = 0;
		if (act != AMOTION_EVENT_ACTION_UP && act != AMOTION_EVENT_ACTION_CANCEL && pw > 0 && ph > 0) {
			size_t count = AMotionEvent_getPointerCount(e), pi;
			for (pi = 0; pi < count && ain.touch_n < AIN_TOUCH_MAX; pi++) {
				if ((int32_t)pi == up_idx)
					continue;
				float x = (AMotionEvent_getX(e, pi) - px) / pw, y = (AMotionEvent_getY(e, pi) - py) / ph;
				ain.tx[ain.touch_n] = x < 0 ? 0 : x > 1 ? 1 : x;
				ain.ty[ain.touch_n] = y < 0 ? 0 : y > 1 ? 1 : y;
				ain.touch_n++;
			}
		}
		ain.stamp[0] = ns;
	}
}

void CTIL_N(hidb_pump)(void)
{
	AInputQueue *q = atomic_load_explicit(&ctil_android_app.queue, memory_order_acquire);
	AInputEvent *e;
	if (!ain.unbuffered)
		ain_unbuffered();
	if (!q)
		return;
	while (AInputQueue_hasEvents(q) > 0 && AInputQueue_getEvent(q, &e) >= 0) {
		int handled = 1;
		if (AInputQueue_preDispatchEvent(q, e))
			continue;   /* the IME has it; it comes back, or not, through getEvent */
		if (AInputEvent_getType(e) == AINPUT_EVENT_TYPE_KEY) {
			int32_t code = AKeyEvent_getKeyCode(e);
			/* the system's keys stay the system's: back, home, volume */
			handled = code != AKEYCODE_BACK && code != AKEYCODE_HOME && code != AKEYCODE_VOLUME_UP &&
				  code != AKEYCODE_VOLUME_DOWN && code != AKEYCODE_VOLUME_MUTE;
			if (handled)
				ain_key(e);
		} else if (AInputEvent_getType(e) == AINPUT_EVENT_TYPE_MOTION)
			ain_motion(e);
		AInputQueue_finishEvent(q, e, handled);
	}
}

int CTIL_N(hidb_pad)(uint32_t slot, uint32_t *digital, int16_t axis[6])
{
	uint32_t d = 0;
	size_t i;
	for (i = 0; i < 6; i++)
		axis[i] = slot < CTIL_HID_SLOTS ? ain.axis[slot][i] : 0;
	if (slot < CTIL_HID_SLOTS) {
		d = ain.buttons[slot];
		if (axis[4] > 16384)
			d |= L2;
		if (axis[5] > 16384)
			d |= R2;
	}
	if (slot == 0)
		for (i = 0; i < sizeof ain_keypad / sizeof ain_keypad[0]; i++)
			if (ain.down[ain_keypad[i].usage])
				d |= ain_keypad[i].bit;
	*digital = d;
	return slot == 0 || (slot < CTIL_HID_SLOTS && ain.device[slot]) ? 0 : -1;
}

const unsigned char *CTIL_N(hidb_keys)(void)
{
	return ain.down;
}

int CTIL_N(hidb_key_event)(uint32_t *event)
{
	if (!ain.key_n)
		CTIL_N(hidb_pump)();
	if (!ain.key_n)
		return -1;
	*event = ain.key_q[ain.key_at];
	ain.key_at = (ain.key_at + 1) & 255;
	ain.key_n--;
	return 0;
}

int CTIL_N(hidb_pointer)(uint32_t panel, uint32_t *x, uint32_t *y)
{
	int slot = panel == 0 ? 0 : (panel >= 2 && panel <= AIN_TOUCH_MAX ? (int)(panel - 1) : -1);
	if (slot < 0 || slot >= ain.touch_n)
		return -1;
	*x = (uint32_t)(ain.tx[slot] <= 0 ? 0 : ain.tx[slot] >= 1 ? 65535 : ain.tx[slot] * 65535.0f + 0.5f);
	*y = (uint32_t)(ain.ty[slot] <= 0 ? 0 : ain.ty[slot] >= 1 ? 65535 : ain.ty[slot] * 65535.0f + 0.5f);
	return 1;
}

/* the events' clock: their times are systemTime(SYSTEM_TIME_MONOTONIC), CLOCK_MONOTONIC [NDK-INPUT] */
uint64_t CTIL_N(hidb_now)(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000000u + (uint64_t)ts.tv_nsec;
}

uint64_t CTIL_N(hidb_stamp)(uint32_t slot)
{
	return slot < CTIL_HID_SLOTS ? ain.stamp[slot] : 0;
}
