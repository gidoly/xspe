/* lv2rsx.c - the RSX of winlv2.c by LV2's syscalls alone (XSPE_WINDOW_HOST=lv2_rsx): no library between.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The machine's picture is in main memory that is mapped for the RSX, which scales it into the display buffer before the
 * flip (a processor that stores 1280 x 640 pixels itself takes 4.4 ms for them, 2026-12-22). No thread takes the RSX's
 * interrupts. The calls, their order and their arguments are those the firmware's own libgcm_sys makes, system
 * software 4.93 ([PS3GCMSYS], docs/refs.md).
 *
 * A flip is the RSX's own work, by the commands libgcm_sys writes for one, the wait for the display among them: a word
 * of the device area is given 0 and the display gives it 1. LV2 has a syscall that flips too (package 0x102), but a
 * console shows nothing, whatever it counts, before a context's second flip with that wait (src/isa/rsx/README.md,
 * "When a flip is shown").
 */
#include "winlv2.h"

#include "../lv2/lv2.h"
#include "../lv2/lv2core.h"

/* sys_rsx_context_attribute's packages, and sys_rsx_attribute's */
enum {
	CONTEXT_VSYNC = 0x101, CONTEXT_BUFFER = 0x104, CONTEXT_FLIP_STATUS = 0x10A,
	CONTEXT_FIFO = 0x001, DEVICE_FLIP_MODE = 2
};
/* A command: its count and its method. The memory of a label is named before the label is written: a console hung on a
 * program that did not. */
#define COMMAND_N(method, count) ((uint32_t)(count) << 18 | (method))
#define COMMAND(method) COMMAND_N(method, 1)
#define JUMP(offset) (0x20000000u | (offset))
enum {
	SET_REFERENCE = 0x50,
	SET_LABELS = 0x60, LABEL_OFFSET = 0x64, LABEL_ACQUIRE = 0x68, LABEL_WRITE = 0x6C,
	SET_DRIVER = 0xE000, DRIVER_FLIP = 0xE920, DRIVER_QUEUE = 0xE940, /* + 4 x head */
	LABELS = 0x66616661, LABELS_RW = 0x66606660, DISPLAY = 0x56616661, DISPLAY_LABEL = 0x30,
	/* the scaled copy ([PSL1GHT] ppu/librsx/commands_impl.h, SetTransferScaleSurface; src/isa/rsx/xfer.lisp): its
	   two classes with the memories they name, the surface written, the picture read */
	SURFACE_CLASS = 0x6000, SURFACE_MEMORIES = 0x6184, SURFACE = 0x6300,
	SCALE_CLASS = 0xC000, SCALE_MEMORY = 0xC184, SCALE_SURFACE = 0xC198, SCALE = 0xC2FC, SCALE_FROM = 0xC400,
	SURFACE_2D = 0x313371C3, SCALED_IMAGE = 0x3137AF00,
	A8R8G8B8_SURFACE = 10, A8R8G8B8_IMAGE = 3, TRUNCATE = 1, COPY = 3, FROM_CORNER = 2 << 16, SOURCE_PITCH = 0x40
};
#define LOCAL_MEMORY 0xFEED0000u
#define MAIN_MEMORY 0xFEED0001u
#define DRIVER 0xCAFEBABEu

enum {
	DEVICE = 8,
	/* what libgcm_sys asks for a program of this SDK word (start.c, 1.92): the RSX's memory, the context's mode.
	   A program of SDK 2.2 or later is given 0xF900000 bytes */
	LOCAL_BYTES = 0xEA00000,
	SYSTEM_MODE = 0x200,
	HEAD = 1,                       /* the video output's */
	MODE_VSYNC = 2,
	DRIVER_VERSION = 0x211,
	IO_BYTES = 0x100000, PAGE_1M = 0x400,   /* main memory is mapped for the RSX by the MiB */
	COMMANDS = 0x1000,                      /* where the commands start in it, as libgcm_sys's do */
	SLOT_BYTES = 0x200,                     /* a flip's commands, and the jump to the other slot */
	HOST_FIFO_BASE = 0x2000,                /* host presenter FIFO slice inside the first MiB (56 KiB) */
	HOST_FIFO_WORDS = 14336,
	HOST_LABEL_OFF = 0x40,                  /* label slot 4 (offsets 0x00/0x10 are heads 0/1, 0x30 display) */
	HOST_VRAM_OFF = 0x1000000,              /* 16 MiB above the display buffers */
	HOST_IO_BYTES = 0x200000,               /* 2 MiB IO arena for host presenter vertices/readback */
	PICTURES = 0x10000,                     /* where the pictures start in the first MiB */
	AREAS = 8, BUFFERS = 2
};
#define IO_FLAGS 0xE000000000000800ull
#define FLIP_DONE 0x80000000u

/* the context's words that LV2 keeps for the program (src/sys/ps3/lv2/gcmsys.lisp, RsxDriverInfo) */
enum { INFO_VERSION = 0, INFO_CHANNEL = 0x0C, INFO_HEADS = 0x10B8, INFO_HEAD_BYTES = 0x40, INFO_FLIP_FLAGS = 8 };

static uint32_t context, info, control, io, slot, local_base, host_io_idx, host_fence;
static uint32_t reports_base, flip_gen;
static int host_timed_out;

/* main memory mapped for the RSX, at ADDRESS for the processor and at OFFSET for the RSX; the first is of the commands */
static struct { uint32_t address, offset, bytes; } area[AREAS];
static uint32_t areas, used;            /* the bytes of the last area that are given out */
static struct { uint32_t offset, pitch; } buffer[BUFFERS];
static struct { uint32_t from, mem, pitch, in_x, in_w, w, h, rect[4]; } copy; /* the next flip's; W 0: none */

static uint32_t word(uint32_t at) { return *(const volatile uint32_t *)(uintptr_t)at; }
static int lv2rsx_wait_idle(void);
static void lv2rsx_close(void);

static int attribute(const char *what, uint32_t package, uint64_t a, uint64_t b, uint64_t c)
{
	return LV2_CALL(0, what, sys_rsx_context_attribute, context, package, a, b, c, 0) == 0 ? 0 : -1;
}

/* BYTES more of main memory mapped for the RSX, for WHAT, by the MiB -> 0, or -1 said */
static int map(const char *what, uint32_t bytes)
{
	uint32_t at = 0, offset = areas ? area[areas - 1].offset + area[areas - 1].bytes : 0;
	bytes = (bytes + IO_BYTES - 1) & ~(uint32_t)(IO_BYTES - 1);
	if (areas == AREAS)
		return lv2_puts("window: no more main memory is mapped for the RSX\n"), -1;
	if (LV2_CALL(0, what, sys_memory_allocate, bytes, PAGE_1M, lv2_ptr(&at)) != 0 ||
	    LV2_CALL(0, what, sys_rsx_context_iomap, context, offset, at, bytes, IO_FLAGS) != 0)
		return -1;
	area[areas].address = at;
	area[areas].offset = offset;
	area[areas++].bytes = bytes;
	used = 0;
	return 0;
}

uint32_t lv2win_open(uint32_t *bytes)
{
	uint64_t device = 0, unused = 0, local = 0, dma = 0, driver = 0, report = 0;
	uint32_t memory = 0;
	if (context && local_base) {
		*bytes = LOCAL_BYTES;
		return local_base;
	}
	/* sys_rsx_memory_allocate's 15 is libgcm_sys 4.93's; [RPCS3] notes 16 there (lv2/sys_rsx.cpp) */
	if (LV2_CALL(0, "the RSX", sys_rsx_device_map, lv2_ptr(&device), lv2_ptr(&unused), DEVICE) != 0 ||
	    LV2_CALL(0, "the RSX's memory", sys_rsx_memory_allocate, lv2_ptr(&memory), lv2_ptr(&local), LOCAL_BYTES, 0x80000,
		     0x300000, 15, 8) != 0 ||
	    LV2_CALL(0, "the RSX's context", sys_rsx_context_allocate, lv2_ptr(&context), lv2_ptr(&dma), lv2_ptr(&driver),
		     lv2_ptr(&report), memory, SYSTEM_MODE) != 0)
		return 0;
	info = (uint32_t)driver;
	control = (uint32_t)dma + 0x40; /* put, get, the reference */
	local_base = (uint32_t)local;
	reports_base = (uint32_t)report;
	lv2_closer(lv2rsx_close);
	if (word(info + INFO_VERSION) != DRIVER_VERSION) {
		lv2_puts("window: the RSX driver's version is ");
		CTIL_N(host_write_udec)(word(info + INFO_VERSION));
		lv2_puts(", and this way knows ");
		CTIL_N(host_write_udec)(DRIVER_VERSION);
		lv2_puts(" alone\n");
		lv2rsx_close();
		return 0;
	}
	/* no flip is owed at the start, on either head */
	if (attribute("the first head's flip status", CONTEXT_FLIP_STATUS, 0, 0, FLIP_DONE) != 0 ||
	    attribute("the second head's flip status", CONTEXT_FLIP_STATUS, HEAD, 0, FLIP_DONE) != 0) {
		lv2rsx_close();
		return 0;
	}
	if (map("the RSX's main memory", IO_BYTES) != 0 ||
	    attribute("the command buffer", CONTEXT_FIFO, COMMANDS, COMMANDS, 0) != 0) {
		lv2rsx_close();
		return 0;
	}
	io = area[0].address;
	used = PICTURES;
	*bytes = LOCAL_BYTES;
	return (uint32_t)local;
}

int lv2win_vsync(void)
{
	if (LV2_CALL(0, "the flip mode", sys_rsx_attribute, DEVICE_FLIP_MODE, HEAD, 0, 0, 0) != 0)
		return -1;
	return attribute("the flip mode", CONTEXT_VSYNC, HEAD, MODE_VSYNC, 0);
}

int lv2win_buffer(uint32_t k, uint32_t offset, uint32_t pitch, uint32_t w, uint32_t h)
{
	buffer[k].offset = offset;
	buffer[k].pitch = pitch;
	return attribute("a display buffer", CONTEXT_BUFFER, k, (uint64_t)w << 32 | h, (uint64_t)pitch << 32 | offset);
}

uint32_t lv2win_picture(uint32_t bytes)
{
	uint32_t at;
	if (area[areas - 1].bytes - used < bytes && map("a picture for the RSX, so the processor scales it", bytes) != 0)
		return 0;
	at = area[areas - 1].address + used;
	used += bytes;
	return at;
}

void lv2win_scale(uint32_t picture, uint32_t w, uint32_t h, const uint32_t rect[4])
{
	uint32_t i;
	for (i = 0; i < areas; i++)
		if (picture - area[i].address < area[i].bytes)
			copy.from = area[i].offset + (picture - area[i].address);
	copy.mem = MAIN_MEMORY;
	copy.pitch = w * 4u;
	copy.in_x = 0;
	copy.in_w = w;
	copy.w = w;
	copy.h = h;
	for (i = 0; i < 4; i++)
		copy.rect[i] = rect[i];
}

int lv2win_scale_local(uint32_t vram_off, uint32_t pitch, uint32_t src_x, uint32_t src_y,
		       uint32_t w, uint32_t h, const uint32_t rect[4])
{
	uint32_t i, base, in_x;
	if (!local_base || w == 0 || h == 0 || pitch == 0 ||
	    (vram_off & 63u) != 0 || (pitch & 63u) != 0 ||
	    ((uint64_t)src_x + w) * 4u > pitch ||
	    (uint64_t)vram_off + ((uint64_t)src_y + h) * pitch > LOCAL_BYTES)
		return -1;
	/* Keep NV3089_IMAGE_IN_OFFSET strictly 64-byte aligned; feed 0..15 pixel remainder into NV3089_IMAGE_IN. */
	in_x = src_x & 15u;
	base = vram_off + src_y * pitch + ((src_x * 4u) & ~63u);
	if ((base & 63u) != 0)
		return -1;
	copy.from = base;
	copy.mem = LOCAL_MEMORY;
	copy.pitch = pitch;
	copy.in_x = in_x;
	copy.in_w = in_x + w;
	copy.w = w;
	copy.h = h;
	for (i = 0; i < 4; i++)
		copy.rect[i] = rect[i];
	return 0;
}

static volatile uint32_t *put(volatile uint32_t *to, const uint32_t *words, uint32_t n)
{
	while (n--)
		*to++ = *words++;
	return to;
}
#define PUT(to, words) put(to, words, sizeof words / sizeof words[0])

/* a step of the picture for a pixel of the display, 12.20: rounded up, so that N steps of 1/N reach the next pixel */
static uint32_t step(uint32_t from, uint32_t to)
{
	return (uint32_t)((((uint64_t)from << 20) + to - 1) / to);
}

/* the copy asked for, into buffer K */
static volatile uint32_t *put_copy(volatile uint32_t *to, uint32_t k)
{
	const uint32_t at = copy.rect[1] << 16 | copy.rect[0], size = copy.rect[3] << 16 | copy.rect[2], words[] = {
		COMMAND(SURFACE_CLASS), SURFACE_2D,
		COMMAND_N(SURFACE_MEMORIES, 2), LOCAL_MEMORY, LOCAL_MEMORY,
		COMMAND_N(SURFACE, 4), A8R8G8B8_SURFACE, buffer[k].pitch << 16 | SOURCE_PITCH, 0, buffer[k].offset,
		COMMAND(SCALE_CLASS), SCALED_IMAGE, COMMAND(SCALE_MEMORY), copy.mem, COMMAND(SCALE_SURFACE), SURFACE_2D,
		COMMAND_N(SCALE, 9), TRUNCATE, A8R8G8B8_IMAGE, COPY, at, size, at, size,
		step(copy.w, copy.rect[2]), step(copy.h, copy.rect[3]),
		COMMAND_N(SCALE_FROM, 4), copy.h << 16 | copy.in_w, FROM_CORNER | copy.pitch, copy.from, copy.in_x << 4,
	};
	return PUT(to, words);
}

/* Two slots of commands, one flip each, that end with a jump to each other: PUT at the start of the next slot lets the
 * RSX run this one. The caller asks for a flip when the last one is done, so the RSX waits at this slot's start. */
int lv2win_flip(uint32_t k)
{
	const uint32_t next = COMMANDS + (slot ^ 1) * SLOT_BYTES, words[] = {
		COMMAND(SET_LABELS), LABELS, COMMAND(SET_DRIVER), DRIVER,
		COMMAND(DRIVER_QUEUE + 4 * HEAD), k,
		COMMAND(SET_LABELS), DISPLAY, COMMAND(LABEL_OFFSET), DISPLAY_LABEL, COMMAND(LABEL_WRITE), 0,
		COMMAND(LABEL_ACQUIRE), 1, COMMAND(SET_LABELS), LABELS,
		COMMAND(LABEL_OFFSET), 16 * HEAD, COMMAND(LABEL_WRITE), 0xFFFFFFFFu,
		COMMAND(DRIVER_FLIP + 4 * HEAD), 0x80000000u | word(info + INFO_CHANNEL) << 8 | k,
		JUMP(next),
	};
	volatile uint32_t *to = (volatile uint32_t *)(uintptr_t)(io + COMMANDS + slot * SLOT_BYTES);
	/* the head's flip bit cleared: LV2 sets it when the flip is done */
	if (attribute("the flip status", CONTEXT_FLIP_STATUS, HEAD, ~FLIP_DONE, 0) != 0)
		return -1;
	if (copy.w)
		to = put_copy(to, k);
	copy.w = 0;
	PUT(to, words);
	/* the picture and the commands are in memory before the RSX is told of them */
	__asm__ __volatile__("sync" : : : "memory");
	*(volatile uint32_t *)(uintptr_t)control = next;
	slot ^= 1;
	flip_gen++;
	lv2_heartbeat();
	return 0;
}

int lv2win_flipped(void)
{
	return (word(info + INFO_HEADS + HEAD * INFO_HEAD_BYTES + INFO_FLIP_FLAGS) & FLIP_DONE) != 0;
}

uint32_t lv2rsx_host_flip_gen(void)
{
	return flip_gen;
}

static void lv2rsx_dump_timeout(const char *why, uint32_t want_label, uint32_t count)
{
	const uint32_t put_v = word(control), get_v = word(control + 4), ref_v = word(control + 8);
	const uint32_t lbl_v = reports_base ? word(reports_base + HOST_LABEL_OFF) : 0;
	uint32_t i;
	lv2_puts("rsx: ");
	lv2_puts(why);
	lv2_puts(" PUT=");
	CTIL_N(host_write_hex)(put_v, 8);
	lv2_puts(" GET=");
	CTIL_N(host_write_hex)(get_v, 8);
	lv2_puts(" REF=");
	CTIL_N(host_write_hex)(ref_v, 8);
	lv2_puts(" label=");
	CTIL_N(host_write_hex)(lbl_v, 8);
	lv2_puts(" want=");
	CTIL_N(host_write_hex)(want_label, 8);
	lv2_puts(" count=");
	CTIL_N(host_write_udec)(count);
	lv2_putc('\n');
	if ((get_v & 3u) != 0)
		return;
	for (i = 0; i < areas; i++) {
		if (get_v >= area[i].offset && get_v - area[i].offset + 4u <= area[i].bytes) {
			const uint32_t rel = get_v - area[i].offset;
			const uint32_t start = rel >= 32u ? rel - 32u : 0u;
			uint32_t off;
			lv2_puts("rsx: fifo ");
			CTIL_N(host_write_hex)(area[i].offset + start, 8);
			lv2_puts("..");
			CTIL_N(host_write_hex)(get_v, 8);
			lv2_putc(':');
			for (off = start; off <= rel; off += 4u) {
				lv2_putc(' ');
				CTIL_N(host_write_hex)(word(area[i].address + off), 8);
			}
			lv2_putc('\n');
			return;
		}
	}
}

/* Wait up to ~1 s for the RSX to reach PUT == GET and finish any queued flip (as tests/lv2/rsxprobe.h does). */
static int lv2rsx_wait_idle(void)
{
	uint32_t waited;
	for (waited = 0; waited < 256u; waited++)
		if (word(control) == word(control + 4) && lv2win_flipped())
			return 0;
	for (waited = 0; waited < 5000u; waited++) {
		if (word(control) == word(control + 4) && lv2win_flipped())
			return 0;
		LV2_SC(sys_timer_usleep, 200);
	}
	return -1;
}

int lv2win_idle(void)
{
	if (!context || !control || host_timed_out)
		return 0;
	return lv2rsx_wait_idle();
}

/* Hand the RSX context cleanly back to LV2 on process exit (normal, fatal/exit-70, or exitspawn) after a bounded
 * FIFO/flip idle wait so the console never stays hung with a live context. */
static void lv2rsx_close(void)
{
	uint32_t ctx = __atomic_exchange_n(&context, 0u, __ATOMIC_ACQ_REL);
	if (!ctx)
		return;
	lv2_step("gives the RSX context back to LV2");
	if (control && !host_timed_out)
		lv2rsx_wait_idle();
	LV2_SC(sys_rsx_context_free, ctx);
	info = 0;
	control = 0;
	io = 0;
	slot = 0;
	local_base = 0;
	reports_base = 0;
	areas = 0;
	used = 0;
	host_io_idx = 0;
	host_timed_out = 0;
}

/* Non-blocking context release for watchdog / teardown-timeout emergency exits. */
void lv2rsx_emergency_close(void)
{
	uint32_t ctx = __atomic_exchange_n(&context, 0u, __ATOMIC_ACQ_REL);
	if (ctx)
		LV2_SC(sys_rsx_context_free, ctx);
}

uint32_t lv2rsx_host_vram(uint32_t *offset_out, uint32_t *bytes_out)
{
	if (!local_base || LOCAL_BYTES <= HOST_VRAM_OFF)
		return 0;
	*offset_out = HOST_VRAM_OFF;
	*bytes_out = LOCAL_BYTES - HOST_VRAM_OFF;
	return local_base + HOST_VRAM_OFF;
}

uint32_t lv2rsx_host_io(uint32_t *offset_out, uint32_t *bytes_out)
{
	if (!io)
		return 0;
	if (!host_io_idx) {
		if (map("the RSX host presenter IO arena", HOST_IO_BYTES) != 0)
			return 0;
		host_io_idx = areas;
		used = area[host_io_idx - 1].bytes;
	}
	*offset_out = area[host_io_idx - 1].offset;
	*bytes_out = area[host_io_idx - 1].bytes;
	return area[host_io_idx - 1].address;
}

int32_t lv2rsx_host_submit(const uint32_t *words, uint32_t count)
{
	const uint32_t cur = COMMANDS + slot * SLOT_BYTES;
	const uint32_t next = COMMANDS + (slot ^ 1) * SLOT_BYTES;
	uint32_t k, fence, waited;
	volatile uint32_t *to, *slot_p, *label_p;
	if (host_timed_out)
		return -2;
	if (!io || !reports_base || count == 0 || count + 12 > HOST_FIFO_WORDS)
		return -1;
	if (lv2rsx_wait_idle() != 0) {
		lv2rsx_dump_timeout("idle timeout", 0, count);
		host_timed_out = 1;
		return -2;
	}
	fence = ++host_fence;
	if (!fence)
		fence = ++host_fence;
	label_p = (volatile uint32_t *)(uintptr_t)(reports_base + HOST_LABEL_OFF);
	*label_p = 0;
	to = (volatile uint32_t *)(uintptr_t)(io + HOST_FIFO_BASE);
	for (k = 0; k < count; k++)
		to[k] = words[k];
	/* Back-end semaphore release on label slot 4: NV4097_SET_CONTEXT_DMA_SEMAPHORE (0x01A4) takes
	 * LABELS_RW (0x66606660), not NV406E's LABELS (0x66616661) ([PS3GCMSYS], tests/lv2/rsxcode.lisp).
	 * NV4097_BACK_END_WRITE_SEMAPHORE_RELEASE (0x1D70) swaps bytes 0 and 2; NV406E_SET_REFERENCE (0x0050)
	 * records PFIFO progress before jumping to the next flip slot. */
	to[k++] = COMMAND(0x01A4);
	to[k++] = LABELS_RW;
	to[k++] = COMMAND(0x1D6C);
	to[k++] = HOST_LABEL_OFF;
	to[k++] = COMMAND(0x1D70);
	to[k++] = ((fence & 0xFFu) << 16) | (fence & 0xFF00FF00u) | ((fence >> 16) & 0xFFu);
	to[k++] = COMMAND(SET_REFERENCE);
	to[k++] = fence;
	to[k++] = JUMP(next);
	slot_p = (volatile uint32_t *)(uintptr_t)(io + cur);
	slot_p[0] = JUMP(HOST_FIFO_BASE);
	__asm__ __volatile__("sync" : : : "memory");
	*(volatile uint32_t *)(uintptr_t)control = next;
	slot ^= 1;
	for (waited = 0; waited < 256u; waited++)
		if (*label_p == fence && word(control + 4) == next) {
			lv2_heartbeat();
			return 0;
		}
	for (waited = 0; waited < 5000u; waited++) {
		if (*label_p == fence && word(control + 4) == next) {
			lv2_heartbeat();
			return 0;
		}
		LV2_SC(sys_timer_usleep, 200);
	}
	/* Latch the timeout so no later submit overwrites HOST_FIFO_BASE while the RSX may still read it (#4622). */
	lv2rsx_dump_timeout("timeout", fence, count);
	host_timed_out = 1;
	return -2;
}
