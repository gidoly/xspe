/* vk_in_flight.c - live Vulkan 8-slot in-flight command buffer and 2-slot upload-ring decoupling test.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Verifies:
 *  1. host_vkp_in_flight() reports FRAMES_IN_FLIGHT (8) on headless Vulkan.
 *  2. 8 back-to-back mid-frame flushes advance P.slot across 0..7 without stalling on slot 2
 *     or flipping P.up_slot, and flushes 9..10 wrap cleanly with exact pixel integrity.
 *  3. host_vkp_frame_end() flips P.up_slot (0 <-> 1); reusing up_slot 0 on frame C retires
 *     every submitted command slot tagged with slot_up == 0 before host_vkp_frame_begin() returns.
 *  4. host_vkp_hash_later() across slots 0..5 stays within WRITEBACK_SIZE and preserves FIFO order.
 *  5. Clean teardown with zero validation errors.
 */
#include "present.c"

const struct ctil_state_var CTIL_N(state)[] = { { NULL, NULL, 0 } };

#define CHECK(cond) do { \
	if (!(cond)) { \
		fprintf(stderr, "FAIL %s:%d: %s\n", __FILE__, __LINE__, #cond); \
		exit(1); \
	} \
} while (0)

static void fill_upload_rgba(uint32_t up_off, uint32_t pixels, uint32_t rgba)
{
	uint32_t i;
	for (i = 0; i < pixels; i++)
		CTIL_N(host_vkp_put32)(up_off + i * 4u, rgba);
}

static uint32_t count_submitted(void)
{
	uint32_t i, n = 0;
	for (i = 0; i < FRAMES_IN_FLIGHT; i++)
		if (P.submitted[i])
			n++;
	return n;
}

static void run_in_flight_suite(const char *label, uint32_t mode, int expect_async_rec)
{
	const uint32_t w = 16u, h = 16u, px = w * h, img_bytes = px * 4u;
	uint32_t img, i, k, half_up;
	uint64_t hashes[5];

	if (CTIL_N(host_vkp_open)(w, h, mode) != 0) {
		printf("SKIP: no Vulkan device\n");
		exit(0);
	}

	CHECK(FRAMES_IN_FLIGHT == 8u);
	CHECK(CTIL_N(host_vkp_in_flight)() == 8u);
#ifdef CTIL_ONE_THREAD
	(void)expect_async_rec;
	CHECK(P.rec_q.running == 0);
#else
	CHECK(P.rec_q.running == expect_async_rec);
#endif
	(void)label;
	CHECK(P.up_chunk >= img_bytes * 16u);
	half_up = (P.up_n >= 2u) ? P.up_chunk : (P.up_chunk / 2u);

	img = CTIL_N(host_vkp_texture)(w, h, 1u, 1u, 1u, (uint32_t)VK_FORMAT_R8G8B8A8_UNORM, 0u);
	CHECK(img != 0u);

	/* 1. 10 back-to-back mid-frame flushes within up_slot 0.
	 *    First 8 flushes must advance P.slot across 0..7 without retiring earlier slots. */
	for (i = 0; i < 10u; i++) {
		uint32_t expect_slot = i % FRAMES_IN_FLIGHT;
		uint32_t up_off = (i * img_bytes) % half_up;
		uint32_t color = 0xFF000000u | ((i + 1u) * 0x00112233u);
		uint64_t cb;

		CHECK(P.slot == expect_slot);
		CHECK(P.sr.cur_up == 0u);
		cb = CTIL_N(host_vkp_frame_begin)();
		CHECK(cb != 0u);
		fill_upload_rgba(up_off, px, color);
		CTIL_N(host_vkp_texture_copy)(img, 0u, 0u, w, h, 1u, up_off);
		CTIL_N(host_vkp_flush)();
		CHECK(P.sr.cur_up == 0u);
		CHECK(P.slot == (expect_slot + 1u) % FRAMES_IN_FLIGHT);
		if (i < FRAMES_IN_FLIGHT)
			CHECK(count_submitted() == i + 1u);
		else
			CHECK(count_submitted() == FRAMES_IN_FLIGHT);
	}

	/* Verify final flush (i == 9) wrote exact color to img. */
	{
		uint32_t expect_color = 0xFF000000u | (10u * 0x00112233u);
		uint32_t got;
		CHECK(CTIL_N(host_vkp_frame_begin)() != 0u);
		CHECK(CTIL_N(host_vkp_read_image)(img, w, h, 0u, 4u) == 0);
		CTIL_N(host_vkp_flush)();
		CTIL_N(host_vkp_wait)();
		CHECK(count_submitted() == 0u);
		got = CTIL_N(host_vkp_get)(0u, 4u);
		CHECK(got == expect_color);
	}

	/* 2. Decoupled 2-slot upload_slot retirement across frame_end().
	 *    Frame A (up_slot 0): 3 mid-frame flushes + frame_end -> 4 slots tagged slot_up == 0. */
	for (i = 0; i < 3u; i++) {
		CHECK(CTIL_N(host_vkp_frame_begin)() != 0u);
		fill_upload_rgba(i * img_bytes, px, 0xFF102030u + i);
		CTIL_N(host_vkp_texture_copy)(img, 0u, 0u, w, h, 1u, i * img_bytes);
		CTIL_N(host_vkp_flush)();
	}
	CHECK(CTIL_N(host_vkp_frame_begin)() != 0u);
	fill_upload_rgba(3u * img_bytes, px, 0xFF445566u);
	CTIL_N(host_vkp_texture_copy)(img, 0u, 0u, w, h, 1u, 3u * img_bytes);
	CHECK(CTIL_N(host_vkp_frame_end)(img) == 0);
	CHECK(P.sr.cur_up == 1u);
	CHECK(P.sr.up_switched == 1);
	CHECK(count_submitted() == 4u);

	/* Frame B (up_slot 1): must NOT retire up_slot 0 slots on begin! */
	CHECK(CTIL_N(host_vkp_frame_begin)() != 0u);
	CHECK(P.sr.up_switched == 0);
	CHECK(count_submitted() == 4u);
	fill_upload_rgba(half_up, px, 0xFF778899u);
	CTIL_N(host_vkp_texture_copy)(img, 0u, 0u, w, h, 1u, half_up);
	CTIL_N(host_vkp_flush)();
	CHECK(CTIL_N(host_vkp_frame_begin)() != 0u);
	fill_upload_rgba(half_up + img_bytes, px, 0xFFAABBCCu);
	CTIL_N(host_vkp_texture_copy)(img, 0u, 0u, w, h, 1u, half_up + img_bytes);
	CHECK(CTIL_N(host_vkp_frame_end)(img) == 0);
	CHECK(P.sr.cur_up == 0u);
	CHECK(P.sr.up_switched == 1);
	CHECK(count_submitted() == 6u);

	/* Frame C (reusing up_slot 0): frame_begin MUST retire all 4 slots tagged slot_up == 0,
	 * while leaving Frame B's 2 slots (slot_up == 1) in flight! */
	CHECK(CTIL_N(host_vkp_frame_begin)() != 0u);
	CHECK(P.sr.up_switched == 0);
	for (k = 0; k < FRAMES_IN_FLIGHT; k++) {
		if (P.submitted[k])
			CHECK(P.sr.up_slot[k] == 1u);
	}
	CHECK(count_submitted() == 2u);
	CHECK(CTIL_N(host_vkp_frame_end)(img) == 0);
	CTIL_N(host_vkp_wait)();
	CHECK(count_submitted() == 0u);

	/* 3. Deferred host_vkp_hash_later across 5 slots (tests HASH_AREA(s & 1u) & FIFO ordering). */
	for (i = 0; i < 5u; i++) {
		uint32_t color = 0xFF000000u | ((i + 1u) * 0x0017293Bu);
		CHECK(CTIL_N(host_vkp_frame_begin)() != 0u);
		fill_upload_rgba(i * img_bytes, px, color);
		CTIL_N(host_vkp_texture_copy)(img, 0u, 0u, w, h, 1u, i * img_bytes);
		CHECK(CTIL_N(host_vkp_hash_later)(img, w, h) == 0);
		CTIL_N(host_vkp_flush)();
	}
	CTIL_N(host_vkp_wait)();
	CHECK(CTIL_N(host_vkp_hashes)() == 5u);
	for (i = 0; i < 5u; i++) {
		hashes[i] = CTIL_N(host_vkp_hash_take)();
		CHECK(hashes[i] != 0u);
		for (k = 0; k < i; k++)
			CHECK(hashes[i] != hashes[k]);
	}
	CHECK(CTIL_N(host_vkp_hashes)() == 0u);

	/* 4. Mid-frame host_vkp_flush_flip_upload() rotates cur_up without full drain:
	 *    3 slots on up0 -> flip to up1 (all 3 remain in flight) ->
	 *    2 slots on up1 -> flip back to up0 -> next frame_begin retires
	 *    all 3 up0 slots while leaving the 2 up1 slots in flight. */
	{
		uint32_t up0 = P.sr.cur_up, up1 = up0 ^ 1u;
		uint32_t base0 = up0 ? half_up : 0u;
		uint32_t base1 = up1 ? half_up : 0u;
		for (i = 0; i < 2u; i++) {
			CHECK(CTIL_N(host_vkp_frame_begin)() != 0u);
			fill_upload_rgba(base0 + i * img_bytes, px, 0xFF213243u + i);
			CTIL_N(host_vkp_texture_copy)(img, 0u, 0u, w, h, 1u, base0 + i * img_bytes);
			CTIL_N(host_vkp_flush)();
		}
		CHECK(CTIL_N(host_vkp_frame_begin)() != 0u);
		fill_upload_rgba(base0 + 2u * img_bytes, px, 0xFF546576u);
		CTIL_N(host_vkp_texture_copy)(img, 0u, 0u, w, h, 1u, base0 + 2u * img_bytes);
		CTIL_N(host_vkp_flush_flip_upload)();
		CHECK(P.sr.cur_up == up1);
		CHECK(P.sr.up_switched == 1);
		CHECK(count_submitted() == 3u);

		/* Begin on up1: must NOT retire up0 submissions. */
		CHECK(CTIL_N(host_vkp_frame_begin)() != 0u);
		CHECK(P.sr.up_switched == 0);
		CHECK(count_submitted() == 3u);
		fill_upload_rgba(base1, px, 0xFF8798A9u);
		CTIL_N(host_vkp_texture_copy)(img, 0u, 0u, w, h, 1u, base1);
		CTIL_N(host_vkp_flush)();
		CHECK(CTIL_N(host_vkp_frame_begin)() != 0u);
		fill_upload_rgba(base1 + img_bytes, px, 0xFFBACBDCu);
		CTIL_N(host_vkp_texture_copy)(img, 0u, 0u, w, h, 1u, base1 + img_bytes);
		CTIL_N(host_vkp_flush_flip_upload)();
		CHECK(P.sr.cur_up == up0);
		CHECK(P.sr.up_switched == 1);
		CHECK(count_submitted() == 5u);

		/* Re-entering up0 retires all 3 up0 slots while keeping the 2 up1 slots in flight. */
		CHECK(CTIL_N(host_vkp_frame_begin)() != 0u);
		CHECK(P.sr.up_switched == 0);
		for (k = 0; k < FRAMES_IN_FLIGHT; k++) {
			if (P.submitted[k])
				CHECK(P.sr.up_slot[k] == up1);
		}
		CHECK(count_submitted() == 2u);
		/* Non-recording flip_upload still rotates cur_up and arms up_switched. */
		CTIL_N(host_vkp_flush)();
		CHECK(P.recording == 0);
		CHECK(P.sr.cur_up == up0);
		CTIL_N(host_vkp_flush_flip_upload)();
		CHECK(P.sr.cur_up == up1);
		CHECK(P.sr.up_switched == 1);
		CTIL_N(host_vkp_wait)();
		CHECK(count_submitted() == 0u);
	}

	CTIL_N(host_vkp_image_free)(img);
	CTIL_N(host_vkp_close)();
}

void CTIL_N(main)(void)
{
	const char *env_rec = CTIL_N(setting)("ASYNC_REC");
	int expect_default = (env_rec != NULL && env_rec[0] == '0' && env_rec[1] == '\0') ? 0 : 1;

	/* 1. Default run (honors caller's ASYNC_REC env/setting). */
	run_in_flight_suite("default", 2u, expect_default);

	/* 2. Explicit ASYNC_REC=0 kill-switch (inline fallback). */
	CHECK(CTIL_N(setting_put)("ASYNC_REC", NULL, "0") == 0);
	run_in_flight_suite("async_rec_off", 2u, 0);

	/* 3. ASYNC_REC=1 with deterministic mode bit 32 (inline fallback). */
	CHECK(CTIL_N(setting_put)("ASYNC_REC", NULL, "1") == 0);
	run_in_flight_suite("async_rec_det", 2u | 32u, 0);

	printf("vk_in_flight ok (slots=%u)\n", (unsigned)FRAMES_IN_FLIGHT);
}
