/* dx12_uav_srv_snap.c - live D3D12 debug-layer test for SRV+UAV snapshot geom query & full-subresource copy.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#include "dx12.h"
#include "setting.h"

const struct ctil_state_var CTIL_N(state)[] = { { NULL, NULL, 0 } };

#define CHECK(cond) do { \
	if (!(cond)) { \
		fprintf(stderr, "FAIL %s:%d: %s\n", __FILE__, __LINE__, #cond); \
		CTIL_N(host_dx12p_close)(); \
		exit(1); \
	} \
} while (0)

void CTIL_N(main)(void)
{
	Dx12ClearValue cv;
	uint32_t img_r, snap_img, src_m, dst_m, src_3d, dst_3d;
	uint32_t geom[7];
	uint32_t px;
	uint64_t cl, rtv;
	float rgba[4] = { 1.0f, 0.0f, 0.0f, 1.0f };
	int32_t rc, errs;

	(void)CTIL_N(setting_put)("DX12_DEBUG", NULL, "1");
	rc = CTIL_N(host_dx12p_open)(64u, 64u, 2u);
	if (rc != 0) {
		printf("SKIP: no D3D12 adapter (rc=%d)\n", (int)rc);
		return;
	}

	/* 1) 2D render target -> snapshot copy + readback parity + 0 D3D12 debug errors. */
	cv.format = DX12_FORMAT_R8G8B8A8_UNORM;
	cv.color[0] = 1.0f; cv.color[1] = 0.0f; cv.color[2] = 0.0f; cv.color[3] = 1.0f;
	img_r = CTIL_N(host_dx12p_image_clear)(64u, 64u, DX12_FORMAT_R8G8B8A8_UNORM, &cv);
	CHECK(img_r != 0u);
	cl = CTIL_N(host_dx12p_frame_begin)();
	CHECK(cl != 0u);
	rtv = CTIL_N(host_dx12p_image_view)(img_r);
	CHECK(rtv != 0u);
	CTIL_N(host_dx12p_image_use)(img_r, 0u);
	CTIL_N(host_dx12_cmd_clear_render_target_view)(cl, rtv, (uint64_t)(uintptr_t)rgba, 0u, 0u);

	CHECK(CTIL_N(host_dx12p_image_geom)(img_r, geom) == 1u);
	CHECK(geom[0] == 64u && geom[1] == 64u && geom[2] == 1u &&
	      geom[3] == 1u && geom[4] == 1u && geom[5] == DX12_FORMAT_R8G8B8A8_UNORM);

	snap_img = CTIL_N(host_dx12p_texture)(geom[0], geom[1], geom[2], geom[3], geom[4], geom[5], geom[6]);
	CHECK(snap_img != 0u);
	CHECK(CTIL_N(host_dx12p_copy_image_all)(snap_img, img_r) == 1u);
	CHECK(CTIL_N(host_dx12p_read_image)(snap_img, 64u, 64u, 0u, 4u) == 0);
	CTIL_N(host_dx12p_frame_end)(0u);
	CTIL_N(host_dx12p_wait)();
	px = CTIL_N(host_dx12p_get)(0u, 4u);
	CHECK(px == 0xFF0000FFu);

	/* 2) Multi-mip, multi-layer 2D array full-subresource copy. */
	src_m = CTIL_N(host_dx12p_texture)(32u, 32u, 1u, 2u, 2u, DX12_FORMAT_R8G8B8A8_UNORM, 0u);
	dst_m = CTIL_N(host_dx12p_texture)(32u, 32u, 1u, 2u, 2u, DX12_FORMAT_R8G8B8A8_UNORM, 0u);
	CHECK(src_m != 0u && dst_m != 0u);
	CHECK(CTIL_N(host_dx12p_image_geom)(src_m, geom) == 1u);
	CHECK(geom[0] == 32u && geom[1] == 32u && geom[2] == 1u && geom[3] == 2u && geom[4] == 2u);
	CHECK(CTIL_N(host_dx12p_copy_image_all)(dst_m, src_m) == 1u);

	/* 3) 3D texture full-subresource copy. */
	src_3d = CTIL_N(host_dx12p_texture)(8u, 8u, 4u, 1u, 1u, DX12_FORMAT_R8G8B8A8_UNORM, 2u);
	dst_3d = CTIL_N(host_dx12p_texture)(8u, 8u, 4u, 1u, 1u, DX12_FORMAT_R8G8B8A8_UNORM, 2u);
	CHECK(src_3d != 0u && dst_3d != 0u);
	CHECK(CTIL_N(host_dx12p_image_geom)(src_3d, geom) == 1u);
	CHECK(geom[0] == 8u && geom[1] == 8u && geom[2] == 4u && geom[3] == 1u && geom[4] == 1u && (geom[6] & 2u));
	CHECK(CTIL_N(host_dx12p_copy_image_all)(dst_3d, src_3d) == 1u);

	/* 4) Mismatched geometry & non-UAV source must be refused cleanly. */
	CHECK(CTIL_N(host_dx12p_copy_image_all)(snap_img, src_m) == 0u);
	CHECK(CTIL_N(host_dx12p_copy_image_all)(snap_img, snap_img) == 0u);
	{
		uint32_t src_nu = CTIL_N(host_dx12p_texture)(16u, 16u, 1u, 6u, 1u, DX12_FORMAT_R8G8B8A8_UNORM, 4u);
		uint32_t dst_nu = CTIL_N(host_dx12p_texture)(16u, 16u, 1u, 6u, 1u, DX12_FORMAT_R8G8B8A8_UNORM, 4u);
		CHECK(src_nu != 0u && dst_nu != 0u);
		CHECK(CTIL_N(host_dx12p_copy_image_all)(dst_nu, src_nu) == 0u);
		CTIL_N(host_dx12p_image_free)(dst_nu);
		CTIL_N(host_dx12p_image_free)(src_nu);
	}

	CTIL_N(host_dx12p_frame_end)(0u);
	CTIL_N(host_dx12p_wait)();

	CTIL_N(host_dx12p_image_free)(dst_3d);
	CTIL_N(host_dx12p_image_free)(src_3d);
	CTIL_N(host_dx12p_image_free)(dst_m);
	CTIL_N(host_dx12p_image_free)(src_m);
	CTIL_N(host_dx12p_image_free)(snap_img);
	CTIL_N(host_dx12p_image_free)(img_r);

	errs = CTIL_N(host_dx12p_debug_errors)();
	CTIL_N(host_dx12p_close)();
	if (errs != 0) {
		fprintf(stderr, "FAIL: dx12_uav_srv_snap debug_errors=%d\n", (int)errs);
		exit(1);
	}
	printf("dx12_uav_srv_snap ok (0 debug errors)\n");
}
