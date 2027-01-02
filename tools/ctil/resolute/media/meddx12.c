/* meddx12.c - Direct3D 12 Video hardware decode back end (XSPE_MEDIA_HOST=d3d12video, CTIL_MEDIA_D3D12VIDEO).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included by unix/media.c before media.c. Uses ID3D12VideoDevice / ID3D12VideoDecoder /
 * ID3D12VideoDecodeCommandList with derived mfmt.h bitstream parsers (zero FFmpeg required).
 * Decoded DXGI_FORMAT_NV12 surfaces remain GPU-resident on the shared ID3D12Device so abstract gfx/VIC
 * compute shaders can sample Y/UV directly with zero CPU copy; on-demand staging readback via a COPY queue
 * runs only when CPU planes or host_media_image conversion are explicitly requested.
 */
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#ifndef COBJMACROS
#define COBJMACROS
#endif
#ifndef WIDL_C_INLINE_WRAPPERS
#define WIDL_C_INLINE_WRAPPERS
#endif

#include <windows.h>
#include <d3d12.h>
#include <d3d12video.h>
#include <dxgi1_4.h>
#include <dxva.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "media.h"
#include "meddx12_h264.h"
#include "med_hevc.h"
#include "med_av1.h"
#include "med_vp8.h"
#include "med_vp9.h"

/* Verify meddx12_h264.h, med_hevc.h, med_av1.h, med_vp8.h, and med_vp9.h structs match <dxva.h> ABI byte-for-byte. */
typedef char meddx12_abi_pp[sizeof(struct meddx12_h264_pic_params) == sizeof(DXVA_PicParams_H264) ? 1 : -1];
typedef char meddx12_abi_qm[sizeof(struct meddx12_h264_qmatrix) == sizeof(DXVA_Qmatrix_H264) ? 1 : -1];
typedef char meddx12_abi_sl[sizeof(struct meddx12_h264_slice_short) == sizeof(DXVA_Slice_H264_Short) ? 1 : -1];
typedef char meddx12_abi_hevc_pp[sizeof(struct med_hevc_dxva_pic_params) == sizeof(DXVA_PicParams_HEVC) ? 1 : -1];
typedef char meddx12_abi_hevc_qm[sizeof(struct med_hevc_dxva_qmatrix) == sizeof(DXVA_Qmatrix_HEVC) ? 1 : -1];
typedef char meddx12_abi_hevc_sl[sizeof(struct med_hevc_dxva_slice_short) == sizeof(DXVA_Slice_HEVC_Short) ? 1 : -1];
typedef char meddx12_abi_av1_pe[sizeof(struct med_av1_pic_entry) == sizeof(DXVA_PicEntry_AV1) ? 1 : -1];
typedef char meddx12_abi_av1_pp[sizeof(struct med_av1_pic_params) == sizeof(DXVA_PicParams_AV1) ? 1 : -1];
typedef char meddx12_abi_av1_tl[sizeof(struct med_av1_tile) == sizeof(DXVA_Tile_AV1) ? 1 : -1];
typedef char meddx12_abi_vp8_pp[sizeof(struct med_vp8_pic_params) == sizeof(DXVA_PicParams_VP8) ? 1 : -1];
typedef char meddx12_abi_vp8_sl[sizeof(struct med_vp8_slice_short) == sizeof(DXVA_Slice_VPx_Short) ? 1 : -1];
typedef char meddx12_abi_vp9_pp[sizeof(struct med_vp9_dxva_pic_params) == sizeof(DXVA_PicParams_VP9) ? 1 : -1];
typedef char meddx12_abi_vp9_sl[sizeof(struct med_vp9_dxva_slice_short) == sizeof(DXVA_Slice_VPx_Short) ? 1 : -1];
typedef char meddx12_abi_vp9_sg[sizeof(struct med_vp9_seg) == sizeof(DXVA_segmentation_VP9) ? 1 : -1];

/* Local GUID constants so standalone builds never depend on -luuid or INITGUID collisions. */
static const GUID meddx12_IID_ID3D12Device =
	{0x189819f1, 0x1db6, 0x4b57, {0xbe, 0x54, 0x18, 0x21, 0x33, 0x9b, 0x85, 0xf7}};
static const GUID meddx12_IID_ID3D12VideoDevice =
	{0x1f052807, 0x0b46, 0x4acc, {0x8a, 0x89, 0x36, 0x4f, 0x79, 0x37, 0x18, 0xa4}};
static const GUID meddx12_IID_ID3D12CommandQueue =
	{0x0ec870a6, 0x5d7e, 0x4c22, {0x8c, 0xfc, 0x5b, 0xaa, 0xe0, 0x76, 0x16, 0xed}};
static const GUID meddx12_IID_ID3D12CommandAllocator =
	{0x6102dee4, 0xaf59, 0x4b09, {0xb9, 0x99, 0xb4, 0x4d, 0x73, 0xf0, 0x9b, 0x24}};
static const GUID meddx12_IID_ID3D12VideoDecodeCommandList =
	{0x3b60536e, 0xad29, 0x4e64, {0xa2, 0x69, 0xf8, 0x53, 0x83, 0x7e, 0x5e, 0x53}};
static const GUID meddx12_IID_ID3D12GraphicsCommandList =
	{0x5b160d0f, 0xac1b, 0x4185, {0x8b, 0xa8, 0xb3, 0xae, 0x42, 0xa5, 0xa4, 0x55}};
static const GUID meddx12_IID_ID3D12Resource =
	{0x696442be, 0xa72e, 0x4059, {0xbc, 0x79, 0x5b, 0x5c, 0x98, 0x04, 0x0f, 0xad}};
static const GUID meddx12_IID_ID3D12Fence =
	{0x0a753dcf, 0xc4d8, 0x4b91, {0xad, 0xf6, 0xbe, 0x5a, 0x60, 0xd9, 0x5a, 0x76}};
static const GUID meddx12_IID_ID3D12VideoDecoder =
	{0xc59b6bdc, 0x7720, 0x4074, {0xa1, 0x36, 0x17, 0xa1, 0x56, 0x03, 0x74, 0x70}};
static const GUID meddx12_IID_ID3D12VideoDecoderHeap =
	{0x0946b7c9, 0xebf6, 0x4047, {0xbb, 0x73, 0x86, 0x83, 0xe2, 0x7d, 0xbb, 0x1f}};

/* D3D12 Video decode profile GUIDs (from <d3d12video.h>). */
static const GUID meddx12_PROFILE_H264 =
	{0x1b81be68, 0xa0c7, 0x11d3, {0xb9, 0x84, 0x00, 0xc0, 0x4f, 0x2e, 0x73, 0xc5}};
static const GUID meddx12_PROFILE_HEVC_MAIN =
	{0x5b11d51b, 0x2f4c, 0x4452, {0xbc, 0xc3, 0x09, 0xf2, 0xa1, 0x16, 0x0c, 0xc0}};
static const GUID meddx12_PROFILE_VP9 =
	{0x463707f8, 0xa1d0, 0x4585, {0x87, 0x6d, 0x83, 0xaa, 0x6d, 0x60, 0xb8, 0x9e}};
static const GUID meddx12_PROFILE_VP8 =
	{0x90b899ea, 0x3a62, 0x4705, {0x88, 0xb3, 0x8d, 0xf0, 0x4b, 0x27, 0x44, 0xe7}};
static const GUID meddx12_PROFILE_AV1_PROFILE0 =
	{0xb8be4ccb, 0xcf53, 0x46ba, {0x8d, 0x59, 0xd6, 0xb8, 0xa6, 0xda, 0x5d, 0x2a}};

typedef HRESULT(WINAPI *meddx12_create_dev_fn)(IUnknown *, D3D_FEATURE_LEVEL, REFIID, void **);

struct meddx12_device_state {
	HMODULE d3d12_dll;
	ID3D12Device *dev;
	int owns_dev;
	ID3D12VideoDevice *vdev;
	ID3D12CommandQueue *vd_queue;
	ID3D12CommandQueue *cp_queue;
	ID3D12Fence *fence;
	HANDLE fence_ev;
	uint64_t fence_val;
	ID3D12Fence *cp_fence;
	HANDLE cp_fence_ev;
	uint64_t cp_fence_val;
	int ready;
	int refs;
};

static struct meddx12_device_state meddx12_g;

/* Optional hook for the DX12 presenter to share its active ID3D12Device for zero-copy VIC handoff. */
void CTIL_N(meddx12_set_device)(void *d3d12_device)
{
	if (!meddx12_g.ready) {
		meddx12_g.dev = (ID3D12Device *)d3d12_device;
		meddx12_g.owns_dev = 0;
	}
}

static int meddx12_wait_fence_obj(ID3D12Fence *f, HANDLE ev, uint64_t target)
{
	uint64_t cur;
	HRESULT hr;
	DWORD wr;
	if (!f || target == 0)
		return 0;
	cur = ID3D12Fence_GetCompletedValue(f);
	if (cur == UINT64_MAX)
		return -1;
	if (cur >= target)
		return 0;
	hr = ID3D12Fence_SetEventOnCompletion(f, target, ev);
	if (FAILED(hr))
		return -1;
	wr = WaitForSingleObject(ev, 5000);
	if (wr != WAIT_OBJECT_0)
		return -1;
	cur = ID3D12Fence_GetCompletedValue(f);
	if (cur == UINT64_MAX || cur < target)
		return -1;
	return 0;
}

static int meddx12_wait_fence(uint64_t target)
{
	return meddx12_wait_fence_obj(meddx12_g.fence, meddx12_g.fence_ev, target);
}

static void meddx12_device_teardown(void)
{
	if (meddx12_g.fence && meddx12_g.fence_val)
		(void)meddx12_wait_fence(meddx12_g.fence_val);
	if (meddx12_g.cp_fence && meddx12_g.cp_fence_val)
		(void)meddx12_wait_fence_obj(meddx12_g.cp_fence, meddx12_g.cp_fence_ev, meddx12_g.cp_fence_val);
	if (meddx12_g.cp_fence_ev) {
		CloseHandle(meddx12_g.cp_fence_ev);
		meddx12_g.cp_fence_ev = NULL;
	}
	if (meddx12_g.cp_fence) {
		ID3D12Fence_Release(meddx12_g.cp_fence);
		meddx12_g.cp_fence = NULL;
	}
	if (meddx12_g.fence_ev) {
		CloseHandle(meddx12_g.fence_ev);
		meddx12_g.fence_ev = NULL;
	}
	if (meddx12_g.fence) {
		ID3D12Fence_Release(meddx12_g.fence);
		meddx12_g.fence = NULL;
	}
	if (meddx12_g.cp_queue) {
		ID3D12CommandQueue_Release(meddx12_g.cp_queue);
		meddx12_g.cp_queue = NULL;
	}
	if (meddx12_g.vd_queue) {
		ID3D12CommandQueue_Release(meddx12_g.vd_queue);
		meddx12_g.vd_queue = NULL;
	}
	if (meddx12_g.vdev) {
		ID3D12VideoDevice_Release(meddx12_g.vdev);
		meddx12_g.vdev = NULL;
	}
	if (meddx12_g.dev && meddx12_g.owns_dev) {
		ID3D12Device_Release(meddx12_g.dev);
		meddx12_g.dev = NULL;
	}
	if (meddx12_g.d3d12_dll) {
		FreeLibrary(meddx12_g.d3d12_dll);
		meddx12_g.d3d12_dll = NULL;
	}
	meddx12_g.ready = 0;
	meddx12_g.fence_val = 0;
	meddx12_g.cp_fence_val = 0;
}

static int meddx12_device_init(void)
{
	D3D12_COMMAND_QUEUE_DESC qd;
	HRESULT hr;
	if (meddx12_g.ready)
		return 0;
	if (!meddx12_g.dev) {
		meddx12_create_dev_fn fn;
		meddx12_g.d3d12_dll = LoadLibraryA("d3d12.dll");
		if (!meddx12_g.d3d12_dll)
			return -1;
		fn = (meddx12_create_dev_fn)(void *)GetProcAddress(meddx12_g.d3d12_dll, "D3D12CreateDevice");
		if (!fn) {
			meddx12_device_teardown();
			return -1;
		}
		hr = fn(NULL, D3D_FEATURE_LEVEL_11_0, &meddx12_IID_ID3D12Device, (void **)&meddx12_g.dev);
		if (FAILED(hr) || !meddx12_g.dev) {
			meddx12_device_teardown();
			return -1;
		}
		meddx12_g.owns_dev = 1;
	}
	hr = ID3D12Device_QueryInterface(meddx12_g.dev, &meddx12_IID_ID3D12VideoDevice, (void **)&meddx12_g.vdev);
	if (FAILED(hr) || !meddx12_g.vdev) {
		meddx12_device_teardown();
		return -1;
	}
	memset(&qd, 0, sizeof qd);
	qd.Type = D3D12_COMMAND_LIST_TYPE_VIDEO_DECODE;
	hr = ID3D12Device_CreateCommandQueue(meddx12_g.dev, &qd, &meddx12_IID_ID3D12CommandQueue,
					     (void **)&meddx12_g.vd_queue);
	if (FAILED(hr)) {
		meddx12_device_teardown();
		return -1;
	}
	qd.Type = D3D12_COMMAND_LIST_TYPE_COPY;
	hr = ID3D12Device_CreateCommandQueue(meddx12_g.dev, &qd, &meddx12_IID_ID3D12CommandQueue,
					     (void **)&meddx12_g.cp_queue);
	if (FAILED(hr)) {
		meddx12_device_teardown();
		return -1;
	}
	hr = ID3D12Device_CreateFence(meddx12_g.dev, 0, D3D12_FENCE_FLAG_NONE, &meddx12_IID_ID3D12Fence,
				      (void **)&meddx12_g.fence);
	if (FAILED(hr)) {
		meddx12_device_teardown();
		return -1;
	}
	meddx12_g.fence_ev = CreateEventW(NULL, FALSE, FALSE, NULL);
	if (!meddx12_g.fence_ev) {
		meddx12_device_teardown();
		return -1;
	}
	hr = ID3D12Device_CreateFence(meddx12_g.dev, 0, D3D12_FENCE_FLAG_NONE, &meddx12_IID_ID3D12Fence,
				      (void **)&meddx12_g.cp_fence);
	if (FAILED(hr)) {
		meddx12_device_teardown();
		return -1;
	}
	meddx12_g.cp_fence_ev = CreateEventW(NULL, FALSE, FALSE, NULL);
	if (!meddx12_g.cp_fence_ev) {
		meddx12_device_teardown();
		return -1;
	}
	meddx12_g.ready = 1;
	return 0;
}

/* Validate D3D12 Video decode capabilities for Slice 1:
 * - Tier 2+ is required for independent Texture2D DPB allocations (Tier 1 requires a single Texture2D array).
 * - REFERENCE_ONLY_ALLOCATIONS_REQUIRED is refused in Slice 1 because VIDEO_DECODE_REFERENCE_ONLY resources
 *   cannot be used for direct CopyTextureRegion readback or SRV sampling without separate output textures. */
int CTIL_N(meddx12_support_ok)(uint32_t support_flags, uint32_t decode_tier, uint32_t cfg_flags)
{
	if (!(support_flags & D3D12_VIDEO_DECODE_SUPPORT_FLAG_SUPPORTED))
		return 0;
	if (decode_tier < (uint32_t)D3D12_VIDEO_DECODE_TIER_2)
		return 0;
	if (cfg_flags & (uint32_t)D3D12_VIDEO_DECODE_CONFIGURATION_FLAG_REFERENCE_ONLY_ALLOCATIONS_REQUIRED)
		return 0;
	return 1;
}

static int meddx12_check_profile(const GUID *profile, uint32_t w, uint32_t h,
				 D3D12_VIDEO_DECODE_CONFIGURATION_FLAGS *cfg_flags)
{
	struct {
		UINT NodeIndex;
		UINT ProfileCount;
	} pc;
	struct {
		UINT NodeIndex;
		UINT ProfileCount;
		GUID *pProfiles;
	} ps;
	D3D12_FEATURE_DATA_VIDEO_DECODE_SUPPORT sup;
	GUID *guids;
	UINT i;
	int found = 0;
	HRESULT hr;

	memset(&pc, 0, sizeof pc);
	hr = ID3D12VideoDevice_CheckFeatureSupport(meddx12_g.vdev, D3D12_FEATURE_VIDEO_DECODE_PROFILE_COUNT,
						   &pc, sizeof pc);
	if (FAILED(hr) || pc.ProfileCount == 0)
		return -1;
	guids = (GUID *)malloc((size_t)pc.ProfileCount * sizeof(GUID));
	if (!guids)
		return -1;
	memset(&ps, 0, sizeof ps);
	ps.ProfileCount = pc.ProfileCount;
	ps.pProfiles = guids;
	hr = ID3D12VideoDevice_CheckFeatureSupport(meddx12_g.vdev, D3D12_FEATURE_VIDEO_DECODE_PROFILES,
						   &ps, sizeof ps);
	if (SUCCEEDED(hr)) {
		for (i = 0; i < pc.ProfileCount; i++) {
			if (memcmp(&guids[i], profile, sizeof(GUID)) == 0) {
				found = 1;
				break;
			}
		}
	}
	free(guids);
	if (!found)
		return -1;

	memset(&sup, 0, sizeof sup);
	sup.Configuration.DecodeProfile = *profile;
	sup.Configuration.BitstreamEncryption = D3D12_BITSTREAM_ENCRYPTION_TYPE_NONE;
	sup.Configuration.InterlaceType = D3D12_VIDEO_FRAME_CODED_INTERLACE_TYPE_NONE;
	sup.Width = w;
	sup.Height = h;
	sup.DecodeFormat = DXGI_FORMAT_NV12;
	sup.FrameRate.Numerator = 30;
	sup.FrameRate.Denominator = 1;
	hr = ID3D12VideoDevice_CheckFeatureSupport(meddx12_g.vdev, D3D12_FEATURE_VIDEO_DECODE_SUPPORT,
						   &sup, sizeof sup);
	if (FAILED(hr) || !CTIL_N(meddx12_support_ok)((uint32_t)sup.SupportFlags, (uint32_t)sup.DecodeTier,
						      (uint32_t)sup.ConfigurationFlags))
		return -1;
	if (cfg_flags)
		*cfg_flags = sup.ConfigurationFlags;
	return 0;
}

/* ---- Per-stream state & codec dispatch table */

struct meddx12_stream;

struct meddx12_codec_entry {
	uint32_t codec;          /* CTIL_MEDIA_* (0 = reserved for future codec enum) */
	const char *name;
	const GUID *profile;
	int (*open)(struct meddx12_stream *s);
	int32_t (*decode)(uint32_t h, struct meddx12_stream *s, uint32_t n);
	int32_t (*flush)(uint32_t h, struct meddx12_stream *s);
	void (*close)(struct meddx12_stream *s);
};

struct meddx12_stream {
	const struct meddx12_codec_entry *ops;
	D3D12_VIDEO_DECODE_CONFIGURATION_FLAGS cfg_flags;

	/* H.264, H.265, AV1 & VP8 parser & DPB state */
	struct meddx12_h264_ctx h264;
	struct med_hevc_ctx hevc;
	struct med_av1_ctx av1;
	struct med_vp8_ctx vp8;
	struct med_vp9_ctx vp9;

	/* D3D12 Video decode objects */
	ID3D12VideoDecoder *decoder;
	ID3D12VideoDecoderHeap *heap;
	ID3D12CommandAllocator *vd_alloc;
	ID3D12VideoDecodeCommandList *vd_list;
	ID3D12Resource *bs_buf;
	uint8_t *bs_map;
	uint64_t bs_cap;

	/* GPU-resident NV12 DPB textures */
	ID3D12Resource *slot_tex[MEDDX12_H264_SLOTS];
	D3D12_RESOURCE_STATES slot_state[MEDDX12_H264_SLOTS];
	uint64_t slot_fence[MEDDX12_H264_SLOTS];
	uint32_t tex_w, tex_h;
	int out_slot;           /* currently exposed GPU-resident output slot, or -1 */
	uint32_t out_crop_x, out_crop_y;

	/* On-demand CPU readback resources (allocated lazily only when CPU planes are requested) */
	ID3D12CommandAllocator *cp_alloc;
	ID3D12GraphicsCommandList *cp_list;
	ID3D12Resource *rb_buf;
	uint8_t *rb_map;
	uint64_t rb_cap;
	D3D12_PLACED_SUBRESOURCE_FOOTPRINT rb_fp[2];
	int rb_valid;

	/* Staging input buffer */
	uint8_t *in;
	uint32_t in_cap;
	uint8_t nvdec_order;    /* align == 1: emit each picture immediately in decode order */
};

static struct meddx12_stream meddx12_st[CTIL_MEDIA_MAX];

static void meddx12_free_surfaces(struct meddx12_stream *s)
{
	int i;
	if (meddx12_g.fence && meddx12_g.fence_val)
		(void)meddx12_wait_fence(meddx12_g.fence_val);
	for (i = 0; i < MEDDX12_H264_SLOTS; i++) {
		if (s->slot_tex[i]) {
			ID3D12Resource_Release(s->slot_tex[i]);
			s->slot_tex[i] = NULL;
		}
		s->slot_state[i] = D3D12_RESOURCE_STATE_COMMON;
		s->slot_fence[i] = 0;
	}
	if (s->heap) {
		ID3D12VideoDecoderHeap_Release(s->heap);
		s->heap = NULL;
	}
	if (s->decoder) {
		ID3D12VideoDecoder_Release(s->decoder);
		s->decoder = NULL;
	}
	if (s->rb_buf) {
		ID3D12Resource_Unmap(s->rb_buf, 0, NULL);
		ID3D12Resource_Release(s->rb_buf);
		s->rb_buf = NULL;
		s->rb_map = NULL;
		s->rb_cap = 0;
	}
	s->tex_w = s->tex_h = 0;
	s->out_slot = -1;
	s->rb_valid = 0;
}

static int meddx12_ensure_bitstream_buf(struct meddx12_stream *s, uint64_t need)
{
	D3D12_HEAP_PROPERTIES hp;
	D3D12_RESOURCE_DESC rd;
	D3D12_RANGE rr = {0, 0};
	uint64_t cap;
	HRESULT hr;
	if (s->bs_buf && s->bs_cap >= need)
		return 0;
	if (meddx12_g.fence && meddx12_g.fence_val) {
		if (meddx12_wait_fence(meddx12_g.fence_val) < 0)
			return -1;
	}
	if (s->bs_buf) {
		ID3D12Resource_Unmap(s->bs_buf, 0, NULL);
		ID3D12Resource_Release(s->bs_buf);
		s->bs_buf = NULL;
		s->bs_map = NULL;
		s->bs_cap = 0;
	}
	cap = (need + 65535ull) & ~65535ull;
	if (cap < 262144ull)
		cap = 262144ull;
	memset(&hp, 0, sizeof hp);
	hp.Type = D3D12_HEAP_TYPE_UPLOAD;
	memset(&rd, 0, sizeof rd);
	rd.Dimension = D3D12_RESOURCE_DIMENSION_BUFFER;
	rd.Width = cap;
	rd.Height = 1;
	rd.DepthOrArraySize = 1;
	rd.MipLevels = 1;
	rd.Format = DXGI_FORMAT_UNKNOWN;
	rd.SampleDesc.Count = 1;
	rd.Layout = D3D12_TEXTURE_LAYOUT_ROW_MAJOR;
	hr = ID3D12Device_CreateCommittedResource(meddx12_g.dev, &hp, D3D12_HEAP_FLAG_NONE, &rd,
						  D3D12_RESOURCE_STATE_GENERIC_READ, NULL,
						  &meddx12_IID_ID3D12Resource, (void **)&s->bs_buf);
	if (FAILED(hr))
		return -1;
	hr = ID3D12Resource_Map(s->bs_buf, 0, &rr, (void **)&s->bs_map);
	if (FAILED(hr)) {
		ID3D12Resource_Release(s->bs_buf);
		s->bs_buf = NULL;
		return -1;
	}
	s->bs_cap = cap;
	return 0;
}

static int meddx12_ensure_surfaces(struct meddx12_stream *s, const GUID *profile, uint32_t coded_w, uint32_t coded_h,
				   uint32_t max_dpb)
{
	D3D12_VIDEO_DECODE_CONFIGURATION_FLAGS cfg_flags = D3D12_VIDEO_DECODE_CONFIGURATION_FLAG_NONE;
	uint32_t tw = coded_w;
	uint32_t th;
	D3D12_VIDEO_DECODER_DESC dd;
	D3D12_VIDEO_DECODER_HEAP_DESC hd;
	D3D12_HEAP_PROPERTIES hp;
	D3D12_RESOURCE_DESC rd;
	HRESULT hr;
	uint32_t i;

	if (meddx12_check_profile(profile, coded_w, coded_h, &cfg_flags) < 0) {
		fprintf(stderr, "meddx12: check_profile(%ux%u) failed\n", coded_w, coded_h);
		return -1;
	}
	s->cfg_flags = cfg_flags;
	th = (cfg_flags & D3D12_VIDEO_DECODE_CONFIGURATION_FLAG_HEIGHT_ALIGNMENT_MULTIPLE_32_REQUIRED)
		? ((coded_h + 31u) & ~31u) : coded_h;

	if (s->decoder && s->tex_w >= tw && s->tex_h >= th)
		return 0;
	if (meddx12_g.fence && meddx12_g.fence_val && meddx12_wait_fence(meddx12_g.fence_val) < 0)
		return -1;
	meddx12_free_surfaces(s);

	memset(&dd, 0, sizeof dd);
	dd.Configuration.DecodeProfile = *profile;
	dd.Configuration.BitstreamEncryption = D3D12_BITSTREAM_ENCRYPTION_TYPE_NONE;
	dd.Configuration.InterlaceType = D3D12_VIDEO_FRAME_CODED_INTERLACE_TYPE_NONE;
	hr = ID3D12VideoDevice_CreateVideoDecoder(meddx12_g.vdev, &dd, &meddx12_IID_ID3D12VideoDecoder,
						  (void **)&s->decoder);
	if (FAILED(hr)) {
		fprintf(stderr, "meddx12: CreateVideoDecoder hr=0x%08lx\n", (unsigned long)hr);
		return -1;
	}

	memset(&hd, 0, sizeof hd);
	hd.Configuration = dd.Configuration;
	hd.DecodeWidth = tw;
	hd.DecodeHeight = th;
	hd.Format = DXGI_FORMAT_NV12;
	hd.FrameRate.Numerator = 30;
	hd.FrameRate.Denominator = 1;
	hd.MaxDecodePictureBufferCount = max_dpb;
	hr = ID3D12VideoDevice_CreateVideoDecoderHeap(meddx12_g.vdev, &hd, &meddx12_IID_ID3D12VideoDecoderHeap,
						      (void **)&s->heap);
	if (FAILED(hr)) {
		fprintf(stderr, "meddx12: CreateVideoDecoderHeap(%ux%u, dpb=%u) hr=0x%08lx\n",
			tw, th, max_dpb, (unsigned long)hr);
		meddx12_free_surfaces(s);
		return -1;
	}

	memset(&hp, 0, sizeof hp);
	hp.Type = D3D12_HEAP_TYPE_DEFAULT;
	memset(&rd, 0, sizeof rd);
	rd.Dimension = D3D12_RESOURCE_DIMENSION_TEXTURE2D;
	rd.Width = tw;
	rd.Height = th;
	rd.DepthOrArraySize = 1;
	rd.MipLevels = 1;
	rd.Format = DXGI_FORMAT_NV12;
	rd.SampleDesc.Count = 1;
	rd.Flags = D3D12_RESOURCE_FLAG_NONE;

	for (i = 0; i < max_dpb; i++) {
		hr = ID3D12Device_CreateCommittedResource(meddx12_g.dev, &hp, D3D12_HEAP_FLAG_NONE, &rd,
							  D3D12_RESOURCE_STATE_COMMON, NULL,
							  &meddx12_IID_ID3D12Resource, (void **)&s->slot_tex[i]);
		if (FAILED(hr)) {
			meddx12_free_surfaces(s);
			return -1;
		}
		s->slot_state[i] = D3D12_RESOURCE_STATE_COMMON;
		s->slot_fence[i] = 0;
	}
	s->tex_w = tw;
	s->tex_h = th;
	return 0;
}

static void meddx12_publish_gpu_slot(uint32_t h, struct meddx12_stream *s, int sl_idx)
{
	struct ctil_media_state *ms = &CTIL_N(media);
	struct meddx12_h264_slot *sl = &s->h264.slot[sl_idx];
	uint8_t mat = CTIL_MEDIA_MATRIX_UNKNOWN;
	if (sl->color_matrix == 1)
		mat = CTIL_MEDIA_MATRIX_BT709;
	else if (sl->color_matrix == 5 || sl->color_matrix == 6)
		mat = CTIL_MEDIA_MATRIX_BT601;
	else if (sl->color_matrix == 9)
		mat = CTIL_MEDIA_MATRIX_BT2020;

	s->out_slot = sl_idx;
	s->out_crop_x = sl->crop_x;
	s->out_crop_y = sl->crop_y;
	s->h264.pinned_slot = sl_idx;
	s->rb_valid = 0;
	sl->out = 0;

	{
		int p;
		ms->layout[h] = CTIL_ML_NV12;
		ms->width[h] = sl->width;
		ms->height[h] = sl->height;
		ms->components[h] = 3;
		ms->color[h] = 2; /* MEDIA-COLOR-YCBCR */
		ms->siting[h] = !sl->chroma_loc_present ? CTIL_MEDIA_SITING_LEFT
			      : sl->chroma_loc_top == 0 ? CTIL_MEDIA_SITING_LEFT
			      : sl->chroma_loc_top == 1 ? CTIL_MEDIA_SITING_CENTER
			      : sl->chroma_loc_top == 2 ? CTIL_MEDIA_SITING_TOPLEFT : CTIL_MEDIA_SITING_UNKNOWN;
		ms->range[h] = sl->color_range == 2 ? CTIL_MEDIA_RANGE_FULL : CTIL_MEDIA_RANGE_LIMITED;
		ms->matrix[h] = mat;
		ms->pts[h] = sl->pts;

		/* Zero-copy GPU-resident NV12 handoff: CPU planes stay NULL until explicitly requested. */
		ms->gpu_tex[h] = s->slot_tex[sl_idx];
		ms->gpu_subres[h] = 0;
		ms->gpu_fence_val[h] = s->slot_fence[sl_idx];
		for (p = 0; p < CTIL_MEDIA_PLANES; p++) {
			ms->plane[p][h] = NULL;
			ms->pitch[p][h] = 0;
			ms->out_ea[p][h] = 0;
		}
	}
}

/* On-demand CPU staging readback of stream H's currently published GPU-resident NV12 texture.
 * Never called on the GPU-native VIC path; invoked lazily by host_media_image / CPU readback callers. */
int32_t CTIL_N(meddx12_readback)(uint32_t h)
{
	struct ctil_media_state *ms = &CTIL_N(media);
	struct meddx12_stream *s;
	D3D12_RESOURCE_DESC td;
	D3D12_TEXTURE_COPY_LOCATION dst_loc, src_loc;
	ID3D12CommandList *cl;
	UINT64 total = 0;
	HRESULT hr;

	if (h >= CTIL_MEDIA_MAX)
		return CTIL_MEDIA_INVALID;
	s = &meddx12_st[h];
	if (s->out_slot < 0 || !s->slot_tex[s->out_slot])
		return CTIL_MEDIA_INVALID;
	if (s->rb_valid)
		return 0;

	if (!s->cp_alloc || !s->cp_list) {
		if (!s->cp_alloc) {
			hr = ID3D12Device_CreateCommandAllocator(meddx12_g.dev, D3D12_COMMAND_LIST_TYPE_COPY,
								 &meddx12_IID_ID3D12CommandAllocator, (void **)&s->cp_alloc);
			if (FAILED(hr))
				return CTIL_MEDIA_INVALID;
		}
		hr = ID3D12Device_CreateCommandList(meddx12_g.dev, 0, D3D12_COMMAND_LIST_TYPE_COPY, s->cp_alloc, NULL,
						    &meddx12_IID_ID3D12GraphicsCommandList, (void **)&s->cp_list);
		if (FAILED(hr)) {
			ID3D12CommandAllocator_Release(s->cp_alloc);
			s->cp_alloc = NULL;
			return CTIL_MEDIA_INVALID;
		}
		hr = ID3D12GraphicsCommandList_Close(s->cp_list);
		if (FAILED(hr)) {
			ID3D12GraphicsCommandList_Release(s->cp_list);
			s->cp_list = NULL;
			ID3D12CommandAllocator_Release(s->cp_alloc);
			s->cp_alloc = NULL;
			return CTIL_MEDIA_INVALID;
		}
	}

	memset(&td, 0, sizeof td);
	td.Dimension = D3D12_RESOURCE_DIMENSION_TEXTURE2D;
	td.Width = s->tex_w;
	td.Height = s->tex_h;
	td.DepthOrArraySize = 1;
	td.MipLevels = 1;
	td.Format = DXGI_FORMAT_NV12;
	td.SampleDesc.Count = 1;
	ID3D12Device_GetCopyableFootprints(meddx12_g.dev, &td, 0, 2, 0, s->rb_fp, NULL, NULL, &total);

	if (!s->rb_buf || s->rb_cap < total) {
		D3D12_HEAP_PROPERTIES hp;
		D3D12_RESOURCE_DESC rd;
		if (s->rb_buf) {
			ID3D12Resource_Unmap(s->rb_buf, 0, NULL);
			ID3D12Resource_Release(s->rb_buf);
			s->rb_buf = NULL;
			s->rb_map = NULL;
			s->rb_cap = 0;
		}
		memset(&hp, 0, sizeof hp);
		hp.Type = D3D12_HEAP_TYPE_READBACK;
		memset(&rd, 0, sizeof rd);
		rd.Dimension = D3D12_RESOURCE_DIMENSION_BUFFER;
		rd.Width = total;
		rd.Height = 1;
		rd.DepthOrArraySize = 1;
		rd.MipLevels = 1;
		rd.Format = DXGI_FORMAT_UNKNOWN;
		rd.SampleDesc.Count = 1;
		rd.Layout = D3D12_TEXTURE_LAYOUT_ROW_MAJOR;
		hr = ID3D12Device_CreateCommittedResource(meddx12_g.dev, &hp, D3D12_HEAP_FLAG_NONE, &rd,
							  D3D12_RESOURCE_STATE_COPY_DEST, NULL,
							  &meddx12_IID_ID3D12Resource, (void **)&s->rb_buf);
		if (FAILED(hr))
			return CTIL_MEDIA_INVALID;
		hr = ID3D12Resource_Map(s->rb_buf, 0, NULL, (void **)&s->rb_map);
		if (FAILED(hr)) {
			ID3D12Resource_Release(s->rb_buf);
			s->rb_buf = NULL;
			return CTIL_MEDIA_INVALID;
		}
		s->rb_cap = total;
	}

	/* Ensure GPU decode of out_slot is complete before COPY queue reads it. */
	if (s->slot_fence[s->out_slot] && meddx12_wait_fence(s->slot_fence[s->out_slot]) < 0)
		return CTIL_MEDIA_INVALID;

	hr = ID3D12CommandAllocator_Reset(s->cp_alloc);
	if (FAILED(hr))
		return CTIL_MEDIA_INVALID;
	hr = ID3D12GraphicsCommandList_Reset(s->cp_list, s->cp_alloc, NULL);
	if (FAILED(hr))
		return CTIL_MEDIA_INVALID;

	/* Plane 0 (Y) */
	memset(&dst_loc, 0, sizeof dst_loc);
	dst_loc.pResource = s->rb_buf;
	dst_loc.Type = D3D12_TEXTURE_COPY_TYPE_PLACED_FOOTPRINT;
	dst_loc.PlacedFootprint = s->rb_fp[0];
	memset(&src_loc, 0, sizeof src_loc);
	src_loc.pResource = s->slot_tex[s->out_slot];
	src_loc.Type = D3D12_TEXTURE_COPY_TYPE_SUBRESOURCE_INDEX;
	src_loc.SubresourceIndex = 0;
	ID3D12GraphicsCommandList_CopyTextureRegion(s->cp_list, &dst_loc, 0, 0, 0, &src_loc, NULL);

	/* Plane 1 (UV) */
	dst_loc.PlacedFootprint = s->rb_fp[1];
	src_loc.SubresourceIndex = 1;
	ID3D12GraphicsCommandList_CopyTextureRegion(s->cp_list, &dst_loc, 0, 0, 0, &src_loc, NULL);

	hr = ID3D12GraphicsCommandList_Close(s->cp_list);
	if (FAILED(hr))
		return CTIL_MEDIA_INVALID;
	cl = (ID3D12CommandList *)s->cp_list;
	ID3D12CommandQueue_ExecuteCommandLists(meddx12_g.cp_queue, 1, &cl);
	{
		uint64_t next_val = meddx12_g.cp_fence_val + 1;
		hr = ID3D12CommandQueue_Signal(meddx12_g.cp_queue, meddx12_g.cp_fence, next_val);
		if (FAILED(hr))
			return CTIL_MEDIA_INVALID;
		meddx12_g.cp_fence_val = next_val;
	}
	if (meddx12_wait_fence_obj(meddx12_g.cp_fence, meddx12_g.cp_fence_ev, meddx12_g.cp_fence_val) < 0)
		return CTIL_MEDIA_INVALID;

	ms->plane[0][h] = s->rb_map + s->rb_fp[0].Offset +
			  (size_t)s->out_crop_y * s->rb_fp[0].Footprint.RowPitch + s->out_crop_x;
	ms->pitch[0][h] = (int32_t)s->rb_fp[0].Footprint.RowPitch;
	ms->plane[1][h] = s->rb_map + s->rb_fp[1].Offset +
			  (size_t)(s->out_crop_y / 2u) * s->rb_fp[1].Footprint.RowPitch + (s->out_crop_x & ~1u);
	ms->pitch[1][h] = (int32_t)s->rb_fp[1].Footprint.RowPitch;
	s->rb_valid = 1;
	ctil_media_count(h, CTIL_MEDIA_COPY_READBACK, total);
	return 0;
}

/* ---- H.264 D3D12Video codec ops (Slice 1) */

static int meddx12_h264_open(struct meddx12_stream *s)
{
	HRESULT hr;
	if (meddx12_check_profile(&meddx12_PROFILE_H264, 1280, 720, &s->cfg_flags) < 0)
		return CTIL_MEDIA_UNBUILT;
	meddx12_h264_init(&s->h264);
	s->out_slot = -1;
	hr = ID3D12Device_CreateCommandAllocator(meddx12_g.dev, D3D12_COMMAND_LIST_TYPE_VIDEO_DECODE,
						 &meddx12_IID_ID3D12CommandAllocator, (void **)&s->vd_alloc);
	if (FAILED(hr))
		return CTIL_MEDIA_UNBUILT;
	hr = ID3D12Device_CreateCommandList(meddx12_g.dev, 0, D3D12_COMMAND_LIST_TYPE_VIDEO_DECODE, s->vd_alloc, NULL,
					    &meddx12_IID_ID3D12VideoDecodeCommandList, (void **)&s->vd_list);
	if (FAILED(hr))
		return CTIL_MEDIA_UNBUILT;
	hr = ID3D12VideoDecodeCommandList_Close(s->vd_list);
	if (FAILED(hr))
		return CTIL_MEDIA_UNBUILT;
	return 0;
}

static int meddx12_h264_submit(struct meddx12_stream *s, const uint8_t *au_data)
{
	struct meddx12_h264_pic_work *w = &s->h264.work;
	uint64_t bs_size = ((uint64_t)w->bitstream_bytes + 255ull) & ~255ull;
	D3D12_RESOURCE_BARRIER bars[MEDDX12_H264_SLOTS];
	UINT nbars = 0;
	ID3D12Resource *ref_tex[MEDDX12_H264_SLOTS];
	UINT ref_sub[MEDDX12_H264_SLOTS];
	ID3D12VideoDecoderHeap *ref_heaps[MEDDX12_H264_SLOTS];
	uint8_t ref_used[MEDDX12_H264_SLOTS];
	UINT max_ref = 0;
	int i, any_ref = 0;
	D3D12_VIDEO_DECODE_INPUT_STREAM_ARGUMENTS in_args;
	D3D12_VIDEO_DECODE_OUTPUT_STREAM_ARGUMENTS out_args;
	ID3D12CommandList *cl;
	HRESULT hr;

	if (meddx12_ensure_surfaces(s, &meddx12_PROFILE_H264, w->width_mbs * 16u, w->height_mbs * 16u,
				    MEDDX12_H264_SLOTS) < 0)
		return -1;
	if (meddx12_ensure_bitstream_buf(s, bs_size) < 0)
		return -1;

	/* Wait for previous decode using this upload buffer before overwriting it. */
	if (meddx12_g.fence_val && meddx12_wait_fence(meddx12_g.fence_val) < 0)
		return -1;

	/* Pack Annex-B slices (each prefixed by 3-byte 00 00 01 start code) into upload buffer. */
	{
		uint32_t pos = 0, si;
		for (si = 0; si < w->nslices; si++) {
			s->bs_map[pos++] = 0x00;
			s->bs_map[pos++] = 0x00;
			s->bs_map[pos++] = 0x01;
			memcpy(s->bs_map + pos, au_data + w->slice_src_off[si], w->slice_src_len[si]);
			pos += w->slice_src_len[si];
		}
		if (bs_size > pos)
			memset(s->bs_map + pos, 0, (size_t)(bs_size - pos));
	}

	memset(ref_tex, 0, sizeof ref_tex);
	memset(ref_sub, 0, sizeof ref_sub);
	memset(ref_heaps, 0, sizeof ref_heaps);
	memset(ref_used, 0, sizeof ref_used);

	for (i = 0; i < 16; i++) {
		int rs = w->ref_slots[i];
		if (rs >= 0 && rs < MEDDX12_H264_SLOTS) {
			ref_tex[rs] = s->slot_tex[rs];
			ref_sub[rs] = 0;
			ref_heaps[rs] = s->heap;
			ref_used[rs] = 1;
			any_ref = 1;
			if ((UINT)(rs + 1) > max_ref)
				max_ref = (UINT)(rs + 1);
		}
	}

	hr = ID3D12CommandAllocator_Reset(s->vd_alloc);
	if (FAILED(hr))
		return -1;
	hr = ID3D12VideoDecodeCommandList_Reset(s->vd_list, s->vd_alloc);
	if (FAILED(hr))
		return -1;

	/* Transition current output slot -> VIDEO_DECODE_WRITE, referenced slots -> VIDEO_DECODE_READ. */
	if (s->slot_state[w->cur_slot] != D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE) {
		memset(&bars[nbars], 0, sizeof bars[nbars]);
		bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
		bars[nbars].Transition.pResource = s->slot_tex[w->cur_slot];
		bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
		bars[nbars].Transition.StateBefore = s->slot_state[w->cur_slot];
		bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE;
		s->slot_state[w->cur_slot] = D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE;
		nbars++;
	}
	for (i = 0; i < MEDDX12_H264_SLOTS; i++) {
		if (ref_used[i] && i != w->cur_slot && s->slot_state[i] != D3D12_RESOURCE_STATE_VIDEO_DECODE_READ) {
			memset(&bars[nbars], 0, sizeof bars[nbars]);
			bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
			bars[nbars].Transition.pResource = s->slot_tex[i];
			bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
			bars[nbars].Transition.StateBefore = s->slot_state[i];
			bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_VIDEO_DECODE_READ;
			s->slot_state[i] = D3D12_RESOURCE_STATE_VIDEO_DECODE_READ;
			nbars++;
		}
	}
	if (nbars)
		ID3D12VideoDecodeCommandList_ResourceBarrier(s->vd_list, nbars, bars);

	memset(&in_args, 0, sizeof in_args);
	in_args.NumFrameArguments = 3;
	in_args.FrameArguments[0].Type = D3D12_VIDEO_DECODE_ARGUMENT_TYPE_PICTURE_PARAMETERS;
	in_args.FrameArguments[0].Size = sizeof(w->pp);
	in_args.FrameArguments[0].pData = &w->pp;
	in_args.FrameArguments[1].Type = D3D12_VIDEO_DECODE_ARGUMENT_TYPE_INVERSE_QUANTIZATION_MATRIX;
	in_args.FrameArguments[1].Size = sizeof(w->qm);
	in_args.FrameArguments[1].pData = &w->qm;
	in_args.FrameArguments[2].Type = D3D12_VIDEO_DECODE_ARGUMENT_TYPE_SLICE_CONTROL;
	in_args.FrameArguments[2].Size = w->nslices * (UINT)sizeof(w->slices[0]);
	in_args.FrameArguments[2].pData = w->slices;

	if (any_ref) {
		in_args.ReferenceFrames.NumTexture2Ds = max_ref;
		in_args.ReferenceFrames.ppTexture2Ds = ref_tex;
		in_args.ReferenceFrames.pSubresources = ref_sub;
		in_args.ReferenceFrames.ppHeaps = ref_heaps;
	}
	in_args.CompressedBitstream.pBuffer = s->bs_buf;
	in_args.CompressedBitstream.Offset = 0;
	in_args.CompressedBitstream.Size = bs_size;
	in_args.pHeap = s->heap;

	memset(&out_args, 0, sizeof out_args);
	out_args.pOutputTexture2D = s->slot_tex[w->cur_slot];
	out_args.OutputSubresource = 0;
	out_args.ConversionArguments.Enable = FALSE;

	ID3D12VideoDecodeCommandList_DecodeFrame(s->vd_list, s->decoder, &out_args, &in_args);

	/* Transition touched surfaces back to COMMON for zero-copy cross-queue VIC/COPY access. */
	nbars = 0;
	memset(&bars[nbars], 0, sizeof bars[nbars]);
	bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
	bars[nbars].Transition.pResource = s->slot_tex[w->cur_slot];
	bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
	bars[nbars].Transition.StateBefore = D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE;
	bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_COMMON;
	s->slot_state[w->cur_slot] = D3D12_RESOURCE_STATE_COMMON;
	nbars++;
	for (i = 0; i < MEDDX12_H264_SLOTS; i++) {
		if (ref_used[i] && i != w->cur_slot) {
			memset(&bars[nbars], 0, sizeof bars[nbars]);
			bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
			bars[nbars].Transition.pResource = s->slot_tex[i];
			bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
			bars[nbars].Transition.StateBefore = D3D12_RESOURCE_STATE_VIDEO_DECODE_READ;
			bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_COMMON;
			s->slot_state[i] = D3D12_RESOURCE_STATE_COMMON;
			nbars++;
		}
	}
	ID3D12VideoDecodeCommandList_ResourceBarrier(s->vd_list, nbars, bars);

	hr = ID3D12VideoDecodeCommandList_Close(s->vd_list);
	if (FAILED(hr))
		return -1;
	cl = (ID3D12CommandList *)s->vd_list;
	ID3D12CommandQueue_ExecuteCommandLists(meddx12_g.vd_queue, 1, &cl);
	{
		uint64_t next_val = meddx12_g.fence_val + 1;
		hr = ID3D12CommandQueue_Signal(meddx12_g.vd_queue, meddx12_g.fence, next_val);
		if (FAILED(hr))
			return -1;
		meddx12_g.fence_val = next_val;
	}
	s->slot_fence[w->cur_slot] = meddx12_g.fence_val;
	return 0;
}

static int32_t meddx12_h264_decode(uint32_t h, struct meddx12_stream *s, uint32_t n)
{
	int pr, out_i;
	pr = meddx12_h264_parse_au(&s->h264, s->in, n);
	if (pr < 0)
		return CTIL_MEDIA_INVALID;
	if (pr > 0) {
		if (meddx12_h264_submit(s, s->in) < 0)
			return CTIL_MEDIA_INVALID;
		if (s->nvdec_order && s->h264.work.cur_slot >= 0) {
			meddx12_publish_gpu_slot(h, s, s->h264.work.cur_slot);
			return 1;
		}
	}
	out_i = meddx12_h264_next_out(&s->h264, 0);
	if (out_i >= 0) {
		meddx12_publish_gpu_slot(h, s, out_i);
		return 1;
	}
	return 0;
}

static int32_t meddx12_h264_flush(uint32_t h, struct meddx12_stream *s)
{
	int out_i = meddx12_h264_next_out(&s->h264, 1);
	if (out_i >= 0) {
		meddx12_publish_gpu_slot(h, s, out_i);
		return 1;
	}
	/* Reset DPB state so the stream can take a new sequence after drain. */
	meddx12_h264_init(&s->h264);
	s->out_slot = -1;
	s->rb_valid = 0;
	return 0;
}

static void meddx12_h264_close(struct meddx12_stream *s)
{
	meddx12_free_surfaces(s);
	if (s->bs_buf) {
		ID3D12Resource_Unmap(s->bs_buf, 0, NULL);
		ID3D12Resource_Release(s->bs_buf);
		s->bs_buf = NULL;
		s->bs_map = NULL;
		s->bs_cap = 0;
	}
	if (s->vd_list) {
		ID3D12VideoDecodeCommandList_Release(s->vd_list);
		s->vd_list = NULL;
	}
	if (s->vd_alloc) {
		ID3D12CommandAllocator_Release(s->vd_alloc);
		s->vd_alloc = NULL;
	}
	if (s->cp_list) {
		ID3D12GraphicsCommandList_Release(s->cp_list);
		s->cp_list = NULL;
	}
	if (s->cp_alloc) {
		ID3D12CommandAllocator_Release(s->cp_alloc);
		s->cp_alloc = NULL;
	}
}

/* ---- H.265 (HEVC Main) D3D12Video codec ops (Slice 2) */

static void meddx12_hevc_publish_gpu_slot(uint32_t h, struct meddx12_stream *s, int sl_idx)
{
	struct ctil_media_state *ms = &CTIL_N(media);
	struct med_hevc_slot *sl = &s->hevc.slots[sl_idx];
	uint8_t mat = sl->matrix == 2 ? CTIL_MEDIA_MATRIX_BT709
		    : sl->matrix == 1 ? CTIL_MEDIA_MATRIX_BT601
		    : sl->matrix == 3 ? CTIL_MEDIA_MATRIX_BT2020 : CTIL_MEDIA_MATRIX_UNKNOWN;
	int p;

	s->out_slot = sl_idx;
	s->out_crop_x = sl->crop_x;
	s->out_crop_y = sl->crop_y;
	s->hevc.pinned_slot = sl_idx;
	s->rb_valid = 0;

	ms->layout[h] = CTIL_ML_NV12;
	ms->width[h] = sl->width;
	ms->height[h] = sl->height;
	ms->components[h] = 3;
	ms->color[h] = 2; /* MEDIA-COLOR-YCBCR */
	ms->siting[h] = CTIL_MEDIA_SITING_LEFT;
	ms->range[h] = sl->range == 2 ? CTIL_MEDIA_RANGE_FULL : CTIL_MEDIA_RANGE_LIMITED;
	ms->matrix[h] = mat;
	ms->pts[h] = sl->pts;

	ms->gpu_tex[h] = s->slot_tex[sl_idx];
	ms->gpu_subres[h] = 0;
	ms->gpu_fence_val[h] = s->slot_fence[sl_idx];
	for (p = 0; p < CTIL_MEDIA_PLANES; p++) {
		ms->plane[p][h] = NULL;
		ms->pitch[p][h] = 0;
		ms->out_ea[p][h] = 0;
	}
}

static int meddx12_hevc_open(struct meddx12_stream *s)
{
	HRESULT hr;
	if (meddx12_check_profile(&meddx12_PROFILE_HEVC_MAIN, 1280, 720, &s->cfg_flags) < 0)
		return CTIL_MEDIA_UNBUILT;
	med_hevc_init(&s->hevc);
	s->out_slot = -1;
	hr = ID3D12Device_CreateCommandAllocator(meddx12_g.dev, D3D12_COMMAND_LIST_TYPE_VIDEO_DECODE,
						 &meddx12_IID_ID3D12CommandAllocator, (void **)&s->vd_alloc);
	if (FAILED(hr))
		return CTIL_MEDIA_UNBUILT;
	hr = ID3D12Device_CreateCommandList(meddx12_g.dev, 0, D3D12_COMMAND_LIST_TYPE_VIDEO_DECODE, s->vd_alloc, NULL,
					    &meddx12_IID_ID3D12VideoDecodeCommandList, (void **)&s->vd_list);
	if (FAILED(hr))
		return CTIL_MEDIA_UNBUILT;
	hr = ID3D12VideoDecodeCommandList_Close(s->vd_list);
	if (FAILED(hr))
		return CTIL_MEDIA_UNBUILT;
	return 0;
}

static int meddx12_hevc_submit(struct meddx12_stream *s, const uint8_t *au_data)
{
	struct med_hevc_pic_work *w = &s->hevc.work;
	uint64_t bs_size = ((uint64_t)w->bitstream_bytes + 255ull) & ~255ull;
	D3D12_RESOURCE_BARRIER bars[MEDDX12_H264_SLOTS];
	UINT nbars = 0;
	ID3D12Resource *ref_tex[MEDDX12_H264_SLOTS];
	UINT ref_sub[MEDDX12_H264_SLOTS];
	ID3D12VideoDecoderHeap *ref_heaps[MEDDX12_H264_SLOTS];
	uint8_t ref_used[MEDDX12_H264_SLOTS];
	UINT max_ref = 0;
	int i, any_ref = 0;
	D3D12_VIDEO_DECODE_INPUT_STREAM_ARGUMENTS in_args;
	D3D12_VIDEO_DECODE_OUTPUT_STREAM_ARGUMENTS out_args;
	ID3D12CommandList *cl;
	HRESULT hr;

	{
		uint32_t th = (s->cfg_flags &
			       D3D12_VIDEO_DECODE_CONFIGURATION_FLAG_HEIGHT_ALIGNMENT_MULTIPLE_32_REQUIRED)
				      ? ((w->coded_h + 31u) & ~31u)
				      : w->coded_h;
		if ((!s->decoder || s->tex_w != w->coded_w || s->tex_h != th) &&
		    meddx12_check_profile(&meddx12_PROFILE_HEVC_MAIN, w->coded_w, w->coded_h, NULL) < 0)
			return CTIL_MEDIA_UNBUILT;
	}
	if (meddx12_ensure_surfaces(s, &meddx12_PROFILE_HEVC_MAIN, w->coded_w, w->coded_h, MEDDX12_H264_SLOTS) < 0)
		return -1;
	if (meddx12_ensure_bitstream_buf(s, bs_size) < 0)
		return -1;
	if (meddx12_g.fence_val && meddx12_wait_fence(meddx12_g.fence_val) < 0)
		return -1;

	/* Pack Annex-B slices (each prefixed by 3-byte 00 00 01 start code) into upload buffer. */
	{
		uint32_t pos = 0, si;
		for (si = 0; si < w->nslices; si++) {
			s->bs_map[pos++] = 0x00;
			s->bs_map[pos++] = 0x00;
			s->bs_map[pos++] = 0x01;
			memcpy(s->bs_map + pos, au_data + w->slice_src_off[si], w->slice_src_len[si]);
			pos += w->slice_src_len[si];
		}
		if (bs_size > pos)
			memset(s->bs_map + pos, 0, (size_t)(bs_size - pos));
	}

	memset(ref_tex, 0, sizeof ref_tex);
	memset(ref_sub, 0, sizeof ref_sub);
	memset(ref_heaps, 0, sizeof ref_heaps);
	memset(ref_used, 0, sizeof ref_used);

	for (i = 0; i < 15; i++) {
		int rs = w->ref_slots[i];
		if (rs >= 0 && rs < MEDDX12_H264_SLOTS) {
			ref_tex[rs] = s->slot_tex[rs];
			ref_sub[rs] = 0;
			ref_heaps[rs] = s->heap;
			ref_used[rs] = 1;
			any_ref = 1;
			if ((UINT)(rs + 1) > max_ref)
				max_ref = (UINT)(rs + 1);
		}
	}

	hr = ID3D12CommandAllocator_Reset(s->vd_alloc);
	if (FAILED(hr))
		return -1;
	hr = ID3D12VideoDecodeCommandList_Reset(s->vd_list, s->vd_alloc);
	if (FAILED(hr))
		return -1;

	if (s->slot_state[w->cur_slot] != D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE) {
		memset(&bars[nbars], 0, sizeof bars[nbars]);
		bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
		bars[nbars].Transition.pResource = s->slot_tex[w->cur_slot];
		bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
		bars[nbars].Transition.StateBefore = s->slot_state[w->cur_slot];
		bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE;
		s->slot_state[w->cur_slot] = D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE;
		nbars++;
	}
	for (i = 0; i < MEDDX12_H264_SLOTS; i++) {
		if (ref_used[i] && i != w->cur_slot && s->slot_state[i] != D3D12_RESOURCE_STATE_VIDEO_DECODE_READ) {
			memset(&bars[nbars], 0, sizeof bars[nbars]);
			bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
			bars[nbars].Transition.pResource = s->slot_tex[i];
			bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
			bars[nbars].Transition.StateBefore = s->slot_state[i];
			bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_VIDEO_DECODE_READ;
			s->slot_state[i] = D3D12_RESOURCE_STATE_VIDEO_DECODE_READ;
			nbars++;
		}
	}
	if (nbars)
		ID3D12VideoDecodeCommandList_ResourceBarrier(s->vd_list, nbars, bars);

	memset(&in_args, 0, sizeof in_args);
	in_args.FrameArguments[in_args.NumFrameArguments].Type = D3D12_VIDEO_DECODE_ARGUMENT_TYPE_PICTURE_PARAMETERS;
	in_args.FrameArguments[in_args.NumFrameArguments].Size = sizeof(w->pp);
	in_args.FrameArguments[in_args.NumFrameArguments].pData = &w->pp;
	in_args.NumFrameArguments++;
	if (w->has_qmatrix) {
		in_args.FrameArguments[in_args.NumFrameArguments].Type =
			D3D12_VIDEO_DECODE_ARGUMENT_TYPE_INVERSE_QUANTIZATION_MATRIX;
		in_args.FrameArguments[in_args.NumFrameArguments].Size = sizeof(w->qm);
		in_args.FrameArguments[in_args.NumFrameArguments].pData = &w->qm;
		in_args.NumFrameArguments++;
	}
	in_args.FrameArguments[in_args.NumFrameArguments].Type = D3D12_VIDEO_DECODE_ARGUMENT_TYPE_SLICE_CONTROL;
	in_args.FrameArguments[in_args.NumFrameArguments].Size = w->nslices * (UINT)sizeof(w->slices[0]);
	in_args.FrameArguments[in_args.NumFrameArguments].pData = w->slices;
	in_args.NumFrameArguments++;

	if (any_ref) {
		in_args.ReferenceFrames.NumTexture2Ds = max_ref;
		in_args.ReferenceFrames.ppTexture2Ds = ref_tex;
		in_args.ReferenceFrames.pSubresources = ref_sub;
		in_args.ReferenceFrames.ppHeaps = ref_heaps;
	}
	in_args.CompressedBitstream.pBuffer = s->bs_buf;
	in_args.CompressedBitstream.Offset = 0;
	in_args.CompressedBitstream.Size = bs_size;
	in_args.pHeap = s->heap;

	memset(&out_args, 0, sizeof out_args);
	out_args.pOutputTexture2D = s->slot_tex[w->cur_slot];
	out_args.OutputSubresource = 0;
	out_args.ConversionArguments.Enable = FALSE;

	ID3D12VideoDecodeCommandList_DecodeFrame(s->vd_list, s->decoder, &out_args, &in_args);

	nbars = 0;
	memset(&bars[nbars], 0, sizeof bars[nbars]);
	bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
	bars[nbars].Transition.pResource = s->slot_tex[w->cur_slot];
	bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
	bars[nbars].Transition.StateBefore = D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE;
	bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_COMMON;
	s->slot_state[w->cur_slot] = D3D12_RESOURCE_STATE_COMMON;
	nbars++;
	for (i = 0; i < MEDDX12_H264_SLOTS; i++) {
		if (ref_used[i] && i != w->cur_slot) {
			memset(&bars[nbars], 0, sizeof bars[nbars]);
			bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
			bars[nbars].Transition.pResource = s->slot_tex[i];
			bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
			bars[nbars].Transition.StateBefore = D3D12_RESOURCE_STATE_VIDEO_DECODE_READ;
			bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_COMMON;
			s->slot_state[i] = D3D12_RESOURCE_STATE_COMMON;
			nbars++;
		}
	}
	ID3D12VideoDecodeCommandList_ResourceBarrier(s->vd_list, nbars, bars);

	hr = ID3D12VideoDecodeCommandList_Close(s->vd_list);
	if (FAILED(hr))
		return -1;
	cl = (ID3D12CommandList *)s->vd_list;
	ID3D12CommandQueue_ExecuteCommandLists(meddx12_g.vd_queue, 1, &cl);
	{
		uint64_t next_val = meddx12_g.fence_val + 1;
		hr = ID3D12CommandQueue_Signal(meddx12_g.vd_queue, meddx12_g.fence, next_val);
		if (FAILED(hr))
			return -1;
		meddx12_g.fence_val = next_val;
	}
	s->slot_fence[w->cur_slot] = meddx12_g.fence_val;
	return 0;
}

static int32_t meddx12_hevc_decode(uint32_t h, struct meddx12_stream *s, uint32_t n)
{
	int pr, out_i;
	pr = med_hevc_parse_au(&s->hevc, s->in, n);
	if (pr == MED_HEVC_ERR_UNSUPPORTED)
		return CTIL_MEDIA_UNBUILT;
	if (pr < 0)
		return CTIL_MEDIA_INVALID;
	if (pr > 0) {
		int sr = meddx12_hevc_submit(s, s->in);
		if (sr == CTIL_MEDIA_UNBUILT)
			return CTIL_MEDIA_UNBUILT;
		if (sr < 0)
			return CTIL_MEDIA_INVALID;
	}
	out_i = med_hevc_next_out(&s->hevc, s->nvdec_order ? 1 : 0);
	if (out_i >= 0) {
		meddx12_hevc_publish_gpu_slot(h, s, out_i);
		return 1;
	}
	return 0;
}

static int32_t meddx12_hevc_flush(uint32_t h, struct meddx12_stream *s)
{
	int out_i = med_hevc_next_out(&s->hevc, 1);
	if (out_i >= 0) {
		meddx12_hevc_publish_gpu_slot(h, s, out_i);
		return 1;
	}
	med_hevc_init(&s->hevc);
	s->out_slot = -1;
	s->rb_valid = 0;
	return 0;
}

/* ---- AV1 D3D12Video codec ops (Profile 0, 8-bit 4:2:0) */

static void meddx12_av1_publish(uint32_t h, struct meddx12_stream *s, int sl_idx)
{
	struct ctil_media_state *ms = &CTIL_N(media);
	const struct med_av1_slot *sl = &s->av1.slot[sl_idx];
	uint8_t mat = CTIL_MEDIA_MATRIX_UNKNOWN;
	int p;
	if (sl->color_matrix == 1u)
		mat = CTIL_MEDIA_MATRIX_BT709;
	else if (sl->color_matrix == 5u || sl->color_matrix == 6u)
		mat = CTIL_MEDIA_MATRIX_BT601;
	else if (sl->color_matrix == 9u || sl->color_matrix == 10u)
		mat = CTIL_MEDIA_MATRIX_BT2020;

	s->out_slot = sl_idx;
	s->out_crop_x = 0;
	s->out_crop_y = 0;
	s->av1.pinned_slot = sl_idx;
	s->rb_valid = 0;

	ms->layout[h] = CTIL_ML_NV12;
	ms->width[h] = sl->width;
	ms->height[h] = sl->height;
	ms->components[h] = 3;
	ms->color[h] = 2; /* MEDIA-COLOR-YCBCR */
	ms->siting[h] = sl->chroma_pos == 1u ? CTIL_MEDIA_SITING_LEFT
		      : sl->chroma_pos == 2u ? CTIL_MEDIA_SITING_TOPLEFT : CTIL_MEDIA_SITING_LEFT;
	ms->range[h] = sl->color_range ? CTIL_MEDIA_RANGE_FULL : CTIL_MEDIA_RANGE_LIMITED;
	ms->matrix[h] = mat;
	ms->pts[h] = sl->pts;

	ms->gpu_tex[h] = s->slot_tex[sl_idx];
	ms->gpu_subres[h] = 0;
	ms->gpu_fence_val[h] = s->slot_fence[sl_idx];
	for (p = 0; p < CTIL_MEDIA_PLANES; p++) {
		ms->plane[p][h] = NULL;
		ms->pitch[p][h] = 0;
		ms->out_ea[p][h] = 0;
	}
}

static int meddx12_av1_open(struct meddx12_stream *s)
{
	HRESULT hr;
	if (meddx12_check_profile(&meddx12_PROFILE_AV1_PROFILE0, 1280, 720, &s->cfg_flags) < 0)
		return CTIL_MEDIA_UNBUILT;
	med_av1_init(&s->av1, MED_AV1_MAX_SLOTS);
	s->out_slot = -1;
	hr = ID3D12Device_CreateCommandAllocator(meddx12_g.dev, D3D12_COMMAND_LIST_TYPE_VIDEO_DECODE,
						 &meddx12_IID_ID3D12CommandAllocator, (void **)&s->vd_alloc);
	if (FAILED(hr))
		return CTIL_MEDIA_UNBUILT;
	hr = ID3D12Device_CreateCommandList(meddx12_g.dev, 0, D3D12_COMMAND_LIST_TYPE_VIDEO_DECODE, s->vd_alloc, NULL,
					    &meddx12_IID_ID3D12VideoDecodeCommandList, (void **)&s->vd_list);
	if (FAILED(hr))
		return CTIL_MEDIA_UNBUILT;
	hr = ID3D12VideoDecodeCommandList_Close(s->vd_list);
	if (FAILED(hr))
		return CTIL_MEDIA_UNBUILT;
	return 0;
}

static int meddx12_av1_submit(struct meddx12_stream *s, const uint8_t *tu_data)
{
	struct med_av1_work *w = &s->av1.work;
	uint64_t bs_size = ((uint64_t)w->bitstream_bytes + 255ull) & ~255ull;
	D3D12_RESOURCE_BARRIER bars[MED_AV1_MAX_SLOTS];
	UINT nbars = 0;
	ID3D12Resource *ref_tex[MED_AV1_MAX_SLOTS];
	UINT ref_sub[MED_AV1_MAX_SLOTS];
	ID3D12VideoDecoderHeap *ref_heaps[MED_AV1_MAX_SLOTS];
	uint8_t ref_used[MED_AV1_MAX_SLOTS];
	UINT max_ref = 0;
	uint32_t i, pos = 0;
	int any_ref = 0;
	D3D12_VIDEO_DECODE_INPUT_STREAM_ARGUMENTS in_args;
	D3D12_VIDEO_DECODE_OUTPUT_STREAM_ARGUMENTS out_args;
	ID3D12CommandList *cl;
	HRESULT hr;

	if (bs_size == 0)
		return -1;
	{
		uint32_t prev_w = s->tex_w, prev_h = s->tex_h;
		if (meddx12_ensure_surfaces(s, &meddx12_PROFILE_AV1_PROFILE0,
					    (w->coded_w + 1u) & ~1u, (w->coded_h + 1u) & ~1u, MEDDX12_H264_SLOTS) < 0)
			return -1;
		if (prev_w && (prev_w != s->tex_w || prev_h != s->tex_h))
			med_av1_reset_dpb(&s->av1);
	}
	if (meddx12_ensure_bitstream_buf(s, bs_size) < 0)
		return -1;
	if (meddx12_g.fence_val && meddx12_wait_fence(meddx12_g.fence_val) < 0)
		return -1;

	for (i = 0; i < w->ntiles; i++) {
		memcpy(s->bs_map + pos, tu_data + w->tile_src_off[i], w->tile_src_len[i]);
		pos += w->tile_src_len[i];
	}
	if (bs_size > pos)
		memset(s->bs_map + pos, 0, (size_t)(bs_size - pos));

	memset(ref_tex, 0, sizeof ref_tex);
	memset(ref_sub, 0, sizeof ref_sub);
	memset(ref_heaps, 0, sizeof ref_heaps);
	memset(ref_used, 0, sizeof ref_used);

	for (i = 0; i < MED_AV1_REFS; i++) {
		uint8_t rs = w->pp.RefFrameMapTextureIndex[i];
		if (rs < MED_AV1_MAX_SLOTS && s->slot_tex[rs]) {
			ref_tex[rs] = s->slot_tex[rs];
			ref_sub[rs] = 0;
			ref_heaps[rs] = s->heap;
			ref_used[rs] = 1;
			any_ref = 1;
			if ((UINT)(rs + 1u) > max_ref)
				max_ref = (UINT)(rs + 1u);
		}
	}

	hr = ID3D12CommandAllocator_Reset(s->vd_alloc);
	if (FAILED(hr))
		return -1;
	hr = ID3D12VideoDecodeCommandList_Reset(s->vd_list, s->vd_alloc);
	if (FAILED(hr))
		return -1;

	if (s->slot_state[w->cur_slot] != D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE) {
		memset(&bars[nbars], 0, sizeof bars[nbars]);
		bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
		bars[nbars].Transition.pResource = s->slot_tex[w->cur_slot];
		bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
		bars[nbars].Transition.StateBefore = s->slot_state[w->cur_slot];
		bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE;
		s->slot_state[w->cur_slot] = D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE;
		nbars++;
	}
	for (i = 0; i < MED_AV1_MAX_SLOTS; i++) {
		if (ref_used[i] && (int)i != w->cur_slot &&
		    s->slot_state[i] != D3D12_RESOURCE_STATE_VIDEO_DECODE_READ) {
			memset(&bars[nbars], 0, sizeof bars[nbars]);
			bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
			bars[nbars].Transition.pResource = s->slot_tex[i];
			bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
			bars[nbars].Transition.StateBefore = s->slot_state[i];
			bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_VIDEO_DECODE_READ;
			s->slot_state[i] = D3D12_RESOURCE_STATE_VIDEO_DECODE_READ;
			nbars++;
		}
	}
	if (nbars)
		ID3D12VideoDecodeCommandList_ResourceBarrier(s->vd_list, nbars, bars);

	memset(&in_args, 0, sizeof in_args);
	in_args.NumFrameArguments = 2;
	in_args.FrameArguments[0].Type = D3D12_VIDEO_DECODE_ARGUMENT_TYPE_PICTURE_PARAMETERS;
	in_args.FrameArguments[0].Size = sizeof(w->pp);
	in_args.FrameArguments[0].pData = &w->pp;
	in_args.FrameArguments[1].Type = D3D12_VIDEO_DECODE_ARGUMENT_TYPE_SLICE_CONTROL;
	in_args.FrameArguments[1].Size = w->ntiles * (UINT)sizeof(w->tiles[0]);
	in_args.FrameArguments[1].pData = w->tiles;
	if (any_ref) {
		in_args.ReferenceFrames.NumTexture2Ds = max_ref;
		in_args.ReferenceFrames.ppTexture2Ds = ref_tex;
		in_args.ReferenceFrames.pSubresources = ref_sub;
		in_args.ReferenceFrames.ppHeaps = ref_heaps;
	}
	in_args.CompressedBitstream.pBuffer = s->bs_buf;
	in_args.CompressedBitstream.Offset = 0;
	in_args.CompressedBitstream.Size = bs_size;
	in_args.pHeap = s->heap;

	memset(&out_args, 0, sizeof out_args);
	out_args.pOutputTexture2D = s->slot_tex[w->cur_slot];
	out_args.OutputSubresource = 0;
	out_args.ConversionArguments.Enable = FALSE;

	ID3D12VideoDecodeCommandList_DecodeFrame(s->vd_list, s->decoder, &out_args, &in_args);

	nbars = 0;
	memset(&bars[nbars], 0, sizeof bars[nbars]);
	bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
	bars[nbars].Transition.pResource = s->slot_tex[w->cur_slot];
	bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
	bars[nbars].Transition.StateBefore = D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE;
	bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_COMMON;
	s->slot_state[w->cur_slot] = D3D12_RESOURCE_STATE_COMMON;
	nbars++;
	for (i = 0; i < MED_AV1_MAX_SLOTS; i++) {
		if (ref_used[i] && (int)i != w->cur_slot) {
			memset(&bars[nbars], 0, sizeof bars[nbars]);
			bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
			bars[nbars].Transition.pResource = s->slot_tex[i];
			bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
			bars[nbars].Transition.StateBefore = D3D12_RESOURCE_STATE_VIDEO_DECODE_READ;
			bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_COMMON;
			s->slot_state[i] = D3D12_RESOURCE_STATE_COMMON;
			nbars++;
		}
	}
	ID3D12VideoDecodeCommandList_ResourceBarrier(s->vd_list, nbars, bars);

	hr = ID3D12VideoDecodeCommandList_Close(s->vd_list);
	if (FAILED(hr))
		return -1;
	cl = (ID3D12CommandList *)s->vd_list;
	ID3D12CommandQueue_ExecuteCommandLists(meddx12_g.vd_queue, 1, &cl);
	{
		uint64_t next_val = meddx12_g.fence_val + 1;
		hr = ID3D12CommandQueue_Signal(meddx12_g.vd_queue, meddx12_g.fence, next_val);
		if (FAILED(hr))
			return -1;
		meddx12_g.fence_val = next_val;
	}
	s->slot_fence[w->cur_slot] = meddx12_g.fence_val;
	return 0;
}

static int32_t meddx12_av1_decode(uint32_t h, struct meddx12_stream *s, uint32_t n)
{
	uint32_t cursor = 0;
	int emitted = 0;
	while (cursor < n) {
		int pr = med_av1_parse_next_frame(&s->av1, s->in, n, &cursor);
		if (pr == MED_AV1_ERR_UNSUPPORTED)
			return CTIL_MEDIA_UNBUILT;
		if (pr < 0)
			return CTIL_MEDIA_INVALID;
		if (pr == 0)
			break;
		if (s->av1.work.has_decode) {
			if (meddx12_av1_submit(s, s->in) < 0)
				return CTIL_MEDIA_INVALID;
			med_av1_commit_dpb(&s->av1);
		}
		if (s->av1.work.out_slot >= 0) {
			meddx12_av1_publish(h, s, s->av1.work.out_slot);
			emitted = 1;
		}
	}
	return emitted;
}

static int32_t meddx12_av1_flush(uint32_t h, struct meddx12_stream *s)
{
	(void)h;
	med_av1_init(&s->av1, MED_AV1_MAX_SLOTS);
	s->out_slot = -1;
	s->rb_valid = 0;
	return 0;
}

/* ---- VP8 D3D12Video codec ops (active only when host GPU advertises D3D12_VIDEO_DECODE_PROFILE_VP8) */

static int meddx12_vp8_open(struct meddx12_stream *s)
{
	HRESULT hr;
	if (meddx12_check_profile(&meddx12_PROFILE_VP8, 1280, 720, &s->cfg_flags) < 0)
		return CTIL_MEDIA_UNBUILT;
	med_vp8_init(&s->vp8);
	s->out_slot = -1;
	hr = ID3D12Device_CreateCommandAllocator(meddx12_g.dev, D3D12_COMMAND_LIST_TYPE_VIDEO_DECODE,
						 &meddx12_IID_ID3D12CommandAllocator, (void **)&s->vd_alloc);
	if (FAILED(hr))
		return CTIL_MEDIA_UNBUILT;
	hr = ID3D12Device_CreateCommandList(meddx12_g.dev, 0, D3D12_COMMAND_LIST_TYPE_VIDEO_DECODE, s->vd_alloc, NULL,
					    &meddx12_IID_ID3D12VideoDecodeCommandList, (void **)&s->vd_list);
	if (FAILED(hr))
		return CTIL_MEDIA_UNBUILT;
	hr = ID3D12VideoDecodeCommandList_Close(s->vd_list);
	if (FAILED(hr))
		return CTIL_MEDIA_UNBUILT;
	return 0;
}

static int meddx12_vp8_submit(struct meddx12_stream *s, const uint8_t *frame_data, uint32_t n)
{
	struct med_vp8_ctx *v = &s->vp8;
	uint64_t bs_size = ((uint64_t)n + 255ull) & ~255ull;
	D3D12_RESOURCE_BARRIER bars[MED_VP8_SLOTS];
	UINT nbars = 0;
	ID3D12Resource *ref_tex[MED_VP8_SLOTS];
	UINT ref_sub[MED_VP8_SLOTS];
	ID3D12VideoDecoderHeap *ref_heaps[MED_VP8_SLOTS];
	uint8_t ref_used[MED_VP8_SLOTS];
	UINT max_ref = 0;
	uint8_t refs[3];
	int i, any_ref = 0;
	D3D12_VIDEO_DECODE_INPUT_STREAM_ARGUMENTS in_args;
	D3D12_VIDEO_DECODE_OUTPUT_STREAM_ARGUMENTS out_args;
	ID3D12CommandList *cl;
	HRESULT hr;

	if (meddx12_ensure_surfaces(s, &meddx12_PROFILE_VP8,
				    (v->width + 15u) & ~15u, (v->height + 15u) & ~15u, MEDDX12_H264_SLOTS) < 0)
		return -1;
	if (meddx12_ensure_bitstream_buf(s, bs_size) < 0)
		return -1;
	if (meddx12_g.fence_val && meddx12_wait_fence(meddx12_g.fence_val) < 0)
		return -1;

	memcpy(s->bs_map, frame_data, n);
	if (bs_size > n)
		memset(s->bs_map + n, 0, (size_t)(bs_size - n));

	memset(ref_tex, 0, sizeof ref_tex);
	memset(ref_sub, 0, sizeof ref_sub);
	memset(ref_heaps, 0, sizeof ref_heaps);
	memset(ref_used, 0, sizeof ref_used);

	refs[0] = v->pp.lst_fb_idx;
	refs[1] = v->pp.gld_fb_idx;
	refs[2] = v->pp.alt_fb_idx;
	for (i = 0; i < 3; i++) {
		if (refs[i] < MED_VP8_SLOTS && s->slot_tex[refs[i]]) {
			ref_tex[refs[i]] = s->slot_tex[refs[i]];
			ref_sub[refs[i]] = 0;
			ref_heaps[refs[i]] = s->heap;
			ref_used[refs[i]] = 1;
			any_ref = 1;
			if ((UINT)(refs[i] + 1u) > max_ref)
				max_ref = (UINT)(refs[i] + 1u);
		}
	}

	hr = ID3D12CommandAllocator_Reset(s->vd_alloc);
	if (FAILED(hr))
		return -1;
	hr = ID3D12VideoDecodeCommandList_Reset(s->vd_list, s->vd_alloc);
	if (FAILED(hr))
		return -1;

	if (s->slot_state[v->cur_slot] != D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE) {
		memset(&bars[nbars], 0, sizeof bars[nbars]);
		bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
		bars[nbars].Transition.pResource = s->slot_tex[v->cur_slot];
		bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
		bars[nbars].Transition.StateBefore = s->slot_state[v->cur_slot];
		bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE;
		s->slot_state[v->cur_slot] = D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE;
		nbars++;
	}
	for (i = 0; i < MED_VP8_SLOTS; i++) {
		if (ref_used[i] && i != v->cur_slot && s->slot_state[i] != D3D12_RESOURCE_STATE_VIDEO_DECODE_READ) {
			memset(&bars[nbars], 0, sizeof bars[nbars]);
			bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
			bars[nbars].Transition.pResource = s->slot_tex[i];
			bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
			bars[nbars].Transition.StateBefore = s->slot_state[i];
			bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_VIDEO_DECODE_READ;
			s->slot_state[i] = D3D12_RESOURCE_STATE_VIDEO_DECODE_READ;
			nbars++;
		}
	}
	if (nbars)
		ID3D12VideoDecodeCommandList_ResourceBarrier(s->vd_list, nbars, bars);

	memset(&in_args, 0, sizeof in_args);
	in_args.NumFrameArguments = 2;
	in_args.FrameArguments[0].Type = D3D12_VIDEO_DECODE_ARGUMENT_TYPE_PICTURE_PARAMETERS;
	in_args.FrameArguments[0].Size = sizeof(v->pp);
	in_args.FrameArguments[0].pData = &v->pp;
	in_args.FrameArguments[1].Type = D3D12_VIDEO_DECODE_ARGUMENT_TYPE_SLICE_CONTROL;
	in_args.FrameArguments[1].Size = sizeof(v->slice);
	in_args.FrameArguments[1].pData = &v->slice;
	if (any_ref) {
		in_args.ReferenceFrames.NumTexture2Ds = max_ref;
		in_args.ReferenceFrames.ppTexture2Ds = ref_tex;
		in_args.ReferenceFrames.pSubresources = ref_sub;
		in_args.ReferenceFrames.ppHeaps = ref_heaps;
	}
	in_args.CompressedBitstream.pBuffer = s->bs_buf;
	in_args.CompressedBitstream.Offset = 0;
	in_args.CompressedBitstream.Size = bs_size;
	in_args.pHeap = s->heap;

	memset(&out_args, 0, sizeof out_args);
	out_args.pOutputTexture2D = s->slot_tex[v->cur_slot];
	out_args.OutputSubresource = 0;
	out_args.ConversionArguments.Enable = FALSE;

	ID3D12VideoDecodeCommandList_DecodeFrame(s->vd_list, s->decoder, &out_args, &in_args);

	nbars = 0;
	memset(&bars[nbars], 0, sizeof bars[nbars]);
	bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
	bars[nbars].Transition.pResource = s->slot_tex[v->cur_slot];
	bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
	bars[nbars].Transition.StateBefore = D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE;
	bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_COMMON;
	s->slot_state[v->cur_slot] = D3D12_RESOURCE_STATE_COMMON;
	nbars++;
	for (i = 0; i < MED_VP8_SLOTS; i++) {
		if (ref_used[i] && i != v->cur_slot) {
			memset(&bars[nbars], 0, sizeof bars[nbars]);
			bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
			bars[nbars].Transition.pResource = s->slot_tex[i];
			bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
			bars[nbars].Transition.StateBefore = D3D12_RESOURCE_STATE_VIDEO_DECODE_READ;
			bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_COMMON;
			s->slot_state[i] = D3D12_RESOURCE_STATE_COMMON;
			nbars++;
		}
	}
	ID3D12VideoDecodeCommandList_ResourceBarrier(s->vd_list, nbars, bars);

	hr = ID3D12VideoDecodeCommandList_Close(s->vd_list);
	if (FAILED(hr))
		return -1;
	cl = (ID3D12CommandList *)s->vd_list;
	ID3D12CommandQueue_ExecuteCommandLists(meddx12_g.vd_queue, 1, &cl);
	{
		uint64_t next_val = meddx12_g.fence_val + 1;
		hr = ID3D12CommandQueue_Signal(meddx12_g.vd_queue, meddx12_g.fence, next_val);
		if (FAILED(hr))
			return -1;
		meddx12_g.fence_val = next_val;
	}
	s->slot_fence[v->cur_slot] = meddx12_g.fence_val;
	return 0;
}

static int32_t meddx12_vp8_decode(uint32_t h, struct meddx12_stream *s, uint32_t n)
{
	struct ctil_media_state *ms = &CTIL_N(media);
	int p;
	if (med_vp8_parse_frame(&s->vp8, s->in, n) < 0)
		return CTIL_MEDIA_INVALID;
	if (meddx12_vp8_submit(s, s->in, n) < 0)
		return CTIL_MEDIA_INVALID;
	if (!s->vp8.show_frame)
		return 0;
	s->out_slot = s->vp8.cur_slot;
	s->vp8.pinned_slot = s->out_slot;
	s->out_crop_x = 0;
	s->out_crop_y = 0;
	s->rb_valid = 0;
	ms->layout[h] = CTIL_ML_NV12;
	ms->width[h] = s->vp8.width;
	ms->height[h] = s->vp8.height;
	ms->components[h] = 3;
	ms->color[h] = 2; /* MEDIA-COLOR-YCBCR */
	ms->siting[h] = CTIL_MEDIA_SITING_CENTER;
	ms->range[h] = CTIL_MEDIA_RANGE_LIMITED;
	ms->matrix[h] = CTIL_MEDIA_MATRIX_BT601;
	ms->pts[h] = s->vp8.next_pts - 1;
	ms->gpu_tex[h] = s->slot_tex[s->out_slot];
	ms->gpu_subres[h] = 0;
	ms->gpu_fence_val[h] = s->slot_fence[s->out_slot];
	for (p = 0; p < CTIL_MEDIA_PLANES; p++) {
		ms->plane[p][h] = NULL;
		ms->pitch[p][h] = 0;
		ms->out_ea[p][h] = 0;
	}
	return 1;
}

static int32_t meddx12_vp8_flush(uint32_t h, struct meddx12_stream *s)
{
	(void)h;
	med_vp8_init(&s->vp8);
	s->out_slot = -1;
	s->rb_valid = 0;
	return 0;
}

/* ---- VP9 D3D12Video codec ops */

static void meddx12_publish_vp9_slot(uint32_t h, struct meddx12_stream *s, int sl_idx)
{
	struct ctil_media_state *ms = &CTIL_N(media);
	struct med_vp9_slot *sl = &s->vp9.slot[sl_idx];
	uint8_t mat = CTIL_MEDIA_MATRIX_UNKNOWN;
	int p;
	if (sl->color_space == 2)
		mat = CTIL_MEDIA_MATRIX_BT709;
	else if (sl->color_space == 1 || sl->color_space == 3 || sl->color_space == 4)
		mat = CTIL_MEDIA_MATRIX_BT601;
	else if (sl->color_space == 5)
		mat = CTIL_MEDIA_MATRIX_BT2020;
	else if (sl->color_space == 7)
		mat = CTIL_MEDIA_MATRIX_RGB;

	s->out_slot = sl_idx;
	s->out_crop_x = 0;
	s->out_crop_y = 0;
	s->vp9.pinned_slot = sl_idx;
	s->rb_valid = 0;

	ms->layout[h] = CTIL_ML_NV12;
	ms->width[h] = sl->width;
	ms->height[h] = sl->height;
	ms->components[h] = 3;
	ms->color[h] = 2; /* MEDIA-COLOR-YCBCR */
	ms->siting[h] = CTIL_MEDIA_SITING_LEFT;
	ms->range[h] = sl->color_range ? CTIL_MEDIA_RANGE_FULL : CTIL_MEDIA_RANGE_LIMITED;
	ms->matrix[h] = mat;
	ms->pts[h] = sl->pts;

	ms->gpu_tex[h] = s->slot_tex[sl_idx];
	ms->gpu_subres[h] = 0;
	ms->gpu_fence_val[h] = s->slot_fence[sl_idx];
	for (p = 0; p < CTIL_MEDIA_PLANES; p++) {
		ms->plane[p][h] = NULL;
		ms->pitch[p][h] = 0;
		ms->out_ea[p][h] = 0;
	}
}

static int meddx12_vp9_open(struct meddx12_stream *s)
{
	HRESULT hr;
	if (s->nvdec_order)
		return CTIL_MEDIA_UNBUILT;
	if (meddx12_check_profile(&meddx12_PROFILE_VP9, 1280, 720, &s->cfg_flags) < 0)
		return CTIL_MEDIA_UNBUILT;
	med_vp9_init(&s->vp9, MED_VP9_MAX_SLOTS);
	s->out_slot = -1;
	hr = ID3D12Device_CreateCommandAllocator(meddx12_g.dev, D3D12_COMMAND_LIST_TYPE_VIDEO_DECODE,
						 &meddx12_IID_ID3D12CommandAllocator, (void **)&s->vd_alloc);
	if (FAILED(hr))
		return CTIL_MEDIA_UNBUILT;
	hr = ID3D12Device_CreateCommandList(meddx12_g.dev, 0, D3D12_COMMAND_LIST_TYPE_VIDEO_DECODE, s->vd_alloc, NULL,
					    &meddx12_IID_ID3D12VideoDecodeCommandList, (void **)&s->vd_list);
	if (FAILED(hr))
		return CTIL_MEDIA_UNBUILT;
	hr = ID3D12VideoDecodeCommandList_Close(s->vd_list);
	if (FAILED(hr))
		return CTIL_MEDIA_UNBUILT;
	return 0;
}

static int meddx12_vp9_submit(struct meddx12_stream *s, const struct med_vp9_work *w)
{
	uint64_t bs_size = ((uint64_t)w->bs_len + 255ull) & ~255ull;
	uint32_t coded_w = (w->pp.width + 15u) & ~15u;
	uint32_t coded_h = (w->pp.height + 15u) & ~15u;
	D3D12_VIDEO_DECODE_CONFIGURATION_FLAGS cfg_flags = D3D12_VIDEO_DECODE_CONFIGURATION_FLAG_NONE;
	uint32_t th;
	D3D12_RESOURCE_BARRIER bars[MEDDX12_H264_SLOTS];
	UINT nbars = 0;
	ID3D12Resource *ref_tex[MEDDX12_H264_SLOTS];
	UINT ref_sub[MEDDX12_H264_SLOTS];
	ID3D12VideoDecoderHeap *ref_heaps[MEDDX12_H264_SLOTS];
	uint8_t ref_used[MEDDX12_H264_SLOTS];
	UINT max_ref = 0;
	int i, any_ref = 0;
	D3D12_VIDEO_DECODE_INPUT_STREAM_ARGUMENTS in_args;
	D3D12_VIDEO_DECODE_OUTPUT_STREAM_ARGUMENTS out_args;
	ID3D12CommandList *cl;
	HRESULT hr;

	if (meddx12_check_profile(&meddx12_PROFILE_VP9, coded_w, coded_h, &cfg_flags) < 0)
		return CTIL_MEDIA_UNBUILT;
	th = (cfg_flags & D3D12_VIDEO_DECODE_CONFIGURATION_FLAG_HEIGHT_ALIGNMENT_MULTIPLE_32_REQUIRED)
		? ((coded_h + 31u) & ~31u) : coded_h;
	if (s->decoder && (coded_w > s->tex_w || th > s->tex_h) && w->hdr.frame_type != 0)
		return CTIL_MEDIA_UNBUILT;
	if (meddx12_ensure_surfaces(s, &meddx12_PROFILE_VP9, coded_w, coded_h, MED_VP9_MAX_SLOTS) < 0)
		return CTIL_MEDIA_INVALID;
	if (meddx12_ensure_bitstream_buf(s, bs_size) < 0)
		return -1;
	if (meddx12_g.fence_val && meddx12_wait_fence(meddx12_g.fence_val) < 0)
		return -1;

	memcpy(s->bs_map, w->bs_data, w->bs_len);
	if (bs_size > w->bs_len)
		memset(s->bs_map + w->bs_len, 0, (size_t)(bs_size - w->bs_len));

	memset(ref_tex, 0, sizeof ref_tex);
	memset(ref_sub, 0, sizeof ref_sub);
	memset(ref_heaps, 0, sizeof ref_heaps);
	memset(ref_used, 0, sizeof ref_used);

	for (i = 0; i < MED_VP9_NUM_REF; i++) {
		uint8_t pe = w->pp.ref_frame_map[i].bPicEntry;
		if (pe != 0xFFu) {
			int rs = (int)(pe & 0x7Fu);
			if (rs >= 0 && rs < MEDDX12_H264_SLOTS) {
				ref_tex[rs] = s->slot_tex[rs];
				ref_sub[rs] = 0;
				ref_heaps[rs] = s->heap;
				ref_used[rs] = 1;
				any_ref = 1;
				if ((UINT)(rs + 1) > max_ref)
					max_ref = (UINT)(rs + 1);
			}
		}
	}

	hr = ID3D12CommandAllocator_Reset(s->vd_alloc);
	if (FAILED(hr))
		return -1;
	hr = ID3D12VideoDecodeCommandList_Reset(s->vd_list, s->vd_alloc);
	if (FAILED(hr))
		return -1;

	if (s->slot_state[w->cur_slot] != D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE) {
		memset(&bars[nbars], 0, sizeof bars[nbars]);
		bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
		bars[nbars].Transition.pResource = s->slot_tex[w->cur_slot];
		bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
		bars[nbars].Transition.StateBefore = s->slot_state[w->cur_slot];
		bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE;
		s->slot_state[w->cur_slot] = D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE;
		nbars++;
	}
	for (i = 0; i < MEDDX12_H264_SLOTS; i++) {
		if (ref_used[i] && i != w->cur_slot && s->slot_state[i] != D3D12_RESOURCE_STATE_VIDEO_DECODE_READ) {
			memset(&bars[nbars], 0, sizeof bars[nbars]);
			bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
			bars[nbars].Transition.pResource = s->slot_tex[i];
			bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
			bars[nbars].Transition.StateBefore = s->slot_state[i];
			bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_VIDEO_DECODE_READ;
			s->slot_state[i] = D3D12_RESOURCE_STATE_VIDEO_DECODE_READ;
			nbars++;
		}
	}
	if (nbars)
		ID3D12VideoDecodeCommandList_ResourceBarrier(s->vd_list, nbars, bars);

	memset(&in_args, 0, sizeof in_args);
	in_args.NumFrameArguments = 2;
	in_args.FrameArguments[0].Type = D3D12_VIDEO_DECODE_ARGUMENT_TYPE_PICTURE_PARAMETERS;
	in_args.FrameArguments[0].Size = sizeof(w->pp);
	in_args.FrameArguments[0].pData = (void *)&w->pp;
	in_args.FrameArguments[1].Type = D3D12_VIDEO_DECODE_ARGUMENT_TYPE_SLICE_CONTROL;
	in_args.FrameArguments[1].Size = sizeof(w->sl);
	in_args.FrameArguments[1].pData = (void *)&w->sl;

	if (any_ref) {
		in_args.ReferenceFrames.NumTexture2Ds = max_ref;
		in_args.ReferenceFrames.ppTexture2Ds = ref_tex;
		in_args.ReferenceFrames.pSubresources = ref_sub;
		in_args.ReferenceFrames.ppHeaps = ref_heaps;
	}
	in_args.CompressedBitstream.pBuffer = s->bs_buf;
	in_args.CompressedBitstream.Offset = 0;
	in_args.CompressedBitstream.Size = bs_size;
	in_args.pHeap = s->heap;

	memset(&out_args, 0, sizeof out_args);
	out_args.pOutputTexture2D = s->slot_tex[w->cur_slot];
	out_args.OutputSubresource = 0;
	out_args.ConversionArguments.Enable = FALSE;

	ID3D12VideoDecodeCommandList_DecodeFrame(s->vd_list, s->decoder, &out_args, &in_args);

	nbars = 0;
	memset(&bars[nbars], 0, sizeof bars[nbars]);
	bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
	bars[nbars].Transition.pResource = s->slot_tex[w->cur_slot];
	bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
	bars[nbars].Transition.StateBefore = D3D12_RESOURCE_STATE_VIDEO_DECODE_WRITE;
	bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_COMMON;
	s->slot_state[w->cur_slot] = D3D12_RESOURCE_STATE_COMMON;
	nbars++;
	for (i = 0; i < MEDDX12_H264_SLOTS; i++) {
		if (ref_used[i] && i != w->cur_slot) {
			memset(&bars[nbars], 0, sizeof bars[nbars]);
			bars[nbars].Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
			bars[nbars].Transition.pResource = s->slot_tex[i];
			bars[nbars].Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
			bars[nbars].Transition.StateBefore = D3D12_RESOURCE_STATE_VIDEO_DECODE_READ;
			bars[nbars].Transition.StateAfter = D3D12_RESOURCE_STATE_COMMON;
			s->slot_state[i] = D3D12_RESOURCE_STATE_COMMON;
			nbars++;
		}
	}
	ID3D12VideoDecodeCommandList_ResourceBarrier(s->vd_list, nbars, bars);

	hr = ID3D12VideoDecodeCommandList_Close(s->vd_list);
	if (FAILED(hr))
		return -1;
	cl = (ID3D12CommandList *)s->vd_list;
	ID3D12CommandQueue_ExecuteCommandLists(meddx12_g.vd_queue, 1, &cl);
	{
		uint64_t next_val = meddx12_g.fence_val + 1;
		hr = ID3D12CommandQueue_Signal(meddx12_g.vd_queue, meddx12_g.fence, next_val);
		if (FAILED(hr))
			return -1;
		meddx12_g.fence_val = next_val;
	}
	s->slot_fence[w->cur_slot] = meddx12_g.fence_val;
	return 0;
}

static int32_t meddx12_vp9_decode(uint32_t h, struct meddx12_stream *s, uint32_t n)
{
	const uint8_t *bs = NULL;
	uint32_t bs_len = 0, last_inv = 0;
	uint32_t sf_off[8], sf_len[8];
	int is_snxv = 0, nf, fi, last_out = -1;

	med_vp9_strip_snxv(s->in, n, &bs, &bs_len, &is_snxv, &last_inv);
	nf = med_vp9_split_superframe(bs, bs_len, sf_off, sf_len);
	if (nf <= 0)
		return CTIL_MEDIA_INVALID;
	for (fi = 0; fi < nf; fi++) {
		struct med_vp9_work w;
		int r = med_vp9_parse_and_pack(&s->vp9, bs + sf_off[fi], sf_len[fi], is_snxv, last_inv,
					       (int)s->nvdec_order, &w);
		if (r == MED_VP9_UNSUPPORTED)
			return CTIL_MEDIA_UNBUILT;
		if (r < 0)
			return CTIL_MEDIA_INVALID;
		if (w.needs_submit) {
			int sr = meddx12_vp9_submit(s, &w);
			if (sr == CTIL_MEDIA_UNBUILT)
				return CTIL_MEDIA_UNBUILT;
			if (sr < 0)
				return CTIL_MEDIA_INVALID;
		}
		med_vp9_commit(&s->vp9, &w);
		if (w.out_slot >= 0)
			last_out = w.out_slot;
	}
	if (last_out >= 0) {
		meddx12_publish_vp9_slot(h, s, last_out);
		return 1;
	}
	return 0;
}

static int32_t meddx12_vp9_flush(uint32_t h, struct meddx12_stream *s)
{
	(void)h;
	med_vp9_init(&s->vp9, MED_VP9_MAX_SLOTS);
	s->out_slot = -1;
	s->rb_valid = 0;
	return 0;
}

/* Extensible codec dispatch table: H.264, H.265/HEVC Main, VP9, AV1 (Profile 0), and VP8 (when advertised by GPU). */
static const struct meddx12_codec_entry meddx12_codecs[] = {
	{CTIL_MEDIA_H264, "h264", &meddx12_PROFILE_H264,
	 meddx12_h264_open, meddx12_h264_decode, meddx12_h264_flush, meddx12_h264_close},
	{CTIL_MEDIA_H265, "hevc", &meddx12_PROFILE_HEVC_MAIN,
	 meddx12_hevc_open, meddx12_hevc_decode, meddx12_hevc_flush, meddx12_h264_close},
	{CTIL_MEDIA_VP9,  "vp9",  &meddx12_PROFILE_VP9,
	 meddx12_vp9_open,  meddx12_vp9_decode,  meddx12_vp9_flush,  meddx12_h264_close},
	{CTIL_MEDIA_VP8,  "vp8",  &meddx12_PROFILE_VP8,
	 meddx12_vp8_open, meddx12_vp8_decode, meddx12_vp8_flush, meddx12_h264_close},
	{CTIL_MEDIA_AV1,  "av1",  &meddx12_PROFILE_AV1_PROFILE0,
	 meddx12_av1_open, meddx12_av1_decode, meddx12_av1_flush, meddx12_h264_close},
};

static const struct meddx12_codec_entry *meddx12_find_codec(uint32_t codec)
{
	size_t i;
	for (i = 0; i < sizeof(meddx12_codecs) / sizeof(meddx12_codecs[0]); i++)
		if (meddx12_codecs[i].codec && meddx12_codecs[i].codec == codec)
			return &meddx12_codecs[i];
	return NULL;
}

/* ---- mediab_* interface */

int32_t CTIL_N(mediab_open)(uint32_t h, uint32_t codec, const uint8_t *extra, uint32_t n, uint32_t align,
			    uint32_t channels, uint32_t rate)
{
	const struct meddx12_codec_entry *ce = meddx12_find_codec(codec);
	struct meddx12_stream *s = &meddx12_st[h];
	int r;
	(void)extra;
	(void)n;
	(void)channels;
	(void)rate;
	/* align == 1 selects decode-order NVDEC VP9 streams ("SNXV") carrying an external
	 * 0xEA0-byte probability table unsupported by DXVA_PicParams_VP9; decline so
	 * :media-hw falls back to the software VP9 decoder. */
	if (codec == CTIL_MEDIA_VP9 && align == 1u)
		return CTIL_MEDIA_UNBUILT;
	if (!ce || !ce->open)
		return CTIL_MEDIA_UNBUILT;
	if (meddx12_device_init() < 0)
		return CTIL_MEDIA_UNBUILT;
	memset(s, 0, sizeof *s);
	s->ops = ce;
	s->out_slot = -1;
	s->nvdec_order = (align == 1u) ? 1u : 0u;
	r = ce->open(s);
	if (r < 0) {
		if (ce->close)
			ce->close(s);
		memset(s, 0, sizeof *s);
		if (meddx12_g.refs == 0)
			meddx12_device_teardown();
		return r;
	}
	meddx12_g.refs++;
	CTIL_N(media).kind[h] = CTIL_MEDIA_KIND_PICTURE;
	CTIL_N(media).threads[h] = 1;
	return 0;
}

void CTIL_N(mediab_close)(uint32_t h)
{
	struct meddx12_stream *s = &meddx12_st[h];
	if (s->ops && s->ops->close)
		s->ops->close(s);
	free(s->in);
	memset(s, 0, sizeof *s);
	s->out_slot = -1;
	if (meddx12_g.refs > 0 && --meddx12_g.refs == 0)
		meddx12_device_teardown();
}

uint8_t *CTIL_N(mediab_room)(uint32_t h, uint32_t n)
{
	struct meddx12_stream *s = &meddx12_st[h];
	if (n > CTIL_MEDIA_IN_MAX)
		return NULL;
	if (s->in_cap < n) {
		uint32_t cap = s->in_cap ? s->in_cap : 65536u;
		uint8_t *p;
		while (cap < n)
			cap = cap > (CTIL_MEDIA_IN_MAX >> 1) ? CTIL_MEDIA_IN_MAX : cap << 1;
		p = (uint8_t *)realloc(s->in, (size_t)cap + CTIL_MEDIA_PAD);
		if (!p)
			return NULL;
		if (s->in)
			ctil_media_count(h, CTIL_MEDIA_COPY_GROW, s->in_cap);
		s->in = p;
		s->in_cap = cap;
	}
	CTIL_N(media).in[h] = s->in;
	CTIL_N(media).in_size[h] = s->in_cap;
	return s->in;
}

int32_t CTIL_N(mediab_decode)(uint32_t h, uint32_t n)
{
	struct meddx12_stream *s = &meddx12_st[h];
	if (!s->ops || !s->ops->decode)
		return CTIL_MEDIA_UNBUILT;
	return s->ops->decode(h, s, n);
}

int32_t CTIL_N(mediab_flush)(uint32_t h)
{
	struct meddx12_stream *s = &meddx12_st[h];
	if (!s->ops || !s->ops->flush)
		return CTIL_MEDIA_UNBUILT;
	return s->ops->flush(h, s);
}

static inline uint8_t meddx12_clamp8(int v)
{
	return (uint8_t)(v < 0 ? 0 : v > 255 ? 255 : v);
}

/* On-demand CPU NV12 -> ARGB/RGBA/RGB/GREY conversion (triggers lazy GPU->CPU readback). */
int32_t CTIL_N(mediab_convert)(uint32_t h, uint8_t *dst, uint32_t pitch, uint32_t format)
{
	const struct ctil_media_state *ms = &CTIL_N(media);
	uint32_t w, hgt, x, y;
	int full, bt709;
	if (!ms->plane[0][h]) {
		if (CTIL_N(meddx12_readback)(h) < 0)
			return CTIL_MEDIA_INVALID;
	}
	w = ms->width[h];
	hgt = ms->height[h];
	full = ms->range[h] == CTIL_MEDIA_RANGE_FULL;
	bt709 = ms->matrix[h] == CTIL_MEDIA_MATRIX_BT709;
	for (y = 0; y < hgt; y++) {
		const uint8_t *py = ms->plane[0][h] + (size_t)y * (size_t)ms->pitch[0][h];
		const uint8_t *puv = ms->plane[1][h] + (size_t)(y >> 1) * (size_t)ms->pitch[1][h];
		uint8_t *out = dst + (size_t)y * pitch;
		for (x = 0; x < w; x++) {
			int yv = py[x];
			int cb = (int)puv[(x & ~1u)] - 128;
			int cr = (int)puv[(x & ~1u) + 1u] - 128;
			int r, g, b;
			if (format == 4) {
				out[x] = (uint8_t)yv;
				continue;
			}
			if (full) {
				if (bt709) {
					r = yv + ((403 * cr + 128) >> 8);
					g = yv - ((48 * cb + 120 * cr + 128) >> 8);
					b = yv + ((475 * cb + 128) >> 8);
				} else {
					r = yv + ((359 * cr + 128) >> 8);
					g = yv - ((88 * cb + 183 * cr + 128) >> 8);
					b = yv + ((454 * cb + 128) >> 8);
				}
			} else {
				int c = 298 * (yv - 16);
				if (bt709) {
					r = (c + 459 * cr + 128) >> 8;
					g = (c - 55 * cb - 136 * cr + 128) >> 8;
					b = (c + 541 * cb + 128) >> 8;
				} else {
					r = (c + 409 * cr + 128) >> 8;
					g = (c - 100 * cb - 208 * cr + 128) >> 8;
					b = (c + 516 * cb + 128) >> 8;
				}
			}
			if (format == 1) {
				out[4 * x + 0] = 0xFF;
				out[4 * x + 1] = meddx12_clamp8(r);
				out[4 * x + 2] = meddx12_clamp8(g);
				out[4 * x + 3] = meddx12_clamp8(b);
			} else if (format == 2) {
				out[4 * x + 0] = meddx12_clamp8(r);
				out[4 * x + 1] = meddx12_clamp8(g);
				out[4 * x + 2] = meddx12_clamp8(b);
				out[4 * x + 3] = 0xFF;
			} else {
				out[3 * x + 0] = meddx12_clamp8(r);
				out[3 * x + 1] = meddx12_clamp8(g);
				out[3 * x + 2] = meddx12_clamp8(b);
			}
		}
	}
	return 0;
}
