/* medvt.m - Apple VideoToolbox (VTDecompressionSession) -> Metal (CVMetalTextureCache) GPU-native NV12
 * hardware video decode back end (XSPE_MEDIA_HOST=vt, Objective-C MRC with -fno-objc-arc).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * UNVERIFIED on Apple Silicon HW (developed and unit-tested on Windows; pure-C99 Annex-B->AVCC framing in
 * medvt_avcc.h is verified cross-platform by tests/media/vt_avcc.c, while VTDecompressionSession +
 * CVMetalTextureCache execution on macOS/iOS Apple Silicon awaits live hardware verification).
 *
 * Zero FFmpeg required for H.264 HW decode (Slice 1): Annex-B -> AVCC framing and SPS/PPS extraction use the
 * derived mfmt.h parsers (src/lib/mediafmt/h264.lisp -> medvt_avcc.h). Codec dispatch is structured for H.264
 * (kCMVideoCodecType_H264), HEVC (kCMVideoCodecType_HEVC), VP9 (kCMVideoCodecType_VP9), and AV1
 * (kCMVideoCodecType_AV1); unsupported codecs/profiles cleanly answer CTIL_MEDIA_UNBUILT so callers can use
 * XSPE_MEDIA_HOST=lisp or XSPE_MEDIA_HOST=ffmpeg.
 *
 * Decoded IOSurface-backed NV12 frames (kCVPixelFormatType_420YpCbCr8BiPlanarVideoRange / FullRange) stay
 * GPU-resident via CVMetalTextureCacheCreateTextureFromImage (R8Unorm Y + RG8Unorm UV), exposing MTLTexture
 * handles through mediab_vt_mtl_plane() for the shared grv compute VIC shader (src/present/vicgrv.lisp ->
 * mtlgrv AIR) with zero CPU frame copy. CPU readback (CVPixelBufferLockBaseAddress) happens lazily in
 * mediab_map() only when host-media-sample or host-media-image requests CPU bytes.
 */
#import <CoreFoundation/CoreFoundation.h>
#import <CoreMedia/CoreMedia.h>
#import <CoreVideo/CoreVideo.h>
#import <VideoToolbox/VideoToolbox.h>
#ifdef CTIL_MEDIA_VT_METAL
#import <Metal/Metal.h>
#include "metal.h"
#endif

#include <stdlib.h>
#include <string.h>

#include "media.h"
#include "medvt_avcc.h"

struct vt_pic {
	CVPixelBufferRef pb;
	int64_t pts;
	uint32_t width;
	uint32_t height;
};

struct vt_stream {
	uint32_t codec;
	CMVideoCodecType cm_codec;
	CMVideoFormatDescriptionRef fmt;
	VTDecompressionSessionRef session;
	struct medvt_h264_state h264;
	/* staging and AVCC conversion buffers */
	uint8_t *in_buf;
	uint32_t in_cap;
	uint8_t *avcc_buf;
	uint32_t avcc_cap;
	/* FIFO display-order queue filled by VT output callback (kVTDecodeFrame_EnableTemporalProcessing) */
	struct vt_pic q[CTIL_MEDIA_SLOTS];
	uint32_t q_len;
	/* currently presented picture (GPU-resident until mediab_map locks it) */
	CVPixelBufferRef cur_pb;
	int64_t cur_pts;
	uint8_t mapped;
#ifdef CTIL_MEDIA_VT_METAL
	CVMetalTextureRef mtl_plane[2];
#endif
	int32_t last_err;
};

static struct vt_stream vt_streams[CTIL_MEDIA_MAX];
#ifdef CTIL_MEDIA_VT_METAL
static CVMetalTextureCacheRef vt_mtl_cache;
static uint64_t vt_mtl_dev_u;
#endif

/* Codec dispatch table: H.264 active in Slice 1; HEVC/VP9/AV1 planned for Slice 2. */
static CMVideoCodecType vt_codec_type(uint32_t codec)
{
	switch (codec) {
	case CTIL_MEDIA_H264:
		return kCMVideoCodecType_H264;
	case CTIL_MEDIA_VP9:
		/* Slice 2: strip CTIL_MEDIA_NVDEC_VP9_HDR ("SNXV") + VP9 CMFormatDescription */
		return 0;
	default:
		return 0;
	}
}

static void vt_release_cur(uint32_t h)
{
	struct vt_stream *v = &vt_streams[h];
	struct ctil_media_state *s = &CTIL_N(media);
#ifdef CTIL_MEDIA_VT_METAL
	for (int p = 0; p < 2; p++) {
		if (v->mtl_plane[p]) {
			CFRelease(v->mtl_plane[p]);
			v->mtl_plane[p] = NULL;
		}
	}
#endif
	if (v->cur_pb) {
		if (v->mapped) {
			CVPixelBufferUnlockBaseAddress(v->cur_pb, kCVPixelBufferLock_ReadOnly);
			v->mapped = 0;
		}
		CVPixelBufferRelease(v->cur_pb);
		v->cur_pb = NULL;
	}
#ifdef CTIL_MEDIA_VT_METAL
	if (vt_mtl_cache)
		CVMetalTextureCacheFlush(vt_mtl_cache, 0);
#endif
	s->plane[0][h] = NULL;
	s->plane[1][h] = NULL;
	s->pitch[0][h] = 0;
	s->pitch[1][h] = 0;
}

static void vt_destroy_session(struct vt_stream *v)
{
	if (v->session) {
		VTDecompressionSessionWaitForAsynchronousFrames(v->session);
		VTDecompressionSessionInvalidate(v->session);
		CFRelease(v->session);
		v->session = NULL;
	}
	if (v->fmt) {
		CFRelease(v->fmt);
		v->fmt = NULL;
	}
}

static void vt_output_cb(void *refcon, void *src_refcon, OSStatus status, VTDecodeInfoFlags info_flags,
			 CVImageBufferRef image_buf, CMTime pts, CMTime duration)
{
	struct vt_stream *v = (struct vt_stream *)refcon;
	(void)info_flags;
	(void)pts;
	(void)duration;
	if (status != noErr || !image_buf) {
		if (status != noErr)
			v->last_err = (int32_t)status;
		return;
	}
	if (v->q_len >= CTIL_MEDIA_SLOTS) {
		/* drop oldest frame if guest never drained */
		CVPixelBufferRelease(v->q[0].pb);
		memmove(&v->q[0], &v->q[1], (size_t)(v->q_len - 1u) * sizeof(v->q[0]));
		v->q_len--;
	}
	/* Append FIFO: VT emits frames in display order when kVTDecodeFrame_EnableTemporalProcessing is set. */
	uint32_t bw = (uint32_t)CVPixelBufferGetWidth(image_buf);
	uint32_t bh = (uint32_t)CVPixelBufferGetHeight(image_buf);
	uint32_t fw = (v->h264.width && v->h264.width <= bw) ? v->h264.width : bw;
	uint32_t fh = (v->h264.height && v->h264.height <= bh) ? v->h264.height : bh;
	v->q[v->q_len].pb = CVPixelBufferRetain(image_buf);
	v->q[v->q_len].pts = (int64_t)(uintptr_t)src_refcon;
	v->q[v->q_len].width = fw;
	v->q[v->q_len].height = fh;
	v->q_len++;
}

static int vt_ensure_session(struct vt_stream *v)
{
	if (v->session && !v->h264.session_dirty)
		return 0;
	if (!v->h264.has_sps || !v->h264.has_pps)
		return -1;

	if (v->session) {
		vt_destroy_session(v);
		for (uint32_t i = 0; i < v->q_len; i++)
			CVPixelBufferRelease(v->q[i].pb);
		v->q_len = 0;
	}

	const uint8_t *ps_ptrs[2] = {v->h264.sps, v->h264.pps};
	size_t ps_sizes[2] = {v->h264.sps_len, v->h264.pps_len};
	OSStatus st = CMVideoFormatDescriptionCreateFromH264ParameterSets(
		kCFAllocatorDefault, 2, ps_ptrs, ps_sizes, 4, &v->fmt);
	if (st != noErr || !v->fmt)
		return -1;

	OSType pixfmt = v->h264.range == MEDVT_RANGE_FULL
				? kCVPixelFormatType_420YpCbCr8BiPlanarFullRange
				: kCVPixelFormatType_420YpCbCr8BiPlanarVideoRange;
	int32_t pixfmt_i32 = (int32_t)pixfmt;
	CFNumberRef cf_pixfmt = CFNumberCreate(kCFAllocatorDefault, kCFNumberSInt32Type, &pixfmt_i32);
	CFDictionaryRef empty_iosurf = CFDictionaryCreate(kCFAllocatorDefault, NULL, NULL, 0,
							  &kCFTypeDictionaryKeyCallBacks,
							  &kCFTypeDictionaryValueCallBacks);
	if (!cf_pixfmt || !empty_iosurf) {
		if (cf_pixfmt)
			CFRelease(cf_pixfmt);
		if (empty_iosurf)
			CFRelease(empty_iosurf);
		vt_destroy_session(v);
		return -1;
	}
	const void *dst_keys[3] = {
		kCVPixelBufferPixelFormatTypeKey,
		kCVPixelBufferIOSurfacePropertiesKey,
		kCVPixelBufferMetalCompatibilityKey,
	};
	const void *dst_vals[3] = {
		cf_pixfmt,
		empty_iosurf,
		kCFBooleanTrue,
	};
	CFDictionaryRef dst_attrs = CFDictionaryCreate(kCFAllocatorDefault, dst_keys, dst_vals, 3,
						       &kCFTypeDictionaryKeyCallBacks,
						       &kCFTypeDictionaryValueCallBacks);
	CFRelease(cf_pixfmt);
	CFRelease(empty_iosurf);

	const void *dec_keys[1] = {
		kVTVideoDecoderSpecification_EnableHardwareAcceleratedVideoDecoder,
	};
	const void *dec_vals[1] = {
		kCFBooleanTrue,
	};
	CFDictionaryRef dec_spec = CFDictionaryCreate(kCFAllocatorDefault, dec_keys, dec_vals, 1,
						      &kCFTypeDictionaryKeyCallBacks,
						      &kCFTypeDictionaryValueCallBacks);
	if (!dst_attrs || !dec_spec) {
		if (dst_attrs)
			CFRelease(dst_attrs);
		if (dec_spec)
			CFRelease(dec_spec);
		vt_destroy_session(v);
		return -1;
	}

	VTDecompressionOutputCallbackRecord cb = {vt_output_cb, v};
	st = VTDecompressionSessionCreate(kCFAllocatorDefault, v->fmt, dec_spec, dst_attrs, &cb, &v->session);
	CFRelease(dec_spec);
	CFRelease(dst_attrs);
	if (st != noErr || !v->session) {
		vt_destroy_session(v);
		return -1;
	}
	v->h264.session_dirty = 0;
	return 0;
}

#ifdef CTIL_MEDIA_VT_METAL
static void vt_bind_metal(uint32_t h)
{
	struct vt_stream *v = &vt_streams[h];
	if (!v->cur_pb)
		return;
	uint64_t dev_u = CTIL_N(host_mtlp_device)();
	if (!dev_u)
		return;
	if (vt_mtl_cache && vt_mtl_dev_u != dev_u) {
		CVMetalTextureCacheFlush(vt_mtl_cache, 0);
		CFRelease(vt_mtl_cache);
		vt_mtl_cache = NULL;
		vt_mtl_dev_u = 0;
	}
	if (!vt_mtl_cache) {
		id<MTLDevice> dev = (id<MTLDevice>)(uintptr_t)dev_u;
		if (CVMetalTextureCacheCreate(kCFAllocatorDefault, NULL, dev, NULL, &vt_mtl_cache) != kCVReturnSuccess) {
			vt_mtl_cache = NULL;
			return;
		}
		vt_mtl_dev_u = dev_u;
	}
	size_t yw = CVPixelBufferGetWidthOfPlane(v->cur_pb, 0);
	size_t yh = CVPixelBufferGetHeightOfPlane(v->cur_pb, 0);
	size_t cw = CVPixelBufferGetWidthOfPlane(v->cur_pb, 1);
	size_t ch = CVPixelBufferGetHeightOfPlane(v->cur_pb, 1);
	CVReturn cr = CVMetalTextureCacheCreateTextureFromImage(kCFAllocatorDefault, vt_mtl_cache, v->cur_pb, NULL,
								MTLPixelFormatR8Unorm, yw, yh, 0, &v->mtl_plane[0]);
	if (cr != kCVReturnSuccess || !v->mtl_plane[0]) {
		v->mtl_plane[0] = NULL;
		return;
	}
	cr = CVMetalTextureCacheCreateTextureFromImage(kCFAllocatorDefault, vt_mtl_cache, v->cur_pb, NULL,
						       MTLPixelFormatRG8Unorm, cw, ch, 1, &v->mtl_plane[1]);
	if (cr != kCVReturnSuccess || !v->mtl_plane[1]) {
		CFRelease(v->mtl_plane[0]);
		v->mtl_plane[0] = NULL;
		v->mtl_plane[1] = NULL;
		return;
	}
}

/* Return the GPU-resident id<MTLTexture> (plane 0 = R8Unorm Y, plane 1 = RG8Unorm UV) for the shared grv
 * compute VIC shader (src/present/vicgrv.lisp -> mtlgrv AIR), or 0 if unavailable. */
uint64_t CTIL_N(mediab_vt_mtl_plane)(uint32_t h, uint32_t plane)
{
	if (h >= CTIL_MEDIA_MAX || plane >= 2u || !vt_streams[h].mtl_plane[plane])
		return 0;
	id<MTLTexture> tex = CVMetalTextureGetTexture(vt_streams[h].mtl_plane[plane]);
	return (uint64_t)(uintptr_t)tex;
}
#endif

static void vt_present_front(uint32_t h)
{
	struct vt_stream *v = &vt_streams[h];
	struct ctil_media_state *s = &CTIL_N(media);

	struct vt_pic pic = v->q[0];
	vt_release_cur(h);
	v->cur_pb = pic.pb;
	v->cur_pts = pic.pts;
	if (v->q_len > 1u)
		memmove(&v->q[0], &v->q[1], (size_t)(v->q_len - 1u) * sizeof(v->q[0]));
	v->q_len--;

	s->layout[h] = CTIL_ML_NV12;
	s->color[h] = 2;      /* MEDIA-COLOR-YCBCR */
	s->components[h] = 3;
	s->width[h] = pic.width;
	s->height[h] = pic.height;
	s->siting[h] = v->h264.siting;
	s->range[h] = v->h264.range ? v->h264.range : CTIL_MEDIA_RANGE_LIMITED;
	s->matrix[h] = v->h264.matrix ? v->h264.matrix : CTIL_MEDIA_MATRIX_BT601;
	s->pts[h] = v->cur_pts;
	/* Keep plane[0..1] NULL so the frame stays 100% GPU-resident until mediab_map() is called on demand. */
	s->plane[0][h] = NULL;
	s->plane[1][h] = NULL;
	s->pitch[0][h] = (int32_t)CVPixelBufferGetBytesPerRowOfPlane(v->cur_pb, 0);
	s->pitch[1][h] = (int32_t)CVPixelBufferGetBytesPerRowOfPlane(v->cur_pb, 1);
#ifdef CTIL_MEDIA_VT_METAL
	vt_bind_metal(h);
#endif
}

/* On-demand CPU readback: called by media.c only when host-media-sample, media_plain, or media_to_target needs
 * CPU plane pointers. Never called on the GPU-native Metal VIC path. Returns 0 on success, < 0 on failure. */
int32_t CTIL_N(mediab_map)(uint32_t h)
{
	struct vt_stream *v = &vt_streams[h];
	struct ctil_media_state *s = &CTIL_N(media);
	if (h >= CTIL_MEDIA_MAX || !v->cur_pb)
		return -1;
	if (v->mapped)
		return (s->plane[0][h] && s->plane[1][h]) ? 0 : -1;
	if (CVPixelBufferLockBaseAddress(v->cur_pb, kCVPixelBufferLock_ReadOnly) != kCVReturnSuccess)
		return -1;
	const uint8_t *p0 = (const uint8_t *)CVPixelBufferGetBaseAddressOfPlane(v->cur_pb, 0);
	const uint8_t *p1 = (const uint8_t *)CVPixelBufferGetBaseAddressOfPlane(v->cur_pb, 1);
	if (!p0 || !p1) {
		CVPixelBufferUnlockBaseAddress(v->cur_pb, kCVPixelBufferLock_ReadOnly);
		return -1;
	}
	v->mapped = 1;
	s->plane[0][h] = p0;
	s->plane[1][h] = p1;
	s->pitch[0][h] = (int32_t)CVPixelBufferGetBytesPerRowOfPlane(v->cur_pb, 0);
	s->pitch[1][h] = (int32_t)CVPixelBufferGetBytesPerRowOfPlane(v->cur_pb, 1);
	return 0;
}

int32_t CTIL_N(mediab_open)(uint32_t h, uint32_t codec, const uint8_t *extra, uint32_t n, uint32_t align,
			    uint32_t channels, uint32_t rate)
{
	CMVideoCodecType cm_codec = vt_codec_type(codec);
	struct vt_stream *v = &vt_streams[h];
	(void)align;
	(void)channels;
	(void)rate;

	if (!cm_codec || !VTIsHardwareDecodeSupported(cm_codec))
		return CTIL_MEDIA_UNBUILT;

	memset(v, 0, sizeof(*v));
	v->codec = codec;
	v->cm_codec = cm_codec;
	medvt_h264_reset(&v->h264);
	CTIL_N(media).kind[h] = CTIL_MEDIA_KIND_PICTURE;
	CTIL_N(media).threads[h] = 1;

	/* Optional Annex-B extradata containing SPS/PPS */
	if (extra && n > 0 && codec == CTIL_MEDIA_H264) {
		uint32_t dummy_len = 0, dummy_vcl = 0;
		(void)medvt_h264_annexb_to_avcc(&v->h264, extra, n, NULL, 0, &dummy_len, &dummy_vcl);
	}
	return 0;
}

void CTIL_N(mediab_close)(uint32_t h)
{
	struct vt_stream *v = &vt_streams[h];
	/* Wait + invalidate + release session BEFORE draining v->q and releasing cur_pb. */
	vt_destroy_session(v);
	for (uint32_t i = 0; i < v->q_len; i++)
		CVPixelBufferRelease(v->q[i].pb);
	v->q_len = 0;
	vt_release_cur(h);
#ifdef CTIL_MEDIA_VT_METAL
	if (vt_mtl_cache)
		CVMetalTextureCacheFlush(vt_mtl_cache, 0);
#endif
	free(v->in_buf);
	free(v->avcc_buf);
	memset(v, 0, sizeof(*v));
	CTIL_N(media).in[h] = NULL;
	CTIL_N(media).in_size[h] = 0;
}

uint8_t *CTIL_N(mediab_room)(uint32_t h, uint32_t n)
{
	struct vt_stream *v = &vt_streams[h];
	uint32_t need = n + CTIL_MEDIA_PAD;
	if (need > v->in_cap) {
		uint32_t cap = v->in_cap ? v->in_cap : 65536u;
		while (cap < need)
			cap = cap > (CTIL_MEDIA_IN_MAX >> 1) ? (CTIL_MEDIA_IN_MAX + CTIL_MEDIA_PAD) : cap * 2u;
		uint8_t *nb = (uint8_t *)realloc(v->in_buf, cap);
		if (!nb)
			return NULL;
		if (v->in_buf)
			ctil_media_count(h, CTIL_MEDIA_COPY_GROW, v->in_cap);
		v->in_buf = nb;
		v->in_cap = cap;
	}
	CTIL_N(media).in[h] = v->in_buf;
	CTIL_N(media).in_size[h] = n;
	return v->in_buf;
}

int32_t CTIL_N(mediab_decode)(uint32_t h, uint32_t n)
{
	struct vt_stream *v = &vt_streams[h];
	struct ctil_media_state *s = &CTIL_N(media);
	uint32_t avcc_need = n + (n / 3u) + 256u;
	uint32_t avcc_len = 0, vcl_nals = 0;

	if (v->codec != CTIL_MEDIA_H264)
		return CTIL_MEDIA_UNBUILT;

	if (avcc_need > v->avcc_cap) {
		uint8_t *nb = (uint8_t *)realloc(v->avcc_buf, avcc_need);
		if (!nb)
			return CTIL_MEDIA_INVALID;
		v->avcc_buf = nb;
		v->avcc_cap = avcc_need;
	}

	int r = medvt_h264_annexb_to_avcc(&v->h264, v->in_buf, n, v->avcc_buf, v->avcc_cap, &avcc_len, &vcl_nals);
	if (r < 0)
		return CTIL_MEDIA_INVALID;
	if (vcl_nals == 0 || avcc_len == 0)
		return 0; /* parameter-set-only packet */
	if (vt_ensure_session(v) < 0)
		return CTIL_MEDIA_INVALID;

	CMBlockBufferRef block = NULL;
	OSStatus st = CMBlockBufferCreateWithMemoryBlock(kCFAllocatorDefault, NULL, avcc_len, kCFAllocatorDefault,
							 NULL, 0, avcc_len, 0, &block);
	if (st != noErr || !block)
		return CTIL_MEDIA_INVALID;
	st = CMBlockBufferReplaceDataBytes(v->avcc_buf, block, 0, avcc_len);
	if (st != noErr) {
		CFRelease(block);
		return CTIL_MEDIA_INVALID;
	}

	CMSampleTimingInfo timing;
	timing.duration = kCMTimeInvalid;
	timing.presentationTimeStamp = CMTimeMake((int64_t)s->packets[h], 90000);
	timing.decodeTimeStamp = kCMTimeInvalid;
	size_t sample_size = avcc_len;
	CMSampleBufferRef sample = NULL;
	st = CMSampleBufferCreateReady(kCFAllocatorDefault, block, v->fmt, 1, 1, &timing, 1, &sample_size, &sample);
	CFRelease(block);
	if (st != noErr || !sample)
		return CTIL_MEDIA_INVALID;

	v->last_err = 0;
	/* Synchronous decode (no EnableAsynchronousDecompression) with temporal processing enabled so VT
	 * invokes vt_output_cb on the calling thread and handles B-frame POC reordering cleanly. */
	VTDecodeFrameFlags flags = kVTDecodeFrame_EnableTemporalProcessing;
	VTDecodeInfoFlags out_flags = 0;
	st = VTDecompressionSessionDecodeFrame(v->session, sample, flags, (void *)(uintptr_t)s->packets[h], &out_flags);
	CFRelease(sample);
	if (st != noErr || v->last_err != 0)
		return CTIL_MEDIA_INVALID;

	if (v->q_len > 0) {
		vt_present_front(h);
		return 1;
	}
	return 0;
}

int32_t CTIL_N(mediab_flush)(uint32_t h)
{
	struct vt_stream *v = &vt_streams[h];
	struct ctil_media_state *s = &CTIL_N(media);
	if (!v->session)
		return 0;
	if (!s->draining[h]) {
		VTDecompressionSessionFinishDelayedFrames(v->session);
		VTDecompressionSessionWaitForAsynchronousFrames(v->session);
	}
	if (v->q_len > 0) {
		vt_present_front(h);
		return 1;
	}
	vt_release_cur(h);
	return 0;
}

static inline uint8_t vt_clamp8(int v)
{
	return (uint8_t)(v < 0 ? 0 : v > 255 ? 255 : v);
}

int32_t CTIL_N(mediab_convert)(uint32_t h, uint8_t *dst, uint32_t pitch, uint32_t format)
{
	struct ctil_media_state *s = &CTIL_N(media);
	if (CTIL_N(mediab_map)(h) < 0 || !s->plane[0][h] || !s->plane[1][h])
		return CTIL_MEDIA_INVALID;

	uint32_t w = s->width[h], hgt = s->height[h];
	const uint8_t *yp = s->plane[0][h], *uvp = s->plane[1][h];
	int32_t ypitch = s->pitch[0][h], uvpitch = s->pitch[1][h];
	int full = (s->range[h] == CTIL_MEDIA_RANGE_FULL);
	int rv, gu, gv, bu;
	if (s->matrix[h] == CTIL_MEDIA_MATRIX_BT709) {
		rv = full ? 403 : 459;
		gu = full ? 48 : 55;
		gv = full ? 120 : 136;
		bu = full ? 475 : 541;
	} else if (s->matrix[h] == CTIL_MEDIA_MATRIX_BT2020) {
		rv = full ? 377 : 430;
		gu = full ? 42 : 48;
		gv = full ? 146 : 167;
		bu = full ? 482 : 548;
	} else { /* BT.601 default */
		rv = full ? 359 : 409;
		gu = full ? 88 : 100;
		gv = full ? 183 : 208;
		bu = full ? 454 : 516;
	}

	for (uint32_t y = 0; y < hgt; y++) {
		uint8_t *row = dst + (size_t)y * pitch;
		const uint8_t *yr = yp + (ptrdiff_t)y * ypitch;
		const uint8_t *uvr = uvp + (ptrdiff_t)(y >> 1) * uvpitch;
		for (uint32_t x = 0; x < w; x++) {
			int Y = yr[x];
			if (format == 4) { /* MEDIA-PIXEL-GREY */
				row[x] = full ? (uint8_t)Y : vt_clamp8(((Y - 16) * 298 + 128) >> 8);
				continue;
			}
			int U = (int)uvr[(x & ~1u) + 0] - 128;
			int V = (int)uvr[(x & ~1u) + 1] - 128;
			int C = full ? (Y << 8) : ((Y - 16) * 298);
			int R = vt_clamp8((C + rv * V + 128) >> 8);
			int G = vt_clamp8((C - gu * U - gv * V + 128) >> 8);
			int B = vt_clamp8((C + bu * U + 128) >> 8);
			if (format == 1) { /* ARGB */
				row[x * 4 + 0] = 255;
				row[x * 4 + 1] = (uint8_t)R;
				row[x * 4 + 2] = (uint8_t)G;
				row[x * 4 + 3] = (uint8_t)B;
			} else if (format == 2) { /* RGBA */
				row[x * 4 + 0] = (uint8_t)R;
				row[x * 4 + 1] = (uint8_t)G;
				row[x * 4 + 2] = (uint8_t)B;
				row[x * 4 + 3] = 255;
			} else { /* RGB */
				row[x * 3 + 0] = (uint8_t)R;
				row[x * 3 + 1] = (uint8_t)G;
				row[x * 3 + 2] = (uint8_t)B;
			}
		}
	}
	return 0;
}
