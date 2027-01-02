/* medvt.m - Apple VideoToolbox (VTDecompressionSession) -> Metal (CVMetalTextureCache) GPU-native NV12
 * hardware video decode back end (XSPE_MEDIA_HOST=vt, Objective-C MRC with -fno-objc-arc).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * UNVERIFIED on Apple Silicon HW (developed and unit-tested on Windows; pure-C99 Annex-B->AVCC framing in
 * medvt_avcc.h is verified cross-platform by tests/media/vt_avcc.c, while VTDecompressionSession +
 * CVMetalTextureCache execution on macOS/iOS Apple Silicon awaits live hardware verification).
 *
 * Zero FFmpeg required for H.264 / H.265 / VP9 / AV1 HW decode (Slice 3, UNVERIFIED on Apple Silicon HW):
 * H.264 Annex-B -> AVCC framing and SPS/PPS extraction use derived mfmt.h parsers (medvt_avcc.h);
 * H.265 (kCMVideoCodecType_HEVC) extracts Annex-B VPS/SPS/PPS for CMVideoFormatDescriptionCreateFromHEVCParameterSets;
 * VP9 (kCMVideoCodecType_VP9) strips optional CTIL_MEDIA_NVDEC_VP9_HDR ("SNXV") and parses uncompressed header;
 * AV1 (kCMVideoCodecType_AV1) parses OBUs/sequence/frame headers via derived mfmt.h (src/lib/mediafmt/av1.lisp)
 * and builds the ISO BMFF av1C configuration atom. Unsupported codecs, >8-bit, or non-4:2:0 profiles cleanly
 * answer CTIL_MEDIA_UNBUILT so callers fall back seamlessly to XSPE_MEDIA_HOST=lisp or ffmpeg.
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
#include "mfmt.h"

/* SDK guards for older macOS/iOS SDKs that predate VP9/AV1 FourCC constants. */
#ifndef kCMVideoCodecType_HEVC
#define kCMVideoCodecType_HEVC ((CMVideoCodecType)0x68766331u) /* 'hvc1' */
#endif
#ifndef kCMVideoCodecType_VP9
#define kCMVideoCodecType_VP9 ((CMVideoCodecType)0x76703039u)  /* 'vp09' */
#endif
#ifndef kCMVideoCodecType_AV1
#define kCMVideoCodecType_AV1 ((CMVideoCodecType)0x61763031u)  /* 'av01' */
#endif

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
	/* HEVC VPS/SPS/PPS parameter sets (UNVERIFIED on Apple Silicon HW) */
	uint8_t vps[256], hevc_sps[256], hevc_pps[256];
	uint32_t vps_len, hevc_sps_len, hevc_pps_len;
	/* AV1 sequence header & av1C atom (derived mfmt.h, UNVERIFIED on Apple Silicon HW) */
	struct mfmt_av1_seq_header av1_sh;
	uint8_t av1c[260];
	uint32_t av1c_len;
	uint8_t has_av1_seq;
	/* Generalized active picture dimensions & color metadata across H.264/H.265/VP9/AV1 */
	uint32_t width, height;
	uint8_t siting, range, matrix;
	uint8_t session_dirty;
	/* staging and AVCC/HVCC conversion buffers */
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

/* Codec dispatch table: H.264, HEVC, VP9, and AV1 (UNVERIFIED on Apple Silicon HW). */
static CMVideoCodecType vt_codec_type(uint32_t codec)
{
	switch (codec) {
	case CTIL_MEDIA_H264:
		return kCMVideoCodecType_H264;
	case CTIL_MEDIA_H265:
		return kCMVideoCodecType_HEVC;
	case CTIL_MEDIA_VP9:
		return kCMVideoCodecType_VP9;
	case CTIL_MEDIA_AV1:
		return kCMVideoCodecType_AV1;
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
	uint32_t fw = (v->width && v->width <= bw) ? v->width : bw;
	uint32_t fh = (v->height && v->height <= bh) ? v->height : bh;
	v->q[v->q_len].pb = CVPixelBufferRetain(image_buf);
	v->q[v->q_len].pts = (int64_t)(uintptr_t)src_refcon;
	v->q[v->q_len].width = fw;
	v->q[v->q_len].height = fh;
	v->q_len++;
}

static int vt_ensure_session(struct vt_stream *v)
{
	if (v->codec == CTIL_MEDIA_H264 && v->h264.session_dirty)
		v->session_dirty = 1;
	if (v->session && !v->session_dirty)
		return 0;

	if (v->session) {
		vt_destroy_session(v);
		for (uint32_t i = 0; i < v->q_len; i++)
			CVPixelBufferRelease(v->q[i].pb);
		v->q_len = 0;
	}

	OSStatus st = paramErr;
	if (v->codec == CTIL_MEDIA_H264) {
		if (!v->h264.has_sps || !v->h264.has_pps)
			return -1;
		const uint8_t *ps_ptrs[2] = {v->h264.sps, v->h264.pps};
		size_t ps_sizes[2] = {v->h264.sps_len, v->h264.pps_len};
		st = CMVideoFormatDescriptionCreateFromH264ParameterSets(
			kCFAllocatorDefault, 2, ps_ptrs, ps_sizes, 4, &v->fmt);
	} else if (v->codec == CTIL_MEDIA_H265) {
		if (!v->vps_len || !v->hevc_sps_len || !v->hevc_pps_len)
			return -1;
		const uint8_t *ps_ptrs[3] = {v->vps, v->hevc_sps, v->hevc_pps};
		size_t ps_sizes[3] = {v->vps_len, v->hevc_sps_len, v->hevc_pps_len};
		if (@available(macOS 10.13, iOS 11.0, *)) {
			st = CMVideoFormatDescriptionCreateFromHEVCParameterSets(
				kCFAllocatorDefault, 3, ps_ptrs, ps_sizes, 4, NULL, &v->fmt);
		} else {
			return -1;
		}
	} else if (v->codec == CTIL_MEDIA_VP9) {
		if (!v->width || !v->height)
			return -1;
		st = CMVideoFormatDescriptionCreate(kCFAllocatorDefault, v->cm_codec, (int32_t)v->width,
						    (int32_t)v->height, NULL, &v->fmt);
	} else if (v->codec == CTIL_MEDIA_AV1) {
		if (!v->has_av1_seq || !v->av1c_len || !v->width || !v->height)
			return -1;
		CFDataRef cf_av1c = CFDataCreate(kCFAllocatorDefault, v->av1c, (CFIndex)v->av1c_len);
		if (!cf_av1c)
			return -1;
		const void *akeys[1] = {CFSTR("av1C")};
		const void *avals[1] = {cf_av1c};
		CFDictionaryRef atoms = CFDictionaryCreate(kCFAllocatorDefault, akeys, avals, 1,
							   &kCFTypeDictionaryKeyCallBacks,
							   &kCFTypeDictionaryValueCallBacks);
		CFRelease(cf_av1c);
		if (!atoms)
			return -1;
		const void *ekeys[1] = {kCMFormatDescriptionExtension_SampleDescriptionExtensionAtoms};
		const void *evals[1] = {atoms};
		CFDictionaryRef exts = CFDictionaryCreate(kCFAllocatorDefault, ekeys, evals, 1,
							  &kCFTypeDictionaryKeyCallBacks,
							  &kCFTypeDictionaryValueCallBacks);
		CFRelease(atoms);
		if (!exts)
			return -1;
		st = CMVideoFormatDescriptionCreate(kCFAllocatorDefault, v->cm_codec, (int32_t)v->width,
						    (int32_t)v->height, exts, &v->fmt);
		CFRelease(exts);
	}
	if (st != noErr || !v->fmt)
		return -1;

	OSType pixfmt = v->range == CTIL_MEDIA_RANGE_FULL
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
	v->session_dirty = 0;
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
	s->siting[h] = v->siting;
	s->range[h] = v->range ? v->range : CTIL_MEDIA_RANGE_LIMITED;
	s->matrix[h] = v->matrix ? v->matrix : CTIL_MEDIA_MATRIX_BT601;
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
	(void)channels;
	(void)rate;

	/* align == 1 selects decode-order NVDEC VP9 streams ("SNXV") carrying an external
	 * 0xEA0-byte probability table unsupported by VideoToolbox; decline so :media-hw
	 * falls back to the software VP9 decoder. */
	if (codec == CTIL_MEDIA_VP9 && align == 1u)
		return CTIL_MEDIA_UNBUILT;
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

/* Parse HEVC SPS RBSP (ITU-T H.265 7.3.2.2.1): validate 8-bit 4:2:0 and extract cropped width/height.
 * Returns 0 on valid 8-bit 4:2:0, CTIL_MEDIA_UNBUILT for >8-bit / non-4:2:0, CTIL_MEDIA_INVALID on syntax error.
 * UNVERIFIED on Apple Silicon HW. */
static int32_t vt_hevc_parse_sps(struct vt_stream *v, const uint8_t *nal, uint32_t len)
{
	uint8_t rbsp[256];
	uint32_t rn, max_sub, i, chroma_fmt, pw, ph, bdl, bdc;
	uint8_t sub_prof[8], sub_lvl[8];
	struct mfmt_bits b;

	if (len <= 2u || len - 2u > sizeof(rbsp))
		return CTIL_MEDIA_INVALID;
	rn = mfmt_h264_nal_unit_unescape(nal + 2u, len - 2u, rbsp);
	b.p = rbsp;
	b.n = (uint64_t)rn * 8u;
	b.at = 0;
	b.err = 0;
	b.r = 0;
	b.ext = NULL;

	(void)mfmt_u(&b, 4);        /* sps_video_parameter_set_id */
	max_sub = mfmt_u(&b, 3);    /* sps_max_sub_layers_minus1 */
	(void)mfmt_u(&b, 1);        /* sps_temporal_id_nesting_flag */
	if (max_sub >= 7u)
		return CTIL_MEDIA_INVALID;
	/* profile_tier_level(1, max_sub): 96 bits of general profile/tier/level */
	(void)mfmt_u(&b, 32);
	(void)mfmt_u(&b, 32);
	(void)mfmt_u(&b, 32);
	memset(sub_prof, 0, sizeof sub_prof);
	memset(sub_lvl, 0, sizeof sub_lvl);
	for (i = 0; i < max_sub; i++) {
		sub_prof[i] = (uint8_t)mfmt_u(&b, 1);
		sub_lvl[i] = (uint8_t)mfmt_u(&b, 1);
	}
	if (max_sub > 0u) {
		for (i = max_sub; i < 8u; i++)
			(void)mfmt_u(&b, 2);
	}
	for (i = 0; i < max_sub; i++) {
		if (sub_prof[i]) {
			(void)mfmt_u(&b, 32);
			(void)mfmt_u(&b, 32);
			(void)mfmt_u(&b, 24);
		}
		if (sub_lvl[i])
			(void)mfmt_u(&b, 8);
	}
	(void)mfmt_ue(&b);           /* sps_seq_parameter_set_id */
	chroma_fmt = mfmt_ue(&b);
	if (b.err)
		return CTIL_MEDIA_INVALID;
	if (chroma_fmt != 1u)
		return CTIL_MEDIA_UNBUILT; /* Neon Guard #2: 4:2:0 only */
	pw = mfmt_ue(&b);
	ph = mfmt_ue(&b);
	if (mfmt_u(&b, 1)) {         /* conformance_window_flag */
		uint32_t cl = mfmt_ue(&b), cr = mfmt_ue(&b), ct = mfmt_ue(&b), cb = mfmt_ue(&b);
		uint32_t dx = 2u * (cl + cr), dy = 2u * (ct + cb);
		if (dx < pw && dy < ph) {
			pw -= dx;
			ph -= dy;
		}
	}
	bdl = mfmt_ue(&b);
	bdc = mfmt_ue(&b);
	if (b.err)
		return CTIL_MEDIA_INVALID;
	if (bdl != 0u || bdc != 0u)
		return CTIL_MEDIA_UNBUILT; /* Neon Guard #2: 8-bit only */
	if (pw > 0u && ph > 0u) {
		v->width = pw;
		v->height = ph;
	}
	return 0;
}

/* Minimal Annex-B -> HVCC (4-byte length prefix) + VPS/SPS/PPS extractor for HEVC (UNVERIFIED on Apple Silicon HW). */
static int32_t vt_hevc_annexb_to_hvcc(struct vt_stream *v, const uint8_t *src, uint32_t n,
				      uint8_t *dst, uint32_t dst_cap, uint32_t *out_len, uint32_t *out_vcl)
{
	uint32_t at = 0, unit = 0, ulen = 0, pos = 0, vcl = 0;
	while (mfmt_h264_annexb_next(src, n, &at, &unit, &ulen)) {
		uint32_t ntype;
		if (ulen < 2u)
			continue;
		ntype = (src[unit] >> 1) & 0x3Fu;
		if (ntype == 32u && ulen <= sizeof(v->vps)) {
			if (ulen != v->vps_len || memcmp(v->vps, src + unit, ulen) != 0) {
				memcpy(v->vps, src + unit, ulen);
				v->vps_len = ulen;
				v->session_dirty = 1;
			}
		} else if (ntype == 33u && ulen <= sizeof(v->hevc_sps)) {
			int32_t sr = vt_hevc_parse_sps(v, src + unit, ulen);
			if (sr < 0)
				return sr;
			if (ulen != v->hevc_sps_len || memcmp(v->hevc_sps, src + unit, ulen) != 0) {
				memcpy(v->hevc_sps, src + unit, ulen);
				v->hevc_sps_len = ulen;
				v->session_dirty = 1;
			}
		} else if (ntype == 34u && ulen <= sizeof(v->hevc_pps)) {
			if (ulen != v->hevc_pps_len || memcmp(v->hevc_pps, src + unit, ulen) != 0) {
				memcpy(v->hevc_pps, src + unit, ulen);
				v->hevc_pps_len = ulen;
				v->session_dirty = 1;
			}
		} else if (ntype <= 31u) {
			if (dst) {
				if (pos + 4u + ulen > dst_cap)
					return CTIL_MEDIA_INVALID;
				dst[pos + 0] = (uint8_t)(ulen >> 24);
				dst[pos + 1] = (uint8_t)(ulen >> 16);
				dst[pos + 2] = (uint8_t)(ulen >> 8);
				dst[pos + 3] = (uint8_t)(ulen);
				memcpy(dst + pos + 4u, src + unit, ulen);
			}
			pos += 4u + ulen;
			vcl++;
		}
	}
	*out_len = pos;
	*out_vcl = vcl;
	return 0;
}

/* Parse VP9 uncompressed header (profile/bitdepth/dims/color); returns CTIL_MEDIA_UNBUILT for >8-bit / non-4:2:0. */
static int32_t vt_vp9_prepare(struct vt_stream *v, const uint8_t **pbuf, uint32_t *plen)
{
	const uint8_t *p = *pbuf;
	uint32_t n = *plen;
	uint32_t b0, prof, show_ex, kf, bit_pos;
	if (n >= CTIL_MEDIA_NVDEC_VP9_HDR) {
		uint32_t mag = (uint32_t)p[0] | ((uint32_t)p[1] << 8) | ((uint32_t)p[2] << 16) | ((uint32_t)p[3] << 24);
		if (mag == CTIL_MEDIA_NVDEC_VP9_MAGIC) {
			p += CTIL_MEDIA_NVDEC_VP9_HDR;
			n -= CTIL_MEDIA_NVDEC_VP9_HDR;
		}
	}
	if (n < 1u)
		return CTIL_MEDIA_INVALID;
	b0 = p[0];
	if ((b0 >> 6) != 2u)
		return CTIL_MEDIA_INVALID;
	prof = ((b0 >> 5) & 1u) | (((b0 >> 4) & 1u) << 1);
	if (prof != 0u)
		return CTIL_MEDIA_UNBUILT; /* Neon Guard #2: 8-bit 4:2:0 Profile 0 only */
	show_ex = (b0 >> 3) & 1u;
	if (!show_ex && n < 3u)
		return CTIL_MEDIA_INVALID;
	kf = (b0 >> 2) & 1u;
	if (!show_ex && kf == 0u) {
		/* Keyframe: 3-byte sync 0x49 0x83 0x42 starts at byte 1 */
		if (n < 10u || p[1] != 0x49u || p[2] != 0x83u || p[3] != 0x42u)
			return CTIL_MEDIA_INVALID;
		/* color_config (Profile 0: 3-bit color_space, 1-bit color_range if != 7) */
		uint32_t cs = (p[4] >> 5) & 7u;
		uint32_t cr = (cs != 7u) ? ((p[4] >> 4) & 1u) : 1u;
		bit_pos = (cs != 7u) ? 4u : 3u;
		/* frame_size: 16-bit w-1, 16-bit h-1 starting at byte 4 + bit_pos */
		uint64_t bits = 0;
		for (uint32_t i = 0; i < 6u && (4u + i) < n; i++)
			bits = (bits << 8) | p[4u + i];
		uint32_t shift = 48u - bit_pos;
		uint32_t fw = (uint32_t)(((bits >> (shift - 16u)) & 0xFFFFu) + 1u);
		uint32_t fh = (uint32_t)(((bits >> (shift - 32u)) & 0xFFFFu) + 1u);
		if (fw != v->width || fh != v->height) {
			v->width = fw;
			v->height = fh;
			v->session_dirty = 1;
		}
		v->range = cr ? CTIL_MEDIA_RANGE_FULL : CTIL_MEDIA_RANGE_LIMITED;
		v->matrix = (cs == 2u) ? CTIL_MEDIA_MATRIX_BT709
			  : (cs == 5u) ? CTIL_MEDIA_MATRIX_BT2020 : CTIL_MEDIA_MATRIX_BT601;
		v->siting = CTIL_MEDIA_SITING_LEFT;
	}
	*pbuf = p;
	*plen = n;
	return 0;
}

/* Parse AV1 OBUs via derived mfmt.h and build ISO BMFF av1C atom (UNVERIFIED on Apple Silicon HW). */
static int32_t vt_av1_prepare(struct vt_stream *v, const uint8_t *buf, uint32_t n)
{
	uint32_t at = 0, unit = 0, ulen = 0, otype = 0;
	int have_frame = 0;
	while (1) {
		uint32_t obu_start = at;
		int nr = mfmt_av1_obu_next(buf, n, &at, &unit, &ulen, &otype);
		if (nr < 0)
			return CTIL_MEDIA_INVALID;
		if (nr == 0)
			break;
		if (otype == 1u) { /* OBU_SEQUENCE_HEADER */
			struct mfmt_bits b = {buf + unit, (uint64_t)ulen * 8u, 0, 0, 0, NULL};
			struct mfmt_av1_seq_header sh;
			uint8_t av1c_tmp[260];
			uint32_t raw_len = at - obu_start;
			uint32_t av1c_len = 4u + raw_len;
			memset(&sh, 0, sizeof sh);
			if (mfmt_av1_seq_header(&b, &sh) < 0)
				return CTIL_MEDIA_INVALID;
			/* Neon Guard #2: 8-bit 4:2:0 Profile 0 only */
			if (sh.seq_profile != 0u || sh.cc_bit_depth != 8u || sh.cc_mono_chrome != 0u ||
			    sh.cc_subsampling_x != 1u || sh.cc_subsampling_y != 1u)
				return CTIL_MEDIA_UNBUILT;
			if (av1c_len > sizeof(av1c_tmp))
				return CTIL_MEDIA_INVALID;
			av1c_tmp[0] = 0x81u; /* marker=1, version=1 */
			av1c_tmp[1] = (uint8_t)(((sh.seq_profile & 7u) << 5) | (sh.seq_level_idx_0 & 0x1Fu));
			av1c_tmp[2] = (uint8_t)(((sh.seq_tier_0 & 1u) << 7) | ((sh.cc_high_bitdepth & 1u) << 6) |
						((sh.cc_subsampling_x & 1u) << 3) | ((sh.cc_subsampling_y & 1u) << 2) |
						(sh.cc_chroma_sample_position & 3u));
			av1c_tmp[3] = 0x00u;
			memcpy(av1c_tmp + 4u, buf + obu_start, raw_len);
			if (!v->has_av1_seq || av1c_len != v->av1c_len || memcmp(av1c_tmp, v->av1c, av1c_len) != 0) {
				v->av1_sh = sh;
				v->has_av1_seq = 1;
				memcpy(v->av1c, av1c_tmp, av1c_len);
				v->av1c_len = av1c_len;
				v->width = sh.max_frame_width;
				v->height = sh.max_frame_height;
				v->range = sh.cc_color_range ? CTIL_MEDIA_RANGE_FULL : CTIL_MEDIA_RANGE_LIMITED;
				v->matrix = sh.cc_matrix_coefficients == 1u ? CTIL_MEDIA_MATRIX_BT709
					  : (sh.cc_matrix_coefficients == 9u || sh.cc_matrix_coefficients == 10u)
						? CTIL_MEDIA_MATRIX_BT2020 : CTIL_MEDIA_MATRIX_BT601;
				v->siting = sh.cc_chroma_sample_position == 2u
					  ? CTIL_MEDIA_SITING_TOPLEFT : CTIL_MEDIA_SITING_LEFT;
				v->session_dirty = 1;
			}
		} else if (otype == 3u || otype == 6u) {
			have_frame = 1;
		}
	}
	return have_frame ? 1 : 0;
}

int32_t CTIL_N(mediab_decode)(uint32_t h, uint32_t n)
{
	struct vt_stream *v = &vt_streams[h];
	struct ctil_media_state *s = &CTIL_N(media);
	const uint8_t *payload = v->in_buf;
	uint32_t payload_len = n;

	if (v->codec == CTIL_MEDIA_H264 || v->codec == CTIL_MEDIA_H265) {
		uint32_t avcc_need = n + (n / 3u) + 256u;
		uint32_t avcc_len = 0, vcl_nals = 0;
		int32_t r;
		if (avcc_need > v->avcc_cap) {
			uint8_t *nb = (uint8_t *)realloc(v->avcc_buf, avcc_need);
			if (!nb)
				return CTIL_MEDIA_INVALID;
			v->avcc_buf = nb;
			v->avcc_cap = avcc_need;
		}
		if (v->codec == CTIL_MEDIA_H264) {
			r = medvt_h264_annexb_to_avcc(&v->h264, v->in_buf, n, v->avcc_buf, v->avcc_cap,
						      &avcc_len, &vcl_nals) < 0
				? CTIL_MEDIA_INVALID : 0;
			v->width = v->h264.width;
			v->height = v->h264.height;
			v->siting = v->h264.siting;
			v->range = v->h264.range == MEDVT_RANGE_FULL ? CTIL_MEDIA_RANGE_FULL : CTIL_MEDIA_RANGE_LIMITED;
			v->matrix = v->h264.matrix;
		} else {
			r = vt_hevc_annexb_to_hvcc(v, v->in_buf, n, v->avcc_buf, v->avcc_cap,
						   &avcc_len, &vcl_nals);
		}
		if (r < 0)
			return r;
		if (vcl_nals == 0 || avcc_len == 0)
			return 0; /* parameter-set-only packet */
		payload = v->avcc_buf;
		payload_len = avcc_len;
	} else if (v->codec == CTIL_MEDIA_VP9) {
		int32_t pr = vt_vp9_prepare(v, &payload, &payload_len);
		if (pr < 0)
			return pr;
	} else if (v->codec == CTIL_MEDIA_AV1) {
		int32_t pr = vt_av1_prepare(v, v->in_buf, n);
		if (pr < 0)
			return pr;
		if (pr == 0)
			return 0; /* sequence-header-only TU */
	} else {
		return CTIL_MEDIA_UNBUILT;
	}

	if (vt_ensure_session(v) < 0)
		return CTIL_MEDIA_INVALID;

	CMBlockBufferRef block = NULL;
	OSStatus st = CMBlockBufferCreateWithMemoryBlock(kCFAllocatorDefault, NULL, payload_len, kCFAllocatorDefault,
							 NULL, 0, payload_len, 0, &block);
	if (st != noErr || !block)
		return CTIL_MEDIA_INVALID;
	st = CMBlockBufferReplaceDataBytes(payload, block, 0, payload_len);
	if (st != noErr) {
		CFRelease(block);
		return CTIL_MEDIA_INVALID;
	}

	CMSampleTimingInfo timing;
	timing.duration = kCMTimeInvalid;
	timing.presentationTimeStamp = CMTimeMake((int64_t)s->packets[h], 90000);
	timing.decodeTimeStamp = kCMTimeInvalid;
	size_t sample_size = payload_len;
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
