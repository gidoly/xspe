/* media.h - the abstract media state (src/lib/media.lisp, docs/media.md): streams by handle, their staged input,
 * their output described as data, and the copies each path made.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Not a resolute of its own name: unix/media.c, which every platform build and test compiles, includes media.c
 * and, in a build whose media host (XSPE_MEDIA_HOST, cmake/switch.cmake) is not none, the back end's one file
 * before it (CTIL_MEDIA_FFMPEG: medffm.c; CTIL_MEDIA_I915: medmfx.c), so that media.c calls the back end with no indirection. The none back
 * end is media.c's own: every open answers HOST-MEDIA-UNBUILT, and nothing of a codec library is compiled.
 *
 * The state is a structure of arrays, by handle (a stream: one decoder and what it gave last). The back end
 * writes a decode's output description (its layout, plane pointers and pitches, colour model, chroma siting,
 * range, matrix, timestamp); media.c answers the host-media- interface from it, and a presenter may read the
 * planes in place (docs/media.md, "Copies"): they are the back end's buffers, which stay as they are until the
 * stream's next decode or its close.
 */
#ifndef CTIL_MEDIA_H
#define CTIL_MEDIA_H

#include <stddef.h>
#include <stdint.h>

#include "ctilrt.h"

/* the build's name before XSPE_MEDIA_HOST (XSPE_WITH_FFMPEG's define) */
#if defined(CTIL_HAVE_FFMPEG) && !defined(CTIL_MEDIA_FFMPEG)
#define CTIL_MEDIA_FFMPEG 1
#endif

enum {
	CTIL_MEDIA_MAX = 16,          /* streams */
	CTIL_MEDIA_PLANES = 8,        /* a picture's planes, or a planar audio frame's channels */
	CTIL_MEDIA_PAD = 64,          /* zero bytes after a staged packet: a bit reader's overread (FFmpeg's
	                               * AV_INPUT_BUFFER_PADDING_SIZE) */
	CTIL_MEDIA_SLOTS = 24         /* picture buffers a stream may hold: H.264's 16 references, its reorder,
	                               * the one shown and the one being decoded */
};
#define CTIL_MEDIA_IN_MAX (64u << 20) /* a packet or picture of 64 MiB at most */

/* host-media- answers (media.lisp) */
enum { CTIL_MEDIA_UNBUILT = -1, CTIL_MEDIA_UNKNOWN = -2, CTIL_MEDIA_FULL = -3, CTIL_MEDIA_INVALID = -4 };

/* codecs, media.lisp's MEDIA- */
enum {
	CTIL_MEDIA_MP3 = 1, CTIL_MEDIA_ATRAC3, CTIL_MEDIA_ATRAC3PLUS, CTIL_MEDIA_JPEG, CTIL_MEDIA_ATRAC9, CTIL_MEDIA_AAC,
	CTIL_MEDIA_H264, CTIL_MEDIA_VP8, CTIL_MEDIA_VP9, CTIL_MEDIA_H265, CTIL_MEDIA_AV1, CTIL_MEDIA_CODECS
};

/* NVDEC VP9 per-frame context header prepended to VP9 packets (magic "SNXV", prev_invisible, 0xEA0 entropy probs) */
#define CTIL_MEDIA_NVDEC_VP9_MAGIC 0x534E5856u
#define CTIL_MEDIA_NVDEC_VP9_PROBS 0xEA0u
#define CTIL_MEDIA_NVDEC_VP9_HDR   (8u + CTIL_MEDIA_NVDEC_VP9_PROBS)

/* what a stream gives */
enum { CTIL_MEDIA_KIND_NONE, CTIL_MEDIA_KIND_AUDIO, CTIL_MEDIA_KIND_PICTURE };

/* the layout of a decode's output, as data: ctil_media_layouts below says its planes and subsampling */
enum {
	CTIL_ML_NONE,
	CTIL_ML_YUV420P, CTIL_ML_YUV422P, CTIL_ML_YUV444P, CTIL_ML_YUV440P, CTIL_ML_YUV411P, /* 8-bit planar Y Cb Cr */
	CTIL_ML_GRAY8, CTIL_ML_NV12, CTIL_ML_RGB24, CTIL_ML_RGBA,
	CTIL_ML_S16, CTIL_ML_S16P, CTIL_ML_S32, CTIL_ML_S32P, CTIL_ML_FLT, CTIL_ML_FLTP,     /* audio */
	CTIL_ML_OTHER,      /* one the state has no name for: only the back end converts it */
	CTIL_ML_COUNT
};

struct ctil_media_layout {
	uint8_t planes;     /* pictures: planes; audio: 0 interleaved, 1 a plane a channel */
	uint8_t bytes;      /* a sample's, or a pixel's in a packed plane */
	uint8_t log2_sx;    /* chroma subsampling, horizontal and vertical */
	uint8_t log2_sy;
};
static const struct ctil_media_layout ctil_media_layouts[CTIL_ML_COUNT] = {
	[CTIL_ML_YUV420P] = {3, 1, 1, 1}, [CTIL_ML_YUV422P] = {3, 1, 1, 0}, [CTIL_ML_YUV444P] = {3, 1, 0, 0},
	[CTIL_ML_YUV440P] = {3, 1, 0, 1}, [CTIL_ML_YUV411P] = {3, 1, 2, 0}, [CTIL_ML_GRAY8] = {1, 1, 0, 0},
	[CTIL_ML_NV12] = {2, 1, 1, 1}, [CTIL_ML_RGB24] = {1, 3, 0, 0}, [CTIL_ML_RGBA] = {1, 4, 0, 0},
	[CTIL_ML_S16] = {0, 2, 0, 0}, [CTIL_ML_S16P] = {1, 2, 0, 0}, [CTIL_ML_S32] = {0, 4, 0, 0},
	[CTIL_ML_S32P] = {1, 4, 0, 0}, [CTIL_ML_FLT] = {0, 4, 0, 0}, [CTIL_ML_FLTP] = {1, 4, 0, 0},
};

/* where a picture's chroma samples sit (ITU-T H.273's chroma sample location) */
enum { CTIL_MEDIA_SITING_UNKNOWN, CTIL_MEDIA_SITING_LEFT, CTIL_MEDIA_SITING_CENTER, CTIL_MEDIA_SITING_TOPLEFT };
/* its sample range, and its Y'CbCr matrix */
enum { CTIL_MEDIA_RANGE_UNKNOWN, CTIL_MEDIA_RANGE_LIMITED, CTIL_MEDIA_RANGE_FULL };
enum { CTIL_MEDIA_MATRIX_UNKNOWN, CTIL_MEDIA_MATRIX_BT601, CTIL_MEDIA_MATRIX_BT709, CTIL_MEDIA_MATRIX_BT2020,
       CTIL_MEDIA_MATRIX_RGB };

/* the copies' paths (docs/media.md, "Copies"): each counted, with its bytes, by stream */
enum {
	CTIL_MEDIA_COPY_STAGE,     /* guest memory (or put's bytes) into the stream's staging: the decoder reads it there */
	CTIL_MEDIA_COPY_CONVERT,   /* the planes into guest memory in the pixel format asked: the conversion is the copy */
	CTIL_MEDIA_COPY_PLAIN,     /* a plane into guest memory as it is (grey from a full-range Y) */
	CTIL_MEDIA_COPY_BOUNCE,    /* a converted picture through the stream's bounce buffer: guest memory not one span */
	CTIL_MEDIA_COPY_SAMPLE,    /* audio samples read out one at a time (the HLE's store into guest memory) */
	CTIL_MEDIA_COPY_GROW,      /* staging moved: it grew, or the decoder still held the old one */
	CTIL_MEDIA_COPY_FOREIGN,   /* a picture in the library's own buffers (no slot of ours free): not a copy, but
	                            * not ours to keep */
	CTIL_MEDIA_COPY_PLANES,    /* a picture's planes copied as they are into the guest's target (host_media_target):
	                            * the decoder could not decode into it */
	CTIL_MEDIA_COPY_DIRECT,    /* a picture decoded straight into the guest's target: not a copy (0 bytes) */
	CTIL_MEDIA_COPY_DETILE,    /* a picture out of the video engine's tiled surface into linear planes (the i915
	                            * back end, medmfx.c) */
	CTIL_MEDIA_COPY_READBACK,  /* a GPU-resident picture copied back to CPU staging on demand (meddx12.c) */
	CTIL_MEDIA_PATHS
};

struct ctil_media_state {
	/* the stream: 0 codec when the handle is free */
	uint8_t codec[CTIL_MEDIA_MAX];
	uint8_t kind[CTIL_MEDIA_MAX];
	/* the last decode's output, as the back end wrote it */
	uint8_t layout[CTIL_MEDIA_MAX];
	uint8_t color[CTIL_MEDIA_MAX];          /* media.lisp's MEDIA-COLOR- of the coded picture */
	uint8_t components[CTIL_MEDIA_MAX];     /* its colour components, alpha not counted */
	uint8_t siting[CTIL_MEDIA_MAX];
	uint8_t range[CTIL_MEDIA_MAX];
	uint8_t matrix[CTIL_MEDIA_MAX];
	uint32_t width[CTIL_MEDIA_MAX];         /* a picture's, 0 for none */
	uint32_t height[CTIL_MEDIA_MAX];
	uint32_t samples[CTIL_MEDIA_MAX];       /* audio: samples a channel, 0 for none */
	uint32_t channels[CTIL_MEDIA_MAX];
	uint32_t rate[CTIL_MEDIA_MAX];
	const uint8_t *plane[CTIL_MEDIA_PLANES][CTIL_MEDIA_MAX]; /* by plane, then stream */
	int32_t pitch[CTIL_MEDIA_PLANES][CTIL_MEDIA_MAX];
	uint32_t out_ea[CTIL_MEDIA_PLANES][CTIL_MEDIA_MAX];     /* a plane's guest address, 0 when not in guest memory */
	/* GPU-resident decoded picture handle (zero-copy handoff to abstract gfx/VIC shaders), NULL when CPU-only */
	void *gpu_tex[CTIL_MEDIA_MAX];
	uint32_t gpu_subres[CTIL_MEDIA_MAX];
	uint64_t gpu_fence_val[CTIL_MEDIA_MAX];
	/* the guest's target for pictures (host_media_target): planar Y'CbCr where the guest wants it, 0 for none */
	uint32_t target_ea[CTIL_MEDIA_MAX];
	uint32_t target_bytes[CTIL_MEDIA_MAX];
	int64_t pts[CTIL_MEDIA_MAX];            /* the output's packet number (decoders reorder: H.264's B frames) */
	uint64_t packets[CTIL_MEDIA_MAX];       /* packets decoded */
	uint64_t frames[CTIL_MEDIA_MAX];        /* outputs given */
	uint8_t threads[CTIL_MEDIA_MAX];        /* the decoder's threads: 1, or its slice threads */
	uint8_t draining[CTIL_MEDIA_MAX];       /* 1 from a flush until one answers 0: no packet taken meanwhile */
	/* the staged input: the back end's memory, CTIL_MEDIA_PAD bytes past its size */
	uint8_t *in[CTIL_MEDIA_MAX];
	uint32_t in_size[CTIL_MEDIA_MAX];
	/* the copies made, by path then stream */
	uint32_t copies[CTIL_MEDIA_PATHS][CTIL_MEDIA_MAX];
	uint64_t copied[CTIL_MEDIA_PATHS][CTIL_MEDIA_MAX];
	/* GPU-resident decoded picture surface (VK_KHR_video_decode_queue / future D3D12Video / VT):
	 * 0 when CPU-only; presenter/VIC compute (vicgrv) can bind directly without CPU readback. */
	uint64_t gpu_image[CTIL_MEDIA_MAX];
	uint64_t gpu_view_y[CTIL_MEDIA_MAX];
	uint64_t gpu_view_uv[CTIL_MEDIA_MAX];
	uint64_t gpu_fence[CTIL_MEDIA_MAX];
	uint8_t gpu_resident[CTIL_MEDIA_MAX];
};
extern struct ctil_media_state CTIL_N(media);

static inline void ctil_media_count(uint32_t h, int path, uint64_t bytes)
{
	CTIL_N(media).copies[path][h]++;
	CTIL_N(media).copied[path][h] += bytes;
}

/* Decoding straight into guest memory (docs/media.md, "Decoding into guest memory"). Without
 * CTIL_MEDIA_UNSAFE_DECODE (XSPE_MEDIA_UNSAFE_DECODE: on in hle builds, off in mle and lle) only an intra codec
 * decodes into the guest's target, where the decoder keeps no picture to predict from; with it every codec does,
 * H.264's references included, which a guest that writes over its own picture buffers then corrupts. */
#ifndef CTIL_MEDIA_UNSAFE_DECODE
#define CTIL_MEDIA_UNSAFE_DECODE 0
#endif

static inline int ctil_media_direct_ok(uint32_t codec)
{
	return CTIL_MEDIA_UNSAFE_DECODE || codec == CTIL_MEDIA_JPEG;
}

/* ---- a back end's side (the none back end is media.c's own) ----
 * open: stream H of CODEC, EXTRA's N bytes its configuration (copied), ALIGN its block size or 0, CHANNELS and
 * RATE (0 when carried by the bitstream or extradata) -> 0, or a
 * CTIL_MEDIA_ answer; it sets the stream's kind. close: H's decoder and buffers gone. room: H's staging with room
 * for N bytes and CTIL_MEDIA_PAD more, what it held before kept -> its memory (also in the state's in and
 * in_size), or NULL. decode: the N bytes staged for H (CTIL_MEDIA_PAD zero bytes after them) -> samples a
 * channel, 1 for a picture, 0 for nothing yet, or a CTIL_MEDIA_ answer; the output described in the state.
 * flush: the end of H's stream, what the decoder still holds given one output a call (the state's draining[h] 0
 * on the first call of a drain) -> as decode, 0 when nothing is left: the decoder then takes a new stream; a back
 * end that cannot drain answers CTIL_MEDIA_UNBUILT, never 0. convert: H's picture into DST (host memory, rows
 * PITCH bytes apart) in media.lisp's MEDIA-PIXEL- FORMAT -> 0, or a CTIL_MEDIA_ answer. */
int32_t CTIL_N(mediab_open)(uint32_t h, uint32_t codec, const uint8_t *extra, uint32_t n, uint32_t align,
			    uint32_t channels, uint32_t rate);
void CTIL_N(mediab_close)(uint32_t h);
uint8_t *CTIL_N(mediab_room)(uint32_t h, uint32_t n);
int32_t CTIL_N(mediab_decode)(uint32_t h, uint32_t n);
int32_t CTIL_N(mediab_flush)(uint32_t h);
int32_t CTIL_N(mediab_convert)(uint32_t h, uint8_t *dst, uint32_t pitch, uint32_t format);

/* A picture as a presenter samples it (docs/media.md, "Presenting video"): Vulkan's sampler Y'CbCr conversion
 * (VkSamplerYcbcrConversionCreateInfo) from the state's layout, matrix, range and siting, the planes uploaded or
 * imported as they are: no conversion on the CPU. The values are Vulkan's own (src/isa/vk/gen/enums.lisp).
 * -> 0, or -1 for a layout with no multi-planar format (grey is VK_FORMAT_R8_UNORM with RGB_IDENTITY). */
struct ctil_media_vk_ycbcr {
	uint32_t format, model, range, x_chroma, y_chroma;
};

static inline int ctil_media_vk_ycbcr(const struct ctil_media_state *s, uint32_t h, struct ctil_media_vk_ycbcr *v)
{
	uint32_t l = s->layout[h], m = s->matrix[h], sit = s->siting[h];
	v->format = l == CTIL_ML_YUV420P ? 1000156002u   /* VK_FORMAT_G8_B8_R8_3PLANE_420_UNORM */
		  : l == CTIL_ML_NV12 ? 1000156003u      /* VK_FORMAT_G8_B8R8_2PLANE_420_UNORM */
		  : l == CTIL_ML_YUV422P ? 1000156004u   /* VK_FORMAT_G8_B8_R8_3PLANE_422_UNORM */
		  : l == CTIL_ML_YUV444P ? 1000156006u   /* VK_FORMAT_G8_B8_R8_3PLANE_444_UNORM */
		  : l == CTIL_ML_GRAY8 ? 9u : 0u;         /* VK_FORMAT_R8_UNORM */
	if (!v->format)
		return -1;   /* 4:4:0, 4:1:1: no Vulkan format; the planes go through a shader of the presenter's */
	/* VK_SAMPLER_YCBCR_MODEL_CONVERSION_: RGB_IDENTITY 0, YCBCR_709 2, YCBCR_601 3, YCBCR_2020 4; a picture
	 * that says nothing is BT.601's, as JPEG's and SD video's are */
	v->model = l == CTIL_ML_GRAY8 || m == CTIL_MEDIA_MATRIX_RGB ? 0u : m == CTIL_MEDIA_MATRIX_BT709 ? 2u
		 : m == CTIL_MEDIA_MATRIX_BT2020 ? 4u : 3u;
	/* VK_SAMPLER_YCBCR_RANGE_ITU_FULL 0, ITU_NARROW 1 */
	v->range = s->range[h] == CTIL_MEDIA_RANGE_FULL ? 0u : 1u;
	/* VK_CHROMA_LOCATION_COSITED_EVEN 0, MIDPOINT 1: [H273]'s left is cosited across and between rows down;
	 * centre (JPEG's) between both ways; top-left cosited both ways */
	v->x_chroma = sit == CTIL_MEDIA_SITING_LEFT || sit == CTIL_MEDIA_SITING_TOPLEFT ? 0u : 1u;
	v->y_chroma = sit == CTIL_MEDIA_SITING_TOPLEFT ? 0u : 1u;
	return 0;
}

#endif
