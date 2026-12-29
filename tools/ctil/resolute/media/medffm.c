/* medffm.c - the media state's ffmpeg back end (XSPE_MEDIA_HOST=ffmpeg; media.h, docs/media.md): FFmpeg's
 * libavcodec decodes, its libswscale converts pixels.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included by unix/media.c before media.c, with CTIL_MEDIA_FFMPEG. What it does without copying
 * (docs/media.md, "Copies"):
 *   - the staging is a buffer of libavcodec's own (av_buffer_alloc), given to it by reference with each
 *     packet: avcodec_send_packet takes the reference, not a copy. When the decoder still holds it after a
 *     decode (a packet it has not finished), the next staging is a new buffer (COPY_GROW);
 *   - a picture is decoded into the stream's own slots (get_buffer2): planes that stay where they are until
 *     the decoder lets them go, which a presenter reads in place. With no slot free (or a decoder that will
 *     not take them) libavcodec's own buffers are used (COPY_FOREIGN);
 *   - libswscale writes the pixel format asked straight into guest memory; its context is kept for the
 *     stream while the picture's size and formats stay the same.
 * One thread a decoder (libavcodec's default): no frame threads, whose frames come N-1 packets late
 * (src/hostisa/media/ffmpeg.lisp declares them, unbuilt).
 */
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include <libavcodec/avcodec.h>
#include <libavutil/channel_layout.h>
#include <libavutil/imgutils.h>
#include <libavutil/pixdesc.h>
#include <libavutil/samplefmt.h>
#include <libswscale/swscale.h>

#include "media.h"

/* Slice threads (docs/media.md, "Which calls block"): an H.264 stream whose first picture has several slices is
 * decoded with a thread a slice, up to this many (the build host's cores, cmake/switch.cmake); every other stream
 * with one thread. Never frame threads: each adds a picture of delay. */
#ifndef CTIL_MEDIA_SLICE_THREADS
#define CTIL_MEDIA_SLICE_THREADS 1
#endif

/* libswscale's flags (docs/media.md, "Copies"): only the images a guest reads back are converted here (video is
 * for the presenter to sample as planes). Without SWS_ACCURATE_RND libswscale takes its x86 SIMD path, which
 * repeats subsampled chroma instead of interpolating it: 0.34 ns a pixel against 6.1 on fbsd-srv, within the
 * tests' tolerances (media_ffmpeg, lower_jpgdec against Pillow), up to 153 apart from the accurate path at a
 * sharp chroma edge of a 4:2:0 picture (mean 2.5). A build that wants libjpeg's upsampling defines it with
 * SWS_ACCURATE_RND. */
#ifndef CTIL_MEDIA_SWS_FLAGS
#define CTIL_MEDIA_SWS_FLAGS (SWS_BILINEAR | SWS_FULL_CHR_H_INT)
#endif

struct medffm_opaque {
	uint32_t magic;            /* CTIL_MEDIA_NVDEC_VP9_MAGIC when carrying NVDEC VP9 context */
	uint32_t last_invisible;   /* previous picture's visibility (1 invisible, 0 shown) */
	uint8_t probs[CTIL_MEDIA_NVDEC_VP9_PROBS];
	uint32_t h;                /* stream handle */
};

static struct {
	AVCodecContext *ctx[CTIL_MEDIA_MAX];
	AVPacket *pkt[CTIL_MEDIA_MAX];
	AVFrame *frame[CTIL_MEDIA_MAX];
	AVFrame *cur[CTIL_MEDIA_MAX]; /* the last picture started via get_buffer2 (NVDEC decode-order mode) */
	AVBufferRef *stage[CTIL_MEDIA_MAX];
	/* the picture slots: a block a slot, its planes in it, reused while it is big enough */
	uint8_t *slot[CTIL_MEDIA_MAX][CTIL_MEDIA_SLOTS];
	size_t slot_size[CTIL_MEDIA_MAX][CTIL_MEDIA_SLOTS];
	uint8_t slot_busy[CTIL_MEDIA_MAX][CTIL_MEDIA_SLOTS];
	/* the guest's targets the decoder holds pictures in (host_media_target): where, how big, held */
	uint32_t gbuf_ea[CTIL_MEDIA_MAX][CTIL_MEDIA_SLOTS];
	uint32_t gbuf_size[CTIL_MEDIA_MAX][CTIL_MEDIA_SLOTS];
	uint8_t gbuf_busy[CTIL_MEDIA_MAX][CTIL_MEDIA_SLOTS];
	uint8_t probed[CTIL_MEDIA_MAX];   /* an H.264 stream's slices counted (its first picture's) */
	uint8_t nvdec[CTIL_MEDIA_MAX];    /* decode-order capture via get_buffer2 (NVDEC jobs) */
	uint8_t cur_new[CTIL_MEDIA_MAX];  /* current job allocated a fresh cur frame */
	struct medffm_opaque opaque[CTIL_MEDIA_MAX];
	/* the conversion: its context and what it was made for */
	struct SwsContext *sws[CTIL_MEDIA_MAX];
	int sws_key[CTIL_MEDIA_MAX][5];
} medffm;

/* libavcodec's decoder of each MEDIA- codec (the fixed-point MP3 decoder: the 16-bit samples the consoles'
 * codecs give) */
static const char *const medffm_names[CTIL_MEDIA_CODECS] = {
	NULL, "mp3", "atrac3", "atrac3plus", "mjpeg", "atrac9", "aac", "h264", "vp8", "vp9", "hevc", "av1"};

static void medffm_slot_free(void *opaque, uint8_t *data)
{
	(void)data;
	*(uint8_t *)opaque = 0;
}

static int medffm_capture_cur(uint32_t h, AVFrame *f)
{
	int r;
	if (!medffm.nvdec[h] || !medffm.cur[h])
		return 0;
	av_frame_unref(medffm.cur[h]);
	medffm.cur_new[h] = 0;
	if ((r = av_frame_ref(medffm.cur[h], f)) < 0) {
		av_frame_unref(f);
		return r;
	}
	medffm.cur_new[h] = 1;
	return 0;
}

/* a picture's planes in a slot of the stream's: as libavcodec's default (avcodec_default_get_buffer2) lays them
 * out, its dimensions aligned as the decoder asks */
static int medffm_get_buffer_inner(uint32_t h, AVCodecContext *ctx, AVFrame *f, int flags)
{
	int w = f->width, hgt = f->height, align[AV_NUM_DATA_POINTERS], linesize[4], i, s, free_slot = -1;
	ptrdiff_t ls[4];
	size_t sizes[4], total = 0;
	if (ctx->codec_type != AVMEDIA_TYPE_VIDEO || h >= CTIL_MEDIA_MAX)
		return avcodec_default_get_buffer2(ctx, f, flags);
	avcodec_align_dimensions2(ctx, &w, &hgt, align);
	if (av_image_fill_linesizes(linesize, (enum AVPixelFormat)f->format, w) < 0)
		return avcodec_default_get_buffer2(ctx, f, flags);
	for (i = 0; i < 4; i++) {
		/* each row on a 64-byte line: the widest SIMD the library's loads use */
		linesize[i] = FFALIGN(linesize[i], 64);
		ls[i] = linesize[i];
	}
	if (av_image_fill_plane_sizes(sizes, (enum AVPixelFormat)f->format, hgt, ls) < 0)
		return avcodec_default_get_buffer2(ctx, f, flags);
	for (i = 0; i < 4; i++)
		total += FFALIGN(sizes[i], 64);
	total += 64; /* a reader's overread past the last plane */
	/* a free slot big enough, else the first free one, made bigger */
	for (s = 0; s < CTIL_MEDIA_SLOTS; s++)
		if (!medffm.slot_busy[h][s]) {
			if (medffm.slot_size[h][s] >= total) {
				free_slot = s;
				break;
			}
			if (free_slot < 0)
				free_slot = s;
		}
	if (free_slot < 0) {
		ctil_media_count(h, CTIL_MEDIA_COPY_FOREIGN, 0);
		return avcodec_default_get_buffer2(ctx, f, flags);
	}
	/* the guest's target, when the build lets this codec decode into it (media.h, ctil_media_direct_ok), it is
	 * one span on the host aligned as a slot is, big enough for the aligned picture, and no picture the decoder
	 * holds is in it (a target given again while it holds a reference there: a slot and a copy instead) */
	{
		const struct ctil_media_state *st = &CTIL_N(media);
		uint32_t ea = st->target_ea[h], g, free_g = CTIL_MEDIA_SLOTS;
		uint8_t *p = NULL;
		if (ea && ctil_media_direct_ok(st->codec[h]) && total <= st->target_bytes[h])
			p = CTIL_N(mem_span)(ea, (uint32_t)total);
		for (g = 0; p && g < CTIL_MEDIA_SLOTS; g++) {
			if (!medffm.gbuf_busy[h][g]) {
				free_g = free_g < CTIL_MEDIA_SLOTS ? free_g : g;
				continue;
			}
			if (ea < medffm.gbuf_ea[h][g] + medffm.gbuf_size[h][g] && medffm.gbuf_ea[h][g] < ea + total)
				p = NULL;
		}
		if (p && ((uintptr_t)p & 63) == 0 && free_g < CTIL_MEDIA_SLOTS) {
			f->buf[0] = av_buffer_create(p, total, medffm_slot_free, &medffm.gbuf_busy[h][free_g], 0);
			if (!f->buf[0])
				return AVERROR(ENOMEM);
			medffm.gbuf_busy[h][free_g] = 1;
			medffm.gbuf_ea[h][free_g] = ea;
			medffm.gbuf_size[h][free_g] = (uint32_t)total;
			for (i = 0; i < 4; i++) {
				f->data[i] = sizes[i] ? p : NULL;
				f->linesize[i] = sizes[i] ? linesize[i] : 0;
				p += FFALIGN(sizes[i], 64);
			}
			f->extended_data = f->data;
			ctil_media_count(h, CTIL_MEDIA_COPY_DIRECT, 0);
			return 0;
		}
	}
	s = free_slot;
	if (medffm.slot_size[h][s] < total) {
		av_free(medffm.slot[h][s]);
		medffm.slot[h][s] = av_malloc(total);
		medffm.slot_size[h][s] = medffm.slot[h][s] ? total : 0;
		if (!medffm.slot[h][s])
			return avcodec_default_get_buffer2(ctx, f, flags);
	}
	f->buf[0] = av_buffer_create(medffm.slot[h][s], total, medffm_slot_free, &medffm.slot_busy[h][s], 0);
	if (!f->buf[0])
		return AVERROR(ENOMEM);
	medffm.slot_busy[h][s] = 1;
	{
		uint8_t *p = medffm.slot[h][s];
		for (i = 0; i < 4; i++) {
			f->data[i] = sizes[i] ? p : NULL;
			f->linesize[i] = sizes[i] ? linesize[i] : 0;
			p += FFALIGN(sizes[i], 64);
		}
	}
	f->extended_data = f->data;
	return 0;
}

static int medffm_get_buffer(AVCodecContext *ctx, AVFrame *f, int flags)
{
	const struct medffm_opaque *op = (const struct medffm_opaque *)ctx->opaque;
	uint32_t h = op ? op->h : CTIL_MEDIA_MAX;
	int r = medffm_get_buffer_inner(h, ctx, f, flags);
	if (r == 0 && h < CTIL_MEDIA_MAX)
		r = medffm_capture_cur(h, f);
	return r;
}

static void medffm_free(uint32_t h)
{
	int s;
	avcodec_free_context(&medffm.ctx[h]);
	av_packet_free(&medffm.pkt[h]);
	av_frame_free(&medffm.frame[h]);
	av_frame_free(&medffm.cur[h]);
	medffm.cur_new[h] = 0;
	medffm.nvdec[h] = 0;
	memset(&medffm.opaque[h], 0, sizeof medffm.opaque[h]);
	av_buffer_unref(&medffm.stage[h]);
	sws_freeContext(medffm.sws[h]);
	medffm.sws[h] = NULL;
	/* every frame let go with the decoder: the slots are ours again */
	for (s = 0; s < CTIL_MEDIA_SLOTS; s++) {
		av_free(medffm.slot[h][s]);
		medffm.slot[h][s] = NULL;
		medffm.slot_size[h][s] = 0;
		medffm.slot_busy[h][s] = 0;
		medffm.gbuf_busy[h][s] = 0;
	}
}

int32_t CTIL_N(mediab_open)(uint32_t h, uint32_t codec, const uint8_t *extra, uint32_t n, uint32_t align,
			    uint32_t channels, uint32_t rate)
{
	const AVCodec *c = medffm_names[codec] ? avcodec_find_decoder_by_name(medffm_names[codec]) : NULL;
	AVCodecContext *ctx;
	if (!c)
		return CTIL_MEDIA_UNKNOWN;
	/* errors only: libswscale's notes on paths it has no SIMD for are not the guest's business */
	av_log_set_level(AV_LOG_ERROR);
	ctx = medffm.ctx[h] = avcodec_alloc_context3(c);
	medffm.pkt[h] = av_packet_alloc();
	medffm.frame[h] = av_frame_alloc();
	medffm.cur[h] = av_frame_alloc();
	if (!ctx || !medffm.pkt[h] || !medffm.frame[h] || !medffm.cur[h])
		goto fail;
	if (n) {
		ctx->extradata = av_mallocz((size_t)n + AV_INPUT_BUFFER_PADDING_SIZE);
		if (!ctx->extradata)
			goto fail;
		memcpy(ctx->extradata, extra, n);
		ctx->extradata_size = (int)n;
	}
	if (align && c->type == AVMEDIA_TYPE_AUDIO)
		ctx->block_align = (int)align;
	if (channels)
		av_channel_layout_default(&ctx->ch_layout, (int)channels);
	if (rate)
		ctx->sample_rate = (int)rate;
	memset(&medffm.opaque[h], 0, sizeof medffm.opaque[h]);
	medffm.opaque[h].h = h;
	ctx->opaque = &medffm.opaque[h];
	if (c->type == AVMEDIA_TYPE_VIDEO && (c->capabilities & AV_CODEC_CAP_DR1))
		ctx->get_buffer2 = medffm_get_buffer;
	medffm.nvdec[h] = (uint8_t)(c->type == AVMEDIA_TYPE_VIDEO && align == 1);
	medffm.cur_new[h] = 0;
	if (medffm.nvdec[h] && codec == CTIL_MEDIA_VP9 && CTIL_MEDIA_SLICE_THREADS > 1) {
		ctx->thread_type = FF_THREAD_SLICE;
		ctx->thread_count = CTIL_MEDIA_SLICE_THREADS > 4 ? 4 : CTIL_MEDIA_SLICE_THREADS;
	} else {
		/* one thread (libavcodec's default, said here): the decode on the caller's thread, no frame delay */
		ctx->thread_count = 1;
	}
	if (avcodec_open2(ctx, c, NULL) < 0)
		goto fail;
	medffm.probed[h] = 0;
	CTIL_N(media).threads[h] = (uint8_t)ctx->thread_count;
	CTIL_N(media).kind[h] = c->type == AVMEDIA_TYPE_VIDEO ? CTIL_MEDIA_KIND_PICTURE : CTIL_MEDIA_KIND_AUDIO;
	if (!CTIL_N(mediab_room)(h, 4096))
		goto fail;
	return 0;
fail:
	medffm_free(h);
	CTIL_N(media).in[h] = NULL;
	CTIL_N(media).in_size[h] = 0;
	return CTIL_MEDIA_UNKNOWN;
}

void CTIL_N(mediab_close)(uint32_t h)
{
	medffm_free(h);
}

uint8_t *CTIL_N(mediab_room)(uint32_t h, uint32_t n)
{
	AVBufferRef *old = medffm.stage[h], *b;
	uint32_t size = 4096, keep;
	/* the decoder let the staging go, and it is big enough: it is written in place */
	if (old && av_buffer_is_writable(old) && n <= CTIL_N(media).in_size[h])
		return old->data;
	while (size < n)
		size *= 2;
	b = av_buffer_alloc((size_t)size + CTIL_MEDIA_PAD);
	if (!b)
		return NULL;
	keep = old ? CTIL_N(media).in_size[h] : 0;
	if (keep) {
		memcpy(b->data, old->data, keep < size ? keep : size);
		ctil_media_count(h, CTIL_MEDIA_COPY_GROW, keep);
	}
	av_buffer_unref(&medffm.stage[h]);
	medffm.stage[h] = b;
	CTIL_N(media).in[h] = b->data;
	CTIL_N(media).in_size[h] = size;
	return b->data;
}

static uint8_t medffm_layout(int fmt, int *full)
{
	*full = 0;
	switch (fmt) {
	case AV_PIX_FMT_YUVJ420P: *full = 1; /* fall through */
	case AV_PIX_FMT_YUV420P: return CTIL_ML_YUV420P;
	case AV_PIX_FMT_YUVJ422P: *full = 1; /* fall through */
	case AV_PIX_FMT_YUV422P: return CTIL_ML_YUV422P;
	case AV_PIX_FMT_YUVJ444P: *full = 1; /* fall through */
	case AV_PIX_FMT_YUV444P: return CTIL_ML_YUV444P;
	case AV_PIX_FMT_YUVJ440P: *full = 1; /* fall through */
	case AV_PIX_FMT_YUV440P: return CTIL_ML_YUV440P;
	case AV_PIX_FMT_YUVJ411P: *full = 1; /* fall through */
	case AV_PIX_FMT_YUV411P: return CTIL_ML_YUV411P;
	case AV_PIX_FMT_GRAY8: return CTIL_ML_GRAY8;
	case AV_PIX_FMT_NV12: return CTIL_ML_NV12;
	case AV_PIX_FMT_RGB24: return CTIL_ML_RGB24;
	case AV_PIX_FMT_RGBA: return CTIL_ML_RGBA;
	default: return CTIL_ML_OTHER;
	}
}

static uint8_t medffm_audio_layout(int fmt)
{
	switch (fmt) {
	case AV_SAMPLE_FMT_S16: return CTIL_ML_S16;
	case AV_SAMPLE_FMT_S16P: return CTIL_ML_S16P;
	case AV_SAMPLE_FMT_S32: return CTIL_ML_S32;
	case AV_SAMPLE_FMT_S32P: return CTIL_ML_S32P;
	case AV_SAMPLE_FMT_FLT: return CTIL_ML_FLT;
	case AV_SAMPLE_FMT_FLTP: return CTIL_ML_FLTP;
	default: return CTIL_ML_OTHER;
	}
}

/* the frame's description into the state */
static void medffm_describe(uint32_t h, const AVFrame *f)
{
	struct ctil_media_state *s = &CTIL_N(media);
	int p;
	s->pts[h] = f->pts;
	if (s->kind[h] == CTIL_MEDIA_KIND_AUDIO) {
		s->layout[h] = medffm_audio_layout(f->format);
		s->samples[h] = (uint32_t)f->nb_samples;
		s->channels[h] = (uint32_t)f->ch_layout.nb_channels;
		s->rate[h] = (uint32_t)f->sample_rate;
		for (p = 0; p < CTIL_MEDIA_PLANES; p++) {
			s->plane[p][h] = p < f->ch_layout.nb_channels && (p == 0 || av_sample_fmt_is_planar(f->format))
				? f->extended_data[p] : NULL;
			s->pitch[p][h] = 0;
		}
		return;
	}
	{
		const AVPixFmtDescriptor *d = av_pix_fmt_desc_get((enum AVPixelFormat)f->format);
		int full, n;
		s->layout[h] = medffm_layout(f->format, &full);
		s->width[h] = (uint32_t)f->width;
		s->height[h] = (uint32_t)f->height;
		n = d ? d->nb_components - ((d->flags & AV_PIX_FMT_FLAG_ALPHA) ? 1 : 0) : 0;
		s->components[h] = (uint8_t)n;
		s->color[h] = !d ? 0 : (d->flags & AV_PIX_FMT_FLAG_RGB) ? (n == 3 ? 3 : 0) : n == 1 ? 1 : n == 3 ? 2 : 0;
		s->range[h] = full || f->color_range == AVCOL_RANGE_JPEG ? CTIL_MEDIA_RANGE_FULL
			    : f->color_range == AVCOL_RANGE_MPEG ? CTIL_MEDIA_RANGE_LIMITED : CTIL_MEDIA_RANGE_UNKNOWN;
		s->matrix[h] = f->colorspace == AVCOL_SPC_BT709 ? CTIL_MEDIA_MATRIX_BT709
			     : f->colorspace == AVCOL_SPC_BT470BG || f->colorspace == AVCOL_SPC_SMPTE170M ? CTIL_MEDIA_MATRIX_BT601
			     : f->colorspace == AVCOL_SPC_BT2020_NCL ? CTIL_MEDIA_MATRIX_BT2020
			     : f->colorspace == AVCOL_SPC_RGB ? CTIL_MEDIA_MATRIX_RGB
			     : full ? CTIL_MEDIA_MATRIX_BT601 : CTIL_MEDIA_MATRIX_UNKNOWN; /* JFIF's is BT.601's */
		s->siting[h] = f->chroma_location == AVCHROMA_LOC_LEFT ? CTIL_MEDIA_SITING_LEFT
			     : f->chroma_location == AVCHROMA_LOC_CENTER ? CTIL_MEDIA_SITING_CENTER
			     : f->chroma_location == AVCHROMA_LOC_TOPLEFT ? CTIL_MEDIA_SITING_TOPLEFT : CTIL_MEDIA_SITING_UNKNOWN;
		for (p = 0; p < CTIL_MEDIA_PLANES; p++) {
			s->plane[p][h] = p < 4 ? f->data[p] : NULL;
			s->pitch[p][h] = p < 4 ? f->linesize[p] : 0;
			s->out_ea[p][h] = 0;
			/* a picture in a guest target of ours: its planes' guest addresses */
			if (p < 4 && f->data[p] && f->buf[0]) {
				uint32_t g;
				for (g = 0; g < CTIL_MEDIA_SLOTS; g++)
					if (f->buf[0]->data && medffm.gbuf_busy[h][g] &&
					    f->buf[0]->data == CTIL_N(mem_span)(medffm.gbuf_ea[h][g], 1))
						s->out_ea[p][h] = medffm.gbuf_ea[h][g] + (uint32_t)(f->data[p] - f->buf[0]->data);
			}
		}
	}
}

/* An H.264 stream's first packet with a slice: its slices counted ([H264] B.1.1's start codes, 7.4.1's
 * nal_unit_type 1 and 5); several, and the decoder made again, nothing decoded yet, with a slice thread each
 * (FF_THREAD_SLICE: libavcodec decodes a picture's slices on its threads inside send_packet, deblocking after
 * them, bit-exact) -> 0, or -1 */
static int medffm_slices(uint32_t h, uint32_t n)
{
	const uint8_t *p = medffm.stage[h]->data;
	uint32_t i, slices = 0;
	AVCodecContext *old = medffm.ctx[h], *ctx;
	for (i = 0; i + 3 < n; i++)
		if (p[i] == 0 && p[i + 1] == 0 && p[i + 2] == 1) {
			uint32_t type = p[i + 3] & 31u;
			slices += type == 1 || type == 5;
			i += 2;
		}
	if (!slices)
		return 0;
	medffm.probed[h] = 1;
	if (slices < 2)
		return 0;
	ctx = avcodec_alloc_context3(old->codec);
	if (!ctx)
		return -1;
	ctx->opaque = old->opaque;
	ctx->get_buffer2 = old->get_buffer2;
	ctx->thread_type = FF_THREAD_SLICE;
	ctx->thread_count = (int)(slices < CTIL_MEDIA_SLICE_THREADS ? slices : CTIL_MEDIA_SLICE_THREADS);
	if (old->extradata_size) {
		ctx->extradata = av_mallocz((size_t)old->extradata_size + AV_INPUT_BUFFER_PADDING_SIZE);
		if (!ctx->extradata) {
			avcodec_free_context(&ctx);
			return -1;
		}
		memcpy(ctx->extradata, old->extradata, (size_t)old->extradata_size);
		ctx->extradata_size = old->extradata_size;
	}
	if (avcodec_open2(ctx, old->codec, NULL) < 0) {
		avcodec_free_context(&ctx);
		return -1;
	}
	avcodec_free_context(&medffm.ctx[h]);
	medffm.ctx[h] = ctx;
	CTIL_N(media).threads[h] = (uint8_t)ctx->thread_count;
	return 0;
}

int32_t CTIL_N(mediab_decode)(uint32_t h, uint32_t n)
{
	AVPacket *pkt = medffm.pkt[h];
	AVFrame *f = medffm.frame[h];
	const uint8_t *src = medffm.stage[h]->data;
	uint32_t src_n = n;
	int r;
	if (CTIL_N(media).codec[h] == CTIL_MEDIA_VP9) {
		if (src_n > CTIL_MEDIA_NVDEC_VP9_HDR &&
		    ((uint32_t)src[0] | ((uint32_t)src[1] << 8) | ((uint32_t)src[2] << 16) |
		     ((uint32_t)src[3] << 24)) == CTIL_MEDIA_NVDEC_VP9_MAGIC) {
			medffm.opaque[h].magic = CTIL_MEDIA_NVDEC_VP9_MAGIC;
			medffm.opaque[h].last_invisible =
				(uint32_t)src[4] | ((uint32_t)src[5] << 8) | ((uint32_t)src[6] << 16) |
				((uint32_t)src[7] << 24);
			memcpy(medffm.opaque[h].probs, src + 8, CTIL_MEDIA_NVDEC_VP9_PROBS);
			src += CTIL_MEDIA_NVDEC_VP9_HDR;
			src_n -= CTIL_MEDIA_NVDEC_VP9_HDR;
		} else {
			medffm.opaque[h].magic = 0;
		}
	}
	/* the staging by reference: libavcodec takes it as it is */
	pkt->buf = av_buffer_ref(medffm.stage[h]);
	if (!pkt->buf)
		return CTIL_MEDIA_INVALID;
	pkt->data = (uint8_t *)src;
	pkt->size = (int)src_n;
	pkt->pts = (int64_t)CTIL_N(media).packets[h];
	if (!medffm.nvdec[h] && CTIL_MEDIA_SLICE_THREADS > 1 && !medffm.probed[h] &&
	    CTIL_N(media).codec[h] == CTIL_MEDIA_H264 && medffm_slices(h, src_n) < 0) {
		av_packet_unref(pkt);
		return CTIL_MEDIA_INVALID;
	}
	/* the last output let go before the decode: an intra codec's picture then frees its target for this one */
	av_frame_unref(f);
	if (medffm.nvdec[h]) {
		medffm.cur_new[h] = 0;
		r = avcodec_send_packet(medffm.ctx[h], pkt);
		if (r == AVERROR(EAGAIN)) {
			for (;;) {
				int dr = avcodec_receive_frame(medffm.ctx[h], f);
				if (!dr) {
					av_frame_unref(f);
					continue;
				}
				if (dr == AVERROR(EAGAIN))
					break;
				av_packet_unref(pkt);
				return CTIL_MEDIA_INVALID;
			}
			if (medffm.cur_new[h])
				av_frame_unref(medffm.cur[h]);
			medffm.cur_new[h] = 0;
			r = avcodec_send_packet(medffm.ctx[h], pkt);
		}
		av_packet_unref(pkt);
		if (r < 0) {
			av_frame_unref(medffm.cur[h]);
			medffm.cur_new[h] = 0;
			return CTIL_MEDIA_INVALID;
		}
		for (;;) {
			int dr = avcodec_receive_frame(medffm.ctx[h], f);
			if (!dr) {
				av_frame_unref(f);
				continue;
			}
			if (dr == AVERROR(EAGAIN))
				break;
			av_frame_unref(medffm.cur[h]);
			medffm.cur_new[h] = 0;
			return CTIL_MEDIA_INVALID;
		}
		if (medffm.cur_new[h] && medffm.cur[h] && medffm.cur[h]->data[0]) {
			medffm_describe(h, medffm.cur[h]);
			return 1;
		}
		if (CTIL_N(media).codec[h] == CTIL_MEDIA_H264 && medffm.cur[h] && medffm.cur[h]->data[0]) {
			medffm_describe(h, medffm.cur[h]);
			return 0;
		}
		{
			struct ctil_media_state *s = &CTIL_N(media);
			int p;
			s->width[h] = s->height[h] = s->samples[h] = 0;
			for (p = 0; p < CTIL_MEDIA_PLANES; p++)
				s->plane[p][h] = NULL;
		}
		return 0;
	}
	r = avcodec_send_packet(medffm.ctx[h], pkt);
	av_packet_unref(pkt);
	if (r < 0 && r != AVERROR(EAGAIN))
		return CTIL_MEDIA_INVALID;
	av_frame_unref(f);
	r = avcodec_receive_frame(medffm.ctx[h], f);
	if (r == AVERROR(EAGAIN)) {
		/* nothing yet: the last output stays described, its planes let go */
		struct ctil_media_state *s = &CTIL_N(media);
		int p;
		s->width[h] = s->height[h] = s->samples[h] = 0;
		for (p = 0; p < CTIL_MEDIA_PLANES; p++)
			s->plane[p][h] = NULL;
		return 0;
	}
	if (r < 0)
		return CTIL_MEDIA_INVALID;
	medffm_describe(h, f);
	return CTIL_N(media).kind[h] == CTIL_MEDIA_KIND_PICTURE ? 1 : f->nb_samples;
}

/* the end of the stream: libavcodec drained (a packet of none, avcodec_send_packet with NULL, on the drain's first
 * call), the frames it still holds given one a call; at the drain's end (AVERROR_EOF) the decoder flushed
 * (avcodec_flush_buffers) so that it takes a new stream. In decode order (NVDEC's jobs) every picture was given at
 * its decode: what the decoder held is let go and nothing is given */
int32_t CTIL_N(mediab_flush)(uint32_t h)
{
	AVFrame *f = medffm.frame[h];
	int r;
	if (!CTIL_N(media).draining[h] && avcodec_send_packet(medffm.ctx[h], NULL) < 0)
		return CTIL_MEDIA_INVALID;
	for (;;) {
		av_frame_unref(f);
		r = avcodec_receive_frame(medffm.ctx[h], f);
		if (r == AVERROR_EOF) {
			avcodec_flush_buffers(medffm.ctx[h]);
			return 0;
		}
		if (r < 0)
			return CTIL_MEDIA_INVALID;
		if (!medffm.nvdec[h])
			break;
	}
	medffm_describe(h, f);
	return CTIL_N(media).kind[h] == CTIL_MEDIA_KIND_PICTURE ? 1 : f->nb_samples;
}

int32_t CTIL_N(mediab_convert)(uint32_t h, uint8_t *dst, uint32_t pitch, uint32_t format)
{
	AVFrame *f = medffm.nvdec[h] ? medffm.cur[h] : medffm.frame[h];
	enum AVPixelFormat to = format == 1 ? AV_PIX_FMT_ARGB : format == 2 ? AV_PIX_FMT_RGBA
			      : format == 3 ? AV_PIX_FMT_RGB24 : format == 4 ? AV_PIX_FMT_GRAY8 : AV_PIX_FMT_NONE, from;
	uint8_t *d[4] = {dst, NULL, NULL, NULL};
	int dp[4] = {(int)pitch, 0, 0, 0}, full, *key = medffm.sws_key[h];
	if (!f || !f->data[0] || to == AV_PIX_FMT_NONE)
		return CTIL_MEDIA_INVALID;
	/* a JPEG's full-range YUV is given as the plain format with its range, as libswscale wants it */
	from = f->format == AV_PIX_FMT_YUVJ420P ? AV_PIX_FMT_YUV420P
	     : f->format == AV_PIX_FMT_YUVJ422P ? AV_PIX_FMT_YUV422P
	     : f->format == AV_PIX_FMT_YUVJ444P ? AV_PIX_FMT_YUV444P
	     : f->format == AV_PIX_FMT_YUVJ440P ? AV_PIX_FMT_YUV440P
	     : f->format == AV_PIX_FMT_YUVJ411P ? AV_PIX_FMT_YUV411P : (enum AVPixelFormat)f->format;
	full = from != f->format || f->color_range == AVCOL_RANGE_JPEG;
	if (!medffm.sws[h] || key[0] != f->width || key[1] != f->height || key[2] != from || key[3] != to ||
	    key[4] != full) {
		sws_freeContext(medffm.sws[h]);
		medffm.sws[h] = sws_getContext(f->width, f->height, from, f->width, f->height, to, CTIL_MEDIA_SWS_FLAGS,
					       NULL, NULL, NULL);
		if (!medffm.sws[h])
			return CTIL_MEDIA_INVALID;
		if (full)
			sws_setColorspaceDetails(medffm.sws[h], sws_getCoefficients(SWS_CS_ITU601), 1,
						 sws_getCoefficients(SWS_CS_ITU601), 1, 0, 1 << 16, 1 << 16);
		key[0] = f->width;
		key[1] = f->height;
		key[2] = from;
		key[3] = to;
		key[4] = full;
	}
	return sws_scale(medffm.sws[h], (const uint8_t *const *)f->data, f->linesize, 0, f->height, d, dp) == f->height
		? 0 : CTIL_MEDIA_INVALID;
}
