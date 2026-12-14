/* nvdec_vp9.c - verify FFmpeg 9.0.2 VP9 NVDEC patch (0x534e5856 "SNXV"), VP8, H.264, and media layer decode-order
 * picture output + host_media_sample picture readback.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <libavcodec/avcodec.h>
#include <libavutil/md5.h>

#include "config.h"
#include "libavcodec/vp9dec.h"

#include "unix.h"
#include "../media/media.h"

uint8_t *CTIL_N(mem);
#if CTIL_SOFT_ALIAS
uint8_t **CTIL_N(fmem_soft);
#endif

static int fail(const char *msg)
{
	fprintf(stderr, "FAIL: %s\n", msg);
	return 1;
}

#define CHECK(expr)                                                                                                    \
	do {                                                                                                           \
		if (!(expr))                                                                                           \
			return fail(#expr);                                                                            \
	} while (0)

/* 32x32 red VP9 clip: keyframe (40 B) + inter frame (15 B) */
static const uint8_t vp9_frame0[40] = {
	0x82, 0x49, 0x83, 0x42, 0x00, 0x01, 0xf0, 0x01, 0xf6, 0x00, 0x38, 0x24, 0x1c, 0x18,
	0x42, 0x00, 0x00, 0x30, 0x60, 0x00, 0x00, 0x10, 0xdf, 0xff, 0xf9, 0xa6, 0x57, 0xff,
	0xff, 0xff, 0xfa, 0x65, 0xaf, 0xff, 0xff, 0xff, 0xfd, 0x8a, 0x60, 0x00
};
static const uint8_t vp9_frame1[15] = {
	0x86, 0x00, 0x40, 0x92, 0x9c, 0x00, 0x49, 0x40, 0x00, 0x03, 0x20, 0x00, 0x00, 0x43, 0x40
};

/* 40x24 VP8 clip (ScarletNX tests/nvdec_packets.c): 3 frames without uncompressed chunk header */
static const uint8_t vp8_clip[] = {
	0x0c, 0x47, 0x08, 0x85, 0x85, 0x88, 0x85, 0x84, 0x88, 0x2c, 0x02, 0x02, 0x75, 0xbb, 0x09, 0x14, 0xc4, 0xc8, 0xf0,
	0x12, 0x80, 0xef, 0x33, 0x11, 0x0f, 0xe3, 0xe3, 0xbe, 0xcc, 0x1b, 0x46, 0xbe, 0xe4, 0x32, 0xd5, 0x8a, 0xd7, 0x06,
	0xdf, 0x92, 0x96, 0x46, 0x64, 0xfa, 0x9f, 0x16, 0x36, 0xbd, 0x6d, 0xca, 0x00, 0xfe, 0xe8, 0xf1, 0x87, 0xdb, 0x04,
	0xbd, 0xc3, 0xac, 0x67, 0x0f, 0x8b, 0x0a, 0x75, 0x28, 0xe9, 0x29, 0x9d, 0xb1, 0xed, 0xe8, 0xde, 0x14, 0x2e, 0xb0,
	0x26, 0x4c, 0x03, 0x17, 0x2b, 0x19, 0xca, 0x71, 0xed, 0xc6, 0x8b, 0xb2, 0x31, 0x30, 0x6d, 0x44, 0xa6, 0x6e, 0xe7,
	0x36, 0x6b, 0x79, 0x8a, 0x41, 0x9a, 0xa5, 0xdf, 0x6b, 0x09, 0xc6, 0xba, 0xd3, 0x70, 0xdc, 0x67, 0xfb, 0xac, 0x9b,
	0x68, 0x60, 0x63, 0xc8, 0xf2, 0x16, 0xf4, 0x8b, 0xee, 0xe8, 0x4e, 0x8e, 0x12, 0xc1, 0xce, 0xec, 0xdf, 0xc2, 0x31,
	0xa2, 0x06, 0x90, 0xe3, 0x0e, 0x4d, 0x33, 0x18, 0x50, 0x98, 0xd7, 0xdf, 0x28, 0x06, 0x8e, 0x92, 0xbc, 0x2d, 0x5c,
	0x2d, 0x7a, 0x94, 0x8d, 0x67, 0x59, 0xa3, 0xfa, 0x93, 0x88, 0x0e, 0x0f, 0xf3, 0x2f, 0xf7, 0x0b, 0x1d, 0xe2, 0x7a,
	0x9a, 0xaf, 0xdf, 0x3a, 0x06, 0xcd, 0x6c, 0x31, 0x4c, 0x0c, 0x3b, 0x83, 0xef, 0x8a, 0xb8, 0x0a, 0xb3, 0xfe, 0xcf,
	0x99, 0xfe, 0xa5, 0x26, 0x03, 0x14, 0x67, 0xda, 0xfa, 0x00,
	0x1f, 0x11, 0x60, 0x00, 0x18, 0x02, 0x10, 0x04, 0x5d, 0xd1, 0x5d, 0xe8, 0x82, 0x11, 0x78, 0x5e, 0x70, 0xc3, 0x00,
	0xfe, 0x5b, 0xe4, 0x7a, 0xf2, 0x40, 0xb3, 0x74, 0x14, 0x87, 0xeb, 0xd4, 0xdf, 0x5c, 0x23, 0x8c, 0xad, 0x7d, 0x7b,
	0xa5, 0x34, 0xda, 0x34, 0x1f, 0xb5, 0x09, 0x0a, 0x5a, 0xf2, 0x2c, 0x60, 0x8c, 0x37, 0x01, 0xe4, 0xd1, 0xde, 0x18,
	0x24, 0x17, 0x2b, 0xdc, 0x88, 0x57, 0xf4, 0x66, 0x8d, 0x3b, 0x0f, 0x1a, 0xc1, 0x61, 0x8b, 0xa9, 0xc8, 0x94, 0xd2,
	0x12, 0x03, 0x5f, 0x93, 0x17, 0xe8, 0x76, 0x40, 0x00, 0x00, 0x59, 0x5f, 0xb8, 0x6e, 0xb9, 0x96, 0xc2, 0x5f, 0x4d,
	0xa3, 0x7d, 0x3a, 0xa9, 0xd2, 0xa7, 0x5d, 0x30, 0xac, 0x15, 0x2b, 0xdc, 0x00,
	0x1e, 0x11, 0x60, 0x00, 0x18, 0x05, 0x8b, 0xa8, 0x20, 0x07, 0xfc, 0x07, 0x53, 0xfc, 0x26, 0x5a, 0x3a, 0x0f, 0x0e,
	0x84, 0x30, 0xfe, 0xa6, 0x62, 0x0d, 0x4e, 0x1e, 0x02, 0x8c, 0x52, 0xae, 0xcb, 0x2b, 0x93, 0xbd, 0x21, 0x63, 0xdf,
	0x7b, 0x14, 0x3a, 0xda, 0x8b, 0x2e, 0xbe, 0xa1, 0x89, 0xef, 0xae, 0xc4, 0xa0, 0x7c, 0xf6, 0x2a, 0xd9, 0xed, 0xdf,
	0x75, 0xf1, 0x8e, 0x66, 0x87, 0x68, 0x92, 0x90, 0x3a, 0x2a, 0x3e, 0xfc, 0x10, 0xbf, 0xbe, 0x50, 0x9f, 0xaf, 0x5b,
	0x65, 0xd1, 0xf7, 0x39, 0xfc, 0xc2, 0xe6, 0x30, 0x26, 0x90, 0x00, 0x0d, 0x27, 0x25, 0xf3, 0xe5, 0xe1, 0xdd, 0x37,
	0xe2, 0xb5, 0x29, 0xff, 0xb5, 0x0e, 0x40, 0x45, 0x66, 0x20, 0x00
};

static int test_vp9_patch_direct(void)
{
	struct {
		uint32_t magic;
		uint32_t last_invisible;
		uint8_t probs[CTIL_MEDIA_NVDEC_VP9_PROBS];
	} opaque;
	static const uint8_t snx_mode[10] = {2, 0, 1, 3, 4, 5, 6, 8, 7, 9};
	const AVCodec *c = avcodec_find_decoder_by_name("vp9");
	AVCodecContext *ctx;
	AVPacket *pkt;
	AVFrame *fr;
	VP9Context *s;
	int i;

	CHECK(avcodec_find_decoder_by_name("vp8") != NULL);
	CHECK(avcodec_find_decoder_by_name("h264") != NULL);
	CHECK(avcodec_find_decoder_by_name("mjpeg") != NULL);
	CHECK(c != NULL);

	memset(&opaque, 0x77, sizeof opaque);
	opaque.magic = CTIL_MEDIA_NVDEC_VP9_MAGIC;
	opaque.last_invisible = 0;
	for (i = 0; i < 10; i++) {
		int k;
		for (k = 0; k < 8; k++)
			opaque.probs[0x420 + i * 8 + k] = (uint8_t)(0x10 + i * 9 + k);
		opaque.probs[0x520 + i] = (uint8_t)(0x10 + i * 9 + 8);
	}
	opaque.probs[0x53B] = 11;
	opaque.probs[0x53C] = 23;
	opaque.probs[0x53D] = 37;
	opaque.probs[0x53E] = 41;
	opaque.probs[0x53F] = 43;
	opaque.probs[0x540] = 53;
	opaque.probs[0x541] = 59;

	ctx = avcodec_alloc_context3(c);
	pkt = av_packet_alloc();
	fr = av_frame_alloc();
	CHECK(ctx && pkt && fr);
	ctx->opaque = &opaque;
	ctx->thread_count = 1;
	CHECK(avcodec_open2(ctx, c, NULL) >= 0);

	CHECK(av_new_packet(pkt, sizeof vp9_frame0) == 0);
	memcpy(pkt->data, vp9_frame0, sizeof vp9_frame0);
	CHECK(avcodec_send_packet(ctx, pkt) == 0);
	av_packet_unref(pkt);
	CHECK(avcodec_receive_frame(ctx, fr) == 0);
	CHECK(fr->width == 32 && fr->height == 32);
	av_frame_unref(fr);

	/* inter frame with opaque[1] = 1 (last_invisible = 1): use_last_frame_mvs must be 0 even though frame 0 was
	 * shown, and uv_mode / mv probs must come from opaque.probs */
	opaque.last_invisible = 1;
	CHECK(av_new_packet(pkt, sizeof vp9_frame1) == 0);
	memcpy(pkt->data, vp9_frame1, sizeof vp9_frame1);
	CHECK(avcodec_send_packet(ctx, pkt) == 0);
	av_packet_unref(pkt);
	CHECK(avcodec_receive_frame(ctx, fr) == 0);
	av_frame_unref(fr);

	s = (VP9Context *)ctx->priv_data;
	CHECK(s->s.h.use_last_frame_mvs == 0);
	for (i = 0; i < 10; i++) {
		int k;
		for (k = 0; k < 9; k++)
			CHECK(s->prob.p.uv_mode[snx_mode[i]][k] == (uint8_t)(0x10 + i * 9 + k));
	}
	CHECK(s->prob.p.mv_joint[0] == 11 && s->prob.p.mv_joint[1] == 23 && s->prob.p.mv_joint[2] == 37);
	CHECK(s->prob.p.mv_comp[0].sign == 41 && s->prob.p.mv_comp[1].sign == 43);
	CHECK(s->prob.p.mv_comp[0].class0 == 53 && s->prob.p.mv_comp[1].class0 == 59);

	/* flip opaque[1] = 0 -> use_last_frame_mvs must become 1 on inter frame */
	opaque.last_invisible = 0;
	CHECK(av_new_packet(pkt, sizeof vp9_frame1) == 0);
	memcpy(pkt->data, vp9_frame1, sizeof vp9_frame1);
	CHECK(avcodec_send_packet(ctx, pkt) == 0);
	av_packet_unref(pkt);
	CHECK(avcodec_receive_frame(ctx, fr) == 0);
	av_frame_unref(fr);
	CHECK(s->s.h.use_last_frame_mvs == 1);

	av_frame_free(&fr);
	av_packet_free(&pkt);
	avcodec_free_context(&ctx);
	printf("ok direct FFmpeg 9.0.2 VP9 SNXV patch (0x534e5856, last_invisible, uv_mode, mv)\n");
	return 0;
}

static int test_media_vp9_nvdec(void)
{
	int32_t h = CTIL_N(host_media_open_config)(CTIL_MEDIA_VP9, 0, 0, 1, 0, 0);
	uint8_t hdr[CTIL_MEDIA_NVDEC_VP9_HDR];
	uint32_t i, yw;
	int32_t y_sample;
	CHECK(h >= 0);

	memset(hdr, 0x80, sizeof hdr);
	hdr[0] = 0x56;
	hdr[1] = 0x58;
	hdr[2] = 0x4E;
	hdr[3] = 0x53; /* 0x534E5856 LE */
	hdr[4] = 1;
	hdr[5] = hdr[6] = hdr[7] = 0;
	for (i = 0; i < CTIL_MEDIA_NVDEC_VP9_HDR; i++)
		CTIL_N(host_media_put)((uint32_t)h, i, hdr[i]);
	for (i = 0; i < sizeof vp9_frame0; i++)
		CTIL_N(host_media_put)((uint32_t)h, CTIL_MEDIA_NVDEC_VP9_HDR + i, vp9_frame0[i]);
	CHECK(CTIL_N(host_media_decode)((uint32_t)h, CTIL_MEDIA_NVDEC_VP9_HDR + (uint32_t)sizeof vp9_frame0) == 1);
	CHECK(CTIL_N(host_media_width)((uint32_t)h) == 32 && CTIL_N(host_media_height)((uint32_t)h) == 32);

	/* packed word readback vs byte readback on Y and interleaved NV12 chroma */
	y_sample = CTIL_N(host_media_sample)((uint32_t)h, 0, 0);
	yw = (uint32_t)CTIL_N(host_media_sample)((uint32_t)h, 4, 0);
	CHECK((yw & 0xFFu) == (uint32_t)y_sample);
	CHECK(y_sample >= 60 && y_sample <= 105); /* BT.601 red luma */
	CHECK(CTIL_N(host_media_sample)((uint32_t)h, 1, 0) < 110);  /* U low */
	CHECK(CTIL_N(host_media_sample)((uint32_t)h, 2, 0) > 210);  /* V high */
	{
		uint32_t uv = (uint32_t)CTIL_N(host_media_sample)((uint32_t)h, 8, 0);
		CHECK((uv & 0xFFu) == (uint32_t)CTIL_N(host_media_sample)((uint32_t)h, 1, 0));
		CHECK(((uv >> 8) & 0xFFu) == (uint32_t)CTIL_N(host_media_sample)((uint32_t)h, 2, 0));
	}

	/* second inter frame (vp9_frame1) with last_invisible = 0 */
	hdr[4] = 0;
	for (i = 0; i < CTIL_MEDIA_NVDEC_VP9_HDR; i++)
		CTIL_N(host_media_put)((uint32_t)h, i, hdr[i]);
	for (i = 0; i < sizeof vp9_frame1; i++)
		CTIL_N(host_media_put)((uint32_t)h, CTIL_MEDIA_NVDEC_VP9_HDR + i, vp9_frame1[i]);
	CHECK(CTIL_N(host_media_decode)((uint32_t)h, CTIL_MEDIA_NVDEC_VP9_HDR + (uint32_t)sizeof vp9_frame1) == 1);
	CHECK(CTIL_N(host_media_width)((uint32_t)h) == 32 && CTIL_N(host_media_height)((uint32_t)h) == 32);

	CTIL_N(host_media_close)((uint32_t)h);
	printf("ok media VP9 NVDEC SNXV decode + host_media_sample readback\n");
	return 0;
}

static int test_media_h264_nvdec(void)
{
	/* 16x16 blue H.264 High SPS + PPS + IDR (64 bytes, Annex B) */
	static const uint8_t h264_idr[64] = {
		0x00, 0x00, 0x00, 0x01, 0x67, 0x64, 0x00, 0x0a, 0xac, 0xd9, 0x5e, 0xc0, 0x44, 0x00, 0x00, 0x03,
		0x00, 0x04, 0x00, 0x00, 0x03, 0x00, 0x08, 0x3c, 0x48, 0x96, 0x58, 0x00, 0x00, 0x00, 0x01, 0x68,
		0xeb, 0xe3, 0xcb, 0x22, 0xc0, 0x00, 0x00, 0x01, 0x65, 0x88, 0x84, 0x00, 0x15, 0xff, 0xfe, 0xec,
		0xcf, 0x7e, 0x05, 0x37, 0x20, 0x3c, 0x8b, 0xf5, 0x94, 0x08, 0x74, 0xb5, 0x6f, 0x81, 0x00, 0x00
	};
	int32_t h = CTIL_N(host_media_open_config)(CTIL_MEDIA_H264, 0, 0, 1, 0, 0);
	uint32_t i;
	CHECK(h >= 0);
	for (i = 0; i < sizeof h264_idr; i++)
		CTIL_N(host_media_put)((uint32_t)h, i, h264_idr[i]);
	CHECK(CTIL_N(host_media_decode)((uint32_t)h, (uint32_t)sizeof h264_idr) == 1);
	CHECK(CTIL_N(host_media_width)((uint32_t)h) == 16 && CTIL_N(host_media_height)((uint32_t)h) == 16);
	{
		int32_t y = CTIL_N(host_media_sample)((uint32_t)h, 0, 0);
		int32_t u = CTIL_N(host_media_sample)((uint32_t)h, 1, 0);
		int32_t v = CTIL_N(host_media_sample)((uint32_t)h, 2, 0);
		CHECK(y > 0 && y < 80 && u > 200 && v < 130); /* BT.601 blue */
	}
	CTIL_N(host_media_close)((uint32_t)h);
	printf("ok media H.264 NVDEC decode-order output\n");
	return 0;
}

static int test_media_vp8_nvdec(void)
{
	static const struct {
		int key;
		uint32_t first_part, size;
		const char *md5;
	} frames[3] = {
		{1, 51, 200, "521ee8e0e7ad82845bb103be268befbf"},
		{0, 19, 108, "81cf3565f96cb3c08ef3681ece98326b"},
		{0, 21, 106, "405a4ed57874c06b8a2c01d83694bc27"}
	};
	uint8_t i420[40 * 24 * 3 / 2];
	int32_t h = CTIL_N(host_media_open_config)(CTIL_MEDIA_VP8, 0, 0, 1, 0, 0);
	uint32_t at = 0, f, i;
	CHECK(h >= 0);

	for (f = 0; f < 3; f++) {
		uint8_t hdr[10];
		uint32_t tag = (frames[f].key ? 0u : 1u) | (1u << 4) | (frames[f].first_part << 5);
		uint32_t hn = frames[f].key ? 10u : 3u;
		uint8_t sum[16];
		char hex[33];
		hdr[0] = (uint8_t)tag;
		hdr[1] = (uint8_t)(tag >> 8);
		hdr[2] = (uint8_t)(tag >> 16);
		if (frames[f].key) {
			hdr[3] = 0x9D;
			hdr[4] = 0x01;
			hdr[5] = 0x2A;
			hdr[6] = 40;
			hdr[7] = 0;
			hdr[8] = 24;
			hdr[9] = 0;
		}
		for (i = 0; i < hn; i++)
			CTIL_N(host_media_put)((uint32_t)h, i, hdr[i]);
		for (i = 0; i < frames[f].size; i++)
			CTIL_N(host_media_put)((uint32_t)h, hn + i, vp8_clip[at + i]);
		at += frames[f].size;
		CHECK(CTIL_N(host_media_decode)((uint32_t)h, hn + frames[f].size) == 1);
		CHECK(CTIL_N(host_media_width)((uint32_t)h) == 40 && CTIL_N(host_media_height)((uint32_t)h) == 24);
		for (i = 0; i < 40 * 24 / 4; i++) {
			uint32_t w = (uint32_t)CTIL_N(host_media_sample)((uint32_t)h, 4, i);
			i420[4 * i + 0] = (uint8_t)(w & 0xFFu);
			i420[4 * i + 1] = (uint8_t)((w >> 8) & 0xFFu);
			i420[4 * i + 2] = (uint8_t)((w >> 16) & 0xFFu);
			i420[4 * i + 3] = (uint8_t)((w >> 24) & 0xFFu);
		}
		for (i = 0; i < 20 * 12 / 2; i++) {
			uint32_t w = (uint32_t)CTIL_N(host_media_sample)((uint32_t)h, 8, i);
			i420[40 * 24 + 2 * i + 0] = (uint8_t)(w & 0xFFu);
			i420[40 * 24 + 20 * 12 + 2 * i + 0] = (uint8_t)((w >> 8) & 0xFFu);
			i420[40 * 24 + 2 * i + 1] = (uint8_t)((w >> 16) & 0xFFu);
			i420[40 * 24 + 20 * 12 + 2 * i + 1] = (uint8_t)((w >> 24) & 0xFFu);
		}
		av_md5_sum(sum, i420, sizeof i420);
		for (i = 0; i < 16; i++)
			snprintf(hex + 2 * i, 3, "%02x", sum[i]);
		CHECK(strcmp(hex, frames[f].md5) == 0);
	}
	CTIL_N(host_media_close)((uint32_t)h);
	printf("ok media VP8 NVDEC 3 frames match libvpx MD5s\n");
	return 0;
}

int main(void)
{
	CTIL_N(mem) = calloc(1, 0x10000);
	CHECK(CTIL_N(mem) != NULL);
	if (test_vp9_patch_direct())
		return 1;
	if (test_media_vp9_nvdec())
		return 1;
	if (test_media_vp8_nvdec())
		return 1;
	if (test_media_h264_nvdec())
		return 1;
	free(CTIL_N(mem));
	return 0;
}
