/* h264lisp.h - host declarations for pure-Lisp H.264 FFmpeg oracle (tests/media/h264lisp.c).
 * SPDX-License-Identifier: GPL-3.0-or-later */
#ifndef XSPE_TEST_H264LISP_H
#define XSPE_TEST_H264LISP_H

#include <stdint.h>

#ifndef CTIL_PREFIX
#define CTIL_PREFIX kit
#endif
#define H264L_CAT_(a, b) a##_##b
#define H264L_CAT(a, b)  H264L_CAT_(a, b)
#define H264L_N(x)       H264L_CAT(CTIL_PREFIX, x)

int32_t  H264L_N(host_h264_next_au)(void);
uint32_t H264L_N(host_h264_get_byte)(uint32_t idx);
int32_t  H264L_N(host_h264_check_frame)(uint32_t w, uint32_t h, uint32_t pad);
void     H264L_N(host_h264_put_y)(uint32_t idx, uint32_t v);
void     H264L_N(host_h264_put_u)(uint32_t idx, uint32_t v);
void     H264L_N(host_h264_put_v)(uint32_t idx, uint32_t v);
int32_t  H264L_N(h264_lisp_run_stream)(void);
int32_t  H264L_N(vp9_lisp_run_stream)(void);

#endif
