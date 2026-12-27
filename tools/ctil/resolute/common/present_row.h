/* SPDX-License-Identifier: GPL-3.0-or-later */
#ifndef CTIL_PRESENT_ROW_H
#define CTIL_PRESENT_ROW_H
#include <stdint.h>

/* Clip the displayed image after the flip. Only the loop bound uses the cropped height. */
static inline uint32_t present_flipped_row(uint32_t source_height, uint32_t y)
{
	return source_height - 1u - y;
}
#endif
