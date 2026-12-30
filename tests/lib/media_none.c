/* media_none.c - the media state's none back end (XSPE_MEDIA_HOST=none; tools/ctil/resolute/media/media.c): every
 * codec's open answers HOST-MEDIA-UNBUILT, a handle never made is refused (its drain too), the back end's drain is
 * refused as unbuilt (never "nothing left"), and the program links with nothing of FFmpeg (it is built without it).
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#include "unix.h"

#include "../media/media.h"

uint8_t *CTIL_N(mem);
#if CTIL_SOFT_ALIAS
uint8_t **CTIL_N(fmem_soft);
#endif

int main(void)
{
	uint32_t c;
	int bad = 0;
#ifdef CTIL_MEDIA_FFMPEG
	printf("FAIL: built with the ffmpeg back end\n");
	return 1;
#endif
	CTIL_N(mem) = calloc(1, 0x10000);
	if (!CTIL_N(mem))
		return 1;
	for (c = 0; c <= CTIL_MEDIA_CODECS; c++) {
		int32_t r = CTIL_N(host_media_open)(c), q = CTIL_N(host_media_open_config)(c, 0x100, 12, 0, 2, 48000);
		int32_t rh = CTIL_N(host_media_hw_open)(c), qh = CTIL_N(host_media_hw_open_config)(c, 0x100, 12, 0, 2, 48000);
		if (r != CTIL_MEDIA_UNBUILT || q != CTIL_MEDIA_UNBUILT || rh != CTIL_MEDIA_UNBUILT || qh != CTIL_MEDIA_UNBUILT) {
			printf("FAIL codec %u: open %d/%d, open-config %d/%d, want -1 (unbuilt)\n", c, (int)r, (int)rh, (int)q, (int)qh);
			bad++;
		}
	}
	if (CTIL_N(host_media_input)(0, 0x100, 16) != CTIL_MEDIA_INVALID || CTIL_N(host_media_decode)(0, 16) != CTIL_MEDIA_INVALID ||
	    CTIL_N(host_media_image)(0, 0x100, 64, 1) != CTIL_MEDIA_INVALID || CTIL_N(host_media_width)(0) != 0 ||
	    CTIL_N(host_media_channels)(0) != 0 || CTIL_N(host_media_flush)(0) != CTIL_MEDIA_INVALID ||
	    CTIL_N(host_media_hw_input)(0, 0x100, 16) != CTIL_MEDIA_INVALID || CTIL_N(host_media_hw_decode)(0, 16) != CTIL_MEDIA_INVALID ||
	    CTIL_N(host_media_hw_image)(0, 0x100, 64, 1) != CTIL_MEDIA_INVALID || CTIL_N(host_media_hw_width)(0) != 0 ||
	    CTIL_N(host_media_hw_height)(0) != 0 || CTIL_N(host_media_hw_components)(0) != 0 ||
	    CTIL_N(host_media_hw_color)(0) != 0 || CTIL_N(host_media_hw_channels)(0) != 0 ||
	    CTIL_N(host_media_hw_sample)(0, 0, 0) != 0 || CTIL_N(host_media_hw_flush)(0) != CTIL_MEDIA_INVALID) {
		printf("FAIL: handle 0, never made, was taken\n");
		bad++;
	}
	if (CTIL_N(mediab_flush)(0) != CTIL_MEDIA_UNBUILT) {
		printf("FAIL: the none back end's drain answered %d, want -1 (unbuilt)\n", (int)CTIL_N(mediab_flush)(0));
		bad++;
	}
	if (!bad)
		printf("ok none: codecs 0-%u unbuilt (-1), handle 0 refused, the drain unbuilt\n", (unsigned)CTIL_MEDIA_CODECS);
	return bad != 0;
}
