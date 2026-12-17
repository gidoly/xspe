/* SPDX-License-Identifier: GPL-3.0-or-later
   Copyright 2026 the ScarletNX contributors
   The 3D registers a channel of ScarletNX ([SCARLETNX]) starts from, for the test maxwell_reset_scarletnx: its
   reset_3d, which rsref.cmake takes from the checkout's src/nx/gpu/gpu.c into reset_3d.inc (gpu.c does not build
   alone), with the register numbers of its src/nx/gpu/maxwell/maxwell_3d_regs.h. It prints each word that is not 0,
   as tests/isa/sm53/reset.lisp does. */
#include <inttypes.h>
#include <stdio.h>
#include <string.h>
#include "nx/gpu/maxwell/maxwell_3d_regs.h"
#include "reset_3d.inc"
int main(void) {
    static u32 r[0x1000]; /* the words reset.lisp prints */
    reset_3d(r);
    for (unsigned m = 0; m < 0x1000; m++)
        if (r[m]) printf("(#x%03X #x%" PRIX32 ")\n", m, r[m]);
    return 0;
}
