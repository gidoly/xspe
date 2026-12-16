#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Generate a minimal 2 KiB Nintendo Virtual Boy (.vb) ROM booting from reset vector FFFFFFF0h."""
import os
import struct
import sys

rom_path = sys.argv[1]
os.makedirs(os.path.dirname(rom_path), exist_ok=True)

# 2 KiB ROM mirrored into FFFFF800h..FFFFFFFFh; offset 0x7F0 maps to FFFFFFF0h reset vector,
# offset 0x000 maps to FFFFF800h.
# Write V810 little-endian halfwords at FFFFF800h:
#   movhi 0x0500, r0, r10   (r10 = 0x05000000 WRAM)   op=0x2F, r2=10, r1=0 -> w0=(0x2F<<10)|(10<<5)|0=0xBD40, w1=0x0500
#   movhi 0x5642, r0, r11   (r11 = 0x56420000)        op=0x2F, r2=11, r1=0 -> w0=(0x2F<<10)|(11<<5)|0=0xBD60, w1=0x5642
#   ori   0x4F59, r11, r11  (r11 = 0x56424F59 'VBOY') op=0x2C, r2=11, r1=11 -> (0x2C<<10)|(11<<5)|11=0xB16B, 0x4F59
#   st.w  r11, 0x100[r10]   ([05000100h] = 'VBOY')    op=0x37, r2=11, r1=10 -> (0x37<<10)|(11<<5)|10=0xDD6A, 0x0100
#   halt                                              op=0x1A -> 0x6800
#   br -2 (loop on halt)                              bcond 5, disp=-2 -> 0x8AFE
# At FFFFFFF0h (offset 0x7F0): jr -0x7F0 -> target FFFFF800h!
#   disp = -0x7F0 & 0x3FFFFFF = 0x3FFF810 -> w0 = (0x2A<<10) | (disp>>16) = 0xABFF, w1 = 0xF810.
rom = bytearray(2048)
code = [
    0xBD40, 0x0500,  # movhi 0x0500, r0, r10
    0xBD60, 0x5642,  # movhi 0x5642, r0, r11
    0xB16B, 0x4F59,  # ori   0x4F59, r11, r11
    0xDD6A, 0x0100,  # st.w  r11, 0x100[r10]
    0x6800,          # halt
    0x8AFE,          # br -2
]
for idx, w in enumerate(code):
    struct.pack_into('<H', rom, idx * 2, w)
struct.pack_into('<HH', rom, 0x7F0, 0xABFF, 0xF810)

with open(rom_path, 'wb') as f:
    f.write(rom)
