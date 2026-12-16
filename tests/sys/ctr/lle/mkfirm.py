#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Generate a minimal Nintendo 3DS FIRM binary booting both ARM9 and ARM11."""
import os
import struct
import sys

out_path = sys.argv[1]
os.makedirs(os.path.dirname(out_path), exist_ok=True)

# ARM9 code loaded at 0x08000000:
#   0x00: ldr r0, [pc, #0x10] -> 0x1FF80100 (AXI WRAM sentinel0)
#   0x04: ldr r1, [pc, #0x10] -> 0x39534433 ('3DS9')
#   0x08: str r1, [r0]
#   0x0C: ldr r2, [pc, #0x0C] -> 0x10008000 (PXI9)
#   0x10: mov r3, #0x8000
#   0x14: str r3, [r2, #4]
#   0x18: str r1, [r2, #8]
#   0x1C: b .
#   0x20: .word 0x1FF80100
#   0x24: .word 0x39534433
#   0x28: .word 0x10008000
arm9_words = [
    0xE59F0018, 0xE59F1018, 0xE5801000,
    0xE59F2014, 0xE3A03902, 0xE5823004,
    0xE5821008, 0xEAFFFFFE,
    0x1FF80100, 0x39534433, 0x10008000,
]

# ARM11 code loaded at 0x1FF80000:
#   0x00: ldr r0, [pc, #0x08] -> 0x1FF80104 (AXI WRAM sentinel1)
#   0x04: ldr r1, [pc, #0x08] -> 0x33454C4C ('LLE3')
#   0x08: str r1, [r0]
#   0x0C: b .
#   0x10: .word 0x1FF80104
#   0x14: .word 0x33454C4C
arm11_words = [
    0xE59F0008, 0xE59F1008, 0xE5801000, 0xEAFFFFFE,
    0x1FF80104, 0x33454C4C,
]

arm9_bin = struct.pack("<" + "I" * len(arm9_words), *arm9_words)
arm11_bin = struct.pack("<" + "I" * len(arm11_words), *arm11_words)

firm = bytearray(0x400)
struct.pack_into("<IIII", firm, 0x00, 0x4D524946, 0, 0x1FF80000, 0x08000000)
# Section 0: ARM9 -> 0x08000000 (off 0x200, copy_method 1)
struct.pack_into("<IIII", firm, 0x40, 0x200, 0x08000000, len(arm9_bin), 1)
# Section 1: ARM11 -> 0x1FF80000 (off 0x300, copy_method 0)
struct.pack_into("<IIII", firm, 0x70, 0x300, 0x1FF80000, len(arm11_bin), 0)
firm[0x200:0x200 + len(arm9_bin)] = arm9_bin
firm[0x300:0x300 + len(arm11_bin)] = arm11_bin

with open(out_path, "wb") as f:
    f.write(firm)
