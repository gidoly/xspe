#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Generate a raw 1ST_READ.BIN and an SH-4 ELF32 executable for dreamcast_kit_bin / dreamcast_kit_elf."""
import os
import struct
import sys

bin_path, elf_path = sys.argv[1], sys.argv[2]
os.makedirs(os.path.dirname(bin_path), exist_ok=True)

words = [
    0xD105,  # 00: mov.l @0x18, r1 (8C200000h)
    0xD206,  # 02: mov.l @0x1C, r2 (A05F8000h)
    0x6322,  # 04: mov.l @r2, r3
    0x1130,  # 06: mov.l r3, @(0, r1)
    0xD205,  # 08: mov.l @0x20, r2 (A05F689Ch)
    0x6322,  # 0A: mov.l @r2, r3
    0x1131,  # 0C: mov.l r3, @(4, r1)
    0xD305,  # 0E: mov.l @0x24, r3 (600D600Dh)
    0x1132,  # 10: mov.l r3, @(8, r1)
    0x001B,  # 12: sleep
    0xAFFD,  # 14: bra 0x12
    0x0009,  # 16: nop
]
payload = b''.join(struct.pack('<H', w) for w in words) + struct.pack(
    '<IIII', 0x8C200000, 0xA05F8000, 0xA05F689C, 0x600D600D
)

with open(bin_path, 'wb') as f:
    f.write(payload)

ehdr = struct.pack(
    '<16sHHIIIIIHHHHHH',
    b'\x7fELF\x01\x01\x01' + b'\x00' * 9,
    2, 42, 1, 0x8C010000, 52, 0, 0, 52, 32, 1, 0, 0, 0,
)
phdr = struct.pack(
    '<IIIIIIII',
    1, 0x100, 0x8C010000, 0x0C010000, len(payload), len(payload), 5, 4,
)
elf = ehdr + phdr + b'\x00' * (0x100 - len(ehdr) - len(phdr)) + payload
with open(elf_path, 'wb') as f:
    f.write(elf)
