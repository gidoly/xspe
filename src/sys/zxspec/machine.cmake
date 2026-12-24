# SPDX-License-Identifier: GPL-3.0-or-later
# Sinclair ZX Spectrum 48K (src/sys/zxspec/README.md): Zilog Z80 at 3.5 MHz
# (src/isa/z80), 16 KiB ROM + 48 KiB RAM (4000h-FFFFh), ULA 320x240 display
# (256x192 non-linear bitmap + 32x24 attribute/FLASH/BRIGHT + scanline border),
# 1-bit EAR beeper 48 kHz audio, 8x5 keyboard matrix + Kempston joystick, 50 Hz
# ULA frame IRQ, and 48K .sna snapshot / ROM loader.
set(XSPE_MACHINE_NAME "ZX Spectrum 48K")
set(XSPE_MACHINE_MAKER "Sinclair")
set(XSPE_MACHINE_KIND computer)
set(XSPE_GUESTS z80 zxula)
set(XSPE_MACHINE_REC z80)
set(XSPE_MACHINE_MODES hle)
set(XSPE_MACHINE_CPU z80)
set(XSPE_MACHINE_PIXELS zxula:screen)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
