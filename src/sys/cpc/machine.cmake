# SPDX-License-Identifier: GPL-3.0-or-later
# Amstrad CPC 464/6128 home computer (src/sys/cpc/README.md): Zilog Z80 at
# 4.00 MHz (src/isa/z80), Motorola MC6845 CRTC (src/dev/video/mc6845, I/O BCxx-BFxx),
# Gate Array (I/O 7Fxx: 27-colour hardware palette, Modes 0/1/2 640x200 scanout,
# 52-line HSync IRQ divider, 128 KiB RAM & ROM banking), AY-3-8910 PSG
# (src/dev/audio/ay8910 via i8255 PPI F4xx-F7xx), and .sna snapshot / binary loader.
set(XSPE_MACHINE_NAME "Amstrad CPC")
set(XSPE_MACHINE_MAKER "Amstrad")
set(XSPE_MACHINE_KIND computer)
set(XSPE_GUESTS z80 cpcga)
set(XSPE_MACHINE_PIXELS cpcga:screen)
set(XSPE_MACHINE_REC z80)
set(XSPE_MACHINE_BASE dev/video/mc6845 dev/audio/ay8910 dev/io/i8255)
set(XSPE_MACHINE_MODES hle)
set(XSPE_MACHINE_CPU z80)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
