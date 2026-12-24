# SPDX-License-Identifier: GPL-3.0-or-later
# BBC Micro Model B home computer (src/sys/bbcmicro/README.md): MOS 6502 at
# 2.00 MHz (src/isa/m6502, model mos6502, XSPE_M6502_BUS), Motorola MC6845 CRTC
# (src/dev/video/mc6845, FE00h-FE01h), Video ULA (FE20h-FE21h, 16-entry palette,
# 640x256 Modes 0/1/2/4/5), Texas Instruments SN76489 PSG (src/dev/audio/sn76489 via
# System VIA slow bus), dual MOS 6522 VIAs (src/dev/io/m6522, FE40h/FE60h, VSync
# CA1 IRQ & timers), 32 KiB RAM, sideways ROM banking (FE30h), and binary/ROM loader.
set(XSPE_MACHINE_NAME "BBC Micro")
set(XSPE_MACHINE_MAKER "Acorn")
set(XSPE_MACHINE_KIND computer)
set(XSPE_GUESTS m6502 bbcvula)
set(XSPE_MACHINE_PIXELS bbcvula:screen)
xspe_machine_models(m6502 mos6502 REQUIRE mos6502)
set(XSPE_M6502_BUS ON)
set(XSPE_MACHINE_BASE dev/video/mc6845 dev/audio/sn76489 dev/io/m6522)
set(XSPE_MACHINE_MODES hle)
set(XSPE_MACHINE_CPU mos6502)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
