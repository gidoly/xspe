# SPDX-License-Identifier: GPL-3.0-or-later
# GCE Vectrex vector console (src/sys/vectrex/README.md): Motorola MC6809 at
# 1.50 MHz (src/isa/m6809), MOS 6522 VIA (src/dev/io/m6522, D000h-D7FFh),
# AY-3-8912 PSG (src/dev/audio/ay8910 via VIA Port A + BC1/BDIR), DAC/integrator
# vector beam renderer (256x320 phosphor framebuffer), 1 KiB RAM, 32 KiB
# cartridge ROM and optional 8 KiB executive BIOS loader.
set(XSPE_MACHINE_NAME "Vectrex")
set(XSPE_MACHINE_MAKER "GCE")
set(XSPE_MACHINE_KIND home)
set(XSPE_GUESTS m6809 vecbeam)
set(XSPE_MACHINE_BASE dev/io/m6522 dev/audio/ay8910)
set(XSPE_MACHINE_MODES hle)
set(XSPE_MACHINE_CPU m6809)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
