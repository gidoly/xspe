# SPDX-License-Identifier: GPL-3.0-or-later
# Nintendo Virtual Boy (src/sys/vb/README.md): NEC V810 + VUE at 20 MHz (`src/isa/v810`,
# model `v810vue`, `XSPE_V810_BUS`), 64 KiB WRAM, 64 KiB Cart SRAM, VIP stereo 384x224
# dual-eye processor, VSU 6-ch wavetable+noise audio (`core:audio`), timer & dual-D-pad input.
set(XSPE_MACHINE_NAME "Nintendo Virtual Boy")
set(XSPE_MACHINE_MAKER "Nintendo")
set(XSPE_MACHINE_KIND handheld)
set(XSPE_GUESTS v810)
set(XSPE_V810_MODEL v810vue)
set(XSPE_V810_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU v810vue)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
