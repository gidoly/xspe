# SPDX-License-Identifier: GPL-3.0-or-later
# Panasonic 3DO Interactive Multiplayer (src/sys/threedo/README.md): ARM60 at 12.5 MHz
# (src/isa/a32, model arm7di with XSPE_A32_BUS), 2 MiB DRAM, 1 MiB VRAM, 32 KiB NVRAM,
# optional 1 MiB BIOS ROM ($03000000), MADAM (SPORT fill/copy, DMA/CEL stubs), CLIO
# (timers, INT0/INT1 IRQ/FIQ, VCNT), VDL RGB555 display scan-out, and AIF/Opera/raw loader.
# the machine's short name, its maker and its kind, for the front ends (docs/machines.md, "The names")
set(XSPE_MACHINE_NAME "3DO Interactive Multiplayer")
set(XSPE_MACHINE_MAKER "Panasonic")
set(XSPE_MACHINE_KIND home)
set(XSPE_GUESTS arm)
set(XSPE_ARM_MODES a32)
xspe_machine_models(a32 arm7di REQUIRE arm7di)
set(XSPE_A32_BUS ON)
set(XSPE_MACHINE_MODES hle)
set(XSPE_MACHINE_CPU arm7di)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
# its programs follow no host calling convention (ARM60 assembly / AIF): src/core/abi.lisp's none
set(XSPE_MACHINE_ABI none)
