# SPDX-License-Identifier: GPL-3.0-or-later
# Sega Dreamcast (src/sys/dreamcast/README.md): SH-4 + Holly + PowerVR2 TA + AICA ARM7DI + Maple + GD-ROM.
# SPDX-License-Identifier: GPL-3.0-or-later
set(XSPE_MACHINE_NAME "Sega Dreamcast")
set(XSPE_MACHINE_MAKER "Sega")
set(XSPE_MACHINE_KIND home)
set(XSPE_GUESTS sh arm)
set(XSPE_ARM_MODES a32)
xspe_machine_models(sh sh4 REQUIRE sh4)
xspe_machine_models(a32 arm7di REQUIRE arm7di)
set(XSPE_SH_BUS ON)
set(XSPE_A32_BUS ON)
set(XSPE_MACHINE_MODES hle)
set(XSPE_MACHINE_CPU sh4)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI sh-elf)
