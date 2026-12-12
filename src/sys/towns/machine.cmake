# SPDX-License-Identifier: GPL-3.0-or-later
# FM Towns Marty (README.md): IA-32 CPU (src/isa/x86/ia32 with XSPE_I386_BUS and XSPE_I386_SYSTEM),
# 4 MiB main RAM, 512 KiB two-layer VRAM, 128 KiB sprite RAM, CRTC/palette/joypad/timer/PIC/audio I/O,
# and Towns OS / Phar Lap INT 21h + TBIOS INT 90h HLE over real x86 IDT trap gates.
# the machine's short name, its maker and its kind, for the front ends (docs/machines.md, "The names")
set(XSPE_MACHINE_NAME "FM Towns Marty")
set(XSPE_MACHINE_MAKER "Fujitsu")
set(XSPE_MACHINE_KIND home)
set(XSPE_GUESTS x86)
set(XSPE_I386_BUS ON)
set(XSPE_I386_SYSTEM ON)
if(NOT DEFINED CACHE{XSPE_I386_MODELS})
    set(XSPE_I386_MODELS i486 CACHE STRING
        "i386 CPU models: src/isa/i386/model/<model>.lisp, a list, in load order (the first keeps the names)")
endif()
if(NOT DEFINED CACHE{XSPE_I386_FEATURES})
    set(XSPE_I386_FEATURES "" CACHE STRING "IA-32 optional features of the model (a list: mmx, sep, fxsr, sse)")
endif()
set(XSPE_MACHINE_MODES hle)
set(XSPE_MACHINE_CPU ${XSPE_I386_MODELS})
set(XSPE_MACHINE_GPU_BACKENDS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI sysv-i386)
