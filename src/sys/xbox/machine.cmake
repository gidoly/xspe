# SPDX-License-Identifier: GPL-3.0-or-later
# The original Microsoft Xbox (README.md): its CPU is a Pentium III, IA-32 (src/isa/x86/ia32 as a guest, the model
# i686 with MMX, FXSR and SSE, interpreted: no IA-32 -> x86-64 pair yet). The machine's own area (src/sys/xbox:
# RAM and its views, the bus, the XBE loader, the CPU's run loop) has no family to share with. The kernel's
# exports (xboxkrnl.exe by ordinal: memory, threads, objects, files, the HAL, the Xbox's own) are a service area,
# sys/xbox/kernel (docs/design.md, "HLE, MLE and LLE"): mle, a traditional emulator, answers the kernel; the
# hooks of the XDK's libraries (hle) are not written yet.
# the NV2A (src/isa/nv2a: its MMIO, the pusher, Kelvin) is the machine's GPU on the bus (bus.lisp)
# the machine's short name, its maker and its kind, for the front ends (docs/machines.md, "The names")
set(XSPE_MACHINE_NAME "Xbox")
set(XSPE_MACHINE_MAKER "Microsoft")
set(XSPE_MACHINE_KIND home)
set(XSPE_GUESTS x86 nv2a)
# the CPU's accesses go through the machine's map (bus.lisp: RAM, the NV2A's BAR, the APU's)
set(XSPE_I386_BUS ON)
# the CPU model: the P6 family with the Pentium III's features (src/isa/x86/ia32/model/i686.lisp), unless the user's
# -DXSPE_I386_MODELS or -DXSPE_I386_FEATURES says otherwise. The x87's transcendentals are not described in
# src/isa/x86/ia32 yet: the guest stops at the first such form, by its name (cpu.lisp)
if(NOT DEFINED CACHE{XSPE_I386_MODELS})
    set(XSPE_I386_MODELS i686 CACHE STRING
        "i386 CPU models: src/isa/i386/model/<model>.lisp, a list, in load order (the first keeps the names)")
endif()
if(NOT DEFINED CACHE{XSPE_I386_FEATURES})
    set(XSPE_I386_FEATURES mmx fxsr sse CACHE STRING "IA-32 optional features of the model (a list: mmx, sep, fxsr, sse)")
endif()
set(XSPE_MACHINE_MODES mle)
# host worker thread for the NV2A pusher stream (planned by core:concplan; off on MS-DOS / --deterministic)
set(XSPE_THREADS_HOST ON)
# the main CPU's model, which a window's title names after the machine (cmake/switch.cmake)
set(XSPE_MACHINE_CPU p3)
set(XSPE_MACHINE_AREAS sys/xbox/kernel)
set(XSPE_MACHINE_SERVICE_AREAS sys/xbox/kernel)
set(XSPE_MACHINE_ABI sysv-i386)
# the binary only: the entry
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
