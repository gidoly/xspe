# SPDX-License-Identifier: GPL-3.0-or-later
# The PlayStation Portable (README.md): its CPU is the Allegrex (src/isa/mips, model allegrex, with its FPU
# and VFPU), recompiled on x86-64 by default (src/rec/mips.lisp and psp.lisp, mipsx86m.lisp's map; --interp
# or the interp switch interprets it; IA-32 has no map for it), every access through the PSP's memory map
# (bus.lisp: the kernel and uncached
# address bits dropped, scratchpad, VRAM and RAM, anything else a bus error). The machine's own area
# (src/sys/psp: the map, the loader of ELF and PRX programs and of EBOOT.PBP, the CPU's run loop and its
# threads) calls the kernel's and the libraries' HLE by NID (sys/psp/hle, an HLE area).
# the machine's short name, its maker and its kind, for the front ends (docs/machines.md, "The names")
set(XSPE_MACHINE_NAME "PlayStation Portable")
set(XSPE_MACHINE_MAKER "Sony")
set(XSPE_MACHINE_KIND handheld)
set(XSPE_GUESTS mips)
xspe_machine_models(mips allegrex REQUIRE allegrex)
set(XSPE_MACHINE_CPU allegrex)
# the guest whose recompiler runs the Allegrex (cmake/switch.cmake, cmake/recpairs.cmake)
set(XSPE_MACHINE_REC mips)
set(XSPE_MIPS_BUS ON)
# host threads / core:concplan topology initialization for PSP (ready for GE/ME streams; off on MS-DOS / --deterministic)
set(XSPE_THREADS_HOST ON)
set(XSPE_MACHINE_MODES hle)
set(XSPE_MACHINE_AREAS sys/psp/hle)
set(XSPE_MACHINE_HLE_AREAS sys/psp/hle)
set(XSPE_MACHINE_ABI mips-eabi32)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
