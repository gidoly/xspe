# SPDX-License-Identifier: GPL-3.0-or-later
# The PlayStation (PS1): the R3000A (src/isa/mips, model r3000a) and its
# GTE, the GPU (src/isa/psxgpu); the hardware around them
# (src/sys/ps1/files.cmake), the HLE BIOS (src/os/ps1). The R3000A runs
# in recompiled blocks on x86-64 and PowerPC64 by default (src/rec/mips.lisp
# and ps1.lisp, mipsx86m.lisp's and mipsppc's maps, falling back per
# instruction to the interpreter when unmapped; --interp or the interp
# switch interprets it; IA-32 has no map for it: interpreted), the GPU in
# its interpreter; every CPU access goes through the PS1's memory map (the
# mips-bus switch, src/isa/mips/bus.lisp); the presenter (src/present)
# draws its GPU's primitives and shows its display area (present.lisp).
# the machine's short name, its maker and its kind, for the front ends (docs/systems/machines.md, "The names")
set(XSPE_MACHINE_NAME "PlayStation")
set(XSPE_MACHINE_MAKER "Sony")
set(XSPE_MACHINE_KIND home)
set(XSPE_GUESTS mips psxgpu)
# the R3000A alone: the family's default has the PS2's R5900 too, whose instructions the plans' search would take
xspe_machine_models(mips r3000a REQUIRE r3000a)
# the guest whose recompiler runs the R3000A (cmake/switch.cmake, cmake/recpairs.cmake)
set(XSPE_MACHINE_REC mips)
# block-table cap for 2 MiB RAM + 512 KiB BIOS (2^16 slots, 2^15 blocks; host limit stays upper bound)
set(XSPE_MACHINE_REC_SLOT_BITS 16)
# high-level emulated only: its BIOS is HLE (cmake/switch.cmake)
set(XSPE_MACHINE_MODES hle)
# the main CPU's model, which a window's title names after the machine (cmake/switch.cmake): the R3000A
set(XSPE_MACHINE_CPU r3000a)
# switches: the CPU's accesses through the memory map
set(XSPE_MIPS_BUS ON)
# GPU GP0 rasterization and SPU mixing run as :stream units planned by CORE:CONCPLAN
# (ps1unit.lisp, src/core/sched/unit.lisp); automatically off on LV2/DOS
set(XSPE_THREADS_HOST ON)
# the root counters, a bank of the shared description (src/dev/timer/rcnt); the
# SPU's voices, a bank of the sound chips' (src/dev/audio/spu)
set(XSPE_MACHINE_BASE dev/timer/rcnt dev/audio/spu)
set(XSPE_MACHINE_AREAS os/ps1/bios)
set(XSPE_MACHINE_HLE_AREAS os/ps1/bios)
# the binary only: the picture shown through the presenter, the entry
# the GPU hosts it is described for: Vulkan, Direct3D 12, Metal, the Voodoo (its pictures and draws through
# the presenter's planner, src/present/vd*.lisp), the 3DS's PICA200 (src/present/pc*.lisp),
# and the PS3's RSX (src/present/rsxraster.lisp + lv2_rsx scanout on XSPE_PLATFORM=lv2)
set(XSPE_MACHINE_PIXELS psxgpu:px)
set(XSPE_MACHINE_PICTURES OFF)
set(XSPE_MACHINE_LOOPS psxgpu:px-loops:src/isa/psxgpu/loops.lisp)
set(XSPE_MACHINE_GPUS vk dx12 mtl voodoo pica rsx)
# the GPU's pixels in lines, by the loops that the kit's build writes; the picture shown; the entry
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/../../isa/psxgpu/line.lisp ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_PICTURE_PIXELS 524288)
# the calling convention its programs are compiled to (src/core/abi.lisp: the HLE's arguments, the stack's facts)
set(XSPE_MACHINE_ABI mips-o32)
# the RAM a well-behaved stack lives in, mapped directly: RAM's first 2 MiB through KUSEG, KSEG0 and KSEG1
# (docs/relaxations.md, "The guest stack is always ours"; src/rec/ps1.lisp)
set(XSPE_MACHINE_STACK_RAM 0x00000000+0x200000 0x80000000+0x200000 0xA0000000+0x200000)
