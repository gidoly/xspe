# SPDX-License-Identifier: GPL-3.0-or-later
# The PlayStation 3: the Cell's PPU (PowerPC, Cell model) and SPUs, the
# RSX; LV2 and the sce libraries as HLE, the loader. src/files.cmake loads
# the guest ISAs, then src/sys/ps3/files.cmake (the machine's glue to the
# presenter), then these areas in order.
set(XSPE_GUESTS ppc spu rsx)
# the guests whose recompilers run the PPU and the SPUs (cmake/switch.cmake): src/rec/ppc<host>.lisp and spu<host>.lisp
set(XSPE_MACHINE_REC ppc spu)
# the PPU is the PowerPC model cell (src/isa/ppc/model/cell.lisp)
set(XSPE_PPC_MODEL cell CACHE STRING "PowerPC CPU model: src/isa/ppc/model/<model>.lisp")
set(XSPE_MACHINE_AREAS sys/ps3/lv2 sys/ps3/loader)
# high-level emulated only: LV2 and the sce libraries are HLE (cmake/switch.cmake);
# the loader boots through them, so there is no lle PS3 yet
set(XSPE_MACHINE_MODES hle)
# the main CPU's model, which a window's title names after the machine (cmake/switch.cmake): the PPU's model
set(XSPE_MACHINE_CPU ${XSPE_PPC_MODEL})
set(XSPE_MACHINE_HLE_AREAS sys/ps3/lv2)
# the PPU and the SPUs on host threads, unless a run is --deterministic (src/sched)
set(XSPE_THREADS_HOST ON)
# the entry of the emulator binary (main.lisp: boot, the run loop, the summary)
# (after its uses of the recompiler, recglue.lisp, or norec.lisp in their place in a build whose guests run
# in their interpreters only: src/sys/ps3/files.cmake puts it in front)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
# on a 32-bit CPU host (XSPE_HOST=i386; docs/design.md, "The PS3 on a 32-bit host"): its effective addresses are
# 32 bits, so the map is flat, and its memory is the 256 MiB regions it uses, each at its own place: 0 to 7
# (the program and PRXs, the HLE, user memory, the RSX's context, the first mmapper area, the staging area) and
# C, D (RSX local memory, the stacks): mask 0x30FF
set(XSPE_MACHINE_I386_MAP flat)
set(XSPE_MACHINE_I386_MEM regions)
set(XSPE_MACHINE_I386_REGIONS 0x30FF)
# the GPU hosts: Vulkan (the RSX's pairs, src/isel/rsxvk*.lisp), Direct3D 12 (src/isel/rsxdx12*.lisp),
# and the 3dfx Voodoo, the baseline of a DOS build (presentvd.lisp: a flip's display buffer shown)
set(XSPE_MACHINE_GPUS vk dx12 voodoo)
