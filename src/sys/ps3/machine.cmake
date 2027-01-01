# SPDX-License-Identifier: GPL-3.0-or-later
# The PlayStation 3: the Cell's PPU (PowerPC, Cell model) and SPUs, the
# RSX; LV2 and the sce libraries as HLE (mle: the firmware's own libraries), the loader. src/files.cmake loads
# the guest ISAs, then src/sys/ps3/files.cmake (the machine's glue to the
# presenter), then these areas in order.
# the machine's short name, its maker and its kind, for the front ends (docs/systems/machines.md, "The names")
set(XSPE_MACHINE_NAME "PlayStation 3")
set(XSPE_MACHINE_MAKER "Sony")
set(XSPE_MACHINE_KIND home)
set(XSPE_GUESTS ppc spu rsx)
# the guests whose recompilers run the PPU and the SPUs (cmake/switch.cmake): src/rec/ppc<host>.lisp and spu<host>.lisp
set(XSPE_MACHINE_REC ppc spu)
# the PPU is the PowerPC model cell (src/isa/ppc/model/cell.lisp)
set(XSPE_PPC_MODEL cell CACHE STRING "PowerPC CPU model: src/isa/ppc/model/<model>.lisp")
set(XSPE_MACHINE_AREAS sys/ps3/lv2 sys/ps3/loader)
# the modes (cmake/switch.cmake): hle answers the sce/cell libraries a game imports with xspe's own
# (sys/ps3/lv2); mle runs the firmware's own libraries from /dev_flash/sys/external (liblv2.sprx first,
# the others as the process loads them), LV2's syscalls answered by xspe, and keeps xspe's library only
# where the console's needs the host (src/sys/ps3/lv2/prx.lisp, "The firmware's libraries"); lle at the end of
# this file. hle stays the default.
set(XSPE_MACHINE_MODES hle mle)
# the registers LV2 starts a PPU thread with where they differ from the PowerPC's reset, one Lisp file (start.lisp:
# VSCR[NJ] set) that LV2's files load and the plans a kit searches ahead too (cmake/pairplans.cmake), so that
# instruction selection plans VSCR[NJ] at that value (src/isel/seeds.lisp)
set(XSPE_MACHINE_START ${CMAKE_CURRENT_LIST_DIR}/start.lisp)
# the main CPU's model, which a window's title names after the machine (cmake/switch.cmake): the PPU's model
set(XSPE_MACHINE_CPU ${XSPE_PPC_MODEL})
# the display buffers' pixel format as a DRM fourcc (cmake/switch.cmake, :display-fourcc): video out's format 0,
# X8R8G8B8 (lv2/vidout.lisp), the bytes X R G B in memory: DRM_FORMAT_BGRX8888, "[31:0] B:G:R:x little endian"
# [DRMFOURCC]. A window shows display memory in place only where its compositor takes this format (tools/wlprobe)
set(XSPE_MACHINE_DISPLAY_FOURCC BX24)
# the network state's sockets (src/lib/net.lisp): sys_net's sockets, 64
set(XSPE_MACHINE_NET_SOCKETS 64)
# the table of render targets (src/core/gfx/state.lisp): a surface is any piece of memory, and a frame may draw into
# hundreds of them, so there are as many as the presenter has images for (src/sys/ps3/present.lisp checks it); what
# limits them is the memory that surfaces lie in
set(XSPE_MACHINE_RT_TARGETS 2048)
# LV2's kernel and the libraries are one area in both modes: the mode decides which libraries xspe
# answers (build-has :hle, src/sys/ps3/lv2/prx.lisp)
set(XSPE_MACHINE_SERVICE_AREAS sys/ps3/lv2)
# the PPU and the SPUs on host threads, unless a run is --deterministic (src/core/sched)
set(XSPE_THREADS_HOST ON)
# the entry of the emulator binary (main.lisp: boot, the run loop, the summary)
# (after its uses of the recompiler, recglue.lisp, or norec.lisp in their place in a build whose guests run
# in their interpreters only: src/sys/ps3/files.cmake puts it in front)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
# its address space (src/core/addrspace.lisp): where the kernel's areas and the staging area are, and on a 32-bit CPU host
# (XSPE_HOST=i386; docs/design.md, "The PS3 on a 32-bit host") the way from its addresses to the host's
set(XSPE_MACHINE_SPACE ${CMAKE_CURRENT_LIST_DIR}/space.lisp)
# BY HAND (#4415): the places on 32-bit Windows, for the interpreters. Wanted: the plan on the row WIN98 of
# src/hostisa/space.lisp, whose map the recompiler's tiles would have to take. On 32-bit Windows (XSPE_PLATFORM=win32; docs/design.md, "The PS3 on 32-bit Windows") a process has 1 to 6 and
# 9, A (the shared arena of Windows 9x) whole, and 70000000h-77FFFFFFh of 7 (msvcrt.dll is at 78000000h): the
# staging area keeps to 6 (src/lib/util.lisp), so mask 0x307F, and 0 (below 00400000h is not the process's) goes
# to 9, C (256 MiB of RSX local memory) to A, D (the stacks, 16 MiB, src/sys/ps3/lv2/alloc.lisp) to 7's first
# 128 MiB. The user's choice, 2026-12-14 (a table of places, over 64-bit Windows only or a page table)
set(XSPE_MACHINE_I386_WIN32_REGIONS 0x307F)
set(XSPE_MACHINE_I386_WIN32_PLACE "0:9;C:A;D:7/27")
# the GPU hosts: Vulkan (shared core:gfx + grv -> SPIR-V),
# Direct3D 12 (shared core:gfx + grv -> DXIL via dx12gfx),
# Metal 4 (presentgen.lisp: a flip's display buffer shown; the RSX's draws not lowered yet),
# an Intel GPU through the freebsd-drm host (raster.lisp: the software rasterizer, fragment programs on gen 9's EU),
# and direct Windows WDDM D3DKMT (presentgen.lisp: opens WDDM adapter, shows flips)
set(XSPE_MACHINE_GPUS vk mtl i915 amdgpu d3dkmt_nv sw adreno)
list(APPEND XSPE_MACHINE_GPUS dx12)
set(XSPE_MACHINE_SW_RASTER ON)
# XSPE_GPU=auto only picks hosts with full RSX 3D lowering (explicit -DXSPE_GPU=... still enables
# bring-up/experimental raw GPU hosts listed in XSPE_MACHINE_GPUS above)
set(XSPE_MACHINE_AUTO_GPUS vk sw)
# the calling convention its programs are compiled to (src/core/abi.lisp: the HLE's arguments, the stack's facts)
set(XSPE_MACHINE_ABI ppc64-elf)
# lle (src/sys/ps3/hw/README.md; the user's choice of 2026-12-19, boot-direct at LV0): LV0 and then the
# console's own hypervisor, LV1, or an OtherOS Linux kernel (--otheros) run on the PPU's two threads with
# their 64-bit operating environment (the model cellhv), every access through the PPU's translation to the
# real map of sys/ps3/hw; nothing of LV2, the loader or the HLE is in the build. The PPU is recompiled on
# hosts with a ppc pair (XSPE_MACHINE_REC ppc; --interp interprets it). Syscon, the NOR flash, the Cell's own
# registers and the SPEs' MMIO are described; isolated SPU loaders stop at the isolation boundary. No SPU runs
# its code yet, and the RSX and most of the Southbridge are not described: their real addresses are named by
# the run.
list(APPEND XSPE_MACHINE_MODES lle)
# the Southbridge's two ATA bridges (hw/patac.lisp) carry the shared ATA channel (src/dev/storage/ata)
# and its USB controller (hw/usb.lisp) carries the shared OpenHCI controller (src/dev/usb/ohci)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/storage/blk dev/storage/ata dev/usb/ohci sys/ps3/hw)
if(XSPE_MODE STREQUAL "lle")
    if(NOT DEFINED CACHE{XSPE_PPC_MODEL} OR "$CACHE{XSPE_PPC_MODEL}" STREQUAL "cell")
        set(XSPE_PPC_MODEL cellhv CACHE STRING "PowerPC CPU model: src/isa/ppc/model/<model>.lisp" FORCE)
    endif()
    if(NOT XSPE_PPC_MODEL STREQUAL "cellhv")
        message(FATAL_ERROR "XSPE_PPC_MODEL=${XSPE_PPC_MODEL}: the PS3's lle runs LV1 on cellhv (the PPU with its "
            "hypervisor state): -DXSPE_PPC_MODEL=cellhv")
    endif()
    set(XSPE_GUESTS ppc)
    set(XSPE_MACHINE_REC ppc)
    set(XSPE_MACHINE_AREAS)
    set(XSPE_MACHINE_SERVICE_AREAS)
    set(XSPE_MACHINE_START)
    set(XSPE_PPC_BUS ON)
    # the PPU's two threads on two host threads (hw/cpu.lisp, CPU-RUN-SMP), unless a run is --deterministic: on x86-64
    # alone. The guest's barriers are the host's (src/core/order.lisp), but what the two owe each other in our own code
    # (hw/params.lisp) is written in plain loads and stores, which x86's memory order makes good. Elsewhere one host
    # thread runs both
    set(XSPE_MACHINE_THREADS_ORDER strong)
    set(XSPE_BOOT_DIRECT ON)
    set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
    set(XSPE_MACHINE_CPU ${XSPE_PPC_MODEL})
    set(XSPE_MACHINE_GPUS vk sw)
    set(XSPE_MACHINE_AUTO_GPUS sw)
    set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/hw/main.lisp)
    # its memory is the real map of hw/, from address 0, not the lines of a program under LV2: BY HAND (#4415), 256 MiB
    # regions at their own addresses. Wanted: that map as a space
    set(XSPE_MACHINE_I386_REGIONS 0x30FF)
endif()
