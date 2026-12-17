# SPDX-License-Identifier: GPL-3.0-or-later
# The PlayStation 3: the Cell's PPU (PowerPC, Cell model) and SPUs, the
# RSX; LV2 and the sce libraries as HLE (mle: the firmware's own libraries), the loader. src/files.cmake loads
# the guest ISAs, then src/sys/ps3/files.cmake (the machine's glue to the
# presenter), then these areas in order.
# the machine's short name, its maker and its kind, for the front ends (docs/machines.md, "The names")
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
# where the console's needs the host (src/sys/ps3/lv2/prx.lisp, "The firmware's libraries"). No lle:
# the RSX, the SPUs' MFC and the rest of the hardware are not modelled as devices. hle stays the default.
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
# LV2's kernel and the libraries are one area in both modes: the mode decides which libraries xspe
# answers (build-has :hle, src/sys/ps3/lv2/prx.lisp)
set(XSPE_MACHINE_SERVICE_AREAS sys/ps3/lv2)
# the PPU and the SPUs on host threads, unless a run is --deterministic (src/core/sched)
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
# on 32-bit Windows (XSPE_PLATFORM=win32; docs/design.md, "The PS3 on 32-bit Windows") a process has 1 to 6 and
# 9, A (the shared arena of Windows 9x) whole, and 70000000h-77FFFFFFh of 7 (msvcrt.dll is at 78000000h): the
# staging area keeps to 6 (src/lib/util.lisp), so mask 0x307F, and 0 (below 00400000h is not the process's) goes
# to 9, C (256 MiB of RSX local memory) to A, D (the stacks, 16 MiB, src/sys/ps3/lv2/alloc.lisp) to 7's first
# 128 MiB. The user's choice, 2026-12-14 (a table of places, over 64-bit Windows only or a page table)
set(XSPE_MACHINE_I386_WIN32_REGIONS 0x307F)
set(XSPE_MACHINE_I386_WIN32_PLACE "0:9;C:A;D:7/27")
# the GPU hosts: Vulkan (the RSX's pairs, src/isel/rsxvk*.lisp),
# Metal 4 (presentgen.lisp: a flip's display buffer shown; the RSX's draws not lowered yet),
# an Intel GPU through the freebsd-drm host (presenti9.lisp: clears on the GPU, a flip's display buffer shown),
# and direct NVIDIA Windows D3DKMT (presentgen.lisp: opens NVIDIA WDDM adapter, shows flips)
set(XSPE_MACHINE_GPUS vk mtl i915 amdgpu d3dkmt_nv sw adreno)
# XSPE_GPU=auto only picks hosts with full RSX 3D lowering (explicit -DXSPE_GPU=... still enables
# bring-up/experimental raw GPU hosts listed in XSPE_MACHINE_GPUS above)
set(XSPE_MACHINE_AUTO_GPUS vk sw)
# the calling convention its programs are compiled to (src/core/abi.lisp: the HLE's arguments, the stack's facts)
set(XSPE_MACHINE_ABI ppc64-elf)
