# SPDX-License-Identifier: GPL-3.0-or-later
# switch.cmake: the build's switches, functionality decided at build time
# (docs/design.md, "Build switches"). Included by src/files.cmake right after
# the machine's machine.cmake.
#
# A switch is declared once, here, with xspe_switch:
#
#   xspe_switch(<name> VAR <cmake variable> DOC <text>
#               [DEFAULT ON|OFF] [HLE ON|OFF] [MLE ON|OFF] [LLE ON|OFF])
#
# and its value is, first match wins:
#
#   1. the user's: -D<variable>=ON|OFF (the cache);
#   2. the machine's: set(<variable> ON|OFF) in its machine.cmake;
#   3. the mode's preset: HLE, MLE or LLE, by XSPE_MODE;
#   4. DEFAULT (OFF when not given).
#
# The mode, XSPE_MODE, is hle, mle or lle (docs/design.md, "HLE, MLE and LLE"):
# - lle is full system emulation: the hardware modelled (XSPE_MACHINE_DEVICE_AREAS
#   are in the build), running the system's own firmware and boot chain (the
#   Switch: Hekate, Atmosphère, Horizon's kernel and system modules), cycle
#   accurate where the system needs it;
# - mle is intermediate emulation, as a traditional emulator, and must support
#   homebrew: the CPU runs the program, and the system's kernel and services
#   are answered by xspe (XSPE_MACHINE_SERVICE_AREAS are in the build; the
#   Switch: Horizon's kernel and its SwIPC services), no hardware modelled;
# - hle is hooking, as UltraHLE did, for commercial games only: known
#   functions of a game (those of its SDK) replaced by xspe's own
#   (XSPE_MACHINE_HLE_AREAS), on the services as in mle, and the transpiler
#   may skip guarantees that cost speed or skew timing while keeping
#   guest-visible results correct.
# Only the Switch is split so yet: the other machines' XSPE_MACHINE_HLE_AREAS
# still hold their system's services (their BIOS, kernels, libraries), which
# by these definitions are mle's, and move later. A machine lists the modes it
# supports in XSPE_MACHINE_MODES (the first is its default; hle when it lists
# none).
#
# The result, for CMake, is each switch's variable set to ON or OFF; for the
# Lisp, <build>/gen/build.lisp: the build as a model,
#
#   (defmodel build :family build :role :build :machine :ps1 :cpu :r3000a :mode :hle
#     :host "Linux 6.18.60 clang 22.1.8" :features (:hle :interp :mips-bus))
#
# with the machine's main CPU model where its machine.cmake names one
# (XSPE_MACHINE_CPU) and the host's system and C compiler with their versions,
# which a window's title says (src/run/machine.lisp),
# whose features are the switches that are on, read at transpile time with
# build-has, build-case and build-value (src/core/model.lisp). A switch puts
# code in the build or keeps it out; what a run does with it is the run's
# (threads-host: a run picks host threads or, with --deterministic, the
# deterministic scheduler).

set(XSPE_SWITCHES)

if(NOT XSPE_MACHINE_MODES)
    set(XSPE_MACHINE_MODES hle)
endif()
list(GET XSPE_MACHINE_MODES 0 xspe_default_mode)
set(XSPE_MODE ${xspe_default_mode} CACHE STRING
    "hle (hooks of a game's functions, commercial games only), mle (a traditional emulator: the system's services answered; homebrew supported) or lle (full system emulation: the hardware running the system's own firmware)")
set_property(CACHE XSPE_MODE PROPERTY STRINGS hle mle lle)
if(NOT XSPE_MODE MATCHES "^(hle|mle|lle)$")
    message(FATAL_ERROR "XSPE_MODE=${XSPE_MODE}: hle, mle or lle")
endif()
if(NOT XSPE_MODE IN_LIST XSPE_MACHINE_MODES)
    message(FATAL_ERROR "XSPE_MODE=${XSPE_MODE}: the machine ${XSPE_MACHINE} supports ${XSPE_MACHINE_MODES} "
        "(XSPE_MACHINE_MODES in src/sys/${XSPE_MACHINE}/machine.cmake); -DXSPE_MODE=${xspe_default_mode}")
endif()

# a macro, so that the switch's variable is set in the including scope
macro(xspe_switch name)
    cmake_parse_arguments(xs "" "VAR;DOC;DEFAULT;HLE;MLE;LLE" "" ${ARGN})
    if(NOT xs_VAR OR NOT xs_DOC)
        message(FATAL_ERROR "xspe_switch(${name}): VAR and DOC are required")
    endif()
    if(DEFINED CACHE{${xs_VAR}})
        # 1. the user's
        set(xs_value $CACHE{${xs_VAR}})
        set(xs_from "-D${xs_VAR}")
    elseif(DEFINED ${xs_VAR})
        # 2. the machine's
        set(xs_value ${${xs_VAR}})
        set(xs_from "src/sys/${XSPE_MACHINE}/machine.cmake")
    elseif(XSPE_MODE STREQUAL "hle" AND DEFINED xs_HLE)
        set(xs_value ${xs_HLE})
        set(xs_from "the hle preset")
    elseif(XSPE_MODE STREQUAL "mle" AND DEFINED xs_MLE)
        set(xs_value ${xs_MLE})
        set(xs_from "the mle preset")
    elseif(XSPE_MODE STREQUAL "lle" AND DEFINED xs_LLE)
        set(xs_value ${xs_LLE})
        set(xs_from "the lle preset")
    elseif(DEFINED xs_DEFAULT)
        set(xs_value ${xs_DEFAULT})
        set(xs_from "the default")
    else()
        set(xs_value OFF)
        set(xs_from "the default")
    endif()
    if(xs_value)
        set(${xs_VAR} ON)
    else()
        set(${xs_VAR} OFF)
    endif()
    list(APPEND XSPE_SWITCHES ${name})
    set(XSPE_SWITCH_VAR_${name} ${xs_VAR})
    set(XSPE_SWITCH_FROM_${name} "${xs_from}")
    set(XSPE_SWITCH_DOC_${name} "${xs_DOC}")
endmacro()

# The old XSPE_THREADS, read and mapped to the threads-host switch below
include(${CMAKE_CURRENT_LIST_DIR}/threads.cmake)
xspe_threads_map()

# ---- the switches ----

xspe_switch(hle VAR XSPE_HLE HLE ON MLE OFF LLE OFF
    DOC "hooks of a game's functions, commercial games only, guarantees that only cost relaxed: XSPE_MACHINE_HLE_AREAS are in the build")
xspe_switch(services VAR XSPE_SERVICES HLE ON MLE ON LLE OFF
    DOC "the system's kernel and services answered by xspe: XSPE_MACHINE_SERVICE_AREAS are in the build")
xspe_switch(devices VAR XSPE_DEVICES HLE OFF MLE OFF LLE ON
    DOC "the machine's hardware devices modelled (src/dev and the machine's bus): XSPE_MACHINE_DEVICE_AREAS are in the build")
xspe_switch(boot-direct VAR XSPE_BOOT_DIRECT
    DOC "with devices: the run starts where a boot ROM the machine does not run leaves its payload (its place, registers, clocks)")
# The machine's recompiler on the CPU host: XSPE_MACHINE_REC in its machine.cmake names the guests whose
# recompiler runs its CPU, and each one with a register map onto this host (src/rec/<guest><host>m.lisp, docs/rec.md)
# is a pair of it (cmake/recpairs.cmake). A machine with such a pair runs it by default; one with none interprets, and
# is refused the switch off.
include(${CMAKE_CURRENT_LIST_DIR}/recpairs.cmake)
foreach(guest ${XSPE_MACHINE_REC})
    if(NOT guest IN_LIST XSPE_GUESTS)
        message(FATAL_ERROR "XSPE_MACHINE_REC names ${guest}, which is not a guest of ${XSPE_MACHINE} "
            "(XSPE_GUESTS: ${XSPE_GUESTS}; src/sys/${XSPE_MACHINE}/machine.cmake)")
    endif()
endforeach()
xspe_rec_pairs(XSPE_MACHINE_REC_PAIRS ${CMAKE_CURRENT_LIST_DIR}/../src/rec ${XSPE_HOST} "${XSPE_MACHINE_CPU}"
    ${XSPE_MACHINE_REC})
if(XSPE_MACHINE_REC_PAIRS)
    set(xspe_interp_default OFF)
else()
    set(xspe_interp_default ON)
endif()
xspe_switch(interp VAR XSPE_MACHINE_INTERP DEFAULT ${xspe_interp_default}
    DOC "the guests run in their interpreters only: the binary needs no isel pair and no recompiler onto the CPU host")
if(NOT XSPE_MACHINE_INTERP AND NOT XSPE_MACHINE_REC_PAIRS)
    if(XSPE_MACHINE_REC)
        string(REPLACE ";" " " xspe_rec_names "${XSPE_MACHINE_REC}")
        string(CONCAT xspe_rec_why "none of its recompiled guests (${xspe_rec_names}) has a register map onto it for "
            "its CPU (${XSPE_MACHINE_CPU}), src/rec/<guest>${XSPE_HOST}m.lisp and cmake/recpairs.cmake")
    else()
        set(xspe_rec_why "its machine.cmake names no guest with a recompiler (XSPE_MACHINE_REC)")
    endif()
    message(FATAL_ERROR "XSPE_MACHINE_INTERP=OFF (${XSPE_SWITCH_FROM_interp}): ${XSPE_MACHINE} has no recompiler onto "
        "XSPE_HOST=${XSPE_HOST}: ${xspe_rec_why}. Its guests run in their interpreters: -DXSPE_MACHINE_INTERP=ON")
endif()
xspe_switch(cbc-native VAR XSPE_CBC_NATIVE
    DOC "the C bitcode's memory is the host's own, 64-bit addresses from 0 (the wide space at base 0): the native memory mode of an ahead-of-time image (xcc --native)")
xspe_switch(mips-bus VAR XSPE_MIPS_BUS
    DOC "the MIPS models' loads, stores and fetches go through the machine's memory map (src/isa/mips/bus.lisp)")
xspe_switch(a32-bus VAR XSPE_A32_BUS
    DOC "AArch32's loads, stores and fetches go through the machine's memory map (src/isa/a32/bus.lisp)")
xspe_switch(m68k-bus VAR XSPE_M68K_BUS
    DOC "the 680x0's reads, writes, fetches and interrupt acknowledges go through the machine's memory map (src/isa/m68k/bus.lisp)")
xspe_switch(i386-bus VAR XSPE_I386_BUS
    DOC "IA-32's loads, stores and fetches go through the machine's memory map (src/isa/i386/bus.lisp)")
xspe_switch(i386-sys VAR XSPE_I386_SYSTEM
    DOC "IA-32's system level: real-address and protected mode, segments, paging, interrupts and exceptions, the control registers and MSRs (src/isa/i386/sys.lisp); without it a program runs flat")
xspe_switch(ppc-bus VAR XSPE_PPC_BUS
    DOC "the PowerPC's loads, stores and fetches go through the machine's memory map (src/isa/ppc/bus.lisp)")
# the platform the binary runs on: unix (a POSIX system) or dos (MS-DOS under the loader XSPE.COM,
# tools/dosload; cmake/dosplat.cmake). DOS has no threads: a dos build carries the deterministic
# scheduler alone, whatever the machine says.
set(XSPE_PLATFORM unix CACHE STRING "the platform: unix, or dos (MS-DOS, XSPE_HOST=i386; cmake/dosplat.cmake)")
set_property(CACHE XSPE_PLATFORM PROPERTY STRINGS unix dos)
if(XSPE_PLATFORM STREQUAL "dos")
    if(NOT XSPE_HOST STREQUAL "i386")
        message(FATAL_ERROR "XSPE_PLATFORM=dos needs XSPE_HOST=i386 (and an XSPE_I386_MODELS of i486 or later), not ${XSPE_HOST}")
    endif()
    if(DEFINED CACHE{XSPE_THREADS_HOST} AND "$CACHE{XSPE_THREADS_HOST}")
        message(FATAL_ERROR "XSPE_PLATFORM=dos has no host threads: -DXSPE_THREADS_HOST=OFF or leave it out")
    endif()
    set(XSPE_THREADS_HOST OFF)
elseif(NOT XSPE_PLATFORM STREQUAL "unix")
    message(FATAL_ERROR "XSPE_PLATFORM=${XSPE_PLATFORM}: unix or dos")
endif()
xspe_switch(threads-host VAR XSPE_THREADS_HOST
    DOC "the kit carries host threads, one machine lock for the HLE (src/sched/host.lisp): a run uses them unless --deterministic")
# the host's network (docs/run.md, "Network"): the network state's host backend (src/lib/nethost.lisp) on the resolute's
# sockets (tools/ctil/resolute/unix/net.c, and win32/net.c on Winsock), for --net lan and host. On by default
# for a unix build on a 64-bit CPU host and for Windows builds (win32 resolute); a DOS build has
# no sockets
if(XSPE_PLATFORM STREQUAL "unix" AND NOT XSPE_HOST STREQUAL "i386")
    set(xspe_net_host_default ON)
else()
    set(xspe_net_host_default OFF)
endif()
xspe_switch(net-host VAR XSPE_NET_HOST DEFAULT ${xspe_net_host_default}
    DOC "the host's network is in the build: --net lan and --net host open host sockets (src/lib/nethost.lisp); without it a run has loop and off alone")
if(XSPE_NET_HOST AND XSPE_PLATFORM STREQUAL "dos")
    message(FATAL_ERROR "XSPE_NET_HOST=ON (${XSPE_SWITCH_FROM_net-host}): the host's network needs the unix or win32 "
        "resolute's sockets, and this is a DOS build: -DXSPE_NET_HOST=OFF")
endif()
xspe_switch(a64-cas VAR XSPE_A64_CAS DEFAULT ${XSPE_THREADS_HOST}
    DOC "A64's store-exclusives are host compare-and-swaps and its LSE atomics host atomics (src/isa/a64/ldst.lisp, lse.lisp): on with threads-host")
xspe_switch(ppc-cas VAR XSPE_PPC_CAS DEFAULT ${XSPE_THREADS_HOST}
    DOC "the PowerPC's store-conditionals are host compare-and-swaps (src/isa/ppc/ldst.lisp): on with threads-host")
xspe_switch(spu-cas VAR XSPE_SPU_CAS DEFAULT ${XSPE_THREADS_HOST}
    DOC "the SPU's getllar, putllc and putlluc take their line's stripe (src/isa/spu/mfc.lisp): on with threads-host")
# HLE contention weakening (src/core/lock.lisp): the uncontended path of an HLE hook runs without the machine
# lock, as its function on the console runs without entering the kernel. Only hle has it: in mle and lle the
# guest's own code does that path, and what reaches xspe is the kernel or the hardware, always under the lock.
xspe_switch(weak-locks VAR XSPE_WEAK_LOCKS HLE ${XSPE_THREADS_HOST} MLE OFF LLE OFF
    DOC "the HLE's uncontended paths run without the machine lock (weak sections, src/core/lock.lisp): on in hle with threads-host")
if(XSPE_WEAK_LOCKS AND NOT XSPE_MODE STREQUAL "hle")
    message(FATAL_ERROR "XSPE_WEAK_LOCKS=ON with XSPE_MODE=${XSPE_MODE}: only an hle build weakens the machine lock; "
        "-DXSPE_WEAK_LOCKS=OFF or leave it out")
endif()
if(XSPE_WEAK_LOCKS AND NOT XSPE_THREADS_HOST)
    message(FATAL_ERROR "XSPE_WEAK_LOCKS=ON with XSPE_THREADS_HOST=${XSPE_THREADS_HOST}: without host threads there is "
        "no machine lock to weaken; -DXSPE_WEAK_LOCKS=OFF or leave it out")
endif()
# a Debug build checks the {4:28} host map's aliasing (src/core/mem.lisp, HOST-EA); a release build has no check
if(CMAKE_BUILD_TYPE STREQUAL "Debug")
    set(xspe_alias_check ON)
else()
    set(xspe_alias_check OFF)
endif()
xspe_switch(mem-alias-check VAR XSPE_MEM_ALIAS_CHECK DEFAULT ${xspe_alias_check}
    DOC "a guest address whose bits 59:28 the {4:28} host map drops stops the program (HOST-EA): no cost when off")
# the N64's graphics microcode high-level emulated (src/sys/n64/gfx): an HLE build has it; off, the
# RSP runs every microcode (the reference its RDP commands are compared with)
xspe_switch(n64-gfx VAR XSPE_N64_GFX_HLE HLE ON MLE OFF LLE OFF
    DOC "the N64's graphics tasks of a known microcode done in HLE, not on the RSP (src/sys/n64/gfx)")
xspe_switch(n64-gfx-check VAR XSPE_N64_GFX_CHECK
    DOC "each graphics task the HLE does also runs on the RSP first; their RDP commands are compared (src/sys/n64/gfx)")
# the DS's 2D engine as the GBA's display (src/sys/gba/machine.cmake sets it)
xspe_switch(agb-2d VAR XSPE_NDS2D_AGB
    DOC "the 2D engine (src/isa/nds2d) is the GBA's display: 240 dots a line, its bitmap modes, its 5-bit colour effects, none of the DS's additions")
# Horizon's choices that differ by mode (the maintainer's answers of 2026-12-05): mle keeps what a
# traditional emulator guarantees, hle does what is enough for a commercial game
if(WIN32)
    set(xspe_shm_alias_hle OFF)
else()
    set(xspe_shm_alias_hle ON)
endif()
xspe_switch(shm-alias VAR XSPE_SHM_ALIAS HLE ${xspe_shm_alias_hle} MLE OFF LLE OFF
    DOC "a shared memory's map is a second view of its pages, with no copy (src/sys/horizon/kernel/shmem.lisp); off, Map copies it in and Unmap back")
if(WIN32 AND XSPE_SHM_ALIAS)
    message(FATAL_ERROR "XSPE_SHM_ALIAS=ON (${XSPE_SWITCH_FROM_shm-alias}): the win32 resolute does not "
        "implement 4 KiB wide memory aliasing (VirtualAlloc 64 KiB granularity); -DXSPE_SHM_ALIAS=OFF")
endif()
xspe_switch(gpu-thread VAR XSPE_GPU_THREAD HLE ON MLE OFF LLE OFF
    DOC "the Switch's GPU channels run on a GPU thread of their own (src/sys/horizon/service/nvdrv.lisp); off, at a submission, a CPU syncpoint increment and the services tick")
xspe_switch(nv-short-wait VAR XSPE_NV_SHORT_WAIT HLE ON MLE OFF LLE OFF
    DOC "nvdrv's blocking syncpoint waits not reached are answered Timeout at once, counted (src/sys/horizon/service/nvdrv.lisp); off, the IPC request parks until the value or the timeout")
xspe_switch(mme-alu-zero VAR XSPE_MME_ALU_ZERO HLE ON MLE OFF LLE OFF
    DOC "an MME ALU operation that does not exist gives the result 0, as ScarletNX does (src/isa/mme/insn.lisp); off, the word is skipped and counted")
# the form of the page tables (src/core/pt.lisp, the maintainer's answers to C3): hle takes the sparse form, mle and
# lle the fine one; XSPE_PT_FORMS gives a table another form, as name=fine or name=sparse (gmmu=fine;i486=sparse)
xspe_switch(pt-sparse VAR XSPE_PT_SPARSE HLE ON MLE OFF LLE OFF
    DOC "page tables (src/core/pt.lisp) in the sparse form: an index by u32 on a fixed arena, no permission checks, no faults but a recoverable format's; off, the fine form: each level walked, each permission checked")
xspe_switch(voodoo VAR XSPE_VOODOO_GPU
    DOC "the N64 RDP's drawing goes to a 3dfx Voodoo2 (src/isel/rdpvd.lisp; the card, or the reference without one): the Voodoo in the build as a GPU host")
# the GPU host (XSPE_GPU, src/files.cmake) as a switch, so that a description tells the builds apart
# at build time; set from XSPE_GPU only
if(DEFINED CACHE{XSPE_GPU_VOODOO})
    message(FATAL_ERROR "XSPE_GPU_VOODOO follows XSPE_GPU: give -DXSPE_GPU=voodoo (or vk), not -DXSPE_GPU_VOODOO")
endif()
if(XSPE_GPU STREQUAL "voodoo")
    set(XSPE_GPU_VOODOO ON)
else()
    set(XSPE_GPU_VOODOO OFF)
endif()
xspe_switch(gpu-voodoo VAR XSPE_GPU_VOODOO
    DOC "the GPU host is a 3dfx Voodoo (XSPE_GPU=voodoo): the presenter on it (src/present/vd*.lisp)")
if(DEFINED CACHE{XSPE_GPU_SGX})
    message(FATAL_ERROR "XSPE_GPU_SGX follows XSPE_GPU: give -DXSPE_GPU=sgx, not -DXSPE_GPU_SGX")
endif()
if(XSPE_GPU STREQUAL "sgx")
    set(XSPE_GPU_SGX ON)
else()
    set(XSPE_GPU_SGX OFF)
endif()
xspe_switch(gpu-sgx VAR XSPE_GPU_SGX
    DOC "the GPU host is the Vita's SGX (XSPE_GPU=sgx): SceGxm calls planned, USSE programs covered, the presenter on it (src/present/sg*.lisp); the USSE's memory the SGX's device memory")
if(XSPE_GPU STREQUAL "pica")
    set(XSPE_GPU_PICA ON)
else()
    set(XSPE_GPU_PICA OFF)
endif()
xspe_switch(gpu-pica VAR XSPE_GPU_PICA
    DOC "the GPU host is the 3DS's PICA200 (XSPE_GPU=pica): the presenter on it (src/present/pc*.lisp)")
if(DEFINED CACHE{XSPE_GPU_MTL})
    message(FATAL_ERROR "XSPE_GPU_MTL follows XSPE_GPU: give -DXSPE_GPU=mtl (or vk), not -DXSPE_GPU_MTL")
endif()
if(XSPE_GPU STREQUAL "mtl")
    set(XSPE_GPU_MTL ON)
else()
    set(XSPE_GPU_MTL OFF)
endif()
xspe_switch(gpu-mtl VAR XSPE_GPU_MTL
    DOC "the GPU host is Metal 4 (XSPE_GPU=mtl): Metal 4 + AIR, Metal presenter (src/present/mtl*.lisp)")
if(XSPE_GPU STREQUAL "dx12")
    set(XSPE_GPU_DX12 ON)
else()
    set(XSPE_GPU_DX12 OFF)
endif()
xspe_switch(gpu-dx12 VAR XSPE_GPU_DX12
    DOC "the GPU host is Direct3D 12 (XSPE_GPU=dx12): Direct3D 12 + DXIL, dedicated presenter (src/present/dx12*.lisp)")
if(XSPE_GPU STREQUAL "cuda" OR XSPE_GPU STREQUAL "vk-cuda" OR XSPE_GPU STREQUAL "vk-cuda-rop")
    set(XSPE_GPU_CUDA ON)
else()
    set(XSPE_GPU_CUDA OFF)
endif()
xspe_switch(gpu-cuda VAR XSPE_GPU_CUDA
    DOC "the compound CUDA/PTX ISA is active in the GPU host (XSPE_GPU=cuda, vk-cuda or vk-cuda-rop)")
if(XSPE_GPU STREQUAL "cuda" OR XSPE_GPU STREQUAL "vk-cuda-rop")
    set(XSPE_GPU_CUDA_ROP ON)
else()
    set(XSPE_GPU_CUDA_ROP OFF)
endif()
xspe_switch(gpu-cuda-rop VAR XSPE_GPU_CUDA_ROP
    DOC "ROPs are emulated in CUDA (XSPE_GPU=cuda or vk-cuda-rop, without SPIR-V graphics pipelines)")
if(XSPE_GPU STREQUAL "rocm" OR XSPE_GPU STREQUAL "vk-rocm")
    set(XSPE_GPU_ROCM ON)
else()
    set(XSPE_GPU_ROCM OFF)
endif()
xspe_switch(gpu-rocm VAR XSPE_GPU_ROCM
    DOC "the ROCm host is in the GPU host: RDNA code objects through the HSA runtime (XSPE_GPU=rocm or vk-rocm)")
if(XSPE_GPU STREQUAL "rocm")
    set(XSPE_GPU_ROCM_ROP ON)
else()
    set(XSPE_GPU_ROCM_ROP OFF)
endif()
xspe_switch(gpu-rocm-rop VAR XSPE_GPU_ROCM_ROP
    DOC "ROPs are emulated in compute on ROCm (XSPE_GPU=rocm, no Vulkan in the build)")
xspe_switch(vd-hybrid VAR XSPE_VOODOO_HYBRID DEFAULT ON
    DOC "on the Voodoo: what the card cannot do, or does at a higher cost, goes to the CPU host (HYBRID, docs/gfx.md); off: FULL, only the card draws, the rest refused by name and counted")
xspe_switch(ps4-write-back VAR XSPE_PS4_WRITE_BACK
    DOC "the PS4's flipped GPU-drawn buffers are copied back to guest memory (re-tiled) at every flip: waits for the device")
xspe_switch(isel-superopt VAR XSPE_ISEL_SUPEROPT DEFAULT ON
    DOC "run the ported superoptimization engines (e-graph/fusion, SAT holes/snippet DB, STOKE MCMC) during isel plan search")
xspe_switch(stoke-gpu VAR XSPE_STOKE_GPU DEFAULT OFF
    DOC "use Vulkan GPU-parallel chains in STOKE MCMC during isel plan search and register ctil_stoke_gpu")
# The kit as a Compiler Explorer (tools/gui's Explore tab): --explore FILE puts the main CPU's code in FILE through
# the kit's own recompiler and writes the host code it makes (docs/run.md, "Explore"). Off by default: the kit is
# then without the guest's assembler tables and the host's disassembler, and refuses --explore with a message.
xspe_switch(explore VAR XSPE_WITH_EXPLORE DEFAULT OFF
    DOC "the kit's --explore FILE: the main CPU's assembly (or its words) through the kit's recompiler, the host code written disassembled (docs/run.md, \"Explore\"); off: --explore is refused")

# ---- <build>/gen/build.lisp ----

# the host map: how a guest address becomes an offset in the flat 4 GiB (src/core/mem.lisp, HOST-EA):
# flat (the low 32 bits), r4o28 (the {4:28} map of a 64-bit guest), or xor:<hex> (guest XOR k). A
# 32-bit CPU host (XSPE_HOST=i386) defaults to r4o28, every other to flat.
# A machine may give an i386 host's defaults in its machine.cmake: XSPE_MACHINE_I386_MAP, XSPE_MACHINE_I386_MEM and
# XSPE_MACHINE_I386_REGIONS (the PS3: flat, regions, its regions' mask).
if(XSPE_HOST STREQUAL "i386" AND XSPE_MACHINE_I386_MAP)
    set(xspe_host_map_default ${XSPE_MACHINE_I386_MAP})
elseif(XSPE_HOST STREQUAL "i386")
    set(xspe_host_map_default r4o28)
else()
    set(xspe_host_map_default flat)
endif()
set(XSPE_HOST_MAP ${xspe_host_map_default} CACHE STRING "the host map: flat, r4o28 or xor:<hex> (src/core/mem.lisp)")
# a 32-bit host's guest memory (cmake/i386host.cmake): the build model's :mem-size is the bytes of
# offsets there are, which the descriptions' own areas must fit in (src/lib/util.lisp's staging area)
set(xspe_host_mem_default window)
set(xspe_host_mem_regions_default 0x7FFE)
if(XSPE_HOST STREQUAL "i386" AND XSPE_MACHINE_I386_MEM)
    set(xspe_host_mem_default ${XSPE_MACHINE_I386_MEM})
endif()
if(XSPE_HOST STREQUAL "i386" AND XSPE_MACHINE_I386_REGIONS)
    set(xspe_host_mem_regions_default ${XSPE_MACHINE_I386_REGIONS})
endif()
set(XSPE_HOST_MEM ${xspe_host_mem_default} CACHE STRING "an i386 host's guest memory: window or regions (cmake/i386host.cmake)")
set_property(CACHE XSPE_HOST_MEM PROPERTY STRINGS window regions)
set(XSPE_HOST_MEM_WINDOW 1073741824 CACHE STRING "XSPE_HOST_MEM=window: its bytes (a power of two)")
set(XSPE_HOST_MEM_REGIONS ${xspe_host_mem_regions_default} CACHE STRING "XSPE_HOST_MEM=regions: the mask of 256 MiB regions")
if(NOT XSPE_HOST_MEM MATCHES "^(window|regions)$")
    message(FATAL_ERROR "XSPE_HOST_MEM=${XSPE_HOST_MEM}: window or regions")
endif()
# :mem-regions, the mask of the 256 MiB regions of offsets that are memory (the window's, the regions', all 16)
if(XSPE_HOST STREQUAL "i386" AND XSPE_HOST_MEM STREQUAL "window")
    set(xspe_mem_size ${XSPE_HOST_MEM_WINDOW})
    math(EXPR xspe_mem_regions "(1 << ((${XSPE_HOST_MEM_WINDOW} + 268435455) / 268435456)) - 1" OUTPUT_FORMAT HEXADECIMAL)
elseif(XSPE_HOST STREQUAL "i386")
    set(xspe_mem_size 4294967296)
    math(EXPR xspe_mem_regions "${XSPE_HOST_MEM_REGIONS} & 0xFFFF" OUTPUT_FORMAT HEXADECIMAL)
else()
    set(xspe_mem_size 4294967296)
    set(xspe_mem_regions 0xFFFF)
endif()
string(REPLACE "0x" "#x" xspe_mem_regions_lisp ${xspe_mem_regions})
# :net-sockets, the number of sockets of the network state (src/lib/net.lisp): the machine's, from its
# machine.cmake (XSPE_MACHINE_NET_SOCKETS), else 32
if(NOT XSPE_MACHINE_NET_SOCKETS)
    set(XSPE_MACHINE_NET_SOCKETS 32)
endif()
if(NOT XSPE_MACHINE_NET_SOCKETS MATCHES "^[1-9][0-9]*$")
    message(FATAL_ERROR "XSPE_MACHINE_NET_SOCKETS=${XSPE_MACHINE_NET_SOCKETS}: a count of sockets")
endif()
if(XSPE_HOST_MAP MATCHES "^(flat|r4o28)$")
    set(xspe_host_map_lisp ":${XSPE_HOST_MAP}")
elseif(XSPE_HOST_MAP MATCHES "^xor:([0-9A-Fa-f]+)$")
    set(xspe_host_map_lisp "(:xor #x${CMAKE_MATCH_1})")
else()
    message(FATAL_ERROR "XSPE_HOST_MAP=${XSPE_HOST_MAP}: flat, r4o28 or xor:<hex>")
endif()

# the exceptions to pt-sparse, for each table: the build model's :pt-forms; a name no DEFPT declares stops the
# transpiler (src/core/pt.lisp, PT-FORMS-CHECK)
set(XSPE_PT_FORMS "" CACHE STRING "the page tables whose form is not pt-sparse's: name=fine|sparse;... (src/core/pt.lisp)")
set(xspe_pt_forms_lisp)
foreach(f ${XSPE_PT_FORMS})
    if(NOT f MATCHES "^([a-z0-9-]+)=(fine|sparse)$")
        message(FATAL_ERROR "XSPE_PT_FORMS: ${f} is not name=fine or name=sparse")
    endif()
    list(APPEND xspe_pt_forms_lisp "(${CMAKE_MATCH_1} . :${CMAKE_MATCH_2})")
endforeach()
list(JOIN xspe_pt_forms_lisp " " xspe_pt_forms_lisp)

if(NOT XSPE_GEN_DIR)
    set(XSPE_GEN_DIR ${CMAKE_BINARY_DIR}/gen)
endif()
set(XSPE_BUILD_LISP ${XSPE_GEN_DIR}/build.lisp)
set(xspe_on)
set(xspe_doc)
foreach(s ${XSPE_SWITCHES})
    if(${XSPE_SWITCH_VAR_${s}})
        list(APPEND xspe_on ":${s}")
        set(state on)
    else()
        set(state off)
    endif()
    string(APPEND xspe_doc ";;;;   ${s} (${XSPE_SWITCH_VAR_${s}}) ${state}, from ${XSPE_SWITCH_FROM_${s}}: ${XSPE_SWITCH_DOC_${s}}\n")
endforeach()
list(JOIN xspe_on " " xspe_on)
# the modes the machine has, for the kit's --help (src/run/machine.lisp)
set(xspe_modes_lisp)
foreach(m ${XSPE_MACHINE_MODES})
    list(APPEND xspe_modes_lisp ":${m}")
endforeach()
list(JOIN xspe_modes_lisp " " xspe_modes_lisp)
# the machine's recompiler pairs onto the CPU host, whether or not the interp switch leaves them out, and the
# host: a run's first line says which runs its CPU and why (src/run/machine.lisp, CPU-WORDS)
set(xspe_rec_lisp)
foreach(p ${XSPE_MACHINE_REC_PAIRS})
    list(APPEND xspe_rec_lisp ":${p}")
endforeach()
list(JOIN xspe_rec_lisp " " xspe_rec_lisp)
# the machine's main CPU model, where it names one, and the host: its system and its C compiler with its major
# version, for a window's title, "ps3-cell-hle (50 FPS) - FreeBSD clang 22" (src/run/machine.lisp). The title's
# first part has to show in a title bar cut short: 32 characters at the most with three digits of frames a second
set(xspe_cpu_lisp)
set(xspe_title_head "${XSPE_MACHINE}-${XSPE_MODE} (999 FPS)")
if(XSPE_MACHINE_CPU)
    set(xspe_cpu_lisp " :cpu :${XSPE_MACHINE_CPU}")
    set(xspe_title_head "${XSPE_MACHINE}-${XSPE_MACHINE_CPU}-${XSPE_MODE} (999 FPS)")
endif()
string(LENGTH "${xspe_title_head}" xspe_title_length)
if(xspe_title_length GREATER 32)
    message(FATAL_ERROR "the window title's first part, \"${xspe_title_head}\", is ${xspe_title_length} characters: "
        "32 at the most (XSPE_MACHINE_CPU in src/sys/${XSPE_MACHINE}/machine.cmake is ${XSPE_MACHINE_CPU})")
endif()
if(CMAKE_C_COMPILER_ID STREQUAL "GNU")
    set(xspe_host_cc gcc)
else()
    string(TOLOWER "${CMAKE_C_COMPILER_ID}" xspe_host_cc)
endif()
# with their versions, as a window's title says them after its hyphen: the system's as far as its numbers go
# (a kernel's "6.18.60-gentoo" is 6.18.60), the compiler's whole
string(REGEX MATCH "^[0-9]+(\\.[0-9]+)*" xspe_host_os_version "${CMAKE_SYSTEM_VERSION}")
if(xspe_host_os_version)
    set(xspe_host_words "${CMAKE_SYSTEM_NAME} ${xspe_host_os_version} ${xspe_host_cc} ${CMAKE_C_COMPILER_VERSION}")
else()
    set(xspe_host_words "${CMAKE_SYSTEM_NAME} ${xspe_host_cc} ${CMAKE_C_COMPILER_VERSION}")
endif()
# the A64 system counter's frequency (CNTFRQ_EL0 and the rate of CNTPCT_EL0, src/isa/a64/sys.lisp): a machine
# whose counter is not the Switch's 19.2 MHz sets XSPE_A64_CNTFRQ in its machine.cmake (sys/ounce: 31.25 MHz), the
# build model's :a64-cntfrq
set(xspe_cntfrq_lisp)
if(XSPE_A64_CNTFRQ)
    if(NOT XSPE_A64_CNTFRQ MATCHES "^[1-9][0-9]*$" OR XSPE_A64_CNTFRQ GREATER 4294967295)
        message(FATAL_ERROR "XSPE_A64_CNTFRQ=${XSPE_A64_CNTFRQ}: a frequency in Hz, 1 to 4294967295")
    endif()
    set(xspe_cntfrq_lisp " :a64-cntfrq ${XSPE_A64_CNTFRQ}")
endif()
# the PAC keys an HLE system gives the A64 CPU (src/isa/a64/pauth.lisp): in mle and hle the system is EL1, and it
# gives the values that its EL1 code writes, before EL0 runs. They are constants of the build (the build model's
# :a64-pac-keys and :a64-pac-enable), which the description folds: no run-time read of a key register. A machine
# whose system gives keys declares XSPE_A64_PAC_KEYS in its machine.cmake (sys/ounce), empty by default: no keys,
# and PAuth runs as before (the pointer kept, PACGA's fixed mix). The keys are ten 64-bit values in hex, in the
# order APIAKeyHi_EL1 APIAKeyLo_EL1 APIBKeyHi APIBKeyLo APDAKeyHi APDAKeyLo APDBKeyHi APDBKeyLo APGAKeyHi
# APGAKeyLo; XSPE_A64_PAC_ENABLE is the set of SCTLR_EL1's EnIA EnIB EnDA EnDB that the system sets (PACGA has
# no enable bit). In lle the guest's own EL1 code writes the keys with MSR, so the build gives none.
set(xspe_pac_lisp)
if(XSPE_A64_PAC_KEYS)
    if(XSPE_MODE STREQUAL "lle")
        message(FATAL_ERROR "XSPE_A64_PAC_KEYS: in lle the guest's EL1 code writes the keys (MSR APIAKeyLo_EL1 ..); "
            "the build gives keys only in mle and hle")
    endif()
    list(LENGTH XSPE_A64_PAC_KEYS xspe_pac_n)
    if(NOT xspe_pac_n EQUAL 10)
        message(FATAL_ERROR "XSPE_A64_PAC_KEYS: ${xspe_pac_n} values; ten 64-bit values in hex, "
            "APIAKeyHi_EL1 APIAKeyLo_EL1 .. APGAKeyHi_EL1 APGAKeyLo_EL1")
    endif()
    set(xspe_pac_words)
    foreach(k ${XSPE_A64_PAC_KEYS})
        string(REGEX REPLACE "^0[xX]" "" k "${k}")
        if(NOT k MATCHES "^[0-9a-fA-F]+$")
            message(FATAL_ERROR "XSPE_A64_PAC_KEYS: ${k} is not a value in hex")
        endif()
        string(LENGTH "${k}" xspe_pac_len)
        if(xspe_pac_len GREATER 16)
            message(FATAL_ERROR "XSPE_A64_PAC_KEYS: ${k} has more than 64 bits")
        endif()
        list(APPEND xspe_pac_words "#x${k}")
    endforeach()
    set(xspe_pac_en)
    foreach(e ${XSPE_A64_PAC_ENABLE})
        string(TOLOWER "${e}" e)
        string(REGEX REPLACE "^en" "" e "${e}")
        if(NOT e MATCHES "^(ia|ib|da|db)$")
            message(FATAL_ERROR "XSPE_A64_PAC_ENABLE: ${e}: of EnIA EnIB EnDA EnDB")
        endif()
        list(APPEND xspe_pac_en ":${e}")
    endforeach()
    list(JOIN xspe_pac_words " " xspe_pac_words)
    list(JOIN xspe_pac_en " " xspe_pac_en)
    set(xspe_pac_lisp "\n  :a64-pac-keys (${xspe_pac_words}) :a64-pac-enable (${xspe_pac_en})")
elseif(XSPE_A64_PAC_ENABLE)
    message(FATAL_ERROR "XSPE_A64_PAC_ENABLE without XSPE_A64_PAC_KEYS: an enable bit needs its key")
endif()
string(CONCAT xspe_build_text
    ";;;; build.lisp - this build's switches (generated by cmake/switch.cmake, do not edit).\n"
    ";;;; SPDX-License-Identifier: GPL-3.0-or-later\n"
    ";;;;\n"
    ";;;; docs/design.md, \"Build switches\". Machine ${XSPE_MACHINE}, mode ${XSPE_MODE}:\n"
    "${xspe_doc}"
    "\n(in-package :core)\n\n"
    "(defmodel build :family build :role :build :machine :${XSPE_MACHINE}${xspe_cpu_lisp} :mode :${XSPE_MODE} :modes (${xspe_modes_lisp})\n"
    "  :rec (${xspe_rec_lisp}) :rec-host :${XSPE_HOST}\n"
    "  :host \"${xspe_host_words}\" :host-map ${xspe_host_map_lisp} :mem-size ${xspe_mem_size} :mem-regions ${xspe_mem_regions_lisp}\n"
    "  :net-sockets ${XSPE_MACHINE_NET_SOCKETS}\n"
    "  :pt-forms (${xspe_pt_forms_lisp})${xspe_cntfrq_lisp}${xspe_pac_lisp}\n"
    "  :features (${xspe_on}))\n")
# rewritten only when it changes, so that a reconfigure does not retranspile
file(WRITE ${XSPE_BUILD_LISP}.new "${xspe_build_text}")
configure_file(${XSPE_BUILD_LISP}.new ${XSPE_BUILD_LISP} COPYONLY)
get_property(xspe_switches_reported GLOBAL PROPERTY XSPE_SWITCHES_REPORTED)
if(NOT xspe_switches_reported)
    set_property(GLOBAL PROPERTY XSPE_SWITCHES_REPORTED TRUE)
    message(STATUS "Build switches: machine ${XSPE_MACHINE}, mode ${XSPE_MODE}, on: ${xspe_on}")
    if(XSPE_PT_SPARSE)
        set(xspe_pt_default sparse)
    else()
        set(xspe_pt_default fine)
    endif()
    if(XSPE_PT_FORMS)
        message(STATUS "Page tables: ${xspe_pt_default} (pt-sparse, from ${XSPE_SWITCH_FROM_pt-sparse}), but ${XSPE_PT_FORMS}")
    else()
        message(STATUS "Page tables: ${xspe_pt_default} (pt-sparse, from ${XSPE_SWITCH_FROM_pt-sparse})")
    endif()
    message(STATUS "isel superopt engines: ${XSPE_ISEL_SUPEROPT} (XSPE_ISEL_SUPEROPT, from ${XSPE_SWITCH_FROM_isel-superopt}); STOKE GPU: ${XSPE_STOKE_GPU} (XSPE_STOKE_GPU, from ${XSPE_SWITCH_FROM_stoke-gpu})")
endif()
