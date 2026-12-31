# SPDX-License-Identifier: GPL-3.0-or-later
# The Nintendo Switch (README.md): its CPU runs A64 and AArch32 (src/isa/arm as a guest,
# recompiled to x86-64 in hle and mle: the pair a64x86 below), its GPU's channels, engines and
# SM53 shaders live in src/isa/sm53, and the 3D engine's macro unit runs
# macros (src/isa/nvmme, before sm53, which uses it). Horizon's shared
# area (src/os/horizon: the loader, later the kernel and the services) comes
# first, XSPE_MACHINE_BASE, with its parameters (src/os/horizon/params.lisp, XSPE_HORIZON_PARAMS).
# the machine's short name, its maker and its kind, for the front ends (docs/systems/machines.md, "The names")
set(XSPE_MACHINE_NAME "Nintendo Switch")
set(XSPE_MACHINE_MAKER "Nintendo")
set(XSPE_MACHINE_KIND home)
# the Switch's hardware revisions (cmake/models.cmake, src/core/model.lisp): erista by default (1 revision =
# zero-cost compile-time folding); -DXSPE_NX_MODELS="erista;mariko" opts into runtime multiplexing
xspe_machine_revisions(nx ${CMAKE_CURRENT_LIST_DIR} erista)
if(NOT DEFINED CACHE{XSPE_DEV_GPU_NVGPU_MODEL})
    set(XSPE_DEV_GPU_NVGPU_MODEL gm20b CACHE STRING "NVIDIA GPU model: src/dev/gpu/nvgpu/model/<model>.lisp (gm20b, ga10f)")
endif()
if(NOT DEFINED CACHE{XSPE_NVMME_MODEL})
    set(XSPE_NVMME_MODEL mme CACHE STRING "NVIDIA macro unit model: src/isa/nvmme/model/<model>.lisp (mme, mme2)")
endif()
if(NOT DEFINED CACHE{XSPE_NVSASS_MODEL})
    set(XSPE_NVSASS_MODEL sm53 CACHE STRING "NVIDIA SASS shader ISA model: src/isa/nvsass/model/<model>.lisp (sm53, sm75..sm121f)")
endif()
set(XSPE_GUESTS arm nvmme nvsass)
set(XSPE_ARM_MODES a32 a64)
set(XSPE_MACHINE_DEV_AREAS dev/gpu/nvgpu)
set(XSPE_MACHINE_GPUS vk dx12 mtl i915 amdgpu d3dkmt_nv nvrm sw adreno)
set(XSPE_MACHINE_SW_RASTER ON)
set(XSPE_MACHINE_AUTO_GPUS vk dx12 sw)
# the guest whose recompiler runs the CPU (cmake/switch.cmake): A64's (src/rec/a64.lisp, derived regmap); an
# instruction with no plan through its interpreter. -DXSPE_MACHINE_INTERP=ON or --interp interprets. In lle
# (below) the a57 recompiler is opt-in (-DXSPE_MACHINE_INTERP=OFF) until the menus are measured
set(XSPE_MACHINE_REC a64)
if(NOT XSPE_PLATFORM STREQUAL "android")
    set(XSPE_MACHINE_REC_SLOT_BITS 21)
endif()
set(XSPE_MACHINE_OS horizon)
# the build fixes the machine's layout, and the list of the devices that can
# hotplug with the bound of each: *hotplug* in the Horizon parameters
# (src/os/horizon/params.lisp), now the controllers on the Npads (No1 to No8
# and Handheld), later USB. The kernel's event table is sized from the
# devices there too. Nothing else hotplugs.
# the modes (cmake/switch.cmake): lle runs the console's own software on the
# modelled T210 (Hekate, Atmosphère, then Horizon's kernel); mle runs a
# program on Horizon's kernel and SwIPC services as xspe answers them; hle adds
# the nn hooks of a game's SDK functions on those. hle stays the default.
set(XSPE_MACHINE_MODES hle mle lle)
# the main CPU's model, which a window's title names after the machine (cmake/switch.cmake): the Cortex-A57, whichever model of it the mode loads
set(XSPE_MACHINE_CPU a57)
# the network state's sockets (src/lib/net.lisp): bsd's descriptors of all sessions, 256
set(XSPE_MACHINE_NET_SOCKETS 256)
# the render-target cache capacity (src/core/gfx/state.lisp, src/core/gfx/rtcache.lisp): 2048
set(XSPE_MACHINE_RT_TARGETS 2048)
# presenter texture view/SRV, sampler, RT-snapshot, and compute storage-window capacities
set(XSPE_MACHINE_PRESENT_VIEWS 1024)
set(XSPE_MACHINE_PRESENT_SAMPLERS 256)
set(XSPE_MACHINE_PRESENT_SNAPS 64)
set(XSPE_MACHINE_GFX_WINS 128)
# mle and hle: the kernel's threads and their synchronization, on the thread
# machinery (src/os/horizon/kernel, with the SVC table only), IPC, the
# services and the file system: the binary boots the program on them
# (main.lisp)
# hle: the nn hooks (src/os/horizon/nn, which loads the NVN hooks of
# XSPE_NN_HOOK_AREAS, src/sys/nx/nvn, before its dispatch)
set(XSPE_MACHINE_AREAS os/horizon/kernel os/horizon/nn)
set(XSPE_MACHINE_SERVICE_AREAS os/horizon/kernel)
set(XSPE_MACHINE_HLE_AREAS os/horizon/nn)
set(XSPE_NN_HOOK_AREAS sys/nx/nvn)
# the kernel's threads on host threads, unless a run is --deterministic (src/core/sched)
set(XSPE_THREADS_HOST ON)
# lle: the hardware (the devices switch): the devices of src/dev the T210 has,
# its bus and board (sys/nx/soc), the GPU's channels (sys/nx/gpuchan); the BPMP, an ARM7TDMI (src/isa/a32 as a
# guest, the model arm7tdmi), every access of it through the T210's bus (the
# a32-bus switch, sys/nx/bpmp); the APE's audio DSP, a Cortex-A9 (the model
# a9sys, sys/nx/adsp), on the APE's bus. The T210's boot ROM is not run: a payload
# starts in IRAM as its RCM leaves one (the boot-direct switch,
# sys/nx/soc/boot.lisp)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/irq/gic dev/bus/i2c dev/bus/spi dev/io/serial dev/net/bt dev/input/joycon dev/io/gpio dev/video/fb dev/storage/blk dev/storage/sdcard dev/storage/sdhci dev/audio/hda dev/soc/tegra sys/nx/soc sys/nx/gpuchan)
if(XSPE_MODE STREQUAL "lle")
    # the a57 recompiler is declared (src/rec/a64.lisp), but interpreted stays the default until the menus are measured (#6087)
    set(XSPE_MACHINE_REC_ON_REQUEST_x86 "the menus of a Switch in lle have not been measured with it yet (#6087)")
    set(XSPE_MACHINE_REC_ON_REQUEST_a64 "the menus of a Switch in lle have not been measured with it yet (#6087)")
    # the panel's picture, the display controller's windows put together: by the graphics chip where the host has a
    # compute rasterizer (sys/nx/bpmp/show.lisp)
    list(APPEND XSPE_GUESTS tegradc)
    set(XSPE_MACHINE_PIXELS tegradc:dcp)
    set(XSPE_A32_BUS ON)
    set(XSPE_A32_PAGES ON)
    set(XSPE_BOOT_DIRECT ON)
    # no Horizon program is loaded, for the console's own software runs: of src/os/horizon the package and the
    # parameters alone (the wide space's size, +aspace-bits+)
    set(XSPE_HORIZON_PARAMS_ONLY ON)
    # the ADSP's model first: the code shared by the models outside an instruction (CP15, the exception entry,
    # src/isa/arm/a32/README.md) is the first's, and only the a9sys has CP15; the BPMP steps as ARM-STEP-OF arm7tdmi.
    # A build directory that cached the list before the ADSP (arm7tdmi alone) takes the new one
    if(DEFINED CACHE{XSPE_A32_MODELS} AND "$CACHE{XSPE_A32_MODELS}" STREQUAL "arm7tdmi")
        message(STATUS "XSPE_A32_MODELS: arm7tdmi -> a9sys;arm7tdmi (the APE's ADSP)")
        unset(XSPE_A32_MODELS CACHE)
    endif()
    if(NOT DEFINED CACHE{XSPE_A32_MODELS})
        set(XSPE_A32_MODELS a9sys arm7tdmi CACHE STRING "AArch32 CPU models: src/isa/arm/a32/model/<model>.lisp, a list (cmake/models.cmake)")
    endif()
    xspe_isa_old_model(a32 XSPE_A32_MODEL)
    if(NOT XSPE_A32_MODELS STREQUAL "a9sys;arm7tdmi")
        string(REPLACE ";" " " xspe_nx_models "${XSPE_A32_MODELS}")
        message(FATAL_ERROR "XSPE_A32_MODELS=${xspe_nx_models}: the Switch's lle needs a9sys (the ADSP) first and "
            "arm7tdmi (the BPMP) after it (-DXSPE_A32_MODELS=\"a9sys;arm7tdmi\")")
    endif()
    list(APPEND XSPE_MACHINE_DEVICE_AREAS sys/nx/ccplex sys/nx/adsp sys/nx/bpmp)
    # the ADSP's code recompiled too, by a second recompiler beside the A57's (src/rec/files.cmake, nxadsp.lisp)
    set(XSPE_MACHINE_REC_SECOND a32 nxadsp)
    # the CCPLEX's four Cortex-A57s privileged, EL0 to EL3 (src/isa/arm/a64, the model a57; mle and hle: el0)
    if(NOT DEFINED CACHE{XSPE_A64_MODEL})
        set(XSPE_A64_MODEL a57 CACHE STRING "AArch64 CPU model: src/isa/arm/a64/model/<model>.lisp (el0, a78c, a57)")
    endif()
else()
    # 32-bit Horizon programs (NPDM is64 = 0) run AArch32 EL0 on the Cortex-A57 in the low 32 bits of the wide space
    set(XSPE_A32_WIDE ON)
    # and recompiled beside the A64, which it takes the region from where the program is 32-bit (a32rec.lisp)
    set(XSPE_MACHINE_REC_SECOND a32 ${CMAKE_CURRENT_LIST_DIR}/a32rec.lisp)
    # the least address space a program's regions fit in, in bits (cmake/guestspace.cmake; params.lisp holds it to the
    # regions). An lle build has none: its wide space is the board's physical memory
    set(XSPE_MACHINE_SPACE_LEAST 37)
    # generalized :stack subspace RAM declaration (docs/relaxations.md, src/rec/stack.lisp): Horizon's 2 GiB stack
    # region (+stack-region-base+ + +stack-region-size+); enabled in HLE by XSPE_DIRECT_STACK, cleared in MLE
    set(XSPE_MACHINE_STACK_RAM 0x1300000000+0x80000000)
endif()
# the binary only: the entry
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
if(XSPE_MODE STREQUAL "lle")
    list(PREPEND XSPE_MACHINE_MAIN ${PROJECT_SOURCE_DIR}/src/dev/soc/tegra/dcrows.lisp ${CMAKE_CURRENT_LIST_DIR}/bpmp/show.lisp)
endif()
# the calling convention its programs are compiled to (src/core/abi.lisp: the HLE's arguments, the stack's facts)
set(XSPE_MACHINE_ABI aapcs64)
