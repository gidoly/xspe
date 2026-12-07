# SPDX-License-Identifier: GPL-3.0-or-later
# The Nintendo Switch (README.md): its CPU runs A64 (src/isa/a64 as a guest,
# interpreted: no A64 -> x86-64 pair yet), its GPU's shaders are SM53
# (src/isa/sm53), its GPU's channels read GPFIFO entries and pushbuffers and
# run the engines' methods (src/isa/maxwell), and the 3D engine's macro unit
# runs macros (src/isa/mme, before maxwell, which uses it). Horizon's shared
# area (src/sys/horizon: the loader, later the kernel and the services) comes
# first, XSPE_MACHINE_BASE, with its parameters (src/sys/horizon/params.lisp, XSPE_HORIZON_PARAMS).
set(XSPE_GUESTS a64 sm53 mme maxwell)
set(XSPE_MACHINE_INTERP ON)
set(XSPE_MACHINE_BASE sys/horizon)
# the build fixes the machine's layout, and the list of the devices that can
# hotplug with the bound of each: *hotplug* in the Horizon parameters
# (src/sys/horizon/params.lisp), now the controllers on the Npads (No1 to No8
# and Handheld), later USB. The kernel's event table is sized from the
# devices there too. Nothing else hotplugs.
# the modes (cmake/switch.cmake): lle runs the console's own software on the
# modelled T210 (Hekate, Atmosphère, then Horizon's kernel); mle runs a
# program on Horizon's kernel and SwIPC services as xspe answers them; hle adds
# the nn hooks of a game's SDK functions on those. hle stays the default.
set(XSPE_MACHINE_MODES hle mle lle)
# the main CPU's model, which a window's title names after the machine (cmake/switch.cmake): the Cortex-A57, whichever model of it the mode loads
set(XSPE_MACHINE_CPU a57)
# mle and hle: the kernel's threads and their synchronization, on the thread
# machinery (src/sys/horizon/kernel, with the SVC table only), IPC, the
# services and the file system: the binary boots the program on them
# (main.lisp)
# hle: the nn hooks (src/sys/horizon/nn) and NVN hooks (src/sys/nx/nvn) on them
set(XSPE_MACHINE_AREAS sys/horizon/kernel sys/horizon/nn sys/nx/nvn)
set(XSPE_MACHINE_SERVICE_AREAS sys/horizon/kernel)
set(XSPE_MACHINE_HLE_AREAS sys/horizon/nn sys/nx/nvn)
# the kernel's threads on host threads, unless a run is --deterministic (src/sched)
set(XSPE_THREADS_HOST ON)
# lle: the hardware (the devices switch): the devices of src/dev the T210 has,
# its bus and board (sys/nx/soc); the BPMP, an ARM7TDMI (src/isa/a32 as a
# guest, the model arm7tdmi), every access of it through the T210's bus (the
# a32-bus switch, sys/nx/bpmp). The T210's boot ROM is not run: a payload
# starts in IRAM as its RCM leaves one (the boot-direct switch,
# sys/nx/soc/boot.lisp)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/gic dev/i2c dev/gpio dev/fb dev/sdcard dev/sdhci dev/tegra sys/nx/soc)
if(XSPE_MODE STREQUAL "lle")
    list(APPEND XSPE_GUESTS a32)
    set(XSPE_A32_BUS ON)
    set(XSPE_BOOT_DIRECT ON)
    if(NOT DEFINED CACHE{XSPE_A32_MODELS})
        set(XSPE_A32_MODELS arm7tdmi CACHE STRING "AArch32 CPU models: src/isa/a32/model/<model>.lisp, a list (cmake/models.cmake)")
    endif()
    xspe_isa_old_model(a32 XSPE_A32_MODEL)
    list(APPEND XSPE_MACHINE_DEVICE_AREAS sys/nx/ccplex sys/nx/bpmp)
    # the CCPLEX's four Cortex-A57s privileged, EL0 to EL3 (src/isa/a64, the model a57; mle and hle: el0)
    if(NOT DEFINED CACHE{XSPE_A64_MODEL})
        set(XSPE_A64_MODEL a57 CACHE STRING "AArch64 CPU model: src/isa/a64/model/<model>.lisp (el0, a78c, a57)")
    endif()
endif()
# the binary only: the entry
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
