# SPDX-License-Identifier: GPL-3.0-or-later
# Wii U (src/sys/wiiu/README.md): tri-core IBM Espresso at 1.24 GHz (src/isa/ppc, model espresso,
# paired singles, 8 IBAT/8 DBAT, HID5 and PIR/UPIR; accesses routed through the machine's memory
# map via XSPE_PPC_BUS), MEM1 (32 MiB eDRAM), MEM2 (DDR3), MEM0 (3 MiB SRAM), Latte / Hollywood
# MMIO and IPC mailboxes, Cafe OS RPX/RPL (zlib-compressed sections, RPL imports and relocations)
# and ELF32 loader, Cafe OS HLE (coreinit, gx2, vpad, proc_ui), and TV framebuffer scan-out.
# the machine's short name, its maker and its kind, for the front ends (docs/systems/machines.md, "The names")
set(XSPE_MACHINE_NAME "Nintendo Wii U")
set(XSPE_MACHINE_MAKER "Nintendo")
set(XSPE_MACHINE_KIND home)
set(XSPE_GUESTS ppc r700)
if(NOT DEFINED CACHE{XSPE_PPC_MODEL})
    set(XSPE_PPC_MODEL espresso CACHE STRING "PowerPC CPU model: src/isa/ppc/model/<model>.lisp")
endif()
set(XSPE_MACHINE_MODES hle)
set(XSPE_MACHINE_CPU ${XSPE_PPC_MODEL})
set(XSPE_MACHINE_START ${CMAKE_CURRENT_LIST_DIR}/start.lisp)
set(XSPE_MACHINE_REC ppc)
set(XSPE_PPC_BUS ON)
set(XSPE_MACHINE_OS cafe)
set(XSPE_MACHINE_GPUS vk dx12 mtl sw)
# its two screens, the TV (1280x720) and the GamePad DRC (854x480, touch screen): a window each with
# XSPE_WINDOW_MUX (cmake/switch.cmake)
set(XSPE_MACHINE_SCREENS 2)
# where they are in the machine's picture (present.lisp: 1280 x 1200, the GamePad centred below the TV),
# x,y,w,h a screen: the native layout (docs/window.md, "Layout")
set(XSPE_MACHINE_SCREEN_RECTS "0,0,1280,720;213,720,854,480")
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
# the window of addresses for a host that puts RAM behind the parts the machine uses alone; staging is its top sixteenth
# (src/lib/util.lisp), and the parts are what the bus maps, OWN-MEMORY and OWN-STAGING say (src/core/guestram.lisp)
set(XSPE_MACHINE_MEM_WINDOW 536870912)
set(XSPE_MACHINE_PICTURE_PIXELS 1536000)
set(XSPE_MACHINE_RT_TARGETS 512)
set(XSPE_MACHINE_ABI ppc32-eabi)
