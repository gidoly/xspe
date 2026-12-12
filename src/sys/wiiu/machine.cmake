# SPDX-License-Identifier: GPL-3.0-or-later
# Wii U (src/sys/wiiu/README.md): tri-core IBM Espresso at 1.24 GHz (src/isa/ppc, model espresso,
# paired singles, 8 IBAT/8 DBAT, HID5 and PIR/UPIR; accesses routed through the machine's memory
# map via XSPE_PPC_BUS), MEM1 (32 MiB eDRAM), MEM2 (DDR3), MEM0 (3 MiB SRAM), Latte / Hollywood
# MMIO and IPC mailboxes, Cafe OS RPX/RPL (zlib-compressed sections, RPL imports and relocations)
# and ELF32 loader, Cafe OS HLE (coreinit, gx2, vpad, proc_ui), and TV framebuffer scan-out.
# the machine's short name, its maker and its kind, for the front ends (docs/machines.md, "The names")
set(XSPE_MACHINE_NAME "Nintendo Wii U")
set(XSPE_MACHINE_MAKER "Nintendo")
set(XSPE_MACHINE_KIND home)
set(XSPE_GUESTS ppc)
if(NOT DEFINED CACHE{XSPE_PPC_MODEL})
    set(XSPE_PPC_MODEL espresso CACHE STRING "PowerPC CPU model: src/isa/ppc/model/<model>.lisp")
endif()
set(XSPE_MACHINE_MODES hle)
set(XSPE_MACHINE_CPU ${XSPE_PPC_MODEL})
set(XSPE_PPC_BUS ON)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI ppc32-eabi)
