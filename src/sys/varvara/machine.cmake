# SPDX-License-Identifier: GPL-3.0-or-later
# Varvara (src/sys/varvara/README.md): the Uxn CPU (src/isa/uxn) and its devices, System,
# Console, Screen, Controller, Mouse, File and Datetime ([VARVARA]). A ROM loads at #0100
# and its vectors run: the reset vector, then the console's, the screen's 60 times a second,
# the controller's and the mouse's. The machine has no firmware: the ROM is the program, so
# lle is the one mode. The interpreter runs Uxn (no recompiler).
# the machine's short name, its maker and its kind, for the front ends (docs/machines.md, "The names")
set(XSPE_MACHINE_NAME "Varvara")
set(XSPE_MACHINE_MAKER "Hundred Rabbits")
set(XSPE_MACHINE_KIND computer)
set(XSPE_GUESTS uxn uxnscreen)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
