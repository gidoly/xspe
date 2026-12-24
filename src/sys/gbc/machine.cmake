# SPDX-License-Identifier: GPL-3.0-or-later
# Nintendo Game Boy Color (src/sys/gbc/README.md): the Game Boy's machine (src/sys/gb, loaded first,
# XSPE_MACHINE_BASE) with the Color's model (model.lisp, XSPE_GB_MODEL) and its own hardware here (files.cmake):
# the speed switch, VRAM's and work RAM's banks, the palettes, HDMA and the line with its attributes. The GBSM83 runs
# in its interpreter; the binary's entry is the Game Boy's, which reads the model.
# the machine's short name, its maker and its kind, for the front ends (docs/machines.md, "The names")
set(XSPE_MACHINE_NAME "Game Boy Color")
set(XSPE_MACHINE_MAKER "Nintendo")
set(XSPE_MACHINE_KIND handheld)
set(XSPE_GUESTS gbsm83 gbppu)
set(XSPE_MACHINE_MODES hle mle lle)
set(XSPE_MACHINE_CPU gbsm83)
set(XSPE_MACHINE_PIXELS gbppu:lcd)
set(XSPE_MACHINE_BASE dev/audio/psg sys/gb)
set(XSPE_GB_MODEL ${CMAKE_CURRENT_LIST_DIR}/model.lisp)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/../gb/show.lisp ${CMAKE_CURRENT_LIST_DIR}/../gb/main.lisp)
# its programs follow no calling convention (hand-written assembly): src/core/abi.lisp's none, no facts
set(XSPE_MACHINE_ABI none)
