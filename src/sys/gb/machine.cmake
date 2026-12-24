# SPDX-License-Identifier: GPL-3.0-or-later
# Nintendo Game Boy (src/sys/gb/README.md): the GBSM83 (src/isa/gbsm83) and the hardware around it, the PPU, the APU,
# the timer, the buttons, the serial port, the cartridge's controllers (files.cmake). Every bus access of the GBSM83 is
# one M-cycle, where the machine moves its devices (bus.lisp, mem.lisp).
#
# The machine has no firmware the games call: its boot ROM only starts them, and the machine starts where it would
# leave them (or runs one, --boot-rom). hle, mle and lle are therefore the same machine: the three modes are listed
# with no area to add or leave out in any of them.
#
# The GBSM83 runs in its interpreter (the interp switch: no GBSM83 -> x86-64 recompiler yet).
# the machine's short name, its maker and its kind, for the front ends (docs/machines.md, "The names")
set(XSPE_MACHINE_NAME "Game Boy")
set(XSPE_MACHINE_MAKER "Nintendo")
set(XSPE_MACHINE_KIND handheld)
set(XSPE_GUESTS gbsm83 gbppu)
set(XSPE_MACHINE_MODES hle mle lle)
set(XSPE_MACHINE_CPU gbsm83)
set(XSPE_MACHINE_PIXELS gbppu:lcd)
# the four sound channels, the GBA's too (src/dev/audio/psg)
set(XSPE_MACHINE_BASE dev/audio/psg)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
# its programs follow no calling convention (hand-written assembly): src/core/abi.lisp's none, no facts
set(XSPE_MACHINE_ABI none)
