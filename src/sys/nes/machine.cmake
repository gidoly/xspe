# SPDX-License-Identifier: GPL-3.0-or-later
# The NES (src/sys/nes/README.md): the 2A03's core is src/isa/m6502's rp2a03 on the machine's bus, every cycle a
# call (XSPE_M6502_BUS, as the Atari 2600's 6507), run by its interpreter. It has no firmware the games call, so
# hle, mle and lle are the same machine.
# the machine's short name, its maker and its kind, for the front ends (docs/machines.md, "The names")
set(XSPE_MACHINE_NAME "Nintendo Entertainment System")
set(XSPE_MACHINE_MAKER "Nintendo")
set(XSPE_MACHINE_KIND home)
set(XSPE_GUESTS m6502 ppu2c02)
# the picture's pixels on a graphics chip
set(XSPE_MACHINE_PIXELS ppu2c02:picture)
xspe_machine_models(m6502 rp2a03 REQUIRE rp2a03)
set(XSPE_MACHINE_MODES hle mle lle)
set(XSPE_M6502_BUS ON)
# the main CPU's model, which a window's title names after the machine (cmake/switch.cmake)
set(XSPE_MACHINE_CPU rp2a03)
# its pictures through the presenter alone (src/lib/picture.lisp): Vulkan, or the software rasterizer's screen
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
# its programs follow no calling convention (hand-written assembly): src/core/abi.lisp's none, no facts
set(XSPE_MACHINE_ABI none)
