# SPDX-License-Identifier: GPL-3.0-or-later
# Apple II / II+ home computer (src/sys/apple2/README.md): MOS 6502 at
# 1.023 MHz (src/isa/m6502, model mos6502, cycle-by-cycle bus via
# XSPE_M6502_BUS), 48 KiB Main RAM + 16 KiB Language Card RAM/ROM, C000h-C0FFh
# soft-switches, 280x192 Text / Lo-Res / Hi-Res / Mixed video renderer,
# 1-bit C030h speaker 48 kHz audio, keyboard/button I/O, and binary loader.
set(XSPE_MACHINE_NAME "Apple II")
set(XSPE_MACHINE_MAKER "Apple")
set(XSPE_MACHINE_KIND computer)
set(XSPE_GUESTS m6502 apple2video)
set(XSPE_MACHINE_PIXELS apple2video:screen)
xspe_machine_models(m6502 mos6502 REQUIRE mos6502)
set(XSPE_M6502_BUS ON)
set(XSPE_MACHINE_MODES hle)
set(XSPE_MACHINE_CPU mos6502)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
