# SPDX-License-Identifier: GPL-3.0-or-later
# The R700 family's shader ISA (TeraScale; the Wii U's GPU), package ISA.R700: the microcode formats and
# their enumerations from AMD's guide (gen/, tools/isagen/r700.lisp), decoders, state, encoders, ALU/fetch/CF executor.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/defr700.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/enc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/decode.lisp
    ${CMAKE_CURRENT_LIST_DIR}/asm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/alu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/fetch.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cf.lisp)
