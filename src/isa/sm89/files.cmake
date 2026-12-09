# SPDX-License-Identifier: GPL-3.0-or-later
# NVIDIA Ada Lovelace (SM89) shaders (src/isa/sm89/README.md):
# 128-bit instruction encodings (verified against [DOCUMENTSASS] sm_89_instructions.txt),
# one warp's state, integer, predicate, uniform and I/O semantics, the guest role
# (exec), the assembler, and the DocumentSASS scheduling cost model (cost/sm89.lisp, cost.lisp).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/defsm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/enc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/int.lisp
    ${CMAKE_CURRENT_LIST_DIR}/fpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pred.lisp
    ${CMAKE_CURRENT_LIST_DIR}/io.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ldst.lisp
    ${CMAKE_CURRENT_LIST_DIR}/flow.lisp
    ${CMAKE_CURRENT_LIST_DIR}/tex.lisp
    ${CMAKE_CURRENT_LIST_DIR}/exec.lisp
    ${CMAKE_CURRENT_LIST_DIR}/asm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/enc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cost/sm89.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cost.lisp
    ${CMAKE_CURRENT_LIST_DIR}/kmd.lisp)
