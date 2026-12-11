# SPDX-License-Identifier: GPL-3.0-or-later
# NVIDIA Ampere (SM86) shaders (docs/a64-from-sail.md, src/isa/sm86/README.md):
# the encodings from ScarletNX's Sail and decode file (gen/, tools/sailscaf),
# one warp's state, the integer, predicate, uniform and I/O semantics, the
# guest role (exec) and the assembler. gen/stubs.lisp (not loaded) is the
# scaffold of the others.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/defsm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/enc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/int.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pred.lisp
    ${CMAKE_CURRENT_LIST_DIR}/io.lisp
    ${CMAKE_CURRENT_LIST_DIR}/fpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/fp64.lisp
    ${CMAKE_CURRENT_LIST_DIR}/fp16.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ldst.lisp
    ${CMAKE_CURRENT_LIST_DIR}/tex.lisp
    ${CMAKE_CURRENT_LIST_DIR}/flow.lisp
    ${CMAKE_CURRENT_LIST_DIR}/warp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/tensor.lisp
    ${CMAKE_CURRENT_LIST_DIR}/exec.lisp
    ${CMAKE_CURRENT_LIST_DIR}/asm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/host.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cost/sm86.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cost.lisp)
