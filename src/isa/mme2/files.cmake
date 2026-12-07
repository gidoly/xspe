# SPDX-License-Identifier: GPL-3.0-or-later
# The macro unit of the Turing to Ada 3D engine (src/isa/mme2/README.md): the Switch 2's (GA10F). Its encoding is
# generated from Mesa's description (gen/enc.lisp, tools/mme2gen); its state, its instruction and its step. The 3D
# engine of the ga10f GPU model (src/isa/sm53/macro-mme2.lisp) uploads the code, calls the macros and takes their
# method sends.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/defmme2.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/enc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/insn.lisp
    ${CMAKE_CURRENT_LIST_DIR}/exec.lisp)
