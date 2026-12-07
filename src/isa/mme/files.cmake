# SPDX-License-Identifier: GPL-3.0-or-later
# The Maxwell 3D engine's macro unit (src/isa/mme/README.md): its state, its
# instructions and the step with its delay slots. The 3D engine of the GPU
# model gm20b (src/isa/sm53/m3d.lisp, macro-mme.lisp) uploads the code,
# calls the macros and takes their method sends.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/insn.lisp
    ${CMAKE_CURRENT_LIST_DIR}/exec.lisp)
