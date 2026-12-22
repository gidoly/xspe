# SPDX-License-Identifier: GPL-3.0-or-later
# The DXBC SM 5.0/5.1 shader ISA (src/isa/dxbc): pair name is "dxbc"
# (src/isel/dxbc.lisp; to and from SPIR-V through grv: src/isel/grvop.lisp, grvdxbc.lisp, grvspv.lisp).
set(XSPE_PAIR_NAME_dxbc dxbc)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/ops.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/int.lisp
    ${CMAKE_CURRENT_LIST_DIR}/flt.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ctrl.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cost.lisp
    ${CMAKE_CURRENT_LIST_DIR}/emit.lisp
    ${CMAKE_CURRENT_LIST_DIR}/definsn.lisp)
