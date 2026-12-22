# SPDX-License-Identifier: GPL-3.0-or-later
# The DXIL shader ISA (src/isa/dxil): pair name is "dxil"
# (src/isel/dxil.lisp; to and from SPIR-V through grv: src/isel/grvop.lisp, grvdxil.lisp, grvspv.lisp).
set(XSPE_PAIR_NAME_dxil dxil)
set(XSPE_ISEL_FAMILY_dxil gpu)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/ops.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/int.lisp
    ${CMAKE_CURRENT_LIST_DIR}/flt.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cost.lisp
    ${CMAKE_CURRENT_LIST_DIR}/emit.lisp
    ${CMAKE_CURRENT_LIST_DIR}/decode.lisp)
