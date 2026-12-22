# SPDX-License-Identifier: GPL-3.0-or-later
# Apple Metal IR (AIR 2.9) and MTLB metallib container (docs/isa.md, docs/refs.md).
set(XSPE_PAIR_NAME_air air)

set(XSPE_COST_AIR generic CACHE STRING "AIR GPU cost model: generic or apple-m5")
set_property(CACHE XSPE_COST_AIR PROPERTY STRINGS generic apple-m5)
if(NOT EXISTS ${CMAKE_CURRENT_LIST_DIR}/cost/${XSPE_COST_AIR}.lisp)
    message(FATAL_ERROR "XSPE_COST_AIR=${XSPE_COST_AIR}: no src/isa/air/cost/${XSPE_COST_AIR}.lisp")
endif()

list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/schema.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/int.lisp
    ${CMAKE_CURRENT_LIST_DIR}/flt.lisp
    ${CMAKE_CURRENT_LIST_DIR}/intr.lisp
    ${CMAKE_CURRENT_LIST_DIR}/definsn.lisp
    ${CMAKE_CURRENT_LIST_DIR}/emit.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mtlb.lisp
    ${CMAKE_CURRENT_LIST_DIR}/shade.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cost/${XSPE_COST_AIR}.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cost.lisp
    ${CMAKE_CURRENT_LIST_DIR}/costk.lisp)
