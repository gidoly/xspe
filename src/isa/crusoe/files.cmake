# SPDX-License-Identifier: GPL-3.0-or-later
# Transmeta Crusoe VLIW microcode ISA (src/isa/crusoe, package ISA.CRUSOE):
# 32-bit little-endian VLIW (TM5400/TM5800/TM5900), 64-bit & 128-bit
# molecules, 64 working+shadow GPRs, 4x64 Special Registers, gated store
# buffer (#b/#nb), hardware-verified and UNVERIFIED CMS-derived operations.
file(GLOB xspe_crusoe_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_crusoe_models REPLACE "\\.lisp$" "")

set(XSPE_CRUSOE_MODEL tm5900 CACHE STRING "Crusoe model: src/isa/crusoe/model/<model>.lisp")
set_property(CACHE XSPE_CRUSOE_MODEL PROPERTY STRINGS ${xspe_crusoe_models})
if(NOT XSPE_CRUSOE_MODEL IN_LIST xspe_crusoe_models)
    message(FATAL_ERROR "XSPE_CRUSOE_MODEL=${XSPE_CRUSOE_MODEL}: no such model (${xspe_crusoe_models})")
endif()

function(xspe_crusoe_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var}
        ${d}/package.lisp
        ${d}/model.lisp
        ${d}/model/${model}.lisp
        ${d}/state.lisp
        ${d}/defcrusoe.lisp
        ${d}/alu.lisp
        ${d}/mem.lisp
        ${d}/bru.lisp
        ${d}/exec.lisp
        ${d}/enc.lisp
        ${d}/asm.lisp
        PARENT_SCOPE)
endfunction()

xspe_crusoe_files(xspe_crusoe_model_files ${XSPE_CRUSOE_MODEL})
list(APPEND XSPE_LISP ${xspe_crusoe_model_files})
