# SPDX-License-Identifier: GPL-3.0-or-later
# Toshiba MeP (src/isa/mep/README.md, package ISA.MEP):
# 16/32-bit little-endian guest and host roles (exec, asm, enc, cost).

file(GLOB xspe_mep_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_mep_models REPLACE "\\.lisp$" "")
set(XSPE_MEP_MODEL mepc4 CACHE STRING "Toshiba MeP model: src/isa/mep/model/<model>.lisp")
set_property(CACHE XSPE_MEP_MODEL PROPERTY STRINGS ${xspe_mep_models})
if(NOT XSPE_MEP_MODEL IN_LIST xspe_mep_models)
    message(FATAL_ERROR "XSPE_MEP_MODEL=${XSPE_MEP_MODEL}: no such model (${xspe_mep_models})")
endif()

function(xspe_mep_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var}
        ${d}/package.lisp
        ${d}/model/${model}.lisp
        ${d}/state.lisp
        ${d}/defmep.lisp
        ${d}/alu.lisp
        ${d}/mem.lisp
        ${d}/flow.lisp
        ${d}/ctrl.lisp
        ${d}/exec.lisp
        ${d}/asm.lisp
        ${d}/enc.lisp
        ${d}/cost.lisp
        PARENT_SCOPE)
endfunction()

xspe_mep_files(xspe_mep_model_files ${XSPE_MEP_MODEL})
list(APPEND XSPE_LISP ${xspe_mep_model_files})
