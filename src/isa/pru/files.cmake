# SPDX-License-Identifier: GPL-3.0-or-later
# TI PRU (src/isa/pru/README.md, package ISA.PRU):
# 32-bit fixed-width little-endian guest and host roles (exec, asm, enc, cost).

file(GLOB xspe_pru_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_pru_models REPLACE "\\.lisp$" "")
set(XSPE_PRU_MODEL pruv3 CACHE STRING "TI PRU model: src/isa/pru/model/<model>.lisp")
set_property(CACHE XSPE_PRU_MODEL PROPERTY STRINGS ${xspe_pru_models})
if(NOT XSPE_PRU_MODEL IN_LIST xspe_pru_models)
    message(FATAL_ERROR "XSPE_PRU_MODEL=${XSPE_PRU_MODEL}: no such model (${xspe_pru_models})")
endif()

function(xspe_pru_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var}
        ${d}/package.lisp
        ${d}/model/${model}.lisp
        ${d}/state.lisp
        ${d}/defpru.lisp
        ${d}/alu.lisp
        ${d}/mem.lisp
        ${d}/flow.lisp
        ${d}/exec.lisp
        ${d}/asm.lisp
        ${d}/enc.lisp
        ${d}/cost.lisp
        PARENT_SCOPE)
endfunction()

xspe_pru_files(xspe_pru_model_files ${XSPE_PRU_MODEL})
list(APPEND XSPE_LISP ${xspe_pru_model_files})
