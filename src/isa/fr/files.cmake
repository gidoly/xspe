# SPDX-License-Identifier: GPL-3.0-or-later
# Fujitsu FR / F2MC (src/isa/fr/README.md, package ISA.FR):
# 32-bit big-endian RISC guest ISA (16-bit primary words, optional 16/32-bit immediates).

file(GLOB xspe_fr_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_fr_models REPLACE "\\.lisp$" "")
set(XSPE_FR_MODEL fr60 CACHE STRING "Fujitsu FR model: src/isa/fr/model/<model>.lisp")
set_property(CACHE XSPE_FR_MODEL PROPERTY STRINGS ${xspe_fr_models})
if(NOT XSPE_FR_MODEL IN_LIST xspe_fr_models)
    message(FATAL_ERROR "XSPE_FR_MODEL=${XSPE_FR_MODEL}: no such model (${xspe_fr_models})")
endif()

function(xspe_fr_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var}
        ${d}/package.lisp
        ${d}/model/${model}.lisp
        ${d}/state.lisp
        ${d}/alu.lisp
        ${d}/mem.lisp
        ${d}/flow.lisp
        ${d}/exec.lisp
        ${d}/asm.lisp
        ${d}/enc.lisp
        ${d}/cost.lisp
        PARENT_SCOPE)
endfunction()

xspe_fr_files(xspe_fr_model_files ${XSPE_FR_MODEL})
list(APPEND XSPE_LISP ${xspe_fr_model_files})
