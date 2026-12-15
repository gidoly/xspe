# SPDX-License-Identifier: GPL-3.0-or-later
# Vitesse IQ2000/IQ10 (src/isa/iq2000/README.md, package ISA.IQ2000):
# 32-bit big-endian RISC guest and host roles (exec, asm, enc, cost).

file(GLOB xspe_iq2000_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_iq2000_models REPLACE "\\.lisp$" "")
set(XSPE_IQ2000_MODEL iq2000 CACHE STRING "IQ2000 model: src/isa/iq2000/model/<model>.lisp")
set_property(CACHE XSPE_IQ2000_MODEL PROPERTY STRINGS ${xspe_iq2000_models})
if(NOT XSPE_IQ2000_MODEL IN_LIST xspe_iq2000_models)
    message(FATAL_ERROR "XSPE_IQ2000_MODEL=${XSPE_IQ2000_MODEL}: no such model (${xspe_iq2000_models})")
endif()

function(xspe_iq2000_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var}
        ${d}/package.lisp
        ${d}/model/${model}.lisp
        ${d}/state.lisp
        ${d}/defiq.lisp
        ${d}/alu.lisp
        ${d}/ldst.lisp
        ${d}/flow.lisp
        ${d}/cop.lisp
        ${d}/exec.lisp
        ${d}/asm.lisp
        ${d}/enc.lisp
        ${d}/cost.lisp
        PARENT_SCOPE)
endfunction()

xspe_iq2000_files(xspe_iq2000_model_files ${XSPE_IQ2000_MODEL})
list(APPEND XSPE_LISP ${xspe_iq2000_model_files})
