# SPDX-License-Identifier: GPL-3.0-or-later
# CEVA XpertTeak DSP (src/isa/ceva/README.md, package ISA.CEVA):
# 16-bit/32-bit DSP guest and host roles (exec, asm, enc, cost).

file(GLOB xspe_ceva_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_ceva_models REPLACE "\\.lisp$" "")
set(XSPE_CEVA_MODEL xpertteak CACHE STRING "CEVA model: src/isa/ceva/model/<model>.lisp")
set_property(CACHE XSPE_CEVA_MODEL PROPERTY STRINGS ${xspe_ceva_models})
if(NOT XSPE_CEVA_MODEL IN_LIST xspe_ceva_models)
    message(FATAL_ERROR "XSPE_CEVA_MODEL=${XSPE_CEVA_MODEL}: no such model (${xspe_ceva_models})")
endif()

function(xspe_ceva_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    if(model STREQUAL "cevax")
        set(${var}
            ${d}/cevax/package.lisp
            ${d}/model/${model}.lisp
            ${d}/cevax/state.lisp
            ${d}/cevax/defcevax.lisp
            ${d}/cevax/alu.lisp
            ${d}/cevax/mem.lisp
            ${d}/cevax/flow.lisp
            ${d}/cevax/vec.lisp
            ${d}/cevax/exec.lisp
            ${d}/cevax/asm.lisp
            ${d}/cevax/enc.lisp
            ${d}/cevax/cost.lisp
            PARENT_SCOPE)
    else()
        set(${var}
            ${d}/package.lisp
            ${d}/model/${model}.lisp
            ${d}/state.lisp
            ${d}/defceva.lisp
            ${d}/opcodes.lisp
            ${d}/alu.lisp
            ${d}/mul.lisp
            ${d}/move.lisp
            ${d}/flow.lisp
            ${d}/exec.lisp
            ${d}/asm.lisp
            ${d}/enc.lisp
            ${d}/cost.lisp
            PARENT_SCOPE)
    endif()
endfunction()

xspe_ceva_files(xspe_ceva_model_files ${XSPE_CEVA_MODEL})
list(APPEND XSPE_LISP ${xspe_ceva_model_files})
