# SPDX-License-Identifier: GPL-3.0-or-later
# National Semiconductor CompactRISC CRX (src/isa/crx/README.md, package ISA.CRX):
# 32-bit RISC guest role (exec, asm).
file(GLOB xspe_crx_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_crx_models REPLACE "\\.lisp$" "")
set(XSPE_CRX_MODEL crx CACHE STRING "CRX configuration: src/isa/crx/model/<model>.lisp")
set_property(CACHE XSPE_CRX_MODEL PROPERTY STRINGS ${xspe_crx_models})
if(NOT XSPE_CRX_MODEL IN_LIST xspe_crx_models)
    message(FATAL_ERROR "XSPE_CRX_MODEL=${XSPE_CRX_MODEL}: no such model (${xspe_crx_models})")
endif()
function(xspe_crx_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var}
        ${d}/package.lisp
        ${d}/model/${model}.lisp
        ${d}/state.lisp
        ${d}/defcrx.lisp
        ${d}/alu.lisp
        ${d}/mem.lisp
        ${d}/flow.lisp
        ${d}/exec.lisp
        ${d}/asm.lisp
        PARENT_SCOPE)
endfunction()
xspe_crx_files(xspe_crx_model_files ${XSPE_CRX_MODEL})
list(APPEND XSPE_LISP ${xspe_crx_model_files})
