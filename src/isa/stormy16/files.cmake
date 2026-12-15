# SPDX-License-Identifier: GPL-3.0-or-later
# Stormy16 (src/isa/stormy16/README.md, package ISA.STORMY16): Sanyo Xstormy16
# 16-bit RISC guest role (exec, asm).
file(GLOB xspe_stormy16_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_stormy16_models REPLACE "\\.lisp$" "")
set(XSPE_STORMY16_MODEL xstormy16 CACHE STRING "Stormy16 configuration: src/isa/stormy16/model/<model>.lisp")
set_property(CACHE XSPE_STORMY16_MODEL PROPERTY STRINGS ${xspe_stormy16_models})
if(NOT XSPE_STORMY16_MODEL IN_LIST xspe_stormy16_models)
    message(FATAL_ERROR "XSPE_STORMY16_MODEL=${XSPE_STORMY16_MODEL}: no such model (${xspe_stormy16_models})")
endif()
function(xspe_stormy16_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var} ${d}/package.lisp ${d}/model/${model}.lisp ${d}/state.lisp ${d}/defst.lisp
        ${d}/alu.lisp ${d}/ldst.lisp ${d}/flow.lisp ${d}/exec.lisp ${d}/asm.lisp PARENT_SCOPE)
endfunction()
xspe_stormy16_files(xspe_stormy16_model_files ${XSPE_STORMY16_MODEL})
list(APPEND XSPE_LISP ${xspe_stormy16_model_files})
