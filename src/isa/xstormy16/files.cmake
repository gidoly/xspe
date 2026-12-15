# SPDX-License-Identifier: GPL-3.0-or-later
# Xstormy16 (src/isa/xstormy16/README.md, package ISA.XSTORMY16): Sanyo Xstormy16
# 16-bit RISC guest role (exec, asm).
file(GLOB xspe_xstormy16_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_xstormy16_models REPLACE "\\.lisp$" "")
set(XSPE_XSTORMY16_MODEL xstormy16 CACHE STRING "Xstormy16 configuration: src/isa/xstormy16/model/<model>.lisp")
set_property(CACHE XSPE_XSTORMY16_MODEL PROPERTY STRINGS ${xspe_xstormy16_models})
if(NOT XSPE_XSTORMY16_MODEL IN_LIST xspe_xstormy16_models)
    message(FATAL_ERROR "XSPE_XSTORMY16_MODEL=${XSPE_XSTORMY16_MODEL}: no such model (${xspe_xstormy16_models})")
endif()
function(xspe_xstormy16_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var} ${d}/package.lisp ${d}/model/${model}.lisp ${d}/state.lisp ${d}/defst.lisp
        ${d}/alu.lisp ${d}/ldst.lisp ${d}/flow.lisp ${d}/exec.lisp ${d}/asm.lisp PARENT_SCOPE)
endfunction()
xspe_xstormy16_files(xspe_xstormy16_model_files ${XSPE_XSTORMY16_MODEL})
list(APPEND XSPE_LISP ${xspe_xstormy16_model_files})
