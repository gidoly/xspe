# SPDX-License-Identifier: GPL-3.0-or-later
# STMicroelectronics STM8 (src/isa/stm8/README.md, package ISA.STM8):
# 8-bit CISC MCU with 24-bit addressing (exec, asm).
file(GLOB xspe_stm8_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_stm8_models REPLACE "\\.lisp$" "")
set(XSPE_STM8_MODEL stm8 CACHE STRING "STM8 configuration: src/isa/stm8/model/<model>.lisp")
set_property(CACHE XSPE_STM8_MODEL PROPERTY STRINGS ${xspe_stm8_models})
if(NOT XSPE_STM8_MODEL IN_LIST xspe_stm8_models)
    message(FATAL_ERROR "XSPE_STM8_MODEL=${XSPE_STM8_MODEL}: no such model (${xspe_stm8_models})")
endif()
function(xspe_stm8_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var}
        ${d}/package.lisp
        ${d}/model/${model}.lisp
        ${d}/state.lisp
        ${d}/alu.lisp
        ${d}/exec.lisp
        ${d}/asm.lisp
        PARENT_SCOPE)
endfunction()
xspe_stm8_files(xspe_stm8_model_files ${XSPE_STM8_MODEL})
list(APPEND XSPE_LISP ${xspe_stm8_model_files})
