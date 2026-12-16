# SPDX-License-Identifier: GPL-3.0-or-later
# FTDI FT32 (src/isa/ft32/README.md, package ISA.FT32):
# 32-bit fixed-width little-endian guest and host roles (exec, asm, enc, cost).

file(GLOB xspe_ft32_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_ft32_models REPLACE "\\.lisp$" "")
set(XSPE_FT32_MODEL ft32a CACHE STRING "FTDI FT32 model: src/isa/ft32/model/<model>.lisp")
set_property(CACHE XSPE_FT32_MODEL PROPERTY STRINGS ${xspe_ft32_models})
if(NOT XSPE_FT32_MODEL IN_LIST xspe_ft32_models)
    message(FATAL_ERROR "XSPE_FT32_MODEL=${XSPE_FT32_MODEL}: no such model (${xspe_ft32_models})")
endif()

function(xspe_ft32_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var}
        ${d}/package.lisp
        ${d}/model/${model}.lisp
        ${d}/state.lisp
        ${d}/defft32.lisp
        ${d}/alu.lisp
        ${d}/mem.lisp
        ${d}/flow.lisp
        ${d}/exec.lisp
        ${d}/asm.lisp
        ${d}/enc.lisp
        ${d}/cost.lisp
        PARENT_SCOPE)
endfunction()

xspe_ft32_files(xspe_ft32_model_files ${XSPE_FT32_MODEL})
list(APPEND XSPE_LISP ${xspe_ft32_model_files})
