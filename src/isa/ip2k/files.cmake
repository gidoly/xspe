# SPDX-License-Identifier: GPL-3.0-or-later
# Ubicom IP2K (src/isa/ip2k/README.md, package ISA.IP2K):
# 16-bit instruction guest and host roles (exec, asm, enc, cost).

file(GLOB xspe_ip2k_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_ip2k_models REPLACE "\\.lisp$" "")
set(XSPE_IP2K_MODEL ip2022 CACHE STRING "IP2K model: src/isa/ip2k/model/<model>.lisp")
set_property(CACHE XSPE_IP2K_MODEL PROPERTY STRINGS ${xspe_ip2k_models})
if(NOT XSPE_IP2K_MODEL IN_LIST xspe_ip2k_models)
    message(FATAL_ERROR "XSPE_IP2K_MODEL=${XSPE_IP2K_MODEL}: no such model (${xspe_ip2k_models})")
endif()

function(xspe_ip2k_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var}
        ${d}/package.lisp
        ${d}/model/${model}.lisp
        ${d}/state.lisp
        ${d}/defip2k.lisp
        ${d}/alu.lisp
        ${d}/bit.lisp
        ${d}/flow.lisp
        ${d}/exec.lisp
        ${d}/asm.lisp
        ${d}/enc.lisp
        ${d}/cost.lisp
        PARENT_SCOPE)
endfunction()

xspe_ip2k_files(xspe_ip2k_model_files ${XSPE_IP2K_MODEL})
list(APPEND XSPE_LISP ${xspe_ip2k_model_files})
