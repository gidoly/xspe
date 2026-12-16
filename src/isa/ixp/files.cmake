# SPDX-License-Identifier: GPL-3.0-or-later
# Intel IXP2400 / IXP2800 Microengine v2 (src/isa/ixp/README.md, package ISA.IXP):
# 40-bit big-endian network processor architectural state and semantics (:no-public-encoding).

file(GLOB xspe_ixp_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_ixp_models REPLACE "\\.lisp$" "")
set(XSPE_IXP_MODEL ixp2800 CACHE STRING "Intel IXP model: src/isa/ixp/model/<model>.lisp")
set_property(CACHE XSPE_IXP_MODEL PROPERTY STRINGS ${xspe_ixp_models})
if(NOT XSPE_IXP_MODEL IN_LIST xspe_ixp_models)
    message(FATAL_ERROR "XSPE_IXP_MODEL=${XSPE_IXP_MODEL}: no such model (${xspe_ixp_models})")
endif()

function(xspe_ixp_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var}
        ${d}/package.lisp
        ${d}/model/${model}.lisp
        ${d}/state.lisp
        ${d}/sem.lisp
        PARENT_SCOPE)
endfunction()

xspe_ixp_files(xspe_ixp_model_files ${XSPE_IXP_MODEL})
set(XSPE_IXP ${xspe_ixp_model_files})
list(APPEND XSPE_LISP ${XSPE_IXP})
