# SPDX-License-Identifier: GPL-3.0-or-later
# Vivante GCxxx unified shader ISA (src/isa/vivante/README.md, package ISA.VIVANTE).
file(GLOB xspe_vivante_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_vivante_models REPLACE "\\.lisp$" "")
set(XSPE_VIVANTE_MODEL gc2000 CACHE STRING "Vivante configuration: src/isa/vivante/model/<model>.lisp")
set_property(CACHE XSPE_VIVANTE_MODEL PROPERTY STRINGS ${xspe_vivante_models})
if(NOT XSPE_VIVANTE_MODEL IN_LIST xspe_vivante_models)
    message(FATAL_ERROR "XSPE_VIVANTE_MODEL=${XSPE_VIVANTE_MODEL}: no such model (${xspe_vivante_models})")
endif()
function(xspe_vivante_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var}
        ${d}/package.lisp
        ${d}/model/${model}.lisp
        ${d}/state.lisp
        ${d}/exec.lisp
        ${d}/asm.lisp
        PARENT_SCOPE)
endfunction()
xspe_vivante_files(xspe_vivante_model_files ${XSPE_VIVANTE_MODEL})
list(APPEND XSPE_LISP ${xspe_vivante_model_files})
