# SPDX-License-Identifier: GPL-3.0-or-later
# PowerVR Rogue USC shader ISA (src/isa/rogue/README.md, package ISA.ROGUE).
file(GLOB xspe_rogue_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_rogue_models REPLACE "\\.lisp$" "")
set(XSPE_ROGUE_MODEL rogue CACHE STRING "Rogue USC configuration: src/isa/rogue/model/<model>.lisp")
set_property(CACHE XSPE_ROGUE_MODEL PROPERTY STRINGS ${xspe_rogue_models})
if(NOT XSPE_ROGUE_MODEL IN_LIST xspe_rogue_models)
    message(FATAL_ERROR "XSPE_ROGUE_MODEL=${XSPE_ROGUE_MODEL}: no such model (${xspe_rogue_models})")
endif()
function(xspe_rogue_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var}
        ${d}/package.lisp
        ${d}/model/${model}.lisp
        ${d}/state.lisp
        ${d}/exec.lisp
        ${d}/asm.lisp
        PARENT_SCOPE)
endfunction()
xspe_rogue_files(xspe_rogue_model_files ${XSPE_ROGUE_MODEL})
list(APPEND XSPE_LISP ${xspe_rogue_model_files})
