# SPDX-License-Identifier: GPL-3.0-or-later
# Broadcom VideoCore IV scalar ISA (src/isa/videocore/README.md, package ISA.VIDEOCORE).
file(GLOB xspe_videocore_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_videocore_models REPLACE "\\.lisp$" "")
set(XSPE_VIDEOCORE_MODEL vc4 CACHE STRING "VideoCore IV configuration: src/isa/videocore/model/<model>.lisp")
set_property(CACHE XSPE_VIDEOCORE_MODEL PROPERTY STRINGS ${xspe_videocore_models})
if(NOT XSPE_VIDEOCORE_MODEL IN_LIST xspe_videocore_models)
    message(FATAL_ERROR "XSPE_VIDEOCORE_MODEL=${XSPE_VIDEOCORE_MODEL}: no such model (${xspe_videocore_models})")
endif()
function(xspe_videocore_files var model)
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
xspe_videocore_files(xspe_videocore_model_files ${XSPE_VIDEOCORE_MODEL})
list(APPEND XSPE_LISP ${xspe_videocore_model_files})
