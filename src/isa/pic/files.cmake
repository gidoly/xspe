# SPDX-License-Identifier: GPL-3.0-or-later
# Microchip PIC 14-bit Mid-Range + Enhanced Mid-Range (src/isa/pic/README.md, package ISA.PIC).
file(GLOB xspe_pic_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_pic_models REPLACE "\\.lisp$" "")
set(XSPE_PIC_MODEL pic16 CACHE STRING "PIC configuration: src/isa/pic/model/<model>.lisp")
set_property(CACHE XSPE_PIC_MODEL PROPERTY STRINGS ${xspe_pic_models})
if(NOT XSPE_PIC_MODEL IN_LIST xspe_pic_models)
    message(FATAL_ERROR "XSPE_PIC_MODEL=${XSPE_PIC_MODEL}: no such model (${xspe_pic_models})")
endif()
function(xspe_pic_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    set(${var}
        ${d}/package.lisp
        ${d}/model/${model}.lisp
        ${d}/state.lisp
        ${d}/defpic.lisp
        ${d}/alu.lisp
        ${d}/bit.lisp
        ${d}/flow.lisp
        ${d}/exec.lisp
        ${d}/asm.lisp
        PARENT_SCOPE)
endfunction()
xspe_pic_files(xspe_pic_model_files ${XSPE_PIC_MODEL})
list(APPEND XSPE_LISP ${xspe_pic_model_files})
