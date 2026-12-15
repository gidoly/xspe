#
# This file is part of the XSPE project.
# SPDX-License-Identifier: GPL-3.0-or-later
#

function(xspe_ucom_files var model)
  set(${var}
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/model/${model}.lisp
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/defuc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/alu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/flow.lisp
    ${CMAKE_CURRENT_LIST_DIR}/io.lisp
    ${CMAKE_CURRENT_LIST_DIR}/exec.lisp
    ${CMAKE_CURRENT_LIST_DIR}/asm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/enc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cost.lisp
    PARENT_SCOPE
  )
endfunction()

set(XSPE_UCOM_MODEL "ucom43" CACHE STRING "uCOM model to load")
xspe_ucom_files(xspe_ucom_model_files ${XSPE_UCOM_MODEL})
list(APPEND XSPE_LISP ${xspe_ucom_model_files})
