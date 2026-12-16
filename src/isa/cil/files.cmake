# SPDX-License-Identifier: GPL-3.0-or-later
# .NET CIL (ECMA-335 Partition III, src/isa/cil/README.md, package ISA.CIL):
# 48-bit little-endian stack bytecode description, per edition model (ecma335, net8).
# Both guest role (exec, asm) and host role (src/isel/cil.lisp).
set(XSPE_ISEL_FAMILY_cil stack)
xspe_isa_models(cil ${CMAKE_CURRENT_LIST_DIR} net8)

function(xspe_cil_files var models)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    xspe_isa_model_files(model_files cil ${d} "${models}")
    set(l ${d}/package.lisp ${d}/model.lisp ${model_files})
    list(APPEND l ${d}/optab.lisp ${d}/state.lisp ${d}/defcil.lisp
        ${d}/stack.lisp ${d}/arith.lisp ${d}/flow.lisp ${d}/object.lisp
        ${d}/exec.lisp ${d}/asm.lisp)
    set(${var} ${l} PARENT_SCOPE)
endfunction()

xspe_cil_files(xspe_cil_l "${XSPE_CIL_MODELS}")
list(APPEND XSPE_LISP ${xspe_cil_l})
