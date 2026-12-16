# SPDX-License-Identifier: GPL-3.0-or-later
# The Java Virtual Machine (src/isa/jvm/README.md, docs/isa.md): one
# description, instantiated for each edition of XSPE_JVM_MODELS
# (model/<name>.lisp), each its own ISA on one state. A guest only.
# the build's models of the family (cmake/models.cmake)
set(XSPE_ISEL_FAMILY_jvm stack)
xspe_isa_models(jvm ${CMAKE_CURRENT_LIST_DIR} se21)
# xspe_jvm_files(<var> <models>): the files of a description of MODELS (a
# list of model names) in load order. A test of some models calls it.
function(xspe_jvm_files var models)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    xspe_isa_model_files(model_files jvm ${d} "${models}")
    set(l ${d}/package.lisp ${d}/model.lisp ${model_files})
    list(APPEND l ${d}/optab.lisp ${d}/state.lisp ${d}/defjvm.lisp ${d}/stack.lisp ${d}/arith.lisp ${d}/flow.lisp
        ${d}/array.lisp ${d}/object.lisp
        ${d}/exec.lisp ${d}/asm.lisp)
    set(${var} ${l} PARENT_SCOPE)
endfunction()
xspe_jvm_files(xspe_jvm_l "${XSPE_JVM_MODELS}")
list(APPEND XSPE_LISP ${xspe_jvm_l})
