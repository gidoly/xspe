# SPDX-License-Identifier: GPL-3.0-or-later
# Erlang BEAM VM bytecode (src/isa/beam/README.md, package ISA.BEAM):
# 64-bit unpacked register bytecode description (models otp24, otp27), guest and host roles.

xspe_isa_models(beam ${CMAKE_CURRENT_LIST_DIR} otp27)

function(xspe_beam_files var models)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    xspe_isa_model_files(model_files beam ${d} "${models}")
    set(l ${d}/package.lisp ${d}/model.lisp ${model_files})
    list(APPEND l ${d}/optab.lisp ${d}/state.lisp ${d}/defbeam.lisp
        ${d}/alu.lisp ${d}/flow.lisp ${d}/term.lisp
        ${d}/exec.lisp ${d}/asm.lisp)
    set(${var} ${l} PARENT_SCOPE)
endfunction()

xspe_beam_files(xspe_beam_l "${XSPE_BEAM_MODELS}")
list(APPEND XSPE_LISP ${xspe_beam_l})
