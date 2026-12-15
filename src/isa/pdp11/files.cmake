# SPDX-License-Identifier: GPL-3.0-or-later
# The DEC PDP-11 family (src/isa/pdp11/README.md, package ISA.PDP11): one
# description, instantiated for each CPU model of XSPE_PDP11_MODELS
# (model/<name>.lisp), all of them by default. Encodings from binutils
# (gen/, tools/isagen/pdp11.lisp); the guest role (exec, exc, asm).
# the name of the ISA in isel's file names (src/isel/p11.lisp)
set(XSPE_PAIR_NAME_pdp11 p11)
# the build's models of the family (cmake/models.cmake)
xspe_isa_models(pdp11 ${CMAKE_CURRENT_LIST_DIR} lsi11 lsi11kev pdp1134 pdp1134f pdp1144c pdp1145 pdp1145f pdp1160 pdp1170 pdp1170f j11)
# xspe_pdp11_files(<var> <models>): the files of a description of MODELS
# (a list of model names) in load order
function(xspe_pdp11_files var models)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    xspe_isa_model_files(model_files pdp11 ${d} "${models}")
    set(l ${d}/package.lisp ${d}/model.lisp ${model_files})
    list(APPEND l ${d}/state.lisp ${d}/defpdp11.lisp ${d}/gen/opcodes.lisp ${d}/mmu.lisp ${d}/ea.lisp
        ${d}/alu.lisp ${d}/eis.lisp ${d}/flow.lisp ${d}/fpp.lisp ${d}/cis.lisp ${d}/exc.lisp ${d}/exec.lisp
        ${d}/asm.lisp ${d}/enc.lisp ${d}/cost.lisp)
    set(${var} ${l} PARENT_SCOPE)
endfunction()
xspe_pdp11_files(xspe_pdp11_l "${XSPE_PDP11_MODELS}")
list(APPEND XSPE_LISP ${xspe_pdp11_l})
