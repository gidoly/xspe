# SPDX-License-Identifier: GPL-3.0-or-later
# Unified NVIDIA SASS shader family (src/isa/nvsass): tests model selection,
# feature/value dispatch, shared DocumentSASS cost/latency queries across sm53,
# sm86, and sm89, and the consolidated SM86/SM89 encodings, semantics,
# assemblers, host/emitter layers, and GRV.
set(nvsass_t ${CMAKE_CURRENT_LIST_DIR})
foreach(_m sm53 sm75 sm80 sm86 sm87 sm89 sm90 sm90a sm100 sm103 sm110 sm120 sm121f)
    string(TOUPPER ${_m} _M)
    xspe_eval_test(nvsass_${_m} ${XSPE_CORE} ${XSPE_NVSASS_${_M}} ${nvsass_t}/core.lisp)
endforeach()
xspe_eval_test(nvsass_all_costs ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${XSPE_NVSASS_ALL_COSTS} ${nvsass_t}/all_costs.lisp)

# SM86 (Ampere) encodings, semantics, batch, guest warp program, assembler, cost, and host interface
xspe_eval_test(sm86_enc ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_enc.lisp)
xspe_eval_test(sm86_sem ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_sem.lisp)
xspe_eval_test(sm86_batch ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_batch.lisp)
xspe_eval_test(sm86_prog ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_prog.lisp ${nvsass_t}/sm86_run.lisp)
xspe_lower_test(sm86 ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_prog.lisp)
xspe_eval_test(sm86_asm ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_asm.lisp)
xspe_eval_test(sm86_cost ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_cost.lisp)
xspe_eval_test(sm86_host ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_host.lisp)
set(XSPE_MESA_DIR "" CACHE PATH "a Mesa checkout, for sm53_witness and sm86_enc_nak (docs/refs.md [MESAGM107], [NAK])")
if(XSPE_REGEN AND XSPE_MESA_DIR)
    add_test(NAME sm86_enc_nak
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${nvsass_t}/sm86_nak.c
            -DENC=${PROJECT_SOURCE_DIR}/src/isa/nvsass/gen/sm86-enc.lisp -DMESA=${XSPE_MESA_DIR}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/sm86-enc-nak -P ${nvsass_t}/sm86_nak.cmake)
    set_tests_properties(sm86_enc_nak PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()

# SM89 (Ada Lovelace) encodings, semantics, guest warp program, assembler, cost, runtime emitter, and GRV
xspe_eval_test(sm89_enc ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${nvsass_t}/sm89_enc.lisp)
xspe_eval_test(sm89_sem ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${nvsass_t}/sm89_sem.lisp)
xspe_eval_test(sm89_prog ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${nvsass_t}/sm89_prog.lisp ${nvsass_t}/sm89_run.lisp)
xspe_lower_test(sm89 ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${nvsass_t}/sm89_prog.lisp)
xspe_eval_test(sm89_asm ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${nvsass_t}/sm89_asm.lisp)
xspe_eval_test(sm89_cost ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${nvsass_t}/sm89_cost.lisp)
xspe_eval_test(sm89_emit ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${nvsass_t}/sm89_emit.lisp)
xspe_eval_test(sm89_grv ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${XSPE_ISEL_CORE} ${XSPE_ISEL_SM89} ${XSPE_ISEL_GRV}
    ${PROJECT_SOURCE_DIR}/src/isel/sm89grv.lisp ${nvsass_t}/sm89_grv.lisp)
