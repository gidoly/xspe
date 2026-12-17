# SPDX-License-Identifier: GPL-3.0-or-later
# Unified NVIDIA SASS shader family (src/isa/nvsass): tests model selection,
# feature/value dispatch, shared DocumentSASS cost/latency queries across sm53,
# sm86, and sm89, and the consolidated SM89 encodings/semantics/assembler/emitter.
set(nvsass_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(nvsass_sm53 ${XSPE_CORE} ${XSPE_NVSASS_SM53} ${nvsass_t}/core.lisp)
xspe_eval_test(nvsass_sm86 ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/core.lisp)
xspe_eval_test(nvsass_sm89 ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${nvsass_t}/core.lisp)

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
