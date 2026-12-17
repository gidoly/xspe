# SPDX-License-Identifier: GPL-3.0-or-later
# Unified NVIDIA SASS shader family (src/isa/nvsass): tests model selection,
# feature/value dispatch, and shared DocumentSASS cost/latency queries across
# sm53, sm86, and sm89.
set(nvsass_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(nvsass_sm53 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVSASS_SM53} ${nvsass_t}/core.lisp)
xspe_eval_test(nvsass_sm86 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVSASS_SM86} ${nvsass_t}/core.lisp)
xspe_eval_test(nvsass_sm89 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVSASS_SM89} ${nvsass_t}/core.lisp)
