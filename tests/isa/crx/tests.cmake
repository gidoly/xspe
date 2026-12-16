# SPDX-License-Identifier: GPL-3.0-or-later
# CompactRISC CRX (src/isa/crx): encoding/length checks, semantics checks,
# and a multi-routine guest program evaluated and lowered to C99.
set(crx_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(crx_enc ${XSPE_CORE} ${XSPE_CRX} ${crx_t}/run.lisp ${crx_t}/enc.lisp)
xspe_eval_test(crx_sem ${XSPE_CORE} ${XSPE_CRX} ${crx_t}/run.lisp ${crx_t}/sem.lisp)
xspe_eval_test(crx_prog ${XSPE_CORE} ${XSPE_CRX} ${crx_t}/prog.lisp ${crx_t}/main.lisp)
xspe_lower_test(crx ${XSPE_CORE} ${XSPE_CRX} ${crx_t}/prog.lisp)
