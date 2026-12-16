# SPDX-License-Identifier: GPL-3.0-or-later
# Intel IXP2400/IXP2800 Microengine v2 (src/isa/ixp): semantic unit checks (ixp_sem)
# and a two-context packet-forwarding microengine program under interpreter and lowered C (ixp_prog, lower_ixp).

set(ixp_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(ixp_sem ${XSPE_CORE} ${XSPE_IXP} ${ixp_t}/sem.lisp)
xspe_eval_test(ixp_prog ${XSPE_CORE} ${XSPE_IXP} ${ixp_t}/prog.lisp ${ixp_t}/run.lisp)
xspe_lower_test(ixp ${XSPE_CORE} ${XSPE_IXP} ${ixp_t}/prog.lisp)
