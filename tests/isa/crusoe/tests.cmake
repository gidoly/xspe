# SPDX-License-Identifier: GPL-3.0-or-later
# Transmeta Crusoe VLIW (src/isa/crusoe): molecule/atom encoding round-trips,
# hardware-verified and CMS-inferred ALU/LSU/SR/BRU/divstep/shadow semantics,
# and compiled/lowered VLIW programs.
set(crusoe_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(crusoe_enc ${XSPE_CORE} ${XSPE_CRUSOE} ${crusoe_t}/run.lisp ${crusoe_t}/enc.lisp)
xspe_eval_test(crusoe_sem ${XSPE_CORE} ${XSPE_CRUSOE} ${crusoe_t}/run.lisp ${crusoe_t}/sem.lisp)
xspe_eval_test(crusoe_prog ${XSPE_CORE} ${XSPE_CRUSOE} ${crusoe_t}/prog.lisp ${crusoe_t}/main.lisp)
xspe_lower_test(crusoe ${XSPE_CORE} ${XSPE_CRUSOE} ${crusoe_t}/prog.lisp)
