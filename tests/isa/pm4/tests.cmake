# SPDX-License-Identifier: GPL-3.0-or-later
# PM4 (the PS4's command processor, src/isa/pm4): memory layouts, and hand-built
# command buffers through the processor (ctil --eval, golden output).
set(pm4_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(pm4_tile ${XSPE_CORE} ${XSPE_LIB} ${XSPE_PM4} ${pm4_t}/tile.lisp)
xspe_eval_test(pm4_packets ${XSPE_CORE} ${XSPE_LIB} ${XSPE_PM4} ${pm4_t}/packets.lisp)
xspe_eval_test(pm4_spec_tex ${XSPE_CORE} ${XSPE_LIB} ${XSPE_PM4} ${XSPE_SPIRV} ${XSPE_VK_PINNED} ${pm4_t}/spec_tex.lisp)
