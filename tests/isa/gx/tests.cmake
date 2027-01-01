# SPDX-License-Identifier: GPL-3.0-or-later
# The GameCube's graphics processor (src/isa/gx): its command stream on hand-made cases whose values
# are worked out by hand in each label (gx_cmd: a rectangle's coverage, the TEV, I8 and CMPR textures, an
# RGBA8 copy and a display copy; gx_linept: lines, line strips and points; gx_xfb_match: a kept display copy
# against the VI's picture).
set(gx_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(gx_cmd ${XSPE_CORE} ${XSPE_GX} ${gx_t}/cmd.lisp)
xspe_eval_test(gx_dl ${XSPE_CORE} ${XSPE_GX} ${gx_t}/dl.lisp ${gx_t}/dl_eval.lisp)
xspe_lower_test(gx_dl ${XSPE_CORE} ${XSPE_GX} ${gx_t}/dl.lisp)
xspe_eval_test(gx_linept ${XSPE_CORE} ${XSPE_GX} ${gx_t}/linept.lisp)
xspe_eval_test(gx_xfb_match ${XSPE_CORE} ${XSPE_GX} ${gx_t}/xfbmatch.lisp)
# what each command writes, against values worked out by hand, evaluated and lowered; evaluated, each DEFINSN's own
# function against the executor that takes the word in parts too (run.lisp)
xspe_eval_test(gx_insns ${XSPE_CORE} ${XSPE_GX} ${gx_t}/insns.lisp ${gx_t}/run.lisp)
xspe_lower_test(gx_insns ${XSPE_CORE} ${XSPE_GX} ${gx_t}/insns.lisp)
xspe_eval_test(gx_edges ${XSPE_CORE} ${XSPE_GX} ${gx_t}/edges.lisp ${gx_t}/edges_eval.lisp)
xspe_lower_test(gx_edges ${XSPE_CORE} ${XSPE_GX} ${gx_t}/edges.lisp)
xspe_eval_test(gx_rules ${XSPE_CORE} ${XSPE_GX} ${gx_t}/rules.lisp ${gx_t}/rules_eval.lisp)
xspe_lower_test(gx_rules ${XSPE_CORE} ${XSPE_GX} ${gx_t}/rules.lisp)
xspe_eval_test(gx_features ${XSPE_CORE} ${XSPE_GX} ${gx_t}/features.lisp ${gx_t}/features_eval.lisp)
xspe_lower_test(gx_features ${XSPE_CORE} ${XSPE_GX} ${gx_t}/features.lisp)
