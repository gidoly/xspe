# SPDX-License-Identifier: GPL-3.0-or-later
# The TMS9918A's picture (src/dev/video/tms9918, src/isa/tms9918a): against another text of the same rules (before.lisp), 9
# random pictures evaluated, 96 lowered; its hashes and its graph (xspe_picture_tests); its rules, one by one.
set(tms9918a_t ${CMAKE_CURRENT_LIST_DIR})
set(tms9918a_dev ${PROJECT_SOURCE_DIR}/src/dev/video/tms9918)
set(tms9918a_lisp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_TMS9918A} ${tms9918a_dev}/package.lisp ${tms9918a_dev}/tms9918.lisp)
set(tms9918a_both ${tms9918a_lisp} ${tms9918a_t}/before.lisp ${PROJECT_SOURCE_DIR}/tests/grv/picstates.lisp ${tms9918a_t}/picture.lisp)
xspe_eval_test(tms9918a_pixel ${tms9918a_both} ${tms9918a_t}/few.lisp ${tms9918a_t}/pixel.lisp ${tms9918a_t}/run.lisp)
xspe_lower_test(tms9918a_pixel ${tms9918a_both} ${tms9918a_t}/all.lisp ${tms9918a_t}/pixel.lisp)
xspe_picture_tests(tms9918a ${tms9918a_lisp})
xspe_eval_test(tms9918a_rules ${tms9918a_lisp} ${tms9918a_t}/rules.lisp)
