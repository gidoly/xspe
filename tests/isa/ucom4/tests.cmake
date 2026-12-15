# SPDX-License-Identifier: GPL-3.0-or-later

set(uc_t ${CMAKE_CURRENT_LIST_DIR})

xspe_eval_test(ucom4_sem ${XSPE_CORE} ${XSPE_UCOM4} ${uc_t}/run.lisp ${uc_t}/sem.lisp)
xspe_eval_test(ucom4_prog ${XSPE_CORE} ${XSPE_UCOM4} ${uc_t}/prog.lisp ${uc_t}/main.lisp)
xspe_lower_test(ucom4 ${XSPE_CORE} ${XSPE_UCOM4} ${uc_t}/prog.lisp)

foreach(m ucom44 ucom45)
  if(NOT m STREQUAL XSPE_UCOM4_MODEL)
    xspe_ucom4_files(uc_files ${m})
    xspe_eval_test(ucom4_prog_${m} ${XSPE_CORE} ${uc_files} ${uc_t}/prog.lisp ${uc_t}/main.lisp)
    xspe_lower_test(ucom4_${m} ${XSPE_CORE} ${uc_files} ${uc_t}/prog.lisp)
  endif()
endforeach()
