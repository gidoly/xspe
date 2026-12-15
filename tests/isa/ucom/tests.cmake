# SPDX-License-Identifier: GPL-3.0-or-later

set(uc_t ${CMAKE_CURRENT_LIST_DIR})

xspe_eval_test(ucom_sem ${XSPE_CORE} ${XSPE_UCOM} ${uc_t}/run.lisp ${uc_t}/sem.lisp)
xspe_eval_test(ucom_prog ${XSPE_CORE} ${XSPE_UCOM} ${uc_t}/prog.lisp ${uc_t}/main.lisp)
xspe_lower_test(ucom ${XSPE_CORE} ${XSPE_UCOM} ${uc_t}/prog.lisp)

foreach(m ucom44 ucom45)
  if(NOT m STREQUAL XSPE_UCOM_MODEL)
    xspe_ucom_files(uc_files ${m})
    xspe_eval_test(ucom_prog_${m} ${XSPE_CORE} ${uc_files} ${uc_t}/prog.lisp ${uc_t}/main.lisp)
    xspe_lower_test(ucom_${m} ${XSPE_CORE} ${uc_files} ${uc_t}/prog.lisp)
  endif()
endforeach()
