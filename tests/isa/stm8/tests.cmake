# SPDX-License-Identifier: GPL-3.0-or-later
# STMicroelectronics STM8 (src/isa/stm8): condition/memory checks, instruction semantics,
# and an end-to-end guest program evaluated and lowered to C99.
set(stm8_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(stm8_enc ${XSPE_CORE} ${XSPE_STM8} ${stm8_t}/run.lisp ${stm8_t}/enc.lisp)
xspe_eval_test(stm8_sem ${XSPE_CORE} ${XSPE_STM8} ${stm8_t}/run.lisp ${stm8_t}/sem.lisp)
xspe_eval_test(stm8_prog ${XSPE_CORE} ${XSPE_STM8} ${stm8_t}/prog.lisp ${stm8_t}/main.lisp)
xspe_lower_test(stm8 ${XSPE_CORE} ${XSPE_STM8} ${stm8_t}/prog.lisp)
