# SPDX-License-Identifier: GPL-3.0-or-later
# NVIDIA's unified macro unit (src/isa/nvmme): tests both the 32-bit Maxwell model (mme, XSPE_NVMME_MME)
# and the 96-bit Turing+ model (mme2, XSPE_NVMME_MME2), including unified nvmme-model-* and nvmme-* dispatch.
set(nvmme_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(nvmme_mme ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVMME_MME} ${nvmme_t}/mme_sem.lisp)
xspe_eval_test(nvmme_mme_hle ${XSPE_CORE} ${nvmme_t}/hlebuild.lisp ${XSPE_LIB} ${XSPE_NVMME_MME} ${nvmme_t}/mme_sem.lisp)
xspe_lower_test(nvmme_mme_prog ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVMME_MME} ${nvmme_t}/mme_prog.lisp)
xspe_eval_test(nvmme_mme2 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVMME_MME2} ${nvmme_t}/mme2_asm.lisp ${nvmme_t}/mme2_sem.lisp)
xspe_lower_test(nvmme_mme2_prog ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVMME_MME2} ${nvmme_t}/mme2_prog.lisp)
set(XSPE_MESA_DIR "" CACHE PATH "a Mesa checkout, for the tests and generators that read Mesa (docs/refs.md)")
if(XSPE_REGEN AND XSPE_MESA_DIR)
    add_test(NAME nvmme_mme2_sim
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${nvmme_t}/simref.c -DMESA=${XSPE_MESA_DIR}
            -DOGD=${XSPE_OPEN_GPU_DOC_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/nvmme-mme2-sim
            -DGOLDEN=${XSPE_GOLDEN_DIR}/nvmme_mme2.out -P ${nvmme_t}/simref.cmake)
    set_tests_properties(nvmme_mme2_sim PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
