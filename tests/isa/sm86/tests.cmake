# SPDX-License-Identifier: GPL-3.0-or-later
# SM86 (docs/a64-from-sail.md): the scaffold loads, and its encodings decode.
set(sm86_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(sm86_enc ${XSPE_CORE} ${XSPE_SM86} ${sm86_t}/enc.lisp)
# the integer, predicate and attribute semantics (int.lisp, pred.lisp, io.lisp) on sample values, the refusals, and
# the uniform guard on the lane step
xspe_eval_test(sm86_sem ${XSPE_CORE} ${XSPE_SM86} ${sm86_t}/sem.lisp)
# the batch of UP2UR, LEPC, BMOV, STUB, FP64, FP16x2, warp and tensor ops
xspe_eval_test(sm86_batch ${XSPE_CORE} ${XSPE_SM86} ${sm86_t}/batch.lisp)
# our own program from the assembler on two lanes, evaluated and lowered to C (lower_sm86), with the same output
xspe_eval_test(sm86_prog ${XSPE_CORE} ${XSPE_SM86} ${sm86_t}/prog.lisp ${sm86_t}/run.lisp)
xspe_lower_test(sm86 ${XSPE_CORE} ${XSPE_SM86} ${sm86_t}/prog.lisp)
# the assembler (asm.lisp): words against the places of NAK's SM70 encoder, a program's layout and labels
xspe_eval_test(sm86_asm ${XSPE_CORE} ${XSPE_SM86} ${sm86_t}/asm.lisp)
# the DocumentSASS scheduling cost model (cost/sm86.lisp, cost.lisp)
xspe_eval_test(sm86_cost ${XSPE_CORE} ${XSPE_SM86} ${sm86_t}/cost.lisp)
# SPH v4 interface mapping, bindless texture handle tracking, and modifier sets (host.lisp)
xspe_eval_test(sm86_host ${XSPE_CORE} ${XSPE_SM86} ${sm86_t}/host.lisp)
# the fields of gen/enc.lisp against NAK's SM70 encoder, field places only (XSPE_REGEN, with a checkout of the
# scarletnx/mesa fork at [NAK]'s commit in XSPE_MESA_DIR, which sm53_witness reads too)
set(XSPE_MESA_DIR "" CACHE PATH "a Mesa checkout, for sm53_witness and sm86_enc_nak (docs/refs.md [MESAGM107], [NAK])")
if(XSPE_REGEN AND XSPE_MESA_DIR)
    add_test(NAME sm86_enc_nak
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${sm86_t}/nak.c
            -DENC=${PROJECT_SOURCE_DIR}/src/isa/sm86/gen/enc.lisp -DMESA=${XSPE_MESA_DIR}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/sm86-enc-nak -P ${sm86_t}/nak.cmake)
    set_tests_properties(sm86_enc_nak PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
