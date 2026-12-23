# SPDX-License-Identifier: GPL-3.0-or-later
# Unified NVIDIA SASS shader family (src/isa/nvsass): tests model selection,
# feature/value dispatch, shared DocumentSASS cost/latency queries across sm53,
# sm86, and sm89, and the consolidated SM86/SM89 encodings, semantics,
# assemblers, host/emitter layers, and GRV.
set(nvsass_t ${CMAKE_CURRENT_LIST_DIR})
foreach(_m sm53 sm60 sm61 sm75 sm80 sm86 sm87 sm89 sm90 sm90a sm100 sm103 sm110 sm120 sm121f)
    string(TOUPPER ${_m} _M)
    xspe_eval_test(nvsass_${_m} ${XSPE_CORE} ${XSPE_NVSASS_${_M}} ${nvsass_t}/core.lisp)
endforeach()
xspe_eval_test(nvsass_all_costs ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${XSPE_NVSASS_ALL_COSTS} ${nvsass_t}/all_costs.lisp)
xspe_eval_test(nvsass_sidl ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${XSPE_NVSASS_ALL_SIDL} ${nvsass_t}/sidl.lisp)
xspe_eval_test(nvsass_sidl_api ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sidl_api.lisp)
# Pascal (SM60/SM61), models of SM53's files: every encoding of SM53's that NVIDIA's table for the model has too, SM53's
# own semantics, assembler and warp program under the model, what SM61 adds, and GRV
foreach(_m 60 61)
    xspe_eval_test(nvsass_sm${_m}_sidl ${XSPE_CORE} ${XSPE_NVSASS_SM${_m}} ${nvsass_t}/pascal_sidl.lisp)
endforeach()
xspe_eval_test(sm61_sem ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVSASS_SM61} ${nvsass_t}/sm53_sem.lisp)
xspe_eval_test(sm61_asm ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVSASS_SM61} ${nvsass_t}/sm53_asm.lisp)
xspe_eval_test(sm61_prog ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVSASS_SM61} ${nvsass_t}/sm61_prog.lisp ${nvsass_t}/sm53_run.lisp)
xspe_lower_test(sm61 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVSASS_SM61} ${nvsass_t}/sm61_prog.lisp)
# NVIDIA SASS GRV plans from sm89.lisp's proved tiles (#3988)
set(grvnv_plans ${CMAKE_CURRENT_BINARY_DIR}/grvnvpl.lisp)
set(grvnv_plans_in ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${XSPE_ISEL_CORE} ${XSPE_ISEL_SM89}
    ${XSPE_ISEL_GRV} ${PROJECT_SOURCE_DIR}/src/isel/grvrules.lisp)
add_custom_command(OUTPUT ${grvnv_plans}
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches}
        "-DINPUT=${grvnv_plans_in}" -DSCRIPT=${PROJECT_SOURCE_DIR}/cmake/grvnv.lisp
        -DOUT=${grvnv_plans} -P ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
    DEPENDS ctil ${grvnv_plans_in} ${PROJECT_SOURCE_DIR}/cmake/grvnv.lisp ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
    COMMENT "isel: grv's plans on NVIDIA SASS (sm89.lisp's proved tiles)"
    JOB_POOL isel_plan
    VERBATIM)
add_custom_target(grvnv_plans DEPENDS ${grvnv_plans})
foreach(_m 60 61)
    xspe_eval_test(sm${_m}_grv ${XSPE_CORE} ${XSPE_NVSASS_SM${_m}} ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV}
        ${PROJECT_SOURCE_DIR}/src/isel/grvnv.lisp ${grvnv_plans} ${nvsass_t}/grvtchk.lisp ${nvsass_t}/sm6x_grv.lisp ${nvsass_t}/grvkern.lisp)
endforeach()
xspe_eval_test(nvsass_sidl_isa ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${XSPE_NVSASS_ALL_SIDL} ${nvsass_t}/sidl_isa.lisp)
xspe_eval_test(sass128 ${XSPE_CORE} ${XSPE_NVSASS_SM90} ${nvsass_t}/sass128.lisp)

# SM86 (Ampere) encodings, semantics, batch, guest warp program, assembler, cost, and host interface
xspe_eval_test(sm86_enc ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_enc.lisp)
xspe_eval_test(sm86_sem ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_sem.lisp)
xspe_eval_test(sm86_batch ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_batch.lisp)
xspe_eval_test(sm86_prog ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_prog.lisp ${nvsass_t}/sm86_run.lisp)
xspe_lower_test(sm86 ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_prog.lisp)
xspe_eval_test(sm86_asm ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_asm.lisp)
xspe_eval_test(sm86_cost ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_cost.lisp)
xspe_eval_test(sm86_host ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_host.lisp)
set(XSPE_MESA_DIR "" CACHE PATH "a Mesa checkout, for sm53_witness and sm86_enc_nak (docs/refs.md [MESAGM107], [NAK])")
if(XSPE_REGEN AND XSPE_MESA_DIR)
    add_test(NAME sm86_enc_nak
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${nvsass_t}/sm86_nak.c
            -DENC=${PROJECT_SOURCE_DIR}/src/isa/nvsass/gen/sm86-enc.lisp -DMESA=${XSPE_MESA_DIR}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/sm86-enc-nak -P ${nvsass_t}/sm86_nak.cmake)
    set_tests_properties(sm86_enc_nak PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()

# SM89 (Ada Lovelace) encodings, semantics, guest warp program, assembler, cost, runtime emitter, and GRV
xspe_eval_test(sm89_enc ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${nvsass_t}/sm89_enc.lisp)
xspe_eval_test(sm89_sem ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${nvsass_t}/sm89_sem.lisp)
xspe_eval_test(sm89_prog ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${nvsass_t}/sm89_prog.lisp ${nvsass_t}/sm89_run.lisp)
xspe_lower_test(sm89 ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${nvsass_t}/sm89_prog.lisp)
xspe_eval_test(sm89_asm ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${nvsass_t}/sm89_asm.lisp)
xspe_eval_test(sm89_cost ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${nvsass_t}/sm89_cost.lisp)
xspe_eval_test(sm89_emit ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${nvsass_t}/sm89_emit.lisp)
xspe_eval_test(sm89_grv ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${XSPE_ISEL_CORE} ${XSPE_ISEL_SM89} ${XSPE_ISEL_GRV}
    ${PROJECT_SOURCE_DIR}/src/isel/grvnv.lisp ${grvnv_plans} ${nvsass_t}/grvtchk.lisp ${nvsass_t}/sm89_grv.lisp ${nvsass_t}/grvkern.lisp)

# SM53 (Maxwell) encodings, semantics, guest warp/lane execution, assembler, and texture surface hooks
xspe_eval_test(sm53_isa_standalone ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVSASS_SM53} ${nvsass_t}/sm53_isa_standalone.lisp)
set(sm53_tex_deps ${XSPE_LIB} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B} ${XSPE_NVSASS_SM53} ${XSPE_NVSASS_SM53_SURF})
xspe_eval_test(sm53_sem ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVSASS_SM53} ${nvsass_t}/sm53_sem.lisp)
xspe_eval_test(sm53_lle ${XSPE_CORE} ${nvsass_t}/sm53_llemodel.lisp ${XSPE_LIB} ${XSPE_NVSASS_SM53} ${nvsass_t}/sm53_lle.lisp)
xspe_eval_test(sm53_prog ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVSASS_SM53} ${nvsass_t}/sm53_prog.lisp ${nvsass_t}/sm53_run.lisp)
xspe_lower_test(sm53 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVSASS_SM53} ${nvsass_t}/sm53_prog.lisp)
xspe_eval_test(sm53_fp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVSASS_SM53} ${nvsass_t}/sm53_fp.lisp ${nvsass_t}/sm53_fprun.lisp)
xspe_lower_run(lower_sm53fp sm53fp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVSASS_SM53} ${nvsass_t}/sm53_fp.lisp)
xspe_eval_test(sm53_flow ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVSASS_SM53} ${nvsass_t}/sm53_flow.lisp ${nvsass_t}/sm53_run.lisp)
xspe_lower_run(lower_sm53flow sm53flow ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVSASS_SM53} ${nvsass_t}/sm53_flow.lisp)
xspe_eval_test(sm53_asm ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVSASS_SM53} ${nvsass_t}/sm53_asm.lisp)
if(XSPE_REGEN AND XSPE_MESA_DIR AND XSPE_ENVYTOOLS_DIR)
    add_test(NAME sm53_witness
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${nvsass_t}/sm53_witness.c
            -DENC=${PROJECT_SOURCE_DIR}/src/isa/nvsass/gen/sm53-enc.lisp -DMESA=${XSPE_MESA_DIR}
            -DENVY=${XSPE_ENVYTOOLS_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/sm53-witness -P ${nvsass_t}/sm53_witness.cmake)
    set_tests_properties(sm53_witness PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
xspe_eval_test(sm53_tex ${XSPE_CORE} ${sm53_tex_deps} ${nvsass_t}/sm53_tex.lisp)
