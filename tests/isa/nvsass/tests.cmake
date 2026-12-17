# SPDX-License-Identifier: GPL-3.0-or-later
# Unified NVIDIA SASS shader family (src/isa/nvsass): tests model selection,
# feature/value dispatch, shared DocumentSASS cost/latency queries across sm53,
# sm86, and sm89, and the consolidated SM86/SM89 encodings, semantics,
# assemblers, host/emitter layers, and GRV.
set(nvsass_t ${CMAKE_CURRENT_LIST_DIR})
foreach(_m sm53 sm75 sm80 sm86 sm87 sm89 sm90 sm90a sm100 sm103 sm110 sm120 sm121f)
    string(TOUPPER ${_m} _M)
    xspe_eval_test(nvsass_${_m} ${XSPE_CORE} ${XSPE_NVSASS_${_M}} ${nvsass_t}/core.lisp)
endforeach()
xspe_eval_test(nvsass_cost_api ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/cost_api.lisp)
xspe_eval_test(nvsass_sidl_api ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sidl_api.lisp)
if(XSPE_DOCUMENTSASS_DIR)
    add_test(NAME nvsass_sidl_build
        COMMAND ${CMAKE_COMMAND} --build ${CMAKE_BINARY_DIR} --target nvsass_sidl_gen)
    set_tests_properties(nvsass_sidl_build PROPERTIES FIXTURES_SETUP nvsass_sidl_tables)
    add_test(NAME nvsass_cost_build
        COMMAND ${CMAKE_COMMAND} --build ${CMAKE_BINARY_DIR} --target nvsass_cost_gen)
    set_tests_properties(nvsass_cost_build PROPERTIES FIXTURES_SETUP nvsass_cost_tables)
endif()
add_test(NAME nvsass_all_costs
    COMMAND $<TARGET_FILE:ctil> --eval ${xspe_ctil_cache_args}
        ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${XSPE_NVSASS_ALL_COSTS} ${nvsass_t}/all_costs.lisp)
add_test(NAME nvsass_sidl
    COMMAND $<TARGET_FILE:ctil> --eval ${xspe_ctil_cache_args}
        ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${XSPE_NVSASS_ALL_SIDL} ${nvsass_t}/sidl.lisp)
set_tests_properties(nvsass_sidl PROPERTIES
    SKIP_REGULAR_EXPRESSION "skipped: no DocumentSASS dir"
    PASS_REGULAR_EXPRESSION "PASS")
if(XSPE_DOCUMENTSASS_DIR)
    set_tests_properties(nvsass_sidl PROPERTIES FIXTURES_REQUIRED nvsass_sidl_tables)
endif()

# SM86 (Ampere) encodings, semantics, batch, guest warp program, assembler, cost, and host interface
xspe_eval_test(sm86_enc ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_enc.lisp)
xspe_eval_test(sm86_sem ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_sem.lisp)
xspe_eval_test(sm86_batch ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_batch.lisp)
xspe_eval_test(sm86_prog ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_prog.lisp ${nvsass_t}/sm86_run.lisp)
xspe_lower_test(sm86 ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_prog.lisp)
xspe_eval_test(sm86_asm ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_asm.lisp)
add_test(NAME sm86_cost
    COMMAND $<TARGET_FILE:ctil> --eval ${xspe_ctil_cache_args}
        ${XSPE_CORE} ${XSPE_NVSASS_SM86} ${nvsass_t}/sm86_cost.lisp)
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
add_test(NAME sm89_cost
    COMMAND $<TARGET_FILE:ctil> --eval ${xspe_ctil_cache_args}
        ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${nvsass_t}/sm89_cost.lisp)
set_tests_properties(nvsass_all_costs sm86_cost sm89_cost PROPERTIES
    SKIP_REGULAR_EXPRESSION "skipped: no DocumentSASS dir"
    PASS_REGULAR_EXPRESSION "PASS")
if(XSPE_DOCUMENTSASS_DIR)
    set_tests_properties(nvsass_all_costs sm86_cost sm89_cost PROPERTIES
        FIXTURES_REQUIRED "nvsass_cost_tables;nvsass_sidl_tables")
endif()
xspe_eval_test(sm89_emit ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${nvsass_t}/sm89_emit.lisp)
xspe_eval_test(sm89_grv ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${XSPE_ISEL_CORE} ${XSPE_ISEL_SM89} ${XSPE_ISEL_GRV}
    ${PROJECT_SOURCE_DIR}/src/isel/sm89grv.lisp ${nvsass_t}/sm89_grv.lisp)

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
