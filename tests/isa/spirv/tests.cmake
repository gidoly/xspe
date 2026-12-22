# SPDX-License-Identifier: GPL-3.0-or-later
# SPIR-V: grammar, semantics and the module encoder (ctil --eval, golden output).
set(spv_dir ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(spirv_grammar ${XSPE_CORE} ${XSPE_SPIRV} ${spv_dir}/grammar.lisp)
xspe_eval_test(spirv_definsn ${XSPE_CORE} ${XSPE_SPIRV} ${spv_dir}/definsn.lisp)

# the committed src/isa/spirv/gen against a fresh run of its generator: spirv_<part>_regen (tools/isagen/sources.cmake)
xspe_eval_test(spirv_sem ${XSPE_CORE} ${XSPE_SPIRV} ${spv_dir}/sem.lisp)
add_test(NAME spirv_reference COMMAND $<TARGET_FILE:ctil> @${xspe_ctil_optdir}/spirv_reference.rsp
    --eval ${xspe_ctil_cache_args} ${XSPE_CORE} ${XSPE_SPIRV} ${spv_dir}/ref.lisp)

# every componentwise semantics on many types and float environments,
# vector lanes against the scalar instances
xspe_eval_test(spirv_semall ${XSPE_CORE} ${XSPE_SPIRV} ${spv_dir}/semall.lisp)

# the run-time encoder: a compute module's words, then the module written
# to a file, compared byte for byte with tests/golden/spirv_module_val.spv
# (under XSPE_ECL_ORACLE also with the one ECL writes) and validated
xspe_eval_test(spirv_module ${XSPE_CORE} ${XSPE_SPIRV} ${spv_dir}/module.lisp)
find_program(XSPE_SPIRV_VAL spirv-val)
set(modval_args -DCTIL=$<TARGET_FILE:ctil> "${xspe_test_caches}" -DVAL=${XSPE_SPIRV_VAL})
set(modval_input ${XSPE_CORE} ${XSPE_SPIRV} ${spv_dir}/module.lisp)
add_test(NAME spirv_module_val
    COMMAND ${CMAKE_COMMAND} ${modval_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/spirv_module_val.rsp "-DINPUT=${modval_input}" -DOUT=${CMAKE_CURRENT_BINARY_DIR}/spirv
        -DEXPECTED=${XSPE_GOLDEN_DIR}/spirv_module_val.spv -DACCEPT=${XSPE_ACCEPT} -P ${spv_dir}/modval.cmake)
set_tests_properties(spirv_module_val PROPERTIES LABELS golden)
if(XSPE_ECL_ORACLE)
    add_test(NAME spirv_module_val_ecl
        COMMAND ${CMAKE_COMMAND} ${modval_args} -DCTIL_OPTS=@${xspe_ctil_optdir}/spirv_module_val_ecl.rsp "-DINPUT=${modval_input}" -DOUT=${CMAKE_CURRENT_BINARY_DIR}/spirv_ecl -DECL=${XSPE_ECL}
            -P ${spv_dir}/modval.cmake)
    set_tests_properties(spirv_module_val_ecl PROPERTIES LABELS oracle)
endif()

# the cost model the build selected (XSPE_COST_GPU), and every committed one
xspe_eval_test(spirv_cost ${XSPE_CORE} ${XSPE_SPIRV} ${spv_dir}/cost.lisp)
file(GLOB_RECURSE spv_cost_models ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/*.lisp)
list(SORT spv_cost_models)
xspe_eval_test(spirv_costall ${XSPE_CORE} ${XSPE_SPIRV} ${spv_cost_models} ${spv_dir}/costall.lisp)
# the generic model of each API family (src/isa/spirv/cost/generic) against a fresh run of its generator:
# cost_mean_<family>_regen (tools/isagen/sources.cmake)
# the Vulkan command prices measured on the card (DEFVKCOST, tools/vkcost through costgen)
set(spv_cost ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost)
xspe_eval_test(spirv_vkcost ${XSPE_CORE} ${XSPE_SPIRV} ${spv_cost}/nvidia/pascal/gp107.lisp
    ${spv_cost}/nvidia/ampere/ga104.lisp ${spv_cost}/nvidia/ada/ad102.lisp
    ${spv_cost}/amd/gcn5/raven.lisp
    ${spv_cost}/amd/rdna2/vangogh.lisp ${spv_cost}/amd/rdna2/navi22.lisp
    ${spv_cost}/amd/rdna3/phoenix.lisp ${spv_cost}/amd/rdna3/navi31.lisp
    ${spv_cost}/amd/rdna3/navi32.lisp ${spv_dir}/vkcost.lisp)

# post-emission SPIR-V peepholes (ScarletNX#3174): eval tests, C99 lowering, SAT equivalence proofs, and spirv-val
add_test(NAME spirv_opt COMMAND $<TARGET_FILE:ctil> @${xspe_ctil_optdir}/spirv_opt.rsp --eval ${xspe_ctil_cache_args} ${XSPE_CORE} ${XSPE_SPIRV} ${spv_dir}/opt.lisp)
add_test(NAME spirv_opt_c
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/spirv_opt_c.rsp -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DOUT=${CMAKE_CURRENT_BINARY_DIR}/spv_opt_c
        "-DINPUT=${XSPE_CORE};${XSPE_SPIRV};${spv_dir}/optc.lisp"
        -P ${spv_dir}/optc.cmake)
add_test(NAME spirv_opt_sem
    COMMAND $<TARGET_FILE:ctil> @${xspe_ctil_optdir}/spirv_opt_sem.rsp --eval ${xspe_ctil_cache_args} ${XSPE_CORE} ${XSPE_SPIRV} ${XSPE_ISEL_CORE} ${spv_dir}/optsem.lisp)
if(XSPE_SPIRV_VAL)
    add_test(NAME spirv_opt_val
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/spirv_opt_val.rsp -DVAL=${XSPE_SPIRV_VAL}
            "-DINPUT=${XSPE_CORE};${XSPE_SPIRV};${spv_dir}/opt.lisp"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/spv_opt
            -P ${spv_dir}/optval.cmake)
endif()

# shader builder: float-control NoContraction and TXQ-before-use promotion (+ spirv-val)
add_test(NAME spirv_shade
    COMMAND $<TARGET_FILE:ctil> @${xspe_ctil_optdir}/spirv_shade.rsp
        --eval ${xspe_ctil_cache_args} ${XSPE_CORE} ${XSPE_SPIRV} ${spv_dir}/shade.lisp)
if(XSPE_SPIRV_VAL)
    add_test(NAME spirv_shade_val
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/spirv_shade_val.rsp -DVAL=${XSPE_SPIRV_VAL}
            "-DINPUT=${XSPE_CORE};${XSPE_SPIRV};${spv_dir}/shade.lisp"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/spv_shade
            -P ${spv_dir}/shadeval.cmake)
endif()
