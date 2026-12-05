# SPDX-License-Identifier: GPL-3.0-or-later
# SPIR-V: grammar, semantics and the module encoder (ctil --eval, golden output).
set(spv_dir ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(spirv_grammar ${XSPE_CORE} ${XSPE_SPIRV} ${spv_dir}/grammar.lisp)

# the committed src/isa/spirv/gen against a fresh run of the generator
if(XSPE_REGEN AND TARGET spvgen)
    add_test(NAME spirv_gen_fresh
        COMMAND ${CMAKE_COMMAND} -DSPVGEN=$<TARGET_FILE:spvgen> "-DARGS=${XSPE_SPVGEN_ARGS}"
            -DCORE=${XSPE_SPIRV_GRAMMAR} -DGLSL=${XSPE_SPIRV_GLSL}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/spvgen -DREF=${PROJECT_SOURCE_DIR}/src/isa/spirv/gen
            -P ${spv_dir}/regen.cmake)
endif()
xspe_eval_test(spirv_sem ${XSPE_CORE} ${XSPE_SPIRV} ${spv_dir}/sem.lisp)

# every componentwise semantics on many types and float environments,
# vector lanes against the scalar instances
xspe_eval_test(spirv_semall ${XSPE_CORE} ${XSPE_SPIRV} ${spv_dir}/semall.lisp)

# the run-time encoder: a compute module's words, then the module written
# to a file, compared byte for byte with tests/golden/spirv_module_val.spv
# (under XSPE_ECL_ORACLE also with the one ECL writes) and validated
xspe_eval_test(spirv_module ${XSPE_CORE} ${XSPE_SPIRV} ${spv_dir}/module.lisp)
find_program(XSPE_SPIRV_VAL spirv-val)
set(modval_args -DCTIL=$<TARGET_FILE:ctil> -DVAL=${XSPE_SPIRV_VAL})
set(modval_input ${XSPE_CORE} ${XSPE_SPIRV} ${spv_dir}/module.lisp)
add_test(NAME spirv_module_val
    COMMAND ${CMAKE_COMMAND} ${modval_args} "-DINPUT=${modval_input}" -DOUT=${CMAKE_CURRENT_BINARY_DIR}/spirv
        -DEXPECTED=${XSPE_GOLDEN_DIR}/spirv_module_val.spv -DACCEPT=${XSPE_ACCEPT} -P ${spv_dir}/modval.cmake)
set_tests_properties(spirv_module_val PROPERTIES LABELS golden)
if(XSPE_ECL_ORACLE)
    add_test(NAME spirv_module_val_ecl
        COMMAND ${CMAKE_COMMAND} ${modval_args} "-DINPUT=${modval_input}" -DOUT=${CMAKE_CURRENT_BINARY_DIR}/spirv_ecl -DECL=${XSPE_ECL}
            -P ${spv_dir}/modval.cmake)
    set_tests_properties(spirv_module_val_ecl PROPERTIES LABELS oracle)
endif()

# the cost model the build selected (XSPE_COST_GPU), and every committed one
xspe_eval_test(spirv_cost ${XSPE_CORE} ${XSPE_SPIRV} ${spv_dir}/cost.lisp)
file(GLOB spv_cost_models ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/*.lisp)
list(SORT spv_cost_models)
xspe_eval_test(spirv_costall ${XSPE_CORE} ${XSPE_SPIRV} ${spv_cost_models} ${spv_dir}/costall.lisp)
# the Vulkan command prices measured on the card (DEFVKCOST, tools/vkcost through costgen)
xspe_eval_test(spirv_vkcost ${XSPE_CORE} ${XSPE_SPIRV} ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/ga104.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/rtx4090.lisp ${spv_dir}/vkcost.lisp)
