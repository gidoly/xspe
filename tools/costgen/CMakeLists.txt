# SPDX-License-Identifier: GPL-3.0-or-later
# costgen: ucas's cost models -> src/isa/x86/cost/*.lisp, src/isa/spirv/cost/*.lisp,
# src/core/cost/generic.lisp.
# Built only with -DXSPE_REGEN=ON -DXSPE_UCAS_DIR=<a ucas checkout>: it compiles ucas's
# src/x86data.c in and reads src/parse.c, src/model.c and
# tests/{gt1030,ga104,vangogh,rtx4090,apple-m5}/results (docs/cost.md), and xspe's own
# tools/vkcost/results for the Vulkan command prices of a GPU model.
set(XSPE_UCAS_SRC ${XSPE_UCAS_DIR}/src)
foreach(f x86data.c x86.h ucas.h parse.c model.c)
    if(NOT EXISTS ${XSPE_UCAS_SRC}/${f})
        message(FATAL_ERROR "XSPE_UCAS_DIR=${XSPE_UCAS_DIR}: no src/${f}")
    endif()
endforeach()
execute_process(COMMAND git -C ${XSPE_UCAS_DIR} rev-parse --short HEAD
    OUTPUT_VARIABLE xspe_ucas_commit OUTPUT_STRIP_TRAILING_WHITESPACE RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "XSPE_UCAS_DIR=${XSPE_UCAS_DIR} is not a git checkout")
endif()
set(XSPE_UCAS_COMMIT ${xspe_ucas_commit} CACHE INTERNAL "the ucas commit the cost models come from")
message(STATUS "ucas: ${XSPE_UCAS_DIR} at ${XSPE_UCAS_COMMIT}")

add_executable(costgen costgen.c ${XSPE_UCAS_SRC}/x86data.c)
target_include_directories(costgen PRIVATE ${XSPE_UCAS_SRC})
target_compile_options(costgen PRIVATE -Wall -Wextra)
# ucas's file, compiled as it is: a '/*' inside one of its comments
set_source_files_properties(${XSPE_UCAS_SRC}/x86data.c PROPERTIES COMPILE_OPTIONS "-Wno-comment")
target_link_libraries(costgen PRIVATE m)
# --vkcost: the Vulkan command prices measured by tools/vkcost (its README.md), xspe's own
set(XSPE_COSTGEN_ARGS -u ${XSPE_UCAS_DIR} -c ${XSPE_UCAS_COMMIT} --vkcost ${PROJECT_SOURCE_DIR}/tools/vkcost/results
    CACHE INTERNAL "")

# rewrite the committed files (then review and commit them)
add_custom_target(cost_gen
    COMMAND costgen ${XSPE_COSTGEN_ARGS} --x86 ${PROJECT_SOURCE_DIR}/src/isa/x86/cost
        --spirv ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost --core ${PROJECT_SOURCE_DIR}/src/core/cost
    COMMENT "Regenerating the cost models from ucas ${XSPE_UCAS_COMMIT}")
