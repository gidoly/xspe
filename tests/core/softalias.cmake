# SPDX-License-Identifier: GPL-3.0-or-later
# Lower and run fmalias.lisp, aliasedge.lisp, and softio.c with CTIL_FORCE_SOFT_ALIAS=1
# so the 4 KiB software page-table path, C resolute I/O, state load, and threads are
# exercised even on 4 KiB hosts.
set(soft_cc ${CC} -DCTIL_FORCE_SOFT_ALIAS=1)

function(run_soft name input expected)
    execute_process(COMMAND ${CMAKE_COMMAND}
            -DCTIL=${CTIL} -DPREFIX=${PREFIX} "-DCC=${soft_cc}"
            -DRT=${RT} -DOUT=${OUT}
            "-DINPUT=${input}" -DNAME=${name}
            -DEXPECTED=${expected} -P ${LOWCMP}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${name} failed (${rc}): ${err}${out}")
    endif()
endfunction()

run_soft(soft_fmalias "${INPUT_FMALIAS}" "${GOLDEN}/lower_fmalias.out")
run_soft(soft_aliasedge "${INPUT_ALIASEDGE}" "${GOLDEN}/lower_aliasedge.out")

include(${TESTS}/prefix.cmake)
file(MAKE_DIRECTORY ${OUT}/softio-tmp)
execute_process(COMMAND ${soft_cc} -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror
        ${cc_prefix} ${host_inc}
        ${TESTS}/core/softio.c ${host_src} ${host_libs}
        -o ${OUT}/softio${host_exe}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling softio.c failed (${rc}): ${err}${out}")
endif()

execute_process(COMMAND ${CMAKE_COMMAND} -E env
        "${prefix_env}_FS_ROOT=${OUT}/softio-tmp"
        "${prefix_env}_SAVE_STATE=${OUT}/softio-tmp/test.state"
        "${prefix_env}_LOAD_STATE=${OUT}/softio-tmp/test.state"
        ${OUT}/softio${host_exe} softio-arg-cross-page
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
file(REMOVE_RECURSE ${OUT}/softio-tmp)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "softio ok\n")
    message(FATAL_ERROR "softio failed (${rc}): ${out} ${err}")
endif()
