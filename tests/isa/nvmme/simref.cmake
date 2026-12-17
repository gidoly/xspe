# SPDX-License-Identifier: GPL-3.0-or-later
# mme2_sim: our macros against Mesa's simulator of the Turing macro unit. simref.c, with Mesa's mme_tu104.c and
# mme_tu104_sim.c from the checkout ([MESAMME]) and the shims of shim/ for Mesa's util headers, runs the words of
# GOLDEN (nvmme_mme2's output) and must print its lines before "kit:".
# cmake "-DCC=compiler;flags" -DSRC=simref.c -DMESA=<checkout> -DOGD=<open-gpu-doc> -DOUT=<dir> -DGOLDEN=...
#   -P simref.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
get_filename_component(dir ${SRC} DIRECTORY)
set(mme ${MESA}/src/nouveau/mme)
foreach(f mme_tu104.c mme_tu104_sim.c mme_tu104.h mme_tu104_sim.h mme_sim.h mme_bitpack_helpers.h)
    if(NOT EXISTS ${mme}/${f})
        message(FATAL_ERROR "the Mesa checkout ${MESA} has no src/nouveau/mme/${f}")
    endif()
endforeach()
execute_process(COMMAND ${CC} -std=c11 -I${dir}/shim -I${mme} -I${OGD}/classes/3d -o ${OUT}/simref ${SRC}
        ${mme}/mme_tu104.c ${mme}/mme_tu104_sim.c
    RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "simref.c does not build with Mesa's simulator from ${MESA}")
endif()
execute_process(COMMAND ${OUT}/simref ${GOLDEN} OUTPUT_FILE ${OUT}/simref.out RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "simref failed")
endif()
file(STRINGS ${GOLDEN} lines)
set(want "")
foreach(l IN LISTS lines)
    if(l STREQUAL "kit:")
        break()
    endif()
    string(APPEND want "${l}\n")
endforeach()
file(WRITE ${OUT}/want.out "${want}")
execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files ${OUT}/simref.out ${OUT}/want.out RESULT_VARIABLE d)
if(NOT d EQUAL 0)
    message(FATAL_ERROR "Mesa's simulator differs: diff ${OUT}/simref.out ${OUT}/want.out")
endif()
message("PASS: Mesa's mme_tu104_sim_core gives the lines of nvmme_mme2.out before kit:")
