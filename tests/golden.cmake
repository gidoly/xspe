# SPDX-License-Identifier: GPL-3.0-or-later
# Run ctil and compare what it prints (stdout, then stderr, then the exit
# status as "[exit N]") with a golden file; -DACCEPT=ON writes the file.
# cmake -DCTIL=... -DMODE="--eval" -DINPUT="a.lisp;b.lisp" -DEXPECTED=f.out
#       [-DSRC=<source tree>] [-DBIN=<build tree>] [-DACCEPT=ON] -P golden.cmake
# MODE is split as a shell command line ("--emit <file>.c" for lowering
# rejections); INPUT is a CMake list.
include(${CMAKE_CURRENT_LIST_DIR}/goldcmp.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../cmake/rsp.cmake)
separate_arguments(mode_args UNIX_COMMAND "${MODE}")
get_filename_component(gname "${EXPECTED}" NAME)
if(GOT)
    set(gname "${GOT}")
endif()
if(BIN)
    set(rsp "${BIN}/tests/golden/${gname}.rsp")
else()
    set(rsp "${EXPECTED}.rsp")
endif()
xspe_write_rsp("${rsp}" ${INPUT})
execute_process(COMMAND ${CTIL} ${mode_args} "@${rsp}"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
file(REMOVE "${rsp}")
golden_check("${out}${err}[exit ${rc}]\n" "${EXPECTED}")
