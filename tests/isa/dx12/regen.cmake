# SPDX-License-Identifier: GPL-3.0-or-later
# Regenerate src/isa/dx12/gen into the build tree and compare byte-for-byte.
#   cmake -DDX12GEN=... -DARGS=... -DHDRS=... -DOUT=... -DREF=... -P regen.cmake
file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")

execute_process(COMMAND "${DX12GEN}" ${ARGS} -o "${OUT}" "${HDRS}" RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "dx12gen failed (${rc})")
endif()

file(GLOB generated RELATIVE "${OUT}" "${OUT}/*.lisp")
file(GLOB committed RELATIVE "${REF}" "${REF}/*.lisp")
list(SORT generated)
list(SORT committed)
if(NOT generated STREQUAL committed)
    message(FATAL_ERROR "generated files (${generated}) differ from committed (${committed})")
endif()

foreach(f ${generated})
    execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files "${OUT}/${f}" "${REF}/${f}" RESULT_VARIABLE d)
    if(NOT d EQUAL 0)
        message(FATAL_ERROR "src/isa/dx12/gen/${f} is stale: diff ${OUT}/${f} ${REF}/${f}")
    endif()
endforeach()
