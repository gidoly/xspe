# SPDX-License-Identifier: GPL-3.0-or-later
# Regression test for issue #4853: two consecutive isolated WORKER-MAP rounds
# with %cache-read / %cache-write between them, run with --workers 1 and --workers 4.
# Expects: -DCTIL=... -DCORE=... -DTEST=... -DCACHE_FILE=... -DRUN_CACHE=OFF

set(expected "r1=(1 4 9 (:FAILED 4 \"boom-1-4\") 25 36 49 (:FAILED 8 \"boom-1-8\") 81 100)\nr2=(101 (:FAILED 2 \"boom-2-2\") 103 104)\n")

separate_arguments(core_list UNIX_COMMAND "${CORE}")

foreach(w IN ITEMS 1 4)
    file(REMOVE "${CACHE_FILE}")
    execute_process(
        COMMAND "${CTIL}" --workers ${w} --set "workreplay-cache=${CACHE_FILE}" --eval ${core_list} "${TEST}"
        RESULT_VARIABLE rc
        OUTPUT_VARIABLE out
        ERROR_VARIABLE err
    )
    file(REMOVE "${CACHE_FILE}")
    string(REPLACE "\r\n" "\n" out "${out}")
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "core_workreplay (--workers ${w}) failed with exit ${rc}:\nstdout:\n${out}\nstderr:\n${err}")
    endif()
    if(NOT out STREQUAL "${expected}")
        message(FATAL_ERROR "core_workreplay (--workers ${w}) output mismatch:\nexpected:\n${expected}\ngot:\n${out}\nstderr:\n${err}")
    endif()
endforeach()
