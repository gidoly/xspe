# SPDX-License-Identifier: GPL-3.0-or-later
# grv's DXIL back end (src/isel/grvdxil.lisp): compiles tests/isel/grvspvk.lisp's compute graphs
# using the proved DXIL plans (PLANS) and compares against EXPECTED.
cmake_minimum_required(VERSION 3.28)
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../goldcmp.cmake)
execute_process(COMMAND ${CTIL} --eval ${ctil_cache_args} ${INPUT}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil failed (${rc}): ${out}${err}")
endif()
file(STRINGS ${PLANS} head REGEX "^;;;; (grv.lisp's|no plan)")
list(JOIN head "\n" head)
if(EXPECTED)
    golden_check("${head}\n${out}" ${EXPECTED})
else()
    message("${head}\n${out}")
endif()
