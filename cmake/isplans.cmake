# SPDX-License-Identifier: GPL-3.0-or-later
# isplans.cmake: a pair's instruction selection plans, searched once per
# build (they depend only on the descriptions, the cost model and the build
# CPU) and written as Lisp that the kit's lowering loads instead of
# searching again (src/isel/ppcx86.lisp, *ppu-x86-tilings*).
#
#   cmake -DCTIL=ctil "-DINPUT=files..." -DSCRIPT=cmake/isplans.lisp -DOUT=<file> [-DWORKERS=n]
#       [-DCACHE=<folder> [-DCACHE_MAX=<MiB>]] -P isplans.cmake
#
# WORKERS: the worker processes of the search (CTIL_WORKERS, docs/ctil.md).
# CACHE: ctil's run cache (cmake/ctilcache.cmake): a run that read the same before gives the file, and
# nothing is searched; ctil says on stderr which it was.
cmake_minimum_required(VERSION 3.28)
foreach(v CTIL INPUT SCRIPT OUT)
    if(NOT DEFINED ${v})
        message(FATAL_ERROR "isplans.cmake: -D${v}=... is required")
    endif()
endforeach()
if(DEFINED WORKERS)
    set(ENV{CTIL_WORKERS} ${WORKERS})
endif()
set(cache)
if(DEFINED CACHE)
    set(cache --cache ${CACHE})
    if(DEFINED CACHE_MAX)
        list(APPEND cache --cache-max ${CACHE_MAX})
    endif()
endif()
include(${CMAKE_CURRENT_LIST_DIR}/rsp.cmake)
xspe_write_rsp(${OUT}.rsp ${INPUT} ${SCRIPT})
execute_process(COMMAND ${CTIL} --eval ${cache} @${OUT}.rsp
    OUTPUT_FILE ${OUT}.tmp RESULT_VARIABLE rc ERROR_VARIABLE err)
file(REMOVE ${OUT}.rsp)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "isplans: ctil failed: ${err}")
endif()
if(err)
    message(STATUS "${err}")
endif()
file(COPY_FILE ${OUT}.tmp ${OUT} ONLY_IF_DIFFERENT)
file(REMOVE ${OUT}.tmp)
