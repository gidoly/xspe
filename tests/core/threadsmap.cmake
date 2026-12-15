# SPDX-License-Identifier: GPL-3.0-or-later
# The old XSPE_THREADS (cmake/threads.cmake): a tree's cache with host or
# sched configures to XSPE_THREADS_HOST ON or OFF with a note naming both
# values, once (the old key leaves the cache); any other value, or the old
# key against a different new one, is refused naming them.
# cmake -DSRC=<source tree> -DOUT=<scratch dir> -P threadsmap.cmake
cmake_minimum_required(VERSION 3.28)
set(proj ${SRC}/tests/core/threadsmap)
set(failed "")
# CASE: name; the old cache's XSPE_THREADS ("" none); -D arguments; the run ok (1) or refused (0); the output wanted;
# the cache's XSPE_THREADS_HOST after ("" none)
macro(check name old args ok want host)
    set(dir ${OUT}/${name})
    file(REMOVE_RECURSE ${dir})
    file(MAKE_DIRECTORY ${dir})
    if(NOT "${old}" STREQUAL "")
        file(WRITE ${dir}/CMakeCache.txt "//the guest threads: sched (deterministic, on one host thread) or host (a host thread each, src/core/sched)\nXSPE_THREADS:STRING=${old}\n")
    endif()
    execute_process(COMMAND ${CMAKE_COMMAND} -S ${proj} -B ${dir} -DXSPE_SRC=${SRC} ${args}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    set(all "${out}${err}")
    # the note is wrapped to the terminal: compared with its whitespace as one space
    string(REGEX REPLACE "[ \t\n]+" " " flat "${all}")
    if(${ok} AND NOT rc EQUAL 0)
        string(APPEND failed "\n  ${name}: configure failed (${rc}): ${all}")
    elseif(NOT ${ok} AND rc EQUAL 0)
        string(APPEND failed "\n  ${name}: configured, and should be refused: ${all}")
    elseif(NOT flat MATCHES "${want}")
        string(APPEND failed "\n  ${name}: no \"${want}\" in: ${all}")
    elseif(${ok})
        file(STRINGS ${dir}/CMakeCache.txt cache)
        set(got_host "")
        set(got_old "")
        foreach(l IN LISTS cache)
            if(l MATCHES "^XSPE_THREADS_HOST:BOOL=(.*)$")
                set(got_host "${CMAKE_MATCH_1}")
            elseif(l MATCHES "^XSPE_THREADS:")
                set(got_old "${l}")
            endif()
        endforeach()
        if(NOT got_host STREQUAL "${host}" OR NOT got_old STREQUAL "")
            string(APPEND failed "\n  ${name}: the cache has XSPE_THREADS_HOST \"${got_host}\" (not \"${host}\"), old key \"${got_old}\"")
        endif()
        # once: a second configure says nothing of it
        execute_process(COMMAND ${CMAKE_COMMAND} -S ${proj} -B ${dir} -DXSPE_SRC=${SRC}
            OUTPUT_VARIABLE out2 ERROR_VARIABLE err2 RESULT_VARIABLE rc2)
        if(NOT rc2 EQUAL 0 OR "${out2}${err2}" MATCHES "XSPE_THREADS=")
            string(APPEND failed "\n  ${name}: the second configure (${rc2}) still speaks of XSPE_THREADS: ${out2}${err2}")
        endif()
    endif()
    message(STATUS "${name}: done")
endmacro()

check(old-host host "" 1 "XSPE_THREADS=host is read as XSPE_THREADS_HOST=ON: this build carries host threads" ON)
check(old-sched sched "" 1 "XSPE_THREADS=sched is read as XSPE_THREADS_HOST=OFF: this build carries the deterministic scheduler alone" OFF)
check(given-host "" "-DXSPE_THREADS=host" 1 "XSPE_THREADS=host is read as XSPE_THREADS_HOST=ON" ON)
check(none "" "" 1 "XSPE_THREADS_HOST not in the cache" "")
check(bogus "" "-DXSPE_THREADS=both" 0 "XSPE_THREADS=both is neither host nor sched" "")
check(clash host "-DXSPE_THREADS_HOST=OFF" 0 "XSPE_THREADS=host maps to XSPE_THREADS_HOST=ON, and XSPE_THREADS_HOST=OFF is given too" "")
check(agree host "-DXSPE_THREADS_HOST=ON" 1 "XSPE_THREADS=host is read as XSPE_THREADS_HOST=ON" ON)
if(failed)
    message(FATAL_ERROR "the old XSPE_THREADS:${failed}")
endif()
message(STATUS "the old XSPE_THREADS: every case as wanted")
