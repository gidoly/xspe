# SPDX-License-Identifier: GPL-3.0-or-later
# Issue #5287: the portable builder (xmbtools) must report real host CPU core count and physical memory
# via cmake_host_system_information() on Windows as well as Unix, not fall back to the DOS defaults (1 core, 4096 MiB).
# cmake -DBUILDER=<xmbtools> -DOUT=<dir> -P hostinfo.cmake
cmake_minimum_required(VERSION 3.28)

cmake_host_system_information(RESULT want_logical QUERY NUMBER_OF_LOGICAL_CORES)
cmake_host_system_information(RESULT want_mem QUERY TOTAL_PHYSICAL_MEMORY)

file(MAKE_DIRECTORY "${OUT}")
set(probe "${OUT}/probe.cmake")
file(WRITE "${probe}"
"cmake_host_system_information(RESULT got_logical QUERY NUMBER_OF_LOGICAL_CORES)
cmake_host_system_information(RESULT got_physical QUERY NUMBER_OF_PHYSICAL_CORES)
cmake_host_system_information(RESULT got_mem QUERY TOTAL_PHYSICAL_MEMORY)
message(STATUS \"LOGICAL=\${got_logical}\")
message(STATUS \"PHYSICAL=\${got_physical}\")
message(STATUS \"MEMORY=\${got_mem}\")
")

execute_process(COMMAND "${BUILDER}" -P "${probe}"
    RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
set(text "${out}\n${err}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xmbtools -P hostinfo probe failed (${rc}):\n${text}")
endif()

if(NOT text MATCHES "LOGICAL=([0-9]+)")
    message(FATAL_ERROR "xmbtools -P did not print LOGICAL:\n${text}")
endif()
set(got_logical "${CMAKE_MATCH_1}")

if(NOT text MATCHES "PHYSICAL=([0-9]+)")
    message(FATAL_ERROR "xmbtools -P did not print PHYSICAL:\n${text}")
endif()
set(got_physical "${CMAKE_MATCH_1}")

if(NOT text MATCHES "MEMORY=([0-9]+)")
    message(FATAL_ERROR "xmbtools -P did not print MEMORY:\n${text}")
endif()
set(got_mem "${CMAKE_MATCH_1}")

if(want_logical GREATER 1 AND NOT got_logical GREATER 1)
    message(FATAL_ERROR "xmbtools reported ${got_logical} logical core(s), expected > 1 (CMake reports ${want_logical})")
endif()
if(want_logical GREATER 1 AND NOT got_physical GREATER 1)
    message(FATAL_ERROR "xmbtools reported ${got_physical} physical core(s), expected > 1 (CMake reports ${want_logical} logical)")
endif()
if(NOT got_logical EQUAL want_logical)
    message(FATAL_ERROR "xmbtools logical cores (${got_logical}) != CMake (${want_logical})")
endif()

math(EXPR mem_diff "${got_mem} - ${want_mem}")
if(mem_diff LESS 0)
    math(EXPR mem_diff "0 - ${mem_diff}")
endif()
# Allow tiny rounding difference (up to 64 MiB) between GlobalMemoryStatusEx/sysconf and CMake's query
if(want_mem GREATER 4096 AND NOT got_mem GREATER 4096)
    message(FATAL_ERROR "xmbtools reported ${got_mem} MiB RAM (DOS fallback?), CMake reports ${want_mem} MiB")
endif()
if(mem_diff GREATER 64)
    message(FATAL_ERROR "xmbtools physical memory (${got_mem} MiB) differs from CMake (${want_mem} MiB) by ${mem_diff} MiB")
endif()

message(STATUS "hostinfo OK: logical=${got_logical} (cmake=${want_logical}), physical=${got_physical}, memory=${got_mem} MiB (cmake=${want_mem} MiB)")
