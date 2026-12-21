# SPDX-License-Identifier: GPL-3.0-or-later
# __attribute__((packed)) / __packed__ / [[gnu::packed]], aligned(N) overrides, and C11 anonymous struct/union
# members: verify layout and unaligned runtime reads/writes against the host C compiler and the cbc evaluator,
# plus real ALSA header compilation (tools/ctil/resolute/unix/alsa.c) when <alsa/asoundlib.h> is installed.
# cmake -DXCC=... -DCTIL=... -DCC=... -DSRC=... -DOUT=... -P packed.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
set(t ${SRC}/tests/xcc)
set(bad)

# 1. Host C compiler (Clang/GCC) reference check: _Static_assert layout + unaligned runtime execution
set(packed_cc_flags)
if(WIN32)
    list(APPEND packed_cc_flags -mno-ms-bitfields)
endif()
execute_process(COMMAND ${CC} -std=c23 -DPACKED_MAIN -O1 -w ${packed_cc_flags} ${t}/packed.c -o ${OUT}/packed_cc
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
if(NOT rc EQUAL 0)
    string(APPEND bad "host cc packed.c failed (${rc}):\n${o}${e}\n")
else()
    execute_process(COMMAND ${OUT}/packed_cc OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 30)
    if(NOT rc EQUAL 0)
        string(APPEND bad "host packed_cc returned ${rc}:\n${o}${e}\n")
    endif()
endif()

# 2. xcc -c on x86_64-sysv and aarch64-aapcs (all _Static_assert layout checks)
foreach(tgt x86_64-sysv aarch64-aapcs)
    execute_process(COMMAND ${XCC} -t ${tgt} -c ${t}/packed.c -o ${OUT}/packed_${tgt}.o
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 0)
        string(APPEND bad "xcc -t ${tgt} -c packed.c failed (${rc}):\n${o}${e}\n")
    endif()
endforeach()

# 3. xcc --lisp + cbc interpreter execution of unaligned packed reads/writes
execute_process(COMMAND ${XCC} --lisp -o ${OUT}/packed.lisp ${t}/packed.c
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
if(NOT rc EQUAL 0)
    string(APPEND bad "xcc --lisp packed.c failed (${rc}):\n${o}${e}\n")
else()
    execute_process(COMMAND ${CTIL} --eval ${CORE} ${CBC} ${OUT}/packed.lisp ${t}/packed_run.lisp
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0 OR NOT o STREQUAL "packed-ok\n")
        string(APPEND bad "cbc eval of packed.c (${rc}) gave:\n${o}${e}\n")
    endif()
endif()

# 4. Real ALSA resolute header compilation when <alsa/asoundlib.h> is present on disk
if(EXISTS /usr/include/alsa/asoundlib.h)
    set(rt ${SRC}/tools/ctil/resolute)
    execute_process(COMMAND ${XCC} -c -DCTIL_PREFIX=kit "-DCTIL_ENV_PREFIX=\"KIT_\""
        -I${rt}/common -I${rt}/unix -isystem /usr/include ${rt}/unix/alsa.c -o ${OUT}/alsa.o
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 0)
        string(APPEND bad "xcc -c alsa.c failed (${rc}):\n${o}${e}\n")
    endif()
endif()

if(bad)
    message(FATAL_ERROR "${bad}")
endif()
