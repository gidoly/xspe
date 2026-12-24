# SPDX-License-Identifier: GPL-3.0-or-later
# Switches as jumps by a table in cbcaot's object (tools/cbcaot/switch.lisp): switches.c prints the same at -O0, at -O2 and
# built by the host's compiler; and each of its functions has as many jumps by a table as it should (switches.py).
# steps has two: a switch in a loop, and one inside it after a division.
# Where cbcaot_a64 is there, it writes a table of 236 entries after a block full of loads and stores, each of which can take a
# note of the block's (rec-aot-note), as each entry does.
# cmake -DXCC=... -DCBCAOT=... -DCC=... -DOBJDUMP=... -DPYTHON=... -DLIBC=<tools/xcc/libc> -DSRC=switches.c -DCHECK=switches.py
#       -DOUT=<dir> [-DCBCAOT_A64=...] -P switches.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")

function(run out)
    execute_process(COMMAND ${ARGN} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${ARGN} failed (rc=${rc}):\n${o}${e}")
    endif()
    set(${out} "${o}" PARENT_SCOPE)
endfunction()

run(ignored "${CC}" -std=c11 -w "${SRC}" -o "${OUT}/switches_cc")
run(want "${OUT}/switches_cc")
foreach(opt -O0 -O2)
    run(ignored "${XCC}" ${opt} -o "${OUT}/switches${opt}" "${SRC}")
    run(got "${OUT}/switches${opt}")
    if(NOT got STREQUAL want)
        message(FATAL_ERROR "xcc ${opt} and the host's compiler differ:\n  xcc:\n${got}\n  cc:\n${want}")
    endif()
endforeach()
set(lib)
foreach(f start.c stdio.c sys.c malloc.c ctype.c stdlib.c)
    list(APPEND lib "${LIBC}/${f}")
endforeach()
run(ignored "${XCC}" -O2 --native --exe "${OUT}/switches.cbc" "${SRC}" ${lib})
execute_process(COMMAND "${CBCAOT}" "${OUT}/switches.cbc" OUTPUT_FILE "${OUT}/switches.o" ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot failed on switches.cbc (${rc}):\n${e}")
endif()
run(listing "${OBJDUMP}" -d --no-show-raw-insn "${OUT}/switches.o")
file(WRITE "${OUT}/switches.txt" "${listing}")
run(ignored "${PYTHON}" "${CHECK}" "${OUT}/switches.txt" dense=1 around=1 ends=1 wide=1 letters=1 steps=2 chain=1 mixed=1 floats=1
    floats_go_on=1 floats_apart=0 apart=0)

if(CBCAOT_A64)
    foreach(words 8 16 44)
        set(copies "")
        foreach(k RANGE 1 ${words})
            string(APPEND copies "    q[${k}] = p[${k}];\n")
        endforeach()
        set(cases "")
        foreach(k RANGE 0 235)
            string(APPEND cases "    case ${k}: r[${k}] = x * ${k}; break;\n")
        endforeach()
        file(WRITE "${OUT}/full.c" "int r[256];\nstatic volatile int a[64], b[64];\n"
            "__attribute__((noinline)) int f(int x, volatile int *p, volatile int *q)\n{\n${copies}    switch (x) {\n${cases}    }\n    return x;\n}\n"
            "void __xcc_start(void) { f(3, a, b); for (;;) ; }\n")
        run(ignored "${XCC}" -t aarch64-aapcs -O2 --native --exe "${OUT}/full.cbc" "${OUT}/full.c")
        execute_process(COMMAND "${CBCAOT_A64}" "${OUT}/full.cbc" OUTPUT_FILE "${OUT}/full.o" ERROR_VARIABLE e RESULT_VARIABLE rc)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "cbcaot_a64 failed on ${words} copies before 236 cases (${rc}):\n${e}")
        endif()
    endforeach()
endif()
