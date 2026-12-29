# SPDX-License-Identifier: GPL-3.0-or-later
# Streaming flat numeric static array initialisers (+ca-rawinit+) and AST fallback:
# verify host C compiler reference, xcc -c across targets, and cbc interpreter execution.
# cmake -DXCC=... -DCTIL=... -DCC=... -DCORE=... -DCBC=... -DSRC=... -DOUT=... -P rawinit.cmake
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
set(t ${SRC}/tests/xcc)
set(bad)

# 1. Host C compiler reference check
execute_process(COMMAND ${CC} -std=c23 -DRAWINIT_MAIN -O1 -w ${t}/rawinit.c -o ${OUT}/rawinit_cc
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
if(NOT rc EQUAL 0)
    string(APPEND bad "host cc rawinit.c failed (${rc}):\n${o}${e}\n")
else()
    execute_process(COMMAND ${OUT}/rawinit_cc OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 30)
    if(NOT rc EQUAL 0)
        string(APPEND bad "host rawinit_cc returned ${rc}:\n${o}${e}\n")
    endif()
endif()

# 2. xcc -c on x86_64-sysv and aarch64-aapcs
foreach(tgt x86_64-sysv aarch64-aapcs)
    execute_process(COMMAND ${XCC} -t ${tgt} -c ${t}/rawinit.c -o ${OUT}/rawinit_${tgt}.o
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 0)
        string(APPEND bad "xcc -t ${tgt} -c rawinit.c failed (${rc}):\n${o}${e}\n")
    endif()
endforeach()

# 3. xcc --lisp + cbc interpreter execution
execute_process(COMMAND ${XCC} --lisp -o ${OUT}/rawinit.lisp ${t}/rawinit.c
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
if(NOT rc EQUAL 0)
    string(APPEND bad "xcc --lisp rawinit.c failed (${rc}):\n${o}${e}\n")
else()
    execute_process(COMMAND ${CTIL} --eval ${ctil_cache_args} ${CORE} ${CBC} ${OUT}/rawinit.lisp ${t}/rawinit_run.lisp
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0 OR NOT o STREQUAL "rawinit-ok\n")
        string(APPEND bad "cbc eval of rawinit.c (${rc}) gave:\n${o}${e}\n")
    endif()
endif()

# 4. Multi-rawinit (saved-nraw >> ca nnode) + dead-static & whole-program GC regression test
set(z64 "0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,41,42,43,44,45,46,47,48,49,50,51,52,53,54,55,56,57,58,59,60,61,62,63")
set(z512 "${z64},${z64},${z64},${z64},${z64},${z64},${z64},${z64}")
file(WRITE ${OUT}/rawinit_gc.c
"static const unsigned int gc_a[512] = { ${z512} };\n"
"static const unsigned int gc_b[512] = { ${z512} };\n"
"static unsigned int dead_static(void) { return gc_a[0] + gc_b[511]; }\n"
"unsigned int unused_extern(void) { return gc_b[1]; }\n"
"int main(void) { return (int)(gc_b[0] + gc_b[511]); }\n")
execute_process(COMMAND ${XCC} -t x86_64-sysv -c ${OUT}/rawinit_gc.c -o ${OUT}/rawinit_gc.o
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
if(NOT rc EQUAL 0)
    string(APPEND bad "xcc -t x86_64-sysv -c rawinit_gc.c failed (${rc}):\n${o}${e}\n")
endif()
execute_process(COMMAND ${XCC} --lisp -o ${OUT}/rawinit_gc.lisp ${OUT}/rawinit_gc.c
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
if(NOT rc EQUAL 0)
    string(APPEND bad "xcc --lisp rawinit_gc.c (whole-program GC) failed (${rc}):\n${o}${e}\n")
endif()

# 5. -std=gnu89 negated decimal literal >= 0x80000000 on 32-bit-long target (x86_64-win64):
#    -2147483648 has type 32-bit unsigned long -> 0x0000000080000000ULL and +2147483648.0.
set(z61 "3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,41,42,43,44,45,46,47,48,49,50,51,52,53,54,55,56,57,58,59,60,61,62,63")
file(WRITE ${OUT}/rawinit_gnu89.c
"const unsigned long long u64_g89[64] = { 0x1122334455667788ULL, -2147483648, 0x8877665544332211ULL, ${z61} };\n"
"const double f64_g89[64] = { 1.5, -2147483648, 2.5, ${z61} };\n")
execute_process(COMMAND ${XCC} -t x86_64-win64 -std=gnu89 --lisp -o ${OUT}/rawinit_gnu89.lisp ${OUT}/rawinit_gnu89.c
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
if(NOT rc EQUAL 0)
    string(APPEND bad "xcc -t x86_64-win64 -std=gnu89 --lisp rawinit_gnu89.c failed (${rc}):\n${o}${e}\n")
else()
    file(READ ${OUT}/rawinit_gnu89.lisp g89_lisp)
    string(FIND "${g89_lisp}" "#x1122334455667788 #x0000000080000000 #x8877665544332211" u64_pos)
    if(u64_pos EQUAL -1)
        string(APPEND bad "gnu89 u64_g89[1] (-2147483648) did not emit #x0000000080000000 on x86_64-win64\n")
    endif()
    string(FIND "${g89_lisp}" "#x3FF8000000000000 #x41E0000000000000 #x4004000000000000" f64_pos)
    if(f64_pos EQUAL -1)
        string(APPEND bad "gnu89 f64_g89[1] (-2147483648) did not emit #x41E0000000000000 (+2147483648.0) on x86_64-win64\n")
    endif()
endif()

if(bad)
    message(FATAL_ERROR "${bad}")
endif()
