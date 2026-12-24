# SPDX-License-Identifier: GPL-3.0-or-later
# End-to-end correctness test for cbcaot scalar FP register residency, extra GPR aliases,
# high-temp extra-alias guard, FP<->INT bitcast coherency, and compare-branch/ALU fusion
# across x86-64 (both AVX and baseline SSE2), AArch64, and RV64.
# cmake -DXCC=... [-DCBCAOT_A64=...] [-DCBCAOT_RV64=...] -DLIBC=... -DSRC=... -DOUT=... -P fp_loop_res.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})

set(ENV{PATH} "/nonexistent")

# 1. Native x86-64 executable (default host CPU features — AVX on Zen 4)
execute_process(COMMAND ${XCC} ${SRC} -o ${OUT}/fp_loop_res
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc fp_loop_res.c failed (${rc}):\n${o}${e}")
endif()
execute_process(COMMAND ${OUT}/fp_loop_res
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT o MATCHES "fp_loop_res ok")
    message(FATAL_ERROR "fp_loop_res native run failed (${rc}):\n${o}${e}")
endif()

# 2. Baseline x86-64/SSE2 (exercises SSE2 two-address FP paths in fpreg.lisp!)
execute_process(COMMAND ${XCC} -march=x86-64 ${SRC} -o ${OUT}/fp_loop_res_sse2
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc -march=x86-64 fp_loop_res.c failed (${rc}):\n${o}${e}")
endif()
execute_process(COMMAND ${OUT}/fp_loop_res_sse2
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT o MATCHES "fp_loop_res ok")
    message(FATAL_ERROR "fp_loop_res SSE2 run failed (${rc}):\n${o}${e}")
endif()

set(cross_lib)
if(LIBC)
    foreach(f start.c stdio.c sys.c malloc.c ctype.c stdlib.c math.c)
        list(APPEND cross_lib ${LIBC}/${f})
    endforeach()
endif()

# 3. Optional AArch64 cross-compile object check (verifies all A64 scalar FP + cbc-nan + cmp+br encodings)
if(CBCAOT_A64 AND cross_lib)
    execute_process(COMMAND ${XCC} -t aarch64-aapcs --native --exe ${OUT}/fp_a64.cbc ${SRC} ${cross_lib}
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc -t aarch64-aapcs fp_loop_res.c failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND ${CBCAOT_A64} ${OUT}/fp_a64.cbc
        OUTPUT_FILE ${OUT}/fp_a64.o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "cbcaot_a64 fp_loop_res failed (${rc}):\n${e}")
    endif()
    file(SIZE ${OUT}/fp_a64.o a64_sz)
    if(a64_sz LESS 1024)
        message(FATAL_ERROR "cbcaot_a64 emitted unexpectedly tiny object (${a64_sz} bytes)")
    endif()
endif()

# 4. Optional RV64 cross-compile object check (verifies all RV64G scalar FP + cbc-nan + cmp+br encodings)
if(CBCAOT_RV64 AND cross_lib)
    execute_process(COMMAND ${XCC} -t riscv64-lp64d --native --exe ${OUT}/fp_rv64.cbc ${SRC} ${cross_lib}
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc -t riscv64-lp64d fp_loop_res.c failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND ${CBCAOT_RV64} ${OUT}/fp_rv64.cbc
        OUTPUT_FILE ${OUT}/fp_rv64.o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "cbcaot_rv64 fp_loop_res failed (${rc}):\n${e}")
    endif()
    file(SIZE ${OUT}/fp_rv64.o rv64_sz)
    if(rv64_sz LESS 1024)
        message(FATAL_ERROR "cbcaot_rv64 emitted unexpectedly tiny object (${rv64_sz} bytes)")
    endif()
endif()
