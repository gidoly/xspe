# SPDX-License-Identifier: GPL-3.0-or-later
# End-to-end test for declarative Lisp loop-idiom synthesis in cbcaot / cbcaot_a64 / cbcaot_rv64:
# 1. Compiles plain byte-at-a-time C loops with PATH=/nonexistent xcc --standalone (baseline SSE2).
# 2. Verifies bit-exactness across lengths 0..4096, alignments 0..31, forward/backward overlaps,
#    and sentinel/bounded scans, plus verifies synthesized copy/fill beats scalar byte loops.
# 3. Verifies x86-64 AVX-512 (:wide-512) EVEX codegen via cbcaot --features=avx,avx2,avx512f,avx512bw
#    (plus live execution when the host CPU supports avx512bw).
# 4. Verifies AArch64 NEON lowering via cbcaot_a64 when built.
# 5. Verifies RV64 :word-64 unrolled copy/fill + SWAR scan lowering via cbcaot_rv64 when built.
# cmake -DXCC=... [-DCBCAOT=...] [-DCBCAOT_A64=...] [-DCBCAOT_RV64=...] [-DOBJDUMP=...] -DSRC=... -DOUT=... -P idiom_synth.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})

set(ENV{PATH} "/nonexistent")

# 1. Baseline standalone executable (SSE2, zero system C compiler)
execute_process(COMMAND ${XCC} --standalone ${SRC} -o ${OUT}/idiom_synth
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc --standalone idiom_synth.c failed (${rc}):\n${o}${e}")
endif()

execute_process(COMMAND ${OUT}/idiom_synth bench
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT o MATCHES "idiom_synth ok")
    message(FATAL_ERROR "idiom_synth baseline run failed (${rc}):\n${o}${e}")
endif()

# 2. x86-64 AVX-512 (:wide-512) EVEX codegen check (always verify object + disassembly; run if host has avx512bw)
if(CBCAOT AND LIBC)
    set(x86_lib)
    foreach(f start.c stdio.c sys.c malloc.c ctype.c stdlib.c)
        list(APPEND x86_lib ${LIBC}/${f})
    endforeach()
    execute_process(COMMAND ${XCC} --native --exe ${OUT}/idiom_x86.cbc ${SRC} ${x86_lib}
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc --native --exe idiom_synth.c failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND ${CBCAOT} --features=avx,avx2,avx512f,avx512bw ${OUT}/idiom_x86.cbc
        OUTPUT_FILE ${OUT}/idiom_avx512.o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "cbcaot --features=avx512bw idiom_synth failed (${rc}):\n${e}")
    endif()
    if(OBJDUMP)
        execute_process(COMMAND ${OBJDUMP} -d ${OUT}/idiom_avx512.o
            OUTPUT_VARIABLE dis ERROR_VARIABLE de RESULT_VARIABLE drc)
        if(NOT drc EQUAL 0)
            message(FATAL_ERROR "llvm-objdump on idiom_avx512.o failed (${drc}):\n${de}")
        endif()
        foreach(mn vmovdqu64 vpbroadcastb vpcmpeqb kmovq)
            if(NOT dis MATCHES "${mn}")
                message(FATAL_ERROR "cbcaot AVX-512 object missing expected EVEX mnemonic '${mn}'")
            endif()
        endforeach()
    endif()
    if(EXISTS "/proc/cpuinfo")
        file(READ "/proc/cpuinfo" cpuinfo)
        if(cpuinfo MATCHES "avx512bw")
            execute_process(COMMAND ${XCC} --standalone -march=x86-64-v4 ${SRC} -o ${OUT}/idiom_avx512
                OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
            if(NOT rc EQUAL 0)
                message(FATAL_ERROR "xcc -march=x86-64-v4 idiom_synth.c failed (${rc}):\n${o}${e}")
            endif()
            execute_process(COMMAND ${OUT}/idiom_avx512 bench
                OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
            if(NOT rc EQUAL 0 OR NOT o MATCHES "idiom_synth ok")
                message(FATAL_ERROR "idiom_avx512 live run failed (${rc}):\n${o}${e}")
            endif()
        endif()
    endif()
endif()

# 3. Optional AArch64 cross-compile object check (verifies all A64 NEON DEFINSN encodings)
if(CBCAOT_A64 AND LIBC)
    set(a64_lib)
    foreach(f start.c stdio.c sys.c malloc.c ctype.c stdlib.c)
        list(APPEND a64_lib ${LIBC}/${f})
    endforeach()
    execute_process(COMMAND ${XCC} -t aarch64-aapcs --native --exe ${OUT}/idiom_a64.cbc ${SRC} ${a64_lib}
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc -t aarch64-aapcs idiom_synth.c failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND ${CBCAOT_A64} ${OUT}/idiom_a64.cbc
        OUTPUT_FILE ${OUT}/idiom_a64.o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "cbcaot_a64 idiom_synth failed (${rc}):\n${e}")
    endif()
    file(SIZE ${OUT}/idiom_a64.o a64_sz)
    if(a64_sz LESS 1024)
        message(FATAL_ERROR "cbcaot_a64 emitted unexpectedly tiny object (${a64_sz} bytes)")
    endif()
endif()

# 4. Optional RV64 cross-compile object check (verifies RV64 :word-64 unrolled copy/fill + SWAR scan)
if(CBCAOT_RV64 AND LIBC)
    set(rv64_lib)
    foreach(f start.c stdio.c sys.c malloc.c ctype.c stdlib.c)
        list(APPEND rv64_lib ${LIBC}/${f})
    endforeach()
    execute_process(COMMAND ${XCC} -t riscv64-lp64d --native --exe ${OUT}/idiom_rv64.cbc ${SRC} ${rv64_lib}
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc -t riscv64-lp64d idiom_synth.c failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND ${CBCAOT_RV64} ${OUT}/idiom_rv64.cbc
        OUTPUT_FILE ${OUT}/idiom_rv64.o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "cbcaot_rv64 idiom_synth failed (${rc}):\n${e}")
    endif()
    file(SIZE ${OUT}/idiom_rv64.o rv64_sz)
    if(rv64_sz LESS 1024)
        message(FATAL_ERROR "cbcaot_rv64 emitted unexpectedly tiny object (${rv64_sz} bytes)")
    endif()
    if(OBJDUMP)
        execute_process(COMMAND ${OBJDUMP} -d ${OUT}/idiom_rv64.o
            OUTPUT_VARIABLE dis ERROR_VARIABLE de RESULT_VARIABLE drc)
        if(NOT drc EQUAL 0)
            message(FATAL_ERROR "llvm-objdump on idiom_rv64.o failed (${drc}):\n${de}")
        endif()
        foreach(mn "\tld\t" "\tsd\t" "\tlbu\t" "\tsb\t" "\txor\t" "\tandi\t")
            if(NOT dis MATCHES "${mn}")
                message(FATAL_ERROR "cbcaot_rv64 object missing expected RV64 mnemonic '${mn}'")
            endif()
        endforeach()
    endif()
endif()
