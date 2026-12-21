# SPDX-License-Identifier: GPL-3.0-or-later
# Verify cross-platform CBCDISP1 dispatch through runtime.c in both cbcaot_rt (AOT-linked executable)
# and cbcaot_lib (host-linked library with cbc_dispatch_set_args + host-to-CBC thunks).
# cmake -DXCC=... -DCBCAOT=... -DRT=libcbcaot_rt.a -DLIB=libcbcaot_lib.a -DCC=... -DSRC=<repo> -DOUT=base -P runtime_dispatch.cmake
cmake_minimum_required(VERSION 3.28)
set(inc "${SRC}/tools/cbcaot")
set(test_src "${SRC}/tests/xcc/runtime_dispatch.c")
set(host_src "${SRC}/tests/xcc/runtime_dispatch_host.c")
set(libc_dir "${SRC}/tools/xcc/libc")
set(libc_srcs)
foreach(f start.c stdio.c sys.c malloc.c string.c ctype.c stdlib.c)
    list(APPEND libc_srcs "${libc_dir}/${f}")
endforeach()

if(WIN32)
    set(link_libs -lws2_32 -lwinmm)
    set(cbcaot_fmt --format=coff)
else()
    set(link_libs -lm -pthread)
    set(cbcaot_fmt)
endif()

# 1. cbcaot_rt (AOT-linked standalone executable using runtime.c + resolute main)
execute_process(COMMAND ${XCC} -I ${inc} -DRUNTIME_DISPATCH_STANDALONE --native --exe ${OUT}_rt.exe
    ${test_src} ${libc_srcs}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc (cbcaot_rt) failed (${rc}):\n${out}${err}")
endif()
execute_process(COMMAND ${CBCAOT} ${cbcaot_fmt} ${OUT}_rt.exe OUTPUT_FILE ${OUT}_rt.o
    ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot (cbcaot_rt) failed (${rc}):\n${err}")
endif()
execute_process(COMMAND ${CC} ${OUT}_rt.o ${RT} ${link_libs} -o ${OUT}_rt
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "link (cbcaot_rt) failed (${rc}):\n${out}${err}")
endif()

# 2. cbcaot_lib (host-linked library using runtime.c + host main + thunks)
execute_process(COMMAND ${XCC} -I ${inc} --native --exe ${OUT}_lib.exe ${test_src}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc (cbcaot_lib) failed (${rc}):\n${out}${err}")
endif()
execute_process(COMMAND ${CBCAOT} ${cbcaot_fmt} ${OUT}_lib.exe OUTPUT_FILE ${OUT}_lib.o
    ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot (cbcaot_lib) failed (${rc}):\n${err}")
endif()
execute_process(COMMAND ${CC} -I ${inc} ${host_src} ${OUT}_lib.o ${LIB} ${link_libs} -o ${OUT}_lib
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "link (cbcaot_lib) failed (${rc}):\n${out}${err}")
endif()

function(run_case prog mode label expect_re)
    execute_process(COMMAND ${prog} ${ARGN}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "runtime_dispatch [${mode}/${label}] failed (${rc}):\n${out}${err}")
    endif()
    string(STRIP "${out}" stripped)
    if(NOT stripped MATCHES "${expect_re}")
        message(FATAL_ERROR "runtime_dispatch [${mode}/${label}] unexpected output: '${stripped}' (want /${expect_re}/)")
    endif()
endfunction()

foreach(mode rt lib)
    set(prog "${OUT}_${mode}")
    run_case("${prog}" "${mode}" "native"
        "^ok mode=${mode} tier=(sw|sse42|avx2|avx512) resolver_calls=1 iters=100000 feat=0x[0-9a-f]+$"
        native)
    run_case("${prog}" "${mode}" "mask-zero-sw"
        "^ok mode=${mode} tier=sw resolver_calls=1 iters=100000 feat=0x0$"
        --cbcaot-cpu-mask=0 sw)
    run_case("${prog}" "${mode}" "force-sse42"
        "^ok mode=${mode} tier=sse42 resolver_calls=1 iters=100000 feat=0x10$"
        --cbcaot-cpu-force=0x10 sse42)
    run_case("${prog}" "${mode}" "force-avx2"
        "^ok mode=${mode} tier=avx2 resolver_calls=1 iters=100000 feat=0x200$"
        --cbcaot-cpu-force=0x200 avx2)
    run_case("${prog}" "${mode}" "force-avx512"
        "^ok mode=${mode} tier=avx512 resolver_calls=1 iters=100000 feat=0x4000$"
        --cbcaot-cpu-force=0x4000 avx512)
endforeach()
