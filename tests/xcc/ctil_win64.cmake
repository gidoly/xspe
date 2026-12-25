# SPDX-License-Identifier: GPL-3.0-or-later
# End-to-end Windows x86-64 verification of building and running ctil by xcc + cbcaot alone (#4410 Step 3):
# 1. Compile all 20 ctil1 C sources (tools/btil/src/*.c + engines0.c + paths.c) solely with ${XCC} -t x86_64-win64.
# 2. Link standalone ctil1.xcc.exe with ${XCC} -t x86_64-win64 --cbcaot ${CBCAOT} against kernel32 + ucrt import libs.
# 3. Run ctil1.xcc.exe under a System32-only PATH:
#    - Multi-round WORKER-MAP with --workers 2 (exercising Win32 worker processes, pipes, job object, and replay).
#    - --cache cold (saved) and warm (replayed) runs with --workers 2.
#    - --emit with --workers 2 compared line-for-line against Clang-built ${CTIL1}.
# cmake -DXCC=... -DCBCAOT=... -DCTIL1=... -DCTIL_BIN=... -DCC=... -DPYTHON=... -DSRC=... -DOUT=... -P ctil_win64.cmake
cmake_minimum_required(VERSION 3.28)

get_filename_component(_cc_bin "${CC}" DIRECTORY)
get_filename_component(_cc_root "${_cc_bin}" DIRECTORY)
if(NOT EXISTS "${_cc_root}/include/windows.h" OR NOT EXISTS "${_cc_root}/lib/libkernel32.a")
    message(STATUS "SKIP: xcc_ctil_win64: MinGW-w64 headers/import libs not found under ${_cc_root}")
    return()
endif()

file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")

# 1. Compile all ctil1 sources solely with xcc -t x86_64-win64 (no clang/gcc/msvc)
set(btil "${SRC}/tools/btil/src")
set(defs
    -D__GNUC__=13 -D__GNUC_MINOR__=0
    -D__USE_MINGW_ANSI_STDIO=0
    "-DCTIL_PRELUDE=\"${SRC}/tools/ctil/lisp/prelude.lisp\""
    "-DCTIL_CLSYMS=\"${SRC}/tools/ctil/lisp/clsyms.lisp\""
    -DCTIL_HAVE_ID
    -DCTIL_NO_POOL
    -DCTIL_NO_GPU
    "-DCTIL_GPU_BACKENDS=\"none\"")
set(incs
    -I${btil}
    -I${SRC}/tools/ctil/resolute/common
    -I${SRC}/tools/ctil/resolute/vulkan
    -I${CTIL_BIN}
    -I${_cc_root}/include)

set(srcs
    ${btil}/main.c
    ${btil}/obj.c
    ${btil}/names.c
    ${btil}/ival.c
    ${btil}/reader.c
    ${btil}/print.c
    ${btil}/eval.c
    ${btil}/builtin.c
    ${btil}/lower.c
    ${btil}/lower_cbc.c
    ${btil}/engine.c
    ${btil}/worker.c
    ${btil}/pool.c
    ${btil}/gpudisp.c
    ${btil}/prof.c
    ${btil}/digest.c
    ${btil}/pack.c
    ${btil}/runcache.c
    ${btil}/engines0.c
    ${btil}/paths.c)

set(objs)
foreach(src ${srcs})
    get_filename_component(base "${src}" NAME)
    set(obj "${OUT}/${base}.o")
    execute_process(COMMAND "${XCC}" -t x86_64-win64 -c -O2 -DNDEBUG -std=c99 ${defs} ${incs} "${src}" -o "${obj}"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc -t x86_64-win64 -c ${base} failed (${rc}):\n${o}${e}")
    endif()
    list(APPEND objs "${obj}")
endforeach()

# 2. Link standalone Win64 PE32+ ctil1 via xcc + cbcaot
set(ctil_bin "${OUT}/ctil1.xcc.exe")
execute_process(COMMAND "${XCC}" -t x86_64-win64 --cbcaot "${CBCAOT}"
    -L "${_cc_root}/lib" ${objs} -lkernel32 -lucrt -o "${ctil_bin}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 180)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc -t x86_64-win64 --cbcaot link of ctil1.xcc.exe failed (${rc}):\n${o}${e}")
endif()

# 3. Run ctil1.xcc.exe under System32-only PATH: multi-round WORKER-MAP + --cache cold/warm
set(_sys_path "$ENV{SystemRoot}\\System32;$ENV{SystemRoot}")
set(wtest "${OUT}/worker_test.lisp")
file(WRITE "${wtest}"
"(in-package :core)
(let* ((a (worker-map (lambda (x) (* x x)) (list 1 2 3 4 5 6)))
       (b (worker-map (lambda (x) (+ x 100)) a)))
  (format t \"count=~D round1=~S round2=~S~%\" (%worker-count) a b))
")
set(want_out "count=2 round1=(1 4 9 16 25 36) round2=(101 104 109 116 125 136)")

set(cdir "${OUT}/rcache")
file(MAKE_DIRECTORY "${cdir}")

foreach(phase cold warm)
    execute_process(COMMAND ${CMAKE_COMMAND} -E env "PATH=${_sys_path}"
        "${ctil_bin}" --eval --workers 2 --cache "${cdir}"
        "${SRC}/src/core/package.lisp" "${SRC}/src/core/worker.lisp" "${wtest}"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "ctil1.xcc.exe --workers 2 --cache (${phase}) failed (${rc}):\n${o}${e}")
    endif()
    string(FIND "${o}" "${want_out}" pos)
    if(pos EQUAL -1)
        message(FATAL_ERROR "ctil1.xcc.exe (${phase}) unexpected stdout:\n${o}${e}")
    endif()
    if(phase STREQUAL "cold" AND NOT "${o}${e}" MATCHES "this run is kept in the run cache")
        message(FATAL_ERROR "ctil1.xcc.exe (cold) did not save to run cache:\n${o}${e}")
    elseif(phase STREQUAL "warm" AND NOT "${o}${e}" MATCHES "the run cache had this run")
        message(FATAL_ERROR "ctil1.xcc.exe (warm) did not hit run cache:\n${o}${e}")
    endif()
endforeach()

# 4. --emit comparison against Clang-built ctil1.exe (CRLF-normalised byte equality)
set(prog "${OUT}/emit_prog.lisp")
file(WRITE "${prog}"
"(in-package :core)
(defun add3 (a b c)
  (declare (type (unsigned-byte 32) a b c))
  (logand (+ a (+ b c)) #xffffffff))
(define-entry main-fn \"main_fn\" (x)
  (declare (type (unsigned-byte 32) x))
  (add3 x 10 20))
")
set(emit_xcc "${OUT}/emit_xcc.c")
set(emit_cc "${OUT}/emit_cc.c")

execute_process(COMMAND ${CMAKE_COMMAND} -E env "PATH=${_sys_path}"
    "${ctil_bin}" --emit "${emit_xcc}" --workers 2
    "${SRC}/src/core/package.lisp" "${SRC}/src/core/host.lisp" "${prog}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil1.xcc.exe --emit failed (${rc}):\n${o}${e}")
endif()

execute_process(COMMAND "${CTIL1}" --emit "${emit_cc}" --workers 2
    "${SRC}/src/core/package.lisp" "${SRC}/src/core/host.lisp" "${prog}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "Clang ctil1 --emit failed (${rc}):\n${o}${e}")
endif()

execute_process(COMMAND "${PYTHON}" -c
    "import sys; a=open(sys.argv[1],'rb').read().replace(b'\\r\\n',b'\\n'); b=open(sys.argv[2],'rb').read().replace(b'\\r\\n',b'\\n'); print(len(a)); sys.exit(0 if a and a==b else 1)"
    "${emit_xcc}" "${emit_cc}" OUTPUT_VARIABLE sz ERROR_VARIABLE se RESULT_VARIABLE crc)
if(NOT crc EQUAL 0)
    message(FATAL_ERROR "ctil1.xcc.exe --emit output differs from Clang ctil1 (${crc}): ${sz}${se}")
endif()
string(STRIP "${sz}" sz)
message(STATUS "xcc_ctil_win64: PASS (2-worker multi-round + runcache cold/warm + emit ${sz} bytes identical)")
