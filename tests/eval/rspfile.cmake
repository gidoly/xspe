# SPDX-License-Identifier: GPL-3.0-or-later
# @response-file expansion in ctil (tools/ctil/src/main.c): quoting with spaces, Windows backslashes,
# UTF-8 BOM, nested @files, --read / --eval / --emit / --cache, >32KB expanded command lines with
# CTIL_WORKERS=2, and refused malformed response files.
cmake_minimum_required(VERSION 3.28)
foreach(v CTIL CORE OUT)
    if(NOT DEFINED ${v})
        message(FATAL_ERROR "rspfile.cmake: -D${v}=... is required")
    endif()
endforeach()

file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}" "${OUT}/with space" "${OUT}/sub dir" "${OUT}/cache")

file(WRITE "${OUT}/with space/a.lisp" "(format t \"a~%\")\n")
file(WRITE "${OUT}/with space/b.lisp" "(format t \"b~%\")\n")
file(WRITE "${OUT}/sub dir/c.lisp" "(format t \"c~%\")\n")
file(WRITE "${OUT}/emit.lisp" "(in-package :core)\n(defun add1 (x) (+ x 1))\n(define-entry main \"main\" () (add1 41))\n")
file(WRITE "${OUT}/read.lisp" "(+ 1 2)\n(quote ok)\n")

# 1. Mixed quoting, spaces, segment concatenation, nested @sub.rsp, and --eval inside @rsp
set(sub_rsp "${OUT}/with space/sub.rsp")
file(WRITE "${sub_rsp}" "'${OUT}/with space/b.lisp'\n\"${OUT}/sub dir/\"'c.lisp'\n")

if(WIN32)
    string(REPLACE "/" "\\" win_a "${OUT}/with space/a.lisp")
    set(win_line "\"${win_a}\"\n")
    # also test an unquoted path with backslashes (no space)
    file(WRITE "${OUT}/win_bs.lisp" "(format t \"bs~%\")\n")
    string(REPLACE "/" "\\" win_bs "${OUT}/win_bs.lisp")
    string(APPEND win_line "${win_bs}\n")
    set(expect_eval "a\nbs\nb\nc\n")
else()
    set(win_line "\"${OUT}/with space/a.lisp\"\n")
    set(expect_eval "a\nb\nc\n")
endif()

# UTF-8 BOM (EF BB BF) followed by --eval and args
file(WRITE "${OUT}/eval.rsp" "--eval\n${win_line}@\"${sub_rsp}\"\n")
# prepend UTF-8 BOM without relying on editor encodings
string(ASCII 239 187 191 utf8_bom)
file(READ "${OUT}/eval.rsp" eval_rsp_body)
file(WRITE "${OUT}/eval.rsp" "${utf8_bom}${eval_rsp_body}")

execute_process(COMMAND "${CTIL}" "@${OUT}/eval.rsp"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
string(REPLACE "\r\n" "\n" out_n "${out}")
if(NOT rc EQUAL 0 OR NOT out_n STREQUAL "${expect_eval}")
    message(FATAL_ERROR "--eval @eval.rsp failed (rc=${rc}, err='${err}', out='${out_n}', want='${expect_eval}')")
endif()

# 2. --read via response file
file(WRITE "${OUT}/read.rsp" "--read\n\"${OUT}/read.lisp\"\n")
execute_process(COMMAND "${CTIL}" "@${OUT}/read.rsp"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
string(REPLACE "\r\n" "\n" out_n "${out}")
if(NOT rc EQUAL 0 OR NOT out_n STREQUAL "(+ 1 2)\n'OK\n")
    message(FATAL_ERROR "--read @read.rsp failed (rc=${rc}, err='${err}', out='${out_n}')")
endif()

# 3. --emit + --prefix + -R via response file
set(emit_lines "-R\nunix\n--prefix\nrsp_test\n")
foreach(f IN LISTS CORE)
    string(APPEND emit_lines "\"${f}\"\n")
endforeach()
string(APPEND emit_lines "\"${OUT}/emit.lisp\"\n")
file(WRITE "${OUT}/emit.rsp" "${emit_lines}")
execute_process(COMMAND "${CTIL}" --emit "${OUT}/emitted.c" "@${OUT}/emit.rsp"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT EXISTS "${OUT}/emitted.c")
    message(FATAL_ERROR "--emit @emit.rsp failed (rc=${rc}, err='${err}')")
endif()
file(READ "${OUT}/emitted.c" c_text)
if(NOT c_text MATCHES "rsp_test_main")
    message(FATAL_ERROR "--emit @emit.rsp output missing rsp_test_main")
endif()

# 4. --cache (runcache) with --eval --cache inside/before @files.rsp: kept then taken
file(WRITE "${OUT}/eval_cache.rsp" "--eval\n--cache\n\"${OUT}/cache\"\n${win_line}@\"${sub_rsp}\"\n")
execute_process(COMMAND "${CTIL}" "@${OUT}/eval_cache.rsp"
    OUTPUT_VARIABLE out1 ERROR_VARIABLE err1 RESULT_VARIABLE rc1)
execute_process(COMMAND "${CTIL}" "@${OUT}/eval_cache.rsp"
    OUTPUT_VARIABLE out2 ERROR_VARIABLE err2 RESULT_VARIABLE rc2)
string(REPLACE "\r\n" "\n" out1_n "${out1}")
string(REPLACE "\r\n" "\n" out2_n "${out2}")
if(NOT rc1 EQUAL 0 OR NOT rc2 EQUAL 0 OR NOT out1_n STREQUAL "${expect_eval}" OR NOT out2_n STREQUAL "${expect_eval}")
    message(FATAL_ERROR "--cache @eval.rsp failed: rc=(${rc1},${rc2}) err1='${err1}' err2='${err2}'")
endif()

# 5. >32KB expanded command line (>40KB) with CTIL_WORKERS=2 + core::worker-map
set(pad_dir "${OUT}/pad_0123456789abcdef_0123456789abcdef_0123456789abcdef_0123456789abcdef")
file(MAKE_DIRECTORY "${pad_dir}")
file(WRITE "${pad_dir}/noop_item_file_name_for_rsp_limit_check.lisp" ";; noop\n")
file(WRITE "${OUT}/wmap.lisp"
    "(in-package :core)\n(format t \"w:~S~%\" (worker-map (lambda (i) (* i i)) '(2 3 4 5)))\n")
set(big_lines "--eval\n")
foreach(f IN LISTS CORE)
    string(APPEND big_lines "\"${f}\"\n")
endforeach()
set(noop "${pad_dir}/noop_item_file_name_for_rsp_limit_check.lisp")
foreach(idx RANGE 1 400)
    string(APPEND big_lines "\"${noop}\"\n")
endforeach()
string(APPEND big_lines "\"${OUT}/wmap.lisp\"\n")
file(WRITE "${OUT}/big.rsp" "${big_lines}")
file(SIZE "${OUT}/big.rsp" big_sz)
if(big_sz LESS 35000)
    message(FATAL_ERROR "big.rsp unexpectedly small: ${big_sz} bytes")
endif()
execute_process(COMMAND ${CMAKE_COMMAND} -E env CTIL_WORKERS=2 "${CTIL}" "@${OUT}/big.rsp"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
string(REPLACE "\r\n" "\n" out_n "${out}")
if(NOT rc EQUAL 0 OR NOT out_n STREQUAL "w:(4 9 16 25)\n")
    message(FATAL_ERROR ">32KB @big.rsp with CTIL_WORKERS=2 failed (sz=${big_sz}, rc=${rc}, err='${err}', out='${out_n}')")
endif()

# 6. Refused response files
function(refuse_rsp label want_err)
    execute_process(COMMAND "${CTIL}" ${ARGN}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(rc EQUAL 0 OR NOT err MATCHES "${want_err}")
        message(FATAL_ERROR "${label}: expected failure matching '${want_err}', got rc=${rc}, err='${err}'")
    endif()
endfunction()

refuse_rsp("empty @" "empty response file '@'" "@")
refuse_rsp("missing file" "cannot open response file" "@${OUT}/does_not_exist.rsp")

file(WRITE "${OUT}/badquote.rsp" "--eval \"${OUT}/read.lisp\n")
refuse_rsp("unterminated quote" "unterminated quote" "@${OUT}/badquote.rsp")

file(WRITE "${OUT}/cycle.rsp" "@\"${OUT}/cycle.rsp\"\n")
refuse_rsp("nested past 8" "nested past 8" "@${OUT}/cycle.rsp")

file(WRITE "${OUT}/empty.rsp" "   \n\t\n")
refuse_rsp("empty response file" "usage: ctil" "@${OUT}/empty.rsp")

message("PASS: rspfile tests passed (big.rsp=${big_sz} bytes)")
