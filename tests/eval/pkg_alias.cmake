# SPDX-License-Identifier: GPL-3.0-or-later
# Scoped package aliasing in ctil (--package-alias FROM=TO, --package-alias FROM=,
# --package-alias-clear; tools/btil/src/main.c, obj.c, builtin.c):
#   1. --eval: load the exact same unmodified file twice under DEMO=DEMO-A and DEMO=DEMO-B,
#      then --package-alias-clear and load real :demo + caller; verify independent state/symbols.
#   2. --eval: defpackage :use / :import-from / find-package / intern / find-symbol under aliases,
#      multiple simultaneous aliases, and clearing a single alias with --package-alias FROM=.
#   3. --emit: lower unmodified file loaded twice + real :demo into one C translation unit,
#      verify distinct mangled C identifiers, compile with -Wall -Wextra -Werror, and run.
#   4. @rsp response file with interleaved --package-alias / --package-alias-clear.
#   5. --cache (runcache) key isolation across different aliases and case-normalized cache hits.
#   6. Invalid/malformed --package-alias arguments rejected with exit 2.
cmake_minimum_required(VERSION 3.28)
foreach(v CTIL CC RT CORE OUT)
    if(NOT DEFINED ${v})
        message(FATAL_ERROR "pkg_alias.cmake: -D${v}=... is required")
    endif()
endforeach()

include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)

set(ctil_cmd "${CTIL}")
if(CTIL_OPTS)
    list(APPEND ctil_cmd "${CTIL_OPTS}")
endif()

file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}" "${OUT}/cache")

# Unmodified unit loaded twice under DEMO=DEMO-A and DEMO=DEMO-B
file(WRITE "${OUT}/unit.lisp"
"(defpackage :demo
  (:use :cl)
  (:export :init :get-val :get-val-via-prefix :get-val-internal-via-prefix))
(in-package :demo)
(defvar *tbl* 0)
(defun init (v) (setq *tbl* v))
(defun get-val () *tbl*)
(defun get-val-via-prefix () (demo:get-val))
(defun get-val-internal-via-prefix () demo::*tbl*)
")

# Real :demo package loaded after --package-alias-clear
file(WRITE "${OUT}/real_demo.lisp"
"(defpackage :demo
  (:use :cl)
  (:export :init :get-val))
(in-package :demo)
(defvar *tbl* 999)
(defun init (v) (setq *tbl* v))
(defun get-val () *tbl*)
")

# Caller exercising DEMO-A, DEMO-B, and real DEMO simultaneously
file(WRITE "${OUT}/caller.lisp"
"(in-package :cl-user)
(demo-a:init 11)
(demo-b:init 22)
(demo:init 33)
(format t \"vals:~A,~A,~A|~A,~A,~A|~A~%\"
        (demo-a:get-val) (demo-a:get-val-via-prefix) (demo-a:get-val-internal-via-prefix)
        (demo-b:get-val) (demo-b:get-val-via-prefix) (demo-b:get-val-internal-via-prefix)
        (demo:get-val))
(format t \"pkgs:~A,~A,~A~%\"
        (package-name (symbol-package 'demo-a:get-val))
        (package-name (symbol-package 'demo-b:get-val))
        (package-name (symbol-package 'demo:get-val)))
")

set(expect_eval "vals:11,11,11|22,22,22|33\npkgs:DEMO-A,DEMO-B,DEMO\n")

# 1. --eval with interleaved --package-alias (mixed case) and --package-alias-clear
execute_process(
    COMMAND ${ctil_cmd} --eval ${ctil_cache_args}
        --package-alias demo=demo-a "${OUT}/unit.lisp"
        --package-alias DEMO=DEMO-B "${OUT}/unit.lisp"
        --package-alias-clear "${OUT}/real_demo.lisp" "${OUT}/caller.lisp"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
string(REPLACE "\r\n" "\n" out_n "${out}")
if(NOT rc EQUAL 0 OR NOT out_n STREQUAL "${expect_eval}")
    message(FATAL_ERROR "Test 1 (--eval) failed (rc=${rc}, err='${err}', out='${out_n}', want='${expect_eval}')")
endif()

# 2. Multiple simultaneous aliases, defpackage :use/:import-from, find-package/intern/find-symbol,
#    and clearing a single alias with --package-alias FROM=
file(WRITE "${OUT}/extra.lisp"
"(defpackage :extra
  (:use :cl :demo)
  (:import-from :demo :get-val)
  (:export :extra-get-val :check-runtime))
(in-package :extra)
(defun extra-get-val () (get-val))
(defun check-runtime ()
  (let* ((p (find-package :demo))
         (s (intern \"DYN-SYM\" :demo))
         (f (find-symbol \"DYN-SYM\" :demo)))
    (format t \"extra-rt:~A,~A,~A~%\"
            (package-name p) (package-name (symbol-package s)) (eq s f))))
(check-runtime)
")

file(WRITE "${OUT}/check_partial.lisp"
"(in-package :cl-user)
(demo-a:init 77)
(format t \"partial:~A,~A,~A~%\"
        (extra-a:extra-get-val)
        (package-name (find-package :demo))
        (package-name (find-package :extra)))
")

file(WRITE "${OUT}/check_cleared.lisp"
"(in-package :cl-user)
(format t \"cleared:~A~%\" (find-package :extra))
")

set(expect_partial "extra-rt:DEMO-A,DEMO-A,T\npartial:77,DEMO,EXTRA-A\ncleared:NIL\n")
execute_process(
    COMMAND ${ctil_cmd} --eval ${ctil_cache_args}
        --package-alias demo=demo-a
        --package-alias extra=extra-a
        "${OUT}/unit.lisp"
        "${OUT}/extra.lisp"
        --package-alias demo=
        "${OUT}/real_demo.lisp"
        "${OUT}/check_partial.lisp"
        --package-alias-clear
        "${OUT}/check_cleared.lisp"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
string(REPLACE "\r\n" "\n" out_n "${out}")
if(NOT rc EQUAL 0 OR NOT out_n STREQUAL "${expect_partial}")
    message(FATAL_ERROR "Test 2 (single clear + :use/:import-from) failed (rc=${rc}, err='${err}', out='${out_n}', want='${expect_partial}')")
endif()

# 3. --emit: lower unmodified unit loaded twice + real :demo into one C translation unit, compile, and run
file(WRITE "${OUT}/emit_unit.lisp"
"(defpackage :demo
  (:use :cl :core)
  (:export :init :get-val :get-val-via-prefix :get-val-internal-via-prefix))
(in-package :demo)
(declaim (type (unsigned-byte 32) *tbl*))
(defvar *tbl* 0)
(defstruct (box (:conc-name box-))
  (val 0 :type (unsigned-byte 32)))
(defvar *box* (make-box))
(declaim (type box *box*))
(defun init (v)
  (declare (type (unsigned-byte 32) v))
  (setq *tbl* v)
  (setf (box-val *box*) (the (unsigned-byte 32) (+ v 100)))
  (values))
(defun get-val ()
  (the (unsigned-byte 32) (+ *tbl* (box-val *box*))))
(defun get-val-via-prefix ()
  (the (unsigned-byte 32) (demo:get-val)))
(defun get-val-internal-via-prefix ()
  (the (unsigned-byte 32) demo::*tbl*))
")

file(WRITE "${OUT}/emit_real.lisp"
"(defpackage :demo
  (:use :cl :core)
  (:export :init :get-val))
(in-package :demo)
(declaim (type (unsigned-byte 32) *tbl*))
(defvar *tbl* 0)
(defun init (v)
  (declare (type (unsigned-byte 32) v))
  (setq *tbl* v)
  (values))
(defun get-val ()
  (the (unsigned-byte 32) *tbl*))
")

file(WRITE "${OUT}/emit_main.lisp"
"(in-package :core)
(define-entry main \"main\" ()
  (demo-a:init 11)
  (demo-b:init 22)
  (demo:init 33)
  (host-write-dec (demo-a:get-val)) (host-write-string \" \")
  (host-write-dec (demo-a:get-val-via-prefix)) (host-write-string \" \")
  (host-write-dec (demo-a:get-val-internal-via-prefix)) (host-write-string \" \")
  (host-write-dec (demo-b:get-val)) (host-write-string \" \")
  (host-write-dec (demo-b:get-val-via-prefix)) (host-write-string \" \")
  (host-write-dec (demo-b:get-val-internal-via-prefix)) (host-write-string \" \")
  (host-write-dec (demo:get-val))
  (host-newline))
")

execute_process(
    COMMAND ${ctil_cmd} --emit "${OUT}/emitted.c" ${ctil_cache_args} -R ${host_res} ${ctil_prefix}
        ${CORE}
        --package-alias demo=demo-a "${OUT}/emit_unit.lisp"
        --package-alias demo=demo-b "${OUT}/emit_unit.lisp"
        --package-alias-clear "${OUT}/emit_real.lisp" "${OUT}/emit_main.lisp"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT EXISTS "${OUT}/emitted.c")
    message(FATAL_ERROR "Test 3 (--emit) failed (rc=${rc}, err='${err}')")
endif()
file(READ "${OUT}/emitted.c" c_text)
foreach(tok demo_a__ demo_b__ demo__)
    if(NOT c_text MATCHES "${tok}")
        message(FATAL_ERROR "Test 3 (--emit): emitted C missing mangled token '${tok}'")
    endif()
endforeach()

xspe_cc_build("${OUT}/pkg_alias_emit${host_exe}"
    FLAGS -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror
          -Wno-unused-variable -Wno-unused-label -Wno-unused-parameter
          -Wno-unused-function -Wno-unused-but-set-variable
          ${cc_prefix} ${host_inc}
    SOURCES "${OUT}/emitted.c" ${host_src}
    LINK ${host_libs})
execute_process(COMMAND "${OUT}/pkg_alias_emit${host_exe}"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
string(REPLACE "\r\n" "\n" out_n "${out}")
if(NOT rc EQUAL 0 OR NOT out_n STREQUAL "122 122 11 144 144 22 33\n")
    message(FATAL_ERROR "Test 3 (emitted binary) failed (rc=${rc}, err='${err}', out='${out_n}')")
endif()

# 4. Response file (@rsp) with interleaved --package-alias and --package-alias-clear
file(WRITE "${OUT}/alias.rsp"
"--package-alias
demo=demo-a
\"${OUT}/unit.lisp\"
--package-alias
demo=demo-b
\"${OUT}/unit.lisp\"
--package-alias-clear
\"${OUT}/real_demo.lisp\"
\"${OUT}/caller.lisp\"
")
execute_process(COMMAND ${ctil_cmd} --eval ${ctil_cache_args} "@${OUT}/alias.rsp"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
string(REPLACE "\r\n" "\n" out_n "${out}")
if(NOT rc EQUAL 0 OR NOT out_n STREQUAL "${expect_eval}")
    message(FATAL_ERROR "Test 4 (@rsp) failed (rc=${rc}, err='${err}', out='${out_n}')")
endif()

# 5. Run-cache (--cache) key isolation across different alias configurations
file(WRITE "${OUT}/print_pkg.lisp"
"(defpackage :demo (:use :cl))
(in-package :demo)
(format t \"~A~%\" (package-name *package*))
")
execute_process(COMMAND ${ctil_cmd} --eval --cache "${OUT}/cache"
        --package-alias demo=demo-a "${OUT}/print_pkg.lisp"
    OUTPUT_VARIABLE out1 ERROR_VARIABLE err1 RESULT_VARIABLE rc1)
execute_process(COMMAND ${ctil_cmd} --eval --cache "${OUT}/cache"
        --package-alias demo=demo-b "${OUT}/print_pkg.lisp"
    OUTPUT_VARIABLE out2 ERROR_VARIABLE err2 RESULT_VARIABLE rc2)
execute_process(COMMAND ${ctil_cmd} --eval --cache "${OUT}/cache"
        "${OUT}/print_pkg.lisp"
    OUTPUT_VARIABLE out3 ERROR_VARIABLE err3 RESULT_VARIABLE rc3)
execute_process(COMMAND ${ctil_cmd} --eval --cache "${OUT}/cache"
        --package-alias DEMO=DEMO-A "${OUT}/print_pkg.lisp"
    OUTPUT_VARIABLE out4 ERROR_VARIABLE err4 RESULT_VARIABLE rc4)
string(REPLACE "\r\n" "\n" out1_n "${out1}")
string(REPLACE "\r\n" "\n" out2_n "${out2}")
string(REPLACE "\r\n" "\n" out3_n "${out3}")
string(REPLACE "\r\n" "\n" out4_n "${out4}")
if(NOT rc1 EQUAL 0 OR NOT out1_n STREQUAL "DEMO-A\n"
   OR NOT rc2 EQUAL 0 OR NOT out2_n STREQUAL "DEMO-B\n"
   OR NOT rc3 EQUAL 0 OR NOT out3_n STREQUAL "DEMO\n"
   OR NOT rc4 EQUAL 0 OR NOT out4_n STREQUAL "DEMO-A\n")
    message(FATAL_ERROR "Test 5 (--cache isolation) failed: rc=(${rc1},${rc2},${rc3},${rc4}) out=('${out1_n}','${out2_n}','${out3_n}','${out4_n}')")
endif()
if(NOT err4 MATCHES "the run cache had this run")
    message(FATAL_ERROR "Test 5 (--cache case-normalized hit) expected cache hit, got err4='${err4}'")
endif()

# 6. Invalid / malformed --package-alias arguments rejected with exit 2
function(refuse_alias label)
    execute_process(COMMAND ${ctil_cmd} --eval ${ARGN}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 2)
        message(FATAL_ERROR "Test 6 (${label}): expected exit 2, got rc=${rc}, err='${err}'")
    endif()
    if(NOT err MATCHES "--package-alias")
        message(FATAL_ERROR "Test 6 (${label}): stderr missing '--package-alias', got '${err}'")
    endif()
endfunction()

refuse_alias("missing value" --package-alias)
refuse_alias("no equals" --package-alias NOEQUALS "${OUT}/print_pkg.lisp")
refuse_alias("empty from" --package-alias =TARGET "${OUT}/print_pkg.lisp")
refuse_alias("only equals" --package-alias = "${OUT}/print_pkg.lisp")
refuse_alias("extra equals" --package-alias A=B=C "${OUT}/print_pkg.lisp")
