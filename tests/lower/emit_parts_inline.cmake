# SPDX-License-Identifier: GPL-3.0-or-later
# Multi-part lowering (--emit-parts): trivial <=256B functions and defstruct
# accessors are emitted as static inline in <prefix>_shared.h, while larger
# functions remain extern CTIL_PART_VIS in a partition translation unit.
cmake_minimum_required(VERSION 3.28)
foreach(v CTIL CC RT CORE OUT)
    if(NOT DEFINED ${v})
        message(FATAL_ERROR "emit_parts_inline.cmake: -D${v}=... is required")
    endif()
endforeach()

include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)

set(ctil_cmd "${CTIL}")
if(CTIL_OPTS)
    list(APPEND ctil_cmd "${CTIL_OPTS}")
endif()

file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")

file(WRITE "${OUT}/prog.lisp"
"(in-package :core)
(defstruct pair-box
  (a 0 :type (unsigned-byte 32))
  (b 0 :type (unsigned-byte 32)))
(defvar *box* (make-pair-box :a 17 :b 25))
(defvar *tls-buf* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (pushnew '*tls-buf* *ctil-tls-globals*))

(defun small-add (x y)
  (declare (type (unsigned-byte 32) x y))
  (wrap 32 (+ x y)))

(defun big-mix (x)
  (declare (type (unsigned-byte 32) x))
  (let ((acc x))
    (declare (type (unsigned-byte 32) acc))
    (setq acc (wrap 32 (logxor (+ acc 1) (ash acc 3))))
    (setq acc (wrap 32 (logxor (+ acc 2) (ash acc -2))))
    (setq acc (wrap 32 (logxor (+ acc 3) (ash acc 5))))
    (setq acc (wrap 32 (logxor (+ acc 4) (ash acc -3))))
    (setq acc (wrap 32 (logxor (+ acc 5) (ash acc 7))))
    (setq acc (wrap 32 (logxor (+ acc 6) (ash acc -4))))
    (setq acc (wrap 32 (logxor (+ acc 7) (ash acc 11))))
    (setq acc (wrap 32 (logxor (+ acc 8) (ash acc -5))))
    (setq acc (wrap 32 (logxor (+ acc 9) (ash acc 13))))
    (setq acc (wrap 32 (logxor (+ acc 10) (ash acc -6))))
    (dotimes (i 16)
      (setf (aref *tls-buf* i) (ldb (byte 8 0) (+ i 3))))
    acc))

(define-entry main \"main\" ()
  (let* ((s (small-add (pair-box-a *box*) (pair-box-b *box*)))
         (m (big-mix s))
         (tsum 0))
    (declare (type (unsigned-byte 32) s m tsum))
    (dotimes (i 16)
      (setq tsum (wrap 32 (+ tsum (aref *tls-buf* i)))))
    (host-write-udec s)
    (host-write-string \" \")
    (host-write-udec m)
    (host-write-string \" \")
    (host-write-udec tsum)
    (host-newline))
  nil)
")

execute_process(
    COMMAND ${ctil_cmd} --emit "${OUT}/part_p0.c" --emit-parts 2 ${ctil_cache_args}
        -R ${host_res} ${ctil_prefix} ${CORE} "${OUT}/prog.lisp"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "--emit-parts 2 failed (rc=${rc}):\n${out}\n${err}")
endif()
foreach(f part_shared.h part_p0.c part_p1.c)
    if(NOT EXISTS "${OUT}/${f}")
        message(FATAL_ERROR "missing expected multi-part output: ${OUT}/${f}")
    endif()
endforeach()

file(READ "${OUT}/part_shared.h" sh_text)
file(READ "${OUT}/part_p0.c" p0_text)
file(READ "${OUT}/part_p1.c" p1_text)

if(NOT sh_text MATCHES "static inline [^\n]*small_add[^\n]*;")
    message(FATAL_ERROR "part_shared.h did not declare small_add as static inline")
endif()
if(NOT sh_text MATCHES "static inline [^\n]*pair_box_a[^\n]*;")
    message(FATAL_ERROR "part_shared.h did not declare pair_box_a as static inline")
endif()
if(NOT sh_text MATCHES "extern CTIL_PART_VIS [^\n]*big_mix[^\n]*;")
    message(FATAL_ERROR "part_shared.h did not declare big_mix as extern CTIL_PART_VIS")
endif()
if(sh_text MATCHES "static inline [^\n]*big_mix[^\n]*;")
    message(FATAL_ERROR "part_shared.h unexpectedly declared >256B big_mix as static inline")
endif()
foreach(pt p0_text p1_text)
    if(${pt} MATCHES "CTIL_PART_VIS [^\n]*small_add")
        message(FATAL_ERROR "${pt} unexpectedly emitted out-of-line small_add")
    endif()
    if(${pt} MATCHES "CTIL_PART_VIS [^\n]*pair_box_a")
        message(FATAL_ERROR "${pt} unexpectedly emitted out-of-line pair_box_a")
    endif()
endforeach()

if(NOT sh_text MATCHES "CTIL_TLS_BY_CALL")
    message(FATAL_ERROR "part_shared.h did not gate ctil_tls_addr on CTIL_TLS_BY_CALL")
endif()
if(NOT sh_text MATCHES "ctil_tls_addr" OR NOT p0_text MATCHES "ctil_tls_addr")
    message(FATAL_ERROR "multi-part output missing ctil_tls_addr helper")
endif()

xspe_cc_build("${OUT}/emit_parts_inline${host_exe}"
    FLAGS -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror
          -Wno-unused-variable -Wno-unused-label -Wno-unused-parameter
          -Wno-unused-function -Wno-unused-but-set-variable
          -DCTIL_TLS_BY_CALL=1
          "-I${OUT}" ${cc_prefix} ${host_inc}
    SOURCES "${OUT}/part_p0.c" "${OUT}/part_p1.c" ${host_src}
    LINK ${host_libs})
execute_process(COMMAND "${OUT}/emit_parts_inline${host_exe}"
    OUTPUT_VARIABLE run_out ERROR_VARIABLE run_err RESULT_VARIABLE run_rc)
if(NOT run_rc EQUAL 0)
    message(FATAL_ERROR "emit_parts_inline exited ${run_rc}: ${run_err}")
endif()
string(REPLACE "\r\n" "\n" run_out_n "${run_out}")
if(NOT run_out_n MATCHES "^42 [0-9]+ 168\n$")
    message(FATAL_ERROR "unexpected runtime output (expected TLS sum 168): '${run_out_n}'")
endif()
