# SPDX-License-Identifier: GPL-3.0-or-later
# Phase 1.5 PR 3 GPU dispatcher test (works identically on GPU and nogpu builds):
#   1. Evaluates tests/isel/gpudispatch.lisp (gpuslot split, plancore +PLNK-GPU+, grvcover CPU==GPU parity).
#   2. Emits C via ctil --emit with plng-gpu-cal enabled vs disabled, verifying CTIL_GPU_FOR vs CPU default.
cmake_minimum_required(VERSION 3.28)
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})

execute_process(COMMAND ${CTIL} --eval ${ctil_cache_args} ${INPUT}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
message("${out}${err}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "gpudispatch eval failed (${rc}): ${out}${err}")
endif()

file(WRITE ${OUT}/loop_gpu.lisp
"(in-package :core)
(isel::plng-gpu-cal 1 22000000000 50000 0 2000000)
(declaim (type (simple-array (unsigned-byte 32) (100000)) *gd-out*))
(defvar *gd-out* (make-array 100000 :element-type '(unsigned-byte 32) :initial-element 0))
(define-entry main \"main\" ()
  (dotimes (i 100000)
    (declare (independent))
    (let ((x (+ i 1)))
      (declare (type (unsigned-byte 32) x))
      (dotimes (r 64) (setq x (logand (+ (* x 2654435761) r) #xFFFFFFFF)))
      (setf (aref *gd-out* i) x)))
  (aref *gd-out* 0))
")

file(WRITE ${OUT}/loop_cpu.lisp
"(in-package :core)
(isel::plng-gpu-cal 0 0 0 0 0)
(declaim (type (simple-array (unsigned-byte 32) (100000)) *gd-out*))
(defvar *gd-out* (make-array 100000 :element-type '(unsigned-byte 32) :initial-element 0))
(define-entry main \"main\" ()
  (dotimes (i 100000)
    (declare (independent))
    (let ((x (+ i 1)))
      (declare (type (unsigned-byte 32) x))
      (dotimes (r 64) (setq x (logand (+ (* x 2654435761) r) #xFFFFFFFF)))
      (setf (aref *gd-out* i) x)))
  (aref *gd-out* 0))
")

execute_process(COMMAND ${CTIL} --emit ${OUT}/loop_gpu.c ${ctil_cache_args} ${CORE} ${MODEL} ${POOL} ${ISEL_PKG} ${PLANCORE} ${OUT}/loop_gpu.lisp
    OUTPUT_VARIABLE out2 ERROR_VARIABLE err2 RESULT_VARIABLE rc2)
if(NOT rc2 EQUAL 0)
    message(FATAL_ERROR "gpudispatch emit (gpu) failed (${rc2}): ${out2}${err2}")
endif()
file(READ ${OUT}/loop_gpu.c c_gpu)
string(REGEX REPLACE "#define CTIL_GPU_FOR[^\n]*" "" c_gpu_body "${c_gpu}")
if(NOT c_gpu_body MATCHES "CTIL_GPU_FOR\\(")
    message(FATAL_ERROR "expected CTIL_GPU_FOR call in calibrated GPU-lowered C")
endif()

execute_process(COMMAND ${CTIL} --emit ${OUT}/loop_cpu.c ${ctil_cache_args} ${CORE} ${MODEL} ${POOL} ${ISEL_PKG} ${PLANCORE} ${OUT}/loop_cpu.lisp
    OUTPUT_VARIABLE out3 ERROR_VARIABLE err3 RESULT_VARIABLE rc3)
if(NOT rc3 EQUAL 0)
    message(FATAL_ERROR "gpudispatch emit (cpu) failed (${rc3}): ${out3}${err3}")
endif()
file(READ ${OUT}/loop_cpu.c c_cpu)
string(REGEX REPLACE "#define CTIL_GPU_FOR[^\n]*" "" c_cpu_body "${c_cpu}")
if(c_cpu_body MATCHES "CTIL_GPU_FOR\\(")
    message(FATAL_ERROR "unexpected CTIL_GPU_FOR call in uncalibrated CPU-default C")
endif()
