# SPDX-License-Identifier: GPL-3.0-or-later
# Direct ctil --cbc / --cbc-native emission, ctil --eval parity, isa.cbc execution,
# and cbcaot AOT native object/executable verification driver (Slice 5).
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../../caches.cmake)

if(NOT CTIL OR NOT OUT_CBC OR NOT PROG OR NOT RUNNER)
    message(FATAL_ERROR "direct_s5_test.cmake: missing required -D arguments")
endif()

# 0. Verify ctil --eval parity on the exact same Lisp program
set(_eval_driver "${OUT_CBC}.eval.lisp")
file(WRITE "${_eval_driver}" "(let ((r (cbc.direct.s5::main))) (unless (= r 5651) (error \"eval parity mismatch: ~D\" r)) (format t \"OK eval r=~D~%\" r))\n")
execute_process(
    COMMAND ${CTIL} --eval ${ctil_cache_args} ${CORE_MIN} "${PROG}" "${_eval_driver}"
    OUTPUT_VARIABLE eval_out
    ERROR_VARIABLE eval_err
    RESULT_VARIABLE eval_rc)
file(REMOVE "${_eval_driver}")
if(NOT eval_rc EQUAL 0)
    message(FATAL_ERROR "ctil --eval parity check failed (rc=${eval_rc}):\n${eval_out}\n${eval_err}")
endif()
if(NOT eval_out MATCHES "OK eval r=5651")
    message(FATAL_ERROR "unexpected ctil --eval output:\n${eval_out}\n${eval_err}")
endif()

# 1. Emit raw CBCEXE04 binary directly from Lisp via ctil --cbc
execute_process(
    COMMAND ${CTIL} --cbc -o "${OUT_CBC}" ${CORE_MIN} "${PROG}"
    OUTPUT_VARIABLE emit_out
    ERROR_VARIABLE emit_err
    RESULT_VARIABLE emit_rc)
if(NOT emit_rc EQUAL 0)
    message(FATAL_ERROR "ctil --cbc failed (rc=${emit_rc}):\n${emit_out}\n${emit_err}")
endif()
if(NOT EXISTS "${OUT_CBC}")
    message(FATAL_ERROR "ctil --cbc did not produce ${OUT_CBC}")
endif()

# 2. Validate CBCEXE04 header and execute through isa.cbc interpreter
execute_process(
    COMMAND ${CTIL} --set "CBC_BIN=${OUT_CBC}" --eval ${ctil_cache_args} ${EVAL_INPUT} "${RUNNER}"
    OUTPUT_VARIABLE run_out
    ERROR_VARIABLE run_err
    RESULT_VARIABLE run_rc)
file(REMOVE "${OUT_CBC}")
if(NOT run_rc EQUAL 0)
    message(FATAL_ERROR "isa.cbc execution of emitted .cbc failed (rc=${run_rc}):\n${run_out}\n${run_err}")
endif()
if(NOT run_out MATCHES "OK cbc-direct-s5 r0=5651 exc=3")
    message(FATAL_ERROR "unexpected isa.cbc output:\n${run_out}\n${run_err}")
endif()

# 3. Emit native-mode CBCEXE04 via ctil --cbc-native and verify cbcaot AOT path
if(OUT_NATIVE_CBC)
    execute_process(
        COMMAND ${CTIL} --cbc-native -o "${OUT_NATIVE_CBC}" ${CORE_MIN} "${PROG}"
        OUTPUT_VARIABLE nemit_out
        ERROR_VARIABLE nemit_err
        RESULT_VARIABLE nemit_rc)
    if(NOT nemit_rc EQUAL 0)
        file(REMOVE "${OUT_NATIVE_CBC}")
        message(FATAL_ERROR "ctil --cbc-native failed (rc=${nemit_rc}):\n${nemit_out}\n${nemit_err}")
    endif()
    if(NOT EXISTS "${OUT_NATIVE_CBC}")
        message(FATAL_ERROR "ctil --cbc-native did not produce ${OUT_NATIVE_CBC}")
    endif()

    if(CBCAOT AND EXISTS "${CBCAOT}")
        if(WIN32)
            set(cbcaot_fmt --format=coff)
            set(aot_exec_out "${OUT_NATIVE_CBC}.exe")
        else()
            set(cbcaot_fmt)
            set(aot_exec_out "${OUT_NATIVE_CBC}.elf")
        endif()
        set(aot_obj_out "${OUT_NATIVE_CBC}.o")

        # 3a. Translate direct-emitted .cbc to native object via cbcaot
        execute_process(
            COMMAND ${CBCAOT} ${cbcaot_fmt} "${OUT_NATIVE_CBC}"
            OUTPUT_FILE "${aot_obj_out}"
            ERROR_VARIABLE aot_err
            RESULT_VARIABLE aot_rc
            TIMEOUT 120)
        if(NOT aot_rc EQUAL 0)
            file(REMOVE "${OUT_NATIVE_CBC}" "${aot_obj_out}")
            message(FATAL_ERROR "cbcaot object emission failed (rc=${aot_rc}):\n${aot_err}")
        endif()
        file(SIZE "${aot_obj_out}" aot_obj_size)
        file(REMOVE "${aot_obj_out}")
        if(aot_obj_size EQUAL 0)
            file(REMOVE "${OUT_NATIVE_CBC}")
            message(FATAL_ERROR "cbcaot produced empty object file")
        endif()

        # 3b. If cbcaot_exe runtime is present, emit & execute standalone native binary
        if(CBCAOT_EXE AND EXISTS "${CBCAOT_EXE}")
            execute_process(
                COMMAND ${CBCAOT} ${cbcaot_fmt} --runtime "${CBCAOT_EXE}" --exec "${aot_exec_out}" "${OUT_NATIVE_CBC}"
                ERROR_VARIABLE exec_err
                RESULT_VARIABLE exec_rc
                TIMEOUT 120)
            if(NOT exec_rc EQUAL 0)
                file(REMOVE "${OUT_NATIVE_CBC}" "${aot_exec_out}")
                message(FATAL_ERROR "cbcaot --exec failed (rc=${exec_rc}):\n${exec_err}")
            endif()
            if(NOT WIN32)
                file(CHMOD "${aot_exec_out}" PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)
            endif()
            execute_process(
                COMMAND "${aot_exec_out}"
                OUTPUT_VARIABLE nrun_out
                ERROR_VARIABLE nrun_err
                RESULT_VARIABLE nrun_rc
                TIMEOUT 120)
            file(REMOVE "${aot_exec_out}")
            # runtime-main.lisp exits with (logand r0 #xFF): (logand 5651 #xFF) = 19
            if(NOT nrun_rc EQUAL 19)
                file(REMOVE "${OUT_NATIVE_CBC}")
                message(FATAL_ERROR "native cbcaot binary returned ${nrun_rc}, expected 19:\n${nrun_out}\n${nrun_err}")
            endif()
        endif()
    endif()
    file(REMOVE "${OUT_NATIVE_CBC}")
endif()

# 4. Negative refusal checks: CBC must cleanly refuse ambiguous/cyclic forms
set(_neg_cases
    "opt_nil_no_sp|(defpackage :cbc.neg.opt (:use :cl :core)) (in-package :cbc.neg.opt) (defun bad-opt (a &optional b) (if b (+ a b) (- a))) (define-entry main \"main\" () (bad-opt 5 0))"
    "logcount_unknown_sgn|(defpackage :cbc.neg.lc (:use :cl :core)) (in-package :cbc.neg.lc) (defun bad-lc (v) (logcount v)) (define-entry main \"main\" () (bad-lc 5))"
    "intlen_unknown_sgn|(defpackage :cbc.neg.il (:use :cl :core)) (in-package :cbc.neg.il) (defun bad-il (v) (integer-length v)) (define-entry main \"main\" () (bad-il 5))"
    "deftype_cycle|(defpackage :cbc.neg.dt (:use :cl :core)) (in-package :cbc.neg.dt) (deftype cyc-a () 'cyc-b) (deftype cyc-b () 'cyc-a) (defun bad-dt (x) (declare (type cyc-a x)) x) (define-entry main \"main\" () (bad-dt 1))")
foreach(_case IN LISTS _neg_cases)
    string(REPLACE "|" ";" _parts "${_case}")
    list(GET _parts 0 _name)
    list(GET _parts 1 _src)
    set(_neg_src "${OUT_CBC}.${_name}.lisp")
    set(_neg_out "${OUT_CBC}.${_name}.cbc")
    file(WRITE "${_neg_src}" "${_src}\n")
    execute_process(
        COMMAND ${CTIL} --cbc -o "${_neg_out}" ${CORE_MIN} "${_neg_src}"
        OUTPUT_VARIABLE _neg_stdout
        ERROR_VARIABLE _neg_stderr
        RESULT_VARIABLE _neg_rc)
    file(REMOVE "${_neg_src}" "${_neg_out}")
    if(_neg_rc EQUAL 0)
        message(FATAL_ERROR "ctil --cbc unexpectedly accepted negative test '${_name}':\n${_neg_stdout}\n${_neg_stderr}")
    endif()
endforeach()
