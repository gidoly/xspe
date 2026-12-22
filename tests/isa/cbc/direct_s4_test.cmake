# SPDX-License-Identifier: GPL-3.0-or-later
# Direct ctil --cbc / --cbc-native emission, isa.cbc execution, and cbcaot AOT
# native object/executable verification driver (Slice 4).
cmake_minimum_required(VERSION 3.28)

if(NOT CTIL OR NOT OUT_CBC OR NOT PROG OR NOT RUNNER)
    message(FATAL_ERROR "direct_s4_test.cmake: missing required -D arguments")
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
    COMMAND ${CTIL} --set "CBC_BIN=${OUT_CBC}" --eval ${EVAL_INPUT} "${RUNNER}"
    OUTPUT_VARIABLE run_out
    ERROR_VARIABLE run_err
    RESULT_VARIABLE run_rc)
file(REMOVE "${OUT_CBC}")
if(NOT run_rc EQUAL 0)
    message(FATAL_ERROR "isa.cbc execution of emitted .cbc failed (rc=${run_rc}):\n${run_out}\n${run_err}")
endif()
if(NOT run_out MATCHES "OK cbc-direct-s4 r0=1020 exc=3")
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
            # runtime-main.lisp exits with (logand r0 #xFF): (logand 1020 #xFF) = 252
            if(NOT nrun_rc EQUAL 252)
                file(REMOVE "${OUT_NATIVE_CBC}")
                message(FATAL_ERROR "native cbcaot binary returned ${nrun_rc}, expected 252:\n${nrun_out}\n${nrun_err}")
            endif()
        endif()
    endif()
    file(REMOVE "${OUT_NATIVE_CBC}")
endif()
