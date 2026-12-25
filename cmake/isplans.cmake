# SPDX-License-Identifier: GPL-3.0-or-later
# isplans.cmake: a pair's instruction selection plans, searched once per
# build (they depend only on the descriptions, the cost model and the build
# CPU) and written as Lisp that the kit's lowering loads instead of
# searching again (src/isel/pair.lisp, DEFINE-PAIR-PLANS).
#
#   cmake -DCTIL=ctil ("-DINPUT=files..." | -DINPUT_RSP=<file>) (-DSCRIPT=<file> | "-DFORM=(dump-pair-plans \"ppcx86\")") -DOUT=<file>
#       [-DWORKERS=n] [-DCACHE=<folder> [-DCACHE_MAX=<MiB>]] -P isplans.cmake
#
#   Bulk mode (multiple plan files produced in a single ctil process, sharing startup, loaded base files,
#   worker pool, and GPU session, while keeping ctil --cache intact via framed stdout):
#   cmake -DCTIL=ctil [-DBASE="shared files..."] -DBULK=<manifest> [-DWORKERS=n] [-DCACHE=...] -P isplans.cmake
#   The manifest's files are ones ctil is started with, never LOAD forms of a driver: a form that names a file
#   holds the tree's path in its bytes, which are in the keys of the run cache and of the search cache, and
#   no other tree would find the run or a plan of it (tests/ctil/bulkcache.cmake).
#
# FORM: one form of the ISEL package that prints the file (cmake/pairplans.cmake), in place of a SCRIPT that
# holds it.
#
# WORKERS: the worker processes of the search (ctil --workers, docs/ctil.md).
# CACHE: ctil's run cache (cmake/ctilcache.cmake): a run that read the same before gives the file, and
# nothing is searched; ctil says on stderr which it was.
cmake_minimum_required(VERSION 3.28)
# ctil's options from the test (-DCTIL_OPTS=@<file>, tests/CMakeLists.txt): ctil reads no environment variable
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
if(NOT DEFINED CTIL)
    message(FATAL_ERROR "isplans.cmake: -DCTIL=... is required")
endif()
string(RANDOM LENGTH 8 _isplans_tag)
set(cache)
if(DEFINED WORKERS)
    set(cache --workers ${WORKERS})
endif()
if(DEFINED CACHE)
    list(APPEND cache --cache ${CACHE})
    if(DEFINED CACHE_MAX)
        list(APPEND cache --cache-max ${CACHE_MAX})
    endif()
endif()
include(${CMAKE_CURRENT_LIST_DIR}/rsp.cmake)

# a section's own Lisp: its marks on stdout and its form, in a file whose name and bytes are the same in every
# tree and at every run, so that ctil --cache has the same key for them. Its CL symbols are qualified: *PACKAGE*
# is whatever the files before it left
function(_xspe_bulk_part path text)
    set(_old "")
    if(EXISTS "${path}")
        file(READ "${path}" _old)
    endif()
    if(NOT _old STREQUAL "${text}")
        file(WRITE "${path}" "${text}")
    endif()
endfunction()

if(DEFINED BULK)
    if(NOT EXISTS "${BULK}")
        message(FATAL_ERROR "isplans.cmake: bulk manifest '${BULK}' does not exist")
    endif()
    file(READ "${BULK}" _raw)
    string(REPLACE "\r\n" "\n" _raw "${_raw}")
    string(REPLACE ";" "__XSPE_BULK_SEMI__" _raw "${_raw}")
    string(REPLACE "\n" ";" _lines "${_raw}")

    # what ctil loads, in order: BASE, then each section's files (one loaded already is not loaded again, a
    # RELOAD one is), its begin mark, its script or form, and its end mark
    set(_loaded_files ${BASE})

    set(_outs)
    set(_sec_idx 0)
    set(_in_sec OFF)
    set(_cur_out "")
    set(_cur_script "")
    set(_cur_form "")
    foreach(_ln IN LISTS _lines)
        string(REPLACE "__XSPE_BULK_SEMI__" ";" _ln "${_ln}")
        if(_ln STREQUAL "")
            continue()
        endif()
        if(_ln MATCHES "^OUT\\|(.*)$")
            set(_in_sec ON)
            set(_cur_out "${CMAKE_MATCH_1}")
            set(_cur_script "")
            set(_cur_form "")
        elseif(_ln MATCHES "^LOAD\\|(.*)$")
            set(_lp "${CMAKE_MATCH_1}")
            if(NOT "${_lp}" IN_LIST _loaded_files)
                list(APPEND _loaded_files "${_lp}")
            endif()
        elseif(_ln MATCHES "^RELOAD\\|(.*)$")
            list(APPEND _loaded_files "${CMAKE_MATCH_1}")
        elseif(_ln MATCHES "^SCRIPT\\|(.*)$")
            set(_cur_script "${CMAKE_MATCH_1}")
        elseif(_ln MATCHES "^FORM\\|(.*)$")
            set(_cur_form "${CMAKE_MATCH_1}")
        elseif(_ln STREQUAL "END")
            if(NOT _in_sec OR _cur_out STREQUAL "" OR (_cur_script STREQUAL "" AND _cur_form STREQUAL ""))
                message(FATAL_ERROR "isplans.cmake: malformed section ${_sec_idx} in ${BULK}")
            endif()
            list(APPEND _outs "${_cur_out}")
            set(_begin "(common-lisp:fresh-line)\n(common-lisp:format common-lisp:t \";;;; ===XSPE-BULK-BEGIN:${_sec_idx}===~%\")\n")
            set(_end "(common-lisp:fresh-line)\n(common-lisp:format common-lisp:t \";;;; ===XSPE-BULK-END:${_sec_idx}===~%\")\n")
            if(_cur_form STREQUAL "")
                _xspe_bulk_part("${BULK}.${_sec_idx}.begin.lisp" "${_begin}")
                _xspe_bulk_part("${BULK}.${_sec_idx}.end.lisp" "${_end}")
                list(APPEND _loaded_files "${BULK}.${_sec_idx}.begin.lisp" "${_cur_script}"
                    "${BULK}.${_sec_idx}.end.lisp")
            else()
                _xspe_bulk_part("${BULK}.${_sec_idx}.lisp" "${_begin}(common-lisp:in-package :isel)\n${_cur_form}\n${_end}")
                list(APPEND _loaded_files "${BULK}.${_sec_idx}.lisp")
            endif()
            math(EXPR _sec_idx "${_sec_idx} + 1")
            set(_in_sec OFF)
        else()
            message(FATAL_ERROR "isplans.cmake: unknown bulk directive '${_ln}' in ${BULK}")
        endif()
    endforeach()

    if(_sec_idx EQUAL 0)
        message(FATAL_ERROR "isplans.cmake: bulk manifest '${BULK}' has no sections")
    endif()

    set(_isplans_rsp "${BULK}.${_isplans_tag}.rsp")
    set(_isplans_tmp "${BULK}.${_isplans_tag}.tmp")
    xspe_write_rsp(${_isplans_rsp} ${_loaded_files})
    execute_process(COMMAND ${CTIL} --eval ${cache} @${_isplans_rsp}
        OUTPUT_FILE ${_isplans_tmp} RESULT_VARIABLE rc ERROR_VARIABLE err)
    file(REMOVE ${_isplans_rsp})
    if(NOT rc EQUAL 0)
        file(REMOVE ${_isplans_tmp})
        message(FATAL_ERROR "isplans (bulk): ctil failed: ${err}")
    endif()
    if(err)
        message(STATUS "${err}")
    endif()

    file(READ "${_isplans_tmp}" _rest)
    file(REMOVE "${_isplans_tmp}")
    string(REPLACE "\r\n" "\n" _rest "${_rest}")
    set(_i 0)
    foreach(_out IN LISTS _outs)
        set(_bmark ";;;; ===XSPE-BULK-BEGIN:${_i}===\n")
        set(_emark ";;;; ===XSPE-BULK-END:${_i}===\n")
        string(LENGTH "${_bmark}" _blen)
        string(LENGTH "${_emark}" _elen)
        string(FIND "${_rest}" "${_bmark}" _bpos)
        if(_bpos LESS 0)
            message(FATAL_ERROR "isplans (bulk): missing begin marker for section ${_i} (${_out})")
        endif()
        math(EXPR _after_b "${_bpos} + ${_blen}")
        string(SUBSTRING "${_rest}" ${_after_b} -1 _rest)
        string(FIND "${_rest}" "${_emark}" _epos)
        if(_epos LESS 0)
            message(FATAL_ERROR "isplans (bulk): missing end marker for section ${_i} (${_out})")
        endif()
        string(SUBSTRING "${_rest}" 0 ${_epos} _body)
        math(EXPR _after_e "${_epos} + ${_elen}")
        string(SUBSTRING "${_rest}" ${_after_e} -1 _rest)
        set(_part_tmp "${_out}.${_isplans_tag}.tmp")
        file(WRITE "${_part_tmp}" "${_body}")
        file(COPY_FILE "${_part_tmp}" "${_out}" ONLY_IF_DIFFERENT)
        file(REMOVE "${_part_tmp}")
        math(EXPR _i "${_i} + 1")
    endforeach()
    return()
endif()

if(DEFINED INPUT_RSP)
    if(NOT EXISTS "${INPUT_RSP}")
        message(FATAL_ERROR "isplans.cmake: INPUT_RSP '${INPUT_RSP}' does not exist")
    endif()
elseif(NOT DEFINED INPUT)
    message(FATAL_ERROR "isplans.cmake: -DINPUT=... or -DINPUT_RSP=... is required")
endif()
if(NOT DEFINED OUT)
    message(FATAL_ERROR "isplans.cmake: -DOUT=... is required")
endif()
if(DEFINED FORM)
    # the file's name is in the run's key: the tag, which keeps two runs of one rule apart, is its folder's
    set(SCRIPT ${OUT}.${_isplans_tag}/form.lisp)
    file(WRITE ${SCRIPT} "(in-package :isel)\n${FORM}\n")
elseif(NOT DEFINED SCRIPT)
    message(FATAL_ERROR "isplans.cmake: -DSCRIPT=... or -DFORM=... is required")
endif()
set(_isplans_tmp ${OUT}.${_isplans_tag}.tmp)
if(DEFINED INPUT_RSP)
    execute_process(COMMAND ${CTIL} --eval ${cache} @${INPUT_RSP} ${SCRIPT}
        OUTPUT_FILE ${_isplans_tmp} RESULT_VARIABLE rc ERROR_VARIABLE err)
else()
    set(_isplans_rsp ${OUT}.${_isplans_tag}.rsp)
    xspe_write_rsp(${_isplans_rsp} ${INPUT} ${SCRIPT})
    execute_process(COMMAND ${CTIL} --eval ${cache} @${_isplans_rsp}
        OUTPUT_FILE ${_isplans_tmp} RESULT_VARIABLE rc ERROR_VARIABLE err)
    file(REMOVE ${_isplans_rsp})
endif()
if(DEFINED FORM)
    file(REMOVE_RECURSE ${OUT}.${_isplans_tag})
endif()
if(NOT rc EQUAL 0)
    file(REMOVE ${_isplans_tmp})
    message(FATAL_ERROR "isplans: ctil failed: ${err}")
endif()
if(err)
    message(STATUS "${err}")
endif()
file(COPY_FILE ${_isplans_tmp} ${OUT} ONLY_IF_DIFFERENT)
file(REMOVE ${_isplans_tmp})
