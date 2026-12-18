# SPDX-License-Identifier: GPL-3.0-or-later
# Unified NVIDIA SASS shader ISA family (src/isa/nvsass, package :isa.nvsass):
# consolidates Maxwell (sm53), Turing (sm75), Ampere (sm80/sm86/sm87), Ada (sm89),
# Hopper (sm90/sm90a), and Blackwell (sm100..sm121f) as models selected by XSPE_NVSASS_MODEL.
# Tests also load XSPE_NVSASS_<MODEL> and XSPE_NVSASS_ALL_COSTS directly.

file(GLOB xspe_nvsass_model_files RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(SORT xspe_nvsass_model_files)
set(xspe_nvsass_models)
foreach(_f ${xspe_nvsass_model_files})
    get_filename_component(_name ${_f} NAME_WE)
    list(APPEND xspe_nvsass_models ${_name})
endforeach()
set(XSPE_PAIR_MODELS_nvsass ${xspe_nvsass_models})

set(XSPE_NVSASS_MODEL sm86 CACHE STRING
    "NVIDIA SASS shader ISA model: src/isa/nvsass/model/<model>.lisp (sm53, sm75..sm121f)")
set_property(CACHE XSPE_NVSASS_MODEL PROPERTY STRINGS ${xspe_nvsass_models})
if(NOT XSPE_NVSASS_MODEL IN_LIST xspe_nvsass_models)
    message(FATAL_ERROR "XSPE_NVSASS_MODEL=${XSPE_NVSASS_MODEL}: no such model (${xspe_nvsass_models})")
endif()
if(XSPE_NVSASS_MODEL STREQUAL "sm53")
    set(XSPE_PAIR_NAME_nvsass mx)
else()
    set(XSPE_PAIR_NAME_nvsass ${XSPE_NVSASS_MODEL})
endif()

file(GLOB XSPE_NVSASS_ALL_COSTS ${CMAKE_CURRENT_LIST_DIR}/cost/sm*.lisp)
list(SORT XSPE_NVSASS_ALL_COSTS)

file(GLOB XSPE_NVSASS_ALL_SIDL ${CMAKE_CURRENT_LIST_DIR}/gen/sidl-sm*.lisp)
list(SORT XSPE_NVSASS_ALL_SIDL)

set(_xspe_nvsass_sm53_files
    ${CMAKE_CURRENT_LIST_DIR}/sm53-state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sm53-defsm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/sm53-enc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sm53-int.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sm53-ldst.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sm53-fpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sm53-flow.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sm53-io.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sm53-pred.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sm53-tex.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sm53-exec.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sm53-asm.lisp)
set(XSPE_NVSASS_SM53_SURF ${CMAKE_CURRENT_LIST_DIR}/sm53-surf.lisp)

set(_xspe_nvsass_sm86_sem_files
    ${CMAKE_CURRENT_LIST_DIR}/gen/sm86-enc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-int.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-pred.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-io.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-fpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sm86-fpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sm86-fp64.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sm86-fp16.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-ldst.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-tex.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-flow.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-warp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-tensor.lisp)

set(_xspe_nvsass_sm89_sem_files
    ${CMAKE_CURRENT_LIST_DIR}/gen/sm89-enc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-int.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-fpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sm89-fpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-pred.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-io.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-ldst.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-flow.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-warp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-tensor.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sass128-tex.lisp)

foreach(_m ${xspe_nvsass_models})
    string(TOUPPER ${_m} _M)
    set(_files
        ${CMAKE_CURRENT_LIST_DIR}/package.lisp
        ${CMAKE_CURRENT_LIST_DIR}/model/${_m}.lisp)
    if(_m STREQUAL "sm53")
        list(APPEND _files ${_xspe_nvsass_sm53_files})
    else()
        list(APPEND _files
            ${CMAKE_CURRENT_LIST_DIR}/sass128-state.lisp
            ${CMAKE_CURRENT_LIST_DIR}/sass128-defsm.lisp)
        if(_m STREQUAL "sm86")
            list(APPEND _files ${_xspe_nvsass_sm86_sem_files})
        elseif(_m STREQUAL "sm89")
            list(APPEND _files ${_xspe_nvsass_sm89_sem_files})
        endif()
        list(APPEND _files
            ${CMAKE_CURRENT_LIST_DIR}/sass128-exec.lisp
            ${CMAKE_CURRENT_LIST_DIR}/sass128-asm.lisp
            ${CMAKE_CURRENT_LIST_DIR}/sass128-host.lisp)
        if(_m STREQUAL "sm89")
            list(APPEND _files ${CMAKE_CURRENT_LIST_DIR}/sm89-enc.lisp)
        endif()
    endif()
    file(STRINGS ${CMAKE_CURRENT_LIST_DIR}/model/${_m}.lisp _cm_line REGEX ":cost-model nvsass-sm[0-9]+")
    if(_cm_line)
        string(REGEX REPLACE ".*:cost-model nvsass-(sm[0-9]+).*" "\\1" _cm_file "${_cm_line}")
        if(EXISTS ${CMAKE_CURRENT_LIST_DIR}/cost/${_cm_file}.lisp)
            list(APPEND _files ${CMAKE_CURRENT_LIST_DIR}/cost/${_cm_file}.lisp)
        endif()
    elseif(EXISTS ${CMAKE_CURRENT_LIST_DIR}/cost/${_m}.lisp)
        list(APPEND _files ${CMAKE_CURRENT_LIST_DIR}/cost/${_m}.lisp)
    endif()
    list(APPEND _files ${CMAKE_CURRENT_LIST_DIR}/cost.lisp)
    list(APPEND _files ${CMAKE_CURRENT_LIST_DIR}/sidl.lisp)
    if(_cm_line AND EXISTS ${CMAKE_CURRENT_LIST_DIR}/gen/sidl-${_cm_file}.lisp)
        list(APPEND _files ${CMAKE_CURRENT_LIST_DIR}/gen/sidl-${_cm_file}.lisp)
    endif()
    if(NOT _m STREQUAL "sm53")
        list(APPEND _files ${CMAKE_CURRENT_LIST_DIR}/sidl-isa.lisp)
    endif()
    set(XSPE_NVSASS_${_M} ${_files})
endforeach()

string(TOUPPER ${XSPE_NVSASS_MODEL} xspe_nvsass_m)
list(APPEND XSPE_LISP ${XSPE_NVSASS_${xspe_nvsass_m}})
