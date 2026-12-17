# SPDX-License-Identifier: GPL-3.0-or-later
# Unified NVIDIA SASS shader ISA family (src/isa/nvsass, package :isa.nvsass):
# consolidates Maxwell (sm53), Ampere (sm86), Ada Lovelace (sm89), and future
# DocumentSASS SM architectures as models selected by XSPE_NVSASS_MODEL.
# Tests also load XSPE_NVSASS_SM53, XSPE_NVSASS_SM86, and XSPE_NVSASS_SM89 directly.

file(GLOB xspe_nvsass_model_files RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(SORT xspe_nvsass_model_files)
set(xspe_nvsass_models)
foreach(_f ${xspe_nvsass_model_files})
    get_filename_component(_name ${_f} NAME_WE)
    list(APPEND xspe_nvsass_models ${_name})
endforeach()

set(XSPE_NVSASS_MODEL sm86 CACHE STRING
    "NVIDIA SASS shader ISA model: src/isa/nvsass/model/<model>.lisp (sm53, sm86, sm89)")
set_property(CACHE XSPE_NVSASS_MODEL PROPERTY STRINGS ${xspe_nvsass_models})
if(NOT XSPE_NVSASS_MODEL IN_LIST xspe_nvsass_models)
    message(FATAL_ERROR "XSPE_NVSASS_MODEL=${XSPE_NVSASS_MODEL}: no such model (${xspe_nvsass_models})")
endif()

foreach(_m ${xspe_nvsass_models})
    string(TOUPPER ${_m} _M)
    set(_files
        ${CMAKE_CURRENT_LIST_DIR}/package.lisp
        ${CMAKE_CURRENT_LIST_DIR}/model/${_m}.lisp)
    if(EXISTS ${CMAKE_CURRENT_LIST_DIR}/cost/${_m}.lisp)
        list(APPEND _files ${CMAKE_CURRENT_LIST_DIR}/cost/${_m}.lisp)
    endif()
    list(APPEND _files ${CMAKE_CURRENT_LIST_DIR}/cost.lisp)
    set(XSPE_NVSASS_${_M} ${_files})
endforeach()

string(TOUPPER ${XSPE_NVSASS_MODEL} xspe_nvsass_m)
list(APPEND XSPE_LISP ${XSPE_NVSASS_${xspe_nvsass_m}})
