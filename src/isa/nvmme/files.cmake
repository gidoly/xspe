# SPDX-License-Identifier: GPL-3.0-or-later
# NVIDIA's macro unit (nvmme), unifying the 32-bit Maxwell MME (mme, GM20B)
# and the 96-bit Turing+ MME2 (mme2, TU104 / GA10F) as models selected by
# XSPE_NVMME_MODEL. Tests also load XSPE_NVMME_MME and XSPE_NVMME_MME2 directly
# so both hardware generations are checked in every build.

file(GLOB xspe_nvmme_model_files RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(SORT xspe_nvmme_model_files)
set(xspe_nvmme_models)
foreach(_f ${xspe_nvmme_model_files})
    get_filename_component(_name ${_f} NAME_WE)
    list(APPEND xspe_nvmme_models ${_name})
endforeach()

set(XSPE_NVMME_MODEL mme CACHE STRING
    "NVIDIA macro unit model: src/isa/nvmme/model/<model>.lisp (mme, mme2)")
set_property(CACHE XSPE_NVMME_MODEL PROPERTY STRINGS ${xspe_nvmme_models})
if(NOT XSPE_NVMME_MODEL IN_LIST xspe_nvmme_models)
    message(FATAL_ERROR "XSPE_NVMME_MODEL=${XSPE_NVMME_MODEL}: no such model (${xspe_nvmme_models})")
endif()

set(XSPE_NVMME_MME
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/model/mme.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mme-state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mme-insn.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mme-exec.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nvmme.lisp)

set(XSPE_NVMME_MME2
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/model/mme2.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mme2-def.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/mme2-enc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mme2-state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mme2-insn.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mme2-exec.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nvmme.lisp)

string(TOUPPER ${XSPE_NVMME_MODEL} xspe_nvmme_m)
list(APPEND XSPE_LISP ${XSPE_NVMME_${xspe_nvmme_m}})
