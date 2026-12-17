# SPDX-License-Identifier: GPL-3.0-or-later
# NVIDIA Maxwell/Ampere GPU (src/isa/sm53/README.md, docs/a64-from-sail.md):
# SM53 shaders (encodings from ScarletNX's Sail and decode file in gen/enc.lisp,
# semantics, executor, assembler), plus the GPU as its host sees it: the GPFIFO
# and pushbuffer formats, the GPU's address space, the host1x syncpoints and
# channels' numbers, the channels' puller, and the engines' methods (3D with
# its macro unit (src/isa/nvmme, model mme or mme2); compute, inline to memory, 2D,
# copy). dispatch.lisp comes after every file that defines methods.
# gen/stubs.lisp is not loaded: it is the scaffold the semantics are copied from.
#
# XSPE_SM53_MODEL: the GPU model the build loads (model/<name>.lisp, a core
# defmodel): gm20b (the Switch's, the default) or ga10f (the Switch 2's
# Ampere; src/sys/ounce/machine.cmake sets it). The model names its class
# tables (:methods, gen/<name>.lisp), its compute launch descriptor (:qmd,
# gen/<name>.lisp) and the 3D engine's macro unit (:macro, macro-<name>.lisp:
# mme, the GM20B's on src/isa/nvmme (model mme), or mme2, the GA10F's on src/isa/nvmme (model mme2); the
# build loads that ISA before this one); the other files are every model's.
# XSPE_SM53_GM20B and XSPE_SM53_GA10F are each model's files, whatever the build
# loads: a test names the model it is written for.
set(XSPE_PAIR_NAME_sm53 mx)
file(GLOB xspe_sm53_models RELATIVE ${PROJECT_SOURCE_DIR}/src/dev/gpu/nvgpu/model ${PROJECT_SOURCE_DIR}/src/dev/gpu/nvgpu/model/*.lisp)
list(TRANSFORM xspe_sm53_models REPLACE "\\.lisp$" "")
if(DEFINED XSPE_SM53_MODEL AND NOT DEFINED CACHE{XSPE_SM53_MODEL})
    set(XSPE_SM53_MODEL ${XSPE_SM53_MODEL} CACHE STRING "SM53/Maxwell GPU model: src/dev/gpu/nvgpu/model/<model>.lisp (gm20b, ga10f)")
endif()
set(XSPE_SM53_MODEL gm20b CACHE STRING "SM53/Maxwell GPU model: src/dev/gpu/nvgpu/model/<model>.lisp (gm20b, ga10f)")
set_property(CACHE XSPE_SM53_MODEL PROPERTY STRINGS ${xspe_sm53_models})
if(NOT XSPE_SM53_MODEL IN_LIST xspe_sm53_models)
    message(FATAL_ERROR "XSPE_SM53_MODEL=${XSPE_SM53_MODEL}: no such model (${xspe_sm53_models})")
endif()
set(_xspe_sm53_saved ${XSPE_LISP})
include(${PROJECT_SOURCE_DIR}/src/dev/gpu/nvgpu/files.cmake)
set(XSPE_LISP ${_xspe_sm53_saved})
set(XSPE_SM53_ISA
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/defsm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/enc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/int.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ldst.lisp
    ${CMAKE_CURRENT_LIST_DIR}/fpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/flow.lisp
    ${CMAKE_CURRENT_LIST_DIR}/io.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pred.lisp
    ${CMAKE_CURRENT_LIST_DIR}/tex.lisp
    ${CMAKE_CURRENT_LIST_DIR}/exec.lisp
    ${CMAKE_CURRENT_LIST_DIR}/asm.lisp)
foreach(m ${xspe_sm53_models})
    # the model's tables: its :methods and :qmd (gen/<name>.lisp)
    foreach(p methods qmd macro)
        file(STRINGS ${PROJECT_SOURCE_DIR}/src/dev/gpu/nvgpu/model/${m}.lisp xspe_mx_${p} REGEX ":${p} :[a-z0-9]+")
        # the first match (a table can have the key's name, :methods :methods)
        string(REGEX MATCH ":${p} :[a-z0-9]+" xspe_mx_${p} "${xspe_mx_${p}}")
        string(REPLACE ":${p} :" "" xspe_mx_${p} "${xspe_mx_${p}}")
        if(p STREQUAL "macro")
            set(f macro-${xspe_mx_${p}}.lisp)
        else()
            set(f gen/${xspe_mx_${p}}.lisp)
        endif()
        if(NOT xspe_mx_${p} OR NOT EXISTS ${CMAKE_CURRENT_LIST_DIR}/${f})
            message(FATAL_ERROR "the SM53 GPU model ${m} names :${p} ${f}, which is not there")
        endif()
    endforeach()
    string(TOUPPER ${m} M)
    set(XSPE_SM53_ENGINE_${M}
        ${XSPE_DEV_GPU_NVGPU_${M}}
        ${CMAKE_CURRENT_LIST_DIR}/nvgpu-use.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gen/gmmu.lisp
        ${CMAKE_CURRENT_LIST_DIR}/mmu.lisp
        ${CMAKE_CURRENT_LIST_DIR}/fmtdef.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gen/formats.lisp
        ${CMAKE_CURRENT_LIST_DIR}/format.lisp
        ${CMAKE_CURRENT_LIST_DIR}/puller.lisp
        ${CMAKE_CURRENT_LIST_DIR}/regs.lisp
        ${CMAKE_CURRENT_LIST_DIR}/defmx.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gen/${xspe_mx_methods}.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gen/${xspe_mx_qmd}.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gen/tex.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gen/sph.lisp
        ${CMAKE_CURRENT_LIST_DIR}/fmtgfx.lisp
        ${CMAKE_CURRENT_LIST_DIR}/upload.lisp
        ${CMAKE_CURRENT_LIST_DIR}/m3d.lisp
        ${CMAKE_CURRENT_LIST_DIR}/macro-${xspe_mx_macro}.lisp
        ${CMAKE_CURRENT_LIST_DIR}/cbuf.lisp
        ${CMAKE_CURRENT_LIST_DIR}/draw.lisp
        ${CMAKE_CURRENT_LIST_DIR}/report.lisp
        ${CMAKE_CURRENT_LIST_DIR}/tic.lisp
        ${CMAKE_CURRENT_LIST_DIR}/sph.lisp
        ${CMAKE_CURRENT_LIST_DIR}/blit.lisp
        ${CMAKE_CURRENT_LIST_DIR}/compute.lisp
        ${CMAKE_CURRENT_LIST_DIR}/surf.lisp
        ${CMAKE_CURRENT_LIST_DIR}/dma.lisp
        ${CMAKE_CURRENT_LIST_DIR}/dispatch.lisp)
    set(XSPE_SM53_${M} ${XSPE_SM53_ISA} ${XSPE_SM53_ENGINE_${M}})
endforeach()
string(TOUPPER ${XSPE_SM53_MODEL} M)
# the model's macro unit is a model of nvmme, which the machine loads before this one
file(STRINGS ${PROJECT_SOURCE_DIR}/src/dev/gpu/nvgpu/model/${XSPE_SM53_MODEL}.lisp xspe_mx_macro REGEX ":macro :[a-z0-9]+")
string(REGEX REPLACE ".*:macro :([a-z0-9]+).*" "\\1" xspe_mx_macro "${xspe_mx_macro}")
if("sm53" IN_LIST XSPE_GUESTS)
    list(FIND XSPE_GUESTS sm53 xspe_sm53_at)
    list(FIND XSPE_GUESTS nvmme xspe_macro_at)
    if(xspe_macro_at LESS 0 OR xspe_macro_at GREATER xspe_sm53_at)
        message(FATAL_ERROR "the SM53 GPU model ${XSPE_SM53_MODEL} runs its macros on src/isa/nvmme (${xspe_mx_macro}): "
            "XSPE_GUESTS (${XSPE_GUESTS}) must have nvmme before sm53")
    endif()
    if(NOT XSPE_NVMME_MODEL STREQUAL xspe_mx_macro)
        message(FATAL_ERROR "the SM53 GPU model ${XSPE_SM53_MODEL} requires XSPE_NVMME_MODEL=${xspe_mx_macro} "
            "(got ${XSPE_NVMME_MODEL})")
    endif()
endif()
list(APPEND XSPE_LISP ${XSPE_SM53_${M}})
