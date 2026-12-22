# SPDX-License-Identifier: GPL-3.0-or-later
# AMD RDNA (gfx10), the shader ISA of the PS5's and the Xbox Series' GPUs
# (src/isa/rdna/README.md). The state of a wave, the render-target tiling (tile.lisp), the descriptors' formats
# (desc.lisp), the model's encoding
# families and opcode table (gen/fmt-<table>.lisp, gen/<table>.lisp, by
# tools/gcngen --family gfx10 --xml from AMD's machine-readable
# specification), the tails and the classifier (formats.lisp), the decoder (decode.lisp), the encoder
# (encode.lisp), the code object a kernel's dwords are loaded from (elf.lisp), the semantics
# (sem.lisp; gen/sem-<table>.lisp, by tools/gcngen --family gfx10 --sem, where
# the table has them: rdna2's) and, where RDNA is the GPU host's, the HSA runtime's calls (host.lisp).
# XSPE_RDNA_MODEL: the RDNA model the build loads (model/<name>.lisp, a core
# defmodel: what differs between gfx10 GPUs; the families are shared).
# gfx1013 (the PS5's, after AnyPS5) by default where RDNA is a guest, gfx1030 (the RDNA 2 guide; the default
# where RDNA is the ROCm host's ISA alone),
# xbsx (the Xbox Series X and S).
file(GLOB xspe_rdna_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_rdna_models REPLACE "\\.lisp$" "")
# As the ROCm host's ISA (XSPE_GPU=vk-rocm, rocm) of a machine that has no RDNA guest, the model is the host
# GPU's: gfx1030 (RDNA 2). One model a build: a machine whose guest is RDNA (the PS5) cannot take the ROCm
# host yet (src/files.cmake refuses it, naming both).
# The raw AMD host (XSPE_GPU=amdgpu): when XSPE_GPU_MODEL=native, probe sysfs (cmake/costauto.cmake) for a
# supported AMD RDNA GPU (preferring an integrated GPU such as gfx1036 when both an iGPU and a dGPU are present, so
# the desktop's compositor GPU is left alone; otherwise picking the discrete RDNA GPU, e.g. gfx1031 for Navi 2x or
# gfx1201 for RDNA 4, falling back to gfx1036). Under non-native build models, keep the static default gfx1036.
if(XSPE_GPU STREQUAL "amdgpu")
    if(XSPE_GPU_MODEL STREQUAL "native")
        include(${PROJECT_SOURCE_DIR}/cmake/costauto.cmake)
        xspe_rdna_model_native(xspe_rdna_default xspe_rdna_why ${PROJECT_SOURCE_DIR} /sys/bus/pci/devices)
        if(NOT xspe_rdna_model_logged)
            set(xspe_rdna_model_logged TRUE)
            message(STATUS "RDNA model: ${xspe_rdna_default} (${xspe_rdna_why})")
        endif()
    else()
        set(xspe_rdna_default gfx1036)
    endif()
elseif("rdna" IN_LIST XSPE_GPU_ISAS AND NOT "rdna" IN_LIST XSPE_GUESTS)
    set(xspe_rdna_default gfx1030)
else()
    set(xspe_rdna_default gfx1013)
endif()
if(COMMAND xspe_model_key)
    xspe_model_key(XSPE_RDNA_MODEL ${xspe_rdna_default} "RDNA model: src/isa/rdna/model/<model>.lisp")
else()
    set(XSPE_RDNA_MODEL ${xspe_rdna_default} CACHE STRING "RDNA model: src/isa/rdna/model/<model>.lisp")
endif()
set_property(CACHE XSPE_RDNA_MODEL PROPERTY STRINGS ${xspe_rdna_models})
if(NOT XSPE_RDNA_MODEL IN_LIST xspe_rdna_models)
    message(FATAL_ERROR "XSPE_RDNA_MODEL=${XSPE_RDNA_MODEL}: no such model (${xspe_rdna_models})")
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/model/${XSPE_RDNA_MODEL}.lisp
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/defrdna.lisp
    ${CMAKE_CURRENT_LIST_DIR}/tile.lisp
    ${CMAKE_CURRENT_LIST_DIR}/desc.lisp)
# the model's table (its :opcodes): the families (gen/fmt-<table>.lisp), what the hand adds to them (formats.lisp),
# the opcodes (gen/<table>.lisp)
file(STRINGS ${CMAKE_CURRENT_LIST_DIR}/model/${XSPE_RDNA_MODEL}.lisp xspe_rdna_opcodes REGEX ":opcodes :[a-z0-9]+")
string(REGEX REPLACE ".*:opcodes :([a-z0-9]+).*" "\\1" xspe_rdna_opcodes "${xspe_rdna_opcodes}")
foreach(f fmt-${xspe_rdna_opcodes} ${xspe_rdna_opcodes})
    if(NOT EXISTS ${CMAKE_CURRENT_LIST_DIR}/gen/${f}.lisp)
        message(FATAL_ERROR "XSPE_RDNA_MODEL=${XSPE_RDNA_MODEL}: its table :${xspe_rdna_opcodes} has no src/isa/rdna/gen/${f}.lisp")
    endif()
endforeach()
list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/gen/fmt-${xspe_rdna_opcodes}.lisp ${CMAKE_CURRENT_LIST_DIR}/formats.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gen/${xspe_rdna_opcodes}.lisp)
# what the model adds to its table (:opcodes-add (name ...), add/<name>.lisp)
file(STRINGS ${CMAKE_CURRENT_LIST_DIR}/model/${XSPE_RDNA_MODEL}.lisp xspe_rdna_add REGEX ":opcodes-add \\(")
string(REGEX REPLACE ".*:opcodes-add \\(([^)]*)\\).*" "\\1" xspe_rdna_add "${xspe_rdna_add}")
string(REPLACE ":" "" xspe_rdna_add "${xspe_rdna_add}")
separate_arguments(xspe_rdna_add)
foreach(a ${xspe_rdna_add})
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/add/${a}.lisp)
endforeach()
list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/decode.lisp ${CMAKE_CURRENT_LIST_DIR}/encode.lisp
    ${CMAKE_CURRENT_LIST_DIR}/elf.lisp ${CMAKE_CURRENT_LIST_DIR}/sem.lisp)
# the table's semantics and what was not read of them (gen/sem-<table>.lisp, gen/unread-<table>.lisp);
# models whose guide has not been read yet (:rdna3, :rdna4) reuse RDNA 2's ALU semantics (same opcode names
# with renames mapped by rdnaexec.lisp / grvrdna.lisp)
if(EXISTS ${CMAKE_CURRENT_LIST_DIR}/gen/sem-${xspe_rdna_opcodes}.lisp)
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/gen/sem-${xspe_rdna_opcodes}.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gen/unread-${xspe_rdna_opcodes}.lisp)
elseif(EXISTS ${CMAKE_CURRENT_LIST_DIR}/gen/sem-rdna2.lisp)
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/gen/sem-rdna2.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gen/unread-rdna2.lisp)
endif()
list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/definsn.lisp ${CMAKE_CURRENT_LIST_DIR}/rdnaexec.lisp)
# the host layer's family (src/isel/files.cmake): the scalar GPU hosts share the guest view of src/isel/host-gpu.lisp
set(XSPE_ISEL_FAMILY_rdna gpu)
# its pairs' family as a guest: GCN's and RDNA's onto SPIR-V share src/isel/amdspv.lisp and amdspvt.lisp
set(XSPE_ISEL_GUEST_FAMILY_rdna amd)
# the cost model the ROCm host prices its tiles with (cost.lisp; cost/<vendor>/<family>/<chip>.lisp, by
# tools/costgen from ucas: opcodes at their classes' prices). XSPE_RDNA_COST: the chip, navi22 (the RX 6700 XT)
set(XSPE_RDNA_COST amd/rdna2/navi22 CACHE STRING "the RDNA cost model: src/isa/rdna/cost/<vendor>/<family>/<chip>.lisp")
if(NOT EXISTS ${CMAKE_CURRENT_LIST_DIR}/cost/${XSPE_RDNA_COST}.lisp)
    message(FATAL_ERROR "XSPE_RDNA_COST=${XSPE_RDNA_COST}: no src/isa/rdna/cost/${XSPE_RDNA_COST}.lisp")
endif()
list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/cost.lisp ${CMAKE_CURRENT_LIST_DIR}/cost/${XSPE_RDNA_COST}.lisp)
# the ROCm host's combinations (rop.lisp: XSPE_GPU=vk-rocm, rocm); the amdgpu steps (kmd.lisp) and Samsung's sgpu
# (sgpu.lisp, the Xclipse's kernel: amdgpu's interface)
list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/rop.lisp
    ${CMAKE_CURRENT_LIST_DIR}/kmd.lisp ${CMAKE_CURRENT_LIST_DIR}/sgpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pm4.lisp ${CMAKE_CURRENT_LIST_DIR}/gfx.lisp)
# where RDNA is the ROCm host's: the HSA runtime's calls a kit dispatches with (host.lisp; resolute hsa). The raw
# host (XSPE_GPU=amdgpu) has kmd.lisp's steps and the amdgpu resolute instead
if(XSPE_GPU STREQUAL "vk-rocm" OR XSPE_GPU STREQUAL "rocm")
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/host.lisp)
endif()
