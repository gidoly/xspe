# SPDX-License-Identifier: GPL-3.0-or-later
# XSPE_RDNA_MODEL native auto-detection (cmake/costauto.cmake): PCI deviceID -> RDNA model and sysfs probing
# (single discrete GPU, integrated + discrete desktop preferring integrated, RDNA 4, non-AMD fallback).
# cmake -DSRC=<source tree> -DOUT=<scratch dir> -P modelauto.cmake
cmake_minimum_required(VERSION 3.28)
include(${SRC}/cmake/costauto.cmake)
set(failed "")

# 1. Direct PCI ID -> RDNA model mapping (src/isa/vk/gpus.lisp)
foreach(c
    "4098;29663;gfx1031;0"  # 1002:73df Navi 22 (RX 6700 XT) -> AMDGPU_FAMILY_NV (143)
    "4098;29631;gfx1031;0"  # 1002:73bf Navi 21 (RX 6800/6900 XT) -> AMDGPU_FAMILY_NV (143)
    "4098;29695;gfx1031;0"  # 1002:73ff Navi 23 (RX 6600/6600 XT) -> AMDGPU_FAMILY_NV (143)
    "4098;29759;gfx1031;0"  # 1002:743f Navi 24 (RX 6400/6500 XT) -> AMDGPU_FAMILY_NV (143)
    "4098;5173;gfx1033;1"   # 1002:1435 Van Gogh / Sephiroth (Steam Deck) -> AMDGPU_FAMILY_VGH (144)
    "4098;5056;gfx1036;1"   # 1002:13c0 Granite Ridge (Radeon 610M) -> AMDGPU_FAMILY_GC_10_3_6 (149)
    "4098;5710;gfx1036;1"   # 1002:164e Raphael -> AMDGPU_FAMILY_GC_10_3_6 (149)
    "4098;5761;gfx1030;1"   # 1002:1681 Rembrandt (Radeon 680M) -> generic RDNA 2
    "4098;29772;gfx1100;0"  # 1002:744c Navi 31 (RX 7900 XT) -> AMDGPU_FAMILY_GC_11_0_0 (145)
    "4098;29822;gfx1100;0"  # 1002:747e Navi 32 (RX 7800 XT) -> AMDGPU_FAMILY_GC_11_0_0 (145)
    "4098;30096;gfx1201;0"  # 1002:7590 Navi 44 (RX 9060 XT) -> AMDGPU_FAMILY_GC_12_0_0 (152)
    "4098;30032;gfx1201;0"  # 1002:7550 Navi 48 (RX 9070 XT) -> AMDGPU_FAMILY_GC_12_0_0 (152)
    "4098;5607;gfx90c;1"    # 1002:15e7 Renoir / Barcelo (Vega 8, GCN 5.1) -> AMDGPU_FAMILY_RV (142)
    "4098;5592;gfx902;1"    # 1002:15d8 Picasso (Vega 8, GCN 5.0) -> AMDGPU_FAMILY_RV (142)
    "4098;5597;gfx902;1"    # 1002:15dd Raven Ridge (Vega 8, GCN 5.0) -> AMDGPU_FAMILY_RV (142)
    "4098;26751;;0"         # 1002:687f Vega 10 (no raw amdgpu model yet) -> ""
    "4318;9860;;0"          # 10de:2684 NVIDIA AD102 -> ""
)
    list(GET c 0 vid)
    list(GET c 1 did)
    list(GET c 2 want_m)
    list(GET c 3 want_sh)
    xspe_rdna_model_for(got_m got_w "${vid}" "${did}" ${SRC} got_sh)
    message(STATUS "rdna_for ${vid}:${did} -> '${got_m}' shared=${got_sh} (${got_w})")
    if(NOT got_m STREQUAL want_m OR NOT got_sh STREQUAL want_sh)
        string(APPEND failed "\n  ${vid}:${did}: got '${got_m}' shared=${got_sh} (${got_w}), want '${want_m}' shared=${want_sh}")
    endif()
endforeach()

# 2. Synthetic sysfs probing (xspe_rdna_model_native)
function(make_pci root addr cls vid did)
    file(MAKE_DIRECTORY "${root}/${addr}")
    file(WRITE "${root}/${addr}/class" "${cls}\n")
    file(WRITE "${root}/${addr}/vendor" "${vid}\n")
    file(WRITE "${root}/${addr}/device" "${did}\n")
endfunction()

file(REMOVE_RECURSE "${OUT}")

# Case A: single discrete Navi 22 (RX 6700 XT) -> gfx1031
set(s_navi22 "${OUT}/navi22")
make_pci("${s_navi22}" "0000:03:00.0" "0x030000" "0x1002" "0x73df")
xspe_rdna_model_native(m w ${SRC} "${s_navi22}")
message(STATUS "sysfs navi22 -> ${m} (${w})")
if(NOT m STREQUAL "gfx1031")
    string(APPEND failed "\n  sysfs navi22: got ${m} (${w}), want gfx1031")
endif()

# Case B: discrete RDNA 4 + integrated Raphael iGPU -> prefers integrated gfx1036
set(s_dual "${OUT}/dual")
make_pci("${s_dual}" "0000:03:00.0" "0x030000" "0x1002" "0x7590")
make_pci("${s_dual}" "0000:10:00.0" "0x030000" "0x1002" "0x13c0")
xspe_rdna_model_native(m w ${SRC} "${s_dual}")
message(STATUS "sysfs dual (navi44+raphael) -> ${m} (${w})")
if(NOT m STREQUAL "gfx1036")
    string(APPEND failed "\n  sysfs dual: got ${m} (${w}), want gfx1036")
endif()

# Case C: single discrete RDNA 4 (RX 9060 XT) -> gfx1201
set(s_rdna4 "${OUT}/rdna4")
make_pci("${s_rdna4}" "0000:03:00.0" "0x030000" "0x1002" "0x7590")
xspe_rdna_model_native(m w ${SRC} "${s_rdna4}")
message(STATUS "sysfs rdna4 -> ${m} (${w})")
if(NOT m STREQUAL "gfx1201")
    string(APPEND failed "\n  sysfs rdna4: got ${m} (${w}), want gfx1201")
endif()

# Case D: Steam Deck Van Gogh APU -> gfx1033
set(s_deck "${OUT}/deck")
make_pci("${s_deck}" "0000:04:00.0" "0x030000" "0x1002" "0x1435")
xspe_rdna_model_native(m w ${SRC} "${s_deck}")
message(STATUS "sysfs deck -> ${m} (${w})")
if(NOT m STREQUAL "gfx1033")
    string(APPEND failed "\n  sysfs deck: got ${m} (${w}), want gfx1033")
endif()

# Case E: non-AMD GPU only -> fallback gfx1036
set(s_nv "${OUT}/nv")
make_pci("${s_nv}" "0000:01:00.0" "0x030000" "0x10de" "0x2684")
xspe_rdna_model_native(m w ${SRC} "${s_nv}")
message(STATUS "sysfs non-amd -> ${m} (${w})")
if(NOT m STREQUAL "gfx1036")
    string(APPEND failed "\n  sysfs non-amd: got ${m} (${w}), want gfx1036")
endif()

# Case F: non-display AMD PCI device (audio 0x040300) ignored -> fallback gfx1036
set(s_audio "${OUT}/audio")
make_pci("${s_audio}" "0000:03:00.1" "0x040300" "0x1002" "0x73df")
xspe_rdna_model_native(m w ${SRC} "${s_audio}")
message(STATUS "sysfs non-display -> ${m} (${w})")
if(NOT m STREQUAL "gfx1036")
    string(APPEND failed "\n  sysfs non-display: got ${m} (${w}), want gfx1036")
endif()

# Case G: Renoir / Barcelo Vega 8 APU (1002:15e7) -> gfx90c
set(s_renoir "${OUT}/renoir")
make_pci("${s_renoir}" "0000:04:00.0" "0x030000" "0x1002" "0x15e7")
xspe_rdna_model_native(m w ${SRC} "${s_renoir}")
message(STATUS "sysfs renoir -> ${m} (${w})")
if(NOT m STREQUAL "gfx90c")
    string(APPEND failed "\n  sysfs renoir: got ${m} (${w}), want gfx90c")
endif()

# Case H: Raven / Picasso Vega 8 APU (1002:15d8) -> gfx902
set(s_raven "${OUT}/raven")
make_pci("${s_raven}" "0000:04:00.0" "0x030000" "0x1002" "0x15d8")
xspe_rdna_model_native(m w ${SRC} "${s_raven}")
message(STATUS "sysfs raven -> ${m} (${w})")
if(NOT m STREQUAL "gfx902")
    string(APPEND failed "\n  sysfs raven: got ${m} (${w}), want gfx902")
endif()

if(failed)
    message(FATAL_ERROR "RDNA model auto-detection:${failed}")
endif()
