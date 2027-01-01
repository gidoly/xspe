# SPDX-License-Identifier: GPL-3.0-or-later
# The PS3's glue to the generic areas: its GPU's events to the presenter, by what the presenter takes
# (src/present/files.cmake's XSPE_PRESENT_* capabilities). The lle mode has none of it yet (sys/ps3/hw: the RSX
# is not described, and the PPU runs in its interpreter only)
if(XSPE_MODE STREQUAL "lle")
    return()
endif()
if(XSPE_PRESENT_SWRASTER)
    # the software rasterizer's state, vertices and triangles (raster.lisp): on the CPU (nvrm's and d3dkmt_nv's too), or
    # drawn by an AMD GPU's RDNA wave32 compute (am3d.lisp), Adreno (a8raster.lisp) or Gen9 (i9fragment.lisp)
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/raster.lisp)
    # its programs as grv graphs (rsxgrv.lisp, the hooks rastergrv.lisp) where the host compiles them: the GPU's
    # fragment programs, or the CPU's vector code on the rasterizer's lanes (src/present/swlanes.lisp) where the build
    # has the CPU back end
    if(XSPE_PRESENT_GRV_FP OR XSPE_GRVX64)
        list(APPEND XSPE_LISP ${PROJECT_SOURCE_DIR}/src/isel/rsxgrv.lisp)
        if(XSPE_GRVX64)
            list(APPEND XSPE_LISP ${XSPE_PRESENT_SWLANES})
        endif()
        list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/rastergrv.lisp)
    endif()
elseif(XSPE_PRESENT_CLEARS_ONLY)
    # the neutral interface's clears and pictures, draws counted (presentgen.lisp): Metal
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/presentgen.lisp)
else()
    # RSX vertex/fragment programs as core:grv graphs (rsxgrv.lisp) for any GPU presenter (vk, dx12)
    if(NOT "${PROJECT_SOURCE_DIR}/src/isel/rsxgrv.lisp" IN_LIST XSPE_LISP)
        list(APPEND XSPE_LISP ${PROJECT_SOURCE_DIR}/src/isel/rsxgrv.lisp)
    endif()
    # the written pages of flat guest memory, and the vertices and indices that stay on the card until they are written
    list(APPEND XSPE_LISP
        ${PROJECT_SOURCE_DIR}/src/core/gfx/flatwatch.lisp
        ${PROJECT_SOURCE_DIR}/src/core/gfx/kept.lisp
        ${CMAKE_CURRENT_LIST_DIR}/present.lisp)
endif()
# the RSX's local memory, where the host writes the surfaces in place: LV2 gives its place, so after LV2, before
# main.lisp
if(XSPE_PRESENT_GUEST_MEMORY)
    list(INSERT XSPE_MACHINE_MAIN 0 ${CMAKE_CURRENT_LIST_DIR}/localmem.lisp)
endif()
# the entry's uses of the recompiler (recglue.lisp), or norec.lisp in their place when the guests run in their
# interpreters only (XSPE_MACHINE_INTERP, decided by now: cmake/switch.cmake)
if(XSPE_MACHINE_INTERP)
    list(INSERT XSPE_MACHINE_MAIN 0 ${CMAKE_CURRENT_LIST_DIR}/norec.lisp)
else()
    list(INSERT XSPE_MACHINE_MAIN 0 ${CMAKE_CURRENT_LIST_DIR}/recglue.lisp)
endif()
