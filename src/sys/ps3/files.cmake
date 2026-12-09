# SPDX-License-Identifier: GPL-3.0-or-later
# The PS3's glue to the generic areas: its GPU's events to the presenter.
# (on the Voodoo, XSPE_GPU=voodoo, presentvd.lisp in its place: a flip's display buffer as a picture; on an
# Intel GPU, XSPE_GPU=i915, presenti9.lisp: clears on the GPU)
if(XSPE_GPU STREQUAL "voodoo")
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/presentvd.lisp)
elseif(XSPE_GPU STREQUAL "dx12")
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/presentdx12.lisp)
elseif(XSPE_GPU STREQUAL "i915")
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/presenti9.lisp)
elseif(XSPE_GPU STREQUAL "sw")
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/presentsw.lisp)
    # its fragment programs as AVX2 code on the rasterizer's quads, where the build has the CPU back end
    if(XSPE_GRVX64)
        list(APPEND XSPE_LISP ${PROJECT_SOURCE_DIR}/src/isel/rsxgrv.lisp ${CMAKE_CURRENT_LIST_DIR}/presentswgrv.lisp)
    endif()
elseif(XSPE_GPU STREQUAL "mtl" OR XSPE_GPU STREQUAL "d3dkmt_nv")
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/presentgen.lisp)
else()
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/present.lisp)
endif()
# the entry's uses of the recompiler (recglue.lisp), or norec.lisp in their place when the guests run in their
# interpreters only (XSPE_MACHINE_INTERP, decided by now: cmake/switch.cmake)
if(XSPE_MACHINE_INTERP)
    list(INSERT XSPE_MACHINE_MAIN 0 ${CMAKE_CURRENT_LIST_DIR}/norec.lisp)
else()
    list(INSERT XSPE_MACHINE_MAIN 0 ${CMAKE_CURRENT_LIST_DIR}/recglue.lisp)
endif()
