# SPDX-License-Identifier: GPL-3.0-or-later
# Windows WDDM D3DKMT host-only interfaces (src/hostisa/d3dkmt):
#   XSPE_HOSTISA_D3DKMT:    shared WDDM D3DKMT structs, queries and thunks (wddm.lisp)
#   XSPE_HOSTISA_D3DKMT_NV: NVIDIA nvlddmkm.sys / RM escapes across SM generations (nv.lisp)
set(XSPE_HOSTISA_D3DKMT
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/wddm.lisp)
set(XSPE_HOSTISA_D3DKMT_NV
    ${XSPE_NVGPU_HOST_CLASSES}
    ${XSPE_HOSTISA_NVRM_CORE}
    ${CMAKE_CURRENT_LIST_DIR}/../nvrm/cls3d.lisp
    ${XSPE_HOSTISA_D3DKMT}
    ${CMAKE_CURRENT_LIST_DIR}/nv.lisp)
