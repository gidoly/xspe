# SPDX-License-Identifier: GPL-3.0-or-later
# Compressed texture block decoders (package CORE): BC1..BC7 + E5B9G9R9, ASTC LDR, and ETC2/EAC.
# Not loaded by XSPE_CORE directly; included by src/files.cmake and src/present/files.cmake so
# presenters and codec/GPU tests can load all codecs via XSPE_CORE_CODEC or individual files.
set(XSPE_CORE_CODEC
    ${CMAKE_CURRENT_LIST_DIR}/bc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bc7enc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/astc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/etc.lisp)
