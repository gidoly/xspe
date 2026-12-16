# SPDX-License-Identifier: GPL-3.0-or-later
# Shared cryptographic primitives (README.md).
#
# Package split and load order:
#   - aes.lisp (package :core) holds the FIPS-197 S-boxes and GF(2^8)
#     multiplication tables; XSPE_CORE loads it here (after core/vec.lisp) so
#     every guest ISA (a32, a64, x86) and :lib can share them.
#   - sha1.lisp, aes-modes.lisp, mac.lisp, and sha256.lisp (package :lib)
#     operate over guest memory and compile-time NIDs; src/lib/files.cmake loads
#     them in exact order after media.lisp so :lib and its guest-memory
#     helpers are already defined.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/aes.lisp
    ${CMAKE_CURRENT_LIST_DIR}/crc.lisp)
