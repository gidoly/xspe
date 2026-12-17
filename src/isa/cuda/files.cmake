# SPDX-License-Identifier: GPL-3.0-or-later
# The CUDA/PTX compound ISA (src/isa/cuda): pair name is "cuda"
# (src/isel/cuda.lisp, src/isel/spvcuda.lisp, src/isel/cudaspv.lisp).
set(XSPE_PAIR_NAME_cuda cuda)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/grammar.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/int.lisp
    ${CMAKE_CURRENT_LIST_DIR}/flt.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/rop.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cost.lisp
    ${CMAKE_CURRENT_LIST_DIR}/emit.lisp)
