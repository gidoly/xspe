# SPDX-License-Identifier: GPL-3.0-or-later
# CUDA/PTX compound ISA: grammar, semantics, compound combinations, emulated ROPs, cost, PTX emitter.
set(cuda_dir ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(cuda_sem ${XSPE_CORE} ${XSPE_CUDA} ${cuda_dir}/sem.lisp)
xspe_eval_test(cuda_sass_cost ${XSPE_CORE} ${XSPE_CUDA} ${XSPE_CUDA_SASS_COSTS} ${cuda_dir}/sasscost.lisp)
