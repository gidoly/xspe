# SPDX-License-Identifier: GPL-3.0-or-later
# Standalone NVIDIA GPU device core tests (src/dev/gpu/nvgpu), loading only CORE + LIB + NVGPU
# (zero src/isa/sm53 or nvmme dependencies).
set(nvgpu_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(nvgpu_gm20b ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B} ${nvgpu_t}/core.lisp)
xspe_eval_test(nvgpu_ga10f ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVMME_MME2} ${nvgpu_t}/gmmusparse.lisp ${XSPE_DEV_GPU_NVGPU_GA10F} ${nvgpu_t}/core.lisp)
