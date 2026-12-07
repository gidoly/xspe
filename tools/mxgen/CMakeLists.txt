# SPDX-License-Identifier: GPL-3.0-or-later
# mxgen: NVIDIA's class headers (open-gpu-doc) -> src/isa/sm53/gen/methods.lisp, formats.lisp, qmd.lisp, tex.lisp and sph.lisp,
# the GA10F model's ga10f.lisp and qmd3.lisp (--model ga10f), and nvgpu's GMMU header -> gen/gmmu.lisp (committed). Built
# only with -DXSPE_REGEN=ON, where cmake/deps.cmake provides open-gpu-doc and nvgpu. The target maxwell_gen rewrites
# the files; the tests maxwell_regen, maxwell_formats_regen, maxwell_qmd_regen, maxwell_tex_regen, maxwell_sph_regen,
# maxwell_gmmu_regen, maxwell_ga10f_regen and maxwell_qmd3_regen check them.
add_executable(mxgen mxgen.c)
target_compile_options(mxgen PRIVATE -std=c99 -Wall -Wextra)

file(READ ${PROJECT_SOURCE_DIR}/cpmfile.json xspe_cpm_json)
string(JSON XSPE_OPEN_GPU_DOC_VERSION GET "${xspe_cpm_json}" open-gpu-doc version)
string(JSON XSPE_NVGPU_VERSION GET "${xspe_cpm_json}" nvgpu version)
# the classes of the Switch's GPU (GM20B) that a channel binds, as ENGINE=HEADER
set(XSPE_MXGEN_ARGS --root ${XSPE_OPEN_GPU_DOC_DIR} --version ${XSPE_OPEN_GPU_DOC_VERSION}
    3d=classes/3d/clb197.h compute=classes/compute/clb1c0.h i2m=classes/inline-to-memory/cla140.h
    2d=classes/twod/cl902d.h dma=classes/dma-copy/clb0b5.h CACHE INTERNAL "")
# the classes of the Switch 2's GPU (GA10F, src/isa/sm53/model/ga10f.lisp): the Ampere 3D, compute and copy
# classes, with the Switch's I2M and 2D classes, as ScarletNX's nvdrv.c (gpu_characteristics_s2) names them
set(XSPE_MXGEN_GA10F_ARGS --root ${XSPE_OPEN_GPU_DOC_DIR} --version ${XSPE_OPEN_GPU_DOC_VERSION}
    3d=classes/3d/clc797.h compute=classes/compute/clc7c0.h i2m=classes/inline-to-memory/cla140.h
    2d=classes/twod/cl902d.h dma=classes/dma-copy/clc7b5.h CACHE INTERNAL "")
# the formats: a texture header's components, a colour target's and the depth target's formats, as
# KIND=HEADER:PREFIX
set(XSPE_MXGEN_FORMAT_ARGS --root ${XSPE_OPEN_GPU_DOC_DIR} --version ${XSPE_OPEN_GPU_DOC_VERSION}
    texture=classes/3d/clb197tex.h:NVB197_TEXHEAD_BL_COMPONENTS_SIZES_
    color=classes/3d/clb197.h:NVB197_SET_COLOR_TARGET_FORMAT_V_ zeta=classes/3d/clb197.h:NVB197_SET_ZT_FORMAT_V_
    CACHE INTERNAL "")
# the launch descriptor of the compute class (MAXWELL_COMPUTE_B launches QMD version 1.7, as ScarletNX's
# kepler_compute_regs.h reads it), as ENGINE=HEADER:PREFIX
set(XSPE_MXGEN_QMD_ARGS --root ${XSPE_OPEN_GPU_DOC_DIR} --version ${XSPE_OPEN_GPU_DOC_VERSION}
    compute=classes/compute/clb1c0qmd.h:NVB1C0_QMDV01_07_ CACHE INTERNAL "")
# the GA10F's compute class (AMPERE_COMPUTE_B) launches QMD version 3.0 ([SCARLETNX] docs/platforms/nx/ounce.md)
set(XSPE_MXGEN_QMD3_ARGS --root ${XSPE_OPEN_GPU_DOC_DIR} --version ${XSPE_OPEN_GPU_DOC_VERSION}
    compute=classes/compute/clc7c0qmd.h:NVC7C0_QMDV03_00_ CACHE INTERNAL "")
# the texture header (block linear, pitch and one-D buffer forms) and the sampler, as KIND=HEADER:PREFIX (a KIND
# that starts with tsc: the sampler's fields by word)
set(XSPE_MXGEN_TEX_ARGS --root ${XSPE_OPEN_GPU_DOC_DIR} --version ${XSPE_OPEN_GPU_DOC_VERSION}
    tic-bl=classes/3d/clb197tex.h:NVB197_TEXHEAD_BL_ tic-pitch=classes/3d/clb197tex.h:NVB197_TEXHEAD_PITCH_
    tic-1d=classes/3d/clb197tex.h:NVB197_TEXHEAD_1D_ tsc=classes/3d/clb197tex.h:NVB197_TEXSAMP CACHE INTERNAL "")
# the shader program header: type 1 (the vertex, tessellation and geometry programs') and type 2 (the pixel
# programs'), as KIND=HEADER:PREFIX, of version 3 (Maxwell) and of version 4 (SM73 and later: vtg4, ps4)
set(XSPE_MXGEN_SPH_ARGS --root ${XSPE_OPEN_GPU_DOC_DIR} --version ${XSPE_OPEN_GPU_DOC_VERSION}
    vtg=classes/3d/cla097sph.h:NVA097_SPHV3T1_ ps=classes/3d/cla097sph.h:NVA097_SPHV3T2_
    vtg4=classes/3d/clc797sph.h:NVC797_SPHV4T1_ ps4=classes/3d/clc797sph.h:NVC797_SPHV4T2_ CACHE INTERNAL "")
# the GMMU's page directory and page table entries of the Switch's GPU, as CHIP=HEADER
set(XSPE_MXGEN_GMMU_ARGS --root ${XSPE_NVGPU_DIR} --version ${XSPE_NVGPU_VERSION}
    gm20b=drivers/gpu/nvgpu/include/nvgpu/hw/gm20b/hw_gmmu_gm20b.h CACHE INTERNAL "")
add_custom_target(maxwell_gen
    COMMAND mxgen -o ${PROJECT_SOURCE_DIR}/src/isa/sm53/gen/methods.lisp ${XSPE_MXGEN_ARGS}
    COMMAND mxgen --formats -o ${PROJECT_SOURCE_DIR}/src/isa/sm53/gen/formats.lisp ${XSPE_MXGEN_FORMAT_ARGS}
    COMMAND mxgen --qmd -o ${PROJECT_SOURCE_DIR}/src/isa/sm53/gen/qmd.lisp ${XSPE_MXGEN_QMD_ARGS}
    COMMAND mxgen --tex -o ${PROJECT_SOURCE_DIR}/src/isa/sm53/gen/tex.lisp ${XSPE_MXGEN_TEX_ARGS}
    COMMAND mxgen --sph -o ${PROJECT_SOURCE_DIR}/src/isa/sm53/gen/sph.lisp ${XSPE_MXGEN_SPH_ARGS}
    COMMAND mxgen --gmmu -o ${PROJECT_SOURCE_DIR}/src/isa/sm53/gen/gmmu.lisp ${XSPE_MXGEN_GMMU_ARGS}
    COMMAND mxgen --model ga10f -o ${PROJECT_SOURCE_DIR}/src/isa/sm53/gen/ga10f.lisp ${XSPE_MXGEN_GA10F_ARGS}
    COMMAND mxgen --qmd --model ga10f -o ${PROJECT_SOURCE_DIR}/src/isa/sm53/gen/qmd3.lisp ${XSPE_MXGEN_QMD3_ARGS}
    COMMENT "Regenerating src/isa/sm53/gen/*.lisp from open-gpu-doc ${XSPE_OPEN_GPU_DOC_VERSION} and nvgpu ${XSPE_NVGPU_VERSION}"
    VERBATIM)
