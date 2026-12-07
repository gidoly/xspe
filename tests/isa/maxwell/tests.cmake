# SPDX-License-Identifier: GPL-3.0-or-later
# The Switch's GPU as its host sees it (src/isa/maxwell): the channels' puller on
# hand-built pushbuffers, with the cases and values of ScarletNX's gpu_park.c,
# and the GPU's address space; the engines and the macro unit on hand-built
# pushbuffers, against the output of ScarletNX's own engines on the same words
# (ctil --eval, golden output).
set(maxwell_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(maxwell_puller ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MME} ${XSPE_MAXWELL_GM20B} ${maxwell_t}/puller.lisp)
# the same in an hle build (hlebuild.lisp, right after core): the GPU's page tables in the sparse form
xspe_eval_test(maxwell_puller_hle ${XSPE_CORE} ${maxwell_t}/hlebuild.lisp ${XSPE_LIB} ${XSPE_MME} ${XSPE_MAXWELL_GM20B}
    ${maxwell_t}/puller.lisp)
xspe_eval_test(maxwell_engines ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MME} ${XSPE_MAXWELL_GM20B} ${maxwell_t}/engines.lisp)
# the GPU's page tables (mmu.lisp on src/core/pt.lisp, gen/gmmu.lisp): the fine form with no build model, its PDE
# and PTE words against nouveau's; the sparse form in an hle build
xspe_eval_test(maxwell_gmmu ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MME} ${XSPE_MAXWELL_GM20B} ${maxwell_t}/gmmu.lisp)
xspe_eval_test(maxwell_gmmu_hle ${XSPE_CORE} ${maxwell_t}/hlebuild.lisp ${XSPE_LIB} ${XSPE_MME} ${XSPE_MAXWELL_GM20B}
    ${maxwell_t}/gmmu.lisp)
# the GA10F's GMMU (model/ga10f.lisp, mmu.lisp): keeps the sparse form in hle, and refuses the fine form by name in mle
xspe_eval_test(maxwell_gmmu_ga10f_hle ${XSPE_CORE} ${maxwell_t}/hlebuild.lisp ${XSPE_LIB} ${XSPE_MME2} ${XSPE_MAXWELL_GA10F}
    ${maxwell_t}/gmmu.lisp)
ctil_golden(maxwell_gmmu_ga10f_refused --eval ${XSPE_GOLDEN_DIR}/maxwell_gmmu_ga10f_refused.out
    ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/tests/sys/ounce/ouncebuild.lisp ${XSPE_LIB} ${XSPE_MME2} ${XSPE_MAXWELL_GA10F})
# the block linear layout (src/isa/maxwell/gob.lisp): a GOB's offsets and random surfaces' bytes, against the lines
# blref.c prints from ScarletNX's block linear code (with XSPE_REGEN and a checkout, as the *_regen tests are)
xspe_eval_test(maxwell_blocklinear ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MME} ${XSPE_MAXWELL_GM20B} ${maxwell_t}/blocklin.lisp)
# the T239's GOB (model/ga10f.lisp, bits 5 and 6 swapped), against ScarletNX's blocklinear.h with g_gob_native = 1
xspe_eval_test(maxwell_gob_t239 ${XSPE_CORE} ${maxwell_t}/hlebuild.lisp ${XSPE_LIB} ${XSPE_MME2} ${XSPE_MAXWELL_GA10F}
    ${maxwell_t}/blocklin.lisp)
# ... and lowered to C, with the same lines (its golden file maxwell_blocklinear's lines but the last)
xspe_lower_test(maxwell_gob ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MME} ${XSPE_MAXWELL_GM20B} ${maxwell_t}/bllow.lisp)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    add_test(NAME maxwell_blocklinear_scarletnx
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${maxwell_t}/blref.c -DSCARLETNX=${XSPE_SCARLETNX_DIR}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/blref -DGOLDEN=${XSPE_GOLDEN_DIR}/maxwell_blocklinear.out
            -P ${maxwell_t}/blref.cmake)
    set_tests_properties(maxwell_blocklinear_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
    add_test(NAME maxwell_gob_t239_scarletnx
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DGOB_NATIVE=1 -DSRC=${maxwell_t}/blref.c
            -DSCARLETNX=${XSPE_SCARLETNX_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/blref-t239
            -DGOLDEN=${XSPE_GOLDEN_DIR}/maxwell_gob_t239.out -P ${maxwell_t}/blref.cmake)
    set_tests_properties(maxwell_gob_t239_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
# the formats (src/isa/maxwell/format.lisp, gen/formats.lisp): each format's block, against the sizes ScarletNX's
# renderer gives the same codes
xspe_eval_test(maxwell_formats ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MME} ${XSPE_MAXWELL_GM20B} ${maxwell_t}/fmts.lisp)
# the colour and depth target formats as texel formats (format.lisp, DEFINE-MX-SURFACE-FORMATS): their words from the
# header's names, the Vulkan format of each under the specification's limits, and whether ScarletNX's renderer takes a
# Vulkan format with the same bytes for the same code
xspe_eval_test(maxwell_rtvk ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MME} ${XSPE_MAXWELL_GM20B} ${XSPE_SPIRV} ${XSPE_VK_PINNED}
    ${maxwell_t}/rtvk.lisp)
# the registers a channel starts from (m3d.lisp, mx-3d-reset); rsref.c prints ScarletNX's reset_3d the same way
# (maxwell_reset_scarletnx.out, with a checkout): the two differ only in the colour write words
xspe_eval_test(maxwell_reset ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MME} ${XSPE_MAXWELL_GM20B} ${maxwell_t}/reset.lisp)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    add_test(NAME maxwell_reset_scarletnx
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${maxwell_t}/rsref.c -DSCARLETNX=${XSPE_SCARLETNX_DIR}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/rsref -DGOLDEN=${XSPE_GOLDEN_DIR}/maxwell_reset_scarletnx.out
            -P ${maxwell_t}/rsref.cmake)
    set_tests_properties(maxwell_reset_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
# the 3D engine's draws and clears (draw.lisp): the abstract state of each event, from hand-built pushbuffers;
# dsref.c prints ScarletNX's draw state for the same register words (with a checkout), which must be the first
# state of maxwell_draw3d.out but its "x" lines
xspe_eval_test(maxwell_draw3d ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MME} ${XSPE_MAXWELL_GM20B} ${maxwell_t}/draw3d.lisp)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    add_test(NAME maxwell_draw3d_scarletnx
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${maxwell_t}/dsref.c -DLISP=${maxwell_t}/draw3d.lisp
            -DSCARLETNX=${XSPE_SCARLETNX_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dsref
            -DGOLDEN=${XSPE_GOLDEN_DIR}/maxwell_draw3d.out -P ${maxwell_t}/dsref.cmake)
    set_tests_properties(maxwell_draw3d_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
# the 2D engine's blit (blit.lisp): seven blits (pitch and block linear, a 2D array's layer, a 3D slice, scaled with
# the corner origin and a cut rectangle, float conversions), then what is not done; f2ref.c runs ScarletNX's
# fermi2d.c with its CPU reference fermi2d_ref.c as the renderer on the same words (with a checkout), which must give
# the lines of maxwell_blit2d.out before "kit:"
xspe_eval_test(maxwell_blit2d ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MME} ${XSPE_MAXWELL_GM20B} ${maxwell_t}/blit2d.lisp)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    add_test(NAME maxwell_blit2d_scarletnx
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${maxwell_t}/f2ref.c -DLISP=${maxwell_t}/blit2d.lisp
            -DSCARLETNX=${XSPE_SCARLETNX_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/f2ref
            -DGOLDEN=${XSPE_GOLDEN_DIR}/maxwell_blit2d.out -P ${maxwell_t}/f2ref.cmake)
    set_tests_properties(maxwell_blit2d_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
# the GA10F's compute launch (compute.lisp, model/ga10f.lisp, gen/qmd3.lisp): the model's classes, a QMD 3.0 with
# the values of maxwell_launch's, SEND_SIGNALING_PCAS2_B's SCHEDULE, the dependence counter down and up
xspe_eval_test(maxwell_qmd3 ${XSPE_CORE} ${maxwell_t}/hlebuild.lisp ${XSPE_LIB} ${XSPE_MME2} ${XSPE_MAXWELL_GA10F}
    ${maxwell_t}/qmd3.lisp)
# the GA10F's 3D engine with the Turing macro unit (macro-mme2.lisp, src/isa/mme2): the upload, the calls, the
# data RAM and its DMA methods, the barrier of MME_DMA_READ_FIFOED, the sends past 0xFFF and the parameters past the
# last, each result worked out by hand (Mesa's state simulator's rules, [MESAMME])
xspe_eval_test(maxwell_macro2 ${XSPE_CORE} ${maxwell_t}/hlebuild.lisp ${XSPE_LIB} ${XSPE_MME2} ${XSPE_MAXWELL_GA10F}
    ${PROJECT_SOURCE_DIR}/tests/isa/mme2/asm.lisp ${maxwell_t}/macro2.lisp)
# the compute launch (compute.lisp, gen/qmd.lisp): a QMD and the registers, the launch as an event; cxref.c runs
# ScarletNX's mx_dispatch_state on the same words (with a checkout), which must give the lines of maxwell_launch.out
# before "kit:"
xspe_eval_test(maxwell_launch ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MME} ${XSPE_MAXWELL_GM20B} ${maxwell_t}/launch.lisp)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    add_test(NAME maxwell_launch_scarletnx
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${maxwell_t}/cxref.c -DLISP=${maxwell_t}/launch.lisp
            -DSCARLETNX=${XSPE_SCARLETNX_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/cxref
            -DGOLDEN=${XSPE_GOLDEN_DIR}/maxwell_launch.out -P ${maxwell_t}/cxref.cmake)
    set_tests_properties(maxwell_launch_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
# block linear operands (upload.lisp, dma.lisp): an upload to a 2D array's slice, copies pitch to block linear and
# back with the remap, block linear to a 3D surface, one line through a block linear PTE kind and back; bxref.c runs
# ScarletNX's inline-to-memory engine (gpu.c) and the decode of a copy (dma.c) with its CPU reference dma_ref.c on
# the same words (with a checkout), which must give the lines of maxwell_blcopy.out before "kit:"
xspe_eval_test(maxwell_blcopy ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MME} ${XSPE_MAXWELL_GM20B} ${maxwell_t}/blcopy.lisp)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    add_test(NAME maxwell_blcopy_scarletnx
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${maxwell_t}/bxref.c -DLISP=${maxwell_t}/blcopy.lisp
            -DSCARLETNX=${XSPE_SCARLETNX_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/bxref
            -DGOLDEN=${XSPE_GOLDEN_DIR}/maxwell_blcopy.out -P ${maxwell_t}/bxref.cmake)
    set_tests_properties(maxwell_blcopy_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
# the shader program header (sph.lisp, gen/sph.lisp): our own headers of both types, their fields, the attribute
# words their maps name, a dual vertex program's header
xspe_eval_test(maxwell_sph ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MME} ${XSPE_MAXWELL_GM20B} ${maxwell_t}/sph.lisp)
# the texture headers and samplers (tex.lisp, gen/tex.lisp): hand-built words, their fields and the abstract state's
# units; txref.c prints ScarletNX's tic_decode and tsc_decode of the same words (with a checkout), which must give the
# lines of maxwell_tex.out before "kit:"
xspe_eval_test(maxwell_tex ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MME} ${XSPE_MAXWELL_GM20B} ${maxwell_t}/tex.lisp)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    add_test(NAME maxwell_tex_scarletnx
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${maxwell_t}/txref.c -DLISP=${maxwell_t}/tex.lisp
            -DSCARLETNX=${XSPE_SCARLETNX_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/txref
            -DGOLDEN=${XSPE_GOLDEN_DIR}/maxwell_tex.out -P ${maxwell_t}/txref.cmake)
    set_tests_properties(maxwell_tex_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
# the block linear detile shader (src/present/detile.lisp from mx-bl-offset, present_mxdetile on the device) against
# ScarletNX's blocklinear.glsl run on the CPU through its glsl.hpp, for the same surfaces (with a checkout and clang++)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    find_program(XSPE_CXX NAMES clang++)
    if(XSPE_CXX)
        add_test(NAME maxwell_detile_scarletnx
            COMMAND ${CMAKE_COMMAND} -DCXX=${XSPE_CXX} -DSRC=${maxwell_t}/dtref.cpp -DSCARLETNX=${XSPE_SCARLETNX_DIR}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dtref -DGOLDEN=${XSPE_GOLDEN_DIR}/present_mxdetile.out
                -P ${maxwell_t}/dtref.cmake)
        set_tests_properties(maxwell_detile_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
    endif()
endif()
# the committed class tables (src/isa/maxwell/gen/methods.lisp), formats (gen/formats.lisp) and QMD fields
# (gen/qmd.lisp), texture header and sampler fields (gen/tex.lisp) and shader program header fields (gen/sph.lisp)
# against a fresh
# run of tools/mxgen on the pinned open-gpu-doc (XSPE_REGEN); the GA10F's tables (gen/ga10f.lisp, gen/qmd3.lisp) too
if(XSPE_REGEN AND TARGET mxgen)
    add_test(NAME maxwell_regen
        COMMAND ${CMAKE_COMMAND} "-DCMD=$<TARGET_FILE:mxgen>;-o;@OUT@;${XSPE_MXGEN_ARGS}"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/mxgen/methods.lisp
            -DREF=${PROJECT_SOURCE_DIR}/src/isa/maxwell/gen/methods.lisp
            -P ${PROJECT_SOURCE_DIR}/tests/regenfile.cmake)
    add_test(NAME maxwell_formats_regen
        COMMAND ${CMAKE_COMMAND} "-DCMD=$<TARGET_FILE:mxgen>;--formats;-o;@OUT@;${XSPE_MXGEN_FORMAT_ARGS}"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/mxgen-formats/formats.lisp
            -DREF=${PROJECT_SOURCE_DIR}/src/isa/maxwell/gen/formats.lisp
            -P ${PROJECT_SOURCE_DIR}/tests/regenfile.cmake)
    add_test(NAME maxwell_qmd_regen
        COMMAND ${CMAKE_COMMAND} "-DCMD=$<TARGET_FILE:mxgen>;--qmd;-o;@OUT@;${XSPE_MXGEN_QMD_ARGS}"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/mxgen-qmd/qmd.lisp
            -DREF=${PROJECT_SOURCE_DIR}/src/isa/maxwell/gen/qmd.lisp
            -P ${PROJECT_SOURCE_DIR}/tests/regenfile.cmake)
    add_test(NAME maxwell_tex_regen
        COMMAND ${CMAKE_COMMAND} "-DCMD=$<TARGET_FILE:mxgen>;--tex;-o;@OUT@;${XSPE_MXGEN_TEX_ARGS}"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/mxgen-tex/tex.lisp
            -DREF=${PROJECT_SOURCE_DIR}/src/isa/maxwell/gen/tex.lisp
            -P ${PROJECT_SOURCE_DIR}/tests/regenfile.cmake)
    add_test(NAME maxwell_sph_regen
        COMMAND ${CMAKE_COMMAND} "-DCMD=$<TARGET_FILE:mxgen>;--sph;-o;@OUT@;${XSPE_MXGEN_SPH_ARGS}"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/mxgen-sph/sph.lisp
            -DREF=${PROJECT_SOURCE_DIR}/src/isa/maxwell/gen/sph.lisp
            -P ${PROJECT_SOURCE_DIR}/tests/regenfile.cmake)
    # the GMMU's entries (gen/gmmu.lisp) against a fresh run on the pinned nvgpu
    add_test(NAME maxwell_gmmu_regen
        COMMAND ${CMAKE_COMMAND} "-DCMD=$<TARGET_FILE:mxgen>;--gmmu;-o;@OUT@;${XSPE_MXGEN_GMMU_ARGS}"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/mxgen-gmmu/gmmu.lisp
            -DREF=${PROJECT_SOURCE_DIR}/src/isa/maxwell/gen/gmmu.lisp
            -P ${PROJECT_SOURCE_DIR}/tests/regenfile.cmake)
    # the GA10F's class tables (gen/ga10f.lisp) and QMD 3.0 (gen/qmd3.lisp), tools/mxgen --model ga10f
    add_test(NAME maxwell_ga10f_regen
        COMMAND ${CMAKE_COMMAND} "-DCMD=$<TARGET_FILE:mxgen>;--model;ga10f;-o;@OUT@;${XSPE_MXGEN_GA10F_ARGS}"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/mxgen-ga10f/ga10f.lisp
            -DREF=${PROJECT_SOURCE_DIR}/src/isa/maxwell/gen/ga10f.lisp
            -P ${PROJECT_SOURCE_DIR}/tests/regenfile.cmake)
    add_test(NAME maxwell_qmd3_regen
        COMMAND ${CMAKE_COMMAND} "-DCMD=$<TARGET_FILE:mxgen>;--qmd;--model;ga10f;-o;@OUT@;${XSPE_MXGEN_QMD3_ARGS}"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/mxgen-qmd3/qmd3.lisp
            -DREF=${PROJECT_SOURCE_DIR}/src/isa/maxwell/gen/qmd3.lisp
            -P ${PROJECT_SOURCE_DIR}/tests/regenfile.cmake)
endif()
