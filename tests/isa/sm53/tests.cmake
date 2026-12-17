# SPDX-License-Identifier: GPL-3.0-or-later
# SM53 shaders (docs/a64-from-sail.md) and the Switch's GPU as its host sees it
# (src/isa/sm53): the hand-written semantics on sample values; the channels'
# puller on hand-built pushbuffers, with the cases and values of ScarletNX's
# gpu_park.c, and the GPU's address space; the engines and the macro unit on
# hand-built pushbuffers, against the output of ScarletNX's own engines on the
# same words (ctil --eval, golden output).
set(sm53_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(sm53_isa_standalone ${XSPE_CORE} ${XSPE_LIB} ${XSPE_SM53_ISA} ${sm53_t}/isa_standalone.lisp)
set(sm53_gm20b ${XSPE_LIB} ${XSPE_NVMME_MME} ${XSPE_SM53_GM20B})
set(sm53_ga10f ${XSPE_LIB} ${XSPE_NVMME_MME2} ${XSPE_SM53_GA10F})
xspe_eval_test(sm53_sem ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/sem.lisp)
# an lle build's SM53 (a build model with devices before it): a misaligned LDG faults (Maty's answer 6 to 9b)
xspe_eval_test(sm53_lle ${XSPE_CORE} ${sm53_t}/llemodel.lisp ${sm53_gm20b} ${sm53_t}/lle.lisp)
xspe_eval_test(sm53_prog ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/prog.lisp ${sm53_t}/run.lisp)
xspe_lower_test(sm53 ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/prog.lisp)
xspe_eval_test(sm53_fp ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/fp.lisp ${sm53_t}/fprun.lisp)
xspe_lower_run(lower_sm53fp sm53fp ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/fp.lisp)
# the control flow (flow.lisp) on the warp step with reconvergence: our own programs from the assembler, each lane
# checked; evaluated and lowered to C (lower_sm53flow), with the same output
xspe_eval_test(sm53_flow ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/flow.lisp ${sm53_t}/run.lisp)
xspe_lower_run(lower_sm53flow sm53flow ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/flow.lisp)
# the assembler (asm.lisp): words against the places of Mesa's GM107 emitter, a program's layout and labels
xspe_eval_test(sm53_asm ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/asm.lisp)
# the fields the Sail does not read (tools/sailscaf/sm53.names) against Mesa's GM107 emitter and envytools'
# disassembler, field positions only (XSPE_REGEN, with checkouts of both: the maintainer's choice, step 9's Q11 (a))
set(XSPE_MESA_DIR "" CACHE PATH "a Mesa checkout, for sm53_witness and sm86_enc_nak (docs/refs.md [MESAGM107], [NAK])")
set(XSPE_ENVYTOOLS_DIR "" CACHE PATH "an envytools checkout, for sm53_witness (docs/refs.md [ENVYGM107])")
if(XSPE_REGEN AND XSPE_MESA_DIR AND XSPE_ENVYTOOLS_DIR)
    add_test(NAME sm53_witness
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${sm53_t}/witness.c
            -DENC=${PROJECT_SOURCE_DIR}/src/isa/sm53/gen/enc.lisp -DMESA=${XSPE_MESA_DIR}
            -DENVY=${XSPE_ENVYTOOLS_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/sm53-witness -P ${sm53_t}/witness.cmake)
    set_tests_properties(sm53_witness PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
# the texture forms' registers (tex.lisp): the core's sample and fetch defined again to tag each component
xspe_eval_test(sm53_tex ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/tex.lisp)

# GPU host, puller, GMMU, formats and engines
xspe_eval_test(maxwell_puller ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/puller.lisp)
# the same in an hle build (hlebuild.lisp, right after core): the GPU's page tables in the sparse form
xspe_eval_test(maxwell_puller_hle ${XSPE_CORE} ${sm53_t}/hlebuild.lisp ${sm53_gm20b} ${sm53_t}/puller.lisp)
xspe_eval_test(maxwell_engines ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/engines.lisp)
# the report semaphore of the 3D engine and compute (report.lisp): releases, reports, an acquire that waits, what is
# not done; SET_ZPASS_PIXEL_COUNT only stores
xspe_eval_test(maxwell_report ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/report.lisp)
add_test(NAME maxwell_report_flush
    COMMAND $<TARGET_FILE:ctil> @${xspe_ctil_optdir}/maxwell_report_flush.rsp
        --eval ${xspe_ctil_cache_args} ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/report_flush.lisp)
# the GPU's page tables (src/dev/gpu/nvgpu/mmu.lisp on src/core/pt.lisp, gen/gmmu.lisp): the fine form with no build model, its PDE
# and PTE words against nouveau's; the sparse form in an hle build
xspe_eval_test(maxwell_gmmu ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/gmmu.lisp)
xspe_eval_test(maxwell_gmmu_hle ${XSPE_CORE} ${sm53_t}/hlebuild.lisp ${sm53_gm20b} ${sm53_t}/gmmu.lisp)
# the GA10F's GMMU (src/dev/gpu/nvgpu/model/ga10f.lisp, src/dev/gpu/nvgpu/mmu.lisp): keeps the sparse form in hle and in ounce's mle (gmmu=sparse),
# and refuses an explicit gmmu=fine by name
xspe_eval_test(maxwell_gmmu_ga10f_hle ${XSPE_CORE} ${sm53_t}/hlebuild.lisp ${sm53_ga10f} ${sm53_t}/gmmu.lisp)
ctil_golden(maxwell_gmmu_ga10f_mle --eval ${XSPE_GOLDEN_DIR}/maxwell_gmmu_ga10f_hle.out
    ${XSPE_CORE} ${sm53_t}/gmmusparse.lisp ${sm53_ga10f} ${sm53_t}/gmmu.lisp)
ctil_golden(maxwell_gmmu_ga10f_refused --eval ${XSPE_GOLDEN_DIR}/maxwell_gmmu_ga10f_refused.out
    ${XSPE_CORE} ${sm53_t}/gmmufine.lisp ${sm53_ga10f})
# the block linear layout (src/dev/gpu/nvgpu/gob.lisp): a GOB's offsets and random surfaces' bytes, against the lines
# blref.c prints from ScarletNX's block linear code (with XSPE_REGEN and a checkout, as the *_regen tests are)
xspe_eval_test(maxwell_blocklinear ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/blocklin.lisp)
# the T239's GOB (model/ga10f.lisp, bits 5 and 6 swapped), against ScarletNX's blocklinear.h with g_gob_native = 1
xspe_eval_test(maxwell_gob_t239 ${XSPE_CORE} ${sm53_t}/hlebuild.lisp ${sm53_ga10f} ${sm53_t}/blocklin.lisp)
# ... and lowered to C, with the same lines (its golden file maxwell_blocklinear's lines but the last)
xspe_lower_test(maxwell_gob ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/bllow.lisp)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    add_test(NAME maxwell_blocklinear_scarletnx
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${sm53_t}/blref.c -DSCARLETNX=${XSPE_SCARLETNX_DIR}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/blref -DGOLDEN=${XSPE_GOLDEN_DIR}/maxwell_blocklinear.out
            -P ${sm53_t}/blref.cmake)
    set_tests_properties(maxwell_blocklinear_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
    add_test(NAME maxwell_gob_t239_scarletnx
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DGOB_NATIVE=1 -DSRC=${sm53_t}/blref.c
            -DSCARLETNX=${XSPE_SCARLETNX_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/blref-t239
            -DGOLDEN=${XSPE_GOLDEN_DIR}/maxwell_gob_t239.out -P ${sm53_t}/blref.cmake)
    set_tests_properties(maxwell_gob_t239_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
# the formats (src/dev/gpu/nvgpu/format.lisp, gen/formats.lisp): each format's block, against the sizes ScarletNX's
# renderer gives the same codes
xspe_eval_test(maxwell_formats ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/fmts.lisp)
# the colour and depth target formats as texel formats (src/dev/gpu/nvgpu/format.lisp, DEFINE-MX-SURFACE-FORMATS): their words from the
# header's names, the Vulkan format of each under the specification's limits, and whether ScarletNX's renderer takes a
# Vulkan format with the same bytes for the same code
xspe_eval_test(maxwell_rtvk ${XSPE_CORE} ${sm53_gm20b} ${XSPE_SPIRV} ${XSPE_VK_PINNED} ${sm53_t}/rtvk.lisp)
# every TIC texture format (BC1..BC7, all 14 ASTC 2D footprints, Y8_VIDEO, E5B9G9R9) and its fallback Vulkan plan
xspe_eval_test(maxwell_ticfmt ${XSPE_CORE} ${sm53_gm20b} ${XSPE_SPIRV} ${XSPE_VK_PINNED} ${sm53_t}/ticfmt.lisp)
# the registers a channel starts from (m3d.lisp, mx-3d-reset); rsref.c prints ScarletNX's reset_3d the same way
# (maxwell_reset_scarletnx.out, with a checkout): the two differ only in the colour write words
xspe_eval_test(maxwell_reset ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/reset.lisp)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    add_test(NAME maxwell_reset_scarletnx
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${sm53_t}/rsref.c -DSCARLETNX=${XSPE_SCARLETNX_DIR}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/rsref -DGOLDEN=${XSPE_GOLDEN_DIR}/maxwell_reset_scarletnx.out
            -P ${sm53_t}/rsref.cmake)
    set_tests_properties(maxwell_reset_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
# the 3D engine's draws and clears (draw.lisp): the abstract state of each event, from hand-built pushbuffers;
# dsref.c prints ScarletNX's draw state for the same register words (with a checkout), which must be the first
# state of maxwell_draw3d.out but its "x" lines
xspe_eval_test(maxwell_draw3d ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/draw3d.lisp)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    add_test(NAME maxwell_draw3d_scarletnx
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${sm53_t}/dsref.c -DLISP=${sm53_t}/draw3d.lisp
            -DSCARLETNX=${XSPE_SCARLETNX_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dsref
            -DGOLDEN=${XSPE_GOLDEN_DIR}/maxwell_draw3d.out -P ${sm53_t}/dsref.cmake)
    set_tests_properties(maxwell_draw3d_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
# the 2D engine's blit (blit.lisp): seven blits (pitch and block linear, a 2D array's layer, a 3D slice, scaled with
# the corner origin and a cut rectangle, float conversions), then what is not done; f2ref.c runs ScarletNX's
# fermi2d.c with its CPU reference fermi2d_ref.c as the renderer on the same words (with a checkout), which must give
# the lines of maxwell_blit2d.out before "kit:"
xspe_eval_test(maxwell_blit2d ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/blit2d.lisp)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    add_test(NAME maxwell_blit2d_scarletnx
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${sm53_t}/f2ref.c -DLISP=${sm53_t}/blit2d.lisp
            -DSCARLETNX=${XSPE_SCARLETNX_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/f2ref
            -DGOLDEN=${XSPE_GOLDEN_DIR}/maxwell_blit2d.out -P ${sm53_t}/f2ref.cmake)
    set_tests_properties(maxwell_blit2d_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
# the GA10F's compute launch (compute.lisp, model/ga10f.lisp, gen/qmd3.lisp): the model's classes, a QMD 3.0 with
# the values of maxwell_launch's, SEND_SIGNALING_PCAS2_B's scheduling actions, NOP and the dependence counter down and up
xspe_eval_test(maxwell_qmd3 ${XSPE_CORE} ${sm53_t}/hlebuild.lisp ${sm53_ga10f} ${sm53_t}/qmd3.lisp)
# the GA10F's 3D engine with the Turing macro unit (macro-mme2.lisp, src/isa/nvmme): the upload, the calls, the
# data RAM and its DMA methods, the barrier of MME_DMA_READ_FIFOED, the sends past 0xFFF and the parameters past the
# last, each result worked out by hand (Mesa's state simulator's rules, [MESAMME])
xspe_eval_test(maxwell_macro2 ${XSPE_CORE} ${sm53_t}/hlebuild.lisp ${sm53_ga10f}
    ${PROJECT_SOURCE_DIR}/tests/isa/nvmme/mme2_asm.lisp ${sm53_t}/macro2.lisp)
# the compute launch (compute.lisp, gen/qmd.lisp): a QMD and the registers, the launch as an event; cxref.c runs
# ScarletNX's mx_dispatch_state on the same words (with a checkout), which must give the lines of maxwell_launch.out
# before "kit:"
xspe_eval_test(maxwell_launch ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/launch.lisp)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    add_test(NAME maxwell_launch_scarletnx
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${sm53_t}/cxref.c -DLISP=${sm53_t}/launch.lisp
            -DSCARLETNX=${XSPE_SCARLETNX_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/cxref
            -DGOLDEN=${XSPE_GOLDEN_DIR}/maxwell_launch.out -P ${sm53_t}/cxref.cmake)
    set_tests_properties(maxwell_launch_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
# block linear operands (upload.lisp, dma.lisp): an upload to a 2D array's slice, copies pitch to block linear and
# back with the remap, block linear to a 3D surface, one line through a block linear PTE kind and back; bxref.c runs
# ScarletNX's inline-to-memory engine (gpu.c) and the decode of a copy (dma.c) with its CPU reference dma_ref.c on
# the same words (with a checkout), which must give the lines of maxwell_blcopy.out before "kit:"
xspe_eval_test(maxwell_blcopy ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/blcopy.lisp)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    add_test(NAME maxwell_blcopy_scarletnx
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${sm53_t}/bxref.c -DLISP=${sm53_t}/blcopy.lisp
            -DSCARLETNX=${XSPE_SCARLETNX_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/bxref
            -DGOLDEN=${XSPE_GOLDEN_DIR}/maxwell_blcopy.out -P ${sm53_t}/bxref.cmake)
    set_tests_properties(maxwell_blcopy_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
# the shader program header (sph.lisp, gen/sph.lisp): our own headers of both types, their fields, the attribute
# words their maps name, a dual vertex program's header
xspe_eval_test(maxwell_sph ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/sph.lisp)
# the texture headers and samplers (tic.lisp, gen/tex.lisp): hand-built words, their fields and the abstract state's
# units; txref.c prints ScarletNX's tic_decode and tsc_decode of the same words (with a checkout), which must give the
# lines of maxwell_tex.out before "kit:"
xspe_eval_test(maxwell_tex ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/tic.lisp)
xspe_eval_test(maxwell_ticred ${XSPE_CORE} ${sm53_gm20b} ${sm53_t}/ticred.lisp)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    add_test(NAME maxwell_tex_scarletnx
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DSRC=${sm53_t}/txref.c -DLISP=${sm53_t}/tic.lisp
            -DSCARLETNX=${XSPE_SCARLETNX_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/txref
            -DGOLDEN=${XSPE_GOLDEN_DIR}/maxwell_tex.out -P ${sm53_t}/txref.cmake)
    set_tests_properties(maxwell_tex_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
# the block linear detile shader (src/present/detile.lisp from mx-bl-offset, present_mxdetile on the device) against
# ScarletNX's blocklinear.glsl run on the CPU through its glsl.hpp, for the same surfaces (with a checkout and clang++)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    find_program(XSPE_CXX NAMES clang++)
    if(XSPE_CXX)
        add_test(NAME maxwell_detile_scarletnx
            COMMAND ${CMAKE_COMMAND} -DCXX=${XSPE_CXX} -DSRC=${sm53_t}/dtref.cpp -DSCARLETNX=${XSPE_SCARLETNX_DIR}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dtref -DGOLDEN=${XSPE_GOLDEN_DIR}/present_mxdetile.out
                -P ${sm53_t}/dtref.cmake)
        set_tests_properties(maxwell_detile_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
    endif()
endif()
# gen/ (the open-gpu-doc and nvgpu tables) against a fresh run of its generator: maxwell_regen and maxwell_<part>_regen (tools/isagen/sources.cmake)
