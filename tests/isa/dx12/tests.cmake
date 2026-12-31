# SPDX-License-Identifier: GPL-3.0-or-later
# Direct3D 12 as an ISA: registry tables, feature-level models, C layouts,
# DXGI format plans, and D3D12 runtime resolute tests (tools/ctil/resolute/dx12).
set(dx12_dir ${CMAKE_CURRENT_LIST_DIR})

# Pinned fl12_0 selection for deterministic golden tests
set(XSPE_DX12_FL12_0 ${PROJECT_SOURCE_DIR}/src/lib/surface.lisp ${XSPE_DX12})
list(TRANSFORM XSPE_DX12_FL12_0 REPLACE "/model/${XSPE_DX12_MODEL}\\.lisp$" "/model/fl12_0.lisp")

# Registry tables, constants, enums, bitmasks, types, structs, commands, formats, limits
xspe_eval_test(dx12_registry ${XSPE_CORE} ${XSPE_DX12_FL12_0} ${dx12_dir}/registry.lisp)

# Feature-level models (fl12_0, fl12_1, fl12_2), the Xbox model xs12, and compile-time feature folding
xspe_eval_test(dx12_models ${XSPE_CORE}
    ${PROJECT_SOURCE_DIR}/src/isa/dx12/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/dx12/model/fl12_0.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/dx12/model/fl12_1.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/dx12/model/fl12_2.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/dx12/model/xs12.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/dx12/registry.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/dx12/gen/limits.lisp
    ${dx12_dir}/models.lisp)

# the committed src/isa/dx12/gen against a fresh run of its generator: dx12_<part>_regen (tools/isagen/sources.cmake)

# C struct layouts against the C compiler and real directx/d3d12.h:
# the registry's own headers under XSPE_REGEN, else an installed directx/d3d12.h
if(XSPE_DX12_HEADERS_DIR)
    set(XSPE_DX12_INCLUDE ${XSPE_DX12_HEADERS_DIR})
else()
    find_path(XSPE_DX12_INCLUDE directx/d3d12.h)
endif()
if(XSPE_DX12_INCLUDE)
    add_test(NAME dx12_layout
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/dx12_layout.rsp -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
            -DDXINC=${XSPE_DX12_INCLUDE} "-DINPUT=${XSPE_CORE};${XSPE_BUILD_LISP};${XSPE_DX12_FL12_0};${dx12_dir}/layout.lisp"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dx12layout -P ${dx12_dir}/layout.cmake)
endif()
add_test(NAME dx12_wchar_layout
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/dx12_wchar_layout.rsp "-DCORE=${XSPE_CORE}" "-DLISP=${XSPE_DX12_FL12_0}"
        -DWCHAR=${dx12_dir}/wchar.lisp -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dx12wchar
        -P ${dx12_dir}/wchar.cmake)

# DXGI format plans against canonical texfmt-texel values
xspe_eval_test(dx12_fmtdiff ${XSPE_CORE} ${XSPE_RSX} ${XSPE_DX12_FL12_0} ${dx12_dir}/fmtdiff.lisp)

# D3D12 runtime resolute tests (tools/ctil/resolute/dx12)
if(WIN32)
    add_test(NAME dx12_resolute
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${dx12_dir}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dx12resolute -P ${dx12_dir}/resolute.cmake)
    set_tests_properties(dx12_resolute PROPERTIES RUN_SERIAL TRUE)
    add_test(NAME dx12_dxbc_md5
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${dx12_dir}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dx12dxbcmd5 -P ${dx12_dir}/dxbc_md5.cmake)
endif()

# semantics on core:gfx, PSO/RootSig bake, cost planner & emitter round-trip
xspe_eval_test(dx12_sem ${XSPE_CORE} ${XSPE_DX12_FL12_0} ${dx12_dir}/sem.lisp)
xspe_eval_test(dx12_sem_all ${XSPE_CORE} ${XSPE_DX12_FL12_0} ${dx12_dir}/sem_all.lisp)
xspe_eval_test(dx12_cost ${XSPE_CORE} ${XSPE_DX12_FL12_0} ${dx12_dir}/cost.lisp)
xspe_eval_test(dx12_cost_derive ${XSPE_CORE} ${XSPE_SPIRV}
    ${PROJECT_SOURCE_DIR}/src/isa/x86/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/x86/costk.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/x86/cost/znver4.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/amd/rdna2/navi22.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/amd/rdna2/raphael.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/nvidia/ada/ad102.lisp
    ${XSPE_DX12_FL12_0} ${dx12_dir}/cost_derive.lisp)
xspe_eval_test(dx12_features ${XSPE_CORE} ${XSPE_SPIRV} ${XSPE_DX12_FL12_0} ${dx12_dir}/features.lisp)
xspe_eval_test(dx12_enhanced_barriers ${XSPE_CORE} ${XSPE_SPIRV}
    ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/nvidia/ada/ad102.lisp
    ${XSPE_DX12_FL12_0} ${dx12_dir}/enhanced_barriers.lisp)
xspe_eval_test(dx12_render_passes ${XSPE_CORE} ${XSPE_SPIRV} ${XSPE_DX12_FL12_0} ${dx12_dir}/render_passes.lisp)
xspe_eval_test(dx12_cost_binding_async ${XSPE_CORE} ${XSPE_SPIRV}
    ${PROJECT_SOURCE_DIR}/src/isa/x86/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/x86/costk.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/x86/cost/znver4.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/nvidia/ada/ad102.lisp
    ${XSPE_DX12_FL12_0} ${dx12_dir}/cost_binding_async.lisp)
xspe_eval_test(dx12_cost_bar_cap ${XSPE_CORE} ${XSPE_SPIRV}
    ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/nvidia/ada/ad102.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/nvidia/ampere/ga104.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/nvidia/turing/sm75.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/nvidia/pascal/gp107.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/nvidia/pascal/gp108.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/amd/rdna2/navi22.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/amd/rdna2/raphael.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/generic.lisp
    ${XSPE_DX12_FL12_0} ${dx12_dir}/cost_bar_cap.lisp)
xspe_eval_test(dx12_emit_sem ${XSPE_CORE} ${XSPE_DX12_FL12_0} ${dx12_dir}/emitsem.lisp)
xspe_eval_test(dx12_pso_fixes ${XSPE_CORE} ${XSPE_DX12_FL12_0} ${dx12_dir}/pso_fixes.lisp)
xspe_eval_test(dx12_logic_op ${XSPE_CORE} ${XSPE_DX12_FL12_0} ${dx12_dir}/logic_op.lisp)
xspe_eval_test(dx12_s8_depth ${XSPE_CORE} ${XSPE_DX12_FL12_0} ${dx12_dir}/s8_depth.lisp)

# compiled C trace of the DX12 emitter through ctil --emit
add_test(NAME dx12_trace
    COMMAND ${CMAKE_COMMAND}
        -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/dx12_trace.rsp
        ${XSPE_CC_ARG}
        -DPREFIX=${XSPE_PREFIX}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
        "-DLISP=${XSPE_CORE};${XSPE_DX12_FL12_0}"
        -DTRACEH=${dx12_dir}/traceh.lisp
        -DTRACEC=${dx12_dir}/tracec.lisp
        -DEMIT=${dx12_dir}/emit.lisp
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dx12trace
        -DEXPECTED=${PROJECT_SOURCE_DIR}/tests/golden/dx12_trace.out
        -DBIN=${PROJECT_BINARY_DIR}
        -DACCEPT=${XSPE_ACCEPT}
        -P ${dx12_dir}/trace.cmake)
