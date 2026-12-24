# SPDX-License-Identifier: GPL-3.0-or-later
# Build-time generation of all host native SIMD/crypto kernel tables in a single bulk ctil invocation:
#   - AES-CTR / CBC-DEC / XTS (static + dynamic tiered) -> aesctrpl.lisp, aesctrpl_dyn.lisp
#   - CRC-32 / CRC-32C / GHASH                          -> crchwpl.lisp
#   - Stitched AES-GCM                                  -> aesgcmpl.lisp
#   - SIMD Adler-32                                     -> adlerhwpl.lisp
#   - SIMD decompression (LZ4 / Inflate / Zstd)         -> decomphwpl.lisp
#   - the steps of the kernels with one text for every host (src/core/step.lisp: SHA-256, SHA-1)
#                                                       -> stepspl.lisp, stepgen.h (their C)
# Included via cmake/{aesctr,aesgcm,crchw,adlerhw,decomphw,steps}.cmake by kit.cmake and tests/lib/tests.cmake.
include_guard(GLOBAL)

set(XSPE_AESCTR_PLANS "")
set(XSPE_AESCTR_PLANS_DYN "")
set(XSPE_CRCHW_PLANS "")
set(XSPE_ADLERHW_PLANS "")
set(XSPE_DECOMPHW_PLANS "")
set(XSPE_AESGCM_PLANS "")
# the kernels' steps (src/core/step.lisp) as this build runs them, and the C resolute that has them
set(XSPE_STEP_PLANS "")
set(XSPE_STEP_H "")

if((XSPE_HOST STREQUAL "x86" OR XSPE_HOST STREQUAL "a64") AND NOT XSPE_PLATFORM STREQUAL "dos")
    set(XSPE_AESCTR_PLANS ${XSPE_GEN_DIR}/aesctrpl.lisp)
    set(XSPE_AESCTR_PLANS_DYN ${XSPE_GEN_DIR}/aesctrpl_dyn.lisp)
    set(XSPE_CRCHW_PLANS ${XSPE_GEN_DIR}/crchwpl.lisp)
    set(XSPE_ADLERHW_PLANS ${XSPE_GEN_DIR}/adlerhwpl.lisp)
    set(XSPE_DECOMPHW_PLANS ${XSPE_GEN_DIR}/decomphwpl.lisp)
    set(XSPE_AESGCM_PLANS ${XSPE_GEN_DIR}/aesgcmpl.lisp)
    set(XSPE_STEP_PLANS ${XSPE_GEN_DIR}/stepspl.lisp)
    set(XSPE_STEP_H ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/step/step.h)
    if(CMAKE_C_COMPILER_ID STREQUAL "XCC" OR XSPE_KIT_CC STREQUAL "xcc")
        message(STATUS "The kernels in steps (src/core/step.lisp: SHA-256, SHA-1) are software in this kit, also on a CPU that "
            "has instructions for them: xcc cannot take one (CTIL_STEP_ASM)")
    endif()

    set(_hosthw_bmodel "")
    if(DEFINED XSPE_BUILD_MODEL_LISP AND EXISTS "${XSPE_BUILD_MODEL_LISP}")
        set(_hosthw_bmodel ${XSPE_BUILD_MODEL_LISP})
    endif()

    if(XSPE_HOST STREQUAL "x86")
        if(DEFINED XSPE_X86_BUILD)
            set(_hosthw_isa ${XSPE_X86_BUILD})
        else()
            set(_hosthw_isa ${XSPE_X86})
        endif()
        if(NOT "${PROJECT_SOURCE_DIR}/src/isa/x86/cost/znver4.lisp" IN_LIST _hosthw_isa)
            # the scripts take znver4's prices for AES, CLMUL, CRC32 and SHA where the build's own model has none (costk.lisp
            # has them for few). It is read before that model, for the last one read is the CPU that all is priced for
            list(FIND _hosthw_isa "${PROJECT_SOURCE_DIR}/src/isa/x86/costk.lisp" _hosthw_at)
            if(_hosthw_at EQUAL -1)
                message(FATAL_ERROR "hosthw: src/isa/x86/costk.lisp is not among the files of the build's CPU")
            endif()
            math(EXPR _hosthw_at "${_hosthw_at} + 1")
            list(INSERT _hosthw_isa ${_hosthw_at} ${PROJECT_SOURCE_DIR}/src/isa/x86/cost/znver4.lisp)
        endif()
        set(_hosthw_dir ${PROJECT_SOURCE_DIR}/src/isa/x86)
    else()
        set(_hosthw_isa ${XSPE_A64})
        if(NOT "${PROJECT_SOURCE_DIR}/src/isa/arm/a64/model/a78c.lisp" IN_LIST _hosthw_isa
                AND NOT "${PROJECT_SOURCE_DIR}/src/isa/arm/a64/model/a57.lisp" IN_LIST _hosthw_isa
                AND NOT "${PROJECT_SOURCE_DIR}/src/isa/arm/a64/model/g4.lisp" IN_LIST _hosthw_isa)
            list(APPEND _hosthw_isa ${PROJECT_SOURCE_DIR}/src/isa/arm/a64/model/a78c.lisp)
        endif()
        set(_hosthw_dir ${PROJECT_SOURCE_DIR}/src/isa/arm/a64)
    endif()

    set(_hosthw_base ${XSPE_CORE} ${_hosthw_bmodel} ${_hosthw_isa})
    set(_hosthw_manifest ${XSPE_GEN_DIR}/hosthw.bulk)
    set(_hosthw_m "")

    # 0: AES-CTR (static or dynamic per XSPE_CPU_MODEL)
    string(APPEND _hosthw_m "OUT|${XSPE_AESCTR_PLANS}\n")
    string(APPEND _hosthw_m "LOAD|${_hosthw_dir}/aesctr.lisp\n")
    if(DEFINED XSPE_CPU_MODEL AND XSPE_CPU_MODEL STREQUAL "dynamic")
        string(APPEND _hosthw_m "LOAD|${PROJECT_SOURCE_DIR}/cmake/aesctr_dyn.lisp\n")
    endif()
    string(APPEND _hosthw_m "SCRIPT|${PROJECT_SOURCE_DIR}/cmake/aesctr.lisp\n")
    string(APPEND _hosthw_m "END\n")

    # 1: AES-CTR dynamic tiered
    string(APPEND _hosthw_m "OUT|${XSPE_AESCTR_PLANS_DYN}\n")
    string(APPEND _hosthw_m "RELOAD|${PROJECT_SOURCE_DIR}/cmake/aesctr_dyn.lisp\n")
    string(APPEND _hosthw_m "SCRIPT|${PROJECT_SOURCE_DIR}/cmake/aesctr.lisp\n")
    string(APPEND _hosthw_m "END\n")

    # 2: CRC-32 / CRC-32C / GHASH
    string(APPEND _hosthw_m "OUT|${XSPE_CRCHW_PLANS}\n")
    string(APPEND _hosthw_m "LOAD|${_hosthw_dir}/crchw.lisp\n")
    string(APPEND _hosthw_m "SCRIPT|${PROJECT_SOURCE_DIR}/cmake/crchw.lisp\n")
    string(APPEND _hosthw_m "END\n")

    # 3: Stitched AES-GCM
    string(APPEND _hosthw_m "OUT|${XSPE_AESGCM_PLANS}\n")
    string(APPEND _hosthw_m "LOAD|${_hosthw_dir}/aesgcm.lisp\n")
    string(APPEND _hosthw_m "SCRIPT|${PROJECT_SOURCE_DIR}/cmake/aesgcm.lisp\n")
    string(APPEND _hosthw_m "END\n")

    # 4: SIMD Adler-32
    string(APPEND _hosthw_m "OUT|${XSPE_ADLERHW_PLANS}\n")
    string(APPEND _hosthw_m "LOAD|${_hosthw_dir}/adlerhw.lisp\n")
    string(APPEND _hosthw_m "SCRIPT|${PROJECT_SOURCE_DIR}/cmake/adlerhw.lisp\n")
    string(APPEND _hosthw_m "END\n")

    # 5: SIMD decompression (LZ4 / Inflate / Zstd)
    string(APPEND _hosthw_m "OUT|${XSPE_DECOMPHW_PLANS}\n")
    string(APPEND _hosthw_m "LOAD|${_hosthw_dir}/decomphw.lisp\n")
    string(APPEND _hosthw_m "LOAD|${_hosthw_dir}/zstdhw.lisp\n")
    string(APPEND _hosthw_m "SCRIPT|${PROJECT_SOURCE_DIR}/cmake/decomphw.lisp\n")
    string(APPEND _hosthw_m "END\n")

    # 6: the kernels' steps, which the build host's instructions run, found by what they do
    string(APPEND _hosthw_m "OUT|${XSPE_STEP_PLANS}\n")
    foreach(_se IN LISTS XSPE_STEPS)
        string(APPEND _hosthw_m "LOAD|${_se}\n")
    endforeach()
    string(APPEND _hosthw_m "LOAD|${PROJECT_SOURCE_DIR}/src/core/stepplan.lisp\n")
    string(APPEND _hosthw_m "LOAD|${_hosthw_dir}/stephost.lisp\n")
    string(APPEND _hosthw_m "SCRIPT|${PROJECT_SOURCE_DIR}/cmake/steps.lisp\n")
    string(APPEND _hosthw_m "END\n")

    # 7: the C of those instructions
    string(APPEND _hosthw_m "OUT|${XSPE_GEN_DIR}/stepgen.h\n")
    string(APPEND _hosthw_m "SCRIPT|${PROJECT_SOURCE_DIR}/cmake/stepsc.lisp\n")
    string(APPEND _hosthw_m "END\n")

    set(_hosthw_prev "")
    if(EXISTS "${_hosthw_manifest}")
        file(READ "${_hosthw_manifest}" _hosthw_prev)
    endif()
    if(NOT _hosthw_prev STREQUAL "${_hosthw_m}")
        file(MAKE_DIRECTORY "${XSPE_GEN_DIR}")
        file(WRITE "${_hosthw_manifest}" "${_hosthw_m}")
    endif()

    set(_hosthw_outs
        ${XSPE_AESCTR_PLANS} ${XSPE_AESCTR_PLANS_DYN} ${XSPE_CRCHW_PLANS}
        ${XSPE_AESGCM_PLANS} ${XSPE_ADLERHW_PLANS} ${XSPE_DECOMPHW_PLANS}
        ${XSPE_STEP_PLANS} ${XSPE_GEN_DIR}/stepgen.h)
    set(_hosthw_deps
        ${_hosthw_base} ${XSPE_STEPS}
        ${_hosthw_dir}/aesctr.lisp ${_hosthw_dir}/crchw.lisp ${_hosthw_dir}/aesgcm.lisp
        ${_hosthw_dir}/adlerhw.lisp ${_hosthw_dir}/decomphw.lisp ${_hosthw_dir}/zstdhw.lisp
        ${PROJECT_SOURCE_DIR}/src/core/stepplan.lisp ${_hosthw_dir}/stephost.lisp
        ${PROJECT_SOURCE_DIR}/cmake/aesctr.lisp ${PROJECT_SOURCE_DIR}/cmake/aesctr_dyn.lisp
        ${PROJECT_SOURCE_DIR}/cmake/crchw.lisp ${PROJECT_SOURCE_DIR}/cmake/aesgcm.lisp
        ${PROJECT_SOURCE_DIR}/cmake/adlerhw.lisp ${PROJECT_SOURCE_DIR}/cmake/decomphw.lisp
        ${PROJECT_SOURCE_DIR}/cmake/steps.lisp ${PROJECT_SOURCE_DIR}/cmake/stepsc.lisp
        ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp
        ${_hosthw_manifest})

    add_custom_command(OUTPUT ${_hosthw_outs}
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> "-DBASE=${_hosthw_base}"
            -DBULK=${_hosthw_manifest} ${xspe_isplans_cache} -P ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
        DEPENDS ctil ${_hosthw_deps}
        COMMENT "hosthw: host native SIMD/crypto kernels (${XSPE_HOST}, bulk)"
        JOB_POOL isel_plan
        VERBATIM)
    add_custom_target(hosthw_plans ALL DEPENDS ${_hosthw_outs})
    add_custom_target(aesctr_plans DEPENDS hosthw_plans)
    add_custom_target(crchw_plans DEPENDS hosthw_plans)
    add_custom_target(aesgcm_plans DEPENDS hosthw_plans)
    add_custom_target(adlerhw_plans DEPENDS hosthw_plans)
    add_custom_target(decomphw_plans DEPENDS hosthw_plans)
    add_custom_target(step_plans DEPENDS hosthw_plans)
endif()
