# SPDX-License-Identifier: GPL-3.0-or-later
# Build-time generation of all host native SIMD/crypto kernel tables in a single bulk ctil invocation:
#   - AES-CTR / CBC-DEC / XTS (static + dynamic tiered) -> aesctrpl.lisp, aesctrpl_dyn.lisp
#   - CRC-32 / CRC-32C / GHASH                          -> crchwpl.lisp
#   - Stitched AES-GCM                                  -> aesgcmpl.lisp
#   - SIMD Adler-32                                     -> adlerhwpl.lisp
#   - SIMD decompression (LZ4 / Inflate / Zstd)         -> decomphwpl.lisp
#   - SHA-256 / SHA-1                                   -> shahwpl.lisp
# Included via cmake/{aesctr,aesgcm,crchw,shahw,adlerhw,decomphw}.cmake by kit.cmake and tests/lib/tests.cmake.
include_guard(GLOBAL)

set(XSPE_AESCTR_PLANS "")
set(XSPE_AESCTR_PLANS_DYN "")
set(XSPE_SHAHW_PLANS "")
set(XSPE_CRCHW_PLANS "")
set(XSPE_ADLERHW_PLANS "")
set(XSPE_DECOMPHW_PLANS "")
set(XSPE_AESGCM_PLANS "")

if((XSPE_HOST STREQUAL "x86" OR XSPE_HOST STREQUAL "a64") AND NOT XSPE_PLATFORM STREQUAL "dos")
    set(XSPE_AESCTR_PLANS ${XSPE_GEN_DIR}/aesctrpl.lisp)
    set(XSPE_AESCTR_PLANS_DYN ${XSPE_GEN_DIR}/aesctrpl_dyn.lisp)
    set(XSPE_SHAHW_PLANS ${XSPE_GEN_DIR}/shahwpl.lisp)
    set(XSPE_CRCHW_PLANS ${XSPE_GEN_DIR}/crchwpl.lisp)
    set(XSPE_ADLERHW_PLANS ${XSPE_GEN_DIR}/adlerhwpl.lisp)
    set(XSPE_DECOMPHW_PLANS ${XSPE_GEN_DIR}/decomphwpl.lisp)
    set(XSPE_AESGCM_PLANS ${XSPE_GEN_DIR}/aesgcmpl.lisp)

    set(_hosthw_bmodel "")
    if(DEFINED XSPE_BUILD_MODEL_LISP AND EXISTS "${XSPE_BUILD_MODEL_LISP}")
        set(_hosthw_bmodel ${XSPE_BUILD_MODEL_LISP})
    endif()

    set(_hosthw_sha_extra)
    if(XSPE_HOST STREQUAL "x86")
        if(DEFINED XSPE_X86_BUILD)
            set(_hosthw_isa ${XSPE_X86_BUILD})
        else()
            set(_hosthw_isa ${XSPE_X86})
        endif()
        if(NOT "${PROJECT_SOURCE_DIR}/src/isa/x86/cost/znver4.lisp" IN_LIST _hosthw_isa)
            set(_hosthw_sha_extra ${PROJECT_SOURCE_DIR}/src/isa/x86/cost/znver4.lisp)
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

    # 6: SHA-256 / SHA-1 (loads fallback znver4 cost model last if absent from build host)
    string(APPEND _hosthw_m "OUT|${XSPE_SHAHW_PLANS}\n")
    foreach(_se IN LISTS _hosthw_sha_extra)
        string(APPEND _hosthw_m "LOAD|${_se}\n")
    endforeach()
    string(APPEND _hosthw_m "LOAD|${_hosthw_dir}/shahw.lisp\n")
    string(APPEND _hosthw_m "SCRIPT|${PROJECT_SOURCE_DIR}/cmake/shahw.lisp\n")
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
        ${XSPE_AESGCM_PLANS} ${XSPE_ADLERHW_PLANS} ${XSPE_DECOMPHW_PLANS} ${XSPE_SHAHW_PLANS})
    set(_hosthw_deps
        ${_hosthw_base} ${_hosthw_sha_extra}
        ${_hosthw_dir}/aesctr.lisp ${_hosthw_dir}/crchw.lisp ${_hosthw_dir}/aesgcm.lisp
        ${_hosthw_dir}/adlerhw.lisp ${_hosthw_dir}/decomphw.lisp ${_hosthw_dir}/zstdhw.lisp
        ${_hosthw_dir}/shahw.lisp
        ${PROJECT_SOURCE_DIR}/cmake/aesctr.lisp ${PROJECT_SOURCE_DIR}/cmake/aesctr_dyn.lisp
        ${PROJECT_SOURCE_DIR}/cmake/crchw.lisp ${PROJECT_SOURCE_DIR}/cmake/aesgcm.lisp
        ${PROJECT_SOURCE_DIR}/cmake/adlerhw.lisp ${PROJECT_SOURCE_DIR}/cmake/decomphw.lisp
        ${PROJECT_SOURCE_DIR}/cmake/shahw.lisp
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
    add_custom_target(shahw_plans DEPENDS hosthw_plans)
endif()
