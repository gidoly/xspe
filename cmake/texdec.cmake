# SPDX-License-Identifier: GPL-3.0-or-later
# Build-time compilation of compressed texture decode compute shaders
# (src/present/texdecg.lisp -> core:grv -> src/isel/grvspv.lisp -> <build>/gen/texdecspv.lisp).
# Shared by kit.cmake (which also uses ${XSPE_GRVSPV_PLANS} when grvspv.lisp is in the kit)
# and by all Vulkan presenter tests loading ${XSPE_PRESENT_VK}.
include_guard(GLOBAL)

set(XSPE_GRVSPV_PLANS ${XSPE_GEN_DIR}/grvspvpl.lisp)
set(_texdec_vk_limits
    ${PROJECT_SOURCE_DIR}/src/isa/vk/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/vk/limits.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/vk/gen/limits.lisp
    ${XSPE_VK_LIMITS_LISP})
set(_texdec_grvspv_in ${XSPE_CORE} ${XSPE_SPIRV} ${_texdec_vk_limits}
    ${XSPE_ISEL_CORE} ${XSPE_ISEL_SPV} ${XSPE_ISEL_GRV}
    ${PROJECT_SOURCE_DIR}/src/isel/grvrules.lisp ${PROJECT_SOURCE_DIR}/src/isel/grvspv.lisp)
list(TRANSFORM _texdec_grvspv_in REPLACE "/fmodelexact\\.lisp$" "/fmodelunsafe.lisp")
add_custom_command(OUTPUT ${XSPE_GRVSPV_PLANS}
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> "-DINPUT=${_texdec_grvspv_in}"
        -DSCRIPT=${PROJECT_SOURCE_DIR}/cmake/grvspv.lisp -DOUT=${XSPE_GRVSPV_PLANS}
        -DWORKERS=${XSPE_CTIL_WORKERS} ${xspe_isplans_cache} -P ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
    DEPENDS ctil ${_texdec_grvspv_in} ${PROJECT_SOURCE_DIR}/cmake/grvspv.lisp ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
    COMMENT "isel: grv's plans on SPIR-V"
    JOB_POOL isel_plan
    VERBATIM)
add_custom_target(texdec_grvspv_plans DEPENDS ${XSPE_GRVSPV_PLANS})
if(TARGET vk_limits)
    add_dependencies(texdec_grvspv_plans vk_limits)
endif()

set(_texdec_spv_in ${XSPE_CORE} ${XSPE_SPIRV} ${XSPE_ISEL_CORE} ${XSPE_ISEL_SPV} ${XSPE_ISEL_GRV}
    ${PROJECT_SOURCE_DIR}/src/isel/grvspv.lisp ${XSPE_GRVSPV_PLANS}
    ${XSPE_CORE_CODEC} ${PROJECT_SOURCE_DIR}/src/present/swpkg.lisp ${PROJECT_SOURCE_DIR}/src/present/sxcd.lisp
    ${PROJECT_SOURCE_DIR}/src/present/sxgrv.lisp ${PROJECT_SOURCE_DIR}/src/present/sxgcd.lisp
    ${PROJECT_SOURCE_DIR}/src/core/gfx/texdeck.lisp ${PROJECT_SOURCE_DIR}/src/present/texdecg.lisp)
list(TRANSFORM _texdec_spv_in REPLACE "/fmodelexact\\.lisp$" "/fmodelunsafe.lisp")
add_custom_command(OUTPUT ${XSPE_TEXDEC_SPV_LISP}
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> "-DINPUT=${_texdec_spv_in}"
        -DSCRIPT=${PROJECT_SOURCE_DIR}/cmake/texdecspv.lisp -DOUT=${XSPE_TEXDEC_SPV_LISP}
        ${xspe_isplans_cache} -P ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
    DEPENDS ctil ${_texdec_spv_in} ${PROJECT_SOURCE_DIR}/cmake/texdecspv.lisp ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
    COMMENT "present: compressed texture decoders (texdecg -> grvspv)"
    JOB_POOL isel_plan
    VERBATIM)
add_custom_target(texdec_spv ALL DEPENDS ${XSPE_TEXDEC_SPV_LISP})
add_dependencies(texdec_spv texdec_grvspv_plans)
