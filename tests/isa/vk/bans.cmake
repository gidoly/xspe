# SPDX-License-Identifier: GPL-3.0-or-later
# Configure-time bans.h matching and OpSRem fallback verification.
cmake_minimum_required(VERSION 3.28)
# ctil's options from the test (-DCTIL_OPTS=@<file>, tests/CMakeLists.txt): ctil reads no environment variable
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../../caches.cmake)
foreach(v CTIL SRC OUT LISP SPEC API PREFIX VKDEVICE BANS)
    if(NOT DEFINED ${v})
        message(FATAL_ERROR "bans.cmake: -D${v}=... is required")
    endif()
endforeach()
include(${SRC}/cmake/vkbans.cmake)
file(MAKE_DIRECTORY ${OUT})

# 1. Read bans.h and verify driver/version matching
xspe_vk_bans_read("${BANS}" t)
if(t.count LESS 20)
    message(FATAL_ERROR "bans.cmake: expected at least 20 entries in ${BANS}, got ${t.count}")
endif()

function(check_holding label drv ver sys expected)
    xspe_vk_ban_version(raw "${drv}" "${ver}")
    if(raw_error)
        message(FATAL_ERROR "${label}: ${raw_error}")
    endif()
    set(hits)
    math(EXPR last "${t.count} - 1")
    foreach(i RANGE ${last})
        xspe_vk_ban_holds(t ${i} "${drv}" "${raw}" "${sys}" h)
        if(h)
            list(APPEND hits "${t.${i}.key}:${t.${i}.action}")
        endif()
    endforeach()
    list(JOIN hits " " got)
    if(NOT got STREQUAL expected)
        message(FATAL_ERROR "${label}: got '${got}', expected '${expected}'")
    endif()
endfunction()

check_holding("nvidia 621.01 windows" nvidia 621.01 windows
    "vkCmdClearAttachments:warn OpSRem:off shaderDenormPreserveFloat16:off Location:prefer VK_EXT_fragment_shader_interlock.fragmentShaderPixelInterlock:prefer VK_EXT_depth_clamp_control:off")
check_holding("nvidia 620.85.02 linux" nvidia 620.85.02 linux
    "vkCmdClearAttachments:warn OpSRem:off shaderDenormPreserveFloat16:off Location:prefer VK_EXT_fragment_shader_interlock.fragmentShaderPixelInterlock:prefer VK_EXT_depth_clamp_control:off")
check_holding("nvidia 595.84.0 windows" nvidia 595.84.0 windows
    "vkCmdClearAttachments:warn shaderDenormPreserveFloat16:off Location:prefer VK_EXT_fragment_shader_interlock.fragmentShaderPixelInterlock:prefer VK_EXT_depth_clamp_control:off")
check_holding("nvidia 595.83.0 windows" nvidia 595.83.0 windows
    "vkCmdClearAttachments:warn shaderDenormPreserveFloat16:off Location:prefer VK_EXT_fragment_shader_interlock.fragmentShaderPixelInterlock:prefer VK_EXT_descriptor_heap:off VK_EXT_depth_clamp_control:off")
check_holding("nvidia 594.99.0 windows" nvidia 594.99.0 windows
    "vkCmdClearAttachments:warn shaderDenormPreserveFloat16:off Location:prefer VK_KHR_present_id2:off VK_EXT_fragment_shader_interlock.fragmentShaderPixelInterlock:prefer VK_EXT_descriptor_heap:off VK_EXT_depth_clamp_control:off")
check_holding("nvidia 580.119.02 linux" nvidia 580.119.02 linux
    "vkCmdClearAttachments:warn shaderDenormPreserveFloat16:off Location:prefer VK_KHR_present_id2:off VK_EXT_fragment_shader_interlock.fragmentShaderPixelInterlock:prefer VK_EXT_descriptor_heap:off VK_EXT_depth_clamp_control:off")
check_holding("nvidia 580.105 freebsd" nvidia 580.105 freebsd
    "vkCmdClearAttachments:warn VK_EXT_vertex_input_dynamic_state:off shaderDenormPreserveFloat16:off Location:prefer VK_KHR_present_id2:off VK_EXT_fragment_shader_interlock.fragmentShaderPixelInterlock:prefer VK_EXT_descriptor_heap:off VK_EXT_depth_clamp_control:off")
check_holding("turnip 26.2.99 android" turnip 26.2.99 android
    "OpConvertSToF:off OpConvertUToF:off Fma:warn OpImageSampleExplicitLod:warn VK_EXT_custom_border_color:warn")
check_holding("lavapipe 0.0.1 freebsd" lavapipe 0.0.1 freebsd "")

# 2. Generate vklimits.lisp with NVIDIA versions (621.01, 595.83.0, 580.105), turnip, and unbanned
foreach(case banned nv595_83 nv580_105 turnip unbanned)
    if(case STREQUAL "banned")
        set(drv "nvidia 621.01")
        set(sys Windows)
    elseif(case STREQUAL "nv595_83")
        set(drv "nvidia 595.83.0")
        set(sys Windows)
    elseif(case STREQUAL "nv580_105")
        set(drv "nvidia 580.105")
        set(sys Linux)
    elseif(case STREQUAL "turnip")
        set(drv "turnip 26.2.99")
        set(sys Android)
    else()
        set(drv "")
        set(sys Windows)
    endif()
    file(MAKE_DIRECTORY ${OUT}/${case})
    execute_process(COMMAND ${CMAKE_COMMAND} -DMODE=spec -DSPEC=${SPEC} -DAPI=${API} -DPREFIX=${PREFIX}
        -DOUT=${OUT}/${case} -DBANS=${BANS} -DSRC=${SRC} -DSYSTEM=${sys} "-DDRIVER=${drv}" -P ${VKDEVICE}
        RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "vkdevice.cmake (${case}) failed")
    endif()
    set(lisp)
    foreach(f ${LISP})
        if(f MATCHES "/vklimits\\.lisp$")
            set(f ${OUT}/${case}/vklimits.lisp)
        elseif(f MATCHES "/gpumodel\\.lisp$")
            continue()
        endif()
        list(APPEND lisp ${f})
    endforeach()
    if(case STREQUAL "banned")
        set(spv_out ${OUT}/banned_sx.spv)
        file(WRITE ${OUT}/set_spv.lisp "(defvar isa.vk::*vk-bans-spv-out* \"${spv_out}\")\n")
        list(APPEND lisp ${OUT}/set_spv.lisp)
    endif()
    execute_process(COMMAND ${CTIL} --eval ${ctil_cache_args} ${lisp} ${SRC}/tests/isa/vk/bans.lisp
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    message("${out}${err}")
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "bans.lisp (${case}) failed (${rc})")
    endif()
endforeach()

# 3. Validate the banned sx SPIR-V module if spirv-val is available
if(DEFINED VAL AND EXISTS "${VAL}")
    execute_process(COMMAND ${VAL} ${OUT}/banned_sx.spv
        OUTPUT_VARIABLE vout ERROR_VARIABLE verr RESULT_VARIABLE vrc)
    if(NOT vrc EQUAL 0)
        message(FATAL_ERROR "spirv-val failed on banned_sx.spv (${vrc}): ${vout}${verr}")
    endif()
    message("spirv-val banned_sx.spv: ok")
endif()
