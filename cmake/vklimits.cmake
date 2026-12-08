# SPDX-License-Identifier: GPL-3.0-or-later
# The build's Vulkan limits (src/isa/vk/limits.lisp, src/isa/vk/README.md "Limits").
# A build is made for one system: its limits are resolved here, at configure
# time, and are constants of the generated code.
#
#   XSPE_VK_LIMITS  device: the values of `vulkaninfo --json` for GPU XSPE_VK_GPU,
#                   checked against the spec (the default when vulkaninfo runs)
#                   spec: the spec's requirements at XSPE_VK_API (any conforming GPU)
#   XSPE_VK_API     the core version the build targets (1.3)
#   XSPE_VK_GPU     vulkaninfo's GPU index (0)
#   XSPE_VK_DRIVER  the driver the Vulkan driver bans (tools/ctil/resolute/vulkan/bans.h)
#                   are matched against: empty (the default), the build's device's
#                   driver as vulkaninfo reports it; or "NAME VERSION" (nvidia 621.01)
#
# Writes <build>/gen/vklimits.lisp (XSPE_VK_LIMITS_LISP, loaded after
# src/isa/vk/gen/limits.lisp), <build>/gen/vklimits.h (the same values as
# C #defines, in XSPE_GEN_DIR) and, for a device, <build>/gen/vkformats.lisp
# (XSPE_VK_FORMATS_LISP, its format features). The target vk_limits redoes it
# at every build, so a new driver is seen; files change only when the
# values do.
include_guard(GLOBAL)
set(XSPE_VK_API "1.3" CACHE STRING "the Vulkan core version the build targets (its spec requirements apply)")
set(XSPE_VK_GPU 0 CACHE STRING "the GPU (vulkaninfo's index) a device build takes its limits from")
set(XSPE_VK_DRIVER "" CACHE STRING
    "the driver the Vulkan bans are matched against, \"NAME VERSION\" (nvidia 621.01); empty: the build's device's")
find_program(XSPE_VULKANINFO vulkaninfo)
if(NOT DEFINED CACHE{XSPE_VK_LIMITS})
    set(xspe_vk_default spec)
    if(XSPE_VULKANINFO)
        execute_process(COMMAND ${XSPE_VULKANINFO} --summary RESULT_VARIABLE rc OUTPUT_QUIET ERROR_QUIET)
        if(rc EQUAL 0)
            set(xspe_vk_default device)
        endif()
    endif()
    set(XSPE_VK_LIMITS ${xspe_vk_default} CACHE STRING
        "where the Vulkan limits come from: device (vulkaninfo of XSPE_VK_GPU) or spec (the spec's minimums)")
endif()
set_property(CACHE XSPE_VK_LIMITS PROPERTY STRINGS device spec)
if(NOT XSPE_VK_LIMITS MATCHES "^(device|spec)$")
    message(FATAL_ERROR "XSPE_VK_LIMITS=${XSPE_VK_LIMITS}: device or spec")
endif()
if(XSPE_VK_LIMITS STREQUAL "device" AND NOT XSPE_VULKANINFO)
    message(FATAL_ERROR "XSPE_VK_LIMITS=device needs vulkaninfo (or -DXSPE_VK_LIMITS=spec)")
endif()

set(XSPE_GEN_DIR ${PROJECT_BINARY_DIR}/gen)
set(XSPE_VK_LIMITS_LISP ${XSPE_GEN_DIR}/vklimits.lisp)
set(XSPE_VK_FORMATS_LISP "")
if(XSPE_VK_LIMITS STREQUAL "device")
    set(XSPE_VK_FORMATS_LISP ${XSPE_GEN_DIR}/vkformats.lisp)
endif()
set(xspe_vk_bans_args -DBANS=${PROJECT_SOURCE_DIR}/tools/ctil/resolute/vulkan/bans.h
    -DSRC=${PROJECT_SOURCE_DIR} -DSYSTEM=${CMAKE_SYSTEM_NAME})
set_property(DIRECTORY ${PROJECT_SOURCE_DIR} APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS
    ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/vulkan/bans.h)
set(xspe_vkdevice_args -DMODE=${XSPE_VK_LIMITS} -DSPEC=${PROJECT_SOURCE_DIR}/src/isa/vk/gen/limits.lisp
    -DAPI=${XSPE_VK_API} -DPREFIX=${XSPE_PREFIX} -DOUT=${XSPE_GEN_DIR}
    -DVULKANINFO=${XSPE_VULKANINFO} -DGPU=${XSPE_VK_GPU} ${xspe_vk_bans_args} "-DDRIVER=${XSPE_VK_DRIVER}"
    -P ${CMAKE_CURRENT_LIST_DIR}/vkdevice.cmake)
set(xspe_vk_gpu_note "")
if(XSPE_VK_LIMITS STREQUAL "device")
    set(xspe_vk_gpu_note ", GPU ${XSPE_VK_GPU}")
endif()
execute_process(COMMAND ${CMAKE_COMMAND} -DSAY=ON ${xspe_vkdevice_args} COMMAND_ERROR_IS_FATAL ANY)
message(STATUS "Vulkan limits: ${XSPE_VK_LIMITS} (Vulkan ${XSPE_VK_API}${xspe_vk_gpu_note}), ${XSPE_VK_LIMITS_LISP}")
add_custom_target(vk_limits ALL COMMAND ${CMAKE_COMMAND} ${xspe_vkdevice_args}
    COMMENT "Vulkan limits (${XSPE_VK_LIMITS})" VERBATIM)

# xspe_vk_pinned(VAR SOURCE): VAR is XSPE_VK with the build's limits replaced
# by SOURCE's, `spec` or a device's `vulkaninfo --json` file. A test whose
# output depends on the limits (the format plans, the SPIR-V of the RSX's
# programs) takes these, so it prints the same in every build; a test that
# runs on the device keeps the build's. Made at configure time in
# <build>/gen/pinned-<name of SOURCE>/.
function(xspe_vk_pinned var source)
    if(source STREQUAL "spec")
        set(dir ${XSPE_GEN_DIR}/pinned-spec)
        set(mode spec)
        set(json)
    else()
        if(NOT EXISTS ${source})
            message(FATAL_ERROR "xspe_vk_pinned: ${source} is not spec and does not exist")
        endif()
        get_filename_component(stem ${source} NAME_WE)
        set(dir ${XSPE_GEN_DIR}/pinned-${stem})
        set(mode device)
        set(json -DJSON=${source})
    endif()
    execute_process(COMMAND ${CMAKE_COMMAND} -DMODE=${mode} -DSPEC=${PROJECT_SOURCE_DIR}/src/isa/vk/gen/limits.lisp
        -DAPI=${XSPE_VK_API} -DPREFIX=${XSPE_PREFIX} -DOUT=${dir} ${json} ${xspe_vk_bans_args}
        -P ${PROJECT_SOURCE_DIR}/cmake/vkdevice.cmake
        COMMAND_ERROR_IS_FATAL ANY)
    set(out)
    foreach(f ${XSPE_VK})
        if(f STREQUAL XSPE_VK_LIMITS_LISP)
            list(APPEND out ${dir}/vklimits.lisp)
        elseif(XSPE_VK_FORMATS_LISP AND f STREQUAL XSPE_VK_FORMATS_LISP)
        elseif(XSPE_GPU_MODEL_LISP AND f STREQUAL XSPE_GPU_MODEL_LISP)
            # the build GPU's cost model, which a pinned device is not
        else()
            list(APPEND out ${f})
            if(mode STREQUAL "device" AND f MATCHES "/src/isa/vk/gen/formats\\.lisp$")
                list(APPEND out ${dir}/vkformats.lisp)
            endif()
        endif()
    endforeach()
    set(${var} ${out} PARENT_SCOPE)
    # the C side: the compiler with the pinned vklimits.h ahead of the build's (XSPE_CC)
    set(cc ${CMAKE_C_COMPILER} ${XSPE_NATIVE_CFLAGS} -I${dir} -I${XSPE_GEN_DIR})
    string(REPLACE ";" "\\;" cc "${cc}")
    set(${var}_CC_ARG "-DCC=${cc}" PARENT_SCOPE)
endfunction()
