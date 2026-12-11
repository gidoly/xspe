# SPDX-License-Identifier: GPL-3.0-or-later
# Runtime verification of XSPE_VK_LIMITS=dynamic floor refusal:
# 1. Deterministic stand-in tests of kit_vk_rt_fill on conforming, limit-shortfall,
#    feature-shortfall, and API-version-shortfall mock devices.
# 2. Live present.c device-open refusal on the host GPU when Vulkan is installed,
#    compiled against a generated dynamic vklimits.h with a raised floor.
foreach(v CC PREFIX SRC RT T GEN SPEC API VKDEVICE BANS OUT)
    if(NOT DEFINED ${v})
        message(FATAL_ERROR "floor_refusal.cmake: -D${v}=... is required")
    endif()
endforeach()
include(${SRC}/tests/prefix.cmake)
file(MAKE_DIRECTORY ${OUT}/dyn ${OUT}/raised)

execute_process(COMMAND ${CMAKE_COMMAND} -DMODE=dynamic -DSPEC=${SPEC} -DAPI=${API} -DPREFIX=kit
    -DOUT=${OUT}/dyn -DBANS=${BANS} -DSRC=${SRC} -P ${VKDEVICE}
    RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT EXISTS ${OUT}/dyn/vklimits.h)
    message(FATAL_ERROR "vkdevice.cmake (dynamic) failed (${rc})")
endif()

# Patch a test-only impossible numeric floor into a copy of the generated dynamic vklimits.h.
file(READ ${OUT}/dyn/vklimits.h dyn_h)
set(needle "kit_vk_rt.max_push_constants_size < 128")
set(raised "kit_vk_rt.max_push_constants_size < 0x7fffffff")
string(REPLACE "${needle}" "${raised}" raised_h "${dyn_h}")
if(raised_h STREQUAL dyn_h)
    message(FATAL_ERROR "floor_refusal.cmake: could not patch '${needle}' in generated vklimits.h")
endif()
file(WRITE ${OUT}/raised/vklimits.h "${raised_h}")

set(vk_inc "${VKINC}")
if(NOT DEFINED vk_inc OR vk_inc STREQUAL "")
    # Fallback header declarations only when Vulkan SDK headers are absent; live test stays skipped.
    file(MAKE_DIRECTORY ${OUT}/stub_vk/vulkan)
    file(WRITE ${OUT}/stub_vk/vulkan/vulkan.h
"#ifndef XSPE_STUB_VULKAN_H
#define XSPE_STUB_VULKAN_H
#include <stdint.h>
#define VKAPI_ATTR
#define VKAPI_CALL
typedef uint32_t VkBool32;
typedef uint64_t VkDeviceSize;
typedef uint32_t VkSampleCountFlags;
typedef uint32_t VkShaderStageFlags;
typedef uint32_t VkSubgroupFeatureFlags;
typedef uint32_t VkResolveModeFlags;
typedef uint32_t VkStructureType;
typedef struct VkPhysicalDevice_T *VkPhysicalDevice;
#define VK_TRUE 1u
#define VK_FALSE 0u
#define VK_MAX_PHYSICAL_DEVICE_NAME_SIZE 256
#define VK_MAX_EXTENSION_NAME_SIZE 256
#define VK_MAKE_API_VERSION(v, maj, min, pat) (((uint32_t)(v) << 29) | ((uint32_t)(maj) << 22) | ((uint32_t)(min) << 12) | (uint32_t)(pat))
#define VK_API_VERSION_MAJOR(v) (((uint32_t)(v) >> 22) & 0x7Fu)
#define VK_API_VERSION_MINOR(v) (((uint32_t)(v) >> 12) & 0x3FFu)
#define VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FEATURES_2 1000059000u
#define VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2 1000059001u
#define VK_SHADER_STAGE_COMPUTE_BIT 0x20u
#define VK_SHADER_STAGE_FRAGMENT_BIT 0x10u
#define VK_SUBGROUP_FEATURE_BASIC_BIT 1u
#define VK_RESOLVE_MODE_SAMPLE_ZERO_BIT 1u
typedef struct VkBaseOutStructure { VkStructureType sType; struct VkBaseOutStructure *pNext; } VkBaseOutStructure;
typedef struct VkExtensionProperties { char extensionName[VK_MAX_EXTENSION_NAME_SIZE]; uint32_t specVersion; } VkExtensionProperties;
typedef struct VkPhysicalDeviceLimits {
\tuint32_t maxImageDimension1D, maxImageDimension2D, maxImageDimension3D, maxImageDimensionCube, maxImageArrayLayers;
\tuint32_t maxTexelBufferElements, maxUniformBufferRange, maxStorageBufferRange, maxPushConstantsSize;
\tuint32_t maxMemoryAllocationCount, maxSamplerAllocationCount;
\tVkDeviceSize bufferImageGranularity, sparseAddressSpaceSize;
\tuint32_t maxBoundDescriptorSets, maxPerStageDescriptorSamplers, maxPerStageDescriptorUniformBuffers;
\tuint32_t maxPerStageDescriptorStorageBuffers, maxPerStageDescriptorSampledImages, maxPerStageDescriptorStorageImages;
\tuint32_t maxPerStageDescriptorInputAttachments, maxPerStageResources, maxDescriptorSetSamplers;
\tuint32_t maxDescriptorSetUniformBuffers, maxDescriptorSetUniformBuffersDynamic, maxDescriptorSetStorageBuffers;
\tuint32_t maxDescriptorSetStorageBuffersDynamic, maxDescriptorSetSampledImages, maxDescriptorSetStorageImages;
\tuint32_t maxDescriptorSetInputAttachments, maxVertexInputAttributes, maxVertexInputBindings;
\tuint32_t maxVertexInputAttributeOffset, maxVertexInputBindingStride, maxVertexOutputComponents;
\tuint32_t maxFragmentInputComponents, maxFragmentOutputAttachments, maxFragmentCombinedOutputResources;
\tuint32_t maxComputeSharedMemorySize, maxComputeWorkGroupCount[3], maxComputeWorkGroupInvocations;
\tuint32_t maxComputeWorkGroupSize[3], subPixelPrecisionBits, subTexelPrecisionBits, mipmapPrecisionBits;
\tuint32_t maxDrawIndexedIndexValue;
\tfloat maxSamplerLodBias, maxSamplerAnisotropy;
\tuint32_t maxViewports, maxViewportDimensions[2];
\tfloat viewportBoundsRange[2];
\tuint32_t viewportSubPixelBits;
\tsize_t minMemoryMapAlignment;
\tVkDeviceSize minTexelBufferOffsetAlignment, minUniformBufferOffsetAlignment, minStorageBufferOffsetAlignment;
\tint32_t minTexelOffset;
\tuint32_t maxTexelOffset;
\tint32_t minTexelGatherOffset;
\tuint32_t maxTexelGatherOffset;
\tuint32_t maxFramebufferWidth, maxFramebufferHeight, maxFramebufferLayers;
\tVkSampleCountFlags framebufferColorSampleCounts, framebufferDepthSampleCounts, framebufferStencilSampleCounts, framebufferNoAttachmentsSampleCounts;
\tuint32_t maxColorAttachments;
\tVkSampleCountFlags sampledImageColorSampleCounts, sampledImageIntegerSampleCounts, sampledImageDepthSampleCounts, sampledImageStencilSampleCounts, storageImageSampleCounts;
\tuint32_t maxSampleMaskWords, maxClipDistances, maxCullDistances, maxCombinedClipAndCullDistances;
\tfloat pointSizeRange[2], lineWidthRange[2], pointSizeGranularity, lineWidthGranularity;
\tVkDeviceSize optimalBufferCopyOffsetAlignment, optimalBufferCopyRowPitchAlignment, nonCoherentAtomSize;
} VkPhysicalDeviceLimits;
typedef struct VkPhysicalDeviceProperties { uint32_t apiVersion; char deviceName[VK_MAX_PHYSICAL_DEVICE_NAME_SIZE]; VkPhysicalDeviceLimits limits; } VkPhysicalDeviceProperties;
typedef struct VkPhysicalDeviceFeatures { VkBool32 robustBufferAccess; } VkPhysicalDeviceFeatures;
typedef struct VkPhysicalDeviceFeatures2 { VkStructureType sType; void *pNext; VkPhysicalDeviceFeatures features; } VkPhysicalDeviceFeatures2;
typedef struct VkPhysicalDeviceProperties2 { VkStructureType sType; void *pNext; VkPhysicalDeviceProperties properties; } VkPhysicalDeviceProperties2;
#endif
")
    set(vk_inc "${OUT}/stub_vk")
endif()

function(run_standin label hdr_dir def expect_err)
    set(cc_case ${CC})
    list(REMOVE_ITEM cc_case "-I${GEN}")
    if(WIN32)
        set(bin "${OUT}/standin_${label}.exe")
    else()
        set(bin "${OUT}/standin_${label}")
    endif()
    execute_process(COMMAND ${cc_case} -std=c99 -O2 -Wall -Wextra -Werror -Wno-unused-function -D${def}
            -I${hdr_dir} -I${vk_inc} ${T}/floor_refusal.c -o ${bin}
        OUTPUT_VARIABLE cout ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "compiling floor_refusal.c (${label}) failed (${rc}): ${cout}${err}")
    endif()
    execute_process(COMMAND ${bin} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    message("${out}${err}")
    if(NOT rc EQUAL 0 OR NOT out MATCHES "floor_refusal ok")
        message(FATAL_ERROR "floor_refusal (${label}) failed (${rc}): ${out}${err}")
    endif()
    if(expect_err STREQUAL "")
        if(NOT err STREQUAL "")
            message(FATAL_ERROR "floor_refusal (${label}) expected empty stderr, got:\n${err}")
        endif()
    elseif(NOT err MATCHES "${expect_err}")
        message(FATAL_ERROR "floor_refusal (${label}) stderr did not match /${expect_err}/:\n${err}")
    endif()
endfunction()

run_standin(pass ${OUT}/dyn CASE_PASS "")
run_standin(limit ${OUT}/raised CASE_LIMIT
    "present: MockGPU: maxPushConstantsSize \\(kit_vk_rt\\.max_push_constants_size < 0x7fffffff\\) is below the Vulkan ${API} spec's requirement")
run_standin(feature ${OUT}/dyn CASE_FEATURE
    "present: MockGPU has no robustBufferAccess, which the Vulkan ${API} spec requires")
run_standin(apiver ${OUT}/dyn CASE_APIVER
    "present: MockGPU has Vulkan 1\\.1, the build wants ${API} \\(XSPE_VK_API\\)")

# Live present.c device-open refusal on the host GPU when Vulkan is installed.
if(DEFINED VKINC AND NOT VKINC STREQUAL "" AND DEFINED VKLIB AND NOT VKLIB STREQUAL "")
    if(EXISTS "${GEN}/vkgpu.h")
        file(COPY_FILE "${GEN}/vkgpu.h" "${OUT}/raised/vkgpu.h")
    endif()
    if(WIN32)
        set(plat_inc -I${RT}/unix -I${RT}/win32)
        set(plat_src ${RT}/win32/win32.c)
        set(plat_libs ${VKLIB} -lpthread)
        set(live_bin ${OUT}/raised/live.exe)
    else()
        set(plat_inc -I${RT}/unix)
        set(plat_src ${RT}/unix/unix.c ${RT}/unix/media.c ${RT}/unix/oss.c)
        set(plat_libs ${VKLIB} -lm -pthread)
        set(live_bin ${OUT}/raised/live)
    endif()
    set(cc_live ${CC})
    list(REMOVE_ITEM cc_live "-I${GEN}")
    execute_process(COMMAND ${cc_live} -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror
            -Wno-unused-parameter -Wno-unused-function -DKIT_VK_DYNAMIC -DFLOOR_LIVE ${cc_prefix}
            -I${OUT}/raised -I${RT}/common ${plat_inc} -I${RT}/vulkan -I${VKINC}
            ${T}/floor_refusal.c ${plat_src} ${RT}/vulkan/vulkan.c ${RT}/vulkan/present.c ${plat_libs}
            -o ${live_bin}
        OUTPUT_VARIABLE cout ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "compiling live floor_refusal failed (${rc}): ${cout}${err}")
    endif()
    execute_process(COMMAND ${live_bin} WORKING_DIRECTORY ${OUT}/raised
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    message("${out}${err}")
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "live floor_refusal exited ${rc}: ${out}${err}")
    endif()
    if(err MATCHES "present: Vulkan device")
        if(NOT err MATCHES "present: .*: maxPushConstantsSize \\(kit_vk_rt\\.max_push_constants_size < 0x7fffffff\\) is below the Vulkan ${API} spec's requirement")
            message(FATAL_ERROR "live present.c did not report expected raised-floor refusal:\n${err}")
        endif()
    else()
        message("SKIP: no live Vulkan device for present_vk_floor_refusal live check")
    endif()
endif()
