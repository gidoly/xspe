# SPDX-License-Identifier: GPL-3.0-or-later
# Compile and run vk_compute_pool.c against the live Vulkan resolute.
# Checks: (1) 5,000 n==0 dispatches reuse comp_empty_set, (2) n==1 dispatches grow
# dynamically past P.cap.sets into pool #2, (3) subsequent frames reset/reuse pools with 0 VUID errors.
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
if(WIN32)
    set(plat_inc -I${RT}/unix -I${RT}/win32)
    set(plat_src ${RT}/win32/win32.c)
    set(plat_libs ${VKLIB} -lpthread)
    set(test_bin ${OUT}/vk_compute_pool.exe)
else()
    set(plat_inc -I${RT}/unix)
    set(plat_src ${RT}/unix/unix.c ${RT}/unix/media.c ${RT}/unix/oss.c)
    set(plat_libs ${VKLIB} -lm -pthread)
    set(test_bin ${OUT}/vk_compute_pool)
endif()

set(flags -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror -Wno-unused-parameter -Wno-unused-function ${cc_prefix})

execute_process(COMMAND ${CC} ${flags} -I${GEN} -I${RT}/common ${plat_inc} -I${RT}/vulkan -I${VKINC}
        ${T}/vk_compute_pool.c ${plat_src} ${RT}/vulkan/vulkan.c
        ${plat_libs} -o ${test_bin}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling vk_compute_pool failed: ${err}")
endif()

execute_process(COMMAND ${test_bin} WORKING_DIRECTORY ${OUT}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
message("${out}${err}")
if(out MATCHES "SKIP: ")
    return()
endif()
if(NOT rc EQUAL 0 OR NOT out MATCHES "vk_compute_pool ok")
    message(FATAL_ERROR "vk_compute_pool failed (${rc}): ${out} ${err}")
endif()
if(err MATCHES "VUID-|Validation Error|not allocated" OR out MATCHES "VUID-|Validation Error|not allocated")
    message(FATAL_ERROR "vk_compute_pool validation/allocation error: ${out}${err}")
endif()
