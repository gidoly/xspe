# SPDX-License-Identifier: GPL-3.0-or-later
# Runtime verification of configure-time driver bans (bans.h + vklimits.h) against stand-in devices,
# plus present.c against a mismatched vklimits.h on a live GPU when Vulkan is present.
cmake_minimum_required(VERSION 3.28)
foreach(v CC PREFIX SRC RT T GEN SPEC API VKDEVICE BANS OUT)
    if(NOT DEFINED ${v})
        message(FATAL_ERROR "bans_runtime.cmake: -D${v}=... is required")
    endif()
endforeach()
include(${SRC}/tests/prefix.cmake)
file(MAKE_DIRECTORY ${OUT})

function(run_standin label mode drv sys def)
    file(MAKE_DIRECTORY ${OUT}/${label})
    execute_process(COMMAND ${CMAKE_COMMAND} -DMODE=${mode} -DSPEC=${SPEC} -DAPI=${API} -DPREFIX=kit
        -DOUT=${OUT}/${label} -DBANS=${BANS} -DSRC=${SRC} -DSYSTEM=${sys} "-DDRIVER=${drv}" -P ${VKDEVICE}
        RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "vkdevice.cmake (${label}) failed (${rc})")
    endif()
    set(cc_case ${CC})
    list(REMOVE_ITEM cc_case "-I${GEN}")
    set(extra_flags)
    if(mode STREQUAL "dynamic")
        if(NOT DEFINED VKINC OR VKINC STREQUAL "")
            return()
        endif()
        set(extra_flags -Wno-unused-function -I${VKINC})
    endif()
    execute_process(COMMAND ${cc_case} -std=c99 -O2 -Wall -Wextra -Werror ${extra_flags} -D${def}
            -I${OUT}/${label} -I${RT}/vulkan ${T}/bans_runtime.c -o ${OUT}/${label}/bans_runtime
        OUTPUT_VARIABLE cout ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "compiling bans_runtime.c (${label}) failed (${rc}): ${cout}${err}")
    endif()
    execute_process(COMMAND ${OUT}/${label}/bans_runtime ${OUT}/${label}/out.txt
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    message("${out}${err}")
    if(NOT rc EQUAL 0 OR NOT out MATCHES "bans_runtime ok")
        message(FATAL_ERROR "bans_runtime (${label}) failed (${rc}): ${out}${err}")
    endif()
endfunction()

run_standin(nvidia621 spec "nvidia 621.01" Windows CASE_NVIDIA621)
run_standin(turnip26 spec "turnip 26.2.99" Android CASE_TURNIP26)
run_standin(spec spec "" Windows CASE_SPEC)
run_standin(dynamic dynamic "" Windows CASE_DYNAMIC)

# Live present.c device-open check with a deliberate build/runtime mismatch when Vulkan is installed.
if(DEFINED VKINC AND NOT VKINC STREQUAL "" AND DEFINED VKLIB AND NOT VKLIB STREQUAL "")
    set(live_drv "turnip 26.2.99")
    set(live_sys Android)
    set(live_entry "OpConvertSToF")
    if(EXISTS "${GEN}/vklimits.h")
        file(READ "${GEN}/vklimits.h" build_h)
        if(build_h MATCHES "BAN_BUILD_DRIVER_NAME \"turnip\"")
            set(live_drv "nvidia 621.01")
            set(live_sys Windows)
            set(live_entry "OpSRem")
        endif()
    endif()
    file(MAKE_DIRECTORY ${OUT}/live)
    execute_process(COMMAND ${CMAKE_COMMAND} -DMODE=spec -DSPEC=${SPEC} -DAPI=${API} -DPREFIX=kit
        -DOUT=${OUT}/live -DBANS=${BANS} -DSRC=${SRC} -DSYSTEM=${live_sys} "-DDRIVER=${live_drv}" -P ${VKDEVICE}
        RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "vkdevice.cmake (live) failed (${rc})")
    endif()
    if(WIN32)
        set(plat_inc -I${RT}/unix -I${RT}/win32)
        set(plat_src ${RT}/win32/win32.c)
        set(plat_libs ${VKLIB} -lpthread)
        set(live_bin ${OUT}/live/live.exe)
    else()
        set(plat_inc -I${RT}/unix)
        set(plat_src ${RT}/unix/unix.c ${RT}/unix/media.c ${RT}/unix/oss.c)
        set(plat_libs ${VKLIB} -lm -pthread)
        set(live_bin ${OUT}/live/live)
    endif()
    # the build's GPU by identity (cmake/vkgpuid.cmake): the live check opens it, as the kit does
    if(EXISTS "${GEN}/vkgpu.h")
        file(COPY_FILE "${GEN}/vkgpu.h" "${OUT}/live/vkgpu.h")
    endif()
    set(cc_live ${CC})
    list(REMOVE_ITEM cc_live "-I${GEN}")
    execute_process(COMMAND ${cc_live} -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror
            -Wno-unused-parameter -Wno-unused-function -DBANS_RUNTIME_LIVE ${cc_prefix}
            -I${OUT}/live -I${RT}/common ${plat_inc} -I${RT}/vulkan -I${VKINC}
            ${T}/bans_runtime.c ${plat_src} ${RT}/vulkan/vulkan.c ${RT}/vulkan/present.c ${plat_libs}
            -o ${live_bin}
        OUTPUT_VARIABLE cout ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "compiling live bans_runtime failed (${rc}): ${cout}${err}")
    endif()
    execute_process(COMMAND ${live_bin} WORKING_DIRECTORY ${OUT}/live
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    message("${out}${err}")
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "live bans_runtime exited ${rc}: ${out}${err}")
    endif()
    if(NOT err MATCHES "SKIP: no Vulkan device")
        if(NOT err MATCHES "present: driver ban mismatch: ${live_entry}" OR NOT err MATCHES "${live_drv}" OR
           NOT err MATCHES "by this driver \\(")
            message(FATAL_ERROR "live present.c did not report mismatch for ${live_entry} / ${live_drv}:\n${err}")
        endif()
    endif()
endif()
