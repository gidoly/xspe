# SPDX-License-Identifier: GPL-3.0-or-later
# Lower and run a minimal machine binary whose machine-boot returns fmt-e-io (-1),
# checking that missing/unreadable IMAGE prints both the image name and the reason.
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)
file(MAKE_DIRECTORY ${OUT})
if(WIN32)
    set(plat_res win32)
    set(plat_inc -I${RT}/unix -I${RT}/win32)
    set(plat_src ${RT}/win32/win32.c)
    set(plat_libs ${VKLIB} -lpthread)
    set(out_bin ${OUT}/boot_error_bin.exe)
else()
    set(plat_res unix)
    set(plat_inc -I${RT}/unix)
    set(plat_src ${RT}/unix/unix.c ${RT}/unix/media.c)
    set(plat_libs ${VKLIB} -lm -pthread)
    set(out_bin ${OUT}/boot_error_bin)
endif()
execute_process(COMMAND ${CTIL} --emit ${OUT}/boot_error_bin.c -R ${plat_res},vulkan ${ctil_prefix} ${INPUT}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit failed: ${err}")
endif()
set(flags -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror -Wno-unused-variable -Wno-unused-label
    -Wno-unused-parameter -Wno-unused-function -Wno-unused-but-set-variable ${cc_prefix})
execute_process(COMMAND ${CC} ${flags} -I${RT}/common ${plat_inc} -I${RT}/vulkan -I${VKINC}
        ${OUT}/boot_error_bin.c ${plat_src} ${RT}/vulkan/vulkan.c ${RT}/vulkan/present.c ${plat_libs}
        -o ${out_bin}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling boot_error_bin failed: ${err}")
endif()
execute_process(COMMAND ${out_bin} --no-gpu --log 0 no-such.swf
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
set(want "run: no-such.swf did not boot: -1, a host file is missing or unreadable\n")
if(NOT rc EQUAL 1 OR NOT out STREQUAL "${want}" OR NOT err STREQUAL "")
    message(FATAL_ERROR "boot_error_bin: exit ${rc} (wanted 1), stdout [${out}], stderr [${err}], wanted [${want}]")
endif()
message("${out}")
