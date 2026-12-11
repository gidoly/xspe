# SPDX-License-Identifier: GPL-3.0-or-later
# Lower Lisp with ctil --emit ... -R unix,metal, compile C99 + Objective-C MRC
# (-fno-objc-arc -Wall -Wextra -Werror), run live on Apple Silicon under
# MTL_DEBUG_LAYER=1, and compare stdout (plus optional golden file).
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)
file(MAKE_DIRECTORY "${OUT}")
include(${CMAKE_CURRENT_LIST_DIR}/../../cmake/rsp.cmake)
xspe_write_rsp("${OUT}/mtl_gpu.rsp" ${INPUT})

execute_process(COMMAND ${CTIL} --emit "${OUT}/mtl_gpu.c" -R unix,metal ${ctil_prefix} "@${OUT}/mtl_gpu.rsp"
    ERROR_VARIABLE err RESULT_VARIABLE rc)
file(REMOVE "${OUT}/mtl_gpu.rsp")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit failed (${rc}): ${err}")
endif()

execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror
        -Wno-unused-variable -Wno-unused-label -Wno-unused-parameter -Wno-unused-function -Wno-unused-but-set-variable
        ${cc_prefix} -c ${OUT}/mtl_gpu.c
        -I${RT}/common -I${RT}/unix -I${RT}/metal -I${OUT}
        -o ${OUT}/mtl_gpu.o
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "mtl_gpu.c C99 compile failed (${rc}): ${err}")
endif()

foreach(src unix.c media.c)
    get_filename_component(stem ${src} NAME_WE)
    execute_process(COMMAND ${CC} -std=c99 -O2 -Wall -Wextra -Werror ${cc_prefix}
            -c ${RT}/unix/${src} -I${RT}/common -I${RT}/unix -I${RT}/metal -I${OUT}
            -o ${OUT}/${stem}.o
        ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${src} compile failed (${rc}): ${err}")
    endif()
endforeach()

execute_process(COMMAND ${CC} -std=c99 -O2 -Wall -Wextra -Werror ${cc_prefix}
        -c ${RT}/metal/guest.c -I${RT}/common -I${RT}/unix -I${RT}/vulkan -I${RT}/metal -I${OUT}
        -o ${OUT}/guest.o
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "guest.c compile failed (${rc}): ${err}")
endif()

foreach(src metal.m present.m)
    get_filename_component(stem ${src} NAME_WE)
    execute_process(COMMAND ${CC} -x objective-c -fno-objc-arc -O2 -Wall -Wextra -Werror ${cc_prefix}
            -c ${RT}/metal/${src} -I${RT}/common -I${RT}/metal -I${OUT}
            -o ${OUT}/${stem}.o
        ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${src} MRC compile failed (${rc}): ${err}")
    endif()
endforeach()

execute_process(COMMAND ${CC} -fno-objc-arc -Wall -Wextra -Werror ${cc_prefix}
        ${OUT}/mtl_gpu.o ${OUT}/unix.o ${OUT}/media.o ${OUT}/guest.o ${OUT}/metal.o ${OUT}/present.o
        -framework Metal -framework QuartzCore -framework Foundation -framework AppKit -lm -pthread
        -o ${OUT}/mtl_gpu
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "mtl_gpu link failed (${rc}): ${err}")
endif()

execute_process(COMMAND ${CMAKE_COMMAND} -E env
        MTL_DEBUG_LAYER=1
        MTL_DEBUG_LAYER_ERROR_MODE=assert
        MTL_DEBUG_LAYER_WARNING_MODE=assert
        MTL_DEBUG_LAYER_VALIDATE_LOAD_ACTIONS=1
        MTL_DEBUG_LAYER_VALIDATE_STORE_ACTIONS=1
        MTL_DEBUG_LAYER_VALIDATE_UNRETAINED_RESOURCES=4
        "${OUT}/mtl_gpu"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "mtl_gpu failed (${rc}): ${out}\n${err}")
endif()
if(out MATCHES "FAIL:")
    message(FATAL_ERROR "mtl_gpu reported failure: ${out}\n${err}")
endif()
if(err MATCHES "validation|MTLDebug|error:|warning:")
    message(FATAL_ERROR "Metal validation output on stderr: ${err}")
endif()
if(EXPECTED)
    if(ACCEPT)
        file(WRITE "${EXPECTED}" "${out}")
    else()
        file(READ "${EXPECTED}" exp)
        string(REPLACE "\r\n" "\n" out_n "${out}")
        string(REPLACE "\r\n" "\n" exp_n "${exp}")
        if(NOT out_n STREQUAL exp_n)
            message(FATAL_ERROR "output differs from ${EXPECTED}:\ngot:\n${out_n}\nexpected:\n${exp_n}")
        endif()
    endif()
endif()
message(STATUS "${out}")
