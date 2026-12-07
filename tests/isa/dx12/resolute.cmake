# SPDX-License-Identifier: GPL-3.0-or-later
# Compiles dx12.h as pure C99, compiles dx12.c, present.c, and resolute_test.c
# with -std=c99 -Wall -Wextra -Werror, runs the offscreen D3D12 test with
# ID3D12Debug + ID3D12InfoQueue active, and verifies pixels and PPM dump.
include(${CMAKE_CURRENT_LIST_DIR}/../../prefix.cmake)
file(MAKE_DIRECTORY ${OUT})

file(WRITE ${OUT}/c99_check.c
    "#include \"dx12.h\"\nint main(void) { return 0; }\n")
execute_process(COMMAND ${CC} -std=c99 -O2 -ffp-contract=off -Wall -Wextra -Werror ${cc_prefix}
        -c ${OUT}/c99_check.c -I${RT}/common -I${RT}/dx12 -o ${OUT}/c99_check.o
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "dx12.h C99 check failed: ${err}")
endif()

foreach(src dx12.c present.c)
    get_filename_component(name ${src} NAME_WE)
    execute_process(COMMAND ${CC} -std=c99 -O2 -ffp-contract=off -Wall -Wextra -Werror ${cc_prefix}
            -c ${RT}/dx12/${src} -I${RT}/common -I${RT}/dx12 -o ${OUT}/${name}.o
        ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${src} C99 compile failed: ${err}")
    endif()
endforeach()

execute_process(COMMAND ${CC} -std=c99 -O2 -ffp-contract=off -Wall -Wextra -Werror ${cc_prefix}
        ${T}/resolute_test.c ${OUT}/dx12.o ${OUT}/present.o
        -I${RT}/common -I${RT}/dx12
        -ld3d12 -ldxgi -ldxguid
        -o ${OUT}/resolute_test.exe
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "resolute_test link failed: ${err}")
endif()

set(ppm_path ${OUT}/frame.ppm)
file(REMOVE ${ppm_path})
execute_process(COMMAND ${CMAKE_COMMAND} -E env
        ${prefix_env}_DX12_DEBUG=1
        ${OUT}/resolute_test.exe ${ppm_path}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
message("${out}${err}")
if(NOT rc EQUAL 0 OR NOT out MATCHES "dx12_resolute ok")
    message(FATAL_ERROR "resolute_test under D3D12 debug layer failed (${rc}): ${out}\n${err}")
endif()

if(NOT EXISTS ${ppm_path})
    message(FATAL_ERROR "PPM dump missing: ${ppm_path}")
endif()
file(SIZE ${ppm_path} ppm_size)
if(ppm_size LESS 12299)
    message(FATAL_ERROR "PPM dump too small (${ppm_size} bytes)")
endif()
file(READ ${ppm_path} ppm_hdr LIMIT 12 HEX)
# "P6\n64 64\n255\n" in hex: 50360a36342036340a323535
if(NOT ppm_hdr STREQUAL "50360a36342036340a323535")
    message(FATAL_ERROR "unexpected PPM header: ${ppm_hdr}")
endif()
