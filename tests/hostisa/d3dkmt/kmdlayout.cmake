# SPDX-License-Identifier: GPL-3.0-or-later
# Checks src/hostisa/d3dkmt/{wddm,nv}.lisp structs and constants against [NVDRIVER-WIN] wddm.rs and,
# when installed on Windows, Windows SDK <d3dkmthk.h>.
# cmake -DCTIL=... -DCC=... "-DINPUT=..." -DOUT=dir -P kmdlayout.cmake
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CTIL} --eval ${INPUT} OUTPUT_FILE ${OUT}/kmdlayout.c ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil failed (${rc}): ${err}")
endif()
set(wdk_flags)
if(WIN32)
    file(GLOB wdk_candidates "C:/Program Files (x86)/Windows Kits/10/Include/*/shared/d3dkmthk.h")
    list(SORT wdk_candidates ORDER DESCENDING)
    if(wdk_candidates)
        list(GET wdk_candidates 0 wdk_hdr)
        get_filename_component(wdk_shared "${wdk_hdr}" DIRECTORY)
        set(wdk_flags -DHAVE_WDK_D3DKMTHK=1 -Wno-unknown-pragmas -idirafter "${wdk_shared}")
    endif()
endif()
execute_process(COMMAND ${CC} -std=c99 -Wall -Wextra -Werror ${wdk_flags} ${OUT}/kmdlayout.c
        -o ${OUT}/kmdlayout${CMAKE_EXECUTABLE_SUFFIX}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling d3dkmt kmdlayout checks failed (${rc}): ${err}${out}")
endif()
execute_process(COMMAND ${OUT}/kmdlayout${CMAKE_EXECUTABLE_SUFFIX} OUTPUT_VARIABLE out RESULT_VARIABLE rc)
message(STATUS "${out}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "src/hostisa/d3dkmt differs from WDDM / d3dkmthk.h:\n${out}")
endif()
