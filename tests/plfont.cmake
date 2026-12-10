# SPDX-License-Identifier: GPL-3.0-or-later
# cmake/plfont.cmake's shared font stand-ins without the network: a cpmfile.json of unreadable file:// entries
# lets configure proceed with a warning per entry and empty args, and an explicit XSPE_PL_FONT_DIR that has none
# warns once without hitting cpmfile.json.
#   cmake -DSRC=<source tree> -DBIN=<scratch folder> -P tests/plfont.cmake
if(CONFIGURE)
    set(XSPE_MACHINE nx)
    set(XSPE_MODE mle)
    set(XSPE_PLATFORM linux)
    set(PROJECT_SOURCE_DIR ${BIN}/src)
    set(CPM_SOURCE_CACHE ${BIN}/cache)
    set(XSPE_GEN_DIR ${BIN}/gen)
    include(${SRC}/cmake/plfont.cmake)
    return()
endif()

file(REMOVE_RECURSE ${BIN})
set(json "{\n")
set(sep "")
foreach(pair
        "noto-sans-jp-subset;NotoSansJPSubset;NotoSansJP-Subset.ttf"
        "noto-sans-sc-subset;NotoSansSCSubset;NotoSansSC-Subset.ttf"
        "noto-sans-tc-subset;NotoSansTCSubset;NotoSansTC-Subset.ttf"
        "noto-sans-kr-subset;NotoSansKRSubset;NotoSansKR-Subset.ttf"
        "yuzu-oss-extension;YuzuOSSExtension;font_nintendo_extended.cpp")
    list(GET pair 0 key)
    list(GET pair 1 pkg)
    list(GET pair 2 file)
    string(APPEND json "${sep}  \"${key}\": {\"hash\": \"00\", \"package\": \"${pkg}\", \"url\": \"file://${BIN}/missing/${file}\", \"version\": \"v1\"}")
    set(sep ",\n")
endforeach()
file(WRITE ${BIN}/src/cpmfile.json "${json}\n}\n")

execute_process(COMMAND ${CMAKE_COMMAND} -DSRC=${SRC} -DBIN=${BIN} -DCONFIGURE=ON -P ${CMAKE_CURRENT_LIST_FILE}
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
set(output "${o}${e}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "the configure stopped (exit ${rc}):\n${output}")
endif()
string(REGEX REPLACE "[ \n]+" " " flat "${output}")
foreach(key noto-sans-jp-subset noto-sans-sc-subset noto-sans-tc-subset noto-sans-kr-subset yuzu-oss-extension)
    string(FIND "${flat}" "cpmfile.json's ${key} (" at)
    if(at EQUAL -1)
        message(SEND_ERROR "no warning for ${key} in:\n${output}")
    endif()
endforeach()

file(MAKE_DIRECTORY ${BIN}/empty_fonts)
execute_process(COMMAND ${CMAKE_COMMAND} -DSRC=${SRC} -DBIN=${BIN} -DCONFIGURE=ON
        "-DXSPE_PL_FONT_DIR=${BIN}/empty_fonts" -P ${CMAKE_CURRENT_LIST_FILE}
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
set(output "${o}${e}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "the XSPE_PL_FONT_DIR configure stopped (exit ${rc}):\n${output}")
endif()
string(REGEX REPLACE "[ \n]+" " " flat "${output}")
string(FIND "${flat}" "Horizon's shared font stand-ins NotoSansJP-Subset.ttf" at)
if(at EQUAL -1)
    message(SEND_ERROR "no missing-dir warning in:\n${output}")
endif()
