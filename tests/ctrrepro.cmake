# SPDX-License-Identifier: GPL-3.0-or-later
# cmake_ctr_repro: cmake/ctr.cmake in two differently named build trees makes byte-for-byte identical
# gen/ctrfont.lisp and lowered C (no build-tree path in shared-font-path, #816).
#   cmake -DSRC=<source tree> -DBIN=<scratch folder> -DCTIL=<ctil> -DCC=<c compiler>
#         -DGEN=<generator> "-DCORE=<XSPE_CORE>" -P tests/ctrrepro.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${BIN})
file(MAKE_DIRECTORY ${BIN}/src/tools/ctrfont)
file(COPY_FILE ${SRC}/tools/ctrfont/ctrfont.c ${BIN}/src/tools/ctrfont/ctrfont.c)
file(WRITE ${BIN}/src/shared_font.app.romfs.h
    "unsigned char SHARED_FONT_DATA[] = {0};\nunsigned int SHARED_FONT_DATA_len = 1;\n")
file(SHA512 ${BIN}/src/shared_font.app.romfs.h font_hash)
file(WRITE ${BIN}/src/cpmfile.json
    "{\n  \"azahar-shared-font\": {\"hash\": \"${font_hash}\", \"package\": \"AzaharSharedFont\", \"url\": \"file://${BIN}/src/shared_font.app.romfs.h\", \"version\": \"v1\"}\n}\n")
file(WRITE ${BIN}/src/CMakeLists.txt
    "cmake_minimum_required(VERSION 3.28)\nproject(ctrrepro LANGUAGES C)\nset(XSPE_MACHINE ctr)\nset(XSPE_GEN_DIR \${CMAKE_BINARY_DIR}/gen)\nfile(MAKE_DIRECTORY \${XSPE_GEN_DIR})\ninclude(${SRC}/cmake/ctr.cmake)\n")
file(WRITE ${BIN}/pkg.lisp "(defpackage :sys.ctr.hle (:use :cl :core :lib))\n")
file(WRITE ${BIN}/entry.lisp "(in-package :sys.ctr.hle)\n(define-entry main \"main\" () (shared-font-path 0) 0)\n")

foreach(t alpha beta)
    execute_process(COMMAND ${CMAKE_COMMAND} -S ${BIN}/src -B ${BIN}/${t} -G "${GEN}"
        -DCMAKE_C_COMPILER=${CC} -DCPM_SOURCE_CACHE=${BIN}/cache
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "configure ${t} failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND ${CTIL} --emit ${BIN}/${t}.c ${LISP} ${BIN}/pkg.lisp
        ${BIN}/${t}/gen/ctrfont.lisp ${BIN}/entry.lisp
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "ctil --emit ${t}.c failed (${rc}):\n${o}${e}")
    endif()
endforeach()

file(READ ${BIN}/alpha/gen/ctrfont.lisp lisp)
string(FIND "${lisp}" "(put-literal ea \"ctr/shared_font.romfs\")" at)
if(at EQUAL -1)
    message(FATAL_ERROR "gen/ctrfont.lisp does not use ctr/shared_font.romfs:\n${lisp}")
endif()
foreach(name alpha beta)
    string(FIND "${lisp}" "${name}" at)
    if(NOT at EQUAL -1)
        message(FATAL_ERROR "gen/ctrfont.lisp leaks build dir '${name}':\n${lisp}")
    endif()
endforeach()

execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files
    ${BIN}/alpha/gen/ctrfont.lisp ${BIN}/beta/gen/ctrfont.lisp RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "gen/ctrfont.lisp differs between alpha and beta build trees")
endif()

execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files ${BIN}/alpha.c ${BIN}/beta.c RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "lowered C differs between alpha and beta build trees")
endif()
