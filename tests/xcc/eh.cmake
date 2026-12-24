# SPDX-License-Identifier: GPL-3.0-or-later
# Exceptions through an image (tools/cbcaot, src/rec/aoteh.lisp): eh.c by xcc --native -fexceptions, translated
# by cbcaot, linked with the C++ host ehhost.cpp, which throws through it and ends threads in it; what it prints
# compared with EXPECTED. Then what shows that the run depends on the tables: the same image without
# -fexceptions, whose first throw ends the host; then each way xcc and cbcaot refuse what they give no tables.
# cmake -DXCC=... -DCBCAOT=... -DLIB=libcbcaot_lib.a -DRESOLUTE=libxcc_aot_resolute.a -DCXX=... -DSRC=<tests/xcc>
#       -DCC=... -DOUT=base -DEXPECTED=f.out -P eh.cmake
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../goldcmp.cmake)

function(build name)
    execute_process(COMMAND ${XCC} --native ${ARGN} --exe ${OUT}_${name}.img ${SRC}/eh.c ERROR_VARIABLE err
        RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc --native ${ARGN} eh.c ended with ${rc}:\n${err}")
    endif()
    execute_process(COMMAND ${CBCAOT} ${OUT}_${name}.img OUTPUT_FILE ${OUT}_${name}.o ERROR_VARIABLE err
        RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "cbcaot ended with ${rc} on the image of eh.c ${ARGN}:\n${err}")
    endif()
    execute_process(COMMAND ${CXX} -O1 ${SRC}/ehhost.cpp ${OUT}_${name}.o ${LIB} ${RESOLUTE} -lm -pthread
            -o ${OUT}_${name}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "linking ehhost.cpp with the object of eh.c ${ARGN} failed (${rc}):\n${out}${err}")
    endif()
endfunction()

# refused(match command...): the command ends with a status other than 0 and says match
function(refused match)
    execute_process(COMMAND ${ARGN} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
    if(rc EQUAL 0 OR NOT "${err}${out}" MATCHES "${match}")
        message(FATAL_ERROR "not refused with \"${match}\" (${rc}): ${ARGN}\n${err}")
    endif()
endfunction()

build(eh -fexceptions)
execute_process(COMMAND ${OUT}_eh OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "${OUT}_eh ended with ${rc}:\n${out}${err}")
endif()
golden_check("${out}${err}" "${EXPECTED}")

# the C compiler of the build gives the same program the same log: the golden file is its as much as ours
execute_process(COMMAND ${CC} -O1 -fexceptions -c ${SRC}/eh.c -o ${OUT}_cc.o ERROR_VARIABLE err RESULT_VARIABLE rc)
execute_process(COMMAND ${CXX} -O1 ${SRC}/ehhost.cpp ${OUT}_cc.o -pthread -o ${OUT}_cc ERROR_VARIABLE err2
    RESULT_VARIABLE rc2)
if(NOT rc EQUAL 0 OR NOT rc2 EQUAL 0)
    message(FATAL_ERROR "eh.c by ${CC} does not build:\n${err}${err2}")
endif()
execute_process(COMMAND ${OUT}_cc OUTPUT_VARIABLE cc_out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0 OR NOT cc_out STREQUAL out)
    message(FATAL_ERROR "eh.c by ${CC} prints (${rc}):\n${cc_out}\nand by xcc:\n${out}")
endif()

# recursion with no end: the runtime raises past the thread's stack limit
execute_process(COMMAND ${OUT}_eh deep OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
string(CONCAT want "name: caught, every frame left, deep\nname: caught, every frame left, deep\nname: as deep again\n"
    "pointer: caught, every frame left, deep\npointer: caught, every frame left, deep\npointer: as deep again\n"
    "host: caught, every frame left, deep\nhost: caught, every frame left, deep\nhost: as deep again\n"
    "bounded: 5000, every frame left\nat exit: every frame left, deep\n")
if(NOT rc EQUAL 0 OR NOT out STREQUAL want)
    message(FATAL_ERROR "${OUT}_eh deep (${rc}):\n${out}${err}")
endif()
execute_process(COMMAND ${OUT}_eh uncaught OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 3 OR NOT err MATCHES "native stack overflow" OR NOT out STREQUAL "at exit: every frame left, deep\n")
    message(FATAL_ERROR "${OUT}_eh uncaught (${rc}):\n${out}${err}")
endif()

build(plain)
execute_process(COMMAND ${OUT}_plain OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(rc EQUAL 0 OR NOT "${err}" MATCHES "terminate called")
    message(FATAL_ERROR "without -fexceptions a throw through the image ends the host; ${rc}:\n${out}${err}")
endif()

set(flag "-fexceptions goes with --native")
refused("${flag}" ${XCC} -fexceptions -c -o ${OUT}.obj ${SRC}/eh.c)
refused("${flag}" ${XCC} -fexceptions -o ${OUT}.linked ${SRC}/eh.c)
refused("${flag}" ${XCC} -fexceptions -t aarch64-aapcs --native --exe ${OUT}.a64 ${SRC}/eh.c)
refused("setjmp with -fexceptions" ${XCC} -fexceptions --native --exe ${OUT}.jmp ${SRC}/ehjmp.c)
refused("the image unwinds \\(xcc -fexceptions\\)" ${CBCAOT} --exec ${OUT}.elf ${OUT}_eh.img)
refused("the image unwinds \\(xcc -fexceptions\\)" ${CBCAOT} --format=coff ${OUT}_eh.img)
