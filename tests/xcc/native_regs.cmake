# SPDX-License-Identifier: GPL-3.0-or-later
# Which values cbcaot keeps in host registers and in the context (native_regs.c): the program's answers from the
# executable at -O0 and -O2, then, with an objdump, the x86-64 disassembly of its loop.
# cmake -DXCC=... -DCBCAOT=... -DLIBC=... [-DOBJDUMP=...] -DSRC=... -DOUT=... -P native_regs.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})

foreach(opt -O0 -O2)
    execute_process(COMMAND ${XCC} ${opt} --standalone ${SRC} -o ${OUT}/native_regs${opt}
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc ${opt} --standalone native_regs.c failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND ${OUT}/native_regs${opt} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0 OR NOT "${o}" STREQUAL "native_regs ok\n")
        message(FATAL_ERROR "native_regs ${opt} (${rc}):\n${o}${e}")
    endif()
endforeach()

if(NOT OBJDUMP)
    message(STATUS "native_regs: no llvm-objdump, the disassembly is not checked")
    return()
endif()
set(lib)
foreach(f start.c stdio.c sys.c malloc.c ctype.c stdlib.c)
    list(APPEND lib ${LIBC}/${f})
endforeach()
execute_process(COMMAND ${XCC} -O2 --native --exe ${OUT}/native_regs.cbc ${SRC} ${lib}
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc --native --exe native_regs.c failed (${rc}):\n${o}${e}")
endif()
execute_process(COMMAND ${CBCAOT} ${OUT}/native_regs.cbc
    OUTPUT_FILE ${OUT}/native_regs.o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot native_regs.cbc failed (${rc}):\n${e}")
endif()
execute_process(COMMAND ${OBJDUMP} -d --no-show-raw-insn ${OUT}/native_regs.o
    OUTPUT_VARIABLE dis ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "${OBJDUMP} native_regs.o failed (${rc}):\n${e}")
endif()

# the listing of function NAME, up to the next symbol, into OUT_VAR
function(body name out_var)
    string(FIND "${dis}" "<${name}.cbc>:\n" at)
    if(at EQUAL -1)
        message(FATAL_ERROR "no ${name}.cbc in the disassembly")
    endif()
    string(SUBSTRING "${dis}" ${at} -1 tail)
    string(FIND "${tail}" "\n\n" end)
    string(SUBSTRING "${tail}" 0 ${end} text)
    set(${out_var} "${text}" PARENT_SCOPE)
endfunction()

# registers r16 to r243 (0x80 to 0x79f of the context, %r10), the ones the compiler numbers as it likes: next to no use
# of one there where few are held at once. There are 18 without tools/cbcaot/recolour.lisp, and 0 with it.
body(run text)
string(REGEX MATCHALL "[^\n]*[ ,\t]0x([89a-f][0-9a-f]|[1-6][0-9a-f][0-9a-f]|7[0-9][0-9a-f])\\(%r10\\)[^\n]*" spilled "${text}")
list(LENGTH spilled n)
if(n GREATER 4)
    list(JOIN spilled "\n" lines)
    message(FATAL_ERROR "run: ${n} uses of a value in the context, past 4:\n${lines}\nin\n${text}")
endif()
