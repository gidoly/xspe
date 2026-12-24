# SPDX-License-Identifier: GPL-3.0-or-later
# What cbcaot spends on native code (native_cost.c): the program's answers from the executable, then, with an
# objdump, the cost each group of functions is about, read in the x86-64 disassembly:
# - const_*: a constant is an immediate in every block that reads it, never a register's
# - addr_*: a global's address is a displacement, never a register's
# - base_*: an access to memory whose base a word holds is that base plus the index, with no addition before it;
#   loaded_sum, whose sum is no address, still adds the word from memory
# cmake -DXCC=... -DCBCAOT=... -DLIBC=... [-DOBJDUMP=...] -DSRC=... -DOUT=... -P native_cost.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})

foreach(opt -O0 -O2)
    execute_process(COMMAND ${XCC} ${opt} --standalone ${SRC} -o ${OUT}/native_cost${opt}
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc ${opt} --standalone native_cost.c failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND ${OUT}/native_cost${opt} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0 OR NOT "${o}" STREQUAL "native_cost ok\n")
        message(FATAL_ERROR "native_cost ${opt} (${rc}):\n${o}${e}")
    endif()
endforeach()

if(NOT OBJDUMP)
    message(STATUS "native_cost: no llvm-objdump, the disassembly is not checked")
    return()
endif()
set(lib)
foreach(f start.c stdio.c sys.c malloc.c ctype.c stdlib.c proc.c)
    list(APPEND lib ${LIBC}/${f})
endforeach()
execute_process(COMMAND ${XCC} -O2 --native --exe ${OUT}/native_cost.cbc ${SRC} ${lib}
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc --native --exe native_cost.c failed (${rc}):\n${o}${e}")
endif()
execute_process(COMMAND ${CBCAOT} ${OUT}/native_cost.cbc
    OUTPUT_FILE ${OUT}/native_cost.o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot native_cost.cbc failed (${rc}):\n${e}")
endif()
execute_process(COMMAND ${OBJDUMP} -d --no-show-raw-insn ${OUT}/native_cost.o
    OUTPUT_VARIABLE dis ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "${OBJDUMP} native_cost.o failed (${rc}):\n${e}")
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

# FN's code has COUNT or more immediates VALUE, none of them moved into a register
function(immediates fn value count)
    body(${fn} text)
    string(REGEX MATCHALL "[$]${value}," found "${text}")
    list(LENGTH found n)
    if(n LESS count OR text MATCHES "mov[lq]*[ \t]+[$]${value}, %[a-z0-9]+[ \t]*[#\n]")
        message(FATAL_ERROR "${fn}: ${n} immediates ${value}, ${count} wanted, and none moved into a register:\n${text}")
    endif()
endfunction()
immediates(const_far 0x12345 4)
immediates(const_meet 0x34567 3)
immediates(const_store 0x23456 2)

# FN's code has COUNT or more operands whose displacement is a global's address (five digits or more: the data comes
# after the code), with no base, and none that is a register alone but the state's and the stack's: an address a li put
# there
function(known_addresses fn count)
    body(${fn} text)
    string(REGEX MATCHALL "[ \t,]0x[0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f]+" folded "${text}")
    list(LENGTH folded n)
    if(n LESS count OR text MATCHES "[ \t,]\\(%r(ax|bx|cx|dx|si|di|bp|8|9|12|13|14|15)\\)")
        message(FATAL_ERROR "${fn}: ${n} accesses at a displacement, ${count} wanted, and no address in a register:\n${text}")
    endif()
endfunction()
known_addresses(addr_load 4)
known_addresses(addr_store 4)
known_addresses(addr_const 5)
known_addresses(addr_bump 6)
known_addresses(addr_test 4)
known_addresses(addr_index 2)
known_addresses(addr_index_store 2)

# FN has the address CONSTANT, 2^31 or more, in a register, and no operand WRONG, what its low 32 bits are as a displacement
function(far_address fn constant wrong)
    body(${fn} text)
    if(NOT text MATCHES "[$]${constant}[, ]" OR text MATCHES "[ \t,]${wrong}[ ,\n(]")
        message(FATAL_ERROR "${fn}: ${constant} wanted in a register, and no operand ${wrong}:\n${text}")
    endif()
endfunction()
far_address(addr_far 0x80000008 "(-0x7ffffff8|0xffffffff80000008)")
far_address(addr_far_store 0x80000008 "(-0x7ffffff8|0xffffffff80000008)")
far_address(addr_farthest -0x8000000000000000 0x0)
# FN's access has a base and an index, and nothing is added
foreach(fn base_read base_read_wide base_write)
    body(${fn} text)
    if(text MATCHES "[ \t]add" OR NOT text MATCHES "\\(%r[a-z0-9]+, ?%r[a-z0-9]+")
        message(FATAL_ERROR "${fn}: an access at a base plus an index wanted, and no addition:\n${text}")
    endif()
endforeach()
body(loaded_sum text)
if(NOT text MATCHES "[ \t]addq?[ \t]+0x8\\(%r")
    message(FATAL_ERROR "loaded_sum: an addition from memory wanted:\n${text}")
endif()
# addr_float is held to its answers only:a floating load or store takes its address from a register still (fpreg.lisp)
