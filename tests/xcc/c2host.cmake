# SPDX-License-Identifier: GPL-3.0-or-later
# Host functions with variable arguments in a dynamic link (c2host.c): the program runs and prints, and a call of
# one that takes a va_list is refused by name. The refusals of types that xcc cannot size are here too.
# cmake -DXCC=... -DSRC=<the source tree> -DOUT=<a directory> -P c2host.cmake
cmake_minimum_required(VERSION 3.28)
set(bad)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${XCC} -o ${OUT}/c2host ${SRC}/tests/xcc/c2host.c -lm ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    string(APPEND bad "the link gave ${rc}:\n${e}\n")
else()
    execute_process(COMMAND ${OUT}/c2host OUTPUT_VARIABLE o RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0 OR NOT o STREQUAL "one\ntwo 2\n3 4 5\nx\n")
        string(APPEND bad "the program gave ${rc}: '${o}'\n")
    endif()
endif()
execute_process(COMMAND ${XCC} -DVLIST -o ${OUT}/c2vlist ${SRC}/tests/xcc/c2host.c -lm ERROR_VARIABLE e
    RESULT_VARIABLE rc)
if(rc EQUAL 0 OR NOT e MATCHES "the host function vprintf, which takes a va_list")
    string(APPEND bad "vprintf in a dynamic link gave ${rc}:\n${e}\n")
endif()
# CODE must be refused with WANT
function(refused code want)
    file(WRITE ${OUT}/c2bad.c "${code}\n")
    execute_process(COMMAND ${XCC} -k --bitcode ${OUT}/c2bad.c OUTPUT_QUIET ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(rc EQUAL 0 OR NOT e MATCHES "${want}")
        set(bad "${bad}no refusal '${want}' (${rc}):\n${e}\n" PARENT_SCOPE)
    endif()
endfunction()
refused([[int f(int n) { typedef int c[n + 2]; return sizeof(c); }]] "sizeof of a variable length array")
refused([[int f(int n) { struct s { char b[n]; }; return sizeof(struct s); }]] "a member of variable length")
refused([[void u(int *p); int f(void) { __attribute__((cleanup(u))) int a = 0; void *t = &&l; goto *t; l: return a; }]]
    "a computed goto in a function with cleanups")
refused([[char big[1L << 33];]] "an array of 4 GiB or more")
refused([[struct s { unsigned long long e : 40; } x; unsigned long long f(void) { return x.e * 3; }]]
    "arithmetic in the width of an unsigned bit-field above 32 bits")
# a long expression compiles in linear time: quadratic constant evaluation took a minute here
string(REPEAT "+a" 60000 sum)
string(REPEAT "+1" 60000 ones)
file(WRITE ${OUT}/long.c "int f(int a) { return 0${sum}; }\nint g(void) { return 0${ones}; }\n")
execute_process(COMMAND ${XCC} --bitcode ${OUT}/long.c OUTPUT_QUIET ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 30)
if(NOT rc EQUAL 0)
    set(bad "${bad}a long expression (${rc}):\n${e}\n")
endif()
# <sys/resource.h>'s calls are in xcc's library: a program that needs them links with it alone and reads the
# limit it set
file(WRITE ${OUT}/rl.c "#include <sys/resource.h>\nint main(void)\n{\n\tstruct rlimit l, m;\n\tif (getrlimit(RLIMIT_CORE, &l) != 0)\n\t\treturn 1;\n\tl.rlim_cur = 0;\n\tif (setrlimit(RLIMIT_CORE, &l) != 0 || getrlimit(RLIMIT_CORE, &m) != 0)\n\t\treturn 2;\n\treturn m.rlim_cur != 0 || m.rlim_max != l.rlim_max ? 3 : 0;\n}\n")
execute_process(COMMAND ${XCC} -static -o ${OUT}/rl ${OUT}/rl.c ERROR_VARIABLE e RESULT_VARIABLE rc)
if(rc EQUAL 0)
    execute_process(COMMAND ${OUT}/rl RESULT_VARIABLE rc)
endif()
if(NOT rc EQUAL 0)
    set(bad "${bad}getrlimit and setrlimit (${rc}):\n${e}\n")
endif()
if(bad)
    message(FATAL_ERROR "${bad}")
endif()
