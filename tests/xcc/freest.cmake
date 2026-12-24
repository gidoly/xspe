# SPDX-License-Identifier: GPL-3.0-or-later
# -ffreestanding, -fhosted, -nostdlib, -nodefaultlibs, -nostartfiles and -nostdinc (tools/xcc/README.md, "The cc
# command line"), and the limits that the ABI gives <limits.h> and <float.h>. STUB stands for cbcaot.
# cmake -DXCC=... -DSTUB=<tests/xcc/cbcstub.sh> -DSRC=<the source tree> -DOUT=<a directory> -P freest.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
set(bad)

file(WRITE ${OUT}/hosted.c "hosted __STDC_HOSTED__\n")
file(WRITE ${OUT}/inc.c "#include <stddef.h>\n")
file(WRITE ${OUT}/four.c "#include <string.h>\nint main(void) { char a[4], b[4]; memset(a, 1, 4); memcpy(b, a, 4); \
memmove(a, b, 3); return memcmp(a, b, 4); }\n")
file(WRITE ${OUT}/own.c "#include <string.h>\nstatic char a[4], b[4];\nvoid __xcc_start(void) { memset(a, 1, 4); \
memcpy(b, a, 4); memmove(a, b, 3); if (memcmp(a, b, 4)) __builtin_trap(); for (;;) ; }\n")
file(WRITE ${OUT}/len.c "#include <string.h>\nstatic char *volatile p;\nvoid __xcc_start(void) { strlen(p); \
for (;;) ; }\n")
file(WRITE ${OUT}/limits.c "#include <limits.h>\n#include <stdint.h>\n\
_Static_assert(CHAR_BIT == 8 && SCHAR_MIN == -128 && SCHAR_MAX == 127 && UCHAR_MAX == 255, \"char\");\n\
_Static_assert(SHRT_MAX == 32767 && INT_MAX == 2147483647 && UINT_MAX == 4294967295u, \"int\");\n\
_Static_assert(INT_WIDTH == 32 && LONG_WIDTH == __SIZEOF_LONG__ * 8, \"width\");\n\
_Static_assert(PTRDIFF_MAX == INTPTR_MAX && INTMAX_MIN == -INTMAX_MAX - 1, \"ptrdiff\");\n")
file(WRITE ${OUT}/ld.c "#include <float.h>\nld LDBL_MANT_DIG\n")

# check(name rc-wanted regex args...): xcc's exit is rc-wanted (0, or else not 0) and its output matches
function(check name want re)
    execute_process(COMMAND ${XCC} ${ARGN} WORKING_DIRECTORY ${OUT} OUTPUT_VARIABLE o ERROR_VARIABLE e
        RESULT_VARIABLE rc)
    set(ok 1)
    if((want EQUAL 0 AND NOT rc EQUAL 0) OR (NOT want EQUAL 0 AND rc EQUAL 0))
        set(ok 0)
    endif()
    if(NOT "${o}${e}" MATCHES "${re}")
        set(ok 0)
    endif()
    if(NOT ok)
        set(bad "${bad}${name}: ${rc}\n${o}${e}\n" PARENT_SCOPE)
    endif()
endfunction()

check(hosted 0 "hosted 1" -E hosted.c)
check(freestanding 0 "hosted 0" -ffreestanding -E hosted.c)
check(fhosted 0 "hosted 1" -ffreestanding -fhosted -E hosted.c)
check(stdinc 0 "size_t" -E inc.c)
check(nostdinc 1 "stddef.h" -nostdinc -E inc.c)

set(link --cbcaot ${STUB} -o ${OUT}/a)
check(plain 0 "^$" ${link} four.c)
check(nostdlib 1 "mem[a-z]+, which no file defines" -nostdlib ${link} four.c)
check(nodefaultlibs 1 "mem[a-z]+, which no file defines" -nodefaultlibs ${link} four.c)
check(nostartfiles 1 "__xcc_start" -nostartfiles ${link} four.c)
# a program with its own start: -nostartfiles keeps the library
check(nostartfiles-own 0 "^$" -nostartfiles ${link} own.c)
check(nostartfiles-strlen 0 "^$" -nostartfiles ${link} len.c)
# -ffreestanding links the library, its start and strlen too; -nostdlib takes it out
check(freestanding-link 0 "^$" -ffreestanding ${link} four.c)
check(freestanding-nostdlib 1 "strlen, which no file defines" -ffreestanding -nostdlib ${link} len.c)
# with -c the link's options say nothing, as in GCC; with --tree there is no link to give them to
check(nostdlib-object 0 "^$" -nostdlib -c four.c -o four.o)
check(nostdlib-tree 1 "go with the link" -nostdlib --tree four.c)

foreach(t x86_64-sysv aarch64-aapcs i386-sysv mipsel-o32 arm-aapcs)
    check(limits-${t} 0 "^$" -t ${t} -c -o limits.o limits.c)
endforeach()
check(ldbl-x87 0 "ld 64" -t x86_64-sysv -E ld.c)
check(ldbl-quad 0 "ld 113" -t aarch64-aapcs -E ld.c)
check(ldbl-double 0 "ld 53" -t x86_64-win64 -E ld.c)

if(bad)
    message(FATAL_ERROR "${bad}")
endif()
