# SPDX-License-Identifier: GPL-3.0-or-later
# Deep nesting is taken or refused, and never crashes (tools/xcc/README.md, "Limits of nesting"): 40000 of each
# construct compile, 100000 are refused by the nesting limit, and 300000 links of an operator chain by the chain's.
#   cmake -DXCC=<xcc> -DOUT=<dir> -P deep.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
set(bad "")

# NAME with N of OPEN and of CLOSE around MIDDLE, after HEAD and before TAIL -> xcc ARGN gives rc 0 ("") or WANT
function(deep name want n head open middle close tail)
    string(REPEAT "${open}" ${n} a)
    string(REPEAT "${close}" ${n} b)
    file(WRITE ${OUT}/${name}.c "${head}${a}${middle}${b}${tail}\n")
    execute_process(COMMAND ${XCC} -w ${ARGN} ${OUT}/${name}.c WORKING_DIRECTORY ${OUT} TIMEOUT 600
        OUTPUT_QUIET ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(want STREQUAL "")
        if(NOT rc EQUAL 0)
            set(bad "${bad}${name} ${n}: ${rc}: ${e}\n" PARENT_SCOPE)
        endif()
    elseif(NOT rc EQUAL 1 OR NOT e MATCHES "${want}")
        set(bad "${bad}${name} ${n}: ${rc}, not '${want}': ${e}\n" PARENT_SCOPE)
    endif()
endfunction()

set(deeper "nested too deeply: xcc takes [0-9]+ levels")
set(f "int f(int a){return ")
# each construct that the parser goes one call deeper for; -c is the parse, --bitcode every pass after it
foreach(n 40000 100000)
    set(want "")
    set(mode -c -o o.o)
    if(n EQUAL 100000)
        set(want "${deeper}")
    endif()
    deep(paren "${want}" ${n} "${f}" "(" "a" ")" ";}" ${mode})
    deep(unary "${want}" ${n} "${f}" "!" "a" "" ";}" ${mode})
    deep(block "${want}" ${n} "int f(int a){" "{" "a++;" "}" "return a;}" ${mode})
    deep(elif "${want}" ${n} "int f(int a){" "if(a)a++;else " "a--;" "" "return a;}" ${mode})
    deep(assign "${want}" ${n} "int f(int a){" "a=" "1" "" ";return a;}" ${mode})
    deep(cond "${want}" ${n} "${f}" "a?1:" "2" "" ";}" ${mode})
    deep(init "${want}" ${n} "int x=" "{" "1" "}" ";" ${mode})
    deep(declarator "${want}" ${n} "int " "(" "x" ")" ";" ${mode})
    deep(struct "${want}" ${n} "struct s{" "struct{" "int a;" "}m;" "};" ${mode})
    deep(typeof "${want}" ${n} "" "__typeof__(" "int" ")" " x;" ${mode})
    deep(attribute "${want}" ${n} "int a __attribute__((unused" "(" "" ")" "));" ${mode})
endforeach()
# the passes after the parse, at the depth that the parser took before the limit
deep(paren "" 40000 "${f}" "(" "a" ")" ";}" --bitcode)
deep(cast "" 40000 "${f}" "(int)" "a" "" ";}" --bitcode)
deep(block "" 40000 "int f(int a){" "{" "a++;" "}" "return a;}" --bitcode)
deep(elif "" 40000 "int f(int a){" "if(a)a++;else " "a--;" "" "return a;}" --bitcode)
deep(assign "" 40000 "int f(int a){" "a=" "1" "" ";return a;}" --bitcode)
# a chain is a loop to the parser and a tree as deep to the passes after it
deep(chain "" 20000 "${f}a" "+a" "" "" ";}" --bitcode)
deep(chain "too many operators in one expression" 300000 "${f}a" "+a" "" "" ";}" -c -o o.o)
# a full capacity names the table and how many entries it holds (#4913)
deep(cap_packh "a capacity is full \\(16, xcc-packh \\(16384\\)\\)" 8193 "" "#pragma pack(1)\n#pragma pack(2)\n" "int x;" "" "" -c -o o.o)
deep(cap_msav "a capacity is full \\(17, xcc-msav \\(4096\\)\\)" 4097 "#define X 1\n" "#pragma push_macro(\"X\")\n" "int x;" "" "" -c -o o.o)

if(bad)
    message(FATAL_ERROR "${bad}")
endif()
