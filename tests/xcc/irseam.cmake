# SPDX-License-Identifier: GPL-3.0-or-later
# irseam.cmake: a front end of xcc emits words only through the shared IR (tools/xcc/ir.md): its files name
# no opcode, call no emitter, reach into no register-allocator table and place no argument or result in the
# registers or the area of the convention. Nor does one place a byte of the image or form an address of it
# (irdata.lisp).
#   cmake -DSRC=<tools/xcc/src> -P irseam.cmake
cmake_minimum_required(VERSION 3.28)
set(bad "")
set(seam "\\+o-|\\+r-(res|va)\\+|put-le|ir-data-room|\\(lw (unwinds|region|nregion|nsite)[ )]|\\(lw (data|tls|ndata|ndata-fixed|dataalign|nbss|ntls|ntinit|tlsalign|codewords|base|ctoroff|nctor|ctor-fn|hostoff)[ )]|\\((word|imm32|lmem|branch|konst|address|move|setlab|newlab)[ )]|\\(ra (reg|decl|hi|weight|n|sym|regsym|fregs|kept)[ )]")
foreach(f lexpr lstmt linl lreg lobj lctype front rsfront cxfront ../rust/toir ../cxx/toir)
    file(STRINGS ${SRC}/${f}.lisp lines REGEX "${seam}")
    foreach(l IN LISTS lines)
        # the Rust flow graph's kinds of operand are no opcodes
        string(REGEX REPLACE "\\+o-(const|copy|move)\\+" "" rest "${l}")
        if(rest MATCHES "${seam}")
            string(APPEND bad "${f}.lisp: ${l}\n")
        endif()
    endforeach()
endforeach()
if(bad)
    message(FATAL_ERROR "words emitted past the IR:\n${bad}")
endif()
# the register file that the allocator (irreg.lisp) takes is the one of cbc's description
file(STRINGS ${SRC}/../../../src/isa/cbc/state.lisp regs REGEX "^\\(defregs cbc ")
file(STRINGS ${SRC}/ir.lisp mine REGEX "^\\(defconstant \\+reg-(count|width)\\+ ")
string(REGEX MATCH ":count ([0-9]+) :width ([0-9]+)" _ "${regs}")
set(want "(defconstant +reg-count+ ${CMAKE_MATCH_1});(defconstant +reg-width+ ${CMAKE_MATCH_2})")
if(NOT mine STREQUAL want)
    message(FATAL_ERROR "ir.lisp's register file (${mine}) is not cbc's (${regs})")
endif()
