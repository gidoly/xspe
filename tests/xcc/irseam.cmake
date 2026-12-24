# SPDX-License-Identifier: GPL-3.0-or-later
# irseam.cmake: a front end of xcc emits words only through the shared IR (tools/xcc/ir.md): its files name
# no opcode, call no emitter and reach into no register-allocator table.
#   cmake -DSRC=<tools/xcc/src> -P irseam.cmake
set(bad "")
foreach(f lexpr lstmt linl lreg lobj lctype)
    file(STRINGS ${SRC}/${f}.lisp lines REGEX "\\+o-|\\((word|imm32|lmem|branch|konst|address|move|setlab|newlab)[ )]|\\(ra (reg|decl|hi|weight|n|sym|regsym|fregs|kept)[ )]")
    foreach(l IN LISTS lines)
        string(APPEND bad "${f}.lisp: ${l}\n")
    endforeach()
endforeach()
if(bad)
    message(FATAL_ERROR "words emitted past the IR:\n${bad}")
endif()
