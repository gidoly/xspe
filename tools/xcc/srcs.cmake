# SPDX-License-Identifier: GPL-3.0-or-later
# srcs.cmake: xcc's Lisp sources, in the order that ctil reads them. It is the one list of them.
# Included by tools/xcc/CMakeLists.txt, or run as a script by tools/dist/dist.sh:
#   cmake -DSRC=<the source tree> -DXCC_TARGETS_LISP=<targets.lisp> -DXCC_CPUMODEL_LISP=<cpumodel.lisp>
#         -DOUT_LIST=<a file that gets the paths, one a line> -P srcs.cmake
# targets.lisp and cpumodel.lisp are generated (targets.cmake, cpumodel.cmake). It sets xcc_lisp.
set(xcc_lisp)
foreach(f src/core/package.lisp src/core/types.lisp src/core/abi.lisp src/core/bits.lisp src/core/host.lisp src/core/console.lisp
        src/core/setting.lisp src/core/mem.lisp src/core/float.lisp src/lib/package.lisp src/lib/hosts.lisp
        src/run/package.lisp src/run/hosts.lisp
        tools/xcc/ebnf/package.lisp tools/xcc/ebnf/read.lisp tools/xcc/ebnf/first.lisp tools/xcc/ebnf/emit.lisp
        tools/xcc/src/package.lisp tools/xcc/src/text.lisp tools/xcc/src/str.lisp gen_targets tools/xcc/src/target.lisp
        gen_cpumodel tools/xcc/src/cpu.lisp
        src/lib/libc/package.lisp src/lib/libc/form.lisp src/lib/libc/glibc.lisp src/lib/libc/string.lisp
        src/lib/libc/strsys.lisp src/lib/libc/posix.lisp src/lib/libc/ctype.lisp src/lib/libc/stdlib.lisp
        src/lib/libc/locale.lisp src/lib/libc/time.lisp src/lib/libc/mathform.lisp src/lib/libc/mathkit.lisp
        src/lib/libc/math.lisp src/lib/libc/fenv.lisp src/lib/libc/stdbit.lisp
        tools/xcc/src/ppmath.lisp tools/xcc/src/ppdata.lisp tools/xcc/src/pp.lisp tools/xcc/src/ppexpr.lisp
        tools/xcc/src/ppdir.lisp tools/xcc/src/ar.lisp tools/xcc/src/ctype.lisp tools/xcc/src/ast.lisp
        tools/xcc/src/parse.lisp tools/xcc/src/pdecl.lisp tools/xcc/src/clex.lisp
        tools/xcc/src/cgram.lisp tools/xcc/src/pwarn.lisp tools/xcc/src/ir.lisp
        tools/xcc/src/lower.lisp tools/xcc/src/irconv.lisp tools/xcc/src/irmem.lisp
        tools/xcc/src/irflow.lisp tools/xcc/src/irint.lisp
        tools/xcc/src/iratom.lisp tools/xcc/src/ircall.lisp tools/xcc/src/irreg.lisp
        tools/xcc/src/irdata.lisp tools/xcc/src/irunwind.lisp
        tools/xcc/src/lctype.lisp
        tools/xcc/src/opt.lisp tools/xcc/src/optframe.lisp tools/xcc/src/opttail.lisp
        tools/xcc/src/lobj.lisp tools/xcc/src/lreg.lisp
        tools/xcc/src/lbitf.lisp tools/xcc/src/lexpr.lisp tools/xcc/src/linl.lisp
        tools/xcc/src/front.lisp
        src/lib/libcore/package.lisp src/lib/libcore/form.lisp src/lib/libcore/marker.lisp src/lib/libcore/cmp.lisp
        src/lib/libcore/option.lisp src/lib/libcore/ops.lisp src/lib/libcore/iter.lisp src/lib/libcore/prelude.lisp
        tools/xcc/rust/package.lisp tools/xcc/rust/lex.lisp tools/xcc/rust/tree.lisp tools/xcc/rust/gram.lisp
        tools/xcc/rust/parse.lisp tools/xcc/rust/sem.lisp tools/xcc/rust/types.lisp tools/xcc/rust/resolve.lisp
        tools/xcc/rust/sig.lisp tools/xcc/rust/solve.lisp tools/xcc/rust/expr.lisp tools/xcc/rust/pat.lisp
        tools/xcc/rust/core.lisp tools/xcc/rust/region.lisp tools/xcc/rust/mir.lisp tools/xcc/rust/build.lisp
        tools/xcc/rust/flow.lisp tools/xcc/rust/borrow.lisp tools/xcc/rust/konst.lisp tools/xcc/rust/check.lisp
        tools/xcc/rust/toir.lisp tools/xcc/src/rsfront.lisp
        tools/xcc/cxx/package.lisp tools/xcc/cxx/lex.lisp tools/xcc/cxx/tree.lisp tools/xcc/cxx/names.lisp
        tools/xcc/cxx/sema.lisp tools/xcc/cxx/gram.lisp tools/xcc/cxx/parse.lisp tools/xcc/cxx/sem.lisp
        tools/xcc/cxx/types.lisp tools/xcc/cxx/decl.lisp tools/xcc/cxx/sir.lisp tools/xcc/cxx/conv.lisp
        tools/xcc/cxx/over.lisp tools/xcc/cxx/expr.lisp tools/xcc/cxx/declare.lisp tools/xcc/cxx/init.lisp
        tools/xcc/cxx/stmt.lisp tools/xcc/cxx/class.lisp tools/xcc/cxx/tmpl.lisp tools/xcc/cxx/check.lisp
        tools/xcc/cxx/mangle.lisp tools/xcc/cxx/toir.lisp tools/xcc/src/cxfront.lisp
        tools/xcc/src/lstmt.lisp tools/xcc/src/lout.lisp tools/xcc/src/main.lisp
        tools/xcc/src/libcm.lisp tools/xcc/src/libc.lisp
        src/lib/libc/cform.lisp src/lib/libc/stdio.lisp src/lib/libc/printf.lisp src/lib/libc/scanf.lisp
        src/lib/libc/wchar.lisp src/lib/libc/uchar.lisp src/lib/libc/wctype.lisp tools/xcc/src/libcc.lisp)
    if(f STREQUAL "gen_targets")
        list(APPEND xcc_lisp ${XCC_TARGETS_LISP})
    elseif(f STREQUAL "gen_cpumodel")
        list(APPEND xcc_lisp ${XCC_CPUMODEL_LISP})
    else()
        list(APPEND xcc_lisp ${SRC}/${f})
    endif()
endforeach()
if(CMAKE_SCRIPT_MODE_FILE)
    list(JOIN xcc_lisp "\n" xcc_lines)
    file(WRITE ${OUT_LIST} "${xcc_lines}\n")
endif()
