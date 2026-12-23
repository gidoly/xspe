# SPDX-License-Identifier: GPL-3.0-or-later
# check_symbol_exists(<symbol> <headers> <var>) for tools/gui, which has no CMake modules of its own: cmake/switch.cmake
# includes CMake's CheckSymbolExists, and the GUI's reader of the CMake language finds this one first
# (tools/gui/README.md). As CMake's: <var> is 1 when <symbol> is a macro after <headers>, or something with an address
# that links, with the CMAKE_REQUIRED_ variables of check_c_source_compiles; else empty, and the answer is cached.
include(CheckCSourceCompiles)
function(check_symbol_exists symbol headers var)
    set(code "")
    foreach(h ${headers})
        string(APPEND code "#include <${h}>\n")
    endforeach()
    check_c_source_compiles("${code}int main(int argc, char **argv)
{
    (void)argv;
#ifndef ${symbol}
    return ((int *)(&${symbol}))[argc];
#else
    (void)argc;
    return 0;
#endif
}" ${var})
endfunction()
