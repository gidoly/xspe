# SPDX-License-Identifier: GPL-3.0-or-later
# The plans a kit makes ahead, one rule for every pair onto the CPU host (cmake/kit.cmake): a pair that declares
# them (DEFINE-PAIR-PLANS in one of its isel files, src/isel/pair.lisp) has them searched once per change of
# what they depend on (cmake/isplans.cmake), and so has a host that declares its tiles file (DEFINE-HOST-TILES).
# Both are found as a line of their own in the pair's or the host's files, so that no rule names a pair.
#
#   xspe_lisp_declared(OUT MACRO NAME FILES...)  the line of FILES that starts with (MACRO "NAME", empty when none
#   xspe_host_tiles(OUT HOST)                    HOST's tiles file, its rule added; empty when HOST declares none
#   xspe_pair_plans(OUT PAIR TILES)              PAIR's plans files (one per part), their rules added; empty when
#                                                PAIR declares none. Searched with the build's selection, the
#                                                guest's and the host's ISA (and the guests it needs), isel, TILES
#                                                and the pair's files
function(xspe_lisp_declared out macro name)
    set(found "")
    foreach(f ${ARGN})
        file(STRINGS ${f} lines REGEX "^\\(${macro} \"${name}\"")
        if(lines)
            list(GET lines 0 found)
            break()
        endif()
    endforeach()
    set(${out} "${found}" PARENT_SCOPE)
endfunction()

function(xspe_host_tiles out host)
    xspe_pair_name(${host} h)
    string(TOUPPER ${h} H)
    string(TOUPPER ${host} ISA)
    xspe_lisp_declared(decl define-host-tiles ${h} ${XSPE_ISEL_${H}})
    if(NOT decl)
        set(${out} "" PARENT_SCOPE)
        return()
    endif()
    set(tiles ${XSPE_GEN_DIR}/${h}tiles.lisp)
    set(in ${XSPE_CORE} ${XSPE_${ISA}} ${XSPE_ISEL_CORE} ${XSPE_ISEL_${H}})
    add_custom_command(OUTPUT ${tiles}
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> "-DINPUT=${in}"
            "-DFORM=(dump-host-tiles \"${h}\")" -DOUT=${tiles}
            -DWORKERS=${XSPE_CTIL_WORKERS} ${xspe_isplans_cache} -P ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
        DEPENDS ctil ${in} ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp
        COMMENT "isel: the ${h} tiles"
        VERBATIM)
    set(${out} ${tiles} PARENT_SCOPE)
endfunction()

function(xspe_pair_plans out pair tiles)
    string(TOUPPER ${pair} P)
    xspe_lisp_declared(decl define-pair-plans ${pair} ${XSPE_ISEL_${P}})
    # a pair with no list (DEFINE-AUTO-PAIR, src/isel/autopair.lisp) declares its plans the same way
    if(NOT decl)
        xspe_lisp_declared(decl define-auto-pair ${pair} ${XSPE_ISEL_${P}})
    endif()
    if(NOT decl)
        set(${out} "" PARENT_SCOPE)
        return()
    endif()
    set(parts 1)
    if(decl MATCHES ":parts ([0-9]+)")
        set(parts ${CMAKE_MATCH_1})
    endif()
    list(GET XSPE_ISEL_PAIR_ISAS_${pair} 0 guest)
    list(GET XSPE_ISEL_PAIR_ISAS_${pair} 1 host)
    xspe_pair_name(${host} h)
    string(TOUPPER ${h} H)
    string(TOUPPER ${guest} G)
    string(TOUPPER ${host} HI)
    # the files of the other guests the pair needs (XSPE_ISEL_NEEDS_<PAIR>, src/isel/files.cmake), before the guest's
    set(needs)
    foreach(need ${XSPE_ISEL_NEEDS_${P}})
        string(TOUPPER ${need} N)
        list(APPEND needs ${XSPE_${N}})
    endforeach()
    # the machine's start state (XSPE_MACHINE_START, its machine.cmake): the value a mode field is planned at
    set(in ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_MACHINE_START} ${needs} ${XSPE_${G}} ${XSPE_${HI}} ${XSPE_ISEL_CORE} ${XSPE_ISEL_${H}} ${tiles}
        ${XSPE_ISEL_${P}})
    # the parts run at once: the workers shared among them
    math(EXPR workers "(${XSPE_CTIL_WORKERS} + ${parts} - 1) / ${parts}")
    math(EXPR last "${parts} - 1")
    set(files)
    foreach(k RANGE ${last})
        if(parts EQUAL 1)
            set(file ${XSPE_GEN_DIR}/${pair}pl.lisp)
            set(form "(dump-pair-plans \"${pair}\")")
            set(what "")
        else()
            set(file ${XSPE_GEN_DIR}/${pair}pl${k}.lisp)
            set(form "(dump-pair-plans \"${pair}\" ${k} ${parts})")
            set(what ", part ${k}")
        endif()
        add_custom_command(OUTPUT ${file}
            COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> "-DINPUT=${in}" "-DFORM=${form}" -DOUT=${file}
                -DWORKERS=${workers} ${xspe_isplans_cache} -P ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
            DEPENDS ctil ${in} ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp
            COMMENT "isel: the ${pair} plans${what}"
            VERBATIM)
        list(APPEND files ${file})
    endforeach()
    set(${out} ${files} PARENT_SCOPE)
endfunction()
