# SPDX-License-Identifier: GPL-3.0-or-later
# The recompiler for the CPU host: the guest-neutral core, with the pair
# glue of each guest the machine recompiles (XSPE_MACHINE_REC_PAIRS,
# cmake/switch.cmake: <guest><host>m.lisp, its register map, before the
# emitter; <guest><host>.lisp, its emitters and run loops, last, after
# <guest>.lisp when the guest has glue its hosts share: mips.lisp, the
# MIPS models' glue, so no mips<host>.lisp follows it), then the machine's
# part of it when the machine has one (<machine>.lisp: the N64's, the
# PS1's: where code and memory are in its map, the step entry, its run loop),
# and a guest of the machine's own that only this host recompiles
# (<machine><host>m.lisp, its map, with the others; <machine><host>.lisp,
# its glue, last: the N64's RSP on x86-64).
# (none in a build whose guests run in their interpreters only, XSPE_MACHINE_INTERP)
set(xspe_rec_pairs)
if(NOT XSPE_MACHINE_INTERP)
    set(xspe_rec_pairs ${XSPE_MACHINE_REC_PAIRS})
endif()
if(xspe_rec_pairs)
    list(APPEND XSPE_LISP
        ${CMAKE_CURRENT_LIST_DIR}/package.lisp
        ${CMAKE_CURRENT_LIST_DIR}/regmap.lisp)
    foreach(p ${xspe_rec_pairs})
        if(EXISTS ${CMAKE_CURRENT_LIST_DIR}/${p}m.lisp)
            list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/${p}m.lisp)
        else()
            string(REGEX REPLACE "${XSPE_HOST}$" "" guest ${p})
            xspe_rec_auto_regmap(XSPE_LISP "${CMAKE_CURRENT_BINARY_DIR}/gen/rec" "${guest}" "${XSPE_HOST}")
        endif()
    endforeach()
    # the machine's own guest on this host alone (the N64's RSP on x86-64): its map, before the emitter
    if(EXISTS ${CMAKE_CURRENT_LIST_DIR}/${XSPE_MACHINE}${XSPE_HOST}m.lisp)
        list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/${XSPE_MACHINE}${XSPE_HOST}m.lisp)
    endif()
    # the host's layer after the neutral emitter: emitx86.lisp writes x86-64 and IA-32 (with their 128-bit
    # registers, vec.lisp, a guest's secondary space, space.lisp, and the SPU's placement, place.lisp, which
    # reads x86-64 code), emita64.lisp A64; gen<family>.lisp, after gen.lisp, turns a plan into the host's forms
    # (the host's fact, src/isa/<host>/cpuhost.cmake: read for XSPE_HOST here, as a caller may set another
    # host than the build's, tests/rec/tests.cmake's pinned x86-64 files)
    set(xspe_rec_family ${XSPE_CPU_HOST_REC_FAMILY_${XSPE_HOST}})
    if(NOT EXISTS ${CMAKE_CURRENT_LIST_DIR}/emit${xspe_rec_family}.lisp)
        message(FATAL_ERROR "XSPE_HOST=${XSPE_HOST}: its recompiler pairs (${xspe_rec_pairs}) need a host layer, and "
            "src/isa/${XSPE_HOST}/cpuhost.cmake names ${xspe_rec_family} (no src/rec/emit${xspe_rec_family}.lisp)")
    endif()
    list(APPEND XSPE_LISP
        ${CMAKE_CURRENT_LIST_DIR}/hosts.lisp
        ${CMAKE_CURRENT_LIST_DIR}/emit.lisp
        ${CMAKE_CURRENT_LIST_DIR}/emit${xspe_rec_family}.lisp)
    if(xspe_rec_family STREQUAL "x86")
        list(APPEND XSPE_LISP
            ${CMAKE_CURRENT_LIST_DIR}/vec.lisp
            ${CMAKE_CURRENT_LIST_DIR}/space.lisp)
    elseif(xspe_rec_family STREQUAL "a64")
        list(APPEND XSPE_LISP
            ${CMAKE_CURRENT_LIST_DIR}/veca64.lisp
            ${CMAKE_CURRENT_LIST_DIR}/spacea64.lisp)
    endif()
    list(APPEND XSPE_LISP
        ${CMAKE_CURRENT_LIST_DIR}/gen.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gen${xspe_rec_family}.lisp
        ${CMAKE_CURRENT_LIST_DIR}/block.lisp
        ${CMAKE_CURRENT_LIST_DIR}/lcode.lisp
        ${CMAKE_CURRENT_LIST_DIR}/guest.lisp)
    if(xspe_rec_family STREQUAL "x86")
        list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/place.lisp)
    endif()
    # --explore's share (explore.lisp), before the glue whose DEFINE-REC-GUEST expands it: a build with the
    # explore switch (cmake/switch.cmake)
    if(XSPE_WITH_EXPLORE)
        list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/explore.lisp)
    endif()
    foreach(p ${xspe_rec_pairs})
        string(REGEX REPLACE "${XSPE_HOST}$" "" guest ${p})
        if(EXISTS ${CMAKE_CURRENT_LIST_DIR}/${guest}.lisp)
            list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/${guest}.lisp)
        endif()
        if(EXISTS ${CMAKE_CURRENT_LIST_DIR}/${p}.lisp)
            list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/${p}.lisp)
        elseif(NOT EXISTS ${CMAKE_CURRENT_LIST_DIR}/${guest}.lisp)
            xspe_rec_auto_guest(XSPE_LISP "${CMAKE_CURRENT_BINARY_DIR}/gen/rec" "${guest}" "${XSPE_HOST}")
        endif()
    endforeach()
    if(EXISTS ${CMAKE_CURRENT_LIST_DIR}/${XSPE_MACHINE}.lisp)
        list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/${XSPE_MACHINE}.lisp)
    endif()
    # and its glue, last
    if(EXISTS ${CMAKE_CURRENT_LIST_DIR}/${XSPE_MACHINE}${XSPE_HOST}.lisp)
        list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/${XSPE_MACHINE}${XSPE_HOST}.lisp)
    endif()
endif()
