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
set(XSPE_REC_MACHINE)
set(xspe_rec_pairs)
if(NOT XSPE_MACHINE_INTERP)
    set(xspe_rec_pairs ${XSPE_MACHINE_REC_PAIRS})
endif()
if(xspe_rec_pairs)
    list(APPEND XSPE_LISP
        ${XSPE_CORE_ACCESSCOST}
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
    # the machine's other CPUs that the pairs make blocks of (cmake/switch.cmake): a map each, for its own registers
    foreach(model ${XSPE_MACHINE_REC_ALSO_IS})
        xspe_rec_auto_regmap(XSPE_LISP "${CMAKE_CURRENT_BINARY_DIR}/gen/rec" "${model}" "${XSPE_HOST}"
            ":key :${model}")
    endforeach()
    # the machine's own guest on this host alone (the N64's RSP, the PS2's VU1): its map, before the emitter
    if(EXISTS ${CMAKE_CURRENT_LIST_DIR}/${XSPE_MACHINE}${XSPE_HOST}m.lisp)
        list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/${XSPE_MACHINE}${XSPE_HOST}m.lisp)
    elseif(DEFINED XSPE_REC_MACHINE_REGMAP_${XSPE_MACHINE}${XSPE_HOST})
        xspe_rec_machine_auto_regmap(XSPE_LISP "${CMAKE_CURRENT_BINARY_DIR}/gen/rec" "${XSPE_MACHINE}" "${XSPE_HOST}")
    endif()
    # the host's layer after the neutral emitter: emitx86.lisp writes x86-64 and IA-32 (with the SPU's
    # placement, place.lisp, which reads x86-64 code), emita64.lisp A64; 128-bit registers (vec.lisp) and a
    # guest's declared space (space.lisp) are host-neutral on the hosts with 128-bit registers (their host forms
    # are hooks of emitx86.lisp and emita64.lisp); gen<family>.lisp, after gen.lisp, turns a plan into the host's
    # forms
    # (the host's fact, src/isa/<host>/cpuhost.cmake: read for XSPE_HOST here, as a caller may set another
    # host than the build's, tests/rec/tests.cmake's pinned x86-64 files)
    # (on FreeBSD a PowerPC alone, as src/isa/ppc/cpuhost.cmake has it)
    if(XSPE_HOST STREQUAL "ppc" AND (CMAKE_SYSTEM_PROCESSOR MATCHES "^(ppc64le|PPC64LE|powerpc64le|POWERPC64LE)$"
            OR (CMAKE_SYSTEM_NAME STREQUAL "FreeBSD"
                AND CMAKE_SYSTEM_PROCESSOR MATCHES "${XSPE_CPU_HOST_PROCESSORS_ppc}")))
        message(FATAL_ERROR "XSPE_HOST=ppc: src/rec/emitppc.lisp stores big-endian instruction words, and its calls "
            "were run on Linux and the PS3 alone: ${CMAKE_SYSTEM_PROCESSOR} on ${CMAKE_SYSTEM_NAME} has no host layer")
    endif()
    set(xspe_rec_family ${XSPE_CPU_HOST_REC_FAMILY_${XSPE_HOST}})
    if(NOT xspe_rec_family OR NOT EXISTS ${CMAKE_CURRENT_LIST_DIR}/emit${xspe_rec_family}.lisp)
        message(FATAL_ERROR "XSPE_HOST=${XSPE_HOST}: its recompiler pairs (${xspe_rec_pairs}) need a host layer, and "
            "src/isa/${XSPE_HOST}/cpuhost.cmake names ${xspe_rec_family} (no src/rec/emit${xspe_rec_family}.lisp)")
    endif()
    list(APPEND XSPE_LISP
        ${CMAKE_CURRENT_LIST_DIR}/hosts.lisp
        ${CMAKE_CURRENT_LIST_DIR}/emit.lisp
        ${CMAKE_CURRENT_LIST_DIR}/emitcore.lisp)
    if(xspe_rec_family STREQUAL "x86")
        # the forms' shorter words, proved (REC-SHORT-FORM, emitx86.lisp)
        list(APPEND XSPE_LISP ${PROJECT_SOURCE_DIR}/src/isa/x86/shortwords.lisp)
    elseif(xspe_rec_family STREQUAL "rv64")
        list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/emitsolv.lisp)
    endif()
    list(APPEND XSPE_LISP
        ${CMAKE_CURRENT_LIST_DIR}/emit${xspe_rec_family}.lisp)
    if(xspe_rec_family STREQUAL "x86" OR xspe_rec_family STREQUAL "a64" OR xspe_rec_family STREQUAL "ppc")
        list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/vec.lisp ${CMAKE_CURRENT_LIST_DIR}/space.lisp ${CMAKE_CURRENT_LIST_DIR}/stack.lisp)
    endif()
    list(APPEND XSPE_LISP
        ${CMAKE_CURRENT_LIST_DIR}/gen.lisp
        ${CMAKE_CURRENT_LIST_DIR}/merge.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gen${xspe_rec_family}.lisp
        ${CMAKE_CURRENT_LIST_DIR}/block.lisp
        ${CMAKE_CURRENT_LIST_DIR}/lcode.lisp
        ${PROJECT_SOURCE_DIR}/src/isel/liveness.lisp  # which flags a condition reads, for guest.lisp
        ${CMAKE_CURRENT_LIST_DIR}/guest.lisp
        ${CMAKE_CURRENT_LIST_DIR}/memwin.lisp
        ${CMAKE_CURRENT_LIST_DIR}/sys.lisp
        ${CMAKE_CURRENT_LIST_DIR}/devirt.lisp
        ${CMAKE_CURRENT_LIST_DIR}/idiom.lisp
        ${CMAKE_CURRENT_LIST_DIR}/discover.lisp)
    if(EXISTS ${CMAKE_CURRENT_LIST_DIR}/emit${xspe_rec_family}idiom.lisp)
        list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/emit${xspe_rec_family}idiom.lisp)
    endif()
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/emitidiom.lisp)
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
        if(EXISTS ${CMAKE_CURRENT_LIST_DIR}/${p}.lisp)
            list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/${p}.lisp)
        elseif(EXISTS ${CMAKE_CURRENT_LIST_DIR}/${guest}.lisp)
            list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/${guest}.lisp)
        else()
            xspe_rec_auto_guest(XSPE_LISP "${CMAKE_CURRENT_BINARY_DIR}/gen/rec" "${guest}" "${XSPE_HOST}")
        endif()
    endforeach()
    # the machine's half (DEFINE-REC-MACHINE), after that of the machine it is built on (the Wii has the GameCube's),
    # and that of one of its modes alone (ctrlle.lisp): XSPE_REC_MACHINE, which a test that loads the recompiler
    # without the machine leaves out
    set(_rec_halves ${XSPE_MACHINE_BASE} sys/${XSPE_MACHINE} sys/${XSPE_MACHINE}${XSPE_MODE})
    list(REMOVE_DUPLICATES _rec_halves)
    foreach(p ${_rec_halves})
        string(REGEX REPLACE "^sys/" "" p "${p}")
        if(EXISTS ${CMAKE_CURRENT_LIST_DIR}/${p}.lisp)
            list(APPEND XSPE_REC_MACHINE ${CMAKE_CURRENT_LIST_DIR}/${p}.lisp)
        endif()
    endforeach()
    list(APPEND XSPE_LISP ${XSPE_REC_MACHINE})
    # and its glue, last (either <machine><host>.lisp or <guest>.lisp from XSPE_REC_MACHINE_REGMAP_<machine><host>)
    if(EXISTS ${CMAKE_CURRENT_LIST_DIR}/${XSPE_MACHINE}${XSPE_HOST}.lisp)
        list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/${XSPE_MACHINE}${XSPE_HOST}.lisp)
    elseif(DEFINED XSPE_REC_MACHINE_REGMAP_${XSPE_MACHINE}${XSPE_HOST})
        string(REGEX REPLACE " .*" "" _rec_mg "${XSPE_REC_MACHINE_REGMAP_${XSPE_MACHINE}${XSPE_HOST}}")
        if(EXISTS ${CMAKE_CURRENT_LIST_DIR}/${_rec_mg}.lisp)
            list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/${_rec_mg}.lisp)
        endif()
    endif()
endif()

# a second recompiler in the same kit: XSPE_REC_SECOND its package, in place of REC, XSPE_REC_SECOND_LISP the
# recompiler's files for it, XSPE_REC_SECOND_ISA and _ISEL what they need beside the kit's own (cmake/kit.cmake). Either
# for a second host, whose code goes to a memory of its own: the Cell's SPU (spurun.lisp), the switch rec-spu, for the
# unit that the machine declares (DEFUNIT). Or for a second guest on the same host, whose blocks go to the first one's
# region: XSPE_MACHINE_REC_SECOND of the machine.cmake, the guest, then the machine's files for it (docs/rec.md, "Two
# recompilers in one kit")
set(XSPE_REC_SECOND)
set(XSPE_REC_SECOND_ISA)
set(XSPE_REC_SECOND_ISEL)
set(XSPE_REC_SECOND_LISP)
if(XSPE_REC_SPU)
    set(XSPE_REC_SECOND rec-spu)
    set(XSPE_REC_SECOND_ISA ${XSPE_SPU})
    set(XSPE_REC_SECOND_ISEL ${XSPE_ISEL_CELLVEC})
    foreach(f package ../isa/spu/abi emitspu spujobs spuguest genspu regmap spumap hosts emit spurun vec space gen merge spurungen spuunit)
        list(APPEND XSPE_REC_SECOND_LISP ${CMAKE_CURRENT_LIST_DIR}/${f}.lisp)
    endforeach()
endif()
# xspe_rec_second_guest(OUT GEN_DIR GUEST HOST GLUE...)  the recompiler's files for a second guest on x86-64: those of
# the first (above) but what is not in the package REC (the shorter words, the flags' liveness) and what a guest's glue
# takes only where it is there (a branch's image, idioms, discovery, placement), with its own map and glue, then GLUE,
# the machine's files for it
function(xspe_rec_second_guest out gen_dir guest host)
    set(dir ${PROJECT_SOURCE_DIR}/src/rec)
    set(files ${dir}/package.lisp ${dir}/regmap.lisp)
    if(EXISTS ${dir}/${guest}${host}m.lisp)
        list(APPEND files ${dir}/${guest}${host}m.lisp)
    else()
        xspe_rec_auto_regmap(files "${gen_dir}" "${guest}" "${host}")
    endif()
    foreach(f hosts emit emitcore ../isa/x86/shortwords emitx86 vec space gen merge genx86 block lcode guest sys)
        list(APPEND files ${dir}/${f}.lisp)
    endforeach()
    list(FILTER files EXCLUDE REGEX "/shortwords[.]lisp$") # not in the package REC: the first's is there
    if(EXISTS ${dir}/${guest}${host}.lisp)
        list(APPEND files ${dir}/${guest}${host}.lisp)
    elseif(EXISTS ${dir}/${guest}.lisp)
        list(APPEND files ${dir}/${guest}.lisp)
    else()
        xspe_rec_auto_guest(files "${gen_dir}" "${guest}" "${host}")
    endif()
    foreach(f ${ARGN}) # a name of src/rec/, or a machine's own file by its path
        if(IS_ABSOLUTE "${f}")
            list(APPEND files ${f})
        else()
            list(APPEND files ${dir}/${f}.lisp)
        endif()
    endforeach()
    set(${out} ${files} PARENT_SCOPE)
endfunction()
# xspe_rec_shared(LIST)  the first recompiler's files in LIST told that a second guest's blocks share their region
function(xspe_rec_shared list)
    list(FIND ${list} ${PROJECT_SOURCE_DIR}/src/rec/regmap.lisp at)
    list(INSERT ${list} ${at} ${PROJECT_SOURCE_DIR}/src/rec/second.lisp)
    set(${list} ${${list}} PARENT_SCOPE)
endfunction()
if(XSPE_MACHINE_REC_SECOND AND XSPE_HOST STREQUAL "x86" AND xspe_rec_pairs)
    set(_rec_second_glue ${XSPE_MACHINE_REC_SECOND})
    list(POP_FRONT _rec_second_glue _rec_second_guest)
    if(XSPE_REC_SECOND_LISP)
        message(FATAL_ERROR "src/rec/files.cmake: a kit has two recompilers at the most: ${XSPE_REC_SECOND} is its second, "
            "and XSPE_MACHINE_REC_SECOND asks for ${_rec_second_guest}'s")
    endif()
    set(XSPE_REC_SECOND rec-${_rec_second_guest})
    xspe_rec_shared(XSPE_LISP)
    xspe_rec_second_guest(XSPE_REC_SECOND_LISP "${CMAKE_CURRENT_BINARY_DIR}/gen/rec" ${_rec_second_guest} ${XSPE_HOST}
        ${_rec_second_glue})
endif()
# derived Cell SPU back end of core:grv (thin ABI/LS/DMA contract on top of core/grvderive.lisp + emitspu.lisp)
set(XSPE_REC_GRVSPU ${CMAKE_CURRENT_LIST_DIR}/grvspu.lisp)
set(XSPE_REC_GRVSPUGEN ${CMAKE_CURRENT_LIST_DIR}/grvspugen.lisp)
set(XSPE_REC_GRVSPURT ${CMAKE_CURRENT_LIST_DIR}/grvspurt.lisp)
