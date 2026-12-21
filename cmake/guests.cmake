# SPDX-License-Identifier: GPL-3.0-or-later
# A guest whose programs are in another guest ISA: XSPE_GUEST_PROGRAMS_<isa> in its src/isa/<isa>/files.cmake
# (Direct3D 12's are DXIL). xspe_guests_expand puts each such ISA in the guests, before the guest that names
# it, once: the pairs load in the guests' order (src/isel/files.cmake), and a command pair reads its program
# command-stream replay goes through src/isa/dx12/stream.lisp + the host presenter (vkgfx / amframe). A machine names only the API (src/sys/xsx: dx12).
# xspe_guests_expand(OUT guest ...)
function(xspe_guests_expand out)
    set(all)
    foreach(g ${ARGN})
        foreach(p ${XSPE_GUEST_PROGRAMS_${g}})
            if(NOT p IN_LIST all)
                list(APPEND all ${p})
            endif()
        endforeach()
        if(NOT g IN_LIST all)
            list(APPEND all ${g})
        endif()
    endforeach()
    set(${out} ${all} PARENT_SCOPE)
endfunction()

# xspe_guests_sub_isas(OUT guest ...): expand unified multi-mode ISAs (e.g. arm -> a32 / a64) into their active sub-ISAs
function(xspe_guests_sub_isas out)
    set(all)
    foreach(g ${ARGN})
        if(DEFINED XSPE_GUEST_SUB_ISAS_${g})
            list(APPEND all ${XSPE_GUEST_SUB_ISAS_${g}})
        else()
            list(APPEND all ${g})
        endif()
    endforeach()
    set(${out} ${all} PARENT_SCOPE)
endfunction()
