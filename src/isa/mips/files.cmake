# SPDX-License-Identifier: GPL-3.0-or-later
# MIPS (src/isa/mips/README.md, docs/isa.md): one description, instantiated
# for each CPU model of XSPE_MIPS_MODELS (model/<name>.lisp), the PS1's
# R3000A and the PS2's R5900 by default (a machine narrows it: the PS1
# needs r3000a only, the PS2 r5900 and r3000a, its IOP; the N64 vr4300; the
# PSP allegrex).
# Encodings from binutils (gen/, tools/isagen/mips.lisp); the guest role (exec,
# asm) and the host role's encoders (enc). The list is a build's models of
# the family (cmake/models.cmake).
xspe_isa_models(mips ${CMAKE_CURRENT_LIST_DIR} r3000a r5900)
# xspe_mips_files(<var> <models> <bus>): the files of a description of
# MODELS (a list of model names) in load order, with the machine's memory
# map (bus.lisp) when BUS is true. The tests of one model call it for that
# model alone (tests/isa/mips/tests.cmake: the VR4300's).
function(xspe_mips_files var models bus)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    xspe_isa_model_files(model_files mips ${d} "${models}")
    set(l ${d}/package.lisp ${d}/model.lisp ${d}/state.lisp ${model_files})
    # a machine with a memory map (devices, mirrors) sets XSPE_MIPS_BUS in
    # its machine.cmake: every load, store and fetch then goes through
    # functions it defines again (bus.lisp, after the models: their byte order)
    if(bus)
        list(APPEND l ${d}/bus.lisp)
    endif()
    list(APPEND l ${d}/defmips.lisp ${d}/gen/opcodes.lisp)
    # the N64 RSP's hand-written encodings, before the shared bodies that use them
    if(rsp IN_LIST models)
        list(APPEND l ${d}/rspenc.lisp)
    endif()
    # the R5900's encodings with fields it ignores (VCLIPw's dest)
    if(r5900 IN_LIST models)
        list(APPEND l ${d}/eeenc.lisp)
    endif()
    # the Allegrex's MADD and MADDU, its own beside the R5900's (the same)
    if(allegrex IN_LIST models)
        list(APPEND l ${d}/alxenc.lisp)
    endif()
    # Cavium/Marvell Octeon's MIPS64r2 and Octeon/Octeon+/Octeon2 encodings
    if(octeon IN_LIST models)
        list(APPEND l ${d}/octeonenc.lisp)
    endif()
    # the VR4300's definitions and caches, which the shared loads and stores use
    if(vr4300 IN_LIST models)
        list(APPEND l ${d}/vrdefs.lisp ${d}/cache4k.lisp)
    endif()
    list(APPEND l ${d}/mips1.lisp)
    # the R3000A's own: its coprocessor 0 (the PS1's), its coprocessor 2, the GTE, and the timing of its
    # instruction cache, its multiplier and the GTE, which a machine charges (the PS1's costs)
    if(r3000a IN_LIST models)
        list(APPEND l ${d}/cop0r3k.lisp ${d}/gte.lisp ${d}/icache3k.lisp ${d}/timing3k.lisp)
    endif()
    # MIPS II and III, the R5900's, the VR4300's, and Octeon's (MIPS II's alone the Allegrex's)
    if(r5900 IN_LIST models OR vr4300 IN_LIST models OR allegrex IN_LIST models OR octeon IN_LIST models)
        list(APPEND l ${d}/mips3.lisp)
    endif()
    # coprocessor 1's moves and branches, the R5900's and the Allegrex's;
    # FCR31's exception fields, the VR4300's and the Allegrex's
    if(r5900 IN_LIST models OR allegrex IN_LIST models)
        list(APPEND l ${d}/cop1.lisp)
    endif()
    if(vr4300 IN_LIST models OR allegrex IN_LIST models)
        list(APPEND l ${d}/fcsr.lisp)
    endif()
    # the R5900's (the EE's own, COP0, MMI, FPU, VU0 macro mode)
    if(r5900 IN_LIST models)
        list(APPEND l ${d}/ee.lisp ${d}/cop0.lisp ${d}/mmi.lisp ${d}/eefloat.lisp
            ${d}/eefpmode.lisp ${d}/fpu.lisp ${d}/vu0.lisp)
    endif()
    # the N64 RSP's own (its scalar unit, COP0, the vector unit)
    if(rsp IN_LIST models)
        list(APPEND l ${d}/rsp.lisp ${d}/rspvu.lisp)
    endif()
    # the VR4300's (the N64's: its multiplier, LL/SC, TLB, COP0, FPU)
    if(vr4300 IN_LIST models)
        list(APPEND l ${d}/mips4k.lisp ${d}/mmu4k.lisp ${d}/cop0r4k.lisp ${d}/fpu4k.lisp)
    endif()
    # the Allegrex's (the PSP's: its own instructions, its FPU, its VFPU)
    if(allegrex IN_LIST models)
        list(APPEND l ${d}/allegrex.lisp ${d}/gen/vfputab.lisp ${d}/vfpu.lisp)
    endif()
    # Cavium/Marvell Octeon MIPS64r2 + Octeon/Octeon+/Octeon2 semantics
    if(octeon IN_LIST models)
        list(APPEND l ${d}/octeon.lisp)
    endif()
    list(APPEND l ${d}/exec.lisp ${d}/enc.lisp ${d}/asm.lisp)
    set(${var} ${l} PARENT_SCOPE)
endfunction()
xspe_mips_files(xspe_mips_l "${XSPE_MIPS_MODELS}" "${XSPE_MIPS_BUS}")
list(APPEND XSPE_LISP ${xspe_mips_l})
