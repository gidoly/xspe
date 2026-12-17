# sources.cmake: each generator of isagen, its settings and the committed file it writes (isagen.cmake).

# The generators that read only the repository: each build has their tests.

# the generic GPU cost model of each API family, the mean of the committed models (docs/cost.md, "Generic models")
foreach(m vkdesk vkmobile applegpu)
    xspe_isagen(cost_mean_${m} SOURCE costmean.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/generic/${m}.lisp
        SETTINGS dir=${PROJECT_SOURCE_DIR}/src/isa/spirv/cost name=${m})
endforeach()

# the Opus decoder's tables: the source of RFC 6716's Appendix A, which -DXSPE_OPUS_VECTORS=ON extracts
# (cmake/opus.cmake); the target opus_gen writes both
if(XSPE_OPUS_REF_DIR)
    foreach(p silk celt)
        xspe_isagen(opus_${p} SOURCE opusgen.lisp OUT ${PROJECT_SOURCE_DIR}/src/lib/opus/gen/${p}tab.lisp TARGET opus_gen
            SETTINGS dir=${XSPE_OPUS_REF_DIR} part=${p})
    endforeach()
endif()

set(XSPE_T210_TRM "" CACHE FILEPATH
    "the Tegra X1 TRM, a PDF ([T210TRM]): with XSPE_REGEN, the input of src/dev/soc/tegra/gen/xusb.lisp")
set(XSPE_DOCUMENTSASS_DIR "" CACHE PATH
    "DocumentSASS extracted sm_*_{instructions,latencies}.txt directory ([DOCUMENTSASS]): generates build/gen/nvsass/{sidl,cost}-sm*.lisp at build time")

# DocumentSASS SIDL encodings & scheduling cost models for NVIDIA SASS SM75..SM121f: generated
# into the build dir when -DXSPE_DOCUMENTSASS_DIR=<dir> is supplied (nothing nvdisasm-derived is committed).
if(XSPE_DOCUMENTSASS_DIR)
    foreach(_spec "sidl|nvsass|instructions|nvsass_sidl_gen" "cost|nvsass_cost|latencies|nvsass_cost_gen")
        string(REPLACE "|" ";" _parts "${_spec}")
        list(GET _parts 0 _kind)
        list(GET _parts 1 _src)
        list(GET _parts 2 _suffix)
        list(GET _parts 3 _target)
        set(_gen_inputs
            "${XSPE_ISAGEN_DIR}/core/package.lisp|${XSPE_ISAGEN_DIR}/core/text.lisp|${XSPE_ISAGEN_DIR}/core/scan.lisp|${XSPE_ISAGEN_DIR}/${_src}.lisp")
        set(_gen_outputs)
        foreach(_sm 75 80 86 89 90 100 103 110 120)
            set(_in_txt "${XSPE_DOCUMENTSASS_DIR}/sm_${_sm}_${_suffix}.txt")
            if(NOT EXISTS "${_in_txt}")
                message(FATAL_ERROR "XSPE_DOCUMENTSASS_DIR=${XSPE_DOCUMENTSASS_DIR}: missing sm_${_sm}_${_suffix}.txt")
            endif()
            set(_setfile "${CMAKE_BINARY_DIR}/isagen/sets/nvsass_${_kind}_sm${_sm}.txt")
            set(_out_lisp "${CMAKE_BINARY_DIR}/gen/nvsass/${_kind}-sm${_sm}.lisp")
            set(_sets_content "in=${_in_txt}\nsm=sm${_sm}\n")
            set(_old_sets "")
            if(EXISTS "${_setfile}")
                file(READ "${_setfile}" _old_sets)
            endif()
            if(NOT _old_sets STREQUAL "${_sets_content}")
                file(WRITE "${_setfile}" "${_sets_content}")
            endif()
            add_custom_command(
                OUTPUT "${_out_lisp}"
                COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> "-DINPUT=${_gen_inputs}"
                    -DSETFILE=${_setfile} -DOUT=${_out_lisp} -P ${XSPE_ISAGEN_DIR}/run.cmake
                DEPENDS ctil "${XSPE_ISAGEN_DIR}/${_src}.lisp" "${_in_txt}" "${_setfile}"
                COMMENT "isagen ${_src}.lisp: generating gen/nvsass/${_kind}-sm${_sm}.lisp"
                VERBATIM)
            list(APPEND _gen_outputs "${_out_lisp}")
        endforeach()
        add_custom_target(${_target} DEPENDS ${_gen_outputs})
    endforeach()
endif()

# The generators that read another project's files: only with -DXSPE_REGEN=ON.
if(NOT XSPE_REGEN)
    return()
endif()

# WebAssembly Core 3.0 and the threads proposal.
xspe_isagen(wasm SOURCE wasm.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/wasm/gen/opcodes.lisp
    SETTINGS spec=${XSPE_WASM_SPEC} threads=${XSPE_WASM_THREADS})
# Standard Android DEX instructions and data payloads.
xspe_isagen(dex SOURCE dex.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/dex/gen/opcodes.lisp
    SETTINGS table=${XSPE_DEX_TABLE})

# RISC-V: riscv-opcodes (cmake/deps.cmake). The extensions read, in order: RV64G (I, M, A, F, D, Zicsr,
# Zifencei); add one here and regenerate to describe more of RISC-V.
file(READ ${PROJECT_SOURCE_DIR}/cpmfile.json xspe_cpm_json)
string(JSON xspe_rv_version GET "${xspe_cpm_json}" riscv-opcodes version)
xspe_isagen(rv64 SOURCE rv64.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/rv64/gen/opcodes.lisp
    SETTINGS dir=${XSPE_RISCV_OPCODES_DIR} version=${xspe_rv_version}
        exts=rv_i,rv64_i,rv_m,rv64_m,rv_a,rv64_a,rv_f,rv64_f,rv_d,rv64_d,rv_zicsr,rv_zifencei)
xspe_isagen(rv32 SOURCE rv64.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/rv64/gen/rv32.lisp
    SETTINGS dir=${XSPE_RISCV_OPCODES_DIR} version=${xspe_rv_version} target=rv32-regen
        exts=rv_i,rv32_i,rv_m,rv_a,rv_f,rv_d,rv_zicsr,rv_zifencei)
string(JSON xspe_qemu_rv_ver GET "${xspe_cpm_json}" qemu version)
xspe_isagen(rv128 SOURCE rv64.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/rv64/gen/rv128.lisp
    SETTINGS dir=${XSPE_RISCV_OPCODES_DIR} version=${xspe_rv_version} target=rv128-regen
        exts=rv_i,rv64_i,rv128_i,rv_m,rv64_m,rv128_m,rv_a,rv64_a,rv_f,rv64_f,rv_d,rv64_d,rv_zicsr,rv_zifencei
        qemudecode=${XSPE_QEMU_RISCV_DECODE} "qemuver=commit ${xspe_qemu_rv_ver}")

# the PSP's VFPU: PPSSPP's fitted coefficients (cmake/deps.cmake), its arrays alone
xspe_isagen(mips_vfpu SOURCE vfpu.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/mips/gen/vfputab.lisp TARGET vfpu-regen
    SETTINGS in=${XSPE_PPSSPP_VFPU_UTILS} version=${XSPE_PPSSPP_VFPU_VERSION})

# Horizon's SVC table: ScarletNX's hos.svc (cmake/horizon.cmake, XSPE_SCARLETNX_DIR)
if(XSPE_SCARLETNX_DIR)
    xspe_isagen(horizon_svc SOURCE svcgen.lisp OUT ${XSPE_SVC_LISP} TARGET horizon_svc_gen
        SETTINGS in=${XSPE_HOS_SVC})
endif()

# the Game Boy's SM83: gbdev's Opcodes.json (cmake/deps.cmake)
xspe_isagen(gbsm83 SOURCE gbsm83.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/gbsm83/gen/opcodes.lisp
    SETTINGS json=${XSPE_GB_OPCODES} sha256=${XSPE_GB_OPCODES_SHA256} "version=${XSPE_GB_OPCODES_VERSION}")

# NEC V810 / VUE: MAME's BSD-3-Clause v810dasm.cpp and v810.cpp (cmake/deps.cmake)
xspe_isagen(v810 SOURCE v810.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/v810/gen/opcodes.lisp
    SETTINGS dasm=${XSPE_MAME_V810_DASM} cpu=${XSPE_MAME_V810_CPU} version=${XSPE_MAME_V810_VERSION})

# the GameCube's DSP: Duddie's manual, its LaTeX source (cmake/deps.cmake)
xspe_isagen(gcdsp SOURCE gcdsp.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/gcdsp/gen/opcodes.lisp
    SETTINGS tex=${XSPE_GCDSP_TEX} sha256=${XSPE_GCDSP_SHA256} "version=${XSPE_GCDSP_VERSION}")

# the HP Saturn: HP's SASM.DOC, chapter 9's codes (cmake/deps.cmake)
xspe_isagen(saturn SOURCE saturn.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/saturn/gen/opcodes.lisp
    SETTINGS doc=${XSPE_SASM_DOC} sha256=${XSPE_SASM_SHA256} version=${XSPE_SASM_VERSION})

# AMD's R700 ISA guide, as pdftotext -layout gives it
xspe_isagen(r700 SOURCE r700.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/r700/gen/enc.lisp
    SETTINGS sha256=${XSPE_R700_SHA256} PDFTEXT text=${XSPE_R700_PDF})

# 3dfx's SST-1 and Voodoo2 specifications, the same way; the target vd-regen writes both
xspe_isagen(voodoo_sst1 SOURCE voodoo.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/voodoo/gen/sst1.lisp TARGET vd-regen
    SETTINGS sha256=${XSPE_VD_SST1_SHA256} model=sst1 PDFTEXT text=${XSPE_VD_SST1_PDF})
xspe_isagen(voodoo_v2 SOURCE voodoo.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/voodoo/gen/voodoo2.lisp TARGET vd-regen
    SETTINGS sha256=${XSPE_VD_V2_SHA256} model=voodoo2 PDFTEXT text=${XSPE_VD_V2_PDF})

# SPIR-V: SPIRV-Headers' grammars (cmake/deps.cmake); the target spirv_gen writes the three files
string(JSON xspe_spirv_version GET "${xspe_cpm_json}" spirv-headers version)
get_filename_component(xspe_spirv_dir ${XSPE_SPIRV_GRAMMAR} DIRECTORY)
foreach(p kinds insts glsl450)
    set(in ${XSPE_SPIRV_GRAMMAR})
    if(p STREQUAL "glsl450")
        set(in ${xspe_spirv_dir}/extinst.glsl.std.450.grammar.json)
    endif()
    xspe_isagen(spirv_${p} SOURCE spirv.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/spirv/gen/${p}.lisp TARGET spirv_gen
        SETTINGS in=${in} version=${xspe_spirv_version} part=${p})
endforeach()

# Vulkan: the registry vk.xml (cmake/deps.cmake); the target vk_gen writes its files. gen/limits.lisp is
# vklimits.cmake's, from Vulkan-Profiles (the target vk_limits_gen, the test vk_limits_regen).
string(JSON xspe_vk_version GET "${xspe_cpm_json}" vulkan-headers version)
foreach(p enums types structs cmds dynstate formats)
    xspe_isagen(vk_${p} SOURCE vk.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/vk/gen/${p}.lisp TARGET vk_gen
        SETTINGS in=${XSPE_VK_REGISTRY} version=${xspe_vk_version} part=${p})
endforeach()
string(JSON xspe_vk_profiles_version GET "${xspe_cpm_json}" vulkan-profiles version)
set(XSPE_VKLIMITS_GEN_ARGS -DPROFILE=${XSPE_VK_MIN_PROFILE} -DXML=${XSPE_VK_REGISTRY}
    -DPROFILES_VERSION=${xspe_vk_profiles_version} -DHEADERS_VERSION=${xspe_vk_version} CACHE INTERNAL "")
add_custom_target(vk_limits_gen
    COMMAND ${CMAKE_COMMAND} ${XSPE_VKLIMITS_GEN_ARGS} -DOUT=${PROJECT_SOURCE_DIR}/src/isa/vk/gen/limits.lisp
        -P ${XSPE_ISAGEN_DIR}/vklimits.cmake
    COMMENT "Regenerating src/isa/vk/gen/limits.lisp from Vulkan-Profiles ${xspe_vk_profiles_version}")

# Direct3D 12: DirectX-Headers (cmake/deps.cmake); the target dx12_gen writes its files
if(XSPE_DX12_HEADERS_DIR)
    string(JSON xspe_dx12_version GET "${xspe_cpm_json}" directx-headers version)
    foreach(p enums types structs cmds formats limits)
        xspe_isagen(dx12_${p} SOURCE dx12.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/dx12/gen/${p}.lisp TARGET dx12_gen
            SETTINGS dir=${XSPE_DX12_HEADERS_DIR} version=${xspe_dx12_version} part=${p})
    endforeach()
endif()

# Hexagon: QEMU's target/hexagon (cmake/deps.cmake); the target hexagon-regen writes its files
string(JSON xspe_qemu_version GET "${xspe_cpm_json}" qemu version)
foreach(p insns hvx tables)
    xspe_isagen(hexagon_${p} SOURCE hexagon.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/hexagon/gen/${p}.lisp
        TARGET hexagon-regen SETTINGS dir=${XSPE_QEMU_HEXAGON_DIR} "version=commit ${xspe_qemu_version}" part=${p})
endforeach()
xspe_isagen(microblaze SOURCE microblaze.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/microblaze/gen/opcodes.lisp
    SETTINGS in=${XSPE_QEMU_MICROBLAZE_DECODE} "version=commit ${xspe_qemu_version}")

# PA-RISC (HPPA): QEMU's target/hppa/insns.decode (cmake/deps.cmake)
xspe_isagen(hppa SOURCE hppa.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/hppa/gen/opcodes.lisp
    SETTINGS in=${XSPE_QEMU_HPPA_DIR}/insns.decode "version=commit ${xspe_qemu_version}")
# LoongArch: QEMU's target/loongarch/insns.decode and tcg/insn_trans (cmake/deps.cmake)
xspe_isagen(loongarch SOURCE loongarch.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/loongarch/gen/opcodes.lisp
    SETTINGS dir=${XSPE_QEMU_LOONGARCH_DIR} "version=commit ${xspe_qemu_version}")
# Renesas RX: QEMU's target/rx/insns.decode (cmake/deps.cmake)
xspe_isagen(rx SOURCE rx.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/rx/gen/opcodes.lisp
    SETTINGS in=${XSPE_QEMU_RX_DIR}/insns.decode "version=commit ${xspe_qemu_version}")

# TriCore: QEMU's target/tricore (cmake/deps.cmake); the target tricore-regen writes its files
foreach(p opcodes csfr)
    xspe_isagen(tricore_${p} SOURCE tricore.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/tricore/gen/${p}.lisp
        TARGET tricore-regen SETTINGS dir=${XSPE_QEMU_TRICORE_DIR} "version=commit ${xspe_qemu_version}" part=${p})
endforeach()

# The PSP's error codes: pspsdk's pspkerror.h (cmake/deps.cmake)
xspe_isagen(psp_sce SOURCE psp.lisp OUT ${PROJECT_SOURCE_DIR}/src/sys/psp/gen/sce.lisp TARGET psp-regen
    SETTINGS in=${XSPE_PSPSDK_DIR}/src/user/pspkerror.h version=${XSPE_PSPSDK_VERSION})

# GNU binutils' opcode tables (cmake/deps.cmake). A target is MODEL:FEATURE,...; targets apart by "/".
string(JSON xspe_binutils_version GET "${xspe_cpm_json}" binutils version)
xspe_isagen(avr SOURCE avr.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/avr/gen/opcodes.lisp
    SETTINGS in=${XSPE_BINUTILS_DIR}/include/opcode/avr.h version=${xspe_binutils_version})
xspe_isagen(bpf SOURCE bpf.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/bpf/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version} pcap=${XSPE_PCAP_DIR})
xspe_isagen(or1k SOURCE or1k.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/or1k/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version})
xspe_isagen(cris SOURCE cris.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/cris/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version})
xspe_isagen(ez80 SOURCE ez80.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/ez80/gen/opcodes.lisp
    SETTINGS in=${XSPE_BINUTILS_DIR}/opcodes/z80-dis.c version=${xspe_binutils_version})
xspe_isagen(bfin SOURCE bfin.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/bfin/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version})
xspe_isagen(m32r SOURCE m32r.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/m32r/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version})
xspe_isagen(frv SOURCE frv.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/frv/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version})
foreach(p tilegx tilepro)
    xspe_isagen(tile_${p} SOURCE tile.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/tile/gen/${p}.lisp
        TARGET tile-regen SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version} part=${p})
endforeach()
xspe_isagen(mn10300 SOURCE mn10300.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/mn10300/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version})
xspe_isagen(amd29k SOURCE amd29k.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/amd29k/gen/opcodes.lisp
    SETTINGS in=${XSPE_A29K_OPC} version=${XSPE_A29K_VERSION}
        targets=am29000:base/am29050:base,am29050)
xspe_isagen(score SOURCE score.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/score/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version})
xspe_isagen(epiphany SOURCE epiphany.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/epiphany/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version})
xspe_isagen(vax SOURCE vax.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/vax/gen/opcodes.lisp
    SETTINGS in=${XSPE_BINUTILS_DIR}/include/opcode/vax.h version=${xspe_binutils_version})
xspe_isagen(pdp11 SOURCE pdp11.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/pdp11/gen/opcodes.lisp
    SETTINGS in=${XSPE_PDP11_OPC} version=${xspe_binutils_version}
        targets=lsi11:basic,leis,mxps/lsi11kev:basic,leis,mxps,eis,fis/pdp1134:basic,leis,eis,mxps/pdp1134f:basic,leis,eis,mxps,fpp/pdp1145:basic,leis,eis,spl/pdp1145f:basic,leis,eis,spl,fpp/pdp1170:basic,leis,eis,spl/pdp1170f:basic,leis,eis,spl,fpp/j11:basic,leis,csm,eis,mfpt,mproc,mxps,spl,fpp)
xspe_isagen(sh SOURCE sh.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/sh/gen/opcodes.lisp
    SETTINGS in=${XSPE_BINUTILS_DIR}/opcodes/sh-opc.h version=${xspe_binutils_version}
        targets=sh1:sh1/sh2:sh2/sh3:sh3/sh4:sh4)
xspe_isagen(h8300 SOURCE h8300.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/h8300/gen/opcodes.lisp
    SETTINGS in=${XSPE_BINUTILS_DIR}/include/opcode/h8300.h version=${xspe_binutils_version}
        targets=h8300:h8/h8300h:h8,h8h/h8s:h8,h8h,h8s/h8sx:h8,h8h,h8s,h8sx)
xspe_isagen(ns32k SOURCE ns32k.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/ns32k/gen/opcodes.lisp
    SETTINGS in=${XSPE_BINUTILS_DIR}/include/opcode/ns32k.h version=${xspe_binutils_version}
        targets=ns32032:base/ns32532:base,ns32532)
xspe_isagen(alpha SOURCE alpha.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/alpha/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version}
        targets=ev4:base/ev45:base/ev5:base/ev56:base,bwx/pca56:base,bwx,mvi/ev6:base,bwx,fix,mvi/ev67:base,bwx,fix,cix,mvi/ev68:base,bwx,fix,cix,mvi)
xspe_isagen(ppc SOURCE ppc.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/ppc/gen/ps.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version})
xspe_isagen(ia64 SOURCE ia64.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/ia64/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version})
xspe_isagen(s390 SOURCE s390.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/s390/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version})
xspe_isagen(lm32 SOURCE lm32.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/lm32/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version})
xspe_isagen(csky SOURCE csky.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/csky/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version}
        targets=ck610:1:CSKYV1_ISA_E1/ck801:2:CSKYV2_ISA_E1,CSKY_ISA_TRUST/ck802:2:CSKYV2_ISA_E1,CSKY_ISA_TRUST,CSKYV2_ISA_1E2,CSKY_ISA_NVIC/ck803:2:CSKYV2_ISA_E1,CSKY_ISA_TRUST,CSKYV2_ISA_1E2,CSKY_ISA_NVIC,CSKYV2_ISA_2E3,CSKY_ISA_MP/ck807:2:CSKYV2_ISA_E1,CSKY_ISA_TRUST,CSKYV2_ISA_1E2,CSKY_ISA_NVIC,CSKYV2_ISA_2E3,CSKY_ISA_MP,CSKYV2_ISA_3E7,CSKY_ISA_MP_1E2,CSKY_ISA_CACHE/ck810:2:CSKYV2_ISA_E1,CSKY_ISA_TRUST,CSKYV2_ISA_1E2,CSKY_ISA_NVIC,CSKYV2_ISA_2E3,CSKY_ISA_MP,CSKYV2_ISA_3E7,CSKY_ISA_MP_1E2,CSKY_ISA_CACHE,CSKYV2_ISA_7E10,CSKY_ISA_FLOAT_E1,CSKY_ISA_FLOAT_1E2/ck860:2:CSKYV2_ISA_E1,CSKY_ISA_TRUST,CSKYV2_ISA_1E2,CSKY_ISA_NVIC,CSKYV2_ISA_2E3,CSKY_ISA_MP,CSKYV2_ISA_3E7,CSKY_ISA_MP_1E2,CSKY_ISA_CACHE,CSKYV2_ISA_7E10,CSKYV2_ISA_10E60,CSKYV2_ISA_3E3R1,CSKYV2_ISA_3E3R2,CSKYV2_ISA_3E3R3,CSKY_ISA_FLOAT_7E60)
xspe_isagen(c6x SOURCE c6x.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/c6x/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version}
        targets=c62x:C62X/c64x:C62X,C64X/c64xp:C62X,C64X,C64XP/c67x:C62X,C67X/c674x:C62X,C64X,C64XP,C67X,C67XP,C674X)
xspe_isagen(sparc SOURCE sparc.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/sparc/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version})
xspe_isagen(msp430 SOURCE msp430.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/msp430/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version})
xspe_isagen(arc SOURCE arc.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/arc/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version})
xspe_isagen(nds32 SOURCE nds32.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/nds32/gen/opcodes.lisp
    SETTINGS in=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version})
xspe_isagen(nios2 SOURCE nios2.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/nios2/gen/opcodes.lisp
    SETTINGS dir=${XSPE_NIOS2_DIR} version=${XSPE_NIOS2_VERSION})
xspe_isagen(m68k SOURCE m68k.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/m68k/gen/opcodes.lisp
    SETTINGS dir=${XSPE_BINUTILS_DIR} version=${xspe_binutils_version}
        targets=m68000:m68000/m68008:m68000/m68010:m68010/m68ec020:m68020/m68020:m68020,m68881,m68851/m68ec030:m68030:-mmu/m68030:m68030,m68881/m68ec040:m68040:-fpu:-mmu/m68lc040:m68040:-fpu/m68040:m68040/m68ec060:m68060:-fpu:-mmu/m68lc060:m68060:-fpu/m68060:m68060/cpu32:cpu32/scc68070:m68000)
# MIPS: pspdev's binutils with the Allegrex, and PPSSPP's VFPU header
string(JSON xspe_alx_version GET "${xspe_cpm_json}" binutils-allegrex-opc version)
string(SUBSTRING "${xspe_alx_version}" 0 8 xspe_alx_short)
xspe_isagen(mips SOURCE mips.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/mips/gen/opcodes.lisp
    SETTINGS in=${XSPE_MIPS_OPC} header=${XSPE_MIPS_VFPU_H}
        version=${xspe_binutils_version}+pspdev-allegrex-${xspe_alx_short}
        targets=r3000a:1/r5900:3:INSN_5900/vr4300:3/allegrex:2:INSN_ALLEGREX)

# NVIDIA's class headers (open-gpu-doc) and nvgpu's GMMU header; the target maxwell_gen writes the eight files.
# specs: NAME=HEADER[:PREFIX] apart by ","
string(JSON xspe_ogd_version GET "${xspe_cpm_json}" open-gpu-doc version)
string(JSON xspe_nvgpu_version GET "${xspe_cpm_json}" nvgpu version)
set(xspe_nvgpu_gen ${PROJECT_SOURCE_DIR}/src/dev/gpu/nvgpu/gen)
set(xspe_ogd root=${XSPE_OPEN_GPU_DOC_DIR} version=${xspe_ogd_version})
xspe_isagen(maxwell SOURCE mx.lisp OUT ${xspe_nvgpu_gen}/methods.lisp TARGET maxwell_gen
    SETTINGS part=methods ${xspe_ogd}
        specs=3d=classes/3d/clb197.h,compute=classes/compute/clb1c0.h,i2m=classes/inline-to-memory/cla140.h,2d=classes/twod/cl902d.h,dma=classes/dma-copy/clb0b5.h)
xspe_isagen(maxwell_formats SOURCE mx.lisp OUT ${xspe_nvgpu_gen}/formats.lisp TARGET maxwell_gen
    SETTINGS part=formats ${xspe_ogd}
        specs=texture=classes/3d/clb197tex.h:NVB197_TEXHEAD_BL_COMPONENTS_SIZES_,color=classes/3d/clb197.h:NVB197_SET_COLOR_TARGET_FORMAT_V_,zeta=classes/3d/clb197.h:NVB197_SET_ZT_FORMAT_V_)
xspe_isagen(maxwell_qmd SOURCE mx.lisp OUT ${xspe_nvgpu_gen}/qmd.lisp TARGET maxwell_gen
    SETTINGS part=qmd ${xspe_ogd} specs=compute=classes/compute/clb1c0qmd.h:NVB1C0_QMDV01_07_)
xspe_isagen(maxwell_tex SOURCE mx.lisp OUT ${xspe_nvgpu_gen}/tex.lisp TARGET maxwell_gen
    SETTINGS part=tex ${xspe_ogd}
        specs=tic-bl=classes/3d/clb197tex.h:NVB197_TEXHEAD_BL_,tic-pitch=classes/3d/clb197tex.h:NVB197_TEXHEAD_PITCH_,tic-1d=classes/3d/clb197tex.h:NVB197_TEXHEAD_1D_,tsc=classes/3d/clb197tex.h:NVB197_TEXSAMP)
xspe_isagen(maxwell_sph SOURCE mx.lisp OUT ${xspe_nvgpu_gen}/sph.lisp TARGET maxwell_gen
    SETTINGS part=sph ${xspe_ogd}
        specs=vtg=classes/3d/cla097sph.h:NVA097_SPHV3T1_,ps=classes/3d/cla097sph.h:NVA097_SPHV3T2_,vtg4=classes/3d/clc797sph.h:NVC797_SPHV4T1_,ps4=classes/3d/clc797sph.h:NVC797_SPHV4T2_)
xspe_isagen(maxwell_gmmu SOURCE mx.lisp OUT ${xspe_nvgpu_gen}/gmmu.lisp TARGET maxwell_gen
    SETTINGS part=gmmu root=${XSPE_NVGPU_DIR} version=${xspe_nvgpu_version}
        specs=gm20b=drivers/gpu/nvgpu/include/nvgpu/hw/gm20b/hw_gmmu_gm20b.h)
xspe_isagen(maxwell_ga10f SOURCE mx.lisp OUT ${xspe_nvgpu_gen}/ga10f.lisp TARGET maxwell_gen
    SETTINGS part=methods model=ga10f name=ga10f.lisp ${xspe_ogd}
        specs=3d=classes/3d/clc797.h,compute=classes/compute/clc7c0.h,i2m=classes/inline-to-memory/cla140.h,2d=classes/twod/cl902d.h,dma=classes/dma-copy/clc7b5.h)
xspe_isagen(maxwell_qmd3 SOURCE mx.lisp OUT ${xspe_nvgpu_gen}/qmd3.lisp TARGET maxwell_gen
    SETTINGS part=qmd model=ga10f name=qmd3.lisp ${xspe_ogd} specs=compute=classes/compute/clc7c0qmd.h:NVC7C0_QMDV03_00_)

# Mesa (cmake/deps.cmake): the MME2's encodings (ScarletNX's Mesa fork), Adreno, Mali and Intel's GPUs
if(XSPE_MESA_DIR)
    xspe_isagen(mme2 SOURCE mme2.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/nvmme/gen/mme2-enc.lisp TARGET mme2_gen
        SETTINGS root=${XSPE_MESA_DIR} "version=scarletnx/mesa ddccd84425715d8b60525627bcd526800b863235")
    set(xspe_mesa mesa=${XSPE_MESA_DIR} version=${XSPE_MESA_VERSION} sha512=${XSPE_MESA_SHA512})
    foreach(p regs ir3)
        xspe_isagen(adreno_${p} SOURCE adreno.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/adreno/gen/${p}.lisp
            TARGET adreno-regen SETTINGS ${xspe_mesa} part=${p})
    endforeach()
    foreach(p genxml valhall bifrost formats)
        xspe_isagen(mali_${p} SOURCE mali.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/mali/gen/${p}.lisp
            TARGET mali-regen SETTINGS ${xspe_mesa} part=${p})
    endforeach()
    foreach(p structs cmds mmio eu)
        xspe_isagen(i915_${p} SOURCE i915.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/i915/gen/${p}.lisp
            TARGET i915-regen SETTINGS ${xspe_mesa} part=${p})
    endforeach()
endif()

# Apple's GPU: the Mesa fork with the Asahi driver, a checkout that XSPE_AGX_MESA_SRC names
if(XSPE_AGX_MESA_SRC)
    foreach(p isa cmds)
        xspe_isagen(agx_${p} SOURCE agx.lisp OUT ${PROJECT_SOURCE_DIR}/src/isa/agx/gen/${p}.lisp TARGET agx-regen
            SETTINGS mesa=${XSPE_AGX_MESA_SRC} commit=${XSPE_AGX_MESA_COMMIT} part=${p})
    endforeach()
endif()

# Tables of another project (docs/design.md), each from a checkout that its cache variable names
# (cmake/vita.cmake, xbox.cmake, ps3.cmake, orbis.cmake). ctil has no DIRECTORY: CMake lists a tree's files.
# xspe_isagen_rev(DIR VAR): DIR's git commit, or "" when DIR is not a git checkout
function(xspe_isagen_rev dir var)
    execute_process(COMMAND git -C ${dir} rev-parse HEAD OUTPUT_VARIABLE rev
        OUTPUT_STRIP_TRAILING_WHITESPACE RESULT_VARIABLE rc ERROR_QUIET)
    if(NOT rc EQUAL 0)
        set(rev "")
    endif()
    set(${var} "${rev}" PARENT_SCOPE)
endfunction()
# xspe_isagen_need_rev(DIR VAR): DIR's git commit; a tree of no commit stops the configure (the header names it)
function(xspe_isagen_need_rev dir var)
    xspe_isagen_rev(${dir} rev)
    if(NOT rev)
        message(FATAL_ERROR "${dir}: not a git checkout, and the generated file names its commit")
    endif()
    set(${var} "${rev}" PARENT_SCOPE)
endfunction()

# The PS Vita's functions by NID: ScarletNX's src/vita/hle/*.hook
if(XSPE_SCARLETNX_DIR)
    file(GLOB xspe_vita_hooks ${XSPE_SCARLETNX_DIR}/src/vita/hle/*.hook)
    if(NOT xspe_vita_hooks)
        message(FATAL_ERROR "XSPE_SCARLETNX_DIR=${XSPE_SCARLETNX_DIR}: no src/vita/hle/*.hook")
    endif()
    list(SORT xspe_vita_hooks)
    list(JOIN xspe_vita_hooks "," xspe_vita_hooks)
    xspe_isagen(vita_nid SOURCE vnidgen.lisp OUT ${XSPE_VITA_NID_LISP} TARGET vita_nid_gen
        SETTINGS hooks=${xspe_vita_hooks})
endif()

# xboxkrnl.exe's exports: nxdk's lib/xboxkrnl/xboxkrnl.exe.def
if(XSPE_NXDK_DIR)
    set(xspe_nxdk_def ${XSPE_NXDK_DIR}/lib/xboxkrnl/xboxkrnl.exe.def)
    if(NOT EXISTS ${xspe_nxdk_def})
        message(FATAL_ERROR "XSPE_NXDK_DIR=${XSPE_NXDK_DIR}: no lib/xboxkrnl/xboxkrnl.exe.def")
    endif()
    xspe_isagen_rev(${XSPE_NXDK_DIR} xspe_nxdk_rev)
    if(xspe_nxdk_rev)
        set(xspe_nxdk_rev "commit ${xspe_nxdk_rev}")
    else()
        set(xspe_nxdk_rev "an nxdk tree of no git commit")
    endif()
    xspe_isagen(xbox_krnl SOURCE xkgen.lisp OUT ${XSPE_XBOX_EXPORTS_LISP} TARGET xbox_krnl_gen
        SETTINGS in=${xspe_nxdk_def} "from=${xspe_nxdk_rev}")
endif()

# The PS3's PRX functions and LV2's system calls: RPCS3's modules and lv2.cpp (facts only, [RPCS3])
if(XSPE_RPCS3_DIR)
    set(xspe_rpcs3_mods ${XSPE_RPCS3_DIR}/rpcs3/Emu/Cell/Modules)
    if(NOT EXISTS ${XSPE_RPCS3_DIR}/rpcs3/Emu/Cell/lv2/lv2.cpp)
        message(FATAL_ERROR "XSPE_RPCS3_DIR=${XSPE_RPCS3_DIR}: no rpcs3/Emu/Cell/lv2/lv2.cpp")
    endif()
    file(GLOB xspe_rpcs3_files RELATIVE ${xspe_rpcs3_mods} ${xspe_rpcs3_mods}/*.cpp)
    list(SORT xspe_rpcs3_files)
    list(JOIN xspe_rpcs3_files "," xspe_rpcs3_files)
    xspe_isagen_need_rev(${XSPE_RPCS3_DIR} xspe_rpcs3_rev)
    xspe_isagen(ps3_funcs SOURCE p3fngen.lisp OUT ${XSPE_PS3_FUNCS_LISP} TARGET ps3_funcs_gen
        SETTINGS dir=${XSPE_RPCS3_DIR} version=${xspe_rpcs3_rev} modules=${xspe_rpcs3_files})
endif()

# The Orbis libraries' functions by NID: AnyPS5's core/libs/prx and KytyPS5's src/libs (facts only, [ANYPS5],
# [KYTYPS5]); libSceAgc's register defaults: KytyPS5's agcRegisterDefaults.inc, with Mesa's gfx103.json
if(XSPE_ANYPS5_DIR AND XSPE_KYTY_DIR)
    if(NOT EXISTS ${XSPE_ANYPS5_DIR}/core/libs/prx OR NOT EXISTS ${XSPE_KYTY_DIR}/src/libs)
        message(FATAL_ERROR "XSPE_ANYPS5_DIR=${XSPE_ANYPS5_DIR}, XSPE_KYTY_DIR=${XSPE_KYTY_DIR}: no core/libs/prx or src/libs")
    endif()
    file(GLOB_RECURSE xspe_anyps5_files RELATIVE ${XSPE_ANYPS5_DIR}/core/libs/prx ${XSPE_ANYPS5_DIR}/core/libs/prx/*)
    file(GLOB_RECURSE xspe_kyty_files RELATIVE ${XSPE_KYTY_DIR}/src/libs ${XSPE_KYTY_DIR}/src/libs/*)
    list(JOIN xspe_anyps5_files "," xspe_anyps5_files)
    list(JOIN xspe_kyty_files "," xspe_kyty_files)
    xspe_isagen_need_rev(${XSPE_ANYPS5_DIR} xspe_anyps5_rev)
    xspe_isagen_need_rev(${XSPE_KYTY_DIR} xspe_kyty_rev)
    xspe_isagen(orbis_nid SOURCE onidgen.lisp OUT ${XSPE_ORBIS_NIDS_LISP} TARGET orbis_nid_gen
        SETTINGS anyps5=${XSPE_ANYPS5_DIR} anyps5-version=${xspe_anyps5_rev} anyps5-files=${xspe_anyps5_files}
            kyty=${XSPE_KYTY_DIR} kyty-version=${xspe_kyty_rev} kyty-files=${xspe_kyty_files})
endif()
if(XSPE_KYTY_DIR AND XSPE_MESA_DIR)
    xspe_isagen(ps5_agcregs SOURCE agcdefs.lisp OUT ${PROJECT_SOURCE_DIR}/src/sys/ps5/hle/agcregs.lisp
        SETTINGS inc=${XSPE_KYTY_DIR}/src/libs/agcRegisterDefaults.inc
            json=${XSPE_MESA_DIR}/src/amd/registers/gfx103.json)
endif()

# A Tegra X1 block's register resets and writable bits: the TRM's register chapters, as pdftotext -layout gives them
if(XSPE_T210_TRM)
    xspe_isagen(tegra_xusb SOURCE t210gen.lisp OUT ${PROJECT_SOURCE_DIR}/src/dev/soc/tegra/gen/xusb.lisp
        SETTINGS block=xusb PDFTEXT trm=${XSPE_T210_TRM})
endif()
