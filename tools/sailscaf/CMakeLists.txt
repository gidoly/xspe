# SPDX-License-Identifier: GPL-3.0-or-later
# sailscaf: ScarletNX's Sail and decode files -> src/isa/<isa>/gen/enc.lisp and gen/stubs.lisp (docs/a64-from-sail.md).
# Both are committed and people work on them: the stubs become the semantics by hand, and sailscaf writes a stubs file
# only where none is. A run is rare, from a ScarletNX checkout that XSPE_SCARLETNX_DIR names; the input is not pinned
# (the description goes its own way from ScarletNX's Sail after the scaffold). Built only with -DXSPE_REGEN=ON.
add_executable(sailscaf sailscaf.c parse.c support.c)
target_compile_definitions(sailscaf PRIVATE _DEFAULT_SOURCE)
target_compile_options(sailscaf PRIVATE -Wall -Wextra -Wno-unused-parameter)

set(XSPE_SCARLETNX_DIR "" CACHE PATH "a ScarletNX checkout, the input of sailscaf (not pinned)")
if(XSPE_SCARLETNX_DIR)
    set(sg_dir ${XSPE_SCARLETNX_DIR}/src/nx/gpu/shader)
    set(sm53_sail gpu sm53 lut3 sm53_thread sm53_flow sm53_io sm53_memory sm53_int sm53_float sm53_texture)
    list(TRANSFORM sm53_sail PREPEND ${sg_dir}/sail/)
    list(TRANSFORM sm53_sail APPEND .sail)
    add_custom_target(sm53-regen
        COMMAND sailscaf --isa sm53 --decode ${sg_dir}/sm53.decode --roots ${sg_dir}/sail/sm53.roots
            --names ${CMAKE_CURRENT_SOURCE_DIR}/sm53.names
            --enc ${PROJECT_SOURCE_DIR}/src/isa/nvsass/gen/sm53-enc.lisp
            --stubs ${PROJECT_SOURCE_DIR}/src/isa/nvsass/gen/sm53-stubs.lisp ${sm53_sail}
        COMMENT "Regenerating src/isa/nvsass/gen/sm53-enc.lisp from ScarletNX's Sail")
    add_custom_target(sm86-regen
        COMMAND sailscaf --isa sm86 --width 128 --opcode-at 0 --guard 12 --operands sm86
            --decode ${sg_dir}/sm86.decode --roots ${sg_dir}/sail/sm86.roots
            --names ${CMAKE_CURRENT_SOURCE_DIR}/sm86.names
            --enc ${PROJECT_SOURCE_DIR}/src/isa/nvsass/gen/sm86-enc.lisp
            --stubs ${PROJECT_SOURCE_DIR}/src/isa/nvsass/gen/sm86-stubs.lisp
            ${sg_dir}/sail/gpu.sail ${sg_dir}/sail/lut3.sail ${sg_dir}/sail/sm86.sail
        COMMENT "Regenerating src/isa/nvsass/gen/sm86-enc.lisp from ScarletNX's Sail")
    set(a64_dir ${XSPE_SCARLETNX_DIR}/src/common/cpu/aarch64/sail)
    add_custom_target(a64-regen
        COMMAND sailscaf --a64 --roots ${a64_dir}/a64.roots --more-roots ${CMAKE_CURRENT_SOURCE_DIR}/a64.roots
            --names ${CMAKE_CURRENT_SOURCE_DIR}/a64.names
            --overlay ${a64_dir}/nx.sail
            --enc ${PROJECT_SOURCE_DIR}/src/isa/arm/a64/gen/enc.lisp
            --stubs ${PROJECT_SOURCE_DIR}/src/isa/arm/a64/gen/stubs.lisp ${a64_dir}/a64.sail
        COMMENT "Regenerating src/isa/arm/a64/gen/enc.lisp from ScarletNX's a64.sail")
endif()

# AArch32 (docs/a32-from-sail.md): sail-arm's instrs32.sail, not in ScarletNX's tree whole (its a32.sail holds only
# what its block compiler generates), at the commit ScarletNX's src/common/cpu/arm/sail/README.md names. ScarletNX's
# tools/sailgen --extract copies the roots' decode functions, clauses and execute functions from it, and sailscaf reads
# that copy; sail-arm's v8_base.sail is not read (its helpers are the primitives the stubs list).
set(XSPE_SAIL_ARM_DIR "" CACHE PATH "a sail-arm checkout (rems-project/sail-arm), the input of sailscaf --arm32")
set(XSPE_SAILGEN "" CACHE FILEPATH "ScarletNX's tools/sailgen, which extracts the AArch32 subset of sail-arm")
if(XSPE_SAIL_ARM_DIR AND XSPE_SAILGEN)
    add_custom_target(a32-regen
        COMMAND ${XSPE_SAILGEN} --extract ${CMAKE_CURRENT_SOURCE_DIR}/a32.roots -o ${CMAKE_CURRENT_BINARY_DIR}/a32.sail
            ${XSPE_SAIL_ARM_DIR}/arm-v9.4-a/src/instrs32.sail
        COMMAND sailscaf --arm32 --roots ${CMAKE_CURRENT_SOURCE_DIR}/a32.roots
            --enc ${PROJECT_SOURCE_DIR}/src/isa/arm/a32/gen/enc.lisp
            --stubs ${PROJECT_SOURCE_DIR}/src/isa/arm/a32/gen/stubs.lisp ${CMAKE_CURRENT_BINARY_DIR}/a32.sail
        COMMENT "Regenerating src/isa/arm/a32/gen/enc.lisp from sail-arm's instrs32.sail")
endif()
