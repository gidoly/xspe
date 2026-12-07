# SPDX-License-Identifier: GPL-3.0-or-later
# The kit's files in load order, for one build: a machine (its guest ISAs
# and its system), a CPU host and a GPU host (docs/design.md, "Guests,
# hosts and machines"). Each area lists its own files in <area>/files.cmake
# (appending to XSPE_LISP); core comes first.
set(XSPE_MACHINE ps3 CACHE STRING "the machine: src/sys/<machine>")
set(XSPE_HOST x86 CACHE STRING "the CPU host ISA: src/isa/<host>")
set(XSPE_GPU vk CACHE STRING "the GPU host: vk (Vulkan + SPIR-V), vk-cuda (Vulkan + SPIR-V + CUDA), cuda (CUDA standalone, emulated ROPs), vk-cuda-rop (Vulkan + CUDA only, emulated ROPs), voodoo (a 3dfx Voodoo), sgx (the Vita's SGX: SceGxm and USSE), pica (the 3DS's PICA200) or dx12 (Direct3D 12 + DXIL)")
set_property(CACHE XSPE_GPU PROPERTY STRINGS vk vk-cuda cuda vk-cuda-rop voodoo sgx pica dx12)
if(NOT EXISTS ${CMAKE_CURRENT_LIST_DIR}/sys/${XSPE_MACHINE}/machine.cmake)
    message(FATAL_ERROR "XSPE_MACHINE=${XSPE_MACHINE}: no src/sys/${XSPE_MACHINE}/machine.cmake")
endif()
if(NOT EXISTS ${CMAKE_CURRENT_LIST_DIR}/isa/${XSPE_HOST}/files.cmake)
    message(FATAL_ERROR "XSPE_HOST=${XSPE_HOST}: no src/isa/${XSPE_HOST}")
endif()
# the GPU host's ISAs: Vulkan with its shaders' SPIR-V, or the Voodoo (src/isa/voodoo), on which the
# presenter plans its operations with the CPU host as an assist (src/present/README.md, "On a Voodoo")
if(XSPE_GPU STREQUAL "vk")
    set(XSPE_GPU_ISAS spirv vk)
elseif(XSPE_GPU STREQUAL "vk-cuda")
    # compound GPU host: Vulkan (hardware ROPs) + SPIR-V + CUDA
    set(XSPE_GPU_ISAS spirv vk cuda)
elseif(XSPE_GPU STREQUAL "cuda")
    # compound GPU host: CUDA standalone (compute shaders + emulated ROPs)
    set(XSPE_GPU_ISAS cuda)
elseif(XSPE_GPU STREQUAL "vk-cuda-rop")
    # compound GPU host: Vulkan (presentation/surfaces) + CUDA only (emulated ROPs)
    set(XSPE_GPU_ISAS vk cuda)
elseif(XSPE_GPU STREQUAL "voodoo")
    set(XSPE_GPU_ISAS voodoo)
elseif(XSPE_GPU STREQUAL "sgx")
    # the SGX543MP4+: its shaders' ISA, the USSE, and SceGxm's commands (src/isa/usse, src/isa/gxm)
    set(XSPE_GPU_ISAS usse gxm)
elseif(XSPE_GPU STREQUAL "pica")
    set(XSPE_GPU_ISAS pica)
elseif(XSPE_GPU STREQUAL "dx12")
    set(XSPE_GPU_ISAS spirv dx12 dxil)
else()
    message(FATAL_ERROR "XSPE_GPU=${XSPE_GPU}: vk, vk-cuda, cuda, vk-cuda-rop, voodoo, sgx, pica or dx12")
endif()

set(XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/core/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/types.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/bits.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/float.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/decflt.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/vec.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/undef.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/host.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/native.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/console.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/worker.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/isa.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/model.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/regs.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/lock.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/exc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/flow.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/call.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/gfx.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/texfmt.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/shade.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/cost.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/cost/generic.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/wait.lisp
    ${CMAKE_CURRENT_LIST_DIR}/core/pt.lisp)
set(XSPE_CORE ${XSPE_LISP})

# the machine: XSPE_GUESTS (its guest ISAs, src/isa/<isa>),
# XSPE_MACHINE_AREAS (its system, src/sys/<machine>/...), of which
# XSPE_MACHINE_SERVICE_AREAS are the system's kernel and services answered by
# xspe, XSPE_MACHINE_HLE_AREAS hooks of a game's functions and XSPE_MACHINE_DEVICE_AREAS
# the modelled hardware (src/dev/<device>, or the machine's own bus),
# XSPE_MACHINE_MODES, and the
# switches it sets (cmake/switch.cmake). A second inclusion (the tests pin
# other selections) starts the switches over, so that the machine's are told
# apart from the defaults again.
foreach(s ${XSPE_SWITCHES})
    unset(${XSPE_SWITCH_VAR_${s}})
endforeach()
set(XSPE_MACHINE_MODES)
set(XSPE_MACHINE_HLE_AREAS)
set(XSPE_MACHINE_SERVICE_AREAS)
set(XSPE_MACHINE_DEVICE_AREAS)
set(XSPE_MACHINE_BASE)
set(XSPE_MACHINE_GPUS)
# a family's models of the build (cmake/models.cmake): a machine's machine.cmake sets its list's default, and
# every ISA's files.cmake reads it
include(${PROJECT_SOURCE_DIR}/cmake/models.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/sys/${XSPE_MACHINE}/machine.cmake)
# the GPU hosts the machine is described for (XSPE_MACHINE_GPUS, default vk): a machine whose GPU
# reaches the presenter through Vulkan pairs only (src/isel/<gpu>vk*.lisp) has no other
if(NOT XSPE_MACHINE_GPUS)
    set(XSPE_MACHINE_GPUS vk)
endif()
if("vk" IN_LIST XSPE_MACHINE_GPUS)
    list(APPEND XSPE_MACHINE_GPUS vk-cuda cuda vk-cuda-rop)
    list(REMOVE_DUPLICATES XSPE_MACHINE_GPUS)
endif()
if(NOT XSPE_GPU IN_LIST XSPE_MACHINE_GPUS)
    message(FATAL_ERROR "XSPE_GPU=${XSPE_GPU}: the machine ${XSPE_MACHINE} is described for ${XSPE_MACHINE_GPUS} only "
        "(XSPE_MACHINE_GPUS in src/sys/${XSPE_MACHINE}/machine.cmake: its GPU reaches the presenter through Vulkan pairs)")
endif()
# with the Voodoo as the GPU host, a guest's pair with it (src/isel/rdpvd.lisp) is on unless the
# user or the machine says otherwise (the voodoo switch)
if(XSPE_GPU STREQUAL "voodoo" AND NOT DEFINED XSPE_VOODOO_GPU)
    set(XSPE_VOODOO_GPU ON)
endif()
# the build's switches, decided now: each switch's variable ON or OFF, and
# <build>/gen/build.lisp, the build as a model (docs/design.md, "Build switches")
include(${CMAKE_CURRENT_LIST_DIR}/../cmake/switch.cmake)
list(APPEND XSPE_LISP ${XSPE_BUILD_LISP})
# the voodoo switch: the Voodoo a GPU host beside Vulkan (its files, and the guests' pairs with it,
# src/isel/rdpvd.lisp)
if(XSPE_VOODOO_GPU)
    list(APPEND XSPE_GPU_ISAS voodoo)
    list(REMOVE_DUPLICATES XSPE_GPU_ISAS)
endif()

# XSPE_<ISA>: every ISA's own files (src/isa/<isa>/files.cmake), whether or
# not the build gives it a role: tests load an ISA outside the build's roles
# (the x86 tests in a build for another host, a new ISA's tests in every
# build). XSPE_ISAS lists them. Only the ISAs with a role go into XSPE_LISP.
file(GLOB xspe_isa_dirs RELATIVE ${CMAKE_CURRENT_LIST_DIR}/isa ${CMAKE_CURRENT_LIST_DIR}/isa/*/files.cmake)
set(XSPE_ISAS)
set(xspe_lisp_saved ${XSPE_LISP})
foreach(f ${xspe_isa_dirs})
    get_filename_component(isa ${f} DIRECTORY)
    list(APPEND XSPE_ISAS ${isa})
    set(XSPE_LISP)
    include(${CMAKE_CURRENT_LIST_DIR}/isa/${isa}/files.cmake)
    string(TOUPPER ${isa} ISA)
    set(XSPE_${ISA} ${XSPE_LISP})
endforeach()
set(XSPE_LISP ${xspe_lisp_saved})

# XSPE_<AREA>: the files one area adds (tests load core + their area + its
# dependencies only, see tests/<area>/tests.cmake). Guests and hosts are
# roles of a build: every ISA lives in src/isa/<isa>, whichever it plays.
set(xspe_areas lib)
foreach(isa ${XSPE_GUESTS} ${XSPE_HOST} ${XSPE_GPU_ISAS})
    list(APPEND xspe_areas isa/${isa})
endforeach()
# MS-DOS (XSPE_PLATFORM=dos) shows the pictures on a 3dfx Voodoo2 (src/isa/voodoo/display.lisp)
if(XSPE_PLATFORM STREQUAL "dos")
    list(APPEND xspe_areas isa/voodoo)
endif()
list(REMOVE_DUPLICATES xspe_areas)
# the presenter (src/present: the abstract graphics state on Vulkan, for
# every machine) before isel, whose GPU pairs with vk lower a GPU's own
# commands onto it (src/isel/rsxvk*.lisp: the RSX's)
# the machine's HLE areas only in a build with the hle switch on
set(xspe_machine_areas ${XSPE_MACHINE_AREAS})
if(NOT XSPE_HLE AND XSPE_MACHINE_HLE_AREAS)
    list(REMOVE_ITEM xspe_machine_areas ${XSPE_MACHINE_HLE_AREAS})
endif()
# its service areas only in a build with the services switch on (the mle and hle modes)
if(NOT XSPE_SERVICES AND XSPE_MACHINE_SERVICE_AREAS)
    list(REMOVE_ITEM xspe_machine_areas ${XSPE_MACHINE_SERVICE_AREAS})
endif()
# the machine's device areas only in a build with the devices switch on (the lle mode): the
# shared devices (dev/<device>) right after the machine's base, its own (sys/<machine>/...) with its areas
set(xspe_device_shared)
if(XSPE_DEVICES)
    foreach(area ${XSPE_MACHINE_DEVICE_AREAS})
        if(area MATCHES "^dev/")
            list(APPEND xspe_device_shared ${area})
        else()
            list(APPEND xspe_machine_areas ${area})
        endif()
    endforeach()
endif()
# XSPE_MACHINE_BASE: areas a machine shares with others of its family, loaded
# before the machine's own (src/sys/orbis for the PS4 and the PS5)
# (on the Voodoo the presenter comes after isel: it plans with src/isel/vd.lisp's combine match,
# and no pair of isel uses it; on the SGX it covers its programs with src/isel/usse.lisp;
# on the PICA200 the presenter's vertex program is covered by src/isel/pica.lisp)
if(XSPE_GPU STREQUAL "voodoo" OR XSPE_GPU STREQUAL "sgx" OR XSPE_GPU STREQUAL "pica")
    set(xspe_present_isel isel present)
else()
    set(xspe_present_isel present isel)
endif()
list(APPEND xspe_areas ${xspe_present_isel} ${XSPE_MACHINE_BASE} ${xspe_device_shared} sys/${XSPE_MACHINE} ${xspe_machine_areas} rec run)
foreach(area ${xspe_areas})
    get_filename_component(name ${area} NAME)
    string(TOUPPER ${name} AREA)
    if(area MATCHES "^isa/")
        list(APPEND XSPE_LISP ${XSPE_${AREA}})
        # an ISA's files for the GPU host role only (XSPE_<ISA>_GPU_HOST: its defhosts, src/isa/pica)
        if(name IN_LIST XSPE_GPU_ISAS)
            list(APPEND XSPE_LISP ${XSPE_${AREA}_GPU_HOST})
        endif()
    elseif(EXISTS ${CMAKE_CURRENT_LIST_DIR}/${area}/files.cmake)
        set(before ${XSPE_LISP})
        include(${CMAKE_CURRENT_LIST_DIR}/${area}/files.cmake)
        set(added ${XSPE_LISP})
        list(REMOVE_ITEM added ${before})
        # an area with an ISA's name (dev/spu, the sound chips' voices, beside isa/spu, the Cell's SPU)
        # takes its folder's name in front, XSPE_DEV_SPU: XSPE_SPU stays the ISA's files
        if(name IN_LIST XSPE_ISAS)
            get_filename_component(parent ${area} DIRECTORY)
            string(TOUPPER ${parent}_${name} AREA)
        endif()
        set(XSPE_${AREA} ${added})
    endif()
endforeach()

# XSPE_PRESENT: the Vulkan presenter's files, whatever the build's GPU host (the tests of
# tests/present load it); XSPE_PRESENT_VD the Voodoo's (src/present/files.cmake)
set(XSPE_PRESENT ${XSPE_PRESENT_VK})

# What the CPU host lacks of what a build needs from it (docs/isa.md, "As
# a host"): a host ISA may be described before it is complete. The build
# then still configures, the description and its tests still run, but the
# parts that need what is missing (the emulator binary) are left out, with
# this list as the reason.
set(XSPE_HOST_MISSING)
# prices for its forms: models of its own (cost/<model>.lisp), or its forms
# priced by core's generic CPU model (cost.lisp, as RV64 does)
file(GLOB xspe_host_costs ${CMAKE_CURRENT_LIST_DIR}/isa/${XSPE_HOST}/cost/*.lisp
    ${CMAKE_CURRENT_LIST_DIR}/isa/${XSPE_HOST}/cost.lisp)
if(NOT xspe_host_costs)
    list(APPEND XSPE_HOST_MISSING
        "a cost model (src/isa/${XSPE_HOST}/cost/<model>.lisp, or cost.lisp pricing its forms by core's generic model, docs/cost.md)")
endif()
# A machine with no recompiler onto the CPU host (no guest of its
# XSPE_MACHINE_REC with glue there: a new machine, before its pairs and
# recompiler exist, the PS1, the PS2) has the interp switch
# (XSPE_MACHINE_INTERP) on by default (cmake/switch.cmake): its binary needs
# no isel pair and no recompiler onto the CPU host.
if(NOT xspe_isel_host_pairs AND NOT XSPE_MACHINE_INTERP)
    string(REPLACE ";" " " xspe_guest_names "${XSPE_GUESTS}")
    list(APPEND XSPE_HOST_MISSING
        "an isel pair for a guest of ${XSPE_MACHINE} (src/isel/<guest>${XSPE_HOST}.lisp, guests: ${xspe_guest_names}, docs/isel.md)")
endif()
if(NOT XSPE_REC AND NOT XSPE_MACHINE_INTERP)
    list(APPEND XSPE_HOST_MISSING
        "a recompiler (its host layer, and src/rec/<guest>${XSPE_HOST}m.lisp and <guest>${XSPE_HOST}.lisp, docs/rec.md)")
endif()
get_property(xspe_host_reported GLOBAL PROPERTY XSPE_HOST_REPORTED)
if(XSPE_HOST_MISSING AND NOT xspe_host_reported)
    set_property(GLOBAL PROPERTY XSPE_HOST_REPORTED TRUE)
    list(JOIN XSPE_HOST_MISSING "\n  - " xspe_missing_text)
    message(WARNING "XSPE_HOST=${XSPE_HOST} is not a complete CPU host yet; it lacks\n  - ${xspe_missing_text}\n"
        "The emulator binary is not built; the descriptions and their tests are. See docs/isa.md.")
endif()

# the machine's entry for the emulator binary (src/CMakeLists.txt): loaded
# after everything else, and only by the binary
set(XSPE_MAIN ${XSPE_MACHINE_MAIN})
