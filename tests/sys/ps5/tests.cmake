# SPDX-License-Identifier: GPL-3.0-or-later
# The PS5 machine (src/sys/ps5), in a build of it (XSPE_MACHINE=ps5): the
# binary loads an executable that mkps5.c writes (an ELF and SELFs with the
# PS4's and the PS5's magic, in the PS4's dynamic format and the PS5's)
# through the shared Orbis loader and runs it to its call of sceAgcInit,
# whose result is its exit code (ps5_load, load.cmake). No console's or
# game's file.
if(XSPE_MACHINE STREQUAL "ps5" AND TARGET ${XSPE_PREFIX})
    add_test(NAME ps5_load
        COMMAND ${CMAKE_COMMAND} -DCC=${CMAKE_C_COMPILER} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}>
            -DSRC=${CMAKE_CURRENT_LIST_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/ps5_load
            -P ${CMAKE_CURRENT_LIST_DIR}/load.cmake)
    set_tests_properties(ps5_load PROPERTIES TIMEOUT 120)
endif()

# the kernel's virtual ranges (sceKernelReserveVirtualRange, sceKernelVirtualQuery) lowered with the unix
# resolute, in a build of the PS5 with its HLE (vrange.lisp)
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    xspe_lower_run(ps5_vrange vrange NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/vrange.lisp)
endif()
# the system state (sceKernelGetOperationMode ...), the waits on an address and the CPU's CPUID (kstate.lisp)
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    xspe_lower_run(ps5_kstate kstate NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/kstate.lisp)
endif()
# libSceJson2: parse, serialize, the round trip, values by key and index, building, refusals (json.lisp)
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    xspe_lower_run(ps5_json json NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/json.lisp)
    # save data memory in files below the fs root, set up again as at the next run (sdmemory.lisp)
    xspe_lower_run(ps5_sdmemory sdmemory NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/sdmemory.lisp
        ARGS --fs-root ${CMAKE_CURRENT_BINARY_DIR}/sdmemory)
    # save data directories: Mount3, parameters, mount information, events, search, deletion (savedata.lisp)
    xspe_lower_run(ps5_savedata savedata NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/savedata.lisp
        ARGS --fs-root ${CMAKE_CURRENT_BINARY_DIR}/savedata)
    # the system dialogs, the media library and sharing, answered at once (dialogs.lisp)
    xspe_lower_run(ps5_dialogs dialogs NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/dialogs.lisp)
    # the users: the logged-in one, numbers, keyboard, homes, callbacks, no user groups (user.lisp)
    xspe_lower_run(ps5_user user NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/user.lisp)
    # the system service: the running application, launch utilities, PS button, browser, codecs,
    # application messages, USB storage with no device (sysserv.lisp)
    xspe_lower_run(ps5_sysserv sysserv NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/sysserv.lisp)
    # the controller: information, types, handle checks, unreported values, update checks, VR (pad.lisp)
    xspe_lower_run(ps5_pad pad NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/pad.lisp)
    # the rest of save data: counts, sizes, backups, conversion, the first memory interface (sdconv.lisp)
    xspe_lower_run(ps5_sdconv sdconv NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/sdconv.lisp
        ARGS --fs-root ${CMAKE_CURRENT_BINARY_DIR}/sdconv)
    # the application's content: add-on content, flags, download and temporary data (appcont.lisp)
    xspe_lower_run(ps5_appcont appcont NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/appcont.lisp)
    # Orbis HLE parity regression tests (hle_parity.lisp)
    xspe_lower_run(ps5_hle_parity hle_parity NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/hle_parity.lisp)
    # the input method: open checks, the open event to its handler, text, caret, filter, keyboard (ime.lisp)
    xspe_lower_run(ps5_ime ime NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/ime.lisp)
endif()
# a game's file found whatever the case of its name (appfold.lisp), in a folder made here
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    set(ps5_fold ${CMAKE_CURRENT_BINARY_DIR}/appfold)
    file(MAKE_DIRECTORY ${ps5_fold}/Media/Modules)
    file(WRITE ${ps5_fold}/Media/Modules/Il2cppUser.prx "x")
    file(WRITE ${ps5_fold}/Media/data.bin "0123456789abcdef")
    add_test(NAME ps5_appfold
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DCTIL_OPTS=@${xspe_ctil_optdir}/ps5_appfold.rsp -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DOUT=${CMAKE_CURRENT_BINARY_DIR}/lower
            "-DINPUT=${XSPE_LISP};${CMAKE_CURRENT_LIST_DIR}/appfold.lisp" -DNAME=appfold -DARGS=${ps5_fold}
            -DEXPECTED=${XSPE_GOLDEN_DIR}/ps5_appfold.out ${xspe_golden_args} ${xspe_lowcmp_cache} -P ${PROJECT_SOURCE_DIR}/tests/lowcmp.cmake)
    set_tests_properties(ps5_appfold PROPERTIES LABELS golden)
    set_property(GLOBAL PROPERTY xspe_input_ps5_appfold "${XSPE_LISP};${CMAKE_CURRENT_LIST_DIR}/appfold.lisp")
endif()
# the C++ library's operators new and delete on the one heap (cxxnew.lisp)
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    xspe_lower_run(ps5_cxxnew cxxnew NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/cxxnew.lisp)
endif()
# a game's file reads through libSceAmpr's command buffers and the kernel's APR (ampr.lisp), in the
# folder above
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    add_test(NAME ps5_ampr
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DCTIL_OPTS=@${xspe_ctil_optdir}/ps5_ampr.rsp -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DOUT=${CMAKE_CURRENT_BINARY_DIR}/lower
            "-DINPUT=${XSPE_LISP};${CMAKE_CURRENT_LIST_DIR}/ampr.lisp" -DNAME=ampr -DARGS=${ps5_fold}
            -DEXPECTED=${XSPE_GOLDEN_DIR}/ps5_ampr.out ${xspe_golden_args} ${xspe_lowcmp_cache} -P ${PROJECT_SOURCE_DIR}/tests/lowcmp.cmake)
    set_tests_properties(ps5_ampr PROPERTIES LABELS golden)
    set_property(GLOBAL PROPERTY xspe_input_ps5_ampr "${XSPE_LISP};${CMAKE_CURRENT_LIST_DIR}/ampr.lisp")
endif()
# libSceAgc: init, the register defaults, packets, a shader, a frame's command buffer submitted
# and flipped (agc.lisp); the flip reaches the presenter, here the one of a build with no GPU
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    xspe_lower_run(ps5_agc agc NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/agc.lisp
        ${PROJECT_SOURCE_DIR}/src/hostisa/body.lisp ${PROJECT_SOURCE_DIR}/src/hostisa/gpu/none.lisp)
endif()
# the GPU's compute dispatches on the device, in submission order, and a label after them (cs.lisp): the
# RDNA/SPIR-V pair and the PS5's command processor without the rest of the machine (gpustub.lisp)
find_library(XSPE_VULKAN_LIB vulkan)
set(ps5_gpu_inputs "${XSPE_CORE};${XSPE_LIB};${XSPE_RDNA};${XSPE_PM4};${XSPE_SPIRV};${XSPE_VK};${XSPE_PRESENT};${XSPE_ISEL_CORE};${XSPE_ISEL_SPV};${XSPE_ISEL_RDNAGRV};${CMAKE_CURRENT_LIST_DIR}/gpustub.lisp;${PROJECT_SOURCE_DIR}/src/os/orbis/display.lisp;${PROJECT_SOURCE_DIR}/src/sys/ps5/display.lisp;${PROJECT_SOURCE_DIR}/src/sys/ps5/gpu.lisp")
if(XSPE_VULKAN_INCLUDE AND XSPE_VULKAN_LIB AND XSPE_PRESENT)
    add_test(NAME ps5_cs
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/ps5_cs.rsp -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DVKINC=${XSPE_VULKAN_INCLUDE} -DVKLIB=${XSPE_VULKAN_LIB}
            "-DINPUT=${ps5_gpu_inputs};${CMAKE_CURRENT_LIST_DIR}/cs.lisp"
            -DEXPECTED=${CMAKE_CURRENT_LIST_DIR}/cs.out -DOUT=${CMAKE_CURRENT_BINARY_DIR}/ps5_cs -DVALIDATE=ON
            -P ${PROJECT_SOURCE_DIR}/tests/present/gpu.cmake)
    set_tests_properties(ps5_cs PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: ")
    set_property(GLOBAL PROPERTY xspe_input_ps5_cs "${ps5_gpu_inputs};${CMAKE_CURRENT_LIST_DIR}/cs.lisp")
endif()
# PS5 RDNA GPU + display through shared core:gfx + core:grv on DX12/DXIL and Metal/AIR 2.9 (live macOS Metal HW UNVERIFIED)
if(XSPE_DX12 AND XSPE_DXIL AND XSPE_PRESENT_DX12 AND XSPE_PRESENT_DX12_GRV)
    set(ps5_dx12_inputs ${XSPE_CORE} ${XSPE_LIB} ${XSPE_RDNA} ${XSPE_PM4} ${XSPE_DX12} ${XSPE_DXIL}
        ${XSPE_ISEL_CORE} ${XSPE_ISEL_DXIL} ${XSPE_ISEL_GRV} ${PROJECT_SOURCE_DIR}/src/isel/grvdxil.lisp
        ${CMAKE_CURRENT_BINARY_DIR}/grvdxilpl_exact.lisp ${XSPE_ISEL_RDNAGRV} ${XSPE_PRESENT_DX12}
        ${XSPE_PRESENT_DX12_GRV} ${CMAKE_CURRENT_LIST_DIR}/gpustub.lisp
        ${PROJECT_SOURCE_DIR}/src/os/orbis/display.lisp ${PROJECT_SOURCE_DIR}/src/sys/ps5/display.lisp
        ${PROJECT_SOURCE_DIR}/src/sys/ps5/gpu.lisp ${CMAKE_CURRENT_LIST_DIR}/dx12.lisp)
    list(REMOVE_DUPLICATES ps5_dx12_inputs)
    xspe_eval_test(ps5_dx12 ${ps5_dx12_inputs})
    set_tests_properties(ps5_dx12 PROPERTIES LABELS "golden;build:grvdxil_plans")
endif()
if(XSPE_AIR AND XSPE_MTL AND XSPE_PRESENT_MTL AND XSPE_PRESENT_MTL_GRV)
    xspe_mtl_pinned(ps5_mtl_pinned spec)
    set(ps5_mtl_inputs ${XSPE_CORE} ${XSPE_LIB} ${XSPE_RDNA} ${XSPE_PM4} ${XSPE_AIR} ${ps5_mtl_pinned}
        ${XSPE_ISEL_CORE} ${XSPE_PRESENT_MTL} ${XSPE_PRESENT_MTL_GRV} ${XSPE_ISEL_RDNAGRV}
        ${CMAKE_CURRENT_LIST_DIR}/gpustub.lisp ${PROJECT_SOURCE_DIR}/src/os/orbis/display.lisp
        ${PROJECT_SOURCE_DIR}/src/sys/ps5/display.lisp ${PROJECT_SOURCE_DIR}/src/sys/ps5/gpu.lisp
        ${CMAKE_CURRENT_LIST_DIR}/mtl.lisp)
    list(REMOVE_DUPLICATES ps5_mtl_inputs)
    xspe_eval_test(ps5_mtl ${ps5_mtl_inputs})
endif()
# libSceAudioOut2's queue level and pacing, libSceAjm's batch jobs and their results, libSceAudioIn's
# silent device (audio.lisp)
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    xspe_lower_run(ps5_audio audio NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/audio.lisp)
endif()

# libSceRtc's RFC 3339 text, formatted and parsed (rtc.lisp)
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    xspe_lower_run(ps5_rtc rtc NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/rtc.lisp)
endif()
# the rest of libSceRtc: date-times, sums, DOS/Win32/time_t, RFC 2822, precise RFC 3339, ParseDateTime (rtc2.lisp)
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    xspe_lower_run(ps5_rtc2 rtc2 NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/rtc2.lisp)
endif()
# libSceRudp offline: contexts, bindings, options, polls (rudp.lisp)
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    xspe_lower_run(ps5_rudp rudp NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/rudp.lisp)
endif()
# libSceFiber: the register and stack switches of run, switch and return (fiber.lisp)
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    xspe_lower_run(ps5_fiber fiber NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/fiber.lisp)
endif()
# libSceHttp's URI parse and escape, inet_pton and sceNetInetPton (uri.lisp)
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    xspe_lower_run(ps5_uri uri NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/uri.lisp)
endif()
# the PSN libraries of a user signed out: requests, dialogs, intents, entitlements, UDS events (np.lisp)
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    xspe_lower_run(ps5_np np NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/np.lisp)
endif()
# libkernel's PS5 second names: limits, sysconf, sysctl, signal sets, semaphores, timers (kpost.lisp)
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    xspe_lower_run(ps5_kpost kpost NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/kpost.lisp)
endif()
# libSceNet's and libSceNetCtl's offline state: addresses, interfaces, DNS, sync objects (snet.lisp)
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    xspe_lower_run(ps5_snet snet NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/snet.lisp)
endif()
# libSceHttp, libSceHttp2 and libSceSsl offline: options, epolls, cookie jars, URIs, parsers, async, SSL (http.lisp)
if(XSPE_MACHINE STREQUAL "ps5" AND XSPE_MODE STREQUAL "hle")
    xspe_lower_run(ps5_http http NO_ECL ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/http.lisp)
endif()
if(XSPE_MACHINE STREQUAL "ps5" AND (XSPE_MODE STREQUAL "hle" OR XSPE_MODE STREQUAL "mle"))
    set(ps5_mle_net_lisp)
    if(XSPE_NET_HOST_ON)
        include(${PROJECT_SOURCE_DIR}/cmake/hostos.cmake)
        set(ps5_mle_hostos ${CMAKE_CURRENT_BINARY_DIR}/ps5mle_hostos.lisp)
        xspe_write_hostos(${ps5_mle_hostos} "${XSPE_NET_HOST_IS}")
        set(ps5_mle_net_lisp ${PROJECT_SOURCE_DIR}/src/hostisa/body.lisp ${ps5_mle_hostos}
            ${PROJECT_SOURCE_DIR}/src/hostisa/netbody.lisp)
    endif()
    xspe_lower_run(ps5_mle mle NO_ECL ${XSPE_LISP} ${ps5_mle_net_lisp} ${CMAKE_CURRENT_LIST_DIR}/mle.lisp)
endif()
