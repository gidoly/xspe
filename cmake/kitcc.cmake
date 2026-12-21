# SPDX-License-Identifier: GPL-3.0-or-later
# XSPE_KIT_CC: the compiler of the kit's C (kit.c), docs/run.md "The kit's compiler". cc is the build's own
# C compiler (CMAKE_C_COMPILER). xcc is tools/xcc --native --exe, the kit's C to an image of the C bitcode, then
# tools/cbcaot, the image to an ELF object of its blocks, which links in kit.c's place with the runtime's
# library (cbcaot_lib) and the resolutes, which the build's C compiler still compiles (cmake/kitcc-aot.cmake).
# The binary keeps its name, so every test of the tree runs on it.
# XSPE_TOOLS_CC: the compiler of the build's own tools, xcc and ctil, docs/run.md "The tools' compiler", with the
# same two values: xcc makes them as XSPE_KIT_CC=xcc makes the kit (cmake/toolscc.cmake), and every step after
# runs those. tools/ctil and tools/xcc read it before this file says what it takes.
#
# xspe_cc_check(OPTION CC BUILD_XCC PROCESSOR PLATFORM WIN32 COMPILER) stops the configure, naming the value
# given and what is accepted, where CC cannot build what OPTION (XSPE_KIT_CC or XSPE_TOOLS_CC) chooses for. Run
# as a script it checks each of the two its -D values give the same way (tests/xcc/kitcc.cmake):
#   cmake -DXSPE_KIT_CC=... | -DXSPE_TOOLS_CC=... [-DXSPE_BUILD_XCC=ON] -DPROCESSOR=x86_64 -DXSPE_PLATFORM=unix
#         [-DWIN32=1] -DCOMPILER=<path> -P cmake/kitcc.cmake
# xspe_kit_cc_aot(OUT PROCESSOR PLATFORM WIN32): OUT true where tools/cbcaot/CMakeLists.txt builds it,
# x86-64, AArch64, or RISC-V 64 with the unix resolute, or x86-64/AArch64 on Windows
function(xspe_kit_cc_aot out processor platform win32)
    if((processor MATCHES "^(x86_64|AMD64|amd64|aarch64|arm64|ARM64|riscv64)$" AND platform STREQUAL "unix" AND NOT win32) OR (processor MATCHES "^(x86_64|AMD64|amd64|aarch64|arm64|ARM64)$" AND (win32 OR platform STREQUAL "win32")))
        set(${out} ON PARENT_SCOPE)
    else()
        set(${out} OFF PARENT_SCOPE)
    endif()
endfunction()

function(xspe_kit_cc_cbcaot_target out processor)
    if(processor MATCHES "^(aarch64|arm64|ARM64)$")
        set(${out} cbcaot_a64 PARENT_SCOPE)
    elseif(processor STREQUAL "riscv64")
        set(${out} cbcaot_rv64 PARENT_SCOPE)
    else()
        set(${out} cbcaot PARENT_SCOPE)
    endif()
endfunction()

# xspe_kit_cc_obj_format(OUT PLATFORM APPLE WIN32): cbcaot --format= value for the target OS
function(xspe_kit_cc_obj_format out platform apple win32)
    if(win32 OR platform STREQUAL "win32")
        set(${out} coff PARENT_SCOPE)
    elseif(apple OR platform STREQUAL "macos" OR platform STREQUAL "darwin")
        set(${out} macho PARENT_SCOPE)
    else()
        set(${out} elf PARENT_SCOPE)
    endif()
endfunction()

function(xspe_cc_check option cc build_xcc processor platform win32 compiler)
    if(NOT cc STREQUAL "cc" AND NOT cc STREQUAL "xcc")
        message(FATAL_ERROR "${option}=${cc} is not one of: cc (the build's C compiler, ${compiler}), "
            "xcc (tools/xcc and tools/cbcaot)")
    endif()
    if(NOT cc STREQUAL "xcc")
        return()
    endif()
    if(NOT build_xcc)
        if(build_xcc STREQUAL "")
            set(given "XSPE_BUILD_XCC is OFF")
        else()
            set(given "given ${build_xcc}")
        endif()
        message(FATAL_ERROR "${option}=xcc needs -DXSPE_BUILD_XCC=ON (${given})")
    endif()
    xspe_kit_cc_aot(aot "${processor}" "${platform}" "${win32}")
    if(NOT aot)
        set(on "")
        if(win32)
            set(on ", on Windows")
        endif()
        message(FATAL_ERROR "${option}=xcc needs tools/cbcaot, which builds on x86-64, AArch64, or RISC-V 64 with the unix resolute or x86-64/AArch64 on Windows; "
            "this build is ${processor}, XSPE_PLATFORM=${platform}${on}")
    endif()
endfunction()

# xspe_kit_cc_hosts_check(KIT_CC COMPILER_ID GPU AUDIO WINDOW INPUT MEDIA):
# K1 (tools/xcc/README.md): refuse host back ends that require the system's dynamic C library (Vulkan loader,
# ROCm/HSA, SDL 3, FFmpeg, PipeWire, PulseAudio, alsa-lib, Xlib/XCB) when building/linking freestanding with
# CMAKE_C_COMPILER_ID=XCC (no system libc / dynamic linker), naming each refused host and its raw/self-contained
# alternatives. Hybrid XSPE_KIT_CC=xcc builds compile kit.c with xcc+cbcaot into kit.aot.o and link against the
# host toolchain's system libraries (as kit_xcc does), so they may use any host back end.
function(xspe_kit_cc_hosts_check kit_cc compiler_id gpu audio window input media)
    if(NOT compiler_id STREQUAL "XCC")
        return()
    endif()
    set(why)
    if(gpu MATCHES "^(vk|vk-rocm|rocm)$")
        list(APPEND why "XSPE_GPU=${gpu} needs the system Vulkan/ROCm loader (use -DXSPE_GPU=sw, amdgpu, or i915)")
    endif()
    if(audio MATCHES "^(sdl3|alsa|pulse|pipewire)$")
        list(APPEND why "XSPE_AUDIO_HOST=${audio} needs a system audio library (use -DXSPE_AUDIO_HOST=tinyalsa, oss, or none)")
    endif()
    if(window MATCHES "^(sdl3|x11_xcb|x11_xlib)$")
        list(APPEND why "XSPE_WINDOW_HOST=${window} needs a system window library (use -DXSPE_WINDOW_HOST=x11_raw, x11_raw_iouring, wayland_raw, wayland_raw_iouring, wayland_lease, or none)")
    endif()
    if(input MATCHES "^(sdl3|x11_xinput|x11_core)$")
        list(APPEND why "XSPE_INPUT_HOST=${input} needs a system input library (use -DXSPE_INPUT_HOST=evdev, x11_raw, or none)")
    endif()
    if(media STREQUAL "ffmpeg")
        list(APPEND why "XSPE_MEDIA_HOST=ffmpeg needs FFmpeg/system C libraries (use -DXSPE_MEDIA_HOST=lisp, i915, or none)")
    endif()
    if(why)
        if(compiler_id STREQUAL "XCC")
            set(who "CMAKE_C_COMPILER_ID=XCC")
        else()
            set(who "XSPE_KIT_CC=xcc")
        endif()
        list(JOIN why "; " msg)
        message(FATAL_ERROR "${who} cannot link host back ends that require the system C library (K1): ${msg}")
    endif()
endfunction()

if(CMAKE_SCRIPT_MODE_FILE STREQUAL CMAKE_CURRENT_LIST_FILE)
    if(XSPE_PLATFORM STREQUAL "unix")
        set(_script_win32 0)
    else()
        set(_script_win32 "${WIN32}")
    endif()
    if(DEFINED CHECK_OBJ_FORMAT)
        xspe_kit_cc_obj_format(fmt "${XSPE_PLATFORM}" "${APPLE}" "${_script_win32}")
        if(NOT fmt STREQUAL "${CHECK_OBJ_FORMAT}")
            message(FATAL_ERROR "xspe_kit_cc_obj_format gave ${fmt}, expected ${CHECK_OBJ_FORMAT} "
                "(XSPE_PLATFORM=${XSPE_PLATFORM}, APPLE=${APPLE}, WIN32=${_script_win32})")
        endif()
        message(STATUS "obj_format=${fmt}: ok")
    endif()
    if(DEFINED CHECK_HOSTS)
        xspe_kit_cc_hosts_check("${XSPE_KIT_CC}" "${COMPILER_ID}" "${XSPE_GPU}" "${XSPE_AUDIO_HOST}"
            "${XSPE_WINDOW_HOST}" "${XSPE_INPUT_HOST}" "${XSPE_MEDIA_HOST}")
        message(STATUS "hosts check: taken")
        return()
    endif()
    foreach(option XSPE_KIT_CC XSPE_TOOLS_CC)
        if(DEFINED ${option})
            xspe_cc_check(${option} "${${option}}" "${XSPE_BUILD_XCC}" "${PROCESSOR}" "${XSPE_PLATFORM}" "${_script_win32}"
                "${COMPILER}")
            message(STATUS "${option}=${${option}}: taken")
        endif()
    endforeach()
    return()
endif()

set(XSPE_KIT_CC cc CACHE STRING "the compiler of the kit's C: cc (the build's C compiler) or xcc (tools/xcc and tools/cbcaot)")
set_property(CACHE XSPE_KIT_CC PROPERTY STRINGS cc xcc)
xspe_cc_check(XSPE_KIT_CC "${XSPE_KIT_CC}" "${XSPE_BUILD_XCC}" "${CMAKE_SYSTEM_PROCESSOR}" "${XSPE_PLATFORM}"
    "${WIN32}" "${CMAKE_C_COMPILER}")
xspe_kit_cc_hosts_check("${XSPE_KIT_CC}" "${CMAKE_C_COMPILER_ID}" "${XSPE_GPU}" "${XSPE_AUDIO_HOST_IS}"
    "${XSPE_WINDOW_HOST_IS}" "${XSPE_INPUT_HOST_IS}" "${XSPE_MEDIA_HOST_IS}")
set(XSPE_TOOLS_CC cc CACHE STRING
    "the compiler of xcc and ctil: cc (the build's C compiler) or xcc (tools/xcc and tools/cbcaot), slower yet")
set_property(CACHE XSPE_TOOLS_CC PROPERTY STRINGS cc xcc)
xspe_cc_check(XSPE_TOOLS_CC "${XSPE_TOOLS_CC}" "${XSPE_BUILD_XCC}" "${CMAKE_SYSTEM_PROCESSOR}" "${XSPE_PLATFORM}"
    "${WIN32}" "${CMAKE_C_COMPILER}")
if(XSPE_TOOLS_CC STREQUAL "xcc")
    message(STATUS "XSPE_TOOLS_CC=xcc: xcc and ctil are built by xcc, through tools/cbcaot")
endif()
xspe_kit_cc_aot(xspe_kit_cc_aot_here "${CMAKE_SYSTEM_PROCESSOR}" "${XSPE_PLATFORM}" "${WIN32}")
xspe_kit_cc_cbcaot_target(xspe_cbcaot_host_target "${CMAKE_SYSTEM_PROCESSOR}")
xspe_kit_cc_obj_format(xspe_cbcaot_obj_format "${XSPE_PLATFORM}" "${APPLE}" "${WIN32}")
