# SPDX-License-Identifier: GPL-3.0-or-later
# XSPE_KIT_CC: the compiler of the kit's C (kit.c), docs/run.md "The kit's compiler". xcc is the default, on every system: where it
# cannot write the program yet the configure stops and says so, and takes no other compiler by itself. cc is the build's own
# C compiler (CMAKE_C_COMPILER). xcc is tools/xcc -c --tu-obj through tools/cbcaot, the kit's C to an object as any other
# compiler's, which links in kit.c's place with the resolutes, which the build's C compiler still compiles
# (cmake/kitcc-aot.cmake). The binary keeps its name, so every test of the tree runs on it.
# XSPE_TOOLS_CC: the compiler of the build's own tools, xcc and ctil, docs/run.md "The tools' compiler", with the
# same two values: xcc makes them as XSPE_KIT_CC=xcc makes the kit (cmake/toolscc.cmake), and every step after
# runs those. tools/ctil and tools/xcc read it before this file says what it takes.
#
# xspe_cc_check(OPTION CC BUILD_XCC PROCESSOR PLATFORM WIN32 COMPILER [HOST [APPLE]]) stops the configure, naming the value
# given and what is accepted, where CC cannot build what OPTION (XSPE_KIT_CC or XSPE_TOOLS_CC) chooses for. Run
# as a script it checks each of the two its -D values give the same way (tests/xcc/kitcc.cmake):
#   cmake -DXSPE_KIT_CC=... | -DXSPE_TOOLS_CC=... [-DXSPE_BUILD_XCC=ON] -DPROCESSOR=x86_64 -DXSPE_PLATFORM=unix
#         [-DWIN32=1] [-DFOR_MACOS=1] -DCOMPILER=<path> -P cmake/kitcc.cmake
# xspe_kit_cc_aot(OUT PROCESSOR PLATFORM WIN32): OUT true where tools/cbcaot/CMakeLists.txt builds it,
# x86-64, AArch64, or RISC-V 64 with the unix resolute, or x86-64/AArch64 on Windows
cmake_minimum_required(VERSION 3.28)
set(xspe_kitcc_dir ${CMAKE_CURRENT_LIST_DIR})
function(xspe_kit_cc_aot out processor platform win32)
    if((processor MATCHES "^(x86_64|AMD64|amd64|aarch64|arm64|ARM64|riscv64)$"
            AND platform STREQUAL "unix" AND NOT win32)
            OR (processor MATCHES "^(x86_64|AMD64|amd64|aarch64|arm64|ARM64)$"
                AND win32 AND (platform STREQUAL "unix" OR platform STREQUAL "win32")))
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

# HOST is the kit's CPU host (XSPE_HOST): cbcaot writes for the machine that builds, so a kit for another CPU, as the IA-32
# one on x86-64, is not its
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
        message(FATAL_ERROR "${option}=xcc needs -DXSPE_BUILD_XCC=ON (${given}); -D${option}=cc takes the build's C compiler, ${compiler}")
    endif()
    xspe_kit_cc_aot(aot "${processor}" "${platform}" "${win32}")
    if(NOT aot)
        set(on "")
        if(win32)
            set(on ", on Windows")
        endif()
        message(FATAL_ERROR "${option}=xcc needs tools/cbcaot, which builds on x86-64, AArch64, or RISC-V 64 with the unix resolute or x86-64/AArch64 on Windows; "
            "this build is ${processor}, XSPE_PLATFORM=${platform}${on}. -D${option}=cc takes the build's C compiler, ${compiler}")
    endif()
    if(ARGV8 AND option STREQUAL "XSPE_TOOLS_CC")
        # Mach-O's __PAGEZERO. xcc puts an object's address in one li, which has 31 bits of it, so no image goes higher
        message(FATAL_ERROR "${option}=xcc: macOS gives a program none of its first 4 GiB, and that is where the programs of xcc --exe "
            "have their image (tools/xcc/README.md, \"Not done\"). -D${option}=cc takes the build's C compiler, ${compiler}")
    endif()
    set(host "${ARGV7}")
    include(${xspe_kitcc_dir}/hostdefault.cmake)
    xspe_default_host(writes "${processor}")
    if(host AND NOT host STREQUAL writes)
        message(FATAL_ERROR "${option}=xcc: tools/cbcaot writes for ${writes} on this machine (${processor}), and the kit's CPU host is "
            "XSPE_HOST=${host}. -D${option}=cc takes the build's C compiler, ${compiler}")
    endif()
endfunction()

# xspe_kit_cc_default(OUT COMPILER_ID): the kit's compiler where the user names none. A build by xcc itself has one C
# compiler, which is the kit's too: cc
function(xspe_kit_cc_default out compiler_id)
    if(compiler_id STREQUAL "XCC")
        set(${out} cc PARENT_SCOPE)
    else()
        set(${out} xcc PARENT_SCOPE)
    endif()
endfunction()

# xspe_kit_cc_hosts_check(KIT_CC COMPILER_ID GPU AUDIO WINDOW INPUT MEDIA WIN32 IMPORTS):
# K1 (tools/xcc/README.md): refuse host back ends that require external system libraries not in xcc's
# self-contained libc or bundled Windows SDK (Vulkan/ROCm/CUDA loader, SDL 3, FFmpeg, PipeWire, PulseAudio,
# alsa-lib, Xlib/XCB) when building/linking with CMAKE_C_COMPILER_ID=XCC, naming each refused host and its
# supported alternatives. Hybrid XSPE_KIT_CC=xcc builds compile kit.c with xcc+cbcaot into kit.aot.o and
# link against the host toolchain's system libraries (as kit_twin does), so they may use any host back end.
# IMPORTS (XSPE_XCC_IMPORTS, cmake/vkheaders.cmake): the kit can name a shared library of the system, and takes its
# Vulkan loader beside xcc's own C library (xcc --own-libc).
function(xspe_kit_cc_hosts_check kit_cc compiler_id gpu audio window input media win32 imports)
    if(NOT compiler_id STREQUAL "XCC")
        return()
    endif()
    set(why)
    if(win32)
        if(gpu MATCHES "^(vk|vk-rocm|rocm|vk-cuda|cuda|vk-cuda-rop)$")
            list(APPEND why "XSPE_GPU=${gpu} needs an external GPU SDK/loader not in the bundled Windows SDK (use -DXSPE_GPU=dx12 or sw)")
        endif()
        if(audio MATCHES "^(sdl3|alsa|pulse|pipewire)$")
            list(APPEND why "XSPE_AUDIO_HOST=${audio} needs an external audio library (use -DXSPE_AUDIO_HOST=wasapi, ks_raw, waveout, or none)")
        endif()
        if(window MATCHES "^(cocoa|sdl3|x11_xcb|x11_xlib)$")
            list(APPEND why "XSPE_WINDOW_HOST=${window} needs an external window library (use -DXSPE_WINDOW_HOST=win_raw, win_gdi, or none)")
        endif()
        if(input MATCHES "^(sdl3|x11_xinput|x11_core)$")
            list(APPEND why "XSPE_INPUT_HOST=${input} needs an external input library (use -DXSPE_INPUT_HOST=rawinput_hid_xinput or none)")
        endif()
        if(media STREQUAL "ffmpeg")
            list(APPEND why "XSPE_MEDIA_HOST=ffmpeg needs FFmpeg libraries not in the bundled Windows SDK (use -DXSPE_MEDIA_HOST=lisp or none)")
        endif()
    else()
        if(gpu MATCHES "^(vk|vk-rocm|rocm)$" AND NOT (gpu STREQUAL "vk" AND imports))
            list(APPEND why "XSPE_GPU=${gpu} needs the system Vulkan/ROCm loader (use -DXSPE_GPU=sw, amdgpu, or i915; vk on x86-64 Linux, or with XSPE_XCC_SHARED_KIT=ON)")
        endif()
        if(audio MATCHES "^(sdl3|alsa|pulse|pipewire)$")
            list(APPEND why "XSPE_AUDIO_HOST=${audio} needs a system audio library (use -DXSPE_AUDIO_HOST=pulse_raw, tinyalsa, oss, or none)")
        endif()
        if(window MATCHES "^(cocoa|sdl3|x11_xcb|x11_xlib)$")
            list(APPEND why "XSPE_WINDOW_HOST=${window} needs a system window library (use -DXSPE_WINDOW_HOST=x11_raw, x11_raw_iouring or none)")
        endif()
        if(input MATCHES "^(sdl3|x11_xinput|x11_core)$")
            list(APPEND why "XSPE_INPUT_HOST=${input} needs a system input library (use -DXSPE_INPUT_HOST=evdev, x11_raw, or none)")
        endif()
        if(media STREQUAL "ffmpeg")
            list(APPEND why "XSPE_MEDIA_HOST=ffmpeg needs FFmpeg/system C libraries (use -DXSPE_MEDIA_HOST=lisp, i915, or none)")
        endif()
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

# xspe_kit_twin_link_libs(OUT TWIN_BY LIBS [AOT_LIBS...]): filter LINK_LIBRARIES copied from the
# kit target to its twin. When the twin is compiled by cc, strip cbcaot_lib and any AOT-only libs
# so the cc twin never links the xcc AOT runtime library.
function(xspe_kit_twin_link_libs out twin_by libs)
    set(_libs ${libs})
    if(_libs AND twin_by STREQUAL "cc")
        list(REMOVE_ITEM _libs cbcaot_lib ${ARGN})
    endif()
    set(${out} "${_libs}" PARENT_SCOPE)
endfunction()

if(CMAKE_SCRIPT_MODE_FILE STREQUAL CMAKE_CURRENT_LIST_FILE)
    if(DEFINED FOR_WIN32)
        set(_script_win32 "${FOR_WIN32}")
    elseif(XSPE_PLATFORM STREQUAL "unix")
        set(_script_win32 0)
    else()
        set(_script_win32 "${WIN32}")
    endif()
    # a script on a Mac has APPLE set, over a -DAPPLE=0: the system asked about has a name of its own here
    set(_script_apple "${FOR_MACOS}")
    if(DEFINED CHECK_OBJ_FORMAT)
        xspe_kit_cc_obj_format(fmt "${XSPE_PLATFORM}" "${_script_apple}" "${_script_win32}")
        if(NOT fmt STREQUAL "${CHECK_OBJ_FORMAT}")
            message(FATAL_ERROR "xspe_kit_cc_obj_format gave ${fmt}, expected ${CHECK_OBJ_FORMAT} "
                "(XSPE_PLATFORM=${XSPE_PLATFORM}, FOR_MACOS=${_script_apple}, WIN32=${_script_win32})")
        endif()
        message(STATUS "obj_format=${fmt}: ok")
    endif()
    if(DEFINED CHECK_DEFAULT)
        xspe_kit_cc_default(usual "${COMPILER_ID}")
        if(NOT usual STREQUAL CHECK_DEFAULT)
            message(FATAL_ERROR "the kit's compiler is ${usual} where none is named (COMPILER_ID=${COMPILER_ID}), not ${CHECK_DEFAULT}")
        endif()
        message(STATUS "default=${usual}: ok")
    endif()
    if(DEFINED CHECK_HOSTS)
        xspe_kit_cc_hosts_check("${XSPE_KIT_CC}" "${COMPILER_ID}" "${XSPE_GPU}" "${XSPE_AUDIO_HOST}"
            "${XSPE_WINDOW_HOST}" "${XSPE_INPUT_HOST}" "${XSPE_MEDIA_HOST}" "${_script_win32}" "${XSPE_XCC_IMPORTS}")
        message(STATUS "hosts check: taken")
        return()
    endif()
    foreach(option XSPE_KIT_CC XSPE_TOOLS_CC)
        if(DEFINED ${option})
            xspe_cc_check(${option} "${${option}}" "${XSPE_BUILD_XCC}" "${PROCESSOR}" "${XSPE_PLATFORM}" "${_script_win32}"
                "${COMPILER}" "${KIT_HOST}" "${_script_apple}")
            message(STATUS "${option}=${${option}}: taken")
        endif()
    endforeach()
    return()
endif()
if(CMAKE_SCRIPT_MODE_FILE)
    return()
endif()

xspe_kit_cc_default(xspe_kit_cc_usual "${CMAKE_C_COMPILER_ID}")
set(XSPE_KIT_CC ${xspe_kit_cc_usual} CACHE STRING
    "the compiler of the kit's C: xcc (tools/xcc and tools/cbcaot, the default) or cc (the build's C compiler)")
if(XSPE_KIT_CC STREQUAL xspe_kit_cc_usual)
    message(STATUS "The kit's compiler: ${XSPE_KIT_CC}")
else()
    # a build folder from before xcc was the default has cc in its cache, as one where the user gave it
    message(STATUS "The kit's compiler: ${XSPE_KIT_CC}, as given or as this build folder had it; the default is "
        "${xspe_kit_cc_usual} (-UXSPE_KIT_CC takes it)")
endif()
set_property(CACHE XSPE_KIT_CC PROPERTY STRINGS cc xcc)
option(XSPE_XCC_SHARED_KIT "xcc links the kit as a shared library that a loader runs (--run-kit, the Android app's form)" OFF)
# an ISA that is no CPU host yet has no kit (src/files.cmake), and so no compiler of it to check
if(NOT XSPE_HOST_MISSING)
    xspe_cc_check(XSPE_KIT_CC "${XSPE_KIT_CC}" "${XSPE_BUILD_XCC}" "${CMAKE_SYSTEM_PROCESSOR}" "${XSPE_PLATFORM}"
        "${WIN32}" "${CMAKE_C_COMPILER}" "${XSPE_HOST}" "${APPLE}")
endif()
xspe_kit_cc_hosts_check("${XSPE_KIT_CC}" "${CMAKE_C_COMPILER_ID}" "${XSPE_GPU}" "${XSPE_AUDIO_HOST_IS}"
    "${XSPE_WINDOW_HOST_IS}" "${XSPE_INPUT_HOST_IS}" "${XSPE_MEDIA_HOST_IS}" "${XSPE_ON_WINDOWS}"
    "${XSPE_XCC_IMPORTS}")
set(XSPE_TOOLS_CC cc CACHE STRING
    "the compiler of xcc and ctil: cc (the build's C compiler) or xcc (tools/xcc and tools/cbcaot), slower yet")
set_property(CACHE XSPE_TOOLS_CC PROPERTY STRINGS cc xcc)
xspe_cc_check(XSPE_TOOLS_CC "${XSPE_TOOLS_CC}" "${XSPE_BUILD_XCC}" "${CMAKE_SYSTEM_PROCESSOR}" "${XSPE_PLATFORM}"
    "${WIN32}" "${CMAKE_C_COMPILER}" "" "${APPLE}")
if(XSPE_TOOLS_CC STREQUAL "xcc")
    message(STATUS "XSPE_TOOLS_CC=xcc: xcc and ctil are built by xcc, through tools/cbcaot")
endif()
xspe_kit_cc_aot(xspe_kit_cc_aot_here "${CMAKE_SYSTEM_PROCESSOR}" "${XSPE_PLATFORM}" "${WIN32}")
xspe_default_host(xspe_kit_cc_writes "${CMAKE_SYSTEM_PROCESSOR}")
if(NOT XSPE_HOST STREQUAL xspe_kit_cc_writes)
    set(xspe_kit_cc_aot_here OFF)  # a kit for another CPU: no twin of it by cbcaot either
endif()
# on Windows the kit is still an image of the C bitcode, which cbcaot_lib maps: an object of xcc's has no thread-local
# objects in COFF yet
set(xspe_kit_cc_image OFF)
if(WIN32 OR XSPE_PLATFORM STREQUAL "win32")
    set(xspe_kit_cc_image ON)
endif()
xspe_kit_cc_cbcaot_target(xspe_cbcaot_host_target "${CMAKE_SYSTEM_PROCESSOR}")
xspe_kit_cc_obj_format(xspe_cbcaot_obj_format "${XSPE_PLATFORM}" "${APPLE}" "${WIN32}")
