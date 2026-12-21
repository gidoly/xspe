# SPDX-License-Identifier: GPL-3.0-or-later
# android.cmake: the emulator binary for Android (XSPE_PLATFORM=android; docs/android.md), included by
# cmake/switch.cmake. As cmake/dosplat.cmake does for MS-DOS, the build stays the building system's own: ctil and the
# generator tools are its programs, and only the kit target is compiled and linked by the NDK's clang, through the
# target's C compiler and linker launchers (xspe_android_kit below). The kit is the unix resolute with the Android back
# ends (XSPE_AUDIO_HOST, XSPE_INPUT_HOST, XSPE_WINDOW_HOST rows of android tokens, cmake/hostrow.cmake).
#
# The choices, all at build time (cmake/androidapi.cmake has the rules and the level bands):
#   XSPE_ANDROID_API     the device's API level, 1 to 37 (default 30: Android 11)
#   XSPE_ANDROID_ABI     arm64-v8a (default), x86_64 or x86: the ABIs xspe has a CPU host for (XSPE_HOST a64, x86,
#                        i386); armeabi-v7a and armeabi build the back ends' tests alone
#   XSPE_ANDROID_ROOTED  ON: an executable adb shell runs as root (the only kind below API 21); OFF: an app, a
#                        shared library with ANativeActivity_onCreate in an APK (API 21 and later)
#   XSPE_ANDROID_NDK     the NDK's folder; its band's revision is r10e, r14b, r23c or r30 (any NDK whose levels hold
#                        XSPE_ANDROID_API is taken)
#   XSPE_ANDROID_CPU     the device's CPU: -mcpu on ARM ABIs (cortex-a76, oryon-1, ...), -march on x86/x86_64
#                        (skylake, silvermont, ...); empty: the ABI's baseline. Checked against the NDK's clang at
#                        configure time. A build is made for one device, as a unix build is for the system that builds it
set(XSPE_ANDROID_API 30 CACHE STRING "the Android API level the kit is built for: 1 to 37")
set(XSPE_ANDROID_ABI arm64-v8a CACHE STRING "the Android ABI: arm64-v8a, x86_64 or x86 (armeabi-v7a, armeabi: the back ends' tests only)")
set_property(CACHE XSPE_ANDROID_ABI PROPERTY STRINGS arm64-v8a x86_64 x86 armeabi-v7a armeabi)
if(XSPE_ANDROID_API MATCHES "^[0-9]+$" AND XSPE_ANDROID_API LESS 21)
    set(xspe_android_rooted_default ON)
else()
    set(xspe_android_rooted_default OFF)
endif()
set(XSPE_ANDROID_ROOTED ${xspe_android_rooted_default} CACHE BOOL
    "ON: an executable run as root by adb shell (the window, audio and input on the kernel's devices); OFF: an app (API 21 and later)")
set(XSPE_ANDROID_NDK "" CACHE PATH "the Android NDK's folder (docs/android.md, \"Toolchains\")")
set(XSPE_ANDROID_CPU "" CACHE STRING
    "the device's CPU (-mcpu on ARM ABIs, -march on x86/x86_64; empty: the ABI's baseline)")
# r10e's and r14b's clangs (Linux programs, run by FreeBSD's Linux emulation) link libncurses.so.5; a folder that
# holds it (or a link of that name to libncurses.so.6) for their LD_LIBRARY_PATH
set(XSPE_ANDROID_LD_LIBRARY_PATH "" CACHE PATH "LD_LIBRARY_PATH for an old NDK's clang (r10e, r14b: libncurses.so.5)")

include(${CMAKE_CURRENT_LIST_DIR}/androidapi.cmake)
xspe_android_check("${XSPE_ANDROID_API}" "${XSPE_ANDROID_ABI}" "${XSPE_ANDROID_ROOTED}" xspe_android_err)
if(xspe_android_err)
    message(FATAL_ERROR "${xspe_android_err}")
endif()
xspe_android_host(${XSPE_ANDROID_ABI} xspe_android_host)
if(xspe_android_host STREQUAL "")
    message(FATAL_ERROR "XSPE_ANDROID_ABI=${XSPE_ANDROID_ABI}: xspe has no CPU host ISA for 32-bit ARM (src/isa/arm/a32 "
        "is a guest), so no kit; the back ends of this ABI build in tests/android (XSPE_TEST_ANDROID_NDKS)")
endif()
if(NOT XSPE_HOST STREQUAL xspe_android_host)
    message(FATAL_ERROR "XSPE_ANDROID_ABI=${XSPE_ANDROID_ABI} is XSPE_HOST=${xspe_android_host}, not ${XSPE_HOST}")
endif()
xspe_android_ndk_for(${XSPE_ANDROID_API} xspe_android_band_ndk)
if(XSPE_ANDROID_NDK STREQUAL "" OR NOT IS_DIRECTORY "${XSPE_ANDROID_NDK}")
    message(FATAL_ERROR "XSPE_PLATFORM=android needs XSPE_ANDROID_NDK, an NDK's folder (\"${XSPE_ANDROID_NDK}\" is "
        "none): API ${XSPE_ANDROID_API} is the band of NDK ${xspe_android_band_ndk} (docs/android.md, \"Toolchains\")")
endif()
xspe_android_ndk_range(${XSPE_ANDROID_NDK} xspe_android_lo xspe_android_hi xspe_android_rev)
set(xspe_android_api_ndk ${XSPE_ANDROID_API})
if(xspe_android_api_ndk LESS 3)
    set(xspe_android_api_ndk 3)
endif()
if(xspe_android_lo STREQUAL "" OR xspe_android_api_ndk LESS xspe_android_lo OR XSPE_ANDROID_API GREATER xspe_android_hi)
    message(FATAL_ERROR "XSPE_ANDROID_NDK=${XSPE_ANDROID_NDK} (${xspe_android_rev}) builds for API ${xspe_android_lo} to "
        "${xspe_android_hi}, not ${XSPE_ANDROID_API}: its band's NDK is ${xspe_android_band_ndk}")
endif()
xspe_android_cc(${XSPE_ANDROID_NDK} ${XSPE_ANDROID_API} ${XSPE_ANDROID_ABI} XSPE_ANDROID_CC xspe_android_flags xspe_android_cc_err)
if(xspe_android_cc_err)
    message(FATAL_ERROR "${xspe_android_cc_err}")
endif()
if(XSPE_ANDROID_CPU)
    xspe_android_cpu_flags("${XSPE_ANDROID_ABI}" "${XSPE_ANDROID_CPU}" "${xspe_android_flags}"
        xspe_android_flags xspe_android_cpu_err)
    if(xspe_android_cpu_err)
        message(FATAL_ERROR "${xspe_android_cpu_err}")
    endif()
    set(xspe_android_probe_env "")
    if(XSPE_ANDROID_LD_LIBRARY_PATH)
        set(xspe_android_probe_env ${CMAKE_COMMAND} -E env "LD_LIBRARY_PATH=${XSPE_ANDROID_LD_LIBRARY_PATH}")
    endif()
    set(xspe_android_cpu_obj ${CMAKE_BINARY_DIR}/CMakeFiles/android-cpu-probe.o)
    execute_process(
        COMMAND ${xspe_android_probe_env} ${XSPE_ANDROID_CC} ${xspe_android_flags} -x c -c /dev/null
            -o ${xspe_android_cpu_obj}
        RESULT_VARIABLE xspe_android_cpu_rc
        OUTPUT_VARIABLE xspe_android_cpu_out
        ERROR_VARIABLE xspe_android_cpu_out)
    file(REMOVE ${xspe_android_cpu_obj})
    if(NOT xspe_android_cpu_rc EQUAL 0)
        string(STRIP "${xspe_android_cpu_out}" xspe_android_cpu_out)
        message(FATAL_ERROR "XSPE_ANDROID_CPU=${XSPE_ANDROID_CPU}: the NDK's clang (${XSPE_ANDROID_CC}) refused it "
            "for ${XSPE_ANDROID_ABI} at API ${XSPE_ANDROID_API}:\n${xspe_android_cpu_out}")
    endif()
endif()
xspe_android_link(${XSPE_ANDROID_API} ${XSPE_ANDROID_ROOTED} XSPE_ANDROID_LINK)
# Vulkan from the NDK's sysroot for the API and the ABI, never the building system's (its /usr/include and its
# libvulkan.so, which a kit for Android cannot link): set before cmake/gpuslots.cmake and cmake/kit.cmake look, whose
# find_path and find_library keep an entry that is set. An entry of the building system's is replaced and said
xspe_android_vulkan(${XSPE_ANDROID_NDK} ${XSPE_ANDROID_API} ${XSPE_ANDROID_ABI} xspe_android_vk_INCLUDE
    xspe_android_vk_LIB xspe_android_vk_err)
foreach(v INCLUDE LIB)
    set(want "${xspe_android_vk_${v}}")
    if(want STREQUAL "")
        set(want "XSPE_VULKAN_${v}-NOTFOUND")
    endif()
    if(DEFINED CACHE{XSPE_VULKAN_${v}} AND NOT "$CACHE{XSPE_VULKAN_${v}}" STREQUAL "${want}")
        message(STATUS "XSPE_VULKAN_${v}: ${want} for Android, not $CACHE{XSPE_VULKAN_${v}}")
    endif()
    if(v STREQUAL "INCLUDE")
        set(XSPE_VULKAN_INCLUDE "${want}" CACHE PATH "the folder of vulkan/vulkan.h" FORCE)
    else()
        set(XSPE_VULKAN_LIB "${want}" CACHE FILEPATH "the Vulkan library" FORCE)
    endif()
endforeach()
if(NOT xspe_android_vk_err STREQUAL "")
    message(STATUS "Vulkan for Android: none (${xspe_android_vk_err})")
endif()
get_property(xspe_android_said GLOBAL PROPERTY XSPE_ANDROID_SAID)
if(NOT xspe_android_said)
    set_property(GLOBAL PROPERTY XSPE_ANDROID_SAID TRUE)
    if(XSPE_ANDROID_ROOTED)
        set(xspe_android_kind "rooted")
    else()
        set(xspe_android_kind "an app")
    endif()
    if(XSPE_ANDROID_CPU)
        set(xspe_android_cpu_said ", CPU ${XSPE_ANDROID_CPU}")
    else()
        set(xspe_android_cpu_said "")
    endif()
    message(STATUS "Android: API ${XSPE_ANDROID_API}, ${XSPE_ANDROID_ABI}${xspe_android_cpu_said}, ${xspe_android_kind}, "
        "linked ${XSPE_ANDROID_LINK}; NDK ${xspe_android_rev} (${XSPE_ANDROID_NDK})")
endif()

# The launchers: the build's C compiler (the first argument CMake gives) left out, the NDK's clang with the ABI's flags
# in its place; through ccache when the build has it (cmake/ccache.cmake)
set(XSPE_ANDROID_LAUNCHER ${CMAKE_BINARY_DIR}/android-cc.sh)
string(REPLACE ";" " " xspe_android_flags_sh "${xspe_android_flags}")
set(xspe_android_ccache "")
if(XSPE_ANDROID_LD_LIBRARY_PATH)
    set(xspe_android_ccache "LD_LIBRARY_PATH='${XSPE_ANDROID_LD_LIBRARY_PATH}' ")
endif()
if(xspe_ccache)
    set(xspe_android_ccache "${xspe_android_ccache}CCACHE_BASEDIR=${CMAKE_BINARY_DIR} ${xspe_ccache} ")
endif()
file(WRITE ${XSPE_ANDROID_LAUNCHER}.new "#!/bin/sh
# made by cmake/android.cmake: the NDK's clang in place of the build's C compiler (\$1)
shift
# bionic has the threads and the clocks in libc: -lpthread and -lrt (Threads::Threads, the build host's) dropped
n=\$#
i=0
while [ \$i -lt \$n ]; do
    a=\$1
    shift
    case \"\$a\" in -lpthread|-lrt) ;; *) set -- \"\$@\" \"\$a\" ;; esac
    i=\$((i + 1))
done
exec env ${xspe_android_ccache}'${XSPE_ANDROID_CC}' ${xspe_android_flags_sh} \"\$@\"
")
file(CHMOD ${XSPE_ANDROID_LAUNCHER}.new PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE GROUP_READ GROUP_EXECUTE
    WORLD_READ WORLD_EXECUTE)
file(RENAME ${XSPE_ANDROID_LAUNCHER}.new ${XSPE_ANDROID_LAUNCHER})

# xspe_android_kit(<target>): <target> compiled and linked for the device: the launchers, the building CPU's flags
# (XSPE_NATIVE_CFLAGS, add_compile_options) taken off, the link of XSPE_ANDROID_LINK. The libraries a back end links
# (libandroid, libaaudio, ...) are its own, named where kit.cmake adds its file.
function(xspe_android_kit target)
    set_target_properties(${target} PROPERTIES C_COMPILER_LAUNCHER ${XSPE_ANDROID_LAUNCHER}
        C_LINKER_LAUNCHER ${XSPE_ANDROID_LAUNCHER})
    get_target_property(opts ${target} COMPILE_OPTIONS)
    if(opts)
        list(REMOVE_ITEM opts ${XSPE_NATIVE_CFLAGS})
        set_target_properties(${target} PROPERTIES COMPILE_OPTIONS "${opts}")
    endif()
    if(XSPE_ANDROID_LINK STREQUAL "static")
        # (static is ET_EXEC: never PIE with these NDKs, and r10e's and r14b's clangs know no -no-pie)
        target_link_options(${target} PRIVATE -static)
    elseif(XSPE_ANDROID_LINK STREQUAL "pie")
        target_link_options(${target} PRIVATE -pie)
        target_compile_options(${target} PRIVATE -fPIE)
    else()
        target_compile_options(${target} PRIVATE -fPIC)
        target_link_options(${target} PRIVATE -Wl,--no-undefined -Wl,-z,defs)
    endif()
    target_compile_definitions(${target} PRIVATE CTIL_ANDROID CTIL_ANDROID_API=${XSPE_ANDROID_API})
    if(XSPE_ANDROID_ROOTED)
        target_compile_definitions(${target} PRIVATE CTIL_ANDROID_ROOTED)
    endif()
endfunction()
