# SPDX-License-Identifier: GPL-3.0-or-later
# androidapi.cmake: what an Android build is, from its API level, its ABI and rooted or not (docs/android.md, "Level
# bands"). Functions of their arguments alone: cmake/android.cmake calls them at configure, and tests/android runs them
# in script mode.
#
# The bands, by the newest NDK whose oldest API level is at or below the band's [NDK-R15] [NDK-R18] [NDK-R24] [NDK-R26]
# (each NDK's changelog says the level it drops), and how the binary is linked:
#   API  1 to  8   r10e (platforms android-3 and later)   rooted only: a static, non-PIE executable
#   API  9 to 15   r14b (android-9 and later)             rooted only: the same
#   API 16 to 20   r23c (16 and later)                    rooted only: the same
#   API 21 and up  r30  (21 and later)                    rooted: a PIE executable run as root by adb shell; an app
#                                                         (XSPE_ANDROID_ROOTED=OFF): a shared library in an APK
# API 1 and 2 had no NDK (the first was for Android 1.5, API 3 [NDK-R1]): a static executable linked with r10e's
# android-3 libc is code and syscalls alone, no dynamic linker and no library of the device. Static, because a
# dynamic executable must be PIE from Android 5.0 (API 21) and the dynamic linker takes a PIE only from 4.1 (API 16)
# [BIONIC-PIE]; no executable links one way for both, and a static one goes through neither linker.
include_guard(GLOBAL)

# xspe_android_ndk_for(<api> <rev var>): the NDK revision of <api>'s band
function(xspe_android_ndk_for api var)
    if(api LESS 9)
        set(r r10e)
    elseif(api LESS 16)
        set(r r14b)
    elseif(api LESS 21)
        set(r r23c)
    else()
        set(r r30)
    endif()
    set(${var} ${r} PARENT_SCOPE)
endfunction()

# xspe_android_check(<api> <abi> <rooted> <err var>): <err var> empty when the build can be, else why not
function(xspe_android_check api abi rooted var)
    set(err "")
    if(NOT api MATCHES "^[0-9]+$" OR api LESS 1 OR api GREATER 37)
        string(CONCAT err "XSPE_ANDROID_API=${api}: an API level from 1 (Android 1.0) to 37")
    elseif(NOT rooted AND api LESS 21)
        string(CONCAT err "XSPE_ANDROID_ROOTED=OFF with XSPE_ANDROID_API=${api}: below Android 5.0 (API 21) xspe builds only for a "
            "rooted device, a static executable that adb shell runs as root (docs/android.md, \"Level bands\"): "
            "-DXSPE_ANDROID_ROOTED=ON, or an API of 21 or later")
    elseif(abi MATCHES "^(arm64-v8a|x86_64)$" AND api LESS 21)
        string(CONCAT err "XSPE_ANDROID_ABI=${abi} needs XSPE_ANDROID_API 21 or later (64-bit Android began with 5.0), not ${api}")
    elseif(abi STREQUAL "x86" AND api LESS 9)
        string(CONCAT err "XSPE_ANDROID_ABI=x86 needs XSPE_ANDROID_API 9 or later (the NDK's first x86 platform is android-9), "
            "not ${api}")
    elseif(abi STREQUAL "armeabi" AND api GREATER 15)
        string(CONCAT err "XSPE_ANDROID_ABI=armeabi (ARMv5TE) needs XSPE_ANDROID_API 15 or earlier: the NDKs of the later bands "
            "have no ARMv5 (removed in r17 [NDK-CHANGES]), not ${api}")
    elseif(NOT abi MATCHES "^(arm64-v8a|armeabi-v7a|armeabi|x86|x86_64)$")
        string(CONCAT err "XSPE_ANDROID_ABI=${abi}: arm64-v8a, armeabi-v7a, armeabi, x86 or x86_64")
    endif()
    set(${var} "${err}" PARENT_SCOPE)
endfunction()

# xspe_android_link(<api> <rooted> <var>): static (a static, non-PIE executable), pie (a PIE executable) or shared
# (a library of an app)
function(xspe_android_link api rooted var)
    if(api LESS 21)
        set(l static)
    elseif(rooted)
        set(l pie)
    else()
        set(l shared)
    endif()
    set(${var} ${l} PARENT_SCOPE)
endfunction()

# xspe_android_host(<abi> <var>): the CPU host ISA (XSPE_HOST) of <abi>, or empty: xspe has no host ISA for 32-bit ARM
# (src/isa/arm/a32 is a guest)
function(xspe_android_host abi var)
    set(h "")
    if(abi STREQUAL "arm64-v8a")
        set(h a64)
    elseif(abi STREQUAL "x86_64")
        set(h x86)
    elseif(abi STREQUAL "x86")
        set(h i386)
    endif()
    set(${var} "${h}" PARENT_SCOPE)
endfunction()

# xspe_android_ndk_range(<ndk> <min var> <max var> <rev var>): the API levels an NDK has (its meta/platforms.json from
# r16, else its platforms/android-N folders) and its revision (source.properties' Pkg.Revision, or RELEASE.TXT for r10)
function(xspe_android_ndk_range ndk minv maxv revv)
    set(lo "")
    set(hi "")
    set(rev "")
    if(EXISTS ${ndk}/meta/platforms.json)
        file(READ ${ndk}/meta/platforms.json j)
        string(JSON lo GET "${j}" min)
        string(JSON hi GET "${j}" max)
    else()
        file(GLOB ps RELATIVE ${ndk}/platforms ${ndk}/platforms/android-*)
        foreach(p ${ps})
            if(p MATCHES "^android-([0-9]+)$")
                set(n ${CMAKE_MATCH_1})
                if(lo STREQUAL "" OR n LESS lo)
                    set(lo ${n})
                endif()
                if(hi STREQUAL "" OR n GREATER hi)
                    set(hi ${n})
                endif()
            endif()
        endforeach()
    endif()
    if(EXISTS ${ndk}/source.properties)
        file(STRINGS ${ndk}/source.properties r REGEX "^Pkg.Revision")
        string(REGEX REPLACE "^Pkg.Revision *= *" "" rev "${r}")
    elseif(EXISTS ${ndk}/RELEASE.TXT)
        file(STRINGS ${ndk}/RELEASE.TXT r LIMIT_COUNT 1)
        string(REGEX REPLACE " .*" "" rev "${r}")
    endif()
    set(${minv} "${lo}" PARENT_SCOPE)
    set(${maxv} "${hi}" PARENT_SCOPE)
    set(${revv} "${rev}" PARENT_SCOPE)
endfunction()

# xspe_android_platform(<ndk> <api> <var>): for an NDK of platforms/ folders (before r16), the newest android-N at or
# below <api> (r10e has no android-1, 2, 6, 7, 10 or 11; API 1 and 2 take android-3); empty for a unified NDK
function(xspe_android_platform ndk api var)
    set(best "")
    if(NOT EXISTS ${ndk}/meta/platforms.json)
        file(GLOB ps RELATIVE ${ndk}/platforms ${ndk}/platforms/android-*)
        foreach(p ${ps})
            if(p MATCHES "^android-([0-9]+)$" AND NOT CMAKE_MATCH_1 GREATER api)
                if(best STREQUAL "" OR CMAKE_MATCH_1 GREATER best)
                    set(best ${CMAKE_MATCH_1})
                endif()
            endif()
        endforeach()
        if(best STREQUAL "" AND api LESS 3 AND EXISTS ${ndk}/platforms/android-3)
            set(best 3)
        endif()
    endif()
    set(${var} "${best}" PARENT_SCOPE)
endfunction()

# xspe_android_cc(<ndk> <api> <abi> <cc var> <flags var> <err var>): the NDK's clang and the flags that make it compile
# and link for <abi> at <api>: --target with the level for a unified NDK (r16 and later: r23c, r30); for an older one
# the gcc toolchain and the platform's sysroot (r10e: clang 3.6, r14b: clang 3.8)
function(xspe_android_cc ndk api abi ccv flagsv errv)
    set(err "")
    set(cc "")
    set(flags "")
    if(abi STREQUAL "arm64-v8a")
        set(triple aarch64-linux-android)
        set(old_triple aarch64-none-linux-android)
        set(gcc aarch64-linux-android-4.9)
        set(arch arm64)
    elseif(abi STREQUAL "armeabi-v7a")
        set(triple armv7a-linux-androideabi)
        set(old_triple armv7-none-linux-androideabi)
        set(gcc arm-linux-androideabi-4.9)
        set(arch arm)
        set(flags -march=armv7-a -mfloat-abi=softfp -mfpu=vfpv3-d16 -mthumb)
    elseif(abi STREQUAL "armeabi")
        set(triple armv5te-linux-androideabi)
        set(old_triple armv5te-none-linux-androideabi)
        set(gcc arm-linux-androideabi-4.9)
        set(arch arm)
        set(flags -march=armv5te -mtune=xscale -msoft-float -mthumb)
    elseif(abi STREQUAL "x86")
        set(triple i686-linux-android)
        set(old_triple i686-none-linux-android)
        set(gcc x86-4.9)
        set(arch x86)
    else()
        set(triple x86_64-linux-android)
        set(old_triple x86_64-none-linux-android)
        set(gcc x86_64-4.9)
        set(arch x86_64)
    endif()
    if(EXISTS ${ndk}/meta/platforms.json)
        set(cc ${ndk}/toolchains/llvm/prebuilt/linux-x86_64/bin/clang)
        list(PREPEND flags --target=${triple}${api})
    else()
        foreach(c ${ndk}/toolchains/llvm/prebuilt/linux-x86_64/bin/clang ${ndk}/toolchains/llvm-3.6/prebuilt/linux-x86_64/bin/clang)
            if(cc STREQUAL "" AND EXISTS ${c})
                set(cc ${c})
            endif()
        endforeach()
        xspe_android_platform(${ndk} ${api} plat)
        if(plat STREQUAL "" OR NOT EXISTS ${ndk}/platforms/android-${plat}/arch-${arch})
            string(CONCAT err "the NDK at ${ndk} has no platform for ${abi} at or below API ${api}")
        endif()
        list(PREPEND flags -target ${old_triple} -gcc-toolchain ${ndk}/toolchains/${gcc}/prebuilt/linux-x86_64
            --sysroot=${ndk}/platforms/android-${plat}/arch-${arch})
    endif()
    # the level the back ends test (their #if CTIL_ANDROID_API >= N): the build's, also where the NDK's own
    # __ANDROID_API__ is the platform's below it (API 1 and 2 on android-3)
    list(APPEND flags -DCTIL_ANDROID_API=${api})
    if(cc STREQUAL "" OR NOT EXISTS ${cc})
        string(CONCAT err "the NDK at ${ndk} has no clang (toolchains/llvm/prebuilt/linux-x86_64/bin/clang)")
    endif()
    set(${ccv} "${cc}" PARENT_SCOPE)
    set(${flagsv} "${flags}" PARENT_SCOPE)
    set(${errv} "${err}" PARENT_SCOPE)
endfunction()

# xspe_android_vulkan(<ndk> <api> <abi> <include var> <library var> <err var>): the folder of the NDK's vulkan/vulkan.h
# and its libvulkan.so for API and ABI (the NDK has libvulkan from API 24, docs/android.md "Back ends by level"),
# never the building system's: a kit for Android compiles and links against the NDK's sysroot. ERR says why there is
# none (an API below 24, an NDK without them). A function of its arguments alone (tests/android/vulkan.cmake).
function(xspe_android_vulkan ndk api abi incv libv errv)
    set(inc "")
    set(lib "")
    set(err "")
    if(abi STREQUAL "arm64-v8a")
        set(t aarch64-linux-android)
    elseif(abi STREQUAL "armeabi-v7a" OR abi STREQUAL "armeabi")
        set(t arm-linux-androideabi)
    elseif(abi STREQUAL "x86")
        set(t i686-linux-android)
    else()
        set(t x86_64-linux-android)
    endif()
    set(sr ${ndk}/toolchains/llvm/prebuilt/linux-x86_64/sysroot)
    if(api LESS 24)
        set(err "API ${api}: the NDK's libvulkan is from API 24")
    elseif(NOT EXISTS ${sr}/usr/include/vulkan/vulkan.h OR NOT EXISTS ${sr}/usr/lib/${t}/${api}/libvulkan.so)
        set(err "the NDK at ${ndk} has no vulkan/vulkan.h and ${t}/${api}/libvulkan.so in its sysroot")
    else()
        set(inc ${sr}/usr/include)
        set(lib ${sr}/usr/lib/${t}/${api}/libvulkan.so)
    endif()
    set(${incv} "${inc}" PARENT_SCOPE)
    set(${libv} "${lib}" PARENT_SCOPE)
    set(${errv} "${err}" PARENT_SCOPE)
endfunction()

# xspe_android_vulkan_refuse(<gpu> <needs vk> <with vk> <api> <include> <library> <why> <err var>): a kit for Android
# whose GPU host GPU draws through Vulkan (NEEDS_VK: "vk" among its ISAs, src/files.cmake's XSPE_GPU_HAS_VK; WITH_VK:
# XSPE_WITH_VULKAN) has the NDK's Vulkan or no configure: never the building system's, never a kit without its
# presenter. ERR is the refusal, naming the API and the library (WHY: xspe_android_vulkan's), else empty. A function
# of its arguments alone (tests/android/vulkan.cmake).
function(xspe_android_vulkan_refuse gpu needs_vk with_vk api inc lib why errv)
    set(err "")
    if(needs_vk AND with_vk AND (NOT inc OR NOT lib))
        if(why STREQUAL "")
            set(why "XSPE_VULKAN_INCLUDE=${inc}, XSPE_VULKAN_LIB=${lib}")
        endif()
        string(CONCAT err "XSPE_GPU=${gpu} draws through Vulkan, and a kit for Android API ${api} has no "
            "libvulkan.so (${why}): -DXSPE_ANDROID_API=24 or more, or a GPU host without Vulkan (-DXSPE_GPU=adreno or sw)")
    endif()
    set(${errv} "${err}" PARENT_SCOPE)
endfunction()

# xspe_android_cpu_flags(<abi> <cpu> <in flags> <out flags var> <err var>): apply XSPE_ANDROID_CPU to an ABI's
# compiler flags. ARM ABIs take -mcpu=<cpu> (replacing any baseline -march=armv* / -mtune=xscale so the chosen core
# drives both architecture and tuning); x86 and x86_64 take -march=<cpu> (clang refuses -mcpu= on x86 targets).
function(xspe_android_cpu_flags abi cpu in_flags outv errv)
    set(flags "${in_flags}")
    set(err "")
    if(NOT cpu STREQUAL "")
        if(NOT cpu MATCHES "^[A-Za-z0-9][A-Za-z0-9_.+-]*$")
            string(CONCAT err "XSPE_ANDROID_CPU=${cpu}: name a CPU (for example cortex-a76 or skylake), "
                "with no leading '-' or whitespace")
        elseif(abi MATCHES "^(arm64-v8a|armeabi-v7a|armeabi)$")
            list(REMOVE_ITEM flags -march=armv7-a -march=armv5te -mtune=xscale)
            list(APPEND flags -mcpu=${cpu})
        elseif(abi MATCHES "^(x86_64|x86)$")
            list(APPEND flags -march=${cpu})
        else()
            string(CONCAT err "XSPE_ANDROID_ABI=${abi}: arm64-v8a, armeabi-v7a, armeabi, x86 or x86_64")
        endif()
    endif()
    set(${outv} "${flags}" PARENT_SCOPE)
    set(${errv} "${err}" PARENT_SCOPE)
endfunction()
