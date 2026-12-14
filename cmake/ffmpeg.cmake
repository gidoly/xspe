# SPDX-License-Identifier: GPL-3.0-or-later
# FFmpeg's libavcodec, libswscale and libavutil as static libraries (targets FFmpeg::avcodec, FFmpeg::swscale and
# FFmpeg::avutil) for the media state's ffmpeg back end (XSPE_MEDIA_HOST=ffmpeg; tools/ctil/resolute/media/medffm.c), built from the release
# cpmfile.json pins with FFmpeg's own configure and make, after ScarletNX's cmake/ffmpeg.cmake. The decoders the
# consoles' libraries use are in: MP3 (fixed-point: 16-bit samples), ATRAC3, ATRAC3plus, ATRAC9 and AAC for audio;
# JPEG (mjpeg), H.264, VP8 and VP9 (with .patch/ffmpeg/0001-vp9-nvdec.patch for NVDEC frame visibility and probability
# tables) for pictures and video, with libswscale for the pixel formats they are asked in. A decoder joins when a
# console's HLE uses one; a format a few hundred lines of Lisp decode (PNG, over src/lib/inflate.lisp) stays in Lisp.
# No programs, formats, filters, devices, network or autodetected system libraries, so it needs nothing but libc and
# builds the same everywhere; all of it is LGPL. It needs a POSIX shell and make (gmake on the BSDs), and NASM for the x86-64 assembly. A build is for the machine it is
# made on: a cross build is refused. Built once for every tree that builds it the same way when XSPE_DEPS_CACHE names
# a folder (cmake/deps_cache.cmake).
include("${CMAKE_CURRENT_LIST_DIR}/deps_cache.cmake")
if(CMAKE_CROSSCOMPILING)
    message(FATAL_ERROR "XSPE_MEDIA_HOST=ffmpeg on a cross build: FFmpeg is only built for the machine the build runs on. "
                        "Configure with -DXSPE_MEDIA_HOST=none (the consoles' audio codecs then decode nothing).")
endif()
set(xspe_ffmpeg_src "${FFmpeg_SOURCE_DIR}")
set(xspe_ffmpeg_prefix "${PROJECT_BINARY_DIR}/ffmpeg")
# FFmpeg's configure stops on a source path with a space in it, which would only show at build time
if(xspe_ffmpeg_src MATCHES "[ \t]")
    message(FATAL_ERROR "FFmpeg can't be built from a path with spaces in it (${xspe_ffmpeg_src}). Use a package "
                        "cache (CPM_SOURCE_CACHE) whose path has none, or -DXSPE_MEDIA_HOST=none.")
endif()
set(xspe_ffmpeg_patch_key "")
if(EXISTS "${xspe_ffmpeg_src}/.cpm_patch_key")
    file(READ "${xspe_ffmpeg_src}/.cpm_patch_key" xspe_ffmpeg_patch_key)
    string(STRIP "${xspe_ffmpeg_patch_key}" xspe_ffmpeg_patch_key)
endif()
find_program(XSPE_FFMPEG_SH NAMES sh bash)
find_program(XSPE_FFMPEG_MAKE NAMES gmake make)
set(xspe_ffmpeg_make "${XSPE_FFMPEG_MAKE}")
if(WIN32 AND XSPE_FFMPEG_SH)
    get_filename_component(xspe_ffmpeg_sh_dir "${XSPE_FFMPEG_SH}" DIRECTORY)
    find_program(xspe_ffmpeg_sh_make NAMES make gmake HINTS "${xspe_ffmpeg_sh_dir}" NO_DEFAULT_PATH)
    if(xspe_ffmpeg_sh_make)
        set(xspe_ffmpeg_make "${xspe_ffmpeg_sh_make}")
    endif()
endif()
if(NOT XSPE_FFMPEG_SH OR NOT xspe_ffmpeg_make)
    message(FATAL_ERROR "Building FFmpeg needs a POSIX shell (sh) and GNU make (gmake on the BSDs) on the PATH, or "
                        "-DXSPE_MEDIA_HOST=none.")
endif()
# the build's compiler launcher (ccache) wraps make's compiles only: configure's checks are one-off compiles
list(JOIN CMAKE_C_COMPILER_LAUNCHER " " xspe_ffmpeg_launcher)
set(xspe_ffmpeg_make_cc "")
if(xspe_ffmpeg_launcher)
    set(xspe_ffmpeg_make_cc "CC=${xspe_ffmpeg_launcher} ${CMAKE_C_COMPILER}")
endif()
set(xspe_ffmpeg_args
    --enable-static
    --disable-shared
    --enable-pic
    --disable-autodetect
    --disable-everything
    --disable-programs
    --disable-doc
    --disable-network
    --disable-avdevice
    --disable-avfilter
    --disable-avformat
    --disable-swresample
    --disable-iconv
    --enable-decoder=mp3,atrac3,atrac3p,mjpeg,atrac9,aac,h264,vp8,vp9
    --cc=${CMAKE_C_COMPILER}
    --ar=${CMAKE_AR}
    --ranlib=${CMAKE_RANLIB}
    --nm=${CMAKE_NM}
    # FFmpeg's own warnings stay out of the build output
    --extra-cflags=-w)
if(WIN32)
    if(CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64|amd64)$")
        set(xspe_ffmpeg_arch x86_64)
    elseif(CMAKE_SYSTEM_PROCESSOR MATCHES "^(aarch64|arm64|ARM64)$")
        set(xspe_ffmpeg_arch aarch64)
    else()
        string(TOLOWER "${CMAKE_SYSTEM_PROCESSOR}" xspe_ffmpeg_arch)
    endif()
    list(APPEND xspe_ffmpeg_args --target-os=mingw32 --arch=${xspe_ffmpeg_arch})
endif()
set(xspe_ffmpeg_nasm "")
if(CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64|amd64)$")
    option(XSPE_FFMPEG_ASM "Build FFmpeg's x86-64 assembly (needs NASM)" ON)
    if(XSPE_FFMPEG_ASM)
        find_program(XSPE_NASM nasm)
        if(NOT XSPE_NASM)
            if(XSPE_MEDIA_HOST STREQUAL "auto")
                message(STATUS "FFmpeg: nasm not found under XSPE_MEDIA_HOST=auto; building without x86-64 assembly")
                list(APPEND xspe_ffmpeg_args --disable-x86asm)
            else()
                message(FATAL_ERROR "NASM was not found: FFmpeg needs it for its x86-64 assembly. Install nasm, or "
                                    "configure with -DXSPE_FFMPEG_ASM=OFF to build FFmpeg without it.")
            endif()
        else()
            list(APPEND xspe_ffmpeg_args --x86asmexe=${XSPE_NASM})
            execute_process(COMMAND "${XSPE_NASM}" -v OUTPUT_VARIABLE xspe_ffmpeg_nasm OUTPUT_STRIP_TRAILING_WHITESPACE)
        endif()
    else()
        list(APPEND xspe_ffmpeg_args --disable-x86asm)
    endif()
endif()
# the install prefix stays out of the key: FFmpeg only quotes it in its configuration string
file(READ "${PROJECT_SOURCE_DIR}/cpmfile.json" xspe_ffmpeg_json)
string(JSON xspe_ffmpeg_hash GET "${xspe_ffmpeg_json}" ffmpeg hash)
xspe_deps_cached(ffmpeg xspe_ffmpeg_cache "source: ${xspe_ffmpeg_hash}"
                 "patch: ${xspe_ffmpeg_patch_key}"
                 "configure: ${xspe_ffmpeg_args}"
                 "nasm: ${xspe_ffmpeg_nasm}")
if(xspe_ffmpeg_cache_FOUND)
    set(xspe_ffmpeg_prefix "${xspe_ffmpeg_cache_DIR}")
else()
    # FFmpeg's make does not see the build's -j
    cmake_host_system_information(RESULT xspe_ffmpeg_jobs QUERY NUMBER_OF_LOGICAL_CORES)
    if("$ENV{CMAKE_BUILD_PARALLEL_LEVEL}" MATCHES "^[1-9][0-9]*$")
        set(xspe_ffmpeg_jobs "$ENV{CMAKE_BUILD_PARALLEL_LEVEL}")
    endif()
    include(ExternalProject)
    # configure leaves a src link to its source there, which it does not change for another source
    xspe_deps_binary_dir("${PROJECT_BINARY_DIR}/ffmpeg-build" "${xspe_ffmpeg_src}")
    ExternalProject_Add(ffmpeg_build
        SOURCE_DIR "${xspe_ffmpeg_src}"
        BINARY_DIR "${PROJECT_BINARY_DIR}/ffmpeg-build"
        INSTALL_DIR "${xspe_ffmpeg_prefix}"
        CONFIGURE_COMMAND "${XSPE_FFMPEG_SH}" "${xspe_ffmpeg_src}/configure" --prefix=${xspe_ffmpeg_prefix}
                          ${xspe_ffmpeg_args}
        # make install is part of the build step: the libraries below are its byproducts, which Ninja checks as soon
        # as the step ends
        BUILD_COMMAND "${xspe_ffmpeg_make}" -j${xspe_ffmpeg_jobs} ${xspe_ffmpeg_make_cc}
        COMMAND "${xspe_ffmpeg_make}" install
        INSTALL_COMMAND ""
        BUILD_BYPRODUCTS "${xspe_ffmpeg_prefix}/lib/libavcodec.a" "${xspe_ffmpeg_prefix}/lib/libswscale.a"
                         "${xspe_ffmpeg_prefix}/lib/libavutil.a"
        # configure and make print a lot: kept in log files, shown when a step fails
        LOG_CONFIGURE ON
        LOG_BUILD ON
        LOG_INSTALL ON
        LOG_OUTPUT_ON_FAILURE ON)
    ExternalProject_Add_StepDependencies(ffmpeg_build build "${xspe_ffmpeg_src}/libavcodec/vp9.c")
    ExternalProject_Add_Step(ffmpeg_build private
        COMMAND "${CMAKE_COMMAND}" -E make_directory "${xspe_ffmpeg_prefix}/private"
        COMMAND "${CMAKE_COMMAND}" -E copy_if_different config.h "${xspe_ffmpeg_prefix}/private/config.h"
        COMMAND "${CMAKE_COMMAND}" -E copy_if_different config_components.h
                "${xspe_ffmpeg_prefix}/private/config_components.h"
        WORKING_DIRECTORY "${PROJECT_BINARY_DIR}/ffmpeg-build"
        BYPRODUCTS "${xspe_ffmpeg_prefix}/private/config.h" "${xspe_ffmpeg_prefix}/private/config_components.h"
        DEPENDEES build
        DEPENDERS install)
    xspe_deps_publish(ffmpeg_build ffmpeg "${xspe_ffmpeg_prefix}" "${xspe_ffmpeg_cache_DIR}")
endif()
set(xspe_ffmpeg_private_include "${xspe_ffmpeg_prefix}/private" "${xspe_ffmpeg_src}")
# The include folder is filled by the install step, but has to exist for the imported targets at configure time
file(MAKE_DIRECTORY "${xspe_ffmpeg_prefix}/include")
find_package(Threads REQUIRED)
add_library(FFmpeg::avutil STATIC IMPORTED GLOBAL)
set_target_properties(FFmpeg::avutil PROPERTIES IMPORTED_LOCATION "${xspe_ffmpeg_prefix}/lib/libavutil.a"
                                                INTERFACE_INCLUDE_DIRECTORIES "${xspe_ffmpeg_prefix}/include"
                                                SYSTEM OFF)
if(WIN32)
    target_link_libraries(FFmpeg::avutil INTERFACE Threads::Threads bcrypt)
else()
    target_link_libraries(FFmpeg::avutil INTERFACE Threads::Threads m ${CMAKE_DL_LIBS})
endif()
add_library(FFmpeg::swscale STATIC IMPORTED GLOBAL)
set_target_properties(FFmpeg::swscale PROPERTIES IMPORTED_LOCATION "${xspe_ffmpeg_prefix}/lib/libswscale.a" SYSTEM OFF)
target_link_libraries(FFmpeg::swscale INTERFACE FFmpeg::avutil)
add_library(FFmpeg::avcodec STATIC IMPORTED GLOBAL)
set_target_properties(FFmpeg::avcodec PROPERTIES IMPORTED_LOCATION "${xspe_ffmpeg_prefix}/lib/libavcodec.a" SYSTEM OFF)
target_link_libraries(FFmpeg::avcodec INTERFACE FFmpeg::avutil)
if(TARGET ffmpeg_build)
    add_dependencies(FFmpeg::avutil ffmpeg_build)
    add_dependencies(FFmpeg::swscale ffmpeg_build)
    add_dependencies(FFmpeg::avcodec ffmpeg_build)
endif()
