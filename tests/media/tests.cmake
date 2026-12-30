# SPDX-License-Identifier: GPL-3.0-or-later
# The media formats' descriptions (src/lib/mediafmt) and what is derived from them, the media state against
# FFmpeg (docs/media.md). The parsers are made at build time (tools/isagen/mfmt.lisp -> gen/mfmt.h), never
# committed.
include(${PROJECT_SOURCE_DIR}/src/lib/mediafmt/files.cmake)
set(media_gen_in ${PROJECT_SOURCE_DIR}/src/core/package.lisp ${PROJECT_SOURCE_DIR}/src/lib/package.lisp ${XSPE_MEDIAFMT}
    ${PROJECT_SOURCE_DIR}/tools/isagen/mfmt.lisp)
list(JOIN media_gen_in "|" media_gen_list)
set(media_gen_dir ${CMAKE_CURRENT_BINARY_DIR}/media/gen)
add_custom_command(OUTPUT ${media_gen_dir}/mfmt.h
    COMMAND ${CMAKE_COMMAND} -E make_directory ${media_gen_dir}
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> "-DINPUT=${media_gen_list}" -DOUT=${media_gen_dir}/mfmt.h
        -P ${PROJECT_SOURCE_DIR}/tools/isagen/buildgen.cmake
    DEPENDS ctil ${media_gen_in} ${PROJECT_SOURCE_DIR}/tools/isagen/buildgen.cmake
    COMMENT "tools/isagen: the media formats' parsers (gen/mfmt.h)" VERBATIM)
add_custom_target(media_mfmt DEPENDS ${media_gen_dir}/mfmt.h)
# media_av1_fmt: headless zero-FFmpeg unit tests for derived AV1 OBU / seq / frame header parsers (mfmt.h)
add_executable(media_av1_fmt ${CMAKE_CURRENT_LIST_DIR}/av1_fmt.c)
add_dependencies(media_av1_fmt media_mfmt)
target_include_directories(media_av1_fmt PRIVATE ${media_gen_dir})
if(CMAKE_C_COMPILER_ID MATCHES "Clang|GNU")
    target_compile_options(media_av1_fmt PRIVATE -std=c99 -Wall -Wextra -Werror)
endif()
add_test(NAME media_av1_fmt COMMAND media_av1_fmt)
# media_h265_fmt: headless zero-FFmpeg unit tests for derived H.265 (HEVC) NAL/VPS/SPS/PPS/slice parsers (mfmt.h)
add_executable(media_h265_fmt ${CMAKE_CURRENT_LIST_DIR}/h265_fmt.c)
add_dependencies(media_h265_fmt media_mfmt)
target_include_directories(media_h265_fmt PRIVATE ${media_gen_dir})
if(CMAKE_C_COMPILER_ID MATCHES "Clang|GNU")
    target_compile_options(media_h265_fmt PRIVATE -std=c99 -Wall -Wextra -Werror)
endif()
add_test(NAME media_h265_fmt COMMAND media_h265_fmt ${CMAKE_CURRENT_LIST_DIR}/data/mfx)
# media_vp9_fmt: headless zero-FFmpeg unit tests for derived VP9 uncompressed header parser (mfmt.h)
add_executable(media_vp9_fmt ${CMAKE_CURRENT_LIST_DIR}/vp9_fmt.c)
add_dependencies(media_vp9_fmt media_mfmt)
target_include_directories(media_vp9_fmt PRIVATE ${media_gen_dir})
if(CMAKE_C_COMPILER_ID MATCHES "Clang|GNU")
    target_compile_options(media_vp9_fmt PRIVATE -std=c99 -Wall -Wextra -Werror)
endif()
add_test(NAME media_vp9_fmt COMMAND media_vp9_fmt)
# media_vt_avcc: pure-C99 H.264 Annex-B -> AVCC framing and SPS/PPS extractor (medvt_avcc.h + derived mfmt.h),
# runs on Windows, Linux, and macOS CI with zero Apple SDK and zero FFmpeg required
add_executable(media_vt_avcc ${CMAKE_CURRENT_LIST_DIR}/vt_avcc.c)
add_dependencies(media_vt_avcc media_mfmt)
target_include_directories(media_vt_avcc PRIVATE ${media_gen_dir} ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/media)
if(CMAKE_C_COMPILER_ID MATCHES "Clang|GNU")
    target_compile_options(media_vt_avcc PRIVATE -std=c99 -Wall -Wextra -Werror)
endif()
add_test(NAME media_vt_avcc COMMAND media_vt_avcc ${CMAKE_CURRENT_LIST_DIR}/data/mfx)
# the i915 MFX back end's tables (tools/isagen/mfxgen.cmake -> gen/mfxcmd.h; its mfmt.h is media_mfmt's own)
# medmfx.c uses POSIX/DRM headers (<sys/ioctl.h>, <sys/mman.h>): not Windows
if(NOT WIN32)
    include(${PROJECT_SOURCE_DIR}/tools/isagen/mfxgen.cmake)
    xspe_mfxgen(${media_gen_dir}/mfx media_mfxcmd)
    # media_mfxcs: the MFX back end's command streams alone (no GPU, no FFmpeg), each picture's batch held to a
    # golden file (mfxcs.c)
    add_executable(media_mfxcs ${CMAKE_CURRENT_LIST_DIR}/mfxcs.c ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/media.c
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/oss.c)
    add_dependencies(media_mfxcs media_mfxcmd)
    target_compile_definitions(media_mfxcs PRIVATE CTIL_PREFIX=${XSPE_PREFIX} CTIL_MEDIA_I915 "CTIL_ENV_PREFIX=\"KIT_\"")
    target_include_directories(media_mfxcs PRIVATE ${media_gen_dir}/mfx ${CMAKE_CURRENT_LIST_DIR}
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
    add_test(NAME media_mfxcs COMMAND media_mfxcs ${CMAKE_CURRENT_LIST_DIR}/data/mfx)
endif()
if(TARGET FFmpeg::avcodec)
    # media_fmt: the derived parsers read tests/media/data's streams as libavcodec does (fmt.c)
    add_executable(media_fmt ${CMAKE_CURRENT_LIST_DIR}/fmt.c)
    add_dependencies(media_fmt media_mfmt)
    target_include_directories(media_fmt PRIVATE ${media_gen_dir} ${CMAKE_CURRENT_LIST_DIR})
    target_link_libraries(media_fmt PRIVATE FFmpeg::avcodec)
    add_test(NAME media_fmt COMMAND media_fmt ${CMAKE_CURRENT_LIST_DIR}/data)
    # media_target, media_target_unsafe: pictures into the guest's target (target.c; docs/media.md, "Decoding
    # into guest memory"), without and with CTIL_MEDIA_UNSAFE_DECODE (XSPE_MEDIA_UNSAFE_DECODE)
    foreach(t media_target media_target_unsafe)
        add_executable(${t} ${CMAKE_CURRENT_LIST_DIR}/target.c ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/media.c
            ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/oss.c)
        add_dependencies(${t} media_mfmt)
        target_compile_definitions(${t} PRIVATE CTIL_PREFIX=${XSPE_PREFIX} CTIL_MEDIA_FFMPEG "CTIL_ENV_PREFIX=\"KIT_\""
            CTIL_MEDIA_SLICE_THREADS=4)
        target_include_directories(${t} PRIVATE ${media_gen_dir} ${CMAKE_CURRENT_LIST_DIR}
            ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
        target_link_libraries(${t} PRIVATE FFmpeg::avcodec FFmpeg::swscale)
        add_test(NAME ${t} COMMAND ${t} ${CMAKE_CURRENT_LIST_DIR}/data)
    endforeach()
    target_compile_definitions(media_target_unsafe PRIVATE CTIL_MEDIA_UNSAFE_DECODE=1)
    if(NOT WIN32)
        # media_mfx: the i915 MFX back end against libavcodec on tests/media/data/mfx, 0 differences, the time a
        # picture of each (mfx.c). It needs the model's GPU (its render node); without it, skipped
        add_executable(media_mfx ${CMAKE_CURRENT_LIST_DIR}/mfx.c ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/media.c
            ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/oss.c)
        add_dependencies(media_mfx media_mfxcmd)
        target_compile_definitions(media_mfx PRIVATE CTIL_PREFIX=${XSPE_PREFIX} CTIL_MEDIA_I915 "CTIL_ENV_PREFIX=\"KIT_\"")
        target_include_directories(media_mfx PRIVATE ${media_gen_dir}/mfx ${CMAKE_CURRENT_LIST_DIR}
            ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
        target_link_libraries(media_mfx PRIVATE FFmpeg::avcodec)
        add_test(NAME media_mfx COMMAND media_mfx ${CMAKE_CURRENT_LIST_DIR}/data/mfx)
        set_tests_properties(media_mfx PROPERTIES SKIP_RETURN_CODE 77 TIMEOUT 120 RUN_SERIAL ON)
        # media_mfx_jpeg: the i915 MFX back end's JPEG against libavcodec's on tests/media/data/mfx/jpeg, every
        # sample within 1, and the pictures it cannot decode refused by name (mfxjpeg.c); skipped without the
        # model's GPU
        add_executable(media_mfx_jpeg ${CMAKE_CURRENT_LIST_DIR}/mfxjpeg.c
            ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/media.c ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/oss.c)
        add_dependencies(media_mfx_jpeg media_mfxcmd)
        target_compile_definitions(media_mfx_jpeg PRIVATE CTIL_PREFIX=${XSPE_PREFIX} CTIL_MEDIA_I915
            "CTIL_ENV_PREFIX=\"KIT_\"")
        target_include_directories(media_mfx_jpeg PRIVATE ${media_gen_dir}/mfx ${CMAKE_CURRENT_LIST_DIR}
            ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
        target_link_libraries(media_mfx_jpeg PRIVATE FFmpeg::avcodec)
        add_test(NAME media_mfx_jpeg COMMAND media_mfx_jpeg ${CMAKE_CURRENT_LIST_DIR}/data/mfx/jpeg)
        set_tests_properties(media_mfx_jpeg PROPERTIES SKIP_RETURN_CODE 77 TIMEOUT 120 RUN_SERIAL ON)
    endif()
    # media_atrac: FFmpeg's FATE samples of ATRAC3 and ATRAC3plus (-DXSPE_MEDIA_SAMPLES=ON, cmake/mediasamples.cmake)
    # read with the derived parsers and decoded within 1 of FATE's PCM (atrac.c)
    include(${PROJECT_SOURCE_DIR}/cmake/mediasamples.cmake)
    if(XSPE_MEDIA_SAMPLES_OK)
        add_executable(media_atrac ${CMAKE_CURRENT_LIST_DIR}/atrac.c)
        add_dependencies(media_atrac media_mfmt)
        target_include_directories(media_atrac PRIVATE ${media_gen_dir})
        target_link_libraries(media_atrac PRIVATE FFmpeg::avcodec m)
        add_test(NAME media_atrac COMMAND media_atrac ${XSPE_MEDIA_SAMPLE_FATE_ATRAC3_WAV}
            ${XSPE_MEDIA_SAMPLE_FATE_ATRAC3_PCM} ${XSPE_MEDIA_SAMPLE_FATE_ATRAC3P_OMA} ${XSPE_MEDIA_SAMPLE_FATE_ATRAC3P_PCM})
    endif()
    # media_bench: FFmpeg's decoders per codec and stage, and the derived header parsers against FFmpeg's own
    # (bench.c; docs/media.md, "The benchmark"). Label bench: not in the default runs (ctest -L bench)
    add_executable(media_bench ${CMAKE_CURRENT_LIST_DIR}/bench.c)
    add_dependencies(media_bench media_mfmt)
    # FFmpeg's own header parsers' declarations (libavcodec/adts_header.h, mpegaudiodecheader.h)
    target_include_directories(media_bench PRIVATE ${media_gen_dir} ${CMAKE_CURRENT_LIST_DIR} ${FFmpeg_SOURCE_DIR})
    target_link_libraries(media_bench PRIVATE FFmpeg::avcodec FFmpeg::swscale)
    add_test(NAME media_bench COMMAND media_bench ${CMAKE_CURRENT_LIST_DIR}/data 1)
    set_tests_properties(media_bench PROPERTIES LABELS bench TIMEOUT 300)
    # media_nvdec_vp9: FFmpeg VP9 0x534e5856 NVDEC patch + media runtime VP9/VP8 decode-order and sample readback
    add_executable(media_nvdec_vp9 ${CMAKE_CURRENT_LIST_DIR}/nvdec_vp9.c
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/media.c)
    if(TARGET ffmpeg_build)
        add_dependencies(media_nvdec_vp9 ffmpeg_build)
    endif()
    target_compile_definitions(media_nvdec_vp9 PRIVATE CTIL_PREFIX=${XSPE_PREFIX} CTIL_MEDIA_FFMPEG
        "CTIL_ENV_PREFIX=\"KIT_\"" CTIL_MEDIA_SLICE_THREADS=4)
    target_include_directories(media_nvdec_vp9 PRIVATE ${xspe_ffmpeg_private_include}
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
    target_link_libraries(media_nvdec_vp9 PRIVATE FFmpeg::avcodec FFmpeg::swscale)
    add_test(NAME media_nvdec_vp9 COMMAND media_nvdec_vp9)
    # media_h264_lisp: lowered pure-Lisp H.264 decoder (src/lib/media/{mfmt,h264*}.lisp) verified 0-LSB
    # bit-exact against FFmpeg 9.0.2 across all 14 streams in tests/media/data/
    set(media_h264_lisp_in ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/h264lisp.lisp)
    set(media_h264_lisp_c ${media_gen_dir}/h264lisp_gen.c)
    add_custom_command(OUTPUT ${media_h264_lisp_c}
        COMMAND ${CMAKE_COMMAND} -E make_directory ${media_gen_dir}
        COMMAND $<TARGET_FILE:ctil> --emit ${media_h264_lisp_c} ${xspe_ctil_cache_args}
            -P ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp -R unix ${media_h264_lisp_in}
        DEPENDS ctil ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp ${media_h264_lisp_in}
        COMMENT "tests/media: lowering pure-Lisp H.264 oracle (h264lisp_gen.c)" VERBATIM)
    add_executable(media_h264_lisp ${CMAKE_CURRENT_LIST_DIR}/h264lisp.c ${media_h264_lisp_c}
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/unix.c)
    add_dependencies(media_h264_lisp media_mfmt)
    target_compile_definitions(media_h264_lisp PRIVATE CTIL_PREFIX=${XSPE_PREFIX} CTIL_NO_MAIN "CTIL_ENV_PREFIX=\"KIT_\"")
    target_include_directories(media_h264_lisp PRIVATE ${media_gen_dir} ${CMAKE_CURRENT_LIST_DIR}
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
    set_source_files_properties(${media_h264_lisp_c} PROPERTIES COMPILE_OPTIONS
        "-include;${CMAKE_CURRENT_LIST_DIR}/h264lisp.h")
    target_link_libraries(media_h264_lisp PRIVATE FFmpeg::avcodec)
    add_test(NAME media_h264_lisp COMMAND media_h264_lisp ${CMAKE_CURRENT_LIST_DIR}/data)
endif()
# cmake_ffmpeg_deps_cache: cmake/ffmpeg.cmake and this file configure and generate cleanly on an XSPE_DEPS_CACHE hit
# (no ffmpeg_build target) as well as a miss
add_test(NAME cmake_ffmpeg_deps_cache
    COMMAND ${CMAKE_COMMAND} -DSRC=${PROJECT_SOURCE_DIR} -DBIN=${CMAKE_CURRENT_BINARY_DIR}/ffmpeg_deps_cache
        -DCC=${CMAKE_C_COMPILER} -DGEN=${CMAKE_GENERATOR} -P ${PROJECT_SOURCE_DIR}/tests/cmake/ffmpeg_deps_cache.cmake)
# the ffmpeg back end's command table (src/hostisa/media/ffmpeg.lisp) read back and priced: each codec's decode
# from its splits, the conversion by its pixels
xspe_eval_test(isel_hostisa_media ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/isel/package.lisp ${XSPE_ISEL_GRV}
    ${XSPE_ISEL_HOSTISA} ${PROJECT_SOURCE_DIR}/src/hostisa/media/ffmpeg.lisp ${PROJECT_SOURCE_DIR}/tests/hostisa/media.lisp)
# the i915 back end's command table (src/hostisa/media/i915.lisp) read back and priced: the CPU's part of a
# picture apart from the engine's, and the submit's event the wait takes
xspe_eval_test(isel_hostisa_mfx ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/isel/package.lisp ${XSPE_ISEL_GRV}
    ${XSPE_ISEL_HOSTISA} ${PROJECT_SOURCE_DIR}/src/hostisa/media/i915.lisp ${PROJECT_SOURCE_DIR}/tests/hostisa/mfx.lisp)
# the Direct3D 12 Video back end's command table (src/hostisa/media/d3d12video.lisp) read back and priced
xspe_eval_test(isel_hostisa_d3d12video ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/isel/package.lisp ${XSPE_ISEL_GRV}
    ${XSPE_ISEL_HOSTISA} ${PROJECT_SOURCE_DIR}/src/hostisa/media/d3d12video.lisp ${PROJECT_SOURCE_DIR}/tests/hostisa/d3d12video.lisp)
# media_dx12_h264_pack: headless DXVA2/D3D12Video H.264 parameter/DPB/POC/slice packing unit test (zero GPU, zero FFmpeg)
add_executable(media_dx12_h264_pack ${CMAKE_CURRENT_LIST_DIR}/dx12_h264_pack.c)
add_dependencies(media_dx12_h264_pack media_mfmt)
target_include_directories(media_dx12_h264_pack PRIVATE ${media_gen_dir}
    ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/media)
if(NOT MSVC)
    target_compile_options(media_dx12_h264_pack PRIVATE -std=c99 -Wall -Wextra -Werror)
endif()
add_test(NAME media_dx12_h264_pack COMMAND media_dx12_h264_pack ${CMAKE_CURRENT_LIST_DIR}/data/mfx)
# media_dx12_hevc_pack: headless H.265 POC/RPS/16-slot DPB + DXVA/Vulkan packing unit test (zero GPU, zero FFmpeg)
add_executable(media_dx12_hevc_pack ${CMAKE_CURRENT_LIST_DIR}/dx12_hevc_pack.c)
add_dependencies(media_dx12_hevc_pack media_mfmt)
target_include_directories(media_dx12_hevc_pack PRIVATE ${media_gen_dir}
    ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/media)
if(NOT MSVC)
    target_compile_options(media_dx12_hevc_pack PRIVATE -std=c99 -Wall -Wextra -Werror)
endif()
add_test(NAME media_dx12_hevc_pack COMMAND media_dx12_hevc_pack ${CMAKE_CURRENT_LIST_DIR}/data/mfx)
# media_dx12_av1_pack: headless AV1 8-slot DPB & DXVA_PicParams_AV1/DXVA_Tile_AV1 packer unit test (zero GPU, zero FFmpeg)
add_executable(media_dx12_av1_pack ${CMAKE_CURRENT_LIST_DIR}/dx12_av1_pack.c)
add_dependencies(media_dx12_av1_pack media_mfmt)
target_include_directories(media_dx12_av1_pack PRIVATE ${media_gen_dir}
    ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/media)
if(NOT MSVC)
    target_compile_options(media_dx12_av1_pack PRIVATE -std=c99 -Wall -Wextra -Werror)
endif()
add_test(NAME media_dx12_av1_pack COMMAND media_dx12_av1_pack)
# media_dx12_vp8_pack: headless VP8 RFC 6386 header & DXVA_PicParams_VP8/DXVA_Slice_VPx_Short packer unit test (zero GPU)
add_executable(media_dx12_vp8_pack ${CMAKE_CURRENT_LIST_DIR}/dx12_vp8_pack.c)
target_include_directories(media_dx12_vp8_pack PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/media)
if(NOT MSVC)
    target_compile_options(media_dx12_vp8_pack PRIVATE -std=c99 -Wall -Wextra -Werror)
endif()
add_test(NAME media_dx12_vp8_pack COMMAND media_dx12_vp8_pack)
# media_dx12_vp9_pack: headless VP9 8-slot DPB, SNXV stripping & DXVA_PicParams_VP9 packing unit test (zero GPU, zero FFmpeg)
add_executable(media_dx12_vp9_pack ${CMAKE_CURRENT_LIST_DIR}/dx12_vp9_pack.c)
add_dependencies(media_dx12_vp9_pack media_mfmt)
target_include_directories(media_dx12_vp9_pack PRIVATE ${media_gen_dir}
    ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/media)
if(NOT MSVC)
    target_compile_options(media_dx12_vp9_pack PRIVATE -std=c99 -Wall -Wextra -Werror)
endif()
add_test(NAME media_dx12_vp9_pack COMMAND media_dx12_vp9_pack)
if(WIN32)
    # media_dx12video: live Direct3D 12 Video H.264 decode bit-exact against lowered pure-Lisp H.264 (zero FFmpeg)
    set(media_dx12_lisp_in ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/h264lisp.lisp)
    set(media_dx12_lisp_c ${media_gen_dir}/dx12_h264lisp_gen.c)
    add_custom_command(OUTPUT ${media_dx12_lisp_c}
        COMMAND ${CMAKE_COMMAND} -E make_directory ${media_gen_dir}
        COMMAND $<TARGET_FILE:ctil> --emit ${media_dx12_lisp_c} ${xspe_ctil_cache_args}
            -P ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp -R unix ${media_dx12_lisp_in}
        DEPENDS ctil ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp ${media_dx12_lisp_in}
        COMMENT "tests/media: lowering pure-Lisp H.264 reference for media_dx12video" VERBATIM)
    add_library(media_dx12video_rt OBJECT ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/media.c)
    add_dependencies(media_dx12video_rt media_mfmt)
    target_compile_definitions(media_dx12video_rt PRIVATE CTIL_PREFIX=${XSPE_PREFIX} CTIL_NO_MAIN
        CTIL_MEDIA_D3D12VIDEO "CTIL_ENV_PREFIX=\"KIT_\"")
    target_include_directories(media_dx12video_rt PRIVATE ${media_gen_dir} ${CMAKE_CURRENT_LIST_DIR}
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32)
    if(NOT MSVC)
        target_compile_options(media_dx12video_rt PRIVATE -std=c99 -Wall -Wextra -Werror)
    endif()
    add_executable(media_dx12video ${CMAKE_CURRENT_LIST_DIR}/dx12video.c ${media_dx12_lisp_c}
        $<TARGET_OBJECTS:media_dx12video_rt>
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32/win32.c)
    add_dependencies(media_dx12video media_mfmt)
    target_compile_definitions(media_dx12video PRIVATE CTIL_PREFIX=${XSPE_PREFIX} CTIL_NO_MAIN
        CTIL_MEDIA_D3D12VIDEO "CTIL_ENV_PREFIX=\"KIT_\"")
    target_include_directories(media_dx12video PRIVATE ${media_gen_dir} ${CMAKE_CURRENT_LIST_DIR}
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32)
    set_source_files_properties(${media_dx12_lisp_c} PROPERTIES COMPILE_OPTIONS
        "-include;${CMAKE_CURRENT_LIST_DIR}/h264lisp.h")
    if(NOT MSVC)
        set_source_files_properties(${CMAKE_CURRENT_LIST_DIR}/dx12video.c
            PROPERTIES COMPILE_OPTIONS "-std=c99;-Wall;-Wextra;-Werror")
    endif()
    target_link_libraries(media_dx12video PRIVATE d3d12)
    add_test(NAME media_dx12video COMMAND media_dx12video ${CMAKE_CURRENT_LIST_DIR}/data/mfx)
    set_tests_properties(media_dx12video PROPERTIES SKIP_RETURN_CODE 77 TIMEOUT 120 RUN_SERIAL ON)
endif()
# the Vulkan Video back end's command table (src/hostisa/media/vkvideo.lisp) read back and priced
xspe_eval_test(isel_hostisa_vkvideo ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/isel/package.lisp ${XSPE_ISEL_GRV}
    ${XSPE_ISEL_HOSTISA} ${PROJECT_SOURCE_DIR}/src/hostisa/media/vkvideo.lisp ${PROJECT_SOURCE_DIR}/tests/hostisa/vkvideo.lisp)
# Vulkan Video H.264 back end tests (tools/ctil/resolute/media/medvk.c): zero FFmpeg.
# media_vkvideo_cs: headless parameter/DPB/POC packing on all 12 mfx streams (no GPU).
# media_vkvideo: live GPU VK_KHR_video_decode_h264 vs lowered pure-Lisp H.264 oracle (skips 77 without GPU).
set(_vk_inc "")
if(DEFINED ENV{VULKAN_SDK} AND EXISTS "$ENV{VULKAN_SDK}/Include/vk_video/vulkan_video_codec_h264std_decode.h")
    set(_vk_inc "$ENV{VULKAN_SDK}/Include")
elseif(EXISTS "/usr/include/vk_video/vulkan_video_codec_h264std_decode.h")
    set(_vk_inc "/usr/include")
endif()
if(_vk_inc)
    set(_vk_plat_c ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/unix.c)
    set(_vk_plat_r unix)
    if(WIN32)
        set(_vk_plat_c ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32/win32.c)
        set(_vk_plat_r win32)
    endif()
    add_executable(media_vkvideo_cs ${CMAKE_CURRENT_LIST_DIR}/vkvideo_cs.c
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/media.c)
    add_dependencies(media_vkvideo_cs media_mfmt)
    target_compile_definitions(media_vkvideo_cs PRIVATE CTIL_PREFIX=${XSPE_PREFIX} CTIL_MEDIA_VKVIDEO
        "CTIL_ENV_PREFIX=\"KIT_\"")
    target_include_directories(media_vkvideo_cs PRIVATE ${media_gen_dir} "${_vk_inc}"
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
    if(NOT WIN32)
        target_link_libraries(media_vkvideo_cs PRIVATE dl)
    endif()
    add_test(NAME media_vkvideo_cs COMMAND media_vkvideo_cs ${CMAKE_CURRENT_LIST_DIR}/data/mfx)

    set(vk_h264_in ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/h264lisp.lisp)
    set(vk_h264_c ${media_gen_dir}/vk_h264lisp_gen.c)
    add_custom_command(OUTPUT ${vk_h264_c}
        COMMAND ${CMAKE_COMMAND} -E make_directory ${media_gen_dir}
        COMMAND $<TARGET_FILE:ctil> --emit ${vk_h264_c} ${xspe_ctil_cache_args}
            -P ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp -R ${_vk_plat_r} ${vk_h264_in}
        DEPENDS ctil ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp ${vk_h264_in}
        COMMENT "tests/media: lowering pure-Lisp H.264 oracle for media_vkvideo (vk_h264lisp_gen.c)" VERBATIM)
    add_executable(media_vkvideo ${CMAKE_CURRENT_LIST_DIR}/vkvideo.c ${vk_h264_c} ${_vk_plat_c}
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/media.c)
    add_dependencies(media_vkvideo media_mfmt)
    target_compile_definitions(media_vkvideo PRIVATE CTIL_PREFIX=${XSPE_PREFIX} CTIL_MEDIA_VKVIDEO
        CTIL_NO_MAIN "CTIL_ENV_PREFIX=\"KIT_\"")
    target_include_directories(media_vkvideo PRIVATE ${media_gen_dir} "${_vk_inc}"
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32)
    set_source_files_properties(${vk_h264_c} PROPERTIES COMPILE_OPTIONS
        "-include;${CMAKE_CURRENT_LIST_DIR}/h264lisp.h")
    if(WIN32)
        target_link_libraries(media_vkvideo PRIVATE ws2_32 iphlpapi)
    else()
        target_link_libraries(media_vkvideo PRIVATE dl m pthread)
    endif()
    add_test(NAME media_vkvideo COMMAND media_vkvideo ${CMAKE_CURRENT_LIST_DIR}/data/mfx)
    set_tests_properties(media_vkvideo PROPERTIES SKIP_RETURN_CODE 77 TIMEOUT 120 RUN_SERIAL ON)
endif()
# the Apple VideoToolbox + Metal back end's command table (src/hostisa/media/vt.lisp) read back and priced
xspe_eval_test(isel_hostisa_vt ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/isel/package.lisp ${XSPE_ISEL_GRV}
    ${XSPE_ISEL_HOSTISA} ${PROJECT_SOURCE_DIR}/src/hostisa/media/vt.lisp ${PROJECT_SOURCE_DIR}/tests/hostisa/vt.lisp)
