# SPDX-License-Identifier: GPL-3.0-or-later
# The media layer (src/lib/media.lisp, tools/ctil/resolute/media, through unix/media.c) against FFmpeg's own decoder
# and a known picture, the copies each path made counted, in a build with FFmpeg (XSPE_MEDIA_HOST=ffmpeg,
# cmake/ffmpeg.cmake).
if(TARGET FFmpeg::avcodec)
    add_executable(media_ffmpeg ${CMAKE_CURRENT_LIST_DIR}/media_ffmpeg.c
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/media.c ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/oss.c)
    target_compile_definitions(media_ffmpeg PRIVATE CTIL_PREFIX=${XSPE_PREFIX} CTIL_MEDIA_FFMPEG
        "CTIL_ENV_PREFIX=\"KIT_\"")
    target_include_directories(media_ffmpeg PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
    target_link_libraries(media_ffmpeg PRIVATE FFmpeg::avcodec FFmpeg::swscale)
    add_test(NAME media_ffmpeg COMMAND media_ffmpeg)
endif()
# the none back end (XSPE_MEDIA_HOST=none) in every build: each open unbuilt, linked without FFmpeg
add_executable(media_none ${CMAKE_CURRENT_LIST_DIR}/media_none.c
    ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/media.c)
target_compile_definitions(media_none PRIVATE CTIL_PREFIX=${XSPE_PREFIX} "CTIL_ENV_PREFIX=\"KIT_\"")
target_include_directories(media_none PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
    ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
add_test(NAME media_none COMMAND media_none)
# Pure-Lisp media backend (XSPE_MEDIA_HOST=lisp, src/lib/media/{yuv,jpeg,mp3,backend}.lisp): YUV/NV12/Grey ->
# MEDIA-PIXEL-* across BT.601/709/2020 and full/limited range, real 16x8 JPEG decode, real 3-frame stereo MP3
# decode, interleaved multi-stream staging, and refusals; evaluated and lowered with zero FFmpeg.
set(lib_media_lisp ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/media_lisp.lisp)
xspe_eval_test(lib_media_lisp ${lib_media_lisp} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_media_lisp lib_media_lisp ${lib_media_lisp})
# Pure-Lisp VP8 and VP9 video decoders (src/lib/media/{vidsp,vp8,vp9,backend}.lisp): 0-LSB bit-exact Y/U/V
# hashes against reference decoders (VP8 40x24 3-frame, VP9 32x32 + NVDEC SNXV + show_existing_frame,
# VP9 66x66 10-frame conformance + superframe), configurable prob tables, last_invisible, and refusals.
set(lib_media_vp ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/media_vp.lisp)
xspe_eval_test(lib_media_vp ${lib_media_vp} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_media_vp lib_media_vp ${lib_media_vp})
# Pure-Lisp H.264 / AVC video decoder (src/lib/media/{mfmt,h264tab,h264dsp,h264ent,h264,backend}.lisp):
# derived mediafmt/h264.lisp header/framing/table compilation, 0-LSB bit-exact Y/U/V hashes against
# FFmpeg 9.0.2 on odd-cropped 98x70 CABAC I/P/B pyramid + flush + NVDEC align=1, 176x144 CAVLC I/P +
# RGBA + NV12 readback, and malformed-stream refusals; evaluated and lowered with zero FFmpeg.
set(lib_media_h264 ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/media_h264.lisp)
xspe_eval_test(lib_media_h264 ${lib_media_h264} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_media_h264 lib_media_h264 ${lib_media_h264})
# Hybrid :media-hw + :media-lisp fallback dispatcher (src/lib/media.lisp, src/lib/media/backend.lisp):
# H.264 HW (0..15) + VP8/VP9/JPEG/audio Lisp fallback (16..31) in eval, runtime UNBUILT -> Lisp fallback
# in lowered C, negative-error guard, and handle range isolation.
set(lib_media_hw ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/tests/lower/mediahw.lisp ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/media_hw.lisp)
xspe_eval_test(lib_media_hw ${lib_media_hw} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_media_hw lib_media_hw NO_ECL ${lib_media_hw})
# Still pictures (src/lib/media/{bmp,pnm,xpm}.lisp): BMP, PBM, PGM, PPM and XPM files that imgref.py makes from known
# pixels, each length and each changed byte of them, and files refused by name; evaluated and lowered
include(${PROJECT_SOURCE_DIR}/src/lib/media/files.cmake)
set(lib_imgfile ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MEDIA_IMG} ${CMAKE_CURRENT_LIST_DIR}/imgdata.lisp
    ${CMAKE_CURRENT_LIST_DIR}/imgfile.lisp)
xspe_eval_test(lib_imgfile ${lib_imgfile} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_imgfile lib_imgfile ${lib_imgfile})
# The loopback network (src/lib/loopnet.lisp): streams and datagrams on 127.0.0.1, the ring's limit, a close, a
# shutdown, a full backlog and each refusal, evaluated and lowered (both print the same).
set(lib_loopnet ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/loopnet.lisp)
xspe_eval_test(lib_loopnet ${lib_loopnet} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_loopnet lib_loopnet ${lib_loopnet})
# XTS-AES-128 (src/core/crypto/aes-modes.lisp), the tweak little- and big-endian, and a whole message's SHA-256 (sha256.lisp)
# against known answers, evaluated and lowered (both print the same)
set(lib_cipher ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/cipher.lisp)
xspe_eval_test(lib_cipher ${lib_cipher} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_cipher lib_cipher ${lib_cipher})
# Shared proleptic Gregorian calendar (src/lib/util.lisp): epochs 0001/1601/1970, leap/century boundaries,
# negative years, and a full 400-year era round-trip; evaluated and lowered (both print the same)
set(lib_civil ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/civil.lisp)
xspe_eval_test(lib_civil ${lib_civil} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_civil lib_civil ${lib_civil})
# Unified CRC definitions (src/core/crypto/crc-modes.lisp): width 8/16/32, reflected (:lsb) and non-reflected (:msb),
# guest memory and arrays against standard "123456789" and edge-case vectors; evaluated and lowered (both print the same)
set(lib_crc ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/crc.lisp)
xspe_eval_test(lib_crc ${lib_crc} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_crc lib_crc ${lib_crc})
# Lowered native hardware AES-CTR execution (core:aes-counter-plan -> <build>/gen/aesctrpl.lisp): runs the emitted
# host DEFINSN kernel on the host CPU and verifies bit-exactness against software aes-ctr-sw across AES-128/192/256,
# unaligned/partial buffers, 32/64/128-bit counter wraparound, sequential IV continuity, and runtime feature fallback.
include(${PROJECT_SOURCE_DIR}/cmake/aesctr.cmake)
if(XSPE_AESCTR_PLANS)
    set(lib_aesctr_hw_files ${XSPE_CORE} ${XSPE_LIB})
    set(_aes_at -1)
    set(_aes_idx 0)
    foreach(_f IN LISTS lib_aesctr_hw_files)
        if(_f MATCHES "/core/crypto/aes-modes\\.lisp$")
            set(_aes_at ${_aes_idx})
            break()
        endif()
        math(EXPR _aes_idx "${_aes_idx} + 1")
    endforeach()
    if(_aes_at GREATER_EQUAL 0)
        set(lib_aesctr_hw_dyn_files ${lib_aesctr_hw_files})
        list(INSERT lib_aesctr_hw_files ${_aes_at} ${XSPE_AESCTR_PLANS})
        list(INSERT lib_aesctr_hw_dyn_files ${_aes_at} ${XSPE_AESCTR_PLANS_DYN})
    endif()
    xspe_lower_run(lower_lib_aesctr_hw lib_aesctr_hw NO_ECL ${lib_aesctr_hw_files} ${CMAKE_CURRENT_LIST_DIR}/aesctr_hw_run.lisp)
    xspe_lower_run(lower_lib_aesctr_dyn lib_aesctr_dyn GOLDEN ${XSPE_GOLDEN_DIR}/lower_lib_aesctr_hw.out NO_ECL ${lib_aesctr_hw_dyn_files} ${CMAKE_CURRENT_LIST_DIR}/aesctr_hw_run.lisp)
endif()
# Lowered native stitched single-pass AES-GCM execution (core:aes-gcm-plan -> <build>/gen/aesgcmpl.lisp):
# runs the emitted host DEFINSN stitched kernels and verifies bit-exactness against NIST SP 800-38D vectors
# and software AES-GCM across 0..540B, unaligned offsets, 2 MiB + odd tail, AAD, non-96b IV, and tamper checks.
include(${PROJECT_SOURCE_DIR}/cmake/aesgcm.cmake)
if(XSPE_AESGCM_PLANS)
    set(lib_aesgcm_files ${XSPE_CORE} ${XSPE_LIB})
    set(_gcm_at -1)
    set(_gcm_idx 0)
    foreach(_f IN LISTS lib_aesgcm_files)
        if(_f MATCHES "/core/crypto/aes-gcm\\.lisp$")
            set(_gcm_at ${_gcm_idx})
            break()
        endif()
        math(EXPR _gcm_idx "${_gcm_idx} + 1")
    endforeach()
    if(_gcm_at GREATER_EQUAL 0)
        list(INSERT lib_aesgcm_files ${_gcm_at} ${XSPE_AESGCM_PLANS})
    endif()
    xspe_lower_run(lower_lib_aesgcm lib_aesgcm NO_ECL ${lib_aesgcm_files} ${CMAKE_CURRENT_LIST_DIR}/aesgcm_run.lisp)
endif()
# The decompressors lowered to C, on streams built here: DEFLATE's matches and literal runs, its 15-bit codes and its
# refusals, a 1 MiB zlib round trip, XXH64 by lengths, a Zstandard frame of four Huffman streams and sequences
xspe_lower_run(lower_lib_decomp_run lib_decomp_run NO_ECL ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/decomp_run.lisp)
# The kernels that are written in steps (src/core/step.lisp: SHA-256, SHA-1) as a kit has them, on this machine's CPU with the
# instructions that the build found for it: published vectors, each length to 300, each kernel against its text, 2 MiB in pieces
include(${PROJECT_SOURCE_DIR}/cmake/steps.cmake)
set(lib_steps_files ${XSPE_CORE} ${XSPE_BUILD_MODEL_LISP} ${XSPE_LIB})
xspe_insert_step_plans(lib_steps_files)
if(XSPE_STEP_PLANS)
    set(lib_steps_resolutes RESOLUTES unix,step)
    if(WIN32)
        set(lib_steps_resolutes RESOLUTES win32,step)
    endif()
endif()
xspe_lower_run(lower_lib_steps lib_steps NO_ECL ${lib_steps_files} ${CMAKE_CURRENT_LIST_DIR}/steps_run.lisp ${lib_steps_resolutes})
# The FidelityFX upscaler's CPU passes (src/lib/fxup.lisp, the Xbox HLE's generic dispatch) on hand-built images: a
# 1x1 and a flat 2x2 upscale with a jitter, RCAS of a flat image and at sharpness 0, FNV-1a; evaluated and lowered
# (both print the same)
set(lib_fxup ${XSPE_CORE} ${XSPE_LIB} ${PROJECT_SOURCE_DIR}/src/lib/fxup.lisp ${CMAKE_CURRENT_LIST_DIR}/fxup.lisp)
xspe_eval_test(lib_fxup ${lib_fxup} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_fxup lib_fxup ${lib_fxup})
# The Zstandard decoder (src/lib/zstd.lisp) on frames of zstd 1.5.7 and frames written by hand (each frame's size
# and SHA-256 held to its content's), XXH64 against xxh64sum's answers, and its refusals; evaluated and lowered
# (both print the same)
set(lib_zstd_frames ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/zstdframes.lisp)
set(lib_zstd ${lib_zstd_frames} ${CMAKE_CURRENT_LIST_DIR}/zstd.lisp)
xspe_eval_test(lib_zstd ${lib_zstd} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_zstd lib_zstd ${lib_zstd})
# The same decoder on 106240 damaged frames: each is unpacked or refused, and none traps. Lowered alone, for speed
xspe_lower_run(lower_lib_zstdfuzz lib_zstdfuzz ${lib_zstd_frames} ${CMAKE_CURRENT_LIST_DIR}/zstdfuzz.lisp)
# Children beside the program (src/lib/hosts.lisp, host-child-start and on): what two print at once, their ends, one that
# is stopped with what it started, and one that does not start. Lowered alone: the reference has no children. On Windows
# the shell is the one of a Git or an MSYS2 that is there
find_program(XSPE_TEST_SH sh PATHS "C:/Program Files/Git/usr/bin")
if(XSPE_TEST_SH)
    xspe_lower_run(lower_lib_child lib_child ${XSPE_CORE} ${XSPE_LIB}
        ${PROJECT_SOURCE_DIR}/src/run/package.lisp ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp
        ${CMAKE_CURRENT_LIST_DIR}/child.lisp NO_ECL ARGS ${XSPE_TEST_SH})
endif()
# A child whose path and words have letters outside ASCII: this program again, copied into a folder of such a name
xspe_lower_run(lower_lib_childwords lib_childwords ${XSPE_CORE} ${XSPE_LIB}
    ${PROJECT_SOURCE_DIR}/src/run/package.lisp ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp
    ${CMAKE_CURRENT_LIST_DIR}/childwords.lisp NO_ECL)
# The keys-file reader every machine's keys files go through (src/lib/keyfile.lisp): a key found by its name in a
# made-up text, the names' and the values' forms it takes and refuses; evaluated and lowered (both print the same)
set(lib_keyfile ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/keyfile.lisp)
xspe_eval_test(lib_keyfile ${lib_keyfile} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_keyfile lib_keyfile ${lib_keyfile})
# The TrueType reader (src/lib/truetype.lisp) on a font the test makes: characters to glyphs, widths, and pictures whose
# coverage is told by hand; what it refuses, and a file cut short; evaluated and lowered (both print the same)
set(lib_truetype ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/truetype.lisp)
xspe_eval_test(lib_truetype ${lib_truetype} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_truetype lib_truetype ${lib_truetype})
# Decompression edge-case suite (inflate, adler32, zstd flat/wide, gdeflate): overlapping distances 1..7,
# non-overlapping 8..64, multi-block bit-buffer rewind, deep 14-bit Huffman slow path, canaries and refusals.
set(lib_decomp_edge ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/decomp_edge.lisp)
xspe_eval_test(lib_decomp_edge ${lib_decomp_edge} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_decomp_edge lib_decomp_edge ${lib_decomp_edge})
# EBCDIC code page 037 and Latin-1 (src/lib/ebcdic.lisp): the tables against each other and characters of the code
# page; evaluated and lowered (both print the same)
set(lib_ebcdic ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/ebcdic.lisp)
xspe_eval_test(lib_ebcdic ${lib_ebcdic} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_ebcdic lib_ebcdic ${lib_ebcdic})
# lib's DEFLATE compression (src/lib/deflate.lisp): inputs compressed and inflated back by lib's own inflate, from
# nothing to 64 KiB, literals, overlapping and far matches, and a room too small; evaluated and lowered
set(lib_deflate ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/deflate.lisp)
xspe_eval_test(lib_deflate ${lib_deflate} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_deflate lib_deflate ${lib_deflate})
# lib's GDeflate tile decoder (src/lib/gdeflate.lisp): tile streams built here by an encoder that follows the reader's
# lane order (one stored block, two tiles of stored blocks, a fixed block with a deferred match) and three refusals
# (a magic, a truncated header, a room too small); evaluated and lowered (both print the same)
set(lib_gdeflate ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/gdeflate.lisp)
xspe_eval_test(lib_gdeflate ${lib_gdeflate} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_gdeflate lib_gdeflate ${lib_gdeflate})
# Guest memory bulk helpers (src/lib/util.lisp): guest-zero across 0..4 MiB with unaligned offsets and canaries,
# guest-move across 8x8 unaligned pairs and forward/backward overlaps (shifts 1..64), le16/le32, SWAR cstr-len
# (lowered: also before a page with no memory), upcase8/bytes-equal-ci, path-name-start, and stage-alloc; evaluated and lowered (both print the same).
set(lib_guestmem ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/guestmem.lisp)
xspe_eval_test(lib_guestmem ${lib_guestmem} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_guestmem lib_guestmem ${lib_guestmem})
# the Mii (src/lib/mii/db.lisp): the database's first Mii in the 3DS's form, held field by field to 3dbrew's table
# and its CRC-16 to one computed bit by bit, a Mii already in the 3DS's colours kept as it is; evaluated and lowered
set(lib_mii ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MII} ${CMAKE_CURRENT_LIST_DIR}/mii/db.lisp)
xspe_eval_test(lib_mii ${lib_mii} ${CMAKE_CURRENT_LIST_DIR}/mii/run.lisp)
xspe_lower_run(lower_lib_mii lib_mii ${lib_mii})
# the MiiModel's six files (src/lib/mii/file.lisp) against the layout the SDK reads: the console's part list, each
# part's stream inflated, the textures' sizes and the shapes' attributes; lowered only (evaluated, minutes)
xspe_lower_run(lower_lib_miimodel lib_miimodel ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MII} ${CMAKE_CURRENT_LIST_DIR}/mii/model.lisp)
# the 3DS's Mii data archive (src/lib/mii/cfl.lisp) read back as the face library's layout says: its RomFS, the
# sections, items, meshes and textures; lowered only
xspe_lower_run(lower_lib_miicfl lib_miicfl ${XSPE_CORE} ${XSPE_LIB} ${XSPE_MII} ${CMAKE_CURRENT_LIST_DIR}/mii/cfl.lisp)
# Host files written (src/lib/hosts.lisp's HOST-FILE-CREATE and HOST-FILE-WRITE): at offsets, past the end, read
# back, made again, and the refusals; evaluated (the reference store) and lowered (the unix resolute, a real file)
set(lib_hostfile ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/hostfile.lisp)
xspe_eval_test(lib_hostfile ${lib_hostfile} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_hostfile lib_hostfile ${lib_hostfile})
# the unix resolute's fs errors said: a root it cannot make (and its mounts), and a host errno no guest code has
xspe_lower_run(lower_lib_fsroot lib_fsroot NO_ECL ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/fsroot.lisp
    ARGS --fs-root /dev/null/xspe-root)
xspe_lower_run(lower_lib_fslong lib_fslong NO_ECL ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/fslong.lisp
    ARGS --fs-root ${CMAKE_CURRENT_BINARY_DIR}/fslong)
# The XDVDFS reader (src/lib/xdvdfs.lisp) on an XISO the test makes: lookups by name and path, the refusals, the
# preorder walk, the reads, an image that is not one.
xspe_eval_test(lib_xdvdfs ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/xdvdfs.lisp)
# the Opus decoder's own (src/lib/opus)
include(${CMAKE_CURRENT_LIST_DIR}/opus/tests.cmake)
# The network state (src/lib/net.lisp) on its loop backend: the refusals of an open, streams on 127.0.0.1 and ::1,
# datagrams with their sender, the options and their kinds, the timeval checks, the poll set, the address classes,
# every id taken; evaluated and lowered (both print the same). On `off': each open is ENETDOWN.
set(lib_net ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/net.lisp)
xspe_eval_test(lib_net ${lib_net} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_net lib_net ${lib_net})
xspe_eval_test(lib_net_off ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/netoff.lisp ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
# The host backend's glue (src/lib/nethost.lisp) in a build with net-host (netbld.lisp, right after core), on the
# reference bodies of its HOST-NET- functions (the loopback stack): the addresses in and out, IPv4 and IPv6, the
# tick and what it wakes, lan's reach, what is said once, the reset of each host socket at a state's load
# The unified Lisp host sockets layer (src/hostisa/netbody.lisp) on the host's 127.0.0.1 and ::1 alone, in a
# build with the host's network: datagrams, a stream, a refused connect, the poll, the errors, and the host's interface
if(XSPE_NET_HOST_ON)
    include(${PROJECT_SOURCE_DIR}/cmake/hostos.cmake)
    set(lib_nh_lisp ${XSPE_CORE} ${XSPE_LIB} ${PROJECT_SOURCE_DIR}/src/hostisa/body.lisp)
    if(WIN32)
        set(_nh_mode wsapoll)
        set(_nh_res win32)
    else()
        set(_nh_mode sockets)
        set(_nh_res unix)
    endif()
    set(_nh_hostos ${CMAKE_CURRENT_BINARY_DIR}/nethost_${_nh_mode}_hostos.lisp)
    xspe_write_hostos(${_nh_hostos} "${_nh_mode}")
    set(_nh_c ${CMAKE_CURRENT_BINARY_DIR}/nethost_${_nh_mode}.c)
    add_custom_command(OUTPUT ${_nh_c}
        COMMAND $<TARGET_FILE:ctil> --emit ${_nh_c} -R ${_nh_res} --prefix ${XSPE_PREFIX}
            ${lib_nh_lisp} ${_nh_hostos} ${PROJECT_SOURCE_DIR}/src/hostisa/netbody.lisp
            ${CMAKE_CURRENT_LIST_DIR}/nethost_entry.lisp
        DEPENDS ctil ${lib_nh_lisp} ${_nh_hostos} ${PROJECT_SOURCE_DIR}/src/hostisa/netbody.lisp
            ${CMAKE_CURRENT_LIST_DIR}/nethost_entry.lisp
        COMMENT "ctil: lowering Lisp host sockets (${_nh_mode}) for lib_net_host"
        VERBATIM)
    add_executable(lib_net_host ${CMAKE_CURRENT_LIST_DIR}/nethost.c ${_nh_c})
    if(WIN32)
        target_link_libraries(lib_net_host PRIVATE ws2_32 iphlpapi)
    endif()
    target_compile_definitions(lib_net_host PRIVATE CTIL_PREFIX=${XSPE_PREFIX})
    target_include_directories(lib_net_host PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32)
    add_test(NAME lib_net_host COMMAND lib_net_host)
    set_tests_properties(lib_net_host PROPERTIES TIMEOUT 60)
    # the same checks on netbody.lisp's io_uring_raw poll when this host can run it
    if(NOT WIN32)
        if(CMAKE_SYSTEM_NAME STREQUAL "Linux" AND (NOT DEFINED XSPE_HOST_AVAIL_XSPE_NET_HOST_io_uring_raw
                OR XSPE_HOST_AVAIL_XSPE_NET_HOST_io_uring_raw))
            set(_nh_u_hostos ${CMAKE_CURRENT_BINARY_DIR}/nethost_uring_hostos.lisp)
            xspe_write_hostos(${_nh_u_hostos} "io_uring_raw")
            set(_nh_u_c ${CMAKE_CURRENT_BINARY_DIR}/nethost_uring.c)
            add_custom_command(OUTPUT ${_nh_u_c}
                COMMAND $<TARGET_FILE:ctil> --emit ${_nh_u_c} -R unix --prefix ${XSPE_PREFIX}
                    ${lib_nh_lisp} ${_nh_u_hostos} ${PROJECT_SOURCE_DIR}/src/hostisa/netbody.lisp
                    ${CMAKE_CURRENT_LIST_DIR}/nethost_entry.lisp
                DEPENDS ctil ${lib_nh_lisp} ${_nh_u_hostos} ${PROJECT_SOURCE_DIR}/src/hostisa/netbody.lisp
                    ${CMAKE_CURRENT_LIST_DIR}/nethost_entry.lisp
                COMMENT "ctil: lowering Lisp host sockets (io_uring_raw) for lib_net_host_io_uring_raw"
                VERBATIM)
            add_executable(lib_net_host_io_uring_raw ${CMAKE_CURRENT_LIST_DIR}/nethost.c ${_nh_u_c})
            target_compile_definitions(lib_net_host_io_uring_raw PRIVATE CTIL_PREFIX=${XSPE_PREFIX})
            target_include_directories(lib_net_host_io_uring_raw PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
                ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
            add_test(NAME lib_net_host_io_uring_raw COMMAND lib_net_host_io_uring_raw)
            set_tests_properties(lib_net_host_io_uring_raw PROPERTIES TIMEOUT 60)
        endif()
    endif()
endif()
# The file host's reads (tools/ctil/resolute/unix/filerd.h) in each form that this host can run: pread, mmap, and
# io_uring by its raw system calls (XSPE_FILE_HOST's rows, each available or not as configure found it)
if(NOT WIN32 AND XSPE_PLATFORM STREQUAL "unix")
    foreach(fh pread mmap io_uring_raw)
        if(NOT fh MATCHES "^io_uring" OR (CMAKE_SYSTEM_NAME STREQUAL "Linux" AND (NOT DEFINED
                XSPE_HOST_AVAIL_XSPE_FILE_HOST_${fh} OR XSPE_HOST_AVAIL_XSPE_FILE_HOST_${fh})))
            string(TOUPPER ${fh} fh_u)
            add_executable(lib_filerd_${fh} ${CMAKE_CURRENT_LIST_DIR}/filerd.c)
            target_compile_definitions(lib_filerd_${fh} PRIVATE CTIL_FILE_${fh_u})
            target_include_directories(lib_filerd_${fh} PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
            target_link_libraries(lib_filerd_${fh} PRIVATE Threads::Threads)
            # a folder each: they write files of the same names, and run at the same time
            file(MAKE_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}/filerd_${fh})
            add_test(NAME lib_filerd_${fh} COMMAND lib_filerd_${fh} ${CMAKE_CURRENT_BINARY_DIR}/filerd_${fh})
            set_tests_properties(lib_filerd_${fh} PROPERTIES TIMEOUT 30)
        endif()
    endforeach()
endif()
# Multi-threaded concurrent filerd_batch test (win32/filerd.h and unix/filerd.h)
if(WIN32)
    foreach(fh pread mmap iocp)
        string(TOUPPER ${fh} fh_u)
        add_executable(lib_filerd_mt_${fh} ${CMAKE_CURRENT_LIST_DIR}/filerd_mt.c)
        target_compile_definitions(lib_filerd_mt_${fh} PRIVATE CTIL_FILE_${fh_u})
        target_include_directories(lib_filerd_mt_${fh} PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32)
        file(MAKE_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}/filerd_mt_${fh})
        add_test(NAME lib_filerd_mt_${fh} COMMAND lib_filerd_mt_${fh} ${CMAKE_CURRENT_BINARY_DIR}/filerd_mt_${fh})
        set_tests_properties(lib_filerd_mt_${fh} PROPERTIES TIMEOUT 30)
    endforeach()
elseif(XSPE_PLATFORM STREQUAL "unix")
    foreach(fh pread mmap io_uring_raw)
        if(NOT fh MATCHES "^io_uring" OR (CMAKE_SYSTEM_NAME STREQUAL "Linux" AND (NOT DEFINED
                XSPE_HOST_AVAIL_XSPE_FILE_HOST_${fh} OR XSPE_HOST_AVAIL_XSPE_FILE_HOST_${fh})))
            string(TOUPPER ${fh} fh_u)
            add_executable(lib_filerd_mt_${fh} ${CMAKE_CURRENT_LIST_DIR}/filerd_mt.c)
            target_compile_definitions(lib_filerd_mt_${fh} PRIVATE CTIL_FILE_${fh_u})
            target_include_directories(lib_filerd_mt_${fh} PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
            target_link_libraries(lib_filerd_mt_${fh} PRIVATE Threads::Threads)
            file(MAKE_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}/filerd_mt_${fh})
            add_test(NAME lib_filerd_mt_${fh} COMMAND lib_filerd_mt_${fh} ${CMAKE_CURRENT_BINARY_DIR}/filerd_mt_${fh})
            set_tests_properties(lib_filerd_mt_${fh} PROPERTIES TIMEOUT 30)
        endif()
    endforeach()
endif()
# Zero-copy COW mapping under CTIL_FILE_MMAP (unix/filerd.h on Unix, win32/filerd.h on Windows)
if(WIN32 OR XSPE_PLATFORM STREQUAL "unix")
    add_executable(lib_filerd_cow ${CMAKE_CURRENT_LIST_DIR}/filerd_cow.c)
    target_compile_definitions(lib_filerd_cow PRIVATE CTIL_FILE_MMAP)
    if(WIN32)
        target_include_directories(lib_filerd_cow PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32)
    else()
        target_include_directories(lib_filerd_cow PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
        target_link_libraries(lib_filerd_cow PRIVATE Threads::Threads)
    endif()
    add_test(NAME lib_filerd_cow COMMAND lib_filerd_cow ${CMAKE_CURRENT_BINARY_DIR})
    set_tests_properties(lib_filerd_cow PROPERTIES TIMEOUT 30)
    # Lazy fault-handler page-transform & OS-evictable pages (tools/ctil/resolute/common/filerd_xform.h)
    add_executable(lib_filerd_xform ${CMAKE_CURRENT_LIST_DIR}/filerd_xform.c)
    target_include_directories(lib_filerd_xform PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common)
    if(NOT WIN32)
        target_link_libraries(lib_filerd_xform PRIVATE Threads::Threads)
    endif()
    add_test(NAME lib_filerd_xform COMMAND lib_filerd_xform ${CMAKE_CURRENT_BINARY_DIR})
    set_tests_properties(lib_filerd_xform PROPERTIES TIMEOUT 30)
    # OS dirty-page tracking: Win32 GetWriteWatch + portable Unix fallback (tools/ctil/resolute/common/writewatch.h)
    add_executable(lib_writewatch ${CMAKE_CURRENT_LIST_DIR}/writewatch.c)
    target_include_directories(lib_writewatch PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common)
    add_test(NAME lib_writewatch COMMAND lib_writewatch)
    set_tests_properties(lib_writewatch PROPERTIES TIMEOUT 30)
endif()
# The write watch of wide memory (tools/ctil/resolute/common/wmem_watch.h) by itself: its words are 8 bytes, and 4 on a
# processor with no atomic access to 8, for which it is built as an i486's
if(NOT MSVC)
    foreach(t lib_wmem_watch lib_wmem_watch_i486)
        if(t STREQUAL "lib_wmem_watch" OR XSPE_HAVE_I486)
            add_executable(${t} ${CMAKE_CURRENT_LIST_DIR}/wmem_watch.c)
            target_include_directories(${t} PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common)
            target_compile_options(${t} PRIVATE -std=c99 -Wall -Wextra -Werror)
            if(t STREQUAL "lib_wmem_watch_i486")
                target_compile_options(${t} PRIVATE -m32 -march=i486)
                target_link_options(${t} PRIVATE -m32)
            endif()
            add_test(NAME ${t} COMMAND ${t})
            set_tests_properties(${t} PROPERTIES TIMEOUT 30)
        endif()
    endforeach()
endif()
xspe_eval_test(lib_net_ref ${XSPE_CORE} ${CMAKE_CURRENT_LIST_DIR}/netbld.lisp ${XSPE_LIB}
    ${CMAKE_CURRENT_LIST_DIR}/netref.lisp ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
# the flattened devicetree's own (src/lib/fdt, tools/fdt)
include(${CMAKE_CURRENT_LIST_DIR}/fdt/tests.cmake)
# ACPI tables and AML (src/lib/acpi), and the tools of tools/acpi
include(${CMAKE_CURRENT_LIST_DIR}/acpi/tests.cmake)
# The audio state's ring (src/lib/audout.lisp) in each sample format the host may choose (s16le, s16be, s8, u8),
# each sample checked against its rule; a host that paces the machine (a card) waited for, nothing dropped
xspe_eval_test(lib_audout ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/audout.lisp)
# the same in a build whose host keeps the ring itself (audio-store: each frame by HOST-AUDIO-STORE into the period
# HOST-AUDIO-BEGIN took), in a build with no wait (audio-free, XSPE_AUDIO_PACE=free), and in a build with no device
# host (audio-none, XSPE_AUDIO_HOST=none, which still opens --audio-out's file): the build model first
foreach(b store free none)
    xspe_eval_test(lib_audout_${b} ${XSPE_CORE} ${CMAKE_CURRENT_LIST_DIR}/aud${b}.lisp ${XSPE_LIB}
        ${CMAKE_CURRENT_LIST_DIR}/audout.lisp)
endforeach()
# what a test of a guest pad's solve loads after the machine (tests/lib/hidprove.lisp: the prover, then
# HID-CHECK-PAD); lib's tests come before every machine's. The prover comes with all of isel's core, never from a
# list of its own: PROVE-SAME calls the matcher's SIMP, and what else it calls is isel's to say
set(XSPE_HID_PROVE ${XSPE_ISEL_CORE} ${CMAKE_CURRENT_LIST_DIR}/hidprove.lisp)
# a handheld's one player holds any of the host's pads, and a machine of several players does not mix them (hidone.c)
foreach(one 0 1)
    add_executable(hid_players_${one} ${CMAKE_CURRENT_LIST_DIR}/hidone.c)
    target_compile_definitions(hid_players_${one} PRIVATE CTIL_INPUT_EXTERN)
    if(one)
        target_compile_definitions(hid_players_${one} PRIVATE CTIL_HID_ONE_PLAYER)
    endif()
    target_include_directories(hid_players_${one} PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common)
    add_test(NAME hid_players_${one} COMMAND hid_players_${one})
endforeach()
# the sdl3 input back end's latency (hidlat.c, docs/hid.md "Latency"): a virtual gamepad of SDL's own, its button
# changed 2000 times, each seen by the guest's first read after it, and a slot with no device read without a pump
# each time (the exit status says both); the times printed (label bench)
if(XSPE_SDL3_INCLUDE AND XSPE_SDL3_LIBRARY)
    set(hid_rt ${PROJECT_SOURCE_DIR}/tools/ctil/resolute)
    add_executable(hid_latency_sdl3 ${CMAKE_CURRENT_LIST_DIR}/hidlat.c ${hid_rt}/sdl3/hidsdl.c ${hid_rt}/sdl3/sdl3.c)
    target_compile_definitions(hid_latency_sdl3 PRIVATE CTIL_INPUT_SDL3 CTIL_INPUT_EXTERN CTIL_SDL3_NO_VULKAN)
    target_include_directories(hid_latency_sdl3 PRIVATE ${hid_rt}/common ${hid_rt}/sdl3 ${XSPE_SDL3_INCLUDE})
    target_link_libraries(hid_latency_sdl3 PRIVATE ${XSPE_SDL3_LIBRARY})
    # a static SDL 3 (one built from source, as where none is installed) needs the C library's math
    find_library(XSPE_LIBM m)
    if(XSPE_LIBM)
        target_link_libraries(hid_latency_sdl3 PRIVATE ${XSPE_LIBM})
    endif()
    add_test(NAME hid_latency_sdl3 COMMAND hid_latency_sdl3 2000)
    set_tests_properties(hid_latency_sdl3 PROPERTIES LABELS bench ENVIRONMENT "SDL_VIDEODRIVER=dummy")
    if(WIN32)
        add_executable(hid_win32_sdl3_winraw ${CMAKE_CURRENT_LIST_DIR}/hidlat.c
            ${hid_rt}/sdl3/hidsdl.c ${hid_rt}/win32/hidraw.c)
        target_compile_definitions(hid_win32_sdl3_winraw PRIVATE CTIL_INPUT_SDL3 CTIL_WINRAW_KB CTIL_INPUT_EXTERN)
        target_include_directories(hid_win32_sdl3_winraw PRIVATE ${hid_rt}/common ${hid_rt}/sdl3 ${hid_rt}/win32 ${XSPE_SDL3_INCLUDE})
        target_link_libraries(hid_win32_sdl3_winraw PRIVATE ${XSPE_SDL3_LIBRARY} user32)
        add_test(NAME hid_win32_sdl3_winraw COMMAND hid_win32_sdl3_winraw 200)
        set_tests_properties(hid_win32_sdl3_winraw PROPERTIES
            ENVIRONMENT "SDL_JOYSTICK_HIDAPI=0;SDL_JOYSTICK_RAWINPUT=0;SDL_JOYSTICK_WGI=0;SDL_JOYSTICK_DIRECTINPUT=0;SDL_JOYSTICK_XINPUT=0"
            PASS_REGULAR_EXPRESSION "queued: 0 changes")
    endif()
endif()
# the abstract HID state (src/lib/hid.lisp): the solver's assignment against brute force, pads solved, their
# transforms proved by SAT (hidprove.lisp), the reference's sample through them
xspe_eval_test(lib_hid ${XSPE_CORE} ${XSPE_LIB} ${XSPE_HID_PROVE}
    ${CMAKE_CURRENT_LIST_DIR}/hid.lisp)
# a PC gameport's axis from its time (src/lib/hid.lisp HID-GAMEPORT-AXIS), and the same cases through the dos back
# end's C (hid.h ctil_hid_gameport_axis): one golden for both
xspe_eval_test(lib_hidgame ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/hidgame.lisp)
add_executable(lib_hidgame_c ${CMAKE_CURRENT_LIST_DIR}/hidgame.c)
target_include_directories(lib_hidgame_c PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common)
add_test(NAME lib_hidgame_c COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:lib_hidgame_c> -DMODE= -DINPUT=
    -DEXPECTED=${XSPE_GOLDEN_DIR}/lib_hidgame.out -DGOT=lib_hidgame_c -P ${xspe_tests}/golden.cmake)
# the dos input back end's lazy PIT-tick keyboard stamping (tools/ctil/resolute/dos/hiddos.c)
add_executable(lib_hiddos_c ${CMAKE_CURRENT_LIST_DIR}/hiddos.c)
target_include_directories(lib_hiddos_c PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
    ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/hid ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/dos)
add_test(NAME lib_hiddos_c COMMAND lib_hiddos_c)
# the Windows rawinput back ends (tools/ctil/resolute/win32/hidraw.c, hidxinput.c):
# rawinput alone, rawinput_hid, rawinput_hid_xinput, direct-linked rawinput_xinput, and dynamic-DLL rawinput_xinput_dll
if(WIN32)
    set(hid_win32_inc ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/hid ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32)

    add_executable(hid_win32_rawinput ${CMAKE_CURRENT_LIST_DIR}/hidwin32.c)
    target_include_directories(hid_win32_rawinput PRIVATE ${hid_win32_inc})
    target_compile_definitions(hid_win32_rawinput PRIVATE TEST_RAW_ONLY CTIL_INPUT_RAWINPUT)
    target_compile_options(hid_win32_rawinput PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
    target_link_libraries(hid_win32_rawinput PRIVATE user32)
    add_test(NAME hid_win32_rawinput COMMAND hid_win32_rawinput)

    add_executable(hid_win32_rawinput_hid ${CMAKE_CURRENT_LIST_DIR}/hidwin32.c)
    target_include_directories(hid_win32_rawinput_hid PRIVATE ${hid_win32_inc})
    target_compile_definitions(hid_win32_rawinput_hid PRIVATE TEST_RAWINPUT_HID CTIL_INPUT_RAWINPUT CTIL_RAWINPUT_HID)
    target_compile_options(hid_win32_rawinput_hid PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
    target_link_libraries(hid_win32_rawinput_hid PRIVATE user32 hid)
    add_test(NAME hid_win32_rawinput_hid COMMAND hid_win32_rawinput_hid)

    add_executable(hid_win32_rawinput_hid_xinput ${CMAKE_CURRENT_LIST_DIR}/hidwin32.c)
    target_include_directories(hid_win32_rawinput_hid_xinput PRIVATE ${hid_win32_inc})
    target_compile_definitions(hid_win32_rawinput_hid_xinput PRIVATE TEST_RAWINPUT_HID_XINPUT CTIL_INPUT_RAWINPUT
        CTIL_RAWINPUT_HID CTIL_XINPUT CTIL_XINPUT_DLL)
    target_compile_options(hid_win32_rawinput_hid_xinput PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
    target_link_libraries(hid_win32_rawinput_hid_xinput PRIVATE user32 hid)
    add_test(NAME hid_win32_rawinput_hid_xinput COMMAND hid_win32_rawinput_hid_xinput)

    if(XSPE_XINPUT_LIB)
        add_executable(hid_win32_xinput ${CMAKE_CURRENT_LIST_DIR}/hidwin32.c
            ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32/hidraw.c
            ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32/hidxinput.c)
        target_include_directories(hid_win32_xinput PRIVATE ${hid_win32_inc})
        target_compile_definitions(hid_win32_xinput PRIVATE TEST_LINK_XINPUT CTIL_PREFIX=t_ CTIL_INPUT_EXTERN CTIL_INPUT_RAWINPUT
            CTIL_XINPUT)
        target_compile_options(hid_win32_xinput PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
        target_link_libraries(hid_win32_xinput PRIVATE user32 ${XSPE_XINPUT_LIB})
        add_test(NAME hid_win32_xinput COMMAND hid_win32_xinput)
    endif()

    add_executable(hid_win32_xinput_dll ${CMAKE_CURRENT_LIST_DIR}/hidwin32.c)
    target_include_directories(hid_win32_xinput_dll PRIVATE ${hid_win32_inc})
    target_compile_definitions(hid_win32_xinput_dll PRIVATE CTIL_INPUT_RAWINPUT CTIL_XINPUT CTIL_XINPUT_DLL)
    target_compile_options(hid_win32_xinput_dll PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
    target_link_libraries(hid_win32_xinput_dll PRIVATE user32)
    add_test(NAME hid_win32_xinput_dll COMMAND hid_win32_xinput_dll)
endif()
# the macOS Cocoa input back end (tools/ctil/resolute/hid/hidcoc.c, hidmac.h, hidpad.h):
# pure C99 unit tests runnable on every host (keyboard, per-side modifiers, focus loss, pointer, and iokit pad composition)
if(NOT XSPE_PLATFORM STREQUAL "dos" AND NOT XSPE_PLATFORM STREQUAL "lv2" AND NOT XSPE_PLATFORM STREQUAL "horizon")
    set(hid_cocoa_inc ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/hid ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/window)

    add_executable(hid_cocoa ${CMAKE_CURRENT_LIST_DIR}/hidcoc.c
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/hid/hidcoc.c)
    target_include_directories(hid_cocoa PRIVATE ${hid_cocoa_inc})
    target_compile_definitions(hid_cocoa PRIVATE CTIL_COCOA_INPUT)
    target_compile_options(hid_cocoa PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
    add_test(NAME hid_cocoa COMMAND hid_cocoa)

    add_executable(hid_cocoa_iokit ${CMAKE_CURRENT_LIST_DIR}/hidcoc.c
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/hid/hidcoc.c)
    target_include_directories(hid_cocoa_iokit PRIVATE ${hid_cocoa_inc})
    target_compile_definitions(hid_cocoa_iokit PRIVATE CTIL_COCOA_INPUT CTIL_IOKIT_PADS_ONLY)
    target_compile_options(hid_cocoa_iokit PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
    add_test(NAME hid_cocoa_iokit COMMAND hid_cocoa_iokit)
endif()
# the Linux hidraw back end (tools/ctil/resolute/unix/hidraw.c): HIDIOCGRDESC report-descriptor parsing,
# DualSense / Switch Pro / boot keyboard reports, epoll and io_uring watches, and pads-only composition
if(CMAKE_SYSTEM_NAME STREQUAL "Linux" AND XSPE_HAVE_HIDRAW)
    set(hid_linux_inc ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/hid ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)

    add_executable(hid_linux_hidraw_epoll ${CMAKE_CURRENT_LIST_DIR}/hidlinux.c)
    target_include_directories(hid_linux_hidraw_epoll PRIVATE ${hid_linux_inc})
    target_compile_options(hid_linux_hidraw_epoll PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
    add_test(NAME hid_linux_hidraw_epoll COMMAND hid_linux_hidraw_epoll)

    add_executable(hid_linux_hidraw_pads ${CMAKE_CURRENT_LIST_DIR}/hidlinux.c)
    target_include_directories(hid_linux_hidraw_pads PRIVATE ${hid_linux_inc})
    target_compile_definitions(hid_linux_hidraw_pads PRIVATE CTIL_HIDRAW_PADS_ONLY)
    target_compile_options(hid_linux_hidraw_pads PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
    add_test(NAME hid_linux_hidraw_pads COMMAND hid_linux_hidraw_pads)

    # a pad whose hidraw node doesn't open, read through its event node: the two files as x11_raw_hidraw's and
    # wayland_raw_hidraw's kits link them (CTIL_HIDRAW_EVDEV), on a folder of devices
    add_executable(hid_linux_padnode ${CMAKE_CURRENT_LIST_DIR}/padnode.c
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/hidraw.c ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/evdev.c)
    target_include_directories(hid_linux_padnode PRIVATE ${hid_linux_inc})
    target_compile_definitions(hid_linux_padnode PRIVATE CTIL_PREFIX=t_ CTIL_HIDRAW_PADS_ONLY CTIL_HIDRAW_EVDEV)
    target_compile_options(hid_linux_padnode PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
    add_test(NAME hid_linux_padnode COMMAND hid_linux_padnode)

    if(NOT DEFINED XSPE_HOST_AVAIL_XSPE_WAIT_HOST_io_uring OR XSPE_HOST_AVAIL_XSPE_WAIT_HOST_io_uring)
        add_executable(hid_linux_hidraw_iouring ${CMAKE_CURRENT_LIST_DIR}/hidlinux.c)
        target_include_directories(hid_linux_hidraw_iouring PRIVATE ${hid_linux_inc})
        target_compile_definitions(hid_linux_hidraw_iouring PRIVATE CTIL_WAIT_IO_URING)
        target_compile_options(hid_linux_hidraw_iouring PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
        add_test(NAME hid_linux_hidraw_iouring COMMAND hid_linux_hidraw_iouring)
    endif()
endif()
# the dos back end's set-1 table (tools/ctil/resolute/dos/hidset1.h, committed) made again from src/dev/input/ps2's
# (tools/isagen/set1.lisp) and required to be the same
list(JOIN XSPE_CORE "|" hid_core)
list(JOIN XSPE_LIB "|" hid_lib)
add_test(NAME lib_hidset1 COMMAND ${CMAKE_COMMAND}
    "-DCMD=${CMAKE_COMMAND};-DCTIL=$<TARGET_FILE:ctil>;-DCTIL_OPTS=@${xspe_ctil_optdir}/lib_hidset1.rsp;-DINPUT=${hid_core}|${hid_lib}|${PROJECT_SOURCE_DIR}/src/dev/dev/package.lisp|${PROJECT_SOURCE_DIR}/src/dev/dev/dev.lisp|${XSPE_CORE_DEVREG}|${XSPE_CORE_COMMANDS}|${PROJECT_SOURCE_DIR}/src/dev/input/ps2/package.lisp|${PROJECT_SOURCE_DIR}/src/dev/input/ps2/ps2.lisp|${PROJECT_SOURCE_DIR}/tools/isagen/set1.lisp;-DOUT=@OUT@;-P;${PROJECT_SOURCE_DIR}/tools/isagen/buildgen.cmake"
    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/hidset1/hidset1.h -DREF=${PROJECT_SOURCE_DIR}/tools/ctil/resolute/dos/hidset1.h
    -P ${xspe_tests}/regenfile.cmake)
# the keyboard-as-pad table the back ends read (tools/ctil/resolute/hid/hidkeypad.h, committed) solved again
# (tools/isagen/keypad.lisp) and required to be the same: the baked table is the solver's
add_test(NAME lib_hidkeypad COMMAND ${CMAKE_COMMAND}
    "-DCMD=${CMAKE_COMMAND};-DCTIL=$<TARGET_FILE:ctil>;-DCTIL_OPTS=@${xspe_ctil_optdir}/lib_hidkeypad.rsp;-DINPUT=${hid_core}|${hid_lib}|${PROJECT_SOURCE_DIR}/tools/isagen/keypad.lisp;-DOUT=@OUT@;-P;${PROJECT_SOURCE_DIR}/tools/isagen/buildgen.cmake"
    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/hidkeypad/hidkeypad.h -DREF=${PROJECT_SOURCE_DIR}/tools/ctil/resolute/hid/hidkeypad.h
    -P ${xspe_tests}/regenfile.cmake)
# the keyboard as a pad solved from the keys' places (src/lib/hidkeys.lisp), against the table the back ends had by hand before
xspe_eval_test(lib_hidkeys ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/hidkeys.lisp)
# the synth host (src/lib/synth.lisp, synchip.lisp) on each chip a build may be for (XSPE_AUDIO_HOST): the
# build model's switches from a small file before LIB
foreach(chip opl2 opl3 spkr)
    xspe_eval_test(lib_synth_${chip} ${XSPE_CORE} ${CMAKE_CURRENT_LIST_DIR}/aud${chip}.lisp ${XSPE_LIB}
        ${CMAKE_CURRENT_LIST_DIR}/synth.lisp)
endforeach()
# the chip's pitch and level tables proved against its law by SAT (tests/lib/synprove.lisp, src/isel/prove.lisp)
foreach(chip opl2 opl3 spkr)
    xspe_eval_test(lib_synprove_${chip} ${XSPE_CORE} ${CMAKE_CURRENT_LIST_DIR}/aud${chip}.lisp ${XSPE_LIB}
        ${XSPE_ISEL_CORE} ${CMAKE_CURRENT_LIST_DIR}/synprove.lisp)
endforeach()
# run-until-frame-end (src/lib/sched.lisp): frame completion, insn/frame limits, and preserving fault/exit stop codes;
# define-event-slots: what a handler that runs late finds in *NOW*, the cycle it was due or the one reached
xspe_eval_test(lib_sched ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/sched.lisp)
# a machine's sound with no room for its block in the staging area (src/lib/sound.lisp): said, and nothing is written
xspe_eval_test(lib_sound_full ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/soundcatch.lisp
    ${CMAKE_CURRENT_LIST_DIR}/soundfull.lisp)
# LIB:LIB-SOUND-OUT :STREAM unit (src/lib/sound.lisp) + CORE:CONCPLAN across desktop/2core/1core/dos/lv2
set(lib_sound_stream_sched)
foreach(f package hosts table hooks conc wait run host)
    list(APPEND lib_sound_stream_sched ${PROJECT_SOURCE_DIR}/src/core/sched/${f}.lisp)
endforeach()
xspe_eval_test(lib_sound_stream ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/core/cputopo.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/package.lisp ${XSPE_CORE_GRV} ${PROJECT_SOURCE_DIR}/src/isel/hostisa.lisp
    ${PROJECT_SOURCE_DIR}/src/hostisa/cpu.lisp
    ${PROJECT_SOURCE_DIR}/src/hostisa/platform/unix.lisp
    ${PROJECT_SOURCE_DIR}/src/hostisa/platform/dos.lisp
    ${PROJECT_SOURCE_DIR}/src/hostisa/platform/lv2.lisp
    ${PROJECT_SOURCE_DIR}/src/hostisa/conc.lisp
    ${PROJECT_SOURCE_DIR}/tests/core/unitwinbuild.lisp ${XSPE_LIB} ${lib_sound_stream_sched}
    ${XSPE_CORE_DEVREG} ${XSPE_CORE_UNIT} ${XSPE_CORE_UNIT_WINDOWS}
    ${CMAKE_CURRENT_LIST_DIR}/soundstream.lisp)
# arch-neutral periodic runtime profiling counters (src/lib/prof.lisp)
xspe_eval_test(lib_prof ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/prof.lisp)
# vtable symbol overlap/alias checking and prefix-max early-exit backward scan (src/lib/rttisym.lisp)
set(lib_rttisym ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/rttisym.lisp)
xspe_eval_test(lib_rttisym ${lib_rttisym} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_rttisym lib_rttisym ${lib_rttisym})
# declarative opt-in subsystem time buckets (--stats-time, src/lib/timebuck.lisp): evaluated
set(lib_timebuck ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/timebuck.lisp)
xspe_eval_test(lib_timebuck ${lib_timebuck})
# Optimized texfmt, surface (standard-tile + 64B x 8 GOB), and picture paths: bit-exact parity, evaluated and lowered
set(lib_texfmt_opt ${XSPE_CORE} ${XSPE_CORE_CODEC} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/texfmt_opt.lisp)
xspe_eval_test(lib_texfmt_opt ${lib_texfmt_opt} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_texfmt_opt lib_texfmt_opt ${lib_texfmt_opt})
# LZMA1 (xz), FLAC (flac), ECMA-130 CD ECC and CHD CRC-16: evaluated and lowered to C
set(lib_chdcodec ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/chdcodec.lisp)
xspe_eval_test(lib_chdcodec ${lib_chdcodec} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_chdcodec lib_chdcodec ${lib_chdcodec})
# MAME CHD v3/v4/v5 reader (src/lib/chd.lisp) and ISO 9660 over CHD (src/lib/iso.lisp)
xspe_eval_test(lib_chd ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/chd.lisp)
# Multi-track optical disc reader (src/lib/cdisc.lisp): CUE/BIN, PREGAP, raw/user/audio sector reads, evaluated and lowered
set(lib_cdisc ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/cdisc.lisp)
xspe_eval_test(lib_cdisc ${lib_cdisc} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_cdisc lib_cdisc ${lib_cdisc})
# the Vorbis decoder and the Ogg demultiplexer (src/lib/vorbis, src/lib/ogg.lisp)
include(${CMAKE_CURRENT_LIST_DIR}/vorbis/tests.cmake)
# <string.h> as src/lib/libc declares it, on 6-bit characters and 18-bit addresses (libc6bnd.lisp): the declarations
# name no character's width; evaluated and lowered
set(lib_libc6 ${XSPE_CORE} ${XSPE_LIB} ${PROJECT_SOURCE_DIR}/src/lib/libc/package.lisp
    ${PROJECT_SOURCE_DIR}/src/lib/libc/form.lisp ${CMAKE_CURRENT_LIST_DIR}/libc6bnd.lisp
    ${PROJECT_SOURCE_DIR}/src/lib/libc/string.lisp ${PROJECT_SOURCE_DIR}/src/lib/libc/posix.lisp
    ${CMAKE_CURRENT_LIST_DIR}/libc6.lisp)
xspe_eval_test(lib_libc6 ${lib_libc6})
xspe_lower_run(lower_lib_libc6 lib_libc6 ${lib_libc6})
# the declarations of the C++ library (src/lib/libcxx) under its checker, and planted faults it must refuse. Data
# read when a compiler is built: no run-time code, so no lowered run
include(${PROJECT_SOURCE_DIR}/src/lib/libcxx/files.cmake)
xspe_eval_test(lib_libcxx ${XSPE_CORE} ${XSPE_LIBCXX} ${CMAKE_CURRENT_LIST_DIR}/libcxx.lisp)
