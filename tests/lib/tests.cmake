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
# The Zstandard decoder (src/lib/zstd.lisp) on frames of zstd 1.5.7 and frames written by hand (each frame's size
# and SHA-256 held to its content's), XXH64 against xxh64sum's answers, and its refusals; evaluated and lowered
# (both print the same)
set(lib_zstd ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/zstd.lisp)
xspe_eval_test(lib_zstd ${lib_zstd} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_zstd lib_zstd ${lib_zstd})
# The keys-file reader every machine's keys files go through (src/lib/keyfile.lisp): a key found by its name in a
# made-up text, the names' and the values' forms it takes and refuses; evaluated and lowered (both print the same)
set(lib_keyfile ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/keyfile.lisp)
xspe_eval_test(lib_keyfile ${lib_keyfile} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_keyfile lib_keyfile ${lib_keyfile})
# lib's DEFLATE compression (src/lib/deflate.lisp): inputs compressed and inflated back by lib's own inflate, from
# nothing to 64 KiB, literals, overlapping and far matches, and a room too small; evaluated and lowered
set(lib_deflate ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/deflate.lisp)
xspe_eval_test(lib_deflate ${lib_deflate} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_run(lower_lib_deflate lib_deflate ${lib_deflate})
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
xspe_lower_run(lower_lib_fsroot lib_fsroot NO_ECL ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/fsroot.lisp)
set_tests_properties(lower_lib_fsroot PROPERTIES ENVIRONMENT "${XSPE_ENV_PREFIX}_FS_ROOT=/dev/null/xspe-root")
xspe_lower_run(lower_lib_fslong lib_fslong NO_ECL ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/fslong.lisp)
set_tests_properties(lower_lib_fslong PROPERTIES ENVIRONMENT "${XSPE_ENV_PREFIX}_FS_ROOT=${CMAKE_CURRENT_BINARY_DIR}/fslong")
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
# The resolute's host functions (tools/ctil/resolute/unix/net.c, win32/net.c on Windows) on the host's 127.0.0.1
# and ::1 alone, in a build with the host's network: datagrams, a stream, a refused connect, the poll, the errors,
# and the form of the host's interface
if(XSPE_NET_HOST_ON)
    if(WIN32)
        add_executable(lib_net_host ${CMAKE_CURRENT_LIST_DIR}/nethost.c ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32/net.c)
        target_link_libraries(lib_net_host PRIVATE ws2_32 iphlpapi)
    else()
        add_executable(lib_net_host ${CMAKE_CURRENT_LIST_DIR}/nethost.c ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/net.c)
    endif()
    target_compile_definitions(lib_net_host PRIVATE CTIL_PREFIX=${XSPE_PREFIX})
    target_include_directories(lib_net_host PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
    add_test(NAME lib_net_host COMMAND lib_net_host)
    set_tests_properties(lib_net_host PROPERTIES TIMEOUT 60)
    # the same checks on each poll of unix/netpoll.h that this host can run: io_uring by its system calls, and by
    # liburing (XSPE_NET_HOST's rows, each available or not as configure found it)
    if(NOT WIN32)
        foreach(nh io_uring_raw io_uring_lib)
            # io_uring is Linux only (cmake/switch.cmake sets the row OFF on another system)
            if(CMAKE_SYSTEM_NAME STREQUAL "Linux" AND (NOT DEFINED XSPE_HOST_AVAIL_XSPE_NET_HOST_${nh}
                    OR XSPE_HOST_AVAIL_XSPE_NET_HOST_${nh}))
                string(TOUPPER ${nh} nh_u)
                add_executable(lib_net_host_${nh} ${CMAKE_CURRENT_LIST_DIR}/nethost.c
                    ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/net.c)
                target_compile_definitions(lib_net_host_${nh} PRIVATE CTIL_PREFIX=${XSPE_PREFIX} CTIL_NET_${nh_u})
                target_include_directories(lib_net_host_${nh} PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
                    ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
                if(nh STREQUAL "io_uring_lib")
                    target_include_directories(lib_net_host_${nh} PRIVATE ${XSPE_LIBURING_INCLUDE_DIRS})
                    target_link_libraries(lib_net_host_${nh} PRIVATE ${XSPE_LIBURING_LINK_LIBRARIES})
                endif()
                add_test(NAME lib_net_host_${nh} COMMAND lib_net_host_${nh})
                set_tests_properties(lib_net_host_${nh} PROPERTIES TIMEOUT 60)
            endif()
        endforeach()
    endif()
endif()
# The file host's reads (tools/ctil/resolute/unix/filerd.h) in each form that this host can run: pread, mmap, and
# io_uring by its system calls and by liburing (XSPE_FILE_HOST's rows, each available or not as configure found it)
if(NOT WIN32 AND XSPE_PLATFORM STREQUAL "unix")
    foreach(fh pread mmap io_uring_raw io_uring_lib)
        if(NOT fh MATCHES "^io_uring" OR (CMAKE_SYSTEM_NAME STREQUAL "Linux" AND (NOT DEFINED
                XSPE_HOST_AVAIL_XSPE_FILE_HOST_${fh} OR XSPE_HOST_AVAIL_XSPE_FILE_HOST_${fh})))
            string(TOUPPER ${fh} fh_u)
            add_executable(lib_filerd_${fh} ${CMAKE_CURRENT_LIST_DIR}/filerd.c)
            target_compile_definitions(lib_filerd_${fh} PRIVATE CTIL_FILE_${fh_u})
            target_include_directories(lib_filerd_${fh} PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
            if(fh STREQUAL "io_uring_lib")
                target_include_directories(lib_filerd_${fh} PRIVATE ${XSPE_LIBURING_INCLUDE_DIRS})
                target_link_libraries(lib_filerd_${fh} PRIVATE ${XSPE_LIBURING_LINK_LIBRARIES})
            endif()
            add_test(NAME lib_filerd_${fh} COMMAND lib_filerd_${fh} ${CMAKE_CURRENT_BINARY_DIR})
            set_tests_properties(lib_filerd_${fh} PROPERTIES TIMEOUT 30)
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
# HOST-AUDIO-BEGIN took), and in a build with no wait (audio-free, XSPE_AUDIO_PACE=free): the build model first
foreach(b store free)
    xspe_eval_test(lib_audout_${b} ${XSPE_CORE} ${CMAKE_CURRENT_LIST_DIR}/aud${b}.lisp ${XSPE_LIB}
        ${CMAKE_CURRENT_LIST_DIR}/audout.lisp)
endforeach()
# what a test of a guest pad's solve loads after the machine (tests/lib/hidprove.lisp: the prover, then
# HID-CHECK-PAD); lib's tests come before every machine's
set(XSPE_HID_PROVE ${PROJECT_SOURCE_DIR}/src/isel/package.lisp ${PROJECT_SOURCE_DIR}/src/isel/satcore.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/fexact.lisp ${PROJECT_SOURCE_DIR}/src/isel/prove.lisp
    ${CMAKE_CURRENT_LIST_DIR}/hidprove.lisp)
# the sdl3 input back end's latency (hidlat.c, docs/hid.md "Latency"): a virtual gamepad of SDL's own, its button
# changed 2000 times, each seen by the guest's first read after it; the times printed (label bench)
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
    set_tests_properties(hid_latency_sdl3 PROPERTIES LABELS bench ENVIRONMENT "SDL_VIDEODRIVER=dummy"
        PASS_REGULAR_EXPRESSION "queued: 0 changes")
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
# rawinput alone, direct-linked rawinput_xinput, and dynamic-DLL rawinput_xinput_dll
if(WIN32)
    set(hid_win32_inc ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/hid ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32)

    add_executable(hid_win32_rawinput ${CMAKE_CURRENT_LIST_DIR}/hidwin32.c)
    target_include_directories(hid_win32_rawinput PRIVATE ${hid_win32_inc})
    target_compile_definitions(hid_win32_rawinput PRIVATE TEST_RAW_ONLY)
    target_compile_options(hid_win32_rawinput PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
    target_link_libraries(hid_win32_rawinput PRIVATE user32)
    add_test(NAME hid_win32_rawinput COMMAND hid_win32_rawinput)

    if(XSPE_XINPUT_LIB)
        add_executable(hid_win32_xinput ${CMAKE_CURRENT_LIST_DIR}/hidwin32.c
            ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32/hidraw.c
            ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32/hidxinput.c)
        target_include_directories(hid_win32_xinput PRIVATE ${hid_win32_inc})
        target_compile_definitions(hid_win32_xinput PRIVATE TEST_LINK_XINPUT CTIL_PREFIX=t_ CTIL_INPUT_EXTERN CTIL_XINPUT)
        target_compile_options(hid_win32_xinput PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
        target_link_libraries(hid_win32_xinput PRIVATE user32 ${XSPE_XINPUT_LIB})
        add_test(NAME hid_win32_xinput COMMAND hid_win32_xinput)
    endif()

    add_executable(hid_win32_xinput_dll ${CMAKE_CURRENT_LIST_DIR}/hidwin32.c)
    target_include_directories(hid_win32_xinput_dll PRIVATE ${hid_win32_inc})
    target_compile_definitions(hid_win32_xinput_dll PRIVATE CTIL_XINPUT CTIL_XINPUT_DLL)
    target_compile_options(hid_win32_xinput_dll PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
    target_link_libraries(hid_win32_xinput_dll PRIVATE user32)
    add_test(NAME hid_win32_xinput_dll COMMAND hid_win32_xinput_dll)
endif()
# the dos back end's set-1 table (tools/ctil/resolute/dos/hidset1.h, committed) made again from src/dev/input/ps2's
# (tools/isagen/set1.lisp) and required to be the same
list(JOIN XSPE_CORE "|" hid_core)
list(JOIN XSPE_LIB "|" hid_lib)
add_test(NAME lib_hidset1 COMMAND ${CMAKE_COMMAND}
    "-DCMD=${CMAKE_COMMAND};-DCTIL=$<TARGET_FILE:ctil>;-DCTIL_OPTS=@${xspe_ctil_optdir}/lib_hidset1.rsp;-DINPUT=${hid_core}|${hid_lib}|${PROJECT_SOURCE_DIR}/src/dev/dev/package.lisp|${PROJECT_SOURCE_DIR}/src/dev/dev/dev.lisp|${PROJECT_SOURCE_DIR}/src/dev/input/ps2/package.lisp|${PROJECT_SOURCE_DIR}/src/dev/input/ps2/ps2.lisp|${PROJECT_SOURCE_DIR}/tools/isagen/set1.lisp;-DOUT=@OUT@;-P;${PROJECT_SOURCE_DIR}/tools/isagen/buildgen.cmake"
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
        ${PROJECT_SOURCE_DIR}/src/isel/package.lisp ${PROJECT_SOURCE_DIR}/src/isel/satcore.lisp
        ${PROJECT_SOURCE_DIR}/src/isel/fexact.lisp ${PROJECT_SOURCE_DIR}/src/isel/prove.lisp
        ${CMAKE_CURRENT_LIST_DIR}/synprove.lisp)
endforeach()
# run-until-frame-end (src/lib/sched.lisp): frame completion, insn/frame limits, and preserving fault/exit stop codes
xspe_eval_test(lib_sched ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/sched.lisp)
