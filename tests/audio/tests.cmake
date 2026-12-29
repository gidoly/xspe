# SPDX-License-Identifier: GPL-3.0-or-later
# The audio state's output stage on two hosts (docs/audio.md, "Cross-verification"): audio_xvgen runs the reference
# host's rules on a signal of our own and keeps each stream's hash (its golden) and its frames in the test folder;
# audio_xverify_<rule> converts the same signal with SDL 3's resampler (tests/audio/xverify.c, no device) and
# compares, within the floor that the two hosts' rules agree to: SINC (the rule SDL's windowed sinc lowers) to
# 55 dB, the others to what their own error allows; audio_xverify_identity: SDL at equal rates gives the frames
# unchanged, as every rule does.
set(audio_t ${CMAKE_CURRENT_LIST_DIR})
add_executable(audio_bsd ${audio_t}/bsd.c)
target_include_directories(audio_bsd PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
add_test(NAME audio_bsd COMMAND audio_bsd)
# Shared WSOLA time-stretcher (tools/ctil/resolute/common/audstretch.h): 1.0x bit-identical passthrough, 0.5x and
# 0.2x smooth pitch-preserving stretch into an offscreen WAV sink, transitions, long-stall fade, and SPSC threads.
add_executable(audio_stretch ${audio_t}/stretch.c)
target_include_directories(audio_stretch PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common)
target_link_libraries(audio_stretch PRIVATE m Threads::Threads)
add_test(NAME audio_stretch COMMAND audio_stretch ${CMAKE_CURRENT_BINARY_DIR})
xspe_eval_test(audio_xvgen ${XSPE_CORE} ${audio_t}/xvgen.lisp)
set_tests_properties(audio_xvgen PROPERTIES FIXTURES_SETUP audio_xv)
if(XSPE_SDL3_INCLUDE AND XSPE_SDL3_LIBRARY)
    add_executable(audio_xverify ${audio_t}/xverify.c)
    target_include_directories(audio_xverify PRIVATE ${XSPE_SDL3_INCLUDE})
    target_link_libraries(audio_xverify PRIVATE ${XSPE_SDL3_LIBRARY} m)
    # rule, rate, the rule's delay in input frames, the floor in dB
    foreach(c "hold;48000;0;12" "nearest;48000;1;16" "linear;48000;1;30" "linear;32000;1;30" "gauss-spu;48000;2;25"
              "sinc;48000;4;55" "sinc;32000;4;55")
        list(GET c 0 rule)
        list(GET c 1 rate)
        list(GET c 2 delay)
        list(GET c 3 floor)
        add_test(NAME audio_xverify_${rule}_${rate}
            COMMAND audio_xverify check xv-in.raw 44100 ${rate} ${delay} xv-${rule}-${rate}.raw 4 ${floor})
        set_tests_properties(audio_xverify_${rule}_${rate} PROPERTIES FIXTURES_REQUIRED audio_xv)
    endforeach()
    add_test(NAME audio_xverify_identity COMMAND audio_xverify check xv-in.raw 44100 44100 0 xv-in.raw 0 0 1)
    set_tests_properties(audio_xverify_identity PROPERTIES FIXTURES_REQUIRED audio_xv)
endif()
# The OSS host's device (tools/ctil/resolute/unix/oss.c; docs/audio.md, "Hosts"), with no kit (tests/audio/oss.c):
# audio_oss_refuse: /dev/null is no OSS device, and the open says so; audio_oss_probe: what the default device
# grants and whether its buffer maps, the device never started (no sound); audio_oss_play: 300 ms of SILENCE through
# XSPE_TEST_OSS_DEV, the ring mapped and then written, paced by the device: the latency measured, the driver's feeder
# chain, and an underrun made on purpose counted. A device that is not there, or busy, skips (77).
if(XSPE_HAVE_OSS)
    set(XSPE_TEST_OSS_DEV "" CACHE STRING "an OSS device the audio tests may play SILENCE through, for under a second (e.g. /dev/dsp2); empty: those tests skip")
    add_executable(audio_oss ${audio_t}/oss.c ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/oss.c)
    target_include_directories(audio_oss PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
    target_compile_definitions(audio_oss PRIVATE CTIL_HAVE_OSS)
    if(CMAKE_SYSTEM_NAME STREQUAL "FreeBSD" AND EXISTS /usr/include/sys/sndstat.h)
        # /dev/sndstat's channels (FreeBSD's libnv, in the base system): the device's own buffer and feeder chain
        target_compile_definitions(audio_oss PRIVATE XSPE_HAVE_SNDSTAT)
        target_link_libraries(audio_oss PRIVATE nv)
    endif()
    add_test(NAME audio_oss_refuse COMMAND audio_oss refuse /dev/null)
    set_tests_properties(audio_oss_refuse PROPERTIES PASS_REGULAR_EXPRESSION "/dev/null: refused: SNDCTL_DSP_GETCAPS")
    add_test(NAME audio_oss_probe COMMAND audio_oss probe /dev/dsp)
    set_tests_properties(audio_oss_probe PROPERTIES SKIP_RETURN_CODE 77 PASS_REGULAR_EXPRESSION "mmap: (yes|no)")
    foreach(how map write)
        add_test(NAME audio_oss_play_${how} COMMAND audio_oss play "${XSPE_TEST_OSS_DEV}" 300 ${how})
        set_tests_properties(audio_oss_play_${how} PROPERTIES SKIP_RETURN_CODE 77 RUN_SERIAL ON)
    endforeach()
endif()
# The other device hosts (tools/ctil/resolute/unix/alsa.c, pulse.c, pipewire.c; docs/audio.md, "Hosts"), each with
# no kit (tests/audio/pcm.c built with the host's define), wherever its library is usable, whatever the build's own
# XSPE_AUDIO_HOST: audio_<host>_refuse, a device that is not there refused with its reason; audio_<host>_probe,
# what the default grants (never started: no sound); audio_<host>_play_<period>x<periods>, a second of SILENCE
# through the device (ALSA: XSPE_TEST_ALSA_DEV; the servers: their default sink), paced by it: the pace against
# the clock, the latency measured, an underrun made on purpose counted. No server, no device: skipped (77).
set(XSPE_TEST_ALSA_DEV "" CACHE STRING "an ALSA PCM the audio tests may play SILENCE through, for a second (e.g. oss:/dev/dsp2 on FreeBSD, hw:1 on Linux); empty: those tests skip")
foreach(h "alsa;ALSA;nosuchpcm;snd_pcm_open" "pulse;PULSE;xspe-no-such-sink;(the stream|pa_context_connect)"
          "audio4;AUDIO4;/dev/null;audio"
          "sndio;SNDIO;invalid/0;sio_open"
          "pipewire;PIPEWIRE;;"
          "coreaudio;COREAUDIO;xspe-no-such-device;CoreAudio")
    list(GET h 0 name)
    list(GET h 1 v)
    list(GET h 2 bad)
    list(GET h 3 why)
    # the host is available: pkg-config finds its library and it compiles and links for the target
    # (cmake/switch.cmake, xspe_lib_usable); in a cross build the build machine's library does not count
    if(name STREQUAL "coreaudio" AND NOT CMAKE_SYSTEM_NAME STREQUAL "Darwin")
        continue()
    endif()
    if(DEFINED XSPE_HOST_AVAIL_XSPE_AUDIO_HOST_${name} AND NOT XSPE_HOST_AVAIL_XSPE_AUDIO_HOST_${name})
        continue()
    endif()
    if(NOT name STREQUAL "coreaudio" AND NOT XSPE_HOST_AVAIL_XSPE_AUDIO_HOST_${name})
        continue()
    endif()
    set(audio_src "${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/${name}.c")
    if(name STREQUAL "coreaudio")
        set(audio_src "${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/coreaud.c")
    endif()
    add_executable(audio_${name} ${audio_t}/pcm.c ${audio_src})
    target_include_directories(audio_${name} PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
    target_compile_definitions(audio_${name} PRIVATE CTIL_AUDIO_${v})
    if(name STREQUAL "sndio")
        target_link_libraries(audio_${name} PRIVATE ${xspe_sndio_lib})
        if(XSPE_HAVE_SIO_ONXRUN)
            target_compile_definitions(audio_${name} PRIVATE CTIL_HAVE_SIO_ONXRUN)
        endif()
    elseif(name STREQUAL "coreaudio")
        target_link_libraries(audio_${name} PRIVATE "-framework AudioToolbox" "-framework CoreAudio"
            "-framework CoreFoundation")
    elseif(NOT name STREQUAL "audio4")
        target_link_libraries(audio_${name} PRIVATE PkgConfig::XSPE_PC_${v})
    endif()
    if(bad)
        # PipeWire has none: a target that is not there leaves the stream to the session manager's default
        add_test(NAME audio_${name}_refuse COMMAND audio_${name} refuse ${bad})
        set_tests_properties(audio_${name}_refuse PROPERTIES PASS_REGULAR_EXPRESSION "${bad}: refused: ${why}")
    endif()
    add_test(NAME audio_${name}_probe COMMAND audio_${name} probe -)
    set_tests_properties(audio_${name}_probe PROPERTIES SKIP_RETURN_CODE 77 SKIP_REGULAR_EXPRESSION "skipped" PASS_REGULAR_EXPRESSION "granted")
    if(name STREQUAL "alsa")
        set(dev "${XSPE_TEST_ALSA_DEV}")
    else()
        set(dev -)
    endif()
    foreach(p "256;4" "128;4")
        list(GET p 0 period)
        list(GET p 1 periods)
        if(dev)
            add_test(NAME audio_${name}_play_${period}x${periods}
                COMMAND audio_${name} play "${dev}" 1000 ${period} ${periods})
        else()
            add_test(NAME audio_${name}_play_${period}x${periods}
                COMMAND ${CMAKE_COMMAND} -E echo "no device: XSPE_TEST_ALSA_DEV is not set: skipped")
        endif()
        set_tests_properties(audio_${name}_play_${period}x${periods} PROPERTIES SKIP_RETURN_CODE 77 RUN_SERIAL ON SKIP_REGULAR_EXPRESSION "skipped"
            PASS_REGULAR_EXPRESSION "pace: .*latency: .*underrun on purpose: [1-9]")
    endforeach()
endforeach()
# The ASIO host (tools/ctil/resolute/win32/asio.c; docs/audio.md, "ASIO"), with no kit, on a unix host through wine:
# tests/audio/asio.c and an ASIO driver of our own, tests/audio/asiostub.c (a COM in-process server: one class a
# sample type, its buffers played into a file on a timer), built as x86-64 Windows binaries by winegcc.
# audio_asio_build builds them (the host compiled for Windows). With XSPE_TEST_ASIO_WINEPREFIX (a wine prefix of
# its own: made by wine at the first run, about 600 MB, minutes): audio_asio_register registers the stub
# (regsvr32), audio_asio_list finds its drivers in HKLM\SOFTWARE\ASIO, audio_asio_refuse names them when the one
# asked is not there, audio_asio_play_<type> writes 300 periods of a signal into the driver's buffers in each sample
# type, paced by the switches, and compares what the driver played; _mono on one output, _noready with no
# outputReady, _reset with a kAsioResetRequest at the 50th switch, _stall with a driver that stops switching.
find_program(XSPE_WINEGCC winegcc)
find_program(XSPE_WINE wine)
set(XSPE_TEST_ASIO_WINEPREFIX "" CACHE PATH "a wine prefix of its own that the ASIO host's tests register their stub driver in (e.g. ~/.cache/asio/prefix); empty: only audio_asio_build")
if(XSPE_WINEGCC AND NOT WIN32)
    set(asio_bin ${CMAKE_BINARY_DIR}/tests/audio-asio)
    set(asio_rt ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32)
    set(asio_cflags -b x86_64-windows -std=c99 -Wall -Wextra -O2 -I${asio_rt})
    add_custom_command(OUTPUT ${asio_bin}/asio.exe
        COMMAND ${CMAKE_COMMAND} -E make_directory ${asio_bin}
        COMMAND ${XSPE_WINEGCC} ${asio_cflags} -o ${asio_bin}/asio.exe ${audio_t}/asio.c ${asio_rt}/asio.c
            -lole32 -ladvapi32 -luser32
        DEPENDS ${audio_t}/asio.c ${asio_rt}/asio.c ${asio_rt}/asio.h ${asio_rt}/asioput.h VERBATIM)
    add_custom_command(OUTPUT ${asio_bin}/asiostub.dll
        COMMAND ${CMAKE_COMMAND} -E make_directory ${asio_bin}
        COMMAND ${XSPE_WINEGCC} ${asio_cflags} -shared -o ${asio_bin}/asiostub.dll ${audio_t}/asiostub.c
            ${audio_t}/asiostub.def -lole32 -ladvapi32 -luuid
        DEPENDS ${audio_t}/asiostub.c ${audio_t}/asiostub.def ${asio_rt}/asio.h ${asio_rt}/asioput.h VERBATIM)
    add_custom_target(audio_asio_win DEPENDS ${asio_bin}/asio.exe ${asio_bin}/asiostub.dll)
    add_test(NAME audio_asio_build COMMAND ${CMAKE_COMMAND} --build ${CMAKE_BINARY_DIR} --target audio_asio_win)
    set_tests_properties(audio_asio_build PROPERTIES FIXTURES_SETUP audio_asio_bin)
    if(XSPE_WINE AND XSPE_TEST_ASIO_WINEPREFIX)
        set(asio_env WINEPREFIX=${XSPE_TEST_ASIO_WINEPREFIX} WINEDEBUG=-all "WINEDLLOVERRIDES=mscoree,mshtml="
            DISPLAY= ASIOSTUB_OUT=Z:${asio_bin}/out.raw)
        add_test(NAME audio_asio_register COMMAND ${CMAKE_COMMAND} -E env ${asio_env}
            ${XSPE_WINE} regsvr32 /s ${asio_bin}/asiostub.dll)
        set_tests_properties(audio_asio_register PROPERTIES FIXTURES_REQUIRED audio_asio_bin
            FIXTURES_SETUP audio_asio RUN_SERIAL ON TIMEOUT 900)
        add_test(NAME audio_asio_list COMMAND ${CMAKE_COMMAND} -E env ${asio_env} ${XSPE_WINE} ${asio_bin}/asio.exe list)
        set_tests_properties(audio_asio_list PROPERTIES PASS_REGULAR_EXPRESSION "xspe stub Int32LSB\n")
        add_test(NAME audio_asio_refuse COMMAND ${CMAKE_COMMAND} -E env ${asio_env}
            ${XSPE_WINE} ${asio_bin}/asio.exe refuse "no such driver")
        set_tests_properties(audio_asio_refuse PROPERTIES
            PASS_REGULAR_EXPRESSION "refused: no ASIO driver named \"no such driver\"[;] there are: .*\"xspe stub Int16LSB\"")
        set(asio_play ${asio_bin}/asio.exe play)
        foreach(c "Int16LSB" "Int24LSB" "Int32LSB" "Float32LSB" "Int32LSB24" "Float64LSB"
                  "Int32LSB;mono;ASIOSTUB_CHANNELS=1" "Int32LSB;noready;ASIOSTUB_READY=0"
                  "Int32LSB;reset;ASIOSTUB_RESET=50" "Int32LSB;stall;ASIOSTUB_STALL=100")
            list(GET c 0 type)
            set(name ${type})
            set(extra)
            list(LENGTH c n)
            if(n GREATER 1)
                list(GET c 1 name)
                list(GET c 2 extra)
            endif()
            add_test(NAME audio_asio_play_${name} COMMAND ${CMAKE_COMMAND} -E env ${asio_env} ${extra}
                ${XSPE_WINE} ${asio_play} "xspe stub ${type}" 300 1024 Z:${asio_bin}/out.raw)
            set_tests_properties(audio_asio_play_${name} PROPERTIES RUN_SERIAL ON TIMEOUT 120)
        endforeach()
        set_tests_properties(audio_asio_play_stall PROPERTIES
            PASS_REGULAR_EXPRESSION "stalled: xspe stub Int32LSB: no buffer switch for 1000 ms")
        set_tests_properties(audio_asio_play_reset PROPERTIES PASS_REGULAR_EXPRESSION "reset: opened again.*played [1-9]")
        foreach(t audio_asio_list audio_asio_refuse)
            set_tests_properties(${t} PROPERTIES FIXTURES_REQUIRED audio_asio)
        endforeach()
        # the mixer lowered with the win32 resolute and this host, against the unix ring (tests/audio/asiokit.py)
        find_package(Python3 COMPONENTS Interpreter)
        if(Python3_FOUND)
            add_test(NAME audio_asio_kit COMMAND ${Python3_EXECUTABLE} ${audio_t}/asiokit.py $<TARGET_FILE:ctil>
                "${CMAKE_C_COMPILER}" ${PROJECT_SOURCE_DIR}/tools/ctil/resolute ${asio_bin}/kit ${XSPE_WINEGCC}
                ${XSPE_WINE} ${XSPE_TEST_ASIO_WINEPREFIX} ${XSPE_CORE} ${XSPE_LIB} ${audio_t}/asiokit.lisp)
            set_tests_properties(audio_asio_kit PROPERTIES FIXTURES_REQUIRED audio_asio RUN_SERIAL ON TIMEOUT 600)
        endif()
        foreach(t Int16LSB Int24LSB Int32LSB Float32LSB Int32LSB24 Float64LSB mono noready reset stall)
            set_tests_properties(audio_asio_play_${t} PROPERTIES FIXTURES_REQUIRED audio_asio)
        endforeach()
    endif()
endif()
# Windows direct-buffer audio hosts (wasapi_low, wasapi_excl, ks_raw, waveout; tools/ctil/resolute/win32/),
# compiled standalone with no kit and no SDL 3: unit tests (format store + bad-device refusal) always run;
# probe and short silence play tests skip cleanly (77) on headless hosts or busy exclusive endpoints.
if(WIN32)
    set(winaud_rt ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32)
    foreach(wh "wasapi_low;WASAPI_LOW;ole32;avrt" "wasapi_excl;WASAPI_EXCL;ole32;avrt"
               "ks_raw;KS_RAW;ksuser;setupapi" "waveout;WAVEOUT;winmm;")
        list(GET wh 0 wname)
        list(GET wh 1 wdef)
        list(GET wh 2 wlib1)
        list(GET wh 3 wlib2)
        add_executable(audio_${wname} ${audio_t}/winaud.c ${winaud_rt}/${wname}.c)
        target_include_directories(audio_${wname} PRIVATE ${winaud_rt})
        target_compile_definitions(audio_${wname} PRIVATE CTIL_AUDIO_${wdef})
        target_link_libraries(audio_${wname} PRIVATE ${wlib1})
        if(wlib2)
            target_link_libraries(audio_${wname} PRIVATE ${wlib2})
        endif()
        add_test(NAME audio_${wname}_unit COMMAND audio_${wname} unit)
        set_tests_properties(audio_${wname}_unit PROPERTIES PASS_REGULAR_EXPRESSION "${wname} unit: OK")
        add_test(NAME audio_${wname}_probe COMMAND audio_${wname} probe)
        set_tests_properties(audio_${wname}_probe PROPERTIES SKIP_RETURN_CODE 77 PASS_REGULAR_EXPRESSION "granted")
    endforeach()
    add_executable(audio_wasapi_wait ${audio_t}/wasapi_wait.c ${winaud_rt}/wasapi.c)
    target_include_directories(audio_wasapi_wait PRIVATE ${winaud_rt} ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common)
    target_link_libraries(audio_wasapi_wait PRIVATE ole32)
    add_test(NAME audio_wasapi_wait_unit COMMAND audio_wasapi_wait)
    set_tests_properties(audio_wasapi_wait_unit PROPERTIES PASS_REGULAR_EXPRESSION "wasapi_wait unit: OK")
endif()
