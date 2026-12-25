# SPDX-License-Identifier: GPL-3.0-or-later
# End-to-end Windows x86-64 verification of building and running the a2600 kit by xcc + cbcaot alone (#4410 Step 4):
# 1. Configure an inner a2600 tree (sw/none/no-SDL3) and generate kit.c + headers/plans with ${CTIL}.
# 2. Compile kit.c + win32.c + media.c + screen.c with ${XCC} -t x86_64-win64 (no clang/gcc compiling kit C).
# 3. Link standalone kit.a2600.xcc.exe with ${XCC} -t x86_64-win64 --cbcaot ${CBCAOT} against MinGW-w64 import libs.
# 4. Run kit.a2600.xcc.exe --help and --headless --frames 60 --shot stripes.a26 with System32-only PATH,
#    verifying exact instruction count and >= 100 unique scanline colours in kit-shot.ppm.
# cmake -DXCC=... -DCBCAOT=... -DCTIL=... -DCC=... -DPYTHON=... [-DRUN_CACHE=...] [-DRUN_CACHE_MAX=...]
#       -DSRC=... -DOUT=... -P kit_a2600_win64.cmake
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
if(ctil_cache_args)
    set(inner_ctil_cache -DXSPE_CTIL_CACHE=${RUN_CACHE} -DXSPE_CTIL_CACHE_MAX=${RUN_CACHE_MAX})
else()
    set(inner_ctil_cache -DXSPE_CTIL_CACHE=OFF)
endif()

get_filename_component(_cc_bin "${CC}" DIRECTORY)
get_filename_component(_cc_root "${_cc_bin}" DIRECTORY)
if(NOT EXISTS "${_cc_root}/include/windows.h" OR NOT EXISTS "${_cc_root}/lib/libkernel32.a")
    message(STATUS "SKIP: xcc_kit_a2600: MinGW-w64 headers/import libs not found under ${_cc_root}")
    return()
endif()

file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")

# 1. Configure inner a2600 tree (only for kit.rsp / plan rules; kit C is compiled solely by xcc below)
execute_process(COMMAND ${CMAKE_COMMAND} -S "${SRC}" -B "${OUT}/cfg" -G Ninja
    -DCMAKE_BUILD_TYPE=Release
    -DCMAKE_C_COMPILER=${CC}
    -DXSPE_MACHINE=a2600
    -DXSPE_GPU=sw
    -DXSPE_AUDIO_HOST=none
    -DXSPE_WINDOW_HOST=none
    -DXSPE_INPUT_HOST=none
    -DXSPE_MEDIA_HOST=none
    -DXSPE_WITH_SDL3=OFF
    -DXSPE_ISEL_SUPEROPT=OFF
    -DXSPE_ENABLE_TESTING=OFF
    -DXSPE_CCACHE=OFF
    -DXSPE_CTIL_WORKERS=1
    ${inner_ctil_cache}
    OUTPUT_VARIABLE cfg_out ERROR_VARIABLE cfg_err RESULT_VARIABLE rc TIMEOUT 180)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "inner a2600 cmake configure failed (${rc}):\n${cfg_out}${cfg_err}")
endif()

# 2. Generate commit header, plans, hostisa table, and kit.c using outer ${CTIL}
execute_process(COMMAND ${CMAKE_COMMAND} -DSRC=${SRC} -DOUT=${OUT}/cfg/gen/xspe_commit.h
    -P ${SRC}/cmake/commit.cmake RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "commit.cmake failed (${rc})")
endif()

file(READ "${OUT}/cfg/build.ninja" ninja_txt)
file(READ "${OUT}/cfg/gen/kit.rsp" kit_rsp_txt)
string(REGEX MATCHALL "${OUT}/cfg/(gen/[^ \t\r\n]+\\.lisp)" gen_matches "${kit_rsp_txt}")
set(gen_targets)
foreach(m ${gen_matches})
    string(REPLACE "${OUT}/cfg/" "" rel "${m}")
    string(REGEX MATCH "\nbuild ([^:|\n]* )?${rel}[ |:][^\n]*\n(  [^\n]+\n)+" has_rule "${ninja_txt}")
    if(has_rule)
        list(APPEND gen_targets "${rel}")
    endif()
endforeach()
list(REMOVE_DUPLICATES gen_targets)
list(APPEND gen_targets gen/hostisa_kit.h kit.c)

file(MAKE_DIRECTORY "${OUT}/cfg/tools/ctil")
file(COPY_FILE "${CTIL}" "${OUT}/cfg/tools/ctil/ctil.exe")
set(ran_cmds)
foreach(tgt ${gen_targets})
    string(REGEX MATCH "\nbuild ([^:|\n]* )?${tgt}[ |:][^\n]*\n(  [^\n]+\n)+" block "${ninja_txt}")
    if(NOT block)
        message(FATAL_ERROR "could not find ninja rule for ${tgt}")
    endif()
    string(REGEX MATCH "  COMMAND = ([^\n]+)" _ "${block}")
    set(cmd "${CMAKE_MATCH_1}")
    string(SHA1 cmd_id "${cmd}")
    if(cmd_id IN_LIST ran_cmds)
        continue()
    endif()
    list(APPEND ran_cmds ${cmd_id})
    execute_process(COMMAND "${PYTHON}" -c "import subprocess, sys; sys.exit(subprocess.run(sys.argv[1], shell=True).returncode)" "${cmd}"
        WORKING_DIRECTORY "${OUT}/cfg"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 240)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "generating ${tgt} failed (${rc}):\n${o}${e}")
    endif()
endforeach()

# 3. Compile kit.c + win32.c + media.c + screen.c with xcc alone (no clang/gcc)
set(defs
    -D__GNUC__=13 -D__GNUC_MINOR__=0
    -DCTIL_HOT_SECTION=
    -DCTIL_AUDIO_HOST=\"none\" -DCTIL_AUDIO_NONE -DCTIL_AUDIO_PACE_FREE
    -DCTIL_ENV_PREFIX=\"KIT_\" -DCTIL_FILE_IOCP
    -DCTIL_HOSTISA_TABLE=\"hostisa_kit.h\" -DCTIL_HOST_H=\"kit_host.h\"
    -DCTIL_INPUT_NONE -DCTIL_PREFIX=kit
    -DCTIL_SYNC_FUTEX -DCTIL_WAIT_NATIVE
    -DCTIL_WINDOW_HOST=\"none\" -DCTIL_WINDOW_NONE -DCTIL_WINDOW_NO_VULKAN
    -DCTIL_KIT_NAME=\"a2600.mos6507.hle\")
set(incs
    -I${OUT}/cfg
    -I${OUT}/cfg/gen
    -I${SRC}/tools/ctil/resolute/common
    -I${SRC}/tools/ctil/resolute/win32
    -I${SRC}/tools/ctil/resolute/unix
    -I${SRC}/tools/ctil/resolute/screen
    -I${SRC}/tools/ctil/resolute/window
    -I${SRC}/tools/ctil/resolute/step
    -I${_cc_root}/include)

set(objs)
foreach(src
        ${OUT}/cfg/kit.c
        ${SRC}/tools/ctil/resolute/win32/win32.c
        ${SRC}/tools/ctil/resolute/unix/media.c
        ${SRC}/tools/ctil/resolute/screen/screen.c)
    get_filename_component(base "${src}" NAME)
    set(obj "${OUT}/${base}.o")
    execute_process(COMMAND "${XCC}" -t x86_64-win64 -c -O2 -DNDEBUG -std=c99 ${defs} ${incs} "${src}" -o "${obj}"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc -t x86_64-win64 -c ${base} failed (${rc}):\n${o}${e}")
    endif()
    list(APPEND objs "${obj}")
endforeach()

# 4. Link standalone Win64 PE32+ kit via xcc + cbcaot
set(kit_bin "${OUT}/kit.a2600.xcc.exe")
execute_process(COMMAND "${XCC}" -t x86_64-win64 --cbcaot "${CBCAOT}"
    -L "${_cc_root}/lib" ${objs}
    -lws2_32 -liphlpapi -lkernel32 -luser32 -lgdi32 -lwinmm -ladvapi32 -lucrt
    -o "${kit_bin}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 180)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc -t x86_64-win64 --cbcaot link failed (${rc}):\n${o}${e}")
endif()

# 5. Run kit.a2600.xcc.exe live with System32-only PATH: --help and 60-frame headless stripes.a26 render
set(_sys_path "$ENV{SystemRoot}\\System32;$ENV{SystemRoot}")
execute_process(COMMAND ${CMAKE_COMMAND} -E env "PATH=${_sys_path}" "${kit_bin}" --help
    OUTPUT_VARIABLE ho ERROR_VARIABLE he RESULT_VARIABLE hrc TIMEOUT 30)
if(NOT hrc EQUAL 0 OR NOT "${ho}${he}" MATCHES "usage: kit" OR NOT "${ho}${he}" MATCHES "machine a2600")
    message(FATAL_ERROR "kit.a2600.xcc.exe --help failed (${hrc}):\n${ho}${he}")
endif()

set(cart_path "${OUT}/stripes.a26")
execute_process(COMMAND "${PYTHON}" -c
    "import sys; b=bytearray(4096); h='78D8A2FF9AA9028500850285028502A90085008501A20086098502E8D0F98502850285024C05F0'; b[:len(h)//2]=bytes.fromhex(h); b[0xFFD]=b[0xFFF]=0xF0; open(sys.argv[1],'wb').write(b)"
    "${cart_path}" RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "failed to write stripes.a26 (${rc})")
endif()

execute_process(COMMAND ${CMAKE_COMMAND} -E env "PATH=${_sys_path}"
    "${kit_bin}" --headless --frames 60 --shot "${cart_path}"
    WORKING_DIRECTORY "${OUT}"
    OUTPUT_VARIABLE ro ERROR_VARIABLE re RESULT_VARIABLE rrc TIMEOUT 60)
if(NOT rrc EQUAL 0)
    message(FATAL_ERROR "kit.a2600.xcc.exe stripes.a26 failed (${rrc}):\n${ro}${re}")
endif()
if(NOT "${ro}${re}" MATCHES "instructions 61195, frames 60" OR NOT "${ro}${re}" MATCHES "shot kit-shot\\.ppm")
    message(FATAL_ERROR "unexpected kit.a2600.xcc.exe output:\n${ro}${re}")
endif()
if(NOT EXISTS "${OUT}/kit-shot.ppm")
    message(FATAL_ERROR "kit.a2600.xcc.exe did not write kit-shot.ppm")
endif()

execute_process(COMMAND "${PYTHON}" -c
    "import sys; d=open(sys.argv[1],'rb').read(); line=160*3; cs=set(); at=len(d)-line\nwhile at>0: cs.add(d[at:at+3]); at-=line\nprint(len(cs)); sys.exit(0 if len(cs)>=100 else 1)"
    "${OUT}/kit-shot.ppm" OUTPUT_VARIABLE co ERROR_VARIABLE ce RESULT_VARIABLE crc)
if(NOT crc EQUAL 0)
    message(FATAL_ERROR "kit-shot.ppm colour check failed (${crc}): ${co}${ce}")
endif()
string(STRIP "${co}" co)
message(STATUS "xcc_kit_a2600: PASS (kit-shot.ppm unique colours: ${co})")
