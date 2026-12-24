# SPDX-License-Identifier: GPL-3.0-or-later
# SDL 3 probe and runtime staging (cmake/sdl3.cmake, tools/gui/cmk.c cm_find on Windows):
#   1. -D overrides system and archive
#   2. system overrides archive (and stages <sys>/bin/SDL3.dll)
#   3. archive fallback when system has none (and stages <pkg>/SDL3.dll)
#   4. half-pair in system is never mixed with archive; split prefixes in CMAKE_PREFIX_PATH are accepted
#   5. second configure keeps the true origin (system / archive), while a -D override switches to user
#   6. companion DLLs imported by SDL3.dll from its own directory are staged beside the kit
#   7. with -DBUILDER=<xmbtools>: cm_find on Windows prefers .dll.a over .a and searches X/include and X/lib for X/bin on PATH
# cmake -DSRC=<source tree> -DOUT=<scratch dir> [-DBUILDER=<xmbtools>] -P sdl3.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})

set(user_dir ${OUT}/user)
set(sys_dir  ${OUT}/sys)
set(pkg_dir  ${OUT}/pkg)
set(hdr_only ${OUT}/hdr_only)
set(lib_only ${OUT}/lib_only)

foreach(d ${user_dir} ${sys_dir})
    file(MAKE_DIRECTORY ${d}/bin ${d}/include/SDL3 ${d}/lib)
    file(WRITE ${d}/include/SDL3/SDL.h "")
    file(WRITE ${d}/lib/libSDL3.dll.a "")
    file(WRITE ${d}/lib/libSDL3.a "")
    file(WRITE ${d}/bin/SDL3.dll "${d}-dll")
endforeach()

file(MAKE_DIRECTORY ${pkg_dir}/sdl3/include/SDL3 ${pkg_dir}/sdl3/lib)
file(WRITE ${pkg_dir}/sdl3/include/SDL3/SDL.h "")
file(WRITE ${pkg_dir}/sdl3/lib/libSDL3.dll.a "")
file(WRITE ${pkg_dir}/SDL3.dll "pkg-dll")

file(MAKE_DIRECTORY ${hdr_only}/include/SDL3)
file(WRITE ${hdr_only}/include/SDL3/SDL.h "")

file(MAKE_DIRECTORY ${lib_only}/lib ${lib_only}/bin)
file(WRITE ${lib_only}/lib/libSDL3.dll.a "")
file(WRITE ${lib_only}/bin/SDL3.dll "lib-only-dll")

set(failed "")

if(NOT BUILDER)
    set(proj ${OUT}/proj)
    file(MAKE_DIRECTORY ${proj})
    file(WRITE ${proj}/CMakeLists.txt "cmake_minimum_required(VERSION 3.28)
project(sdl3probe NONE)
set(CMAKE_SYSTEM_NAME Windows)
set(WIN32 TRUE)
set(CMAKE_FIND_USE_SYSTEM_ENVIRONMENT_PATH OFF)
set(CMAKE_FIND_USE_CMAKE_SYSTEM_PATH OFF)
set(CMAKE_IGNORE_PATH
    /usr/include /usr/local/include /opt/homebrew/include
    /usr/lib /usr/lib64 /usr/local/lib /usr/lib/x86_64-linux-gnu /usr/lib/aarch64-linux-gnu /opt/homebrew/lib)
include(\"\${XSPE_SRC}/cmake/sdl3.cmake\")
if(xspe_have_sdl3)
    xspe_sdl3_stage_runtime(\"\${CMAKE_BINARY_DIR}\")
endif()
message(STATUS \"RESULT: have=\${xspe_have_sdl3} src=\${XSPE_SDL3_SOURCE} inc=\${XSPE_SDL3_INCLUDE} lib=\${XSPE_SDL3_LIBRARY}\")
")

    function(run_case name args want_res want_dll)
        set(dir ${OUT}/${name})
        file(REMOVE_RECURSE ${dir})
        file(MAKE_DIRECTORY ${dir})
        execute_process(COMMAND ${CMAKE_COMMAND} -S ${proj} -B ${dir} -DXSPE_SRC=${SRC} ${args}
            OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
        set(all "${out}${err}")
        if(NOT rc EQUAL 0)
            string(APPEND failed "\n  ${name}: configure failed (${rc}): ${all}")
        elseif(NOT all MATCHES "${want_res}")
            string(APPEND failed "\n  ${name}: missing \"${want_res}\" in:\n${all}")
        elseif(NOT want_dll STREQUAL "")
            if(NOT EXISTS "${dir}/SDL3.dll")
                string(APPEND failed "\n  ${name}: ${dir}/SDL3.dll was not copied")
            else()
                file(READ "${dir}/SDL3.dll" got_dll)
                if(NOT got_dll STREQUAL "${want_dll}")
                    string(APPEND failed "\n  ${name}: SDL3.dll has \"${got_dll}\", want \"${want_dll}\"")
                endif()
            endif()
        endif()
        set(failed "${failed}" PARENT_SCOPE)
        message(STATUS "${name}: ok")
    endfunction()

    run_case(user-overrides-all
        "-DXSPE_SDL3_INCLUDE=${user_dir}/include;-DXSPE_SDL3_LIBRARY=${user_dir}/lib/libSDL3.dll.a;-DCMAKE_PREFIX_PATH=${sys_dir};-DXSPE_SDL3_BUNDLE=${pkg_dir}/sdl3"
        "RESULT: have=ON src=user inc=${user_dir}/include lib=${user_dir}/lib/libSDL3.dll.a"
        "${user_dir}-dll")

    run_case(system-overrides-archive
        "-DCMAKE_PREFIX_PATH=${sys_dir};-DXSPE_SDL3_BUNDLE=${pkg_dir}/sdl3"
        "RESULT: have=ON src=system inc=${sys_dir}/include lib=${sys_dir}/lib/libSDL3.dll.a"
        "${sys_dir}-dll")

    run_case(archive-fallback
        "-DXSPE_SDL3_BUNDLE=${pkg_dir}/sdl3"
        "RESULT: have=ON src=archive inc=${pkg_dir}/sdl3/include lib=${pkg_dir}/sdl3/lib/libSDL3.dll.a"
        "pkg-dll")

    run_case(no-half-pair-mix
        "-DCMAKE_PREFIX_PATH=${hdr_only};-DXSPE_SDL3_BUNDLE=${pkg_dir}/sdl3"
        "RESULT: have=ON src=archive inc=${pkg_dir}/sdl3/include lib=${pkg_dir}/sdl3/lib/libSDL3.dll.a"
        "pkg-dll")

    run_case(split-prefix-path
        "-DCMAKE_PREFIX_PATH=${hdr_only}\;${lib_only};-DXSPE_SDL3_BUNDLE=${pkg_dir}/sdl3"
        "RESULT: have=ON src=system inc=${hdr_only}/include lib=${lib_only}/lib/libSDL3.dll.a"
        "lib-only-dll")

    # Second configure preserves the cached origin (system and archive), never misreading it as user.
    foreach(reconf_case system-overrides-archive:system archive-fallback:archive)
        string(REPLACE ":" ";" _rc_pair "${reconf_case}")
        list(GET _rc_pair 0 _rc_name)
        list(GET _rc_pair 1 _rc_src)
        execute_process(COMMAND ${CMAKE_COMMAND} -S ${proj} -B ${OUT}/${_rc_name}
            OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
        set(all "${out}${err}")
        if(NOT rc EQUAL 0)
            string(APPEND failed "\n  ${_rc_name}-reconf: configure failed (${rc}): ${all}")
        elseif(NOT all MATCHES "SDL 3 \\(${_rc_src}\\):" OR NOT all MATCHES "RESULT: have=ON src=${_rc_src} ")
            string(APPEND failed "\n  ${_rc_name}-reconf: expected SDL 3 (${_rc_src}), got:\n${all}")
        endif()
        message(STATUS "${_rc_name}-reconf: ok")
    endforeach()

    # Overriding XSPE_SDL3_INCLUDE on a second configure switches origin to user.
    execute_process(COMMAND ${CMAKE_COMMAND} -S ${proj} -B ${OUT}/system-overrides-archive
        -DXSPE_SDL3_INCLUDE=${user_dir}/include
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    set(all "${out}${err}")
    if(NOT rc EQUAL 0)
        string(APPEND failed "\n  reconf-user-override: configure failed (${rc}): ${all}")
    elseif(NOT all MATCHES "SDL 3 \\(user\\):" OR NOT all MATCHES "RESULT: have=ON src=user inc=${user_dir}/include lib=${user_dir}/lib/libSDL3.dll.a")
        string(APPEND failed "\n  reconf-user-override: expected SDL 3 (user) from ${user_dir}, got:\n${all}")
    endif()
    message(STATUS "reconf-user-override: ok")

    # Companion DLLs imported by SDL3.dll from its own directory are copied beside the kit (and system/api-set DLLs are not).
    set(dep_dir ${OUT}/with_deps)
    file(MAKE_DIRECTORY ${dep_dir}/bin ${dep_dir}/include/SDL3 ${dep_dir}/lib)
    file(WRITE ${dep_dir}/include/SDL3/SDL.h "")
    file(WRITE ${dep_dir}/lib/libSDL3.dll.a "")
    file(WRITE ${dep_dir}/bin/SDL3.dll "SDL3.dll\nlibiconv-2.dll\nKERNEL32.dll\napi-ms-win-crt-runtime-l1-1-0.dll\n")
    file(WRITE ${dep_dir}/bin/libiconv-2.dll "iconv-dll")
    file(WRITE ${dep_dir}/bin/api-ms-win-crt-runtime-l1-1-0.dll "apiset-dll")
    run_case(stage-companion-dll
        "-DCMAKE_PREFIX_PATH=${dep_dir}"
        "RESULT: have=ON src=system inc=${dep_dir}/include lib=${dep_dir}/lib/libSDL3.dll.a"
        "SDL3.dll\nlibiconv-2.dll\nKERNEL32.dll\napi-ms-win-crt-runtime-l1-1-0.dll\n")
    if(NOT EXISTS "${OUT}/stage-companion-dll/libiconv-2.dll")
        string(APPEND failed "\n  stage-companion-dll: libiconv-2.dll was not copied beside SDL3.dll")
    else()
        file(READ "${OUT}/stage-companion-dll/libiconv-2.dll" got_dep)
        if(NOT got_dep STREQUAL "iconv-dll")
            string(APPEND failed "\n  stage-companion-dll: libiconv-2.dll has \"${got_dep}\", want \"iconv-dll\"")
        endif()
    endif()
    if(EXISTS "${OUT}/stage-companion-dll/api-ms-win-crt-runtime-l1-1-0.dll")
        string(APPEND failed "\n  stage-companion-dll: api-ms-win-crt-runtime-l1-1-0.dll should not be copied")
    endif()

    # Exercise objdump and dumpbin output parsing (SDL3.dll has no DLL strings, so only tool output can supply libiconv-2.dll).
    set(tool_dir ${OUT}/with_tools)
    file(MAKE_DIRECTORY ${tool_dir}/bin ${tool_dir}/include/SDL3 ${tool_dir}/lib ${OUT}/fake_tools)
    file(WRITE ${tool_dir}/include/SDL3/SDL.h "")
    file(WRITE ${tool_dir}/lib/libSDL3.dll.a "")
    file(WRITE ${tool_dir}/bin/SDL3.dll "binary-stub")
    file(WRITE ${tool_dir}/bin/libiconv-2.dll "iconv-from-tool")
    file(WRITE ${tool_dir}/bin/api-ms-win-crt-runtime-l1-1-0.dll "apiset-dll")
    if(CMAKE_HOST_WIN32)
        set(fake_od "${OUT}/fake_tools/objdump.cmd")
        set(fake_db "${OUT}/fake_tools/dumpbin.cmd")
        file(WRITE "${fake_od}" "@echo off\r\necho %~nx2 | findstr /I \"SDL3.dll\" >nul && (\r\n  echo \tDLL Name: KERNEL32.dll\r\n  echo \tDLL Name: api-ms-win-crt-runtime-l1-1-0.dll\r\n  echo \tDLL Name: libiconv-2.dll\r\n)\r\nexit /b 0\r\n")
        file(WRITE "${fake_db}" "@echo off\r\necho %~nx3 | findstr /I \"SDL3.dll\" >nul && (\r\n  echo Image has the following dependencies:\r\n  echo     KERNEL32.dll\r\n  echo     api-ms-win-crt-runtime-l1-1-0.dll\r\n  echo     libiconv-2.dll\r\n)\r\nexit /b 0\r\n")
    else()
        set(fake_od "${OUT}/fake_tools/objdump.sh")
        set(fake_db "${OUT}/fake_tools/dumpbin.sh")
        file(WRITE "${fake_od}" "#!/bin/sh\ncase \"$2\" in *SDL3.dll) printf '\\tDLL Name: KERNEL32.dll\\n\\tDLL Name: api-ms-win-crt-runtime-l1-1-0.dll\\n\\tDLL Name: libiconv-2.dll\\n' ;; esac\n")
        file(WRITE "${fake_db}" "#!/bin/sh\ncase \"$3\" in *SDL3.dll) printf 'Image has the following dependencies:\\n    KERNEL32.dll\\n    api-ms-win-crt-runtime-l1-1-0.dll\\n    libiconv-2.dll\\n' ;; esac\n")
        file(CHMOD "${fake_od}" "${fake_db}" PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)
    endif()

    run_case(stage-via-objdump
        "-DCMAKE_PREFIX_PATH=${tool_dir};-DCMAKE_OBJDUMP=${fake_od}"
        "SDL 3 runtime:.*\\(\\+ libiconv-2\\.dll\\)"
        "binary-stub")
    if(NOT EXISTS "${OUT}/stage-via-objdump/libiconv-2.dll")
        string(APPEND failed "\n  stage-via-objdump: libiconv-2.dll was not copied via objdump")
    endif()
    if(EXISTS "${OUT}/stage-via-objdump/api-ms-win-crt-runtime-l1-1-0.dll")
        string(APPEND failed "\n  stage-via-objdump: api-ms-win-crt-runtime-l1-1-0.dll should not be copied")
    endif()

    run_case(stage-via-dumpbin
        "-DCMAKE_PREFIX_PATH=${tool_dir};-D_xspe_sdl3_dumpbin=${fake_db}"
        "SDL 3 runtime:.*\\(\\+ libiconv-2\\.dll\\)"
        "binary-stub")
    if(NOT EXISTS "${OUT}/stage-via-dumpbin/libiconv-2.dll")
        string(APPEND failed "\n  stage-via-dumpbin: libiconv-2.dll was not copied via dumpbin")
    endif()
    if(EXISTS "${OUT}/stage-via-dumpbin/api-ms-win-crt-runtime-l1-1-0.dll")
        string(APPEND failed "\n  stage-via-dumpbin: api-ms-win-crt-runtime-l1-1-0.dll should not be copied")
    endif()

    if(failed)
        message(FATAL_ERROR "cmake_sdl3:${failed}")
    endif()
    message(STATUS "cmake_sdl3: all priority, split-prefix, reconfigure and companion-DLL staging cases passed")
else()
    # Test tools/gui/cmk.c cm_find on Windows: .dll.a before .a and X/bin on PATH -> X/include and X/lib.
    set(script ${OUT}/winfind.cmake)
    file(WRITE ${script} "
set(WIN32 1)
include(\"${SRC}/cmake/sdl3.cmake\")
if(xspe_have_sdl3)
    xspe_sdl3_stage_runtime(\"${OUT}/stage\")
endif()
message(STATUS \"RESULT: have=\${xspe_have_sdl3} src=\${XSPE_SDL3_SOURCE} inc=\${XSPE_SDL3_INCLUDE} lib=\${XSPE_SDL3_LIBRARY}\")
")
    file(MAKE_DIRECTORY ${OUT}/stage)
    execute_process(COMMAND ${CMAKE_COMMAND} -E env "PATH=${sys_dir}/bin"
            ${BUILDER} -P ${script}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    set(all "${out}${err}")
    set(want "RESULT: have=ON src=system inc=${sys_dir}/include lib=${sys_dir}/lib/libSDL3.dll.a")
    if(NOT rc EQUAL 0 OR NOT all MATCHES "${want}")
        message(FATAL_ERROR "gui_builder_sdl3 (PATH X/bin -> X/include, X/lib + .dll.a before .a): rc=${rc}\n${all}")
    endif()
    if(NOT EXISTS "${OUT}/stage/SDL3.dll")
        message(FATAL_ERROR "gui_builder_sdl3: ${OUT}/stage/SDL3.dll was not copied")
    endif()
    file(READ "${OUT}/stage/SDL3.dll" got_dll)
    if(NOT got_dll STREQUAL "${sys_dir}-dll")
        message(FATAL_ERROR "gui_builder_sdl3: SDL3.dll has \"${got_dll}\", want \"${sys_dir}-dll\"")
    endif()
    message(STATUS "gui_builder_sdl3: cm_find Windows PATH and .dll.a priority passed")
endif()
