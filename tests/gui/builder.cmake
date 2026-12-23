# SPDX-License-Identifier: GPL-3.0-or-later
# xspe's own builder (tools/gui, the program xmbtools), which reads the tree's CMake files with no CMake: with SCRIPT, what a
# script prints there is what this CMake prints; with MACHINE, it configures a kit of that machine to its end. A command
# that the tree's files begin to use and the builder does not know stops it, and then no menu can make an emulator.
# With TREE, a folder with a CMakeLists.txt, CMake and the builder configure it with one C compiler and write the same
# answers.txt. With COMMANDS, no CMake file on the way to a kit has a command that the builder does not know, in the
# branches of other machines too; those that it never comes to are below, each with its reason.
# cmake -DBUILDER=<xmbtools> [-DSCRIPT=<file>] [-DMACHINE=<name> -DSRC=<tree> -DOUT=<dir>]
#   [-DTREE=<folder> -DCC=<C compiler> -DGENERATOR=<CMake's> -DSRC=<tree> -DOUT=<dir>] [-DCOMMANDS=ON -DSRC=<tree>] -P builder.cmake
cmake_minimum_required(VERSION 3.28)
if(SCRIPT)
    execute_process(COMMAND ${CMAKE_COMMAND} -P ${SCRIPT} RESULT_VARIABLE want_rc OUTPUT_VARIABLE want ERROR_VARIABLE want)
    execute_process(COMMAND ${BUILDER} -P ${SCRIPT} RESULT_VARIABLE got_rc OUTPUT_VARIABLE got ERROR_VARIABLE got)
    if(NOT want_rc EQUAL 0 OR NOT got_rc EQUAL 0 OR want STREQUAL "" OR NOT got STREQUAL want)
        message(FATAL_ERROR "${SCRIPT}:\n--- CMake (${want_rc})\n${want}--- the builder (${got_rc})\n${got}")
    endif()
endif()
if(MACHINE)
    file(REMOVE_RECURSE ${OUT})
    execute_process(COMMAND ${BUILDER} --build ${MACHINE} --configure-only --src ${SRC} --out ${OUT}
        RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
    if(NOT rc EQUAL 0)
        string(LENGTH "${text}" n)
        if(n GREATER 3000)
            math(EXPR n "${n} - 3000")
            string(SUBSTRING "${text}" ${n} -1 text)
        endif()
        message(FATAL_ERROR "xmbtools --build ${MACHINE} --configure-only: ${rc}\n${text}")
    endif()
endif()
if(TREE)
    file(REMOVE_RECURSE ${OUT})
    file(COPY ${TREE}/ DESTINATION ${OUT}/tree)
    file(MAKE_DIRECTORY ${OUT}/tree/src/sys) # (what the builder knows a source tree by)
    string(ASCII 1 b1)
    string(ASCII 13 cr)
    string(ASCII 195 169 e)
    file(WRITE ${OUT}/text "first;half\n\nlast${e}letter\ttab${b1}after 1${b1}${b1}\n${cr}line${cr}\n Space\nl2\nno end")
    execute_process(COMMAND ${CMAKE_COMMAND} -G ${GENERATOR} -S ${OUT}/tree -B ${OUT}/want -DCMAKE_C_COMPILER=${CC}
            -DXSPE_SRC=${SRC} -DTEXT=${OUT}/text
        RESULT_VARIABLE want_rc OUTPUT_VARIABLE want_text ERROR_VARIABLE want_text)
    execute_process(COMMAND ${BUILDER} --build tree --configure-only --src ${OUT}/tree --out ${OUT}/got
            -D CMAKE_C_COMPILER=${CC} -D XSPE_SRC=${SRC} -D TEXT=${OUT}/text
        RESULT_VARIABLE got_rc OUTPUT_VARIABLE got_text ERROR_VARIABLE got_text)
    if(NOT want_rc EQUAL 0 OR NOT got_rc EQUAL 0)
        message(FATAL_ERROR "${TREE}:\n--- CMake (${want_rc})\n${want_text}--- the builder (${got_rc})\n${got_text}")
    endif()
    file(READ ${OUT}/want/answers.txt want)
    file(READ ${OUT}/got/answers.txt got)
    if(NOT got STREQUAL want)
        message(FATAL_ERROR "${TREE}:\n--- CMake\n${want}--- the builder\n${got}")
    endif()
    # the program to its end, and it runs
    execute_process(COMMAND ${BUILDER} --build tree --src ${OUT}/tree --out ${OUT}/got -D CMAKE_C_COMPILER=${CC}
            -D XSPE_SRC=${SRC} -D TEXT=${OUT}/text
        RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
    string(REGEX MATCH "== made ([^\n]+)" made "${text}")
    if(NOT rc EQUAL 0 OR NOT made)
        message(FATAL_ERROR "${TREE}: the builder's program: ${rc}\n${text}")
    endif()
    execute_process(COMMAND ${CMAKE_MATCH_1} RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
    if(NOT rc EQUAL 0 OR NOT text STREQUAL "TRYCOMPILE:made\n")
        message(FATAL_ERROR "${CMAKE_MATCH_1}: ${rc}\n${text}")
    endif()
    # an expression that is none, and an option without its value, stop the builder: nothing is read as if they were not there
    foreach(words "REGEX [[(]]" "REGEX" "LIMIT_COUNT" "LIMIT_COUNT few" "LIMIT_COUNT -1")
        file(WRITE ${OUT}/refused.cmake "file(STRINGS ${OUT}/text lines ${words})\nmessage(\"\${lines}\")\n")
        execute_process(COMMAND ${BUILDER} -P ${OUT}/refused.cmake RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
        if(rc EQUAL 0 OR NOT text MATCHES "refused.cmake:1: file\\(\\): (file\\(STRINGS\\)|the regular expression)")
            message(FATAL_ERROR "the builder takes file(STRINGS ... ${words}): ${rc}\n${text}")
        endif()
    endforeach()
endif()
if(COMMANDS)
    set(never
        # FFmpeg and what comes through CPM: the builder's kits have XSPE_MEDIA_HOST=none (tools/gui/README.md)
        "cmake/ffmpeg.cmake: externalproject_add"
        "cmake/ffmpeg.cmake: externalproject_add_step"
        "cmake/ffmpeg.cmake: externalproject_add_stepdependencies"
        "cmake/deps_cache.cmake: externalproject_add_step"
        "cmake/cpmutil/CPM.cmake: fetchcontent_declare"
        "cmake/cpmutil/CPM.cmake: fetchcontent_getproperties"
        "cmake/cpmutil/CPM.cmake: fetchcontent_makeavailable"
        "cmake/cpmutil/CPM.cmake: fetchcontent_populate"
        "cmake/cpmutil/CPMUtil.cmake: cmake_language"
        # kits for another system than the menu's own, by a cross compiler
        "cmake/android.cmake: get_target_property"
        "cmake/lv2plat.cmake: get_target_property"
        "cmake/win32plat.cmake: get_target_property"
        "tools/ctil/host.cmake: externalproject_add"
        # the kit's twin by xcc is the tests' (kit_twin), and XSPE_TOOLS_CC=xcc a developer's switch
        "cmake/kit.cmake: get_target_property"
        "tools/ctil/CMakeLists.txt: get_target_property"
        # XSPE_BUILD_XMB_LISP: the Lisp menu as a program, which a kit is not
        "tools/gui/src/CMakeLists.txt: get_target_property"
        "tools/gui/src/files.cmake: block"
        "tools/gui/src/files.cmake: endblock")
    file(GLOB_RECURSE files RELATIVE ${SRC} ${SRC}/cmake/*.cmake ${SRC}/src/*.cmake ${SRC}/tools/*.cmake
        ${SRC}/tools/*CMakeLists.txt)
    list(FILTER files EXCLUDE REGEX "/tests/")
    execute_process(COMMAND ${BUILDER} --unknown CMakeLists.txt ${files} WORKING_DIRECTORY ${SRC}
        RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xmbtools --unknown: ${rc}\n${err}")
    endif()
    string(REGEX MATCHALL "[^\n]+" lines "${text}")
    set(bad "")
    set(met "")
    foreach(l IN LISTS lines)
        string(REGEX REPLACE ":[0-9]+: " ": " key "${l}")
        list(APPEND met "${key}")
        if(NOT key IN_LIST never)
            string(APPEND bad "${l}\n")
        endif()
    endforeach()
    list(REMOVE_ITEM never ${met})
    if(NOT bad STREQUAL "" OR NOT never STREQUAL "")
        list(JOIN never "\n" never)
        message(FATAL_ERROR "commands that the menu's builder does not know (add them to tools/gui/cmk.c or modules/, or here "
            "with the reason why no kit of the menu comes to them):\n${bad}\nno longer met, to be taken out here:\n${never}")
    endif()
endif()
