# SPDX-License-Identifier: GPL-3.0-or-later
# cxx.cmake: cxxparse and cxxcheck, the C++ front end's parser and checker as programs: xcc's sources up to its preprocessor, then
# tools/xcc/cxx/. Included by tools/xcc/CMakeLists.txt, whose xcc_lisp, xcc_set, xcc_ctil and xcc_rt it takes.
set(cxx_lisp)
foreach(f ${xcc_lisp})
    list(APPEND cxx_lisp ${f})
    if(f MATCHES "/tools/xcc/src/ppdir\\.lisp$")
        break()
    endif()
endforeach()
foreach(f package lex tree names sema gram parse)
    list(APPEND cxx_lisp ${PROJECT_SOURCE_DIR}/tools/xcc/cxx/${f}.lisp)
endforeach()
# the checker (cxxcheck), over the parser
set(cxxck_lisp ${cxx_lisp})
foreach(f sem types decl sir conv over expr declare init stmt class tmpl check mangle ckmain)
    list(APPEND cxxck_lisp ${PROJECT_SOURCE_DIR}/tools/xcc/cxx/${f}.lisp)
endforeach()
list(APPEND cxx_lisp ${PROJECT_SOURCE_DIR}/tools/xcc/cxx/main.lisp)
set(cxx_cap_set --set xcc-cxx-nodes=2097152 --set xcc-cxx-tokens=1048576 --set xcc-cxx-names=262144
    --set xcc-cxx-pool=1048576 --set xcc-cxx-x=1048576 --set xcc-cxx-lp=2097152 --set xcc-cxx-str=1048576)
function(xcc_cxx_program name)
    add_custom_command(OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/${name}.c
        COMMAND $<TARGET_FILE:${xcc_ctil}> ${xcc_set} ${cxx_cap_set} --emit ${CMAKE_CURRENT_BINARY_DIR}/${name}.c --prefix cxx ${ARGN}
        DEPENDS ${xcc_ctil} ${ARGN}
        COMMENT "ctil: tools/xcc/cxx (Lisp) to C"
        VERBATIM)
    if(WIN32 OR XSPE_PLATFORM STREQUAL "win32")
        add_executable(${name} ${CMAKE_CURRENT_BINARY_DIR}/${name}.c ${xcc_rt}/win32/win32.c ${xcc_rt}/unix/media.c)
        target_include_directories(${name} PRIVATE ${xcc_rt}/common ${xcc_rt}/win32 ${xcc_rt}/unix)
        target_link_libraries(${name} PRIVATE ws2_32 winmm)
    else()
        add_executable(${name} ${CMAKE_CURRENT_BINARY_DIR}/${name}.c ${xcc_rt}/unix/unix.c ${xcc_rt}/unix/media.c
            ${xcc_rt}/unix/oss.c)
        target_include_directories(${name} PRIVATE ${xcc_rt}/common ${xcc_rt}/unix)
        find_package(Threads REQUIRED)
        target_link_libraries(${name} PRIVATE m Threads::Threads)
    endif()
    set_target_properties(${name} PROPERTIES C_STANDARD 99 C_STANDARD_REQUIRED ON C_EXTENSIONS OFF)
    target_compile_options(${name} PRIVATE -ffp-contract=off -w)
    target_compile_definitions(${name} PRIVATE CTIL_PREFIX=cxx "CTIL_ENV_PREFIX=\"CXX_\"")
endfunction()
xcc_cxx_program(cxxparse ${cxx_lisp})
xcc_cxx_program(cxxcheck ${cxxck_lisp})
