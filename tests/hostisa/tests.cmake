# SPDX-License-Identifier: GPL-3.0-or-later
# The kit's frame wait (tools/ctil/resolute/unix/framewait.h, docs/hostisa.md "Wait hosts") in each wait host this
# host builds (XSPE_WAIT_HOST's rows, each available or not as configure found it), with a table of its own
# (tests/hostisa/framekit.h): deadline waits never early, a watched fd's wake, and on io_uring an fd not open left out
# and the refusal said under a seccomp filter (tests/hostisa/framewait.c).
if(NOT WIN32 AND XSPE_PLATFORM STREQUAL "unix")
    if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
        set(hostisa_waits io_uring epoll poll select)
    elseif(CMAKE_SYSTEM_NAME MATCHES "^(FreeBSD|DragonFly|NetBSD|OpenBSD|Darwin)$")
        set(hostisa_waits kevent poll select)
    else()
        set(hostisa_waits poll select)
    endif()
    foreach(wh ${hostisa_waits})
        if(NOT DEFINED XSPE_HOST_AVAIL_XSPE_WAIT_HOST_${wh} OR XSPE_HOST_AVAIL_XSPE_WAIT_HOST_${wh})
            string(TOUPPER ${wh} wh_u)
            add_executable(hostisa_framewait_${wh} ${CMAKE_CURRENT_LIST_DIR}/framewait.c)
            target_compile_definitions(hostisa_framewait_${wh} PRIVATE CTIL_WAIT_${wh_u}
                "CTIL_HOSTISA_TABLE=\"framekit.h\"")
            target_include_directories(hostisa_framewait_${wh} PRIVATE ${CMAKE_CURRENT_LIST_DIR}
                ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
            target_link_libraries(hostisa_framewait_${wh} PRIVATE Threads::Threads)
            add_test(NAME hostisa_framewait_${wh} COMMAND hostisa_framewait_${wh})
            set_tests_properties(hostisa_framewait_${wh} PROPERTIES TIMEOUT 60)
        endif()
    endforeach()
elseif(WIN32)
    add_executable(hostisa_framewait_win32 ${CMAKE_CURRENT_LIST_DIR}/framewait_win32.c)
    target_compile_definitions(hostisa_framewait_win32 PRIVATE CTIL_WAIT_NATIVE "CTIL_HOSTISA_TABLE=\"framekit.h\"")
    target_compile_options(hostisa_framewait_win32 PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
    target_include_directories(hostisa_framewait_win32 PRIVATE ${CMAKE_CURRENT_LIST_DIR}
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32 ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common)
    add_test(NAME hostisa_framewait_win32 COMMAND hostisa_framewait_win32)
    set_tests_properties(hostisa_framewait_win32 PROPERTIES TIMEOUT 60)

    add_test(NAME hostisa_dx12_present
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${CMAKE_CURRENT_LIST_DIR}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dx12present -P ${CMAKE_CURRENT_LIST_DIR}/dx12present.cmake)
    set_tests_properties(hostisa_dx12_present PROPERTIES RUN_SERIAL TRUE TIMEOUT 120)
endif()
