# SPDX-License-Identifier: GPL-3.0-or-later
# The kit's frame wait (tools/ctil/resolute/unix/framewait.h, docs/hostisa.md "Wait hosts") in each wait host this
# host builds (XSPE_WAIT_HOST's rows, each available or not as configure found it), with a table of its own
# (tests/hostisa/framekit.h): deadline waits never early, a watched fd's wake, and on io_uring an fd not open left out
# and the refusal said under a seccomp filter (tests/hostisa/framewait.c).
if(NOT WIN32 AND XSPE_PLATFORM STREQUAL "unix")
    if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
        include(${PROJECT_SOURCE_DIR}/cmake/linux.cmake)
        set(hostisa_waits io_uring epoll poll select)
        add_test(NAME hostisa_linux_version COMMAND ${CMAKE_COMMAND} -P ${CMAKE_CURRENT_LIST_DIR}/linux.cmake)
        block()
            if(NOT DEFINED XSPE_HOST_AVAIL_XSPE_WAIT_HOST_io_uring OR XSPE_HOST_AVAIL_XSPE_WAIT_HOST_io_uring)
                foreach(version 5.15 5.19 6.0 6.1 6.12)
                    xspe_linux_version(${version})
                    set(test hostisa_drm_uring_${version})
                    add_executable(${test} ${CMAKE_CURRENT_LIST_DIR}/drm_uring.c)
                    target_compile_definitions(${test} PRIVATE CTIL_WAIT_IO_URING CTIL_LINUX_VERSION_CODE=${XSPE_LINUX_VERSION_CODE})
                    target_include_directories(${test} PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
                    add_test(NAME ${test} COMMAND ${test})
                    set_tests_properties(${test} PROPERTIES TIMEOUT 5)
                endforeach()
            endif()
        endblock()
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
                CTIL_LINUX_VERSION_CODE=${XSPE_LINUX_VERSION_CODE}
                "CTIL_HOSTISA_TABLE=\"framekit.h\"")
            target_include_directories(hostisa_framewait_${wh} PRIVATE ${CMAKE_CURRENT_LIST_DIR}
                ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
            target_link_libraries(hostisa_framewait_${wh} PRIVATE Threads::Threads)
            add_test(NAME hostisa_framewait_${wh} COMMAND hostisa_framewait_${wh})
            set_tests_properties(hostisa_framewait_${wh} PROPERTIES TIMEOUT 60)
        endif()
    endforeach()
    if(CMAKE_SYSTEM_NAME MATCHES "^(Linux|FreeBSD)$")
        add_executable(hostisa_ntsync ${CMAKE_CURRENT_LIST_DIR}/ntsync.c)
        target_compile_options(hostisa_ntsync PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
        target_include_directories(hostisa_ntsync PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
        target_link_libraries(hostisa_ntsync PRIVATE Threads::Threads)
        add_test(NAME hostisa_ntsync COMMAND hostisa_ntsync)
        set_tests_properties(hostisa_ntsync PROPERTIES TIMEOUT 30)
    endif()
elseif(WIN32)
    add_executable(hostisa_framewait_win32 ${CMAKE_CURRENT_LIST_DIR}/framewait_win32.c)
    target_compile_definitions(hostisa_framewait_win32 PRIVATE CTIL_WAIT_NATIVE "CTIL_HOSTISA_TABLE=\"framekit.h\"")
    target_compile_options(hostisa_framewait_win32 PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
    target_include_directories(hostisa_framewait_win32 PRIVATE ${CMAKE_CURRENT_LIST_DIR}
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32 ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common)
    add_test(NAME hostisa_framewait_win32 COMMAND hostisa_framewait_win32)
    set_tests_properties(hostisa_framewait_win32 PROPERTIES TIMEOUT 60)

    add_executable(hostisa_framewait_win32_nt_raw ${CMAKE_CURRENT_LIST_DIR}/framewait_win32.c)
    target_compile_definitions(hostisa_framewait_win32_nt_raw PRIVATE CTIL_WAIT_NT_RAW "CTIL_HOSTISA_TABLE=\"framekit.h\"")
    target_compile_options(hostisa_framewait_win32_nt_raw PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
    target_include_directories(hostisa_framewait_win32_nt_raw PRIVATE ${CMAKE_CURRENT_LIST_DIR}
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32 ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common)
    add_test(NAME hostisa_framewait_win32_nt_raw COMMAND hostisa_framewait_win32_nt_raw)
    set_tests_properties(hostisa_framewait_win32_nt_raw PROPERTIES TIMEOUT 60)

    add_executable(hostisa_nt_raw ${CMAKE_CURRENT_LIST_DIR}/nt_raw.c)
    target_compile_options(hostisa_nt_raw PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
    target_include_directories(hostisa_nt_raw PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32)
    add_test(NAME hostisa_nt_raw COMMAND hostisa_nt_raw)
    set_tests_properties(hostisa_nt_raw PROPERTIES TIMEOUT 30)

    add_executable(hostisa_win32_unicode ${CMAKE_CURRENT_LIST_DIR}/win32_unicode.c)
    target_compile_options(hostisa_win32_unicode PRIVATE -std=c99 -O2 -Wall -Wextra -Werror)
    target_include_directories(hostisa_win32_unicode PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32)
    add_test(NAME hostisa_win32_unicode COMMAND hostisa_win32_unicode)
    set_tests_properties(hostisa_win32_unicode PROPERTIES TIMEOUT 30)

    add_test(NAME hostisa_dx12_present
        COMMAND ${CMAKE_COMMAND} ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DT=${CMAKE_CURRENT_LIST_DIR}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dx12present -P ${CMAKE_CURRENT_LIST_DIR}/dx12present.cmake)
    set_tests_properties(hostisa_dx12_present PROPERTIES RUN_SERIAL TRUE TIMEOUT 120)
endif()
