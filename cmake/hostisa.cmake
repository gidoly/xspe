# SPDX-License-Identifier: GPL-3.0-or-later
# hostisa.cmake - the kit's frame schedule (docs/hostisa.md, "What each back end declares, and where"): each host the
# build resolved (XSPE_PLATFORM, XSPE_GPU, XSPE_WINDOW_HOST, XSPE_INPUT_HOST, XSPE_AUDIO_HOST: xspe_host_option's
# _IS) loads its command table src/hostisa/<option>/<host>.lisp when there is one; the build runs the solver on the
# kit's frame (cmake/hostisa-kit.lisp) and writes its choice as C, <gen>/hostisa_kit.h, which the platform
# resolute's deadline wait reads (tools/ctil/resolute/unix/framewait.h, CTIL_HOSTISA_TABLE).
#
#   xspe_hostisa_table(<target>): the table made and given to <target>
#
# XSPE_HOSTISA_GUEST_US: the build's estimate of a guest frame's host time, until the run measures it.
set(XSPE_HOSTISA_GUEST_US 4000 CACHE STRING
    "the build's estimate of a guest frame's host microseconds for the frame's schedule (docs/hostisa.md); the run's measure replaces it")
if(NOT XSPE_HOSTISA_GUEST_US MATCHES "^[1-9][0-9]*$")
    message(FATAL_ERROR "XSPE_HOSTISA_GUEST_US=${XSPE_HOSTISA_GUEST_US}: microseconds")
endif()

function(xspe_hostisa_table target)
    set(files ${PROJECT_SOURCE_DIR}/src/hostisa/cpu.lisp)
    set(rows)
    foreach(pair "platform;XSPE_PLATFORM;${XSPE_PLATFORM}" "gpu;XSPE_GPU;${XSPE_GPU}"
            "window;XSPE_WINDOW_HOST;${XSPE_WINDOW_HOST_IS}" "input;XSPE_INPUT_HOST;${XSPE_INPUT_HOST_IS}"
            "audio;XSPE_AUDIO_HOST;${XSPE_AUDIO_HOST_IS}" "wait;XSPE_WAIT_HOST;${XSPE_WAIT_HOST_IS}")
        list(GET pair 0 opt)
        list(GET pair 1 var)
        list(GET pair 2 host)
        set(f ${PROJECT_SOURCE_DIR}/src/hostisa/${opt}/${host}.lisp)
        if(opt STREQUAL "wait" AND host STREQUAL "native" AND XSPE_ON_WINDOWS AND NOT XSPE_PLATFORM STREQUAL "win32")
            set(f ${PROJECT_SOURCE_DIR}/src/hostisa/wait/win32.lisp)
        endif()
        if(host AND EXISTS ${f})
            # a table that extends another (:extends name, its ways the parent's and its own) loads it first
            file(STRINGS ${f} ext REGEX "^ *:extends [a-z0-9-]+")
            if(ext)
                string(REGEX REPLACE "^ *:extends ([a-z0-9-]+).*" "\\1" ext "${ext}")
                string(REPLACE "-" "_" ext "${ext}")
                list(APPEND files ${PROJECT_SOURCE_DIR}/src/hostisa/${opt}/${ext}.lisp)
            endif()
            list(APPEND files ${f})
            string(APPEND rows " (\"${var}\" \"${host}\")")
        endif()
    endforeach()
    # the build's facts the script reads: the hosts with a table, the host CPU, the guest's estimate, each family's
    # facts of the host for the tables' choices (XSPE_WINDOW_FACTS: cmake/switch.cmake)
    if(NOT DEFINED XSPE_WINDOW_FACTS)
        set(XSPE_WINDOW_FACTS "nil")
    endif()
    if(NOT DEFINED XSPE_GPU_FACTS)
        if(XSPE_GPU STREQUAL "dx12")
            set(XSPE_GPU_FACTS ":dynamic")
        else()
            set(XSPE_GPU_FACTS "nil")
        endif()
    endif()
    set(facts ${XSPE_GEN_DIR}/hostisa_build.lisp)
    if(XSPE_HOST MATCHES "^(x86|x86_64|amd64)$")
        set(cpu x86-64)
    elseif(XSPE_HOST MATCHES "^(arm64|aarch64|a64)$")
        set(cpu arm64)
    else()
        set(cpu x86-64)
    endif()
    file(CONFIGURE OUTPUT ${facts} CONTENT
";;;; hostisa_build.lisp - this build's hosts for the frame's schedule (cmake/hostisa.cmake): do not edit
(in-package :isel)
(defparameter *kit-host-rows* '(${rows}))
(defparameter *kit-host-cpu* '${cpu})
(defparameter *kit-guest-ns* ${XSPE_HOSTISA_GUEST_US}000)
(defparameter *kit-facts* '((\"XSPE_WINDOW_HOST\" . ${XSPE_WINDOW_FACTS}) (\"XSPE_GPU\" . ${XSPE_GPU_FACTS})))
")
    set(out ${XSPE_GEN_DIR}/hostisa_kit.h)
    # a present path that is an ISA of src/isa (Vulkan): its commands and their waits (src/isa/vk/wait.lisp), and
    # the measured CPU prices of those commands (lavapipe's: the only device measured)
    set(api)
    if(XSPE_GPU MATCHES "^vk")
        set(api ${XSPE_VK} ${PROJECT_SOURCE_DIR}/src/isa/spirv/cost/mesa/lavapipe.lisp)
    endif()
    set(in ${XSPE_CORE} ${api} ${PROJECT_SOURCE_DIR}/src/isel/package.lisp ${XSPE_ISEL_GRV} ${XSPE_ISEL_HOSTISA} ${files} ${facts})
    add_custom_command(OUTPUT ${out}
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> "-DINPUT=${in}"
            -DSCRIPT=${PROJECT_SOURCE_DIR}/cmake/hostisa-kit.lisp -DOUT=${out} -P ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
        DEPENDS ctil ${in} ${PROJECT_SOURCE_DIR}/cmake/hostisa-kit.lisp ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
        COMMENT "hostisa: the kit's frame schedule"
        VERBATIM)
    target_sources(${target} PRIVATE ${out})
    string(TOUPPER ${XSPE_WAIT_HOST_IS} wait_u)
    target_compile_definitions(${target} PRIVATE CTIL_HOSTISA_TABLE="hostisa_kit.h" CTIL_WAIT_${wait_u})
endfunction()
