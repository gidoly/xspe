# SPDX-License-Identifier: GPL-3.0-or-later
# Horizon's kernel, high-level emulated (README.md), in load order, on the
# thread machinery (src/core/sched, first), on the SVC table (src/os/horizon/gen/svc.lisp,
# made from ScarletNX's hos.svc and committed: cmake/horizon.cmake). IPC and its services (src/os/horizon/ipc) load inside it;
# dispatch.lisp comes after every SVC, and boot.lisp (a binary's launch on
# the kernel) after every area.
include(${CMAKE_CURRENT_LIST_DIR}/../../../core/sched/files.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/svc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/thread.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sync.lisp
    ${CMAKE_CURRENT_LIST_DIR}/event.lisp
    ${CMAKE_CURRENT_LIST_DIR}/vmem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/shmem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/codemem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/info.lisp
    ${CMAKE_CURRENT_LIST_DIR}/svc_extra.lisp
    ${CMAKE_CURRENT_LIST_DIR}/svc_debug.lisp
    ${CMAKE_CURRENT_LIST_DIR}/session.lisp)
# IPC and its services (src/os/horizon/ipc): their SVCs come before the dispatch
include(${CMAKE_CURRENT_LIST_DIR}/../ipc/files.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/dispatch.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp)
