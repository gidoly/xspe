# SPDX-License-Identifier: GPL-3.0-or-later
# File formats and codecs any machine may use, in load order.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/util.lisp
    ${CMAKE_CURRENT_LIST_DIR}/arena.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/picture.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gstruct.lisp
    ${CMAKE_CURRENT_LIST_DIR}/hosts.lisp
    ${CMAKE_CURRENT_LIST_DIR}/hid.lisp
    ${CMAKE_CURRENT_LIST_DIR}/hidkeys.lisp
    ${CMAKE_CURRENT_LIST_DIR}/hidpc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/hidpath.lisp
    ${CMAKE_CURRENT_LIST_DIR}/audout.lisp
    ${CMAKE_CURRENT_LIST_DIR}/synchip.lisp
    ${CMAKE_CURRENT_LIST_DIR}/synth.lisp
    ${CMAKE_CURRENT_LIST_DIR}/media.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../core/crypto/sha1.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../core/crypto/aes-modes.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../core/crypto/mac.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../core/crypto/sha256.lisp
    ${CMAKE_CURRENT_LIST_DIR}/inflate.lisp
    ${CMAKE_CURRENT_LIST_DIR}/deflate.lisp
    ${CMAKE_CURRENT_LIST_DIR}/zstd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/keyfile.lisp
    ${CMAKE_CURRENT_LIST_DIR}/png.lisp
    ${CMAKE_CURRENT_LIST_DIR}/elf.lisp
    ${CMAKE_CURRENT_LIST_DIR}/jclass.lisp
    ${CMAKE_CURRENT_LIST_DIR}/swf.lisp
    ${CMAKE_CURRENT_LIST_DIR}/abc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/iso.lisp
    ${CMAKE_CURRENT_LIST_DIR}/xdvdfs.lisp
    ${CMAKE_CURRENT_LIST_DIR}/net.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loopnet.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nethost.lisp
    ${CMAKE_CURRENT_LIST_DIR}/netdns.lisp
    ${CMAKE_CURRENT_LIST_DIR}/window.lisp)
