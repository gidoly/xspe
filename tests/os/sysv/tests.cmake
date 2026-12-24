# SPDX-License-Identifier: GPL-3.0-or-later
# System V Release 4 (src/os/sysv), in any build:
# - lower_os_sysv: imports bound by library and symbol, and served with each supplement's constants
#   (sysv.lisp, tests/golden/os_sysv.out)
block()
    set(XSPE_LISP)
    include(${PROJECT_SOURCE_DIR}/src/os/sysv/files.cmake)
    xspe_lower_test(os_sysv ${XSPE_CORE} ${XSPE_LIB} ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/sysv.lisp)
endblock()
