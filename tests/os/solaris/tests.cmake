# SPDX-License-Identifier: GPL-3.0-or-later
# Oracle Solaris (src/os/solaris), in any build:
# - lower_os_solaris: libc imports bound by symbol, served and refused for AMD64 and SPARC
#   (solaris.lisp, tests/golden/os_solaris.out)
block()
    set(XSPE_LISP)
    include(${PROJECT_SOURCE_DIR}/src/os/solaris/files.cmake)
    xspe_lower_test(os_solaris ${XSPE_CORE} ${XSPE_LIB} ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/solaris.lisp)
endblock()
