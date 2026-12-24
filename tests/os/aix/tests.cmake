# SPDX-License-Identifier: GPL-3.0-or-later
# AIX (src/os/aix), in any build:
# - lower_os_aix: imports bound by library and symbol, served or refused with no errno value
#   (aix.lisp, tests/golden/os_aix.out)
block()
    set(XSPE_LISP)
    include(${PROJECT_SOURCE_DIR}/src/os/aix/files.cmake)
    xspe_lower_test(os_aix ${XSPE_CORE} ${XSPE_LIB} ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/aix.lisp)
endblock()
