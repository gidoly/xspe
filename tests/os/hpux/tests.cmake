# SPDX-License-Identifier: GPL-3.0-or-later
# HP-UX (src/os/hpux), in any build:
# - lower_os_hpux: imports bound by library and symbol, served or refused with no errno value
#   (hpux.lisp, tests/golden/os_hpux.out)
block()
    set(XSPE_LISP)
    include(${PROJECT_SOURCE_DIR}/src/os/hpux/files.cmake)
    xspe_lower_test(os_hpux ${XSPE_CORE} ${XSPE_LIB} ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/hpux.lisp)
endblock()
