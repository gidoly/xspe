# SPDX-License-Identifier: GPL-3.0-or-later
# The GNU Hurd (src/os/hurd), in any build:
# - lower_os_hurd: MIG's requests served (hurd.lisp, tests/golden/os_hurd.out)
set(os_hurd_in ${XSPE_CORE} ${XSPE_LIB})
block(SCOPE_FOR VARIABLES PROPAGATE os_hurd_in)
    set(XSPE_LISP)
    include(${PROJECT_SOURCE_DIR}/src/os/hurd/files.cmake)
    list(APPEND os_hurd_in ${XSPE_LISP})
endblock()
xspe_lower_test(os_hurd ${os_hurd_in} ${CMAKE_CURRENT_LIST_DIR}/hurd.lisp)
# - os_hurd_regen: tools/osgen on the pinned files would change none of the committed ones
if(XSPE_REGEN)
    find_package(Python3 COMPONENTS Interpreter REQUIRED)
    add_test(NAME os_hurd_regen COMMAND ${Python3_EXECUTABLE} -I ${PROJECT_SOURCE_DIR}/tools/osgen/osgen.py
        --src ${CMAKE_BINARY_DIR}/osgen-src --fetch --check hurd)
endif()
