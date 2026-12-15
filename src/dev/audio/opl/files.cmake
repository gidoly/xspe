# SPDX-License-Identifier: GPL-3.0-or-later
# Yamaha's OPL2 and OPL3 (opl.lisp): the register files, the timers and the status over the audio state's FM voices
# (src/core/audio/audfm.lisp). A machine lists dev/dev before it.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/opl.lisp)
