# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for 32-bit ARM (AAPCS32, little-endian).
xspe_cabi_target(arm-aapcs
    ABI aapcs32
    DEFISA state.lisp
    ORDER 4
    PREDEF __arm__ 1 __ARMEL__ 1)
