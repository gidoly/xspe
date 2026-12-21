# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for AArch64 (AAPCS64).
xspe_cabi_target(aarch64-aapcs
    ABI aapcs64
    DEFISA state.lisp
    HOST_MACRO __aarch64__
    ORDER 2
    PREDEF __aarch64__ 1)

xspe_cabi_target(aarch64-darwin
    ABI aapcs64
    DEFISA state.lisp
    ELF OFF
    PREDEF __aarch64__ 1 __arm64__ 1 __APPLE__ 1 __MACH__ 1)
