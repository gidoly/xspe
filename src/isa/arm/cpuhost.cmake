# SPDX-License-Identifier: GPL-3.0-or-later
# ARM CPU host declarations (src/files.cmake reads every ISA's cpuhost.cmake: an ISA with one is a CPU host):
#   XSPE_CPU_HOST_NAMES  the host names declared from this unified ISA directory (a64: AArch64)
#   PROCESSORS           the CMAKE_SYSTEM_PROCESSOR names (a regex) whose default host it is (cmake/hostdefault.cmake)
#   REC_FAMILY           the recompiler's host layer that writes its code (src/rec/emit<family>.lisp, gen<family>.lisp),
#                        none when it has no layer yet (src/files.cmake then names what it lacks)
# Its calling convention is a fact of the ABI (src/core/abi.lisp, DEFABI's :host), and its register names one of
# the ISA (DEFABI-ISA).
set(XSPE_CPU_HOST_NAMES a64)
set(XSPE_CPU_HOST_PROCESSORS_a64 "^(arm64|ARM64|aarch64|AARCH64)$")
set(XSPE_CPU_HOST_REC_FAMILY_a64 a64)
