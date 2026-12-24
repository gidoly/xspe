<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/os/mach: what the Mach kernels share

Package `OS.MACH`. Only the facts that are the same in XNU (`src/os/darwin`) and GNU Mach (`src/os/hurd`): the
numbers of the four traps that give a task its own ports, and the port names that xspe gives them. A port's name is
the task's own value, so these names are a choice of xspe, not a fact.

The two kernels differ in the message header and in the body (GNU Mach's messages have a type before each item; XNU's
do not), so each layer declares its own messages.

The trap numbers are [GNUMACH]'s `include/mach/syscall_sw.h` and [XNU-SYSCALLS].
