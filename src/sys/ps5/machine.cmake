# SPDX-License-Identifier: GPL-3.0-or-later
# The PlayStation 5 (src/sys/ps5/README.md): its CPU is x86-64 (src/isa/x86
# as a guest, interpreted as the PS4's), its GPU's shader ISA RDNA
# (src/isa/rdna: encodings, and the render-target tiling the display reads
# its buffers with), its command processor's packets PM4 (src/isa/pm4,
# with gfx10's; not the PS4's pair onto Vulkan, which is GCN's). The executable loader, the
# CPU, the display and the kernel's HLE are the Orbis ones the PS4 and the
# PS5 share (src/os/orbis, loaded first, XSPE_MACHINE_BASE), with the PS5's
# differences here. No recompiler and no isel pair yet: the guests run in
# their interpreters.
# the machine's short name, its maker and its kind, for the front ends (docs/systems/machines.md, "The names")
set(XSPE_MACHINE_NAME "PlayStation 5")
set(XSPE_MACHINE_MAKER "Sony")
set(XSPE_MACHINE_KIND home)
set(XSPE_GUESTS x86 rdna pm4)
# GPU hosts routed through the shared host-neutral core:gfx + core:grv interface
# (Vulkan SPIR-V, Direct3D 12 DXIL)
set(XSPE_MACHINE_GPUS vk dx12)
# the Orbis family's shared area, before the machine's own files; its
# build-time parameters for this machine (SELF magic, address layout)
set(XSPE_MACHINE_OS orbis)
set(XSPE_ORBIS_PARAMS ${CMAKE_CURRENT_LIST_DIR}/params.lisp)
# the Orbis/Prospero kernel/services and the PS5's libraries (by NID and raw
# SYSCALL), in service areas of their own: nothing of the loader, the CPU, the
# memory map or the display depends on them (they call its hooks). Built in hle
# and mle modes (XSPE_SERVICES=ON): hle also patches shipped libc.prx exports
# (build-has :hle, libc.lisp), while mle runs shipped modules unmodified on the
# Prospero kernel syscalls and services. XSPE_MODE=lle leaves them out.
set(XSPE_MACHINE_MODES hle mle lle)
set(XSPE_MACHINE_AREAS os/orbis/hle sys/ps5/hle)
set(XSPE_MACHINE_SERVICE_AREAS os/orbis/hle sys/ps5/hle)
# the binary only: the entry
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
# the calling convention its programs are compiled to (src/core/abi.lisp: the HLE's arguments, the stack's facts)
set(XSPE_MACHINE_ABI sysv-x86-64)
