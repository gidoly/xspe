<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/os/horizon/kernel: Horizon's kernel, high-level emulated

Package `OS.HORIZON.KERNEL`, an HLE area of the Switch (`XSPE_MACHINE=nx`,
`XSPE_MACHINE_HLE_AREAS`): the threads of a process and their
synchronization, on the thread machinery (src/core/sched/README.md), which runs
them deterministically on one host thread or each on a host thread
(`XSPE_THREADS_HOST`, and a run's `--deterministic`). The area reads the SVC table made from
ScarletNX's `hos.svc` and committed (src/os/horizon/gen/svc.lisp,
cmake/horizon.cmake). The binary (src/sys/nx/main.lisp) boots the program
on it (`boot.lisp`).

| File | What |
|---|---|
| `package.lisp` | `OS.HORIZON.KERNEL` |
| `svc.lisp` | `defsvc`: an SVC's body, its arguments and results in the registers the table gives |
| `thread.lisp` | the results, the threads beside the machinery's table (A64 registers, entry, stack, TLS with the thread's own handle at 0x110 from HOS 22.0.0 on, handle), the handles and their kinds (a thread, an IPC session), the policy hooks, the thread SVCs, `+time-deterministic-epoch+` and `host-time-usec` shared with `time` and `nn::sync`, a request that waits in the kernel (`request-park`: its SVC runs again when the wait ends, its reply written then); an SVC of 0x8000 or above goes to the nn hooks' trap (`hook-trap`, src/os/horizon/nn); `os-code-gone`, code that went (ldr:ro's unload), which the recompiler defines again to drop its blocks |
| `sync.lisp` | mutexes and condition variables in guest memory, address arbitration, WaitSynchronization (on threads and events) |
| `event.lisp` | events that the services keep and signal (kind `handle-event`), and the events of CreateEvent with their writable end (kind `handle-wevent`); SignalEvent, ClearEvent, ResetSignal. The machine's parameters fix the table (`+event-max+`, src/os/horizon/params.lisp): each device's events at fixed slots from the boot on, then one slot for each handle and each service object, for the events a request makes |
| `vmem.lisp` | the process's memory map: blocks of state, permission and attribute, from the boot's modules, main stack and TLS blocks; `vm-find-free` scanning free ASLR pages; `vm-record-stack` recording each thread's mapped RW stack VMA (versioned by `*vm-unmap-gen*`) for the generalized `:stack` subspace (`src/rec/stack.lisp`); the account of the memory it uses (GetInfo 7 and 22), and the line the run's summary gives the heap a program set (`vm-say-heap`: the heap apart from the total it was told, each size exact); `vm-mapped` and `vm-mapped-run` for mapped-range checks; SetHeapSize, SetMemoryPermission, SetMemoryAttribute, SetGpuMemoryAttribute, QueryMemory; MapMemory and UnmapMemory (a copy); MapPhysicalMemory and UnmapPhysicalMemory, in the alias region, in the account; the check of an IPC user buffer; transfer memory (kind `handle-tmem`); OutputDebugString, of the bytes the map lets the program read. The map is a record only: the wide space has no permissions. It has the console's blocks at most: the application slab's 20000 with no system resource; with one, the table's 65536, a limit of xspe, not of the console. A change past it answers OutOfResource, and the log names the limit and the change |
| `codemem.lisp` | the views of the process's own memory: MapProcessMemory and UnmapProcessMemory (SharedCode), MapProcessCodeMemory and UnmapProcessCodeMemory (AliasCode, with the table of code views that a part unmap cuts), SetProcessMemoryPermission; code memory (kind `handle-codemem`): CreateCodeMemory and ControlCodeMemory (the owner and the slave, two views of the same pages with the `codemem-alias` switch: a block at `+codemem-base+` for each object). Each other view is a copy, written back at the unmap, as ScarletNX's without its alias pool; the map and unmap of a code view and the lowest free address for views (`cm-map-code`, `cm-unmap-code`, `cm-find-free`) are ldr:ro's too (src/os/horizon/service/ldr.lisp) |
| `shmem.lisp` | shared memory that the services write and the program maps (kind `handle-shmem`), its bytes in a backing block (`+shm-base+`): eight of 1 MiB, then one of 0x1100000 bytes for pl's shared fonts (`pl-make`, `*pl-shm*`, `*pl-off*`, `*pl-size*` shared with `service/pl.lisp` and `nn/pl.lisp`); MapSharedMemory, UnmapSharedMemory, and `shm-map-free` (`UNVERIFIED`, mapping a shared memory at a free ASLR address for nn hooks): mle copies the block to the mapping and back, hle makes the mapping a second view of the block (the `shm-alias` switch, core's `host-wmem-alias`, `src/core/mem.lisp`) |
| `info.lisp` | GetInfo, GetSystemInfo, GetProcessInfo, SetProcessActivity, TerminateProcess, CreateResourceLimit, SetResourceLimitLimitValue, and ResetSignal (`UNVERIFIED` batch parity from ScarletNX's `svc_mem.c` and `svc.c`) |
| `svc_extra.lisp` | `UNVERIFIED` batch SVCs: SetUnsafeLimit, MapPhysicalMemoryUnsafe, UnmapPhysicalMemoryUnsafe, MapInsecureMemory, UnmapInsecureMemory, QueryProcessMemory, CreateInterruptEvent, ReadWriteRegister, and SleepSystem |
| `svc_debug.lisp` | `UNVERIFIED` debug session and child-process SVCs: GetDebugFutureThreadInfo, GetLastThreadInfo, DebugActiveProcess, BreakDebugProcess, TerminateDebugProcess, GetDebugEvent, ContinueDebugEvent, Get/SetDebugThreadContext, Query/Read/WriteDebugProcessMemory, GetDebugThreadParam, CreateProcess, and StartProcess |
| `dispatch.lisp` | the SVC dispatch, made from the `defsvc` forms |
| `boot.lisp` | a binary's launch on the kernel (`horizon-boot`: the kernel, IPC and the services reset, the file system's launch, the nn hooks' install, the main thread) and its run (`horizon-run`; a stop is said, and a deadlock names each thread that waits, its wait kind and the word or address it waits on: `horizon-say-waits`) and its lines in the run's summary (`horizon-summary`, which the machine's `machine-summary` calls however the run ended: the services the program asked for that the kit does not serve, `not-served-say`, and the heap the program set, `vm-say-heap`), loaded after every area |

The SVCs: CreateThread, StartThread, ExitThread, SleepThread (a sleep, or
the three yields), GetThreadPriority, SetThreadPriority, GetCurrentProcessorNumber, GetSystemTick, GetThreadId (the ids from 0x50, the main thread first),
GetProcessId (0x51), GetThreadCoreMask,
SetThreadCoreMask, SetThreadActivity and GetThreadContext3 (a pause:
the deterministic mode does not pick a paused thread; in the host mode it
waits at its next SVC, and the caller waits for that), SynchronizePreemptionState (the TLS's
interrupt flag cleared), CloseHandle (of a thread or a session), ExitProcess, Break, ReturnFromException, ArbitrateLock,
ArbitrateUnlock, WaitProcessWideKeyAtomic, SignalProcessWideKey,
WaitForAddress, SignalToAddress, WaitSynchronization (on threads and
events), CancelSynchronization, CreateEvent, SignalEvent, ClearEvent, ResetSignal, MapSharedMemory, UnmapSharedMemory,
GetInfo (each id that ScarletNX answers), GetSystemInfo, GetProcessInfo, SetProcessActivity, TerminateProcess, CreateResourceLimit, GetResourceLimitLimitValue,
SetResourceLimitLimitValue, GetResourceLimitCurrentValue and GetResourceLimitPeakValue (`info.lisp`), SetHeapSize,
SetMemoryPermission, SetMemoryAttribute, SetGpuMemoryAttribute, QueryMemory, QueryProcessMemory, MapMemory, UnmapMemory,
MapPhysicalMemory, UnmapPhysicalMemory, SetUnsafeLimit, MapPhysicalMemoryUnsafe, UnmapPhysicalMemoryUnsafe, MapInsecureMemory, UnmapInsecureMemory,
CreateInterruptEvent, ReadWriteRegister, SleepSystem, MapProcessMemory, UnmapProcessMemory,
SetProcessMemoryPermission, MapProcessCodeMemory, UnmapProcessCodeMemory,
CreateCodeMemory, ControlCodeMemory,
CreateTransferMemory, UnmapTransferMemory (NotImplemented, as ScarletNX), FlushEntireDataCache, FlushDataCache,
InvalidateProcessDataCache, StoreProcessDataCache and FlushProcessDataCache
(nothing to do: guest memory is the host's), KernelDebug and ChangeKernelTraceState (nothing), OutputDebugString (the
text in the log, through the staging area). Their
checks, results and their order are ScarletNX's (`svc.c`, `sync.c`, ported
from Eden), with the process's defaults before an NPDM says: cores 0-3,
priorities 4-63. IPC (src/os/horizon/ipc, with the services of src/os/horizon/service,
loaded inside this area before `dispatch.lisp`) adds ConnectToNamedPort, ManageNamedPort, SendSyncRequest,
SendSyncRequestLight, ReplyAndReceiveLight, SendSyncRequestWithUserBuffer, and SendAsyncRequestWithUserBuffer; its sessions
are handles of the kind `handle-session`, and CloseHandle frees one
(`handle-closed`, which the IPC area defines again).

The policy: in the deterministic mode the four cores take turns, each
running its ready thread of highest priority whose core mask has it, the
least recently run among equals; a woken or started thread of higher
priority ends the running thread's slice. A mutex's owner runs at the
priority of the best thread that waits for it, and goes back to its own
when it hands the mutex over (`sync.lisp`, as ScarletNX's `sync.c`). A
machine's run is on the deterministic scheduler with `--deterministic`
(`horizon-threads`, which nx's and ounce's `apply-options` call), and on
host threads otherwise. In the host mode the host's scheduler runs
every ready thread, and the kernel's read-modify-writes of guest words are
host compare-and-swaps, as the guest's exclusives are (the `a64-cas`
switch).

Not done yet: the region of a shared memory's map,
MapMemory and UnmapMemory, CreateEvent and
SignalEvent, the other objects WaitSynchronization takes,
CancelSynchronization, the thread's TLS contents beyond its address, and
the binary's use of the kernel.

Tests (tests/os/horizon): `horizon_kernel` runs the five parts of
`kern.s` (an NRO that `mkfix.cmake` makes, no game content) in the
deterministic mode, and `lower_horizon_kernel_host` lowers the first four in the
host mode; both print the results the parts wrote, with golden files. Part
5 is the scheduler's choices on one core: a thread started at a better
priority runs before StartThread returns, a thread behind one that spins
moves to an idle core of its mask, and a mutex's owner runs at its waiter's
priority, then at its own after the handover.
`horizon_svc_regs` reads every register after an SVC, which leaves what the
console leaves (`svc-registers-gone` in `thread.lisp`): x8 to x17 are 0. The
vector registers that a function need not keep are 0 after a switch.
`kit_nx_svc_regs` runs the same program in a kit.
`horizon_vmem` calls the memory SVCs and OutputDebugString on a thread's
registers, on a map with a module, the main stack and the TLS blocks, each
answer against ScarletNX's; then the physical memory, the GPU's attributes,
an IPC user buffer, the views of the process's memory and code memory, the
pause and the context of a second thread, and the resource limit's values. `horizon_kobj` calls the SVCs of events and shared memory on a thread's
registers: the waits, the clears, the maps and their refusals; then the
event table's size, a device's event that an unref does not free, and a
handle table full of events with slots still free. `horizon_kobj_hle` runs
the same in an hle build, whose maps share the pages (the `shm-alias`
switch); `horizon_alias` and `lower_horizon_alias` check those shared pages
on the reference and on the unix resolute. `horizon_codemem_alias` writes
through code memory's owner and reads the slave, with the `codemem-alias`
switch. `horizon_nvdrv` (the services'
tests) parks a request and lets it come again. With the request parked with no
deadline and a second thread on an address, it runs the threads: the run stops
at once as a deadlock, and the report names both waits. `horizon_kern_fs_ldr_batch` checks the `UNVERIFIED` batch of SVCs, light sessions, named ports, loader relocations/arrays, and FS paths.
