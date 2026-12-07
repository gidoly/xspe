<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/horizon/service: Horizon's services

Package `SYS.HORIZON.SERVICE`. Each service is a file of `defservice`
forms (src/sys/horizon/ipc/iface.lisp): the bodies of its IPC commands, on
the interface table that `tools/swipcgen` generates from ScarletNX's
`.swipc` files, and from the copies that xspe keeps here of the files
that ScarletNX removed (`fs.swipc`, `time.swipc`, `pl.swipc`) and the copies of the files of the services it ports
(`acc.swipc`, `vi.swipc`, `am.swipc`, `hid.swipc`, `nvdrv.swipc`)
(src/sys/horizon/ipc/gen/ifaces.lisp). The IPC area
(src/sys/horizon/ipc/README.md) loads this area before its `dispatch.lisp`,
which makes each interface's dispatch from the bodies. The behaviour is
ScarletNX's (`src/nx/hle/services/`, [SCARLETNX]).

| File | What |
|---|---|
| `package.lisp` | `SYS.HORIZON.SERVICE` |
| `sm.lisp` | `sm:`: GetServiceHandle (a stand-in for a service the kit does not have), RegisterService, UnregisterService, their TIPC forms; sm's results |
| `set.lisp` | `set` and `set:sys`: the 18 languages, the region, the nickname, the firmware version 12.1.0, the settings of the run (`set-reset`); the settings result |
| `fs.swipc` | fsp-srv's interfaces: a copy of ScarletNX's at 3e55ae45, which it no longer has (it answers `nn::fs` natively) |
| `time.swipc`, `pl.swipc` | the interfaces of time:a and time:s, and of pl:u and pl:s: copies of ScarletNX's at 8faabf08 and d0e7cedb, before it answered them natively; pl has no bodies here yet, so each of its commands answers as a stub, counted |
| `fsp.lisp` | `fsp-srv`: the RomFS as an IStorage, the saves and the SD card as IFileSystems, their IFiles and IDirectories, on the storage of src/sys/horizon/fs (README.md there) |
| `acc.swipc`, `vi.swipc`, `am.swipc`, `hid.swipc`, `nvdrv.swipc` | copies of ScarletNX's at 6954af42 (`vi.swipc` because `am.swipc` names its IHOSBinderDriver: vi has no bodies here yet) |
| `gsv.swipc`, `native_video.swipc` | the Switch 2's gsv and native video interfaces: copies of ScarletNX's at 6954af42 |
| `gsv.lisp` | the Switch 2's graphics supervisor (am's GetGraphicsSupervisor, 2000): its UserSession (the native memories and images, CalculateNativeImageSize, the video memory pools), the camera context with no camera (each command but Initialize, Finalize and GetEvent answers DeviceNotDetected, 452-3), the frame, chat, sync, GPU and video sessions, vi2's limits |
| `time.lisp` | `time:u`, `time:a`, `time:s`: the steady clock and the system clocks on the virtual clock (2026-01-01 at the boot of a deterministic run, the host's time in the host mode), their shared memory, the UTC zone and its calendar, the snapshots; time:u's writes refused (NoCapability); time's results |
| `acc.lisp` | `acc:u0`, `acc:u1`, `acc:su`: one user (ScarletNX's first, "Player"), open since the launch; its profile with no picture; a network service account with no server (no token, no license, no online account); acc's results |
| `am.lisp` | `appletOE`, `appletAE`: the application proxy and its objects; the message queue (focus, performance mode, the start-up logo), focus and operation mode (*AM-DOCKED*), the self and window controllers, the lock accessors, the expected volumes, the launch parameter (the preselected user) in a storage; am's results |
| `hidlay.lisp` | HID's shared memory layout: each size and offset of ScarletNX's `hid_layout.h`, under its name there, and their checks |
| `hid.lisp` | `hid`: the shared memory and its rings, sampled at 60 Hz of the virtual clock (`services-tick`); one controller, the host's pad 0 (HOST-PAD-STATE, HOST-PAD-AXES) on Npad No1; the styles and Npad ids the program takes, the hold type, the style set update events; the touch screen, keyboard, mouse and debug pad sampled empty; vibration values kept; hid's results |
| `nvmem.lisp` | nvdrv's memory devices and the ioctls' scratch buffer: `/dev/nvmap`'s handles (numbered 1 to 8191, a freed number out last, a mapped handle pinned) and `/dev/nvhost-as-gpu`'s GPU address space (the allocator, first fit in 64 KiB units from 0x4_0000_0000; the mappings' pieces; MAP_BUFFER_EX, UNMAP_BUFFER, REMAP, the regions) on src/isa/sm53's page runs |
| `nvdrv.lisp` | `nvdrv`, `nvdrv:a`, `nvdrv:s`, `nvdrv:t`: the fds, an nvhost-gpu fd's channel and its syncpoint (src/isa/sm53's, from 20 to 127), nvhost-ctrl's event slots on kernel events, nvhost-ctrl-gpu's GM20B, nvhost-gpu's submissions to src/isa/sm53's channels, which run on the calling thread and at each tick (mle) or on a GPU thread, unit 0 of src/sched (hle: the `gpu-thread` switch); the blocking syncpoint waits, which park the IPC request in the kernel (mle) or are answered Timeout at once (hle: the `nv-short-wait` switch). With the GPU model ga10f (the Switch 2's, src/isa/sm53/model/ga10f.lisp), chosen at build time: nvhost-ctrl-gpu's Ampere (the characteristics of 0xD0 bytes, the TPC mask, the SMs, the engine info), nvhost-gpu's OPEN and GET_USER_SYNCPOINT, `/dev/nvhost-tsg-gpu` and its binds, and the GPU addresses below the end of the guest's space (`nvmem.lisp`: the free ranges from the first unit, the allocator's own addresses past it) |
| `hooks.lisp` | the IPC area's hooks for the services: `services-reset` (each service's reset), `services-tick` (hid's samples, the GPU's waits), `obj-freed` (fsp-srv's slots, am's storages and lock accessors back when an object's last reference goes) |

To add a service: add its `.swipc` file to `XSPE_SWIPCGEN_ARGS`
(cmake/horizon.cmake), run the target `horizon_ipc_gen` (in a build with
`-DXSPE_REGEN=ON -DXSPE_SCARLETNX_DIR=...`) and commit the table, then write a file
of `defservice` forms here and add it to `files.cmake` before `hooks.lisp`;
a service with state to reset or slots to free adds its part there. A
`defservice` prefix makes names (PREFIX-COMMAND): choose one that names no
function of the packages the area uses (`ifile`, not `file`). A command with no
body is answered as a stub and counted (src/sys/horizon/ipc/README.md).

Not ported yet: the key code maps of set (GetKeyCodeMap); fsp-srv's save
data info readers, device operator, event notifiers and multi-commit
manager (stubs, counted); acc:su's registration, deletion and profile editor (it writes ScarletNX's users.ini); am's library applets, ExecuteProgram and the user channel, the movie maker, the graphics supervisor; hid:sys, the six-axis sensors (their rings stay empty), Joy-Con splits and merges, an Ounce's mouse modes (each answered as a stub, counted); nvdrv's host1x channels (nvhost-nvdec, nvhost-vic) and the Ounce's devices other than the TSG; pl and the other services.

Tests: `horizon_ipc` and `horizon_ipc_run` (tests/sys/horizon,
src/sys/horizon/ipc/README.md); `horizon_fs` (fsp-srv on a synthetic RomFS,
save and SD card, with its refusals) and `horizon_fs_run` (`fsread.s`: A64
code that reads a RomFS file through sm and fsp-srv); `horizon_time`, `horizon_acc`, `horizon_am`, `horizon_hid` (each service through sm, as a program calls it at its boot: each `ok` line checks an answer against ScarletNX's); `horizon_amhid_run` (`amhid.s`: A64 code that opens the application proxy and its message event, takes the messages, then maps hid's shared memory and reads Npad No1's latest state); `horizon_nvdrv` (nvdrv through sm: each `ok` line checks an answer against ScarletNX's `nvdrv_service.c`, then a pushbuffer that a GPU channel runs, the blocking waits and the syncpoint limit; `horizon_nvdrv_hle` the same in an hle build: the GPU thread's turns, the waits answered at once; `horizon_nvdrv_ounce` with the GPU model ga10f and the Switch 2's parameters: the TSG, the Ampere's characteristics, the GPU addresses below the guest's end, against ScarletNX's cases); `horizon_hid_layout` (the layout's values with their names) and `horizon_hid_layout_scarletnx` (that test's golden file against ScarletNX's `hid_layout.h`, tests/sys/horizon/hidlay.cmake).

The Switch 2's services (`gsv.lisp`): am's GetGraphicsSupervisor answers
only on the ounce machine. The nx machine refuses it by name, as a command
that the Switch does not have (UnknownMethodId; `+AM-GRAPHICS-SUPERVISOR+`
in each `params.lisp`). ScarletNX answers it on each machine, but no source
shows a Switch firmware with command 2000. The TV size (`*AM-TV-2160*`) comes from
the ounce machine's `--tv-resolution`. Not ported yet: gsv's syncpoint
cache and its waits, the KUserWorker's GPU memory and maps, Map, Unmap and
QueryNativeImage, the codec's commands, vi2's displays, clients and
presents (stubs, counted). The graphics supervisor in the list above is
now ported. Tests: `horizon_gsv` (am and gsv through sm: the memories, the
images and their sizes, the pools, the sessions and the TV size, each
`ok` line against ScarletNX's) and `horizon_camera` (the camera context
with no camera), both with the ounce machine's parameters, and
`horizon_gsv_nx` (the nx machine's refusal of command 2000).
