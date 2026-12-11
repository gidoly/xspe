<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/horizon/service: Horizon's services

Package `SYS.HORIZON.SERVICE`. Each service is a file of `defipc-command`
forms (src/sys/horizon/ipc/README.md, "Declarations"): each IPC command
declared once, its prototype and its body together; its interface is
declared in src/sys/horizon/ipc/ifaces.lisp. The IPC area
(src/sys/horizon/ipc/README.md) loads this area before its `dispatch.lisp`,
which makes each interface's dispatch from the bodies. The behaviour is
ScarletNX's (`src/nx/hle/services/`, [SCARLETNX]).

| File | What |
|---|---|
| `package.lisp` | `SYS.HORIZON.SERVICE` |
| `sm.lisp` | `sm:`: GetServiceHandle (a stand-in for a service the kit does not have; its name goes to the IPC area, which lists it when the run ends), RegisterClient / DetachClient (`UNVERIFIED`), RegisterService, UnregisterService, their TIPC forms; sm's results |
| `set.lisp` | `set` and `set:sys`: the 18 languages, `GetKeyCodeMap`/`GetKeyCodeMap2` (UNVERIFIED, 4 KiB key code map tables per layout), `GetSettingsItemValueSize`/`GetDebugModeFlag`/`GetMiiAuthorId`/`SetShutdownRtcValue` (`UNVERIFIED`), the region, the nickname, the firmware version 12.1.0, the settings of the run (`set-reset`); the settings result |
| `fsp.lisp` | `fsp-srv`: the RomFS as an IStorage, the saves and the SD card as IFileSystems, their IFiles and IDirectories, on the storage of src/sys/horizon/fs (README.md there); save data info readers (0 entries), extra data mask reads, device operator, event notifiers, transfer prohibiter, and multi-commit manager (`Add`/`Commit`) (UNVERIFIED) |
| `gsv.lisp` | the Switch 2's graphics supervisor (am's GetGraphicsSupervisor, 2000): its UserSession (the native memories and images, CalculateNativeImageSize and CalculateInterModuleImageRequirements, MapNativeImage, UnmapNativeImage and QueryNativeImage, the video memory pools), the camera context with no camera (each command but Initialize, Finalize and GetEvent answers DeviceNotDetected, 452-3), the frame, chat, sync, GPU, video context and `INativeVideoCodec` (14 codec commands, syncpoint fences, input/output queues, `UNVERIFIED`) sessions, vi2's limits |
| `time.lisp` | `time:u`, `time:a`, `time:s`: the steady clock and the system clocks on the virtual clock (2026-01-01 at the boot of a deterministic run, `kernel/thread.lisp`'s `host-time-usec` in the host mode), their shared memory, `GetTestOffset`/`GetRtcValue`/`IsRtcResetDetected`/`GetSetupResultValue`/`GetInternalOffset`/`GetStandardUserSystemClockAutomaticCorrectionUpdatedTime` (`UNVERIFIED`), the UTC zone and its calendar, the snapshots; a file's date on the guest's clock (the guest's now less the age of the file on the host); time:u's writes refused (NoCapability); time's results |
| `acc.lisp` | `acc:u0`, `acc:u1`, `acc:su`: up to 8 users in memory (starting with ScarletNX's first, "Player", open since launch), registration (`BeginUserRegistration`/`CompleteUserRegistration`), deletion (`DeleteUser`), ordering (`SetUserPosition`), and profile editor (`IProfileEditor` `Get`/`GetBase`/`GetImageSize`/`LoadImage`/`Store`/`StoreWithImage`) (UNVERIFIED, no host `users.ini` persistence yet); default picture (`accpic.lisp`: a JPEG of 256x256, 12227 bytes); a network service account with no server (no token, no license, no online account); acc's results |
| `am.lisp` | `appletOE`, `appletAE`, `grc:c`: the application proxy and its objects; the message queue (focus, performance mode, the start-up logo), focus and operation mode (*AM-DOCKED*), the self and window controllers (including exit lock/fatal counters, screenshot/album flags, and Ounce recording/sharing/copyright/audio flags, `UNVERIFIED`), the lock accessors, the expected volumes, the launch parameter (the preselected user) in a storage, CreateStorage, the user channel (8 storages, copied at the unpop, the last first), empty play-statistics queries (`110`, `111`), Switch 2 startup hooks (`320`, `321`, `330`), library applets, `ExecuteProgram` (`120`, stops like `Exit`, `UNVERIFIED`), GPU error handler (`UNVERIFIED`), and movie maker / `grc:c` offscreen layers (`CreateMovieMaker`, `IMovieMaker`, `grcsrv::IMovieMaker`, `grc:c`, `UNVERIFIED`); am's results |
| `apm.lisp` | `apm`, `apm:p`, `apm:am`: the performance mode as am's, each mode's configuration (Config7 at first, only nn::apm's sixteen kept), and am's SetCpuBoostMode |
| `hidlay.lisp` | HID's shared memory layout: each size and offset of ScarletNX's `hid_layout.h`, under its name there, and their checks |
| `hid.lisp` | `hid`: the shared memory and its rings, sampled at 60 Hz of the virtual clock (`services-tick`); 8-player controller sources (HOST-PAD-STATE, HOST-PAD-AXES), Joy-Con split/merge and Switch 2 native/mouse styles (`UNVERIFIED`); the styles and Npad ids the program takes, the hold type, the style set update events; touch screen sampling (`UNVERIFIED`), six-axis sensor LIFOs and at-rest checks (`UNVERIFIED`), keyboard/mouse/debug pad sampled empty; 8x2 motor vibration tracking with peak hold (`UNVERIFIED`); an Ounce's mouse mode (Jcms and Nmouse transfer memories, sensor and pointer rings, cursor visibility and pointer ranges/positions, `SetMouseLibraryVersion`); `hid:sys` served via `stub_ok`; hid's results |
| `nvmem.lisp` | nvdrv's memory devices and the ioctls' scratch buffer: `/dev/nvmap`'s handles (numbered 1 to 8191, a freed number out last, a mapped handle pinned), `/dev/nvhost-as-gpu`'s GPU address space (the allocator, first fit in 64 KiB units from 0x4_0000_0000; the mappings' pieces; MAP_BUFFER_EX, UNMAP_BUFFER, REMAP, the regions) on src/isa/sm53's page runs, and host1x's 32-bit IOVA table (`[0x1000_0000, 0x1_0000_0000)` in 64 KiB pages, UNVERIFIED) |
| `nvdrv.lisp` | `nvdrv`, `nvdrv:a`, `nvdrv:s`, `nvdrv:t`: the fds, `Initialize`/`MapSharedMem`/`GetStatus`/`SetAruid*`/`DumpStatus`/`InitializeDevtools`/`SetGraphicsFirmwareMemoryMarginEnabled` (UNVERIFIED), an nvhost-gpu fd's channel and its syncpoint (src/isa/sm53's, from 20 to 127), nvhost-ctrl's event slots on kernel events (`MODULE_MUTEX`/`MODULE_REGRDWR` answered success, UNVERIFIED), nvhost-ctrl-gpu's GM20B, nvhost-gpu's submissions to src/isa/sm53's channels, which run on the calling thread and at each tick (mle) or on a GPU thread, unit 0 of src/sched (hle: the `gpu-thread` switch); the blocking syncpoint waits, which park the IPC request in the kernel (mle) or are answered Timeout at once (hle: the `nv-short-wait` switch); host1x channels (`/dev/nvhost-nvdec`, `/dev/nvhost-vic`, `/dev/nvhost-nvjpg`, `/dev/nvhost-nvenc`, `/dev/nvhost-msenc`: syncpoints, waitbase, 32-bit IOVA map/unmap, clock rate, immediate syncpoint advance on submit with no decoder yet) and `/dev/nvhost-prof-gpu`, `/dev/nvhost-sched-gpu`, `/dev/nvdisp-ctrl` stubs (UNVERIFIED). With the GPU model ga10f (the Switch 2's, src/isa/sm53/model/ga10f.lisp), chosen at build time: nvhost-ctrl-gpu's Ampere (the characteristics of 0xD0 bytes, the TPC mask, the SMs, the engine info), nvhost-gpu's OPEN, SET_PREEMPTION_MODE and GET_USER_SYNCPOINT, `/dev/nvhost-tsg-gpu` and its binds, and the GPU addresses below the end of the guest's space (`nvmem.lisp`: the free ranges from the first unit, the allocator's own addresses past it) |
| `vi.lisp` | `vi:u`, `vi:s`, `vi:m`, `adraw:a`: the display service and its system and manager parts; one display, "Default", 1280x720, its mode 1920x1080 docked; the layers (8) and their native windows, plus `grc` offscreen layers on non-shown slots 1..7 (`UNVERIFIED`); `ISystemDisplayService` / `IManagerDisplayService` display/layer attribute, mode list, indirect-layer and event commands (`UNVERIFIED`); Ounce `adraw:a` applet/resource sessions and pings (`UNVERIFIED`); each layer's buffer queue through IHOSBinderDriver (nvflinger's IGraphicBufferProducer: the program's preallocated buffers, DEQUEUE, QUEUE with its fences, CANCEL, QUERY, CONNECT); a queued frame free again when its fences are reached (src/isa/maxwell's syncpoints), counted as shown (nothing shows it yet); a DEQUEUE with no free buffer parked in the kernel for one vsync at most; the vsync event at 60 Hz; vi's results |
| `bsd.lisp` | `bsd:u`, `bsd:a`, `bsd:s` on the network state (`src/lib/net.lisp`, the run's `--net`, loop by default): each session's descriptors (0 to 127) of the state's sockets; Socket and its refusals (bsd:u has no raw or seqpacket sockets but raw ICMP); FreeBSD's sockaddrs (IPv4 and IPv6), option numbers and poll bits as the state's (Linux's); the names cut to the buffer; SO_RCVTIMEO and SO_SNDTIMEO (short: EINVAL; out of range: EDOM); Fcntl, Ioctl FIONBIO and FIONREAD; streams and datagrams on the loopback; Poll and Select; a call that would block a blocking socket parks the request (for its timeout) until a bsd command changes the state; Close and DuplicateSocket (bsd:s) share a socket; a command it does not have: -1 and EOPNOTSUPP |
| `rand.lisp` | the services' random numbers (mii's create ids, ldn's session ids and SSIDs): a SplitMix64 sequence seeded with the virtual clock, as GetInfo's entropy, where ScarletNX reads the host's generator |
| `mii.lisp` | `mii:e`, `mii:u` over the Mii (`src/lib/mii`: ScarletNX's database of eleven Miis, the user's first, and the six default Miis): new create ids; the counts, Get and Get1, as StoreData Get2 and Get3 (their two CRC-16s), BuildDefault, BuildRandom, UpdateLatest, GetIndex; mii's results |
| `miirand.lisp` | nn::mii's random Mii tables (Ryujinx's, MIT, as Eden carries them), which BuildRandom draws from |
| `ldnlan.lisp` | ldn's network and its LAN: ldn_mitm's protocol (ScarletNX's `net_ldn.c`) over the network state's sockets on `--net lan` and `host`: the frames, a scan and its answers, a station's connect and the host's sync, the nodes that join and leave |
| `ldn.lisp` | `ldn:u`: the states and their event, the refusals out of state, the console's address (the host's interface, or 127.0.0.N: `--ldn-addr`) and the bind address of the game's sockets, a network created with this console as node 0, its info, latest update, security parameter and config, the advertise data; on the LAN a scan that waits a second for the hosts and a connect that waits for the host's sync, with no LAN a scan that finds nothing and a join that fails; ldn's results |
| `nifm.lisp` | `nifm:u`, `nifm:a`, `nifm:s` on the network state: offline on `loop` and `off` (no request accepted, NoInternetConnection for the connection's queries); online on `lan` and `host` with the host's interface (`net-iface`): its address, IP and DNS settings, profile and status, and a request accepted at its submit; GetAppletInfo's network connection applet |
| `sfdnsres.lisp` | `sfdnsres` on the network state's names (`src/lib/netdns.lisp`): GetHostByName, GetHostByAddr and GetAddrInfo (and their WithOptions forms) with libnx's hostent and addrinfo layouts, IPv4 alone, the entries TCP, raw (with no service) then UDP; a number and localhost on each mode, another name from the host's resolver on `host`, EAI_AGAIN otherwise and for a blocked domain; a port number as the service; netdb's and getaddrinfo's texts |
| `nsd.lisp` | `nsd:u`, `nsd:a` (`nn::nsd::detail::IManager`): retail environment identifier `"lp1"`, `Resolve` / `ResolveEx` `%` placeholder expansion to `"lp1"`, `GetApplicationServerEnvironmentType` (`1`, `Lp`), pointer buffer size `0` |
| `misc.lisp` | `nfp:user`, `nfc:user` with no device (DeviceNotFound once initialized), `aoc:u` with no add-on content (the base id the SDK's default, mount/unmount stubs UNVERIFIED), the ec managers offline, `pctl` with no parental controls set (completed UNVERIFIED), `lm`: OpenLogger's ILogger, each packet's text to the log, `friend:u`/`v`/`a` offline with per-session completion event signaling (and `Cancel`/`EnsureFriendListAvailable`/`CheckBlockedUserListAvailability`/`EnsureBlockedUserListAvailable` UNVERIFIED), `bcat:u`/`a` synchronized with an empty cache (Done, file/dir NotFound and 0 entries UNVERIFIED), `ns:am2`/`ec`/`rid`/`rt`/`web`/`ro`'s sub-interfaces, `prepo:u`/`a`/`a2`/`m`/`s` with empty transmission queue, session id 0, agreement flag, operation mode, clearable report counter, storage usage, `SendReport` and signaled `IAsyncContext`, `chat:u` (`OpenUserShim`, unsignaled `GetChattingEvent`), `ntc` (finished clock availability task, `GetServerTime` from `time-wall-seconds`), `stpl:u` (work buffer sizes and `0x40000` HID shared memory), `ectx:aw` (`CreateContextRegistrar`), `psm` (100% battery on regular charger, charging enabled/power/event defaults UNVERIFIED, session event), `mm:u` (fixed 64-slot clock requests across `Old` and id forms), `nim:eca` (`CreateServerInterface`/`CreateServerInterface2`, `CreateAccessorInterface`, `IsLargeResourceAvailable` false UNVERIFIED), `irs` (`0x8000` IR shared memory, `DeactivateIrsensor`/`GetNpadIrCameraHandle` UNVERIFIED), `btm:u` (`GetCore`, unsignaled BLE events), `olsc:u` (offline license check returning `2124-5113` on signaled `IAsyncResult`), `caps:su`/`caps:u`/`caps:a`/`caps:ss` (RGBA size check and synthetic album entry with no host JPEG write, empty album queries, UNVERIFIED), `fatal:u` (error code/policy/context logging, UNVERIFIED), plus promoted offline/default Batch D stubs (`erpt:c`/`erpt:r`, `pdm:qry`, `pm:bm`/`pm:info`, `lr`, `ncm`, `clkrst`, `spsm`, `lbl`, `omm`, `rtc`, `ts`, `tc`, `fan`, `bpc`, `psc:m`, `eupld:c`/`eupld:r`, `bgtc:sc`/`bgtc:t`, UNVERIFIED) |
| `accpic.lisp` | the user's picture: ScarletNX's default JPEG of 256x256, as bytes |
| `pl.lisp` | `pl:u`, `pl:s`: the six shared fonts backed in the kernel's large shared memory (`kernel/shmem.lisp`, 0x1100000 bytes), each behind its header, all loaded; the stand-ins the build compiles in (cmake/plfont.cmake: Noto Sans JP, SC, TC, KR and yuzu's button glyphs, by HOST-PL-FONT-SIZE and HOST-PL-FONT-COPY), none in a build without the files, said once; the fonts in order of priority, the built-in font commands |
| `spl.lisp` | `csrng` and `spl:`: GenerateRandomBytes fills the buffer from `rand.lisp`; `GetConfig` retail Switch / Switch 2 `ConfigItem` answers (`UNVERIFIED`) |
| `audrdsp.lisp` | the renderers' DSP (ScarletNX's audren_dsp.c): each update's voices, wave buffers, sends, mixes, splitters and sinks, and each frame: the voices' buffers used up at their rate and pitch (played samples, offset, buffer index, consumed buffers, loops, flushes, stops), PCM16, float and ADPCM decoded, resampled, filtered and mixed, the submixes into their destinations, the device sink's stereo (to the host at 48 kHz) and the circular buffer sinks; each mix's effects in their order: the aux and capture effects write their rings in guest memory, the buffer mixer, the biquad filter, the light limiter (its look-ahead lines from a pool of 0x100000 samples), the delay, the reverb and the I3DL2 reverb (their lines from a pool of 0x200000 64-bit samples) and the compressor change the mix buffers, another type is not rendered (said one time), and PCM8 is not decoded |
| `audio.lisp` | `aud:u` (`GetAudioOutManager`, `GetAudioRendererManager`, `GetAudioInManager`), `audout:u`/`audout:a`/`audout:d` (device `"DeviceOut"`, 32 `IAudioOut` slots, 64-entry buffer rings at 48 kHz PcmInt16 with host `audio-put` mixing, volume and buffer event wakeup), `audin:u` (16 silent `IAudioIn` slots on `"DeviceIn"` across Switch and Switch 2 `+AUDIO-IN-MICROPHONE+`, gain/flush/event/buffer rings, `UNVERIFIED`), audren:u's GetWorkBufferSize (ScarletNX's size for each revision, InvalidRevision past 16) and its audio device: the TV output "AudioTvOutput" with two channels, its volume, auto-tune flag, notification release handlers (`UNVERIFIED`), and five events; `hwopus`: the console's work buffer sizes, 24 decoders (single and multistream) over one pool of 64 stream decoders of `src/lib/opus`, `SetContext*` no-ops (`UNVERIFIED`); audren:u's renderers (IAudioRenderer): parameters, work buffer, system event, RequestUpdate, and `ExecuteAudioRendererRendering` (`UNVERIFIED`) |
| `ngc.lisp` | `ngc:u` and `ngct:u` with no word list: version 1, nothing found, the text given back |
| `ldr.lisp` | `ldr:ro`, `ro:1`: the process's session (RegisterProcessHandle, one at a time); the NRRs (64), each a code view of the program's pages (kernel/codemem.lisp), checked as Horizon checks them (magic, size, the certification's program id mask and pattern where the machine knows its layout, the program id, the kind, the hash list) but for the signatures; the NROs (64), the NRO and its BSS code views at the lowest free address with a guard page on either side, the image's header checked, its SHA-256 (lib's) in a registered NRR, its module id not loaded, then text RX, read-only data R, data and BSS RW, and a row of the module table ("nro") for the traces; the unloads, the code gone for the recompiler (OS-CODE-GONE); the session's close unloads all; ro's results |
| `ssl.lisp` | `ssl`, `ssl:s`: contexts (`CrlImportDateCheck`, up to 32 contexts, 8 connections per context, `ImportServerPki`, `ImportClientPki`, `RegisterInternalPki`), built-in CA terminator (`GetCertificateBufSize` 0x18 bytes, `GetCertificates`), connections (`SetSocketDescriptor` on connected `bsd` sockets, host name, verify/IO/cache/renegotiation/connection options, ALPN validation, `Pending` / `Poll`, `GetCipherInfo`, tracked `SetInterfaceVersion` / empty `FlushSessionCache` (`UNVERIFIED`), and `NetworkDown` on TLS I/O until resolute grows a TLS backend) |
| `syscommon.lisp` | Shared batch service helpers (`sysmisc-give`, `sysmisc-event`, `sysmisc-zero-buf`, `sysh-zero-out`, `sysg-zero-out`, `sysh-move-stub`, `sysh-event-and-obj`, `sysh-events`, `si-seq`) and shared cross-family `tc`/`ts` thermal state (`syscommon-reset`, `UNVERIFIED`) |
| `anif.lisp` | Promoted `anif` IPC commands (41 commands + 6 promoted interfaces, services `eth:nd`, `wlan:nd`, `bsd:nu`, `UNVERIFIED`) |
| `aocsrv.lisp` | Promoted `aocsrv` IPC commands (3 commands, `UNVERIFIED`) |
| `arp.lisp` | Promoted `arp` IPC commands (23 commands, `UNVERIFIED`) |
| `audioctr.lisp` | Promoted `audioctr` IPC commands (37 commands, `UNVERIFIED`) |
| `avm.lisp` | Promoted `avm` IPC commands (14 commands, `UNVERIFIED`) |
| `bcat.lisp` | Promoted `bcat` IPC commands (38 commands + 7 promoted interfaces, `UNVERIFIED`) |
| `bgtc.lisp` | Promoted `bgtc` IPC commands (16 commands, `UNVERIFIED`) |
| `bluetoot.lisp` | Promoted `bluetoot` IPC commands (142 commands + 1 promoted interfaces, `UNVERIFIED`) |
| `bpc.lisp` | Promoted `bpc` IPC commands (8 commands, `UNVERIFIED`) |
| `btm.lisp` | Promoted `btm` IPC commands (154 commands + 4 promoted interfaces, services `btm:dbg`, `btm:sys`, `UNVERIFIED`) |
| `capmtp.lisp` | Promoted `capmtp` IPC commands (10 commands, `UNVERIFIED`) |
| `capsrv.lisp` | Promoted `capsrv` IPC commands (160 commands + 4 promoted interfaces, `UNVERIFIED`) |
| `cec.lisp` | Promoted `cec` IPC commands (8 commands, `UNVERIFIED`) |
| `chat.lisp` | Promoted `chat` IPC commands (4 commands, `UNVERIFIED`) |
| `clkrst.lisp` | Promoted `clkrst` IPC commands (18 commands, `UNVERIFIED`) |
| `dauth.lisp` | Promoted `dauth` IPC commands (20 commands, `UNVERIFIED`) |
| `dp2hdmi.lisp` | Promoted `dp2hdmi` IPC commands (10 commands, `UNVERIFIED`) |
| `erpt.lisp` | Promoted `erpt` IPC commands (25 commands, `UNVERIFIED`) |
| `err.lisp` | Promoted `err` IPC commands (8 commands, `UNVERIFIED`) |
| `es.lisp` | Promoted `es` IPC commands (141 commands + 2 promoted interfaces, `UNVERIFIED`) |
| `eth.lisp` | Promoted `eth` IPC commands (12 commands, `UNVERIFIED`) |
| `eupld.lisp` | Promoted `eupld` IPC commands (8 commands, `UNVERIFIED`) |
| `fan.lisp` | Promoted `fan` IPC commands (7 commands, `UNVERIFIED`) |
| `fatalsrv.lisp` | Promoted `fatalsrv` IPC commands (3 commands, `UNVERIFIED`) |
| `fgm.lisp` | Promoted `fgm` IPC commands (8 commands, `UNVERIFIED`) |
| `friends.lisp` | Promoted `friends` IPC commands (94 commands, `UNVERIFIED`) |
| `gpio.lisp` | Promoted `gpio` IPC commands (26 commands + 2 promoted interfaces, `UNVERIFIED`) |
| `grcsrv.lisp` | Promoted `grcsrv` IPC commands (13 commands + 2 promoted interfaces, services `grc:d`, `UNVERIFIED`) |
| `hdcp.lisp` | Promoted `hdcp` IPC commands (4 commands, `UNVERIFIED`) |
| `hidbus.lisp` | Promoted `hidbus` IPC commands (17 commands, `UNVERIFIED`) |
| `hshl.lisp` | Promoted `hshl` IPC commands (38 commands + 9 promoted interfaces, services `hshl:sys`, `hshl:set`, `UNVERIFIED`) |
| `htc.lisp` | Promoted `htc` IPC commands (4 commands, `UNVERIFIED`) |
| `i2c.lisp` | Promoted `i2c` IPC commands (12 commands, `UNVERIFIED`) |
| `idle.lisp` | Promoted `idle` IPC commands (6 commands, `UNVERIFIED`) |
| `imf.lisp` | Promoted `imf` IPC commands (15 commands, `UNVERIFIED`) |
| `ins.lisp` | Promoted `ins` IPC commands (3 commands, `UNVERIFIED`) |
| `irsensor.lisp` | Promoted `irsensor` IPC commands (19 commands, `UNVERIFIED`) |
| `jitsrv.lisp` | Promoted `jitsrv` IPC commands (5 commands, `UNVERIFIED`) |
| `lbl.lisp` | Promoted `lbl` IPC commands (21 commands, `UNVERIFIED`) |
| `led.lisp` | Promoted `led` IPC commands (23 commands, `UNVERIFIED`) |
| `lm.lisp` | Promoted `lm` IPC commands (3 commands, `UNVERIFIED`) |
| `lp2p.lisp` | Promoted `lp2p` IPC commands (28 commands + 5 promoted interfaces, services `lp2p:m`, `UNVERIFIED`) |
| `lr.lisp` | Promoted `lr` IPC commands (41 commands, `UNVERIFIED`) |
| `migratio.lisp` | Promoted `migratio` IPC commands (101 commands + 6 promoted interfaces, `UNVERIFIED`) |
| `mnpp.lisp` | Promoted `mnpp` IPC commands (13 commands, `UNVERIFIED`) |
| `ncm.lisp` | Promoted `ncm` IPC commands (71 commands, `UNVERIFIED`) |
| `ndrm.lisp` | Promoted `ndrm` IPC commands (58 commands + 2 promoted interfaces, services `ndrm:la`, `ndrm:lu`, `UNVERIFIED`) |
| `news.lisp` | Promoted `news` IPC commands (19 commands, `UNVERIFIED`) |
| `nfc.lisp` | Promoted `nfc` IPC commands (50 commands + 6 promoted interfaces, services `nfc:sys`, `nfc:mf:u`, `UNVERIFIED`) |
| `nfp.lisp` | Promoted `nfp` IPC commands (71 commands + 4 promoted interfaces, `UNVERIFIED`) |
| `nim.lisp` | Promoted `nim` IPC commands (270 commands + 8 promoted interfaces, services `nim:ecas`, `nim:shp`, `UNVERIFIED`) |
| `notifica.lisp` | Promoted `notifica` IPC commands (29 commands, `UNVERIFIED`) |
| `npns.lisp` | Promoted `npns` IPC commands (109 commands + 2 promoted interfaces, `UNVERIFIED`) |
| `ns.lisp` | Promoted `ns` IPC commands (36 commands + 2 promoted interfaces, `UNVERIFIED`) |
| `nv.lisp` | Promoted `nv` IPC commands (11 commands + 2 promoted interfaces, services `nvgem:c`, `nvgem:cd`, `UNVERIFIED`) |
| `olsc.lisp` | Promoted `olsc` IPC commands (148 commands + 9 promoted interfaces, services `olsc:s`, `UNVERIFIED`) |
| `omm.lisp` | Promoted `omm` IPC commands (97 commands + 2 promoted interfaces, `UNVERIFIED`) |
| `ovln.lisp` | Promoted `ovln` IPC commands (9 commands, `UNVERIFIED`) |
| `pcie.lisp` | Promoted `pcie` IPC commands (28 commands + 3 promoted interfaces, services `pcie:log`, `UNVERIFIED`) |
| `pcm.lisp` | Promoted `pcm` IPC commands (4 commands, `UNVERIFIED`) |
| `pctl.lisp` | Promoted `pctl` IPC commands (99 commands, `UNVERIFIED`) |
| `pcv.lisp` | Promoted `pcv` IPC commands (4 commands, `UNVERIFIED`) |
| `pdm.lisp` | Promoted `pdm` IPC commands (26 commands, `UNVERIFIED`) |
| `pinmux.lisp` | Promoted `pinmux` IPC commands (14 commands, `UNVERIFIED`) |
| `pm.lisp` | Promoted `pm` IPC commands (23 commands, `UNVERIFIED`) |
| `powctl.lisp` | Promoted `powctl` IPC commands (58 commands + 2 promoted interfaces, `UNVERIFIED`) |
| `prepo.lisp` | Promoted `prepo` IPC commands (5 commands, `UNVERIFIED`) |
| `profiler.lisp` | Promoted `profiler` IPC commands (3 commands, `UNVERIFIED`) |
| `psc.lisp` | Promoted `psc` IPC commands (19 commands, `UNVERIFIED`) |
| `psm.lisp` | Promoted `psm` IPC commands (23 commands, `UNVERIFIED`) |
| `pwm.lisp` | Promoted `pwm` IPC commands (11 commands, `UNVERIFIED`) |
| `regulato.lisp` | Promoted `regulato` IPC commands (14 commands, `UNVERIFIED`) |
| `ro.lisp` | Promoted `ro` IPC commands (1 commands, `UNVERIFIED`) |
| `rtc.lisp` | Promoted `rtc` IPC commands (9 commands, `UNVERIFIED`) |
| `sasbus.lisp` | Promoted `sasbus` IPC commands (7 commands, `UNVERIFIED`) |
| `sf.lisp` | Promoted `sf` IPC commands (5 commands + 1 promoted interfaces, `UNVERIFIED`) |
| `sprofile.lisp` | Promoted `sprofile` IPC commands (22 commands + 8 promoted interfaces, services `spbg:sp`, `UNVERIFIED`) |
| `spsm.lisp` | Promoted `spsm` IPC commands (14 commands, `UNVERIFIED`) |
| `srepo.lisp` | Promoted `srepo` IPC commands (38 commands + 1 promoted interfaces, `UNVERIFIED`) |
| `tc.lisp` | Promoted `tc` IPC commands (11 commands, `UNVERIFIED`) |
| `tcap.lisp` | Promoted `tcap` IPC commands (3 commands, `UNVERIFIED`) |
| `ts.lisp` | Promoted `ts` IPC commands (11 commands, `UNVERIFIED`) |
| `uart.lisp` | Promoted `uart` IPC commands (20 commands, `UNVERIFIED`) |
| `usb.lisp` | Promoted `usb` IPC commands (90 commands + 14 promoted interfaces, services `usb:hs`, `usb:pd:c`, `usb:pd`, `usb:obsv`, `usb:qdb`, `UNVERIFIED`) |
| `wlan.lisp` | Promoted `wlan` IPC commands (84 commands + 4 promoted interfaces, services `wlan:p`, `UNVERIFIED`) |
| `xcd.lisp` | Promoted `xcd` IPC commands (22 commands, `UNVERIFIED`) |
| `stubs/` | the declarations of the commands with no body yet (`defipc-command`, src/sys/horizon/ipc/README.md "Declarations"), imported once from the user's all_ipc.json and Switch-Ghidra-Guides' IPC dumps ([ALLIPC], [SWGHIDRA], not tracked; stubs/README.md) |
| `hooks.lisp` | the IPC area's hooks for the services: `services-reset` (each service's reset), `services-timers` (hid's samples, vi's frames and vsync, the audio frames and `audout` buffer ticks), `services-tick` (`nvdrv-tick`, `services-timers`, and the poll of the host sockets for bsd and ldn), `os-expire` and `os-next-deadline` (for deterministic waits on `vi`'s vsync, `audren`'s and `audout`'s events, and GPU turns), `obj-freed` (fsp-srv's slots, am's storages and lock accessors, audio outs and renderers, bsd's descriptors, ldn's objects, nifm's requests, and ssl's contexts and connections back when an object's last reference goes) |

To add a service: declare its interfaces in src/sys/horizon/ipc/ifaces.lisp
(or move them there from `stubs/`), then write a file of `defipc-command`
forms here and add it to `files.cmake` before `stubs/`;
a service with state to reset or slots to free adds its part in `hooks.lisp`. An
interface's `:prefix` makes names (PREFIX-COMMAND): choose one that names no
function of the packages the area uses (`ifile`, not `file`). A command with no
body is answered as a stub and counted (src/sys/horizon/ipc/README.md).


The declarations were first taken from ScarletNX's `.swipc` files
([SCARLETNX]), which xspe no longer keeps: `types.swipc`, `sm.swipc` and
`set.swipc` at the commit [SCARLETNX] names, and these:

| File | What |
|---|---|
| `fs.swipc` | fsp-srv's interfaces: a copy of ScarletNX's at 3e55ae45, which it no longer has (it answers `nn::fs` natively) |
| `time.swipc`, `pl.swipc` | the interfaces of time:a and time:s, and of pl:u and pl:s: copies of ScarletNX's at 8faabf08 and d0e7cedb, before it answered them natively |
| `acc.swipc`, `vi.swipc`, `am.swipc`, `hid.swipc`, `nvdrv.swipc` | copies of ScarletNX's at 6954af42 |
| `misc.swipc`, `ldn.swipc` | copies of ScarletNX's at 6954af42: the small services (apm, lm, friend, ns, prepo, psm, fatal, csrng, nfp, caps, bcat, nim, aoc, irs, mii, ectx, spl, btm, audin, olsc) and ldn:u; each command with no body here answers as a stub, counted |
| `gsv.swipc`, `native_video.swipc` | the Switch 2's gsv and native video interfaces: copies of ScarletNX's at 6954af42 |
| `bsd.swipc` | bsd:u, bsd:a, bsd:s and bsdcfg's interfaces: a copy of ScarletNX's at 6954af42 |
| `nifm.swipc` | nifm:u, nifm:a and nifm:s's interfaces: a copy of ScarletNX's at c2057750 |
| `dns.swipc` | sfdnsres's interface: a copy of ScarletNX's dns.swipc at c2057750 |
| `pctl.swipc` | a copy of the pctl part of ScarletNX's misc.swipc at 9d371eb8, before it answered nn::pctl natively; last in the table |
| `audio.swipc`, `ngc.swipc` | `aud:u`, `audren:u`, `audout:u`/`audout:a`/`audout:d`, the audio device, `audin:u` and `hwopus`, and `ngc:u` and `ngct:u`: copies of ScarletNX's at 370c8620 and b1f75bf5, with `IAudioOutManager` and `IAudioOut` declared |
| `ldr.swipc` | ldr:ro and ro:1's interface: a copy of ScarletNX's at 6954af42 |
| `ssl.swipc` | `ssl` and `ssl:s`'s interface (`ISslService`, `ISslServiceForSystem`, `ISslContext`, `ISslConnection`): a copy of ScarletNX's at `c2057750` |

Not ported yet: host `users.ini`/Trash persistence for `acc:su`; am's multi-program handover relaunch, audio/recording encoders (movie maker refuses recording with `capsrv` NotSupported; `grc:c`, GPU error handler, and extra self/window/app getters marked `UNVERIFIED`), and the graphics supervisor (`gsv.lisp`); host physical six-axis/bluetooth Joy-Con 2 pairing and runtime FFmpeg bitstream decoding (the HLE state for `hid` split/merge, six-axis LIFOs, touch screen, vibration hold, and `INativeVideoCodec` queues/fences/events is ported and marked `UNVERIFIED`; `hid:sys` answers via `stub_ok`); nvdrv's actual host1x NVDEC/VIC/NVJPG hardware decode/render (ioctls and 32-bit IOVA/syncpoints, Ounce profiler/scheduler/display stubs, and `INvDrvServices` commands are in place as `UNVERIFIED`); vi's show of a frame (the presenter shows no target yet) and its pace (`present_pace`), while `grc` offscreen layers, system/manager display helpers, and Ounce `adraw:a` are ported as `UNVERIFIED` and `vi2` lives in `gsv.lisp`; pl and the remaining stubbed services. Note that Batch E-I promoted services were reorganized into `syscommon.lisp`, dedicated per-family files (`acc`, `am`, `apm`, `audio`, `bsd`, `fsp`, `hid`, `ldn`, `ldr`, `mii`, `ngc`, `nifm`, `nsd`, `nvdrv`, `pl`, `set`, `sfdnsres`, `spl`, `ssl`, `time`, `vi`), and 86 standalone per-family `<family>.lisp` files matching `stubs/`. Note that Batch A ports (`set` key code maps, `fsp-srv` info readers/extra data/device operator/notifiers/transfer prohibiter/multi-commit manager, and `acc:su`/`IProfileEditor`), Batch B ports (`am` / `grc:c` / `vi` / `adraw:a`), Batch C ports (`hid` multi-player/split+merge/six-axis/touch/vibration-hold, `INativeVideoCodec`), Batch D ports (`nvdrv` host1x channels/Ounce devices/`INvDrvServices`, `misc.lisp` completions, and promoted Batch D stubs), Batch E ports (`audio`/`audin`/`hwopus`, `time`, `ssl`, `bsd`, `ldn`, `nifm`, `sfdnsres`, `mii`, `apm`, `spl`, and `sysmisc.lisp` system services), and Batch F ports (`apm:sys`, `aud:a`/`aud:d`/`audrec:u`/`IAudioSnoopManager`, `clkrst:a`, `fatal:p`, `i2c`, `idle:sys`, `ins`, `irs:sys`, `jit:u`, `ldn:m`/`ldn:s`, `pcv`, `psc:c`/`psc:l`, `ro:dmnt`, `dns:priv`, `chat:wu`, `set` settings size/debug/Mii author/shutdown RTC, `sm` `RegisterClient`/`DetachClient`), and Batch G ports (`sysbatch_g.lisp`, promoting 39 stub families and `UserSession` `314 SetDisplayLayer` in `gsv.lisp`), and Batch H ports (`sysbatch_h.lisp`, promoting 25 completed `nosig = 0` stub families totaling 665 new command implementations + 41 promoted interfaces across `anif`, `aocsrv`, `bsdsocke`, `hshl`, `irsensor`, `lbl`, `ldn`, `lr`, `mii`, `nfc`, `nifm`, `notifica`, `ns`, `nsd`, `pcie`, `pm`, `powctl`, `sf`, `socket`, `sprofile`, and `ssl`, plus pruning 4 already-complete stub files `idle`, `ins`, `jitsrv`, `ro`, leaving 50 partial `:nosig t` stub files), and Batch I ports (`sysbatch_i.lisp`, promoting `3,755` signed stub commands + `145` promoted interfaces across `44` partial stub files while keeping every `:nosig t` stub intact in `stubs/*.lisp`) target both `nx` and `ounce` and are marked `UNVERIFIED` pending live game runs.

Tests: `horizon_ipc` and `horizon_ipc_run` (tests/sys/horizon, src/sys/horizon/ipc/README.md); `horizon_svc_batch`, `horizon_svc_batch_ounce`, `horizon_svc_batch_g`, `horizon_svc_batch_g_ounce`, `horizon_svc_batch_h`, `horizon_svc_batch_h_ounce`, `horizon_svc_batch_i`, and `horizon_svc_batch_i_ounce` (Batch A-I end-to-end `sm:` + IPC checks on `nx` and `ounce`); `horizon_fs` (fsp-srv on a synthetic RomFS,
save and SD card, with its refusals) and `horizon_fs_run` (`fsread.s`: A64
code that reads a RomFS file through sm and fsp-srv); `horizon_time`, `horizon_acc`, `horizon_am`, `horizon_hid`, `horizon_bsd`, `horizon_ldn`, `horizon_mii`, `horizon_misc`, `horizon_audio`, `horizon_audout`, `horizon_nifm`, `horizon_dns`, `horizon_ldr`, `horizon_ssl` (each service through sm, as a program calls it at its boot: each `ok` line checks an answer against ScarletNX's); `horizon_nifm_host` (nifm online on `--net host`, in a build with net-host, with an interface that the test gives); `horizon_dns_host` (sfdnsres on `--net host`, with a resolver that the test gives); `horizon_ldn_lan` (ldn on `--net lan`: two consoles in one process, a host and a station, on a host with several loopback addresses that the test gives); `horizon_amhid_run` (`amhid.s`: A64 code that opens the application proxy and its message event, takes the messages, then maps hid's shared memory and reads Npad No1's latest state); `horizon_nvdrv` (nvdrv through sm: each `ok` line checks an answer against ScarletNX's `nvdrv_service.c`, then a pushbuffer that a GPU channel runs, the blocking waits and the syncpoint limit; `horizon_nvdrv_hle` the same in an hle build: the GPU thread's turns, the waits answered at once; `horizon_nvdrv_ounce` with the GPU model ga10f and the Switch 2's parameters: the TSG, the Ampere's characteristics, the GPU addresses below the guest's end, against ScarletNX's cases); `horizon_hid_layout` (the layout's values with their names) and `horizon_hid_layout_scarletnx` (that test's golden file against ScarletNX's `hid_layout.h`, tests/sys/horizon/hidlay.cmake).

The Switch 2's services (`gsv.lisp`): am's GetGraphicsSupervisor answers
only on the ounce machine. The nx machine refuses it by name, as a command
that the Switch does not have (UnknownMethodId; `+AM-GRAPHICS-SUPERVISOR+`
in each `params.lisp`). ScarletNX answers it on each machine, but no source
shows a Switch firmware with command 2000. The TV size (`*AM-TV-2160*`) comes from
the ounce machine's `--tv-resolution`. `INativeVideoCodec` (14 commands) is
now ported (HLE syncpoint/queue/fence state without host FFmpeg;
`UNVERIFIED`). The graphics supervisor in the list above is now ported. Tests: `horizon_gsv` (am and gsv through sm: the memories, the
images and their sizes, the pools, Map/Unmap/QueryNativeImage, the
sessions and the TV size, each `ok` line against ScarletNX's) and
`horizon_camera` (the camera context with no camera), both with the
ounce machine's parameters, and `horizon_gsv_nx` (the nx machine's
refusal of command 2000).
