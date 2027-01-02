# src/sys/ps3 - the PlayStation 3

The kit's first machine ([docs/design.md](../../../docs/design.md), "Guests,
hosts and machines").

| File | Contents |
|---|---|
| `machine.cmake` | the machine for `src/files.cmake` (`XSPE_MACHINE=ps3`): its guest ISAs (`ppc`, the Cell PPU as the PowerPC model `cell`; `spu`; `rsx`) and its areas, in load order |
| `files.cmake`, `present.lisp` | the machine's glue to generic areas: the RSX's events (`rsx-event`) to the presenter (`src/present`) |
| `cellplan.lisp` | declarative Cell (`:ppu` / 6× `:spu` / `:rsx`) multi-domain DAG planner, Local Store tiler, real PPU/SPU/RSX machine-code lowerer, and zero-allocation C99-lowerable runtime dispatcher (`SYS.PS3.CELLPLAN`; tests `ps3_cell_dispatch`, `ps3_cellbench_export`, `lower_cell_dispatch`; PS3 hardware benchmark harness in [tests/sys/ps3/cellbench](../../../tests/sys/ps3/cellbench/README.md)) |
| `lv2/` | the HLE firmware: LV2 syscalls, the scheduler, the sce/cell libraries (`SYS.PS3.LV2`, [lv2/README.md](lv2/README.md)) |
| `loader/` | SELF/NPDRM, the key tables, PARAM.SFO, the PPU ELF's parameters and imports, the disc's region table and decryption, boot (`SYS.PS3.LOADER`, [loader/README.md](loader/README.md)) |

The file formats it shares with other machines (ELF64, ISO 9660, AES,
inflate, SHA-1) are `src/lib`'s; its CPUs and GPU are `src/isa`'s. Tests:
`tests/sys/ps3/{lv2,loader,auto}`.

## The command line

`kit [options] IMAGE`. The options and settings of every machine, what the
command line refuses and what a run says first are in
[docs/run.md](../../../docs/run.md#options-of-every-machine). This page has
the machine's own.

<!-- modes -->
Modes: `hle`, `mle`, `lle` (the first is the default; `-DXSPE_MODE`). The lle build is the hardware under LV1 ([hw/README.md](hw/README.md)).

An mle build runs the firmware's own libraries from `/dev_flash/sys/external`
and needs a firmware dump (`--flash`); [lv2/README.md](lv2/README.md#the-firmwares-libraries-mle)
says which libraries stay xspe's.

<!-- options -->
| Option | Default | |
|---|---|---|
| `--dump-programs DIR` | none written | write each RSX vertex/fragment program a draw uses, once ("Dumps for debugging") |
| `--spu-interp` | off: both recompiled | interpret the SPUs' instructions, the PPU's recompiled |
| `--spu-lockstep` | off | check every recompiled SPU block against the interpreter, every slot of its state; refused with `--interp` or `--spu-interp` (they leave no recompiled block), and in a build with host threads |
| `--no-idle-skip` | off: proved turns are counted or slept | run an SPU's waiting loop turn by turn (`lv2/spuwaits.lisp`); `--spu-lockstep` does so too |
| `--ppu-mode-check` | off | each recompiled PPU block first compares the float and vector mode in its key with the thread's, and the run ends where they differ (exit 3), with the address and both modes; a block out of an ahead-of-time object has no such check; refused with `--interp` or `--watch` and in a kit with `XSPE_MACHINE_INTERP=ON` (they leave no recompiled block) |
| `--quantum N` | 10000 | instructions a thread runs before the next one gets the PPU, 1 or more |
| `--dkey KEY` | looked for ("Keys") | the disc key of an encrypted image: 32 hex digits, or a `.dkey` file |
| `--keys DIR` | `keys/` beside the image | where `<image name>.dkey` is looked for |
| `--app-home DIR` | `FS-ROOT/app_home` | the guest's `/app_home` |
| `--flash FILE\|DIR` | `FS-ROOT/dev_flash`, when it is a directory | the guest's `/dev_flash`, read-only: a `PS3UPDAT.PUP` file or an extracted firmware dump directory (docs/run.md, "The firmware's flash") |
| `--tty FILE` | stdout | append the guest's TTY to FILE |
| `--profile` | off | at the end: HLE function and syscall call counts, and where threads spend their slices |
| `--flip-log` | off | a line per flip: `flip N wall_us W virtual_us V draws D clears C transfers T blits B ppu_us P spu_us S plat_us R`, the host's and the virtual microseconds, the RSX's counts since the previous flip, and the host's microseconds since then in PPU slices, SPU runs and the platform's turns (the RSX and the presenter) |
| `--line-log` | off | keep the last 64 stores into each 128-byte reservation line (an SPU's `putllc`, `putlluc` and puts, a PPU thread's `stwcx.` and `stdcx.`, the HLE's), each SPU's last `getllar` of it and the last 64 signals to each SPU thread; the dump of a run that hangs prints those of the lines the SPUs hold or held last, with the time, the pc and the first word changed |
| `--video-aspect ASPECT` | 16:9 | the TV's shape the system tells the game (`cellVideoOut`) and the window's: `16:9` or `4:3` |
| `--video-resolution R` | 1080 | the system's output resolution, the game choosing it or one under it: `1080`, `720`, `576` or `480` (`--video-out auto`: 1080) |
| `--video-scan SCAN` | progressive | the output's scan: `progressive` or `interlaced` (1080i is 1080 interlaced; refused with 720, which has no interlaced mode) |
| `--video-refresh HZ` | 59.94, 50 at 576 | the output's refresh rate: `59.94` or `50`; 576 with 59.94 and 480 with 50 are refused |
| `--vblank-hz N` | the video mode's refresh rate (59.94 or 50 Hz) | override the vertical blank's rate to `N` Hz (1 to 10000); useful with `--unpaced` on titles that wait for vertical blanks |
| `--watch ADDR[,LEN]` | none | log each write to LEN bytes (4 by default, 1 to 64) from ADDR: the bytes, the writer (a PPU thread, an SPU, the platform), the pc of its instruction or call, before and after; the PPU runs interpreted (recompiled blocks store straight to memory); needs the deterministic scheduler, so it is refused without `--deterministic` in a build with host threads |
| `--bdvd DIR` | the image's disc | `/dev_bdvd` as a host directory, when booting an executable rather than an image |
| `--rap-dir DIR` | none | where an NPDRM content's `<content id>.rap` is looked for (`src/sys/ps3/loader/README.md`) |
| `--swkbd-text TEXT` | none: the game's own text, else the user name | the text the on-screen keyboard answers in the player's place, UTF-8 |
| `--klicensee HEX` | none | an NPDRM klicensee, 32 hex digits (`src/sys/ps3/loader/README.md`) |
| `--pkg FILE` | none | a companion .pkg (PS3HEN debug or retail: DLC, an update, homebrew data), unpacked into `FS-ROOT` before `IMAGE` boots |

Its own settings (environment variables; the Option cell has the option that sets one):

<!-- settings -->
| Variable | Option | |
|---|---|---|
| `KIT_RSX_DUMP` | `--dump-programs` | the directory RSX programs go to (default: none written) |
| `KIT_DISC_KEY` | `--dkey` | the disc key (hex, or a `.dkey` file; "Keys") |
| `KIT_KEYS_DIR` | `--keys` | where `<image name>.dkey` is looked for ("Keys") |
| `KIT_APP_HOME` | `--app-home` | `/app_home` (default `FS-ROOT/app_home`) |
| `KIT_FLASH` | `--flash` | `/dev_flash`, read-only: a `PS3UPDAT.PUP` file or an extracted directory (default `FS-ROOT/dev_flash`, when it is a directory) |
| `KIT_TTY_OUT` | `--tty` | a file the TTY is appended to (default: stdout) |
| `KIT_BDVD` | `--bdvd` | `/dev_bdvd` as a host directory, when booting an executable rather than an image |
| `KIT_RAP_DIR` | `--rap-dir` | where an NPDRM content's `<content id>.rap` is looked for (`src/sys/ps3/loader/README.md`) |
| `KIT_SWKBD_TEXT` | `--swkbd-text` | the text the on-screen keyboard answers in the player's place, UTF-8 (default: none) |
| `KIT_KLICENSEE` | `--klicensee` | an NPDRM klicensee, 32 hex digits (`src/sys/ps3/loader/README.md`) |
| `KIT_PKG_INSTALL` | `--pkg` | a companion .pkg, unpacked into `FS-ROOT` before `IMAGE` boots |
