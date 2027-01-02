<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/ctr: Nintendo 3DS

`XSPE_MACHINE=ctr`. It runs a 3DS application on the ARM11 with Horizon's kernel and its
services as HLE. Its references are ScarletNX's `src/3ds` and its `docs/platforms/3ds`
(`[SCARLETNX]`, docs/refs.md) and 3DBrew's pages (`[3DBREW]`). Facts from them are marked
*(unverified)* where they are not checked against the console.

```
cmake -S . -B build-ctr -G Ninja -DXSPE_MACHINE=ctr
cmake --build build-ctr
build-ctr/kit.ctr.arm11.hle --headless --deterministic --frames 300 Game.cia
```

`IMAGE` is a CIA (`.cia`), an NCSD (`.3ds`, `.cci`), an NCCH (`.cxi`) or a 3DSX (`.3dsx`),
or a bundle of one (a tar of the game beside other files, Azahar's `.bcia`, `.bcci`, `.bcxi`:
`loader/tar.lisp`), or a z3ds of one (Azahar's compressed game: a zstd seekable stream, each frame
unpacked as a read reaches it, `loader/z3ds.lisp` on `src/lib/zstd.lisp`). It is read where it lies, decrypted or encrypted: an encrypted CIA content
and NCCH are decrypted as they are read (`loader/crypt.lisp`, ported from ScarletNX's
`decrypt.c`), with the user's own keys: an `aes_keys.txt` in Azahar's format, from `--keys`, else
`~/.3ds/aes_keys.txt`. Keys that are not the console's are said by the ExHeader's hash. A name given
again with another value (a dev console's block after the retail one) keeps its first line, and the
load says so with both lines, never a value (`src/lib/keyfile.lisp`, every machine's keys files' reader). NCCH seed
crypto (a title's seed from the system's seeddb) and a system title's fixed key are refused by name.
`--update FILE` lays an update over the game (its ExHeader, code and RomFS; a cartridge image's
own update partition is taken so), and `--dlc FILE` gives it its add-on content: am:app lists the
DLC's contents and fs:USER's NCCH archive reads them (`loader/dlc.lisp`). The NCCH archive also gives the
Mii data archive (0004009B00010202), whose CFL_Res.dat a game builds its Miis' heads from: the kit's own parts
(`src/lib/mii/cfl.lisp`), made at its first open.

## The hardware

- CPUs: the ARM11 MPCore (ARMv6K) runs the application: 2 cores at 268 MHz (the New 3DS has 4
  at 804 MHz). The ARM946E-S does security and the ARM7TDMI runs DS and GBA software. Neither
  is emulated: the services that would talk to them are HLE.
- Memory: 128 MiB of FCRAM (the New 3DS has 256) and 6 MiB of VRAM.
- GPU: the DMP PICA200: src/isa/pica as a guest (its README), in the machine through
  `gpu.lisp` and `gpulcd.lisp`, drawn by the pair `src/isel/picavk.lisp` (`gpuvk.lisp`).

## Layout

| Area | Mode | What |
|---|---|---|
| `src/sys/ctr` | always | memory map (`params.lisp`); page states, FCRAM's pages and their aliases, `ctr-paddr->vaddr` (`mem.lisp`); loader (`loader/`: BLZ, bundles, the decryption, NCCH and ExeFS, CIA, NCSD, 3DSX, SMDH, the RomFS's place, an update, a DLC, the process's start); CPU run loop and the SVC (`cpu.lisp`); the GPU's registers, GX commands and LCDs (`gpu.lisp`, `gpulcd.lisp`), its triangles through the presenter (`gpuvk.lisp`); entry (`main.lisp`) |
| `src/sys/ctr/kernel` | hle, mle | Horizon's kernel: SVCs, threads, synchronization objects, handles, memory, and the CTR IPC with the services (`ipc/`, `service/`); in `mle`, `audio/dsp_mle.lisp` runs guest `DSP1` firmware on `isa.ceva` (CEVA XpertTeak DSP, DMEM mirrored at `#x1FF40000..#x1FF5FFFF`, 128 KiB) alongside the HLE ARM11 kernel/services |
| `src/sys/ctr/lle` | lle | Dual-CPU + DSP low-level hardware (`arm11` + `arm946e` via `XSPE_A32_MODELS`, `isa.ceva` XpertTeak DSP, `dev.irq.gic`, `dev.bus.i2c` + `dev.timer.rtc`, `dev.storage.sdhci`, CFG9/11, PXI, AES/SHA/RSA, NDMA, PDC/GPU bridge, `FIRM` loader and `--boot9`/`--boot11`) |

`XSPE_MODE=lle` runs raw ARM11, ARM946E-S, and CEVA XpertTeak hardware via `src/sys/ctr/lle` (`FIRM` binary or `--boot9`/`--boot11` ROMs), sharing the existing PICA200 LCD/GPU presenter (`gpu.lisp`, `gpulcd.lisp`).
There the ARM11's first core runs recompiled while the ARM9 and its second core sleep (docs/rec.md, "The 3DS's ARM11
in lle"); `--interp` interprets it. A new way to write the AXI WRAM or the FCRAM other than the bus tells the
recompiler with `code-stored-range` (`lle/state.lisp`).

## The CPU

The model is `XSPE_A32_MODEL`, which defaults to `arm11`: the ARM11 MPCore's ARMv6K with VFPv2
and its CP15. The kernel keeps TPIDRURO (the TLS slot) and TPIDRURW for each thread.

An SVC stops the state with its pc at the instruction. The run loop reads its immediate, moves
the pc past it and calls the kernel's `ctr-svc`. The thread's TLS slot is at
`#x1FF82000 + #x200 * slot`, and TPIDRURO points at it.

The guest's time is one tick per instruction at 268111856 Hz. It jumps ahead when no thread
is ready. A frame is a vblank, 1/60 s of that clock.

## Memory

The application's virtual space is the core's flat 4 GiB, as `params.lisp` lays it out.
The console maps every FCRAM page twice: at its mapping and in the linear heap. The machine
describes it with the core's flat aliases (`host-fmem-share`, `host-fmem-alias`): FCRAM at the
linear base is one memory, and each mapping of its pages (code, stack, heap, a memory block)
is an alias of their linear addresses. The page table keeps the FCRAM page behind each page
below `#x20000000`, and a state load makes the aliases again from it (`mem-realias`).

`ControlMemory` MAP and UNMAP (16 pairs at a time) and a memory block mapped at a second
address (8 such mappings at a time) are aliases of the same pages, as ScarletNX's kernel does
them. So each FCRAM page is at its linear address, and a physical address leads there
(`ctr-paddr->vaddr`).

## IPC and the services

The CTR IPC is a command of 64 words at TLS + `#x80` (ScarletNX's `docs/platforms/3ds/ipc.md`).
Each command is declared once, in its service's file, with its body: `defctr-command`
(`ipc/iface.lisp`) gives its prototype (`:args`, `:outs`, `:out-handles`), from which the macro
lays out its words as ScarletNX's `tools/swipc/ctr.inc` does; the interfaces that ScarletNX's
CTR `.swipc` files first declared are in `ipc/ifaces.lisp`. A command whose words the body reads
and writes itself, as ScarletNX writes it in C, is a `defctr-raw-command`. An outside tool reads
both without Lisp (`tools/ipclist`).

Services: `srv:`, `APT:U`/`APT:A`/`APT:S`, `fs:USER` (with the RomFS, SDMC and save data on the
host below `--fs-root`), `hid:USER`/`hid:SPVR` (the pad, the touch screen, and the accelerometer and gyroscope of a console
at rest), `ir:rst`, `gsp::Gpu`, `cfg:u`/`cfg:s`/`cfg:i`,
`ptm:u`/`ptm:sysm`, `ndm:u`, `ac:u`, `csnd:SND`, `y2r:u` (the Y2R engine, `y2r.lisp`, converts
on the CPU), `dsp::DSP`, and `soc:U`/`soc:P`: the sockets of a console that is offline, which
reach the console itself alone over 127.0.0.0/8 (`service/soc.lisp` on the network state, `src/lib/net.lisp`, with `--net loop`); a
call that would block parks its thread until a socket changes (`ipc-park`), and a name is an
address written as numbers; `am:app`, which answers for the DLC `--dlc` gives, else as a console
with no add-on content; and `frd:u`/`frd:a`, the friends
module of a console that is offline (a login's event signalled at once, logged out); and `mic:u`,
which samples silence into the block a game lends, at the rate it asks; and `ir:USER` with no infrared
accessory in range (the connection status event never comes); and `cam:u`, its cameras pointed at
nothing: black frames at each camera's frame rate. APT plays the library applets, which answer at once
in the player's place (`service/applets.lisp`): the software keyboard (the game's own text, else the
user name, with OK, or Cancel when it breaks the game's rule; `--swkbd-text` gives it the text to answer), the Mii selector (the kit's own Mii), the error display applet (`406h`/`206h`, alongside `err:f`), `extrapad` (`408h`/`208h`), and the photo/sound selectors (`404h`/`405h`).
An application that closes itself through APT (PrepareToCloseApplication, CloseApplication) ends the
run at the next vblank: no Home Menu takes it back, and a game's own close never returns.
`ldr:ro` loads a game's CRO modules against its static module (`service/ldr.lisp`, `cro.lisp`): checked,
shown at their address, rebased, linked by name, by index and anonymously, fixed, unloaded; a step that
fails puts back every word it changed. `nwm::UDS` is the local wireless of a console with no other console
near (`service/uds.lisp`): a scan finds no network, a network hosted has its host alone, a connection
times out after 5 s. `dsp::DSP` runs the HLE audio pipeline (`audio/source.lisp`, `audio/dsp.lisp`,
`audio/out.lisp`, `service/dsp.lisp`, including `SendData`/`SendDataIsEmpty`/`GetSemaphore`):
24 sources with PCM8/PCM16/GC-ADPCM decoding, interpolation, simple/biquad filters,
aux delay buses, and mixing into the host's 48 kHz sound output. `nfc:u`/`nfc:m` (`service/nfc.lisp`)
provides the NFC tag-detection and 216-byte application-area state machine (tag-absent by default). A service name that the kit does not have gets a
stand-in session. That session answers each command with success and zeros in every other word of
the reply, never the request's own, and says so once per name; a command a service's file does not
describe is answered so too.

## Gaps

- The PICA200 (the `pica` branch): until it lands, nothing is drawn.
- A network beyond the console's own loopback; a host microphone (mic:u samples silence) and cameras
  (cam:u's frames are black); host NFC reader hardware (nfc:u/nfc:m defaults to tag-absent).
- NCCH seed crypto and a system title's fixed key.
- Page aliasing (see Memory).
- A second core: application threads asking for core 1 run on core 0.

## Inputs

Applications and keys come from local paths given on the command line. No game, ROM, firmware
or key goes into git. A golden file holds only hashes and counts (`docs/tests.md`).

## The command line

`kit [options] IMAGE`. The options and settings of every machine, what the
command line refuses and what a run says first are in
[docs/run.md](../../../docs/run.md#options-of-every-machine). This page has
the machine's own.

<!-- modes -->
Modes: `hle`, `mle`, `lle` (the first is the default; `-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--keys FILE` | `~/.3ds/aes_keys.txt` | aes_keys.txt (Azahar's format, from your own console), read in place for an encrypted `IMAGE` |
| `--update FILE` | the update a cartridge image holds, if any | an update's CIA, NCSD or NCCH, laid over the game's |
| `--dlc FILE` | none | a DLC's CIA, the game's add-on content |
| `--boot9 FILE` | none | the ARM9 boot ROM (64 KiB), LLE mode only |
| `--boot11 FILE` | none | the ARM11 boot ROM (64 KiB), LLE mode only |
| `--nand FILE` | none | the eMMC's NAND image, LLE mode only |
| `--sd FILE` | no card | the SD card's image (raw), in the TMIO SD slot, LLE mode only |
| `--otp FILE` | none | the OTP fuse memory (256 bytes), LLE mode only |
| `--swkbd-text TEXT` | none: the game's own text, else the user name | the text the software keyboard answers in the player's place, UTF-8 |
| `--state-hash` | off | at the end: a hash of the CPU's registers and of the code and heap |

<!-- settings -->
| Variable | Option | |
|---|---|---|
| `KIT_SWKBD_TEXT` | `--swkbd-text` | the text the software keyboard answers in the player's place, UTF-8 (default: none) |
