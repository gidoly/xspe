---
name: ps3-kernel
description: "PS3 LV2 syscalls, PRX/NIDs, SELF/ELF boot, threads, sync and system libraries (`src/sys/ps3/lv2`, `defhle`, `deflv2`, `kit_disc`). Use for PS3 HLE, loader or syscall work."
---

# PS3 kernel, system libraries and HLE for xspe

This skill is for the firmware side of **xspe**. xspe is a PS3 emulator. Its machine is a description in Common Lisp
(`src/`), and `ctil` (`tools/ctil/`) lowers it to C99 at build time. The firmware is **all HLE**. No PUP and no
firmware files go into it.

- LV2 syscalls and the PRX libraries are Lisp in `src/sys/ps3/lv2` (package `SYS.PS3.LV2`).
- The loader is `src/sys/ps3/loader` (package `SYS.PS3.LOADER`).
- The PS3 is one machine of the kit (`src/sys/<machine>`). Its guest ISAs are in `src/isa`.
- `docs/isa.md` tells how to add an ISA, and which machine uses each ISA.

## Rules of the project

Obey these rules. They apply to all of the project.

- **RPCS3 is a reference for facts only.** RPCS3 is GPL-2.0-only, and xspe is GPL-3.0-or-later.
- Read a checkout of RPCS3 to learn the behavior. Examples are the checks and error codes of a syscall, a struct
  layout and the order of the callbacks of a library. Then write the behavior in the Lisp of the project yourself.
- Never translate or copy RPCS3 code into xspe, into a skill or into a commit message.
- Cite a fact from RPCS3 as a fact. `src/sys/ps3/loader/elf.lisp` gives an example: "Layouts follow RPCS3's
  Emu/Cell/PPUModule.cpp and lv2/sys_process.h (facts only)".
- Keys are data. The SELF key tables in `src/sys/ps3/loader/keys.lisp` are values, not code.
- **Encrypted content follows the method of RPCS3.** Disc SELFs decrypt with the key tables as data. NPDRM content
  needs the `.rap` file of the user, or a klicensee that the host derives from `act.dat` and the IDPS.
- Never ship or invent keys or licenses.
- **Keep the Lisp easy to read.** Keep `defhle`, `deflv2`, `define-guest-struct` and the other macros. When ctil
  fails on a form, make a minimal repro and fix ctil.
- **The tests check ctil, not ECL.** The tests compare the output of ctil with the golden files (`tests/golden/`).
- After an intended change, accept the new output with `-DXSPE_ACCEPT=ON` and `ctest -L golden`. Then examine the
  diff.
- To compare the semantics of CL with ECL, configure with `-DXSPE_ECL_ORACLE=ON` and run `ctest -L oracle`.
- **Cite the sources.** Each fact, table or algorithm from a different source gets an entry in `docs/refs.md`. The
  entry gives the exact version: the edition, the order number, the tag or the commit. Cite its key where you use
  it.
- Mark a fact from memory *(unverified)* until a source confirms it.
- **The build uses CMake and ctest.** Keep file names at 8 characters or less where possible (`prx4user.lisp`,
  `gcmsys.lisp`). Use one CL package for each area.
- **Runs are deterministic.** Each host interface (`defhost`) has a deterministic Lisp reference, which the tests
  use. The unix resolute gives the real interfaces.

## The PS3 software model

- **LV2** is the kernel of the game OS of the PS3. It runs under the hypervisor, LV1. A game is one process. The
  game calls LV2 with `sc`.
  - **r11 holds the syscall number, r3..r10 hold the arguments, and r3 gets the result.**
  - The result is an s32 with sign extension: `CELL_OK` (0) or an error `0x8001xxxx`.
  - Out-parameters are guest pointers. The syscall keeps the non-volatile registers.
- **Libraries** are PRX modules: `liblv2.sprx`, `libsysutil*.sprx`, `libgcm_sys.sprx`, `libfs.sprx`, `libio.sprx`,
  `libaudio.sprx` and others. They export functions and variables by **NID**.
  - A NID is the first 4 bytes of `SHA-1(name ‖ 16-byte suffix)`, read little-endian. For example,
    `(nid "sys_initialize_tls")` is `#x744680A2`.
  - The ELF of the game has **import stubs** for each library: the name, the count, the FNID table and the table of
    stub slots.
  - The loader writes the address of the OPD of the target function into each slot.
  - For some functions, only the NID is available.
- **The call convention** is the 64-bit PowerPC ELF ABI as the PS3 uses it, with 32-bit pointers.
  - Integer and pointer arguments go in r3..r10, then in the parameter save area at `r1 + 48 + 8i`.
  - Float arguments go in f1..f13, with a separate count. The result is in r3 or f1.
  - A function returns through LR. r2 is the TOC, and r13 is the TLS pointer.
  - A function pointer is an **OPD**: `{u32 entry, u32 toc}`.
- **The boot** has these steps:
  1. LV2 decrypts `EBOOT.BIN` (a SELF) to an ELF64 PPU executable. The executable has `PT_LOAD`, `PT_TLS`,
     `0x60000001` (`sys_process_param`) and `0x60000002` (`sys_process_prx_param`) segments.
  2. LV2 loads the segments and binds the imports.
  3. The primary thread starts at the entry OPD, with argc, argv, envp, TLS and a stack.
  4. The CRT calls `sys_initialize_tls`, runs the initializers, and then runs `main`.
  5. `exit` runs the atexit handlers and calls `sys_process_exit`.
- **Threads and sync** include these objects:
  - PPU threads (`sys_ppu_thread_*`).
  - The light-weight mutex and cond (`sys_lwmutex`, `sys_lwcond`). Their fast path is in user space, in
    sysPrxForUser. They enter the kernel only on contention.
  - The full kernel mutex, cond, rwlock, semaphore and event flag.
  - Event queues and ports. SPUs, timers, cellAudio and sysutil also use them.
  - Timers and sleeps.
- **SPUs** are available through SPU thread groups (`sys_spu_thread_group_*`, from 170) and raw SPUs (from 160).
  Game code also uses the SPURS and libspurs task system.

The references have the details. Read the reference that the task needs:

| Reference | Read it for |
|---|---|
| [references/syscalls.md](references/syscalls.md) | the number, family, arguments, semantics and error codes of a syscall |
| [references/modules.md](references/modules.md) | NIDs, PRX import and export structures, SELF and ELF, process parameters, boot, TLS, exit, atexit, exitspawn, the memory map |
| [references/libs.md](references/libs.md) | the functions and the traps of a system library (sysPrxForUser, cellSysutil, cellGcmSys, cellAudio, cellPad, cellFs, cellGame, cellSaveData, cellSync, cellSync2, sceNp, cellSpurs and others) |

## The HLE of xspe (src/sys/ps3/lv2)

Read `src/sys/ps3/lv2/README.md` first. Its "Coverage" section and its section on the libraries give the current
state: what works and what is TODO. These are the files, in load order:

| File | Contents |
|---|---|
| `nid.lisp` | `compute-nid` and `(nid "name")`, with `src/core/crypto/sha1.lisp` (SHA-1 at compile time). The tables of modules, functions and syscalls (`register-hle`, `register-lv2`). `(hle-module "sys_fs")` and `(hle-index mod name)`. |
| `abi.lisp` | The call convention. `defhle`, `deflv2`, `defhle-todo`, `deflv2-todo`, `call-hle`, `call-lv2`, `hle-tail-call`. The addresses of thunks and OPDs. Helpers for guest strings and bytes. |
| `abi.lisp` (guest structs) | `define-guest-struct`, `guest-ref`, `guest-set`, `guest-offset` and `guest-sizeof` come from `src/lib/gstruct.lisp`. The package imports them and exports them again. |
| `error.lisp` | The `CELL_E*` codes. `*hle-unimplemented-result*` (`CELL_OK` by default). |
| `hosts.lisp` | The `defhost` forms (log, tty, time, exit, pad, files) with deterministic references. |
| `alloc.lisp` | The guest arenas: user memory at `0x30000000` (213 MiB, 64 KiB granules), HLE objects at `0x2E000000`, stacks at `0xD0000000`. |
| `lv2.lisp` | Syscalls: tty, the timebase frequency, memory, the temperature (383). |
| `thread.lisp` | The PPU thread table: 64 slots, id `0x01000000 + slot`, slot 0 is the main thread. The virtual clock. `sched-block`, `sched-wake` and `hle-retry`. The thread syscalls. |
| `sync.lisp` | One LV2 object table. An id is `tag << 24 \| (slot + 1)`. It holds lwmutex, lwcond, mutex, cond, semaphore, rwlock and event flag. |
| `sync.lisp` (tags) | The tags of LV2: 0x85 mutex, 0x86 cond, 0x88 rwlock, 0x8D event queue, 0x0E event port. Also 0x95 lwmutex, 0x96 semaphore, 0x97 lwcond, 0x98 event flag, 0x11 timer. |
| `event.lisp`, `timer.lisp` | Event queues and ports. The current time, `sys_timer_usleep` and `sys_timer_sleep`, timers. |
| `prx4user.lisp` | sysPrxForUser: TLS, lwmutex, lwcond, spinlocks, threads, atexit, once, exit and exitspawn, parts of libc. |
| `sched.lisp` | `(sched-run boot max)`, the deterministic scheduler. `*sched-stop*` gives the reason for a stop. |
| `sysutil.lisp`, `msgdlg.lisp` | cellSysutil (callbacks, system parameters) and cellSysmodule. cellMsgDialog with no screen. |
| `vidout.lisp`, `pad.lisp`, `gcmsys.lisp` | cellVideoOut, cellPad (library `sys_io`), cellGcmSys. |
| `fs.lisp`, `fsdir.lisp` | The fs syscalls and cellFs (library `sys_fs`): files, directories and file operations. |
| `game.lisp` | cellGame, the system cache, a reader and a writer of PARAM.SFO. |
| `audio.lisp`, `avconf.lisp` | cellAudio. cellAudioOut and AvconfExt. |
| `sync2.lisp`, `savedata.lisp`, `trophy.lisp`, `pngdec.lisp` | cellSync2, cellSaveData, sceNpTrophy, cellPngDec. |
| `proc.lisp` | The process syscalls that read the whole process: ids, object counts, the SDK version, PARAM.SFO. |
| `plat.lisp` | The events of the platform on the virtual clock: the RSX, vblanks, audio periods, handlers. |
| `dispatch.lisp` | **It loads last.** The generated `hle-call`, `hle-call-index`, `hle-resolve`, `hle-find-module` and `lv2-syscall`. Also `hle-install-thunks`, `hle-bind-unknown`, `hle-reset` and `hle-trap`. |

### Add a function or a syscall

```lisp
(defhle "sysPrxForUser" "sys_lwmutex_trylock" ((lwmutex u32))
  (lwmutex-take cpu lwmutex))                 ; returns s32 by default

(defhle "sysPrxForUser" "sys_time_get_system_time" ()
  (:returns u64)                              ; s32 u32 s64 u64 f32 f64 void
  (host-time-usec 0))

(deflv2 403 "sys_tty_write" ((ch s32) (buf u32) (len u32) (pwritelen u32))
  ...)

(defhle-todo "cellGcmSys" "cellGcmSetFlipMode")  ; known, no body yet: logged, returns CELL_OK
(defhle-todo "cellFoo" (#x12345678 "label"))     ; a known NID whose name is unknown, no body
(deflv2-todo (402 "sys_tty_read"))
(defhle "cellFoo" "label" (...) (:nid #x12345678) ...)  ; a function whose name is unknown
```

- The module string is the **library name in the import stub**, not the file name of the PRX. Examples are
  `"sys_io"` for cellPad and `"sys_fs"` for cellFs.
- `"cellSysutil"` is also the module of cellVideoOut, cellAudioOut, cellMsgDialog and most cellSaveData functions.
- Get the module string right. If it is wrong, the import never binds.
- The NID comes from the name. Use `(:nid #x...)` only when the name is unknown.
- A parameter is `(name type)`. The types are `u8..u64`, `s8..s64`, `f32` and `f64`.
- Integer arguments come from r3 and up, then from the stack. Float arguments come from f1 and up.
- A syscall takes 8 arguments at most. It does not touch NPC, so the execution continues after `sc`.
- An HLE function returns through NPC = LR. The wrapper sets NPC *before* the body runs.
- `cpu` is the `ppu` struct. `(return-from hle v)` returns early.
- To call a different body, use `(call-hle "mod" "name" cpu args...)` or `(call-lv2 "name" cpu args...)`.
- Guest structs: declare `(define-guest-struct name (:pack 4) (field type [count]) ...)`. Then use
  `(guest-ref name field ea [i])` and `(guest-set name field ea [i] value)`.
- Guest memory is big-endian. `mem-read` and `mem-write` take the width in bits.
- **Guest callbacks** come from sysutil events, save data and trophies. The HLE cannot call guest code and wait.
  - The HLE function tail-calls the callback (`hle-tail-call`), with its own thunk as the return address. It records
    a stage and returns.
  - The `blr` of the callback goes to the thunk. The thunk enters the same HLE function again, at the next stage.
  - Such a function is `(:returns void)` and sets r3 itself.
- **A body that must wait** for a different thread, with no LV2 object for the wait, calls `(hle-retry cpu obj)`.
  The thread gives up its slice and calls the function again when it next runs.
- Add a new file to `src/sys/ps3/lv2/files.cmake` **before `dispatch.lisp`**.
- Export from `src/sys/ps3/lv2/package.lisp` only the names that other areas use.
- Body code is the static subset (`docs/lisp.md`). It has no conses and no strings at run time. A string literal is
  correct only as an argument of a host function.
- Use arrays and structs of fixed size for the kernel object tables. Use an explicit `wrap` for register widths.

### The HLE trap and the dispatch

1. Function index k (the order of the definitions) has a thunk at `*hle-thunk-base*` (`0x2DF00000`) + 8k.
2. The thunk holds the word `0x04000000 | k` (primary opcode 1, not a PowerPC instruction), then `blr`.
3. The function also has an OPD at `*hle-opd-base*` (`0x2DF80000`) + 8k. `(hle-install-thunks)` writes the thunks
   and OPDs.
4. On that word, the PPU executor runs `(hle-trap cpu k)`, which calls `(hle-call-index cpu k)`.
5. On `sc`, the PPU executor runs `(lv2-syscall cpu)`.

The loader binds each import stub in these steps:

1. `hle-find-module` finds the module by name.
2. `(hle-resolve module nid)` gives the function index.
3. The loader writes `(hle-opd-address k)` into the slot of the stub.
4. An unknown NID gets `(hle-bind-unknown module nid)`. Its thunk logs the module and the NID when the game calls
   it.

Unknown NIDs and TODO functions log through `host-hle-log` and return `*hle-unimplemented-result*`. Unknown
syscalls return `CELL_ENOSYS`.

### Tests

Configure, build and run the HLE and loader tests from the root of the repository:

```sh
cmake -S . -B build -G Ninja && cmake --build build
ctest --test-dir build -R 'hle_|loader_|lower_loader|lower_hle|lower_sched|lower_gcm' --output-on-failure
```

- `tests/sys/ps3/lv2/tests.cmake` registers `hle_<name>` for each file `nid`, `calls`, `libs`, `trap`, `audio`,
  `game`, `sync2`, `save`, `gcm`, `sysdev` and `pngdec` (`tests/sys/ps3/lv2/<name>.lisp`).
- `hle_sched` (`schedprg.lisp` and `sched.lisp`) runs programs with many threads and each sync object.
- `lower_hle`, `lower_sched` and `lower_gcm` (`tests/lower/`) lower the code to C and compare it with the golden
  output.
- Each of these tests uses the helpers in `tests/sys/ps3/lv2/check.lisp`: `(make-cpu)`, `(call cpu module nid
  args...)`, `(sc cpu number args...)`, `(r3 cpu)` and `(check label got want)`.
- `check` prints `ok label` or signals an error. Then the test fails with `[exit 1]` in place of its golden output.
- Add a check for each new body. Include the error paths.
- `loader_crypto`, `loader_elf`, `loader_self` and `loader_iso` (`tests/sys/ps3/loader/`) test the loader.
  - They check the AES and zlib vectors, and ISO and PARAM.SFO.
  - They load and bind a test ELF from `mkelf.lisp`, and run it through HLE thunks to the exit.
  - They decrypt SELF containers that the test makes with the real key tables.
  - `lower_loader` lowers the loader test to C.
- **`kit_disc`** (label `disc`, `tests/sys/ps3/loader/kitdisc.cmake`) boots the disc image that `XSPE_TEST_DISC`
  names. It uses the emulator binary, headless and deterministic.
  - It runs 120 flips at most. It needs 100 flips at least, with no call of an unknown import and no call of an HLE
    function with no body.
  - The test skips when the image is not there. Its timeout is 900 s.
  - The frames go to `build/tests/kit_disc/frames`, and the log goes to `build/tests/kit_disc/log.txt`.
- **`rec_disc`** (`tests/rec/tests.cmake`, only when the build has a recompiler) runs the same disc with the
  interpreter and with the recompiler. The two runs must end the same.
- The output of the emulator binary (`build/kit.ps3.cell.hle`) is the best signal for "what does the game need next".
  - The binary logs each call of a TODO or unknown function, and goes on with the default result of the HLE.
  - Its summary line is `run: todo calls N, unknown calls M`.
  - `--insns N` limits the run, `--log 2` logs each import, and `--profile` gives the call counts.
  - `docs/run.md` lists all the options.
- `sched-run` and `ldr-run` (the loader's wrapper of `sched-run`) stop at one of these events:
  - an HLE function with no body, an unknown import, or a syscall that is TODO or unknown
  - an exception, the exit of the process, or a deadlock.
- `*sched-stop*` and `*run-stop*` give the reason. A new call of `sched-run` continues the run.
- **Bodies that block**: a syscall that must wait calls `(sched-block slot kind obj timeout)` and returns.
- The code that ends the wait calls `(sched-wake slot result)`. It writes r3 of the waiter, and r4..r7 for an event
  receive.
- Time comes from the virtual clock (`clock-now`). The clock moves 1 µs for each 100 instructions. It jumps to the
  next deadline when each thread waits. Thus the runs are deterministic.
- Before you change the scheduler, read "Threads and the scheduler" in `src/sys/ps3/lv2/README.md`.

## The method for a new function

1. Find the module name and the function in the log of the stop. `hle-log` prints the module, the name and the
   NID.
2. For an unknown NID, find its name. The module source of RPCS3 lists NIDs with names. Take the *name*, compute
   the NID yourself, and make sure that they agree.
3. Learn the semantics. Use the SDK documentation if you have it.
4. Read the implementation of RPCS3 as facts: the argument checks, the error codes, the struct layouts, the side
   effects.
5. Examine how the game uses the function. If necessary, disassemble the caller with the PPU assembler and decoder.
6. Write the body in your own words with `defhle` or `deflv2`. Model only what the guest can see.
7. Return the correct error codes for bad arguments.
8. Add `check` forms in `tests/sys/ps3/lv2/` and run the HLE tests.
9. Run `kit_disc` or the emulator binary on the disc, and look at how far the game goes.

## When you are not sure

Say so, and mark it in the code comment. The references mark struct layouts and error codes from memory
*(unverified)*. Confirm them before you use them. Use RPCS3 as facts, or the SDK headers if the user has them.
