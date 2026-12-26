<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/os/win32: Windows OS/HLE layer and virtual DLLs

The Windows OS/HLE layer (`:os.win32`), following the [src/os/README.md](../README.md) contract:
the virtual shared libraries a Windows x64 program imports (`kernel32.dll`, `ntdll.dll`,
`user32.dll`, `msvcrt.dll`, ...), Windows type table, API-set map, and NT process/DLL manager
(`nt/`).

## Files

| File | What it holds |
| --- | --- |
| `package.lisp` | the `OS.WIN32` package |
| `win32.lisp` | the forms: `defwin32-dll`, a function by its convention (`defwin32-stdcall`, `-cdecl`, `-thiscall`, `-fastcall`, `-stub`), data (`-extern`, `-variable`, `-equate`), `defwin32-apiset`; the tables they fill |
| `dll/<name>.lisp` | one file a DLL, and only one: its `defwin32-dll`, the forms written by hand, then its stubs |
| `types.lisp` | the Windows types the prototypes name, what each one is (tools/winspec; `defwin32-type`) |
| `dll/files.cmake` | the DLLs' files in order (tools/winspec) |
| `nt/layout.lisp` | the Windows process memory map |
| `nt/dlls.lisp` | the DLL manager: `define-win32-dispatch`, `HLE-RESOLVE`, `HLE-CALL`, the API-set map (`DLL-HASH`, `DLL-FILE-NAME`) |
| `nt/process.lisp` | PE32+ DLL loading (`LOAD-DLL`, `LOAD-DEPS-OF`, `EXPORT-FORWARD`), PEB, process parameters, TEB, start and exit |
| `nt/dispatch.lisp` | the dispatch, made last; `THUNK-CALL` |

## The stubs and tools/winspec

`tools/winspec/winspec.py` reads a Wine tree's `dlls/<dir>/<dir>.spec` ([WINESRC]: names, ordinals,
calling conventions, argument kinds and forwards, facts only; Wine's code is not taken) and writes one file a
DLL: 649 DLLs and their x86-64 exports (the 16-bit modules and the entries only a 32-bit or ARM build
exports left out). Each function a stub: it says its name at its first call and returns 0.

The files are **patched**, never overwritten (`XSPE_REGEN=ON`, `XSPE_WINE_DIR=<a Wine checkout>`, the
target `win32_spec_gen`; the test `win32_spec_regen` in `tests/os/win32/tests.cmake` fails when a run
would change a file).

## `+buf-base+` scratch layout

`+buf-base+` (`#x14900000`, 1 MiB before `+apiset-base+`, `nt/layout.lisp`) is partitioned without overlap:

| Offset range | Owner | Purpose |
| --- | --- | --- |
| `#x00000..#x0FFFF` | `nt/process.lisp`, `nt/start.lisp`, `nt/syscall.lisp` | Executable path, module names, loader literals |
| `#x20000..#x2FFFF` | `nt/vm.lisp` | `+vm-scratch+` (64 KiB) |
| `#x40000..#x5FFFF` | `nt/file.lisp` | `+file-scratch+` |
| `#x60000..#x6FFFF` | `nt/reg.lisp` | `+reg-scratch+` |
| `#x70000..#x7FFFF` | `nt/reg.lisp` | `+nls-path+` |
| `#x80000..#x8FFFF` | `nt/sysinfo.lisp` | `+si-tmp+` (64 KiB) |
| `#x90000..#x90FFF` | `dll/ntdll.lisp` | Depth-indexed `RtlRunOnceExecuteOnce` slots (`#x90000..#x9003F`), version strings (`#x90700..#x907FF`) |
| `#x91000..#xAFFFF` | `dll/kernelbase.lisp` | Small NT structs, UTF-16 path/conversion buffers, `kb-cmda`, `kb-env-buf` (`#xA6000..#xAFFFF`, 40 KiB) |
| `#xB0000..#xB7FFF` | `dll/gdi32.lisp` | `g32-scratch` (32 KiB) |
| `#xB8000..#xBFFFF` | `dll/kernelbase.lisp` | `kb-curdir-buf`, `kb-find-buf`, `FindFirstFile` scratch |
| `#xC0000..#xC1FFF` | `dll/version.lisp`, `dll/dbghelp.lisp` | Version info (`#xC0000`) and minidump scratch (`#xC1000`) |
| `#xD0000..#xDFFFF` | `dll/user32.lisp` | `u32-scratch` (64 KiB, including depth-indexed `CREATESTRUCT` at `+#x8000`) |
| `#xE0000..#xEFFFF` | `dll/ntdll.lisp` | Depth-indexed exception dispatch frames (`#x800` bytes each, 8 levels) |

## Composition

The Windows x64 machine ([src/sys/win32](../../sys/win32/README.md)) composes `src/sys/x64`
(`XSPE_MACHINE_BASE`) with `os/win32` and `os/win32/nt` (`XSPE_MACHINE_AREAS` /
`XSPE_MACHINE_HLE_AREAS`).
