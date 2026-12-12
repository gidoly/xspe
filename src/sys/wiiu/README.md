<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/wiiu: Wii U

The Wii U machine built on `src/isa/ppc` (model `espresso`, routed through `XSPE_PPC_BUS`).

## What is described

- **CPU (`sched.lisp`, `loop.lisp`):** Tri-core IBM Espresso at 1.243125 GHz (`espresso` model:
  paired singles, 8 IBAT/8 DBAT via `HID4[SBE]`, `HID5`, `PIR`/`UPIR` set to 0/1/2 per core,
  `PVR` `70010201h`, 62.15625 MHz timebase, decrementer and external IRQ delivery), driven via
  `define-event-slots` and `run-until-frame-end` (`src/lib/sched.lisp`).
- **Memory map (`bus.lisp`):** 32 MiB MEM1 eDRAM (`F4000000h` and `00000000h` physical mirror),
  32 MiB code/RPX region (`02000000h`), 3 MiB MEM0 SRAM (`08000000h` / `F8000000h`), MEM2 DDR3
  (`10000000h..4FFFFFFFh`), 16 KiB locked L1 cache (`E0000000h` / `FFC00000h`), Cafe OS HLE
  thunk table (`03F00000h`), and Latte/Hollywood MMIO (`0C200000h`, `0D000000h`, `0D800000h`).
- **Latte / Hollywood MMIO (`latte.lisp`):** `LT_CHIPREVID` (`CAFE0021h`), `HW_VERSION`
  (`00000021h`), `LT_TIMER`, per-core interrupt status/mask registers (`LT_INTSR_PPC0..2` /
  `LT_INTMR_PPC0..2`), tri-core PPC/ARM IPC mailboxes (`LT_IPC_*`), and Latte GPU display
  controller & command processor registers (`D1GRPH_*`, `D2GRPH_*`, `CP_RB_*`, `VBL_COUNT`).
- **Cafe OS HLE (`cafe.lisp`):** Declarative `defcafe` hooks (`src/core/hook.lisp`) generating
  import lookup and 8-byte `sc; blr` thunk dispatch covering core `coreinit.rpl`
  (`OSGetCoreId`, `OSGetCoreCount`, `OSGetTime`, `OSGetTick`, `OSReport`, `OSAllocFromSystem`,
  `MEMAllocFromDefaultHeapEx`, `OSScreen*`, `OSExitThread`, `_Exit`), `gx2.rpl` (`GX2Init`,
  `GX2SetTVBuffer`, `GX2SetDRCBuffer`, `GX2SetTVEnable`, `GX2CopyColorBufferToScanBuffer`,
  `GX2SwapScanBuffers`, `GX2Flush`, `GX2WaitForVsync`, `GX2GetSwapStatus`), `vpad.rpl`
  (`VPADInit`, `VPADRead`), and `proc_ui.rpl` (`ProcUIInit`, `ProcUIProcessMessages`,
  `ProcUIShutdown`).
- **Loader (`loader.lisp`):** Cafe OS `.rpx`/`.rpl` (decompression of `SHF_RPL_ZLIB` sections
  via `src/lib/inflate.lisp`, `SHT_RPL_IMPORTS` binding, `SHT_RELA` PowerPC relocations) and
  standard big-endian 32-bit PowerPC `ELF32` (`EM_PPC`).
- **Presenter (`present.lisp`, `show.lisp`):** TV framebuffer scan-out (RGBA8888, XRGB8888,
  RGB565) with FNV-1a frame hashing.

## What is not described yet

- Latte GPU PM4 command buffer execution and R700 shader lowering (`src/isa/r700`)
- Multi-threaded Cafe OS thread scheduler (`OSCreateThread` / `OSResumeThread`) across all 3 cores
- Full IOSU filesystem / audio (`sndcore2`) / network libraries and WUD/WUX disc images

## Building and testing

```sh
cmake -B build-wiiu -G Ninja -DXSPE_MACHINE=wiiu -DXSPE_ENABLE_TESTING=ON
cmake --build build-wiiu --target kit.wiiu.espresso.hle
ctest --test-dir build-wiiu -R '^(wiiu_.*|lower_wiiu_.*)$' --output-on-failure
```
