# Vulkan command prices on the Granite Ridge RDNA2 iGPU with AMD proprietary driver (RAPHAEL_MENDOCINO, 2026-12-21)

Measured with `tools/vkcost` of xspe (`run.ps1`; its README.md gives the method). These are the first Windows AMD
proprietary driver (`amd`, `VkDriverId 1`) numbers for the Granite Ridge RDNA2 integrated GPU (`1002:13c0` rev `0xcb`),
complementing the Linux RADV measurement (`amd/rdna2/raphael_mendocino/13c0-c9/radv/v2`). `fits.csv` gives each command
as `cost = A + B1*C1 + ...` with standard errors, and `prices.csv` gives the price of each case.

## Machine

| | |
|---|---|
| GPU | AMD Radeon(TM) Graphics (Granite Ridge, RAPHAEL_MENDOCINO, RDNA2, 2 CUs), vendorID 0x1002, deviceID 0x13c0, revision 0xcb, integrated, Vulkan 1.4.315 |
| Driver | AMD proprietary driver 26.12.1 (AMD proprietary shader compiler) (driverVersion 0x00800161), driver-id amd |
| OS | Windows 10.0.26300 |
| vkcost | version 4, case set 2 (fingerprint 6ff8ed89c8539916) |
| Timestamps | timestampPeriod 10 ns |

## Which run is which

| folder | runs | conditions | used for |
|---|---|---|---|
| `reference/` | 3 (`--seed 1` to `3`), 20:46 to 21:19 UTC, about 960 s each | dedicated measurement runs, validation off | Windows `amd` driver comparison on `RAPHAEL_MENDOCINO` |

No `clocks-seedN.csv` sampler files were collected on Windows.

## Main results

GPU time per command at the largest N, the median of the 3 runs.

* **A submit and its wait take 44 to 49 us of the CPU**: `vkWaitForFences` 49.1 us (44.8 to 91.2),
  `vkWaitSemaphores` 49.0 us (45.9 to 57.9), `vkQueueWaitIdle` 43.8 us (37.9 to 49.2) — roughly 2x Linux RADV on
  the same chip (`13c0-c9/radv/v2`, ~22 us). Empty `vkQueueSubmit` takes 6.9 us for 1 command buffer and 13.6 us for
  64 (`vkQueueSubmit2`: 7.0 us for 1 and 12.9 us for 64).
* **Unlike RADV, barriers are not merged away across consecutive calls.** At N=4096, a memory barrier costs 127 ns
  (transfer->transfer), 161 ns (compute->compute), 727 to 739 ns (color-attachment->fragment), and 782 to 784 ns
  (all->all). A 256B buffer barrier costs 87 ns, a color-attachment<->shader-read image barrier 400 ns, and an
  undefined->color-attachment discard 1563 to 1579 ns.
* **Events**: set+wait costs 494 ns (sync1) / 581 ns (sync2); set+wait+reset costs 646 ns (sync1) / 762 ns (sync2);
  set alone costs 143 ns (sync1) / 267 ns (sync2); reset alone costs 143 to 148 ns.
* **A draw of 3 vertices into 1 pixel costs 13.5 to 13.6 ns** on the GPU (recorded in 15.6 to 30.6 ns). A dispatch of
  1 group of 64 costs 14.3 ns (trivial), 14.8 ns (medium), and 303.3 ns (heavy); 16384 groups take 67.4 us (trivial),
  140.0 us (medium), and 4.97 ms (heavy).
* **Copies and clears.** A 4 MiB device-local buffer copy takes 117.2 us (~35.8 GB/s) and 64 MiB takes 1.94 ms
  (~34.6 GB/s); 4 MiB host-visible takes 213.8 us and 64 MiB takes 7.26 ms. `vkCmdClearColorImage` of rgba8
  1024x1024 takes 69.8 us (4096x4096: 1.11 ms; rgba32f 1024x1024: 326.2 us).
