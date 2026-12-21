# Vulkan command prices on the RX 7900 XT with RADV (NAVI31, 2026-12-21)

Measured with `tools/vkcost` of xspe (`run.sh`; its README.md gives the method). The cost model `navi31`
(`src/isa/spirv/cost/amd/rdna3/navi31.lisp`) takes these Vulkan command prices alongside the empirically measured
RDNA3 shader rows of `phoenix`. `fits.csv` gives each command as `cost = A + B1*C1 + ...` with standard errors, and
`prices.csv` gives the price of each case.

## Machine

| | |
|---|---|
| GPU | AMD Radeon RX 7900 XT (RADV NAVI31, gfx1100, RDNA3, 84 CUs), vendorID 0x1002, deviceID 0x744c, revision 0xcc, discrete, PCI 0000:03:00.0, Vulkan 1.4.363 |
| Driver | radv Mesa 26.3.1 (driverVersion 0x06803001), driver-id radv |
| OS | Linux 7.2.15-tkg-eevdf-gentoo-llvm22-raptorlake x86_64 (Gentoo) |
| vkcost | version 4, case set 2 (fingerprint 6ff8ed89c8539916) |
| Timestamps | timestampPeriod 10 ns |

## Which run is which

| folder | runs | conditions | used for |
|---|---|---|---|
| `reference/` | 5 (`--seed 1` to `5`), 16:51 to 17:13 UTC, about 265 s each | dedicated measurement runs, validation off | the `navi31` model |

No `clocks-seedN.csv` sampler files were bundled with this submission; run-to-run spreads (`p5..p95` in `summary.md`)
stay tight across all 5 seeds.

## Main results

GPU time per command at the largest N, the median of the 5 runs.

* **A submit and its wait take about 21 us of the CPU**: `vkWaitForFences` 21.0 us (20.7 to 23.4),
  `vkWaitSemaphores` 21.9 us, `vkQueueWaitIdle` 21.3 us. Empty `vkQueueSubmit` takes 3.3 us for 1 command buffer
  and 14.4 us for 64; `vkQueueSubmit2` takes 3.2 us for 1 and 14.1 us for 64.
* **RADV merges barriers that come one after another.** At N=4096, each `vkCmdPipelineBarrier` and
  `vkCmdPipelineBarrier2` costs 0.1 to 0.3 ns for images, buffers and memory (alone at N=1, 360 to 1040 ns). An
  undefined-to-color-attachment discard costs 548 ns.
* **Events cost what barriers do not.** A set+wait costs 1326 ns (sync2) and 1324 ns (sync1); set+wait+reset costs
  1404 ns (sync2) and 1403 ns (sync1); a set or reset alone costs 260 ns.
* **A draw of 3 vertices into 1 pixel costs 5.1 to 9.5 ns** on the GPU (baseline alone 5.9 ns, recorded in 9.1 ns). A
  dispatch of 1 group of 64 costs 7.5 ns (trivial) to 13.3 ns (heavy); 16384 groups take 3.8 us (trivial), 4.2 us
  (medium), and 82.8 us (heavy).
* **Copies show L2/Infinity Cache vs VRAM/PCIe tiers.** A 4 MiB device-local buffer copy takes 4.3 us (~979 GB/s,
  cache-resident), while 64 MiB device-local takes 196.8 us (~341 GB/s) and 64 MiB host-visible takes 2.45 ms
  (~27.4 GB/s over PCIe). A 64 MiB device-local buffer-to-image copy takes 192.0 us.
* **Clears and passes.** `vkCmdClearColorImage` of rgba8 1024x1024 takes 2.9 us (4096x4096: 45.5 us; rgba32f
  1024x1024: 11.1 us). A load/store dynamic render pass with 1 rgba8 1024x1024 attachment takes 66.8 ns (4 attachments:
  170.1 ns); clear/store takes 1.54 us (1 attachment) to 5.80 us (4 attachments).
