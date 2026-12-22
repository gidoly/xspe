# Vulkan command prices on Intel(R) Graphics (RPL-S, ANV, 2026-12-22)

Measured with `tools/vkcost` of xspe (its README.md gives the method). These are the first Gen12 / Raptor Lake-S
(`8086:a780` rev `0x04`) integrated GPU numbers under ANV. No SPIR-V cost model takes these numbers yet.
`fits.csv` gives each command as `cost = A + B1*C1 + ...` with standard errors, and `prices.csv` gives the price
of each case.

## Machine

| | |
|---|---|
| OS | Linux 7.2.15-tkg-eevdf-gentoo-llvm22-raptorlake x86_64 |
| GPU | Intel(R) Graphics (RPL-S, Gen12, chip `rpl`), vendorID 0x8086, deviceID 0xa780, revision 0x04, PCI 0000:00:02.0, integrated, Vulkan 1.4.363 |
| Driver | ANV, Intel open-source Mesa driver Mesa 26.3.1 (driverVersion 0x06803001), driver-id anv (VkDriverId 6) |
| vkcost | version 4, case set 2 (fingerprint 6ff8ed89c8539916) |
| Clocks | not recorded (`run.sh` samples NVIDIA and AMD clocks only) |
| Timestamps | timestampPeriod 52.0833 ns, 36 valid bits |

## Which run is which

| folder | runs | conditions | used for |
|---|---|---|---|
| `reference/` | 5 (`--seed 1` to `5`), 06:46 to 07:45 UTC (2026-12-22), ~707 s each | dedicated measurement runs, validation off | Gen12 `RPL` ANV reference prices |

## Main results

GPU time per command at the largest N, the median of the 5 runs.

* **Copies run at ~12.8 GB/s with identical device-local and host-visible throughput (unified memory)**: 4 MiB in
  328.8 us (device-local and host-visible), 64 MiB in 5.25 ms.
* **Clears and rendering.** `vkCmdClearColorImage` of 1024x1024 rgba8 takes 812 ns (rgba16f: 994 ns, rgba32f:
  2.70 us, 4096x4096 rgba8: 8.48 us). A dynamic rendering pass with one 1024x1024 rgba8 attachment and a d32 depth
  attachment (clear/store) takes 19.1 us, and 75.8 us with a half-target draw.
* **Draws and dispatches.** A draw of 3 vertices into 1 pixel (`trivial`, blend off, depth off) costs 28.6 ns on
  the GPU (32.8 ns CPU record). A dispatch of 1 group of 64 costs ~300 ns (trivial 302.6 ns, medium 298.4 ns,
  heavy 299.6 ns); 16384 groups take 179.5 us (trivial/medium) and 2.77 ms (heavy).
* **Dispatch + barrier pairs (medium).** A dispatch followed by a compute-to-compute barrier costs 662 ns for 1
  group, 846 ns for 16 groups, 1.36 us for 64 groups, and 11.8 us for 1024 groups.
* **Barriers.** ANV defers/merges consecutive memory barriers across calls (0.3 to 0.4 ns GPU at N=4096, 12.5 to
  15.5 ns CPU record); an `undefined->color-attachment` discard image barrier costs 72.3 ns GPU.
* **Submit and wait (CPU).** Empty `vkQueueSubmit` takes 7.16 us for 1 command buffer and 10.3 us for 64
  (`vkQueueSubmit2`: 7.13 us for 1 and 9.99 us for 64). A submit+wait round trip takes 43.6 us (`vkWaitForFences`),
  45.3 us (`vkWaitSemaphores`), and 50.9 us (`vkQueueWaitIdle`).
