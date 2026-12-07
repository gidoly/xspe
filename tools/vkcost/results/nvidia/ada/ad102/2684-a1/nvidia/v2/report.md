# Vulkan command prices on the RTX 4090 (case set 2, 2026-12-07)

Measured with `tools/vkcost` (version 4, case set 2, fingerprint `6ff8ed89c8539916`) on
the RTX 4090, five shuffled runs (`--seed 1` to `--seed 5`) joined by `aggregate.py`
into `reference/`. Compared to `v1/reference` (case set 1, 2026-12-05), case set 2 adds
the four `pair dispatch+barrier` cases (compute dispatch of 1, 16, 64, and 1024 groups
of 64 with the medium shader followed by a compute-to-compute barrier).

## Machine

| | |
|---|---|
| GPU | NVIDIA GeForce RTX 4090 (AD102, PCI `0000:01:00.0`, `10de:2684:a1`), Vulkan 1.4.357 |
| Driver | NVIDIA 621.01 (`driverVersion 0x9b404000`, `VkDriverId 4`) |
| OS, CPU | Windows 10.0.26300 (Windows 11), AMD Ryzen 7 9800X3D |
| Measured (UTC) | `2026-12-07T01:22:57Z` to `2026-12-07T01:49:35Z` (421, 411, 394, 371, 401 s) |
| Clocks during the runs (`nvidia-smi`, 250 ms, 7493 samples with GPU >= 50% busy) | SM median 2760 MHz (p5 2745, max 2790), memory 10501 MHz |
| Temperature, power (GPU >= 50% busy) | median 57.4 C (max 77.6 C); median 203.2 W (max 468.3 W) |
| Timestamps | `timestampPeriod` 1 ns, `timestampComputeAndGraphics` 1 |
| Extensions | `synchronization2`, `dynamicRendering`, `extendedDynamicState` 1 and 2 (core 1.3), `VK_EXT_extended_dynamic_state3`, `VK_EXT_descriptor_buffer` (UBO 8 B, alignment 64), `VK_KHR_push_descriptor`. `device.txt` lists all 292. |

No other GPU workload or build ran during the five runs; the desktop remained open.

## What stands out

* **Case set 2 (`pair dispatch+barrier`, medium compute shader + compute-to-compute barrier):**
  * 1 group of 64: 796.8 ns GPU (730.4 ns CPU record)
  * 16 groups of 64: 826.1 ns GPU (740.1 ns CPU record)
  * 64 groups of 64: 865.0 ns GPU (751.8 ns CPU record)
  * 1024 groups of 64: 1566.0 ns GPU (726.4 ns CPU record)
* **Comparison against `v1/reference` (2026-12-05, same GPU and driver):**
  * Over the 321 shared GPU cases with non-zero prices, `v2 / v1` has a median of 1.036
    (p10 0.998, p90 1.142), with the same median SM clock (2760 MHz).
  * Over the 38 shared CPU-only cases, `v2 / v1` has a median of 1.250 (p10 0.961,
    p90 1.704).
* `reference/` holds `device.txt`, `vkcost.csv` (7263 rows), `fits.csv` (508
  coefficients in 384 groups), `fits.md`, `prices.csv` (403 cases), `summary.md`, and
  `clocks-seed1.csv` through `clocks-seed5.csv`.
