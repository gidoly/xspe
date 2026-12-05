# Vulkan command prices on the RTX 4090 (2026-12-05)

Measured with `tools/vkcost` of xspe (README.md there gives the method in full). These
numbers are for the Vulkan rows of the `ad102` cost model, which today prices only
shader instruction classes. Liz picks the Lisp form. `fits.csv` gives each command as
`cost = A + B1*C1 + ...` with standard errors, and `prices.csv` gives the raw price of
each case. The files named here are in `reference/`.

## The second reference run

`reference/` now holds a second set of five runs, made with the scripts of the new
layout (`run.ps1`, the first real run of the Windows commands) on the same machine,
driver and case set, from 18:49 to 19:17 UTC on 2026-12-05. The first set ran from
02:23 to 06:11 UTC that day. Git keeps the first set's files. The numbers in the text
below are from the first set.

* **GPU: the same.** Over the 299 GPU cases, the new price divided by the old has a
  median of 1.000, and 80% of the cases are between 0.97 and 1.007. The SM clock had the
  same median (2760 MHz, p5 2715), and the power a median of 240 W.
* **CPU record: a few ns more for each short command.** The commands that take less
  than about 30 ns to record took 15 to 55% more: `vkCmdDraw` 16 ns -> 24 ns in each of
  the five runs, `vkCmdDrawIndexed` 1.55x, the dynamic states 1.1x to 1.2x. The longer
  ones changed by less than 5%: render passes, copies, barriers, and `vkQueueSubmit` of
  8 command buffers (6671 -> 6736 ns). That is a fixed cost of a few ns added to each
  call, not a slower CPU in general. The cause is not known: the runs did not log the
  CPU clocks or the load of other programs. No game ran. Use the CPU record prices of
  the short commands with a margin of about 50%.
* `device.txt`: vkcost on Windows wrote `revision unknown (no sysfs here)` and
  `os: Windows`. The revision (0xa1, from the Windows PNP id) and the OS build are added
  by hand, with an `(added: ...)` note.

## Machine

| | |
|---|---|
| GPU | NVIDIA GeForce RTX 4090 (AD102), Vulkan 1.4.357 |
| Driver | NVIDIA 621.01 (driverVersion 0x9b404000) |
| OS, CPU | Windows 11 Home 10.0.26300, AMD Ryzen 7 9800X3D |
| Clocks during the runs (nvidia-smi, 250 ms, samples with the GPU at least 50% busy) | SM median 2760 MHz (p5 2715, max 2790), memory 10501 MHz, P0 |
| Temperature, power | at most 80 C; median 232 W, at most 473 W |
| Timestamps | timestampPeriod 1 ns, 64 valid bits |
| Extensions | synchronization2, dynamicRendering, extendedDynamicState 1 and 2 (core 1.3), VK_EXT_extended_dynamic_state3 (all the states that were checked), VK_EXT_descriptor_buffer (UBO descriptor 8 B, offset alignment 64), VK_KHR_push_descriptor, multiDrawIndirect. `device.txt` lists all 292. |

The clocks were not locked: that needs administrator rights. Nothing else ran a GPU
workload: no game, no ScarletNX run. The desktop (a browser, Discord, Spotify) stayed
open, at a few percent of the GPU.

## Method

* A case records N copies of a body between two `vkCmdWriteTimestamp2(ALL_COMMANDS)`.
  An empty timestamp pair just before it, in the same command buffer, is the baseline.
  GPU ns per command = (body pair minus empty pair) / N.
* N = 1, 4, 16 ... 4096. Each N has 30 runs after one warm-up run. The price is the row
  at the largest N: the cost per command when the GPU executes the commands back to
  back (throughput). The `gpu` rows at N = 1 are the cost of a single command with an
  idle GPU around it, but the timestamps make them coarse (they come in steps of 32 to
  1024 ns).
* The CPU cost of recording (`cpu_record`) is timed with QueryPerformanceCounter around
  the N bodies. The calls go through `vkGetDeviceProcAddr` pointers, with no loader
  trampoline.
* **Five runs, each in its own process with its own random order of the cases**
  (`--seed 1..5`), joined by `aggregate.py`. A first try with two runs in the same order
  showed that one run is not enough. Each run's p5..p95 was tight, but a third of the
  cases moved by more than 10% between the runs, a few by 3x: a case inherits the L2 and
  the clocks from the case before it. With the shuffled runs, the range over the 5 runs
  is 1.3% of the price for the median case. `run_lo_ns` and `run_hi_ns` in `vkcost.csv`
  give that range.
* 361 GPU cases and 39 CPU cases. One run takes 7 minutes.

## Main results

All the numbers are the median over the 5 runs, as the GPU time per command at the
largest N, unless they say otherwise. "CPU" is the time to record the command.

### Sync

* **A barrier costs nothing on an idle GPU.** Memory, buffer and image barriers, in one
  stage or across stages, and layout changes (also of a 64 MiB image or of depth)
  measure 0 ns. This driver does no layout work for these transitions. There are two
  exceptions, which flush or invalidate caches: `ALL_COMMANDS -> ALL_COMMANDS` with
  memory access, and `COMPUTE -> DRAW_INDIRECT|VERTEX_INPUT`. Each costs **1.02 us**.
* **After work, a barrier costs its drain.** A 64 B copy alone costs 8.7 ns, and a copy
  followed by a transfer->transfer barrier costs 715 ns. With a 4 MiB copy the cost goes
  from 7.8 us to 8.9 us, because the barrier stops the copies from overlapping.
* Events: set, set+wait and reset each cost about **0.57 us**, and set+wait+reset costs
  1.15 us. The old calls (sync1) cost the same.
* CPU: one barrier takes 140 to 160 ns to record. Each further buffer barrier in the same
  call adds about 32 ns, and each further image barrier about 68 ns. Recording a set of
  an event takes 24 to 29 ns.
* sync1 against synchronization2: the GPU cost is the same (1022.6 against 1021.6 ns for
  all->all). `vkCmdPipelineBarrier` takes about 15 ns more CPU to record.

### Copies (one copy, executed back to back)

| size | buffer->buffer, device | buffer->buffer, host-visible source | buffer->image rgba8, device |
|---|---|---|---|
| 64 B | 8.7 ns | 8.7 ns | 18.7 ns |
| 1 KiB | 20 ns | 21 ns | 23 ns |
| 16 KiB | 263 ns | 262 ns | 264 ns |
| 256 KiB | 864 ns | 860 ns | 4.21 us |
| 4 MiB | 7.83 us | 7.86 us (N=1: 159 us) | 67.3 us |
| 64 MiB | 164 us (409 GB/s) | 2.50 ms (26.8 GB/s, PCIe) | 1.08 ms |

**Caution: L2.** The card has 72 MiB of L2. When the same range is copied again and
again, a working set under that size stays in L2. The host-visible column shows it: a
4 MiB copy costs 7.9 us when repeated, and 159 us the first time (26 GB/s over PCIe).
For data that the CPU just wrote, use the N = 1 price or the 64 MiB rate. Copies to an
image are 5 to 9 times slower than copies between buffers from 256 KiB up.

CPU: 34 ns (small) to 110 ns (large) for a buffer copy, and 90 to 107 ns for a copy to
an image.

### Clears and blits

| command | GPU |
|---|---|
| `vkCmdClearColorImage` rgba8 256x256, 1024x1024, 4096x4096 | 102 ns, 1.62 us, 79.0 us |
| `vkCmdClearColorImage` rgba16f, rgba32f 1024x1024 | 3.26 us, 10.3 us |
| `vkCmdClearDepthStencilImage` d32 1024x1024 | 570 ns |
| `vkCmdClearAttachments` in a pass: colour 1024x1024, colour 64x64, depth 1024x1024 | 213 ns, 12.8 ns, 563 ns |
| `vkCmdBlitImage` rgba8 1024 unscaled, scaled to 512 (linear) | 4.14 us, 2.78 us |
| `vkCmdBlitImage` rgba16f, rgba32f unscaled | 6.38 us, 11.1 us |
| `vkCmdBlitImage` rgba8 -> rgba16f (format conversion) | 6.30 us |

CPU: about 135 ns for a clear and 330 ns for a blit.

### Binds and dynamic state

| command | GPU alone | GPU with a 3-vertex draw (draw alone: 2.2 ns) | CPU |
|---|---|---|---|
| `vkCmdBindPipeline` graphics, same pipeline again | 0 | 2.2 ns | 102 ns |
| `vkCmdBindPipeline` graphics, another pipeline (shaders or state) | 76 to 82 ns | 78 to 84 ns | 176 ns |
| `vkCmdBindPipeline` compute | 0 | (in the dispatch, below) | 113 to 118 ns |
| `vkCmdBindDescriptorSets` | 2.5 ns per set | 1.8 + 2.1 ns per set | 20 ns + 5 ns per set |
| `vkCmdPushConstants` | 0.9 + 0.05 ns per byte | 2.4 + 0.047 ns per byte | 13 to 20 ns |
| `vkCmdPushDescriptorSetKHR` (1 UBO) | 1.0 ns | 4.8 ns | 13 ns |
| `vkCmdSetDescriptorBufferOffsetsEXT` | 4.0 ns | 4.8 ns | 9.6 ns |
| `vkCmdBindVertexBuffers`, `vkCmdBindIndexBuffer` | 5.4 ns, 1.8 ns | 6.8 ns, 3.8 ns | 7 ns |
| `vkCmdSet*` dynamic state (12 commands) | 0.2 to 2.2 ns | 2.5 to 6.5 ns | 5 to 20 ns |

### Dynamic rendering, begin and end (1024x1024 rgba8 attachments, no draw)

| load/store | 1 attachment | 2 | 3 | 4 | fit |
|---|---|---|---|---|---|
| load/store | 20 ns | 22 ns | 23 ns | 25 ns | 18.3 + 1.7 ns per attachment |
| dontcare/store | 20 ns | 139 ns | 23 ns | 25 ns | (two states, below) |
| load/dontcare | 387 ns | 775 ns | 1.16 us | 1.63 us | 400 ns per attachment |
| dontcare/dontcare | 386 ns | 779 ns | 1.16 us | 1.55 us | 388 ns per attachment |
| clear/store | 211 ns | 542 ns | 2.96 us | 4.19 us | not linear |
| clear/dontcare | 585 ns | 1.25 us | 2.98 us | 4.16 us | not linear |

* A pass with store op `DONT_CARE` costs about 390 ns per attachment. The driver does
  work for a discard. A plain load/store pass costs about 20 ns.
* **Two states.** A load/store or dontcare/store pass costs either about 20 ns or about
  139 ns, depending on the case that ran before it. The run range shows both values
  (for example 1 attachment with a render pass object: 20 to 139 ns). The cause is
  probably the compression or fast-clear state that the attachment holds. A model can
  take 139 ns as the cost after a clear and 20 ns otherwise.
* Depth only: load/store 21 ns, clear/store 156 ns.
* Render pass objects cost the same on the GPU (1 attachment, load/dontcare: 464 against
  387 ns; 4 attachments, clear/store: 4.22 against 4.19 us). They are 50 to 60 ns cheaper
  to record (375 against 431 ns).
* CPU: 430 to 810 ns for begin and end, about 75 ns more for each attachment.

### Compound: a draw with its pipeline

The pipelines: fragment shader trivial (a constant), medium (4 texture samples and 32
dependent FMAs) or heavy (16 samples and 128 iterations of sin, exp2 and fract), blend
on or off, depth on or off (LEQUAL, write). There is no vertex input: the vertex shader
makes a grid of triangles from `gl_VertexIndex`. "Half" covers half of the 1024x1024
target, and "1px" puts all the triangles in one pixel (vertex-bound).

| vertices | 3 | 3 | 3072 | 3072 | 98304 | 98304 | 1048575 | 1048575 |
|---|---|---|---|---|---|---|---|---|
| coverage | 1px | half | 1px | half | 1px | half | 1px | half |
| trivial (4 pipelines) | 2.2 ns | 1.20 us | 94 ns | 1.30 to 1.44 us | 2.99 us | 4.2 to 6.5 us | 31.8 us | 31.9 to 37.5 us |
| medium (4 pipelines) | 2.2 ns | 2.37 to 2.55 us | 94 ns | 3.10 to 3.32 us | 2.99 us | 6.7 to 7.8 us | 31.8 us | 31.9 to 32.5 us |
| heavy (4 pipelines) | 2.2 ns | 37.7 to 37.9 us | 94 ns | 43.6 to 43.9 us | 2.99 us | 68.8 to 69.5 us | 31.8 us | 139 to 140 us |
| **median of the 12** | **2.2 ns** | **2.46 us** | **94 ns** | **3.23 us** | **2.99 us** | **7.05 us** | **31.7 us** | **32.2 us** |

The median over all 96 draw cases is 3.0 us. That number depends on which cases were
picked. The column medians are the better unknown-pipeline prices for a draw of a given
size. Fit for each pipeline (`fits.csv`):

* `A` = 2.2 ns per draw (all 12 pipelines)
* vertices: 0.030 to 0.032 ns each (about 32 G vertices/s)
* covered pixels: trivial 0.0023 ns (about 430 G pixels/s), medium 0.0051 to 0.0055 ns,
  heavy 0.088 ns
* The worst residual is 2 to 4% for trivial without depth, and up to 44% for heavy.
  Heavy with 1M tiny triangles over half the target costs more than the sum of the two
  terms: quads that are only partly covered also run the shader.

Blend costs almost nothing here. Depth adds up to 50% at 98k vertices over half the
target (trivial: 4.3 against 6.5 us).

Other draws (trivial pipeline): `vkCmdDrawIndexed` costs the same as `vkCmdDraw` (3.0
ns, 1px). `vkCmdDrawIndirect` costs 8.4 ns + 1.2 ns for each draw in the buffer (1px),
and `vkCmdDrawIndexedIndirect` 8.2 ns + 2.1 ns for each draw. Recording any draw takes
16 to 25 ns of CPU.

### Compound: a dispatch with its pipeline (64 threads in each group)

| groups | 1 | 64 | 1024 | 16384 | fit |
|---|---|---|---|---|---|
| trivial (one store) | 158 ns | 240 ns | 890 ns | 7.91 us | 176 ns + 0.53 ns per group |
| medium (32 FMAs) | 178 ns | 240 ns | 887 ns | 7.91 us | 192 ns + 0.52 ns per group |
| heavy (128 x sin, exp2) | 216 ns | 380 ns | 4.61 us | 72.8 us | 190 ns + 4.07 ns per group |
| **median** | **178 ns** | **240 ns** | **890 ns** | **7.91 us** | |

A dispatch has a floor of about 160 ns, even when the dispatches run back to back. A
draw has a floor of 2.2 ns. Recording a dispatch takes 204 ns of CPU, and recording a
draw 16 ns. `vkCmdDispatchIndirect` with 64 groups costs 260 ns.

### Pairs, merges and reorders

| pair | separate | together | what the merge or reorder saves |
|---|---|---|---|
| copy 64 B + barrier | 8.7 + 0 ns | 715 ns | the barrier costs ~0.7 us after work |
| copy 4 MiB + barrier | 7.83 us + 0 | 8.89 us | ~1.1 us |
| two barriers against one merged barrier (after a 64 B / 256 KiB / 4 MiB copy) | 713 ns / 1.93 us / 8.88 us | 715 ns / 1.91 us / 8.95 us | 0 GPU; 110 ns CPU (429 -> 318 ns) |
| two barriers, idle GPU | 0 | 0 | 0 GPU; 93 ns CPU |
| copy + copy, two calls against one call with two regions (64 B to 4 MiB) | same | same | 0 GPU; 7 to 9 ns CPU |
| reorder: A; barrier; B; barrier against A; B; barrier (64 B, 256 KiB, 4 MiB) | 727 ns, 2.78 us, 16.8 us | 723 ns, 2.79 us, 16.8 us | 0 GPU; 180 to 240 ns CPU |
| clear a target, then draw (half the target, trivial) | | | |
| ... `vkCmdClearColorImage` + 2 barriers, then a pass with load + draw | | 3.33 us | |
| ... a pass with load op clear + draw | | 1.34 us | 2.0 us saved against the separate clear |
| ... a pass with load + `vkCmdClearAttachments` + draw | | 1.34 us | the same as load op clear |
| ... a pass with load + draw (no clear) | | 1.20 us | a clear in the pass costs 146 ns |
| bind pipeline (another) + draw 3 vertices 1px | 76 + 2.2 ns | 78 ns | nothing |

On this driver, a transfer->transfer barrier costs one drain of the work before it, and
a second barrier with nothing new in flight costs nothing. So merging barriers saves
only CPU. Removing a barrier that separates work that could overlap saves the drain:
0.7 to 1.1 us.

### Extensions: the rows that they change

| choice | GPU | CPU (record or call) |
|---|---|---|
| synchronization2 against the old barrier and event calls | the same | sync2 is 10 to 15 ns cheaper per barrier |
| `vkQueueSubmit2` against `vkQueueSubmit` | (no GPU work) | 6.50 us + 28 ns per command buffer against 6.43 us + 31 ns |
| dynamic rendering against render pass objects | the same | render pass objects are 50 to 60 ns cheaper |
| extended dynamic state: `vkCmdSetDepthTestEnable` + draw against a switch between two pipelines + draw | 6.5 ns against 78 ns | 25 ns against 203 ns |
| EDS3 `vkCmdSetColorBlendEnableEXT` + draw against a pipeline switch (blend) + draw | 3.8 ns against 78 ns | 21 ns against 194 ns |
| descriptor buffer offsets + draw, push descriptor + draw, against bound sets + draw | 4.8, 4.8 against 4.0 ns | 24, 28 against 41 ns |

### CPU calls

| call | median |
|---|---|
| `vkQueueSubmit`, 1 to 64 command buffers | 6.43 us + 31 ns per command buffer (fit error 1 to 2%) |
| `vkQueueSubmit2` with a timeline semaphore signal | 6.64 us |
| `vkWaitForFences` on a signalled fence, `vkGetFenceStatus`, `vkResetFences` | 228 ns, 217 ns, 164 ns |
| `vkGetSemaphoreCounterValue` | 24 ns |
| `vkWaitSemaphores` on a value already reached | 3.29 us (14x a fence wait) |
| `vkSignalSemaphore` from the host | 1.36 us |
| a submit of an empty command buffer, then the wait: fence / timeline semaphore / `vkQueueWaitIdle` | 30.7 us / 33.2 us / 39.5 us |

## Limits of these numbers

* A throughput price comes from commands that run back to back on the same resources.
  Small copies and draws overlap, and data under 72 MiB stays in L2. The N = 1 rows and
  the 64 MiB rows show the other end.
* The fits are linear. Copies, colour clears and attachment clears are not linear on
  this card (the worst residual is 55 to 93%). Their tables by size in `prices.csv` are
  better than one slope.
* Some cases have two states (begin/end after a clear, some dispatches). The run range
  shows them. The medians are those of the state that was more frequent.
* The draws have no vertex input and no index fetch from a large buffer. The heavy
  shaders are synthetic.
* The timestamps at N = 1 come in steps, so a single command under about 100 ns reads
  as 0.

## Files

| file | contents |
|---|---|
| `vkcost.csv` | all the rows: command, variant, size, pipeline, metric, n, median_ns, p5_ns, p95_ns, runs, run_lo_ns, run_hi_ns, nruns (the 5 runs joined) |
| `prices.csv` | one row for each case: the price at the largest N, its p5..p95, the price at N = 1, the slope, the CPU record time |
| `fits.csv`, `fits.md` | `cost = A + B1*C1 + ...` for each command and group, with the standard errors, the point count and the worst residual |
| `summary.md` | all the tables |
| `device.txt` | the device, the driver, the features and all the extensions |
| `clocks-seed*.csv` | the nvidia-smi samples of each run |
