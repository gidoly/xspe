# vkcost

The GPU and CPU price of Vulkan commands on one machine, measured on the card, for
the Vulkan rows of a GPU cost model (`src/isa/spirv/cost/<gpu>.lisp`,
[docs/cost.md](../../docs/cost.md); the commands are those of
[docs/gfx.md](../../docs/gfx.md) and `src/isa/vk`). A standalone Vulkan 1.3 program
in C99: headless (no surface), nothing of xspe linked in.

## Method

A case records N copies of a body in one command buffer between two
`vkCmdWriteTimestamp2` (`ALL_COMMANDS`). An empty timestamp pair recorded just
before it, in the same command buffer and state, is the baseline:

    GPU ns per command = ((t3 - t2) - (t1 - t0)) * timestampPeriod / N

N is 1, 4, 16 ... 4096. Each N runs 30 times after one warm-up run, and a row gives
the median, p5 and p95 of the runs. A sweep stops before a submit would take more
than 300 ms (the Windows TDR is 2 s). Before the first case, 2 s of heavy dispatches
bring the clocks up.

One process's p5..p95 is tight, but a case's median moves between processes by more
than that: it inherits the L2 and the clocks from the case before it. On the RTX 4090,
two runs in the same order agreed within 2% for the median case, but a third of the
cases moved by more than 10%, a few by 3x. So a price comes from several processes,
each with its own order of cases (`--seed N` shuffles them), joined by
`aggregate.py`: the median over the runs of each run's median, with the lowest and
highest run median beside it.

Metrics of `vkcost.csv`:

| metric | meaning |
|---|---|
| `gpu` | GPU ns per command at this N. At the largest N, the throughput price (commands that can overlap do) |
| `gpu_slope` | the marginal ns per command between the two largest N |
| `cpu_record` | CPU ns to record one body (the `vkCmd*` calls, through `vkGetDeviceProcAddr` pointers) |
| `cpu` | CPU ns of a call that records nothing: `vkQueueSubmit` with 1 to 64 command buffers, fences, timeline semaphores, submit-to-wait round trips |

The cases:

* sync: `vkCmdPipelineBarrier2` and `vkCmdPipelineBarrier` (memory, buffer and image
  layout barriers, in one stage and across stages, 1 to 16 barriers in one call),
  events (set, wait, reset; synchronization2 and the old calls)
* copies: buffer to buffer and buffer to image, 64 B to 64 MiB, from device-local
  and host-visible memory
* clears (`vkCmdClearColorImage`, `vkCmdClearDepthStencilImage`,
  `vkCmdClearAttachments`) and blits (scaled and unscaled, three formats, a format
  conversion)
* binds (pipelines, descriptor sets, push constants 4 to 128 B, push descriptors,
  descriptor buffers, vertex and index buffers) and dynamic state, each alone and
  with a 3-vertex draw into one pixel
* dynamic rendering begin and end, 1 to 4 colour attachments and depth, every load
  and store op, and the same with render pass objects
* compound prices: each draw with the pipeline it runs (trivial, medium and heavy
  fragment shaders, blend and depth on and off, 3 to 1M vertices, half the target or
  one pixel) and each dispatch with its compute shader (1 to 16384 groups)
* pairs and fused forms: barrier + copy, copy + copy against one call with two
  regions, two barriers against one merged barrier, a reorder of copies and
  barriers, clear + draw (clear image, load op clear, `vkCmdClearAttachments`),
  bind + draw

The device's extensions and features (synchronization2, dynamic rendering, extended
dynamic state 1 to 3, descriptor buffer, push descriptor) go to `device.txt`. A case
that needs an extension the device lacks is left out.

## Build

With the rest of xspe:

```sh
cmake -S . -B build -DXSPE_BUILD_VKCOST=ON && cmake --build build --target vkcost
```

Or on its own (it needs only the Vulkan loader and headers, and `glslc`):

```sh
cmake -S tools/vkcost -B build-vkcost -DCMAKE_BUILD_TYPE=Release && cmake --build build-vkcost
```

On Windows, the clang, CMake, Ninja and Vulkan packages of MSYS2 ucrt64 (or the
LunarG SDK) build it the same way.

## Run

Close everything that uses the GPU (games, video). Then:

```sh
tools/vkcost/run.sh build-vkcost/vkcost results/$(date +%F)      # Linux, BSD
```

```powershell
tools\vkcost\run.ps1 -Bin build-vkcost\vkcost.exe -Out results\2026-12-05   # Windows
```

The scripts sample the clocks with `nvidia-smi` every 250 ms (`clocks.csv`) when it
exists. `vkcost --only SUBSTRING` runs only the cases whose command, variant or
pipeline contain it; `--quick` runs N up to 16 and 3 runs; `--validate` turns on
`VK_LAYER_KHRONOS_validation` (use it with `--quick`: the layer changes the CPU
times).

For a price, run it 5 times with different seeds, and join the runs:

```sh
for s in 1 2 3 4 5; do tools/vkcost/run.sh build-vkcost/vkcost results/seed$s --seed $s; done
python tools/vkcost/aggregate.py results/joined results/seed1 results/seed2 results/seed3 results/seed4 results/seed5
python tools/vkcost/fit.py results/joined        # fits.csv, fits.md
python tools/vkcost/summarize.py results/joined  # prices.csv, summary.md
```

`fit.py` fits `cost = A + B1*C1 + B2*C2 + ...` for each command: A is the base
cost, each Bi the price of one instance of a category Ci (bytes, pixels, colour
attachments, barriers in one call, sets, vertices, covered pixels, groups, command
buffers in a submit). The points are the medians at the largest N, weighted by
1/y^2. Each coefficient has its standard error, and each group the worst relative
residual.

## Into a cost model

A result folder that a GPU model uses goes under `tools/vkcost/results/`
(`rtx4090-2026-12-05` for `rtx4090`), with `report.md` beside the data. The
`vk` field of the model's entry in `gpu_models[]` (`tools/costgen/costgen.c`)
names it. costgen reads its `fits.csv` and writes one `defvkcost` form for
each command and group into `src/isa/spirv/cost/<model>.lisp`, with the GPU
fit and the CPU fit (`cpu_record`, or `cpu` for a call that records nothing).
`cost-command-price` in `src/core/cost.lisp` prices a command from them
([docs/cost.md](../../docs/cost.md)). Regenerate with the target `cost_gen`;
the test `cost_regen` checks the committed model against `fits.csv`.

Nothing of a game goes into the results: the shaders and the data are the
program's own.
