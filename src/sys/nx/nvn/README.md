<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/nx/nvn: the NVN hooks' layer in hle

Package `SYS.NX.NVN`. Loaded in `hle` mode inside `src/os/horizon/nn`,
before its dispatch (`XSPE_NN_HOOK_AREAS` in `src/sys/nx/machine.cmake`).

Rather than bypassing the GPU description with a second renderer, this layer
translates a game's NVN calls directly into **Maxwell pushbuffer words**
(3D, Compute, I2M, 2D, DMA and puller methods, named through `dev.gpu.nvgpu`'s
class tables from `[OPENGPUDOC]`) and submits them through `dev.gpu.nvgpu`'s
puller and channels (`maxwell-submit-begin`, `maxwell-submit-entry`,
`maxwell-run`). `src/isa/sm53`'s engines derive the abstract graphics state
and perform all draws, clears, copies, blits and sync.

| File | What |
|---|---|
| `package.lisp` | `SYS.NX.NVN` |
| `defs.lisp` | NVN enums, guest object layouts (fitting ScarletNX's measured SDK footprints), NVN-to-Maxwell format tables, shared state and scratch allocator |
| `bank.lisp` | The driver's constant banks 0 and 2 of each shader stage (storage buffer descriptors, the point size, the bound handles): their GPU addresses, their first contents, and the binds that a queue writes as it starts |
| `emit.lisp` | Maxwell pushbuffer word emission into command memory and compact 16-byte control stream records (segment, call, end) |
| `device.lisp` | `NVNdevice` and `NVNdeviceBuilder`: window origin, depth mode, `GetInteger`, texture/sampler/image handles, timestamps |
| `mem.lisp` | `NVNmemoryPool` (mapped in Maxwell's GMMU), `NVNbuffer`, `NVNtexture`, `NVNtexturePool` and `NVNsamplerPool` |
| `queue.lisp` | `NVNqueue` and `NVNqueueBuilder`: opens a Maxwell channel, binds subchannels 0..4 (`+class-3d+`..`+class-dma+`), submits flattened control streams as GPFIFO entries |
| `cmdbuf.lisp` | `NVNcommandBuffer`: command/control memory, recording lifecycle, `CallCommands`, `Barrier` (3D WFI/cache invalidations), texture/sampler pool binds |
| `state.lisp` | State objects (`Blend`, `Color`, `ChannelMask`, `DepthStencil`, `Polygon`, `Multisample`, `VertexAttrib`, `VertexStream`) and command buffer binds, dynamic state, uniform/vertex buffers, and `SetRenderTargets` |
| `prog.lisp` | `NVNprogram` (Switch ver 1 and Ounce ver `0xC9`) and `BindProgram`: 3D pipeline shader slots (including `VertexA` prefix) and compute program state |
| `draw.lisp` | `DrawArrays`, `DrawElements` (base vertex and instanced), `ClearColor`, `ClearDepthStencil` and `DispatchCompute` (QMD 1.7 / 3.0) |
| `copy.lisp` | `CopyBufferToBuffer`, `CopyBufferToTexture`, `CopyTextureToBuffer` (DMA engine), `CopyTextureToTexture` (2D engine) and `UpdateUniformBuffer` (3D `LOAD_CONSTANT_BUFFER`) |
| `sync.lisp` | `NVNsync` (`QueueFenceSync`/`WaitSync`, `CommandBufferFenceSync`/`WaitSync`, `SyncWait` over puller syncpoints) and `NVNevent` (`SignalEvent`/`WaitEvent` over puller semaphores) |
| `stateget.lisp` | The state objects' getters, which read back the fields that `state.lisp` packs |
| `debug.lisp` | The calls for NVIDIA's debug tools (labels, markers, groups, checkpoints, the debugger): no effect, with ScarletNX's results |
| `cmdbind.lisp` | The command buffer's binds of textures, images, samplers and storage buffers (`LOAD_CONSTANT_BUFFER` into the driver's banks), its lists of uniform and vertex buffers, and the transform feedback buffers |
| `cmdstate.lisp` | The command buffer's lists of viewports, scissors, depth ranges and swizzles, its other dynamic state (depth bounds and clamp, sample mask, provoking vertex, patches, tessellation levels, render enable, conservative raster, subpixel precision), the hints with nothing to write, and its own fields (copy strides, memory callback) |
| `cmdwork.lisp` | The command buffer's other work: the integer clears and ClearBuffer, the counter reports and ReportValue, DrawTexture, transform feedback, CopyCommands and the downsamples; the indirect draws, the mesh draws, the push constants, DLSS and the acceleration structures say once that they are not run |
| `devext.lisp` | The device's texel fetch and uniform buffer handles, the counters' timestamps in ns, the fast clear and shader cache hints, the made-up sizes of an acceleration structure, the device command and message buffers' fields, and the getters of the event and its builder |
| `stateext.lisp` | The state objects' other fields: the advanced blend modes (kept, drawn as plain blending and said once) and the multisample extras (raster samples, coverage modulation, coverage to color, the alpha to coverage dither, the sample locations and their grid, and the coverage truncation, kept and said once), which the multisample bind writes as Maxwell methods |
| `dlss.lisp` | The Switch 2's DLSS: the network builder, the network and the parameters keep their fields at the driver's offsets, and the render sizes follow the driver's rule; no network runs, which Initialize says once |
| `window.lisp` | `NVNwindow` and `NVNwindowBuilder` (including Ounce API 231 color space & HDR metadata), `WindowAcquireTexture` and `QueueAcquireTexture` (the texture free when the queue reached the present after its own), `QueuePresentTexture` (the window's sync fenced on the queue, then vi's `vi-show-gpu`: the presenter's image of the target at the texture's GPU address) |
| `texture.lisp` | The rest of `NVNtextureBuilder`, `NVNtexture`, `NVNtextureView` and `NVNtexturePool`: their getters and setters, the texture headers (TIC) that `RegisterTexture` and `RegisterImage` write into the pool, and `ReadTexels`/`WriteTexels` in guest memory |
| `sampler.lisp` | `NVNsamplerBuilder`, `NVNsampler` and the rest of `NVNsamplerPool`: the sampler state, its getters, and the sampler entries (TSC) that `RegisterSampler` and `RegisterSamplerBuilder` write, with the driver's samplers 0 and 1 |
| `pool.lisp` | The rest of `NVNmemoryPoolBuilder`, `NVNmemoryPool`, `NVNbufferBuilder` and `NVNbuffer`: their getters, the native handle, the mapped ranges, and `MapVirtual` in Maxwell's GMMU |
| `progqueue.lisp` | `NVNprogramBuilder`, the rest of `NVNprogram` (`SetShadersExt`, the sample shading, the subroutine linkage, the ray tracing answers), and the rest of `NVNqueueBuilder` and `NVNqueue`: the getters, the priority, the primary queue and the memory counts |
| `hooks.lisp` | `nvnBootstrapLoader`, `nvnDeviceGetProcAddress` (FNV-1a 64 lookup at transpile time) and `nvn-trap` (A64 SVC stub dispatch) |
