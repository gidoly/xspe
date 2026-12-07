<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/nx/nvn: the NVN hooks' layer in hle

Package `SYS.NX.NVN`. Loaded in `hle` mode (`XSPE_MACHINE_HLE_AREAS` in
`src/sys/nx/machine.cmake`), beside `src/sys/horizon/nn`.

Rather than bypassing the GPU description with a second renderer, this layer
translates a game's NVN calls directly into **Maxwell pushbuffer words**
(3D, Compute, I2M, 2D, DMA and puller methods, named through `isa.maxwell`'s
class tables from `[OPENGPUDOC]`) and submits them through `isa.maxwell`'s
puller and channels (`maxwell-submit-begin`, `maxwell-submit-entry`,
`maxwell-run`). `src/isa/maxwell`'s engines derive the abstract graphics state
and perform all draws, clears, copies, blits and sync.

| File | What |
|---|---|
| `package.lisp` | `SYS.NX.NVN` |
| `defs.lisp` | NVN enums, guest object layouts (fitting ScarletNX's measured SDK footprints), NVN-to-Maxwell format tables, shared state and scratch allocator |
| `emit.lisp` | Maxwell pushbuffer word emission into command memory and compact 16-byte control stream records (segment, call, end) |
| `device.lisp` | `NVNdevice` and `NVNdeviceBuilder`: window origin, depth mode, `GetInteger`, texture/sampler/image handles, timestamps |
| `mem.lisp` | `NVNmemoryPool` (mapped in Maxwell's GMMU), `NVNbuffer`, `NVNtexture`, `NVNtexturePool` and `NVNsamplerPool` |
| `queue.lisp` | `NVNqueue` and `NVNqueueBuilder`: opens a Maxwell channel, binds subchannels 0..4 (`+class-3d+`..`+class-dma+`), submits flattened control streams as GPFIFO entries |
| `cmdbuf.lisp` | `NVNcommandBuffer`: command/control memory, recording lifecycle, `CallCommands`, `Barrier` (3D WFI/cache invalidations), texture/sampler pool binds |
| `state.lisp` | State objects (`Blend`, `Color`, `ChannelMask`, `DepthStencil`, `Polygon`, `Multisample`, `VertexAttrib`, `VertexStream`) and command buffer binds, dynamic state, uniform/vertex buffers, and `SetRenderTargets` |
| `prog.lisp` | `NVNprogram` and `BindProgram`: 3D pipeline shader slots (including `VertexA` prefix) and compute program state |
| `draw.lisp` | `DrawArrays`, `DrawElements` (base vertex and instanced), `ClearColor`, `ClearDepthStencil` and `DispatchCompute` (QMD 1.7 / 3.0) |
| `copy.lisp` | `CopyBufferToBuffer`, `CopyBufferToTexture`, `CopyTextureToBuffer` (DMA engine), `CopyTextureToTexture` (2D engine) and `UpdateUniformBuffer` (3D `LOAD_CONSTANT_BUFFER`) |
| `sync.lisp` | `NVNsync` (`QueueFenceSync`/`WaitSync`, `CommandBufferFenceSync`/`WaitSync`, `SyncWait` over puller syncpoints) and `NVNevent` (`SignalEvent`/`WaitEvent` over puller semaphores) |
| `hooks.lisp` | `nvnBootstrapLoader`, `nvnDeviceGetProcAddress` (FNV-1a 64 lookup at transpile time) and `nvn-trap` (A64 SVC stub dispatch) |
