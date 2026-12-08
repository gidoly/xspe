# src/present: the abstract graphics state on the GPU host, shown

(On a 3dfx Voodoo, `-DXSPE_GPU=voodoo`, the same interface is vdpkg.lisp,
vdhosts.lisp, vdframe.lisp and vdraster.lisp: src/isa/voodoo/README.md,
"The GPU host". On the Vita's SGX, `-DXSPE_GPU=sgx`, it is sgpkg.lisp,
vdhosts.lisp, sgframe.lisp and sgraster.lisp: src/isa/gxm/README.md, "The
GPU host". On Direct3D 12, `-DXSPE_GPU=dx12`, it is dx12pkg.lisp,
dx12hosts.lisp, dx12shader.lisp and dx12frame.lisp. On Metal 4,
`-DXSPE_GPU=mtl`, it is
mtlpkg.lisp, mtlhosts.lisp, mtlshade.lisp, state.lisp, mtlstate.lisp, common.lisp
and mtlframe.lisp.)

The presenter draws what the abstract graphics state says
(`src/core/gfx.lisp`, [docs/gfx.md](../../docs/gfx.md)), whatever GPU
wrote it, with Vulkan commands recorded by the emitter of `src/isa/vk`,
and shows each frame in an SDL3 window or offscreen. Every machine uses
it: the device layer's host interfaces are declared once, here
(`hosts.lisp`), and nothing in it names a GPU. What only one GPU needs is
that GPU's pair with Vulkan: the RSX's draws from guest memory, its
programs, textures and surfaces are `src/isel/rsxvk*.lisp` (package
`RSXVK`), loaded when the build's guests include the RSX.

Package `PRESENT` (uses `CL`, `CORE`, `ISA.VK`; the SPIR-V builder of
`ISA.SPIRV` by qualified names). It loads after the Vulkan and SPIR-V
areas, before `src/isel` (whose pairs use it).

| File | Role |
|---|---|
| `package.lisp` | the Vulkan package and its exports |
| `hosts.lisp` | the Vulkan device layer as `defhost`s (`host-vkp-*`): open, images, upload buffer, frames, pixels, dump |
| `shader.lisp` | the placeholder SPIR-V vertex and fragment shaders, built at run time (kept as a fallback and for tests) |
| `state.lisp` | the `define-present-state` macro defining the 54 shared `present` slots across GPU hosts |
| `vkstate.lisp` | the Vulkan `present` state struct and scratch objects |
| `common.lisp` | backend-neutral presenter core shared across GPU hosts (`present-mix`, `define-present-key-fn`, `present-copy-gfx`, `present-surface-name`, upload chunk tracking, target/pipeline cache lookup and eviction, `present-fit-rect`, `present-align`, `present-skip`, `present-note-no-format`) |
| `frame.lisp` | the Vulkan presenter: frames, renderings to the state's targets, clears, pipelines (`present-pass`, `present-clear`, `present-pipeline`, `present-frame-end`); `present-gpu-open`/`-close`, which a GPU's pair defines again |
| `mtlpkg.lisp`, `mtlhosts.lisp`, `mtlshade.lisp`, `mtlstate.lisp`, `mtlframe.lisp` | the Metal 4 presenter (`XSPE_GPU=mtl`) over `ISA.MTL`, binary AIR 2.9 (`ISA.AIR`), and `tools/ctil/resolute/metal`, sharing `state.lisp`, `common.lisp`, and `texcache.lisp` |
| `picture.lisp` | pictures a machine makes itself (a display area read on the CPU), uploaded and shown (`present-picture`, `present-show`) |
| `sx.lisp` | integer shader expressions: Lisp forms written as SPIR-V instructions when a shader is built (`sx`, `define-sx`, `define-sx-params`), and the bodies of a machine's lane functions (`deflane`) |
| `texcache.lisp` | the generic texture cache, for every GPU and both hosts: entries by key (address, format, size, levels, layout, tile mode, pitch), a fixed bound of 256 taken over in turn, and page buckets whose write serials make an entry invalid, skipping bumps on unread buckets (`texcache-find`, `-uploaded`, `-wrote`, `-range-now`) |
| `input.lisp` | the generic vertex input and constant buffers: a draw's buffers, named by guest address in the abstract state, staged into the upload space (`present-stage-inputs`) through `present-guest-put`, which a machine defines over its memory; at most 64 KiB a buffer |
| `detile.lisp` | a texture layout's detile compute shader, written through SX from the machine's own offset lane function, as the Vita's layouts are (`docs/texfmt.md`, "Layouts"; `define-detile`; the Switch's from `mx-bl-offset`), a word path and a byte path; blocks of at most 16 MiB (`detile-reserve`) |
| `raster.lisp` | immediate primitives of the state drawn exactly by compute shaders over a rasterizer's own memory (`present-raster-draw`, `-upload`, `-show`, `-read`) |

| The RSX's pair (`src/isel`) | Role |
|---|---|
| `rsxvk.lisp` | the package `RSXVK`; draws (`present-draw`: arrays, indices, quads, the pipeline state, dynamic state) and flips (`present-flip`) |
| `rsxvkpg.lisp` | the RSX's vertex and fragment programs as shader modules: translated (`src/isel/rsxspvt.lisp`), cached by code and key, their constants uploaded and bound per draw ([docs/shade.md](../../docs/shade.md)) |
| `rsxvktx.lisp` | the texture cache: images, views, samplers, pushed bindings, render to texture ([docs/texfmt.md](../../docs/texfmt.md)) |
| `rsxvkvx.lisp` | every RSX vertex array as vertex input, converted by its format's plan |
| `rsxvksf.lisp` | write-back of display buffers, CPU-drawn display buffers |

| The GS's pair (`src/isel`) | Role |
|---|---|
| `gsvk.lisp` | the package `GSVK`: the GS's 4 MiB local memory as the raster memory 32 bits wide, the gs-swizzle layouts as `sx` forms, host to local transfers unpacked by a shader from their words (bulk data), pages uploaded from the machine's copy, the display circuits' picture made into the output image, read backs; the primitives the abstract state holds (`gs-corners`) drawn by a shader each for sprites, triangles, lines and points, the reference's pixel pipeline in `sx` with the GPU's floats for its float steps (`gsvk-open`, `gsvk-xfer-*`, `gsvk-upload-pages`, `gsvk-draw`, `gsvk-picture`, `gsvk-read`) |

The PS3 machine defines `rsx-event` again over `present-clear`,
`present-draw` and `present-flip` (`src/sys/ps3/present.lisp`); the PS1
and the PS2 show the pictures their display circuits make
(`src/sys/ps1/show.lisp`, `src/sys/ps2/show.lisp`).

### Textures for the shader translation

Set 0 of the pipeline layout holds the textures: 20 combined image
samplers, put there by the cheapest plan of the gfx DESCRIPTOR op the
device takes (src/isa/vk/sampler.lisp `vk-emit-descriptors`, VK-OP-CASE):
pushed per draw (vkCmdPushDescriptorSet, `VK_KHR_push_descriptor`) or,
where that is off (no extension, the driver table, `KIT_VK_OFF`), written
to a set of a per-frame pool (4096 sets, emptied when the frame begins)
and bound per draw (vkAllocateDescriptorSets, vkUpdateDescriptorSets,
vkCmdBindDescriptorSets); binding u
is RSX texture unit u (0..15 fragment, 16..19 vertex). An unset unit is a
1 x 1 (0, 0, 0, 0) dummy of its kind (a plain 2D one for kind none). A
texture, depth or not, is sampled in SHADER_READ_ONLY_OPTIMAL; a depth
render target read as a texture in DEPTH_STENCIL_READ_ONLY_OPTIMAL.

| Form | What |
|---|---|
| `(present-texture-kind rsx u)` | the canonical `texture-kind`: none 0, d2 1, d3 2, cube 3, d2-shadow 4, cube-shadow 5 (1D is d2; shadow: Depth=1 images, `OpImageSampleDref*`) |
| `(present-texture-control rsx u)` | bits 0..3 BX2 (x*2-1) of R G B A, 4..7 signed, 8..11 sRGB to linear (what no view format does), 12 unnormalised coordinates (divide by the size), 13 alpha kill |
| `(present-prepare-textures p rsx mask)` | before the rendering: uploads, layouts of the units in MASK, those the programs sample (present-draw calls it) |
| `(present-bind-textures p rsx mask)` | after the pipeline: set 0's units in MASK (present-draw passes #xFFFFF until the programs give their mask) |
| `(present-texture-view u)`, `(present-texture-sampler u)` | this draw's handles |

## Using it

```lisp
(present-open 1280 720 0)     ; 0 window if there is a display, else offscreen; 1 window; 2 offscreen
...                           ; run the GPU: its events are presented
(present-poll)                ; 1 once the window was asked to close
(host-vkp-pixel x y)          ; offscreen: the shown frame's pixel, R G B A from the top byte
(host-vkp-dump "frame.ppm")   ; offscreen: the shown frame as a PPM
(present-close)
```

`KIT_PRESENT_DUMP=<dir>` makes the device layer write every offscreen
frame as `<dir>/frame-NNNNN.ppm`; `KIT_VK_DEVICE=<n>` picks a physical
device (default: the first discrete GPU).

## What an event becomes

| Event | Vulkan |
|---|---|
| first event of a frame | `host-vkp-frame-begin`: a command buffer (the last frame waited for) |
| clear, draw for other surfaces | end the rendering, a barrier, `vkCmdBeginRendering` to the surfaces' images (the planner's `:pass :restart`) |
| clear | `vkCmdClearAttachments`, clamped to the rendering |
| clear of some colour channels | a draw of the clear rectangle with that colour write mask (`present-clear-masked`) |
| draw | pipeline (cached), dynamic state, vertex/index data, `vkCmdDraw[Indexed]` |
| flip | end the rendering; `host-vkp-frame-end` shows the display buffer's image |

* **Images.** A surface (colour or depth) is an image per guest address,
  width, height and VkFormat, made on first use (`host-vkp-image`, 32 in a
  cache). Colour images stay in `COLOR_ATTACHMENT_OPTIMAL`, depth images
  in `DEPTH_(STENCIL_)ATTACHMENT_OPTIMAL`. The guest memory behind a
  surface is not read or written yet: a frame the CPU draws shows black.
* **Pipelines.** The RSX state is copied to a scratch state and adjusted:
  the placeholder shaders, one viewport and scissor, Vulkan's topology,
  one sample, arrays 0 and 3 only (each its own binding), the formats of
  the rendering. The key is an FNV-1a hash of every baked field that none
  of the presenter's dynamic states covers (derived at expansion time
  from `gfx-baked-fields` and `vk-field-dynamic-mask`, as `vk-pipeline-apply`
  derives what a pipeline overrides); 64 pipelines in a cache.
* **Dynamic state.** Viewport, scissor, cull mode, front face, depth
  test/write/compare, stencil reference, blend constants: set before every
  draw (TODO: only what changed, with `vk-state-change-plan`). The viewport
  is the whole pass: the RSX puts a position at position / w * scale +
  offset and clips to its viewport clip, where Vulkan clips to [-w, w], so
  the translated vertex program applies the RSX's scale and offset itself
  (`rsxspv-vp-window`, its A and B in c[513] and c[514]) and the scissor,
  the RSX's within its viewport clip, does the clipping.
* **Data.** Vertex arrays 0 and 3 are copied from guest memory into a 16
  MiB host-visible buffer (reset each frame), each component swapped to
  little-endian by its size (`rsx-vertex-component-bytes`); without array 3
  a white constant (stride 0) is bound. Indices become u32, the restart
  index all ones (the planner's `:data` route), quads two triangles each.
  Topologies: quad strips draw as triangle strips, polygons as fans, line
  loops as line strips (without the closing line).

### The programs

Every draw uses the RSX's own programs, translated to SPIR-V
(`src/isel/rsxvkpg.lisp`, [docs/shade.md](../../docs/shade.md)): `present-draw`
calls `present-programs` first (modules from the cache or translated, the
constant banks into the upload buffer and bound as set 1), then prepares
and binds only the textures they sample (`present-program-texture-mask`).
A draw whose programs cannot be translated is skipped.

### The placeholder shaders

Before the RSX programs were translated, every draw used one pair built with
`spv-op` (SPIR-V 1.0, validated by `spirv-val`); it is still made at open:

* vertex: location 0 (array 0) to `Position` unchanged (the arrays are
  taken to hold clip coordinates), location 3 (array 3, the diffuse
  colour) to output location 0;
* fragment: input location 0 to colour attachment 0.

It drew a game's geometry as untextured, untransformed, vertex-coloured
triangles.

### Texture-environment stages (`envshade.lisp`)

A GPU whose fragments are coloured by fixed-function combiner stages (the
3DS's six TEV stages) says them in the abstract state: `env-stage`,
`env-buffer`, `fog` of source `depth-lut` with `fog-lut` and `fog-depth`,
`alpha-test`, textures 0-2. `present-env-module` writes the vertex shader
(location 0 to `Position` with y and z negated, locations 1-3 through) or
the fragment shader of a state from those fields: each stage's sources,
operands and operation as SPIR-V instructions, then the fog and the alpha
test. `present-env-key` is the hash of the fields the fragment shader is
written from, for a cache. What varies per draw (the stages' constants, the
buffer's first colour, the fog colour and table, the alpha reference) is
read from the draw's data block (set 1, binding 2). The file's header has
the binding contract. The pair `src/isel/picavk.lisp` uses it.

GX's stages (the GameCube's TEV: `tev-stage`, `tev-swap`, `tev-alpha`) have
a mode of their own, in integers (`envgx.lisp`): `present-gx-fragment-shader`
writes each stage as `src/isa/gx/raster.lisp` computes it, bit for bit (8-bit
operands, 11-bit registers, the scale's shifts and rounding, the compares,
the swap tables, the constants, the two-compare alpha test), so a draw on the
GPU gives the reference's pixels; `present-gx-key` hashes the mode with the
fields; `present-gx-vertex-shader` passes the CPU's clip position, two
colours and eight texture coordinates. The pair `src/isel/gxvk.lisp` uses it.

### Skipped

Counted in `pr-skipped`: a draw without a fragment program or whose
programs fail to translate, arrays with no VkFormat (CMP), a zero viewport
or scissor, surfaces with no format, more data than the upload buffer
holds.

A colour clear with a partial channel mask (the RSX's NV4097_CLEAR_SURFACE
with some of R G B A) has no Vulkan command: `vk-op-plan` gives
`clear-masked` to the presenter. `present-clear-masked` draws the clear
rectangle as two triangles of the clear colour, through the placeholder
vertex shader and a fragment shader that writes every attachment of the
rendering. The pipeline's colour write mask is the clear's on its
attachment and 0 on the others.

## The device layer (resolute vulkan: `present.c`; resolute sdl3)

`tools/ctil/resolute/vulkan/present.c` holds what is platform, not command:
the Vulkan 1.3 instance and device (dynamic rendering, separate
depth/stencil layouts, and the extensions the emitter's pipeline chains
name: depth clip enable, provoking vertex, colour write enable, line
rasterization), the command pool, one frame in flight with a fence, the
images, the upload buffer, an empty pipeline layout, and showing a frame:

* offscreen: the image is blitted to an RGBA8 image, copied to a
  host-visible buffer and waited for; `host-vkp-pixel` and
  `host-vkp-dump` read it;
* window (built with `-DCTIL_HAVE_SDL3` and `tools/ctil/resolute/sdl3`):
  SDL3 opens the window and gives the instance extensions and the surface;
  `host-vkp-poll` handles the window's events. The end of a frame blits
  the image to a picture of the swapchain's size and says so
  (`handover.h`); the display's thread (`show_thread`) waits for the
  swapchain's next image (FIFO present mode: a vertical blank away),
  copies the picture to it and presents. So the end of a frame never
  waits for the display: its caller holds the machine lock of `src/sched`,
  and the run loop that ends the guest's sleeps would stand still with it.
  Frames ended while one is shown are one frame to the display, the last.
  The queue has two users then, and each submit, present and wait of it
  takes a lock of its own for the call.

The description never calls SDL; the window is a mode of `host-vkp-open`.

The upload buffer is 256 MB of offsets. It is one allocation when the
device gives one that large; else it is split into chunks of a power of
two (at least 32 MB), each its own buffer: when the driver's maximum
allocation size is smaller, when the heap is less than 4 GB, or when an
allocation is refused (the NVIDIA GT 1030's driver 580 refuses 256 MB from
its 18 GB system heap; it gets two of 128 MB). `KIT_VK_UPLOAD_CHUNK=<MB>`
forces chunks for a test. A range the description uses lies in one chunk:
`pr-upload-size` is the end of the chunk being filled, so a range that
does not fit fails as before; `present-frame` moves to the next chunk when
a draw begins with less than a quarter of a chunk (at most 32 MB) left, and
`present-upload-room` when a range needs more. A buffer is bound by
`present-upload-buffer-of` and `present-upload-local`; `present.c` finds
the chunk of every offset it is given (set 1 and the rasterizers' set are
made once per chunk).

## A rasterizer's memory, drawn exactly (`raster.lisp`)

A GPU that keeps its frame buffer and textures in one memory of its own
(the PS1's VRAM) says each primitive in the abstract state: immediate
vertices, the rasterization `rules`, texture 0 and sampler 0, the combine
equation, the mask bit, dithering, scissor 0, colour target 0. The
presenter keeps that memory as a storage image (the device layer's raster
memory, `host-vkp-raster-*`): R16_UINT for the PS1's halfwords, or R32_UINT
for a memory of words (`present-raster-memory 1024 1024 32`: the GS's 4 MiB,
word i at (i mod 1024, i div 1024)), one a run; and draws each primitive with
a compute shader over the pixels it may cover; every pixel is computed as
the rules say, integer for integer, so the image equals the memory the
GPU's reference rasterizer draws. One dispatch per triangle, rectangle or
line, a barrier after each.

Why not Vulkan's own rasterization: its coverage (pixel centres, its edge
arithmetic), its attribute interpolation and its blending (no 5-bit
channels as stored, no `(A - B) * C >> 7` on them) cannot reproduce the
PS1's. The compute shaders do (the triangle's spans are the reference's
16.16 DDA rows, the colours and texel coordinates its 20.12 planes from
the first vertex, recomputed per pixel from the per-primitive set-up the
CPU makes: `present-raster-triangle` repeats `src/isa/psxgpu/raster.lisp`'s).

Exact except: a primitive that samples texels it draws itself (its
pixels run in parallel; the reference draws rows in order, and the
hardware has a texture cache that neither models). Drawn: the rules
`psx-spans` into an `a1b5g5r5` target at 0, pitch 2048, textures
`index4`, `index8`, `a1b5g5r5` in the same memory. The GS's (`gs-corners`,
local memory layouts) are counted as skipped (TODO).

The shaders are built once at `present-raster-open` with `sx`
(`sx.lisp`): integer forms whose operations become SPIR-V instructions.
Their parameters are blocks of the upload buffer (`define-sx-params`
names the words), bound at a dynamic offset. Bulk data (a transfer's words,
a CLUT) follows its block in the same chunk (`present-raster-block-data`),
which a shader reads as `(up k)`: binding 3 is the whole chunk, or its first
maxStorageBufferRange bytes when the device's range is less (lavapipe: 128
MiB of 256). Values are i32 or i64 (`(i64 x)`, `(u64 x)`, `(i32 x)`; an
operation on both is an i64), so a form computes what Lisp computes on the
same integers; the 64-bit type and capability are declared at their first
use, on a device with shaderInt64 (`host-vkp-shader-int64`), and a module
that asks for them elsewhere is not built (said once). In a 32-bit memory
`sx-mem-and` and `sx-mem-or` change a word atomically, so two pixels that
share a word (the GS's 16-bit formats) are each written whole.
`present-raster-module-pipeline` makes a compute pipeline of the module
just built; `present-raster-dispatch` runs it.

## Tests (`tests/present`)

| Test | What |
|---|---|
| `present_trace` | `frame.lisp` (a clear of colour and depth/stencil, a red triangle, a green quad, a flip) against the reference device and the reference Vulkan (the `defvk` model): every device call and Vulkan command with its structs (golden output) |
| `present_gpu` | the same lowered with the unix and vulkan resolutes, run offscreen on the real device: the counts and six pixels of the shown frame against `gpu.out`; the frame is left in `build/tests/present/present.ppm`. Skipped without a device |
| `present_cleartrace` | `clearmask.lisp` (a clear, then a clear of green and alpha on the left half) against the reference device and model: the first clear is `vkCmdClearAttachments`, the second a draw of 6 vertices whose attachment 0 writes only green and alpha |
| `present_cleargpu` | the same on the real device: the left half keeps the first clear's red and blue (`20338011` against `204080FF`). Skipped without a device |
| `present_gxgpu` | `gxgpu.lisp`: GX's draws through the pair (src/isel/gxvk.lisp) with `--raster-check 1`: a rectangle, the TEV's add, lerp and sixteen stages, an I8 and a CMPR texture, each compared with the reference rasterizer's EFB (`raster check copy C: EFB equal`) and read by the CPU; then the CPU's writes of a colour and of a depth under a rectangle drawn with the depth test, on the GPU alone and with the reference beside it, read back; against `present_gxgpu.out`. In a build with GX and Vulkan; skipped without a device |
| `present_gxcopy` | `gxcopy.lisp`: GX's copies drawn on the GPU and kept there (src/isel/gxvk.lisp) against the same copies made on the CPU's side from one EFB: every texture copy format and the intensity ones, a halving copy, a copy through a three-line filter and a display copy, each kept copy's bytes once written back (read through GX's reads); a kept copy sampled as a texture against the CPU's bytes decoded; a display copy's image against the VI's colours of the CPU's bytes; a copy twice to one place; a byte the CPU writes inside a kept copy; against `present_gxcopy.out`. In a build with GX and Vulkan; skipped without a device |
| `present_picagpu` | `picagpu.lisp`: a PICA200 triangle (src/isel/picavk.lisp) over a grey RGBA8 colour buffer in guest memory, written back in 8x8 tiles; five pixels read from memory against `present_picagpu.out`. In a build with the PICA and Vulkan; skipped without a device |
| `present_sdl3` | the device layer with the window and the sdl3 resolute compile |
| `present_raster` | 3000 random PS1 GP0 commands (every polygon, line and rectangle flag, the drawing environment, fills, copies, transfers) through the PS1 GPU, each primitive also drawn by `raster.lisp` on the real device; at 7 checkpoints all of VRAM read back and compared with the reference rasterizer's, then a quarter of it read right after (`raster.out`). Skipped without a device |
| `present_sxgpu` | `sxgpu.lisp`: a shader of 64 x 64 invocations mixing 64-bit products, quotients, remainders, shifts, a zero-extension and a 64-bit constant of a word of bulk data and a word of a 32-bit raster memory, then the two 16-bit halves of words written by pairs of invocations with `sx-mem-and`/`sx-mem-or`; the memory read back against the same arithmetic in Lisp (`sxgpu.out`). Skipped without a device or without shaderInt64 |

The frame of `present_gpu`, 64 x 32: the top left half red (the
triangle), the bottom right 16 x 8 green (the quad), the rest the clear
colour `#204080`. Run with `VK_INSTANCE_LAYERS=VK_LAYER_KHRONOS_validation`
it reports nothing.

To run a frame in a window by hand, compile like `gpu.cmake` with
`-DCTIL_HAVE_SDL3 -I<SDL3 include> sdl3/sdl3.c -lSDL3` added and open
with mode 1 (or 0 with `DISPLAY` set).
