# The 3dfx Voodoo (src/isa/voodoo)

The Voodoo Graphics (SST-1) and the Voodoo2, described as an ISA, as
src/isa/vk describes Vulkan: the instructions are the register writes of
[SST1] and [V2SPEC] section 5, and their meaning is stated on the abstract
graphics state (src/core/gfx/gfx.lisp, docs/gfx.md) and on a reference Voodoo
that rasterizes into memory.

| File | Role |
|---|---|
| `model/sst1.lisp`, `model/voodoo2.lisp` | the boards (`XSPE_VOODOO_MODEL`, default voodoo2): TMUs, clock, memory, features (`:setup`, `:clamp`, `:tmu-rgb-factor`, `:fog-dither`) |
| `regs.lisp` | `defisa voodoo`; `vd-register-table`, `vd-bit-table`; `vd-reg-address` (a constant of the build's model) |
| `gen/sst1.lisp`, `gen/voodoo2.lisp` | generated from the specifications by tools/isagen/voodoo.lisp (`-DXSPE_REGEN=ON`, target `vd-regen`) |
| `fields.lisp` | the fields' names, each a row of the generated bit tables (checked by voodoo_regs) |
| `state.lisp` | the machine: registers, iterated parameters, frame and texture memory, counters, `vd-refuse` |
| `format.lisp` | textureMode's formats as core formats, codes #x14000 + n |
| `combine.lisp` | the combine units: one declared expression, `*vd-combine-expr*` |
| `raster.lisp` | the reference Voodoo: coverage, parameters, TMUs, the pixel pipeline, fastfill, LFB and texture writes |
| `sem.lisp` | `defvd`: each register write's meaning; `vd-write`, the decoder |
| `cost.lisp` | the cost model (`:role :gpu`, graphics clocks) |
| `plan.lisp` | `vd-op-plan`: the presenter's operations onto instructions, or refused with a reason |
| `host.lisp` | the card through PCI: the steps described (`vd-card-open`), a resolute's primitives as `defhost` (tools/ctil/resolute/voodoo: FreeBSD) |
| `display.lisp` | the card as a display: the video set-up (reset, 640x480 timing, the DAC's PLL, tiles, buffers, gamma, VGA pass-through), a picture through the LFB, the swap; to the reference when there is no card |

src/isel/vd.lisp matches a guest's colour combination onto the colour
combine unit by search and proof (`vd-combine-match`).

## The hybrid with the CPU host

The Voodoo plans with the build's CPU host as an assist (docs/gfx.md, "A
GPU with a CPU assist"): the SST-1's triangle setup, CLUT expansion and
texture conversion, blends no sequence of passes makes, LFB transfers.
Each side is priced by its own cost model (this directory's cost.lisp for
the card and the bus; the host's `:role :cpu` model for the CPU). Done:
the state planner (splan.lisp), the blend match over one pass and over
sequences, the CPU's triangle setup and LFB transfers, and the cost
comparison in the presenter (src/present/vdraster.lisp, below). Not done:
CLUT expansion and texture conversion (a textured primitive is the CPU
side's, or refused in FULL), the CPU blend (a blend with no sequence: the
same).

## The GPU host (`-DXSPE_GPU=voodoo`)

With `XSPE_GPU=voodoo` the Voodoo is the build's GPU host in place of
Vulkan: `XSPE_GPU_ISAS` is `voodoo` alone, and the presenter is
src/present/vd*.lisp, the same interface as the Vulkan one
(`present-open`, `present-picture*`, `present-show`, `present-raster-*`,
`present-shot`). The machines described for it say so in their
machine.cmake (`XSPE_MACHINE_GPUS`): ps1, n64 and nds; another machine is
refused at configure time by name.

| Part | What it does |
|---|---|
| `vdframe.lisp` | the display (display.lisp), its front buffer the picture: a machine's picture written through the LFB at scale 2 when it fits, black by the planned `clear` (fastfill); with no card the reference's front buffer is read back to the screen resolute (tools/ctil/resolute/screen: an SDL 3 window, or offscreen with `--headless`; `--shot` and `<PREFIX>_PRESENT_DUMP` as on Vulkan) |
| `vdraster.lisp` | a rasterizer's memory (the PS1's VRAM) in the back buffer, rows of 1024 (`vd-display-layout`); each primitive of the abstract state planned: the state by VD-STATE-PLAN when the presenter is built (DEFINE-VP-STATE bakes each register as an affine form of the gfx fields, checked against the planner), the colour path by VD-COMBINE-MATCH, the blend searched over one pass and sequences of up to 3, the CPU's setup; then the cost comparison |
| `vdhosts.lisp` | the screen resolute's defhosts |

Two modes, the `vd-hybrid` switch (cmake/switch.cmake, `XSPE_VOODOO_HYBRID`):

* **HYBRID** (the default). What the card cannot draw, and what it draws
  at a higher price, is the CPU side's: the machine's reference rasterizer
  has drawn it already (its memory is the one the CPU reads), so the CPU
  side is an LFB upload of the primitive's rectangle. The card's price is
  the CPU's setup on the CPU host's model (converted to graphics clocks),
  19 PCI words a triangle and a clock a pixel, times the passes; the CPU
  side's is a PCI word for two pixels. The N64's pair (rdpvd) keeps its
  own CPU side, the RDP's software rasterizer.
* **FULL** (`-DXSPE_VOODOO_HYBRID=OFF`). Only the card draws. Everything
  else is refused by name, counted and said once (`present: Voodoo full:
  refused: ...`, `rdpvd: Voodoo full: refused, not drawn: ...`), and not
  drawn.

The reasons are a table in vdraster.lisp (`*vp-reasons*`): mapped
(drawn, nothing in the scissor), the CPU side (cheaper), refused
(textured, the mask bit, a blend no pass sequence makes, other rules, other
targets, too large, other topologies), approximated (RGB 565, the card's
dither, edges, Gouraud steps, lines as parallelograms). The summary at
exit gives their counts.

The guests' adapters: the guest-agnostic Voodoo2 fixed-function presenter
(`src/present/vdgfx.lisp`) handles LFB sync, combiner/blender matching,
TMU texture format selection/caching, and register emission with zero
guest-ISA dependencies; the N64 RDP adapter (`src/sys/n64/rdppair.lisp`)
and pure RDP geometry/eval helpers (`src/isa/rdp/geom.lisp`) wire the
RDP's `with-pair` hooks onto it, sharing the display and shadow state
(`*vd-shadow*`, `vd-restore`) with the presenter. psxgpuvd has been retired: the PS1 GPU's draws go through
the presenter (`src/present/vdraster.lisp`, tested by `voodoo_present`),
using the blend helpers (`vd-blend-1`, `vd-config-register`) here.

## The Voodoo2 fixed-function presenter (src/present/vdgfx.lisp, src/sys/n64/rdppair.lisp)

The RDP's three drawing commands (triangles, texture rectangles, fill
rectangles) go to the Voodoo2 through `vd-out`. The RDP still decodes
every command (`triangle-setup`, `tex-rect-setup`, `rect-edges`). In a
build with the `voodoo` switch, an RDP whose `pair` slot is on sends its
drawing here (`with-pair` in src/isa/rdp/cmd.lisp and exec.lisp). The
presenter and adapter are in the static subset: they lower to C (`lower_vd_rdp` prints what
the evaluator prints, `vd_rdp_low`). Plans are searched when a
primitive needs one and kept in small caches (64 combiner plans, 32
blender plans, 64 textures). The combiner's exact match is a look-up in a
sorted table of the hashes of the units' outputs on 42 samples (31104
colour and 5184 alpha configurations). The table is made once per build
(cmake/vdgfxkeys.lisp, about 100 s in the evaluator) and loaded before
vdgfx.lisp. Each primitive is counted as
mapped, approximated or refused, with a name and a reason
(`*rv-reasons*`).

Exact on the tests (`vd_rdp`): fill rectangles of one 16-bit colour, and
fills of the Z image as fastfill. 1-cycle rectangles of a constant.
Texture rectangles of every format (RGBA16, RGBA32, IA16/8/4, I8/4,
CI4/8), wrapped, mirrored and clamped. Copy mode with DsDx 4.

Approximations, each named and measured:

* `+cvg-bit+`: the card has no coverage. A pixel written back gets
  coverage bit 1 and hidden bits 3. A pixel whose colour does not change
  keeps its RDRAM coverage.
* Edges: vertices are in 12.4 and the RDP's edges in s15.16. A sample
  within 1/32 pixel of an edge can fall on the other side (1 of 2048
  pixels on the sloped triangle).
* The combiner: within 1 step of 255 on the test lists and on the three
  games. The RDP rounds; the Voodoo multiplies by (f + 1) and truncates.
* The blender: within 1 five-bit step (6 for some Smash blends).
* Dither: the card's 4x4 ordered dither, not the RDP's magic square
  (within 2 steps).
* Z: 16 of the RDP's 18 depth bits (within 3 units of 18-bit depth).
  Decal is less-or-equal with a bias of -64. The depth range (dz) is not
  kept.
* `+texel1+`: in two cycles, texel 1 is taken as texel 0.
* `+bilinear+`: the RDP's three-point filter is drawn as the card's
  bilinear filter. The reference samples nearest, so the tests cannot
  measure this.
* `+texel-precision+`: texels that no 16-bit format holds go in the format
  with the least error (RGBA32: within 1 step).
* Antialiasing is drawn without AA. Coverage times alpha becomes an alpha
  test at 32.

Refused (the RDP draws them itself; the Voodoo's copy is written back
first):

* Colour images that are not 16-bit RGBA.
* Fill mode into 8-bit or 32-bit images, or with two different pixels.
* Fill-mode triangles.
* Chroma key, and alpha compare against noise.
* YUV textures.
* Textures wider than 256 texels that no window of the primitive's reach
  fits.
* Pixels past 640 x 480.

Game frames: the RDP lists are recorded by the binary
(`--rdp-record FILE`, src/sys/n64/dp.lisp) and replayed by
tests/sys/n64/rdpreplay.lisp, once through the pair and once through the
rasteriser.

## MS-DOS

The Voodoo is the GPU of the planned MS-DOS port (an i386 host). Ready:
the description has no platform in it; host.lisp describes the steps of
[OPTN64] core/dos/voodoo.s (find 121A on PCI, read BAR0, initEnable = 3,
map 16 MiB uncached) over seven primitives. A DOS resolute must provide:
`host-pci-find` (configuration mechanism #1 on ports #xCF8/#xCFC, bus 0
first as optn64 does, or the PCI BIOS INT 1Ah B102h), `host-pci-read32`
and `-write32` (the same ports), `host-phys-map` (DPMI 0800h, or the
loader's O64_MAPPHYS: uncached pages), `host-phys-unmap`, and the window's
`host-vd-write32` and `-read32`. The card's video set-up (reset, timing, PLL
through dacData, VGA pass-through: optn64's order) is display.lisp's
`vd-display-open`, written through `vd-out`, which goes to the card or,
with no card, to the reference (`*vd-ref*`): the same steps run, and are
tested, on any host. Not described: the DAC is a part of the board, and
its PLL words are those of the ICS5342-type DAC that 86Box models; another
board's DAC needs other words. The CPU side of the hybrid plans (docs/gfx.md)
takes its costs from the host's cost model, so an i386 without SSE needs
no special case.

## Open gaps

* The cost of a register write (cost.lisp `:state`, 1 clock) is not
  measured and has no source (refs.md [VDGAPS]).
* The CPU cost models give cycles and no clock: the presenter assumes a
  1000 MHz CPU to convert them to graphics clocks (refs.md [VDGAPS]).
* The presenter's rows of 1024 pixels (`vd-display-layout 1024 256`) and
  its triangleCMD of value 0 whatever the winding are checked on the
  reference only, not on a card (refs.md [VDGAPS]).
* The NDS's 3D engine has no description for the presenter (rules
  nds-spans): the processor draws its picture, in both modes.
* The SST-1 cannot hold the PS1's VRAM (rows of 960 at most):
  `present-raster-open` refuses it, and the PS1 shows pictures.
* On MS-DOS the screen resolute is stubs: the card is the display, a shot
  is refused.

## What the reference does not do

Counted by `vd-refuse` (state.lisp), not silently wrong: the bilinear
filter (sampled nearest), mipmaps (the level is LODmin), the detail
factor, palette and YIQ textures (formats 1, 5, 9, 14), fbzColorPath's
local override (bit 7), alpha-blend dither subtraction, anti-aliasing,
LFB writes through the pixel pipeline, LFB formats other than 0-2 and 15,
the aliased register map (fbiInit3 bit 0). The Voodoo2's triangle setup
registers (`sSetupMode` ... `sDrawTriCMD`), 2D BitBLT engine
(`bltSrcBaseAddr` ... `bltData`), `chromaRange`, CLUT (`clutData`),
interrupts (`intrCtrl`, `userIntrCMD`), CMDFIFO, and TMU NCC/multi-base
registers are implemented in `sem.lisp`.

Where [SST1] and [MAME] differ, the specification wins: fog's difference
is signed and the sum clamped once (MAME clamps the product to 0..255).

## Tests (tests/isa/voodoo)

`voodoo_regs` (the tables against the bit rows and optn64's offsets),
`voodoo_display` (the display's set-up and a picture on the reference),
`voodoo_regen` (REGEN builds), `voodoo_raster` (hand-computed pixels),
`voodoo_plan`, `voodoo_combine` (about 9 minutes), `lower_voodoo_lower`,
`voodoo_present` (the presenter in FULL against the PS1 GPU's reference:
flat rectangles equal pixel for pixel, triangles within 1 edge pixel in
200, Gouraud within a step, the four semi-transparency modes planned,
textured and masked refused and not drawn).
