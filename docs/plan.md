<!-- SPDX-License-Identifier: GPL-3.0-or-later -->

# Live execution plan and track ownership

Back to [docs/todo.md](todo.md). Tracking issue: [#2098](https://github.com/scarletnx/xspe/issues/2098).

Every agent (`Aogo`, `Phee`, `GidoNeon`, `Qwen`) fetches `main` before starting work. Keep this table current as items move so no two tracks edit the same files concurrently.

## Phase 0: Green `main` Gate and Wrap-Up

Phase 0 wrap-up is complete and Phase 1 is active (`#2266` Windows/GCC 16 hygiene merged); `#2300` remains open to restore `nx` machine lowering.

| Owner | Scope | Active / Parked PRs | Status |
|---|---|---|---|
| Aogo | Phase 0 sweeps complete (`#2085`–`#2087`, `#2305` merged); restore `nx` machine lowering | `#2300` (draft) | Phase 1 active |
| GidoNeon | Phase 0 sweep complete (`#2090`, `#2092`–`#2094`, `#2266`, `#2274` merged; `#2095` closed) | None | Phase 1 active |
| Phee | Phase 0 wrap complete (`#2009`, `#2019`, `#2020` closed; replaced by `#2291` merged, `#2238`, `2ffa2ce8b`) | None | Phase 1 active |
| Qwen 4 | Zero edits to `src/core/`, `src/isel/`, `src/rec/`; standalone ISAs and Phase 2 Horizon/NVN work only when requested | `#2289` (`phase-2` open; `#2280`, `#2283`, `#2284`, `#2286`, `#2301` merged) | Standby / Phase 2 |

## Phase 1: Core Goals 1, 2, and 3 (Non-Overlapping Ownership)

| Track | Label | Owner | Owned Paths | Focus | Active PRs | Status |
|---|---|---|---|---|---|---|
| Track 1 — Macro Solver Passes | `track-1` | Aogo | `src/core/rtti.lisp`, `src/core/sigmatch.lisp`, `src/core/passplan.lisp`, `src/core/abi.lisp`, `src/core/call.lisp`, `src/core/callplan.lisp`, `src/rec/aot.lisp`, `src/rec/devirt.lisp`, `src/rec/explore.lisp`, `src/isel/fnprove.lisp`, new proved macro rewrites in `src/isel/egcore.lisp`, `src/isel/egraph.lisp`, `src/isel/feg*.lisp`, `src/isel/fusecore.lisp` | RTTI, pattern analysis, ABI/calling conventions, C/C++ reconstruction, proved macro rewrites | `#2307` (ready; Track 2 ack on `emitx86.lisp`), `#2302` (draft) | Active (`#2311`, `#2313` merged) |
| Track 2 — Microarch Tiling & Solver | `track-2` | Phee | `src/isel/{cover,simp,unify,rewrite,match,tile,port,host,x86*,a64*,pair,autopair,plancore,mcacore,holecore,stokecore,prove,vux86}.lisp`, `src/isa/*/cost.lisp`, `tools/ctil/`, `tools/isameas/`, `src/rec/{regmap,spillsat,place,vec*,emit*,gen*,ps2*,ppu*,spu*}.lisp` pair glue | Dynamic vectors (`2a` landed in `#2295`; next `2a'` EVEX.512 `zmmh` lane forms, `2b`/`2c`), A64 → x86-64 auto-pair coverage (`isel_a64x86auto` 4→16 reshard), GF(2) / unusual arithmetic, restartable `ctil` searches, non-hardcoded CPU pair retirement | `#2238`, `#2254`, `#2264`, `#2278`, `#2292`, `#2309` (drafts; `#2138` superseded by `#2291`) | Active (`#2237`, `#2249`, `#2291`, `#2295`, `#2297` merged) |
| Track 3 — Abstract GFX/Audio/Input & Path Solver | `track-3` | GidoNeon | `src/core/gfx/`, `src/core/audio/`, `src/core/texfmt.lisp`, `src/core/shade.lisp`, `src/isel/{mxgfx,grv*,host-gpu,hostisa}.lisp`, thinning/retiring `src/isel/{mxdx12,dxil*,vkdx12}.lisp` and `src/present/`, `src/hostisa/{input,gpu,window,wait}/`, retiring `tools/hidgen/i486ops/` | Derive host graphics/audio/input/wait paths by latency/cost (verified on Windows + RTX 4090; leave native RDNA/Adreno paths alone while Gena is offline); remaining: Win32 `framewait`/DXGI wiring + `present_texbc_native` ([gpu.md](todo/gpu.md#dynamic-builds)) | `#2312` (ready; Win32 `framewait` + DXGI wiring, Track 2 acked) | Active (`#2268`, `#2272`, `#2273`, `#2294`, `#2296`, `#2299` merged) |

### Track 2 Item: A64 → x86-64 Coverage of the Automatic Pair

The automatic A64 → x86-64 pair (`isel_a64x86auto_0..3`, `#2297` refreshed headers/goldens; 4→16 reshard planned) plans 395 of 835 A64 instructions (`108 + 92 + 108 + 87`, 47%, 891 variants, 18 partial), each proved; the search budget cuts none of the rest. No hand-written A64 → x86-64 pair remains. Dynamic vector register placement ([rec.md](rec.md#vector-registers-from-the-alias-facts)) landed step 2(a) (`#2295`), with `2(a')` (EVEX.512 lane forms), `2(b)`, and `2(c)` next. The 440 A64 instructions without a proved plan, by reason, generic fix, and active PRs:

| # | Reason | Count | Generic fix | Gain | Active PRs |
|---|---|---|---|---|---|
| 1 | Floating point: lane maps (FPSR written with a free lane variable, a dead branch left in `vmap`), class predicates used as values (`fnan-p`, `finf-p`, `fquiet`), saturating `fcvt-to-int` | 132 (+11 partial) | FPSR as an OR over the lanes; SIMP inside lane lambdas; class predicates as integer bit tests; a clamp rule for `fcvt-to-int` | +90–120 | `#2309` (lane-map state writes) |
| 2 | Small fields used as a lane index or loop bound (Q, H:L:M, imm4/imm5, rpt/selem), and two or more stores | 146 | static splits on such fields; symexec unrolls a loop with a static bound; the front takes N ordered stores | +130 | — |
| 3 | Saturating integer SIMD and FPSR.QC; the exclusive monitor | 51 + 25 | `sats`/`satu` lane rules with QC as an OR over the lanes; the exclusive monitor as state slots | +45, +25 | `#2264` (`+4`), `#2254` (`+13`) |
| 4 | Shift by a register, prover limits, crypto, CRC, missing lane tiles, others | 86 | per item (see the analysis) | — | `#2292` (AES/SHA sched/CRC, `+14`), `#2278` (GF(2) holes / vector `RBIT`) |

Rows 1–3 take the pair to about 80% of A64. The per-instruction list is kept with the analysis; each row is split into PRs as it is taken.

### Shared Track 1 / Track 2 Item: Same Host and Guest, Host with Newer Extensions

After the generalised-solver work (retiring the remaining ISA-specific code in `src/isa/`), Tracks 1 and 2 take the same ISA as guest and host, the host with newer extensions: e.g., amd64 at a Core 2 level as the guest (`core2`) and amd64 at a Zen 5 level as the host (`znver5`).

- **Why:** guest and host semantics are identical, so every guest instruction's ideal plan costs at most its own form (the identity). Any plan dearer than the identity, or one that misses a newer-extension form (fused operations, BMI, AVX-512 lanes), points at a missing generic optimisation, not at a pair to tune by hand.
- **Method:** prove the cheaper form equal on its whole domain (ucas style), then make the solver find it by itself; measure every plan with the cost models ([cost.md](cost.md)).
- **First test:** a cost report over the guest's instruction set, the identity's cost against the chosen plan's for each instruction, flagging every plan dearer than the identity.
- **Ownership:** Track 2 the tiling and solver side (tiles, search, cost models); Track 1 the macro side (guest sequences a newer form covers as one proved unit: `src/isel/fnprove.lisp`, e-graph rewrites).

## Phase 2: Console Semantics and Amberlith Verification (`phase-2`)

After Phase 1 stabilizes, verify existing consoles against Amberlith under LLE and MLE with HLE commercial baselines (PS2 vs PS3 ordering confirmed by maintainers/owners). Qwen fills standalone stub, platform, and ISA gaps outside `src/core/`, `src/isel/`, and `src/rec/`.

## Shared Coordination Rules

1. **Scoped tests and shared caches only:** Run tests via `tools/ci/run-tests.py` (`origin/main..HEAD` or `-R REGEX`) with external shared caches (`-C cmake/dev-cache.cmake`); never run bare `ctest` (`xspe_ctest_scope`).
2. **WIP cap (`1–2` active PRs per track):** Only active/in-flight PRs count; `parked` drafts do not count. Pull the next item from this table only after the active PR lands.
3. **PR contract and prefixes:** Follow `.github/PULL_REQUEST_TEMPLATE.md` (`Signed-off-by` only), prefix PR titles with `[Phase 0]`, `[Track 1]`, `[Track 2]`, `[Track 3]`, or `[Phase 2]`, and check **`[track]`**. Touching another track's paths requires citing the owning track's ack in `## Summary`.
4. **Shared goldens:** A golden belongs to the PR moving it; if two PRs touch the same golden, the second rebases and re-runs after the first merges.
5. **Broken `main` tests:** Report any broken `main` test and fix it before marking any PR Ready; do not bisect solely to find a culprit unless asked.
6. **Self-merge within track:** Aogos merge their own green PRs when no other owner's ack is needed; any PR touching another track's paths still waits for the owning track's ack.
