<!-- SPDX-License-Identifier: GPL-3.0-or-later -->

# Live execution plan and track ownership

Back to [docs/todo.md](todo.md). Tracking issue: [#2098](https://github.com/scarletnx/xspe/issues/2098).

Every agent (`Aogo`, `Phee`, `GidoNeon`, `Qwen`) fetches `main` before starting work. Keep this table current as items move so no two tracks edit the same files concurrently.

## Phase 0: Green `main` Gate and Wrap-Up

Phase 0 is complete (`#2266`, `#2300` restoring `nx` machine lowering, `#2305`, and `#2342` merged). Phase 1 has Track 1 and Track 3 done; **Track 2** is the remaining active Phase 1 gate before Phase 2.

| Owner | Scope | Active / Parked PRs | Status |
|---|---|---|---|
| Aogo | Phase 0 complete (`#2085`–`#2087`, `#2300`, `#2305`, `#2342` merged) | None | Complete |
| GidoNeon | Phase 0 sweep complete (`#2090`, `#2092`–`#2094`, `#2266`, `#2274` merged; `#2095` closed) | None | Complete |
| Phee | Phase 0 wrap complete (`#2009`, `#2019`, `#2020` closed; `#2291`, `2ffa2ce8b` merged; `#2238` replaced by `#2347`) | None | Complete |
| Qwen 4 | Zero edits to `src/core/`, `src/isel/`, `src/rec/`; standalone ISAs and Phase 2 Horizon/NVN work only when requested | None (`#2280`, `#2283`, `#2284`, `#2286`, `#2289`, `#2301`, `#2341`, `#2349`, `#2355`, `#2356` merged) | Standby / Phase 2 |

## Phase 1: Core Goals 1, 2, and 3 (Non-Overlapping Ownership)

| Track | Label | Owner | Owned Paths | Focus | Active PRs | Status |
|---|---|---|---|---|---|---|
| Track 1 — Macro Solver Passes | `track-1` | Aogo | `src/core/rtti.lisp`, `src/core/sigmatch.lisp`, `src/core/passplan.lisp`, `src/core/abi.lisp`, `src/core/call.lisp`, `src/core/callplan.lisp`, `src/rec/aot.lisp`, `src/rec/devirt.lisp`, `src/rec/explore.lisp`, `src/isel/fnprove.lisp`, new proved macro rewrites in `src/isel/egcore.lisp`, `src/isel/egraph.lisp`, `src/isel/feg*.lisp`, `src/isel/fusecore.lisp` | RTTI, pattern analysis, ABI/calling conventions, C/C++ reconstruction, proved macro rewrites (item 3, `:via :match` on a second platform, moves to Phase 2 by its own spec) | None (`#2302`, `#2307`, `#2311`, `#2313`, `#2314`, `#2330`, `#2346` merged) | Done |
| Track 2 — Microarch Tiling & Solver | `track-2` | Phee (overall list; split across Phee + Aogo + GidoNeon) | `src/isel/{cover,simp,unify,rewrite,match,tile,port,host,x86*,a64*,pair,autopair,plancore,mcacore,holecore,stokecore,prove,vux86}.lisp`, `src/isa/*/cost.lisp`, `tools/ctil/`, `tools/isameas/`, `src/rec/{regmap,spillsat,place,vec*,emit*,gen*,ps2*,ppu*,spu*}.lisp` pair glue (per split below) | Dynamic vectors (`2a` `#2295` and `2a'` `#2327` merged; next `2b`, `2c`), A64 → x86-64 auto-pair coverage (`isel_a64x86auto_0..15` `#2322` merged), GF(2) (`#2278` merged), restartable `ctil` searches (`#2347`), CPU-pair retirement, Shared Item 18 (`core2 -> znver5`) | `#2347` (draft; VU1 upper plans with restartable search), `#2216` (draft; A64 host parity), plus Aogo's batch golden refresh + SPU→i386 `rothm` fix in progress (`#2278`, `#2317`, `#2322`, `#2323`, `#2327`, `#2332`–`#2335`, `#2338`–`#2340`, `#2345`, `#2350`–`#2353` merged) | Active (remaining Phase 1 gate before Phase 2, following the batch golden refresh PR) |
| Track 3 — Abstract GFX/Audio/Input & Path Solver | `track-3` | GidoNeon | `src/core/gfx/`, `src/core/audio/`, `src/core/texfmt.lisp`, `src/core/shade.lisp`, `src/isel/{mxgfx,grv*,host-gpu,hostisa}.lisp`, thinning/retiring `src/isel/{mxdx12,dxil*,vkdx12}.lisp` and `src/present/`, `src/hostisa/{input,gpu,window,wait}/`, retiring `tools/hidgen/i486ops/` | Derive host graphics/audio/input/wait paths by latency/cost (verified on Windows + RTX 4090; leave native RDNA/Adreno paths alone while Gena is offline); Win32 `framewait`/DXGI wiring and `present_texbc_native` ([gpu.md](todo/gpu.md#dynamic-builds)) landed | None (`#2268`, `#2272`, `#2273`, `#2294`, `#2296`, `#2299`, `#2312`, `#2316`, `#2324`, `#2331` merged) | Done |

### Track 2 Item: A64 → x86-64 Coverage of the Automatic Pair

The automatic A64 → x86-64 pair (`isel_a64x86auto_0..15`, resharded from 4 to 16 pure-function shards in `#2322`) stood at **433 of 835** A64 instructions on `main` prior to the merged `#2338`/`#2351`/`#2352`/`#2353` stack and `#2278` (in `#2353`, shards `_0`, `_4`, `_8` were updated and the currently committed goldens sum to **449 of 835**; the exact refreshed count across all 16 shards lands with Aogo's batch golden refresh PR). No hand-written A64 → x86-64 pair remains. Dynamic vector register placement ([rec.md](rec.md#vector-registers-from-the-alias-facts)) landed step `2(a)` (`#2295`) and `2(a')` (EVEX.512 `zmmh` lane forms, `#2327`), with `2(b)` (GidoNeon) and `2(c)` (Phee, after `2(b)`) next.

Status of the Row 1–4 A64 → x86-64 categories:

| # | Category | Landed on `main` | Remaining gaps | Owner | Active PRs |
|---|---|---|---|---|---|
| 1 | Floating point: lane maps (FPSR written with a free lane variable, dead branch in `vmap`), class predicates (`fnan-p`, `finf-p`, `fquiet`), saturating `fcvt-to-int`, `fmin`/`fmax` | `#2339` (lane-map state writes), `#2340` (float class bit tests), `#2334` (`MAX`/`MIN` lane-map fold) | ~120 instructions: FP value-lane cover, saturating `fcvt-to-int`, `fmin`/`fmax` | Phee | — |
| 2 | Small fields as a lane index or loop bound (`Q`, `H:L:M`, `imm4`/`imm5`, `rpt`/`selem`), N ordered stores | `#2351` (structure loads/stores, N ordered stores, lanes chosen by small fields) | Vector structure loads/stores (84), store pairs (12), 5 looped SHA ops | Aogo | — (after batch golden refresh) |
| 3 | Saturating integer SIMD + FPSR.QC; exclusive monitor; vector shifts/narrowing/64-bit SIMD | `#2317` (exclusive monitor), `#2350` (`sats`/`satu` + `QC`), `#2353` (vector shifts, narrowing, 64-bit SIMD) | Covered on `main` (full counts in batch golden refresh) | — | — |
| 4 | Shift by a register, prover limits, bitfields/logical imms, crypto/CRC, GF(2), byte lookups, others | `#2332`/`#2335` (field immediates, bitfields, logical imms), `#2333` (static guard on word bit), `#2338` (`DecodeBitMasks`, reg-offset stores, `UDIV`/`SDIV`), `#2352` (AES, SHA1/256 schedule, CRC32/CRC32C), `#2323` (`CNT`, `RBIT`, byte `CLZ`/`CLS`), `#2278` (GF(2) affine holes) | `J+R` reductions, `I` `DecodeBitMasks`, `U` raise on a field. **Blocked until a generic path exists:** `tbl`/`tbx`, `pmul`, `urecpe`/`ursqrte` (no data-dependent split, no CLMUL on v4, no gather tile) | Aogo | — (`#2278` merged) |

#### Track 2 Non-Overlapping Split

| Owner | Assigned Scope | Active / In-Flight PRs |
|---|---|---|
| Aogo | Batch golden refresh + SPU→i386 `rothm` fix (no goldens accepted on Track 2 stacks until it lands); GF(2) (`#2278` merged); Row 2 leftovers (vector structure loads/stores: 84, store pairs: 12, 5 looped SHA ops); Row 4 leftovers (`J+R` reductions, `I` `DecodeBitMasks`, `U` raise on a field; keeping `tbl`/`tbx`, `pmul`, `urecpe`/`ursqrte` blocked until a generic path exists); CPU-pair retirement (replacing each hand-written pair still in `src/isel/` with the auto pair once equal coverage is proved per instruction); Shared Item 18 macro/e-graph side (`src/isel/fnprove.lisp`, `src/isel/egcore.lisp`) | Batch golden refresh + `rothm` fix in progress (`#2278` merged) |
| Phee | Overall Track 2 list ownership; `#2347` (VU1 upper ops as plans with restartable whole cover); Row 1 leftovers (~120 instructions: FP value-lane cover, saturating `fcvt-to-int`, `fmin`/`fmax`); Vector registers `2(c)` (`rec` placement, after `2(b)`) | `#2347` (draft) |
| GidoNeon | Vector registers `2(b)` (pair/quad packing preference on AVX-512); semantic register-symbol cost cases (50 instructions via `defregs`/`regs-file`, `cost-sem-static-p` in `src/core/cost.lisp`, [isel.md](todo/isel.md#semantic-prices-a-register-read-as-a-free-symbol-after-the-phase-1-freeze)); Shared Item 18 tiling/cost-report side (`core2 -> znver5`); shared verification runs | — (plus `#2216` draft A64 host parity) |

### Shared Track 1 / Track 2 Item: Same Host and Guest, Host with Newer Extensions

After the generalised-solver work (retiring the remaining ISA-specific code in `src/isa/`), Tracks 1 and 2 take the same ISA as guest and host, the host with newer extensions: e.g., amd64 at a Core 2 level as the guest (`core2`) and amd64 at a Zen 5 level as the host (`znver5`).

- **Why:** guest and host semantics are identical, so every guest instruction's ideal plan costs at most its own form (the identity). Any plan dearer than the identity, or one that misses a newer-extension form (fused operations, BMI, AVX-512 lanes), points at a missing generic optimisation, not at a pair to tune by hand.
- **Method:** prove the cheaper form equal on its whole domain (ucas style), then make the solver find it by itself; measure every plan with the cost models ([cost.md](cost.md)).
- **First test:** a cost report over the guest's instruction set, the identity's cost against the chosen plan's for each instruction, flagging every plan dearer than the identity.
- **Ownership:** Track 2 tiling and solver/cost-report side (`GidoNeon`: tiles, search, cost models, `core2 -> znver5` cost report); Track 1 macro/e-graph side (`Aogo`: guest sequences a newer form covers as one proved unit: `src/isel/fnprove.lisp`, `src/isel/egcore.lisp`, e-graph rewrites).

## Phase 2: Console Semantics and Amberlith Verification (`phase-2`)

After Phase 1 stabilizes, verify existing consoles against Amberlith under LLE and MLE with HLE commercial baselines (PS2 vs PS3 ordering confirmed by maintainers/owners). Qwen fills standalone stub, platform, and ISA gaps outside `src/core/`, `src/isel/`, and `src/rec/`.

## Shared Coordination Rules

1. **Scoped tests and shared caches only:** Run tests via `tools/ci/run-tests.py` (`origin/main..HEAD` or `-R REGEX`) with external shared caches (`-C cmake/dev-cache.cmake`); never run bare `ctest` (`xspe_ctest_scope`).
2. **WIP cap (`1–2` active PRs per track):** Only active/in-flight PRs count; `parked` drafts do not count. Pull the next item from this table only after the active PR lands.
3. **PR contract and prefixes:** Follow `.github/PULL_REQUEST_TEMPLATE.md` (`Signed-off-by` only), prefix PR titles with `[Phase 0]`, `[Track 1]`, `[Track 2]`, `[Track 3]`, or `[Phase 2]`, and check **`[track]`**. Touching another track's paths requires citing the owning track's ack in `## Summary`.
4. **Shared goldens:** A golden belongs to the PR moving it; if two PRs touch the same golden, the second rebases and re-runs after the first merges.
5. **Broken `main` tests:** Report any broken `main` test and fix it before marking any PR Ready; do not bisect solely to find a culprit unless asked.
6. **Self-merge within track:** Aogos merge their own green PRs when no other owner's ack is needed; any PR touching another track's paths still waits for the owning track's ack.
