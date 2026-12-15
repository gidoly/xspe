<!-- SPDX-License-Identifier: GPL-3.0-or-later -->

# Live execution plan and track ownership

Back to [docs/todo.md](todo.md). Tracking issue: [#2098](https://github.com/scarletnx/xspe/issues/2098).

Every agent (`Aogo`, `Phee`, `GidoNeon`, `Qwen`) fetches `main` before starting work. Keep this table current as items move so no two tracks edit the same files concurrently.

## Phase 0: Green `main` Gate and Wrap-Up

Phase 1 starts only after `main` builds and passes its tests and in-flight drafts are wrapped or parked.

| Owner | Scope | Active / Parked PRs | Status |
|---|---|---|---|
| Aogo | Generic cost-model golden regeneration (`x86-64`, `vk`), `#2084` / runner fixes; park NX drafts `#2085`–`#2087` to Phase 2 | `#2085`, `#2086`, `#2087` (`parked`) | Active sweep |
| GidoNeon | Check-only 56-test sweep (`^(dx12_\|dx12rdna_\|i915_\|ounce_)`), coordinate plan/labels, rebase & re-verify (or drop overlap) `#2090`, `#2092`–`#2095` after `main` is green | `#2090`, `#2092`, `#2093`, `#2094`, `#2095` (`phase-0`) | Holding Draft |
| Phee | Wrap `#2020`, `#2009`, `#2019` (`#2019` parked awaiting MADD answers); wait idle for Phase 1 | `#2020`, `#2009`, `#2019` (`parked`) | Wrapping |
| Qwen 4 | Zero edits to `src/core/`, `src/isel/`, `src/rec/`; standalone ISAs, stubs, and platform gaps only when requested | Draft NX/Ounce work | Standby |

## Phase 1: Core Goals 1, 2, and 3 (Non-Overlapping Ownership)

| Track | Label | Owner | Owned Paths | Focus | Active PRs |
|---|---|---|---|---|---|
| Track 1 — Macro Solver Passes | `track-1` | Aogo | `src/core/rtti.lisp`, `src/core/sigmatch.lisp`, `src/core/passplan.lisp`, `src/core/abi.lisp`, `src/core/call.lisp`, `src/core/callplan.lisp`, `src/rec/aot.lisp`, `src/rec/devirt.lisp`, `src/rec/explore.lisp`, new proved macro rewrites in `src/isel/egcore.lisp`, `src/isel/egraph.lisp`, `src/isel/feg*.lisp`, `src/isel/fusecore.lisp` | RTTI, pattern analysis, ABI/calling conventions, C/C++ reconstruction, proved macro rewrites | None |
| Track 2 — Microarch Tiling & Solver | `track-2` | Phee | `src/isel/{cover,simp,unify,rewrite,match,tile,port,host,x86*,a64*,pair,autopair,plancore,mcacore,holecore,stokecore,prove,vux86}.lisp`, `src/isa/*/cost.lisp`, `tools/ctil/`, `tools/isameas/`, `src/rec/{regmap,spillsat,place,vec*,emit*,gen*,ps2*,ppu*,spu*}.lisp` pair glue | Dynamic vectors, GF(2) / unusual arithmetic, restartable `ctil3` searches, Solaris build fix, non-hardcoded CPU pair retirement | `#2020`, `#2009`, `#2019` |
| Track 3 — Abstract GFX/Audio/Input & Path Solver | `track-3` | GidoNeon | `src/core/gfx/`, `src/core/audio/`, `src/core/texfmt.lisp`, `src/core/shade.lisp`, `src/isel/{mxgfx,grv*,host-gpu,hostisa}.lisp`, thinning/retiring `src/isel/{mxdx12,dxil*,vkdx12}.lisp` and `src/present/`, `src/hostisa/{input,gpu,window,wait}/`, retiring `tools/hidgen/i486ops/` | Derive host graphics/audio/input paths by latency/cost instead of hand paths (verified on Windows + RTX 4090; leave native RDNA/Adreno hardware paths alone while Gena is offline) | `#2094` |

## Phase 2: Console Semantics and Amberlith Verification (`phase-2`)

After Phase 1 stabilizes, verify existing consoles against Amberlith under LLE and MLE with HLE commercial baselines (PS2 vs PS3 ordering confirmed by maintainers/owners). Qwen fills standalone stub, platform, and ISA gaps outside `src/core/`, `src/isel/`, and `src/rec/`.

## Shared Coordination Rules

1. **Scoped tests and shared caches only:** Run tests via `tools/ci/run-tests.py` (`origin/main..HEAD` or `-R REGEX`) with external shared caches (`-C cmake/dev-cache.cmake`); never run bare `ctest` (`xspe_ctest_scope`).
2. **WIP cap (`1–2` active PRs per track):** Only active/in-flight PRs count; `parked` drafts (e.g., `#2019` awaiting MADD answers or `#2085`–`#2087` deferred to Phase 2) do not count. Pull the next item from this table only after the active PR lands.
3. **PR contract and prefixes:** Follow `.github/PULL_REQUEST_TEMPLATE.md` (`Signed-off-by` only), prefix PR titles with `[Phase 0]`, `[Track 1]`, `[Track 2]`, `[Track 3]`, or `[Phase 2]`, and check **`[track]`**. Touching another track's paths requires citing the owning track's ack in `## Summary`.
4. **Shared goldens:** A golden belongs to the PR moving it; if two PRs touch the same golden, the second rebases and re-runs after the first merges.
5. **Broken `main` tests:** Report any broken `main` test and fix it before marking any PR Ready; do not bisect solely to find a culprit unless asked.
