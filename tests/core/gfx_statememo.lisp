;;;; gfx_statememo.lisp - unit tests for src/core/gfx/statememo.lisp (draw/dispatch state memoization).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun gsm-chk (name ok)
  (declare (type string name))
  (unless ok
    (host-write-string "FAIL: ")
    (host-write-string name)
    (host-newline))
  nil)

(declaim (type gfx-state-memo *test-dm* *test-cm* *test-cm2*))
(defparameter *test-dm* (make-gfx-state-memo :bind-point +gsm-bp-graphics+))
(defparameter *test-cm* (make-gfx-state-memo :bind-point +gsm-bp-compute+))
(defparameter *test-cm2* (make-gfx-state-memo :bind-point +gsm-bp-compute+))

(defun test-statememo ()
  (let ((dm *test-dm*)
        (cm *test-cm*)
        (cm2 *test-cm2*))
    (declare (type gfx-state-memo dm cm cm2))
    (gsm-reset dm)
    (gsm-reset cm)
    (gsm-reset cm2)
    (gsm-reset-stats dm)
    (gsm-reset-stats cm)
    (gsm-reset-stats cm2)

    ;; 1. Cold draw: begin-cmd returns 2 (full reset), all binds report dirty (1), commit returns +gsm-dirty-all+
    (gsm-chk "cold-begin-cmd" (= (gsm-begin-cmd dm #x1001 1 #xAA01) 2))
    (gsm-chk "cold-prog-dirty" (= (gsm-bind-program dm #x5001 #x6001 #x7001 #x7002 0 0 0 0) 1))
    ;; Slot 0: handle-only (#x10000, va=0); Slot 1: handle (#x20001) + VA (#x20000, off=64, sz=512)
    (gsm-chk "cold-ubo0-dirty" (= (gsm-bind-ubo dm 0 #x10000 0 256 1 0) 1))
    (gsm-chk "cold-ubo1-dirty" (= (gsm-bind-ubo dm 1 #x20001 64 512 1 #x20000) 1))
    (gsm-chk "cold-ssbo0-dirty" (= (gsm-bind-ssbo dm 0 #x30001 0 4096 1 1 #x30000) 1))
    (gsm-chk "cold-tex0-dirty" (= (gsm-bind-tex dm 0 #x9001 42 1 1) 1))
    (gsm-chk "cold-tex1-dirty" (= (gsm-bind-tex dm 1 #x9002 43 1 1) 1))
    (gsm-chk "cold-smp0-dirty" (= (gsm-bind-sampler dm 0 #xB001) 1))
    (gsm-chk "cold-vp-dirty" (= (gsm-set-viewport dm 0 0 #x44A00000 #x44340000 0 #x3F800000) 1))
    (gsm-chk "cold-sc-dirty" (= (gsm-set-scissor dm 0 0 1280 720) 1))
    (gsm-chk "cold-depth-dirty" (= (gsm-set-depth dm 1 1 2 0 0 #x3F800000 0 0 0 0) 1))
    (gsm-chk "cold-raster-dirty" (= (gsm-set-raster dm 1 0 0 1 3) 1))
    (gsm-chk "cold-stencil-dirty" (= (gsm-set-stencil-ref dm #x10 #x20) 1))
    (gsm-chk "cold-blend-dirty" (= (gsm-set-blend-const dm 0 0 0 #x3F800000) 1))
    (gsm-chk "cold-desc-dirty-p" (= (gsm-desc-dirty-p dm) 1))
    (gsm-chk "cold-commit-all" (= (gsm-commit dm) +gsm-dirty-all+))
    (gsm-chk "post-commit-clean" (= (gsm-peek-dirty dm) 0))
    (gsm-chk "post-commit-desc-clean" (= (gsm-desc-dirty-p dm) 0))

    ;; 2. Consecutive identical draws hit cache cleanly (0 dirty, fast-hits increments)
    (gsm-chk "hit-begin-cmd" (= (gsm-begin-cmd dm #x1001 1 #xAA01) 0))
    (gsm-chk "hit-prog" (= (gsm-bind-program dm #x5001 #x6001 #x7001 #x7002 0 0 0 0) 0))
    (gsm-chk "hit-ubo0" (= (gsm-bind-ubo dm 0 #x10000 0 256 1 0) 0))
    (gsm-chk "hit-ubo1" (= (gsm-bind-ubo dm 1 #x20001 64 512 1 #x20000) 0))
    (gsm-chk "hit-ssbo0" (= (gsm-bind-ssbo dm 0 #x30001 0 4096 1 1 #x30000) 0))
    (gsm-chk "hit-tex0" (= (gsm-bind-tex dm 0 #x9001 42 1 1) 0))
    (gsm-chk "hit-tex1" (= (gsm-bind-tex dm 1 #x9002 43 1 1) 0))
    (gsm-chk "hit-smp0" (= (gsm-bind-sampler dm 0 #xB001) 0))
    (gsm-chk "hit-vp" (= (gsm-set-viewport dm 0 0 #x44A00000 #x44340000 0 #x3F800000) 0))
    (gsm-chk "hit-sc" (= (gsm-set-scissor dm 0 0 1280 720) 0))
    (gsm-chk "hit-depth" (= (gsm-set-depth dm 1 1 2 0 0 #x3F800000 0 0 0 0) 0))
    (gsm-chk "hit-raster" (= (gsm-set-raster dm 1 0 0 1 3) 0))
    (gsm-chk "hit-stencil" (= (gsm-set-stencil-ref dm #x10 #x20) 0))
    (gsm-chk "hit-blend" (= (gsm-set-blend-const dm 0 0 0 #x3F800000) 0))
    (gsm-chk "hit-commit-zero" (= (gsm-commit dm) 0))
    (gsm-chk "hit-fast-count" (= (gsm-fast-hits dm) 1))

    ;; 3. Immediate surgical dirty invalidation on each state category individually
    ;; 3a. Program change with SAME layout (#x6001) preserves descriptors
    (gsm-chk "chg-prog" (= (gsm-bind-program dm #x5002 #x6001 #x7001 #x7003 0 0 0 0) 1))
    (gsm-chk "chg-prog-commit" (= (gsm-commit dm) +gsm-dirty-program+))
    (gsm-chk "chg-prog-next-hit" (= (gsm-bind-program dm #x5002 #x6001 #x7001 #x7003 0 0 0 0) 0))
    (gsm-chk "chg-prog-same-layout-ubo0-kept" (= (gsm-bind-ubo dm 0 #x10000 0 256 1 0) 0))

    ;; 3b. UBO offset/gen change + mask drop
    (gsm-chk "chg-ubo0-off" (= (gsm-bind-ubo dm 0 #x10000 128 256 1 0) 1))
    (gsm-chk "chg-ubo0-dirty-bit" (= (gsm-ubo-dirty-mask dm) 1))
    (gsm-chk "chg-ubo0-commit" (= (gsm-commit dm) +gsm-dirty-ubo+))
    (gsm-chk "chg-ubo-mask-drop" (= (gsm-bind-ubo-mask dm 1) 1))
    (gsm-chk "chg-ubo-mask-commit" (= (gsm-commit dm) +gsm-dirty-ubo+))
    ;; Dropped slot 1 must rebind even with previous values
    (gsm-chk "chg-ubo1-rebind-after-drop" (= (gsm-bind-ubo dm 1 #x20001 64 512 1 #x20000) 1))
    (gsm-chk "chg-ubo1-rebind-commit" (= (gsm-commit dm) +gsm-dirty-ubo+))

    ;; 3c. SSBO write-flag / gen change
    (gsm-chk "chg-ssbo0-gen" (= (gsm-bind-ssbo dm 0 #x30001 0 4096 1 2 #x30000) 1))
    (gsm-chk "chg-ssbo0-commit" (= (gsm-commit dm) +gsm-dirty-ssbo+))

    ;; 3d. Texture layout change & sampler key change
    (gsm-chk "chg-tex0-layout" (= (gsm-bind-tex dm 0 #x9001 42 2 1) 1))
    (gsm-chk "chg-tex0-commit" (= (gsm-commit dm) +gsm-dirty-tex+))
    (gsm-chk "chg-smp0-key" (= (gsm-bind-sampler dm 0 #xB002) 1))
    (gsm-chk "chg-smp0-commit" (= (gsm-commit dm) +gsm-dirty-sampler+))

    ;; 3e. Dynamic state individual groups
    (gsm-chk "chg-vp" (= (gsm-set-viewport dm 0 0 #x44F00000 #x44870000 0 #x3F800000) 1))
    (gsm-chk "chg-vp-commit" (= (gsm-commit dm) +gsm-dirty-dyn-vp+))
    (gsm-chk "chg-sc" (= (gsm-set-scissor dm 16 16 640 360) 1))
    (gsm-chk "chg-sc-commit" (= (gsm-commit dm) +gsm-dirty-dyn-sc+))
    (gsm-chk "chg-depth" (= (gsm-set-depth dm 1 0 2 0 0 #x3F800000 0 0 0 0) 1))
    (gsm-chk "chg-depth-commit" (= (gsm-commit dm) +gsm-dirty-dyn-depth+))
    (gsm-chk "chg-raster" (= (gsm-set-raster dm 2 1 0 1 3) 1))
    (gsm-chk "chg-raster-commit" (= (gsm-commit dm) +gsm-dirty-dyn-raster+))
    (gsm-chk "chg-stencil" (= (gsm-set-stencil-ref dm #x10 #x21) 1))
    (gsm-chk "chg-stencil-commit" (= (gsm-commit dm) +gsm-dirty-dyn-stencil+))
    (gsm-chk "chg-blend" (= (gsm-set-blend-const dm #x3F000000 0 0 #x3F800000) 1))
    (gsm-chk "chg-blend-commit" (= (gsm-commit dm) +gsm-dirty-dyn-blend+))

    ;; 4. Handle/ID vs VA separation (Blocker 4)
    ;; dm ubo0 has buf-id=#x10000, va=0 (handle-only); dm ubo1 has buf-id=#x20001, va=#x20000
    ;; Range invalidation at [#x10000, #x10200) must NOT hit handle-only ubo0
    (gsm-chk "sep-range-ignores-handle" (= (gsm-invalidate-range dm #x10000 #x200) 0))
    (gsm-chk "sep-ubo0-still-hit" (= (gsm-bind-ubo dm 0 #x10000 128 256 1 0) 0))
    ;; Resource invalidation of VA #x20000 must NOT hit ubo1 (its buf-id is #x20001)
    (gsm-chk "sep-res-ignores-va" (= (gsm-invalidate-resource dm #x20000) 0))
    (gsm-chk "sep-ubo1-still-hit" (= (gsm-bind-ubo dm 1 #x20001 64 512 1 #x20000) 0))
    ;; Resource invalidation of view-handle #x9001 must NOT hit tex0 (its res-id is 42)
    (gsm-chk "sep-res-ignores-tex-view" (= (gsm-invalidate-resource dm #x9001) 0))
    ;; Surgical resource invalidation of 42 hits tex0 on dm and cm independently
    (gsm-chk "cs-cold-cmd" (= (gsm-begin-cmd cm 1 0 0) 2))
    (gsm-chk "cs-cold-prog" (= (gsm-bind-compute-program cm #xC001 #xC100 #xC200) 1))
    ;; DX12-style VA-only compute CBV with full 65536-byte size (buf-id=0, va=#x40000)
    (gsm-chk "cs-cold-ubo0" (= (gsm-bind-ubo cm 0 0 0 65536 0 #x40000) 1))
    (gsm-chk "cs-cold-ssbo0" (= (gsm-bind-ssbo cm 0 0 0 1024 1 1 #x50000) 1))
    (gsm-chk "cs-cold-tex0" (= (gsm-bind-tex cm 0 #x9001 42 1 1) 1))
    (gsm-chk "cs-cold-commit" (= (gsm-commit cm) +gsm-dirty-all+))

    (gsm-chk "inv-res-42-dm" (= (gsm-invalidate-resource dm 42) 1))
    (gsm-chk "inv-res-42-cm" (= (gsm-invalidate-resource cm 42) 1))
    (gsm-chk "inv-res-42-dm-dirty" (= (gsm-peek-dirty dm) +gsm-dirty-tex+))
    (gsm-chk "inv-res-42-dm-slot0" (= (gsm-bind-tex dm 0 #x9001 42 2 1) 1))
    (gsm-chk "inv-res-42-dm-slot1-still-hit" (= (gsm-bind-tex dm 1 #x9002 43 1 1) 0))
    (gsm-chk "inv-res-42-dm-commit" (= (gsm-commit dm) +gsm-dirty-tex+))
    (gsm-chk "inv-res-42-cm-slot0" (= (gsm-bind-tex cm 0 #x9001 42 1 1) 1))
    (gsm-chk "inv-res-42-cm-commit" (= (gsm-commit cm) +gsm-dirty-tex+))

    ;; 5. Surgical VA range invalidation + 65536B CBV tail + u64 wraparound safety (Blocker 4)
    ;; [0x20000, 0x20100) overlaps dm ubo1 (#x20040..#x20240) only
    (gsm-chk "inv-range-dm" (= (gsm-invalidate-range dm #x20000 #x100) 1))
    (gsm-chk "inv-range-dm-ubo0-still-hit" (= (gsm-bind-ubo dm 0 #x10000 128 256 1 0) 0))
    (gsm-chk "inv-range-dm-ubo1-dirty" (= (gsm-bind-ubo dm 1 #x20001 64 512 1 #x20000) 1))
    (gsm-chk "inv-range-dm-commit" (= (gsm-commit dm) +gsm-dirty-ubo+))
    (gsm-chk "inv-range-cm-untouched" (= (gsm-peek-dirty cm) 0))

    ;; 65536B CBV tail at #x40000 + #xFF00 overlaps cm ubo0 (would miss if size were hardcoded 256)
    (gsm-chk "inv-range-cb64k-tail" (= (gsm-invalidate-range cm #x4FF00 256) 1))
    (gsm-chk "inv-range-cb64k-rebind" (= (gsm-bind-ubo cm 0 0 0 65536 0 #x40000) 1))
    (gsm-chk "inv-range-cb64k-commit" (= (gsm-commit cm) +gsm-dirty-ubo+))

    ;; u64 overflow / wraparound tests
    (gsm-chk "wrap-max-size-overlap" (= (gsm-ranges-overlap-p #x2000 #x100 #x1000 #xFFFFFFFFFFFFFFFF) 1))
    (gsm-chk "wrap-max-size-sym" (= (gsm-ranges-overlap-p #x1000 #xFFFFFFFFFFFFFFFF #x2000 #x100) 1))
    (gsm-chk "wrap-hi-edge-overlap" (= (gsm-ranges-overlap-p #xFFFFFFFFFFFFFFF0 #x20 #xFFFFFFFFFFFFFFF8 #x10) 1))
    (gsm-chk "wrap-hi-edge-adjacent" (= (gsm-ranges-overlap-p #xFFFFFFFFFFFFFFF0 #x8 #xFFFFFFFFFFFFFFF8 #x10) 0))
    (gsm-chk "wrap-sat-add-clamp" (= (gsm-u64-sat-add #xFFFFFFFFFFFFFFF0 #x100) #xFFFFFFFFFFFFFFFF))
    ;; Range invalidation with size = #xFFFFFFFFFFFFFFFF must invalidate VA-backed cm ubo0 & ssbo0
    (gsm-chk "wrap-inv-range-all-u64" (= (gsm-invalidate-range cm #x1000 #xFFFFFFFFFFFFFFFF) 2))
    (gsm-chk "wrap-inv-rebind-ubo0" (= (gsm-bind-ubo cm 0 0 0 65536 0 #x40000) 1))
    (gsm-chk "wrap-inv-rebind-ssbo0" (= (gsm-bind-ssbo cm 0 0 0 1024 1 1 #x50000) 1))
    (gsm-chk "wrap-inv-commit" (= (gsm-commit cm) (logior +gsm-dirty-ubo+ +gsm-dirty-ssbo+)))

    ;; 6. High-frequency compute dispatch loop (1000 consecutive identical dispatches -> 1000 fast hits)
    (let ((hits-before (gsm-fast-hits cm)))
      (declare (type u64 hits-before))
      (dotimes (i 1000)
        (declare (ignore i))
        (gsm-begin-cmd cm 1 0 0)
        (gsm-bind-compute-program cm #xC001 #xC100 #xC200)
        (gsm-bind-ubo cm 0 0 0 65536 0 #x40000)
        (gsm-bind-ssbo cm 0 0 0 1024 1 1 #x50000)
        (gsm-bind-tex cm 0 #x9001 42 1 1)
        (let ((d (gsm-commit cm)))
          (declare (type u32 d))
          (unless (= d 0)
            (gsm-chk "dispatch-loop-unexpected-dirty" nil))))
      (gsm-chk "dispatch-loop-1000-hits" (= (- (gsm-fast-hits cm) hits-before) 1000)))

    ;; 7. Layout-change descriptor invalidation in gsm-bind-program (Blocker 5)
    (gsm-chk "layout-chg-prog" (= (gsm-bind-program dm #x5003 #x6002 #x7001 #x7004 0 0 0 0) 1))
    (gsm-chk "layout-chg-desc-dirty" (= (gsm-desc-dirty-p dm) 1))
    (gsm-chk "layout-chg-ubo0-invalidated" (= (gsm-bind-ubo dm 0 #x10000 128 256 1 0) 1))
    (gsm-chk "layout-chg-tex0-invalidated" (= (gsm-bind-tex dm 0 #x9001 42 2 1) 1))
    (gsm-chk "layout-chg-smp0-invalidated" (= (gsm-bind-sampler dm 0 #xB002) 1))
    (gsm-chk "layout-chg-commit"
             (= (gsm-commit dm) (logior +gsm-dirty-program+ +gsm-dirty-desc-all+)))

    ;; 8. Pass/target change: drop-descriptors=0 preserves descriptors (Vulkan/DX12),
    ;;    drop-descriptors=1 performs full descriptor reset (Metal present-end-pass, Blocker 3)
    (gsm-chk "pass-change-rc" (= (gsm-begin-cmd dm #x1001 2 #xAA02) 1))
    (gsm-chk "pass-change-prog-dirty" (= (gsm-bind-program dm #x5003 #x6002 #x7001 #x7004 0 0 0 0) 1))
    (gsm-chk "pass-change-vp-dirty" (= (gsm-set-viewport dm 0 0 #x44F00000 #x44870000 0 #x3F800000) 1))
    (gsm-chk "pass-change-ubo0-kept" (= (gsm-bind-ubo dm 0 #x10000 128 256 1 0) 0))
    (gsm-chk "pass-change-commit-mask"
             (= (gsm-commit dm) (logior +gsm-dirty-target+ +gsm-dirty-program+ +gsm-dirty-dyn-all+)))

    ;; Metal present-end-pass: full descriptor reset
    (gsm-reset-pass dm 0 0 1)
    (gsm-chk "mtl-end-pass-desc-dirty" (= (gsm-desc-dirty-p dm) 1))
    (gsm-chk "mtl-end-pass-ubo0-dirty" (= (gsm-bind-ubo dm 0 #x10000 128 256 1 0) 1))
    (gsm-chk "mtl-end-pass-tex0-dirty" (= (gsm-bind-tex dm 0 #x9001 42 2 1) 1))
    (gsm-chk "mtl-end-pass-smp0-dirty" (= (gsm-bind-sampler dm 0 #xB002) 1))
    (gsm-chk "mtl-end-pass-commit-all" (= (gsm-commit dm) +gsm-dirty-all+))

    ;; 9. DX12 cmd-gen key + helper dispatch reset + per-context isolation (Blockers 1, 2, 6)
    ;; Bumping cmd-gen from 1 -> 2 triggers full reset (rc=2) even if underlying cl pointer is recycled
    (gsm-chk "dx12-cmd-gen-bump-rc" (= (gsm-begin-cmd cm 2 0 0) 2))
    (gsm-chk "dx12-cmd-gen-rebind-prog" (= (gsm-bind-compute-program cm #xC001 #xC100 #xC200) 1))
    (gsm-chk "dx12-cmd-gen-rebind-ubo0" (= (gsm-bind-ubo cm 0 0 0 65536 0 #x40000) 1))
    (gsm-chk "dx12-cmd-gen-commit" (= (gsm-commit cm) +gsm-dirty-all+))
    ;; Simulate C helper dispatch (detile/texdec/vic/qpred/mesh) resetting dispatch memo mid-cmd
    (gsm-reset cm)
    (gsm-chk "dx12-helper-reset-begin" (= (gsm-begin-cmd cm 2 0 0) 2))
    (gsm-chk "dx12-helper-reset-prog" (= (gsm-bind-compute-program cm #xC001 #xC100 #xC200) 1))
    (gsm-chk "dx12-helper-reset-ubo0" (= (gsm-bind-ubo cm 0 0 0 65536 0 #x40000) 1))
    (gsm-chk "dx12-helper-reset-commit" (= (gsm-commit cm) +gsm-dirty-all+))
    ;; Independent second context cm2 is completely isolated from cm
    (gsm-chk "ctx-iso-cm2-begin" (= (gsm-begin-cmd cm2 99 0 0) 2))
    (gsm-chk "ctx-iso-cm2-prog" (= (gsm-bind-compute-program cm2 #xD001 #xD100 #xD200) 1))
    (gsm-chk "ctx-iso-cm2-commit" (= (gsm-commit cm2) +gsm-dirty-all+))
    (gsm-chk "ctx-iso-cm-unaffected" (= (gsm-bind-compute-program cm #xC001 #xC100 #xC200) 0))

    ;; 10. Out-of-bounds slot binds set +gsm-dirty-*+ so gsm-commit never returns 0 (Blocker 5)
    (gsm-chk "oob-clean-before" (= (gsm-commit dm) 0))
    (gsm-chk "oob-ubo" (= (gsm-bind-ubo dm 32 #x10000 0 64 1 0) 1))
    (gsm-chk "oob-ubo-commit" (= (gsm-commit dm) +gsm-dirty-ubo+))
    (gsm-chk "oob-ssbo" (= (gsm-bind-ssbo dm 16 #x30001 0 64 0 1 0) 1))
    (gsm-chk "oob-ssbo-commit" (= (gsm-commit dm) +gsm-dirty-ssbo+))
    (gsm-chk "oob-tex" (= (gsm-bind-tex dm 32 #x9001 42 1 1) 1))
    (gsm-chk "oob-tex-commit" (= (gsm-commit dm) +gsm-dirty-tex+))
    (gsm-chk "oob-smp" (= (gsm-bind-sampler dm 32 #xB001) 1))
    (gsm-chk "oob-smp-commit" (= (gsm-commit dm) +gsm-dirty-sampler+)))

  (host-write-string "core_gfx_statememo: ok")
  (host-newline)
  nil)

(define-entry main "main" ()
  (test-statememo))

(main)
