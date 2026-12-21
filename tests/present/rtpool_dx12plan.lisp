;;;; rtpool_dx12plan.lisp - test shared core:rtpool free-list, present:bind-dedup, and :dx12 bufplan.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun run-rtpool-dx12plan-test ()
  ;; 1. Shared core:rtpool acquire/release/evict/drain
  (core:rtpool-reset)
  (assert (= (core:rtpool-acquire 1280 720 28 0) 0))
  (assert (= (core:rtp-misses core:*rtpool*) 1))
  (assert (= (core:rtpool-release 0 1280 720 28 0) 0))
  (assert (= (core:rtp-count core:*rtpool*) 0))
  (assert (= (core:rtpool-release 42 1280 720 28 0) 0))
  (assert (= (core:rtpool-release 43 1280 720 45 1) 0))
  (assert (= (core:rtp-count core:*rtpool*) 2))
  ;; Depth flag mismatch misses; exact match pops 42
  (assert (= (core:rtpool-acquire 1280 720 28 1) 0))
  (assert (= (core:rtpool-acquire 1280 720 28 0) 42))
  (assert (= (core:rtp-hits core:*rtpool*) 1))
  (assert (= (core:rtp-count core:*rtpool*) 1))
  ;; Drain visits remaining image 43 and resets count to 0
  (let ((drained 0))
    (declare (type (unsigned-byte 32) drained))
    (core:do-rtpool-drain (img)
      (setq drained (+ drained img)))
    (assert (= drained 43)))
  (assert (= (core:rtp-count core:*rtpool*) 0))
  ;; Fill to capacity (64) and verify 65th release evicts cleanly
  (dotimes (i 64)
    (assert (= (core:rtpool-release (+ i 100) 64 64 28 0) 0)))
  (assert (= (core:rtp-count core:*rtpool*) 64))
  (assert (= (core:rtpool-release 999 64 64 28 0) 163))
  (core:rtpool-reset)

  ;; 2. Shared present:bind-dedup
  (let ((bd (make-bind-dedup)))
    (bind-dedup-reset bd)
    (assert (= (bind-dedup-check bd #x123456789ABCDEF0) 0))
    (assert (= (bind-dedup-check bd #x123456789ABCDEF0) 1))
    (assert (= (bdd-hits bd) 1))
    (assert (= (bdd-misses bd) 1))
    (bind-dedup-invalidate bd)
    (assert (= (bind-dedup-check bd #x123456789ABCDEF0) 0))
    (assert (= (bdd-hits bd) 1))
    (assert (= (bdd-misses bd) 2)))

  ;; 3. Live present-unit-bind-key (cmd + root-sig + mask + srvs/smps) + *present-unit-dedup* path
  (bind-dedup-reset *present-unit-dedup*)
  (present-units-unbind)
  (present-unit-bind 0 7 3)
  (let* ((c *present-units*)
         (k1 (present-unit-bind-key #x100 #x500 (pu-unit-mask c) (pu-unit-srvs c) (pu-unit-smps c)))
         (k2 (present-unit-bind-key #x100 #x500 (pu-unit-mask c) (pu-unit-srvs c) (pu-unit-smps c)))
         (k3 (present-unit-bind-key #x200 #x500 (pu-unit-mask c) (pu-unit-srvs c) (pu-unit-smps c)))
         (k4 (present-unit-bind-key #x100 #x600 (pu-unit-mask c) (pu-unit-srvs c) (pu-unit-smps c))))
    (assert (= k1 k2))
    (assert (/= k1 k3))
    (assert (/= k1 k4))
    (assert (= (bind-dedup-check *present-unit-dedup* k1) 0))
    (assert (= (bind-dedup-check *present-unit-dedup* k2) 1))
    (assert (= (bind-dedup-check *present-unit-dedup* k3) 0))
    (assert (= (bind-dedup-check *present-unit-dedup* k4) 0)))
  (present-units-unbind)
  (assert (= (bdd-valid *present-unit-dedup*) 0))
  (bind-dedup-reset *present-unit-dedup*)

  ;; 4. Deferred 2-generation RT retirement (in-flight RT not reusable until frame step promotes it)
  (present-rtpool-drain-all)
  (let ((p *present*))
    (present-rtpool-retire p 77 1280 720 28 0)
    ;; Must NOT be acquirable while still in *rtpool-retire-cur*
    (assert (= (core:rtpool-acquire 1280 720 28 0) 0))
    ;; Step advances retiring generation(s) into *rtpool*
    (present-rtpool-step p)
    (present-rtpool-step p)
    (assert (= (core:rtpool-acquire 1280 720 28 0) 77)))
  (present-rtpool-drain-all)

  ;; 5. Declarative :dx12 bufplan (:uma=0 -> :copy, :uma=1 -> :import)
  (present-dx12-set-uma 0)
  (present-dx12-set-rebar 0)
  (assert (= (present-dx12-upload-mode 4096) 0))
  (present-dx12-set-uma 1)
  (assert (= (present-dx12-upload-mode 4096) 1))
  (present-dx12-set-uma 0)
  (format t "present_rtpool_dx12plan: PASS~%"))

(run-rtpool-dx12plan-test)
