;;;; dx12_compute_win_coherence_perf.lisp - Deterministic lazy GPU-resident compute storage-window coherence & perf regression test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies the shared core:gfx gfx-win / gfx-win-wb lazy coherence layer and DX12 present-compute-dispatch:
;;;;   1. Read-only storage window (has-ssbo=1, win-written=0): 1 GPU dispatch, 0 read-ssbo calls, 0 waits.
;;;;   2. Back-to-back write storage windows (has-ssbo=1, win-written=1): 0 mid-frame waits, reuses GPU-resident window
;;;;      without re-uploading stale guest memory, and coalesces all pending windows into 1 read-ssbo + 1 wait on flush.

(in-package :present)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A (~S)~%" label got)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun trace-count (op)
  (let ((n 0))
    (dolist (e *present-dx12-trace* n)
      (when (and (consp e) (equal (car e) op))
        (incf n)))))

(defparameter *comp-test-put-calls* 0)

(defun present-guest-put (at address bytes)
  (declare (type u32 at bytes) (type u64 address) (ignorable at))
  (setq *comp-test-put-calls* (+ *comp-test-put-calls* 1))
  (if (and (/= address 0) (> bytes 0)) 1 0))

(defun dx12-compute-win-coherence-perf-main ()
  (let* ((p *present*)
         (cb-addrs (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
         (cb-sizes (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
         (cs-bytes (make-array 1048576 :element-type '(unsigned-byte 8) :initial-element 1)))
    (present-open 64 64 2)
    (present-frame p)
    (gfx-win-wb-reset)
    (gfx-win-wb-stats-reset)
    (let ((cs-h (present-dx12gfx-make-shader cs-bytes 16)))
      (check "created test compute shader handle" (/= cs-h 0) t)
      ;; Seed cached root signature & compute PSO handles for no-GPU mock execution
      (setf (pr-cs-root-sig p) #x10001
            (aref (pr-cs-pso-key p) 0) cs-h
            (aref (pr-cs-pso-val p) 0) #x10002
            (pr-cs-pso-count p) 1)
      (setf (aref cb-addrs 0) #x100000
            (aref cb-sizes 0) 256)

      ;; 1. Read-only compute storage window (has-ssbo=1, win-written=0) -> 0 read-ssbo, 0 waits
      (setq *present-dx12-trace* (list :start))
      (gfx-win-reset)
      (gfx-win-add #x200000 1024)
      (check "read-only ssbo dispatch succeeds"
             (present-compute-dispatch p cs-h 4 1 1 1 cb-addrs cb-sizes #x100000000 1 0 0) 1)
      (check "read-only ssbo emits 0 read-ssbo" (trace-count "read-ssbo") 0)
      (check "read-only ssbo emits 0 waits" (trace-count "wait") 0)
      (check "read-only ssbo emits 1 cs-barrier" (trace-count "cs-barrier") 1)
      (check "read-only ssbo leaves 0 pending wb entries" (gfx-win-wb-count) 0)

      ;; 2. Back-to-back write compute dispatches: 0 mid-frame waits, reuses GPU-resident window #x300000
      (setq *present-dx12-trace* (list :start) *comp-test-put-calls* 0)
      (gfx-win-reset)
      (gfx-win-add #x300000 512)
      (check "write ssbo dispatch 1 succeeds"
             (present-compute-dispatch p cs-h 4 1 1 1 cb-addrs cb-sizes #x100000000 1 0 1) 1)
      (check "write ssbo dispatch 1 emits 0 mid-frame waits" (trace-count "wait") 0)
      (check "write ssbo dispatch 1 emits 0 mid-frame read-ssbo" (trace-count "read-ssbo") 0)
      ;; Dispatch 2 reuses #x300000 (0 re-upload!) and appends #x500000 (256B) + #x510000 (1024B)
      (let ((puts-before *comp-test-put-calls*))
        (gfx-win-reset)
        (gfx-win-add #x300000 512)
        (gfx-win-add #x500000 256)
        (gfx-win-add #x510000 1024)
        (check "write ssbo dispatch 2 succeeds"
               (present-compute-dispatch p cs-h 8 1 1 1 cb-addrs cb-sizes #x100000000 1 0 1) 1)
        ;; 2 new windows + 1 CB = 3 guest puts (#x300000 was reused GPU-resident without re-upload!)
        (check "write ssbo dispatch 2 skips re-upload of GPU-resident window" (- *comp-test-put-calls* puts-before) 3)
        (check "write ssbo dispatch 2 still emits 0 mid-frame waits" (trace-count "wait") 0))
      ;; Dispatch 2b reuses a sub-range (#x510100, 256B) inside #x510000 (0 re-upload, 0 waits, 0 new wb entries!)
      (let ((puts-before *comp-test-put-calls*))
        (gfx-win-reset)
        (gfx-win-add #x510100 256)
        (check "write ssbo sub-range dispatch succeeds"
               (present-compute-dispatch p cs-h 4 1 1 1 cb-addrs cb-sizes #x100000000 1 0 1) 1)
        ;; 0 new windows + 1 CB = 1 guest put
        (check "write ssbo sub-range skips re-upload of GPU-resident parent window" (- *comp-test-put-calls* puts-before) 1)
        (check "write ssbo sub-range emits 0 mid-frame waits" (trace-count "wait") 0))
      ;; Dispatch 2c writes a superset window (#x2FFF00, 1024B) overlapping #x300000 (512B):
      ;; merges #x300000 on GPU via copy-ssbo with 0 waits, 0 read-ssbo, and prunes covered #x300000!
      (let ((copies-before (trace-count "copy-ssbo")))
        (gfx-win-reset)
        (gfx-win-add #x2FFF00 1024)
        (check "write ssbo superset overlap dispatch succeeds"
               (present-compute-dispatch p cs-h 4 1 1 1 cb-addrs cb-sizes #x100000000 1 0 1) 1)
        (check "superset overlap triggers 1 GPU copy-ssbo merge" (- (trace-count "copy-ssbo") copies-before) 1)
        (check "superset overlap emits 0 mid-frame waits" (trace-count "wait") 0)
        (check "superset overlap emits 0 mid-frame read-ssbo" (trace-count "read-ssbo") 0)
        (check "superset overlap prunes covered child window (count stays 3)" (gfx-win-wb-count) 3))

      ;; 3. Compute-to-3D direct VB + IB binding (zero CPU round-trip, zero upload bytes, zero waits!)
      (let* ((g (make-gfx))
             (fmt-code (loop for f in *texfmts*
                             when (and (not (tf-host f)) (member :vertex (tf-usage f))
                                       (/= (dx12-format-of (tf-code f) :vertex) 0)
                                       (= (dx12-format-transform (tf-code f) :vertex) 0))
                             return (tf-code f)))
             (up-before (pr-upload p))
             (puts-before *comp-test-put-calls*))
        (check "found valid dx12 vertex format for direct bind" (not (null fmt-code)) t)
        (setf (gfx-ref g draw kind) (gfx-code draw-kind indexed)
              (gfx-ref g draw count) 6
              (gfx-ref g draw first) 0
              (gfx-ref g draw vertex-offset) 0
              (gfx-ref g vertex-binding count) 1
              (gfx-ref g vertex-binding 0 stride) 16
              (gfx-ref g vertex-attribute 0 enable) 1
              (gfx-ref g vertex-attribute 0 binding) 0
              (gfx-ref g vertex-attribute 0 format) fmt-code
              (gfx-ref g vertex-buffer 0 address) #x300040
              (gfx-ref g vertex-buffer 0 size) 256
              (gfx-ref g index type) (gfx-code index-type uint16)
              (gfx-ref g index address) #x500020
              (gfx-ref g index size) 12)
        (check "3D stage-inputs direct-binds compute-written VB+IB" (present-stage-inputs p g) 1)
        (check "3D direct-bound VB points into ssbo GPU VA" (>= (gfx-ref g vertex-buffer 0 address) #x200000000) t)
        (check "3D direct-bound IB points into ssbo GPU VA" (>= (gfx-ref g index address) #x200000000) t)
        (check "3D direct-bind used 0 upload bytes" (- (pr-upload p) up-before) 0)
        (check "3D direct-bind performed 0 guest puts" (- *comp-test-put-calls* puts-before) 0)
        (check "3D direct-bind emitted 0 waits" (trace-count "wait") 0)
        (check "3D direct-bind emitted 0 read-ssbo" (trace-count "read-ssbo") 0)
        ;; Also verify direct GPU-resident constant buffer binding (256-byte aligned inside #x510000 window)
        (setf (gfx-ref g constant-buffer 0 address) #x510100
              (gfx-ref g constant-buffer 0 size) 256)
        (check "3D bind-constants direct-binds compute-written CB" (present-bind-constants p g 0 1 1 0) 1)
        (check "3D direct-bind CB used 0 upload bytes" (- (pr-upload p) up-before) 0)
        (check "3D direct-bind CB performed 0 guest puts" (- *comp-test-put-calls* puts-before) 0)
        (check "3D direct-bind CB emitted 0 waits" (trace-count "wait") 0))

      ;; 4. Overlap queries and single coalesced flush on sync
      (check "pending wb count = 3 deduplicated windows" (gfx-win-wb-count) 3)
      (check "overlaps written range #x300100" (gfx-win-wb-overlaps-p #x300100 64) 1)
      (check "disjoint range #x400000 does not overlap" (gfx-win-wb-overlaps-p #x400000 64) 0)
      (multiple-value-bind (lo hi) (gfx-win-wb-span)
        (check "coalesced span equals 2304 bytes" (- hi lo) 2304))
      (let ((base (present-dx12-flush-win-wb p)))
        (check "coalesced flush returns valid base offset" (/= base #xFFFFFFFF) t))
      (check "single coalesced read-ssbo across 2 write dispatches" (trace-count "read-ssbo") 1)
      (check "single coalesced wait across 2 write dispatches" (trace-count "wait") 1)
      (gfx-win-wb-reset)
      (check "pending wb cleared after flush" (gfx-win-wb-count) 0)

      ;; 4. u1 16 MiB and 32-entry overflow return 0 cleanly without partial recording
      (present-frame p)
      (gfx-win-wb-reset)
      (gfx-win-reset)
      (gfx-win-add #x600000 1024)
      (check "seed 1 pending wb entry before overflow checks"
             (present-dx12-stage-ssbos p #x100000000 1) 1)
      (let ((cnt-before (gfx-win-wb-count))
            (next-before (gfx-win-wb-next-word)))
        ;; 4a. u1 64 MiB word overflow: 4x16 MiB + 4 KiB cannot fit alongside existing words
        (gfx-win-reset)
        (gfx-win-add #x700000 4096)
        (gfx-win-add #x800000 (* 16 1024 1024))
        (gfx-win-add #x1800000 (* 16 1024 1024))
        (gfx-win-add #x2800000 (* 16 1024 1024))
        (gfx-win-add #x3800000 (* 16 1024 1024))
        (check "u1 64 MiB overflow returns 0 cleanly"
               (present-dx12-stage-ssbos p #x100000000 1) 0)
        (check "u1 overflow leaves wb count unchanged" (gfx-win-wb-count) cnt-before)
        (check "u1 overflow leaves wb next-word unchanged" (gfx-win-wb-next-word) next-before)
        ;; 4b. gfx-win-wb capacity overflow: fill within (< +gfx-win-cap+) of (+gfx-win-wb-cap+), then overflow
        (let ((batch 0))
          (loop while (>= (- (+gfx-win-wb-cap+) (gfx-win-wb-count)) +gfx-win-cap+)
                do (gfx-win-reset)
                   (dotimes (i +gfx-win-cap+)
                     (gfx-win-add (+ #xA00000 (* batch #x100000) (* i #x1000)) 256))
                   (present-dx12-stage-ssbos p #x100000000 1)
                   (incf batch))
          (let ((cnt-4b (gfx-win-wb-count))
                (next-4b (gfx-win-wb-next-word)))
            (gfx-win-reset)
            (dotimes (i +gfx-win-cap+)
              (gfx-win-add (+ #x900000 (* i #x1000)) 256))
            (check "wb-cap overflow returns 0 cleanly"
                   (present-dx12-stage-ssbos p #x100000000 1) 0)
            (check "wb-cap overflow leaves wb count unchanged" (= (gfx-win-wb-count) cnt-4b) t)
            (check "wb-cap overflow leaves wb next-word unchanged" (= (gfx-win-wb-next-word) next-4b) t))
          (when (> batch 0)
            (gfx-win-wb-reset)
            (gfx-win-reset)
            (gfx-win-add #x600000 1024)
            (present-dx12-stage-ssbos p #x100000000 1))))

      ;; 5. Overlapping write flush without re-entrancy (snapshot + reset before mx-wrote callback)
      (let ((flush-calls 0)
            (wrote-calls 0))
        (labels ((sim-flush ()
                   (let ((n (gfx-win-wb-count)))
                     (when (> n 0)
                       (incf flush-calls)
                       (let ((lo (present-dx12-flush-win-wb p)))
                         (gfx-win-wb-reset)
                         (unless (= lo #xFFFFFFFF)
                           (dotimes (i n)
                             (sim-wrote (gfx-win-wb-addr i) (gfx-win-wb-size i))))))))
                 (sim-wrote (addr bytes)
                   (when (= (gfx-win-wb-overlaps-p addr bytes) 1)
                     (sim-flush))
                   (incf wrote-calls)))
          (sim-wrote #x600100 64)
          (check "overlapping write triggers exactly 1 flush (no re-entrancy)" flush-calls 1)
          (check "overlapping write completes caller + flushed window callbacks" wrote-calls 2)
          (check "pending wb count is 0 after overlapping write flush" (gfx-win-wb-count) 0)))

      ;; 6. present-reset-common clears pending gfx-win-wb state
      (gfx-win-wb-record #xA00000 512 4096)
      (check "seeded wb entry before present-reset-common" (gfx-win-wb-count) 1)
      (present-reset-common p)
      (check "present-reset-common clears gfx-win-wb-count to 0" (gfx-win-wb-count) 0)

      ;; 7. gfx-win-wb-locate rejects older containing window when a newer window partially overlaps
      (gfx-win-wb-reset)
      (gfx-win-wb-record #xB00000 1024 4096)
      (gfx-win-wb-record #xB00100 128 8192)
      (check "partial newer overlap blocks stale older containing window"
             (gfx-win-wb-locate #xB00080 256) #xFFFFFFFF)
      (check "sub-range inside newer overlapping window resolves to newer offset"
             (gfx-win-wb-locate #xB00100 64) 8192)
      (check "disjoint sub-range in older window still resolves to older offset"
             (gfx-win-wb-locate #xB00000 128) 4096)
      (gfx-win-wb-reset)

      ;; Deterministic perf-counter summary
      (setq *present-dx12-trace* nil)
      (multiple-value-bind (disps wb-disps wb-wins wb-bytes) (gfx-win-wb-stats)
        (multiple-value-bind (dbinds dbytes) (gfx-win-wb-direct-stats)
          (check "total GPU compute dispatches" disps 5)
          (check "writeback GPU compute dispatches" wb-disps 4)
          (check "direct GPU-resident VB+IB+CB binds" dbinds 3)
          (format t "perf: cs_dispatches=~D wb_dispatches=~D wb_windows=~D wb_bytes=~D direct_binds=~D direct_bytes=~D~%"
                  disps wb-disps wb-wins wb-bytes dbinds dbytes))))))

(dx12-compute-win-coherence-perf-main)
