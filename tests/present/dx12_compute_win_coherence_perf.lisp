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
(defparameter *comp-test-flush-on-overlap* 0)

(defun present-guest-put (at address bytes)
  (declare (type u32 at bytes) (type u64 address) (ignorable at))
  (when (and (/= *comp-test-flush-on-overlap* 0)
             (= (present-ssbo-staging-p) 0)
             *present* (> bytes 0)
             (or (= (gfx-win-wb-overlaps-p address bytes) 1)
                 (and (= *comp-test-flush-on-overlap* 2) (= address #xD00000))))
    (present-dx12-flush-win-wb *present*)
    (gfx-win-wb-reset))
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
      ;; 8. Selective range flush reads back only overlapping window and keeps disjoint windows GPU-resident
      (present-frame p)
      (gfx-win-wb-reset)
      (gfx-win-wb-record #xB00000 4096 0)
      (gfx-win-wb-record #xC00000 65536 4096)
      (multiple-value-bind (slo shi scnt) (gfx-win-wb-span-range #xB00100 64)
        (check "selective span covers only 4 KiB window" (- shi slo) 4096)
        (check "selective span hit count = 1" scnt 1))
      (let ((lo (present-dx12-flush-win-wb-range p #xB00100 64 11)))
        (check "selective flush returns offset 0" lo 0))
      (let ((ext (gfx-win-wb-extract-range #xB00100 64)))
        (check "selective extract removes 1 overlapping window" ext 1)
        (check "selective extract addr matches #xB00000" (gfx-win-sel-addr 0) #xB00000)
        (check "selective extract keeps disjoint 64 KiB window resident" (gfx-win-wb-count) 1)
        (check "disjoint 64 KiB window still locatable in u1" (gfx-win-wb-locate #xC00000 65536) 4096))
      (gfx-win-wb-reset)

      ;; Deterministic perf-counter summary
      (setq *present-dx12-trace* nil)
      (multiple-value-bind (disps wb-disps wb-wins wb-bytes) (gfx-win-wb-stats)
        (multiple-value-bind (dbinds dbytes) (gfx-win-wb-direct-stats)
          (check "total GPU compute dispatches" disps 5)
          (check "writeback GPU compute dispatches" wb-disps 4)
          (check "direct GPU-resident VB+IB+CB binds" dbinds 3)
          (format t "perf: cs_dispatches=~D wb_dispatches=~D wb_windows=~D wb_bytes=~D direct_binds=~D direct_bytes=~D~%"
                  disps wb-disps wb-wins wb-bytes dbinds dbytes)))

      ;; 8. Overlapping compute CB cross-slot upload-ring hazard regression (has-ssbo=0 and has-ssbo=1)
      (present-open 64 64 2)
      (setf (pr-cs-root-sig p) #x10001
            (aref (pr-cs-pso-key p) 0) cs-h
            (aref (pr-cs-pso-val p) 0) #x10002
            (pr-cs-pso-count p) 1)
      (setq *comp-test-flush-on-overlap* 2)
      (let ((slice (present-upload-slice)))
        ;; 8a. has-ssbo=0 with CB1 triggering a flush: must flip slot and bind active slot's CB GPU VAs
        (present-frame p)
        (gfx-win-wb-reset)
        (gfx-win-wb-record #xC00000 512 4096)
        (setf (aref cb-addrs 0) #x100000 (aref cb-sizes 0) 256
              (aref cb-addrs 1) #xD00000 (aref cb-sizes 1) 256)
        (let ((slot0 (pr-slot p)))
          (check "overlap CB (has-ssbo=0) dispatch succeeds"
                 (present-compute-dispatch p cs-h 4 1 1 3 cb-addrs cb-sizes #x100000000 0 0 0) 1)
          (let* ((slot1 (pr-slot p))
                 (base (present-upload-gpu-va (* slot1 slice)))
                 (end (+ base slice))
                 (va0 (aref *present-cs-cb-va* 0))
                 (va1 (aref *present-cs-cb-va* 1)))
            (check "overlap CB (has-ssbo=0) rotated upload slot" (/= slot1 slot0) t)
            (check "overlap CB (has-ssbo=0) CB0 GPU VA in active slot ring"
                   (and (>= va0 base) (< va0 end)) t)
            (check "overlap CB (has-ssbo=0) CB1 GPU VA in active slot ring"
                   (and (>= va1 base) (< va1 end)) t)))
        ;; 8b. has-ssbo=1 with CB1 triggering a flush: CB VAs in active slot ring & new SSBO preserved
        (gfx-win-wb-reset)
        (gfx-win-wb-record #xC10000 512 4096)
        (gfx-win-reset)
        (gfx-win-add #xC20000 512)
        (setf (aref cb-addrs 0) #x100000 (aref cb-sizes 0) 256
              (aref cb-addrs 1) #xD00000 (aref cb-sizes 1) 256)
        (let ((slot1 (pr-slot p)))
          (check "overlap CB (has-ssbo=1) dispatch succeeds"
                 (present-compute-dispatch p cs-h 4 1 1 3 cb-addrs cb-sizes #x100000000 1 0 1) 1)
          (let* ((slot2 (pr-slot p))
                 (base (present-upload-gpu-va (* slot2 slice)))
                 (end (+ base slice))
                 (va0 (aref *present-cs-cb-va* 0))
                 (va1 (aref *present-cs-cb-va* 1)))
            (check "overlap CB (has-ssbo=1) rotated upload slot" (/= slot2 slot1) t)
            (check "overlap CB (has-ssbo=1) CB0 GPU VA in active slot ring"
                   (and (>= va0 base) (< va0 end)) t)
            (check "overlap CB (has-ssbo=1) CB1 GPU VA in active slot ring"
                   (and (>= va1 base) (< va1 end)) t)
            (check "overlap CB (has-ssbo=1) preserved newly staged SSBO window"
                   (gfx-win-wb-count) 1))))
      (setq *comp-test-flush-on-overlap* 0)
      (gfx-win-wb-reset)

      ;; 9. Nested/overlapping SSBO windows in one dispatch: reverse-order write-back preserves shader's first-match write
      ;; 9a. Outer S=[#x345000, +#x400) then inner T=[#x345100, +#x100): S is written back last (prunes untouched T)
      (present-frame p)
      (gfx-win-wb-reset)
      (gfx-win-reset)
      (gfx-win-add #x345000 #x400)
      (gfx-win-add #x345100 #x100)
      (check "nested outer-then-inner stage succeeds"
             (present-dx12-stage-ssbos p #x100000000 1) 1)
      (let* ((n (gfx-win-wb-count))
             (last-i (- n 1)))
        (check "nested outer-then-inner outer written back last (addr)"
               (gfx-win-wb-addr last-i) #x345000)
        (check "nested outer-then-inner outer written back last (size)"
               (gfx-win-wb-size last-i) #x400))

      ;; 9b. Inner T=[#x345100, +#x100) then outer S=[#x345000, +#x400): S first, then T written back last
      (gfx-win-wb-reset)
      (gfx-win-reset)
      (gfx-win-add #x345100 #x100)
      (gfx-win-add #x345000 #x400)
      (check "nested inner-then-outer stage succeeds"
             (present-dx12-stage-ssbos p #x100000000 1) 1)
      (check "nested inner-then-outer records both windows" (gfx-win-wb-count) 2)
      (check "nested inner-then-outer outer written back first" (gfx-win-wb-addr 0) #x345000)
      (check "nested inner-then-outer inner written back last" (gfx-win-wb-addr 1) #x345100)

      ;; 9c. Reused inner T=[#x345100, +#x100) then new outer S=[#x345000, +#x400): reused T still written back last
      (gfx-win-wb-reset)
      (gfx-win-reset)
      (gfx-win-add #x345100 #x100)
      (check "nested reused-inner seed stage succeeds"
             (present-dx12-stage-ssbos p #x100000000 1) 1)
      (let ((reused-off (gfx-win-wb-off 0)))
        (gfx-win-reset)
        (gfx-win-add #x345100 #x100)
        (gfx-win-add #x345000 #x400)
        (check "nested reused-inner-then-outer stage succeeds"
               (present-dx12-stage-ssbos p #x100000000 1) 1)
        (check "nested reused-inner-then-outer records both windows" (gfx-win-wb-count) 2)
        (check "nested reused-inner-then-outer outer written back first" (gfx-win-wb-addr 0) #x345000)
        (check "nested reused-inner-then-outer reused inner written back last" (gfx-win-wb-addr 1) #x345100)
        (check "nested reused-inner-then-outer preserves reused GPU offset" (gfx-win-wb-off 1) reused-off))
      ;; 10. PR #5170 review regression (silent on pass): >32 window extraction & transitive overlap closure
      (let ((wcap (+gfx-win-wb-cap+)))
        (unless (= (length *gfx-win-sel-addr*) wcap)
          (error "dx12_compute_win: *gfx-win-sel-addr* length ~D /= (+gfx-win-wb-cap+) ~D"
                 (length *gfx-win-sel-addr*) wcap))
        (gfx-win-wb-reset)
        (dotimes (i wcap)
          (gfx-win-wb-record (+ #x100000 (* i #x1000)) #x400 (+ #x1000 (* i #x400))))
        (unless (= (gfx-win-wb-count) wcap)
          (error "dx12_compute_win: gfx-win-wb-count ~D /= ~D" (gfx-win-wb-count) wcap))
        (let ((ext (gfx-win-wb-extract-range #x100000 (* wcap #x1000))))
          (unless (and (= ext wcap)
                       (= (gfx-win-wb-count) 0)
                       (= (gfx-win-sel-addr (- wcap 1)) (+ #x100000 (* (- wcap 1) #x1000))))
            (error "dx12_compute_win: full-capacity extract failed (ext=~D)" ext))))
      (gfx-win-wb-reset)
      (gfx-win-wb-record #x10000 #x40 #x100)
      (gfx-win-wb-record #x10020 #x40 #x200)
      (gfx-win-wb-record #x10050 #x30 #x300)
      (gfx-win-wb-record #x20000 #x40 #x400)
      (multiple-value-bind (lo hi hits) (gfx-win-wb-span-range #x10060 #x20)
        (unless (and (= lo #x100) (= hi #x330) (= hits 3))
          (error "dx12_compute_win: transitive span-range got (~X ~X ~D), want (#x100 #x330 3)" lo hi hits)))
      (let ((cnt (gfx-win-wb-extract-range #x10060 #x20)))
        (unless (and (= cnt 3)
                     (= (gfx-win-sel-addr 0) #x10000)
                     (= (gfx-win-sel-addr 1) #x10020)
                     (= (gfx-win-sel-addr 2) #x10050)
                     (= (gfx-win-wb-count) 1)
                     (= (gfx-win-wb-addr 0) #x20000))
          (error "dx12_compute_win: transitive extract-range failed (cnt=~D rem=~D)" cnt (gfx-win-wb-count))))
      ;; 11. Wave 12 sparse-gap packed readback regression (silent on pass)
      (gfx-win-wb-reset)
      (gfx-win-wb-record #x500000 4096 #x1000)
      (gfx-win-wb-record #x600000 4096 #x1001000)
      (present-dx12-trace-reset t)
      (let ((base (present-dx12-flush-win-wb p)))
        (unless (and (= base 0)
                     (= (trace-count "read-ssbo") 0)
                     (= (trace-count "read-ssbo-at") 2)
                     (= (trace-count "wait") 1)
                     (= (gfx-win-wb-pack-off 0) 0)
                     (= (gfx-win-wb-pack-off 1) 4096))
          (error "dx12_compute_win: sparse packed flush failed (base=~X rs=~D rsa=~D w=~D p0=~D p1=~D)"
                 base (trace-count "read-ssbo") (trace-count "read-ssbo-at") (trace-count "wait")
                 (gfx-win-wb-pack-off 0) (gfx-win-wb-pack-off 1))))
      ;; Selective sparse-gap range flush
      (gfx-win-wb-reset)
      (gfx-win-wb-record #x700000 2048 #x1000)
      (gfx-win-wb-record #x700400 2048 #x1001000)
      (gfx-win-wb-record #x800000 2048 #x2000000)
      (present-dx12-trace-reset t)
      (let ((base (present-dx12-flush-win-wb-range p #x700400 2048)))
        (unless (and (= base 0)
                     (= (trace-count "read-ssbo") 0)
                     (= (trace-count "read-ssbo-at") 2)
                     (= (trace-count "wait") 1)
                     (= (gfx-win-wb-pack-off 0) 0)
                     (= (gfx-win-wb-pack-off 1) 2048))
          (error "dx12_compute_win: sparse packed range flush failed (base=~X rs=~D rsa=~D w=~D p0=~D p1=~D)"
                 base (trace-count "read-ssbo") (trace-count "read-ssbo-at") (trace-count "wait")
                 (gfx-win-wb-pack-off 0) (gfx-win-wb-pack-off 1))))
      (let ((cnt (gfx-win-wb-extract-range #x700400 2048)))
        (unless (and (= cnt 2) (= (gfx-win-wb-count) 1) (= (gfx-win-wb-addr 0) #x800000))
          (error "dx12_compute_win: sparse packed extract failed (cnt=~D rem=~D)" cnt (gfx-win-wb-count))))
      ;; Pre-validation rejects mid-batch OOB window before recording any read-ssbo-at call
      (gfx-win-wb-reset)
      (gfx-win-wb-record #x900000 4096 #x1000)
      (gfx-win-wb-record #x910000 4096 (- +present-dx12-ssbo-size+ 2048))
      (present-dx12-trace-reset t)
      (let ((base (present-dx12-flush-win-wb p)))
        (unless (and (= base #xFFFFFFFF)
                     (= (trace-count "read-ssbo") 0)
                     (= (trace-count "read-ssbo-at") 0))
          (error "dx12_compute_win: OOB pre-validation failed (base=~X rs=~D rsa=~D)"
                 base (trace-count "read-ssbo") (trace-count "read-ssbo-at"))))
      (present-dx12-trace-reset t)
      (let ((base (present-dx12-flush-win-wb-range p #x900000 #x20000)))
        (unless (and (= base #xFFFFFFFF)
                     (= (trace-count "read-ssbo") 0)
                     (= (trace-count "read-ssbo-at") 0))
          (error "dx12_compute_win: OOB range pre-validation failed (base=~X rs=~D rsa=~D)"
                 base (trace-count "read-ssbo") (trace-count "read-ssbo-at"))))
      ;; Selective marked flush (non-resident subset + downward-in-age overlap closure, disjoint resident kept on GPU)
      (gfx-win-wb-reset)
      (gfx-win-wb-record #xA00000 4096 #x1000)    ; idx 0: disjoint GPU-resident
      (gfx-win-wb-record #xB00000 2048 #x4000)    ; idx 1: older window overlapping idx 2
      (gfx-win-wb-record #xB00400 2048 #x6000)    ; idx 2: marked non-resident
      (gfx-win-wb-mark-clear)
      (gfx-win-wb-mark-set 2)
      (present-dx12-trace-reset t)
      (let ((base (present-dx12-flush-win-wb-marked p 10)))
        (unless (and (/= base #xFFFFFFFF) (= (trace-count "wait") 1))
          (error "dx12_compute_win: marked flush failed (base=~X w=~D)" base (trace-count "wait"))))
      (let ((cnt (gfx-win-wb-extract-marked)))
        (unless (and (= cnt 2)
                     (= (gfx-win-sel-addr 0) #xB00000)
                     (= (gfx-win-sel-addr 1) #xB00400)
                     (= (gfx-win-wb-count) 1)
                     (= (gfx-win-wb-addr 0) #xA00000)
                     (= (gfx-win-wb-live-bytes) 4096))
          (error "dx12_compute_win: marked extract order/live-bytes failed (cnt=~D rem=~D live=~D)"
                 cnt (gfx-win-wb-count) (gfx-win-wb-live-bytes))))
      ;; 12. GPU-resident compute & graphics CB direct-bind + multi-window chronological merge (0 waits/readbacks)
      (gfx-win-wb-reset)
      (present-frame p)
      (gfx-win-wb-record #xA00000 512 #x1000) ; older window [0xA00000, 0xA00200) -> ssbo off 0x1000 (256B-aligned)
      (gfx-win-wb-record #xA00100 256 #x2000) ; newer window [0xA00100, 0xA00200) -> ssbo off 0x2000
      ;; 12a. Direct-bind (allow-direct=1, full containment, 256B-aligned, sz=pad): uses ssbo-gpu-va, 0 copies/waits
      (present-dx12-trace-reset t)
      (let ((va (present-dx12-stage-cb-gpu p #xA00100 256 256 1)))
        (unless (and (= va (+ #x200000000 #x2000))
                     (= (trace-count "ssbo-gpu-va") 1)
                     (= (trace-count "copy-ssbo-to-cb") 0)
                     (= (trace-count "wait") 0))
          (error "dx12_compute_win: CB direct-bind failed (va=~X ssva=~D cscb=~D w=~D)"
                 va (trace-count "ssbo-gpu-va") (trace-count "copy-ssbo-to-cb") (trace-count "wait"))))
      ;; 12b. Compute CB with has-ssbo=1 (allow-direct=0): copies into P.cs_cb_buf (no u1/CBV state hazard), 0 waits
      (present-dx12-trace-reset t)
      (let ((va (present-dx12-stage-cb-gpu p #xA00100 256 256 0)))
        (unless (and (>= va #x300000000)
                     (= (trace-count "copy-ssbo-to-cb") 1)
                     (= (trace-count "cb-gpu-va") 1)
                     (= (trace-count "wait") 0))
          (error "dx12_compute_win: compute CB cs_cb_buf copy failed (va=~X cscb=~D cbva=~D w=~D)"
                 va (trace-count "copy-ssbo-to-cb") (trace-count "cb-gpu-va") (trace-count "wait"))))
      ;; 12c. Partial multi-window overlap [0x9FFF80, 0xA00280) (768 B): copies base + 2 overlapping windows oldest->newest
      (present-dx12-trace-reset t)
      (let* ((va (present-dx12-stage-cb-gpu p #x9FFF80 768 768 1))
             (dst-base (wrap 32 (- va #x300000000)))
             (copies nil))
        (dolist (e *present-dx12-trace*)
          (when (and (consp e) (equal (car e) "copy-ssbo-to-cb"))
            (push (cdr e) copies)))
        (unless (and (>= va #x300000000)
                     (= (trace-count "copy-up-to-cb") 1)
                     (= (length copies) 2)
                     (equal (first copies) (list (+ dst-base #x80) #x1000 512))
                     (equal (second copies) (list (+ dst-base #x180) #x2000 256))
                     (= (trace-count "cb-gpu-va") 1)
                     (= (trace-count "read-ssbo") 0)
                     (= (trace-count "wait") 0))
          (error "dx12_compute_win: partial multi-window CB merge failed (va=~X copies=~S up=~D cbva=~D w=~D)"
                 va copies (trace-count "copy-up-to-cb")
                 (trace-count "cb-gpu-va") (trace-count "wait"))))
      ;; 12d. Stale bufcache/vrepack invalidation across gfx-win-wb + partial-overlap VB GPU-merge (0 waits, 0 readbacks)
      (present-stage-invalidate)
      (present-bufcache-store p #x9FFF80 768 #x4000 0)
      (multiple-value-bind (bh bslot) (present-bufcache-lookup p #x9FFF80 768)
        (declare (ignore bslot))
        (unless (= bh #xFFFFFFFF)
          (error "dx12_compute_win: present-bufcache-lookup returned stale hit ~X across gfx-win-wb" bh)))
      (present-vrepack-store p #x9FFF80 768 4 #x1F202 64 #x4400 0)
      (multiple-value-bind (vh vslot) (present-vrepack-lookup p #x9FFF80 4 #x1F202 64)
        (declare (ignore vslot))
        (unless (= vh #xFFFFFFFF)
          (error "dx12_compute_win: present-vrepack-lookup returned stale hit ~X across gfx-win-wb" vh)))
      (let ((gv (make-gfx))
            (fmt-code (loop for f in *texfmts*
                            when (and (not (tf-host f)) (member :vertex (tf-usage f))
                                      (/= (dx12-format-of (tf-code f) :vertex) 0)
                                      (= (dx12-format-transform (tf-code f) :vertex) 0))
                            return (tf-code f))))
        (setf (gfx-ref gv draw kind) (gfx-code draw-kind direct)
              (gfx-ref gv draw count) 16
              (gfx-ref gv draw first) 0
              (gfx-ref gv draw instances) 1
              (gfx-ref gv primitive topology) (gfx-code topology triangle-list)
              (gfx-ref gv vertex-binding count) 1
              (gfx-ref gv vertex-binding 0 stride) 16
              (gfx-ref gv vertex-binding 0 input-rate) (gfx-code input-rate vertex)
              (gfx-ref gv vertex-binding 0 divisor) 1
              (gfx-ref gv vertex-buffer 0 address) #x9FFF80
              (gfx-ref gv vertex-buffer 0 size) 768
              (gfx-ref gv vertex-attribute 0 enable) 1
              (gfx-ref gv vertex-attribute 0 binding) 0
              (gfx-ref gv vertex-attribute 0 offset) 0
              (gfx-ref gv vertex-attribute 0 format) fmt-code)
        (present-dx12-trace-reset t)
        (let ((ok (present-stage-inputs p gv)))
          (unless (and (= ok 1)
                       (>= (gfx-ref gv vertex-buffer 0 address) #x300000000)
                       (>= (trace-count "copy-ssbo-to-cb") 1)
                       (= (trace-count "read-ssbo") 0)
                       (= (trace-count "wait") 0))
            (error "dx12_compute_win: partial-overlap VB GPU-merge failed (ok=~D va=~X cscb=~D rs=~D w=~D)"
                   ok (gfx-ref gv vertex-buffer 0 address)
                   (trace-count "copy-ssbo-to-cb") (trace-count "read-ssbo") (trace-count "wait")))))
      ;; 13. Batched compute-wb + RT-wb enqueue (1 flush + 1 wait), overlap guard, and staging-overflow guard (silent on pass)
      (present-frame p)
      (gfx-win-wb-reset)
      (gfx-win-wb-record #xA00000 4096 #x1000)
      (gfx-win-wb-record #xB00000 2048 #x4000)
      (gfx-win-wb-mark-clear)
      (gfx-win-wb-mark-set 1)
      (unless (and (= (gfx-win-wb-marked-overlaps-p #xB00400 256) 1)
                   (= (gfx-win-wb-marked-overlaps-p #xB00800 256) 0)
                   (= (gfx-win-wb-marked-overlaps-p #xAFFF00 256) 0)
                   (= (gfx-win-wb-marked-overlaps-p #xB00000 0) 0)
                   (= (gfx-win-wb-marked-overlaps-p #xFFFFFFFFFFFFF000 #x2000) 0)
                   (= (gfx-win-wb-marked-overlaps-p #xA00000 4096) 0)
                   (= (gfx-win-wb-marked-overlaps-p #xC00000 4096) 0))
        (error "dx12_compute_win: gfx-win-wb-marked-overlaps-p failed"))
      (present-dx12-trace-reset t)
      (multiple-value-bind (lo tail) (present-dx12-enqueue-win-wb-marked p)
        (unless (and (/= lo #xFFFFFFFF) (= tail 2048) (/= (pr-cmd p) 0)
                     (= (trace-count "flush") 0) (= (trace-count "wait") 0))
          (error "dx12_compute_win: dx12 enqueue-win-wb-marked flushed/waited early or bad tail (lo=~X tail=~D cmd=~D f=~D w=~D)"
                 lo tail (pr-cmd p) (trace-count "flush") (trace-count "wait")))
        ;; Enqueue an RT readback at disjoint offset align256(tail) on the active CL, then 1 flush + 1 wait
        (let ((roff (logand (+ tail 255) (lognot 255))))
          (unless (and (= (present-read-rect-enqueue-active p 1 0 0 16 16 roff 4 0) 0)
                       (= (trace-count "flush") 0) (= (trace-count "wait") 0) (/= (pr-cmd p) 0))
            (error "dx12_compute_win: present-read-rect-enqueue-active flushed early (f=~D w=~D)"
                   (trace-count "flush") (trace-count "wait")))
          (present-flush p)
          (present-wait 10)
          (unless (and (= (trace-count "flush") 1) (= (trace-count "wait") 1) (= (pr-cmd p) 0))
            (error "dx12_compute_win: combined compute-wb + RT-wb should issue 1 flush + 1 wait (got f=~D w=~D)"
                   (trace-count "flush") (trace-count "wait")))
          ;; Inactive CL guard: present-read-rect-enqueue-active returns -1 without opening a frame or flushing
          (unless (and (= (present-read-rect-enqueue-active p 1 0 0 16 16 roff 4 0) -1)
                       (= (trace-count "flush") 1) (= (trace-count "wait") 1))
            (error "dx12_compute_win: present-read-rect-enqueue-active should return -1 when CL inactive"))))
      ;; 14. Compute CB banks b8..b17: b0-only skips extra CBV table; bit 17 and bit 8 bind param 11 (stage=2, count=10)
      ;;     and reuse present-zero-cbv across dispatches in the same frame (0 extra upload bytes, same offset)
      (present-dx12-trace-reset t)
      (check "cs b0-only dispatch skips extra cbv table"
             (and (= (present-compute-dispatch p cs-h 1 1 1 1 cb-addrs cb-sizes #x100000000 0 0 0) 1)
                  (= (trace-count "bind-cbv-table") 0))
             t)
      (present-dx12-trace-reset t)
      (let* ((ok (present-compute-dispatch p cs-h 1 1 1 (logior 1 (ash 1 17)) cb-addrs cb-sizes #x100000000 0 0 0))
             (bind (find "bind-cbv-table" *present-dx12-trace* :key (lambda (e) (and (consp e) (car e))) :test #'equal))
             (zoff1 (aref *present-cs-cbv-offs* 0)))
        (check "cs b8..b17 dispatch succeeds" ok 1)
        (check "cs b8..b17 binds root param 11 stage 2 count 10" bind '("bind-cbv-table" 11 2 10))
        (present-dx12-trace-reset t)
        (let* ((up-before (pr-upload p))
               (ok2 (present-compute-dispatch p cs-h 1 1 1 (ash 1 8) cb-addrs cb-sizes #x100000000 0 0 0))
               (bind2 (find "bind-cbv-table" *present-dx12-trace* :key (lambda (e) (and (consp e) (car e))) :test #'equal)))
          (check "cs b8 boundary dispatch succeeds" ok2 1)
          (check "cs b8 boundary binds root param 11 stage 2 count 10" bind2 '("bind-cbv-table" 11 2 10))
          (check "cs second b8..b17 dispatch uses 0 extra upload bytes" (- (pr-upload p) up-before) 0)
          (check "cs second b8..b17 dispatch reuses zero cbv offset" (= (aref *present-cs-cbv-offs* 0) zoff1) t)))
      (gfx-win-wb-reset)
      ;; 15. Read-only >16 MiB SSBO allowed up to u1/upload-ring capacity; writable >16 MiB refused cleanly
      (present-frame p)
      (gfx-win-reset)
      (gfx-win-add #x200000 (* 20 1024 1024))
      (unless (= (present-dx12-stage-ssbos p #x8000000000 1) 0)
        (error "dx12_compute_win: writable 20 MiB SSBO should be refused (exceeds 16 MiB WRITEBACK_SIZE)"))
      (gfx-win-reset))))

(dx12-compute-win-coherence-perf-main)
