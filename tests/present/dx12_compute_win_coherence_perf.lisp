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
      (check "read-only ssbo emits 0 waits" (+ (trace-count "wait") (trace-count "wait-last")) 0)
      (check "read-only ssbo emits 1 cs-barrier" (trace-count "cs-barrier") 1)
      (check "read-only ssbo leaves 0 pending wb entries" (gfx-win-wb-count) 0)

      ;; 2. Back-to-back write compute dispatches: 0 mid-frame waits, reuses GPU-resident window #x300000
      (setq *present-dx12-trace* (list :start) *comp-test-put-calls* 0)
      (gfx-win-reset)
      (gfx-win-add #x300000 512)
      (check "write ssbo dispatch 1 succeeds"
             (present-compute-dispatch p cs-h 4 1 1 1 cb-addrs cb-sizes #x100000000 1 0 1) 1)
      (check "write ssbo dispatch 1 emits 0 mid-frame waits" (+ (trace-count "wait") (trace-count "wait-last")) 0)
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
        (check "write ssbo dispatch 2 still emits 0 mid-frame waits" (+ (trace-count "wait") (trace-count "wait-last")) 0))
      ;; Dispatch 2b reuses a sub-range (#x510100, 256B) inside #x510000 (0 re-upload, 0 waits, 0 new wb entries!)
      (let ((puts-before *comp-test-put-calls*))
        (gfx-win-reset)
        (gfx-win-add #x510100 256)
        (check "write ssbo sub-range dispatch succeeds"
               (present-compute-dispatch p cs-h 4 1 1 1 cb-addrs cb-sizes #x100000000 1 0 1) 1)
        ;; 0 new windows + 1 CB = 1 guest put
        (check "write ssbo sub-range skips re-upload of GPU-resident parent window" (- *comp-test-put-calls* puts-before) 1)
        (check "write ssbo sub-range emits 0 mid-frame waits" (+ (trace-count "wait") (trace-count "wait-last")) 0))
      ;; Dispatch 2c writes a superset window (#x2FFF00, 1024B) overlapping #x300000 (512B):
      ;; merges #x300000 on GPU via copy-ssbo with 0 waits, 0 read-ssbo, and prunes covered #x300000!
      (let ((copies-before (trace-count "copy-ssbo")))
        (gfx-win-reset)
        (gfx-win-add #x2FFF00 1024)
        (check "write ssbo superset overlap dispatch succeeds"
               (present-compute-dispatch p cs-h 4 1 1 1 cb-addrs cb-sizes #x100000000 1 0 1) 1)
        (check "superset overlap triggers 1 GPU copy-ssbo merge" (- (trace-count "copy-ssbo") copies-before) 1)
        (check "superset overlap emits 0 mid-frame waits" (+ (trace-count "wait") (trace-count "wait-last")) 0)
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
        (check "3D direct-bind emitted 0 waits" (+ (trace-count "wait") (trace-count "wait-last")) 0)
        (check "3D direct-bind emitted 0 read-ssbo" (trace-count "read-ssbo") 0)
        ;; Also verify direct GPU-resident constant buffer binding (256-byte aligned inside #x510000 window)
        (setf (gfx-ref g constant-buffer 0 address) #x510100
              (gfx-ref g constant-buffer 0 size) 256)
        (check "3D bind-constants direct-binds compute-written CB" (present-bind-constants p g 0 1 1 0) 1)
        (check "3D direct-bind CB used 0 upload bytes" (- (pr-upload p) up-before) 0)
        (check "3D direct-bind CB performed 0 guest puts" (- *comp-test-put-calls* puts-before) 0)
        (check "3D direct-bind CB emitted 0 waits" (+ (trace-count "wait") (trace-count "wait-last")) 0))

      ;; 4. Overlap queries and single coalesced flush on sync
      (check "pending wb count = 3 deduplicated windows" (gfx-win-wb-count) 3)
      (check "overlaps written range #x300100" (gfx-win-wb-overlaps-p #x300100 64) 1)
      (check "disjoint range #x400000 does not overlap" (gfx-win-wb-overlaps-p #x400000 64) 0)
      (multiple-value-bind (lo hi) (gfx-win-wb-span)
        (check "coalesced span equals 2304 bytes" (- hi lo) 2304))
      (let ((base (present-dx12-flush-win-wb p)))
        (check "coalesced flush returns valid base offset" (/= base #xFFFFFFFF) t))
      (check "single coalesced read-ssbo across 2 write dispatches" (trace-count "read-ssbo") 1)
      (check "single coalesced wait across 2 write dispatches" (trace-count "wait-last") 1)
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

      ;; 9d. Reused prefix R=[#x345000, +#x200) of pending W=[#x345000, +#x400) followed by overlapping
      ;; N=[#x345100, +#x800) in one dispatch (#5126): R must be appended last with its own size so N
      ;; does not overwrite 345100..3451FF on flush while W stays before N for 345200..3453FF.
      (gfx-win-wb-reset)
      (gfx-win-reset)
      (gfx-win-add #x345000 #x400)
      (unless (= (present-dx12-stage-ssbos p #x100000000 1) 1)
        (error "dx12_compute_win: (9d) seed W stage failed"))
      (let ((w-off (gfx-win-wb-off 0)))
        (gfx-win-reset)
        (gfx-win-add #x345000 #x200)
        (gfx-win-add #x345100 #x800)
        (unless (= (present-dx12-stage-ssbos p #x100000000 1) 1)
          (error "dx12_compute_win: (9d) R+N stage failed"))
        (unless (and (= (gfx-win-wb-count) 3)
                     (= (gfx-win-wb-addr 0) #x345000)
                     (= (gfx-win-wb-size 0) #x400)
                     (= (gfx-win-wb-off 0) w-off)
                     (= (gfx-win-wb-addr 1) #x345100)
                     (= (gfx-win-wb-size 1) #x800)
                     (/= (gfx-win-wb-off 1) w-off)
                     (= (gfx-win-wb-addr 2) #x345000)
                     (= (gfx-win-wb-size 2) #x200)
                     (= (gfx-win-wb-off 2) w-off))
          (error "dx12_compute_win: (9d) bad wb table count=~D [0]=(~X +~X @~X) [1]=(~X +~X @~X) [2]=(~X +~X @~X)"
                 (gfx-win-wb-count)
                 (gfx-win-wb-addr 0) (gfx-win-wb-size 0) (gfx-win-wb-off 0)
                 (if (> (gfx-win-wb-count) 1) (gfx-win-wb-addr 1) 0)
                 (if (> (gfx-win-wb-count) 1) (gfx-win-wb-size 1) 0)
                 (if (> (gfx-win-wb-count) 1) (gfx-win-wb-off 1) 0)
                 (if (> (gfx-win-wb-count) 2) (gfx-win-wb-addr 2) 0)
                 (if (> (gfx-win-wb-count) 2) (gfx-win-wb-size 2) 0)
                 (if (> (gfx-win-wb-count) 2) (gfx-win-wb-off 2) 0)))
        (let ((n-off (gfx-win-wb-off 1)))
          (unless (= (gfx-win-wb-locate #x345100 #x100) (+ w-off #x100))
            (error "dx12_compute_win: (9d) locate 345100+100 got ~X, want ~X (R/W)"
                   (gfx-win-wb-locate #x345100 #x100) (+ w-off #x100)))
          (unless (= (gfx-win-wb-locate #x345200 #x100) (+ n-off #x100))
            (error "dx12_compute_win: (9d) locate 345200+100 got ~X, want ~X (N)"
                   (gfx-win-wb-locate #x345200 #x100) (+ n-off #x100)))
          (unless (= (gfx-win-wb-locate #x345100 #x200) #xFFFFFFFF)
            (error "dx12_compute_win: (9d) locate 345100+200 straddling R/N got ~X, want FFFFFFFF"
                   (gfx-win-wb-locate #x345100 #x200)))
          ;; Re-recording R when nothing newer overlaps R still deduplicates into entry 2.
          (gfx-win-wb-record #x345000 #x200 w-off)
          (unless (and (= (gfx-win-wb-count) 3)
                       (= (gfx-win-wb-addr 2) #x345000)
                       (= (gfx-win-wb-size 2) #x200)
                       (= (gfx-win-wb-off 2) w-off))
            (error "dx12_compute_win: (9d) repeated R did not dedup into latest entry (count=~D)"
                   (gfx-win-wb-count)))
          ;; Newer entry overlapping W's tail (345300..345400) also blocks in-place reuse of W.
          (gfx-win-wb-reset)
          (gfx-win-wb-record #x345000 #x400 #x700)
          (gfx-win-wb-record #x345300 #x200 #xB00)
          (gfx-win-wb-record #x345000 #x200 #x700)
          (unless (and (= (gfx-win-wb-count) 3)
                       (= (gfx-win-wb-addr 0) #x345000)
                       (= (gfx-win-wb-size 0) #x400)
                       (= (gfx-win-wb-addr 1) #x345300)
                       (= (gfx-win-wb-size 1) #x200)
                       (= (gfx-win-wb-addr 2) #x345000)
                       (= (gfx-win-wb-size 2) #x200)
                       (= (gfx-win-wb-off 2) #x700))
            (error "dx12_compute_win: (9d) tail-overlap on W did not append R (count=~D)"
                   (gfx-win-wb-count)))
          ;; At cap-1 entries (W plus cap-2 others), staging R+N must report capacity full (0) rather than drop R.
          (let ((wcap (+gfx-win-wb-cap+)))
            (gfx-win-wb-reset)
            (gfx-win-wb-record #x345000 #x400 #x700)
            (dotimes (i (- wcap 2))
              (gfx-win-wb-record (+ #x400000 (* i #x1000)) #x100 (+ #x1000 (* i #x100))))
            (gfx-win-reset)
            (gfx-win-add #x345000 #x200)
            (gfx-win-add #x345100 #x800)
            (unless (and (= (present-dx12-stage-ssbos p #x100000000 1) 0)
                         (= (gfx-win-wb-count) (- wcap 1)))
              (error "dx12_compute_win: (9d) cap-1 R+N did not fail cleanly before dropping R (count=~D)"
                     (gfx-win-wb-count))))))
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
      (setq *present-dx12-trace* (list :start))
      (let ((base (present-dx12-flush-win-wb p)))
        (unless (and (= base 0)
                     (= (trace-count "read-ssbo") 0)
                     (= (trace-count "read-ssbo-at") 2)
                     (= (trace-count "wait-last") 1)
                     (= (trace-count "wait") 0)
                     (= (gfx-win-wb-pack-off 0) 0)
                     (= (gfx-win-wb-pack-off 1) 4096))
          (error "dx12_compute_win: sparse packed flush failed (base=~X rs=~D rsa=~D wl=~D w=~D p0=~D p1=~D)"
                 base (trace-count "read-ssbo") (trace-count "read-ssbo-at")
                 (trace-count "wait-last") (trace-count "wait")
                 (gfx-win-wb-pack-off 0) (gfx-win-wb-pack-off 1))))
      ;; Selective sparse-gap range flush
      (gfx-win-wb-reset)
      (gfx-win-wb-record #x700000 2048 #x1000)
      (gfx-win-wb-record #x700400 2048 #x1001000)
      (gfx-win-wb-record #x800000 2048 #x2000000)
      (setq *present-dx12-trace* (list :start))
      (let ((base (present-dx12-flush-win-wb-range p #x700400 2048)))
        (unless (and (= base 0)
                     (= (trace-count "read-ssbo") 0)
                     (= (trace-count "read-ssbo-at") 2)
                     (= (trace-count "wait-last") 1)
                     (= (trace-count "wait") 0)
                     (= (gfx-win-wb-pack-off 0) 0)
                     (= (gfx-win-wb-pack-off 1) 2048))
          (error "dx12_compute_win: sparse packed range flush failed (base=~X rs=~D rsa=~D wl=~D w=~D p0=~D p1=~D)"
                 base (trace-count "read-ssbo") (trace-count "read-ssbo-at")
                 (trace-count "wait-last") (trace-count "wait")
                 (gfx-win-wb-pack-off 0) (gfx-win-wb-pack-off 1))))
      (let ((cnt (gfx-win-wb-extract-range #x700400 2048)))
        (unless (and (= cnt 2) (= (gfx-win-wb-count) 1) (= (gfx-win-wb-addr 0) #x800000))
          (error "dx12_compute_win: sparse packed extract failed (cnt=~D rem=~D)" cnt (gfx-win-wb-count))))
      ;; Pre-validation rejects mid-batch OOB window before recording any read-ssbo-at call
      (gfx-win-wb-reset)
      (gfx-win-wb-record #x900000 4096 #x1000)
      (gfx-win-wb-record #x910000 4096 (- (host-dx12p-ssbo-size) 2048))
      (setq *present-dx12-trace* (list :start))
      (let ((base (present-dx12-flush-win-wb p)))
        (unless (and (= base #xFFFFFFFF)
                     (= (trace-count "read-ssbo") 0)
                     (= (trace-count "read-ssbo-at") 0))
          (error "dx12_compute_win: OOB pre-validation failed (base=~X rs=~D rsa=~D)"
                 base (trace-count "read-ssbo") (trace-count "read-ssbo-at"))))
      (setq *present-dx12-trace* (list :start))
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
      (setq *present-dx12-trace* (list :start))
      (let ((base (present-dx12-flush-win-wb-marked p 10)))
        (unless (and (/= base #xFFFFFFFF) (= (trace-count "wait-last") 1) (= (trace-count "wait") 0))
          (error "dx12_compute_win: marked flush failed (base=~X wl=~D w=~D)"
                 base (trace-count "wait-last") (trace-count "wait"))))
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
      (setq *present-dx12-trace* (list :start))
      (let ((va (present-dx12-stage-cb-gpu p #xA00100 256 256 1)))
        (unless (and (= va (+ #x200000000 #x2000))
                     (= (trace-count "ssbo-gpu-va") 1)
                     (= (trace-count "copy-ssbo-to-cb") 0)
                     (= (+ (trace-count "wait") (trace-count "wait-last")) 0))
          (error "dx12_compute_win: CB direct-bind failed (va=~X ssva=~D cscb=~D w=~D)"
                 va (trace-count "ssbo-gpu-va") (trace-count "copy-ssbo-to-cb")
                 (+ (trace-count "wait") (trace-count "wait-last")))))
      ;; 12b. Compute CB with has-ssbo=1 (allow-direct=0): copies into P.cs_cb_buf (no u1/CBV state hazard), 0 waits
      (setq *present-dx12-trace* (list :start))
      (let ((va (present-dx12-stage-cb-gpu p #xA00100 256 256 0)))
        (unless (and (>= va #x300000000)
                     (= (trace-count "copy-ssbo-to-cb") 1)
                     (= (trace-count "cb-gpu-va") 1)
                     (= (+ (trace-count "wait") (trace-count "wait-last")) 0))
          (error "dx12_compute_win: compute CB cs_cb_buf copy failed (va=~X cscb=~D cbva=~D w=~D)"
                 va (trace-count "copy-ssbo-to-cb") (trace-count "cb-gpu-va")
                 (+ (trace-count "wait") (trace-count "wait-last")))))
      ;; 12c. Partial multi-window overlap [0x9FFF80, 0xA00280) (768 B): copies base + 2 overlapping windows oldest->newest
      (setq *present-dx12-trace* (list :start))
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
                     (= (+ (trace-count "wait") (trace-count "wait-last")) 0))
          (error "dx12_compute_win: partial multi-window CB merge failed (va=~X copies=~S up=~D cbva=~D w=~D)"
                 va copies (trace-count "copy-up-to-cb")
                 (trace-count "cb-gpu-va") (+ (trace-count "wait") (trace-count "wait-last")))))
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
        (setq *present-dx12-trace* (list :start))
        (let ((ok (present-stage-inputs p gv)))
          (unless (and (= ok 1)
                       (>= (gfx-ref gv vertex-buffer 0 address) #x300000000)
                       (>= (trace-count "copy-ssbo-to-cb") 1)
                       (= (trace-count "read-ssbo") 0)
                       (= (+ (trace-count "wait") (trace-count "wait-last")) 0))
            (error "dx12_compute_win: partial-overlap VB GPU-merge failed (ok=~D va=~X cscb=~D rs=~D w=~D)"
                   ok (gfx-ref gv vertex-buffer 0 address)
                   (trace-count "copy-ssbo-to-cb") (trace-count "read-ssbo")
                   (+ (trace-count "wait") (trace-count "wait-last"))))))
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
      (setq *present-dx12-trace* (list :start))
      (multiple-value-bind (lo tail) (present-dx12-enqueue-win-wb-marked p)
        (unless (and (/= lo #xFFFFFFFF) (= tail 2048) (/= (pr-cmd p) 0)
                     (= (trace-count "flush") 0) (= (+ (trace-count "wait") (trace-count "wait-last")) 0))
          (error "dx12_compute_win: dx12 enqueue-win-wb-marked flushed/waited early or bad tail (lo=~X tail=~D cmd=~D f=~D w=~D)"
                 lo tail (pr-cmd p) (trace-count "flush") (+ (trace-count "wait") (trace-count "wait-last"))))
        ;; Enqueue an RT readback at disjoint offset align256(tail) on the active CL, then 1 flush + 1 wait
        (let ((roff (logand (+ tail 255) (lognot 255))))
          (unless (and (= (present-read-rect-enqueue-active p 1 0 0 16 16 roff 4 0) 0)
                       (= (trace-count "flush") 0) (= (+ (trace-count "wait") (trace-count "wait-last")) 0) (/= (pr-cmd p) 0))
            (error "dx12_compute_win: present-read-rect-enqueue-active flushed early (f=~D w=~D)"
                   (trace-count "flush") (+ (trace-count "wait") (trace-count "wait-last"))))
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
      (setq *present-dx12-trace* (list :start))
      (check "cs b0-only dispatch skips extra cbv table"
             (and (= (present-compute-dispatch p cs-h 1 1 1 1 cb-addrs cb-sizes #x100000000 0 0 0) 1)
                  (= (trace-count "bind-cbv-table") 0))
             t)
      (setq *present-dx12-trace* (list :start))
      (let* ((ok (present-compute-dispatch p cs-h 1 1 1 (logior 1 (ash 1 17)) cb-addrs cb-sizes #x100000000 0 0 0))
             (bind (find "bind-cbv-table" *present-dx12-trace* :key (lambda (e) (and (consp e) (car e))) :test #'equal))
             (zva1 (aref *present-cs-cbv-vas* 0)))
        (check "cs b8..b17 dispatch succeeds" ok 1)
        (check "cs b8..b17 binds root param 11 stage 2 count 10" bind '("bind-cbv-table" 11 2 10))
        (setq *present-dx12-trace* (list :start))
        (let* ((up-before (pr-upload p))
               (ok2 (present-compute-dispatch p cs-h 1 1 1 (ash 1 8) cb-addrs cb-sizes #x100000000 0 0 0))
               (bind2 (find "bind-cbv-table" *present-dx12-trace* :key (lambda (e) (and (consp e) (car e))) :test #'equal)))
          (check "cs b8 boundary dispatch succeeds" ok2 1)
          (check "cs b8 boundary binds root param 11 stage 2 count 10" bind2 '("bind-cbv-table" 11 2 10))
          (check "cs second b8..b17 dispatch uses 0 extra upload bytes" (- (pr-upload p) up-before) 0)
          (check "cs second b8..b17 dispatch reuses zero cbv offset" (= (aref *present-cs-cbv-vas* 0) zva1) t)))
      (gfx-win-wb-reset)
      ;; 15. Read-only >16 MiB SSBO allowed up to u1/upload-ring capacity; writable >16 MiB refused cleanly
      (present-frame p)
      (gfx-win-reset)
      (gfx-win-add #x200000 (* 20 1024 1024))
      (unless (= (present-dx12-stage-ssbos p #x8000000000 1) 0)
        (error "dx12_compute_win: writable 20 MiB SSBO should be refused (exceeds 16 MiB WRITEBACK_SIZE)"))
      (gfx-win-reset)
      ;; 16. Read-only compute SSBO caching + range/signal invalidation + written SSBO selective invalidation (silent on pass)
      (let ((orig-gp (symbol-function 'present-guest-put))
            (gp-n 0))
        (unwind-protect
            (progn
              (setf (symbol-function 'present-guest-put)
                    (lambda (at addr bytes) (declare (ignore at addr bytes)) (incf gp-n) 1))
              (gfx-win-wb-reset)
              (present-stage-invalidate)
              (present-cbuf-invalidate)
              (present-frame p)
              ;; Repeat RO dispatch at #xC80000: 1st uploads (gp=1), 2nd reuses cached u1 offset (gp still 1, pros-hits +1)
              (let ((h0 (pros-hits *present-ro-ssbo*)))
                (gfx-win-reset)
                (gfx-win-add #xC80000 4096)
                (unless (= (present-dx12-stage-ssbos p #x100000000 0) 1)
                  (error "dx12_compute_win: (16) RO stage 1 failed"))
                (let ((woff1 (aref *present-ssbo-desc-woff* 0)))
                  (unless (= gp-n 1)
                    (error "dx12_compute_win: (16) RO stage 1 expected gp=1, got ~D" gp-n))
                  (gfx-win-reset)
                  (gfx-win-add #xC80000 4096)
                  (unless (= (present-dx12-stage-ssbos p #x100000000 0) 1)
                    (error "dx12_compute_win: (16) RO stage 2 failed"))
                  (unless (and (= gp-n 1)
                               (= (- (pros-hits *present-ro-ssbo*) h0) 1)
                               (= (aref *present-ssbo-desc-woff* 0) woff1))
                    (error "dx12_compute_win: (16) RO stage 2 did not reuse u1 offset (gp=~D hits=~D w1=~D w2=~D)"
                           gp-n (- (pros-hits *present-ro-ssbo*) h0) woff1 (aref *present-ssbo-desc-woff* 0)))
                  ;; Range invalidation forces fresh upload
                  (present-stage-invalidate-range #xC80200 256)
                  (gfx-win-reset)
                  (gfx-win-add #xC80000 4096)
                  (unless (= (present-dx12-stage-ssbos p #x100000000 0) 1)
                    (error "dx12_compute_win: (16) RO stage 3 failed"))
                  (unless (= gp-n 2)
                    (error "dx12_compute_win: (16) range invalidation did not force re-upload (gp=~D)" gp-n))
                  ;; Signal invalidation forces fresh upload
                  (present-stage-signal)
                  (gfx-win-reset)
                  (gfx-win-add #xC80000 4096)
                  (unless (= (present-dx12-stage-ssbos p #x100000000 0) 1)
                    (error "dx12_compute_win: (16) RO stage 4 failed"))
                  (unless (= gp-n 3)
                    (error "dx12_compute_win: (16) present-stage-signal did not force re-upload (gp=~D)" gp-n))
                  ;; Written SSBO at disjoint VA #xD00000 must preserve cached RO SSBO at #xC80000
                  (gfx-win-reset)
                  (gfx-win-add #xD00000 4096)
                  (unless (= (present-dx12-stage-ssbos p #x100000000 1) 1)
                    (error "dx12_compute_win: (16) disjoint written SSBO failed"))
                  (let ((gp-before gp-n)
                        (h1 (pros-hits *present-ro-ssbo*)))
                    (gfx-win-reset)
                    (gfx-win-add #xC80000 4096)
                    (unless (= (present-dx12-stage-ssbos p #x100000000 0) 1)
                      (error "dx12_compute_win: (16) RO stage 5 after disjoint write failed"))
                    (unless (and (= gp-n gp-before) (= (- (pros-hits *present-ro-ssbo*) h1) 1))
                      (error "dx12_compute_win: (16) disjoint written SSBO wiped unrelated RO cache"))
                    ;; (> sim-next ro-floor) collision: drops RO cache, resets *present-dx12-ro-floor*, budgets ro-hit-words
                    (let* ((max-w (ash (host-dx12p-ssbo-size) -2))
                           (cur-n (gfx-win-wb-next-word))
                           (gp-col gp-n))
                      ;; (a) Fits after adding ro-hit-words: #xC80000 (RO hit, 1024w) + #xD20000 (miss, 2048w) > ro-floor
                      (setq *present-dx12-ro-floor* (+ cur-n 1024))
                      (gfx-win-reset)
                      (gfx-win-add #xC80000 4096)
                      (gfx-win-add #xD20000 8192)
                      (unless (= (present-dx12-stage-ssbos p #x100000000 0) 1)
                        (error "dx12_compute_win: (16) ro-floor reset+restage should succeed"))
                      (unless (= (- gp-n gp-col) 2)
                        (error "dx12_compute_win: (16) ro-floor reset should re-upload both windows (got ~D)" (- gp-n gp-col)))
                      ;; (b) Exceeds max-words once ro-hit-words is added back -> must refuse cleanly (return 0)
                      (gfx-win-wb-reset)
                      (present-ro-ssbo-reset)
                      (gfx-win-reset)
                      (gfx-win-add #xC80000 4096)
                      (unless (= (present-dx12-stage-ssbos p #x100000000 0) 1)
                        (error "dx12_compute_win: (16b) RO re-seed failed"))
                      ;; Leave exactly 2048 words free in u1, with ro-floor tight so sim-next > ro-floor triggers
                      (gfx-win-wb-set-next-word (- max-w 2048))
                      (setq *present-dx12-ro-floor* (- max-w 1024))
                      (gfx-win-reset)
                      (gfx-win-add #xC80000 4096) ; RO hit: 1024w
                      (gfx-win-add #xD60000 8192) ; miss: 2048w -> sim-next=max-w (> ro-floor), sim-next+ro-hit-words > max-w
                      (unless (= (present-dx12-stage-ssbos p #x100000000 0) 0)
                        (error "dx12_compute_win: (16b) ro-floor reset exceeding max-words must return 0"))
                      ;; (c) Overlapping win-written=1 from cached RO (incl. non-4-byte sz=13) invalidates RO + *present-bufcache*
                      (present-frame p)
                      (gfx-win-wb-reset)
                      (present-stage-invalidate)
                      (present-cbuf-invalidate)
                      (let ((bc-at (present-reserve-upload p 64 16 0)))
                        (declare (type u32 bc-at))
                        (when (= bc-at #xFFFFFFFF)
                          (error "dx12_compute_win: (16c) reserve upload for *present-bufcache* failed"))
                        (multiple-value-bind (_o bc-slot) (present-bufcache-lookup p #xD80000 64)
                          (declare (ignore _o))
                          (present-bufcache-store p #xD80000 64 bc-at bc-slot)))
                      (gfx-win-reset)
                      (gfx-win-add #xD80000 4096)
                      (unless (= (present-dx12-stage-ssbos p #x100000000 0) 1)
                        (error "dx12_compute_win: (16c) seed RO failed"))
                      (let ((gp-w gp-n))
                        (gfx-win-reset)
                        (gfx-win-add #xD80000 13)
                        (unless (= (present-dx12-stage-ssbos p #x100000000 1) 1)
                          (error "dx12_compute_win: (16c) overlapping win-written=1 (sz=13) failed"))
                        (unless (= gp-n gp-w)
                          (error "dx12_compute_win: (16c) overlapping win-written=1 should copy from cached RO without guest-put (gp=~D vs ~D)" gp-n gp-w))
                        (multiple-value-bind (ro-chk _s) (present-ro-ssbo-lookup p #xD80000 13 0)
                          (declare (ignore _s))
                          (unless (= ro-chk #xFFFFFFFF)
                            (error "dx12_compute_win: (16c) overlapping win-written=1 did not invalidate RO cache")))
                        (multiple-value-bind (bc-chk _bs) (present-bufcache-lookup p #xD80000 64)
                          (declare (ignore _bs))
                          (unless (= bc-chk #xFFFFFFFF)
                            (error "dx12_compute_win: (16c) overlapping win-written=1 did not invalidate *present-bufcache*"))))
                      ;; (d) Compute-only upload-epoch advance invalidates DX12 RO SSBO cache when present-wpg-tracked-p=0
                      (gfx-win-wb-reset)
                      (present-ro-ssbo-reset)
                      (present-wpg-set-tracked 0)
                      (gfx-win-reset)
                      (gfx-win-add #xDA0000 4096)
                      (unless (= (present-dx12-stage-ssbos p #x100000000 0) 1)
                        (error "dx12_compute_win: (16d) seed RO before epoch advance failed"))
                      (let ((gp-ep gp-n))
                        (setf (pr-uploads p) (wrap 32 (+ (pr-uploads p) 1)))
                        (gfx-win-reset)
                        (gfx-win-add #xDA0000 4096)
                        (unless (= (present-dx12-stage-ssbos p #x100000000 0) 1)
                          (error "dx12_compute_win: (16d) stage after epoch advance failed"))
                        (unless (= (- gp-n gp-ep) 1)
                          (error "dx12_compute_win: (16d) upload-epoch advance did not invalidate RO cache when wpg-tracked=0 (delta=~D)" (- gp-n gp-ep))))
                      ;; (e) present-wpg-tracked-p=1 + present-wpg-mark-range invalidates *present-ro-ssbo*
                      (gfx-win-wb-reset)
                      (present-ro-ssbo-reset)
                      (present-wpg-set-tracked 1)
                      (gfx-win-reset)
                      (gfx-win-add #xDC0000 4096)
                      (unless (= (present-dx12-stage-ssbos p #x100000000 0) 1)
                        (error "dx12_compute_win: (16e) seed RO with wpg-tracked=1 failed"))
                      (present-wpg-mark-range #xDC0100 64)
                      (multiple-value-bind (ro-wpg _s2) (present-ro-ssbo-lookup p #xDC0000 4096 0)
                        (declare (ignore _s2))
                        (present-wpg-set-tracked 0)
                        (unless (= ro-wpg #xFFFFFFFF)
                          (error "dx12_compute_win: (16e) present-wpg-mark-range did not invalidate *present-ro-ssbo*")))
                      ;; (f) Two distinct RO windows hashing to same bucket (30) never collide on ro-slot
                      (gfx-win-wb-reset)
                      (present-ro-ssbo-reset)
                      (gfx-win-reset)
                      (gfx-win-add #xDE0000 4096)
                      (gfx-win-add #xDE1000 4096)
                      (unless (= (present-dx12-stage-ssbos p #x100000000 0) 1)
                        (error "dx12_compute_win: (16f) two RO windows in same dispatch failed"))
                      (multiple-value-bind (o1 _s1) (present-ro-ssbo-lookup p #xDE0000 4096 0)
                        (declare (ignore _s1))
                        (multiple-value-bind (o2 _s2) (present-ro-ssbo-lookup p #xDE1000 4096 0)
                          (declare (ignore _s2))
                          (when (or (= o1 #xFFFFFFFF) (= o2 #xFFFFFFFF) (= o1 o2))
                            (error "dx12_compute_win: (16f) two RO windows collided or missed (o1=~X o2=~X)" o1 o2))))
                      ;; (g) u1 bump-pointer overflow with dead holes compacts live windows via host-dx12p-copy-ssbo (no flush)
                      (gfx-win-wb-reset)
                      (present-ro-ssbo-reset)
                      (let* ((hi-off (* 4 (- max-w 4096)))
                             (hi-off2 (* 4 (- max-w 2048)))
                             (gen0 (gfx-win-wb-gen)))
                        (gfx-win-wb-record #xE00000 4096 hi-off)
                        (gfx-win-wb-record #xE10000 4096 hi-off2)
                        (gfx-win-wb-set-next-word (- max-w 512))
                        (gfx-win-reset)
                        (gfx-win-add #xE20000 4096)
                        (unless (= (present-dx12-stage-ssbos p #x100000000 1) 1)
                          (error "dx12_compute_win: (16g) compaction on u1 overflow failed"))
                        (unless (and (= (gfx-win-wb-off 0) (* 4 448))
                                     (= (gfx-win-wb-off 1) (+ (* 4 448) 4096))
                                     (/= (gfx-win-wb-gen) gen0))
                          (error "dx12_compute_win: (16g) compacted offsets mismatch (~D ~D)"
                                 (gfx-win-wb-off 0) (gfx-win-wb-off 1))))
                      ;; (h) Overlapping gfx-win-wb ranges refuse compaction with 0 GPU copies and 0 state mutations,
                      ;;     and pr-cmd=0 / partial-copy-failure bump gfx-win-wb-gen cleanly
                      (let ((orig-copy (symbol-function 'host-dx12p-copy-ssbo))
                            (copy-calls 0)
                            (fail-on 0))
                        (unwind-protect
                             (progn
                               (setf (symbol-function 'host-dx12p-copy-ssbo)
                                     (lambda (dst src bytes)
                                       (incf copy-calls)
                                       (if (and (> fail-on 0) (= copy-calls fail-on))
                                           0
                                           (funcall orig-copy dst src bytes))))
                               ;; Overlapping ranges: [8192, 12288) and [10240, 14336)
                               (gfx-win-wb-reset)
                               (present-ro-ssbo-reset)
                               (gfx-win-wb-record #xE40000 4096 8192)
                               (gfx-win-wb-record #xE50000 4096 10240)
                               (gfx-win-wb-set-next-word 4096)
                               (let ((gen0 (gfx-win-wb-gen)))
                                 (unless (and (= (present-dx12-compact-ssbo p) 0)
                                              (= copy-calls 0)
                                              (= (gfx-win-wb-off 0) 8192)
                                              (= (gfx-win-wb-off 1) 10240)
                                              (= (gfx-win-wb-next-word) 4096)
                                              (= (gfx-win-wb-gen) gen0))
                                   (error "dx12_compute_win: (16h) overlapping ranges were not refused cleanly (copies=~D)" copy-calls)))
                               ;; pr-cmd=0 guard refuses compaction with 0 copies
                               (let ((saved-cmd (pr-cmd p)))
                                 (unwind-protect
                                      (progn
                                        (setf (pr-cmd p) 0)
                                        (gfx-win-wb-reset)
                                        (gfx-win-wb-record #xE60000 4096 8192)
                                        (unless (and (= (present-dx12-compact-ssbo p) 0)
                                                     (= copy-calls 0)
                                                     (= (gfx-win-wb-off 0) 8192))
                                          (error "dx12_compute_win: (16h) pr-cmd=0 did not refuse compaction")))
                                   (setf (pr-cmd p) saved-cmd)))
                               ;; Partial copy failure mid-loop still bumps gfx-win-wb-gen
                               (gfx-win-wb-reset)
                               (gfx-win-wb-record #xE70000 4096 8192)
                               (gfx-win-wb-record #xE80000 4096 16384)
                               (setq copy-calls 0 fail-on 2)
                               (let ((gen0 (gfx-win-wb-gen)))
                                 (unless (and (= (present-dx12-compact-ssbo p) 0)
                                              (= copy-calls 2)
                                              (= (gfx-win-wb-off 0) (* 4 448))
                                              (= (gfx-win-wb-off 1) 16384)
                                              (/= (gfx-win-wb-gen) gen0))
                                   (error "dx12_compute_win: (16h) partial copy failure did not bump gfx-win-wb-gen"))))
                          (setf (symbol-function 'host-dx12p-copy-ssbo) orig-copy))))))))
          ;; 17. DX12 texture-bind deduplication + invalidation (incl. compute transition) & active CB clamping
          (let ((bind-calls 0)
                (orig-bind (symbol-function 'host-dx12p-bind-textures)))
            (unwind-protect
                 (progn
                   (setf (symbol-function 'host-dx12p-bind-textures)
                         (lambda (mask srvs smps)
                           (declare (ignore mask srvs smps))
                           (incf bind-calls)
                           nil))
                   (present-frame p)
                   (present-units-unbind)
                   (present-units-bind-invalidate)
                   (present-unit-bind 0 101 201)
                   (present-unit-bind 2 102 202)
                   (present-bind-units)
                   (unless (= bind-calls 1)
                     (error "dx12_compute_win: (17a) initial bind-units did not emit (calls=~D)" bind-calls))
                   ;; Identical bindings on same cmd must deduplicate (0 extra host-dx12p-bind-textures calls)
                   (present-bind-units)
                   (unless (= bind-calls 1)
                     (error "dx12_compute_win: (17b) identical bind-units was not deduplicated (calls=~D)" bind-calls))
                   ;; Changing sampler invalidates dedup and re-emits
                   (present-unit-bind 2 102 203)
                   (present-bind-units)
                   (unless (= bind-calls 2)
                     (error "dx12_compute_win: (17c) sampler change did not re-emit (calls=~D)" bind-calls))
                   ;; present-units-bind-invalidate (compute/root-sig transition) forces re-emit
                   (present-units-bind-invalidate)
                   (present-bind-units)
                   (unless (= bind-calls 3)
                     (error "dx12_compute_win: (17d) bind-invalidate did not force re-emit (calls=~D)" bind-calls))
                   ;; present-invalidate-dyn-state (frame-begin/flush) forces re-emit
                   (present-invalidate-dyn-state p)
                   (present-bind-units)
                   (unless (= bind-calls 4)
                     (error "dx12_compute_win: (17e) invalidate-dyn-state did not force re-emit (calls=~D)" bind-calls))
                   ;; present-units-reset invalidates bound-cmd cache so recycled SRV/sampler IDs re-emit
                   (present-units-reset)
                   (present-unit-bind 0 101 201)
                   (present-unit-bind 2 102 203)
                   (present-bind-units)
                   (unless (= bind-calls 5)
                     (error "dx12_compute_win: (17e2) present-units-reset did not force re-emit (calls=~D)" bind-calls))
                   ;; present-srvs-drop invalidates bound-cmd cache so freed/recycled SRV IDs re-emit
                   (present-srvs-drop 1)
                   (present-bind-units)
                   (unless (= bind-calls 6)
                     (error "dx12_compute_win: (17e3) present-srvs-drop did not force re-emit (calls=~D)" bind-calls))
                   ;; Active CB clamping: only active bits in mask0/mask1/gs-mask are clamped, and masks evaluate once
                   (let ((g (make-gfx))
                         (clamp-hits 0)
                         (mask-evals 0))
                     (setf (gfx-ref g constant-buffer 0 address) #x100000
                           (gfx-ref g constant-buffer 0 size) 4096
                           (gfx-ref g constant-buffer 5 address) #x110000
                           (gfx-ref g constant-buffer 5 size) 4096
                           (gfx-ref g constant-buffer 72 address) #x120000
                           (gfx-ref g constant-buffer 72 size) 4096
                           (gfx-ref g constant-buffer 54 address) #x130000
                           (gfx-ref g constant-buffer 54 size) 4096)
                     (labels ((va-ok (a) (/= a 0))
                              (clamp-cb (a sz) (declare (ignore a)) (incf clamp-hits) (min sz 1024)))
                       (present-dx12gfx-bind-constants p g 90 18
                                                       (progn (incf mask-evals) 1)
                                                       (progn (incf mask-evals) 1)
                                                       72 va-ok clamp-cb
                                                       (progn (incf mask-evals) 1) 54))
                     (unless (and (= clamp-hits 3)
                                  (= mask-evals 3)
                                  (= (gfx-ref g constant-buffer 0 size) 1024)
                                  (= (gfx-ref g constant-buffer 72 size) 1024)
                                  (= (gfx-ref g constant-buffer 54 size) 1024)
                                  (= (gfx-ref g constant-buffer 5 size) 4096))
                       (error "dx12_compute_win: (17f) active CB clamp mismatch (hits=~D evals=~D s0=~D s72=~D s54=~D s5=~D)"
                              clamp-hits mask-evals (gfx-ref g constant-buffer 0 size) (gfx-ref g constant-buffer 72 size)
                              (gfx-ref g constant-buffer 54 size) (gfx-ref g constant-buffer 5 size)))))
              (setf (symbol-function 'host-dx12p-bind-textures) orig-bind)
              (present-units-unbind)
              (present-units-bind-invalidate)))
          (unless (assoc "DX12P_TIMELINE_STATS" core::*host-settings* :test #'string=)
            (error "dx12_compute_win: DX12P_TIMELINE_STATS not registered in *host-settings*"))
          ;; 18. present-dx12-tex-cwb-copy: GPU-to-GPU SSBO->texture copy gates & coherence
          (let ((copy-calls 0)
                (last-off 0)
                (last-pitch 0)
                (orig-copy (symbol-function 'host-dx12p-copy-ssbo-to-tex)))
            (unwind-protect
                 (progn
                   (setf (symbol-function 'host-dx12p-copy-ssbo-to-tex)
                         (lambda (img lv ly w h d src-off row-pitch)
                           (declare (ignore img lv ly w h d))
                           (incf copy-calls)
                           (setq last-off src-off last-pitch row-pitch)
                           1))
                   (texcache-reset)
                   (rtcache-reset)
                   (gfx-win-wb-reset)
                   (gfx-win-wb-record #x700000 65536 1024)
                   ;; 18a. 512B-aligned offset + 256B-aligned pitch RGBA8 hit copies directly from P.ssbo_buf
                   (let ((img (present-dx12-tex-cwb-copy p #x700000 1 28 4 64 32 0 0 256 0 8192 1)))
                     (unless (and (/= img 0) (= copy-calls 1) (= last-off 1024) (= last-pitch 256))
                       (error "dx12_compute_win: (18a) exact hit failed (img=~D calls=~D off=~D pitch=~D)"
                              img copy-calls last-off last-pitch)))
                   ;; 18b. Non-512B offset bounces via 512B scratch
                   (gfx-win-wb-reset)
                   (gfx-win-wb-record #x710000 65536 256)
                   (let ((img (present-dx12-tex-cwb-copy
                               p #x710000 1 28 4 64 32 0 0 256
                               0 8192 2)))
                     (unless (and (/= img 0)
                                  (= (logand last-off 511) 0)
                                  (/= last-off 256))
                       (error "dx12_compute_win (18b): ~D ~D"
                              img last-off)))
                   ;; 18c. Unaligned row pitch (not 256B) rejected
                   (gfx-win-wb-reset)
                   (gfx-win-wb-record #x720000 65536 1024)
                   (unless (= (present-dx12-tex-cwb-copy p #x720000 1 28 4 32 32 0 0 128 0 4096 3) 0)
                     (error "dx12_compute_win: (18c) non-256B pitch accepted"))
                   ;; 18d. Combined depth+stencil format (DXGI_FORMAT_D24_UNORM_S8_UINT = 45) rejected
                   (unless (= (present-dx12-tex-cwb-copy p #x720000 1 45 4 64 32 0 0 256 0 8192 4) 0)
                     (error "dx12_compute_win: (18d) depth+stencil format accepted"))
                   ;; 18e. Overlapping dirty RT rejected
                   (rtcache-record 0 11 1 #x720000 64 32 28 1 0 256 0 8192 0)
                   (rtcache-mark-dirty 11)
                   (unless (= (present-dx12-tex-cwb-copy p #x720000 1 28 4 64 32 0 0 256 0 8192 5) 0)
                     (error "dx12_compute_win: (18e) overlapping dirty RT accepted"))
                   ;; 18f. Copy-failure fallback: newly allocated image must NOT be cached and MUST be freed
                   (rtcache-reset)
                   (let ((free-calls 0)
                         (orig-free (symbol-function 'present-dx12-image-free)))
                     (unwind-protect
                          (progn
                            (setf (symbol-function 'host-dx12p-copy-ssbo-to-tex)
                                  (lambda (img lv ly w h d src-off row-pitch)
                                    (declare (ignore img lv ly w h d src-off row-pitch))
                                    0))
                            (setf (symbol-function 'present-dx12-image-free)
                                  (lambda (img)
                                    (declare (ignore img))
                                    (incf free-calls)
                                    nil))
                            (gfx-win-wb-reset)
                            (gfx-win-wb-record #x740000 65536 1024)
                            (unless (= (present-dx12-tex-cwb-copy p #x740000 1 28 4 64 32 0 0 256 0 8192 6) 0)
                              (error "dx12_compute_win: (18f) copy failure did not return 0"))
                            (let ((slot (texcache-find #x740000 1 64 32 1 1 0 0 256 8192)))
                              (unless (and (= (texcache-image slot) 0) (= free-calls 1))
                                (error "dx12_compute_win: (18f) failed copy leaked/cached img (slot-img=~D frees=~D)"
                                       (texcache-image slot) free-calls))))
                       (setf (symbol-function 'present-dx12-image-free) orig-free)))
                   ;; 18g. DX12 CWB copy wmem-watch preservation, same-gen flush skip, post-flush CPU write & diff-gen invalidation
                   (let ((orig-arm (symbol-function 'present-wpg-arm-and-now))
                         (orig-clk (symbol-function 'present-wpg-hw-clock))
                         (orig-span (symbol-function 'present-wpg-guest-dirty-span))
                         (saved-hw (pwpg-hw *present-wpg*))
                         (mock-clk 10)
                         (cpu-write-tok 0))
                     (unwind-protect
                          (progn
                            (setf (pwpg-hw *present-wpg*) 1)
                            (setf (symbol-function 'host-dx12p-copy-ssbo-to-tex)
                                  (lambda (img lv ly w h d src-off row-pitch)
                                    (declare (ignore img lv ly w h d src-off row-pitch))
                                    1)
                                  (symbol-function 'present-wpg-arm-and-now)
                                  (lambda (gva sz)
                                    (declare (ignore gva sz))
                                    (incf mock-clk)
                                    mock-clk)
                                  (symbol-function 'present-wpg-hw-clock)
                                  (lambda () mock-clk)
                                  (symbol-function 'present-wpg-guest-dirty-span)
                                  (lambda (gva sz since)
                                    (if (> cpu-write-tok since)
                                        (values gva (+ gva sz) 1 1)
                                        (values #xFFFFFFFFFFFFFFFF 0 0 1))))
                            (texcache-reset)
                            (rtcache-reset)
                            (gfx-win-wb-reset)
                            (gfx-win-wb-record #x760000 65536 1024)
                            (let* ((wgen (gfx-win-wb-write-gen))
                                   (img (present-dx12-tex-cwb-copy p #x760000 1 28 4 64 32 0 0 256 0 8192 7))
                                   (slot (texcache-find #x760000 1 64 32 1 1 0 0 256 8192)))
                              (unless (and (/= img 0)
                                           (> (texcache-watch-seen slot) 0)
                                           (= (texcache-cwb-gen slot) wgen))
                                (error "dx12_compute_win: (18g-a) CWB copy did not arm watch/cwb-gen (img=~D ws=~D cg=~D wg=~D)"
                                       img (texcache-watch-seen slot) (texcache-cwb-gen slot) wgen))
                              ;; Same-gen CWB flush skips dirty-mark, preserves valid=1, and re-arms wmem-watch
                              (gfx-win-wb-reset)
                              (incf mock-clk)
                              (setq cpu-write-tok mock-clk)
                              (texcache-mark-dirty-range #x760000 65536 nil (gfx-win-wb-write-gen))
                              (unless (and (= (texcache-valid slot) 1)
                                           (>= (texcache-dirty-lo slot) (texcache-dirty-hi slot))
                                           (= (texcache-cwb-gen slot) 0)
                                           (> (texcache-watch-seen slot) cpu-write-tok)
                                           (= (texcache-wmem-recheck slot #x760000 8192 8) 1))
                                (error "dx12_compute_win: (18g-b) same-gen CWB flush failed to skip re-upload"))
                              ;; Real CPU write after CWB flush triggers WMEM watch -> dirty + invalidated
                              (incf mock-clk)
                              (setq cpu-write-tok mock-clk
                                    *texcache-fresh* 0)
                              (let ((wres (texcache-wmem-recheck slot #x760000 8192 9)))
                                (unless (and (/= wres 1)
                                             (= *texcache-fresh* 1)
                                             (< (texcache-dirty-lo slot) (texcache-dirty-hi slot)))
                                  (error "dx12_compute_win: (18g-c) post-flush CPU write did not invalidate (wres=~D fresh=~D)"
                                         wres *texcache-fresh*)))
                              ;; Different-gen CWB flush after second compute dispatch DOES invalidate
                              (gfx-win-wb-record #x760000 65536 1024)
                              (present-dx12-tex-cwb-copy p #x760000 1 28 4 64 32 0 0 256 0 8192 10)
                              (gfx-win-wb-note-dispatch 1)
                              (gfx-win-wb-reset)
                              (texcache-mark-dirty-range #x760000 65536 nil (gfx-win-wb-write-gen))
                              (unless (and (= (texcache-valid slot) 0)
                                           (< (texcache-dirty-lo slot) (texcache-dirty-hi slot)))
                                (error "dx12_compute_win: (18g-d) different-gen CWB flush did not invalidate"))))
                       (setf (pwpg-hw *present-wpg*) saved-hw)
                       (setf (symbol-function 'present-wpg-arm-and-now) orig-arm
                             (symbol-function 'present-wpg-hw-clock) orig-clk
                             (symbol-function 'present-wpg-guest-dirty-span) orig-span))))
              (setf (symbol-function 'host-dx12p-copy-ssbo-to-tex) orig-copy)
              (rtcache-reset)
              (texcache-reset)))
          ;; 19. DX12 VB/IB + gfx-win-wb coherency: flush-before-reserve + *dx12-restage* + ssbo-active guard
          (let ((orig-bfr (symbol-function 'present-before-flush-range))
                            (orig-gg (symbol-function 'present-guest-get))
                            (orig-ssbo-va (symbol-function 'host-dx12p-ssbo-gpu-va))
                            (fmt4 (loop for f in *texfmts*
                                        when (and (not (tf-host f)) (member :vertex (tf-usage f))
                                                  (/= (dx12-format-of (tf-code f) :vertex) 0)
                                                  (= (dx12-format-transform (tf-code f) :vertex) 0)
                                                  (= (dx12-vertex-format-align (dx12-format-of (tf-code f) :vertex)) 4))
                                        return (tf-code f)))
                            (bfr-calls 0)
                            (ssbo-va-calls 0))
                        (unless fmt4 (error "dx12_compute_win: (17) no 4-byte-aligned dx12 vertex format"))
                        (unwind-protect
                             (progn
                               (setf (symbol-function 'present-before-flush-range)
                                     (lambda (pp addr bytes)
                                       (declare (ignore addr bytes))
                                       (incf bfr-calls)
                                       (present-flush pp)
                                       (gfx-win-wb-reset)
                                       nil)
                                     (symbol-function 'present-guest-get)
                                     (lambda (addr bytes)
                                       (declare (ignore addr bytes))
                                       1)
                                     (symbol-function 'host-dx12p-ssbo-gpu-va)
                                     (lambda (off)
                                       (incf ssbo-va-calls)
                                       (funcall orig-ssbo-va off)))
                               ;; (17a) vpad VB (stride 6) overlapping gfx-win-wb triggers pre-flush + *dx12-restage*
                               (present-frame p)
                               (gfx-win-wb-reset)
                               (gfx-win-wb-record #xF00000 1024 4096)
                               (let ((g (make-gfx)))
                                 (setf (gfx-ref g draw kind) (gfx-code draw-kind direct)
                                       (gfx-ref g draw count) 4
                                       (gfx-ref g draw instances) 1
                                       (gfx-ref g vertex-binding count) 1
                                       (gfx-ref g vertex-binding 0 stride) 6
                                       (gfx-ref g vertex-buffer 0 address) #xF00000
                                       (gfx-ref g vertex-buffer 0 size) 24
                                       (gfx-ref g vertex-attribute 0 enable) 1
                                       (gfx-ref g vertex-attribute 0 binding) 0
                                       (gfx-ref g vertex-attribute 0 format) fmt4
                                       (gfx-ref g vertex-attribute 0 offset) 0)
                                 (let ((vm (present-translate-vertex-formats g)))
                                   (unless (/= *dx12-vpad-mask* 0)
                                     (error "dx12_compute_win: (17a) expected *dx12-vpad-mask* /= 0"))
                                   (setq bfr-calls 0)
                                   (unless (and (= (present-stage-input-buffers p g vm) 0)
                                                (= bfr-calls 1)
                                                (= *dx12-restage* 1))
                                     (error "dx12_compute_win: (17a) vpad did not pre-flush + restage (bfr=~D restage=~D)"
                                            bfr-calls *dx12-restage*))
                                   (present-frame p)
                                   (unless (= (present-stage-input-buffers p g vm) 1)
                                     (error "dx12_compute_win: (17a) vpad retry failed"))))
                               ;; (17b) vrepack VB (misaligned offset 2 on 4B-aligned fmt) overlapping gfx-win-wb triggers pre-flush + restage
                               (present-frame p)
                               (gfx-win-wb-reset)
                               (gfx-win-wb-record #xF10000 1024 4096)
                               (let ((g (make-gfx)))
                                 (setf (gfx-ref g draw kind) (gfx-code draw-kind direct)
                                       (gfx-ref g draw count) 4
                                       (gfx-ref g draw instances) 1
                                       (gfx-ref g vertex-binding count) 1
                                       (gfx-ref g vertex-binding 0 stride) 12
                                       (gfx-ref g vertex-buffer 0 address) #xF10000
                                       (gfx-ref g vertex-buffer 0 size) 48
                                       (gfx-ref g vertex-attribute 0 enable) 1
                                       (gfx-ref g vertex-attribute 0 binding) 0
                                       (gfx-ref g vertex-attribute 0 format) fmt4
                                       (gfx-ref g vertex-attribute 0 offset) 2)
                                 (let ((vm (present-translate-vertex-formats g)))
                                   (unless (> *dx12-vrepack-count* 0)
                                     (error "dx12_compute_win: (17b) expected *dx12-vrepack-count* > 0"))
                                   (setq bfr-calls 0)
                                   (unless (and (= (present-stage-input-buffers p g vm) 0)
                                                (= bfr-calls 1)
                                                (= *dx12-restage* 1))
                                     (error "dx12_compute_win: (17b) vrepack did not pre-flush + restage (bfr=~D restage=~D)"
                                            bfr-calls *dx12-restage*))
                                   (present-frame p)
                                   (unless (= (present-stage-input-buffers p g vm) 1)
                                     (error "dx12_compute_win: (17b) vrepack retry failed"))))
                               ;; (17c) partial-overlap VB > cs_cb_size triggers pre-flush + restage instead of stale CPU RAM
                               (present-frame p)
                               (gfx-win-wb-reset)
                               (let* ((big-sz (+ (host-dx12p-cs-cb-size) 4096))
                                      (g (make-gfx)))
                                 (gfx-win-wb-record #xF20000 4096 4096)
                                 (setf (gfx-ref g draw kind) (gfx-code draw-kind direct)
                                       (gfx-ref g draw count) (floor big-sz 16)
                                       (gfx-ref g draw instances) 1
                                       (gfx-ref g vertex-binding count) 1
                                       (gfx-ref g vertex-binding 0 stride) 16
                                       (gfx-ref g vertex-buffer 0 address) #xF20000
                                       (gfx-ref g vertex-buffer 0 size) big-sz
                                       (gfx-ref g vertex-attribute 0 enable) 1
                                       (gfx-ref g vertex-attribute 0 binding) 0
                                       (gfx-ref g vertex-attribute 0 format) fmt4
                                       (gfx-ref g vertex-attribute 0 offset) 0)
                                 (let ((vm (present-translate-vertex-formats g)))
                                   (setq bfr-calls 0)
                                   (unless (and (= (present-stage-input-buffers p g vm) 0)
                                                (= bfr-calls 1)
                                                (= *dx12-restage* 1))
                                     (error "dx12_compute_win: (17c) big partial-overlap VB did not pre-flush + restage (bfr=~D restage=~D)"
                                            bfr-calls *dx12-restage*))
                                   (present-frame p)
                                   (unless (= (present-stage-input-buffers p g vm) 1)
                                     (error "dx12_compute_win: (17c) big partial-overlap VB retry failed"))))
                               ;; (17d) *present-dx12-ssbo-active* = 1 blocks host-dx12p-ssbo-gpu-va direct-bind on VB
                               (present-frame p)
                               (gfx-win-wb-reset)
                               (gfx-win-wb-record #xF40000 1024 4096)
                               (let ((g (make-gfx)))
                                 (setf (gfx-ref g draw kind) (gfx-code draw-kind direct)
                                       (gfx-ref g draw count) 4
                                       (gfx-ref g draw instances) 1
                                       (gfx-ref g vertex-binding count) 1
                                       (gfx-ref g vertex-binding 0 stride) 16
                                       (gfx-ref g vertex-buffer 0 address) #xF40000
                                       (gfx-ref g vertex-buffer 0 size) 64
                                       (gfx-ref g vertex-attribute 0 enable) 1
                                       (gfx-ref g vertex-attribute 0 binding) 0
                                       (gfx-ref g vertex-attribute 0 format) fmt4
                                       (gfx-ref g vertex-attribute 0 offset) 0)
                                 (let ((vm (present-translate-vertex-formats g)))
                                   (setq ssbo-va-calls 0 *present-dx12-ssbo-active* 1)
                                   (unless (and (= (present-stage-input-buffers p g vm) 1)
                                                (= ssbo-va-calls 0))
                                     (error "dx12_compute_win: (17d) ssbo-active VB called ssbo-gpu-va (~D)" ssbo-va-calls))
                                   (setq *present-dx12-ssbo-active* 0)))
                               ;; (17e) deferred gfx-win-wb commit: staging graphics SSBOs with defer-wb=1 must not
                               ;; self-flush a draw's own overlapping VB before draw execution; committing records wb.
                               (present-frame p)
                               (gfx-win-wb-reset)
                               (gfx-win-reset)
                               (gfx-win-add #xF50000 1024)
                               (unless (= (present-dx12-stage-ssbos p #x10000000000 1 1) 1)
                                 (error "dx12_compute_win: (17e) deferred stage-ssbos failed"))
                               (unless (= (gfx-win-wb-count) 0)
                                 (error "dx12_compute_win: (17e) defer-wb=1 recorded wb prematurely (~D)" (gfx-win-wb-count)))
                               (let ((g (make-gfx)))
                                 (setf (gfx-ref g draw kind) (gfx-code draw-kind direct)
                                       (gfx-ref g draw count) 4
                                       (gfx-ref g draw instances) 1
                                       (gfx-ref g vertex-binding count) 1
                                       (gfx-ref g vertex-binding 0 stride) 16
                                       (gfx-ref g vertex-buffer 0 address) #xF50000
                                       (gfx-ref g vertex-buffer 0 size) 64
                                       (gfx-ref g vertex-attribute 0 enable) 1
                                       (gfx-ref g vertex-attribute 0 binding) 0
                                       (gfx-ref g vertex-attribute 0 format) fmt4
                                       (gfx-ref g vertex-attribute 0 offset) 0)
                                 (let ((vm (present-translate-vertex-formats g)))
                                   (setq bfr-calls 0 *present-dx12-ssbo-active* 1)
                                   (unless (and (= (present-stage-input-buffers p g vm) 1)
                                                (= bfr-calls 0))
                                     (error "dx12_compute_win: (17e) deferred wb self-flushed own VB (bfr=~D)" bfr-calls))
                                   (setq *present-dx12-ssbo-active* 0)))
                               (present-dx12-commit-ssbo-wb)
                               (unless (and (= (gfx-win-wb-count) 1)
                                            (= (gfx-win-wb-overlaps-p #xF50000 64) 1))
                                 (error "dx12_compute_win: (17e) commit-ssbo-wb did not record wb (cnt=~D)" (gfx-win-wb-count)))
                               ;; (17f) graphics SSBOs (defer-wb=1) bypass persistent RO cache so per-draw
                               ;; dynamic buffers never read stale entries, while compute (defer-wb=0) still caches.
                               (present-frame p)
                               (gfx-win-wb-reset)
                               (present-ro-ssbo-reset)
                               (gfx-win-reset)
                               (gfx-win-add #xF60000 256)
                               (unless (= (present-dx12-stage-ssbos p #x10000000000 0 0) 1)
                                 (error "dx12_compute_win: (17f) compute RO stage-ssbos failed"))
                               (let ((ro-off-before (multiple-value-bind (off slot)
                                                        (present-ro-ssbo-lookup p #xF60000 256 0)
                                                      (declare (ignore slot))
                                                      off))
                                     (gp-before gp-n))
                                 (unless (/= ro-off-before #xFFFFFFFF)
                                   (error "dx12_compute_win: (17f) compute RO stage did not populate RO cache"))
                                 ;; Graphics draw (defer-wb=1) on same address must bypass RO cache & bump-upload.
                                 (gfx-win-reset)
                                 (gfx-win-add #xF60000 256)
                                 (unless (= (present-dx12-stage-ssbos p #x10000000000 0 1) 1)
                                   (error "dx12_compute_win: (17f) graphics stage-ssbos on cached addr failed"))
                                 (unless (and (> gp-n gp-before)
                                              (/= (aref *present-ssbo-desc-woff* 0) (ash ro-off-before -2)))
                                   (error "dx12_compute_win: (17f) graphics stage-ssbos reused stale RO cache (gp ~D -> ~D, woff=~D ro=~D)"
                                          gp-before gp-n (aref *present-ssbo-desc-woff* 0) (ash ro-off-before -2)))
                                 ;; Graphics draw (defer-wb=1) on fresh address must not populate RO cache.
                                 (gfx-win-reset)
                                 (gfx-win-add #xF70000 256)
                                 (unless (= (present-dx12-stage-ssbos p #x10000000000 0 1) 1)
                                   (error "dx12_compute_win: (17f) graphics stage-ssbos on fresh addr failed"))
                                 (let ((ro-fresh (multiple-value-bind (off slot)
                                                     (present-ro-ssbo-lookup p #xF70000 256 0)
                                                   (declare (ignore slot))
                                                   off)))
                                   (unless (= ro-fresh #xFFFFFFFF)
                                     (error "dx12_compute_win: (17f) graphics stage-ssbos populated RO cache (off=~D)" ro-fresh)))))
                          (setq *present-dx12-ssbo-active* 0 *dx12-restage* 0)
                          (setf (symbol-function 'present-before-flush-range) orig-bfr
                                (symbol-function 'present-guest-get) orig-gg
                                (symbol-function 'host-dx12p-ssbo-gpu-va) orig-ssbo-va)))
          (setf (symbol-function 'present-guest-put) orig-gp)
          (gfx-win-wb-reset)
          (present-stage-invalidate)
          (present-cbuf-invalidate)

          ;; 19. Regression: present-dx12-flush-win-wb and present-dx12-flush-win-wb-single when (pr-cmd p) = 0
          ;;     Must open a frame before read-ssbo* so present-flush submits and present-wait retires it.
          (present-flush p)
          (unless (= (pr-cmd p) 0)
            (error "dx12_compute_win: (19a) pr-cmd not 0 before idle dense flush-win-wb (~D)" (pr-cmd p)))
          (gfx-win-wb-reset)
          (gfx-win-wb-record #x800000 512 0)
          (setq *present-dx12-trace* (list :start))
          (let ((base (present-dx12-flush-win-wb p 10)))
            (unless (and (= base 0) (= (pr-cmd p) 0))
              (error "dx12_compute_win: (19a) idle dense flush-win-wb failed (base=~X pr-cmd=~D)" base (pr-cmd p)))
            (let* ((ops (remove-if-not #'stringp (mapcar (lambda (e) (and (consp e) (car e)))
                                                         (reverse *present-dx12-trace*))))
                   (p-begin (position "frame-begin" ops :test #'equal))
                   (p-read (position "read-ssbo" ops :test #'equal))
                   (p-flush (position "flush" ops :test #'equal))
                   (p-wait (position "wait-last" ops :test #'equal)))
              (unless (and p-begin p-read p-flush p-wait (< p-begin p-read p-flush p-wait))
                (error "dx12_compute_win: (19a) idle dense flush-win-wb bad order (~S)" ops))))

          (unless (= (pr-cmd p) 0)
            (error "dx12_compute_win: (19b) pr-cmd not 0 before idle sparse flush-win-wb (~D)" (pr-cmd p)))
          (gfx-win-wb-reset)
          (gfx-win-wb-record #x810000 256 0)
          (gfx-win-wb-record #x820000 256 65536)
          (setq *present-dx12-trace* (list :start))
          (let ((base (present-dx12-flush-win-wb p 10)))
            (unless (and (= base 0) (= (pr-cmd p) 0))
              (error "dx12_compute_win: (19b) idle sparse flush-win-wb failed (base=~X pr-cmd=~D)" base (pr-cmd p)))
            (let* ((ops (remove-if-not #'stringp (mapcar (lambda (e) (and (consp e) (car e)))
                                                         (reverse *present-dx12-trace*))))
                   (p-begin (position "frame-begin" ops :test #'equal))
                   (p-read (position "read-ssbo-at" ops :test #'equal))
                   (p-flush (position "flush" ops :test #'equal))
                   (p-wait (position "wait-last" ops :test #'equal)))
              (unless (and p-begin p-read p-flush p-wait (< p-begin p-read p-flush p-wait))
                (error "dx12_compute_win: (19b) idle sparse flush-win-wb bad order (~S)" ops))))

          (unless (= (pr-cmd p) 0)
            (error "dx12_compute_win: (19c) pr-cmd not 0 before idle flush-win-wb-single (~D)" (pr-cmd p)))
          (setq *present-dx12-trace* (list :start))
          (let ((rc (present-dx12-flush-win-wb-single p 0 256 10)))
            (unless (and (= rc 0) (= (pr-cmd p) 0))
              (error "dx12_compute_win: (19c) idle flush-win-wb-single failed (rc=~D pr-cmd=~D)" rc (pr-cmd p)))
            (let* ((ops (remove-if-not #'stringp (mapcar (lambda (e) (and (consp e) (car e)))
                                                         (reverse *present-dx12-trace*))))
                   (p-begin (position "frame-begin" ops :test #'equal))
                   (p-read (position "read-ssbo" ops :test #'equal))
                   (p-flush (position "flush" ops :test #'equal))
                   (p-wait (position "wait-last" ops :test #'equal)))
              (unless (and p-begin p-read p-flush p-wait (< p-begin p-read p-flush p-wait))
                (error "dx12_compute_win: (19c) idle flush-win-wb-single bad order (~S)" ops))))
          (gfx-win-wb-reset))))))

(dx12-compute-win-coherence-perf-main)
