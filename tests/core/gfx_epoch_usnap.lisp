;;;; gfx_epoch_usnap.lisp - unit tests for src/core/gfx/epoch.lisp and src/core/gfx/usnap.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun gxt-assert (cond msg &rest args)
  (unless cond
    (error "gfx_epoch_usnap test failed: ~?" msg args)))

;;; ============================================================================
;;; 1. Per-resource-range submission-epoch hazard tracker (epoch.lisp)
;;; ============================================================================

;; 1a. Reset, monotonic advance, zero-size ranges, disjoint isolation
(gfx-epoch-reset)
(gxt-assert (= (gfx-epoch-count) 0) "expected 0 ranges after reset")
(let ((e1 (gfx-epoch-advance))
      (e2 (gfx-epoch-advance))
      (e3 (gfx-epoch-advance)))
  (gxt-assert (and (= e1 1) (= e2 2) (= e3 3)) "advance not monotonic: ~a ~a ~a" e1 e2 e3)
  ;; Zero-size ranges are ignored and never require waits.
  (gfx-epoch-record-write #x1000 0 e1)
  (gfx-epoch-record-read #x1000 0 e2)
  (gxt-assert (= (gfx-epoch-count) 0) "zero-size range should not be tracked")
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-read #x1000 0) 0) "zero-size read wait != 0")
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-write #x1000 0) 0) "zero-size write wait != 0")
  ;; Record GPU write on [0x1000, 0x2000) @ e1, GPU read on [0x4000, 0x5000) @ e2.
  (gfx-epoch-record-write #x1000 #x1000 e1)
  (gfx-epoch-record-read #x4000 #x1000 e2)
  (gxt-assert (= (gfx-epoch-count) 2) "expected 2 tracked ranges, got ~a" (gfx-epoch-count))
  ;; Disjoint range needs no wait.
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-read #x2000 #x2000) 0) "disjoint read should be 0")
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-write #x2000 #x2000) 0) "disjoint write should be 0")
  ;; CPU read vs GPU write -> exact e1; CPU read vs GPU read-only -> 0.
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-read #x1000 #x100) e1) "cpu-read vs gpu-write != e1")
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-read #x4000 #x100) 0) "cpu-read vs gpu-read should be 0")
  ;; CPU write vs GPU write -> e1; CPU write vs GPU read -> e2.
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-write #x1800 #x100) e1) "cpu-write vs gpu-write != e1")
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-write #x4800 #x100) e2) "cpu-write vs gpu-read != e2")
  ;; Span covering both -> max(e1, e2) for write, e1 for read.
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-read #x1000 #x4000) e1) "span read != e1")
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-write #x1000 #x4000) e2) "span write != e2"))

;; 1b. Overlapping ranges with distinct epochs & exact max wait queries
(gfx-epoch-reset)
(let ((e1 (gfx-epoch-advance))
      (e2 (gfx-epoch-advance))
      (e3 (gfx-epoch-advance)))
  (gfx-epoch-record-write #x1000 #x2000 e1) ; [0x1000, 0x3000) w=1
  (gfx-epoch-record-write #x2000 #x2000 e2) ; [0x2000, 0x4000) w=2
  (gfx-epoch-record-read  #x2800 #x1000 e3) ; [0x2800, 0x3800) r=3
  ;; Sub-range [0x1000, 0x2000) only touches e1, NOT e2 or e3.
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-read #x1000 #x1000) e1) "left subrange read != e1")
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-write #x1000 #x1000) e1) "left subrange write != e1")
  ;; Overlap [0x2000, 0x2800) touches e1 and e2 -> exact max = e2.
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-read #x2000 #x800) e2) "mid subrange read != e2")
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-write #x2000 #x800) e2) "mid subrange write != e2")
  ;; Overlap [0x2800, 0x3000) touches e1(w), e2(w), e3(r) -> read waits e2, write waits e3.
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-read #x2800 #x800) e2) "hot subrange read != e2")
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-write #x2800 #x800) e3) "hot subrange write != e3")
  ;; Partial retirement: completing e1 leaves e2 and e3 active and frees e1's slot.
  (gfx-epoch-complete e1)
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-read #x1000 #x1000) 0) "retired left subrange read != 0")
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-read #x2000 #x800) e2) "active mid subrange read != e2")
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-write #x2800 #x800) e3) "active hot subrange write != e3")
  (gxt-assert (= (gfx-epoch-count) 2) "expected 2 live entries after retiring e1, got ~a" (gfx-epoch-count))
  ;; Complete e2: write-wait on [0x2000, 0x2800) becomes 0, [0x2800, 0x3000) still waits e3 for write.
  (gfx-epoch-complete e2)
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-read #x2800 #x800) 0) "read wait after e2 != 0")
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-write #x2800 #x800) e3) "write wait after e2 != e3")
  ;; Complete e3: all retired and compacted to 0.
  (gfx-epoch-complete e3)
  (gxt-assert (= (gfx-epoch-count) 0) "expected 0 entries after retiring all"))

;; 1c. Exact-match merging & identical-epoch overlap coalescing
(gfx-epoch-reset)
(let ((e1 (gfx-epoch-advance))
      (e2 (gfx-epoch-advance)))
  (gfx-epoch-record-write #x8000 #x1000 e1)
  (gfx-epoch-record-read  #x8000 #x1000 e2)
  (gxt-assert (= (gfx-epoch-count) 1) "exact match should merge in place")
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-read #x8000 #x1000) e1) "merged read != e1")
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-write #x8000 #x1000) e2) "merged write != e2")
  ;; Same-epoch overlapping writes union into a single entry.
  (gfx-epoch-record-write #x10000 #x1000 e1)
  (gfx-epoch-record-write #x10800 #x1000 e1)
  (gxt-assert (= (gfx-epoch-count) 2) "same-epoch overlap should coalesce, got ~a" (gfx-epoch-count))
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-read #x11700 #x100) e1) "coalesced tail wait != e1"))

;; 1d. Overflow watermark safety (> 256 distinct unretired ranges)
(gfx-epoch-reset)
(let ((e1 (gfx-epoch-advance)))
  (dotimes (i (+ (+gfx-epoch-max-ranges+) 16))
    (gfx-epoch-record-write (* (1+ i) #x10000) #x100 e1))
  (gxt-assert (= (gxe-overflow-write-epoch *gfx-epoch*) e1) "expected overflow write watermark")
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-read #x99990000 #x100) e1)
              "overflow should conservatively report e1")
  (gfx-epoch-complete e1)
  (gxt-assert (= (gxe-overflow-write-epoch *gfx-epoch*) 0) "overflow watermark should clear on complete")
  (gxt-assert (= (gfx-epoch-count) 0) "expected 0 entries after overflow retire"))

;; 1e. u64 boundary saturation
(gfx-epoch-reset)
(let ((e1 (gfx-epoch-advance))
      (near-max (- #xFFFFFFFFFFFFFFFF #x80)))
  (gfx-epoch-record-write near-max #x200 e1)
  (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-read (- #xFFFFFFFFFFFFFFFF #x10) #x10) e1)
              "u64 saturating range overlap failed"))

;;; ============================================================================
;;; 2. In-pass uniform snapshot ring allocator (usnap.lisp)
;;; ============================================================================

;; 2a. Init, alignment rounding (256B), zero-byte & oversized allocation
(let ((cap (gfx-usnap-init 1024 256)))
  (gxt-assert (= cap 1024) "init cap mismatch: ~a" cap)
  (gxt-assert (= (gxu-align *gfx-usnap*) 256) "init align mismatch")
  ;; Non-power-of-two align rounds up cleanly.
  (let ((r2 (make-gfx-usnap-ring)))
    (gfx-usnap-init 1000 100 r2)
    (gxt-assert (= (gxu-align r2) 128) "expected pow2 align 128, got ~a" (gxu-align r2))
    (gxt-assert (= (gxu-capacity r2) 896) "expected cap floored to 896, got ~a" (gxu-capacity r2)))
  ;; Oversized request fails cleanly.
  (gxt-assert (= (gfx-usnap-alloc 2048) -1) "oversized alloc should return -1")
  ;; 256B alignment check: 1, 255, 256, 17 -> offsets 0, 256, 512, 768
  (gxt-assert (= (gfx-usnap-begin-frame 1) 0) "begin-frame 1 failed")
  (let ((o0 (gfx-usnap-alloc 1))
        (o1 (gfx-usnap-alloc 255))
        (o2 (gfx-usnap-alloc 256))
        (o3 (gfx-usnap-alloc 17)))
    (gxt-assert (and (= o0 0) (= o1 256) (= o2 512) (= o3 768))
                "alignment offsets wrong: ~a ~a ~a ~a" o0 o1 o2 o3)
    ;; Ring is now full (1024 / 1024 used).
    (gxt-assert (= (gfx-usnap-alloc 1) -1) "full ring should return -1")
    (gxt-assert (= (gxu-used *gfx-usnap*) 1024) "used should be 1024"))
  ;; Zero-byte alloc returns current head without failing.
  (gxt-assert (= (gfx-usnap-alloc 0) 0) "zero-byte alloc unexpected offset")
  ;; Retire frame 1 -> ring empties and snaps to 0, allowing full-capacity alloc.
  (gxt-assert (= (gfx-usnap-retire 1) 1) "expected 1 retired slot")
  (gxt-assert (= (gxu-used *gfx-usnap*) 0) "used should be 0 after retire")
  (gxt-assert (= (gfx-usnap-begin-frame 2) 1) "begin-frame 2 failed")
  (gxt-assert (= (gfx-usnap-alloc 1024) 0) "full-capacity alloc after retire failed")
  (gxt-assert (= (gfx-usnap-retire 2) 1) "retire frame 2 failed"))

;; 2b. Wrap-around with end-of-ring padding & unretired-epoch backpressure
(gfx-usnap-init 1024 256)
(gfx-usnap-begin-frame 10)
(gxt-assert (= (gfx-usnap-alloc 512) 0) "f10 alloc 512 failed")        ; head=512, tail=0, used=512
(gfx-usnap-begin-frame 11)
(gxt-assert (= (gfx-usnap-alloc 256) 512) "f11 alloc 256 failed")      ; head=768, tail=0, used=768
;; Cannot wrap while f10 owns [0, 512).
(gxt-assert (= (gfx-usnap-alloc 512) -1) "wrap must fail while f10 unretired")
;; Retire f10 -> frees [0, 512), tail=512, used=256.
(gxt-assert (= (gfx-usnap-retire 10) 1) "retire f10 failed")
(gxt-assert (= (gxu-used *gfx-usnap*) 256) "used after retire f10 != 256")
(gxt-assert (= (gxu-tail *gfx-usnap*) 512) "tail after retire f10 != 512")
;; Now a 512B alloc wraps to 0 (pad=256 + sz=512 = 768 <= free=768).
(gxt-assert (= (gfx-usnap-alloc 512) 0) "wrap alloc 512 failed")
(gxt-assert (= (gxu-wrap-count *gfx-usnap*) 1) "expected wrap-count = 1")
(gxt-assert (= (gxu-used *gfx-usnap*) 1024) "used after wrap != 1024")
;; Any further alloc must fail while f11 owns [512..1024) + [0..512).
(gxt-assert (= (gfx-usnap-alloc 1) -1) "alloc after full wrap must fail")
;; Retire f11 -> exact zero drift.
(gxt-assert (= (gfx-usnap-retire 11) 1) "retire f11 failed")
(gxt-assert (= (gxu-used *gfx-usnap*) 0) "used after retire f11 != 0")
(gxt-assert (= (gxu-slot-count *gfx-usnap*) 0) "slot-count != 0")

;; 2c. Unretired frame-slot ring backpressure (max 8 in-flight slots)
(gfx-usnap-init 4096 256)
(dotimes (i (+gfx-usnap-max-frames+))
  (let ((slot (gfx-usnap-begin-frame (1+ i))))
    (gxt-assert (>= slot 0) "slot ~a should succeed" i)
    (gxt-assert (>= (gfx-usnap-alloc 256) 0) "alloc in slot ~a should succeed" i)))
(gxt-assert (= (gfx-usnap-begin-frame 99) -1) "9th unretired frame slot must return -1")
(gxt-assert (= (gfx-usnap-retire 1) 1) "retire slot 1 failed")
(gxt-assert (>= (gfx-usnap-begin-frame 99) 0) "frame slot should open after retiring 1")
(gfx-usnap-retire 99)
(gxt-assert (= (gxu-used *gfx-usnap*) 0) "used should be 0 after retiring all 9 frames")

;; 2d. Coupled epoch tracker + usnap ring workflow
(gfx-epoch-reset)
(gfx-usnap-init (* 4 1024 1024) 256)
(let ((ep1 (gfx-epoch-advance)))
  (gxt-assert (>= (gfx-usnap-begin-frame ep1) 0) "coupled begin-frame failed")
  (let ((off (gfx-usnap-alloc 300)))
    (gxt-assert (and (= off 0) (= (mod off 256) 0)) "coupled alloc failed: ~a" off)
    (gfx-epoch-record-read (+ #x20000000 off) 300 ep1)
    (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-write #x20000000 300) ep1)
                "coupled cpu-write hazard != ep1")
    (let ((done (gfx-epoch-complete ep1)))
      (gxt-assert (= (gfx-usnap-retire done) 1) "coupled retire failed")
      (gxt-assert (= (gfx-epoch-wait-needed-for-cpu-write #x20000000 300) 0)
                  "coupled cpu-write hazard after complete != 0")
      (gxt-assert (= (gxu-used *gfx-usnap*) 0) "coupled ring not empty after complete"))))

(format t "PASS: gfx_epoch_usnap (epoch tracker + usnap ring)~%")
