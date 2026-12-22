;;;; gfx_slab_feedback_dma.lisp - Tests for core:gfx staging slabs, DMA continuity,
;;;; preemptive readback policy, and self-sampling feedback pass flag.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun test-assert (cond msg)
  (unless cond
    (error "core_gfx_slab_feedback_dma: ~A" msg)))

;; 1. Epoch-recycled staging slab allocator
(test-assert (= +gfx-slab-default-size+ (* 64 1024 1024)) "default slab size must be 64 MiB")
(test-assert (= +gfx-slab-max+ 8) "default max slab count must be 8")
(test-assert (= +gfx-slab-default-align+ 512) "default slab alignment must be 512 bytes")

(gfx-slab-init 4096 512)
(test-assert (= (gfx-slab-active-count) 0) "fresh pool active count")
(test-assert (= (gfx-slab-in-flight-count) 0) "fresh pool in-flight count")

;; Reject zero and oversized requests without disturbing pool state
(test-assert (null (gfx-slab-alloc 0 1)) "zero-byte alloc must fail")
(test-assert (= (gfx-slab-last-idx) -1) "zero-byte last-idx")
(test-assert (= (gfx-slab-last-off) 0) "zero-byte last-off")
(test-assert (null (gfx-slab-alloc 4097 1)) "oversized alloc must fail")
(test-assert (= (gfx-slab-last-idx) -1) "oversized last-idx")
(test-assert (= (gfx-slab-in-flight-count) 0) "oversized must not allocate a slab")

;; Sequential allocations inside slab 0 with 512-byte alignment
(test-assert (gfx-slab-alloc 100 1) "alloc 1")
(test-assert (and (= (gfx-slab-last-idx) 0) (= (gfx-slab-last-off) 0)) "alloc 1 at slab 0 off 0")
(test-assert (= (gfx-slab-active-count) 1) "active count after alloc 1")
(test-assert (= (gfx-slab-in-flight-count) 1) "in-flight count after alloc 1")

(test-assert (gfx-slab-alloc 300 2) "alloc 2")
(test-assert (and (= (gfx-slab-last-idx) 0) (= (gfx-slab-last-off) 512)) "alloc 2 aligned to 512")

;; Request that overflows slab 0 switches to slab 1 and retires slab 0 (epoch 2)
(test-assert (gfx-slab-alloc 3500 3) "alloc 3 switches to slab 1")
(test-assert (and (= (gfx-slab-last-idx) 1) (= (gfx-slab-last-off) 0)) "alloc 3 at slab 1 off 0")
(test-assert (= (gfx-slab-active-count) 1) "active count still 1")
(test-assert (= (gfx-slab-in-flight-count) 2) "in-flight count is 2")

;; Fill remaining slabs 2..7
(dotimes (k 6)
  (let ((ep (+ 4 k)))
    (test-assert (gfx-slab-alloc 4000 ep) "fill slab")
    (test-assert (and (= (gfx-slab-last-idx) (+ 2 k)) (= (gfx-slab-last-off) 0))
                 "fill slab index and offset")))
(test-assert (= (gfx-slab-in-flight-count) 8) "all 8 slabs in flight")
(test-assert (= (gfx-slab-active-count) 1) "exactly 1 active slab")

;; Pool exhausted: alloc fails and leaves active slab intact
(test-assert (null (gfx-slab-alloc 1024 20)) "exhausted pool must fail")
(test-assert (= (gfx-slab-last-idx) -1) "exhausted last-idx")
(test-assert (= (gfx-slab-last-off) 0) "exhausted last-off")
(test-assert (= (gfx-slab-in-flight-count) 8) "exhausted still has 8 in flight")
(test-assert (= (gfx-slab-active-count) 1) "exhausted preserves active slab")

;; Retire through epoch 4: frees slabs 0 (ep 2), 1 (ep 3), 2 (ep 4) = 3 slabs
(test-assert (= (gfx-slab-retire 4) 3) "retire epoch 4 frees 3 slabs")
(test-assert (= (gfx-slab-in-flight-count) 5) "5 slabs remain in flight")

;; Retiring active slab's epoch must not free the active slab (slab 7, ep 9)
(test-assert (= (gfx-slab-retire 100) 4) "retire epoch 100 frees remaining 4 retired slabs")
(test-assert (= (gfx-slab-in-flight-count) 1) "active slab remains in flight")
(test-assert (= (gfx-slab-active-count) 1) "active slab still active")

;; Next large alloc reuses lowest free slab (0) starting at offset 0
(test-assert (gfx-slab-alloc 2048 101) "reuse slab 0")
(test-assert (and (= (gfx-slab-last-idx) 0) (= (gfx-slab-last-off) 0)) "reused slab 0 at off 0")

;; Reset clears everything
(gfx-slab-reset)
(test-assert (= (gfx-slab-active-count) 0) "reset active count")
(test-assert (= (gfx-slab-in-flight-count) 0) "reset in-flight count")

;; 2. DMA image-to-buffer continuity check (u64 overflow-safe)
(test-assert (gfx-dma-contiguous-p #x10000 #x4000 #x10000 #x4000) "exact match")
(test-assert (gfx-dma-contiguous-p #x10000 #x4000 #x11000 #x1000) "interior subrange")
(test-assert (gfx-dma-contiguous-p #x10000 #x4000 #x10000 #x1) "start boundary")
(test-assert (gfx-dma-contiguous-p #x10000 #x4000 #x13FFF #x1) "end boundary")
(test-assert (null (gfx-dma-contiguous-p #x10000 0 #x10000 1)) "zero buf-size")
(test-assert (null (gfx-dma-contiguous-p #x10000 #x4000 #x10000 0)) "zero req-size")
(test-assert (null (gfx-dma-contiguous-p #x10000 #x4000 #x0FFFF #x1000)) "before base")
(test-assert (null (gfx-dma-contiguous-p #x10000 #x4000 #x12000 #x2001)) "past end")
(test-assert (null (gfx-dma-contiguous-p #xFFFFFFFFFFFFF000 #x2000 #xFFFFFFFFFFFFF000 #x100)) "buf overflow u64")
(test-assert (null (gfx-dma-contiguous-p #xFFFFFFFFFFFFF000 #x0FFF #xFFFFFFFFFFFFFF00 #x200)) "req overflow u64")
(test-assert (gfx-dma-contiguous-p #xFFFFFFFFFFFF0000 #xFFFF #xFFFFFFFFFFFF8000 #x7FFF) "high valid u64")

;; 3. Preemptive async readback policy
(test-assert (gfx-readback-preempt-p 1 1 0) "preempt when read, dirty, not in-flight")
(test-assert (null (gfx-readback-preempt-p 0 1 0)) "no preempt if never read")
(test-assert (null (gfx-readback-preempt-p 1 0 0)) "no preempt if not dirty")
(test-assert (null (gfx-readback-preempt-p 1 1 1)) "no preempt if already in-flight")
(test-assert (null (gfx-readback-preempt-p 0 0 0)) "no preempt when idle")
(test-assert (null (gfx-readback-preempt-p 0 0 1)) "no preempt when only in-flight")
(test-assert (null (gfx-readback-preempt-p 0 1 1)) "no preempt when dirty+in-flight")
(test-assert (null (gfx-readback-preempt-p 1 0 1)) "no preempt when read+in-flight")

;; 4. Abstract self-sampling feedback pass flag
(test-assert (= +gfx-pass-flag-self-sampling-feedback+ 1) "feedback flag bit")
(test-assert (null (gfx-pass-feedback-loop-p 0)) "flag 0 not feedback")
(test-assert (gfx-pass-feedback-loop-p 1) "flag 1 is feedback")
(test-assert (null (gfx-pass-feedback-loop-p 2)) "flag 2 not feedback")
(test-assert (gfx-pass-feedback-loop-p 3) "flag 3 is feedback")
(test-assert (gfx-pass-needs-feedback-split-p 1 0) "split needed without native feedback")
(test-assert (null (gfx-pass-needs-feedback-split-p 1 1)) "no split with native feedback")
(test-assert (null (gfx-pass-needs-feedback-split-p 0 0)) "no split without feedback flag")
(test-assert (null (gfx-pass-needs-feedback-split-p 0 1)) "no split without feedback flag (native)")

(format t "core_gfx_slab_feedback_dma: ok (slab=64MiBx8@512 dma=u64 readback=preempt feedback=1)~%")
