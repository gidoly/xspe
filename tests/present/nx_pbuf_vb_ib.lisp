;;;; nx_pbuf_vb_ib.lisp - Switch VB/IB persistent dirty-page buffer cache regression test (Issue #6098).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies PRESENT-STAGE-VERTICES (input.lisp) and PRESENT-DRAW-INDICES (pdraw.lisp) with the
;;;; Switch pbufcache configuration (256 entries, 256-byte threshold): cache hits across draws and
;;;; upload-ring wraps, 4 KiB dirty-page sub-range patching on guest CPU write, range invalidation
;;;; on DMA/GPU writeback, gfx-win-wb overlap refusal, and sub-threshold Tier-0 fallback.

(in-package :present)

(defparameter *t-puts* 0)
(defparameter *t-put-bytes* 0)
(defparameter *t-pbuf-next* #x7000)
(defparameter *t-allocs* 0)
(defparameter *t-frees* 0)
(defparameter *t-patches* 0)
(defparameter *t-last-dst* 0)
(defparameter *t-last-len* 0)

(defun present-guest-put (at address bytes)
  (declare (type u32 at bytes) (type u64 address) (ignorable at))
  (setq *t-puts* (+ *t-puts* 1)
        *t-put-bytes* (+ *t-put-bytes* bytes))
  (if (and (/= address 0) (> bytes 0)) 1 0))

(defun present-pbuf-supported-p () 1)

(defun present-pbuf-alloc (bytes)
  (declare (type u32 bytes))
  (when (= bytes 0) (return-from present-pbuf-alloc 0))
  (setq *t-allocs* (+ *t-allocs* 1)
        *t-pbuf-next* (+ *t-pbuf-next* #x10))
  *t-pbuf-next*)

(defun present-pbuf-free (handle)
  (declare (type u64 handle))
  (when (/= handle 0)
    (setq *t-frees* (+ *t-frees* 1)))
  nil)

(defun present-pbuf-patch (handle dst-off upload-off bytes)
  (declare (type u64 handle) (type u32 dst-off upload-off bytes) (ignorable upload-off))
  (when (or (= handle 0) (= bytes 0))
    (return-from present-pbuf-patch 0))
  (setq *t-patches* (+ *t-patches* 1)
        *t-last-dst* dst-off
        *t-last-len* bytes)
  1)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun make-test-gfx (vb-addr vb-size ib-addr ib-count)
  (let ((g (make-gfx)))
    (setf (gfx-ref g primitive topology) (gfx-code topology triangle-list)
          (gfx-ref g primitive restart) 0
          (gfx-ref g draw kind) (gfx-code draw-kind indexed)
          (gfx-ref g draw count) ib-count
          (gfx-ref g draw first) 0
          (gfx-ref g draw instances) 1
          (gfx-ref g draw first-instance) 0
          (gfx-ref g index address) ib-addr
          (gfx-ref g index size) (* ib-count 4)
          (gfx-ref g index type) (gfx-code index-type uint32)
          (gfx-ref g vertex-binding count) 1
          (gfx-ref g vertex-binding 0 stride) 16
          (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate vertex)
          (gfx-ref g vertex-binding 0 divisor) 1
          (gfx-ref g vertex-buffer 0 address) vb-addr
          (gfx-ref g vertex-buffer 0 size) vb-size
          (gfx-ref g vertex-attribute 0 enable) 1
          (gfx-ref g vertex-attribute 0 binding) 0
          (gfx-ref g vertex-attribute 0 offset) 0)
    g))

(let* ((p *present*)
       (pb *present-pbufcache*)
       (vb-addr #x80000000)
       (vb-size 8192)
       (ib-addr #x80100000)
       (ib-count 512) ; 2048 bytes (u32)
       (g (make-test-gfx vb-addr vb-size ib-addr ib-count)))
  ;; Initialize presenter upload ring & Switch pbufcache parameters (256 entries, 256-byte least)
  (present-open 64 64 0)
  (present-frame p)
  (present-reset-caches)
  (setf (aref (pr-upload-buffers p) 0) #x1000)
  (present-wpg-set-tracked 1)
  (present-wpg-reset)
  (present-pbufcache-open 256 256)
  (gfx-win-wb-reset)

  ;; 1. Draw 1: cold miss -> stages & promotes both VB and IB into persistent buffers
  (let ((iat1 (present-draw-indices p g 1 0))
        (ib1 *present-draw-idx-buf*))
    (present-stage-vertices p g 1)
    (let ((vb1 (gfx-ref g vertex-buffer 0 buffer)))
      (check "draw1 promotes VB+IB" (list (/= iat1 #xFFFFFFFF) (/= ib1 0) (/= vb1 0) (/= ib1 vb1)
                                          (pbc1-active pb) (pbc1-promotes pb))
             '(t t t t 2 2))
      (check "draw1 staged 2 buffers" *t-puts* 2)

      ;; 2. Draw 2 (same frame): both VB and IB hit persistent cache with zero guest copies
      (let ((iat2 (present-draw-indices p g 1 0))
            (ib2 *present-draw-idx-buf*))
        (present-stage-vertices p g 1)
        (let ((vb2 (gfx-ref g vertex-buffer 0 buffer)))
          (check "draw2 hits VB+IB" (list (/= iat2 #xFFFFFFFF) (= ib2 ib1) (= vb2 vb1)
                                          (pbc1-hits pb) *t-puts*)
                 '(t t t 2 2))))

      ;; 3. Upload-ring wrap: Tier-0 resets, persistent VB+IB survive with zero copies
      (present-bufcache-reset-ring)
      (setf (pr-uploads p) (+ (pr-uploads p) 1)
            (pr-upload p) 0)
      (let ((iat3 (present-draw-indices p g 1 0))
            (ib3 *present-draw-idx-buf*))
        (present-stage-vertices p g 1)
        (let ((vb3 (gfx-ref g vertex-buffer 0 buffer)))
          (check "ring wrap survives VB+IB" (list (/= iat3 #xFFFFFFFF) (= ib3 ib1) (= vb3 vb1)
                                                  (pbc1-ring-survivals pb) *t-puts*)
                 '(t t t 2 2))))

      ;; 4. Guest CPU write to page 1 of VB (offset 4096..8192): patches only 4096 bytes
      (present-wpg-mark-range (+ vb-addr 4096) 64)
      (let ((puts-before *t-puts*)
            (bytes-before *t-put-bytes*))
        (present-stage-vertices p g 1)
        (let ((vb4 (gfx-ref g vertex-buffer 0 buffer)))
          (check "guest write patches dirty VB page"
                 (list (= vb4 vb1) (pbc1-patches pb) (- *t-puts* puts-before)
                       (- *t-put-bytes* bytes-before) *t-last-dst* *t-last-len*
                       (pbc1-saved-bytes pb))
                 '(t 1 1 4096 4096 4096 4096))))

      ;; 5. GPU writeback / DMA range invalidation on IB: IB dropped & re-promoted, VB still hits
      (present-stage-invalidate-range ib-addr 2048)
      (check "DMA/WB invalidates IB only" (list (pbc1-active pb) (pbc1-invalidated pb)) '(1 1))
      (let ((hits-before (pbc1-hits pb))
            (iat5 (present-draw-indices p g 1 0))
            (ib5 *present-draw-idx-buf*))
        (present-stage-vertices p g 1)
        (let ((vb5 (gfx-ref g vertex-buffer 0 buffer)))
          (check "draw5 re-promotes IB, VB hits"
                 (list (/= iat5 #xFFFFFFFF) (/= ib5 0) (/= ib5 ib1) (= vb5 vb1)
                       (- (pbc1-hits pb) hits-before) (pbc1-active pb))
                 '(t t t t 1 2))))

      ;; 6. Active GPU writeback window overlapping VB: refuses pbufcache lookup, uses upload ring
      (gfx-win-wb-record vb-addr vb-size 0)
      (let ((hits-before (pbc1-hits pb)))
        (present-stage-vertices p g 1)
        (let ((vb6 (gfx-ref g vertex-buffer 0 buffer)))
          (check "gfx-win-wb overlap bypasses pbuf"
                 (list (= vb6 #x1000) (= (pbc1-hits pb) hits-before))
                 '(t t))))
      (gfx-win-wb-reset)

      ;; 7. Sub-threshold VB (64 bytes < 256): stays in Tier-0 upload ring, not promoted
      (let ((g-small (make-test-gfx #x80200000 64 ib-addr ib-count))
            (promotes-before (pbc1-promotes pb)))
        (present-stage-vertices p g-small 1)
        (check "sub-threshold VB stays in ring"
               (list (= (gfx-ref g-small vertex-buffer 0 buffer) #x1000)
                     (= (pbc1-promotes pb) promotes-before))
               '(t t))))))

(present-pbufcache-reset)
(format t "ALL PASS~%")
