;;;; pdraw.lisp - unit tests for pdraw.lisp topology/restart/divisor handling and frame.lisp upload auto-flush.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *test-guest* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))

(defun present-guest-get (address bytes)
  (declare (type u64 address) (type u32 bytes))
  (let ((base (logand address #xFFF)))
    (dotimes (k bytes)
      (setf (aref *present-idx-scratch* k) (aref *test-guest* (+ base k)))))
  1)

(defun test-put-guest-u16s (base vals)
  (loop for v in vals for i from 0 do
        (setf (aref *test-guest* (+ base (* 2 i))) (logand v #xFF)
              (aref *test-guest* (+ base (* 2 i) 1)) (logand (ash v -8) #xFF))))

(defun test-put-guest-u32s (base vals)
  (loop for v in vals for i from 0 do
        (dotimes (k 4)
          (setf (aref *test-guest* (+ base (* 4 i) k)) (logand (ash v (* -8 k)) #xFF)))))

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun pdraw-main ()
  (let ((p *present*) (g (make-gfx)))
    ;; 1. Topology mapping for fill vs line polygon mode
    (check "quad-list fill -> triangle-list"
           (present-draw-topology (gfx-code topology quad-list) 0)
           (gfx-code topology triangle-list))
    (check "quad-list line -> line-list"
           (present-draw-topology (gfx-code topology quad-list) 1)
           (gfx-code topology line-list))
    (check "quad-strip line -> line-list"
           (present-draw-topology (gfx-code topology quad-strip) 1)
           (gfx-code topology line-list))
    (check "polygon fill -> triangle-fan"
           (present-draw-topology (gfx-code topology polygon) 0)
           (gfx-code topology triangle-fan))
    (check "polygon line -> line-strip"
           (present-draw-topology (gfx-code topology polygon) 1)
           (gfx-code topology line-strip))

    ;; Setup upload space for expansion tests
    (present-open 64 64 0)
    (present-frame p)

    ;; 2. Quad-list & quad-strip line-mode perimeter expansion (8 u32 indices per quad, no diagonals)
    (setf (pr-upload p) 0)
    (let ((at (present-draw-expand-quad-lines p g 0 0 4 4 10)))
      (check "quad-list line alloc" (not (= at #xFFFFFFFF)) t)
      (check "quad-list line count" *present-draw-idx-count* 8)
      (check "quad-list line type u32" *present-draw-idx-type* (gfx-code index-type uint32))
      (check "quad-list line bytes" (- (pr-upload p) at) 32))
    (setf (pr-upload p) 0)
    (let ((at (present-draw-expand-quad-lines p g 1 0 4 6 20)))
      (check "quad-strip 2 quads line count" *present-draw-idx-count* 16)
      (check "quad-strip 2 quads line bytes" (- (pr-upload p) at) 64))

    ;; 3. Polygon line-mode expansion (closed outline, min-run=3)
    (setf (pr-upload p) 0)
    (let ((at (present-draw-expand-lineloop p g 0 4 4 5 3)))
      (check "polygon line alloc" (not (= at #xFFFFFFFF)) t)
      (check "polygon line count" *present-draw-idx-count* 5))
    (check "polygon < 3 vertices is empty"
           (present-draw-expand-lineloop p g 0 4 2 0 3) #xFFFFFFFE)

    ;; 4. Non-standard primitive restart index remapping via present-draw-indices (u16 -> u32 and u32 -> u32)
    (setf (pr-upload p) 0
          (gfx-ref g primitive topology) (gfx-code topology triangle-strip)
          (gfx-ref g primitive restart) 1
          (gfx-ref g primitive restart-index) 8
          (gfx-ref g index address) #x1000
          (gfx-ref g index size) 64
          (gfx-ref g index type) (gfx-code index-type uint16)
          (gfx-ref g draw count) 8
          (gfx-ref g draw first) 0)
    (test-put-guest-u16s 0 '(0 1 2 8 3 4 5 #xFFFF))
    (let ((at (present-draw-indices p g 1)))
      (check "u16 custom restart alloc" (not (= at #xFFFFFFFF)) t)
      (check "u16 custom restart widened to u32" *present-draw-idx-type* (gfx-code index-type uint32))
      (check "u16 custom restart count" *present-draw-idx-count* 8)
      (check "u16 custom restart bytes" (- (pr-upload p) at) 32))

    (setf (pr-upload p) 0
          (gfx-ref g index type) (gfx-code index-type uint32)
          (gfx-ref g draw count) 6)
    (test-put-guest-u32s 0 '(0 1 2 8 3 4))
    (let ((at (present-draw-indices p g 1)))
      (check "u32 custom restart alloc" (not (= at #xFFFFFFFF)) t)
      (check "u32 custom restart type u32" *present-draw-idx-type* (gfx-code index-type uint32))
      (check "u32 custom restart count" *present-draw-idx-count* 6))

    ;; 5. Per-instance vertex attribute divisor emulation (divisor=3 and divisor=0)
    (setf (pr-upload p) 0
          (gfx-ref g draw instances) 9
          (gfx-ref g draw first-instance) 0
          (gfx-ref g vertex-binding count) 1
          (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate instance)
          (gfx-ref g vertex-binding 0 divisor) 3
          (gfx-ref g vertex-binding 0 stride) 16
          (gfx-ref g vertex-buffer 0 address) 64
          (gfx-ref g vertex-buffer 0 size) 64
          (gfx-ref g vertex-buffer 0 buffer) 0
          (gfx-ref g vertex-buffer 0 offset) 0)
    (test-put-guest-u32s 64 '(10 20 30 40 50 60 70 80 90 100 110 120))
    (present-draw-expand-divisors p g)
    (check "divisor=3 staged buffer" (not (= (gfx-ref g vertex-buffer 0 buffer) 0)) t)
    (check "divisor=3 expanded bytes" (- (pr-upload p) (gfx-ref g vertex-buffer 0 offset)) 144)

    (setf (pr-upload p) 0
          (gfx-ref g draw instances) 1
          (gfx-ref g draw first-instance) 3
          (gfx-ref g vertex-binding 0 divisor) 3
          (gfx-ref g vertex-buffer 0 buffer) 0
          (gfx-ref g vertex-buffer 0 offset) 0)
    (present-draw-expand-divisors p g)
    (check "divisor=3 first-instance=3 staged buffer" (not (= (gfx-ref g vertex-buffer 0 buffer) 0)) t)
    (check "divisor=3 first-instance=3 expanded bytes" (- (pr-upload p) (gfx-ref g vertex-buffer 0 offset)) 64)

    (setf (pr-upload p) 0
          (gfx-ref g draw instances) 4
          (gfx-ref g draw first-instance) 0
          (gfx-ref g vertex-binding 0 divisor) 0
          (gfx-ref g vertex-buffer 0 buffer) 0
          (gfx-ref g vertex-buffer 0 offset) 0)
    (present-draw-expand-divisors p g)
    (check "divisor=0 staged buffer" (not (= (gfx-ref g vertex-buffer 0 buffer) 0)) t)
    (check "divisor=0 expanded bytes" (- (pr-upload p) (gfx-ref g vertex-buffer 0 offset)) 64)

    ;; 6. Upload headroom auto-flush in present-frame
    (let ((gen-before (pr-uploads p)))
      (setf (pr-upload p) (- (pr-upload-limit p) 4096))
      (present-frame p)
      (check "present-frame auto-flushes near upload limit"
             (and (> (pr-uploads p) gen-before) (< (pr-upload p) (pr-upload-limit p)))
             t))

    (present-close))
  nil)

(pdraw-main)
