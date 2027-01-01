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

(defun present-guest-put (at address bytes)
  (declare (type u32 at bytes) (type u64 address) (ignorable at))
  (if (and (/= address 0) (<= (+ (logand address #xFFF) bytes) (length *test-guest*))) 1 0))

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
      (check "quad-list line alloc" (/= at #xFFFFFFFF) t)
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
      (check "polygon line alloc" (/= at #xFFFFFFFF) t)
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
      (check "u16 custom restart alloc" (/= at #xFFFFFFFF) t)
      (check "u16 custom restart widened to u32" *present-draw-idx-type* (gfx-code index-type uint32))
      (check "u16 custom restart count" *present-draw-idx-count* 8)
      (check "u16 custom restart bytes" (- (pr-upload p) at) 32))

    (setf (pr-upload p) 0
          (gfx-ref g index type) (gfx-code index-type uint32)
          (gfx-ref g draw count) 6)
    (test-put-guest-u32s 0 '(0 1 2 8 3 4))
    (let ((at (present-draw-indices p g 1)))
      (check "u32 custom restart alloc" (/= at #xFFFFFFFF) t)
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
    (check "divisor=3 staged buffer" (/= (gfx-ref g vertex-buffer 0 buffer) 0) t)
    (check "divisor=3 expanded bytes" (- (pr-upload p) (gfx-ref g vertex-buffer 0 offset)) 144)

    (setf (pr-upload p) 0
          (gfx-ref g draw instances) 1
          (gfx-ref g draw first-instance) 3
          (gfx-ref g vertex-binding 0 divisor) 3
          (gfx-ref g vertex-buffer 0 buffer) 0
          (gfx-ref g vertex-buffer 0 offset) 0)
    (present-draw-expand-divisors p g)
    (check "divisor=3 first-instance=3 staged buffer" (/= (gfx-ref g vertex-buffer 0 buffer) 0) t)
    (check "divisor=3 first-instance=3 expanded bytes" (- (pr-upload p) (gfx-ref g vertex-buffer 0 offset)) 64)

    (setf (pr-upload p) 0
          (gfx-ref g draw instances) 4
          (gfx-ref g draw first-instance) 0
          (gfx-ref g vertex-binding 0 divisor) 0
          (gfx-ref g vertex-buffer 0 buffer) 0
          (gfx-ref g vertex-buffer 0 offset) 0)
    (present-draw-expand-divisors p g)
    (check "divisor=0 staged buffer" (/= (gfx-ref g vertex-buffer 0 buffer) 0) t)
    (check "divisor=0 expanded bytes" (- (pr-upload p) (gfx-ref g vertex-buffer 0 offset)) 64)

    ;; 6. Upload headroom auto-flush in present-frame
    (let ((gen-before (pr-uploads p)))
      (setf (pr-upload p) (- (pr-upload-limit p) 4096))
      (present-frame p)
      (check "present-frame auto-flushes near upload limit"
             (and (> (pr-uploads p) gen-before) (< (pr-upload p) (pr-upload-limit p)))
             t))

    ;; 7. Masked clear out-of-room leaves upload offset uncorrupted and present-frame safe from underflow
    (setf (pr-upload p) (- (pr-upload-size p) 64))
    (check "clear-draw out-of-room refuses cleanly"
           (present-clear-draw p g 0 #x5 0 0 (pr-vs p) (pr-fs p) 0 0 0 64 64)
           nil)
    (check "clear-draw out-of-room leaves pr-upload <= pr-upload-size"
           (<= (pr-upload p) (pr-upload-size p))
           t)
    (let ((gen-before (pr-uploads p)))
      (setf (pr-upload p) (+ (pr-upload-limit p) 64))
      (present-frame p)
      (check "present-frame with pr-upload >= limit does not underflow"
             (and (> (pr-uploads p) gen-before) (< (pr-upload p) (pr-upload-limit p)))
             t))

    (present-close)

    ;; 8. Issue #1999 Phase 2 draw bounds, NaN viewport, u64 divisor overflow, and vkCmdBindVertexBuffers2 size
    (let* ((m (isa.vk:make-vk-model))
           (mg (isa.vk:vkm-gfx m)))
      (setq *present-arena* (isa.vk:vkm-arena m)
            isa.vk:*vk-reference-model* m)
      (present-open 64 64 0)
      (present-frame p)
      (flet ((setup-valid-draw ()
               (setf (gfx-ref g viewport count) 1
                     (gfx-ref g viewport 0 x) 0.0
                     (gfx-ref g viewport 0 y) 0.0
                     (gfx-ref g viewport 0 width) 64.0
                     (gfx-ref g viewport 0 height) 64.0
                     (gfx-ref g viewport 0 min-depth) 0.0
                     (gfx-ref g viewport 0 max-depth) 1.0
                     (gfx-ref g scissor count) 1
                     (gfx-ref g scissor 0 x) 0
                     (gfx-ref g scissor 0 y) 0
                     (gfx-ref g scissor 0 width) 64
                     (gfx-ref g scissor 0 height) 64
                     (gfx-ref g pass width) 64
                     (gfx-ref g pass height) 64
                     (gfx-ref g color-target count) 1
                     (gfx-ref g color-target 0 format) #x1F200
                     (gfx-ref g attachment 0 address) #x1000
                     (gfx-ref g blend count) 1
                     (gfx-ref g blend 0 write-enable) 1
                     (gfx-ref g blend 0 write-mask) #xF
                     (gfx-ref g primitive topology) (gfx-code topology triangle-list)
                     (gfx-ref g draw kind) (gfx-code draw-kind direct)
                     (gfx-ref g draw count) 3
                     (gfx-ref g draw first) 0
                     (gfx-ref g draw instances) 1
                     (gfx-ref g draw first-instance) 0
                     (gfx-ref g vertex-binding count) 1
                     (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate vertex)
                     (gfx-ref g vertex-binding 0 divisor) 1
                     (gfx-ref g vertex-binding 0 stride) 16
                     (gfx-ref g vertex-buffer 0 address) 64
                     (gfx-ref g vertex-buffer 0 size) 48
                     (gfx-ref g vertex-buffer 0 buffer) 0
                     (gfx-ref g vertex-buffer 0 offset) 0
                     (gfx-ref g vertex-attribute 0 enable) 1
                     (gfx-ref g vertex-attribute 0 binding) 0
                     (gfx-ref g vertex-attribute 0 offset) 0
                     (gfx-ref g vertex-attribute 0 format) #x1F201)))
        ;; 8a. NaN viewport rejected (reason 1)
        (setup-valid-draw)
        (setf (gfx-ref g viewport 0 min-depth) (bits-f32 #x7FC00000))
        (check "nan viewport refused" (present-draw p g (pr-vs p) (pr-fs p)) 0)
        (check "nan viewport reason 1" *present-draw-why* 1)

        ;; 8b. Invalid index type & 64-bit address wrap rejected (reason 2)
        (setup-valid-draw)
        (setf (gfx-ref g draw kind) (gfx-code draw-kind indexed)
              (gfx-ref g index type) 7)
        (check "invalid index type refused" (present-draw p g (pr-vs p) (pr-fs p)) 0)
        (check "invalid index type reason 2" *present-draw-why* 2)
        (setf (gfx-ref g index type) (gfx-code index-type uint32)
              (gfx-ref g index address) #xFFFFFFFFFFFFFFF0
              (gfx-ref g draw count) 10)
        (check "index span wrap refused" (present-draw p g (pr-vs p) (pr-fs p)) 0)
        (check "index span wrap reason 2" *present-draw-why* 2)

        ;; 8c. Vertex attribute offset + format bytes past staged size succeeds safely (robustBufferAccess)
        (setup-valid-draw)
        (setf (gfx-ref g vertex-buffer 0 size) 16
              (gfx-ref g vertex-attribute 0 offset) 4
              (gfx-ref g draw count) 1)
        (check "attr offset past buffer allowed" (present-draw p g (pr-vs p) (pr-fs p)) 1)

        ;; 8d. Non-indexed draw first vertex past staged size (reason 3)
        (setup-valid-draw)
        (setf (gfx-ref g vertex-buffer 0 size) 32
              (gfx-ref g draw first) 2
              (gfx-ref g draw count) 1)
        (check "non-indexed first past buffer refused" (present-draw p g (pr-vs p) (pr-fs p)) 0)
        (check "non-indexed first past buffer reason 3" *present-draw-why* 3)

        ;; 8e. vertex-binding count > 16 safely clamped & OOB attribute binding refused (reason 3)
        (setup-valid-draw)
        (setf (gfx-ref g vertex-binding count) 99
              (gfx-ref g vertex-attribute 0 binding) 16)
        (check "oob attribute binding refused" (present-draw p g (pr-vs p) (pr-fs p)) 0)
        (check "oob attribute binding reason 3" *present-draw-why* 3)

        ;; 8f. Divisor expansion rejects OOB guest buffer & u64 size wrap (reason 3)
        (setup-valid-draw)
        (setf (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate instance)
              (gfx-ref g vertex-binding 0 divisor) 2
              (gfx-ref g vertex-buffer 0 size) 4)
        (check "divisor small guest buffer refused" (present-draw p g (pr-vs p) (pr-fs p)) 0)
        (check "divisor small guest buffer reason 3" *present-draw-why* 3)
        (check "divisor failure clears staged size" (aref (pr-vb-staged p) 0) 0)

        (setup-valid-draw)
        (setf (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate instance)
              (gfx-ref g vertex-binding 0 divisor) 1
              (gfx-ref g vertex-binding 0 stride) #x10000000
              (gfx-ref g draw instances) #x10000000)
        (present-draw-expand-divisors p g)
        (check "divisor u64 overflow clears vb buffer" (gfx-ref g vertex-buffer 0 buffer) 0)
        (check "divisor u64 overflow clears staged size" (aref (pr-vb-staged p) 0) 0)

        ;; 8g. Valid draw succeeds and binds exact staged vertex byte range on reference model
        (setup-valid-draw)
        (check "valid draw succeeds" (present-draw p g (pr-vs p) (pr-fs p)) 1)
        (check "bound vertex buffer exact size" (gfx-ref mg vertex-buffer 0 size) 48)

        ;; 8g2. A guest with 8 targets, or with more blend states than targets: the pipeline has as many of both as the
        ;; open rendering, no slot past them holds a format that is read, and the key made without a copy is the key of the
        ;; state that the pipeline is made from
        (let ((pg (make-gfx))
              (saved-max *present-max-color-targets*))
          (setf *present-max-color-targets* 4)
          (dolist (c '((8 8 4) (2 8 2) (3 1 3) (1 1 1)))
            (destructuring-bind (targets blends open) c
              (setup-valid-draw)
              (setf (gfx-ref g color-target count) targets
                    (gfx-ref g blend count) blends)
              (dotimes (i 8)
                (setf (gfx-ref g attachment i address) (+ #x1000 (* #x10000 i))
                      (gfx-ref g color-target i format) #x1F200
                      (gfx-ref g blend i write-enable) 1
                      (gfx-ref g blend i write-mask) #xF))
              (let ((name (format nil "~D targets, ~D blend states: " targets blends)))
                (check (concatenate 'string name "opens") (present-pass p g) 1)
                (check (concatenate 'string name "the pass") (pr-pass-count p) open)
                (check (concatenate 'string name "the state") (present-draw-state p pg g 5 6) 0)
                (check (concatenate 'string name "the pipeline's counts")
                       (list (gfx-ref pg color-target count) (gfx-ref pg blend count)) (list open open))
                (check (concatenate 'string name "the key")
                       (= (present-draw-key p g 5 6) (present-pipeline-key pg)) t))))
          ;; 8g3. With maxColorAttachments = 8, 5..8 color targets open all requested slots with matching keys
          (setf *present-max-color-targets* 8)
          (dolist (c '((5 5 5) (6 6 6) (8 8 8)))
            (destructuring-bind (targets blends open) c
              (setup-valid-draw)
              (setf (gfx-ref g color-target count) targets
                    (gfx-ref g blend count) blends)
              (dotimes (i 8)
                (setf (gfx-ref g attachment i address) (+ #x1000 (* #x10000 i))
                      (gfx-ref g color-target i format) #x1F200
                      (gfx-ref g blend i write-enable) 1
                      (gfx-ref g blend i write-mask) #xF))
              (let ((name (format nil "mrt8 ~D targets, ~D blend states: " targets blends)))
                (check (concatenate 'string name "opens") (present-pass p g) 1)
                (check (concatenate 'string name "the pass") (pr-pass-count p) open)
                (check (concatenate 'string name "all open slots bound")
                       (let ((ok t))
                         (dotimes (i open ok)
                           (when (= (aref (pr-pass-color p) i) 0) (setq ok nil))))
                       t)
                (check (concatenate 'string name "the state") (present-draw-state p pg g 5 6) 0)
                (check (concatenate 'string name "the pipeline's counts")
                       (list (gfx-ref pg color-target count) (gfx-ref pg blend count)) (list open open))
                (check (concatenate 'string name "the key")
                       (= (present-draw-key p g 5 6) (present-pipeline-key pg)) t))))
          (setf *present-max-color-targets* saved-max))
        (dotimes (i 8)
          (setf (gfx-ref g attachment i address) 0
                (gfx-ref g color-target i format) 0
                (gfx-ref g blend i write-enable) 0
                (gfx-ref g blend i write-mask) 0))

        ;; 8h. Duplicate color target write-mask awareness & pass-cache invalidation
        (setup-valid-draw)
        (setf (gfx-ref g color-target count) 2
              (gfx-ref g attachment 0 address) #x1000
              (gfx-ref g color-target 0 format) #x1F200
              (gfx-ref g attachment 1 address) #x1000
              (gfx-ref g color-target 1 format) #x1F200
              (gfx-ref g blend count) 2
              (gfx-ref g blend 0 write-enable) 1
              (gfx-ref g blend 0 write-mask) 0
              (gfx-ref g blend 1 write-enable) 1
              (gfx-ref g blend 1 write-mask) #xF)
        (check "vk pass dup 0+F opens" (present-pass p g) 1)
        (check "vk pass dup 0+F drops silent slot 0" (aref (pr-pass-color p) 0) 0)
        (check "vk pass dup 0+F keeps writing slot 1" (/= (aref (pr-pass-color p) 1) 0) t)
        (let ((ser-before (pr-pass-serial p)))
          (setf (gfx-ref g blend 0 write-mask) 3
                (gfx-ref g blend 1 write-mask) #xC)
          (check "vk pass dup 3+C reopens on mask change" (present-pass p g) 1)
          (check "vk pass dup 3+C did not reuse cached pass" (> (pr-pass-serial p) ser-before) t)
          (check "vk pass dup 3+C keeps slot 0" (/= (aref (pr-pass-color p) 0) 0) t)
          (check "vk pass dup 3+C keeps slot 1" (/= (aref (pr-pass-color p) 1) 0) t))

        ;; 8i. Repack non-zero offset keeps last vertex (4 verts * 20B, off=16, size=80) and honors divisor=2
        (let ((rcode (loop for f in *texfmts*
                           when (and (not (tf-host f)) (member :vertex (tf-usage f))
                                     (/= (vk-format-of (tf-code f) :vertex) 0)
                                     (= (vk-format-transform (tf-code f) :vertex) 1)
                                     (> (vk-format-host-bytes (tf-code f) :vertex) 0)
                                     (> (present-draw-format-bytes (tf-code f)) 0)
                                     (<= (present-draw-format-bytes (tf-code f)) 4))
                           return (tf-code f))))
          (check "found <=4B vk repack vertex format" (not (null rcode)) t)
          (let ((hbytes (vk-format-host-bytes rcode :vertex))
                (sbytes (present-draw-format-bytes rcode)))
            (declare (ignorable sbytes))
            ;; 4 verts * 20B = 80B, attribute at offset 16 -> must repack all 4 vertices
            (setup-valid-draw)
            (setf (gfx-ref g vertex-binding 0 stride) 20
                  (gfx-ref g vertex-buffer 0 address) #x100
                  (gfx-ref g vertex-buffer 0 size) 80
                  (aref (pr-vb-staged p) 0) 80
                  (gfx-ref g vertex-attribute 0 offset) 16
                  (gfx-ref g vertex-attribute 0 format) rcode)
            (check "repack nonzero offset succeeds" (present-draw-repack-verts p g) 0)
            (check "repack nonzero offset keeps all 4 verts" (aref (pr-vb-staged p) 0) (* 4 hbytes))
            ;; divisor = 2 with 4 instances over 2 guest elements -> [elem0, elem0, elem1, elem1]
            (dotimes (k 8)
              (setf (aref *test-guest* (+ #x200 k)) (+ #x11 k)
                    (aref *test-guest* (+ #x208 k)) (+ #xA1 k)))
            (setup-valid-draw)
            (setf (gfx-ref g draw instances) 4
                  (gfx-ref g draw first-instance) 0
                  (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate instance)
                  (gfx-ref g vertex-binding 0 divisor) 2
                  (gfx-ref g vertex-binding 0 stride) 8
                  (gfx-ref g vertex-buffer 0 address) #x200
                  (gfx-ref g vertex-buffer 0 size) 16
                  (gfx-ref g vertex-attribute 0 offset) 0
                  (gfx-ref g vertex-attribute 0 format) rcode)
            (present-draw-expand-divisors p g)
            (let ((cap (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
                  (base nil)
                  (orig8 (symbol-function 'host-vkp-put8))
                  (orig16 (symbol-function 'host-vkp-put16))
                  (orig32 (symbol-function 'host-vkp-put32)))
              (unwind-protect
                   (progn
                     (setf (symbol-function 'host-vkp-put8)
                           (lambda (off v)
                             (unless base (setq base off))
                             (let ((idx (- off base)))
                               (when (and (>= idx 0) (< idx 256)) (setf (aref cap idx) (logand v #xFF))))
                             (funcall orig8 off v))
                           (symbol-function 'host-vkp-put16)
                           (lambda (off v)
                             (unless base (setq base off))
                             (let ((idx (- off base)))
                               (when (and (>= idx 0) (< (+ idx 1) 256))
                                 (setf (aref cap idx) (logand v #xFF)
                                       (aref cap (+ idx 1)) (logand (ash v -8) #xFF))))
                             (funcall orig16 off v))
                           (symbol-function 'host-vkp-put32)
                           (lambda (off v)
                             (unless base (setq base off))
                             (let ((idx (- off base)))
                               (when (and (>= idx 0) (< (+ idx 3) 256))
                                 (dotimes (b 4)
                                   (setf (aref cap (+ idx b)) (logand (ash v (* -8 b)) #xFF)))))
                             (funcall orig32 off v)))
                     (check "repack divisor=2 succeeds" (present-draw-repack-verts p g) 0))
                (setf (symbol-function 'host-vkp-put8) orig8
                      (symbol-function 'host-vkp-put16) orig16
                      (symbol-function 'host-vkp-put32) orig32))
              (check "repack divisor=2 staged 4 instances" (aref (pr-vb-staged p) 0) (* 4 hbytes))
              (let ((e0 (subseq cap 0 hbytes))
                    (e1 (subseq cap hbytes (* 2 hbytes)))
                    (e2 (subseq cap (* 2 hbytes) (* 3 hbytes)))
                    (e3 (subseq cap (* 3 hbytes) (* 4 hbytes))))
                (check "repack divisor=2 inst 0 == inst 1" (equalp e0 e1) t)
                (check "repack divisor=2 inst 2 == inst 3" (equalp e2 e3) t)
                (check "repack divisor=2 inst 0 != inst 2" (not (equalp e0 e2)) t)))))

        ;; 11. Vertex/index 1 MiB staging cap (64 KiB scratch paths stay guarded) and robust check-verts
        (setq *present-input-cut* 0 *present-input-cut-said* 0)
        (check "vb cap allows 128 KiB" (present-stage-vb-bytes #x20000) #x20000)
        (check "vb cap allows 1 MiB" (present-stage-vb-bytes #x100000) #x100000)
        (check "vb cap clamps > 1 MiB" (present-stage-vb-bytes #x200000) #x100000)
        (check "input cut logged once" *present-input-cut-said* 1)
        (check "cb cap stays 64 KiB" (present-stage-bytes #x20000) #x10000)
        (check "input cut counted twice" *present-input-cut* 2)
        (let ((orig-put (symbol-function 'present-guest-put))
              (orig-gpu (symbol-function 'present-gpu-idxrepack)))
          (unwind-protect
               (progn
                 (setf (symbol-function 'present-guest-put)
                       (lambda (at addr bytes)
                         (declare (type u32 at bytes) (type u64 addr) (ignorable at))
                         (if (and (/= addr 0) (<= bytes +present-vb-most+)) 1 0)))
                 (setf (pr-upload p) 0
                       (gfx-ref g primitive topology) (gfx-code topology triangle-list)
                       (gfx-ref g primitive restart) 0
                       (gfx-ref g index address) #x1000
                       (gfx-ref g index size) 160000
                       (gfx-ref g index type) (gfx-code index-type uint16)
                       (gfx-ref g draw count) 40000
                       (gfx-ref g draw first) 0)
                 (let ((at (present-draw-indices p g 1)))
                   (check "non-scratch u16 IB > 64 KiB alloc" (/= at #xFFFFFFFF) t)
                   (check "non-scratch u16 IB > 64 KiB count" *present-draw-idx-count* 40000))
                 (setf (gfx-ref g primitive topology) (gfx-code topology quad-list))
                 (check "quad-list IB > 64 KiB gpu repack" (/= (present-draw-indices p g 1) #xFFFFFFFF) t)
                 (setf (gfx-ref g primitive topology) (gfx-code topology triangle-strip)
                       (gfx-ref g primitive restart) 1
                       (gfx-ref g primitive restart-index) 8)
                 (check "u16 custom restart IB > 64 KiB gpu repack" (/= (present-draw-indices p g 1) #xFFFFFFFF) t)
                 (setf (symbol-function 'present-gpu-idxrepack)
                       (lambda (pr mode lanes out-bytes src-gva src-bytes flags const-a aux)
                         (declare (ignorable pr mode lanes out-bytes src-gva src-bytes flags const-a aux))
                         #xFFFFFFFF)
                       (gfx-ref g index address) #x20000
                       (gfx-ref g primitive topology) (gfx-code topology quad-list)
                       (gfx-ref g primitive restart) 0)
                 (check "quad-list IB > 64 KiB refused" (present-draw-indices p g 1) #xFFFFFFFF)
                 (setf (gfx-ref g primitive topology) (gfx-code topology triangle-strip)
                       (gfx-ref g primitive restart) 1
                       (gfx-ref g primitive restart-index) 8)
                 (check "u16 custom restart IB > 64 KiB refused" (present-draw-indices p g 1) #xFFFFFFFF))
            (setf (symbol-function 'present-gpu-idxrepack) orig-gpu
                  (symbol-function 'present-guest-put) orig-put)))
        (setup-valid-draw)
        (setf (gfx-ref g vertex-binding 0 stride) 12
              (gfx-ref g vertex-buffer 0 size) 36
              (gfx-ref g vertex-buffer 0 buffer) 1
              (aref (pr-vb-staged p) 0) 36
              (gfx-ref g vertex-attribute 0 offset) 56)
        (check "check-verts allows attr offset > vsize" (present-draw-check-verts p g 0 0) 0)
        (setf (aref (pr-vb-staged p) 0) 0)
        (check "check-verts still refuses vsize=0" (present-draw-check-verts p g 0 0) 3)

        ;; 12. Issue #4221: progs-iface-attr-mask, unread attribute pruning, and maxVertexInputAttributeOffset
        (let ((sif (make-shade-iface)))
          (shade-iface-reset sif (gfx-code shade-stage vertex))
          (shade-iface-input sif 0 (gfx-code shade-slot attribute) 0 0)
          (shade-iface-input sif 1 (gfx-code shade-slot vertex-id) 0 0)
          (shade-iface-input sif 2 (gfx-code shade-slot attribute) 3 0)
          (shade-iface-input sif 3 (gfx-code shade-slot attribute) 5 0)
          (setf (sif-in-used sif) (logior (ash 1 0) (ash 1 1) (ash 1 2)))
          (check "progs-iface-attr-mask collects read attributes only" (progs-iface-attr-mask sif) #b1001))
        (progs-reset)
        (let ((pidx (progs-store #x1000 0 (gfx-code shade-stage vertex) 0 #xAA #x1000 64 1 0 0)))
          (check "progs-in-mask defaults to all 16 attrs" (progs-in-mask pidx) #xFFFF)
          (progs-set-in-mask pidx #b1001)
          (check "progs-set-in-mask stores mask" (progs-in-mask pidx) #b1001))
        (setup-valid-draw)
        (setf (gfx-ref g vertex-attribute 3 enable) 1
              (gfx-ref g vertex-attribute 3 binding) 0
              (gfx-ref g vertex-attribute 3 offset) 0
              (gfx-ref g vertex-attribute 3 format) #x1F201
              (gfx-ref g vertex-attribute 5 enable) 1
              (gfx-ref g vertex-attribute 5 binding) 9
              (gfx-ref g vertex-attribute 5 offset) 16000
              (gfx-ref g vertex-attribute 5 format) 0)
        (progs-prune-attrs g #b1001)
        (check "prune keeps read attr 0" (gfx-ref g vertex-attribute 0 enable) 1)
        (check "prune keeps read attr 3" (gfx-ref g vertex-attribute 3 enable) 1)
        (check "prune drops unread stale attr 5" (gfx-ref g vertex-attribute 5 enable) 0)
        (check "validate-verts passes after pruning stale attr" (present-draw-validate-verts g) 0)
        (setf (gfx-ref g vertex-attribute 3 enable) 0)

        (check "spec max-attr-offset is 2047" (present-max-attr-offset) 2047)
        (setq *present-attr-off-refused* 0 *present-attr-off-refused-said* 0)
        ;; 12a. In-bounds attributes past 2047 shift into binding offset
        (setup-valid-draw)
        (setf (gfx-ref g vertex-buffer 0 buffer) 1
              (gfx-ref g vertex-buffer 0 offset) 256
              (aref (pr-vb-staged p) 0) 8192
              (gfx-ref g vertex-attribute 0 offset) 4096
              (gfx-ref g vertex-attribute 1 enable) 1
              (gfx-ref g vertex-attribute 1 binding) 0
              (gfx-ref g vertex-attribute 1 offset) 4112
              (gfx-ref g vertex-attribute 1 format) #x1F201)
        (check "fit-attr-offsets shifts in-bounds binding" (present-draw-fit-attr-offsets p g) 0)
        (check "fit-attr-offsets shifted vb offset" (gfx-ref g vertex-buffer 0 offset) 4352)
        (check "fit-attr-offsets reduced staged size" (aref (pr-vb-staged p) 0) 4096)
        (check "fit-attr-offsets shifted attr 0 to 0" (gfx-ref g vertex-attribute 0 offset) 0)
        (check "fit-attr-offsets shifted attr 1 to 16" (gfx-ref g vertex-attribute 1 offset) 16)
        (setf (gfx-ref g vertex-attribute 1 enable) 0)

        ;; 12b. Past-end offset within vsize + max-lim shifts minimally so vsize stays > 0 and offset <= 2047
        (setup-valid-draw)
        (setf (gfx-ref g vertex-buffer 0 buffer) 1
              (gfx-ref g vertex-buffer 0 offset) 0
              (aref (pr-vb-staged p) 0) 3000
              (gfx-ref g vertex-attribute 0 offset) 3000)
        (check "fit-attr-offsets minimal shift succeeds" (present-draw-fit-attr-offsets p g) 0)
        (check "fit-attr-offsets minimal shift vb offset" (gfx-ref g vertex-buffer 0 offset) 953)
        (check "fit-attr-offsets minimal shift staged size" (aref (pr-vb-staged p) 0) 2047)
        (check "fit-attr-offsets minimal shift attr offset" (gfx-ref g vertex-attribute 0 offset) 2047)

        ;; 12c. Spread > 2047 on same binding refused once by name
        (setup-valid-draw)
        (setf (gfx-ref g vertex-buffer 0 buffer) 1
              (gfx-ref g vertex-buffer 0 offset) 0
              (aref (pr-vb-staged p) 0) 8192
              (gfx-ref g vertex-attribute 0 offset) 0
              (gfx-ref g vertex-attribute 1 enable) 1
              (gfx-ref g vertex-attribute 1 binding) 0
              (gfx-ref g vertex-attribute 1 offset) 4096
              (gfx-ref g vertex-attribute 1 format) #x1F201)
        (check "fit-attr-offsets refuses spread > max-lim" (present-draw-fit-attr-offsets p g) 3)
        (check "attr-off refusal logged once" *present-attr-off-refused-said* 1)
        (check "attr-off refusal count 1" *present-attr-off-refused* 1)
        (setf (gfx-ref g vertex-attribute 1 enable) 0)

        ;; 12d. Unshiftable past-end offset (min-shift >= vsize) refused without second log
        (setup-valid-draw)
        (setf (gfx-ref g vertex-buffer 0 buffer) 1
              (gfx-ref g vertex-buffer 0 offset) 0
              (aref (pr-vb-staged p) 0) 64
              (gfx-ref g vertex-attribute 0 offset) 4096)
        (check "fit-attr-offsets refuses unshiftable past-end" (present-draw-fit-attr-offsets p g) 3)
        (check "attr-off refusal count 2" *present-attr-off-refused* 2)

        ;; 12e. Full present-draw shifts large attribute offset and skips unshiftable spread
        (let ((orig-put (symbol-function 'present-guest-put)))
          (unwind-protect
               (progn
                 (setf (symbol-function 'present-guest-put)
                       (lambda (at addr bytes)
                         (declare (type u32 at bytes) (type u64 addr) (ignorable at))
                         (if (and (/= addr 0) (<= bytes +present-vb-most+)) 1 0)))
                 (setup-valid-draw)
                 (setf (gfx-ref g vertex-buffer 0 size) 8192
                       (gfx-ref g vertex-attribute 0 offset) 4096)
                 (check "present-draw shifts offset 4096" (present-draw p g (pr-vs p) (pr-fs p)) 1)
                 (check "present-draw shifted attr 0 offset" (gfx-ref g vertex-attribute 0 offset) 0)
                 (check "present-draw bound shifted vb size" (gfx-ref mg vertex-buffer 0 size) 4096)
                 (setup-valid-draw)
                 (setf (gfx-ref g vertex-buffer 0 size) 8192
                       (gfx-ref g vertex-attribute 0 offset) 0
                       (gfx-ref g vertex-attribute 1 enable) 1
                       (gfx-ref g vertex-attribute 1 binding) 0
                       (gfx-ref g vertex-attribute 1 offset) 4096
                       (gfx-ref g vertex-attribute 1 format) #x1F201)
                 (check "present-draw skips unshiftable spread" (present-draw p g (pr-vs p) (pr-fs p)) 0)
                 (check "present-draw unshiftable reason 3" *present-draw-why* 3)
                 (setf (gfx-ref g vertex-attribute 1 enable) 0))
            (setf (symbol-function 'present-guest-put) orig-put)))

        ;; 12f. Issue #4221 item 4: bounded vertex-buffer staging past 1 MiB & unused-binding skipping
        (let ((orig-put (symbol-function 'present-guest-put))
              (orig-get (symbol-function 'present-guest-get))
              (get-calls 0)
              (put-bytes 0)
              (put-calls 0)
              (idx-u16 (make-array 6 :element-type '(unsigned-byte 16)
                                     :initial-contents '(2 7 3 #xFFFF 5 4))))
          (unwind-protect
               (progn
                 (setf (symbol-function 'present-guest-put)
                       (lambda (at addr bytes)
                         (declare (type u32 at bytes) (type u64 addr) (ignorable at))
                         (setq put-calls (+ put-calls 1)
                               put-bytes (+ put-bytes bytes))
                         (if (and (/= addr 0) (<= bytes +present-vb-most+)) 1 0))
                       (symbol-function 'present-guest-get)
                       (lambda (addr bytes)
                         (declare (type u64 addr) (type u32 bytes))
                         (setq get-calls (+ get-calls 1))
                         (cond ((= addr #x5000)
                                (dotimes (k (min 6 (floor bytes 2)))
                                  (let ((v (aref idx-u16 k)))
                                    (setf (aref *present-idx-scratch* (* 2 k)) (logand v #xFF)
                                          (aref *present-idx-scratch* (+ (* 2 k) 1)) (ash v -8))))
                                1)
                               (t 0))))
                 (present-bufcache-reset-ring)
                 (present-ibmax-invalidate)
                 (setq *present-input-cut* 0 *present-input-cut-said* 1)

                 ;; Direct draw max-vertex and bounded span on >1 MiB VB
                 (setup-valid-draw)
                 (setf (gfx-ref g draw kind) (gfx-code draw-kind direct)
                       (gfx-ref g draw first) 2
                       (gfx-ref g draw count) 6
                       (gfx-ref g vertex-binding 0 stride) 32
                       (gfx-ref g vertex-buffer 0 size) #x400000)
                 (check "max-vertex direct first+count" (present-draw-max-vertex p g) 8)
                 (check "vb-span >1MiB direct stages exact need" (present-stage-vb-span g 0 8) 256)
                 (check "vb-span >1MiB direct does not cut" *present-input-cut* 0)

                 ;; Indexed draw max-vertex with restart sentinel skipped + ibmax caching when restart=0
                 (setf (gfx-ref g draw kind) (gfx-code draw-kind indexed)
                       (gfx-ref g index address) #x5000
                       (gfx-ref g index size) 12
                       (gfx-ref g index type) (gfx-code index-type uint16)
                       (gfx-ref g draw first) 0
                       (gfx-ref g draw count) 6
                       (gfx-ref g draw vertex-offset) 4
                       (gfx-ref g primitive restart) 1
                       (gfx-ref g primitive restart-index) #xFFFF)
                 (check "max-vertex indexed skips restart sentinel" (present-draw-max-vertex p g) 12)
                 ;; Without restart, #xFFFF is included and cached in present-ibmax
                 (setf (gfx-ref g primitive restart) 0
                       (gfx-ref g draw count) 3
                       (gfx-ref g draw vertex-offset) 0)
                 (setq get-calls 0)
                 (check "max-vertex indexed u16 max+1" (present-draw-max-vertex p g) 8)
                 (check "max-vertex indexed read once" get-calls 1)
                 (check "max-vertex indexed ibmax cache hit" (present-draw-max-vertex p g) 8)
                 (check "max-vertex indexed ibmax zero extra reads" get-calls 1)

                 ;; Fallback to 0 when guest indices cannot be read -> falls back to 1 MiB cap + cut
                 (setf (gfx-ref g index address) #x9999)
                 (check "max-vertex unreadable IB returns 0" (present-draw-max-vertex p g) 0)
                 (check "vb-span unknown max-v clamps to 1 MiB" (present-stage-vb-span g 0 0) +present-vb-most+)
                 (check "vb-span unknown max-v counts cut" *present-input-cut* 1)

                 ;; Genuine need > 1 MiB clamps to 1 MiB and counts cut
                 (setf (gfx-ref g vertex-binding 0 stride) 256)
                 (check "vb-span genuine >1 MiB clamps" (present-stage-vb-span g 0 8192) +present-vb-most+)
                 (check "vb-span genuine >1 MiB counts cut" *present-input-cut* 2)

                 ;; End-to-end present-draw: 4 MiB VB0 (indexed, 8 verts x 32B = 256B) + unused 4 MiB VB1 skipped
                 (setup-valid-draw)
                 (present-bufcache-reset-ring)
                 (present-ibmax-invalidate)
                 (setf (pr-upload p) 0)
                 (setq *present-input-cut* 0 put-calls 0 put-bytes 0)
                 (setf (gfx-ref g draw kind) (gfx-code draw-kind indexed)
                       (gfx-ref g index address) #x5000
                       (gfx-ref g index size) 12
                       (gfx-ref g index type) (gfx-code index-type uint16)
                       (gfx-ref g draw first) 0
                       (gfx-ref g draw count) 3
                       (gfx-ref g draw vertex-offset) 0
                       (gfx-ref g vertex-binding count) 2
                       (gfx-ref g vertex-binding 0 stride) 32
                       (gfx-ref g vertex-buffer 0 address) #x20000
                       (gfx-ref g vertex-buffer 0 size) #x400000
                       (gfx-ref g vertex-binding 1 stride) 32
                       (gfx-ref g vertex-buffer 1 address) #x30000
                       (gfx-ref g vertex-buffer 1 size) #x400000)
                 (check "present-draw >1MiB bounded succeeds" (present-draw p g (pr-vs p) (pr-fs p)) 1)
                 ;; Only 6B IB + 256B VB0 = 262B copied (NOT 2 x 1 MiB); unused VB1 skipped completely
                 (check "present-draw >1MiB copies only IB + 256B VB0" put-bytes 262)
                 (check "present-draw >1MiB staged vb0 exact size" (aref (pr-vb-staged p) 0) 256)
                 (check "present-draw >1MiB unused vb1 skipped" (aref (pr-vb-staged p) 1) 0)
                 (check "present-draw >1MiB bound vb0 exact size" (gfx-ref mg vertex-buffer 0 size) 256)
                 (check "present-draw >1MiB zero spurious cuts" *present-input-cut* 0)

                 ;; End-to-end present-draw: >1 MiB VB with large attribute offset (4096 > 2047)
                 (setup-valid-draw)
                 (present-bufcache-reset-ring)
                 (setf (pr-upload p) 0)
                 (setq put-bytes 0)
                 (setf (gfx-ref g draw kind) (gfx-code draw-kind direct)
                       (gfx-ref g draw first) 0
                       (gfx-ref g draw count) 3
                       (gfx-ref g vertex-binding 0 stride) 32
                       (gfx-ref g vertex-buffer 0 address) #x40000
                       (gfx-ref g vertex-buffer 0 size) #x400000
                       (gfx-ref g vertex-attribute 0 offset) 4096)
                 (check "present-draw >1MiB large attr offset succeeds" (present-draw p g (pr-vs p) (pr-fs p)) 1)
                 ;; attr-need = 2*32 + 4096 + 16 = 4176 bytes staged; shifted by 4096 -> 80 bytes bound
                 (check "present-draw >1MiB large attr offset staged 4176B" put-bytes 4176)
                 (check "present-draw >1MiB large attr offset bound 80B" (gfx-ref mg vertex-buffer 0 size) 80))
            (setf (symbol-function 'present-guest-put) orig-put
                  (symbol-function 'present-guest-get) orig-get))))

      ;; 13. Wave 6 primitives: 4096-bit page-hash bitmap, per-pass RT tmemo, and cached u8 index widening
      (let ((bm (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)))
        (check "pbm empty misses" (present-pbm-hit-p bm 0 #x10000 4096) 0)
        (check "pbm add 2 pages no overflow" (present-pbm-add bm #x10000 8192) 0)
        (check "pbm hits page 0" (present-pbm-hit-p bm 0 #x10000 16) 1)
        (check "pbm hits page 1" (present-pbm-hit-p bm 0 #x11FF0 16) 1)
        (check "pbm misses adjacent page 2" (present-pbm-hit-p bm 0 #x12000 16) 0)
        (check "pbm >64 pages signals overflow" (present-pbm-add bm #x20000 (* 65 4096)) 1)
        (check "pbm all-flag forces hit" (present-pbm-hit-p bm 1 #x99000 16) 1)
        (present-pbm-clear bm)
        (check "pbm cleared misses" (present-pbm-hit-p bm 0 #x10000 16) 0))

      (present-rt-tmemo-invalidate)
      (present-rt-tmemo-store #x1234 #xABCD 7 #x1111222233334444 #x5555666677778888)
      (multiple-value-bind (h v s) (present-rt-tmemo-lookup #x1234 #xABCD 7)
        (check "rt-tmemo hit view" (and (= h 1) (= v #x1111222233334444)) t)
        (check "rt-tmemo hit smp" s #x5555666677778888))
      (multiple-value-bind (h v s) (present-rt-tmemo-lookup #x1234 #xDEAD 7)
        (check "rt-tmemo tag mismatch" (and (= h 0) (= v 0) (= s 0)) t))
      (multiple-value-bind (h v s) (present-rt-tmemo-lookup #x1234 #xABCD 8)
        (check "rt-tmemo frame mismatch" (and (= h 0) (= v 0) (= s 0)) t))
      (present-rt-tmemo-invalidate)
      (multiple-value-bind (h v s) (present-rt-tmemo-lookup #x1234 #xABCD 7)
        (check "rt-tmemo invalidated" (and (= h 0) (= v 0) (= s 0)) t))

      (present-bufcache-reset-ring)
      (setf (pr-upload p) 0
            (gfx-ref g primitive topology) (gfx-code topology triangle-list)
            (gfx-ref g primitive restart) 0
            (gfx-ref g index address) #x2000
            (gfx-ref g index size) 6
            (gfx-ref g index type) (gfx-code index-type uint8)
            (gfx-ref g draw count) 6
            (gfx-ref g draw first) 0)
      (let* ((at1 (present-draw-indices p g 1))
             (up1 (pr-upload p))
             (at2 (present-draw-indices p g 1))
             (up2 (pr-upload p)))
        (check "u8 widen first alloc ok" (/= at1 #xFFFFFFFF) t)
        (check "u8 widen second hits vrepack" at2 at1)
        (check "u8 widen second zero upload growth" up2 up1))
      (setf (gfx-ref g raster depth-negative-one) 1
            *present-depth-clip-control-said* 0
            *present-depth-clip-control-dropped* 0
            isa.vk:*vk-reference-off* nil)
      (present-note-depth-clip-control g)
      (check "dcc enabled zero drops" *present-depth-clip-control-dropped* 0)
      (setq isa.vk:*vk-reference-off* (list (isa.vk:vk-key-hash "VK_EXT_depth_clip_control")))
      (present-note-depth-clip-control g)
      (check "dcc disabled logged once" *present-depth-clip-control-said* 1)
      (check "dcc disabled count 1" *present-depth-clip-control-dropped* 1)
      (present-note-depth-clip-control g)
      (check "dcc disabled count 2" *present-depth-clip-control-dropped* 2)
      (setf (gfx-ref g raster depth-negative-one) 0
            isa.vk:*vk-reference-off* nil)
      ;; Instanced stream-out RVSDG lowering: assigns vertex-id & instance-id and reads inst_stride at +32
      (let ((sog (make-gfx))
            (soif (make-shade-iface)))
        (setf (gfx-ref sog stream-out enable) 1
              (gfx-ref sog stream-out-buffer 0 stride) 24
              (gfx-ref sog stream-out-buffer 0 comp-count) 4)
        (gfx-so-put-layout-word sog 0 0 #x201E1D1C 4)
        (shade-iface-output soif 0 (gfx-code shade-slot position) 0)
        (core:grv-reset)
        (let* ((s0 (core:grv "state0" :imm 0))
               (c0 (core:grv "const" :imm #x3F800000))
               (o0 (core:grv "output" s0 c0 :imm 0)))
          (core:grv-live-mark s0) (core:grv-live-mark c0) (core:grv-live-mark o0))
        (check "instanced SO load-from-gfx active" (core:grv-so-load-from-gfx sog soif) 1)
        (let ((vid-n 0) (iid-n 0))
          (dotimes (sl 32)
            (when (= (aref (sif-in-kind soif) sl) (gfx-code shade-slot vertex-id)) (incf vid-n))
            (when (= (aref (sif-in-kind soif) sl) (gfx-code shade-slot instance-id)) (incf iid-n)))
          (check "instanced SO assigns vertex-id" vid-n 1)
          (check "instanced SO assigns instance-id" iid-n 1))
        (core:grv-lower-stream-out-graph)
        (let ((saw-ist 0) (saw-store 0))
          (dotimes (x core:*grv-n*)
            (when (core:grv-live-p x)
              (when (and (= (aref core:*grv-kind* x) (core:grv-kind "const")) (= (core:grv-imm-of x) 32))
                (incf saw-ist))
              (when (and (= (aref core:*grv-kind* x) (core:grv-kind "store")) (= (core:grv-imm-of x) 8))
                (incf saw-store))))
          (check "instanced SO loads inst_stride at +32" (>= saw-ist 1) t)
          (check "instanced SO emits binding-8 store" (>= saw-store 1) t))
        (core:grv-so-clear))
      ;; Vulkan read-only 3D SSBO continuation cache with win-used=1
      (present-cbuf-invalidate)
      (present-win-reset)
      (present-win-add #x520000 512)
      (setf (gfx-ref g constant-buffer 0 address) #x500000
            (gfx-ref g constant-buffer 0 size) 256)
      (multiple-value-bind (wok1 wat1)
          (present-stage-cbufs p g #x10000000000 #x10000 1 0 0 0 1 0 0 0)
        (check "vk cbuf win-used=1 draw 1 ok" wok1 1)
        (let ((wup-before (pr-upload p))
              (whits-before (pcb-hits *present-cbufcache*)))
          (multiple-value-bind (wok2 wat2)
              (present-stage-cbufs p g #x10000000000 #x10000 1 0 0 0 1 0 0 0)
            (check "vk cbuf win-used=1 draw 2 ok" wok2 1)
            (check "vk cbuf win-used=1 draw 2 reuses offset" wat2 wat1)
            (check "vk cbuf win-used=1 draw 2 zero upload growth" (pr-upload p) wup-before)
            (check "vk cbuf win-used=1 draw 2 hit counter" (pcb-hits *present-cbufcache*) (+ whits-before 1))))
        (present-cbuf-invalidate-range #x520080 64)
        (check "vk cbuf win-used=1 overlapping window write invalidates" (pcb-valid *present-cbufcache*) 0))
      ;; PR #5170 review regression checks (silent on pass so golden output stays stable):
      ;; (a) present-stage alignment guard for direct gfx-win-wb-locate
      (gfx-win-wb-reset)
      (gfx-win-wb-record #x700000 256 #x100)
      (unless (= (present-stage p #x700004 16 4) #x104)
        (error "present_pdraw: aligned direct bind failed"))
      (when (= (present-stage p #x700002 16 4) #x102)
        (error "present_pdraw: unaligned direct bind was not rejected"))
      (when (= (present-stage p #x700004 16 256) #x104)
        (error "present_pdraw: 256B-unaligned CB direct bind was not rejected"))
      ;; (b) present-flush ends active render pass BEFORE present-before-flush
      (let ((orig-bf (symbol-function 'present-before-flush))
            (saw-open -1)
            (bf-calls 0))
        (unwind-protect
             (progn
               (setf (symbol-function 'present-before-flush)
                     (lambda (pp)
                       (setq saw-open (pr-pass-open pp)
                             bf-calls (+ bf-calls 1))
                       (gfx-win-wb-reset)
                       nil))
               (present-frame p)
               (setf (pr-pass-open p) 1)
               (gfx-win-wb-reset)
               (gfx-win-wb-record #x710000 64 #x200)
               (let ((saved-ssbo *present-vk-ssbo-size*))
                 (setq *present-vk-ssbo-size* 0)
                 (present-flush p)
                 (setq *present-vk-ssbo-size* saved-ssbo))
               (unless (and (= bf-calls 1) (= saw-open 0))
                 (error "present_pdraw: present-flush called before-flush with pass-open=~D" saw-open))
               ;; (c) mid-stage present-before-flush slot rotation re-opens cb and succeeds
               (present-frame p)
               (setf (pr-in-flight p) 2 (pr-slot p) 0)
               (gfx-win-wb-reset)
               (gfx-win-wb-record #x720000 #x1000000 #x200)
               (setf (symbol-function 'present-before-flush)
                     (lambda (pp)
                       (setq bf-calls (+ bf-calls 1))
                       (gfx-win-wb-reset)
                       (present-flush pp)
                       nil))
               (present-cbuf-invalidate)
               (present-win-reset)
               (present-win-add #x1800000 128)
               (setq *present-stage-record-wb* 1)
               (multiple-value-bind (sok sat)
                   (present-stage-cbufs p g #x10000000000 #x10000 1 0 0 0 1 0 0 0)
                 (declare (ignore sat))
                 (setq *present-stage-record-wb* 0)
                 (unless (and (= sok 1) (/= (pr-cb p) 0) (= (pr-slot p) 0))
                   (error "present_pdraw: mid-stage flush re-open failed (ok=~D cb=~D slot=~D)"
                          sok (pr-cb p) (pr-slot p))))
               ;; (e) partial SSBO & CBUF overlap merges on GPU via copy-ssbo with 0 flushes
               (present-cbuf-invalidate)
               (gfx-win-wb-reset)
               (gfx-win-wb-record #x730000 64 #x200)
               (gfx-win-wb-record #x740000 64 #x1200000) ; >16 MiB offset span, only 128 B live
               (present-win-reset)
               (present-win-add #x730020 128) ; partial overlap with #x730000..#x730040
               (setf (gfx-ref g constant-buffer 0 address) #x730020
                     (gfx-ref g constant-buffer 0 size) 128)
               (let ((bf-before bf-calls))
                 (multiple-value-bind (db-before bytes-before) (gfx-win-wb-direct-stats)
                   (declare (ignore bytes-before))
                   (setq *present-stage-record-wb* 1)
                   (multiple-value-bind (mok mat)
                       (present-stage-cbufs p g #x10000000000 #x10000 1 0 0 0 1 0 0 0)
                     (declare (ignore mat))
                     (setq *present-stage-record-wb* 0)
                     (multiple-value-bind (db-after bytes-after) (gfx-win-wb-direct-stats)
                       (declare (ignore bytes-after))
                       (unless (and (= mok 1)
                                    (= bf-calls bf-before)
                                    (>= (- db-after db-before) 2))
                         (error "present_pdraw: partial overlap GPU merge failed (ok=~D bf=~D db=~D)"
                                mok (- bf-calls bf-before) (- db-after db-before)))))))
               (setf (gfx-ref g constant-buffer 0 address) #x500000
                     (gfx-ref g constant-buffer 0 size) 256)
               ;; (d) nested Vulkan SSBO writebacks: k=0 inner + k=1 outer recorded in reverse order preserves k=0 inner
               (present-cbuf-invalidate)
               (gfx-win-wb-reset)
               (present-win-reset)
               (present-win-add #x600040 64)
               (present-win-add #x600000 1024)
               (setq *present-stage-record-wb* 1)
               (multiple-value-bind (nok nat)
                   (present-stage-cbufs p g #x10000000000 #x10000 1 0 0 0 1 0 0 0)
                 (setq *present-stage-record-wb* 0)
                 (unless (and (= nok 1) (= (gfx-win-wb-count) 2))
                   (error "present_pdraw: nested SSBO staging failed (ok=~D cnt=~D)" nok (gfx-win-wb-count)))
                 (let ((inner-off (gfx-win-wb-locate #x600040 64))
                       (outer-off (gfx-win-wb-locate #x600100 64)))
                   (unless (and (/= inner-off #xFFFFFFFF) (/= outer-off #xFFFFFFFF)
                                (= inner-off (+ nat (* 4 320)))
                                (= outer-off (+ inner-off 64 #x100)))
                     (error "present_pdraw: nested SSBO reverse-order recording lost inner window (~X vs ~X)"
                            inner-off outer-off))))
               ;; (e) Vulkan marked selective flush keeps disjoint resident window and enforces pr-in-flight=2 guard
               (present-frame p)
               (setf (pr-in-flight p) 2 (pr-slot p) 0)
               (gfx-win-wb-reset)
               (gfx-win-wb-record #xA00000 4096 #x1000)
               (gfx-win-wb-record #xB00000 2048 #x4000)
               (gfx-win-wb-record #xB00400 2048 #x6000)
               (gfx-win-wb-mark-clear)
               (gfx-win-wb-mark-set 2)
               (let ((base (present-vk-flush-win-wb-marked p)))
                 (when (= base #xFFFFFFFF)
                   (error "present_pdraw: vk marked flush failed unexpectedly")))
               (let ((cnt (gfx-win-wb-extract-marked)))
                 (unless (and (= cnt 2)
                              (= (gfx-win-sel-addr 0) #xB00000)
                              (= (gfx-win-sel-addr 1) #xB00400)
                              (= (gfx-win-wb-count) 1)
                              (= (gfx-win-wb-addr 0) #xA00000)
                              (= (gfx-win-wb-live-bytes) 4096))
                   (error "present_pdraw: vk marked extract failed (cnt=~D rem=~D live=~D)"
                          cnt (gfx-win-wb-count) (gfx-win-wb-live-bytes))))
               ;; (f) SSBO bump-cursor reset when empty & mid-loop copy-failure commit in present-vk-persist-win-wb
               (let ((saved-sz *present-vk-ssbo-size*)
                     (saved-ptr *present-vk-ssbo-ptr*)
                     (orig-copy (symbol-function 'host-vkp-copy-up-to-ssbo))
                     (copy-n 0))
                 (unwind-protect
                      (progn
                        (setq *present-vk-ssbo-size* 4096
                              *present-vk-ssbo-ptr* 1024)
                        (gfx-win-wb-reset)
                        (gfx-win-wb-record #xC00000 64 #x100) ; upload-ring entry (high bit 0), 0 persistent entries
                        (present-vk-ssbo-reset-if-empty)
                        (unless (= *present-vk-ssbo-ptr* 0)
                          (error "present_pdraw: ssbo-reset-if-empty did not reset ptr (~D)" *present-vk-ssbo-ptr*))
                        ;; Mid-loop failure: first copy succeeds (64B at 0 -> ptr=64), second copy fails -> ptr committed to 64
                        (present-frame p)
                        (setq *present-vk-ssbo-ptr* 256)
                        (gfx-win-wb-reset)
                        (gfx-win-wb-record #xC10000 64 #x100)
                        (gfx-win-wb-record #xC20000 64 #x200)
                        (setf (symbol-function 'host-vkp-copy-up-to-ssbo)
                              (lambda (dst src sz)
                                (declare (ignore dst src sz))
                                (setq copy-n (+ copy-n 1))
                                (if (= copy-n 1) 1 0)))
                        (let ((ok (present-vk-persist-win-wb p)))
                          (unless (and (= ok 0)
                                       (= *present-vk-ssbo-ptr* 64)
                                       (= (gfx-win-wb-off 0) #x80000000)
                                       (= (gfx-win-wb-off 1) #x200))
                            (error "present_pdraw: persist-win-wb mid-loop fail state wrong (ok=~D ptr=~D off0=~X off1=~X)"
                                   ok *present-vk-ssbo-ptr* (gfx-win-wb-off 0) (gfx-win-wb-off 1)))))
                   (setf (symbol-function 'host-vkp-copy-up-to-ssbo) orig-copy
                         *present-vk-ssbo-size* saved-sz
                         *present-vk-ssbo-ptr* saved-ptr)
                   (gfx-win-wb-reset)))
               (setf (pr-in-flight p) 1)
               (gfx-win-wb-mark-clear)
               ;; (f) Multi-chunk Vulkan CB table sizing (all 3 regimes), 16 MiB binding-2, and pcb-tcb freshness on 8x32 MiB
               (unless (and (= (present-cb-table-bytes (* 256 1024 1024) (* 256 1024 1024)) (* 64 1024 1024))
                            (= (present-cb-table-bytes (* 64 1024 1024) (* 64 1024 1024)) (* 16 1024 1024))
                            (= (present-cb-table-bytes (* 16 1024 1024) (* 16 1024 1024)) 0)
                            (= (present-cb-table-bytes (* 256 1024 1024) (* 32 1024 1024)) (* 32 1024 1024))
                            (= (present-cb-table-bytes (* 96 1024 1024) (* 32 1024 1024)) (* 32 1024 1024))
                            (= (present-cb-table-bytes (* 64 1024 1024) (* 32 1024 1024)) 0)
                            (= (present-cb-table-bytes (* 64 1024 1024) (* 16 1024 1024)) 0)
                            (= (present-cb-table-bytes (* 128 1024 1024) (* 16 1024 1024)) (* 16 1024 1024))
                            (= (present-gcn-data-bytes-for (* 256 1024 1024) (* 256 1024 1024)) (* 48 1024 1024))
                            (= (present-gcn-data-bytes-for (* 64 1024 1024) (* 64 1024 1024)) (* 12 1024 1024))
                            (= (present-gcn-data-bytes-for (* 8 1024 1024) (* 8 1024 1024)) (* 2 1024 1024))
                            (= (present-gcn-data-bytes-for (* 256 1024 1024) (* 32 1024 1024)) (* 16 1024 1024))
                            (= (present-gcn-data-bytes-for (* 64 1024 1024) (* 32 1024 1024)) (* 16 1024 1024))
                            (= (present-gcn-data-bytes-for (* 64 1024 1024) (* 16 1024 1024)) (* 8 1024 1024))
                            (= (present-gcn-data-bytes-for (* 256 1024 1024) (* 32 1024 1024) (* 4 1024 1024)) (* 4 1024 1024)))
                 (error "present_pdraw: present-cb-table-bytes / present-gcn-data-bytes regime mismatch"))
               ;; (g) a detile block against what binding 2 shows: small blocks fit in both halves of a 16 MiB space, the
               ;; whole range that binding 2 shows stays in the chunk, and no block is larger than it
               (let ((mib (* 1024 1024)))
                 (unless (and (detile-room-p 976 1000 (* 8 mib) (* 16 mib) (* 4 mib))
                              (detile-room-p (* 8 mib) (* 4 mib) (* 16 mib) (* 16 mib) (* 4 mib))
                              (detile-room-p (* 32 mib) (* 16 mib) (* 64 mib) (* 32 mib) (* 16 mib))
                              (not (detile-room-p 0 (+ (* 4 mib) 4) (* 8 mib) (* 16 mib) (* 4 mib)))
                              (not (detile-room-p (* 7 mib) (* 2 mib) (* 8 mib) (* 16 mib) (* 4 mib)))
                              (not (detile-room-p (* 13 mib) 1000 (* 16 mib) (* 16 mib) (* 4 mib)))
                              (not (detile-room-p (* 80 mib) 1000 (* 128 mib) (* 128 mib) (* 64 mib)))
                              (not (detile-room-p 0 (+ (* 16 mib) 4) (* 96 mib) (* 256 mib) (* 48 mib)))
                              (not (detile-room-p 0 4 0 0 0)))
                   (error "present_pdraw: a detile block's room mismatch")))
               (let ((orig-up-sz (symbol-function 'host-vkp-upload-size))
                     (orig-up-ch (symbol-function 'host-vkp-upload-chunk))
                     (orig-gp (symbol-function 'present-guest-put))
                     (orig-gh (symbol-function 'present-guest-bytes-hash))
                     (mc-gp-calls 0)
                     (mc-gp-last-at 0)
                     (mc-b0-hash #x1111)
                     (cc *present-cbufcache*))
                 (unwind-protect
                      (progn
                        (setf (symbol-function 'host-vkp-upload-size) (lambda () (* 256 1024 1024))
                              (symbol-function 'host-vkp-upload-chunk) (lambda () (* 32 1024 1024))
                              (symbol-function 'present-guest-bytes-hash)
                              (lambda (addr bytes)
                                (declare (ignore bytes))
                                (if (= addr #x900000) mc-b0-hash #x2222))
                              (symbol-function 'present-guest-put)
                              (lambda (at addr bytes)
                                (declare (ignore addr bytes))
                                (setq mc-gp-calls (+ mc-gp-calls 1)
                                      mc-gp-last-at at)
                                1))
                        ;; a detile block goes to the next chunk of the slot where this one has no room for what binding 2 shows
                        ;; (16 MiB here); the last chunk, or a block that is too large, has none and moves nothing
                        (let ((mib (* 1024 1024)))
                          (flet ((place (at limit bytes)
                                   (setf (pr-upload-chunk p) (* 32 mib) (pr-upload-limit p) limit)
                                   (present-upload-chunk-at p at)
                                   (list (detile-place p bytes) (pr-upload p))))
                            (unless (and (equal (place 100 (* 96 mib) 1000) '(256 100))
                                         (equal (place (* 17 mib) (* 96 mib) 1000) (list (* 32 mib) (* 32 mib)))
                                         (equal (place (* 81 mib) (* 96 mib) 1000) (list #xFFFFFFFF (* 81 mib)))
                                         (equal (place 0 (* 96 mib) (+ (* 16 mib) 4)) '(#xFFFFFFFF 0)))
                              (error "present_pdraw: a detile block's place mismatch"))))
                        (present-cbuf-invalidate)
                        (gfx-win-wb-reset)
                        (setf (pr-upload-total p) (* 192 1024 1024)
                              (pr-upload-chunk p) (* 32 1024 1024)
                              (pr-upload-limit p) (* 192 1024 1024)
                              (pr-upload-size p) (* 32 1024 1024)
                              (pr-upload p) 0
                              (pcb-tcb-uploads cc) #xFFFFFFFF)
                        (setf (gfx-ref g constant-buffer 0 address) #x900000
                              (gfx-ref g constant-buffer 0 size) 256
                              (gfx-ref g constant-buffer 1 address) #x901000
                              (gfx-ref g constant-buffer 1 size) 256)
                        (let ((hits0 (pcb-tcb-hits cc))
                              (b0-at1 0))
                          ;; Draw 1: bank 0 -> stages into chunk 7 (>= 224 MiB)
                          (multiple-value-bind (ok1 at1)
                              (present-stage-cbufs p g #x10000000000 #x10000 1 0 0 0 0 0 0 0)
                            (declare (ignore at1))
                            (setq b0-at1 mc-gp-last-at)
                            (unless (and (= ok1 1)
                                         (= mc-gp-calls 1)
                                         (>= mc-gp-last-at (* 224 1024 1024))
                                         (< mc-gp-last-at (* 256 1024 1024)))
                              (error "present_pdraw: multi-chunk TCB draw 1 failed (ok=~D gp=~D at=0x~X)"
                                     ok1 mc-gp-calls mc-gp-last-at)))
                          ;; Draw 2: banks 0 + 1 -> continuation misses, bank 0 hits TCB (0 extra put), bank 1 stages
                          (multiple-value-bind (ok2 at2)
                              (present-stage-cbufs p g #x10000000000 #x10000 3 0 0 0 0 0 0 0)
                            (declare (ignore at2))
                            (unless (and (= ok2 1)
                                         (= mc-gp-calls 2)
                                         (= (- (pcb-tcb-hits cc) hits0) 1))
                              (error "present_pdraw: multi-chunk TCB draw 2 did not hit TCB (ok=~D gp=~D hits=~D)"
                                     ok2 mc-gp-calls (- (pcb-tcb-hits cc) hits0))))
                          ;; Draw 3: invalidate bank 0 range (mid-job GPU write, wpg untracked) -> must allocate fresh TCB offset, not overwrite b0-at1
                          (present-cbuf-invalidate-range #x900000 256)
                          (multiple-value-bind (ok3 at3)
                              (present-stage-cbufs p g #x10000000000 #x10000 1 0 0 0 0 0 0 0)
                            (declare (ignore at3))
                            (unless (and (= ok3 1)
                                         (= mc-gp-calls 3)
                                         (= (- (pcb-tcb-hits cc) hits0) 1)
                                         (> mc-gp-last-at b0-at1)
                                         (< mc-gp-last-at (* 256 1024 1024)))
                              (error "present_pdraw: mutated CB did not allocate fresh TCB slot (ok=~D gp=~D at=0x~X old=0x~X)"
                                     ok3 mc-gp-calls mc-gp-last-at b0-at1)))))
                   (setf (symbol-function 'host-vkp-upload-size) orig-up-sz
                         (symbol-function 'host-vkp-upload-chunk) orig-up-ch
                         (symbol-function 'present-guest-put) orig-gp
                         (symbol-function 'present-guest-bytes-hash) orig-gh)))
               ;; (e3) present-stage-cbufs flushes once on upload-slot exhaustion and returns (0 0) cleanly if still too large
               (let ((orig-fl (symbol-function 'present-flush-flip-upload))
                     (orig-fr (symbol-function 'present-frame))
                     (fl-n 0) (fr-n 0)
                     (saved-up (pr-upload p)) (saved-sz (pr-upload-size p)) (saved-lim (pr-upload-limit p)))
                 (unwind-protect
                     (progn
                       (setf (symbol-function 'present-flush-flip-upload)
                             (lambda (pp)
                               (incf fl-n)
                               (setf (pr-cb pp) 0)
                               (present-cb-invalidate pp)
                               nil)
                             (symbol-function 'present-frame)
                             (lambda (pp)
                               (incf fr-n)
                               (setf (pr-cb pp) 1 (pr-upload pp) 0
                                     (pr-uploads pp) (wrap 32 (+ (pr-uploads pp) 1)))
                               nil))
                       (present-cbuf-invalidate)
                       (gfx-win-wb-reset)
                       (setf (gfx-ref g constant-buffer 0 address) #x900000
                             (gfx-ref g constant-buffer 0 size) 256
                             (pr-cb p) 1
                             (pr-upload-size p) (pr-upload-limit p)
                             (pr-upload p) (pr-upload-limit p))
                       (multiple-value-bind (ok-r at-r)
                           (present-stage-cbufs p g #x10000000000 #x10000 1 0 0 0 0 0 0 0)
                         (unless (and (= ok-r 1) (= at-r 0) (= fl-n 1) (= fr-n 1))
                           (error "present_pdraw: cbuf upload exhaustion flush-retry failed (ok=~D at=~D fl=~D fr=~D)"
                                  ok-r at-r fl-n fr-n)))
                       ;; Oversized request: flushes at most once and returns (0 0) without looping
                       (present-cbuf-invalidate)
                       (setf (pr-upload-size p) 64 (pr-upload-limit p) 64 (pr-upload p) 64)
                       (multiple-value-bind (ok-o at-o)
                           (present-stage-cbufs p g #x10000000000 #x10000 1 0 0 0 0 0 0 0)
                         (unless (and (= ok-o 0) (= at-o 0) (= fl-n 2) (= fr-n 2))
                           (error "present_pdraw: oversized cbuf request did not fail cleanly once (ok=~D at=~D fl=~D fr=~D)"
                                  ok-o at-o fl-n fr-n))))
                   (setf (symbol-function 'present-flush-flip-upload) orig-fl
                         (symbol-function 'present-frame) orig-fr
                         (pr-upload p) saved-up (pr-upload-size p) saved-sz (pr-upload-limit p) saved-lim)))
               ;; (e4) compute SSBO: written dispatch range-invalidates only written VA (preserves unrelated TCB/bufcache);
               ;;      read-only SSBO (win-written=0) reuses cached upload via host-vkp-copy-ssbo (1 guest-put across 2 dispatches)
               ;;      and invalidates cleanly on present-stage-signal and present-stage-invalidate-range.
               (let ((orig-gp (symbol-function 'present-guest-put))
                     (orig-gh (symbol-function 'present-guest-bytes-hash))
                     (orig-cs (symbol-function 'host-vkp-copy-ssbo))
                     (orig-cd (symbol-function 'host-vkp-compute-dispatch))
                     (orig-csp (symbol-function 'pair-cs-pipeline))
                     (gp-n 0) (cs-n 0)
                     (saved-up (pr-upload p)))
                 (unwind-protect
                     (progn
                       (setf (symbol-function 'present-guest-put)
                             (lambda (at addr bytes) (declare (ignore at addr bytes)) (incf gp-n) 1)
                             (symbol-function 'present-guest-bytes-hash)
                             (lambda (addr bytes) (declare (ignore addr bytes)) #x1111)
                             (symbol-function 'host-vkp-copy-ssbo)
                             (lambda (dst src bytes) (declare (ignore dst src bytes)) (incf cs-n) 1)
                             (symbol-function 'host-vkp-compute-dispatch)
                             (lambda (pipe dat nw wr gx gy gz) (declare (ignore pipe dat nw wr gx gy gz)) 1)
                             (symbol-function 'pair-cs-pipeline)
                             (lambda (pc k1 k2) (declare (ignore pc k1 k2)) 1))
                       (present-cbuf-invalidate)
                       (present-stage-invalidate)
                       (gfx-win-wb-reset)
                       (setf (pr-open p) 1 (pr-cb p) 1 (pr-upload p) 0)
                       ;; Seed an unrelated VB in *present-bufcache* and unrelated CB in TCB
                       (let ((vb-at (present-stage p #xA10000 256 1)))
                         (unless (/= vb-at #xFFFFFFFF)
                           (error "present_pdraw: (e4) failed to seed unrelated VB"))
                         (setf (gfx-ref g constant-buffer 0 address) #xA20000
                               (gfx-ref g constant-buffer 0 size) 256)
                         (multiple-value-bind (ok-s at-s)
                             (present-stage-cbufs p g #x10000000000 #x10000 1 0 0 0 0 0 0 0)
                           (declare (ignore at-s))
                           (unless (= ok-s 1)
                             (error "present_pdraw: (e4) failed to seed unrelated CB")))
                         ;; Dispatch a written compute SSBO at disjoint VA #xB00000
                         (present-win-reset)
                         (present-win-add #xB00000 4096)
                         (let ((cb-a (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
                               (cb-s (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)))
                           (unless (= (present-compute-dispatch p 1 1 1 1 0 cb-a cb-s #x10000000000 1 0 1) 1)
                             (error "present_pdraw: (e4) written compute dispatch failed"))
                           ;; Unrelated VB must still hit *present-bufcache* without a new guest-put
                           (let ((gp-before gp-n))
                             (unless (and (= (present-stage p #xA10000 256 1) vb-at) (= gp-n gp-before))
                               (error "present_pdraw: (e4) written SSBO wiped unrelated VB cache")))
                           ;; Unrelated CB must still hit TCB without a new guest-put
                           (let ((gp-before gp-n)
                                 (tcb-h0 (pcb-tcb-hits *present-cbufcache*)))
                             (multiple-value-bind (ok-u at-u)
                                 (present-stage-cbufs p g #x10000000000 #x10000 1 0 0 0 0 0 0 0)
                               (declare (ignore at-u))
                               (unless (and (= ok-u 1) (= gp-n gp-before) (= (- (pcb-tcb-hits *present-cbufcache*) tcb-h0) 1))
                                 (error "present_pdraw: (e4) written SSBO wiped unrelated TCB (ok=~D dgp=~D dh=~D)"
                                        ok-u (- gp-n gp-before) (- (pcb-tcb-hits *present-cbufcache*) tcb-h0)))))
                           ;; Read-only compute SSBO at #xC00000: 2 dispatches -> 1 guest-put + 1 GPU copy-ssbo
                           (gfx-win-wb-reset)
                           (present-stage-invalidate)
                           (setq gp-n 0 cs-n 0)
                           (let ((ro-h0 (pros-hits *present-ro-ssbo*)))
                             (present-win-reset)
                             (present-win-add #xC00000 4096)
                             (unless (= (present-compute-dispatch p 1 1 1 1 0 cb-a cb-s #x10000000000 1 0 0) 1)
                               (error "present_pdraw: (e4) RO compute dispatch 1 failed"))
                             (unless (and (= gp-n 1) (= cs-n 0))
                               (error "present_pdraw: (e4) RO dispatch 1 expected gp=1 cs=0, got gp=~D cs=~D" gp-n cs-n))
                             ;; Second RO dispatch hits *present-ro-ssbo* -> 0 extra guest-put, 1 host-vkp-copy-ssbo
                             (present-cbuf-invalidate)
                             (present-win-reset)
                             (present-win-add #xC00000 4096)
                             (unless (= (present-compute-dispatch p 1 1 1 1 0 cb-a cb-s #x10000000000 1 0 0) 1)
                               (error "present_pdraw: (e4) RO compute dispatch 2 failed"))
                             (unless (and (= gp-n 1) (= cs-n 1) (= (- (pros-hits *present-ro-ssbo*) ro-h0) 1))
                               (error "present_pdraw: (e4) RO dispatch 2 did not reuse cache (gp=~D cs=~D hits=~D)"
                                      gp-n cs-n (- (pros-hits *present-ro-ssbo*) ro-h0)))
                             ;; present-stage-invalidate-range invalidates the RO SSBO -> next dispatch re-copies
                             (present-stage-invalidate-range #xC00400 256)
                             (present-cbuf-invalidate)
                             (present-win-reset)
                             (present-win-add #xC00000 4096)
                             (unless (= (present-compute-dispatch p 1 1 1 1 0 cb-a cb-s #x10000000000 1 0 0) 1)
                               (error "present_pdraw: (e4) RO compute dispatch 3 failed"))
                             (unless (and (= gp-n 2) (= cs-n 1))
                               (error "present_pdraw: (e4) range invalidation did not force re-upload (gp=~D cs=~D)" gp-n cs-n))
                             ;; present-stage-signal invalidates the RO SSBO -> next dispatch re-copies
                             (present-stage-signal)
                             (present-cbuf-invalidate)
                             (present-win-reset)
                             (present-win-add #xC00000 4096)
                             (unless (= (present-compute-dispatch p 1 1 1 1 0 cb-a cb-s #x10000000000 1 0 0) 1)
                               (error "present_pdraw: (e4) RO compute dispatch 4 failed"))
                             (unless (and (= gp-n 3) (= cs-n 1))
                               (error "present_pdraw: (e4) present-stage-signal did not force re-upload (gp=~D cs=~D)" gp-n cs-n))))))
                   (setf (symbol-function 'present-guest-put) orig-gp
                         (symbol-function 'present-guest-bytes-hash) orig-gh
                         (symbol-function 'host-vkp-copy-ssbo) orig-cs
                         (symbol-function 'host-vkp-compute-dispatch) orig-cd
                         (symbol-function 'pair-cs-pipeline) orig-csp
                         (pr-upload p) saved-up)
                   (gfx-win-wb-reset)
                   (present-stage-invalidate)
                   (present-cbuf-invalidate)))
               (gfx-win-wb-mark-set 0)
               (unless (= (present-vk-flush-win-wb-marked p) #xFFFFFFFF)
                 (error "present_pdraw: vk marked flush did not fall back when pr-in-flight=1"))
               ;; (f) partial multi-window CBUF overlap merges on GPU via present-vk-merge-wb-overlaps with 0 flushes
               (let ((orig-cs (symbol-function 'host-vkp-copy-ssbo))
                     (cs-log nil))
                 (unwind-protect
                     (progn
                       (setf (symbol-function 'host-vkp-copy-ssbo)
                             (lambda (d s n)
                               (push (list d s n) cs-log)
                               (funcall orig-cs d s n)))
                       (present-cbuf-invalidate)
                       (gfx-win-wb-reset)
                       (gfx-win-wb-record #x730000 512 #x1000) ; older
                       (gfx-win-wb-record #x730100 256 #x2000) ; newer
                       (setf (gfx-ref g constant-buffer 0 address) #x72FF80
                             (gfx-ref g constant-buffer 0 size) 768)
                       (let ((bf-before bf-calls))
                         (multiple-value-bind (mok mat)
                             (present-stage-cbufs p g #x10000000000 #x10000 1 0 0 0 0 0 0 0)
                           (declare (ignore mat))
                           (let* ((calls (nreverse cs-log))
                                  (c0 (first calls))
                                  (c1 (second calls)))
                             (unless (and (= mok 1) (= bf-calls bf-before)
                                          (= (length calls) 2)
                                          (= (second c0) #x1000) (= (third c0) 512)
                                          (= (second c1) #x2000) (= (third c1) 256)
                                          (= (- (first c1) (first c0)) #x100))
                               (error "present_pdraw: partial CBUF GPU merge order/slices failed (ok=~D bf=~D->~D calls=~S)"
                                      mok bf-before bf-calls calls)))))
                       ;; (g) use-tcb = 1 & continuation cache must NOT intercept partial gfx-win-wb overlaps
                       (let ((orig-up-sz (pr-upload-size p)))
                         (present-cbuf-invalidate)
                         (gfx-win-wb-reset)
                         (setf (pr-upload-size p) (* 64 1024 1024))
                         (setf (gfx-ref g constant-buffer 0 address) #x72FF80
                               (gfx-ref g constant-buffer 0 size) 768)
                         ;; First call with no pending wb populates continuation cache + TCB for #x72FF80
                         (present-stage-cbufs p g #x10000000000 #x10000 1 0 0 0 0 0 0 0)
                         ;; Now record a partial overlapping compute writeback window
                         (gfx-win-wb-record #x730000 512 #x1000)
                         (setq cs-log nil)
                         (let ((bf-before bf-calls)
                               (pcb-hits-before (pcb-hits *present-cbufcache*))
                               (tcb-hits-before (pcb-tcb-hits *present-cbufcache*)))
                           (multiple-value-bind (tok tat)
                               (present-stage-cbufs p g #x10000000000 #x10000 1 0 0 0 0 0 0 0)
                             (declare (ignore tat))
                             (setf (pr-upload-size p) orig-up-sz)
                             (let ((calls (nreverse cs-log)))
                               (unless (and (= tok 1)
                                            (= bf-calls bf-before)
                                            (= (pcb-hits *present-cbufcache*) pcb-hits-before)
                                            (= (pcb-tcb-hits *present-cbufcache*) tcb-hits-before)
                                            (= (length calls) 1)
                                            (= (second (first calls)) #x1000)
                                            (= (third (first calls)) 512))
                                 (error "present_pdraw: use-tcb/cont cache intercepted partial wb overlap (ok=~D bf=~D->~D pcb=~D->~D tcb=~D->~D calls=~S)"
                                        tok bf-before bf-calls pcb-hits-before (pcb-hits *present-cbufcache*)
                                        tcb-hits-before (pcb-tcb-hits *present-cbufcache*) calls)))))))
                   (setf (symbol-function 'host-vkp-copy-ssbo) orig-cs)))
               ;; (h) Already-resident compute windows do not double-count against 16 MiB WRITEBACK_SIZE,
               ;;     while a genuinely new or partially-outside window still triggers pre-flush.
               (present-cbuf-invalidate)
               (gfx-win-wb-reset)
               (gfx-win-wb-record #x900000 #xF00000 #x10000) ; 15 MiB resident
               (present-win-reset)
               (present-win-add #x900000 #x200000) ; 2 MiB sub-range inside resident window (15+2 > 16 MiB if double-counted)
               (setq bf-calls 0 *present-stage-record-wb* 1)
               (multiple-value-bind (rok rat)
                   (present-stage-cbufs p g #x10000000000 #x10000 1 0 0 0 1 0 0 0)
                 (declare (ignore rat))
                 (setq *present-stage-record-wb* 0)
                 (unless (and (= rok 1) (= bf-calls 0))
                   (error "present_pdraw: resident 2MiB sub-range triggered spurious pre-flush (ok=~D bf=~D)"
                          rok bf-calls)))
               (present-cbuf-invalidate)
               (present-win-reset)
               (present-win-add #x17FF000 #x200000) ; partially-outside 2 MiB window must pre-flush
               (setq bf-calls 0 *present-stage-record-wb* 1)
               (multiple-value-bind (lok lat)
                   (present-stage-cbufs p g #x10000000000 #x10000 1 0 0 0 1 0 0 0)
                 (declare (ignore lat))
                 (setq *present-stage-record-wb* 0)
                 (unless (and (= lok 1) (= bf-calls 1))
                   (error "present_pdraw: partially-outside 2MiB SSBO did not pre-flush (ok=~D bf=~D)"
                          lok bf-calls)))
               ;; (i) Persistent Vulkan SSBO survives present-flush / present-frame-end without present-before-flush,
               ;;     wraps cleanly via present-before-flush when full, and drains on present-close.
               (let ((orig-cu (symbol-function 'host-vkp-copy-up-to-ssbo))
                     (orig-cs (symbol-function 'host-vkp-copy-ssbo))
                     (orig-ssbo-sz *present-vk-ssbo-size*)
                     (orig-ssbo-ptr *present-vk-ssbo-ptr*)
                     (cu-calls 0)
                     (cs-calls 0))
                 (unwind-protect
                     (progn
                       (setf (symbol-function 'host-vkp-copy-up-to-ssbo)
                             (lambda (so uo nb)
                               (declare (ignore so uo nb))
                               (setq cu-calls (+ cu-calls 1))
                               1)
                             (symbol-function 'host-vkp-copy-ssbo)
                             (lambda (do so nb)
                               (declare (ignore do so nb))
                               (setq cs-calls (+ cs-calls 1))
                               1))
                       (gfx-win-wb-reset)
                       (setq *present-vk-ssbo-size* 4096
                             *present-vk-ssbo-ptr* 0
                             bf-calls 0)
                       (present-frame p)
                       (gfx-win-wb-record #xA10000 1024 #x2000)
                       (present-flush p)
                       (unless (and (= bf-calls 0) (= cu-calls 1)
                                    (= (gfx-win-wb-count) 1)
                                    (= (gfx-win-wb-off 0) (logior #x80000000 0))
                                    (= *present-vk-ssbo-ptr* 1024))
                         (error "present_pdraw: persistent SSBO flush failed (bf=~D cu=~D cnt=~D off=0x~X ptr=~D)"
                                bf-calls cu-calls (gfx-win-wb-count) (gfx-win-wb-off 0) *present-vk-ssbo-ptr*))
                       ;; Second frame-end with already-persisted window: 0 extra copies, 0 before-flush stalls
                       (present-frame-end p 0)
                       (unless (and (= bf-calls 0) (= cu-calls 1) (= (gfx-win-wb-count) 1))
                         (error "present_pdraw: already-persisted SSBO re-copied or stalled on frame-end (bf=~D cu=~D cnt=~D)"
                                bf-calls cu-calls (gfx-win-wb-count)))
                       ;; present-stage on persisted window must NOT return bit-31 offset directly; copies via GPU merge
                       (present-frame p)
                       (let ((st (present-stage p #xA10000 1024 16)))
                         (unless (and (/= st #xFFFFFFFF) (= (logand st #x80000000) 0) (= cs-calls 1))
                           (error "present_pdraw: present-stage on persisted SSBO returned bad offset (st=0x~X cs=~D)"
                                  st cs-calls)))
                       ;; Wrap drain: 3584 bytes won't fit after ptr=1024 in 4096B cap -> must trigger present-before-flush
                       (gfx-win-wb-record #xA20000 3584 #x4000)
                       (present-flush p)
                       (unless (and (= bf-calls 1) (= (gfx-win-wb-count) 0))
                         (error "present_pdraw: persistent SSBO wrap did not fall back to present-before-flush (bf=~D cnt=~D)"
                                bf-calls (gfx-win-wb-count)))
                       ;; Explicit reset after wait + fit check for persisted offset
                       (present-vk-ssbo-reset-if-empty)
                       (unless (= *present-vk-ssbo-ptr* 0)
                         (error "present_pdraw: present-vk-ssbo-reset-if-empty did not reset ptr (~D)"
                                *present-vk-ssbo-ptr*)))
                   (setf (symbol-function 'host-vkp-copy-up-to-ssbo) orig-cu
                         (symbol-function 'host-vkp-copy-ssbo) orig-cs
                         *present-vk-ssbo-size* orig-ssbo-sz
                         *present-vk-ssbo-ptr* orig-ssbo-ptr))
               (present-frame p)))
          (setq *present-stage-record-wb* 0)
          (gfx-win-wb-reset)
          (setf (symbol-function 'present-before-flush) orig-bf)))
      ;; Depth-as-color format aliasing in present-tex-rt-lookup (D32F->R32F, D16->R16, D32FS8->R32F, mismatch reject)
      (let ((orig-sf (symbol-function 'present-surface-vk-format))
            (vk-d32f (vk-value VK_FORMAT_D32_SFLOAT))
            (vk-r32f (vk-value VK_FORMAT_R32_SFLOAT))
            (vk-d16 (vk-value VK_FORMAT_D16_UNORM))
            (vk-r16 (vk-value VK_FORMAT_R16_UNORM))
            (vk-d32fs8 (vk-value VK_FORMAT_D32_SFLOAT_S8_UINT))
            (kind-2d (gfx-code texture-kind d2)))
        (unwind-protect
            (progn
              (setf (symbol-function 'present-surface-vk-format)
                    (lambda (code)
                      (cond ((= code #xFF01) vk-d32f)
                            ((= code #xFF02) vk-d16)
                            ((= code #xFF03) vk-d32fs8)
                            (t (funcall orig-sf code)))))
              (let ((img-d32f (present-target p #x910000 128 128 #xFF01))
                    (img-d16 (present-target p #x920000 128 128 #xFF02))
                    (img-d32fs8 (present-target p #x930000 128 128 #xFF03)))
                (multiple-value-bind (h1 i1)
                    (present-tex-rt-lookup p g #x910000 kind-2d 128 128 1 1 1 vk-r32f 4 0 0 0)
                  (unless (and (= h1 1) (= i1 img-d32f))
                    (error "present_pdraw: D32_SFLOAT -> R32_SFLOAT RT lookup missed (hit=~D img=~D want=~D)"
                           h1 i1 img-d32f)))
                (multiple-value-bind (h2 i2)
                    (present-tex-rt-lookup p g #x920000 kind-2d 128 128 1 1 1 vk-r16 2 0 0 0)
                  (unless (and (= h2 1) (= i2 img-d16))
                    (error "present_pdraw: D16_UNORM -> R16_UNORM RT lookup missed (hit=~D img=~D want=~D)"
                           h2 i2 img-d16)))
                (multiple-value-bind (h3 i3)
                    (present-tex-rt-lookup p g #x930000 kind-2d 128 128 1 1 1 vk-r32f 4 0 0 0)
                  (unless (and (= h3 1) (= i3 img-d32fs8))
                    (error "present_pdraw: D32_SFLOAT_S8_UINT -> R32_SFLOAT RT lookup missed (hit=~D img=~D want=~D)"
                           h3 i3 img-d32fs8)))
                (multiple-value-bind (h4 i4)
                    (present-tex-rt-lookup p g #x920000 kind-2d 128 128 1 1 1 vk-r32f 4 0 0 0)
                  (unless (and (= h4 0) (= i4 0))
                    (error "present_pdraw: D16_UNORM -> R32_SFLOAT mismatch should miss (hit=~D img=~D)" h4 i4)))
                (present-target-forget p #x910000)
                (present-target-forget p #x920000)
                (present-target-forget p #x930000)))
          (setf (symbol-function 'present-surface-vk-format) orig-sf)))
      ;; Batched compute-wb + RT-wb enqueue/overlap checks (silent on pass)
      (present-frame p)
      (setf (pr-in-flight p) 2 (pr-slot p) 0)
      (gfx-win-wb-reset)
      (gfx-win-wb-record #xA00000 4096 #x1000)
      (gfx-win-wb-record #xB00000 2048 #x4000)
      (gfx-win-wb-mark-clear)
      (gfx-win-wb-mark-set 1)
      ;; Overlap guard: #xB00400 overlaps marked window #xB00000..#xB00800; boundary/zero/high-addr/unmarked are disjoint
      (unless (and (= (gfx-win-wb-marked-overlaps-p #xB00400 256) 1)
                   (= (gfx-win-wb-marked-overlaps-p #xB00800 256) 0)
                   (= (gfx-win-wb-marked-overlaps-p #xAFFF00 256) 0)
                   (= (gfx-win-wb-marked-overlaps-p #xB00000 0) 0)
                   (= (gfx-win-wb-marked-overlaps-p #xFFFFFFFFFFFFF000 #x2000) 0)
                   (= (gfx-win-wb-marked-overlaps-p #xA00000 4096) 0)
                   (= (gfx-win-wb-marked-overlaps-p #xC00000 4096) 0))
        (error "present_pdraw: gfx-win-wb-marked-overlaps-p check failed"))
      ;; Enqueue compute-wb without flushing/waiting, then enqueue RT via present-read-rect-enqueue-active
      ;; under low upload-ring headroom (must NOT call present-frame or flush mid-batch), then 1 flush+wait
      (let ((orig-flush (symbol-function 'host-vkp-flush))
            (orig-wait (symbol-function 'host-vkp-wait-last))
            (flush-n 0) (wait-n 0))
        (unwind-protect
            (progn
              (setf (symbol-function 'host-vkp-flush)
                    (lambda () (setq flush-n (+ flush-n 1)) (funcall orig-flush))
                    (symbol-function 'host-vkp-wait-last)
                    (lambda () (setq wait-n (+ wait-n 1)) (funcall orig-wait)))
              (multiple-value-bind (lo tail) (present-vk-enqueue-win-wb-marked p)
                (unless (and (/= lo #xFFFFFFFF) (= tail 2048)
                             (/= (pr-cb p) 0) (= *present-vk-flushing-wb* 1)
                             (= flush-n 0) (= wait-n 0))
                  (error "present_pdraw: vk enqueue-win-wb-marked bad state (lo=~X tail=~D cb=~D fwb=~D f=~D w=~D)"
                         lo tail (pr-cb p) *present-vk-flushing-wb* flush-n wait-n))
                ;; Simulate low upload-ring headroom: present-read-rect-enqueue-active must NOT auto-flush
                (let ((saved-off (pr-upload p))
                      (rt-off (logand (+ tail 255) (lognot 255))))
                  (unless (= rt-off 2048)
                    (error "present_pdraw: aligned rt-off got ~D want 2048" rt-off))
                  (setf (pr-upload p) (- (pr-upload-limit p) 64))
                  (unless (and (= (present-read-rect-enqueue-active p 1 0 0 16 16 rt-off 4 0) 0)
                               (= flush-n 0) (= wait-n 0) (/= (pr-cb p) 0) (= *present-vk-flushing-wb* 1))
                    (error "present_pdraw: present-read-rect-enqueue-active flushed under low headroom (f=~D w=~D)"
                           flush-n wait-n))
                  (setf (pr-upload p) saved-off)
                  (present-read-flush-wait p)
                  (setq *present-vk-flushing-wb* 0)
                  (unless (and (= flush-n 1) (= wait-n 1) (= (pr-cb p) 0))
                    (error "present_pdraw: coalesced flush+wait expected 1/1 (got f=~D w=~D cb=~D)"
                           flush-n wait-n (pr-cb p)))
                  ;; Inactive CB guard: present-read-rect-enqueue-active returns -1 without flushing
                  (unless (and (= (present-read-rect-enqueue-active p 1 0 0 16 16 rt-off 4 0) -1)
                               (= flush-n 1) (= wait-n 1))
                    (error "present_pdraw: present-read-rect-enqueue-active should return -1 when CB inactive")))))
          (setf (symbol-function 'host-vkp-flush) orig-flush
                (symbol-function 'host-vkp-wait-last) orig-wait
                *present-vk-flushing-wb* 0)))
      (gfx-win-wb-reset)
      ;; Shared dynamic-state dirty hint (present-dyn-hint-set/reset) parity checks (silent on pass)
      (let ((a *present-arena*)
            (cb (pr-cb p)))
        (present-cb-invalidate p)
        (present-dyn-hint-set 0)
        ;; When pr-dyn-valid == 0 (new CB / after present-cb-invalidate), hint 0 MUST be ignored and all 6 groups emitted
        (let ((d0 (present-emit-dynamic-state
                   p a cb 0.0 0.0 128.0 128.0 0.0 1.0 0 0 128 128 1 1 2 0 0 7 7 1 0.1 0.2 0.3 0.4)))
          (unless (and (= d0 +present-dyn-all+) (= (present-dyn-hint-get) +present-dyn-all+))
            (error "present_pdraw: dyn-hint=0 with pr-dyn-valid=0 must emit all 6 groups (got ~X hint=~X)"
                   d0 (present-dyn-hint-get))))
        ;; When pr-dyn-valid == 1 and hint == 0, skip all 6 groups EVEN when a non-hinted group (vp) changes
        (let ((sk0 (pr-dyn-skipped p)))
          (present-dyn-hint-set 0)
          (let ((d1 (present-emit-dynamic-state
                     p a cb 0.0 0.0 64.0 64.0 0.0 1.0 0 0 128 128 1 1 2 0 0 7 7 1 0.1 0.2 0.3 0.4)))
            (unless (and (= d1 0) (= (- (pr-dyn-skipped p) sk0) 6) (= (present-dyn-hint-get) +present-dyn-all+))
              (error "present_pdraw: dyn-hint=0 fast skip failed (d1=~X dskip=~D)" d1 (- (pr-dyn-skipped p) sk0)))))
        ;; Next unhinted draw must re-emit the mutated viewport (auto-reset to +present-dyn-all+)
        (let ((d1b (present-emit-dynamic-state
                    p a cb 0.0 0.0 64.0 64.0 0.0 1.0 0 0 128 128 1 1 2 0 0 7 7 1 0.1 0.2 0.3 0.4)))
          (unless (= d1b +present-dyn-vp+)
            (error "present_pdraw: unhinted draw after hint=0 did not emit mutated vp (got ~X)" d1b)))
        ;; When only +present-dyn-sc+ is hinted and both scissor & blend change, only scissor is emitted
        (present-dyn-hint-set +present-dyn-sc+)
        (let ((d2 (present-emit-dynamic-state
                   p a cb 0.0 0.0 64.0 64.0 0.0 1.0 4 4 64 64 1 1 2 0 0 7 7 1 0.9 0.2 0.3 0.4)))
          (unless (= d2 +present-dyn-sc+)
            (error "present_pdraw: dyn-hint scissor-only emit failed (got ~X)" d2)))
        ;; Next unhinted draw emits the mutated blend group
        (let ((d2b (present-emit-dynamic-state
                    p a cb 0.0 0.0 64.0 64.0 0.0 1.0 4 4 64 64 1 1 2 0 0 7 7 1 0.9 0.2 0.3 0.4)))
          (unless (= d2b +present-dyn-blend+)
            (error "present_pdraw: unhinted draw after sc-hint did not emit mutated blend (got ~X)" d2b)))
        ;; Opening a new render pass MUST invalidate pr-dyn-valid so hint=0 re-emits all 6 groups
        (present-end-pass p)
        (setf (pr-pass-cached p) 0)
        (let ((gp (make-gfx)))
          (setf (gfx-ref gp color-target count) 1
                (gfx-ref gp color-target 0 format) #x1F200
                (gfx-ref gp pass width) 64
                (gfx-ref gp pass height) 64
                (gfx-ref gp attachment 0 address) #x500000)
          (unless (= (present-pass p gp) 1)
            (error "present_pdraw: new present-pass failed to open"))
          (unless (= (pr-dyn-valid p) 0)
            (error "present_pdraw: new present-pass did not clear pr-dyn-valid"))
          (present-dyn-hint-set 0)
          (let ((d3 (present-emit-dynamic-state
                     p a cb 0.0 0.0 64.0 64.0 0.0 1.0 4 4 64 64 1 1 2 0 0 7 7 1 0.9 0.2 0.3 0.4)))
            (unless (= d3 +present-dyn-all+)
              (error "present_pdraw: hint=0 after new present-pass must emit all 6 groups (got ~X)" d3)))
          ;; present-clear-draw must leave pr-dyn-valid == 0 so subsequent hint=0 draw re-emits all 6 groups
          (present-clear-draw p gp 0 #xF 0 0 (pr-vs p) (pr-fs p) 0 0 0 64 64)
          (unless (= (pr-dyn-valid p) 0)
            (error "present_pdraw: present-clear-draw did not clear pr-dyn-valid"))
          (present-target-forget p #x500000))
        (vka-reset a))

      ;; Unified present-tmemo / texcache-submit-epoch coherency checks (silent on pass)
      (let* ((ep0 (texcache-submit-epoch 10 5))
             (ep1 (texcache-submit-epoch 10 6)))
        (present-tmemo-invalidate)
        (present-tmemo-store #x1234 #x56 ep0 #xAAA1 #xBBB1)
        (present-rt-tmemo-store #x2345 #x78 ep0 #xCCC1 #xDDD1)
        ;; Intra-submit signal keeps static tmemo hot (texcache-submit-epoch unchanged)
        (texcache-signal)
        (unless (= (texcache-submit-epoch 10 5) ep0)
          (error "present_pdraw: texcache-submit-epoch changed on texcache-signal"))
        (multiple-value-bind (h v s) (present-tmemo-lookup #x1234 #x56 ep0)
          (unless (and (= h 1) (= v #xAAA1) (= s #xBBB1))
            (error "present_pdraw: tmemo missed after intra-submit signal")))
        ;; Submission boundary advances texcache-submit-epoch -> miss
        (multiple-value-bind (h v s) (present-tmemo-lookup #x1234 #x56 ep1)
          (declare (ignore v s))
          (unless (= h 0)
            (error "present_pdraw: tmemo did not miss on submission boundary")))
        ;; RT invalidation misses rt-tmemo while keeping static tmemo hot
        (present-rt-tmemo-invalidate)
        (multiple-value-bind (rh rv rs) (present-rt-tmemo-lookup #x2345 #x78 ep0)
          (declare (ignore rv rs))
          (unless (= rh 0)
            (error "present_pdraw: rt-tmemo did not miss after rt invalidate")))
        (multiple-value-bind (h v s) (present-tmemo-lookup #x1234 #x56 ep0)
          (declare (ignore v s))
          (unless (= h 1)
            (error "present_pdraw: rt invalidate should not wipe static tmemo")))
        ;; Compute writeback (gfx-win-wb-record) invalidates tmemo
        (gfx-win-wb-reset)
        (gfx-win-wb-record #x800000 256 #x400)
        (multiple-value-bind (h v s) (present-tmemo-lookup #x1234 #x56 ep0)
          (declare (ignore v s))
          (unless (= h 0)
            (error "present_pdraw: gfx-win-wb-record did not invalidate tmemo")))
        (gfx-win-wb-reset)
        ;; texcache-uploaded / texcache-reset invalidate tmemo
        (present-tmemo-store #x1234 #x56 ep0 #xAAA2 #xBBB2)
        (texcache-reset)
        (multiple-value-bind (h v s) (present-tmemo-lookup #x1234 #x56 ep0)
          (declare (ignore v s))
          (unless (= h 0)
            (error "present_pdraw: texcache-reset did not invalidate tmemo")))
        (present-tmemo-store #x1234 #x56 ep0 #xAAA3 #xBBB3)
        (let ((tslot (texcache-find #x900000 1 64 64 1 1 0 0 256 16384)))
          (texcache-uploaded tslot))
        (multiple-value-bind (h v s) (present-tmemo-lookup #x1234 #x56 ep0)
          (declare (ignore v s))
          (unless (= h 0)
            (error "present_pdraw: texcache-uploaded did not invalidate tmemo")))
        ;; texcache-find eviction invalidates tmemo
        (texcache-reset)
        (dotimes (k (+texcache-entries+))
          (let ((ts (texcache-find (+ #x1000000 (* k #x4000)) 1 64 64 1 1 0 0 256 16384)))
            (texcache-set-image ts (+ k 1))
            (texcache-uploaded ts)))
        (present-tmemo-store #x1234 #x56 ep0 #xAAA4 #xBBB4)
        (texcache-find #x8000000 1 64 64 1 1 0 0 256 16384)
        (multiple-value-bind (h v s) (present-tmemo-lookup #x1234 #x56 ep0)
          (declare (ignore v s))
          (unless (= h 0)
            (error "present_pdraw: texcache-find eviction did not invalidate tmemo")))
        ;; Expanded capacity: >512 present-tmemo (2048 slots) & >256 present-rt-tmemo (512 slots)
        (present-tmemo-invalidate)
        (let ((t-hits 0) (rt-hits 0))
          (dotimes (k 1024)
            (present-tmemo-store (+ #x10000 (* k 97)) (+ 1 (mod k 15)) ep0 (+ 1000 k) (+ 2000 k)))
          (dotimes (k 1024)
            (multiple-value-bind (h v s) (present-tmemo-lookup (+ #x10000 (* k 97)) (+ 1 (mod k 15)) ep0)
              (when (and (= h 1) (= v (+ 1000 k)) (= s (+ 2000 k)))
                (setq t-hits (+ t-hits 1)))))
          (when (<= t-hits 512)
            (error "present_pdraw: expanded present-tmemo capacity expected >512 hits, got ~D" t-hits))
          (dotimes (k 480)
            (present-rt-tmemo-store (+ #x20000 (* k 97)) (+ 1 (mod k 15)) ep0 (+ 3000 k) (+ 4000 k)))
          (dotimes (k 480)
            (multiple-value-bind (h v s) (present-rt-tmemo-lookup (+ #x20000 (* k 97)) (+ 1 (mod k 15)) ep0)
              (when (and (= h 1) (= v (+ 3000 k)) (= s (+ 4000 k)))
                (setq rt-hits (+ rt-hits 1)))))
          (when (<= rt-hits 256)
            (error "present_pdraw: expanded present-rt-tmemo capacity expected >256 hits, got ~D" rt-hits))))
      (present-win-reset)
      ;; Draw-input GPU-resident compute-wb reuse + partial-overlap merge + stale-cache invalidation (silent on pass)
      (present-frame p)
      (present-stage-invalidate)
      (gfx-win-wb-reset)
      (let ((at0 (present-stage p #xB00000 512 4)))
        (unless (/= at0 #xFFFFFFFF)
          (error "present_pdraw: initial present-stage failed"))
        ;; Record compute writeback overlapping [0xB00080, 0xB00180) (256 B) at upload offset 0x2000
        (gfx-win-wb-record #xB00080 256 #x2000)
        ;; Stale bufcache entry at #xB00000 MUST be invalidated when gfx-win-wb overlaps it
        (multiple-value-bind (bh bslot) (present-bufcache-lookup p #xB00000 512)
          (declare (ignore bslot))
          (unless (= bh #xFFFFFFFF)
            (error "present_pdraw: present-bufcache-lookup returned stale hit ~X across gfx-win-wb" bh)))
        ;; Full-cover direct-bind returns exact offset 0x2000 with 0 upload growth
        (let ((up0 (pr-upload p))
              (at-dir (present-stage p #xB00080 256 4)))
          (unless (and (= at-dir #x2000) (= (pr-upload p) up0))
            (error "present_pdraw: full-cover present-stage direct-bind failed (at=~X up=~D/~D)"
                   at-dir (pr-upload p) up0)))
        ;; Partial-overlap [0xB00000, 0xB00200) GPU-merges via present-stage-merge-wb without flushing
        (let ((db0 *gfx-win-direct-binds*)
              (at-part (present-stage p #xB00000 512 4)))
          (unless (and (/= at-part #xFFFFFFFF) (/= at-part at0) (> *gfx-win-direct-binds* db0))
            (error "present_pdraw: partial-overlap present-stage GPU-merge failed (at=~X db=~D/~D)"
                   at-part *gfx-win-direct-binds* db0)))
        ;; Stale vrepack entry overlapping gfx-win-wb MUST also miss
        (present-vrepack-store p #xB00000 512 4 #x1F202 128 #x3000 0)
        (multiple-value-bind (vh vslot) (present-vrepack-lookup p #xB00000 4 #x1F202 128)
          (declare (ignore vslot))
          (unless (= vh #xFFFFFFFF)
            (error "present_pdraw: present-vrepack-lookup returned stale hit ~X across gfx-win-wb" vh)))
        ;; Stale ibmax entry overlapping gfx-win-wb MUST also miss
        (present-ibmax-store #xB00000 128 2 42)
        (let ((ih (present-ibmax-lookup p #xB00000 128 2)))
          (unless (= ih #xFFFFFFFF)
            (error "present_pdraw: present-ibmax-lookup returned stale hit ~D across gfx-win-wb" ih))))
      (gfx-win-wb-reset)
      ;; Hoisted vk-repack-span checks (count=0 no-op, stride=0 broadcast, strided 3-component)
      ;; and >256-entry present-vrepack cache hit + range invalidation
      (let ((sb (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
            (db (make-array 64 :element-type '(unsigned-byte 8) :initial-element #xAA))
            (code #x1F202))
        ;; 1. count=0 is a clean no-op
        (vk-repack-span code :vertex 0 sb 12 db 4)
        (unless (= (aref db 0) #xAA)
          (error "present_pdraw: vk-repack-span count=0 mutated dst"))
        ;; 2. strided 3-element repack (test-pdraw-vtx-repack8: guest bytes [w,x,z,y] -> host [x,y,z,w])
        (setf (aref sb 0) #x11 (aref sb 1) #x22 (aref sb 2) #x33 (aref sb 3) #x44
              (aref sb 12) #x55 (aref sb 13) #x66 (aref sb 14) #x77 (aref sb 15) #x88
              (aref sb 24) #x99 (aref sb 25) #xAA (aref sb 26) #xBB (aref sb 27) #xCC)
        (vk-repack-span code :vertex 3 sb 12 db 4)
        (unless (and (= (aref db 0) #x22) (= (aref db 1) #x44) (= (aref db 2) #x33) (= (aref db 3) #x11)
                     (= (aref db 4) #x66) (= (aref db 5) #x88) (= (aref db 6) #x77) (= (aref db 7) #x55)
                     (= (aref db 8) #xAA) (= (aref db 9) #xCC) (= (aref db 10) #xBB) (= (aref db 11) #x99))
          (error "present_pdraw: vk-repack-span strided mismatch"))
        ;; 3. stride=0 broadcasts element 0 without corruption
        (vk-repack-span code :vertex 3 sb 0 db 4)
        (unless (and (= (aref db 0) #x22) (= (aref db 4) #x22) (= (aref db 8) #x22)
                     (= (aref db 1) #x44) (= (aref db 5) #x44) (= (aref db 9) #x44)
                     (= (aref db 2) #x33) (= (aref db 6) #x33) (= (aref db 10) #x33)
                     (= (aref db 3) #x11) (= (aref db 7) #x11) (= (aref db 11) #x11))
          (error "present_pdraw: vk-repack-span stride=0 mismatch"))
        ;; 4. >256-entry present-vrepack cache (400 distinct streams all hit, then selective invalidate)
        (present-vrepack-reset-ring)
        (let ((hits 0))
          (dotimes (i 400)
            (let ((ga (+ #x200000 (* i 64)))
                  (off (present-upload-block p 16)))
              (multiple-value-bind (h sl) (present-vrepack-lookup p ga 12 code 4)
                (declare (ignore h))
                (present-vrepack-store p ga 48 12 code 4 off sl))))
          (dotimes (i 400)
            (let ((ga (+ #x200000 (* i 64))))
              (multiple-value-bind (h sl) (present-vrepack-lookup p ga 12 code 4)
                (declare (ignore sl))
                (when (/= h #xFFFFFFFF)
                  (setq hits (+ hits 1))))))
          (unless (= hits 400)
            (error "present_pdraw: 1024-entry vrepack cache hit only ~D/400 entries" hits))
          (present-vrepack-invalidate-range (+ #x200000 (* 100 64)) 64)
          (multiple-value-bind (h100 sl100) (present-vrepack-lookup p (+ #x200000 (* 100 64)) 12 code 4)
            (declare (ignore sl100))
            (unless (= h100 #xFFFFFFFF)
              (error "present_pdraw: vrepack range invalidate missed entry 100")))
          (multiple-value-bind (h101 sl101) (present-vrepack-lookup p (+ #x200000 (* 101 64)) 12 code 4)
            (declare (ignore sl101))
            (when (= h101 #xFFFFFFFF)
              (error "present_pdraw: vrepack range invalidate evicted unrelated entry 101")))))
      ;; 5. present-draw-repack-verts pre-pass: overlapping gfx-win-wb flushes and returns 0
      ;;    WITHOUT mutating GFX or populating *present-vrepack* so caller retry sees pristine GFX
      (let ((rgfx (make-gfx))
            (orig-bf (symbol-function 'present-before-flush))
            (bf-calls 0))
        (setf (gfx-ref rgfx vertex-binding count) 1
              (gfx-ref rgfx vertex-binding 0 stride) 12
              (gfx-ref rgfx vertex-binding 0 input-rate) (gfx-code input-rate vertex)
              (gfx-ref rgfx vertex-binding 0 divisor) 1
              (gfx-ref rgfx vertex-buffer 0 address) #xD00000
              (gfx-ref rgfx vertex-buffer 0 size) 64
              (gfx-ref rgfx vertex-attribute 0 enable) 1
              (gfx-ref rgfx vertex-attribute 0 binding) 0
              (gfx-ref rgfx vertex-attribute 0 offset) 8
              (gfx-ref rgfx vertex-attribute 0 format) #x1F202
              (aref (pr-vb-staged p) 0) 64)
        (present-vrepack-reset-ring)
        (gfx-win-wb-reset)
        (gfx-win-wb-record #xD00000 64 #x1000)
        (unwind-protect
            (progn
              (setf (symbol-function 'present-before-flush)
                    (lambda (pr)
                      (setq bf-calls (+ bf-calls 1))
                      (setf (pr-uploads pr) (+ (pr-uploads pr) 1))
                      (gfx-win-wb-reset)
                      nil))
              (let ((rc (present-draw-repack-verts p rgfx)))
                (multiple-value-bind (rh rsl) (present-vrepack-lookup p #xD00008 12 #x1F202 4)
                  (declare (ignore rsl))
                  (unless (and (= rc 0) (= bf-calls 1)
                               (= (gfx-ref rgfx vertex-attribute 0 binding) 0)
                               (= (gfx-ref rgfx vertex-attribute 0 offset) 8)
                               (= rh #xFFFFFFFF))
                    (error "present_pdraw: repack pre-pass failed (rc=~D bf=~D b=~D off=~D rh=~X)"
                           rc bf-calls (gfx-ref rgfx vertex-attribute 0 binding)
                           (gfx-ref rgfx vertex-attribute 0 offset) rh)))))
          (setf (symbol-function 'present-before-flush) orig-bf)
          (gfx-win-wb-reset)))
      ;; present-format-srgb-p (sibling), present-format-is-srgb-p, and present-format-compare-p
      (flet ((chk-fmt (label got want)
               (if (eq got want)
                   (format t "ok ~A~%" label)
                   (error "present_pdraw: FAIL ~A: got ~S, want ~S" label got want))))
        (chk-fmt "vk present-format-srgb-p true for linear R8G8B8A8_UNORM sibling"
                 (present-format-srgb-p (vk-value VK_FORMAT_R8G8B8A8_UNORM)) t)
        (chk-fmt "vk present-format-srgb-p nil for R8G8B8A8_SRGB"
                 (present-format-srgb-p (vk-value VK_FORMAT_R8G8B8A8_SRGB)) nil)
        (chk-fmt "vk present-format-is-srgb-p true for R8G8B8A8_SRGB"
                 (present-format-is-srgb-p (vk-value VK_FORMAT_R8G8B8A8_SRGB)) t)
        (chk-fmt "vk present-format-is-srgb-p true for BC1_RGB_SRGB_BLOCK"
                 (present-format-is-srgb-p (vk-value VK_FORMAT_BC1_RGB_SRGB_BLOCK)) t)
        (chk-fmt "vk present-format-is-srgb-p nil for R8G8B8A8_UNORM"
                 (present-format-is-srgb-p (vk-value VK_FORMAT_R8G8B8A8_UNORM)) nil)
        (chk-fmt "vk present-format-is-srgb-p nil for R16_UNORM"
                 (present-format-is-srgb-p (vk-value VK_FORMAT_R16_UNORM)) nil)
        (chk-fmt "vk present-format-is-srgb-p nil for R32_SFLOAT"
                 (present-format-is-srgb-p (vk-value VK_FORMAT_R32_SFLOAT)) nil)
        (chk-fmt "vk present-format-is-srgb-p nil for R32_UINT"
                 (present-format-is-srgb-p (vk-value VK_FORMAT_R32_UINT)) nil)
        (chk-fmt "vk present-format-is-srgb-p nil for D32_SFLOAT"
                 (present-format-is-srgb-p (vk-value VK_FORMAT_D32_SFLOAT)) nil)
        (chk-fmt "vk present-format-compare-p true for D16_UNORM"
                 (present-format-compare-p (vk-value VK_FORMAT_D16_UNORM)) t)
        (chk-fmt "vk present-format-compare-p true for D32_SFLOAT"
                 (present-format-compare-p (vk-value VK_FORMAT_D32_SFLOAT)) t)
        (chk-fmt "vk present-format-compare-p nil for R32_SFLOAT"
                 (present-format-compare-p (vk-value VK_FORMAT_R32_SFLOAT)) nil)
        (chk-fmt "vk present-format-compare-p nil for R16_UNORM"
                 (present-format-compare-p (vk-value VK_FORMAT_R16_UNORM)) nil)
        (chk-fmt "vk present-format-compare-p nil for R8G8B8A8_UNORM"
                 (present-format-compare-p (vk-value VK_FORMAT_R8G8B8A8_UNORM)) nil)
        (chk-fmt "vk present-format-compare-p nil for R32_UINT"
                 (present-format-compare-p (vk-value VK_FORMAT_R32_UINT)) nil)
        (chk-fmt "vk present-format-compare-p nil for R8G8B8A8_SRGB"
                 (present-format-compare-p (vk-value VK_FORMAT_R8G8B8A8_SRGB)) nil)
        (chk-fmt "vk present-vk-storage-format maps 1..11 + unsupported"
                 (and (= (present-vk-storage-format (vk-value VK_FORMAT_R32G32B32A32_SFLOAT)) 1)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_R16G16B16A16_SFLOAT)) 2)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_R32_SFLOAT)) 3)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_R8G8B8A8_UNORM)) 4)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_R8G8B8A8_SRGB)) 4)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_R8G8B8A8_SNORM)) 5)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_R32_UINT)) 6)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_R32_SINT)) 7)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_R32G32B32A32_UINT)) 8)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_R32G32B32A32_SINT)) 9)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_R16G16B16A16_UINT)) 10)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_R8G8B8A8_UINT)) 11)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_B8G8R8A8_UNORM)) 12)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_B8G8R8A8_SRGB)) 12)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_B10G11R11_UFLOAT_PACK32)) 12)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_A2B10G10R10_UNORM_PACK32)) 12)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_R16G16_SFLOAT)) 12)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_R16G16_UINT)) 13)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_R16G16_SINT)) 14)
                      (= (present-vk-storage-format (vk-value VK_FORMAT_D32_SFLOAT)) 0))
                 t)
        (chk-fmt "vk present-blit-needs-srgb-preserve-p matches _SRGB -> _UNORM pairs only"
                 (and (present-blit-needs-srgb-preserve-p (vk-value VK_FORMAT_R8G8B8A8_SRGB) (vk-value VK_FORMAT_R8G8B8A8_UNORM))
                      (present-blit-needs-srgb-preserve-p (vk-value VK_FORMAT_R8G8B8A8_SRGB) (vk-value VK_FORMAT_B8G8R8A8_UNORM))
                      (present-blit-needs-srgb-preserve-p (vk-value VK_FORMAT_B8G8R8A8_SRGB) (vk-value VK_FORMAT_B8G8R8A8_UNORM))
                      (not (present-blit-needs-srgb-preserve-p (vk-value VK_FORMAT_R8G8B8A8_SRGB) (vk-value VK_FORMAT_R8G8B8A8_SRGB)))
                      (not (present-blit-needs-srgb-preserve-p (vk-value VK_FORMAT_R8G8B8A8_UNORM) (vk-value VK_FORMAT_B8G8R8A8_UNORM)))
                      (not (present-blit-needs-srgb-preserve-p (vk-value VK_FORMAT_R8G8B8A8_UNORM) (vk-value VK_FORMAT_R8G8B8A8_UNORM))))
                 t))
      ;; 6. Vulkan compute CB banks b8..b17 zeroing + SSBO dynamic staging & overflow refusal (silent on pass)
      (let ((g *present-vk-cs-gfx*)
              (addrs (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
              (sizes (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)))
          (setf (gfx-ref g constant-buffer 9 address) #xDEAD0000
                (gfx-ref g constant-buffer 9 size) 256)
          ;; Zero banks 8..17 on compute dispatch and stage all 18 bank bits cleanly
          (dotimes (b 18)
            (setf (gfx-ref g constant-buffer b address) (if (and (< b 8) (logbitp b #x3FFFF)) (aref addrs b) 0)
                  (gfx-ref g constant-buffer b size) (if (and (< b 8) (logbitp b #x3FFFF)) (aref sizes b) 0)))
          (unless (and (= (gfx-ref g constant-buffer 9 address) 0)
                       (= (gfx-ref g constant-buffer 9 size) 0))
            (error "present_pdraw: compute b9 not zeroed"))
          (present-cbuf-invalidate)
          (present-win-reset)
          (multiple-value-bind (ok at) (present-stage-cbufs p g #x8000000000 #x10000 #x3FFFF 0 0 0 0 0 0 0)
            (declare (ignore at))
            (unless (= ok 1)
              (error "present_pdraw: present-stage-cbufs 18-bank mask #x3FFFF failed")))
          ;; Oversized read-only SSBO (>32 MiB) must refuse cleanly (ok=0), never silently truncate
          (present-cbuf-invalidate)
          (present-ro-ssbo-reset)
          (present-win-reset)
          ;; Mid-stage VK abort: win-need == max-bytes passes pre-check, 1st window stages, 2nd fails sz > avail inside dotimes -> ok=0 and 1st window NOT published
          (let ((ssbo-max (host-vkp-ssbo-size)))
            (present-win-add #x180000 4096)
            (present-win-add #x200000 (- ssbo-max 4096)))
          (setq *present-stage-record-wb* 0)
          (multiple-value-bind (ok at) (present-stage-cbufs p g #x8000000000 #x10000 1 0 0 0 1 0 0 0)
            (declare (ignore at))
            (unless (= ok 0)
              (error "present_pdraw: mid-stage VK abort should return ok=0 (got ok=~D)" ok)))
          (multiple-value-bind (ro-off _s) (present-ro-ssbo-lookup p #x180000 4096 1)
            (declare (ignore _s))
            (unless (and (= ro-off #xFFFFFFFF) (= (pros-active *present-ro-ssbo*) 0))
              (error "present_pdraw: mid-stage VK abort poisoned *present-ro-ssbo* (off=~D active=~D)"
                     ro-off (pros-active *present-ro-ssbo*))))
          ;; present-wpg-tracked-p=1 + present-wpg-mark-range invalidates *present-ro-ssbo*
          (present-ro-ssbo-reset)
          (present-wpg-set-tracked 1)
          (present-win-reset)
          (present-win-add #x190000 4096)
          (multiple-value-bind (ok at) (present-stage-cbufs p g #x8000000000 #x10000 1 0 0 0 1 0 0 0)
            (declare (ignore at))
            (unless (= ok 1)
              (error "present_pdraw: RO stage with wpg-tracked=1 failed")))
          (present-wpg-mark-range #x190200 64)
          (multiple-value-bind (ro-off _s) (present-ro-ssbo-lookup p #x190000 4096 1)
            (declare (ignore _s))
            (present-wpg-set-tracked 0)
            (unless (= ro-off #xFFFFFFFF)
              (error "present_pdraw: present-wpg-mark-range did not invalidate *present-ro-ssbo*")))
          (present-cbuf-invalidate)
          (present-win-reset)
          (present-win-add #x100000 (* 40 1024 1024))
          (setq *present-stage-record-wb* 0)
          (multiple-value-bind (ok at) (present-stage-cbufs p g #x8000000000 #x10000 1 0 0 0 1 0 0 0)
            (declare (ignore at))
            (unless (= ok 0)
              (error "present_pdraw: oversized 40 MiB read-only SSBO should refuse (got ok=~D)" ok)))
          ;; Writable SSBO >16 MiB (exceeding WRITEBACK_SIZE) must refuse cleanly (ok=0)
          (present-cbuf-invalidate)
          (present-win-reset)
          (present-win-add #x100000 (* 20 1024 1024))
          (setq *present-stage-record-wb* 1)
          (multiple-value-bind (ok at) (present-stage-cbufs p g #x8000000000 #x10000 1 0 0 0 1 0 0 0)
            (declare (ignore at))
            (setq *present-stage-record-wb* 0)
            (unless (= ok 0)
              (error "present_pdraw: oversized 20 MiB writable SSBO should refuse (got ok=~D)" ok)))
          (present-win-reset)
          ;; Tessellation draw-key must exactly match present-pipeline-key on the normalized pass gfx.
          (let ((pg (make-gfx)))
            (setf (gfx-ref g primitive topology) (gfx-code topology patch-list)
                  (gfx-ref g primitive patch-points) 3)
            (gfx-copy-draw-state pg g)
            (setf (gfx-ref pg program (gfx-code shade-stage vertex) identity) #x111
                  (gfx-ref pg program (gfx-code shade-stage fragment) identity) #x222
                  (gfx-ref pg program (gfx-code shade-stage tess-control) identity) #x333
                  (gfx-ref pg program (gfx-code shade-stage tess-eval) identity) #x444
                  (gfx-ref pg program (gfx-code shade-stage vertex) prefix) 0
                  (gfx-ref pg program (gfx-code shade-stage fragment) prefix) 0
                  (gfx-ref pg program (gfx-code shade-stage tess-control) prefix) 0
                  (gfx-ref pg program (gfx-code shade-stage tess-eval) prefix) 0
                  (gfx-ref pg color-target count) (present::pr-pass-count p)
                  (gfx-ref pg blend count) (present::pr-pass-count p)
                  (gfx-ref pg viewport count) 1
                  (gfx-ref pg scissor count) 1
                  (gfx-ref pg multisample samples) 1)
            (dotimes (ci 4)
              (setf (gfx-ref pg color-target ci format)
                    (if (= (aref (present::pr-pass-color p) ci) 0) 0
                        (present::present-surface-vk-format (gfx-ref g color-target ci format)))))
            (when (= (present::pr-pass-depth p) 0)
              (setf (gfx-ref pg depth-target format) 0 (gfx-ref pg depth-target stencil-format) 0 (gfx-ref pg stencil test) 0))
            (unless (= (present-draw-key p g #x111 #x222 #x333 #x444) (present-pipeline-key pg))
              (error "present_pdraw: present-draw-key mismatch with present-pipeline-key for tessellation"))
            (setf (gfx-ref pg program (gfx-code shade-stage geometry) identity) #x555
                  (gfx-ref pg program (gfx-code shade-stage geometry) prefix) 0)
            (unless (= (present-draw-key p g #x111 #x222 #x333 #x444 #x555) (present-pipeline-key pg))
              (error "present_pdraw: present-draw-key mismatch with present-pipeline-key for a geometry stage")))
          ;; Upload-derived VB cap: 2 MiB VB stages whole when upload chunk permits, and clamps cleanly when chunk is small.
          (let ((saved-ch (present::pr-upload-chunk p))
                (saved-lim (present::pr-upload-limit p))
                (saved-cut present::*present-input-cut*)
                (saved-said present::*present-input-cut-said*))
            (unwind-protect
                (progn
                  (setq present::*present-input-cut-said* 1)
                  (setf (present::pr-upload-chunk p) #x2000000
                        (present::pr-upload-limit p) #x2000000)
                  (unless (= (present::present-vb-cap p) #x1000000)
                    (error "present_pdraw: expected 16 MiB vb-cap for 32 MiB chunk, got ~D" (present::present-vb-cap p)))
                  (unless (= (present::present-stage-vb-bytes #x200000 (present::present-vb-cap p)) #x200000)
                    (error "present_pdraw: 2 MiB VB should not be truncated when vb-cap is 16 MiB"))
                  (setf (present::pr-upload-chunk p) #x200000
                        (present::pr-upload-limit p) #x200000)
                  (unless (= (present::present-vb-cap p) #x100000)
                    (error "present_pdraw: expected 1 MiB vb-cap for 2 MiB chunk, got ~D" (present::present-vb-cap p)))
                  (unless (= (present::present-stage-vb-bytes #x200000 (present::present-vb-cap p)) #x100000)
                    (error "present_pdraw: 2 MiB VB must clamp to 1 MiB when upload chunk is 2 MiB"))
                  (setf (present::pr-upload-chunk p) #x80000
                        (present::pr-upload-limit p) #x80000)
                  (unless (= (present::present-vb-cap p) #x40000)
                    (error "present_pdraw: expected 256 KiB vb-cap for 512 KiB chunk, got ~D" (present::present-vb-cap p))))
              (setf (present::pr-upload-chunk p) saved-ch
                    (present::pr-upload-limit p) saved-lim
                    present::*present-input-cut* saved-cut
                    present::*present-input-cut-said* saved-said))))
      ;; Mocked VK slot-exhaustion retry in present-vk-tex-commit: evicts unpinned LRU victim, skips pinned & active slot
      (present::texcache-reset)
      (let* ((s0 (present::texcache-find #x110000 #x18116 32 32 1 1 10 2 128 4096))
             (s1 (present::texcache-find #x120000 #x18116 32 32 1 1 10 2 128 4096))
             (s2 (present::texcache-find #x130000 #x18116 32 32 1 1 10 2 128 4096))
             (orig-tex (symbol-function 'present::host-vkp-texture))
             (orig-free (symbol-function 'present::host-vkp-image-free))
             (orig-use (symbol-function 'present::host-vkp-image-use))
             (orig-copy (symbol-function 'present::host-vkp-texture-copy))
             (calls 0)
             (freed 0))
        (present::texcache-set-image s0 501)
        (present::texcache-set-image s1 502)
        (present::texcache-pin-reset)
        (present::texcache-pin-image 501)
        (unwind-protect
            (progn
              (setf (symbol-function 'present::host-vkp-texture)
                    (lambda (bw bh bd ly lv f fl)
                      (declare (ignore bw bh bd ly lv f fl))
                      (setq calls (+ calls 1))
                      (if (= calls 1) 0 777)))
              (setf (symbol-function 'present::host-vkp-image-free)
                    (lambda (im) (setq freed im) nil))
              (setf (symbol-function 'present::host-vkp-image-use)
                    (lambda (im u) (declare (ignore im u)) nil))
              (setf (symbol-function 'present::host-vkp-texture-copy)
                    (lambda (im lv ly w h d dst) (declare (ignore im lv ly w h d dst)) nil))
              (let ((got (present::present-vk-tex-commit p 0 32 32 1 1 1 37 0 0 0 0 0 32 32 1 0 0 0 0 s2)))
                (unless (and (= got 777) (= calls 2) (= freed 502)
                             (= (present::texcache-image s0) 501)
                             (= (present::texcache-image s1) 0))
                  (error "present_pdraw: VK slot-exhaustion retry failed (got=~D calls=~D freed=~D s0=~D s1=~D)"
                         got calls freed (present::texcache-image s0) (present::texcache-image s1)))))
          (setf (symbol-function 'present::host-vkp-texture) orig-tex
                (symbol-function 'present::host-vkp-image-free) orig-free
                (symbol-function 'present::host-vkp-image-use) orig-use
                (symbol-function 'present::host-vkp-texture-copy) orig-copy)
          (present::texcache-pin-reset)))
      ;; Verify tmemo-hit image pinning + present-vkcache-pin-stage held-stage pinning survive same-draw texcache-evict-lru
      (present::texcache-reset)
      (present::present-tmemo-invalidate)
      (let* ((s0 (present::texcache-find #x140000 #x18116 32 32 1 1 10 2 128 4096))
             (s1 (present::texcache-find #x150000 #x18116 32 32 1 1 10 2 128 4096)))
        (present::texcache-set-image s0 901)
        (present::texcache-set-image s1 902)
        (present::present-tmemo-store #xAA 1 42 #x1111 #x2222 901)
        (present::texcache-pin-reset)
        (multiple-value-bind (mhit mview msmp mimg) (present::present-tmemo-lookup #xAA 1 42)
          (declare (ignore mview msmp))
          (unless (and (= mhit 1) (= mimg 901))
            (error "present_pdraw: tmemo-lookup did not return stored image (hit=~D img=~D)" mhit mimg))
          (present::texcache-pin-image mimg))
        (multiple-value-bind (eslot eimg) (present::texcache-evict-lru (+texcache-entries+))
          (unless (and (= eslot s1) (= eimg 902) (= (present::texcache-image s0) 901))
            (error "present_pdraw: tmemo-hit image 901 was not protected from eviction (eslot=~D eimg=~D)" eslot eimg)))
        ;; Held-stage pinning via present-tex-set-unit + present-vkcache-pin-stage
        (present::texcache-pin-reset)
        (present::present-tex-set-unit 3 #x3333 #x4444 901)
        ;; Dropping an unrelated image must preserve vkc-unit-images[3]
        (present::present-tex-views-drop p 999)
        (unless (= (aref (present::vkc-unit-images present::*present-vkcache*) 3) 901)
          (error "present_pdraw: present-tex-views-drop on unrelated image cleared vkc-unit-images[3]"))
        (present::present-vkcache-pin-stage (ash 1 3))
        (multiple-value-bind (eslot eimg) (present::texcache-evict-lru (+texcache-entries+))
          (unless (and (= eslot (+texcache-entries+)) (= eimg 0))
            (error "present_pdraw: held-stage image 901 was not protected by present-vkcache-pin-stage (eslot=~D eimg=~D)"
                   eslot eimg)))
        (present::texcache-pin-reset))
      ;; Vulkan present-cbuf-match-p refuses cached SSBO window when gfx-win-wb overlaps it,
      ;; and present-stage-cbufs leaves pcb-valid = 0 when a staged window hits gfx-win-wb.
      (let ((wg (make-gfx)))
        (present-cbuf-invalidate)
        (gfx-win-wb-reset)
        (present-win-reset)
        (present-win-add #xC00000 256)
        (multiple-value-bind (ok1 at1)
            (present-stage-cbufs p wg #x100000000 65536 0 0 0 0 1 0 0 0)
          (declare (ignore at1))
          (unless (and (= ok1 1) (= (present::pcb-valid present::*present-cbufcache*) 1))
            (error "present_pdraw: initial SSBO stage did not populate pcb-valid"))
          (unless (= (present::present-cbuf-match-p present::*present-cbufcache* p wg #x100000000 65536 0 0 0 0 0 0 1) 1)
            (error "present_pdraw: present-cbuf-match-p missed clean SSBO window"))
          ;; Recording a pending gfx-win-wb overlapping #xC00000 MUST make present-cbuf-match-p miss!
          (gfx-win-wb-record #xC00000 256 #x4000)
          (unless (= (present::present-cbuf-match-p present::*present-cbufcache* p wg #x100000000 65536 0 0 0 0 0 0 1) 0)
            (error "present_pdraw: present-cbuf-match-p returned stale hit across gfx-win-wb"))
          ;; Re-staging while gfx-win-wb overlaps #xC00000 must leave pcb-valid = 0 (arm-ok = 0)
          (multiple-value-bind (ok2 at2)
              (present-stage-cbufs p wg #x100000000 65536 0 0 0 0 1 0 0 0)
            (declare (ignore at2))
            (unless (and (= ok2 1) (= (present::pcb-valid present::*present-cbufcache*) 0))
              (error "present_pdraw: present-stage-cbufs cached pcb-valid=1 across gfx-win-wb"))))
        (gfx-win-wb-reset)
        (present-win-reset)
        (present-cbuf-invalidate))
      ;; Intra-job unarmed caching (bit 63 + non-zero clock) & in-flight fault (clk=0) non-caching
      ;; in Vulkan TCB, pcb-valid, and bufcache.
      (let ((orig-arm (symbol-function 'present::present-wpg-arm-guest))
            (orig-clk (symbol-function 'present::present-wpg-hw-clock))
            (orig-rst (symbol-function 'present::present-wpg-hw-reset))
            (orig-ws  (symbol-function 'present::present-wpg-guest-written-since-p))
            (arm-rc 0)
            (arm-fn nil)
            (mock-clk 50)
            (cg (make-gfx)))
        (unwind-protect
            (progn
              (setf (symbol-function 'present::present-wpg-hw-clock) (lambda () mock-clk)
                    (symbol-function 'present::present-wpg-hw-reset) (lambda () nil)
                    (symbol-function 'present::present-wpg-guest-written-since-p)
                    (lambda (a b s) (declare (ignore a b)) (if (= s mock-clk) 0 1))
                    (symbol-function 'present::present-wpg-arm-guest)
                    (lambda (a b) (if arm-fn (funcall arm-fn a b) arm-rc)))
              (present-wpg-set-hw 1)
              (present-cbuf-invalidate)
              (present-stage-invalidate)
              (gfx-win-wb-reset)
              ;; 1. bufcache: clk=0 refuses cache; intrajob (bit 63 + clk) hits intra-job, drops on signal; HW-watched survives
              (multiple-value-bind (mf slf) (present-bufcache-lookup p #xD00000 256)
                (declare (ignore mf))
                (present-bufcache-store p #xD00000 256 64 slf 0))
              (multiple-value-bind (of sf) (present-bufcache-lookup p #xD00000 256)
                (declare (ignore sf))
                (unless (= of #xFFFFFFFF)
                  (error "present_pdraw: wseen=0 (in-flight) cached bufcache (of=~X)" of)))
              (multiple-value-bind (m0 sl0) (present-bufcache-lookup p #xD10000 256)
                (declare (ignore m0))
                (present-bufcache-store p #xD10000 256 128 sl0 (logior #x8000000000000000 50)))
              (multiple-value-bind (m1 sl1) (present-bufcache-lookup p #xD20000 256)
                (declare (ignore m1))
                (present-bufcache-store p #xD20000 256 384 sl1 50))
              (multiple-value-bind (o0 s0) (present-bufcache-lookup p #xD10000 256)
                (declare (ignore s0))
                (unless (= o0 128)
                  (error "present_pdraw: intrajob bufcache missed (o0=~X)" o0)))
              (present-stage-signal)
              (multiple-value-bind (o1 s1) (present-bufcache-lookup p #xD10000 256)
                (declare (ignore s1))
                (unless (= o1 #xFFFFFFFF)
                  (error "present_pdraw: present-stage-signal did not drop intrajob bufcache (o1=~X)" o1)))
              (multiple-value-bind (o2 s2) (present-bufcache-lookup p #xD20000 256)
                (declare (ignore s2))
                (unless (= o2 384)
                  (error "present_pdraw: present-stage-signal dropped HW-watched bufcache (o2=~X)" o2)))
              ;; 2. Vulkan present-stage-cbufs with clk=0 (in-flight fault) MUST NOT cache pcb-valid=1
              (setf (gfx-ref cg constant-buffer 0 address) #xD30000
                    (gfx-ref cg constant-buffer 0 size) 256)
              (setq mock-clk 0 arm-rc 1)
              (multiple-value-bind (okf atf) (present-stage-cbufs p cg #x100000000 65536 1 0 0 0 0 0 0 0)
                (declare (ignore atf))
                (unless (and (= okf 1) (= (present::pcb-valid present::*present-cbufcache*) 0))
                  (error "present_pdraw: stage-cbufs cached pcb-valid=1 on clk=0")))
              ;; 3. Mixed draw: Bank 0 HW-watched (#xD30000, arm=1), Bank 1 unarmed (#xD34000, arm=0).
              ;;    pcb-wseen MUST keep non-zero clock 50 + bit 63 so WPG check still runs for Bank 0!
              (setf (gfx-ref cg constant-buffer 1 address) #xD34000
                    (gfx-ref cg constant-buffer 1 size) 256)
              (setq mock-clk 50
                    arm-fn (lambda (a b) (declare (ignore b)) (if (= a #xD30000) 1 0)))
              (multiple-value-bind (ok1 at1) (present-stage-cbufs p cg #x100000000 65536 3 0 0 0 0 0 0 0)
                (unless (and (= ok1 1)
                             (= (present::pcb-valid present::*present-cbufcache*) 1)
                             (= (present::pcb-wseen present::*present-cbufcache*) (logior #x8000000000000000 50)))
                  (error "present_pdraw: mixed stage-cbufs wrong pcb-wseen=#x~X"
                         (present::pcb-wseen present::*present-cbufcache*)))
                (let ((h0 (present::pcb-hits present::*present-cbufcache*)))
                  (multiple-value-bind (ok2 at2) (present-stage-cbufs p cg #x100000000 65536 3 0 0 0 0 0 0 0)
                    (unless (and (= ok2 1) (= at2 at1)
                                 (= (present::pcb-hits present::*present-cbufcache*) (+ h0 1)))
                      (error "present_pdraw: mixed stage-cbufs missed intra-job"))))
                ;; Advancing mock-clk (CPU write to Bank 0) MUST invalidate pcb-valid even though Bank 1 is intrajob
                (setq mock-clk 51)
                (let ((h1 (present::pcb-hits present::*present-cbufcache*)))
                  (multiple-value-bind (ok3 at3) (present-stage-cbufs p cg #x100000000 65536 3 0 0 0 0 0 0 0)
                    (declare (ignore at3))
                    (unless (and (= ok3 1) (= (present::pcb-hits present::*present-cbufcache*) h1))
                      (error "present_pdraw: mixed stage-cbufs skipped WPG check for HW-watched Bank 0"))))
                ;; Signal MUST drop intrajob pcb-valid while keeping HW-watched TCB entry (#xD30000)
                (present-cbuf-signal)
                (unless (= (present::pcb-valid present::*present-cbufcache*) 0)
                  (error "present_pdraw: present-cbuf-signal did not drop intrajob pcb-valid"))
                (unless (= (present::pcb-tcb-active present::*present-cbufcache*) 1)
                  (error "present_pdraw: present-cbuf-signal did not keep HW-watched TCB / drop intrajob TCB (active=~D)"
                         (present::pcb-tcb-active present::*present-cbufcache*)))))
          (setf (symbol-function 'present::present-wpg-arm-guest) orig-arm
                (symbol-function 'present::present-wpg-hw-clock) orig-clk
                (symbol-function 'present::present-wpg-hw-reset) orig-rst
                (symbol-function 'present::present-wpg-guest-written-since-p) orig-ws)
          (present-wpg-set-hw 0)
          (present-cbuf-invalidate)
          (present-stage-invalidate)))
      ;; rtcache rtc-unowned-dirty exact count maintenance (including rtcache-record-of reset-p=0 span growth & reset-p=1)
      (let ((rc present::*rtcache*))
        (present::rtcache-reset-of rc)
        (present::rtcache-record 0 101 1 #xE00000 64 64 37 0 0 256 0 16384 0)
        (present::rtcache-record 1 102 1 #xE10000 64 64 37 0 0 256 0 16384 0)
        (present::rtcache-mark-dirty 101)
        (present::rtcache-mark-dirty 102)
        (unless (and (= (core:rtc-dirty-count rc) 2) (= (core:rtc-unowned-dirty rc) 2))
          (error "present_pdraw: rtc-unowned-dirty expected 2 after 2 dirty marks"))
        (core:rtcache-set-owned rc 0 1)
        (unless (= (core:rtc-unowned-dirty rc) 1)
          (error "present_pdraw: rtc-unowned-dirty expected 1 after owning s0"))
        (core:rtcache-set-owned rc 1 1)
        (unless (= (core:rtc-unowned-dirty rc) 0)
          (error "present_pdraw: rtc-unowned-dirty expected 0 after owning s0+s1"))
        ;; reset-p=0 with span-bytes growth on owned dirty slot 0 MUST clear rtc-owned and increment rtc-unowned-dirty
        (present::rtcache-record 0 101 0 #xE00000 64 64 37 0 0 512 0 32768 0)
        (unless (and (= (aref (core::rtc-owned rc) 0) 0) (= (core:rtc-unowned-dirty rc) 1))
          (error "present_pdraw: rtcache-record-of span growth did not clear rtc-owned"))
        ;; Re-own s0, then reset-p=1 MUST clear rtc-owned so subsequent mark-dirty increments rtc-unowned-dirty
        (core:rtcache-set-owned rc 0 1)
        (unless (= (core:rtc-unowned-dirty rc) 0)
          (error "present_pdraw: rtc-unowned-dirty expected 0 after re-owning s0"))
        (present::rtcache-record 0 103 1 #xE20000 64 64 37 0 0 256 0 16384 0)
        (unless (= (aref (core::rtc-owned rc) 0) 0)
          (error "present_pdraw: rtcache-record-of reset-p=1 leaked rtc-owned=1"))
        (present::rtcache-mark-dirty 103)
        (unless (= (core:rtc-unowned-dirty rc) 1)
          (error "present_pdraw: mark-dirty after reset-p=1 did not increment rtc-unowned-dirty"))
        (present::rtcache-clear-dirty-box rc 0)
        (unless (and (= (core:rtc-dirty-count rc) 1) (= (core:rtc-unowned-dirty rc) 0))
          (error "present_pdraw: rtc-unowned-dirty expected 0 after clearing dirty s0"))
        (core:rtcache-clear-all-owned rc)
        (unless (= (core:rtc-unowned-dirty rc) 1)
          (error "present_pdraw: rtc-unowned-dirty expected 1 after clear-all-owned"))
        (present::rtcache-reset-of rc)
        (unless (and (= (core:rtc-dirty-count rc) 0) (= (core:rtc-unowned-dirty rc) 0))
          (error "present_pdraw: rtc-unowned-dirty expected 0 after reset")))
      ;; Mid-frame present-flush lockstep: keep pr-slot unchanged, advance pr-upload monotonically,
      ;; defer present-destroy-retired & present-kept-turn until real upload-half switch, and
      ;; flip upload half without full host-vkp-wait on upload-half overflow (present-reserve-upload can-flush=1).
      (let* ((orig-retire (symbol-function 'present::present-destroy-retired))
             (orig-kept (symbol-function 'present::present-kept-turn))
             (orig-wait (symbol-function 'host-vkp-wait))
             (orig-flip (symbol-function 'host-vkp-flush-flip-upload))
             (retire-calls 0)
             (kept-calls 0)
             (wait-calls 0)
             (flip-calls 0)
             (saved-in-fl (pr-in-flight p))
             (saved-tot (pr-upload-total p))
             (saved-ch (pr-upload-chunk p))
             (saved-lim (pr-upload-limit p)))
        (unwind-protect
            (progn
              (setf (symbol-function 'present::present-destroy-retired)
                    (lambda (pp) (setq retire-calls (+ retire-calls 1)) (funcall orig-retire pp)))
              (setf (symbol-function 'present::present-kept-turn)
                    (lambda () (setq kept-calls (+ kept-calls 1)) (funcall orig-kept)))
              (setf (symbol-function 'host-vkp-wait)
                    (lambda () (setq wait-calls (+ wait-calls 1)) (funcall orig-wait)))
              (setf (symbol-function 'host-vkp-flush-flip-upload)
                    (lambda () (setq flip-calls (+ flip-calls 1)) (funcall orig-flip)))
              (present-frame-end p 0)
              (setf (pr-in-flight p) 2
                    (pr-slot p) 0
                    (pr-upload-total p) (* 8 1024 1024)
                    (pr-upload-chunk p) (* 4 1024 1024)
                    present::*present-vk-slot-switched* 1)
              (present-frame p)
              (unless (and (= (pr-slot p) 0) (= retire-calls 1) (= kept-calls 1))
                (error "present_pdraw: frame 0 begin wrong state slot=~D retire=~D kept=~D"
                       (pr-slot p) retire-calls kept-calls))
              (let ((prev-up (pr-upload p))
                    (up-gen0 (pr-uploads p))
                    (slot-ep0 present::*present-vk-slot-epoch*))
                ;; 5 repeated mid-frame present-flush calls stay in slot 0, advance pr-upload monotonically,
                ;; increment pr-uploads on every flush+resume, keep *present-vk-slot-epoch* unchanged,
                ;; and do NOT fire present-destroy-retired or present-kept-turn.
                (dotimes (k 5)
                  (let ((at (present-upload-block p 4096)))
                    (unless (and (/= at #xFFFFFFFF) (>= at prev-up))
                      (error "present_pdraw: mid-frame flush ~D upload non-monotonic at=~D prev=~D" k at prev-up))
                    (setq prev-up (pr-upload p)))
                  (present-flush p)
                  (unless (= (pr-slot p) 0)
                    (error "present_pdraw: mid-frame flush ~D flipped pr-slot to ~D" k (pr-slot p)))
                  (present-frame p)
                  (unless (and (= (pr-slot p) 0)
                               (>= (pr-upload p) prev-up)
                               (= (pr-uploads p) (wrap 32 (+ up-gen0 k 1)))
                               (= present::*present-vk-slot-epoch* slot-ep0)
                               (= retire-calls 1)
                               (= kept-calls 1))
                    (error "present_pdraw: mid-frame resume ~D broke lockstep slot=~D up=~D prev=~D gen=~D/~D ep=~D/~D ret=~D kept=~D"
                           k (pr-slot p) (pr-upload p) prev-up (pr-uploads p) (wrap 32 (+ up-gen0 k 1))
                           present::*present-vk-slot-epoch* slot-ep0 retire-calls kept-calls)))
                ;; Upload-overflow fallback (present-reserve-upload can-flush=1) flips to slot 1 without full host-vkp-wait.
                (setf (pr-upload p) (- (pr-upload-limit p) 256))
                (let ((ov-at (present-reserve-upload p 0 0 4096 0 1)))
                  (unless (and (/= ov-at #xFFFFFFFF) (= (pr-slot p) 1) (= ov-at (* 4 1024 1024))
                               (= flip-calls 1) (= wait-calls 0)
                               (= present::*present-vk-slot-epoch* (wrap 32 (+ slot-ep0 1)))
                               (= retire-calls 2) (= kept-calls 2))
                    (error "present_pdraw: upload overflow flip failed at=~D slot=~D flip=~D wait=~D ep=~D/~D ret=~D kept=~D"
                           ov-at (pr-slot p) flip-calls wait-calls present::*present-vk-slot-epoch*
                           (wrap 32 (+ slot-ep0 1)) retire-calls kept-calls)))
                ;; Real frame-end switches back to slot 0 and fires retirement on next frame begin.
                (present-frame-end p 0)
                (unless (= (pr-slot p) 0)
                  (error "present_pdraw: frame-end did not flip pr-slot back to 0 (got ~D)" (pr-slot p)))
                (present-frame p)
                (unless (and (= (pr-slot p) 0)
                             (= (pr-upload p) 0)
                             (= wait-calls 0)
                             (= present::*present-vk-slot-epoch* (wrap 32 (+ slot-ep0 2)))
                             (= retire-calls 3)
                             (= kept-calls 3))
                  (error "present_pdraw: frame 1 begin failed slot=~D up=~D wait=~D ep=~D/~D ret=~D kept=~D"
                         (pr-slot p) (pr-upload p) wait-calls present::*present-vk-slot-epoch*
                         (wrap 32 (+ slot-ep0 2)) retire-calls kept-calls))))
          (setf (symbol-function 'present::present-destroy-retired) orig-retire
                (symbol-function 'present::present-kept-turn) orig-kept
                (symbol-function 'host-vkp-wait) orig-wait
                (symbol-function 'host-vkp-flush-flip-upload) orig-flip
                (pr-in-flight p) saved-in-fl
                (pr-upload-total p) saved-tot
                (pr-upload-chunk p) saved-ch
                (pr-upload-limit p) saved-lim)))
      (present-frame-end p 0)
      (present-close)
      (setq isa.vk:*vk-reference-model* nil)))
  nil)

(pdraw-main)
