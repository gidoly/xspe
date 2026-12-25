;;;; ref.lisp - the reference SGX: planned SceGxm calls and covered USSE programs draw on the device memory (gxm_ref).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Drawn on a 64 x 32 surface of the format
;;;; that holds a1b5g5r5: the programs are USSE covers of moves in GXPs written now, the state and the
;;;; draw are DEFINE-GXM-CALLS's planned calls, run on the reference SGX (src/isa/gxm/ref.lisp). Each
;;;; check is against a count made here, not by the reference:
;;;;
;;;;   a rectangle (3,4)-(13,9) as two triangles   50 pixels, all in it
;;;;   a triangle (0,0) (16,0) (0,16)              136 pixels: x + y < 16 (the top and left edges in,
;;;;                                               the third out: the top-left rule on corners)
;;;;   the colour #x3264C8 (r 200 g 100 b 50)      (c - 3.999) / 248 a channel: 25 12 6, the
;;;;                                               truncation to 5 bits; the alpha 1: bit 15
;;;;   a scissor (0,0)-(8,8) on the triangle       64 pixels: the 8 x 8 square lies in x + y < 16
;;;;   the rectangle drawn again with the blend on (one and one) over the scissored triangle's colour: the
;;;;   stored colour plus the source's
;;;;   a draw of a vertex format the reference does not read: refused by name, nothing drawn

(in-package :isa.gxm)

(defconstant +t-surface+ #x10000)
(defconstant +t-vgxp+ #x20000)
(defconstant +t-fgxp+ #x21000)
(defconstant +t-ib+ #x22000)
(defconstant +t-vb+ #x23000)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun t-move (from to)
    (multiple-value-bind (cost plan) (isel::usse-cover 'a '(a) :f32)
      (declare (ignore cost))
      (isel::usse-plan-words plan (list (cons 'a from)) to)))
  (defun t-format ()
    (tf-code (getf (texfmt-select (texfmt-find 'a1b5g5r5)
                                  (remove-if-not (lambda (f) (<= #x15400 (tf-code f) #x154FF)) *texfmts*) :swizzle nil)
                   :host)))
  (defun t-f32x4 () (gxm-attribute-format 9 4)))

(defmacro t-calls ()
  (let ((prep '(lambda (g) (setf (aref (sgx-attr-register g) 1) 4))))
    `(progn
       (define-gxm-calls t-setup () ,prep
         (((attachment 0 address) ,+t-surface+) ((color-target 0 format) ,(t-format))
          ((attachment 0 pitch) 128) ((pass width) 64) ((pass height) 32)
          ((viewport 0 x) 0.0) ((viewport 0 y) 0.0) ((viewport 0 width) 64.0) ((viewport 0 height) 32.0)
          ((raster cull-mode) ,(gfx-code cull-mode none))
          ((program ,(gfx-code shade-stage vertex) identity) ,+t-vgxp+) ((program ,(gfx-code shade-stage fragment) identity) ,+t-fgxp+)
          ((vertex-attribute 0 enable) 1) ((vertex-attribute 0 format) ,(t-f32x4))
          ((vertex-attribute 0 offset) 0) ((vertex-attribute 0 binding) 0)
          ((vertex-attribute 1 enable) 1) ((vertex-attribute 1 format) ,(t-f32x4))
          ((vertex-attribute 1 offset) 16) ((vertex-attribute 1 binding) 0)
          ((vertex-binding 0 stride) 32) ((vertex-buffer 0 address) ,+t-vb+)
          ((blend 0 enable) 0) ((blend 0 write-mask) 15))
         ())
       (define-gxm-calls t-draw (t-setup) ,prep ()
         ((sx (scissor 0 x) 4 5 20) (sy (scissor 0 y) 4 5 10)
          (sw (scissor 0 width) 20 21 40) (sh (scissor 0 height) 10 11 20)
          (n (draw count) 3 4 12 :op))
         draw (((primitive topology) ,(gfx-code topology triangle-list)) ((index type) ,(gfx-code index-type uint16))
               ((index address) ,+t-ib+)))
       ;; the blend on (the sum: colour one and one, the alpha the source's), and off again
       (define-gxm-calls t-blend (t-setup) ,prep
         (((blend 0 enable) 1) ((blend 0 dst-color) ,(gfx-code blend-factor one))
          ((blend 0 src-color) ,(gfx-code blend-factor one)) ((blend 0 color-op) ,(gfx-code blend-op add))
          ((blend 0 dst-alpha) ,(gfx-code blend-factor zero)) ((blend 0 src-alpha) ,(gfx-code blend-factor one))
          ((blend 0 alpha-op) ,(gfx-code blend-op add)) ((blend 0 write-mask) 15))
         ())
       (define-gxm-calls t-blend-off (t-setup t-blend) ,prep (((blend 0 enable) 0) ((blend 0 write-mask) 15)) ()))))
(t-calls)

(defun t-put (at words) (loop for w in words for i from 0 do (isa.usse:sgx-dev-write32 (+ at (* 4 i)) w)))
(defun t-vertex (k x y)
  (let ((at (+ +t-vb+ (* 32 k))))
    (isa.usse:sgx-dev-write32 at (f32-bits (+ x 0.5))) (isa.usse:sgx-dev-write32 (+ at 4) (f32-bits (+ y 0.5)))
    (isa.usse:sgx-dev-write32 (+ at 8) 0) (isa.usse:sgx-dev-write32 (+ at 12) #x3F800000)
    (loop for c in '(200 100 50) for i from 0
          do (isa.usse:sgx-dev-write32 (+ at 16 (* 4 i)) (f32-bits (max 0.0 (/ (- c 3.999) 248.0)))))
    (isa.usse:sgx-dev-write32 (+ at 28) #x3F800000)))
(defun t-clear () (dotimes (i (* 64 32)) (isa.usse:sgx-dev-write16 (+ +t-surface+ (* 2 i)) 0)))
(defun t-pixels (test)
  "the pixels drawn, and those for which TEST (x y) is false"
  (let ((n 0) (out 0))
    (dotimes (y 32)
      (dotimes (x 64)
        (unless (= (isa.usse:sgx-dev-read16 (+ +t-surface+ (* 2 (+ x (* 64 y))))) 0)
          (incf n)
          (unless (funcall test x y) (incf out)))))
    (values n out)))

(t-put +t-vgxp+ (isa.usse:gxp-image (append (t-move (list isa.usse:+b-pa+ 0) (list isa.usse:+b-out+ 0))
                                            (t-move (list isa.usse:+b-pa+ 4) (list isa.usse:+b-out+ 4)))
                                    :vo1 (ash 1 11)))
(t-put +t-fgxp+ (isa.usse:gxp-image (t-move (list isa.usse:+b-pa+ 0) (list isa.usse:+b-pa+ 0))
                                    :fragment 1 :inputs (list (list (logior #xA000 #x100000 (ash 3 22) #xF) (ash 3 4)))))
(dotimes (i 12) (isa.usse:sgx-dev-write16 (+ +t-ib+ (* 2 i)) i))
(t-setup)
(format t "surface format ~X; setup calls:~{ ~(~A~)~}~%" (t-format)
        (mapcar #'car (third (assoc 't-setup (gxm-planned)))))

(let ((bad 0))
  (flet ((check (name got want) (format t "~A: ~D (want ~D)~%" name got want) (unless (eql got want) (incf bad))))
    ;; the rectangle
    (t-clear)
    (t-vertex 0 3 4) (t-vertex 1 13 4) (t-vertex 2 3 9) (t-vertex 3 13 4) (t-vertex 4 13 9) (t-vertex 5 3 9)
    (t-draw 0 0 64 32 6)
    (multiple-value-bind (n out) (t-pixels (lambda (x y) (and (<= 3 x 12) (<= 4 y 8))))
      (check "rectangle pixels" n 50) (check "rectangle pixels outside" out 0))
    (check "colour" (isa.usse:sgx-dev-read16 (+ +t-surface+ (* 2 (+ 3 (* 64 4))))) (logior #x8000 (ash 6 10) (ash 12 5) 25))
    ;; the triangle
    (t-clear)
    (t-vertex 0 0 0) (t-vertex 1 16 0) (t-vertex 2 0 16)
    (t-draw 0 0 64 32 3)
    (multiple-value-bind (n out) (t-pixels (lambda (x y) (< (+ x y) 16)))
      (check "triangle pixels" n 136) (check "triangle pixels outside" out 0))
    ;; the scissor
    (t-clear)
    (t-draw 0 0 8 8 3)
    (multiple-value-bind (n out) (t-pixels (lambda (x y) (and (< x 8) (< y 8))))
      (check "scissored pixels" n 64) (check "scissored pixels outside" out 0))
    ;; the rectangle again, blended over itself (blend.lisp): red 25 + 24.5 saturates, green 12 + 12, blue
    ;; 6 + 5.75
    (t-vertex 0 3 4) (t-vertex 1 13 4) (t-vertex 2 3 9) (t-vertex 3 13 4) (t-vertex 4 13 9) (t-vertex 5 3 9)
    (t-blend)
    (t-draw 0 0 64 32 6)
    (check "blended colour" (isa.usse:sgx-dev-read16 (+ +t-surface+ (* 2 (+ 3 (* 64 4))))) (logior #x8000 (ash 12 10) (ash 24 5) 31))
    (t-blend-off)
    ;; a format the reference refuses
    (t-clear)
    (setf (aref (sgx-attr-format *sgx-ref*) 0) 4)
    (t-draw 0 0 64 32 3)
    (check "refused draw's pixels" (t-pixels (lambda (x y) (declare (ignore x y)) t)) 0)
    ;; derived DEFTEXFMT keep-mask, unpack, and varying-location helpers
    (check "keep-mask all" (ref-keep-mask (t-format) #xF) 0)
    (check "keep-mask r-only" (ref-keep-mask (t-format) #x2) #xFFE0)
    (check "unpack alpha" (ref-unpack (t-format) (logior #x8000 (ash 6 10) (ash 12 5) 25) 3) #x3F800000)
    (check "varying loc" (+ (ref-varying-location #xA000) (* 100 (ref-varying-location #x9000))
                            (* 10000 (ref-varying-location #x40000000))) 991301)
    (ref-summary)
    (format t "gxm ref: ~D checks differ~%" bad)))
