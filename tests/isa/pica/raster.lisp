;;;; raster.lisp - the reference PICA200's rasterizer and fragment units on triangles of our own.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A 16 x 16 RGBA8 colour buffer and a D24S8 depth buffer; triangles in
;;;; clip coordinates straight into the batch's layout (+pica-vertex-words+
;;;; floats a vertex). The expected pixels are worked out by hand from the
;;;; register meanings (src/isa/pica/raster.lisp, frag.lisp): the coverage
;;;; of the top-left rule, the TEV's 8-bit arithmetic, blending, depth.

(in-package :isa.pica)

(defconstant +fb+ #x18000000)
(defconstant +zb+ #x18010000)
(defvar *g* (make-pica-gpu))
(pica-gpu-init *g*)
(defvar *b* (make-pica-batch))

(defun put-reg (id v) (setf (aref (pg-regs *g*) id) v))
(defun f24 (x) (pica-f32->f24 (f32-bits (float x 1.0))))
(defun clear-fb ()
  (dotimes (i (* 16 16)) (mem-write 32 (+ +fb+ (* 4 i)) 0 :le) (mem-write 32 (+ +zb+ (* 4 i)) #x00FFFFFF :le)))
(defun pixel (x y) (pr-get-color *g* x y))
(defun lit ()
  "the pixels written since the clear"
  (let ((n 0)) (dotimes (y 16) (dotimes (x 16) (unless (= (pixel x y) 0) (incf n)))) n))

(defun vtx (i x y z w rgba)
  "vertex I of the batch: clip position, colour (0-1 floats), the rest 0"
  (let ((at (* i +pica-vertex-words+)) (ws (pb-words *b*)))
    (dotimes (k 24) (setf (aref ws (+ at k)) 0))
    (loop for v in (list x y z w) for k from 0 do (setf (aref ws (+ at k)) (f v)))
    (loop for v in rgba for k from 8 do (setf (aref ws (+ at k)) (f v)))))

(defun tri (a b c)
  (vtx 0 (first a) (second a) -0.5 1 (third a))
  (vtx 1 (first b) (second b) -0.5 1 (third b))
  (vtx 2 (first c) (second c) -0.5 1 (third c))
  (setf (pb-count *b*) 3)
  (pica-raster-batch *g* *b*))

;; the frame: 16 x 16, viewport (0, 0) half 8, depth z/w * -1 + 0 (z/w = -0.5 -> 0.5)
(put-reg +r-fb-size+ (logior 16 (ash 15 12)))
(put-reg +r-fb-color-format+ 0)
(put-reg +r-fb-color-addr+ (floor +fb+ 8))
(put-reg +r-fb-depth-format+ 3)
(put-reg +r-fb-depth-addr+ (floor +zb+ 8))
(put-reg +r-fb-color-write+ 15)
(put-reg +r-fb-depth-write+ 3)
(put-reg +r-viewport-x+ (f24 8)) (put-reg +r-viewport-y+ (f24 8))
(put-reg +r-viewport-corner+ 0)
(put-reg +r-depth-range+ (f24 -1)) (put-reg +r-depth-near+ (f24 0))
(put-reg +r-depthmap-enable+ 1)
(put-reg +r-lighting-disable+ 1)
(put-reg +r-cull+ 0)
;; colour writes on, no depth test, a logic op of copy
(put-reg +r-om-depth-color+ (ash #xF 8))
(put-reg +r-om-mode+ 0) (put-reg +r-om-logic+ 3)
;; TEV: stage 0 replace(primary); stages 1-5 replace(previous)
(dolist (at '(#x0c0 #x0c8 #x0d0 #x0d8 #x0f0 #x0f8))
  (put-reg at (if (= at #x0c0) 0 #x00F000F)) (put-reg (+ at 1) 0) (put-reg (+ at 2) 0) (put-reg (+ at 3) 0) (put-reg (+ at 4) 0))

;; 1. a flat red triangle on the lower left half: screen (0, 0) (16, 0) (0, 16). Pixel centres with
;; x + y < 15 are inside (120); the 16 on the hypotenuse x + y = 15 lie on an edge that is right of the
;; triangle and not flat-bottom, so the top-left bias of -1 drops them
(clear-fb)
(tri '(-1 -1 (1 0 0 1)) '(1 -1 (1 0 0 1)) '(-1 1 (1 0 0 1)))
(check "flat: pixels" (lit) 120)
(check "flat: (0, 0)" (pixel 0 0) #xFF0000FF)
(check "flat: (14, 0)" (pixel 14 0) #xFF0000FF)
(check "flat: (15, 0) on the edge" (pixel 15 0) 0)
(check "flat: (15, 15)" (pixel 15 15) 0)
;; row 0 (the bottom) is the buffer's last tile row: pixel (0, 0) is the word at tile offset of y = 15
(check "flat: memory of (0, 0)" (mem-read 32 (+ +fb+ (pica-tile8-offset 0 15 16 4)) :le) #xFF0000FF)

;; 2. the TEV: modulate(primary, constant #x80 in each channel); red 255 * 128 / 255 = 128
(put-reg #x0c0 (logior 0 (ash 14 4) (ash 0 16) (ash 14 20)))
(put-reg #x0c2 (logior 1 (ash 1 16)))
(put-reg #x0c3 #x80808080)
(clear-fb)
(tri '(-1 -1 (1 0 0 1)) '(1 -1 (1 0 0 1)) '(-1 1 (1 0 0 1)))
(check "modulate" (pixel 2 2) #x80000080)
;; the scale 2: 128 * 2 = 255 clamped... 256 clamped to 255
(put-reg #x0c4 (logior 1 (ash 1 16)))
(clear-fb)
(tri '(-1 -1 (1 0 0 1)) '(1 -1 (1 0 0 1)) '(-1 1 (1 0 0 1)))
(check "modulate, scale 2" (pixel 2 2) #xFF0000FF)
(put-reg #x0c0 0) (put-reg #x0c2 0) (put-reg #x0c3 0) (put-reg #x0c4 0)

;; 3. blending: add, one and one, on the red: a green triangle over it gives yellow; with reverse
;; subtract (destination less source) a grey of 64 over red gives (191, 0, 0)
(put-reg +r-om-mode+ (ash 1 8))
(put-reg +r-om-blend+ (logior 0 (ash 0 8) (ash 1 16) (ash 1 20) (ash 1 24) (ash 1 28)))
(clear-fb)
(tri '(-1 -1 (1 0 0 1)) '(1 -1 (1 0 0 1)) '(-1 1 (1 0 0 1)))
(tri '(-1 -1 (0 1 0 1)) '(1 -1 (0 1 0 1)) '(-1 1 (0 1 0 1)))
(check "blend add" (pixel 3 3) #xFF00FFFF)
(put-reg +r-om-blend+ (logior 2 (ash 2 8) (ash 1 16) (ash 1 20) (ash 1 24) (ash 1 28)))
(clear-fb)
(put-reg +r-om-mode+ 0)
(tri '(-1 -1 (1 0 0 1)) '(1 -1 (1 0 0 1)) '(-1 1 (1 0 0 1)))
(put-reg +r-om-mode+ (ash 1 8))
(tri '(-1 -1 (0.25 0.25 0.25 0.25)) '(1 -1 (0.25 0.25 0.25 0.25)) '(-1 1 (0.25 0.25 0.25 0.25)))
;; 0.25 * 255 = 63.75, rounded 64: 255 - 64 = 191 red, 0 - 64 clamped 0, alpha 255 - 64 = 191
(check "blend reverse subtract" (pixel 3 3) #xBF0000BF)
(put-reg +r-om-mode+ 0)

;; 4. depth: less; the first triangle at depth 0.5 is written; a second at z = -0.75 (depth 0.75) fails
(put-reg +r-om-depth-color+ (logior 1 (ash 4 4) (ash #xF 8) (ash 1 12)))
(clear-fb)
(tri '(-1 -1 (1 0 0 1)) '(1 -1 (1 0 0 1)) '(-1 1 (1 0 0 1)))
(check "depth written" (ldb (byte 24 0) (pr-depth-word *g* 1 1)) (truncate (* 0.5 16777215.0)))
(vtx 0 -1 -1 -0.75 1 '(0 0 1 1)) (vtx 1 1 -1 -0.75 1 '(0 0 1 1)) (vtx 2 -1 1 -0.75 1 '(0 0 1 1))
(setf (pb-count *b*) 3)
(pica-raster-batch *g* *b*)
(check "depth test keeps the nearer" (pixel 1 1) #xFF0000FF)

;; 5. culling: CULL_MODE 1 keeps clockwise; the counter-clockwise triangle above is dropped
(put-reg +r-om-depth-color+ (ash #xF 8))
(put-reg +r-cull+ 1)
(clear-fb)
(tri '(-1 -1 (1 0 0 1)) '(1 -1 (1 0 0 1)) '(-1 1 (1 0 0 1)))
(check "culled" (lit) 0)
(put-reg +r-cull+ 0)

;; 6. clipping: a triangle reaching past x = +w keeps the pixels inside the viewport
(clear-fb)
(tri '(-1 -1 (1 1 1 1)) '(3 -1 (1 1 1 1)) '(-1 1 (1 1 1 1)))
(check "clipped: (15, 0)" (pixel 15 0) #xFFFFFFFF)
(check "clipped: pixels" (lit) 192)

;; 7. the operations, channel-wise, on hand values
(check "op add-signed" (pica-tev-op 3 200 100 0) 172)
(check "op interpolate" (pica-tev-op 4 200 100 64) (floor (+ (* 200 64) (* 100 191)) 255))
(check "op subtract" (pica-tev-op 5 10 100 0) 0)
(check "op multiply-add" (pica-tev-op 8 200 200 200) 255)
(check "op add-multiply" (pica-tev-op 9 100 100 128) (floor (* 200 128) 255))
(check "dot3 of grey 128s" (pica-tev-dot3 128 128 128 128 128 128) 0)
(check "dot3 of whites" (pica-tev-dot3 255 255 255 255 255 255) 255)

;; 8. DEFISA PICA-FRAG registration, bitmask compare, 4-bit ROP truth table, and direct step execution
(check "defisa pica-frag registered" (if (find-isa 'pica-frag) 1 0) 1)
(check "compare-op all 8" (list (pica-compare-op 0 5 5) (pica-compare-op 1 5 5) (pica-compare-op 2 5 5)
                                (pica-compare-op 3 5 6) (pica-compare-op 4 4 5) (pica-compare-op 5 5 5)
                                (pica-compare-op 6 6 5) (pica-compare-op 7 5 5))
       '(0 1 1 1 1 1 1 1))
(check "logic-op truth table" (list (pica-logic #xF0 #xCC 0) (pica-logic #xF0 #xCC 1) (pica-logic #xF0 #xCC 3)
                                    (pica-logic #xF0 #xCC 4) (pica-logic #xF0 #xCC 9) (pica-logic #xF0 #xCC 11)
                                    (pica-logic #xF0 #xCC 12) (pica-logic #xF0 #xCC 15))
       '(#x00 #xC0 #xF0 #xFF #xFC #x3C #xC3 #xCF))
(check "pica-frag stencil step" (pica-stencil-action 3 254 10) 255)
(check "pica-frag logic-color" (pica-logic-color #xFF00AA55 #x00FF55AA 11) #xFFFFFFFF)

(format t "pica_raster: ~D checks passed; ~D triangles, ~D pixels drawn~%" *checks* *pr-triangles* *pr-pixels*)
