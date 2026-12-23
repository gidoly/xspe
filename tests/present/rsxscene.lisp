;;;; rsxscene.lisp - shared draw and readback fixture for the compute presenters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :present-rsx-scene
  (:use :cl :core :isa.rsx :present)
  (:export #:+w+ #:+h+ #:+control+ #:scene-memory #:scene-start #:run-scene #:snap-pixels #:hash-pixels))

(in-package :present-rsx-scene)

;; one tile of the rasterizer, or as large as a test before this file says
(defconstant +w+ (or (get :rsx-scene :width) 32))
(defconstant +h+ (or (get :rsx-scene :height) 24))
(defconstant +io+ #x10000000)
(defconstant +control+ #x0FFFF000)
(defconstant +labels+ #x0FF00000)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun vp-pos-col ()
    (loop for i in (list (isa.rsx::vp-assemble :vec 'isa.rsx::vmov :vres t :dst 0 :isrc 0
                                               :src0 (isa.rsx::vp-src-bits :input 0))
                         (isa.rsx::vp-assemble :vec 'isa.rsx::vmov :vres t :dst 1 :isrc 3
                                               :src0 (isa.rsx::vp-src-bits :input 0) :end t))
          append (loop for k below 4 collect (ldb (byte 32 (* 32 (- 3 k))) i))))

  (defun vp-pos-uv ()
    (loop for i in (list (isa.rsx::vp-assemble :vec 'isa.rsx::vmov :vres t :dst 0 :isrc 0
                                               :src0 (isa.rsx::vp-src-bits :input 0))
                         (isa.rsx::vp-assemble :vec 'isa.rsx::vmov :vres t :dst 7 :isrc 8
                                               :src0 (isa.rsx::vp-src-bits :input 0) :end t))
          append (loop for k below 4 collect (ldb (byte 32 (* 32 (- 3 k))) i))))

  (defun fp-col0 ()
    (isa.rsx::fp-memory-words (list (isa.rsx::fp-assemble 'isa.rsx::mov :dst 0 :attr 1
                                                          :src0 (isa.rsx::fp-src-bits :input 0) :end t))))

  (defun fp-tex0 ()
    (isa.rsx::fp-memory-words (list (isa.rsx::fp-assemble 'isa.rsx::tex :dst 0 :attr 4 :tex 0
                                                          :src0 (isa.rsx::fp-src-bits :input 0) :end t))))

  (defun draw (first count)
    `((NV4097_SET_BEGIN_END 5) (NV4097_DRAW_ARRAYS ,(logior first (ash (- count 1) 24))) (NV4097_SET_BEGIN_END 0))))

(defparameter *verts*
  '(;; 0..5: two smooth intersecting triangles (depth LESS)
    (-0.92 -0.90 0.5 1.0 #xFF0000FF) (0.60 -0.82 0.5 1.0 #x00FF00FF) (-0.70 0.86 0.5 1.0 #x0000FFFF)
    (-0.18 -0.96 0.2 1.0 #xFFFF00FF) (0.96  0.14 0.8 1.0 #x00FFFFFF) (-0.42 0.70 0.8 1.0 #xFF00FFFF)
    ;; 6..8: perspective-correct W = 1, 3, 2
    (0.15 0.15 0.3 1.0 #xFFFFFFFF) (2.85 0.90 0.9 3.0 #xFF0000FF) (1.20 1.90 0.6 2.0 #x000000FF)
    ;; 9..11: additive blend (ONE ONE), depth off + write off (bound depth buffer regression!)
    (-0.80 -0.20 0.5 1.0 #x403020FF) (0.20 -0.20 0.5 1.0 #x403020FF) (-0.30 0.70 0.5 1.0 #x403020FF)
    ;; 12..14: alpha blend (SRC_ALPHA, ONE_MINUS_SRC_ALPHA)
    (-0.20 0.20 0.5 1.0 #xFF800080) (0.70 0.20 0.5 1.0 #xFF800080) (0.25 0.95 0.5 1.0 #xFF800080)
    ;; 15..17: scissored triangle
    (-1.0 -1.0 0.5 1.0 #x20C060FF) (3.0 -1.0 0.5 1.0 #x20C060FF) (-1.0 3.0 0.5 1.0 #x20C060FF)
    ;; 18..20: flat shaded triangle
    (0.50 0.40 0.5 1.0 #xFF0000FF) (0.98 0.45 0.5 1.0 #x00FF00FF) (0.72 0.96 0.5 1.0 #x0000FFFF)
    ;; 21..26: textured quad (nearest & bilinear) in upper-right quadrant
    (0.05 -0.95 0.5 1.0 #xFFFFFFFF) (0.95 -0.95 0.5 1.0 #xFFFFFFFF) (0.95 -0.05 0.5 1.0 #xFFFFFFFF)
    (0.05 -0.95 0.5 1.0 #xFFFFFFFF) (0.95 -0.05 0.5 1.0 #xFFFFFFFF) (0.05 -0.05 0.5 1.0 #xFFFFFFFF)))

(defparameter *uvs*
  '(0.0 0.0 0.0 1.0  1.0 0.0 0.0 1.0  1.0 1.0 0.0 1.0
    0.0 0.0 0.0 1.0  1.0 1.0 0.0 1.0  0.0 1.0 0.0 1.0))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun scissor (x w y h)
    "a scissor's two words, given for a picture of 32 x 24 and made as large as this one"
    (list (logior (floor (* x +w+) 32) (ash (floor (* w +w+) 32) 16)) (logior (floor (* y +h+) 24) (ash (floor (* h +h+) 24) 16))))
  (defun depth-offset ()
    "where the depth surface is: past the colour surface, the programs (#x20000) and the texture (#x30000)"
    (if (> (* 4 +w+ +h+) #x10000) #x40000 #x10000)))

(defparameter *scene-src*
  `((NV4097_SET_CONTEXT_DMA_COLOR_A #xFEED0000 #xFEED0000)
    (NV4097_SET_SURFACE_CLIP_HORIZONTAL ,(ash +w+ 16) ,(ash +h+ 16) #x148 ,(* 4 +w+) 0 ,(depth-offset))
    (NV4097_SET_SURFACE_PITCH_Z ,(* 4 +w+))
    (NV4097_SET_SURFACE_COLOR_TARGET 1)
    (NV4097_SET_VIEWPORT_HORIZONTAL ,(ash +w+ 16) ,(ash +h+ 16))
    (NV4097_SET_VIEWPORT_OFFSET ,(* 0.5 +w+) ,(* 0.5 +h+) 0.5 0.0 ,(* 0.5 +w+) ,(* 0.5 +h+) 0.5 0.0)
    (NV4097_SET_SCISSOR_HORIZONTAL ,(ash +w+ 16) ,(ash +h+ 16))
    (NV4097_SET_COLOR_CLEAR_VALUE #xFF204080)
    (NV4097_SET_ZSTENCIL_CLEAR_VALUE #xFFFFFF00)
    (NV4097_SET_CLEAR_RECT_HORIZONTAL ,(ash +w+ 16) ,(ash +h+ 16))
    (NV4097_CLEAR_SURFACE #xF3)
    ;; Programme 0: smooth colour (COL0)
    (NV4097_SET_TRANSFORM_PROGRAM_LOAD 0)
    (NV4097_SET_TRANSFORM_PROGRAM ,@(vp-pos-col))
    (NV4097_SET_TRANSFORM_PROGRAM_START 0)
    (NV4097_SET_VERTEX_ATTRIB_OUTPUT_MASK 3)
    (NV4097_SET_SHADER_CONTROL #x40)
    (NV4097_SET_SHADER_PROGRAM #x20001)
    (NV4097_SET_VERTEX_DATA_ARRAY_OFFSET #x80100000 0 0 #x80101000)
    (NV4097_SET_VERTEX_DATA_ARRAY_FORMAT #x1042 0 0 #x0444)
    ;; 1, 2: depth-tested smooth + perspective
    (NV4097_SET_DEPTH_TEST_ENABLE 1) (NV4097_SET_DEPTH_MASK 1) (NV4097_SET_DEPTH_FUNC #x201)
    ,@(draw 0 6) ,@(draw 6 3)
    ;; 3: additive blend with depth test OFF and depth write OFF (depth surface still bound!)
    (NV4097_SET_DEPTH_TEST_ENABLE 0) (NV4097_SET_DEPTH_MASK 0)
    (NV4097_SET_BLEND_ENABLE 1) (NV4097_SET_BLEND_FUNC_SFACTOR #x00010001) (NV4097_SET_BLEND_FUNC_DFACTOR #x00010001)
    (NV4097_SET_BLEND_EQUATION #x80068006)
    ,@(draw 9 3)
    ;; 4: alpha blend
    (NV4097_SET_BLEND_FUNC_SFACTOR #x03020302) (NV4097_SET_BLEND_FUNC_DFACTOR #x03030303)
    ,@(draw 12 3)
    ;; 5: scissored triangle
    (NV4097_SET_BLEND_ENABLE 0)
    (NV4097_SET_SCISSOR_HORIZONTAL ,@(scissor 24 6 12 6))
    ,@(draw 15 3)
    (NV4097_SET_SCISSOR_HORIZONTAL ,(ash +w+ 16) ,(ash +h+ 16))
    ;; 6: flat shaded triangle
    (NV4097_SET_SHADE_MODE #x1D00)
    ,@(draw 18 3)
    (NV4097_SET_SHADE_MODE #x1D01)
    ;; Programme 1: 2D textured quad (nearest on left half, bilinear on right half)
    (NV4097_SET_TEXTURE_OFFSET #x30000
      ,(logior 1 (ash 1 3) (ash 2 4) (ash #xA5 8) (ash 1 16))
      ,(logior 3 (ash 3 8))
      #x80000000
      #x0000AAE4
      ,(logior (ash 1 16) (ash 1 24))
      ,(logior (ash 2 16) 2))
    (NV4097_SET_TEXTURE_CONTROL3 8)
    (NV4097_SET_TRANSFORM_PROGRAM_LOAD 0)
    (NV4097_SET_TRANSFORM_PROGRAM ,@(vp-pos-uv))
    (NV4097_SET_TRANSFORM_PROGRAM_START 0)
    (NV4097_SET_VERTEX_ATTRIB_OUTPUT_MASK ,(logior 1 (ash 1 14)))
    (NV4097_SET_SHADER_CONTROL #x40)
    (NV4097_SET_SHADER_PROGRAM #x21001)
    (NV4097_SET_VERTEX_DATA_ARRAY_OFFSET #x80100000 0 0 0 0 0 0 0 #x80102000)
    (NV4097_SET_VERTEX_DATA_ARRAY_FORMAT #x1042 0 0 0 0 0 0 0 #x1042)
    (NV4097_SET_SCISSOR_HORIZONTAL ,@(scissor 16 8 0 12))
    ,@(draw 21 6)
    ;; Use the bilinear filter on right half of textured quad
    (NV4097_SET_TEXTURE_FILTER ,(logior (ash 2 16) (ash 2 24)))
    (NV4097_SET_SCISSOR_HORIZONTAL ,@(scissor 24 8 0 12))
    ,@(draw 21 6)
    (NV4097_SET_SCISSOR_HORIZONTAL ,(ash +w+ 16) ,(ash +h+ 16))
    (GCM_FLIP_COMMAND 0)
    done
    (:jump done)))

;; compiled programs take the scene as a table (am3ddraw.lisp)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun scene-memory ()
    "what the scene has in memory -> a list of (address . word), and the end of its commands"
    (let ((cmds (rsx-assemble #x1000 *scene-src*)) (all '()))
      (flet ((words (at list) (loop for w in list for i from 0 do (push (cons (+ at (* 4 i)) w) all))))
        ;; 2x2 A8R8G8B8 linear texture at local #xC0030000: Red, Green / Blue, White
        (words #xC0030000 '(#xFFFF0000 #xFF00FF00 #xFF0000FF #xFFFFFFFF))
        ;; Vertex arrays: positions at +io+#x100000, colours at +io+#x101000, UVs at +io+#x102000 (for verts 21..26)
        (loop for (x y z w col) in *verts* for i from 0
              do (words (+ +io+ #x100000 (* 16 i)) (mapcar #'f32-bits (list x y z w)))
                 (words (+ +io+ #x101000 (* 4 i)) (list col)))
        (words (+ +io+ #x102000 (* 16 21)) (mapcar #'f32-bits *uvs*))
        (words #xC0020000 (fp-col0))
        (words #xC0021000 (fp-tex0))
        (words (+ +io+ #x1000) cmds))
      (values (nreverse all) (cdr (assoc 'done (rsx-assemble-labels #x1000 *scene-src*)))))))

(defun scene-start (r)
  "the RSX as the scene finds it"
  (setf (rsx-io-base r) +io+ (rsx-io-size r) #x1000000
        (rsx-control r) +control+ (rsx-label-base r) +labels+
        (aref (rsx-display-width r) 0) +w+ (aref (rsx-display-height r) 0) +h+
        (aref (rsx-display-pitch r) 0) (* 4 +w+) (rsx-display-count r) 1)
  r)

(defun run-scene ()
  (let ((r (scene-start (make-rsx))))
    (multiple-value-bind (words end) (scene-memory)
      (loop for (at . w) in words do (mem-write 32 at w))
      (mem-write 32 (+ +control+ 4) #x1000)
      (mem-write 32 +control+ end))
    (rsx-run r 1000)))

(defun snap-pixels ()
  (let ((buf (make-array (* +w+ +h+) :element-type 'u32 :initial-element 0)))
    (dotimes (y +h+)
      (dotimes (x +w+)
        (setf (aref buf (+ (* y +w+) x)) (present-sw-surface-pixel #xC0000000 x y))))
    buf))

(defun hash-pixels (buf)
  (let ((h #x811C9DC5))
    (dotimes (i (length buf))
      (let ((v (aref buf i)))
        (dotimes (k 4)
          (setq h (wrap 32 (* (logxor h (ldb (byte 8 (* 8 k)) v)) #x01000193))))))
    h))
