;;;; frame.lisp - a frame of the DS 3D engine through every part, evaluated and lowered: the same counts and hash.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Strips of triangles and quads, polygons clipped at the screen's sides
;;;; and the near plane, textures of formats 1-7 (palettes and 4x4 blocks),
;;;; toon and highlight, translucency by polygon ID, a shadow, edge marking,
;;;; fog and the rear plane, through GX-IO-WRITE as a game sends them. The
;;;; golden file holds the counts and the picture's hash: ndsgx_frame
;;;; (ctil --eval) and lower_ndsgx_frame (the C) must print the same. The
;;;; values of single pixels are checked in cmd.lisp.

(in-package :isa.ndsgx)

(declaim (type (simple-array (unsigned-byte 8) (65536)) *ft* *fp*))
(defvar *ft* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *fp* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))

(defun fmem (m width offset)
  (declare (type (simple-array (unsigned-byte 8) (65536)) m) (type u8 width) (type u32 offset))
  (let ((v 0))
    (declare (type u32 v))
    (dotimes (i (ash width -3))
      (setq v (logior v (ash (aref m (logand (+ offset i) #xFFFF)) (* 8 i)))))
    v))

(defun gx-tex-read (gx width offset)
  (declare (type gx gx) (type u8 width) (type u32 offset) (ignore gx))
  ;; slot 1's palette words of the 4x4 blocks (20000h) folded onto 8000h
  (fmem *ft* width (if (>= offset #x20000) (+ #x8000 (logand offset #x7FFF)) offset)))

(defun gx-texpal-read (gx width offset)
  (declare (type gx gx) (type u8 width) (type u32 offset) (ignore gx))
  (fmem *fp* width offset))

(declaim (type prim *fg*))
(defvar *fg* (make-prim))

(defun port (c p)
  (declare (type u32 c p))
  (gx-io-write *fg* 32 (+ #x400 (* 4 c)) p))

(defun vtx16 (x y z)
  (declare (type s32 x y z))
  (port #x23 (logior (logand x #xFFFF) (ash (logand y #xFFFF) 16)))
  (port #x23 (logand z #xFFFF)))

(defun fill-memories ()
  "texture image bytes and palette colours from a fixed pseudo-random sequence"
  (let ((s #x12345678))
    (declare (type u32 s))
    (dotimes (i 65536)
      (setq s (wrap 32 (+ (* s 1103515245) 12345)))
      (setf (aref *ft* i) (bit-field s 16 8))
      (setq s (wrap 32 (+ (* s 1103515245) 12345)))
      (setf (aref *fp* i) (bit-field s 16 8))))
  nil)

(defun textured-quad (fmt x0 y0 z attr)
  "a 32 x 32 texture of format FMT on a quad at X0 Y0 (4.12) of side 0.5"
  (declare (type u32 fmt attr) (type s32 x0 y0 z))
  (port #x2A (logior (if (= fmt 5) 0 (* fmt #x200)) (ash 2 20) (ash 2 23) (ash fmt 26) (ash 1 16) (ash 1 18)
                     (if (= fmt 3) (ash 1 29) 0)))
  (port #x2B fmt)
  (port #x29 attr)
  (port #x40 1)
  (port #x22 0) (vtx16 x0 y0 z)
  (port #x22 (ash 48 4)) (vtx16 (+ x0 2048) y0 z)
  (port #x22 (logior (ash 48 4) (ash (ash 40 4) 16))) (vtx16 (+ x0 2048) (+ y0 2048) z)
  (port #x22 (ash (ash 40 4) 16)) (vtx16 x0 (+ y0 2048) z)
  nil)

(define-entry main "main" ()
  (let ((g *fg*))
    (fill-memories)
    (gx-reset g)
    ;; DISP3DCNT: textures, toon (bit 1 0), alpha test, blending, edge marking, fog
    (gx-io-write g 32 #x060 (logior 1 4 8 #x20 #x80 (ash 2 8)))
    (gx-io-write g 32 #x340 4)                         ; alpha test reference
    (gx-io-write g 32 #x350 (logior #x1084 (ash 31 16) (ash #x3F 24) #x8000))
    (gx-io-write g 32 #x354 #x7FFF)
    (gx-io-write g 32 #x358 (logior #x4210 (ash 20 16)))
    (gx-io-write g 32 #x35C #x7E00)
    (dotimes (i 8) (gx-io-write g 32 (+ #x360 (* 4 i)) (* #x04040404 (+ i 1))))
    (dotimes (i 8) (gx-io-write g 32 (+ #x330 (* 4 i)) (logior (* 1234 i) (ash (* 4321 i) 16))))
    (dotimes (i 16) (gx-io-write g 32 (+ #x380 (* 4 i)) (logior (* 2048 i) (ash (* 999 i) 16))))
    (port #x60 (logior (ash 255 16) (ash 191 24)))
    ;; a perspective projection: x y as they are, w = -z
    (port #x10 0) (port #x15 0)
    (dotimes (i 16)
      (port #x16 (wrap 32 (case i ((0 5) #x1000) (10 #x800) (11 #x-1000) (14 #x-100) (t 0)))))
    (port #x10 2) (port #x15 0)
    (port #x1C (wrap 32 #x-800)) (port #x1C 0) (port #x1C (wrap 32 #x-2000))
    ;; lights
    (port #x32 (ash (logand -300 #x3FF) 20)) (port #x33 #x7FFF)
    (port #x32 (logior #x40000000 (logand 200 #x3FF) (ash (logand -200 #x3FF) 20))) (port #x33 (logior #x40000000 #x03E0))
    (port #x30 (logior #x5294 (ash #x1084 16))) (port #x31 (logior #x2108 (ash #x0421 16) #x8000))
    (dotimes (i 32) (port #x34 (* #x01010101 (* 4 i))))
    ;; a lit triangle strip, ID 1, both sides, far plane kept
    (port #x29 (logior #xC3 (ash 31 16) (ash 1 24) #x1000 #x8000))
    (port #x40 2)
    (dotimes (i 8)
      (port #x21 (logior (logand (* 37 i) #x3FF) (ash (logand (- 300 (* 50 i)) #x3FF) 10) (ash #x1F0 20)))
      (vtx16 (+ #x-1800 (* 900 i)) (if (= (logand i 1) 0) #x-800 #x400) (* -128 i)))
    ;; a quad strip going behind the near plane and past the screen's sides
    (port #x29 (logior #xC0 (ash 31 16) (ash 2 24)))
    (port #x40 3)
    (dotimes (i 6)
      (port #x20 (wrap 32 (* #x0C63 (+ i 1))))
      (vtx16 (+ #x-3000 (* #x1400 i)) #x-1400 (* #x600 i))
      (vtx16 (+ #x-3000 (* #x1400 i)) #x-800 (+ #x-1800 (* #x600 i))))
    ;; textures of every format, toon on two of them
    (port #x20 #x7FFF)
    (dotimes (f 7)
      (textured-quad (+ f 1) (+ #x-2000 (* #x900 f)) (if (< f 4) #x400 #x-1400) #x-200
                     (logior #xC0 (ash (if (= f 2) 20 31) 16) (ash (+ 8 f) 24) (if (= (logand f 3) 1) #x20 0))))
    ;; translucent triangles of one ID: the second is not drawn over the first
    (port #x2A 0)
    (dotimes (k 2)
      (port #x29 (logior #xC0 (ash 12 16) (ash 30 24) #x800))
      (port #x40 0) (port #x20 (if (= k 0) #x001F #x7C00))
      (vtx16 (+ #x-800 (* k 300)) #x-800 #x-100) (vtx16 (+ #x800 (* k 300)) #x-800 #x-100) (vtx16 (* k 300) #x800 #x-100))
    ;; a shadow volume: the mask (ID 0) then the shadow (ID 5)
    (dotimes (k 2)
      (port #x29 (logior #xC0 #x30 (ash 20 16) (ash (* 5 k) 24)))
      (port #x40 0) (port #x20 0)
      (vtx16 #x-1000 0 #x-80) (vtx16 #x1000 0 #x-80) (vtx16 0 #x1000 #x-80))
    (port #x50 0)
    (gx-vblank g)
    (gx-draw-frame g 0)
    (host-write-string "polygons ") (host-write-udec (gx-render-count g))
    (host-write-string " drawn ") (host-write-udec (gx-draws g))
    (host-write-string " pixels ") (host-write-udec (gx-pixels g))
    (host-write-string " hash ") (host-write-hex (gx-picture-hash g) 16)
    (host-newline)
    ;; the same with the W-buffer, translucent polygons in their order
    (gx-io-write g 32 #x060 (logior 1 8))
    (port #x29 (logior #xC0 (ash 31 16)))
    (port #x40 1) (port #x20 #x1234)
    (vtx16 #x-1000 #x-1000 #x-400) (vtx16 #x1000 #x-1000 #x-400) (vtx16 #x1000 #x1000 #x-400) (vtx16 #x-1000 #x1000 #x-400)
    (port #x50 3)
    (gx-vblank g)
    (gx-draw-frame g 0)
    (host-write-string "w-buffer polygons ") (host-write-udec (gx-render-count g))
    (host-write-string " hash ") (host-write-hex (gx-picture-hash g) 16)
    (host-newline)))

#-ctil (main)
