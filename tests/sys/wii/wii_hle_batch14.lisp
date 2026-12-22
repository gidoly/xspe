;;;; wii_hle_batch14.lisp - Wii/GC Batch 14: GX texgen src bounds, LOAD_INDX/gx-call u32 wrap, scissor origin clamp, interp zero denom.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii titles.

(in-package :sys.gc)

(gc-reset)

;; 1. isa.gx::gx-vertex must ignore reserved texgen src rows (13..31) instead of reading past fl-ts (length 16).
(let ((g *gx*))
  (setf (aref (isa.gx:fl-xf g) 0) #x3F800000   ; row 0 x = 1.0
        (aref (isa.gx:fl-xf g) 5) #x3F800000   ; row 1 y = 1.0
        (aref (isa.gx:fl-xf g) 10) #x3F800000  ; row 2 z = 1.0
        (aref (isa.gx:fl-xr g) #x3F) 1         ; 1 texcoord generator
        (aref (isa.gx:fl-xr g) #x40) (ash 13 7))
  (isa.gx::gx-vertex g 0 0)
  (let ((s13 (aref (isa.gx:fl-vt g) 0))
        (t13 (aref (isa.gx:fl-vt g) 1)))
    (setf (aref (isa.gx:fl-xr g) #x40) (ash 31 7))
    (isa.gx::gx-vertex g 0 0)
    (let ((s31 (aref (isa.gx:fl-vt g) 0))
          (t31 (aref (isa.gx:fl-vt g) 1)))
      (format t "texgen-src-oob: ~D ~D ~D ~D~%"
              (if (= s13 0.0) 1 0) (if (= t13 0.0) 1 0)
              (if (= s31 0.0) 1 0) (if (= t31 0.0) 1 0)))))

;; 2. isa.gx::command LOAD_INDX_A (#x20) must wrap u32 base + index * stride and + 4 * i.
(let ((g *gx*))
  (gc-write32 #x00000000 #x11223344)
  (setf (aref (isa.gx:fl-cp g) (+ #xA0 12)) #xFFFFFFF0
        (aref (isa.gx:fl-cp g) (+ #xB0 12)) #x00000010
        (isa.gx::fl-op g) #x20
        (aref (isa.gx::fl-buf g) 0) #x00
        (aref (isa.gx::fl-buf g) 1) #x01
        (aref (isa.gx::fl-buf g) 2) #x00
        (aref (isa.gx::fl-buf g) 3) #x05)
  (isa.gx::command g)
  (let ((w5 (aref (isa.gx:fl-xf g) 5)))
    (setf (aref (isa.gx:fl-cp g) (+ #xA0 12)) #xFFFFFFFC
          (aref (isa.gx:fl-cp g) (+ #xB0 12)) 0
          (isa.gx::fl-op g) #x20
          (aref (isa.gx::fl-buf g) 0) #x00
          (aref (isa.gx::fl-buf g) 1) #x00
          (aref (isa.gx::fl-buf g) 2) #x10
          (aref (isa.gx::fl-buf g) 3) #x06)
    (isa.gx::command g)
    (format t "load-indx-wrap: ~8,'0X ~8,'0X ~8,'0X gap ~D~%"
            w5 (aref (isa.gx:fl-xf g) 6) (aref (isa.gx:fl-xf g) 7)
            (isa.gx:gx-gap-count g isa.gx:+gap-memory+))))

;; 3. isa.gx:gx-call must wrap addr + i to u32 without overflowing gx-read8's u32 contract.
(let ((g *gx*)
      (before (isa.gx:gx-gap-count *gx* isa.gx:+gap-memory+)))
  (isa.gx:gx-call g #xFFFFFFFE 2)
  (format t "gx-call-wrap: delta ~D~%"
          (- (isa.gx:gx-gap-count g isa.gx:+gap-memory+) before)))

;; 4. isa.gx:gx-derive must clamp scissor x/y origin to [0, +efb-width+] / [0, +efb-height+].
(let ((g *gx*)
      (gfx (isa.gx:fl-gfx *gx*)))
  (setf (aref (isa.gx:fl-bp g) #x59) (logior 171 (ash 171 10))
        (aref (isa.gx:fl-bp g) #x20) (logior 1000 (ash 1200 12))
        (aref (isa.gx:fl-bp g) #x21) (logior 1100 (ash 1300 12)))
  (isa.gx:gx-derive g gfx)
  (format t "scissor-clamp: ~D ~D ~D ~D~%"
          (gs scissor 0 x) (gs scissor 0 y)
          (gs scissor 0 width) (gs scissor 0 height)))

;; 5. isa.gx::interp must return 0.0 when denominator is 0.0.
(let ((z (isa.gx::interp 1.0 0.0 0.0 0.0 0.0 0.0 10.0 20.0 30.0))
      (ok (isa.gx::interp 1.0 0.0 0.0 1.0 1.0 1.0 10.0 20.0 30.0)))
  (format t "interp-zero: ~D ~D~%"
          (if (= z 0.0) 1 0) (if (= ok 10.0) 1 0)))

(format t "hle-batch14: unmapped ~D~%" *gc-unmapped*)
