;;;; cmd.lisp - the DS 3D engine's commands on hand-made cases: matrices, the FIFO, polygons, tests, the picture.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each case states in its label the value worked out by hand from the
;;;; arithmetic [GBATEK] and [SCARLETNX-NDSGPU] give (README.md), and prints
;;;; what the description did. The texture memory is the test's own: it
;;;; defines GX-TEX-READ and GX-TEXPAL-READ again, as the machine does.

(in-package :isa.ndsgx)

(declaim (type (simple-array (unsigned-byte 8) (65536)) *tex* *pal*))
(defvar *tex* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *pal* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))

(defun mem-get (m width offset)
  (declare (type (simple-array (unsigned-byte 8) (65536)) m) (type u8 width) (type u32 offset))
  (let ((v 0))
    (declare (type u32 v))
    (dotimes (i (ash width -3))
      (setq v (logior v (ash (aref m (logand (+ offset i) #xFFFF)) (* 8 i)))))
    v))

(defun gx-tex-read (gx width offset)
  (declare (type gx gx) (type u8 width) (type u32 offset) (ignore gx))
  (mem-get *tex* width offset))

(defun gx-texpal-read (gx width offset)
  (declare (type gx gx) (type u8 width) (type u32 offset) (ignore gx))
  (mem-get *pal* width offset))

(declaim (type prim *g*))
(defvar *g* (make-prim))

(defun show (what v)
  (format t "~A:~{ ~X~}~%" what (if (listp v) v (list v))))

(defun cmd (c &rest params)
  "command C through its own port, its parameters in order (one write for a command of none)"
  (if params
      (dolist (p params) (gx-io-write *g* 32 (+ #x400 (* 4 c)) p))
      (gx-io-write *g* 32 (+ #x400 (* 4 c)) 0)))

(defun rd (addr) (gx-io-read *g* 32 addr))

(defun vtx (x y z) (cmd #x23 (logior (logand x #xFFFF) (ash (logand y #xFFFF) 16)) (logand z #xFFFF)))

(defun pix (x y) (gx-line-rgba *g* x y))

(defun run-cmd ()
  (let ((g *g*))
    (gx-reset g)
    ;; matrices: position mode, identity, translate (1.0, 2.0, 3.0): row 3 1000h 2000h 3000h 1000h
    (cmd #x10 1) (cmd #x15) (cmd #x1C #x1000 #x2000 #x3000)
    (show "translate: clip row 3 (1000 2000 3000 1000)" (list (rd #x670) (rd #x674) (rd #x678) (rd #x67C)))
    ;; scale by 2.0, 3.0, 4.0: the diagonal 2000h 3000h 4000h, row 3 kept
    (cmd #x1B #x2000 #x3000 #x4000)
    (show "scale: diagonal (2000 3000 4000) row 3 x (1000)" (list (rd #x640) (rd #x654) (rd #x668) (rd #x670)))
    ;; push, identity, pop: back to the scaled matrix; GXSTAT bits 8-12 the stack level
    (cmd #x11)
    (show "after a push: position stack level (1)" (bit-field (rd #x600) 8 5))
    (cmd #x15) (cmd #x12 1)
    (show "push, identity, pop 1: diagonal (2000 3000 4000), level (0)" (list (rd #x640) (rd #x654) (rd #x668) (bit-field (rd #x600) 8 5)))
    ;; pop below the bottom: the level wraps to 63, past 30: the error bit 15; acknowledged by writing it
    (cmd #x12 1)
    (show "pop of an empty stack: GXSTAT bit 15 (1)" (bit-at (rd #x600) 15))
    (gx-io-write g 32 #x600 #x8000)
    (show "after the acknowledge (0)" (bit-at (rd #x600) 15))
    (cmd #x12 #x3F)                         ; pop -1: the level back to 0
    ;; 4 x 4 multiply: identity x a matrix of 2.0 on the diagonal = that matrix
    (cmd #x15)
    (cmd #x18 #x2000 0 0 0 0 #x2000 0 0 0 0 #x2000 0 0 0 0 #x1000)
    (show "mult 4x4 of diag(2 2 2 1) on identity (2000 2000 2000 1000)" (list (rd #x640) (rd #x654) (rd #x668) (rd #x67C)))
    ;; projection: MTX_STORE and MTX_RESTORE
    (cmd #x10 0) (cmd #x15) (cmd #x1B #x3000 #x3000 #x3000) (cmd #x13 0) (cmd #x15) (cmd #x14 0)
    (show "projection store, identity, restore: proj x (3000), clip x = 3000 x 2000 (6000)"
          (list (aref (gx-proj g) 0) (rd #x640)))
    ;; the packed FIFO: MTX_MODE (10h) then MTX_IDENTITY (15h) then MTX_PUSH (11h) in one word, MTX_MODE's parameter
    (gx-io-write g 32 #x400 #x00111510)
    (gx-io-write g 32 #x400 2)
    (show "packed 10h 15h 11h: mode (2), level (1), vec x (1000)" (list (gx-matrix-mode g) (bit-field (rd #x600) 8 5) (rd #x680)))
    (cmd #x12 1)
    ;; the tests: a vertex (1.0, 0, 0) through identity
    (cmd #x10 0) (cmd #x15) (cmd #x10 2) (cmd #x15)
    (cmd #x71 #x1000 0)
    (show "POS_TEST (1000 0 0 1000)" (list (rd #x620) (rd #x624) (rd #x628) (rd #x62C)))
    (cmd #x72 #x100)
    (show "VEC_TEST of (0.5 0 0): x (800) y z (0 0)" (list (logand (rd #x630) #xFFFF) (ash (rd #x630) -16) (rd #x634)))
    (cmd #x70 (logior (logand -2048 #xFFFF) (ash (logand -2048 #xFFFF) 16)) (logior (logand -2048 #xFFFF) (ash #x1000 16))
         (logior #x1000 (ash #x1000 16)))
    (show "BOX_TEST around the origin: GXSTAT bit 1 (1)" (bit-at (rd #x600) 1))
    (cmd #x70 #x4000 (ash #x1000 16) (logior #x1000 (ash #x1000 16)))
    (show "BOX_TEST at x 4.0 (0)" (bit-at (rd #x600) 1))
    ;; lighting: diffuse 31, light 0 colour 31, direction (0 0 -1), normal (0 0 0.998): 29 a channel
    (cmd #x29 #x001F00C1)
    (cmd #x40 0)
    (cmd #x30 (logior #x7FFF 0)) (cmd #x31 0) (cmd #x33 #x7FFF) (cmd #x32 (ash (logand -512 #x3FF) 20))
    (cmd #x21 (ash #x1FF 20))
    (show "lit vertex colour (1D 1D 1D)" (list (aref (gx-vcolor g) 0) (aref (gx-vcolor g) 1) (aref (gx-vcolor g) 2)))
    ;; a triangle: viewport the screen, identity matrices, red, ID 1, alpha 31, both sides
    (cmd #x60 (logior 0 (ash 0 8) (ash 255 16) (ash 191 24)))
    (cmd #x29 (logior #xC0 (ash 31 16) (ash 1 24)))
    (cmd #x40 0)
    (cmd #x20 #x001F)
    (vtx -2048 -2048 0) (vtx 2048 -2048 0) (vtx 0 2048 0)
    (show "polygon and vertex counts (1 3)" (list (logand (rd #x604) #xFFFF) (ash (rd #x604) -16)))
    (show "the vertices' screen x y (40 90) (C0 90) (80 30)"
          (list (vx g fx 0) (vx g fy 0) (vx g fx 1) (vx g fy 1) (vx g fx 2) (vx g fy 2)))
    (show "its z (7FFE00) w (1000)" (list (aref (gx-p-z g) 0) (aref (gx-p-w g) 0)))
    ;; a 1-polygon frame: clear colour blue, alpha 31; SWAP_BUFFERS; the commands after it wait
    (gx-io-write g 32 #x350 (logior #x7C00 (ash 31 16)))
    (cmd #x50 0)
    (cmd #x10 1)
    (show "after SWAP_BUFFERS: GXSTAT busy bit 27 (1), FIFO level (1)" (list (bit-at (rd #x600) 27) (bit-field (rd #x600) 16 9)))
    (gx-vblank g)
    (gx-draw-frame g 0)
    (show "after the vblank: busy (0), level (0), mode (1), frames (1)"
          (list (bit-at (rd #x600) 27) (bit-field (rd #x600) 16 9) (gx-matrix-mode g) (gx-frames g)))
    (show "picture: inside (1F00003F), outside (1F3F0000), its first line y 48 (1F00003F), y 144 (1F3F0000)"
          (list (pix 128 100) (pix 10 10) (pix 128 48) (pix 128 144)))
    (show "a draw of the abstract state: topology polygon, 3 vertices, rules nds-spans"
          (let ((gfx (gx-gfx g)))
            (list (gs primitive topology) (gs draw count) (gs raster rules))))
    ;; a textured quad: direct colour 8 x 8, the left half white, the right half green, repeat
    (dotimes (y 8)
      (dotimes (x 8)
        (let ((c (if (< x 4) #xFFFF #x83E0)))
          (setf (aref *tex* (* 2 (+ x (* 8 y)))) (logand c #xFF) (aref *tex* (+ 1 (* 2 (+ x (* 8 y))))) (ash c -8)))))
    (gx-io-write g 32 #x060 1)               ; DISP3DCNT: texture mapping
    (cmd #x2A (logior 0 (ash 7 26) (ash 3 16)))
    (cmd #x29 (logior #xC0 (ash 31 16) (ash 2 24)))
    (cmd #x40 1)
    (cmd #x20 #x7FFF)
    (cmd #x22 0) (vtx -4096 -4096 0)
    (cmd #x22 (ash 8 4)) (vtx 4096 -4096 0)
    (cmd #x22 (logior (ash 8 4) (ash (ash 8 4) 16))) (vtx 4096 4096 0)
    (cmd #x22 (ash (ash 8 4) 16)) (vtx -4096 4096 0)
    (cmd #x50 0)
    (gx-vblank g)
    (gx-draw-frame g 1)
    (show "a textured quad over the screen: x 10 white (1F3F3F3F), x 200 green (1F003F00)" (list (pix 10 100) (pix 200 100)))
    (show "polygons drawn (2), frames (2)" (list (gx-draws g) (gx-frames g)))
    ;; a palette texture: 16 colours, 8 x 8 at 800h, every texel index 1; PLTT_BASE 10h: the palette
    ;; at byte 100h (x 16), entry 1 at 102h red; white vertices: modulate keeps it, (64*64-1)>>6 = 3F
    (dotimes (i 32) (setf (aref *tex* (+ #x800 i)) #x11))
    (setf (aref *pal* #x102) #x1F (aref *pal* #x103) 0)
    (gx-io-write g 32 #x060 1)
    (cmd #x2A (logior #x100 (ash 3 26) (ash 3 16)))
    (cmd #x2B #x10)
    (cmd #x29 (logior #xC0 (ash 31 16) (ash 5 24)))
    (cmd #x40 1) (cmd #x20 #x7FFF)
    (cmd #x22 0) (vtx -4096 -4096 0)
    (cmd #x22 (ash 8 4)) (vtx 4096 -4096 0)
    (cmd #x22 (logior (ash 8 4) (ash (ash 8 4) 16))) (vtx 4096 4096 0)
    (cmd #x22 (ash (ash 8 4) 16)) (vtx -4096 4096 0)
    (cmd #x50 0)
    (gx-vblank g)
    (gx-draw-frame g 1)
    (show "a 16-colour texture, PLTT_BASE 10h: its entry 1 red at byte 102h (1F00003F)" (pix 100 100))
    ;; no swap: the entry made green shows once the machine says textures changed
    (setf (aref *pal* #x102) #xE0 (aref *pal* #x103) #x03)
    (gx-vblank g)
    (gx-draw-frame g 0)
    (show "the entry written, no swap, nothing said: still red (1F00003F)" (pix 100 100))
    (gx-draw-frame g 1)
    (show "the textures said changed: green (1F003F00)" (pix 100 100))
    ;; translucency: alpha 15 over the quad's white, blending on: (63*16 + 63*16)/32 = 3F red keeps 3F...
    (gx-io-write g 32 #x060 8)               ; blending on, textures off
    (cmd #x29 (logior #xC0 (ash 31 16) (ash 3 24)))
    (cmd #x40 1) (cmd #x20 #x7FFF)
    (vtx -4096 -4096 0) (vtx 4096 -4096 0) (vtx 4096 4096 0) (vtx -4096 4096 0)
    (cmd #x29 (logior #xC0 (ash 15 16) (ash 4 24)))
    (cmd #x40 0) (cmd #x20 #x001F)
    (vtx -2048 -2048 -100) (vtx 2048 -2048 -100) (vtx 0 2048 -100)
    (cmd #x50 0)
    (gx-vblank g)
    (gx-draw-frame g 0)
    ;; red 3F over white: r (3F*16 + 3F*16)/32 = 3F, g b (0 + 3F*16)/32 = 1F, alpha max(15, 31) = 31
    (show "translucent red over white (1F1F1F3F)" (pix 128 100))
    (show "the picture's hash" (gx-picture-hash g))
    (show "gaps: command, queue, anti-aliasing (0 0 0)"
          (list (gx-gap-count g +gap-command+) (gx-gap-count g +gap-queue+) (gx-gap-count g +gap-antialias+)))
    (show "parameters of 10h 11h 16h 17h 1Bh 23h 34h 70h 71h 72h 00h 99h (1 0 10 C 3 2 20 3 2 1 0 0)"
          (mapcar #'gx-params '(#x10 #x11 #x16 #x17 #x1B #x23 #x34 #x70 #x71 #x72 0 #x99)))
    nil))

(run-cmd)
