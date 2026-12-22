;;;; wii_hle_gx_zmode_cmp_strip_batch174.lisp - Wii/GC HLE/MLE Batch 174:
;;;;   - BP 0x43 (PE_CONTROL) RGBA6_Z24 6-bit channel quantization & alpha readback,
;;;;     plus Early-Z (bit 6 = 1) vs Late-Z (bit 6 = 0) with alpha compare reject.
;;;;   - BP 0x42 (PE_CMODE1) constant alpha enable (bit 8) & value (bits [7:0]),
;;;;     plus BP 0x41 bit 4 alpha write mask on RGBA6_Z24.
;;;;   - TEV compare ops (bias = 3 in BP 0xC0): R8_GT, R8_EQ, GR16_GT, RGB8_GT.
;;;;   - Primitive assembly: 0x98 TRIANGLESTRIP (alternating winding) and
;;;;     0xA0 TRIANGLEFAN with GENMODE backface culling enabled.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial titles.

(in-package :sys.gc)

(defun w8 (pa v) (gc-write8 pa v))
(defun w16 (pa v) (gc-write16 pa v))
(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun hex (v w) (format nil "~V,'0X" w v))

(defun cp-wgp (reg val)
  (w8 #x0C008000 #x08)
  (w8 #x0C008000 (logand reg #xFF))
  (w32 #x0C008000 (logand val #xFFFFFFFF))
  nil)

(defun xf-wgp1 (addr val)
  (w8 #x0C008000 #x10)
  (w16 #x0C008000 0)
  (w16 #x0C008000 (logand addr #xFFFF))
  (w32 #x0C008000 (logand val #xFFFFFFFF))
  nil)

(defun bp-wgp (reg val)
  (w8 #x0C008000 #x61)
  (w32 #x0C008000 (logior (ash (logand reg #xFF) 24) (logand val #xFFFFFF)))
  nil)

(defun vtx-tex (x y z rgba s-bits t-bits)
  (w16 #x0C008000 (logand x #xFFFF))
  (w16 #x0C008000 (logand y #xFFFF))
  (w16 #x0C008000 (logand z #xFFFF))
  (w32 #x0C008000 (logand rgba #xFFFFFFFF))
  (w32 #x0C008000 (logand s-bits #xFFFFFFFF))
  (w32 #x0C008000 (logand t-bits #xFFFFFFFF))
  nil)

(defun draw-quad (x0 y0 x1 y1 z rgba)
  (w8 #x0C008000 #x80)
  (w16 #x0C008000 4)
  (vtx-tex x0 y0 z rgba 0 0)
  (vtx-tex x1 y0 z rgba 0 0)
  (vtx-tex x1 y1 z rgba 0 0)
  (vtx-tex x0 y1 z rgba 0 0)
  nil)

(defun efb-c (x y) (r32 (+ #x08000000 (* y 4096) (* x 4))))
(defun efb-z (x y) (r32 (+ #x08400000 (* y 4096) (* x 4))))

(gc-reset)
(dol-boot)
(w32 #x0C003000 #xFFFFFFFF)
(w16 #x0C000002 #x0011) ; GPLinkEnable | GPReadEnable
(w16 #x0C001008 #x0002) ; PE alpha read mode 2 (read pixel's alpha)

;; Identity position/tex matrix 0 (XF 0x0000..0x000B)
(dotimes (i 12) (xf-wgp1 i 0))
(xf-wgp1 0 #x3F800000)
(xf-wgp1 5 #x3F800000)
(xf-wgp1 10 #x3F800000)
(xf-wgp1 #x1018 0)

;; Ortho projection: clip = eye, w = 1.0
(xf-wgp1 #x1020 #x3F800000)
(xf-wgp1 #x1021 0)
(xf-wgp1 #x1022 #x3F800000)
(xf-wgp1 #x1023 0)
(xf-wgp1 #x1024 #x3F800000)
(xf-wgp1 #x1025 0)
(xf-wgp1 #x1026 1)

;; Viewport: screen = (clip.x, clip.y, clip.z)
(xf-wgp1 #x101A #x3F800000)
(xf-wgp1 #x101B #x3F800000)
(xf-wgp1 #x101C #x3F800000)
(xf-wgp1 #x101D #x43AB0000) ; 342.0f
(xf-wgp1 #x101E #x43AB0000) ; 342.0f
(xf-wgp1 #x101F 0)

;; Color channel 0: unlit vertex color
(xf-wgp1 #x1009 1)
(xf-wgp1 #x100E 1)
(xf-wgp1 #x1010 1)

;; Texcoord gen 0: src=5 (TEX0), regular matrix 0 (identity), no dual-tex
(xf-wgp1 #x1012 0)
(xf-wgp1 #x103F 1)
(xf-wgp1 #x1040 #x00000280)

;; Scissor [0..15] x [0..15], offset (171, 171) -> (0, 0)
(bp-wgp #x59 #x02ACAB)
(bp-wgp #x20 #x156156)
(bp-wgp #x21 #x165165)

;; Identity swap table 0: R=0, G=1 (0x04), B=2, A=3 (0x0E)
(bp-wgp #xF6 #x000004)
(bp-wgp #xF7 #x00000E)

;; 1 TEV stage, pass vertex color RASC/RASA directly
(bp-wgp #x00 #x000000)
(bp-wgp #x40 #x000017) ; Z enable, LEQUAL, Z update
(bp-wgp #x41 #x000018) ; color + alpha update
(bp-wgp #x42 #x000000) ; constant alpha off
(bp-wgp #xF3 #x3F0000) ; alpha ALWAYS
(bp-wgp #x28 #x000000)
(bp-wgp #xC0 #x08FFFA)
(bp-wgp #xC1 #x08FFD0)

;; VAT 0: pos XYZ s16 shift 0, col0 RGBA8, tex0 ST f32; VCD: direct pos/col0/tex0
(cp-wgp #x50 #x00002200)
(cp-wgp #x60 #x00000001)
(cp-wgp #x70 #x01216007)
(cp-wgp #x80 #x00000000)
(cp-wgp #x90 #x00000000)

;; Clear EFB depth [0..15] x [0..15] to far plane #x00FFFFFF before Z-tested draws
(dotimes (y 16)
  (dotimes (x 16)
    (w32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; 1. RGBA6_Z24 (BP 0x43 = 1), 6-bit channel truncation + BP 0x42 constant alpha + alpha write mask
(bp-wgp #x43 #x000001)
(draw-quad 0 0 2 2 100 #xFF8142AB) ; -> A=AA R=FF G=82 B=41
(bp-wgp #x42 #x000155) ; constant alpha enable, val=0x55
(draw-quad 2 0 4 2 100 #x123456FF) ; -> A=55 R=10 G=34 B=55
(let ((ca (efb-c 3 1)))
  (bp-wgp #x42 #x000000)
  (bp-wgp #x41 #x000008) ; color update only (alpha masked)
  (draw-quad 2 0 4 2 50 #xFF0000FF) ; -> A stays 55, RGB=FF0000
  (bp-wgp #x41 #x000018)
  (format t "rgba6-consta: q0=~A ca=~A amask=~A~%"
          (hex (efb-c 1 1) 8) (hex ca 8) (hex (efb-c 3 1) 8)))

;; 2. Late-Z (BP 0x43 bit 6 = 0) vs Early-Z (BP 0x43 bit 6 = 1) with alpha compare reject
(bp-wgp #x43 #x000000) ; RGB8_Z24, late-Z
(bp-wgp #xF3 #x3F0000) ; alpha ALWAYS
(draw-quad 4 0 8 2 200 #x102030FF) ; base Z=200 (0xC8)
(bp-wgp #xF3 #x3C0080) ; alpha > 128 (AND ALWAYS)
(draw-quad 4 0 6 2 50 #xFF000010) ; alpha=16 rejected, late-Z keeps Z=0xC8
(bp-wgp #x43 #x000040) ; RGB8_Z24, early-Z
(draw-quad 6 0 8 2 50 #xFF000010) ; alpha=16 rejected, early-Z writes Z=0x32
(bp-wgp #x43 #x000000)
(bp-wgp #xF3 #x3F0000)
(format t "early-late-z: lc=~A lz=~A ec=~A ez=~A~%"
        (hex (efb-c 5 1) 8) (hex (efb-z 5 1) 8)
        (hex (efb-c 7 1) 8) (hex (efb-z 7 1) 8))

;; 3. TEV compare ops (bias=3 in BP 0xC0): compare RASC against REG0=(128,128,128)
(bp-wgp #xE2 #x000080) ; REG0 R=128
(bp-wgp #xE3 #x080080) ; REG0 G=128, B=128
(bp-wgp #xC0 #x0BA2CF) ; R8_GT (mode 0)
(draw-quad 8 0 10 2 100 #xC00000FF) ; 192 > 128 -> FFFFFFFF
(draw-quad 10 0 12 2 100 #x400000FF) ; 64 <= 128 -> FF000000
(bp-wgp #xC0 #x0FA2CF) ; R8_EQ (mode 1)
(draw-quad 12 0 14 2 100 #x800000FF) ; 128 == 128 -> FFFFFFFF
(draw-quad 14 0 16 2 100 #x810000FF) ; 129 != 128 -> FF000000
(bp-wgp #xC0 #x1BA2CF) ; GR16_GT (mode 2)
(draw-quad 0 4 2 6 100 #x7F8100FF) ; 0x817F > 0x8080 -> FFFFFFFF
(draw-quad 2 4 4 6 100 #xFF7F00FF) ; 0x7FFF <= 0x8080 -> FF000000
(bp-wgp #xC0 #x2BA2CF) ; RGB8_GT (mode 4)
(draw-quad 4 4 6 6 100 #x000081FF) ; 0x810000 > 0x808080 -> FFFFFFFF
(draw-quad 6 4 8 6 100 #xFFFF7FFF) ; 0x7FFFFF <= 0x808080 -> FF000000
(bp-wgp #xC0 #x08FFFA)
(format t "tev-cmp: rgt=~A/~A req=~A/~A gr16=~A/~A rgb8=~A/~A~%"
        (hex (efb-c 9 1) 8) (hex (efb-c 11 1) 8)
        (hex (efb-c 13 1) 8) (hex (efb-c 15 1) 8)
        (hex (efb-c 1 5) 8) (hex (efb-c 3 5) 8)
        (hex (efb-c 5 5) 8) (hex (efb-c 7 5) 8))

;; 4. 0x98 TRIANGLESTRIP (alternating winding) & 0xA0 TRIANGLEFAN with backface culling
(draw-quad 0 8 16 16 200 #x000000FF) ; black background
(bp-wgp #x00 #x004000) ; cull back (CCW), keep CW
(w8 #x0C008000 #x98)
(w16 #x0C008000 4)
(vtx-tex 0 12 100 #x00FF00FF 0 0)
(vtx-tex 0 8 100 #x00FF00FF 0 0)
(vtx-tex 6 12 100 #x00FF00FF 0 0)
(vtx-tex 6 8 100 #x00FF00FF 0 0)
(w8 #x0C008000 #xA0)
(w16 #x0C008000 4)
(vtx-tex 8 8 100 #x0000FFFF 0 0)
(vtx-tex 14 8 100 #x0000FFFF 0 0)
(vtx-tex 14 14 100 #x0000FFFF 0 0)
(vtx-tex 8 14 100 #x0000FFFF 0 0)
(bp-wgp #x00 #x000000)
(format t "strip-fan: s0=~A s1=~A f0=~A f1=~A~%"
        (hex (efb-c 1 11) 8) (hex (efb-c 5 9) 8)
        (hex (efb-c 13 9) 8) (hex (efb-c 9 13) 8))

(format t "batch174-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
