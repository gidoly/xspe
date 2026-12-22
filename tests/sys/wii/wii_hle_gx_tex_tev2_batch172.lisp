;;;; wii_hle_gx_tex_tev2_batch172.lisp - Wii/GC HLE/MLE Batch 172:
;;;;   - GX texture decoding & sampling for I4, I8, IA4, IA8, RGB565, RGB5A3
;;;;     (opaque & alpha modes), RGBA8, and CMPR (DXT1 4-color block).
;;;;   - XF texcoord generation (0x103F / 0x1040, direct TEX0 f32).
;;;;   - 2-stage TEV combiner (GENMODE numtev=1): stage 0 TEXC -> REGPREV,
;;;;     stage 1 REGPREV * RASC.
;;;;   - EFB color peek verification at 0x08000000.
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

(defun bind-tex (fmt w h base)
  (bp-wgp #x80 #x000000) ; clamp S/T, nearest mag filter
  (bp-wgp #x88 (logior (ash fmt 20) (ash (- h 1) 10) (- w 1)))
  (bp-wgp #x94 (ash base -5))
  (bp-wgp #x30 (- w 1))
  (bp-wgp #x31 (- h 1))
  nil)

(defun draw-tex-quad (x0 y0 x1 y1 z rgba s-bits t-bits)
  (w8 #x0C008000 #x80)
  (w16 #x0C008000 4)
  (vtx-tex x0 y0 z rgba s-bits t-bits)
  (vtx-tex x1 y0 z rgba s-bits t-bits)
  (vtx-tex x1 y1 z rgba s-bits t-bits)
  (vtx-tex x0 y1 z rgba s-bits t-bits)
  nil)

(defun efb-c (x y) (r32 (+ #x08000000 (* y 4096) (* x 4))))

(gc-reset)
(dol-boot)
(w32 #x0C003000 #xFFFFFFFF)
(w16 #x0C000002 #x0011) ; GPLinkEnable | GPReadEnable
(w16 #x0C001008 #x0002) ; PE alpha read mode 2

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

;; 1 TEV stage, RGB8_Z24 late Z, LEQUAL + Z write, color+alpha update, alpha ALWAYS
(bp-wgp #x00 #x000000)
(bp-wgp #x43 #x000000)
(bp-wgp #x40 #x000017)
(bp-wgp #x41 #x000018)
(bp-wgp #xF3 #x3F0000)

;; TEV stage 0: map=0, coord=0, enable=1, chan=0; output TEXC/TEXA -> REGPREV
(bp-wgp #x28 #x000040)
(bp-wgp #xC0 #x08FFF8)
(bp-wgp #xC1 #x08FFC0)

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

;; 1. RGBA8 (fmt 6, 4x4) at 0x00100000: texel (0,0) = A=FF, R=12, G=34, B=56
(w8 #x00100000 #xFF)
(w8 #x00100001 #x12)
(w8 #x00100020 #x34)
(w8 #x00100021 #x56)
(bind-tex 6 4 4 #x00100000)
(draw-tex-quad 0 0 2 2 100 #xFFFFFFFF #x3E000000 #x3E000000) ; (0.125, 0.125) -> (0,0)

;; 2. RGB565 (fmt 4, 4x4) at 0x00100100: (0,0)=#xF800 (red), (1,0)=#x07E0 (green)
(w16 #x00100100 #xF800)
(w16 #x00100102 #x07E0)
(bind-tex 4 4 4 #x00100100)
(draw-tex-quad 2 0 4 2 100 #xFFFFFFFF #x3E000000 #x3E000000) ; (0,0)
(draw-tex-quad 4 0 6 2 100 #xFFFFFFFF #x3EC00000 #x3E000000) ; (0.375, 0.125) -> (1,0)

;; 3. RGB5A3 (fmt 5, 4x4) at 0x00100200: (0,0)=#x801F (opaque blue), (1,0)=#x4A50 (alpha=4, rgb=A,5,0)
(w16 #x00100200 #x801F)
(w16 #x00100202 #x4A50)
(bind-tex 5 4 4 #x00100200)
(draw-tex-quad 6 0 8 2 100 #xFFFFFFFF #x3E000000 #x3E000000) ; (0,0)
(draw-tex-quad 8 0 10 2 100 #xFFFFFFFF #x3EC00000 #x3E000000) ; (1,0)

;; 4. I8 (fmt 1, 8x4) at 0x00100300: (0,0)=#x9A
(w8 #x00100300 #x9A)
(bind-tex 1 8 4 #x00100300)
(draw-tex-quad 10 0 12 2 100 #xFFFFFFFF #x3D800000 #x3E000000) ; (0.0625, 0.125) -> (0,0)

;; 5. IA8 (fmt 3, 4x4) at 0x00100400: (0,0)=#xC07B (A=C0, I=7B)
(w16 #x00100400 #xC07B)
(bind-tex 3 4 4 #x00100400)
(draw-tex-quad 12 0 14 2 100 #xFFFFFFFF #x3E000000 #x3E000000) ; (0,0)

;; 6. CMPR (fmt 14, 4x4) at 0x00100500: 4-color mode c0=F800 (red), c1=001F (blue), row0=0x1B (0,1,2,3)
(w16 #x00100500 #xF800)
(w16 #x00100502 #x001F)
(w8 #x00100504 #x1B)
(bind-tex 14 4 4 #x00100500)
(draw-tex-quad 0 2 2 4 100 #xFFFFFFFF #x3E000000 #x3E000000) ; (0,0) idx 0
(draw-tex-quad 2 2 4 4 100 #xFFFFFFFF #x3EC00000 #x3E000000) ; (1,0) idx 1
(draw-tex-quad 4 2 6 4 100 #xFFFFFFFF #x3F200000 #x3E000000) ; (2,0) idx 2
(draw-tex-quad 6 2 8 4 100 #xFFFFFFFF #x3F600000 #x3E000000) ; (3,0) idx 3

;; 7. I4 (fmt 0, 8x8) at 0x00100600: (0,0)=0xA -> 0xAA
(w8 #x00100600 #xA3)
(bind-tex 0 8 8 #x00100600)
(draw-tex-quad 8 2 10 4 100 #xFFFFFFFF #x3D800000 #x3D800000) ; (0,0)

;; 8. IA4 (fmt 2, 8x4) at 0x00100700: (0,0)=0xC5 (A=CC, I=55)
(w8 #x00100700 #xC5)
(bind-tex 2 8 4 #x00100700)
(draw-tex-quad 10 2 12 4 100 #xFFFFFFFF #x3D800000 #x3E000000) ; (0,0)

(format t "tex-rgba8: ~A~%" (hex (efb-c 1 1) 8))
(format t "tex-rgb565: c0=~A c1=~A~%" (hex (efb-c 3 1) 8) (hex (efb-c 5 1) 8))
(format t "tex-rgb5a3: opaq=~A alpha=~A~%" (hex (efb-c 7 1) 8) (hex (efb-c 9 1) 8))
(format t "tex-i8-ia8: i8=~A ia8=~A~%" (hex (efb-c 11 1) 8) (hex (efb-c 13 1) 8))
(format t "tex-cmpr: i0=~A i1=~A i2=~A i3=~A~%"
        (hex (efb-c 1 3) 8) (hex (efb-c 3 3) 8) (hex (efb-c 5 3) 8) (hex (efb-c 7 3) 8))
(format t "tex-i4-ia4: i4=~A ia4=~A~%" (hex (efb-c 9 3) 8) (hex (efb-c 11 3) 8))

;; 9. 2-stage TEV combiner (GENMODE numtev=1):
;;    Stage 0: TEXC (RGBA8 #x123456FF) -> REGPREV
;;    Stage 1: REGPREV * RASC (#xFF8040FF) -> REGPREV
(bp-wgp #x00 #x000400) ; numtev=1 (2 stages)
(bp-wgp #x28 #x000040) ; stage 0: map=0, coord=0, enable=1; stage 1: enable=0
(bp-wgp #xC2 #x08F0AF) ; stage 1 color: lerp(0, PREV, RASC) + 0
(bp-wgp #xC3 #x08E2F0) ; stage 1 alpha: lerp(0, PREV.a, RASA) + 0
(bind-tex 6 4 4 #x00100000)
(draw-tex-quad 0 4 4 8 100 #xFF8040FF #x3E000000 #x3E000000)
(format t "tev2-mul: px=~A~%" (hex (efb-c 2 6) 8))

(format t "batch172-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
