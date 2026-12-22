;;;; wii_hle_gx_tlut_cull_prim_batch173.lisp - Wii/GC HLE/MLE Batch 173:
;;;;   - Paletted textures (CI4 fmt 8, CI8 fmt 9, CI14X2 fmt 10) + TLUT loading
;;;;     (BP 0x64 LOADTLUT0, BP 0x65 LOADTLUT1, BP 0x98 TX_SETTLUT) across
;;;;     IA8, RGB565, and RGB5A3 palette formats.
;;;;   - Line (0xA8) and Point (0xB8) primitives sized via BP 0x22.
;;;;   - Backface culling via GENMODE (BP 0x00 bits 14-15: back/front/all).
;;;;   - Blend subtract (BP 0x41 bit 11) and logic-op XOR/AND (BP 0x41 bit 1).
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

(defun load-tlut (src slot lines)
  (bp-wgp #x64 (ash src -5))
  (bp-wgp #x65 (logior (ash lines 10) slot))
  nil)

(defun bind-tlut (fmt slot)
  (bp-wgp #x98 (logior (ash fmt 10) slot))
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

(defun draw-tri (x0 y0 x1 y1 x2 y2 z rgba)
  (w8 #x0C008000 #x90)
  (w16 #x0C008000 3)
  (vtx-tex x0 y0 z rgba 0 0)
  (vtx-tex x1 y1 z rgba 0 0)
  (vtx-tex x2 y2 z rgba 0 0)
  nil)

(defun draw-line (x0 y0 x1 y1 z rgba)
  (w8 #x0C008000 #xA8)
  (w16 #x0C008000 2)
  (vtx-tex x0 y0 z rgba 0 0)
  (vtx-tex x1 y1 z rgba 0 0)
  nil)

(defun draw-point (x y z rgba)
  (w8 #x0C008000 #xB8)
  (w16 #x0C008000 1)
  (vtx-tex x y z rgba 0 0)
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

;; 1. CI4 (fmt 8, 8x8) with RGB565 TLUT (fmt 1, slot 0)
(w16 #x00101000 #xF800) ; entry 0: red
(w16 #x00101002 #x07E0) ; entry 1: green
(w16 #x00101004 #x001F) ; entry 2: blue
(w16 #x00101006 #xFFE0) ; entry 3: yellow
(load-tlut #x00101000 0 1)
(bind-tlut 1 0)
(w8 #x00100000 #x01) ; (0,0)=0, (1,0)=1
(w8 #x00100001 #x23) ; (2,0)=2, (3,0)=3
(bind-tex 8 8 8 #x00100000)
(draw-tex-quad 0 0 2 2 100 #xFFFFFFFF #x3D800000 #x3D800000)
(draw-tex-quad 2 0 4 2 100 #xFFFFFFFF #x3E400000 #x3D800000)
(draw-tex-quad 4 0 6 2 100 #xFFFFFFFF #x3EA00000 #x3D800000)
(draw-tex-quad 6 0 8 2 100 #xFFFFFFFF #x3EE00000 #x3D800000)

;; 2. CI8 (fmt 9, 8x4) with RGB5A3 TLUT (fmt 2, slot 1)
(w16 #x00101200 #x801F) ; entry 0: opaque blue
(w16 #x00101202 #x4A50) ; entry 1: alpha=4, rgb=#xAA5500
(load-tlut #x00101200 1 1)
(bind-tlut 2 1)
(w8 #x00100100 #x00)
(w8 #x00100101 #x01)
(bind-tex 9 8 4 #x00100100)
(draw-tex-quad 8 0 10 2 100 #xFFFFFFFF #x3D800000 #x3E000000)
(draw-tex-quad 10 0 12 2 100 #xFFFFFFFF #x3E400000 #x3E000000)

;; 3. CI8 (fmt 9, 8x4) with IA8 TLUT (fmt 0, slot 2)
(w16 #x00101400 #xC07B) ; entry 0: A=0xC0, I=0x7B
(load-tlut #x00101400 2 1)
(bind-tlut 0 2)
(w8 #x00100200 #x00)
(bind-tex 9 8 4 #x00100200)
(draw-tex-quad 12 0 14 2 100 #xFFFFFFFF #x3D800000 #x3E000000)

;; 4. CI14X2 (fmt 10, 4x4) with RGB565 TLUT (fmt 1, slot 0); top 2 bits masked off
(bind-tlut 1 0)
(w16 #x00100300 #xC002) ; index 2 -> blue
(bind-tex 10 4 4 #x00100300)
(draw-tex-quad 14 0 16 2 100 #xFFFFFFFF #x3E000000 #x3E000000)

(format t "tlut-ci4: i0=~A i1=~A i2=~A i3=~A~%"
        (hex (efb-c 1 1) 8) (hex (efb-c 3 1) 8) (hex (efb-c 5 1) 8) (hex (efb-c 7 1) 8))
(format t "tlut-ci8-rgb5a3: i0=~A i1=~A~%" (hex (efb-c 9 1) 8) (hex (efb-c 11 1) 8))
(format t "tlut-ci8-ia8: i0=~A~%" (hex (efb-c 13 1) 8))
(format t "tlut-ci14x2: i0=~A~%" (hex (efb-c 15 1) 8))

;; Switch TEV stage 0 to pass vertex color RASC/RASA directly
(bp-wgp #x28 #x000000)
(bp-wgp #xC0 #x08FFFA)
(bp-wgp #xC1 #x08FFD0)

;; 5. Line (0xA8) and Point (0xB8) primitives sized via BP 0x22
(draw-tex-quad 0 4 16 12 200 #x000000FF 0 0) ; black background
(bp-wgp #x22 #x00180C) ; line width 12 (2px), point size 24 (4px)
(draw-line 0 5 8 5 100 #x112233FF)
(draw-point 12 6 100 #x445566FF)
(format t "prim-line-point: l0=~A l1=~A lo=~A p0=~A po=~A~%"
        (hex (efb-c 4 4) 8) (hex (efb-c 4 5) 8) (hex (efb-c 4 7) 8)
        (hex (efb-c 12 6) 8) (hex (efb-c 14 6) 8))

;; 6. GENMODE (BP 0x00 bits 14-15) backface culling
(bp-wgp #x00 #x004000) ; cull back (CCW)
(draw-tri 0 8 4 8 0 12 100 #x00FF00FF) ; CW -> kept
(draw-tri 4 8 4 12 8 8 100 #xFF0000FF) ; CCW -> culled
(bp-wgp #x00 #x008000) ; cull front (CW)
(draw-tri 8 8 12 8 8 12 100 #x00FF00FF) ; CW -> culled
(draw-tri 12 8 12 12 16 8 100 #xFF0000FF) ; CCW -> kept
(bp-wgp #x00 #x00C000) ; cull all
(draw-tri 0 8 4 8 0 12 50 #x0000FFFF) ; culled (stays green)
(bp-wgp #x00 #x000000) ; cull none
(format t "genmode-cull: bk-cw=~A bk-ccw=~A fr-cw=~A fr-ccw=~A all=~A~%"
        (hex (efb-c 1 9) 8) (hex (efb-c 5 9) 8) (hex (efb-c 9 9) 8)
        (hex (efb-c 13 9) 8) (hex (efb-c 1 9) 8))

;; 7. BP 0x41 subtract (bit 11) and logic-op XOR/AND (bit 1 + bits 15:12)
(bp-wgp #x40 #x000000) ; disable depth test
(bp-wgp #x41 #x000018) ; normal write
(draw-tex-quad 0 12 12 16 100 #x80C040FF 0 0)
(bp-wgp #x41 #x000818) ; subtract (d - s)
(draw-tex-quad 0 12 4 16 100 #x20FF60FF 0 0)
(bp-wgp #x41 #x00601A) ; logic-op XOR (op 6)
(draw-tex-quad 4 12 8 16 100 #xF0F0F0FF 0 0)
(bp-wgp #x41 #x00101A) ; logic-op AND (op 1)
(draw-tex-quad 8 12 12 16 100 #xC080F0FF 0 0)
(format t "blend-sub-lop: sub=~A xor=~A and=~A~%"
        (hex (efb-c 2 14) 8) (hex (efb-c 6 14) 8) (hex (efb-c 10 14) 8))

(format t "batch173-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
