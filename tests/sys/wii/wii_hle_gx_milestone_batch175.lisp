;;;; wii_hle_gx_milestone_batch175.lisp - Wii/GC HLE/MLE Grand Milestone Batch 175:
;;;;   Unified Flipper/Hollywood GX draw & rasterization pipeline (Batches 171-174)
;;;;   in one live (gc-reset) (dol-boot) session:
;;;;     1. Vertex loader (direct & INDEX8), 0x80 QUAD, 0x90 TRIANGLES, Z-test,
;;;;        alpha-compare (BP 0xF3), and scissor clipping.
;;;;     2. Texture sampling (RGBA8, RGB565, RGB5A3, CMPR), TLUT palettes (CI4 RGB565,
;;;;        CI8 RGB5A3), and 2-stage TEV combiner (TEXC * RASC).
;;;;     3. RGBA6_Z24 6-bit quantization, constant alpha (BP 0x42), alpha write mask,
;;;;        Late-Z vs Early-Z on alpha reject, and TEV compare ops (R8_GT, R8_EQ).
;;;;     4. 0x98 TRIANGLESTRIP & 0xA0 TRIANGLEFAN with GENMODE backface culling,
;;;;        0xA8 line & 0xB8 point primitives, BP 0x41 subtract & XOR logic-op,
;;;;        and BP 0x52 EFB-to-XFB display copy verification.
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

(defun vtx-direct (x y z rgba)
  (w16 #x0C008000 (logand x #xFFFF))
  (w16 #x0C008000 (logand y #xFFFF))
  (w16 #x0C008000 (logand z #xFFFF))
  (w32 #x0C008000 (logand rgba #xFFFFFFFF))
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

(defun draw-quad (x0 y0 x1 y1 z rgba)
  (draw-tex-quad x0 y0 x1 y1 z rgba 0 0))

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
(defun efb-z (x y) (r32 (+ #x08400000 (* y 4096) (* x 4))))

(defun clear-efb-depth ()
  (dotimes (y 16)
    (dotimes (x 16)
      (w32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))
  nil)

(defun clear-efb-both ()
  (dotimes (y 16)
    (dotimes (x 16)
      (let ((off (+ (* y 4096) (* x 4))))
        (w32 (+ #x08000000 off) #xFF000000)
        (w32 (+ #x08400000 off) #x00FFFFFF))))
  nil)

;;; ---- Common GX setup (single live session) ----
(gc-reset)
(dol-boot)
(w32 #x0C003000 #xFFFFFFFF)
(w16 #x0C000002 #x0011) ; GPLinkEnable | GPReadEnable
(w16 #x0C001008 #x0002) ; PE alpha read mode 2 (read pixel alpha)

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
(bp-wgp #x42 #x000000)
(bp-wgp #xF3 #x3F0000)
(bp-wgp #x28 #x000000)
(bp-wgp #xC0 #x08FFFA)
(bp-wgp #xC1 #x08FFD0)

;; Clear EFB depth [0..15] x [0..15] to far plane #x00FFFFFF
(clear-efb-depth)

;;; ---- Section 1: Vertex Loader + Z-Test + Alpha-Test + Scissor ----
(cp-wgp #x50 #x00002200) ; direct pos + col0
(cp-wgp #x60 #x00000000)
(cp-wgp #x70 #x00014007)
(cp-wgp #x80 #x00000000)
(cp-wgp #x90 #x00000000)

;; Direct 0x80 QUAD [0..10] x [0..10] at z=100, color #x4080C0FF
(w8 #x0C008000 #x80)
(w16 #x0C008000 4)
(vtx-direct 0 0 100 #x4080C0FF)
(vtx-direct 10 0 100 #x4080C0FF)
(vtx-direct 10 10 100 #x4080C0FF)
(vtx-direct 0 10 100 #x4080C0FF)
(format t "s1-quad: in=~A/~A out=~A/~A~%"
        (hex (efb-c 5 5) 8) (hex (efb-z 5 5) 8)
        (hex (efb-c 12 5) 8) (hex (efb-z 12 5) 8))

;; Direct 0x90 TRIANGLES: Z-test reject (z=200), then pass (z=50)
(w8 #x0C008000 #x90)
(w16 #x0C008000 3)
(vtx-direct 2 2 200 #x00FF00FF)
(vtx-direct 8 2 200 #x00FF00FF)
(vtx-direct 2 8 200 #x00FF00FF)
(let ((rej-c (efb-c 3 3)) (rej-z (efb-z 3 3)))
  (w8 #x0C008000 #x90)
  (w16 #x0C008000 3)
  (vtx-direct 2 2 50 #xFF0000FF)
  (vtx-direct 8 2 50 #xFF0000FF)
  (vtx-direct 2 8 50 #xFF0000FF)
  (format t "s1-ztest: rej=~A/~A pass=~A/~A~%"
          (hex rej-c 8) (hex rej-z 8)
          (hex (efb-c 3 3) 8) (hex (efb-z 3 3) 8)))

;; Alpha compare: GREATER 0x80 (reject alpha=0x40, pass alpha=0xC0)
(bp-wgp #xF3 #x3C0080)
(w8 #x0C008000 #x80)
(w16 #x0C008000 4)
(vtx-direct 0 0 10 #xFFFF0040)
(vtx-direct 10 0 10 #xFFFF0040)
(vtx-direct 10 10 10 #xFFFF0040)
(vtx-direct 0 10 10 #xFFFF0040)
(let ((arej-c (efb-c 6 6)) (arej-z (efb-z 6 6)))
  (w8 #x0C008000 #x80)
  (w16 #x0C008000 4)
  (vtx-direct 4 4 10 #x00FF00C0)
  (vtx-direct 8 4 10 #x00FF00C0)
  (vtx-direct 8 8 10 #x00FF00C0)
  (vtx-direct 4 8 10 #x00FF00C0)
  (format t "s1-alpha: rej=~A/~A pass=~A/~A~%"
          (hex arej-c 8) (hex arej-z 8)
          (hex (efb-c 6 6) 8) (hex (efb-z 6 6) 8)))

;; INDEX8 0x80 QUAD clipped by scissor [0..7] x [0..7]
(bp-wgp #xF3 #x3F0000)
(bp-wgp #x21 #x15D15D)
(w16 #x00100000 0)  (w16 #x00100002 0)  (w16 #x00100004 5)
(w16 #x00100006 12) (w16 #x00100008 0)  (w16 #x0010000A 5)
(w16 #x0010000C 12) (w16 #x0010000E 12) (w16 #x00100010 5)
(w16 #x00100012 0)  (w16 #x00100014 12) (w16 #x00100016 5)
(w32 #x00100100 #x0000FFFF)
(cp-wgp #xA0 #x00100000) (cp-wgp #xB0 6)
(cp-wgp #xA2 #x00100100) (cp-wgp #xB2 4)
(cp-wgp #x50 #x00004400) ; pos=INDEX8, col0=INDEX8
(w8 #x0C008000 #x80)
(w16 #x0C008000 4)
(w8 #x0C008000 0) (w8 #x0C008000 0)
(w8 #x0C008000 1) (w8 #x0C008000 0)
(w8 #x0C008000 2) (w8 #x0C008000 0)
(w8 #x0C008000 3) (w8 #x0C008000 0)
(format t "s1-idx-scis: in=~A/~A clip=~A/~A~%"
        (hex (efb-c 6 6) 8) (hex (efb-z 6 6) 8)
        (hex (efb-c 9 9) 8) (hex (efb-z 9 9) 8))

;;; ---- Section 2: Textures + TLUT + 2-Stage TEV ----
(bp-wgp #x21 #x165165) ; restore scissor [0..15] x [0..15]
(clear-efb-both)

;; VAT 0: pos XYZ s16 shift 0, col0 RGBA8, tex0 ST f32; VCD: direct pos/col0/tex0
(cp-wgp #x50 #x00002200)
(cp-wgp #x60 #x00000001)
(cp-wgp #x70 #x01216007)
(cp-wgp #x80 #x00000000)
(cp-wgp #x90 #x00000000)

;; TEV stage 0: sample TEXC/TEXA -> REGPREV
(bp-wgp #x28 #x000040)
(bp-wgp #xC0 #x08FFF8)
(bp-wgp #xC1 #x08FFC0)

;; RGBA8 (fmt 6, 4x4) at 0x00101000
(w8 #x00101000 #xFF) (w8 #x00101001 #x12)
(w8 #x00101020 #x34) (w8 #x00101021 #x56)
(bind-tex 6 4 4 #x00101000)
(draw-tex-quad 0 0 2 2 100 #xFFFFFFFF #x3E000000 #x3E000000)

;; RGB565 (fmt 4, 4x4) at 0x00101100
(w16 #x00101100 #xF800) (w16 #x00101102 #x07E0)
(bind-tex 4 4 4 #x00101100)
(draw-tex-quad 2 0 4 2 100 #xFFFFFFFF #x3E000000 #x3E000000)
(draw-tex-quad 4 0 6 2 100 #xFFFFFFFF #x3EC00000 #x3E000000)

;; RGB5A3 (fmt 5, 4x4) at 0x00101200
(w16 #x00101200 #x801F) (w16 #x00101202 #x4A50)
(bind-tex 5 4 4 #x00101200)
(draw-tex-quad 6 0 8 2 100 #xFFFFFFFF #x3E000000 #x3E000000)
(draw-tex-quad 8 0 10 2 100 #xFFFFFFFF #x3EC00000 #x3E000000)

;; CMPR (fmt 14, 4x4) at 0x00101300
(w16 #x00101300 #xF800) (w16 #x00101302 #x001F) (w8 #x00101304 #x1B)
(bind-tex 14 4 4 #x00101300)
(draw-tex-quad 0 2 2 4 100 #xFFFFFFFF #x3E000000 #x3E000000)
(draw-tex-quad 2 2 4 4 100 #xFFFFFFFF #x3EC00000 #x3E000000)
(draw-tex-quad 4 2 6 4 100 #xFFFFFFFF #x3F200000 #x3E000000)
(draw-tex-quad 6 2 8 4 100 #xFFFFFFFF #x3F600000 #x3E000000)

;; CI4 (fmt 8, 8x8) with RGB565 TLUT (fmt 1, slot 0)
(w16 #x00102000 #xF800) (w16 #x00102002 #x07E0)
(load-tlut #x00102000 0 1)
(bind-tlut 1 0)
(w8 #x00101400 #x01)
(bind-tex 8 8 8 #x00101400)
(draw-tex-quad 8 2 10 4 100 #xFFFFFFFF #x3D800000 #x3D800000)
(draw-tex-quad 10 2 12 4 100 #xFFFFFFFF #x3E400000 #x3D800000)

;; CI8 (fmt 9, 8x4) with RGB5A3 TLUT (fmt 2, slot 1)
(w16 #x00102200 #x801F) (w16 #x00102202 #x4A50)
(load-tlut #x00102200 1 1)
(bind-tlut 2 1)
(w8 #x00101500 #x00) (w8 #x00101501 #x01)
(bind-tex 9 8 4 #x00101500)
(draw-tex-quad 12 2 14 4 100 #xFFFFFFFF #x3D800000 #x3E000000)
(draw-tex-quad 14 2 16 4 100 #xFFFFFFFF #x3E400000 #x3E000000)

(format t "s2-tex: rgba8=~A r565=~A/~A r5a3=~A/~A~%"
        (hex (efb-c 1 1) 8)
        (hex (efb-c 3 1) 8) (hex (efb-c 5 1) 8)
        (hex (efb-c 7 1) 8) (hex (efb-c 9 1) 8))
(format t "s2-cmpr: ~A/~A/~A/~A~%"
        (hex (efb-c 1 3) 8) (hex (efb-c 3 3) 8)
        (hex (efb-c 5 3) 8) (hex (efb-c 7 3) 8))
(format t "s2-tlut: ci4=~A/~A ci8=~A/~A~%"
        (hex (efb-c 9 3) 8) (hex (efb-c 11 3) 8)
        (hex (efb-c 13 3) 8) (hex (efb-c 15 3) 8))

;; 2-stage TEV combiner (GENMODE numtev=1): TEXC * RASC
(bp-wgp #x00 #x000400)
(bp-wgp #x28 #x000040)
(bp-wgp #xC2 #x08F0AF)
(bp-wgp #xC3 #x08E2F0)
(bind-tex 6 4 4 #x00101000)
(draw-tex-quad 0 4 4 8 100 #xFF8040FF #x3E000000 #x3E000000)
(format t "s2-tev2: px=~A~%" (hex (efb-c 2 6) 8))

;;; ---- Section 3: RGBA6_Z24 + Early/Late-Z + Constant Alpha + TEV Compare ----
(bp-wgp #x00 #x000000) ; numtev=0
(bp-wgp #x28 #x000000) ; pass RASC/RASA directly
(bp-wgp #xC0 #x08FFFA)
(bp-wgp #xC1 #x08FFD0)
(clear-efb-both)

;; RGBA6_Z24 (BP 0x43 = 1) + BP 0x42 constant alpha + alpha write mask
(bp-wgp #x43 #x000001)
(draw-quad 0 0 2 2 100 #xFF8142AB)
(bp-wgp #x42 #x000155)
(draw-quad 2 0 4 2 100 #x123456FF)
(let ((ca (efb-c 3 1)))
  (bp-wgp #x42 #x000000)
  (bp-wgp #x41 #x000008) ; color update only
  (draw-quad 2 0 4 2 50 #xFF0000FF)
  (bp-wgp #x41 #x000018)
  (format t "s3-rgba6: q0=~A ca=~A amask=~A~%"
          (hex (efb-c 1 1) 8) (hex ca 8) (hex (efb-c 3 1) 8)))

;; Late-Z vs Early-Z on alpha-test reject
(bp-wgp #x43 #x000000)
(bp-wgp #xF3 #x3F0000)
(draw-quad 4 0 8 2 200 #x102030FF)
(bp-wgp #xF3 #x3C0080)
(draw-quad 4 0 6 2 50 #xFF000010) ; rejected, late-Z keeps Z=0xC8
(bp-wgp #x43 #x000040)
(draw-quad 6 0 8 2 50 #xFF000010) ; rejected, early-Z writes Z=0x32
(bp-wgp #x43 #x000000)
(bp-wgp #xF3 #x3F0000)
(format t "s3-ezlz: lc=~A lz=~A ec=~A ez=~A~%"
        (hex (efb-c 5 1) 8) (hex (efb-z 5 1) 8)
        (hex (efb-c 7 1) 8) (hex (efb-z 7 1) 8))

;; TEV compare ops (bias=3): R8_GT and R8_EQ against REG0=(128,128,128)
(bp-wgp #xE2 #x000080)
(bp-wgp #xE3 #x080080)
(bp-wgp #xC0 #x0BA2CF) ; R8_GT
(draw-quad 8 0 10 2 100 #xC00000FF)
(draw-quad 10 0 12 2 100 #x400000FF)
(bp-wgp #xC0 #x0FA2CF) ; R8_EQ
(draw-quad 12 0 14 2 100 #x800000FF)
(draw-quad 14 0 16 2 100 #x810000FF)
(bp-wgp #xC0 #x08FFFA)
(format t "s3-cmp: rgt=~A/~A req=~A/~A~%"
        (hex (efb-c 9 1) 8) (hex (efb-c 11 1) 8)
        (hex (efb-c 13 1) 8) (hex (efb-c 15 1) 8))

;;; ---- Section 4: Primitives + Culling + Blend/Sub/XOR + EFB-to-XFB Copy ----
;; Black background for rows 4..15
(draw-quad 0 4 16 16 200 #x000000FF)

;; 0x98 TRIANGLESTRIP & 0xA0 TRIANGLEFAN with GENMODE backface culling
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
(format t "s4-strip-fan: s0=~A s1=~A f0=~A f1=~A~%"
        (hex (efb-c 1 11) 8) (hex (efb-c 5 9) 8)
        (hex (efb-c 13 9) 8) (hex (efb-c 9 13) 8))

;; 0xA8 line & 0xB8 point primitives sized via BP 0x22
(bp-wgp #x22 #x00180C) ; line width 12 (2px), point size 24 (4px)
(draw-line 0 5 8 5 100 #x112233FF)
(draw-point 12 6 100 #x445566FF)
(format t "s4-prim: l0=~A l1=~A lo=~A p0=~A po=~A~%"
        (hex (efb-c 4 4) 8) (hex (efb-c 4 5) 8) (hex (efb-c 4 7) 8)
        (hex (efb-c 12 6) 8) (hex (efb-c 14 6) 8))

;; BP 0x41 subtract (bit 11) & logic-op XOR (bit 1 + op 6)
(bp-wgp #x40 #x000000)
(bp-wgp #x41 #x000018)
(draw-quad 0 12 8 16 100 #x80C040FF)
(bp-wgp #x41 #x000818) ; subtract
(draw-quad 0 12 4 16 100 #x20FF60FF)
(bp-wgp #x41 #x00601A) ; XOR
(draw-quad 4 12 8 16 100 #xF0F0F0FF)
(bp-wgp #x41 #x000018)
(bp-wgp #x40 #x000017)
(format t "s4-blend: sub=~A xor=~A~%"
        (hex (efb-c 2 14) 8) (hex (efb-c 6 14) 8))

;; BP 0x52 EFB-to-XFB display copy of [0..15] x [0..15] to MEM1 0x00200000
(w32 #x00200000 0)
(w32 #x00200140 0)
(bp-wgp #x49 #x000000) ; x0=0, y0=0
(bp-wgp #x4A #x003C0F) ; w-1=15, h-1=15 (16x16)
(bp-wgp #x4B #x010000) ; dest 0x00200000 >> 5
(bp-wgp #x4D #x000001) ; stride 1 (32 bytes/row)
(bp-wgp #x4E #x000100) ; yscale 256 (1:1)
(bp-wgp #x53 #x000000) ; vertical filter identity (sum=0 -> w1=64)
(bp-wgp #x54 #x000000)
(bp-wgp #x52 #x004000) ; bit 14 = display/XFB copy, no clear
(format t "s4-xfb: nz=~D px=~A~%"
        (if (/= (r32 #x00200000) 0) 1 0)
        (hex (r32 #x00200140) 8))

(format t "batch175-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
