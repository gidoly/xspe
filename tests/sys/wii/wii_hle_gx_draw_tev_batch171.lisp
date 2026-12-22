;;;; wii_hle_gx_draw_tev_batch171.lisp - Wii/GC HLE/MLE Batch 171:
;;;;   - GX vertex loader (VCD_LO/HI, VAT_A/B/C), direct & indexed (INDEX8)
;;;;     attributes, 0x80 QUADS and 0x90 TRIANGLES via linked WGP FIFO.
;;;;   - XF identity pos matrix, ortho projection, viewport, color channels.
;;;;   - BP TEV stage (RAS0 pass-through & K0 constant), alpha compare (0xF3),
;;;;     Z-mode (0x40), blend mode (0x41), scissor + offset (0x20/0x21/0x59).
;;;;   - EFB color & depth peek verification at 0x08000000 / 0x08400000.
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

(defun efb-c (x y) (r32 (+ #x08000000 (* y 4096) (* x 4))))
(defun efb-z (x y) (r32 (+ #x08400000 (* y 4096) (* x 4))))

(gc-reset)
(dol-boot)
(w32 #x0C003000 #xFFFFFFFF)
(w16 #x0C000002 #x0011) ; GPLinkEnable | GPReadEnable
(w16 #x0C001008 #x0002) ; PE alpha read mode 2

;; Identity position matrix 0 (XF 0x0000..0x000B)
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

;; Viewport: screen = (clip.x + 342 - 342, clip.y + 342 - 342, clip.z)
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

;; Scissor [0..15] x [0..15], offset (171, 171) -> (0, 0)
(bp-wgp #x59 #x02ACAB)
(bp-wgp #x20 #x156156)
(bp-wgp #x21 #x165165)

;; Genmode (1 TEV stage, no cull), PE_CONTROL (RGB8_Z24, late Z), ZMODE (LEQUAL + write)
(bp-wgp #x00 #x000000)
(bp-wgp #x43 #x000000)
(bp-wgp #x40 #x000017)
(bp-wgp #x41 #x000018) ; color + alpha update, no blend
(bp-wgp #xF3 #x3F0000) ; alpha compare ALWAYS

;; TEV stage 0: pass-through RAS0 with identity swap table 0 (R=0, G=1, B=2, A=3)
(bp-wgp #x28 #x000000)
(bp-wgp #xF6 #x000004)
(bp-wgp #xF7 #x00000E)
(bp-wgp #xC0 #x08FFFA)
(bp-wgp #xC1 #x08FFD0)

;; VAT 0: pos XYZ s16 shift 0, col0 RGBA8; VCD_LO: pos=direct, col0=direct
(cp-wgp #x50 #x00002200)
(cp-wgp #x60 #x00000000)
(cp-wgp #x70 #x00014007)
(cp-wgp #x80 #x00000000)
(cp-wgp #x90 #x00000000)

;; Clear EFB depth [0..15] x [0..15] to far plane #x00FFFFFF before Z-tested draws
(dotimes (y 16)
  (dotimes (x 16)
    (w32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; 1. Direct 0x80 QUAD [0..10] x [0..10] at z=100, color #x4080C0FF
(w8 #x0C008000 #x80)
(w16 #x0C008000 4)
(vtx-direct 0 0 100 #x4080C0FF)
(vtx-direct 10 0 100 #x4080C0FF)
(vtx-direct 10 10 100 #x4080C0FF)
(vtx-direct 0 10 100 #x4080C0FF)
(format t "quad-dir: in=~A/~A out=~A/~A~%"
        (hex (efb-c 5 5) 8) (hex (efb-z 5 5) 8)
        (hex (efb-c 12 5) 8) (hex (efb-z 12 5) 8))

;; 2. Direct 0x90 TRIANGLES: Z-test reject (z=200 > 100), then Z-test pass (z=50 <= 100)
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
  (format t "ztest-tri: rej=~A/~A pass=~A/~A~%"
          (hex rej-c 8) (hex rej-z 8)
          (hex (efb-c 3 3) 8) (hex (efb-z 3 3) 8)))

;; 3. Alpha compare: GREATER 0x80 (reject alpha=0x40, pass alpha=0xC0)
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
  (format t "alpha-test: rej=~A/~A pass=~A/~A~%"
          (hex arej-c 8) (hex arej-z 8)
          (hex (efb-c 6 6) 8) (hex (efb-z 6 6) 8)))

;; 4. Indexed (INDEX8) 0x80 QUAD with scissor clipping to [0..7] x [0..7]
(bp-wgp #xF3 #x3F0000) ; alpha compare ALWAYS
(bp-wgp #x21 #x15D15D) ; right=7, bottom=7
;; Pos array at 0x00100000 (stride 6): (0,0,5) (12,0,5) (12,12,5) (0,12,5)
(w16 #x00100000 0)  (w16 #x00100002 0)  (w16 #x00100004 5)
(w16 #x00100006 12) (w16 #x00100008 0)  (w16 #x0010000A 5)
(w16 #x0010000C 12) (w16 #x0010000E 12) (w16 #x00100010 5)
(w16 #x00100012 0)  (w16 #x00100014 12) (w16 #x00100016 5)
;; Color0 array at 0x00100100 (stride 4): #x0000FFFF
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
(format t "idx-scis: in=~A/~A clip=~A/~A~%"
        (hex (efb-c 6 6) 8) (hex (efb-z 6 6) 8)
        (hex (efb-c 9 9) 8) (hex (efb-z 9 9) 8))

;; 5. TEV K0 constant + SRC_ALPHA / INV_SRC_ALPHA blend
(bp-wgp #x21 #x165165) ; restore scissor [0..15] x [0..15]
(w32 #x0800E038 #xFF000064) ; EFB color (14,14) = #xFF000064
(w32 #x0840E038 #x00FFFFFF) ; EFB depth (14,14) = #x00FFFFFF
(cp-wgp #x50 #x00002200)    ; restore direct pos+col0
(bp-wgp #xE0 #x8800C8)      ; K0 R=200 (0xC8), A=128 (0x80)
(bp-wgp #xE1 #x800000)      ; K0 G=0, B=0
(bp-wgp #xF6 #x0018C4)      ; kcsel0=12 (K0), kasel0=12 (K0.a), keep swap0 R=0 G=1
(bp-wgp #xC0 #x08FFFE)      ; color d=KONST
(bp-wgp #xC1 #x08FFE0)      ; alpha d=KONST_A
(bp-wgp #x41 #x0004B9)      ; blend on, src=SRC_ALPHA, dst=INV_SRC_ALPHA, upd color+alpha
(w8 #x0C008000 #x80)
(w16 #x0C008000 4)
(vtx-direct 12 12 10 #xFFFFFFFF)
(vtx-direct 15 12 10 #xFFFFFFFF)
(vtx-direct 15 15 10 #xFFFFFFFF)
(vtx-direct 12 15 10 #xFFFFFFFF)
(format t "tev-blend: px=~A/~A~%"
        (hex (efb-c 14 14) 8) (hex (efb-z 14 14) 8))

(format t "batch171-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
