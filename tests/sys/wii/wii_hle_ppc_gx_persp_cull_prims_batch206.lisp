;;;; wii_hle_ppc_gx_persp_cull_prims_batch206.lisp - Wii/GC HLE/MLE Batch 206:
;;;;   Live Broadway PPC32 guest execution at VA 0x80010000 driving WGP 0xCC008000:
;;;;     1) XF perspective projection (XF 1020h..1026h, 1026h=0) and W-divide:
;;;;          - p0=1.0, p1=0.0, p2=1.0, p3=0.0, p4=-1.0, p5=0.0, p6=0
;;;;          - 3D quad [0..8]x[0..8] at z=-2 -> w=2.0 -> screen [0..4]x[0..4]
;;;;          - EFB (3,1) = FFFF0000 (inside), EFB (5,5) = 00000000 (foreshortened out)
;;;;     2) BP GENMODE back-face vs front-face culling (BP 00h bits 14..15, cm2hw):
;;;;          - Ortho projection restored; CW = front (area > 0), CCW = back (area < 0)
;;;;          - cull=1 (BP 00h=004000h, CULL_BACK): CCW culled (00000000), CW drawn (FF00FF00)
;;;;          - cull=2 (BP 00h=008000h, CULL_FRONT): CW culled (00000000), CCW drawn (FF0000FF)
;;;;     3) Primitive assembly modes (with BP 22h line width / point size = 24 sixths = 4px):
;;;;          - Triangle strip (98h): yellow quad [0..4]x[8..12] -> EFB (3,11) = FFFFFF00
;;;;          - Triangle fan (A0h): cyan quad [8..12]x[8..12] -> EFB (9,11) = FF00FFFF
;;;;          - Line (A8h): magenta segment (16,10)-(20,10) -> EFB (18,10) = FFFF00FF
;;;;          - Point (B8h): white point at (26,10) -> EFB (26,10) = FFFFFFFF
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial titles.

(in-package :sys.gc)

(defun ppc-lis (rd imm)
  (logior (ash 15 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-li (rd imm)
  (logior (ash 14 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-ori (ra rs imm)
  (logior (ash 24 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-lwz (rd d ra)
  (logior (ash 32 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-sth (rs d ra)
  (logior (ash 44 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stb (rs d ra)
  (logior (ash 38 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))

(defparameter *asm-pc* 0)
(defun emit (word)
  (gc-write32 *asm-pc* (logand word #xFFFFFFFF))
  (setq *asm-pc* (+ *asm-pc* 4))
  nil)

(defun emit-bp (reg val)
  (let ((word (logior (ash (logand reg #xFF) 24) (logand val #xFFFFFF))))
    (emit (ppc-li 5 #x61))
    (emit (ppc-stb 5 0 18))
    (emit (ppc-lis 4 (logand (ash word -16) #xFFFF)))
    (emit (ppc-ori 4 4 (logand word #xFFFF)))
    (emit (ppc-stw 4 0 18))))

(defun emit-xf (addr val)
  (emit (ppc-li 5 #x10))
  (emit (ppc-stb 5 0 18))
  (emit (ppc-li 4 (logand addr #xFFFF)))
  (emit (ppc-stw 4 0 18))
  (emit (ppc-lis 4 (logand (ash val -16) #xFFFF)))
  (emit (ppc-ori 4 4 (logand val #xFFFF)))
  (emit (ppc-stw 4 0 18)))

(defun emit-begin (op count)
  (emit (ppc-li 4 op))
  (emit (ppc-stb 4 0 18))
  (emit (ppc-li 4 count))
  (emit (ppc-sth 4 0 18)))

(defun emit-vtx (x y z rgba)
  (emit (ppc-li 4 x))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 y))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 z))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-lis 4 (logand (ash rgba -16) #xFFFF)))
  (emit (ppc-ori 4 4 (logand rgba #xFFFF)))
  (emit (ppc-stw 4 0 18)))

(defun emit-peek-base-store (base-reg offset slot)
  (cond ((>= offset #x8000)
         (emit (ppc-ori 24 base-reg offset))
         (emit (ppc-lwz 4 0 24)))
        (t
         (emit (ppc-lwz 4 offset base-reg))))
  (emit (ppc-stw 4 (* 4 slot) 14)))

(defun cp-wgp (reg val)
  (gc-write8 #x0C008000 #x08)
  (gc-write8 #x0C008000 (logand reg #xFF))
  (gc-write32 #x0C008000 (logand val #xFFFFFFFF))
  nil)

(defun xf-wgp1 (addr val)
  (gc-write8 #x0C008000 #x10)
  (gc-write16 #x0C008000 0)
  (gc-write16 #x0C008000 (logand addr #xFFFF))
  (gc-write32 #x0C008000 (logand val #xFFFFFFFF))
  nil)

(defun bp-wgp (reg val)
  (gc-write8 #x0C008000 #x61)
  (gc-write32 #x0C008000 (logior (ash (logand reg #xFF) 24) (logand val #xFFFFFF)))
  nil)

(defun hex (v w) (format nil "~V,'0X" w v))

(gc-reset)
(setq *dol-entry* #x80010000)
(dol-boot)

;; Zero result buffer (0x5000..0x50FF)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))

;; Pre-setup GX pipeline state
(gc-write32 #x0C003000 #xFFFFFFFF)
(gc-write16 #x0C000002 #x0011) ; GPLinkEnable | GPReadEnable
(gc-write16 #x0C001008 #x0002) ; PE alpha read mode 2

;; POSMTX 0 (XF 0000h..000Bh): identity
(dotimes (i 12) (xf-wgp1 i 0))
(xf-wgp1 0 #x3F800000)
(xf-wgp1 5 #x3F800000)
(xf-wgp1 10 #x3F800000)

;; Matrix index A: pmi=0
(xf-wgp1 #x1018 #x00000000)

;; Viewport: screen = (clip.x / w, clip.y / w, clip.z / w)
(xf-wgp1 #x101A #x3F800000)
(xf-wgp1 #x101B #x3F800000)
(xf-wgp1 #x101C #x3F800000)
(xf-wgp1 #x101D #x43AB0000) ; 342.0f
(xf-wgp1 #x101E #x43AB0000) ; 342.0f
(xf-wgp1 #x101F #x00000000) ; 0.0f

;; Lighting config: NUMCHANS=1, unlit, vertex color/alpha
(xf-wgp1 #x1009 1)
(xf-wgp1 #x100E 1)
(xf-wgp1 #x1010 1)

;; No texgens, no DUALTEX
(xf-wgp1 #x1012 0)
(xf-wgp1 #x103F 0)

;; Scissor [0..31] x [0..15], offset (171, 171) -> (0, 0)
;; BP 20h = (left<<12)|top, BP 21h = (right<<12)|bottom
(bp-wgp #x59 #x02ACAB)
(bp-wgp #x20 #x156156)
(bp-wgp #x21 #x175165)

;; Identity swap table 0 (R,G,B,A) -> (R,G,B,A)
(bp-wgp #xF6 #x000004)
(bp-wgp #xF7 #x00000E)

;; PE_CONTROL (RGB8_Z24), ZMODE (LEQUAL + Z write), CMODE0 (color+alpha), CMODE1 (0), alpha ALWAYS
(bp-wgp #x43 #x000000)
(bp-wgp #x40 #x000017)
(bp-wgp #x41 #x000018)
(bp-wgp #x42 #x000000)
(bp-wgp #xF3 #x3F0000)

;; No textures, 1 TEV stage passing RASC / RASA, line width = 24 (4px), point size = 24 (4px)
(bp-wgp #x00 #x000000)
(bp-wgp #x28 #x000000)
(bp-wgp #xC0 #x08FFFA)
(bp-wgp #xC1 #x08FFD0)
(bp-wgp #x10 #x000000)
(bp-wgp #x22 #x001818)

;; VCD: POS direct (bit 9) + COL0 direct (bit 13)
;; VAT 0: pos XYZ s16 sh 0, col0 RGBA8888
(cp-wgp #x50 #x00002200)
(cp-wgp #x60 #x00000000)
(cp-wgp #x70 #x00016007)
(cp-wgp #x80 #x00000000)
(cp-wgp #x90 #x00000000)

;; Clear EFB color & depth [0..31] x [0..15]
(dotimes (y 16)
  (dotimes (x 32)
    (gc-write32 (+ #x08000000 (* y 4096) (* x 4)) #x00000000)
    (gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; Assemble live Broadway PPC32 guest at VA 0x80010000 (PA 0x00010000)
(setq *asm-pc* #x00010000)
(emit (ppc-lis 14 #x8000))
(emit (ppc-ori 14 14 #x5000))     ; r14 = result buffer VA 0x80005000
(emit (ppc-lis 18 #xCC00))
(emit (ppc-ori 18 18 #x8000))     ; r18 = GX WGP VA 0xCC008000
(emit (ppc-lis 22 #xC800))        ; r22 = EFB color base VA 0xC8000000

;; ---- Part 1: Perspective Projection (XF 1026h = 0) & W-divide ----
(emit-xf #x1020 #x3F800000)        ; p0 = 1.0f
(emit-xf #x1021 #x00000000)        ; p1 = 0.0f
(emit-xf #x1022 #x3F800000)        ; p2 = 1.0f
(emit-xf #x1023 #x00000000)        ; p3 = 0.0f
(emit-xf #x1024 #xBF800000)        ; p4 = -1.0f
(emit-xf #x1025 #x00000000)        ; p5 = 0.0f
(emit-xf #x1026 #x00000000)        ; perspective mode
(emit-begin #x80 4)                ; GX_QUADS at z = -2 -> w = 2 -> screen [0..4] x [0..4]
(emit-vtx 0 0 -2 #xFF0000FF)
(emit-vtx 8 0 -2 #xFF0000FF)
(emit-vtx 8 8 -2 #xFF0000FF)
(emit-vtx 0 8 -2 #xFF0000FF)
(emit-peek-base-store 22 #x100C 0) ; EFB (3,1) inside foreshortened quad -> FFFF0000
(emit-peek-base-store 22 #x5014 1) ; EFB (5,5) outside foreshortened quad -> 00000000

;; ---- Part 2: Back-Face vs Front-Face Culling (GENMODE BP 00h bits 14..15) ----
;; Switch to orthographic projection (XF 1026h = 1)
(emit-xf #x1024 #x3F800000)        ; p4 = 1.0f
(emit-xf #x1026 #x00000001)        ; ortho mode

;; HW cull=1 (BP 00h = 004000h): CULL_BACK (culls CCW area < 0, keeps CW area > 0)
(emit-bp #x00 #x004000)
(emit-begin #x90 3)                ; CCW triangle in [8..12] x [0..4] -> CULLED
(emit-vtx 8 0 0 #x00FF00FF)
(emit-vtx 8 4 0 #x00FF00FF)
(emit-vtx 12 0 0 #x00FF00FF)
(emit-begin #x90 3)                ; CW triangle in [12..16] x [0..4] -> DRAWN
(emit-vtx 12 0 0 #x00FF00FF)
(emit-vtx 16 0 0 #x00FF00FF)
(emit-vtx 12 4 0 #x00FF00FF)
(emit-peek-base-store 22 #x1024 2) ; EFB (9,1) -> 00000000
(emit-peek-base-store 22 #x1034 3) ; EFB (13,1) -> FF00FF00

;; HW cull=2 (BP 00h = 008000h): CULL_FRONT (culls CW area > 0, keeps CCW area < 0)
(emit-bp #x00 #x008000)
(emit-begin #x90 3)                ; CW triangle in [16..20] x [0..4] -> CULLED
(emit-vtx 16 0 0 #x0000FFFF)
(emit-vtx 20 0 0 #x0000FFFF)
(emit-vtx 16 4 0 #x0000FFFF)
(emit-begin #x90 3)                ; CCW triangle in [20..24] x [0..4] -> DRAWN
(emit-vtx 20 0 0 #x0000FFFF)
(emit-vtx 20 4 0 #x0000FFFF)
(emit-vtx 24 0 0 #x0000FFFF)
(emit-peek-base-store 22 #x1044 4) ; EFB (17,1) -> 00000000
(emit-peek-base-store 22 #x1054 5) ; EFB (21,1) -> FF0000FF

;; ---- Part 3: Triangle Strip (98h), Triangle Fan (A0h), Line (A8h), Point (B8h) ----
(emit-bp #x00 #x000000)           ; CULL_NONE

;; Triangle Strip (98h): yellow [0..4] x [8..12]
(emit-begin #x98 4)
(emit-vtx 0 8 0 #xFFFF00FF)
(emit-vtx 4 8 0 #xFFFF00FF)
(emit-vtx 0 12 0 #xFFFF00FF)
(emit-vtx 4 12 0 #xFFFF00FF)
(emit-peek-base-store 22 #xB00C 6) ; EFB (3,11) -> FFFFFF00

;; Triangle Fan (A0h): cyan [8..12] x [8..12]
(emit-begin #xA0 4)
(emit-vtx 8 8 0 #x00FFFFFF)
(emit-vtx 12 8 0 #x00FFFFFF)
(emit-vtx 12 12 0 #x00FFFFFF)
(emit-vtx 8 12 0 #x00FFFFFF)
(emit-peek-base-store 22 #xB024 7) ; EFB (9,11) -> FF00FFFF

;; Line (A8h): magenta segment (16,10)-(20,10), width=4px -> y=[8..12]
(emit-begin #xA8 2)
(emit-vtx 16 10 0 #xFF00FFFF)
(emit-vtx 20 10 0 #xFF00FFFF)
(emit-peek-base-store 22 #xA048 8) ; EFB (18,10) -> FFFF00FF

;; Point (B8h): white point at (26,10), size=4px -> [24..28] x [8..12]
(emit-begin #xB8 1)
(emit-vtx 26 10 0 #xFFFFFFFF)
(emit-peek-base-store 22 #xA068 9) ; EFB (26,10) -> FFFFFFFF

;; Completion marker + spin
(emit (ppc-lis 4 #xB206))
(emit (ppc-ori 4 4 #xD00E))
(emit (ppc-stw 4 (* 4 10) 14))
(emit #x48000000)                 ; b 0

;; Step live Broadway PPC32 until done marker is written
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 10000)
                   (/= (gc-read32 (+ #x00005000 (* 4 10))) #xB206D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (format t "gx-persp: in=~A out=~A~%"
          (hex (gc-read32 #x00005000) 8)
          (hex (gc-read32 #x00005004) 8))
  (format t "gx-cull: back-ccw=~A back-cw=~A front-cw=~A front-ccw=~A~%"
          (hex (gc-read32 #x00005008) 8)
          (hex (gc-read32 #x0000500C) 8)
          (hex (gc-read32 #x00005010) 8)
          (hex (gc-read32 #x00005014) 8))
  (format t "gx-prims: strip=~A fan=~A line=~A point=~A~%"
          (hex (gc-read32 #x00005018) 8)
          (hex (gc-read32 #x0000501C) 8)
          (hex (gc-read32 #x00005020) 8)
          (hex (gc-read32 #x00005024) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x00005028) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch206: done~%"))
