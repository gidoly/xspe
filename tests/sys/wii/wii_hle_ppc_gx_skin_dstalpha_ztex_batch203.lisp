;;;; wii_hle_ppc_gx_skin_dstalpha_ztex_batch203.lisp - Wii/GC HLE/MLE Batch 203:
;;;;   Live Broadway PPC32 guest execution at VA 0x80010000 driving WGP 0xCC008000:
;;;;     1) XF per-vertex POSMTXIDX matrix skinning (VCD bit 0):
;;;;          - POSMTX 0 (XF 0000h, pmi=0) = identity
;;;;          - POSMTX 1 (XF 000Ch, pmi=3) = translate x -> x + 6
;;;;          - Draw red quad pmi=0 at local [0..4]x[0..4] -> EFB (2,2) = FFFF0000
;;;;          - Draw green quad pmi=3 at SAME local [0..4]x[0..4] -> EFB (8,2) = FF00FF00
;;;;     2) BP CMODE1 constant destination alpha (BP 42h, RGBA6_Z24):
;;;;          - PE_CONTROL = 1 (RGBA6_Z24), CMODE1 = 0001A4h (enable bit 8 + alpha A4h)
;;;;          - Draw quad with col0 = 20408020h -> EFB (2,6) = A6204182 (alpha A4h -> 6-bit A6h)
;;;;     3) BP Z-texture depth offset (TEV_Z_ENV_0/1 BP F4h/F5h):
;;;;          - I8 texel (0,0) = 20h at MEM1 00142000h
;;;;          - Z_OP_ADD (F5h=000004h) + bias 001000h on z=800000h -> depth (2,10) = 00801020
;;;;          - Z_OP_REPLACE (F5h=000008h) + bias 002340h -> depth (6,10) = 00002360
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

(defun emit-vtx-skin (pmidx x y z rgba u v)
  (emit (ppc-li 4 pmidx))
  (emit (ppc-stb 4 0 18))
  (emit (ppc-li 4 x))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 y))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 z))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-lis 4 (logand (ash rgba -16) #xFFFF)))
  (emit (ppc-ori 4 4 (logand rgba #xFFFF)))
  (emit (ppc-stw 4 0 18))
  (emit (ppc-li 4 u))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 v))
  (emit (ppc-sth 4 0 18)))

(defun emit-quad-skin (pmidx x0 y0 x1 y1 z rgba u v)
  (emit (ppc-li 4 #x80))
  (emit (ppc-stb 4 0 18))
  (emit (ppc-li 4 4))
  (emit (ppc-sth 4 0 18))
  (emit-vtx-skin pmidx x0 y0 z rgba u v)
  (emit-vtx-skin pmidx x1 y0 z rgba u v)
  (emit-vtx-skin pmidx x1 y1 z rgba u v)
  (emit-vtx-skin pmidx x0 y1 z rgba u v))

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

;; POSMTX 0 (XF 0000h..000Bh, pmi=0): identity
(dotimes (i 12) (xf-wgp1 i 0))
(xf-wgp1 0 #x3F800000)
(xf-wgp1 5 #x3F800000)
(xf-wgp1 10 #x3F800000)

;; POSMTX 1 (XF 000Ch..0017h, pmi=3): translate x -> x + 6.0f
(dotimes (i 12) (xf-wgp1 (+ 12 i) 0))
(xf-wgp1 12 #x3F800000)
(xf-wgp1 15 #x40C00000) ; 6.0f
(xf-wgp1 17 #x3F800000)
(xf-wgp1 22 #x3F800000)

;; Matrix index A: default pmi=0, tmi[0]=0
(xf-wgp1 #x1018 #x00000000)

;; Ortho projection: clip = eye, w = 1.0
(xf-wgp1 #x1020 #x3F800000)
(xf-wgp1 #x1021 0)
(xf-wgp1 #x1022 #x3F800000)
(xf-wgp1 #x1023 0)
(xf-wgp1 #x1024 #x3F800000)
(xf-wgp1 #x1025 0)
(xf-wgp1 #x1026 1)

;; Viewport: screen = (clip.x, clip.y, clip.z + 8388608.0) -> z=0 lands at 0x800000
(xf-wgp1 #x101A #x3F800000)
(xf-wgp1 #x101B #x3F800000)
(xf-wgp1 #x101C #x3F800000)
(xf-wgp1 #x101D #x43AB0000) ; 342.0f
(xf-wgp1 #x101E #x43AB0000) ; 342.0f
(xf-wgp1 #x101F #x4B000000) ; 8388608.0f

;; Lighting config: NUMCHANS=1, unlit, vertex color/alpha
(xf-wgp1 #x1009 1)
(xf-wgp1 #x100E 1)
(xf-wgp1 #x1010 1)

;; Texgen 0: regular 2x4 AB11 from TEX0 (src=5)
(xf-wgp1 #x1012 0)
(xf-wgp1 #x103F 1)
(xf-wgp1 #x1040 #x0280)

;; Scissor [0..15] x [0..15], offset (171, 171) -> (0, 0)
(bp-wgp #x59 #x02ACAB)
(bp-wgp #x20 #x156156)
(bp-wgp #x21 #x165165)

;; Identity swap table 0
(bp-wgp #xF6 #x000004)
(bp-wgp #xF7 #x00000E)

;; PE_CONTROL (RGB8_Z24), ZMODE (LEQUAL + Z write), CMODE0 (color+alpha), CMODE1 (0), alpha ALWAYS
(bp-wgp #x43 #x000000)
(bp-wgp #x40 #x000017)
(bp-wgp #x41 #x000018)
(bp-wgp #x42 #x000000)
(bp-wgp #xF3 #x3F0000)

;; VCD: POSMTXIDX (bit 0) + POS direct (bit 9) + COL0 direct (bit 13) + TEX0 direct (CP 60h bit 0)
;; VAT 0: pos XYZ s16 sh 0, col0 RGBA8888, tex0 ST s16 sh 0
(cp-wgp #x50 #x00002201)
(cp-wgp #x60 #x00000001)
(cp-wgp #x70 #x00E16007)
(cp-wgp #x80 #x00000000)
(cp-wgp #x90 #x00000000)

;; Clear EFB depth [0..15] x [0..15] to far plane #x00FFFFFF
(dotimes (y 16)
  (dotimes (x 16)
    (gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; Seed 4x4 I8 texture at MEM1 0x00142000: texel (0,0) = 0x20
(gc-write8 #x00142000 #x20)

;; Assemble live Broadway PPC32 guest at VA 0x80010000 (PA 0x00010000)
(setq *asm-pc* #x00010000)
(emit (ppc-lis 14 #x8000))
(emit (ppc-ori 14 14 #x5000))     ; r14 = result buffer VA 0x80005000
(emit (ppc-lis 18 #xCC00))
(emit (ppc-ori 18 18 #x8000))     ; r18 = GX WGP VA 0xCC008000
(emit (ppc-lis 22 #xC800))        ; r22 = EFB color base VA 0xC8000000
(emit (ppc-lis 23 #xC840))        ; r23 = EFB depth base VA 0xC8400000

;; Direct texel coordinates (SU_SSIZE=0, SU_TSIZE=0)
(emit-bp #x30 #x000000)
(emit-bp #x31 #x000000)

;; TEV stage 0: pass RASC / RASA directly (no texture)
(emit-bp #x00 #x000000)
(emit-bp #x28 #x000000)
(emit-bp #xC0 #x08FFFA)
(emit-bp #xC1 #x08FFD0)
(emit-bp #x10 #x000000)

;; ---- Part 1: XF Per-Vertex POSMTXIDX Matrix Skinning ----
;; Same local vertices (0,0)-(4,4) with pmi=0 (identity) vs pmi=3 (translate x+6)
(emit-quad-skin 0 0 0 4 4 0 #xFF0000FF 0 0) ; red at [0..4]x[0..4]
(emit-peek-base-store 22 #x2008 0)          ; EFB (2,2) -> FFFF0000
(emit-quad-skin 3 0 0 4 4 0 #x00FF00FF 0 0) ; green translated to [6..10]x[0..4]
(emit-peek-base-store 22 #x2020 1)          ; EFB (8,2) -> FF00FF00

;; ---- Part 2: BP CMODE1 Constant Destination Alpha (RGBA6_Z24) ----
(emit-bp #x43 #x000001)                     ; PE_CONTROL = RGBA6_Z24
(emit-bp #x42 #x0001A4)                     ; CMODE1: enable bit 8 + const alpha #xA4
(emit-quad-skin 0 0 4 4 8 0 #x20408020 0 0) ; vertex alpha #x20 overridden by #xA4 -> 6-bit #xA6
(emit-peek-base-store 22 #x6008 2)          ; EFB (2,6) -> A6204182

;; ---- Part 3: BP Z-Texture Depth Offset (TEV_Z_ENV_0/1 BP F4h/F5h) ----
(emit-bp #x43 #x000000)                     ; back to RGB8_Z24
(emit-bp #x42 #x000000)                     ; disable constant alpha
;; Enable I8 4x4 texture 0 at MEM1 0x00142000 (texel 0,0 = 0x20)
(emit-bp #x80 #x000000)
(emit-bp #x84 #x000000)
(emit-bp #x88 #x100C03)
(emit-bp #x94 #x00A100)
(emit-bp #x28 #x000040)

;; 3a: Z_OP_ADD (F5h=000004h, U8) + bias 001000h -> z = 800000 + 001000 + 20 = 00801020
(emit-bp #xF4 #x001000)
(emit-bp #xF5 #x000004)
(emit-quad-skin 0 0 8 4 12 0 #xFFFFFFFF 0 0)
(emit-peek-base-store 23 #xA008 3)          ; depth (2,10) -> 00801020

;; 3b: Z_OP_REPLACE (F5h=000008h, U8) + bias 002340h -> z = 002340 + 20 = 00002360
(emit-bp #xF4 #x002340)
(emit-bp #xF5 #x000008)
(emit-quad-skin 0 4 8 8 12 0 #xFFFFFFFF 0 0)
(emit-peek-base-store 23 #xA018 4)          ; depth (6,10) -> 00002360

;; Completion marker + spin
(emit (ppc-lis 4 #xB203))
(emit (ppc-ori 4 4 #xD00E))
(emit (ppc-stw 4 (* 4 5) 14))
(emit #x48000000)                  ; b 0

;; Step live Broadway PPC32 until done marker is written
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 10000)
                   (/= (gc-read32 (+ #x00005000 (* 4 5))) #xB203D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (format t "gx-skin: pmi0=~A pmi3=~A~%"
          (hex (gc-read32 #x00005000) 8)
          (hex (gc-read32 #x00005004) 8))
  (format t "gx-dstalpha: rgba6=~A~%"
          (hex (gc-read32 #x00005008) 8))
  (format t "gx-ztex: add=~A replace=~A~%"
          (hex (gc-read32 #x0000500C) 8)
          (hex (gc-read32 #x00005010) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x00005014) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch203: done~%"))
