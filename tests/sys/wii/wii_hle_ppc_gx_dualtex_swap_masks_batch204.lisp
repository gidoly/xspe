;;;; wii_hle_ppc_gx_dualtex_swap_masks_batch204.lisp - Wii/GC HLE/MLE Batch 204:
;;;;   Live Broadway PPC32 guest execution at VA 0x80010000 driving WGP 0xCC008000:
;;;;     1) XF DUALTEX post-transform matrix (XF 1012h + XF 1050h + XF 500h):
;;;;          - Dual matrix 0 translates (s, t) -> (s + 0.5, t + 0.5)
;;;;          - 4x4 RGBA8 texture: (0,0) = red (FF0000FF), (2,2) = cyan (00FFFFFF)
;;;;          - Draw quad with TEX0=(0,0) -> EFB (2,2) = FF00FFFF
;;;;     2) BP TEV channel swap table 1 (BP F8h/F9h, KSEL mode 1, tswap=1):
;;;;          - Swizzle (R,G,B,A) -> (B,R,G,A) via F8h=000002h, F9h=00000Dh
;;;;          - 4x4 RGBA8 texture: (0,0) = 102030FFh -> EFB (2,6) = FF301020
;;;;     3) BP EFB color/alpha/depth write-mask controls (CMODE0 bits 3/4, ZMODE bit 4):
;;;;          - RGBA6_Z24 base quad 11223344h at z=100 -> color 45102030h, depth 00000064h
;;;;          - Overlay quad AABBCCDDh at z=50 with CMODE0 color=0/alpha=1 + ZMODE z-write=0
;;;;            -> RGB stays 102030h, alpha updates to DFh (DF102030h), depth stays 00000064h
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

(defun emit-vtx (x y z rgba u v)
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

(defun emit-quad (x0 y0 x1 y1 z rgba u v)
  (emit (ppc-li 4 #x80))
  (emit (ppc-stb 4 0 18))
  (emit (ppc-li 4 4))
  (emit (ppc-sth 4 0 18))
  (emit-vtx x0 y0 z rgba u v)
  (emit-vtx x1 y0 z rgba u v)
  (emit-vtx x1 y1 z rgba u v)
  (emit-vtx x0 y1 z rgba u v))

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

(defun write-rgba8-texel (base x y rgba)
  (let ((b (+ base (* 2 (+ (* 4 y) x)))))
    (gc-write8 b (logand rgba #xFF))               ; A
    (gc-write8 (+ b 1) (ldb (byte 8 24) rgba))     ; R
    (gc-write8 (+ b 32) (ldb (byte 8 16) rgba))    ; G
    (gc-write8 (+ b 33) (ldb (byte 8 8) rgba))))   ; B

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

;; DUALMTX 0 (XF 0500h..050Bh): translate (s, t) -> (s + 0.5, t + 0.5), q -> q
(dotimes (i 12) (xf-wgp1 (+ #x500 i) 0))
(xf-wgp1 #x500 #x3F800000) ; 1.0f
(xf-wgp1 #x503 #x3F000000) ; +0.5f
(xf-wgp1 #x505 #x3F800000) ; 1.0f
(xf-wgp1 #x507 #x3F000000) ; +0.5f
(xf-wgp1 #x50A #x3F800000) ; 1.0f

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

;; Viewport: screen = (clip.x, clip.y, clip.z + 8388608.0)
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

;; Texgen 0: regular 2x4 AB11 from TEX0 (src=5), DUALTEX enabled (XF 1012h=1, XF 1050h=0)
(xf-wgp1 #x1012 1)
(xf-wgp1 #x103F 1)
(xf-wgp1 #x1040 #x0280)
(xf-wgp1 #x1050 0)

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

;; VCD: POS direct (bit 9) + COL0 direct (bit 13) + TEX0 direct (CP 60h bit 0)
;; VAT 0: pos XYZ s16 sh 0, col0 RGBA8888, tex0 ST s16 sh 0
(cp-wgp #x50 #x00002200)
(cp-wgp #x60 #x00000001)
(cp-wgp #x70 #x00E16007)
(cp-wgp #x80 #x00000000)
(cp-wgp #x90 #x00000000)

;; Clear EFB depth [0..15] x [0..15] to far plane #x00FFFFFF
(dotimes (y 16)
  (dotimes (x 16)
    (gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; Seed Part 1 4x4 RGBA8 texture at MEM1 0x00142000: (0,0)=red, (2,2)=cyan
(dotimes (i 64) (gc-write8 (+ #x00142000 i) 0))
(write-rgba8-texel #x00142000 0 0 #xFF0000FF)
(write-rgba8-texel #x00142000 2 2 #x00FFFFFF)

;; Seed Part 2 4x4 RGBA8 texture at MEM1 0x00142100: (0,0)=102030FFh
(dotimes (i 64) (gc-write8 (+ #x00142100 i) 0))
(write-rgba8-texel #x00142100 0 0 #x102030FF)

;; Assemble live Broadway PPC32 guest at VA 0x80010000 (PA 0x00010000)
(setq *asm-pc* #x00010000)
(emit (ppc-lis 14 #x8000))
(emit (ppc-ori 14 14 #x5000))     ; r14 = result buffer VA 0x80005000
(emit (ppc-lis 18 #xCC00))
(emit (ppc-ori 18 18 #x8000))     ; r18 = GX WGP VA 0xCC008000
(emit (ppc-lis 22 #xC800))        ; r22 = EFB color base VA 0xC8000000
(emit (ppc-lis 23 #xC840))        ; r23 = EFB depth base VA 0xC8400000

;; ---- Part 1: XF DUALTEX Post-Transform Matrix ----
;; SU_SSIZE0=3, SU_TSIZE0=3 -> s=0.5, t=0.5 lands at texel (2,2) = cyan
(emit-bp #x30 #x000003)
(emit-bp #x31 #x000003)
(emit-bp #x80 #x000000)           ; clamp, nearest
(emit-bp #x84 #x000000)           ; max_lod = 0
(emit-bp #x88 #x600C03)           ; RGBA8 (fmt=6), 4x4
(emit-bp #x94 #x00A100)           ; base = 0x00142000 >> 5
(emit-bp #x00 #x000000)           ; 1 TEV stage
(emit-bp #x28 #x000040)           ; enable stage 0 tex map0 coord0
(emit-bp #xC0 #x08FFF8)           ; pass TEXC
(emit-bp #xC1 #x08FFC0)           ; pass TEXA, tswap=0
(emit-bp #x10 #x000000)
(emit-quad 0 0 4 4 0 #xFFFFFFFF 0 0)
(emit-peek-base-store 22 #x2008 0) ; EFB (2,2) -> FF00FFFF

;; ---- Part 2: BP TEV Channel Swap Table 1 (R,G,B,A) -> (B,R,G,A) ----
(emit-xf #x1012 0)                ; disable DUALTEX
(emit-bp #x30 #x000000)           ; direct texel coords
(emit-bp #x31 #x000000)
(emit-bp #x94 #x00A108)           ; base = 0x00142100 >> 5
(emit-bp #xF8 #x000002)           ; table 1: new R=B(2), new G=R(0)
(emit-bp #xF9 #x00000D)           ; table 1: new B=G(1), new A=A(3)
(emit-bp #xC1 #x08FFC4)           ; pass TEXA, tswap=1
(emit-quad 0 4 4 8 0 #xFFFFFFFF 0 0)
(emit-peek-base-store 22 #x6008 1) ; EFB (2,6) -> FF301020

;; ---- Part 3: BP EFB Color-Only / Alpha-Only / Depth-Read-Only Masks ----
(emit-xf #x101F 0)                ; viewport z bias = 0.0f
(emit-bp #x43 #x000001)           ; PE_CONTROL = RGBA6_Z24
(emit-bp #x28 #x000000)           ; disable texture
(emit-bp #xC0 #x08FFFA)           ; pass RASC
(emit-bp #xC1 #x08FFD0)           ; pass RASA, tswap=0

;; Base quad: #x11223344 at z=100, color+alpha+z update enabled
(emit-bp #x41 #x000018)           ; CMODE0: color=1, alpha=1
(emit-bp #x40 #x000017)           ; ZMODE: LEQUAL, z-update=1
(emit-quad 0 8 4 12 100 #x11223344 0 0)
(emit-peek-base-store 22 #xA008 2) ; base color (2,10) -> 45102030

;; Masked overlay quad: #xAABBCCDD at z=50, color=0, alpha=1, z-update=0
(emit-bp #x41 #x000010)           ; CMODE0: color=0, alpha=1
(emit-bp #x40 #x000007)           ; ZMODE: LEQUAL, z-update=0
(emit-quad 0 8 4 12 50 #xAABBCCDD 0 0)
(emit-peek-base-store 22 #xA008 3) ; masked color (2,10) -> DF102030
(emit-peek-base-store 23 #xA008 4) ; depth (2,10) -> 00000064

;; Completion marker + spin
(emit (ppc-lis 4 #xB204))
(emit (ppc-ori 4 4 #xD00E))
(emit (ppc-stw 4 (* 4 5) 14))
(emit #x48000000)                 ; b 0

;; Step live Broadway PPC32 until done marker is written
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 10000)
                   (/= (gc-read32 (+ #x00005000 (* 4 5))) #xB204D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (format t "gx-dualtex: p22=~A~%"
          (hex (gc-read32 #x00005000) 8))
  (format t "gx-swap: t1=~A~%"
          (hex (gc-read32 #x00005004) 8))
  (format t "gx-masks: base=~A color=~A depth=~A~%"
          (hex (gc-read32 #x00005008) 8)
          (hex (gc-read32 #x0000500C) 8)
          (hex (gc-read32 #x00005010) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x00005014) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch204: done~%"))
