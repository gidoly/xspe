;;;; wii_hle_ppc_gx_tev_cmpr_logicop_batch202.lisp - Wii/GC HLE/MLE Batch 202:
;;;;   Live Broadway PPC32 guest execution at VA 0x80010000 driving WGP 0xCC008000:
;;;;     1) GX CMPR (DXT1/S3TC) compressed texture & RGB5A3 sampling:
;;;;          - 8x8 CMPR at MEM1 0x00140000 (c0=0xF800 red, c1=0x001F blue, row0=0x1B):
;;;;            (0,0)->FFFF0000, (1,0)->FF0000FF, (2,0)->FF9F005F, (3,0)->FF5F009F
;;;;          - 4x4 RGB5A3 at MEM1 0x00141000:
;;;;            (0,0)=0xC21F opaque -> FF8484FF
;;;;            (1,0)=0x4F84 translucent RGB -> FFFF8844, alpha (via TEV TEXA) -> FF929292
;;;;     2) GX TEV bias & scale (BP C0h bits 16..21):
;;;;          - ADD + bias=+0.5 + scale=x2 + clamp=1 on C1=(-96,-32,32) -> FF40C0FF
;;;;          - SUB + bias=-0.5 + scale=/2 + clamp=1 on C0=(16,64,200) -> FF000024
;;;;          - ADD + bias=0    + scale=x4 + clamp=1 on C1=(-96,-32,32) -> FF000080
;;;;     3) GX CMODE0 logic ops (BP 41h LO_ENABLE bit 1 + LOGICOP bits 12..15):
;;;;          - Base quad at [0..4]x[10..14] = FFAA5500
;;;;          - XOR (6) with FF0F0FF0 -> FFA55AF0
;;;;          - INVERT (10) -> FF5AA50F
;;;;          - AND (1) with FF0FF0FF -> FF0AA00F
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

(defun emit-vtx-pos-uv (x y z u v)
  (emit (ppc-li 4 x))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 y))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 z))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 u))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 v))
  (emit (ppc-sth 4 0 18)))

(defun emit-quad-pos-uv (x0 y0 x1 y1 z u v)
  (emit (ppc-li 4 #x80))
  (emit (ppc-stb 4 0 18))
  (emit (ppc-li 4 4))
  (emit (ppc-sth 4 0 18))
  (emit-vtx-pos-uv x0 y0 z u v)
  (emit-vtx-pos-uv x1 y0 z u v)
  (emit-vtx-pos-uv x1 y1 z u v)
  (emit-vtx-pos-uv x0 y1 z u v))

(defun emit-peek-efb-store (offset slot)
  (cond ((>= offset #x8000)
         (emit (ppc-ori 23 22 offset))
         (emit (ppc-lwz 4 0 23)))
        (t
         (emit (ppc-lwz 4 offset 22))))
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

;; Identity position matrix 0 (XF 0x0000..0x000B)
(dotimes (i 12) (xf-wgp1 i 0))
(xf-wgp1 0 #x3F800000)
(xf-wgp1 5 #x3F800000)
(xf-wgp1 10 #x3F800000)

;; Matrix index A: pmi=0, tmi[0]=0 (identity)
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

;; Lighting config: NUMCHANS=1, unlit
(xf-wgp1 #x1009 1)
(xf-wgp1 #x100E 0)
(xf-wgp1 #x1010 0)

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

;; PE_CONTROL (RGB8_Z24), ZMODE (LEQUAL + Z write), CMODE0, alpha ALWAYS
(bp-wgp #x43 #x000000)
(bp-wgp #x40 #x000017)
(bp-wgp #x41 #x000018)
(bp-wgp #x42 #x000000)
(bp-wgp #xF3 #x3F0000)

;; VAT 0: pos XYZ s16 shift 0, tex0 ST s16 shift 0
(cp-wgp #x50 #x00000200)
(cp-wgp #x60 #x00000001)
(cp-wgp #x70 #x00E00007)
(cp-wgp #x80 #x00000000)
(cp-wgp #x90 #x00000000)

;; Clear EFB depth [0..15] x [0..15] to far plane #x00FFFFFF
(dotimes (y 16)
  (dotimes (x 16)
    (gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; Seed 8x8 CMPR (DXT1) block 0 at MEM1 0x00140000:
;;   c0 = #xF800 (red 255,0,0), c1 = #x001F (blue 0,0,255), c0 > c1 -> 4-color mode
;;   row 0 selectors = 00 01 10 11 (#x1B)
(gc-write16 #x00140000 #xF800)
(gc-write16 #x00140002 #x001F)
(gc-write8  #x00140004 #x1B)
(gc-write8  #x00140005 #x00)
(gc-write8  #x00140006 #x00)
(gc-write8  #x00140007 #x00)

;; Seed 4x4 RGB5A3 texture at MEM1 0x00141000:
;;   (0,0) = #xC21F (opaque: R=16->#x84, G=16->#x84, B=31->#xFF, A=#xFF)
;;   (1,0) = #x4F84 (translucent: A=4->#x92, R=15->#xFF, G=8->#x88, B=4->#x44)
(gc-write16 #x00141000 #xC21F)
(gc-write16 #x00141002 #x4F84)

;; Assemble live Broadway PPC32 guest at VA 0x80010000 (PA 0x00010000)
(setq *asm-pc* #x00010000)
(emit (ppc-lis 14 #x8000))
(emit (ppc-ori 14 14 #x5000))     ; r14 = result buffer VA 0x80005000
(emit (ppc-lis 18 #xCC00))
(emit (ppc-ori 18 18 #x8000))     ; r18 = GX WGP VA 0xCC008000
(emit (ppc-lis 22 #xC800))        ; r22 = EFB uncached base VA 0xC8000000

;; Direct texel coordinates (SU_SSIZE=0, SU_TSIZE=0)
(emit-bp #x30 #x000000)
(emit-bp #x31 #x000000)

;; TEV stage 0: pass TEXC / TEXA directly
(emit-bp #x00 #x000000)
(emit-bp #x28 #x000040)
(emit-bp #xC0 #x08FFF8)
(emit-bp #xC1 #x08FFC0)
(emit-bp #x10 #x000000)

;; ---- Part 1a: CMPR (fmt #xE, 8x8, nearest, clamp) ----
(emit-bp #x80 #x000000)
(emit-bp #x84 #x000000)
(emit-bp #x88 #xE01C07)
(emit-bp #x94 #x00A000)

(emit-quad-pos-uv 0  0 4  4 0 0 0) ; index 0 -> red FFFF0000
(emit-peek-efb-store #x2008 0)
(emit-quad-pos-uv 4  0 8  4 0 1 0) ; index 1 -> blue FF0000FF
(emit-peek-efb-store #x2018 1)
(emit-quad-pos-uv 8  0 12 4 0 2 0) ; index 2 -> (5*c0+3*c1)>>3 = FF9F005F
(emit-peek-efb-store #x2028 2)
(emit-quad-pos-uv 12 0 16 4 0 3 0) ; index 3 -> (3*c0+5*c1)>>3 = FF5F009F
(emit-peek-efb-store #x2038 3)

;; ---- Part 1b: RGB5A3 (fmt 5, 4x4, nearest, clamp) ----
(emit-bp #x88 #x500C03)
(emit-bp #x94 #x00A080)

(emit-quad-pos-uv 0 4 4 8 0 0 0)   ; opaque #xC21F -> FF8484FF
(emit-peek-efb-store #x6008 4)
(emit-quad-pos-uv 4 4 8 8 0 1 0)   ; translucent #x4F84 RGB -> FFFF8844
(emit-peek-efb-store #x6018 5)
;; Route TEXA (operand 9) into RGB to verify 3-bit alpha expansion (#x92)
(emit-bp #xC0 #x08FFF9)
(emit-quad-pos-uv 8 4 12 8 0 1 0)  ; translucent #x4F84 A -> FF929292
(emit-peek-efb-store #x6028 6)

;; ---- Part 2: TEV Bias & Scale ----
;; C0 (BP #xE2/#xE3) = (R=16, G=64, B=200, A=255)
(emit-bp #xE2 #x0FF010)
(emit-bp #xE3 #x0400C8)
;; C1 (BP #xE4/#xE5) = (R=-96 [#x7A0], G=-32 [#x7E0], B=32 [#x020], A=255)
(emit-bp #xE4 #x0FF7A0)
(emit-bp #xE5 #x7E0020)

;; 2a: ADD, bias=+0.5 (1), scale=x2 (1), clamp=1, d=C1 (4) -> FF40C0FF
(emit-bp #xC0 #x19FFF4)
(emit-quad-pos-uv 0 8 4 10 0 0 0)
(emit-peek-efb-store #x9008 7)

;; 2b: SUB, bias=-0.5 (2), scale=/2 (3), clamp=1, d=C0 (2) -> FF000024
(emit-bp #xC0 #x3EFFF2)
(emit-quad-pos-uv 4 8 8 10 0 0 0)
(emit-peek-efb-store #x9018 8)

;; 2c: ADD, bias=0 (0), scale=x4 (2), clamp=1, d=C1 (4) -> FF000080
(emit-bp #xC0 #x28FFF4)
(emit-quad-pos-uv 8 8 12 10 0 0 0)
(emit-peek-efb-store #x9028 9)

;; ---- Part 3: CMODE0 Logic Ops (XOR, INVERT, AND) ----
;; Use C2 (BP #xE6/#xE7) as TEV output (d=6, no bias/scale)
(emit-bp #xC0 #x08FFF6)

;; Base quad: #xAA5500 at [0..4] x [10..14] -> FFAA5500
(emit-bp #x41 #x000018)
(emit-bp #xE6 #x0FF0AA)
(emit-bp #xE7 #x055000)
(emit-quad-pos-uv 0 10 4 14 0 0 0)
(emit-peek-efb-store #xC008 10)

;; XOR (6): LO_ENABLE=1, LOGICOP=6 -> BP #x41 = #x00601A
;;   #xAA5500 XOR #x0F0FF0 = #xA55AF0 -> FFA55AF0
(emit-bp #x41 #x00601A)
(emit-bp #xE6 #x0FF00F)
(emit-bp #xE7 #x00F0F0)
(emit-quad-pos-uv 0 10 4 14 0 0 0)
(emit-peek-efb-store #xC008 11)

;; INVERT (10): LO_ENABLE=1, LOGICOP=10 -> BP #x41 = #x00A01A
;;   NOT #xA55AF0 = #x5AA50F -> FF5AA50F
(emit-bp #x41 #x00A01A)
(emit-quad-pos-uv 0 10 4 14 0 0 0)
(emit-peek-efb-store #xC008 12)

;; AND (1): LO_ENABLE=1, LOGICOP=1 -> BP #x41 = #x00101A
;;   #x5AA50F AND #x0FF0FF = #x0AA00F -> FF0AA00F
(emit-bp #x41 #x00101A)
(emit-bp #xE6 #x0FF00F)
(emit-bp #xE7 #x0F00FF)
(emit-quad-pos-uv 0 10 4 14 0 0 0)
(emit-peek-efb-store #xC008 13)

;; Completion marker + spin
(emit (ppc-lis 4 #xB202))
(emit (ppc-ori 4 4 #xD00E))
(emit (ppc-stw 4 (* 4 14) 14))
(emit #x48000000)                  ; b 0

;; Step live Broadway PPC32 until done marker is written
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 10000)
                   (/= (gc-read32 (+ #x00005000 (* 4 14))) #xB202D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (format t "gx-cmpr: i0=~A i1=~A i2=~A i3=~A~%"
          (hex (gc-read32 #x00005000) 8)
          (hex (gc-read32 #x00005004) 8)
          (hex (gc-read32 #x00005008) 8)
          (hex (gc-read32 #x0000500C) 8))
  (format t "gx-rgb5a3: opq=~A rgb=~A a=~A~%"
          (hex (gc-read32 #x00005010) 8)
          (hex (gc-read32 #x00005014) 8)
          (hex (gc-read32 #x00005018) 8))
  (format t "gx-tev: add_h_x2=~A sub_h_d2=~A add_x4=~A~%"
          (hex (gc-read32 #x0000501C) 8)
          (hex (gc-read32 #x00005020) 8)
          (hex (gc-read32 #x00005024) 8))
  (format t "gx-logicop: base=~A xor=~A inv=~A and=~A~%"
          (hex (gc-read32 #x00005028) 8)
          (hex (gc-read32 #x0000502C) 8)
          (hex (gc-read32 #x00005030) 8)
          (hex (gc-read32 #x00005034) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x00005038) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch202: done~%"))
