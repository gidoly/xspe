;;;; wii_hle_ppc_gx_adv_grand_milestone_batch205.lisp - Wii/GC HLE/MLE Grand Milestone Batch 205:
;;;;   Unified live Broadway PPC32 guest execution at VA 0x80010000 driving WGP 0xCC008000,
;;;;   combining Batches 201-204 in a single sequential 4-stage pipeline:
;;;;     Stage 1 (Wrap Modes + BP Indirect Texturing):
;;;;       CLAMP/REPEAT/MIRROR at u=1.25 via TEXMTX6, then IND_MTX0/TEV_IND0 UV perturbation.
;;;;     Stage 2 (CMPR DXT1 + RGB5A3 + TEV Bias/Scale + CMODE0 Logic Ops):
;;;;       CMPR 4-color endpoints/interpolated texels, RGB5A3 opaque/translucent,
;;;;       TEV bias/scale (+0.5 x2, -0.5 /2, 0 x4), and CMODE0 XOR/INVERT/AND.
;;;;     Stage 3 (POSMTXIDX Skinning + CMODE1 Dst-Alpha + TEV_Z_ENV Z-Texture):
;;;;       Per-vertex pmi=0/pmi=3, RGBA6_Z24 constant dst-alpha #xA4, Z_OP_ADD/Z_OP_REPLACE.
;;;;     Stage 4 (DUALTEX Post-Transform + Swap Table 1 + EFB Write Masks):
;;;;       DUALTEX UV translation, KSEL swap table 1 (R,G,B,A)->(B,R,G,A),
;;;;       and color=0/alpha=1/z-update=0 write mask verification.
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

(defun emit-cp (reg val)
  (emit (ppc-li 5 #x08))
  (emit (ppc-stb 5 0 18))
  (emit (ppc-li 4 (logand reg #xFF)))
  (emit (ppc-stb 4 0 18))
  (emit (ppc-lis 4 (logand (ash val -16) #xFFFF)))
  (emit (ppc-ori 4 4 (logand val #xFFFF)))
  (emit (ppc-stw 4 0 18)))

(defun emit-xf1 (addr val)
  (emit (ppc-li 5 #x10))
  (emit (ppc-stb 5 0 18))
  (emit (ppc-li 4 0))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 (logand addr #xFFFF)))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-lis 4 (logand (ash val -16) #xFFFF)))
  (emit (ppc-ori 4 4 (logand val #xFFFF)))
  (emit (ppc-stw 4 0 18)))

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

(defun emit-vtx-col-uv (x y z rgba u v)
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

(defun emit-quad-col-uv (x0 y0 x1 y1 z rgba u v)
  (emit (ppc-li 4 #x80))
  (emit (ppc-stb 4 0 18))
  (emit (ppc-li 4 4))
  (emit (ppc-sth 4 0 18))
  (emit-vtx-col-uv x0 y0 z rgba u v)
  (emit-vtx-col-uv x1 y0 z rgba u v)
  (emit-vtx-col-uv x1 y1 z rgba u v)
  (emit-vtx-col-uv x0 y1 z rgba u v))

(defun emit-vtx-skin (pmidx x y z rgba u v)
  (emit (ppc-li 4 pmidx))
  (emit (ppc-stb 4 0 18))
  (emit-vtx-col-uv x y z rgba u v))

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

;; POSMTX 0 (XF 0x0000..0x000B, pmi=0): identity
(dotimes (i 12) (xf-wgp1 i 0))
(xf-wgp1 0 #x3F800000)
(xf-wgp1 5 #x3F800000)
(xf-wgp1 10 #x3F800000)

;; POSMTX 1 (XF 0x000C..0x0017, pmi=3): translate x -> x + 6.0f
(dotimes (i 12) (xf-wgp1 (+ 12 i) 0))
(xf-wgp1 12 #x3F800000)
(xf-wgp1 15 #x40C00000) ; 6.0f
(xf-wgp1 17 #x3F800000)
(xf-wgp1 22 #x3F800000)

;; TEXMTX 6 (2x4 AB11) at XF 0x0018..0x001F (tmi[0]=6): (u, v) -> (u + 1.25, v)
(dotimes (i 8) (xf-wgp1 (+ #x0018 i) 0))
(xf-wgp1 #x0018 #x3F800000) ; 1.0f
(xf-wgp1 #x001A #x3FA00000) ; +1.25f (AB11 C=1.0 slot)
(xf-wgp1 #x001D #x3F800000) ; 1.0f
(xf-wgp1 #x001E #x00000000) ; 0.0f

;; DUALMTX 0 (XF 0x0500..0x050B): translate (s, t) -> (s + 0.5, t + 0.5), q -> q
(dotimes (i 12) (xf-wgp1 (+ #x500 i) 0))
(xf-wgp1 #x500 #x3F800000) ; 1.0f
(xf-wgp1 #x503 #x3F000000) ; +0.5f
(xf-wgp1 #x505 #x3F800000) ; 1.0f
(xf-wgp1 #x507 #x3F000000) ; +0.5f
(xf-wgp1 #x50A #x3F800000) ; 1.0f

;; Matrix index A: pmi=0, tmi[0]=6 (bits 6..11)
(xf-wgp1 #x1018 #x00000180)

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

;; Lighting config: NUMCHANS=1, unlit (Stage 1 & 2)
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

;; PE_CONTROL (RGB8_Z24), ZMODE (LEQUAL + Z write), CMODE0, CMODE1, alpha ALWAYS
(bp-wgp #x43 #x000000)
(bp-wgp #x40 #x000017)
(bp-wgp #x41 #x000018)
(bp-wgp #x42 #x000000)
(bp-wgp #xF3 #x3F0000)

;; Initial VAT 0: pos XYZ s16 sh 0, tex0 ST s16 sh 0
(cp-wgp #x50 #x00000200)
(cp-wgp #x60 #x00000001)
(cp-wgp #x70 #x00E00007)
(cp-wgp #x80 #x00000000)
(cp-wgp #x90 #x00000000)

;; Clear EFB depth [0..15] x [0..15] to far plane #x00FFFFFF
(dotimes (y 16)
  (dotimes (x 16)
    (gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; Seed Stage 1 4x4 RGBA8 tex0 at MEM1 0x00140000 (red, green, blue, yellow)
(dotimes (idx 16)
  (let ((x (logand idx 3))
        (ar #xFFFF)
        (gb #x0000))
    (cond ((= x 0) (setq ar #xFFFF gb #x0000))
          ((= x 1) (setq ar #xFF00 gb #xFF00))
          ((= x 2) (setq ar #xFF00 gb #x00FF))
          (t       (setq ar #xFFFF gb #xFF00)))
    (gc-write16 (+ #x00140000 (* 2 idx)) ar)
    (gc-write16 (+ #x00140020 (* 2 idx)) gb)))

;; Seed Stage 1 4x4 RGBA8 indirect bump tex1 at MEM1 0x00150000 (A=2)
(dotimes (idx 16)
  (gc-write16 (+ #x00150000 (* 2 idx)) #x0200)
  (gc-write16 (+ #x00150020 (* 2 idx)) #x0000))

;; Seed Stage 2 8x8 CMPR (DXT1) block 0 at MEM1 0x00140800
(gc-write16 #x00140800 #xF800)
(gc-write16 #x00140802 #x001F)
(gc-write8  #x00140804 #x1B)
(gc-write8  #x00140805 #x00)
(gc-write8  #x00140806 #x00)
(gc-write8  #x00140807 #x00)

;; Seed Stage 2 4x4 RGB5A3 texture at MEM1 0x00141000
(gc-write16 #x00141000 #xC21F)
(gc-write16 #x00141002 #x4F84)

;; Seed Stage 3 4x4 I8 texture at MEM1 0x00142000: texel (0,0) = 0x20
(gc-write8 #x00142000 #x20)

;; Seed Stage 4 Part 1 4x4 RGBA8 texture at MEM1 0x00142100: (0,0)=red, (2,2)=cyan
(dotimes (i 64) (gc-write8 (+ #x00142100 i) 0))
(write-rgba8-texel #x00142100 0 0 #xFF0000FF)
(write-rgba8-texel #x00142100 2 2 #x00FFFFFF)

;; Seed Stage 4 Part 2 4x4 RGBA8 texture at MEM1 0x00142200: (0,0)=102030FFh
(dotimes (i 64) (gc-write8 (+ #x00142200 i) 0))
(write-rgba8-texel #x00142200 0 0 #x102030FF)

;; Assemble live Broadway PPC32 guest at VA 0x80010000 (PA 0x00010000)
(setq *asm-pc* #x00010000)
(emit (ppc-lis 14 #x8000))
(emit (ppc-ori 14 14 #x5000))     ; r14 = result buffer VA 0x80005000
(emit (ppc-lis 18 #xCC00))
(emit (ppc-ori 18 18 #x8000))     ; r18 = GX WGP VA 0xCC008000
(emit (ppc-lis 22 #xC800))        ; r22 = EFB color base VA 0xC8000000
(emit (ppc-lis 23 #xC840))        ; r23 = EFB depth base VA 0xC8400000

;; ====================================================================
;; STAGE 1: Wrap Modes (CLAMP/REPEAT/MIRROR) + BP Indirect Texturing
;; ====================================================================
(emit-bp #x84 #x000000)
(emit-bp #x88 #x600C03)
(emit-bp #x94 #x00A000)           ; MEM1 0x00140000
(emit-bp #x30 #x000003)
(emit-bp #x31 #x000003)
(emit-bp #x00 #x000000)
(emit-bp #x28 #x000040)
(emit-bp #xC0 #x08FFF8)
(emit-bp #xC1 #x08FFC0)
(emit-bp #x10 #x000000)

;; CLAMP (wrap_s=0) -> (3,0) yellow -> FFFFFF00
(emit-bp #x80 #x000000)
(emit-quad-pos-uv 0 0 4 4 0 0 0)
(emit-peek-base-store 22 #x2008 0)

;; REPEAT (wrap_s=1) -> (1,0) green -> FF00FF00
(emit-bp #x80 #x000001)
(emit-quad-pos-uv 4 0 8 4 0 0 0)
(emit-peek-base-store 22 #x2018 1)

;; MIRROR (wrap_s=2) -> (2,0) blue -> FF0000FF
(emit-bp #x80 #x000002)
(emit-quad-pos-uv 8 0 12 4 0 0 0)
(emit-peek-base-store 22 #x2028 2)

;; Indirect Texturing (TEV_IND0 + IND_MTX0 + RAS1_IREF)
(emit-xf1 #x001A #x00000000)      ; reset TEXMTX6 u translation to 0.0f
(emit-bp #x80 #x000000)
(emit-bp #x81 #x000000)
(emit-bp #x85 #x000000)
(emit-bp #x89 #x600C03)
(emit-bp #x95 #x00A800)           ; MEM1 0x00150000
(emit-bp #x27 #x000001)           ; RAS1_IREF: map=1 (TX1), coord=0 (TEX0)
(emit-bp #x06 #x800200)           ; IND_MTX0: m00=512, sexp=18
(emit-bp #x07 #x000000)
(emit-bp #x08 #x400000)

;; TEV_IND0=0 (off): (0,0) red -> FFFF0000
(emit-bp #x10 #x000000)
(emit-quad-pos-uv 0 6 4 10 0 0 0)
(emit-peek-base-store 22 #x8008 3)

;; TEV_IND0=#x000200 (on): (2,0) blue -> FF0000FF
(emit-bp #x10 #x000200)
(emit-quad-pos-uv 4 6 8 10 0 0 0)
(emit-peek-base-store 22 #x8018 4)

;; ====================================================================
;; STAGE 2: CMPR (DXT1) + RGB5A3 + TEV Bias/Scale + CMODE0 Logic Ops
;; ====================================================================
(emit-xf1 #x1018 #x00000000)      ; identity TEXMTX0 / pmi=0
(emit-bp #x30 #x000000)
(emit-bp #x31 #x000000)
(emit-bp #x10 #x000000)           ; disable indirect texturing
(emit-bp #xC0 #x08FFF8)
(emit-bp #xC1 #x08FFC0)

;; CMPR (fmt #xE, 8x8, MEM1 0x00140800 -> #x00A040)
(emit-bp #x80 #x000000)
(emit-bp #x84 #x000000)
(emit-bp #x88 #xE01C07)
(emit-bp #x94 #x00A040)
(emit-quad-pos-uv 0  0 4  4 0 0 0)
(emit-peek-base-store 22 #x2008 5) ; FFFF0000
(emit-quad-pos-uv 4  0 8  4 0 1 0)
(emit-peek-base-store 22 #x2018 6) ; FF0000FF
(emit-quad-pos-uv 8  0 12 4 0 2 0)
(emit-peek-base-store 22 #x2028 7) ; FF9F005F
(emit-quad-pos-uv 12 0 16 4 0 3 0)
(emit-peek-base-store 22 #x2038 8) ; FF5F009F

;; RGB5A3 (fmt 5, 4x4, MEM1 0x00141000 -> #x00A080)
(emit-bp #x88 #x500C03)
(emit-bp #x94 #x00A080)
(emit-quad-pos-uv 0 4 4 8 0 0 0)
(emit-peek-base-store 22 #x6008 9)  ; FF8484FF
(emit-quad-pos-uv 4 4 8 8 0 1 0)
(emit-peek-base-store 22 #x6018 10) ; FFFF8844
(emit-bp #xC0 #x08FFF9)             ; route TEXA into RGB
(emit-quad-pos-uv 8 4 12 8 0 1 0)
(emit-peek-base-store 22 #x6028 11) ; FF929292

;; TEV Bias & Scale
(emit-bp #xE2 #x0FF010)
(emit-bp #xE3 #x0400C8)
(emit-bp #xE4 #x0FF7A0)
(emit-bp #xE5 #x7E0020)
(emit-bp #xC0 #x19FFF4)             ; ADD +0.5 x2 clamp
(emit-quad-pos-uv 0 8 4 10 0 0 0)
(emit-peek-base-store 22 #x9008 12) ; FF40C0FF
(emit-bp #xC0 #x3EFFF2)             ; SUB -0.5 /2 clamp
(emit-quad-pos-uv 4 8 8 10 0 0 0)
(emit-peek-base-store 22 #x9018 13) ; FF000024
(emit-bp #xC0 #x28FFF4)             ; ADD 0 x4 clamp
(emit-quad-pos-uv 8 8 12 10 0 0 0)
(emit-peek-base-store 22 #x9028 14) ; FF000080

;; CMODE0 Logic Ops (XOR, INVERT, AND)
(emit-bp #xC0 #x08FFF6)
(emit-bp #x41 #x000018)
(emit-bp #xE6 #x0FF0AA)
(emit-bp #xE7 #x055000)
(emit-quad-pos-uv 0 10 4 14 0 0 0)
(emit-peek-base-store 22 #xC008 15) ; FFAA5500
(emit-bp #x41 #x00601A)             ; XOR
(emit-bp #xE6 #x0FF00F)
(emit-bp #xE7 #x00F0F0)
(emit-quad-pos-uv 0 10 4 14 0 0 0)
(emit-peek-base-store 22 #xC008 16) ; FFA55AF0
(emit-bp #x41 #x00A01A)             ; INVERT
(emit-quad-pos-uv 0 10 4 14 0 0 0)
(emit-peek-base-store 22 #xC008 17) ; FF5AA50F
(emit-bp #x41 #x00101A)             ; AND
(emit-bp #xE6 #x0FF00F)
(emit-bp #xE7 #x0F00FF)
(emit-quad-pos-uv 0 10 4 14 0 0 0)
(emit-peek-base-store 22 #xC008 18) ; FF0AA00F

;; ====================================================================
;; STAGE 3: POSMTXIDX Skinning + CMODE1 Dst-Alpha + TEV_Z_ENV Z-Texture
;; ====================================================================
(emit-bp #x41 #x000018)             ; disable logic ops
(emit-xf1 #x100E 1)                ; vertex color
(emit-xf1 #x1010 1)                ; vertex alpha
(emit-cp #x50 #x00002201)           ; VCD: POSMTXIDX + POS + COL0
(emit-cp #x60 #x00000001)           ; VCD: TEX0
(emit-cp #x70 #x00E16007)           ; VAT0: pos s16, col0 RGBA8, tex0 s16
(emit-bp #x28 #x000000)
(emit-bp #xC0 #x08FFFA)             ; pass RASC
(emit-bp #xC1 #x08FFD0)             ; pass RASA

;; POSMTXIDX skinning: pmi=0 (identity) vs pmi=3 (x+6)
(emit-quad-skin 0 0 0 4 4 0 #xFF0000FF 0 0)
(emit-peek-base-store 22 #x2008 19) ; FFFF0000
(emit-quad-skin 3 0 0 4 4 0 #x00FF00FF 0 0)
(emit-peek-base-store 22 #x2020 20) ; FF00FF00

;; CMODE1 constant destination alpha (RGBA6_Z24)
(emit-bp #x43 #x000001)             ; PE_CONTROL = RGBA6_Z24
(emit-bp #x42 #x0001A4)             ; enable bit 8 + const alpha #xA4
(emit-quad-skin 0 0 4 4 8 0 #x20408020 0 0)
(emit-peek-base-store 22 #x6008 21) ; A6204182

;; TEV_Z_ENV Z-texture depth offset
(emit-bp #x40 #x00001F)             ; ZMODE: ALWAYS + z-update=1 for Z-texture write
(emit-bp #x43 #x000000)             ; back to RGB8_Z24
(emit-bp #x42 #x000000)             ; disable constant alpha
(emit-bp #x80 #x000000)
(emit-bp #x84 #x000000)
(emit-bp #x88 #x100C03)             ; I8 4x4
(emit-bp #x94 #x00A100)             ; MEM1 0x00142000
(emit-bp #x28 #x000040)
(emit-bp #xF4 #x001000)
(emit-bp #xF5 #x000004)             ; Z_OP_ADD (U8)
(emit-quad-skin 0 0 8 4 12 0 #xFFFFFFFF 0 0)
(emit-peek-base-store 23 #xA008 22) ; 00801020
(emit-bp #xF4 #x002340)
(emit-bp #xF5 #x000008)             ; Z_OP_REPLACE (U8)
(emit-quad-skin 0 4 8 8 12 0 #xFFFFFFFF 0 0)
(emit-peek-base-store 23 #xA018 23) ; 00002360

;; ====================================================================
;; STAGE 4: DUALTEX Post-Transform + Swap Table 1 + EFB Write Masks
;; ====================================================================
(emit-bp #xF4 #x000000)             ; disable Z-texture
(emit-bp #xF5 #x000000)
(emit-cp #x50 #x00002200)           ; VCD: POS + COL0 (no POSMTXIDX)
(emit-xf1 #x1012 1)                ; enable DUALTEX
(emit-xf1 #x1050 0)                ; dual matrix 0
(emit-bp #x30 #x000003)
(emit-bp #x31 #x000003)
(emit-bp #x80 #x000000)
(emit-bp #x84 #x000000)
(emit-bp #x88 #x600C03)             ; RGBA8 4x4
(emit-bp #x94 #x00A108)             ; MEM1 0x00142100
(emit-bp #x00 #x000000)
(emit-bp #x28 #x000040)
(emit-bp #xC0 #x08FFF8)             ; pass TEXC
(emit-bp #xC1 #x08FFC0)             ; pass TEXA, tswap=0
(emit-bp #x10 #x000000)
(emit-quad-col-uv 0 0 4 4 0 #xFFFFFFFF 0 0)
(emit-peek-base-store 22 #x2008 24) ; FF00FFFF

;; Swap table 1: (R,G,B,A) -> (B,R,G,A)
(emit-xf1 #x1012 0)                ; disable DUALTEX
(emit-bp #x30 #x000000)
(emit-bp #x31 #x000000)
(emit-bp #x94 #x00A110)             ; MEM1 0x00142200
(emit-bp #xF8 #x000002)
(emit-bp #xF9 #x00000D)
(emit-bp #xC1 #x08FFC4)             ; tswap=1
(emit-quad-col-uv 0 4 4 8 0 #xFFFFFFFF 0 0)
(emit-peek-base-store 22 #x6008 25) ; FF301020

;; EFB color-only / alpha-only / depth-read-only masks
(emit-xf1 #x101F 0)                ; viewport z bias = 0.0f
(emit-bp #x43 #x000001)             ; PE_CONTROL = RGBA6_Z24
(emit-bp #x28 #x000000)             ; disable texture
(emit-bp #xC0 #x08FFFA)             ; pass RASC
(emit-bp #xC1 #x08FFD0)             ; pass RASA, tswap=0
(emit-bp #x41 #x000018)             ; CMODE0: color=1, alpha=1
(emit-bp #x40 #x000017)             ; ZMODE: LEQUAL, z-update=1
(emit-quad-col-uv 0 8 4 12 100 #x11223344 0 0)
(emit-peek-base-store 22 #xA008 26) ; 45102030
(emit-bp #x41 #x000010)             ; CMODE0: color=0, alpha=1
(emit-bp #x40 #x000007)             ; ZMODE: LEQUAL, z-update=0
(emit-quad-col-uv 0 8 4 12 50 #xAABBCCDD 0 0)
(emit-peek-base-store 22 #xA008 27) ; DF102030
(emit-peek-base-store 23 #xA008 28) ; 00000064

;; Completion marker + spin
(emit (ppc-lis 4 #xB205))
(emit (ppc-ori 4 4 #xD00E))
(emit (ppc-stw 4 (* 4 29) 14))
(emit #x48000000)                  ; b 0

;; Step live Broadway PPC32 until done marker is written
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 60000)
                   (/= (gc-read32 (+ #x00005000 (* 4 29))) #xB205D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (format t "stage1: clamp=~A repeat=~A mirror=~A ind_off=~A ind_on=~A~%"
          (hex (gc-read32 #x00005000) 8)
          (hex (gc-read32 #x00005004) 8)
          (hex (gc-read32 #x00005008) 8)
          (hex (gc-read32 #x0000500C) 8)
          (hex (gc-read32 #x00005010) 8))
  (format t "stage2: cmpr=~A,~A,~A,~A rgb5a3=~A,~A,~A tev=~A,~A,~A lop=~A,~A,~A,~A~%"
          (hex (gc-read32 #x00005014) 8)
          (hex (gc-read32 #x00005018) 8)
          (hex (gc-read32 #x0000501C) 8)
          (hex (gc-read32 #x00005020) 8)
          (hex (gc-read32 #x00005024) 8)
          (hex (gc-read32 #x00005028) 8)
          (hex (gc-read32 #x0000502C) 8)
          (hex (gc-read32 #x00005030) 8)
          (hex (gc-read32 #x00005034) 8)
          (hex (gc-read32 #x00005038) 8)
          (hex (gc-read32 #x0000503C) 8)
          (hex (gc-read32 #x00005040) 8)
          (hex (gc-read32 #x00005044) 8)
          (hex (gc-read32 #x00005048) 8))
  (format t "stage3: pmi0=~A pmi3=~A rgba6=~A zadd=~A zrep=~A~%"
          (hex (gc-read32 #x0000504C) 8)
          (hex (gc-read32 #x00005050) 8)
          (hex (gc-read32 #x00005054) 8)
          (hex (gc-read32 #x00005058) 8)
          (hex (gc-read32 #x0000505C) 8))
  (format t "stage4: p22=~A t1=~A base=~A color=~A depth=~A~%"
          (hex (gc-read32 #x00005060) 8)
          (hex (gc-read32 #x00005064) 8)
          (hex (gc-read32 #x00005068) 8)
          (hex (gc-read32 #x0000506C) 8)
          (hex (gc-read32 #x00005070) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x00005074) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch205: done~%"))
