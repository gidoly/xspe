;;;; wii_hle_ppc_gx_bicentennial_milestone_batch200.lisp - Wii/GC HLE/MLE Bicentennial Grand Milestone Batch 200:
;;;;   Unified live Broadway PPC32 guest execution at VA 0x80010000 exercising:
;;;;     Stage 1: Custom DBAT2 MMU alias (VA 0x90000000 -> PA 0x00120000, #xB200BA70)
;;;;              + GX INDEX8 / INDEX16 vertex array draws (CP 0xA0/0xB0, 0xA2/0xB2).
;;;;     Stage 2: XF 2-light additive diffuse + independent ALPHA0CNTRL (RGBA6_Z24),
;;;;              diff=signed back-facing normal, and 3x3 normal matrix (1,0,0)->(0,0,1).
;;;;     Stage 3: BP linear fog (fsel=2) + exponential fog (fsel=4, 5), EFB->Tex RGBA8
;;;;              RTT copy + re-sample in a second draw, and RGB565 EFB->Tex copy.
;;;;     Stage 4: XF TEXMTX 2x4 UV transform, TEV KONST/KSEL multiply (TEXC * K0),
;;;;              and Z24 EFB depth-to-texture shadow map copy (AR/GB Z24X8 words).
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
(defun ppc-mtspr (spr rs)
  (let ((lo (logand spr #x1F))
        (hi (logand (ash spr -5) #x1F)))
    (logior (ash 31 26) (ash (logand rs 31) 21) (ash lo 16) (ash hi 11) (ash 467 1))))

(defparameter *asm-pc* 0)
(defun emit (word)
  (gc-write32 *asm-pc* (logand word #xFFFFFFFF))
  (setq *asm-pc* (+ *asm-pc* 4))
  nil)

(defun emit-cp (reg val)
  (emit (ppc-li 5 #x08))
  (emit (ppc-stb 5 0 18))
  (emit (ppc-li 5 (logand reg #xFF)))
  (emit (ppc-stb 5 0 18))
  (emit (ppc-lis 4 (logand (ash val -16) #xFFFF)))
  (emit (ppc-ori 4 4 (logand val #xFFFF)))
  (emit (ppc-stw 4 0 18)))

(defun emit-xf1 (addr val)
  (emit (ppc-li 5 #x10))
  (emit (ppc-stb 5 0 18))
  (emit (ppc-li 5 0))
  (emit (ppc-sth 5 0 18))
  (emit (ppc-li 5 (logand addr #xFFFF)))
  (emit (ppc-sth 5 0 18))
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

(defun emit-vtx-idx8 (pidx ci)
  (emit (ppc-li 4 pidx))
  (emit (ppc-stb 4 0 18))
  (emit (ppc-li 4 ci))
  (emit (ppc-stb 4 0 18)))

(defun emit-vtx-idx16 (pidx ci)
  (emit (ppc-li 4 pidx))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 ci))
  (emit (ppc-sth 4 0 18)))

(defun emit-vtx-pos-nrm (x y z nx ny nz)
  (emit (ppc-li 4 x))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 y))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 z))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 nx))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 ny))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 nz))
  (emit (ppc-sth 4 0 18)))

(defun emit-quad-pos-nrm (x0 y0 x1 y1 z nx ny nz)
  (emit (ppc-li 4 #x80))
  (emit (ppc-stb 4 0 18))
  (emit (ppc-li 4 4))
  (emit (ppc-sth 4 0 18))
  (emit-vtx-pos-nrm x0 y0 z nx ny nz)
  (emit-vtx-pos-nrm x1 y0 z nx ny nz)
  (emit-vtx-pos-nrm x1 y1 z nx ny nz)
  (emit-vtx-pos-nrm x0 y1 z nx ny nz))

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

;; Zero result buffer (0x5000..0x50FF) and DBAT2 target word (0x00120000)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))
(gc-write32 #x00120000 0)

;; Pre-setup GX pipeline state
(gc-write32 #x0C003000 #xFFFFFFFF)
(gc-write16 #x0C000002 #x0011) ; GPLinkEnable | GPReadEnable
(gc-write16 #x0C001008 #x0002) ; PE alpha read mode 2

;; Identity position matrix 0 (XF 0x0000..0x000B)
(dotimes (i 12) (xf-wgp1 i 0))
(xf-wgp1 0 #x3F800000)
(xf-wgp1 5 #x3F800000)
(xf-wgp1 10 #x3F800000)
(xf-wgp1 #x1018 0)

;; TEXMTX 3 (2x4 AB11) at XF 0x000C..0x0013: (u, v) -> (u + 0.5, v + 0.5)
(dotimes (i 8) (xf-wgp1 (+ #x000C i) 0))
(xf-wgp1 #x000C #x3F800000) ; 1.0f
(xf-wgp1 #x000E #x3F000000) ; +0.5f (AB11 C=1.0 slot)
(xf-wgp1 #x0011 #x3F800000) ; 1.0f
(xf-wgp1 #x0012 #x3F000000) ; +0.5f (AB11 C=1.0 slot)

;; Identity normal matrix 0 (XF 0x0400..0x0408)
(dotimes (i 9) (xf-wgp1 (+ #x400 i) 0))
(xf-wgp1 #x400 #x3F800000)
(xf-wgp1 #x404 #x3F800000)
(xf-wgp1 #x408 #x3F800000)

;; Ortho projection: clip = eye, w = 1.0
(xf-wgp1 #x1020 #x3F800000)
(xf-wgp1 #x1021 0)
(xf-wgp1 #x1022 #x3F800000)
(xf-wgp1 #x1023 0)
(xf-wgp1 #x1024 #x3F800000)
(xf-wgp1 #x1025 0)
(xf-wgp1 #x1026 1)

;; Viewport: screen = (clip.x, clip.y, clip.z) initially
(xf-wgp1 #x101A #x3F800000)
(xf-wgp1 #x101B #x3F800000)
(xf-wgp1 #x101C #x3F800000)
(xf-wgp1 #x101D #x43AB0000) ; 342.0f
(xf-wgp1 #x101E #x43AB0000) ; 342.0f
(xf-wgp1 #x101F 0)

;; Lighting config: NUMCHANS=1, unlit vertex color initially, Light 0 & Light 1 (+Z)
(xf-wgp1 #x1009 1)
(xf-wgp1 #x100E #x00000001)
(xf-wgp1 #x1010 #x00000000)
(xf-wgp1 #x0603 #xC0200040) ; light0 color: (192, 32, 0, 64)
(xf-wgp1 #x060D #x00000000) ; light0 dir = (0, 0, 1)
(xf-wgp1 #x060E #x00000000)
(xf-wgp1 #x060F #x3F800000)
(xf-wgp1 #x0613 #x00208060) ; light1 color: (0, 32, 128, 96)
(xf-wgp1 #x061D #x00000000) ; light1 dir = (0, 0, 1)
(xf-wgp1 #x061E #x00000000)
(xf-wgp1 #x061F #x3F800000)

;; No texcoords initially
(xf-wgp1 #x1012 0)
(xf-wgp1 #x103F 0)

;; Scissor [0..15] x [0..15], offset (171, 171) -> (0, 0)
(bp-wgp #x59 #x02ACAB)
(bp-wgp #x20 #x156156)
(bp-wgp #x21 #x165165)

;; Identity swap table 0
(bp-wgp #xF6 #x000004)
(bp-wgp #xF7 #x00000E)

;; 1 TEV stage passing vertex color RASC/RASA directly
(bp-wgp #x00 #x000000)
(bp-wgp #x28 #x000000)
(bp-wgp #xC0 #x08FFFA)
(bp-wgp #xC1 #x08FFD0)

;; PE_CONTROL (RGB8_Z24), ZMODE (LEQUAL + Z write), CMODE0, alpha ALWAYS
(bp-wgp #x43 #x000000)
(bp-wgp #x40 #x000017)
(bp-wgp #x41 #x000018)
(bp-wgp #x42 #x000000)
(bp-wgp #xF3 #x3F0000)

;; Identity copy filter (BP 53h/54h = 0 -> w1 = 64)
(bp-wgp #x53 #x000000)
(bp-wgp #x54 #x000000)

;; VAT 0: pos XYZ s16 shift 0, nrm XYZ s16 (shift 14), col0 RGBA8
(cp-wgp #x60 #x00000000)
(cp-wgp #x70 #x00016C07)
(cp-wgp #x80 #x00000000)
(cp-wgp #x90 #x00000000)

;; CP vertex array bases/strides (pos: 0x00130000 stride 6; col0: 0x00130100 stride 4)
(cp-wgp #xA0 #x00130000)
(cp-wgp #xB0 6)
(cp-wgp #xA2 #x00130100)
(cp-wgp #xB2 4)

;; Clear EFB depth [0..15] x [0..15] to far plane #x00FFFFFF
(dotimes (y 16)
  (dotimes (x 16)
    (gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; Seed position table in MEM1 at 0x00130000 (stride 6: s16 x, y, z)
(let ((verts '((0 0 10) (4 0 10) (4 4 10) (0 4 10)
               (6 0 10) (10 0 10) (10 4 10) (6 4 10)))
      (addr #x00130000))
  (dolist (v verts)
    (gc-write16 addr (first v))
    (gc-write16 (+ addr 2) (second v))
    (gc-write16 (+ addr 4) (third v))
    (setq addr (+ addr 6))))

;; Seed color table in MEM1 at 0x00130100 (stride 4: RGBA8)
(gc-write32 #x00130100 #xFF0000FF) ; index 0: red
(gc-write32 #x00130104 #x00FF00FF) ; index 1: green

;; Seed 4x4 RGBA8 texture at MEM1 0x00170000 for Stage 4 TEXMTX + KONST:
;;   All texels red #xFF0000FF (AR=0xFFFF, GB=0x0000),
;;   except texel (2,2) cyan #x00FFFFFF (AR=0xFF00, GB=0xFFFF).
(dotimes (idx 16)
  (let ((ar #xFFFF) (gb #x0000))
    (when (= idx 10)
      (setq ar #xFF00 gb #xFFFF))
    (gc-write16 (+ #x00170000 (* 2 idx)) ar)
    (gc-write16 (+ #x00170020 (* 2 idx)) gb)))

;; Assemble live Broadway PPC32 guest at VA 0x80010000 (PA 0x00010000)
(setq *asm-pc* #x00010000)
(emit (ppc-lis 14 #x8000))
(emit (ppc-ori 14 14 #x5000))     ; r14 = result buffer VA 0x80005000
(emit (ppc-lis 18 #xCC00))
(emit (ppc-ori 18 18 #x8000))     ; r18 = GX WGP VA 0xCC008000
(emit (ppc-lis 22 #xC800))        ; r22 = EFB uncached base VA 0xC8000000

;; ============================================================================
;; Stage 1: DBAT2 Custom Alias + GX INDEX8/INDEX16 Arrays
;; ============================================================================
(emit (ppc-lis 4 #x9000))
(emit (ppc-ori 4 4 #x0002))       ; BEPI=0x9000, BL=0 (128 KiB), Vs=1, Vp=0
(emit (ppc-mtspr 540 4))           ; mtspr DBAT2U, r4
(emit (ppc-lis 4 #x0012))
(emit (ppc-ori 4 4 #x0002))       ; BRPN=0x0012, PP=2 (RW)
(emit (ppc-mtspr 541 4))           ; mtspr DBAT2L, r4
(emit #x4C00012C)                  ; isync
(emit (ppc-lis 15 #x9000))         ; r15 = custom VA 0x90000000
(emit (ppc-lis 4 #xB200))
(emit (ppc-ori 4 4 #xBA70))
(emit (ppc-stw 4 0 15))            ; store magic via DBAT2 alias
(emit (ppc-lis 16 #x8012))         ; r16 = standard DBAT0 VA 0x80120000
(emit (ppc-lwz 5 0 16))            ; read back via DBAT0
(emit (ppc-stw 5 #x00 14))         ; save BAT readback -> B200BA70

;; GX INDEX8 draw (pos=2, col0=2 -> CP 0x50 = 0x4400)
(emit-cp #x50 #x00004400)
(emit (ppc-li 4 #x80))
(emit (ppc-stb 4 0 18))
(emit (ppc-li 4 4))
(emit (ppc-sth 4 0 18))
(emit-vtx-idx8 0 0)
(emit-vtx-idx8 1 0)
(emit-vtx-idx8 2 0)
(emit-vtx-idx8 3 0)
(emit (ppc-lwz 4 #x2008 22))       ; peek EFB (2, 2) -> FFFF0000
(emit (ppc-stw 4 #x04 14))

;; GX INDEX16 draw (pos=3, col0=3 -> CP 0x50 = 0x6600)
(emit-cp #x50 #x00006600)
(emit (ppc-li 4 #x80))
(emit (ppc-stb 4 0 18))
(emit (ppc-li 4 4))
(emit (ppc-sth 4 0 18))
(emit-vtx-idx16 4 1)
(emit-vtx-idx16 5 1)
(emit-vtx-idx16 6 1)
(emit-vtx-idx16 7 1)
(emit (ppc-lwz 4 #x2020 22))       ; peek EFB (8, 2) -> FF00FF00
(emit (ppc-stw 4 #x08 14))

;; ============================================================================
;; Stage 2: XF Multi-Light + ALPHA0CNTRL + 3x3 Normal Matrix Rotation
;; ============================================================================
;; Switch VCD to direct pos (1) + direct normal (1), no col0 -> CP 0x50 = 0x0A00
(emit-cp #x50 #x00000A00)

;; 2-light additive diffuse + independent ALPHA0CNTRL (RGBA6_Z24)
(emit-bp #x43 #x000001)
(emit-xf1 #x100A #x10101020)
(emit-xf1 #x100C #xFFFFFFFF)
(emit-xf1 #x100E #x0000010E)
(emit-xf1 #x1010 #x00000106)
(emit-quad-pos-nrm 0 0 4 4 10 0 0 16384)
(emit (ppc-lwz 4 #x2008 22))       ; peek EFB (2, 2) -> 61D35192
(emit (ppc-stw 4 #x0C 14))

;; diff=signed with back-facing normal (0, 0, -1) in RGB8_Z24
(emit-bp #x43 #x000000)
(emit-xf1 #x100A #x808080FF)
(emit-xf1 #x100E #x00000086)       ; lit=1, L0, diff=signed
(emit-xf1 #x1010 #x00000000)
(emit-quad-pos-nrm 11 0 15 4 10 0 0 -16384)
(emit (ppc-lwz 4 #x2030 22))       ; peek EFB (12, 2) -> FF006080
(emit (ppc-stw 4 #x10 14))

;; 3x3 Normal Matrix rotation (XF 0x400..0x408): (1, 0, 0) -> (0, 0, 1)
(emit-xf1 #x0400 #x00000000)
(emit-xf1 #x0401 #x00000000)
(emit-xf1 #x0402 #xBF800000)
(emit-xf1 #x0403 #x00000000)
(emit-xf1 #x0404 #x3F800000)
(emit-xf1 #x0405 #x00000000)
(emit-xf1 #x0406 #x3F800000)
(emit-xf1 #x0407 #x00000000)
(emit-xf1 #x0408 #x00000000)
(emit-xf1 #x100A #x202020FF)
(emit-xf1 #x100E #x00000106)
(emit-quad-pos-nrm 5 0 9 4 10 16384 0 0)
(emit (ppc-lwz 4 #x201C 22))       ; peek EFB (7, 2) -> FFE04020
(emit (ppc-stw 4 #x14 14))

;; ============================================================================
;; Stage 3: BP Linear & Exp/Exp2 Fog + EFB->Tex RGBA8 RTT & RGB565 Copy
;; ============================================================================
;; Viewport Z offset = 8388608.0f (0x4B000000) -> z=0 lands at exact mid-depth 0x800000
(emit-xf1 #x101F #x4B000000)
(emit-xf1 #x100E #x00000000)
(emit-xf1 #x1010 #x00000000)
(emit-bp #xEE #x040000)
(emit-bp #xEF #x000000)
(emit-bp #xF0 #x000000)
(emit-bp #xF2 #x80C0E0)

;; Linear fog (fsel=2): material (200, 100, 50) -> FFA49289
(emit-xf1 #x100C #xC86432FF)
(emit-bp #xF1 #x53F000)
(emit-quad-pos-nrm 0 6 4 10 0 0 0 16384)
(emit (ppc-ori 23 22 #x8008))       ; EFB (2, 8) -> FFA49289
(emit (ppc-lwz 4 0 23))
(emit (ppc-stw 4 #x18 14))

;; Exponential fog (fsel=4, 5): material (208, 96, 48) -> FF85BAD5 / FF94A8B4
(emit-xf1 #x100C #xD06030FF)
(emit-bp #xF1 #x93F000)
(emit-quad-pos-nrm 6 6 10 10 0 0 0 16384)
(emit (ppc-ori 23 22 #x8020))       ; EFB (8, 8) -> FF85BAD5
(emit (ppc-lwz 4 0 23))
(emit (ppc-stw 4 #x1C 14))

(emit-bp #xF1 #xB3F000)
(emit-quad-pos-nrm 12 6 16 10 0 0 0 16384)
(emit (ppc-ori 23 22 #x8038))       ; EFB (14, 8) -> FF94A8B4
(emit (ppc-lwz 4 0 23))
(emit (ppc-stw 4 #x20 14))

;; Disable fog; set ZMODE ALWAYS + Z-write (0x1F) so RTT & Stage 4 draws overwrite cleanly
(emit-bp #xF1 #x000000)
(emit-bp #x40 #x00001F)

;; Draw colored quad #x204080FF at [0..4]x[0..4]
(emit-xf1 #x100C #x204080FF)
(emit-quad-pos-nrm 0 0 4 4 0 0 0 16384)

;; Copy source rect [0..4]x[0..4], clear color=0, clear Z=0xFFFFFF
(emit-bp #x49 #x000000)
(emit-bp #x4A #x000C03)
(emit-bp #x4F #x000000)
(emit-bp #x50 #x000000)
(emit-bp #x51 #xFFFFFF)

;; EFB-to-Texture Copy RGB565 (fmt=4, clear=0) -> MEM1 0x00150000
(emit-bp #x4B #x00A800)             ; 0x00150000 >> 5
(emit-bp #x4D #x000001)             ; stride = 1 x 32-byte unit
(emit-bp #x52 #x000043)             ; clamp=3, fmt=4 (RGB565), XFB=0, clear=0

;; EFB-to-Texture Copy RGBA8 (fmt=6, clear=1) -> MEM1 0x00140000
(emit-bp #x4B #x00A000)             ; 0x00140000 >> 5
(emit-bp #x4D #x000002)             ; stride = 2 x 32-byte units
(emit-bp #x52 #x000863)             ; clamp=3, fmt=6 (RGBA8), XFB=0, clear=1

;; Bind MEM1 0x00140000 as TX0 (RGBA8 4x4, nearest, clamp)
(emit-bp #x80 #x000000)
(emit-bp #x84 #x000000)
(emit-bp #x88 #x600C03)
(emit-bp #x94 #x00A000)
(emit-bp #x30 #x000003)
(emit-bp #x31 #x000003)

;; TEV stage 0: pass TEXC / TEXA directly
(emit-bp #x28 #x000040)
(emit-bp #xC0 #x08FFF8)
(emit-bp #xC1 #x08FFC0)

;; Re-sample RTT RGBA8 texture into [8..12]x[0..4]
(emit-quad-pos-nrm 8 0 12 4 0 0 0 16384)
(emit (ppc-lwz 4 #x2028 22))       ; peek EFB (10, 2) -> FF204080
(emit (ppc-stw 4 #x24 14))

;; Read RGB565 word from MEM1 0x00150000 (cached VA 0x80150000) -> 22102210
(emit (ppc-lis 24 #x8015))
(emit (ppc-lwz 4 0 24))
(emit (ppc-stw 4 #x28 14))

;; ============================================================================
;; Stage 4: XF TEXMTX UV Transform + TEV KONST/KSEL + Z24 Shadow Copy
;; ============================================================================
;; Switch VAT/VCD to pos XYZ s16 + tex0 ST s16; enable Texgen 0 with TEXMTX 3 (tmi[0]=3)
(emit-xf1 #x1018 #x000000C0)
(emit-xf1 #x1012 0)
(emit-xf1 #x103F 1)
(emit-xf1 #x1040 #x0280)
(emit-cp #x50 #x00000200)
(emit-cp #x60 #x00000001)
(emit-cp #x70 #x00E00007)

;; Bind seeded 4x4 RGBA8 texture at MEM1 0x00170000 as TX0
(emit-bp #x94 #x00B800)             ; 0x00170000 >> 5

;; Draw quad [0..4]x[0..4] with TEX0=(0,0) -> TEXMTX 3 shifts to (0.5,0.5) -> (2,2) cyan
(emit-quad-pos-uv 0 0 4 4 0 0 0)
(emit (ppc-lwz 4 #x2008 22))       ; peek EFB (2, 2) -> FF00FFFF
(emit (ppc-stw 4 #x2C 14))

;; Load K0 = #x306090FF via BP E0h/E1h (bit 23 = 1), KSEL0 = K0/K0A, stage 0 MUL (TEXC * K0)
(emit-bp #xE0 #x8FF030)
(emit-bp #xE1 #x860090)
(emit-bp #xF6 #x0018C4)
(emit-bp #xC0 #x08F8EF)
(emit-bp #xC1 #x08FFE0)
(emit-quad-pos-uv 6 0 10 4 0 0 0)
(emit (ppc-lwz 4 #x2020 22))       ; peek EFB (8, 2) -> FF006090
(emit (ppc-stw 4 #x30 14))

;; EFB Depth-to-Texture Shadow Copy (Z24): z=#x1234 -> EFB Z = 0x801234
(emit-quad-pos-uv 0 6 4 10 #x1234 0 0)
(emit-bp #x43 #x000003)             ; PE_CONTROL pixel format = Z24 (3)
(emit-bp #x49 #x001800)             ; source origin (x=0, y=6)
(emit-bp #x4A #x000C03)             ; source size (4x4)
(emit-bp #x4B #x00B000)             ; dest = MEM1 0x00160000 >> 5
(emit-bp #x4D #x000002)             ; stride = 2 x 32-byte units
(emit-bp #x52 #x000063)             ; clamp=3, fmt=6 (Z24X8), XFB=0, clear=0

;; Read tiled Z24X8 words from MEM1 0x00160000 (cached VA 0x80160000)
(emit (ppc-lis 24 #x8016))
(emit (ppc-lwz 4 #x0000 24))       ; AR pair (0,0),(1,0) -> FF80FF80
(emit (ppc-stw 4 #x34 14))
(emit (ppc-lwz 4 #x0020 24))       ; GB pair (0,0),(1,0) -> 12341234
(emit (ppc-stw 4 #x38 14))

;; Completion marker + spin
(emit (ppc-lis 4 #xB200))
(emit (ppc-ori 4 4 #xD00E))
(emit (ppc-stw 4 #x3C 14))
(emit #x48000000)                  ; b 0

;; Step live Broadway PPC32 until done marker is written
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 12000)
                   (/= (gc-read32 #x0000503C) #xB200D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (format t "stage1: bat2=~A idx8=~A idx16=~A~%"
          (hex (gc-read32 #x00005000) 8)
          (hex (gc-read32 #x00005004) 8)
          (hex (gc-read32 #x00005008) 8))
  (format t "stage2: ml=~A signed=~A rot=~A~%"
          (hex (gc-read32 #x0000500C) 8)
          (hex (gc-read32 #x00005010) 8)
          (hex (gc-read32 #x00005014) 8))
  (format t "stage3: lin=~A exp=~A exp2=~A rgba8=~A rgb565=~A~%"
          (hex (gc-read32 #x00005018) 8)
          (hex (gc-read32 #x0000501C) 8)
          (hex (gc-read32 #x00005020) 8)
          (hex (gc-read32 #x00005024) 8)
          (hex (gc-read32 #x00005028) 8))
  (format t "stage4: uv=~A konst=~A zar=~A zgb=~A~%"
          (hex (gc-read32 #x0000502C) 8)
          (hex (gc-read32 #x00005030) 8)
          (hex (gc-read32 #x00005034) 8)
          (hex (gc-read32 #x00005038) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x0000503C) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch200: done~%"))
