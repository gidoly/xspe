;;;; wii_hle_ppc_bat_mmu_gx_idx_lit_batch196.lisp - Wii/GC HLE/MLE Batch 196:
;;;;   Live Broadway PPC32 guest execution at VA 0x80010000 exercising:
;;;;     1) Custom DBAT2 mapping (mtspr 540/541): VA 0x90000000 -> PA 0x00120000
;;;;        (128 KiB RW, overriding DBAT4 MEM2) with alias readback via 0x80120000.
;;;;     2) GX indexed vertex arrays (CP 0xA0/0xB0, 0xA2/0xB2) with INDEX8 (2)
;;;;        and INDEX16 (3) QUAD draws submitted via live PPC32 WGP (0xCC008000).
;;;;     3) GX XF hardware lighting (NUMCHANS=1, COLOR0CNTRL lit=1, AMBIENT0,
;;;;        MATERIAL0, directional Light 0, vertex normal (0, 0, 1)) verified
;;;;        by lwz-peeking the lit EFB pixel.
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

;; Zero result buffer (0x5000..0x50FF) and BAT target word (0x00120000)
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

;; Viewport: screen = (clip.x, clip.y, clip.z)
(xf-wgp1 #x101A #x3F800000)
(xf-wgp1 #x101B #x3F800000)
(xf-wgp1 #x101C #x3F800000)
(xf-wgp1 #x101D #x43AB0000) ; 342.0f
(xf-wgp1 #x101E #x43AB0000) ; 342.0f
(xf-wgp1 #x101F 0)

;; Lighting config: NUMCHANS=1, AMBIENT0, MATERIAL0, directional Light 0
(xf-wgp1 #x1009 1)
(xf-wgp1 #x100A #x202020FF) ; ambient RGB = (32, 32, 32)
(xf-wgp1 #x100C #xFFFFFFFF) ; material RGB = (255, 255, 255)
(xf-wgp1 #x100E #x00000001) ; color0: unlit vertex color (for Part 2)
(xf-wgp1 #x1010 #x00000000) ; alpha0: unlit material reg (0xFF)
(xf-wgp1 #x0603 #x8040C0FF) ; light0 color: (128, 64, 192, 255)
(xf-wgp1 #x060D #x00000000) ; light0 dir x = 0.0
(xf-wgp1 #x060E #x00000000) ; light0 dir y = 0.0
(xf-wgp1 #x060F #x3F800000) ; light0 dir z = 1.0

;; No texcoords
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
;; Quad 0 (vertices 0..3): [0..4] x [0..4], z=10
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

;; Assemble live Broadway PPC32 guest at VA 0x80010000 (PA 0x00010000)
(setq *asm-pc* #x00010000)
(emit (ppc-lis 14 #x8000))
(emit (ppc-ori 14 14 #x5000))     ; r14 = result buffer VA 0x80005000
(emit (ppc-lis 18 #xCC00))
(emit (ppc-ori 18 18 #x8000))     ; r18 = GX WGP VA 0xCC008000
(emit (ppc-lis 22 #xC800))        ; r22 = EFB uncached base VA 0xC8000000

;; Part 1: Program DBAT2U/DBAT2L (SPR 540/541) -> VA 0x90000000 -> PA 0x00120000 (128 KiB RW)
(emit (ppc-lis 4 #x9000))
(emit (ppc-ori 4 4 #x0002))       ; BEPI=0x9000, BL=0 (128 KiB), Vs=1, Vp=0
(emit (ppc-mtspr 540 4))           ; mtspr DBAT2U, r4
(emit (ppc-lis 4 #x0012))
(emit (ppc-ori 4 4 #x0002))       ; BRPN=0x0012, PP=2 (RW)
(emit (ppc-mtspr 541 4))           ; mtspr DBAT2L, r4
(emit #x4C00012C)                  ; isync
(emit (ppc-lis 15 #x9000))         ; r15 = custom VA 0x90000000
(emit (ppc-lis 4 #xB196))
(emit (ppc-ori 4 4 #xBA70))
(emit (ppc-stw 4 0 15))            ; store magic via DBAT2 alias
(emit (ppc-lis 16 #x8012))         ; r16 = standard DBAT0 VA 0x80120000
(emit (ppc-lwz 5 0 16))            ; read back via DBAT0
(emit (ppc-stw 5 #x00 14))         ; save BAT readback

;; Part 2a: GX INDEX8 draw (pos=2, col0=2 -> CP 0x50 = 0x4400)
(emit-cp #x50 #x00004400)
(emit (ppc-li 4 #x80))
(emit (ppc-stb 4 0 18))
(emit (ppc-li 4 4))
(emit (ppc-sth 4 0 18))
(emit-vtx-idx8 0 0)
(emit-vtx-idx8 1 0)
(emit-vtx-idx8 2 0)
(emit-vtx-idx8 3 0)
(emit (ppc-lwz 4 #x2008 22))       ; peek EFB (2, 2) -> FFFF0000 (red)
(emit (ppc-stw 4 #x04 14))

;; Part 2b: GX INDEX16 draw (pos=3, col0=3 -> CP 0x50 = 0x6600)
(emit-cp #x50 #x00006600)
(emit (ppc-li 4 #x80))
(emit (ppc-stb 4 0 18))
(emit (ppc-li 4 4))
(emit (ppc-sth 4 0 18))
(emit-vtx-idx16 4 1)
(emit-vtx-idx16 5 1)
(emit-vtx-idx16 6 1)
(emit-vtx-idx16 7 1)
(emit (ppc-lwz 4 #x2020 22))       ; peek EFB (8, 2) -> FF00FF00 (green)
(emit (ppc-stw 4 #x08 14))

;; Part 3: GX XF Hardware Lighting (lit=1, mat=reg, amb=reg, light0=1, diff=clamped)
;; Enable lighting via LOAD_XF_REG (0x10) to 0x100E = 0x00000106
(emit (ppc-li 5 #x10))
(emit (ppc-stb 5 0 18))
(emit (ppc-li 5 0))
(emit (ppc-sth 5 0 18))
(emit (ppc-li 5 #x100E))
(emit (ppc-sth 5 0 18))
(emit (ppc-li 4 #x0106))
(emit (ppc-stw 4 0 18))
;; VCD: direct pos (1) + direct normal (1), no col0 -> CP 0x50 = 0x0A00
(emit-cp #x50 #x00000A00)
(emit (ppc-li 4 #x80))
(emit (ppc-stb 4 0 18))
(emit (ppc-li 4 4))
(emit (ppc-sth 4 0 18))
(emit-vtx-pos-nrm 0 6 10 0 0 16384)
(emit-vtx-pos-nrm 4 6 10 0 0 16384)
(emit-vtx-pos-nrm 4 10 10 0 0 16384)
(emit-vtx-pos-nrm 0 10 10 0 0 16384)
(emit (ppc-ori 23 22 #x8008))       ; r23 = EFB (2, 8) VA 0xC8008008
(emit (ppc-lwz 4 0 23))            ; peek EFB (2, 8) -> FFA060E0
(emit (ppc-stw 4 #x10 14))

;; Completion marker + spin
(emit (ppc-lis 4 #xB196))
(emit (ppc-ori 4 4 #xD00E))
(emit (ppc-stw 4 #x0C 14))
(emit #x48000000)                  ; b 0

;; Step live Broadway PPC32 until done marker is written
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 2000)
                   (/= (gc-read32 #x0000500C) #xB196D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (format t "bat2: alias=~A~%" (hex (gc-read32 #x00005000) 8))
  (format t "gx-idx: idx8=~A idx16=~A~%"
          (hex (gc-read32 #x00005004) 8)
          (hex (gc-read32 #x00005008) 8))
  (format t "gx-lit: p28=~A~%" (hex (gc-read32 #x00005010) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x0000500C) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch196: done~%"))
