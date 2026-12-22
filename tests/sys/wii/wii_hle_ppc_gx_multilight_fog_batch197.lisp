;;;; wii_hle_ppc_gx_multilight_fog_batch197.lisp - Wii/GC HLE/MLE Batch 197:
;;;;   Live Broadway PPC32 guest execution at VA 0x80010000 driving WGP 0xCC008000:
;;;;     1) 2-light additive diffuse + independent ALPHA0CNTRL (XF 0x1010)
;;;;        verified in RGBA6_Z24 EFB via lwz, plus diff=signed vs diff=clamped.
;;;;     2) 3x3 normal matrix rotation (XF 0x400..0x408) mapping (1,0,0) -> (0,0,1)
;;;;        so directional Light 0 illuminates the rotated normal.
;;;;     3) GX BP linear fog (BP 0xEE..0xF2, type=2 orthographic) blending a
;;;;        mid-depth quad toward fog color 0x80C0E0, then disabling fog (BP 0xF1=0)
;;;;        and verifying the un-fogged pixel.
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

;; Lighting config: NUMCHANS=1, Light 0 (red-tinted +Z), Light 1 (blue-tinted +Z)
(xf-wgp1 #x1009 1)
(xf-wgp1 #x0603 #xC0200040) ; light0 color: (192, 32, 0, 64)
(xf-wgp1 #x060D #x00000000) ; light0 dir = (0, 0, 1)
(xf-wgp1 #x060E #x00000000)
(xf-wgp1 #x060F #x3F800000)
(xf-wgp1 #x0613 #x00208060) ; light1 color: (0, 32, 128, 96)
(xf-wgp1 #x061D #x00000000) ; light1 dir = (0, 0, 1)
(xf-wgp1 #x061E #x00000000)
(xf-wgp1 #x061F #x3F800000)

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

;; PE_CONTROL (RGBA6_Z24 initially so ALPHA0CNTRL is visible in EFB), ZMODE (LEQUAL + Z write), CMODE0, alpha ALWAYS
(bp-wgp #x43 #x000001)
(bp-wgp #x40 #x000017)
(bp-wgp #x41 #x000018)
(bp-wgp #x42 #x000000)
(bp-wgp #xF3 #x3F0000)

;; VAT 0: pos XYZ s16 shift 0, nrm XYZ s16 (shift 14)
(cp-wgp #x50 #x00000A00)
(cp-wgp #x60 #x00000000)
(cp-wgp #x70 #x00000C07)
(cp-wgp #x80 #x00000000)
(cp-wgp #x90 #x00000000)

;; Clear EFB depth [0..15] x [0..15] to far plane #x00FFFFFF
(dotimes (y 16)
  (dotimes (x 16)
    (gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; Assemble live Broadway PPC32 guest at VA 0x80010000 (PA 0x00010000)
(setq *asm-pc* #x00010000)
(emit (ppc-lis 14 #x8000))
(emit (ppc-ori 14 14 #x5000))     ; r14 = result buffer VA 0x80005000
(emit (ppc-lis 18 #xCC00))
(emit (ppc-ori 18 18 #x8000))     ; r18 = GX WGP VA 0xCC008000
(emit (ppc-lis 22 #xC800))        ; r22 = EFB uncached base VA 0xC8000000

;; Part 1a: 2-light additive diffuse + independent ALPHA0CNTRL (RGBA6_Z24)
;; amb=(16,16,16,32), mat=(255,255,255,255)
;; COLOR0CNTRL: lit=1, L0+L1, diff=clamped -> (208, 80, 144) -> RGBA6 (211, 81, 146)
;; ALPHA0CNTRL: lit=1, L0 only, diff=clamped -> A=96 -> RGBA6 (97)
(emit-xf1 #x100A #x10101020)
(emit-xf1 #x100C #xFFFFFFFF)
(emit-xf1 #x100E #x0000010E)
(emit-xf1 #x1010 #x00000106)
(emit-quad-pos-nrm 0 0 4 4 10 0 0 16384)
(emit (ppc-lwz 4 #x2008 22))       ; peek EFB (2, 2) -> 61D35192
(emit (ppc-stw 4 #x00 14))

;; Part 1b: diff=signed (0x86) vs diff=clamped (0x106) with back-facing normal (0, 0, -1)
;; Switch to RGB8_Z24 (BP 0x43 = 0), amb=(128,128,128,255), L0=(192,32,0,64)
;; diff=signed: R = 128 - 192 = -64 -> 0, G = 128 - 32 = 96, B = 128 -> FF006080
(emit-bp #x43 #x000000)
(emit-xf1 #x100A #x808080FF)
(emit-xf1 #x100E #x00000086)       ; lit=1, L0, diff=signed (1 << 7 = 0x80)
(emit-xf1 #x1010 #x00000000)
(emit-quad-pos-nrm 11 0 15 4 10 0 0 -16384)
(emit (ppc-lwz 4 #x2030 22))       ; peek EFB (12, 2) -> FF006080
(emit (ppc-stw 4 #x04 14))

;; Part 2: 3x3 Normal Matrix rotation (XF 0x400..0x408): (1, 0, 0) -> (0, 0, 1)
;; Row 0 = (0, 0, -1), Row 1 = (0, 1, 0), Row 2 = (1, 0, 0)
(emit-xf1 #x0400 #x00000000)
(emit-xf1 #x0401 #x00000000)
(emit-xf1 #x0402 #xBF800000)
(emit-xf1 #x0403 #x00000000)
(emit-xf1 #x0404 #x3F800000)
(emit-xf1 #x0405 #x00000000)
(emit-xf1 #x0406 #x3F800000)
(emit-xf1 #x0407 #x00000000)
(emit-xf1 #x0408 #x00000000)
;; amb=(32,32,32,255), L0=(192,32,0,64), diff=clamped -> (224, 64, 32) -> FFE04020
(emit-xf1 #x100A #x202020FF)
(emit-xf1 #x100E #x00000106)
(emit-quad-pos-nrm 5 0 9 4 10 16384 0 0)
(emit (ppc-lwz 4 #x201C 22))       ; peek EFB (7, 2) -> FFE04020
(emit (ppc-stw 4 #x08 14))

;; Part 3: GX BP Linear Fog (BP 0xEE..0xF2, type=2 orthographic)
;; Viewport Z offset = 8388608.0f (0x4B000000) -> vertex z=0 lands at exact mid-depth 0x800000
;; A = 2.0 (0x040000), C = 0.5 (0x03F000), proj=1, fsel=2 -> BP 0xF1 = 0x53F000
;; f = clamp(2.0 * 0.5 - 0.5, 0, 1) = 0.5
;; Material = (200, 100, 50), Fog color = (128, 192, 224) (0x80C0E0)
;; Fogged pixel = (164, 146, 137) -> FFA49289
(emit-xf1 #x101F #x4B000000)
(emit-xf1 #x100C #xC86432FF)
(emit-xf1 #x100E #x00000000)
(emit-xf1 #x1010 #x00000000)
(emit-bp #xEE #x040000)
(emit-bp #xEF #x000000)
(emit-bp #xF0 #x000000)
(emit-bp #xF1 #x53F000)
(emit-bp #xF2 #x80C0E0)
(emit-quad-pos-nrm 0 6 4 10 0 0 0 16384)
(emit (ppc-ori 23 22 #x8008))       ; r23 = EFB (2, 8)
(emit (ppc-lwz 4 0 23))            ; peek EFB (2, 8) -> FFA49289
(emit (ppc-stw 4 #x0C 14))

;; Disable fog (BP 0xF1 = 0) and draw again -> un-fogged FFC86432
(emit-bp #xF1 #x000000)
(emit-quad-pos-nrm 6 6 10 10 0 0 0 16384)
(emit (ppc-ori 23 22 #x8020))       ; r23 = EFB (8, 8)
(emit (ppc-lwz 4 0 23))            ; peek EFB (8, 8) -> FFC86432
(emit (ppc-stw 4 #x10 14))

;; Completion marker + spin
(emit (ppc-lis 4 #xB197))
(emit (ppc-ori 4 4 #xD00E))
(emit (ppc-stw 4 #x14 14))
(emit #x48000000)                  ; b 0

;; Step live Broadway PPC32 until done marker is written
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 4000)
                   (/= (gc-read32 #x00005014) #xB197D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (format t "gx-ml: p22=~A signed=~A~%"
          (hex (gc-read32 #x00005000) 8)
          (hex (gc-read32 #x00005004) 8))
  (format t "gx-nm: rot=~A~%" (hex (gc-read32 #x00005008) 8))
  (format t "gx-fog: on=~A off=~A~%"
          (hex (gc-read32 #x0000500C) 8)
          (hex (gc-read32 #x00005010) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x00005014) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch197: done~%"))
