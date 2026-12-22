;;;; wii_hle_ppc_gx_texmtx_zcopy_konst_batch199.lisp - Wii/GC HLE/MLE Batch 199:
;;;;   Live Broadway PPC32 guest execution at VA 0x80010000 driving WGP 0xCC008000:
;;;;     1) GX XF TEXMTX 2x4 UV transform: seed 4x4 RGBA8 texture with (0,0) red
;;;;        #xFF0000FF and (2,2) cyan #x00FFFFFF; draw quad with TEX0 (0,0) and
;;;;        TEXMTX 3 translating (u,v) -> (u+0.5, v+0.5); verify EFB (2,2)=FF00FFFF.
;;;;     2) TEV KONST color & KSEL selection: load K0=#x306090FF via BP E0h/E1h
;;;;        (bit 23 = 1), configure KSEL0 (BP F6h) for K0/K0A, stage 0 MUL
;;;;        (TEXC * KONST); verify EFB (8,2)=FF006090.
;;;;     3) EFB Depth-to-Texture Copy (Z24): draw quad at z=#x1234 (EFB Z=#x801234),
;;;;        set PE_CONTROL (BP 43h) = 3 (Z24), copy [0..4]x[6..10] to MEM1
;;;;        0x00160000 (BP 52h fmt=6), verify tiled Z24X8 words FF80FF80/12341234.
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

;; TEXMTX 3 (2x4 AB11) at XF 0x000C..0x0013: (u, v) -> (u + 0.5, v + 0.5)
(dotimes (i 8) (xf-wgp1 (+ #x000C i) 0))
(xf-wgp1 #x000C #x3F800000) ; 1.0f
(xf-wgp1 #x000E #x3F000000) ; +0.5f (AB11 C=1.0 slot)
(xf-wgp1 #x0011 #x3F800000) ; 1.0f
(xf-wgp1 #x0012 #x3F000000) ; +0.5f (AB11 C=1.0 slot)

;; Matrix index A: pmi=0, tmi[0]=3 (bits 6..11)
(xf-wgp1 #x1018 #x000000C0)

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

;; Identity copy filter (BP 53h/54h = 0 -> w1 = 64)
(bp-wgp #x53 #x000000)
(bp-wgp #x54 #x000000)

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

;; Seed 4x4 RGBA8 texture at MEM1 0x00140000:
;;   All texels red #xFF0000FF (AR=0xFFFF, GB=0x0000),
;;   except texel (2,2) cyan #x00FFFFFF (AR=0xFF00, GB=0xFFFF).
(dotimes (idx 16)
  (let ((ar #xFFFF) (gb #x0000))
    (when (= idx 10)
      (setq ar #xFF00 gb #xFFFF))
    (gc-write16 (+ #x00140000 (* 2 idx)) ar)
    (gc-write16 (+ #x00140020 (* 2 idx)) gb)))

;; Assemble live Broadway PPC32 guest at VA 0x80010000 (PA 0x00010000)
(setq *asm-pc* #x00010000)
(emit (ppc-lis 14 #x8000))
(emit (ppc-ori 14 14 #x5000))     ; r14 = result buffer VA 0x80005000
(emit (ppc-lis 18 #xCC00))
(emit (ppc-ori 18 18 #x8000))     ; r18 = GX WGP VA 0xCC008000
(emit (ppc-lis 22 #xC800))        ; r22 = EFB uncached base VA 0xC8000000

;; Part 1: XF TEXMTX UV Transform
;; Bind MEM1 0x00140000 as TX0 (RGBA8 4x4, nearest, clamp)
(emit-bp #x80 #x000000)
(emit-bp #x84 #x000000)
(emit-bp #x88 #x600C03)
(emit-bp #x94 #x00A000)
(emit-bp #x30 #x000003)
(emit-bp #x31 #x000003)

;; TEV stage 0: pass TEXC / TEXA directly
(emit-bp #x00 #x000000)
(emit-bp #x28 #x000040)
(emit-bp #xC0 #x08FFF8)
(emit-bp #xC1 #x08FFC0)

;; Draw quad [0..4]x[0..4] with TEX0=(0,0) -> TEXMTX 3 shifts to (0.5,0.5) -> (2,2) cyan
(emit-quad-pos-uv 0 0 4 4 0 0 0)
(emit (ppc-lwz 4 #x2008 22))       ; peek EFB (2, 2) -> FF00FFFF
(emit (ppc-stw 4 #x00 14))

;; Part 2: TEV KONST Color & KSEL Selection
;; Load K0 = #x306090FF via BP E0h/E1h (bit 23 = 1)
(emit-bp #xE0 #x8FF030)             ; konst bit 23, A=0xFF, R=0x30
(emit-bp #xE1 #x860090)             ; konst bit 23, G=0x60, B=0x90
;; KSEL0 (BP F6h): swap0=identity (4), kcsel0=12 (K0), kasel0=12 (K0A)
(emit-bp #xF6 #x0018C4)
;; Stage 0: MUL (TEXC * K0) -> (0, 0x60, 0x90), A = K0A (0xFF)
(emit-bp #xC0 #x08F8EF)
(emit-bp #xC1 #x08FFE0)
(emit-quad-pos-uv 6 0 10 4 0 0 0)
(emit (ppc-lwz 4 #x2020 22))       ; peek EFB (8, 2) -> FF006090
(emit (ppc-stw 4 #x04 14))

;; Part 3: EFB Depth-to-Texture Copy (Z24)
;; Draw quad [0..4]x[6..10] at z=#x1234 -> EFB Z = 0x800000 + 0x1234 = 0x801234
(emit-quad-pos-uv 0 6 4 10 #x1234 0 0)
(emit-bp #x43 #x000003)             ; PE_CONTROL pixel format = Z24 (3)
(emit-bp #x49 #x001800)             ; source origin (x=0, y=6)
(emit-bp #x4A #x000C03)             ; source size (w-1=3, h-1=3) -> 4x4
(emit-bp #x4B #x00B000)             ; dest = MEM1 0x00160000 >> 5
(emit-bp #x4D #x000002)             ; stride = 2 x 32-byte units
(emit-bp #x52 #x000063)             ; clamp=3, fmt=6 (Z24X8), XFB=0, clear=0

;; Read tiled Z24X8 words from MEM1 0x00160000 (cached VA 0x80160000)
(emit (ppc-lis 24 #x8016))
(emit (ppc-lwz 4 #x0000 24))       ; AR pair (0,0),(1,0) -> FF80FF80
(emit (ppc-stw 4 #x08 14))
(emit (ppc-lwz 4 #x0020 24))       ; GB pair (0,0),(1,0) -> 12341234
(emit (ppc-stw 4 #x0C 14))

;; Completion marker + spin
(emit (ppc-lis 4 #xB199))
(emit (ppc-ori 4 4 #xD00E))
(emit (ppc-stw 4 #x10 14))
(emit #x48000000)                  ; b 0

;; Step live Broadway PPC32 until done marker is written
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 5000)
                   (/= (gc-read32 #x00005010) #xB199D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (format t "gx-texmtx: uv=~A~%"
          (hex (gc-read32 #x00005000) 8))
  (format t "gx-konst: mul=~A~%"
          (hex (gc-read32 #x00005004) 8))
  (format t "gx-zcopy: ar=~A gb=~A~%"
          (hex (gc-read32 #x00005008) 8)
          (hex (gc-read32 #x0000500C) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x00005010) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch199: done~%"))
