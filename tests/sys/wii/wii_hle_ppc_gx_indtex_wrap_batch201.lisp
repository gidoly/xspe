;;;; wii_hle_ppc_gx_indtex_wrap_batch201.lisp - Wii/GC HLE/MLE Batch 201:
;;;;   Live Broadway PPC32 guest execution at VA 0x80010000 driving WGP 0xCC008000:
;;;;     1) Texture wrap modes (TX_SETMODE0 BP 80h): seed 4x4 RGBA8 texture at
;;;;        MEM1 0x00140000 with row 0 = (0,0) red #xFF0000FF, (1,0) green #x00FF00FF,
;;;;        (2,0) blue #x0000FFFF, (3,0) yellow #xFFFF00FF. Sample at u=1.25 under:
;;;;          - CLAMP  (0): (3,0) yellow -> EFB FFFFFF00
;;;;          - REPEAT (1): (1,0) green  -> EFB FF00FF00
;;;;          - MIRROR (2): (2,0) blue   -> EFB FF0000FF
;;;;     2) BP Indirect Texturing (TEV_IND0 BP 10h + IND_MTX0 BP 06h..08h +
;;;;        RAS1_IREF BP 27h): seed 4x4 RGBA8 bump texture tex1 at MEM1 0x00150000
;;;;        with constant A=2 offset bytes; configure m00=512, scale_exp=+1 (s=18)
;;;;        so ds=+2.0 texels. Sample tex0 at (0,0):
;;;;          - TEV_IND0=0 (off): (0,0) red  -> EFB FFFF0000
;;;;          - TEV_IND0=1 (on):  (2,0) blue -> EFB FF0000FF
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

;; TEXMTX 3 (2x4 AB11) at XF 0x000C..0x0013: (u, v) -> (u + 1.25, v)
(dotimes (i 8) (xf-wgp1 (+ #x000C i) 0))
(xf-wgp1 #x000C #x3F800000) ; 1.0f
(xf-wgp1 #x000E #x3FA00000) ; +1.25f (AB11 C=1.0 slot)
(xf-wgp1 #x0011 #x3F800000) ; 1.0f
(xf-wgp1 #x0012 #x00000000) ; 0.0f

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

;; Seed 4x4 RGBA8 tex0 at MEM1 0x00140000:
;;   (0,0) red    #xFF0000FF -> AR=#xFFFF, GB=#x0000
;;   (1,0) green  #x00FF00FF -> AR=#xFF00, GB=#xFF00
;;   (2,0) blue   #x0000FFFF -> AR=#xFF00, GB=#x00FF
;;   (3,0) yellow #xFFFF00FF -> AR=#xFFFF, GB=#xFF00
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

;; Seed 4x4 RGBA8 indirect bump tex1 at MEM1 0x00150000:
;;   All texels constant A=2, R=0, G=0, B=0 -> AR=#x0200, GB=#x0000
(dotimes (idx 16)
  (gc-write16 (+ #x00150000 (* 2 idx)) #x0200)
  (gc-write16 (+ #x00150020 (* 2 idx)) #x0000))

;; Assemble live Broadway PPC32 guest at VA 0x80010000 (PA 0x00010000)
(setq *asm-pc* #x00010000)
(emit (ppc-lis 14 #x8000))
(emit (ppc-ori 14 14 #x5000))     ; r14 = result buffer VA 0x80005000
(emit (ppc-lis 18 #xCC00))
(emit (ppc-ori 18 18 #x8000))     ; r18 = GX WGP VA 0xCC008000
(emit (ppc-lis 22 #xC800))        ; r22 = EFB uncached base VA 0xC8000000

;; Bind MEM1 0x00140000 as TX0 (RGBA8 4x4, nearest)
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
(emit-bp #x10 #x000000)

;; Part 1: Texture Wrap Modes at u=1.25 (via TEXMTX 3)
;; CLAMP (wrap_s=0) -> (3,0) yellow -> FFFFFF00
(emit-bp #x80 #x000000)
(emit-quad-pos-uv 0 0 4 4 0 0 0)
(emit (ppc-lwz 4 #x2008 22))       ; peek EFB (2, 2)
(emit (ppc-stw 4 #x00 14))

;; REPEAT (wrap_s=1) -> (1,0) green -> FF00FF00
(emit-bp #x80 #x000001)
(emit-quad-pos-uv 4 0 8 4 0 0 0)
(emit (ppc-lwz 4 #x2018 22))       ; peek EFB (6, 2)
(emit (ppc-stw 4 #x04 14))

;; MIRROR (wrap_s=2) -> (2,0) blue -> FF0000FF
(emit-bp #x80 #x000002)
(emit-quad-pos-uv 8 0 12 4 0 0 0)
(emit (ppc-lwz 4 #x2028 22))       ; peek EFB (10, 2)
(emit (ppc-stw 4 #x08 14))

;; Part 2: BP Indirect Texturing (TEV_IND0 + IND_MTX0 + RAS1_IREF)
;; Reset TEXMTX 3 translation u to 0.0f and TX0 wrap_s to CLAMP (0)
(emit-xf1 #x000E #x00000000)
(emit-bp #x80 #x000000)

;; Bind MEM1 0x00150000 as TX1 (RGBA8 4x4, nearest, clamp)
(emit-bp #x81 #x000000)
(emit-bp #x85 #x000000)
(emit-bp #x89 #x600C03)
(emit-bp #x95 #x00A800)

;; RAS1_IREF (BP 27h): ind stage 0 -> map=1 (TX1), coord=0 (TEX0)
(emit-bp #x27 #x000001)

;; IND_MTX0 (BP 06h..08h): m00=512, m10=m01=m11=m02=m12=0, sexp=18 (scale_exp=+1)
;;   ds = (512 * 2) * 2^(18 - 27) = 1024 / 512 = +2.0 texels
(emit-bp #x06 #x800200)
(emit-bp #x07 #x000000)
(emit-bp #x08 #x400000)

;; TEV_IND0 = 0 (off): samples tex0 (0,0) red -> FFFF0000
(emit-bp #x10 #x000000)
(emit-quad-pos-uv 0 6 4 10 0 0 0)
(emit (ppc-ori 23 22 #x8008))      ; r23 = EFB (2, 8) VA 0xC8008008
(emit (ppc-lwz 4 0 23))            ; peek EFB (2, 8)
(emit (ppc-stw 4 #x0C 14))

;; TEV_IND0 = #x000200 (mid=1, bt=0, fmt=ITF_8, bias=0): perturbs to (2,0) blue -> FF0000FF
(emit-bp #x10 #x000200)
(emit-quad-pos-uv 4 6 8 10 0 0 0)
(emit (ppc-ori 23 22 #x8018))      ; r23 = EFB (6, 8) VA 0xC8008018
(emit (ppc-lwz 4 0 23))            ; peek EFB (6, 8)
(emit (ppc-stw 4 #x10 14))

;; Completion marker + spin
(emit (ppc-lis 4 #xB201))
(emit (ppc-ori 4 4 #xD00E))
(emit (ppc-stw 4 #x14 14))
(emit #x48000000)                  ; b 0

;; Step live Broadway PPC32 until done marker is written
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 5000)
                   (/= (gc-read32 #x00005014) #xB201D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (format t "gx-wrap: clamp=~A repeat=~A mirror=~A~%"
          (hex (gc-read32 #x00005000) 8)
          (hex (gc-read32 #x00005004) 8)
          (hex (gc-read32 #x00005008) 8))
  (format t "gx-indtex: off=~A on=~A~%"
          (hex (gc-read32 #x0000500C) 8)
          (hex (gc-read32 #x00005010) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x00005014) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch201: done~%"))
