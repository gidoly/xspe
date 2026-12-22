;;;; wii_hle_ppc_gx_tex_tlut_batch188.lisp - Wii/GC HLE/MLE Batch 188:
;;;;   Live Broadway PPC32 guest execution driving GX textured quad draw
;;;;   (RGBA8 + 2-stage TEV TEXC -> REGPREV * RASC), CI4 TLUT palette
;;;;   loading (BP 0x64/0x65 LOADTLUT0/1 + BP 0x98 TX_SETTLUT), 1-stage
;;;;   TEV TEXC switch, and uncached EFB color peeks directly from PPC32
;;;;   assembly via the WGP FIFO (0xCC008000).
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
  (emit (ppc-li 5 #x61))
  (emit (ppc-stb 5 0 18))
  (emit (ppc-lis 4 (logior (ash (logand reg #xFF) 8) (logand (ash val -16) #xFF))))
  (emit (ppc-ori 4 4 (logand val #xFFFF)))
  (emit (ppc-stw 4 0 18)))

(defun emit-vtx-tex (x y z rgba s-bits t-bits)
  (emit (ppc-li 4 x))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 y))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 z))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-lis 4 (logand (ash rgba -16) #xFFFF)))
  (emit (ppc-ori 4 4 (logand rgba #xFFFF)))
  (emit (ppc-stw 4 0 18))
  (emit (ppc-lis 4 (logand (ash s-bits -16) #xFFFF)))
  (emit (ppc-ori 4 4 (logand s-bits #xFFFF)))
  (emit (ppc-stw 4 0 18))
  (emit (ppc-lis 4 (logand (ash t-bits -16) #xFFFF)))
  (emit (ppc-ori 4 4 (logand t-bits #xFFFF)))
  (emit (ppc-stw 4 0 18)))

(defun emit-tex-quad (x0 y0 x1 y1 z rgba s-bits t-bits)
  (emit (ppc-li 4 #x80))
  (emit (ppc-stb 4 0 18))
  (emit (ppc-li 4 4))
  (emit (ppc-sth 4 0 18))
  (emit-vtx-tex x0 y0 z rgba s-bits t-bits)
  (emit-vtx-tex x1 y0 z rgba s-bits t-bits)
  (emit-vtx-tex x1 y1 z rgba s-bits t-bits)
  (emit-vtx-tex x0 y1 z rgba s-bits t-bits))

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
(setq *dol-entry* #x80004000)
(dol-boot)

;; Zero result buffer (0x5000..0x50FF)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))

;; Pre-setup GX pipeline state (ortho, viewport, scissor, swap table, VAT/VCD)
(gc-write32 #x0C003000 #xFFFFFFFF)
(gc-write16 #x0C000002 #x0011) ; GPLinkEnable | GPReadEnable
(gc-write16 #x0C001008 #x0002) ; PE alpha read mode 2

;; Identity position/tex matrix 0 (XF 0x0000..0x000B)
(dotimes (i 12) (xf-wgp1 i 0))
(xf-wgp1 0 #x3F800000)
(xf-wgp1 5 #x3F800000)
(xf-wgp1 10 #x3F800000)
(xf-wgp1 #x1018 0)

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

;; Color channel 0: unlit vertex color
(xf-wgp1 #x1009 1)
(xf-wgp1 #x100E 1)
(xf-wgp1 #x1010 1)

;; Texcoord gen 0: src=5 (TEX0), regular matrix 0 (identity), no dual-tex
(xf-wgp1 #x1012 0)
(xf-wgp1 #x103F 1)
(xf-wgp1 #x1040 #x00000280)

;; Scissor [0..15] x [0..15], offset (171, 171) -> (0, 0)
(bp-wgp #x59 #x02ACAB)
(bp-wgp #x20 #x156156)
(bp-wgp #x21 #x165165)

;; Identity swap table 0: R=0, G=1 (0x04), B=2, A=3 (0x0E)
(bp-wgp #xF6 #x000004)
(bp-wgp #xF7 #x00000E)

;; PE_CONTROL (RGB8_Z24 late Z), ZMODE (LEQUAL + Z write), CMODE0, alpha ALWAYS
(bp-wgp #x43 #x000000)
(bp-wgp #x40 #x000017)
(bp-wgp #x41 #x000018)
(bp-wgp #xF3 #x3F0000)

;; VAT 0: pos XYZ s16 shift 0, col0 RGBA8, tex0 ST f32; VCD: direct pos/col0/tex0
(cp-wgp #x50 #x00002200)
(cp-wgp #x60 #x00000001)
(cp-wgp #x70 #x01216007)
(cp-wgp #x80 #x00000000)
(cp-wgp #x90 #x00000000)

;; Clear EFB depth [0..15] x [0..15] to far plane #x00FFFFFF
(dotimes (y 16)
  (dotimes (x 16)
    (gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; Seed 4x4 RGBA8 tile at MEM1 #x00100000: texel (0,0) = A=FF, R=12, G=34, B=56
(gc-write8 #x00100000 #xFF)
(gc-write8 #x00100001 #x12)
(gc-write8 #x00100020 #x34)
(gc-write8 #x00100021 #x56)

;; Seed CI4 (8x8) tile at MEM1 #x00100200 and RGB565 TLUT at MEM1 #x00100300
(gc-write8 #x00100200 #x01) ; (0,0)=0, (1,0)=1
(gc-write8 #x00100201 #x23) ; (2,0)=2, (3,0)=3
(gc-write16 #x00100300 #xF800) ; entry 0: red
(gc-write16 #x00100302 #x07E0) ; entry 1: green
(gc-write16 #x00100304 #x001F) ; entry 2: blue
(gc-write16 #x00100306 #xFFE0) ; entry 3: yellow

;; Assemble live Broadway PPC32 guest at VA 0x80004000 (PA 0x00004000)
(setq *asm-pc* #x00004000)
(emit (ppc-lis 14 #x8000))
(emit (ppc-ori 14 14 #x5000))     ; r14 = result buffer VA 0x80005000
(emit (ppc-lis 18 #xCC00))
(emit (ppc-ori 18 18 #x8000))     ; r18 = GX WGP VA 0xCC008000
(emit (ppc-lis 22 #xC800))        ; r22 = EFB uncached base VA 0xC8000000

;; Part 1: RGBA8 texture + 2-stage TEV (stage 0 TEXC, stage 1 REGPREV * RASC)
(emit-bp #x80 #x000000)           ; TX_SETMODE0: clamp S/T, nearest
(emit-bp #x84 #x000000)           ; TX_SETMODE1: default LOD
(emit-bp #x88 (logior (ash 6 20) (ash 3 10) 3)) ; TX_SETIMAGE0: RGBA8, 4x4
(emit-bp #x94 (ash #x00100000 -5)) ; TX_SETIMAGE3: MEM1 #x00100000
(emit-bp #x30 3)                  ; SU_SSIZE0: w-1 = 3
(emit-bp #x31 3)                  ; SU_TSIZE0: h-1 = 3
(emit-bp #x00 #x000400)           ; GENMODE: numtev=1 (2 stages)
(emit-bp #x28 #x000040)           ; TEV_ORDER0: map=0, coord=0, enable=1
(emit-bp #xC0 #x08FFF8)           ; stage 0 color: TEXC -> REGPREV
(emit-bp #xC1 #x08FFC0)           ; stage 0 alpha: TEXA -> REGPREV
(emit-bp #xC2 #x08F0AF)           ; stage 1 color: lerp(0, PREV, RASC) + 0
(emit-bp #xC3 #x08E2F0)           ; stage 1 alpha: lerp(0, PREV.a, RASA) + 0
(emit-tex-quad 0 0 10 10 100 #xFF8040FF #x3E000000 #x3E000000)
(emit (ppc-lwz 4 #x5014 22))      ; peek EFB (5, 5) -> FF121A16
(emit (ppc-stw 4 #x00 14))

;; Part 2: Load RGB565 TLUT, switch tex0 to CI4 (8x8), 1-stage TEV TEXC
(emit-bp #x64 (ash #x00100300 -5)) ; LOADTLUT0: MEM1 #x00100300
(emit-bp #x65 (logior (ash 1 10) 0)) ; LOADTLUT1: 1 line, slot 0
(emit-bp #x98 (logior (ash 1 10) 0)) ; TX_SETTLUT: RGB565 (fmt 1), slot 0
(emit-bp #x80 #x000000)           ; TX_SETMODE0
(emit-bp #x84 #x000000)           ; TX_SETMODE1
(emit-bp #x88 (logior (ash 8 20) (ash 7 10) 7)) ; TX_SETIMAGE0: CI4 (fmt 8), 8x8
(emit-bp #x94 (ash #x00100200 -5)) ; TX_SETIMAGE3: MEM1 #x00100200
(emit-bp #x30 7)                  ; SU_SSIZE0: w-1 = 7
(emit-bp #x31 7)                  ; SU_TSIZE0: h-1 = 7
(emit-bp #x00 #x000000)           ; GENMODE: numtev=0 (1 stage)
(emit-bp #x28 #x000040)           ; TEV_ORDER0: map=0, coord=0, enable=1
(emit-bp #xC0 #x08FFF8)           ; stage 0 color: TEXC -> REGPREV
(emit-bp #xC1 #x08FFC0)           ; stage 0 alpha: TEXA -> REGPREV
(emit-tex-quad 0 0 4 4 50 #xFFFFFFFF #x3D800000 #x3D800000) ; entry 0 (red)
(emit-tex-quad 4 0 8 4 50 #xFFFFFFFF #x3E400000 #x3D800000) ; entry 1 (green)
(emit (ppc-lwz 4 #x1004 22))      ; peek EFB (1, 1) -> FFFF0000
(emit (ppc-stw 4 #x04 14))
(emit (ppc-lwz 4 #x1014 22))      ; peek EFB (5, 1) -> FF00FF00
(emit (ppc-stw 4 #x08 14))

;; Completion marker + spin
(emit (ppc-lis 4 #xB188))
(emit (ppc-ori 4 4 #xD00E))
(emit (ppc-stw 4 #x0C 14))
(emit #x48000000)                 ; b 0

;; Step live Broadway PPC32 until done marker is written
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 2000)
                   (/= (gc-read32 #x0000500C) #xB188D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (format t "tev2-rgba8: efb=~A~%" (hex (gc-read32 #x00005000) 8))
  (format t "tlut-ci4: e0=~A e1=~A~%"
          (hex (gc-read32 #x00005004) 8)
          (hex (gc-read32 #x00005008) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x0000500C) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch188: done~%"))
