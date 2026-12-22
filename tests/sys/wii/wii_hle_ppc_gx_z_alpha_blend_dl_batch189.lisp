;;;; wii_hle_ppc_gx_z_alpha_blend_dl_batch189.lisp - Wii/GC HLE/MLE Batch 189:
;;;;   Live Broadway PPC32 guest execution driving GX Z-buffer occlusion,
;;;;   scissor clipping (BP 0x20/0x21), alpha-compare reject (BP 0xF3),
;;;;   SRCALPHA/INVSRCALPHA blending (BP 0x41), GX display list call (0x40),
;;;;   and EFB-to-XFB YUYV display copy (BP 0x49/0x4A/0x4B/0x4D/0x52) directly
;;;;   via the WGP FIFO (0xCC008000).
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

(defun emit-dl-call (addr size)
  (emit (ppc-li 5 #x40))
  (emit (ppc-stb 5 0 18))
  (emit (ppc-lis 4 (logand (ash addr -16) #xFFFF)))
  (emit (ppc-ori 4 4 (logand addr #xFFFF)))
  (emit (ppc-stw 4 0 18))
  (emit (ppc-lis 4 (logand (ash size -16) #xFFFF)))
  (emit (ppc-ori 4 4 (logand size #xFFFF)))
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

(defun emit-quad (x0 y0 x1 y1 z rgba)
  (emit (ppc-li 4 #x80))
  (emit (ppc-stb 4 0 18))
  (emit (ppc-li 4 4))
  (emit (ppc-sth 4 0 18))
  (emit-vtx-tex x0 y0 z rgba 0 0)
  (emit-vtx-tex x1 y0 z rgba 0 0)
  (emit-vtx-tex x1 y1 z rgba 0 0)
  (emit-vtx-tex x0 y1 z rgba 0 0))

(defparameter *dl-pc* 0)
(defun dl-u8 (v)
  (gc-write8 *dl-pc* (logand v #xFF))
  (setq *dl-pc* (+ *dl-pc* 1))
  nil)
(defun dl-u16 (v)
  (gc-write16 *dl-pc* (logand v #xFFFF))
  (setq *dl-pc* (+ *dl-pc* 2))
  nil)
(defun dl-u32 (v)
  (gc-write32 *dl-pc* (logand v #xFFFFFFFF))
  (setq *dl-pc* (+ *dl-pc* 4))
  nil)
(defun dl-vtx-tex (x y z rgba s-bits t-bits)
  (dl-u16 x) (dl-u16 y) (dl-u16 z)
  (dl-u32 rgba) (dl-u32 s-bits) (dl-u32 t-bits))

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

;; Zero result buffer (0x5000..0x50FF) and XFB target words (0x200000)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))
(gc-write32 #x00200000 0)
(gc-write32 #x00200004 0)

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

;; 1 TEV stage passing vertex color RASC/RASA directly
(bp-wgp #x00 #x000000)
(bp-wgp #x28 #x000000)
(bp-wgp #xC0 #x08FFFA)
(bp-wgp #xC1 #x08FFD0)

;; PE_CONTROL (RGB8_Z24 late Z), ZMODE (LEQUAL + Z write), CMODE0, alpha ALWAYS
(bp-wgp #x43 #x000000)
(bp-wgp #x40 #x000017)
(bp-wgp #x41 #x000018)
(bp-wgp #x42 #x000000)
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

;; Seed 32-byte-aligned GX display list at MEM1 #x00110000 (96 bytes total)
;; Draws yellow quad (#xFFFF00FF) at [0..4] x [0..4], z=5
(dotimes (i 24)
  (gc-write32 (+ #x00110000 (ash i 2)) 0))
(setq *dl-pc* #x00110000)
(dl-u8 #x80)                       ; GX_QUADS
(dl-u16 4)                         ; 4 vertices
(dl-vtx-tex 0 0 5 #xFFFF00FF 0 0)
(dl-vtx-tex 4 0 5 #xFFFF00FF 0 0)
(dl-vtx-tex 4 4 5 #xFFFF00FF 0 0)
(dl-vtx-tex 0 4 5 #xFFFF00FF 0 0)

;; Assemble live Broadway PPC32 guest at VA 0x80004000 (PA 0x00004000)
(setq *asm-pc* #x00004000)
(emit (ppc-lis 14 #x8000))
(emit (ppc-ori 14 14 #x5000))     ; r14 = result buffer VA 0x80005000
(emit (ppc-lis 18 #xCC00))
(emit (ppc-ori 18 18 #x8000))     ; r18 = GX WGP VA 0xCC008000
(emit (ppc-lis 22 #xC800))        ; r22 = EFB uncached base VA 0xC8000000

;; Part 1: Z-Buffer occlusion (LEQUAL) + Scissor clip
(emit-quad 0 0 12 12 50 #xFF0000FF)  ; near red quad (z=50)
(emit-quad 0 0 12 12 200 #x0000FFFF) ; far blue quad (z=200) -> rejected
(emit-bp #x20 #x15C15C)              ; scissor top=6, left=6 (342+6=348=0x15C)
(emit-bp #x21 #x160160)              ; scissor bottom=10, right=10 (342+10=352=0x160)
(emit-quad 0 0 12 12 10 #x00FF00FF)  ; green quad (z=10) clipped to [6..10]x[6..10]
(emit-bp #x20 #x156156)              ; restore scissor [0..15]x[0..15]
(emit-bp #x21 #x165165)
(emit (ppc-lwz 4 #x4010 22))       ; peek EFB (4, 4) -> FFFF0000 (red)
(emit (ppc-stw 4 #x00 14))
(emit (ppc-ori 23 22 #x8020))       ; r23 = EFB (8, 8) VA 0xC8008020 (unsigned low16)
(emit (ppc-lwz 4 0 23))             ; peek EFB (8, 8) -> FF00FF00 (green)
(emit (ppc-stw 4 #x04 14))

;; Part 2: Alpha-Compare reject (alpha < 0x40) + SRCALPHA/INVSRCALPHA blend
(emit-bp #xF3 #x3E0040)              ; ALPHACMP: op0=GEQUAL(6) ref0=0x40, AND, op1=ALWAYS(7)
(emit-quad 0 0 12 12 1 #x0000FF20)   ; low alpha 0x20 -> rejected (Late-Z keeps Z=50)
(emit (ppc-lwz 4 #x4010 22))       ; peek EFB (4, 4) -> FFFF0000 (still red)
(emit (ppc-stw 4 #x08 14))
(emit-bp #x41 #x0004B9)              ; CMODE0: blend=1, dst=INVSRCALPHA(5), src=SRCALPHA(4), c+a upd
(emit-quad 0 0 6 6 40 #xFFFFFF80)   ; semi-transparent white over (4, 4) -> blended
(emit (ppc-lwz 4 #x4010 22))       ; peek EFB (4, 4) -> FFFF8080
(emit (ppc-stw 4 #x10 14))
(emit-bp #x41 #x000018)              ; restore CMODE0 (no blend)
(emit-bp #xF3 #x3F0000)              ; restore ALPHACMP (ALWAYS)

;; Part 3: GX Display List 0x40 + EFB-to-XFB Copy
(emit-dl-call #x00110000 96)        ; call 32-byte-aligned yellow quad DL
(emit (ppc-lwz 4 #x2008 22))       ; peek EFB (2, 2) -> FFFFFF00 (yellow)
(emit (ppc-stw 4 #x14 14))
(emit-bp #x49 #x000000)              ; x0=0, y0=0
(emit-bp #x4A #x003C0F)              ; w-1=15, h-1=15 (16x16)
(emit-bp #x4B #x010000)              ; dest 0x00200000 >> 5
(emit-bp #x4D #x000001)              ; stride 1 (32 bytes/row)
(emit-bp #x4E #x000100)              ; yscale 256 (1:1)
(emit-bp #x53 #x000000)              ; vertical filter identity
(emit-bp #x54 #x000000)
(emit-bp #x52 #x004000)              ; bit 14 = display/XFB copy, no clear
(emit (ppc-lis 15 #x8020))          ; r15 = XFB VA 0x80200000
(emit (ppc-lwz 4 0 15))             ; read YUYV word at (0,0)-(1,0) -> D210D292
(emit (ppc-stw 4 #x18 14))

;; Completion marker + spin
(emit (ppc-lis 4 #xB189))
(emit (ppc-ori 4 4 #xD00E))
(emit (ppc-stw 4 #x0C 14))
(emit #x48000000)                   ; b 0

;; Step live Broadway PPC32 until done marker is written
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 2000)
                   (/= (gc-read32 #x0000500C) #xB189D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (format t "z-scissor: p44=~A p88=~A~%"
          (hex (gc-read32 #x00005000) 8)
          (hex (gc-read32 #x00005004) 8))
  (format t "alpha-blend: rej=~A bl=~A~%"
          (hex (gc-read32 #x00005008) 8)
          (hex (gc-read32 #x00005010) 8))
  (format t "dl-xfb: p22=~A xfb=~A~%"
          (hex (gc-read32 #x00005014) 8)
          (hex (gc-read32 #x00005018) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x0000500C) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch189: done~%"))
