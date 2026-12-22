;;;; wii_hle_ppc_gx_expfog_rtt_batch198.lisp - Wii/GC HLE/MLE Batch 198:
;;;;   Live Broadway PPC32 guest execution at VA 0x80010000 driving WGP 0xCC008000:
;;;;     1) GX BP exponential fog (fsel=4 exp, fsel=5 exp2, fsel=6 back-exp,
;;;;        fsel=7 back-exp2) at mid-depth f0=0.5 (exact dyadic factors 15/16,
;;;;        3/4, 1/16, 1/4) verified in RGB8_Z24 EFB via lwz.
;;;;     2) EFB-to-Texture copy (BP 0x52 bit 14 = 0, format RGBA8=6, 4x4 tile
;;;;        to MEM1 0x00140000), bind as TX_SETIMAGE0/3, clear EFB via copy
;;;;        clear bit, draw textured quad at [8..12]x[0..4], lwz-peek (10,2).
;;;;     3) EFB-to-Texture copy (format RGB565=4, 4x4 tile to MEM1 0x00150000)
;;;;        and verify tiled RGB565 pixel word in MEM1.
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

;; Viewport: screen = (clip.x, clip.y, clip.z + 8388608.0) -> z=0 lands at 0x800000
(xf-wgp1 #x101A #x3F800000)
(xf-wgp1 #x101B #x3F800000)
(xf-wgp1 #x101C #x3F800000)
(xf-wgp1 #x101D #x43AB0000) ; 342.0f
(xf-wgp1 #x101E #x43AB0000) ; 342.0f
(xf-wgp1 #x101F #x4B000000) ; 8388608.0f

;; Lighting config: NUMCHANS=1, unlit material color
(xf-wgp1 #x1009 1)
(xf-wgp1 #x100E #x00000000)
(xf-wgp1 #x1010 #x00000000)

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

;; Part 1: GX BP Exponential Fog (fsel = 4, 5, 6, 7)
;; A = 2.0 (0x040000), C = 0.5 (0x03F000), proj = 1, z = 0x800000 -> f0 = 0.5
;; Material = (208, 96, 48), Fog color = (128, 192, 224) (0x80C0E0)
;; Exact dyadic factors:
;;   fsel=4 (exp):       f = 1 - 2^(-4) = 15/16 -> (133, 186, 213) = FF85BAD5
;;   fsel=5 (exp2):      f = 1 - 2^(-2) =  3/4  -> (148, 168, 180) = FF94A8B4
;;   fsel=6 (back-exp):  f = 2^(-4)     =  1/16 -> (203, 102,  59) = FFCB663B
;;   fsel=7 (back-exp2): f = 2^(-2)     =  1/4  -> (188, 120,  92) = FFBC785C
(emit-xf1 #x100C #xD06030FF)
(emit-bp #xEE #x040000)
(emit-bp #xEF #x000000)
(emit-bp #xF0 #x000000)
(emit-bp #xF2 #x80C0E0)

;; fsel=4 (exp)
(emit-bp #xF1 #x93F000)
(emit-quad-pos-nrm 0 6 4 10 0 0 0 16384)
(emit (ppc-ori 23 22 #x8008))       ; EFB (2, 8) -> FF85BAD5
(emit (ppc-lwz 4 0 23))
(emit (ppc-stw 4 #x00 14))

;; fsel=5 (exp2)
(emit-bp #xF1 #xB3F000)
(emit-quad-pos-nrm 6 6 10 10 0 0 0 16384)
(emit (ppc-ori 23 22 #x8020))       ; EFB (8, 8) -> FF94A8B4
(emit (ppc-lwz 4 0 23))
(emit (ppc-stw 4 #x04 14))

;; fsel=6 (back-exp)
(emit-bp #xF1 #xD3F000)
(emit-quad-pos-nrm 12 6 16 10 0 0 0 16384)
(emit (ppc-ori 23 22 #x8038))       ; EFB (14, 8) -> FFCB663B
(emit (ppc-lwz 4 0 23))
(emit (ppc-stw 4 #x08 14))

;; fsel=7 (back-exp2)
(emit-bp #xF1 #xF3F000)
(emit-quad-pos-nrm 0 12 4 16 0 0 0 16384)
(emit (ppc-ori 23 22 #xE008))       ; EFB (2, 14) -> FFBC785C
(emit (ppc-lwz 4 0 23))
(emit (ppc-stw 4 #x0C 14))

;; Disable fog for RTT tests
(emit-bp #xF1 #x000000)

;; Part 2 & 3: Draw colored quad #x204080FF at [0..4]x[0..4]
(emit-xf1 #x100C #x204080FF)
(emit-quad-pos-nrm 0 0 4 4 0 0 0 16384)

;; Copy source rect [0..4]x[0..4], clear color=0, clear Z=0xFFFFFF
(emit-bp #x49 #x000000)
(emit-bp #x4A #x000C03)
(emit-bp #x4F #x000000)
(emit-bp #x50 #x000000)
(emit-bp #x51 #xFFFFFF)

;; Part 3: EFB-to-Texture Copy RGB565 (fmt=4, clear=0) -> MEM1 0x00150000
;; R=0x20>>3=4, G=0x40>>2=16, B=0x80>>3=16 -> 0x2210 -> word 0x22102210
(emit-bp #x4B #x00A800)             ; 0x00150000 >> 5
(emit-bp #x4D #x000001)             ; stride = 1 x 32-byte unit
(emit-bp #x52 #x000043)             ; clamp=3, fmt=4 (RGB565), XFB=0, clear=0

;; Part 2: EFB-to-Texture Copy RGBA8 (fmt=6, clear=1) -> MEM1 0x00140000
(emit-bp #x4B #x00A000)             ; 0x00140000 >> 5
(emit-bp #x4D #x000002)             ; stride = 2 x 32-byte units (RGBA8 4x4 = 64B)
(emit-bp #x52 #x000863)             ; clamp=3, fmt=6 (RGBA8), XFB=0, clear=1

;; Bind MEM1 0x00140000 as TX0 (RGBA8 4x4, nearest, clamp)
(emit-bp #x80 #x000000)             ; TX_SETMODE0[0]
(emit-bp #x84 #x000000)             ; TX_SETMODE1[0]
(emit-bp #x88 #x600C03)             ; TX_SETIMAGE0[0]: fmt=6, w-1=3, h-1=3
(emit-bp #x94 #x00A000)             ; TX_SETIMAGE3[0]: 0x00140000 >> 5
(emit-bp #x30 #x000003)             ; SU_SSIZE[0]: 3
(emit-bp #x31 #x000003)             ; SU_TSIZE[0]: 3

;; TEV stage 0: enable texmap 0, pass TEXC / TEXA directly
(emit-bp #x28 #x000040)             ; TREF0: enable=1, map=0, coord=0
(emit-bp #xC0 #x08FFF8)             ; TEV_COLOR_ENV0: out = TEXC
(emit-bp #xC1 #x08FFC0)             ; TEV_ALPHA_ENV0: out = TEXA

;; Draw textured quad at [8..12]x[0..4] sampling RTT RGBA8 texture
(emit-quad-pos-nrm 8 0 12 4 0 0 0 16384)
(emit (ppc-lwz 4 #x2028 22))       ; peek EFB (10, 2) -> FF204080
(emit (ppc-stw 4 #x10 14))

;; Read RGB565 word from MEM1 0x00150000 (cached VA 0x80150000) -> 22102210
(emit (ppc-lis 24 #x8015))
(emit (ppc-lwz 4 0 24))
(emit (ppc-stw 4 #x14 14))

;; Completion marker + spin
(emit (ppc-lis 4 #xB198))
(emit (ppc-ori 4 4 #xD00E))
(emit (ppc-stw 4 #x18 14))
(emit #x48000000)                  ; b 0

;; Step live Broadway PPC32 until done marker is written
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 5000)
                   (/= (gc-read32 #x00005018) #xB198D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (format t "gx-expfog: f4=~A f5=~A f6=~A f7=~A~%"
          (hex (gc-read32 #x00005000) 8)
          (hex (gc-read32 #x00005004) 8)
          (hex (gc-read32 #x00005008) 8)
          (hex (gc-read32 #x0000500C) 8))
  (format t "gx-rtt: rgba8=~A rgb565=~A~%"
          (hex (gc-read32 #x00005010) 8)
          (hex (gc-read32 #x00005014) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x00005018) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch198: done~%"))
