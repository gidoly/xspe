;;;; wii_hle_ppc_grand_milestone_batch190.lisp - Wii/GC HLE/MLE Grand Milestone Batch 190:
;;;;   Single unified live Broadway PPC32 guest program at VA 0x80004000 driving:
;;;;     Stage 1: CPU atomics (lwarx/stwcx. CAS + stale fail + 10-iter counter),
;;;;              dcbz 32-byte cache-line zeroing, mftb timebase monotonicity,
;;;;              and GQR-quantized psq_l/ps_add/psq_st paired-singles round-trip.
;;;;     Stage 2: Peripherals — dual EXI MemCards Slot A (0xCC006800) & Slot B
;;;;              (0xCC006814) ID probes, SI channel 0 rumble + poll (0xCC006400),
;;;;              and DSP init mailbox (0xCC00500A -> 0xCC005004/0x06).
;;;;     Stage 3: GX textured 2-stage TEV (RGBA8 -> TEXC * RASC) + RGB565 TLUT
;;;;              and CI4 quad draws with live uncached EFB peeks.
;;;;     Stage 4: GX Z-buffer occlusion, scissor clip (0xC8008020 via ori),
;;;;              alpha-compare reject, SRCALPHA/INVSRCALPHA blend, 32-byte-aligned
;;;;              GX display list (0x40), and EFB-to-XFB YUYV copy to 0x80200000.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial titles.

(in-package :sys.gc)

(defun ppc-lis (rd imm)
  (logior (ash 15 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-li (rd imm)
  (logior (ash 14 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-addi (rd ra imm)
  (logior (ash 14 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-ori (ra rs imm)
  (logior (ash 24 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-lwz (rd d ra)
  (logior (ash 32 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-lhz (rd d ra)
  (logior (ash 40 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-sth (rs d ra)
  (logior (ash 44 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stb (rs d ra)
  (logior (ash 38 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-lwarx (rt ra rb)
  (logior #x7C000028
          (ash (logand rt 31) 21)
          (ash (logand ra 31) 16)
          (ash (logand rb 31) 11)))
(defun ppc-stwcx. (rs ra rb)
  (logior #x7C00012D
          (ash (logand rs 31) 21)
          (ash (logand ra 31) 16)
          (ash (logand rb 31) 11)))
(defun ppc-mfcr (rd)
  (logior #x7C000026 (ash (logand rd 31) 21)))
(defun ppc-dcbz (ra rb)
  (logior #x7C0007EC
          (ash (logand ra 31) 16)
          (ash (logand rb 31) 11)))
(defun ppc-mftb (rd tbr)
  (logior #x7C0002E6
          (ash (logand rd 31) 21)
          (ash (logand tbr 31) 16)
          (ash (logand (ash tbr -5) 31) 11)))
(defun ppc-mfmsr (rd)
  (logior #x7C0000A6 (ash (logand rd 31) 21)))
(defun ppc-mtmsr (rs)
  (logior #x7C000124 (ash (logand rs 31) 21)))
(defun ppc-mfspr (rd spr)
  (logior #x7C0002A6
          (ash (logand rd 31) 21)
          (ash (logand spr 31) 16)
          (ash (logand (ash spr -5) 31) 11)))
(defun ppc-mtspr (spr rs)
  (logior #x7C0003A6
          (ash (logand rs 31) 21)
          (ash (logand spr 31) 16)
          (ash (logand (ash spr -5) 31) 11)))
(defun ppc-psq-l (frt d ra w i)
  (logior (ash 56 26)
          (ash (logand frt 31) 21)
          (ash (logand ra 31) 16)
          (ash (logand w 1) 15)
          (ash (logand i 7) 12)
          (logand d #xFFF)))
(defun ppc-psq-st (frt d ra w i)
  (logior (ash 60 26)
          (ash (logand frt 31) 21)
          (ash (logand ra 31) 16)
          (ash (logand w 1) 15)
          (ash (logand i 7) 12)
          (logand d #xFFF)))
(defun ppc-ps-add (frt fra frb)
  (logior (ash 4 26)
          (ash (logand frt 31) 21)
          (ash (logand fra 31) 16)
          (ash (logand frb 31) 11)
          (ash 21 1)))

(defparameter *asm-pc* 0)
(defun emit (word)
  (gc-write32 *asm-pc* (logand word #xFFFFFFFF))
  (setq *asm-pc* (+ *asm-pc* 4))
  nil)
(defun emit-li32 (rd val)
  (emit (ppc-lis rd (logand (ash val -16) #xFFFF)))
  (emit (ppc-ori rd rd (logand val #xFFFF))))

;; EXI helpers (using channel base register BASE-REG)
(defun emit-exi-sel (base-reg)
  (emit (ppc-li 4 #x0080))
  (emit (ppc-stw 4 #x00 base-reg)))
(defun emit-exi-desel (base-reg)
  (emit (ppc-li 4 #x0008))
  (emit (ppc-stw 4 #x00 base-reg)))
(defun emit-exi-wr (base-reg val cr)
  (emit-li32 4 val)
  (emit (ppc-stw 4 #x10 base-reg))
  (emit (ppc-li 4 cr))
  (emit (ppc-stw 4 #x0C base-reg)))
(defun emit-exi-rd4 (base-reg)
  (emit (ppc-li 4 #x31))
  (emit (ppc-stw 4 #x0C base-reg))
  (emit (ppc-lwz 4 #x10 base-reg)))
(defun emit-exi-probe-id (base-reg id-off)
  (emit-exi-sel base-reg)
  (emit-exi-wr base-reg #x00000000 #x15)
  (emit-exi-rd4 base-reg)
  (emit (ppc-stw 4 id-off 14))
  (emit-exi-desel base-reg))

;; GX WGP FIFO emitters (r18 = 0xCC008000)
(defun emit-bp (reg val)
  (emit (ppc-li 5 #x61))
  (emit (ppc-stb 5 0 18))
  (emit (ppc-lis 4 (logior (ash (logand reg #xFF) 8) (logand (ash val -16) #xFF))))
  (emit (ppc-ori 4 4 (logand val #xFFFF)))
  (emit (ppc-stw 4 0 18)))

(defun emit-dl-call (addr size)
  (emit (ppc-li 5 #x40))
  (emit (ppc-stb 5 0 18))
  (emit-li32 4 addr)
  (emit (ppc-stw 4 0 18))
  (emit-li32 4 size)
  (emit (ppc-stw 4 0 18)))

(defun emit-vtx-tex (x y z rgba s-bits t-bits)
  (emit (ppc-li 4 x))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 y))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 z))
  (emit (ppc-sth 4 0 18))
  (emit-li32 4 rgba)
  (emit (ppc-stw 4 0 18))
  (emit-li32 4 s-bits)
  (emit (ppc-stw 4 0 18))
  (emit-li32 4 t-bits)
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

(defun emit-quad (x0 y0 x1 y1 z rgba)
  (emit-tex-quad x0 y0 x1 y1 z rgba 0 0))

;; Display list builders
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

;; Host pre-setup GX WGP helpers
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
(ref-hid-reset)
(exi-card-attach 0)
(exi-card-attach 1)

;; Zero result & scratch buffers (PA 0x00005000..0x000052FF) and XFB target
(dotimes (i 192)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))
(gc-write32 #x00200000 0)
(gc-write32 #x00200004 0)

;; Seed Stage 1 CAS target, dcbz cache line + guards, and PSQ inputs
(gc-write32 #x00005000 #x18600000)
(gc-write32 #x000050FC #xBBBBBBBB)
(dotimes (i 8)
  (gc-write32 (+ #x00005100 (ash i 2)) #xAAAAAAAA))
(gc-write32 #x00005120 #xBBBBBBBB)
(gc-write32 #x00005200 #x0014FFF4) ; s16 scale=2: (5.0, -3.0)
(gc-write32 #x00005204 #x0008001C) ; s16 scale=2: (2.0,  7.0)
(gc-write32 #x00005210 #x64960000) ; u8 scale=0:  (100.0, 150.0)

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

;; Seed 4x4 RGBA8 tile at MEM1 #x00100000: texel (0,0) = A=FF, R=12, G=34, B=56
(gc-write8 #x00100000 #xFF)
(gc-write8 #x00100001 #x12)
(gc-write8 #x00100020 #x34)
(gc-write8 #x00100021 #x56)

;; Seed CI4 (8x8) tile at MEM1 #x00100200 and RGB565 TLUT at MEM1 #x00100300
(gc-write8 #x00100200 #x01)
(gc-write8 #x00100201 #x23)
(gc-write16 #x00100300 #xF800) ; entry 0: red
(gc-write16 #x00100302 #x07E0) ; entry 1: green
(gc-write16 #x00100304 #x001F) ; entry 2: blue
(gc-write16 #x00100306 #xFFE0) ; entry 3: yellow

;; Seed 32-byte-aligned GX display list at MEM1 #x00110000 (96 bytes)
;; Draws yellow quad (#xFFFF00FF) at [0..4] x [0..4], z=5
(dotimes (i 24)
  (gc-write32 (+ #x00110000 (ash i 2)) 0))
(setq *dl-pc* #x00110000)
(dl-u8 #x80)
(dl-u16 4)
(dl-vtx-tex 0 0 5 #xFFFF00FF 0 0)
(dl-vtx-tex 4 0 5 #xFFFF00FF 0 0)
(dl-vtx-tex 4 4 5 #xFFFF00FF 0 0)
(dl-vtx-tex 0 4 5 #xFFFF00FF 0 0)

;; ============================================================================
;; Assemble unified live Broadway PPC32 guest at VA 0x80004000 (PA 0x00004000)
;; ============================================================================
(setq *asm-pc* #x00004000)
(emit-li32 14 #x80005000)          ; r14 = result buffer VA 0x80005000

;; --- Stage 1: CPU Atomics, dcbz, mftb & Quantized Paired-Singles ---
(emit (ppc-lwarx 4 0 14))
(emit (ppc-addi 4 4 1))
(emit (ppc-stwcx. 4 0 14))          ; CR0.EQ=1, [0x5000]=#x18600001
(emit (ppc-mfcr 5))
(emit (ppc-stw 5 #x04 14))          ; +0x04: CR ok (#x20000000)

(emit (ppc-addi 4 4 9))
(emit (ppc-stwcx. 4 0 14))          ; no reservation -> CR0.EQ=0
(emit (ppc-mfcr 5))
(emit (ppc-stw 5 #x08 14))          ; +0x08: CR fail (#x00000000)

(emit (ppc-li 6 10))
(emit (ppc-mtspr 9 6))              ; CTR = 10
(emit (ppc-addi 7 14 #x0C))         ; r7 = &counter (0x8000500C)
(emit (ppc-lwarx 8 0 7))
(emit (ppc-addi 8 8 1))
(emit (ppc-stwcx. 8 0 7))
(emit #x4082FFF4)                   ; bne loop (-12)
(emit #x4200FFF0)                   ; bdnz loop (-16)

(emit-li32 15 #x80005100)
(emit (ppc-dcbz 0 15))              ; zero 32-byte cache line 0x80005100..511F

(emit (ppc-mftb 18 269))            ; TBU
(emit (ppc-mftb 19 268))            ; TB (t0)
(emit (ppc-li 6 16))
(emit (ppc-mtspr 9 6))
(emit (ppc-li 17 0))
(emit (ppc-addi 17 17 1))
(emit #x4200FFF8)                   ; bdnz tb_loop (-8)
(emit (ppc-mftb 20 268))            ; TB (t1)
(emit (ppc-stw 18 #x10 14))         ; +0x10: TBU
(emit (ppc-stw 19 #x14 14))         ; +0x14: TB t0
(emit (ppc-stw 20 #x18 14))         ; +0x18: TB t1

(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x2000))          ; MSR.FP = 1
(emit (ppc-mtmsr 4))
(emit-li32 4 #xA0000000)            ; HID2.LSQE | HID2.PSE
(emit (ppc-mtspr 920 4))
(emit (ppc-mfspr 5 920))
(emit (ppc-stw 5 #x1C 14))          ; +0x1C: HID2 readback

(emit-li32 4 #x02070207)            ; GQR1: s16 scale=2
(emit (ppc-mtspr 913 4))
(emit-li32 4 #x00040004)            ; GQR2: u8 scale=0
(emit (ppc-mtspr 914 4))
(emit-li32 16 #x80005200)
(emit (ppc-psq-l 1 0 16 0 1))       ; f1 = (5.0, -3.0)
(emit (ppc-psq-l 2 4 16 0 1))       ; f2 = (2.0,  7.0)
(emit (ppc-ps-add 3 1 2))           ; f3 = (7.0,  4.0)
(emit (ppc-psq-st 3 8 16 0 1))      ; [0x5208] = #x001C0010
(emit (ppc-psq-l 4 #x10 16 0 2))    ; f4 = (100.0, 150.0)
(emit (ppc-ps-add 5 4 3))           ; f5 = (107.0, 154.0)
(emit (ppc-psq-st 5 #x14 16 0 2))   ; [0x5214] = #x6B9A0000

;; --- Stage 2: Peripherals — Dual EXI MemCards, SI Rumble & DSP Mailbox ---
(emit-li32 18 #xCC006800)          ; EXI0 (Slot A)
(emit-li32 22 #xCC006814)          ; EXI1 (Slot B)
(emit-li32 19 #xCC006400)          ; SI
(emit-li32 21 #xCC005000)          ; DSP

(emit-exi-probe-id 18 #x20)         ; +0x20: Slot A Card ID (00000004)
(emit-exi-probe-id 22 #x24)         ; +0x24: Slot B Card ID (00000004)

(emit-li32 4 #x00400301)           ; cmd=0x40, mode=3, rumble=1
(emit (ppc-stw 4 #x00 19))          ; SIC0OUTBUF
(emit (ppc-li 4 #x0080))            ; EN0=1
(emit (ppc-stw 4 #x30 19))          ; SIPOLL
(emit-li32 4 #x40030100)
(emit (ppc-stw 4 #x80 19))          ; SI_IOBUF[0..3]
(emit-li32 4 #x00030801)           ; TSTART=1, CH=0, INLNGTH=8, OUTLNGTH=3
(emit (ppc-stw 4 #x34 19))          ; SICOMCSR
(emit (ppc-lwz 4 #x80 19))          ; read back channel 0 pad state
(emit (ppc-stw 4 #x28 14))          ; +0x28: SI pad state (00808080)

(emit (ppc-li 4 0))
(emit (ppc-sth 4 #x0A 21))          ; DSP_CSR = 0 -> clear DSPInit & HALT
(emit (ppc-lhz 5 #x04 21))          ; DSP CPU mailbox high (0x8054)
(emit (ppc-lhz 6 #x06 21))          ; DSP CPU mailbox low  (0x4348)
(emit (ppc-sth 5 #x2C 14))          ; +0x2C: hi
(emit (ppc-sth 6 #x2E 14))          ; +0x2E: lo

;; --- Stage 3: GX Textured 2-Stage TEV (RGBA8) + CI4 TLUT ---
(emit-li32 18 #xCC008000)          ; r18 = GX WGP VA 0xCC008000
(emit (ppc-lis 22 #xC800))          ; r22 = EFB uncached base VA 0xC8000000

(emit-bp #x80 #x000000)            ; TX_SETMODE0: clamp S/T, nearest
(emit-bp #x84 #x000000)            ; TX_SETMODE1: default LOD
(emit-bp #x88 (logior (ash 6 20) (ash 3 10) 3)) ; TX_SETIMAGE0: RGBA8, 4x4
(emit-bp #x94 (ash #x00100000 -5))  ; TX_SETIMAGE3: MEM1 #x00100000
(emit-bp #x30 3)                    ; SU_SSIZE0: w-1 = 3
(emit-bp #x31 3)                    ; SU_TSIZE0: h-1 = 3
(emit-bp #x00 #x000400)            ; GENMODE: numtev=1 (2 stages)
(emit-bp #x28 #x000040)            ; TEV_ORDER0: map=0, coord=0, enable=1
(emit-bp #xC0 #x08FFF8)            ; stage 0 color: TEXC -> REGPREV
(emit-bp #xC1 #x08FFC0)            ; stage 0 alpha: TEXA -> REGPREV
(emit-bp #xC2 #x08F0AF)            ; stage 1 color: lerp(0, PREV, RASC) + 0
(emit-bp #xC3 #x08E2F0)            ; stage 1 alpha: lerp(0, PREV.a, RASA) + 0
(emit-tex-quad 0 0 10 10 100 #xFF8040FF #x3E000000 #x3E000000)
(emit (ppc-lwz 4 #x5014 22))       ; peek EFB (5, 5) -> FF121A16
(emit (ppc-stw 4 #x30 14))

(emit-bp #x64 (ash #x00100300 -5))  ; LOADTLUT0: MEM1 #x00100300
(emit-bp #x65 (logior (ash 1 10) 0)) ; LOADTLUT1: 1 line, slot 0
(emit-bp #x98 (logior (ash 1 10) 0)) ; TX_SETTLUT: RGB565 (fmt 1), slot 0
(emit-bp #x80 #x000000)
(emit-bp #x84 #x000000)
(emit-bp #x88 (logior (ash 8 20) (ash 7 10) 7)) ; TX_SETIMAGE0: CI4 (fmt 8), 8x8
(emit-bp #x94 (ash #x00100200 -5))  ; TX_SETIMAGE3: MEM1 #x00100200
(emit-bp #x30 7)
(emit-bp #x31 7)
(emit-bp #x00 #x000000)            ; GENMODE: numtev=0 (1 stage)
(emit-bp #x28 #x000040)
(emit-bp #xC0 #x08FFF8)
(emit-bp #xC1 #x08FFC0)
(emit-tex-quad 0 0 4 4 50 #xFFFFFFFF #x3D800000 #x3D800000) ; entry 0 (red)
(emit-tex-quad 4 0 8 4 50 #xFFFFFFFF #x3E400000 #x3D800000) ; entry 1 (green)
(emit (ppc-lwz 4 #x1004 22))       ; peek EFB (1, 1) -> FFFF0000
(emit (ppc-stw 4 #x34 14))
(emit (ppc-lwz 4 #x1014 22))       ; peek EFB (5, 1) -> FF00FF00
(emit (ppc-stw 4 #x38 14))

;; --- Stage 4: GX Z-Buffer, Scissor, Alpha-Compare, Blend, DL 0x40 & XFB ---
(emit-bp #x00 #x000000)            ; 1 TEV stage passing vertex color RASC/RASA
(emit-bp #x28 #x000000)
(emit-bp #xC0 #x08FFFA)
(emit-bp #xC1 #x08FFD0)

(emit-quad 0 0 12 12 50 #xFF0000FF)  ; near red quad (z=50)
(emit-quad 0 0 12 12 200 #x0000FFFF) ; far blue quad (z=200) -> rejected
(emit-bp #x20 #x15C15C)              ; scissor top=6, left=6
(emit-bp #x21 #x160160)              ; scissor bottom=10, right=10
(emit-quad 0 0 12 12 10 #x00FF00FF)  ; green quad (z=10) clipped to [6..10]x[6..10]
(emit-bp #x20 #x156156)              ; restore scissor [0..15]x[0..15]
(emit-bp #x21 #x165165)
(emit (ppc-lwz 4 #x4010 22))        ; peek EFB (4, 4) -> FFFF0000
(emit (ppc-stw 4 #x3C 14))
(emit (ppc-ori 23 22 #x8020))        ; r23 = EFB (8, 8) VA 0xC8008020 (unsigned low16)
(emit (ppc-lwz 4 0 23))              ; peek EFB (8, 8) -> FF00FF00
(emit (ppc-stw 4 #x40 14))

(emit-bp #xF3 #x3E0040)              ; ALPHACMP: op0=GEQUAL(6) ref0=0x40, AND, op1=ALWAYS(7)
(emit-quad 0 0 12 12 1 #x0000FF20)   ; low alpha 0x20 -> rejected (Late-Z keeps Z=50)
(emit (ppc-lwz 4 #x4010 22))        ; peek EFB (4, 4) -> FFFF0000
(emit (ppc-stw 4 #x44 14))
(emit-bp #x41 #x0004B9)              ; CMODE0: SRCALPHA/INVSRCALPHA blend
(emit-quad 0 0 6 6 40 #xFFFFFF80)    ; semi-transparent white over (4, 4) -> FFFF8080
(emit (ppc-lwz 4 #x4010 22))        ; peek EFB (4, 4) -> FFFF8080
(emit (ppc-stw 4 #x48 14))
(emit-bp #x41 #x000018)              ; restore CMODE0 (no blend)
(emit-bp #xF3 #x3F0000)              ; restore ALPHACMP (ALWAYS)

(emit-dl-call #x00110000 96)         ; call 32-byte-aligned yellow quad DL
(emit (ppc-lwz 4 #x2008 22))        ; peek EFB (2, 2) -> FFFFFF00
(emit (ppc-stw 4 #x4C 14))
(emit-bp #x49 #x000000)              ; x0=0, y0=0
(emit-bp #x4A #x003C0F)              ; 16x16 copy
(emit-bp #x4B #x010000)              ; dest 0x00200000 >> 5
(emit-bp #x4D #x000001)              ; stride 1 (32 bytes/row)
(emit-bp #x4E #x000100)              ; yscale 256 (1:1)
(emit-bp #x53 #x000000)              ; vertical filter identity
(emit-bp #x54 #x000000)
(emit-bp #x52 #x004000)              ; display/XFB copy, no clear
(emit (ppc-lis 15 #x8020))           ; r15 = XFB VA 0x80200000
(emit (ppc-lwz 4 0 15))              ; read YUYV word at (0,0)-(1,0) -> D210D292
(emit (ppc-stw 4 #x50 14))

;; Completion marker + spin
(emit-li32 4 #xB190D00E)
(emit (ppc-stw 4 #x54 14))
(emit #x48000000)                    ; b 0

;; Step unified live Broadway PPC32 guest until done marker is written
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 5000)
                   (/= (gc-read32 #x00005054) #xB190D00E))
        do (gc-step-one *cpu* 1)
           (when (>= *now* *next-event*)
             (run-events))
           (setq steps (+ steps 1)))
  (let ((zero-ok 1))
    (dotimes (i 8)
      (when (/= (gc-read32 (+ #x00005100 (ash i 2))) 0)
        (setq zero-ok 0)))
    (when (or (/= (gc-read32 #x000050FC) #xBBBBBBBB)
              (/= (gc-read32 #x00005120) #xBBBBBBBB))
      (setq zero-ok 0))
    (let ((t0 (gc-read32 #x00005014))
          (t1 (gc-read32 #x00005018)))
      (format t "stage1-cpu: cas=~A cr=~A/~A cnt=~D dcbz=~D tb_mono=~D s16=~A u8=~A~%"
              (hex (gc-read32 #x00005000) 8)
              (hex (gc-read32 #x00005004) 8)
              (hex (gc-read32 #x00005008) 8)
              (gc-read32 #x0000500C)
              zero-ok
              (if (> t1 t0) 1 0)
              (hex (gc-read32 #x00005208) 8)
              (hex (gc-read32 #x00005214) 8))
      (format t "stage2-io: exi_a=~A exi_b=~A si_rumble=~D si_pad=~A dsp=~A~%"
              (hex (gc-read32 #x00005020) 8)
              (hex (gc-read32 #x00005024) 8)
              (aref *si-rumble* 0)
              (hex (gc-read32 #x00005028) 8)
              (hex (gc-read32 #x0000502C) 8))
      (format t "stage3-gx-tex: tev2=~A ci4_e0=~A ci4_e1=~A~%"
              (hex (gc-read32 #x00005030) 8)
              (hex (gc-read32 #x00005034) 8)
              (hex (gc-read32 #x00005038) 8))
      (format t "stage4-gx-pipe: z44=~A s88=~A rej=~A bl=~A dl22=~A xfb=~A~%"
              (hex (gc-read32 #x0000503C) 8)
              (hex (gc-read32 #x00005040) 8)
              (hex (gc-read32 #x00005044) 8)
              (hex (gc-read32 #x00005048) 8)
              (hex (gc-read32 #x0000504C) 8)
              (hex (gc-read32 #x00005050) 8))
      (format t "done=~A unk=~D unmap=~D~%"
              (hex (gc-read32 #x00005054) 8)
              *io-unknown-count*
              *gc-unmapped*)
      (format t "batch190: done~%"))))
