;;;; wii_hle_ppc_grand_milestone_batch180.lisp - Wii/GC HLE/MLE Batch 180:
;;;;   Unified Live Broadway PPC32 Full-System Grand Milestone (Batches 176-179).
;;;;   Executes ONE live Broadway PPC32 guest program at VA 0x80004000 with
;;;;   real-mode 0x500 External Interrupt, 0x900 Decrementer, and 0xC00 System
;;;;   Call handlers:
;;;;     Stage 1: Wii lowmem globals (0x80000028 MEM1, 0x80003138 HWVER,
;;;;              0x80003140 IOS58), live sc/rfi (0xC00), and Paired-Singles
;;;;              SIMD vertex math (psq_l / ps_madd / psq_st).
;;;;     Stage 2: Live MSR.EE + DEC (0x900), 0x80 QUAD submission to WGP
;;;;              (0xCC008000), BP 0x48/0x45 PE_TOKEN + PE_FINISH (0x500 IRQs),
;;;;              direct EFB pixel lwz (0xC8005014), BP 0x52 EFB-to-XFB copy
;;;;              (0x80200000), and SI channel 0 read (0xCC006404).
;;;;     Stage 3: Live EXI0 Memory Card Slot A (ID, erase, program, readback),
;;;;              DSP ARAM DMA MEM1->ARAM->MEM1 with ARINT (0x500 IRQ), and
;;;;              Hollywood /dev/fs NAND lifecycle (create, open, write, seek,
;;;;              read, close) via IPC (0xCD000000/0xCD000004).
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
(defun ppc-xoris (ra rs imm)
  (logior (ash 27 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-andi-dot (ra rs imm)
  (logior (ash 28 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-cmpwi (ra simm)
  (logior (ash 11 26) (ash (logand ra 31) 16) (logand simm #xFFFF)))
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
(defun ppc-mfmsr (rd)
  (logior #x7C0000A6 (ash (logand rd 31) 21)))
(defun ppc-mtmsr (rs)
  (logior #x7C000124 (ash (logand rs 31) 21)))
(defun ppc-mtspr (spr rs)
  (logior #x7C0003A6
          (ash (logand rs 31) 21)
          (ash (logand spr 31) 16)
          (ash (logand (ash spr -5) 31) 11)))
(defun ppc-psq-l (frt d ra w i)
  (logior (ash 56 26) (ash (logand frt 31) 21) (ash (logand ra 31) 16)
          (ash (logand w 1) 15) (ash (logand i 7) 12) (logand d #xFFF)))
(defun ppc-psq-st (frs d ra w i)
  (logior (ash 60 26) (ash (logand frs 31) 21) (ash (logand ra 31) 16)
          (ash (logand w 1) 15) (ash (logand i 7) 12) (logand d #xFFF)))
(defun ppc-ps-madd (frt fra frc frb)
  (logior (ash 4 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash (logand frc 31) 6) (ash 29 1)))

(defparameter *asm-pc* 0)
(defun emit (word)
  (gc-write32 *asm-pc* (logand word #xFFFFFFFF))
  (setq *asm-pc* (+ *asm-pc* 4))
  nil)
(defun emit-li32 (rd val)
  (emit (ppc-lis rd (logand (ash val -16) #xFFFF)))
  (emit (ppc-ori rd rd (logand val #xFFFF))))
(defun emit-beq ()
  (let ((at *asm-pc*))
    (emit (logior (ash 16 26) (ash 12 21) (ash 2 16)))
    at))
(defun emit-blt-to (target)
  (let ((rel (logand (- target *asm-pc*) #xFFFC)))
    (emit (logior (ash 16 26) (ash 12 21) rel))))
(defun patch-bc (at target)
  (let ((old (gc-read32 at))
        (rel (logand (- target at) #xFFFC)))
    (gc-write32 at (logior (logand old #xFFFF0000) rel))
    nil))

(defun emit-bp (reg val)
  (emit (ppc-li 5 #x61))
  (emit (ppc-stb 5 0 18))
  (emit (ppc-lis 4 (logior (ash (logand reg #xFF) 8) (logand (ash val -16) #xFF))))
  (emit (ppc-ori 4 4 (logand val #xFFFF)))
  (emit (ppc-stw 4 0 18)))

(defun emit-vtx (x y z rgba)
  (emit (ppc-li 4 x))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 y))
  (emit (ppc-sth 4 0 18))
  (emit (ppc-li 4 z))
  (emit (ppc-sth 4 0 18))
  (emit-li32 4 rgba)
  (emit (ppc-stw 4 0 18)))

(defun emit-exi-wr (val cr)
  (emit-li32 4 val)
  (emit (ppc-stw 4 #x10 18))   ; EXI0_DATA
  (emit (ppc-li 4 cr))
  (emit (ppc-stw 4 #x0C 18)))  ; EXI0_CR

(defun emit-exi-rd4 ()
  (emit (ppc-li 4 #x31))       ; TSTART=1, DMA=0, RW=0 (read), TLEN=3 (4 bytes)
  (emit (ppc-stw 4 #x0C 18))   ; EXI0_CR
  (emit (ppc-lwz 4 #x10 18)))  ; EXI0_DATA

(defun emit-ipc-call ()
  (emit (ppc-stw 22 #x00 21))  ; HW_IPC_PPCMSG = PA 0x00400000
  (emit (ppc-li 4 #x01))       ; X1 = submit request
  (emit (ppc-stw 4 #x04 21))   ; HW_IPC_PPCCTRL = X1
  (emit (ppc-lwz 4 #x04 23))   ; read reply result at VA 0x80400004
  (emit (ppc-li 5 #x06))       ; W1C Y2 (bit 1) | Y1 (bit 2)
  (emit (ppc-stw 5 #x04 21)))  ; HW_IPC_PPCCTRL = Y2 | Y1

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
(exi-card-attach 0)

;; Zero result buffer (0x5000..0x50FF), data buffer (0x6000..0x60FF),
;; XFB header (0x200000..0x2003FF), ARAM DMA buffers (0x300000..0x3001FF),
;; and IPC/FS workspace (0x400000..0x4003FF).
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0)
  (gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 256)
  (gc-write32 (+ #x00200000 (ash i 2)) 0)
  (gc-write32 (+ #x00400000 (ash i 2)) 0))
(dotimes (i 128)
  (gc-write32 (+ #x00300000 (ash i 2)) 0))

;; Seed paired-singles vertex transform inputs at PA 0x6080 (unquantized f32 pairs):
;;   a = (2.0, 3.0), scale c = (4.0, 5.0), bias b = (1.5, 2.5)
;;   ps_madd = a * c + b = (9.5, 17.5) = (0x41180000, 0x418C0000)
(gc-write32 #x00006080 #x40000000) ; 2.0f
(gc-write32 #x00006084 #x40400000) ; 3.0f
(gc-write32 #x00006088 #x40800000) ; 4.0f
(gc-write32 #x0000608C #x40A00000) ; 5.0f
(gc-write32 #x00006090 #x3FC00000) ; 1.5f
(gc-write32 #x00006094 #x40200000) ; 2.5f

;; Pre-setup GX pipeline state (ortho, viewport, scissor, TEV, VAT/VCD)
(gc-write32 #x0C003000 #xFFFFFFFF)
(gc-write16 #x0C000002 #x0011) ; GPLinkEnable | GPReadEnable
(gc-write16 #x0C001008 #x0002) ; PE alpha read mode 2

;; Identity position matrix 0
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

;; Viewport: screen = (clip.x + 342 - 342, clip.y + 342 - 342, clip.z)
(xf-wgp1 #x101A #x3F800000)
(xf-wgp1 #x101B #x3F800000)
(xf-wgp1 #x101C #x3F800000)
(xf-wgp1 #x101D #x43AB0000)
(xf-wgp1 #x101E #x43AB0000)
(xf-wgp1 #x101F 0)

;; Color channel 0: unlit vertex color
(xf-wgp1 #x1009 1)
(xf-wgp1 #x100E 1)
(xf-wgp1 #x1010 1)

;; Scissor [0..15] x [0..15], offset (171, 171) -> (0, 0)
(bp-wgp #x59 #x02ACAB)
(bp-wgp #x20 #x156156)
(bp-wgp #x21 #x165165)

;; Genmode (1 TEV stage, no cull), PE_CONTROL, ZMODE, blend, alpha compare
(bp-wgp #x00 #x000000)
(bp-wgp #x43 #x000000)
(bp-wgp #x40 #x000017)
(bp-wgp #x41 #x000018)
(bp-wgp #xF3 #x3F0000)

;; TEV stage 0: pass-through RAS0 with identity swap table 0
(bp-wgp #x28 #x000000)
(bp-wgp #xF6 #x000004)
(bp-wgp #xF7 #x00000E)
(bp-wgp #xC0 #x08FFFA)
(bp-wgp #xC1 #x08FFD0)

;; VAT 0: pos XYZ s16 shift 0, col0 RGBA8; VCD_LO: pos=direct, col0=direct
(cp-wgp #x50 #x00002200)
(cp-wgp #x60 #x00000000)
(cp-wgp #x70 #x00014007)
(cp-wgp #x80 #x00000000)
(cp-wgp #x90 #x00000000)

;; Pre-clear EFB depth [0..15] x [0..15] to #x00FFFFFF
(dotimes (y 16)
  (dotimes (x 16)
    (gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; Seed SI channel 0 with A (south, bit 14) + B (west, bit 15) pressed and poll
(lib::ref-hid-set 0 (logior (ash 1 14) (ash 1 15)) 0 0 0 0 0 0)
(gc-write32 #x0C006430 #x80)
(si-poll-field)

;; Install real-mode 0xC00 System Call handler (uses r9, r10, r12)
(setq *asm-pc* #x00000C00)
(emit #x7D5A02A6)              ; mfspr r10, SRR0
(emit (ppc-li 12 #x5000))      ; r12 = result buffer PA 0x00005000
(emit (ppc-stw 10 #x10 12))    ; save sc_srr0 at +0x10
(emit (ppc-lwz 9 #x0C 12))     ; sc_cnt++ at +0x0C
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x0C 12))
(emit (ppc-xoris 3 3 #x1800))  ; xoris r3, r3, 0x1800
(emit #x4C000064)              ; rfi

;; Install real-mode 0x900 Decrementer handler (uses r9, r12)
(setq *asm-pc* #x00000900)
(emit (ppc-li 12 #x5000))      ; r12 = result buffer PA 0x00005000
(emit (ppc-lwz 9 #x20 12))     ; dec_cnt++ at +0x20
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x20 12))
(emit (ppc-lis 9 #x7FFF))
(emit (ppc-ori 9 9 #xFFFF))    ; disarm next DEC
(emit (ppc-mtspr 22 9))        ; mtspr DEC(22), r9
(emit #x4C000064)              ; rfi

;; Install real-mode 0x500 External Interrupt handler (uses r8..r12)
(setq *asm-pc* #x00000500)
(emit (ppc-li 12 #x5000))      ; r12 = result buffer PA 0x00005000
(emit (ppc-lis 11 #x0C00))
(emit (ppc-ori 11 11 #x3000))   ; r11 = PI regs PA 0x0C003000
(emit (ppc-lwz 10 #x00 11))     ; r10 = PI_INTSR

;; Check PE_TOKEN (bit 9 = 0x0200)
(emit (ppc-andi-dot 9 10 #x0200))
(let ((skip-tok (emit-beq)))
  (emit (ppc-lis 8 #x0C00))
  (emit (ppc-ori 8 8 #x1000))   ; r8 = PE regs PA 0x0C001000
  (emit (ppc-lhz 9 #x0E 8))     ; r9 = PE_TOKEN (0x0C00100E)
  (emit (ppc-stw 9 #x28 12))    ; save pe_tok_val at +0x28
  (emit (ppc-li 9 #x0007))      ; W1C token status (bit 2), keep enables
  (emit (ppc-sth 9 #x0A 8))     ; write PE_INTRCTL
  (emit (ppc-lwz 9 #x24 12))    ; pe_tok_cnt++ at +0x24
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #x24 12))
  (patch-bc skip-tok *asm-pc*))

;; Check PE_FINISH (bit 10 = 0x0400)
(emit (ppc-andi-dot 9 10 #x0400))
(let ((skip-fin (emit-beq)))
  (emit (ppc-lis 8 #x0C00))
  (emit (ppc-ori 8 8 #x1000))   ; r8 = PE regs PA 0x0C001000
  (emit (ppc-li 9 #x000B))      ; W1C finish status (bit 3), keep enables
  (emit (ppc-sth 9 #x0A 8))     ; write PE_INTRCTL
  (emit (ppc-lwz 9 #x2C 12))    ; pe_fin_cnt++ at +0x2C
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #x2C 12))
  (patch-bc skip-fin *asm-pc*))

;; Check DSP interrupt (PI bit 6 = 0x0040)
(emit (ppc-andi-dot 9 10 #x0040))
(let ((skip-dsp (emit-beq)))
  (emit (ppc-lis 8 #x0C00))
  (emit (ppc-ori 8 8 #x5000))   ; r8 = DSP regs PA 0x0C005000
  (emit (ppc-lhz 9 #x0A 8))     ; r9 = DSP_CSR
  (emit (ppc-andi-dot 9 9 #x0020)) ; ARINT (bit 5)?
  (let ((skip-ar (emit-beq)))
    (emit (ppc-li 9 #x0060))    ; W1C ARINT (bit 5) | keep ARINTMSK (bit 6)
    (emit (ppc-sth 9 #x0A 8))   ; write DSP_CSR
    (emit (ppc-lwz 9 #x48 12))  ; arint_cnt++ at +0x48
    (emit (ppc-addi 9 9 1))
    (emit (ppc-stw 9 #x48 12))
    (patch-bc skip-ar *asm-pc*))
  (patch-bc skip-dsp *asm-pc*))

(emit #x4C000064)              ; rfi

;; Assemble unified live Broadway PPC32 guest program at VA 0x80004000
(let ((sc-ret-va 0))
  (setq *asm-pc* #x00004000)
  (emit-li32 14 #x80005000)       ; r14 = result buffer VA 0x80005000
  (emit-li32 15 #x80006000)       ; r15 = paired-singles input VA 0x80006000
  (emit-li32 16 #x80000000)       ; r16 = lowmem base VA 0x80000000

  ;; ==========================================================================
  ;; Stage 1: Lowmem + sc/rfi (0xC00) + Paired-Singles SIMD (psq_l/ps_madd)
  ;; ==========================================================================
  (emit (ppc-lwz 4 #x0028 16))    ; MEM1 size (0x01800000)
  (emit (ppc-stw 4 #x00 14))
  (emit (ppc-lwz 4 #x3138 16))    ; Hollywood version (0x00000021)
  (emit (ppc-stw 4 #x04 14))
  (emit (ppc-lwz 4 #x3140 16))    ; IOS version (0x003A1920)
  (emit (ppc-stw 4 #x08 14))

  ;; Live PPC32 sc (0xC00) + rfi
  (emit (ppc-li 3 #x5678))
  (emit #x44000002)               ; sc
  (setq sc-ret-va (logior #x80000000 *asm-pc*))
  (emit (ppc-stw 3 #x14 14))      ; save transformed r3 (0x18005678)

  ;; Enable HID2.LSQE + HID2.PSE (0xA0000000) and MSR.FP (0x2000)
  (emit (ppc-lis 4 #xA000))
  (emit (ppc-mtspr 920 4))        ; mtspr HID2, r4
  (emit (ppc-mfmsr 4))
  (emit (ppc-ori 4 4 #x2000))     ; MSR.FP = 1
  (emit (ppc-mtmsr 4))

  ;; Paired-singles vertex transform: f4 = f1 * f3 + f2 = (9.5, 17.5)
  (emit (ppc-psq-l 1 #x80 15 0 0))
  (emit (ppc-psq-l 3 #x88 15 0 0))
  (emit (ppc-psq-l 2 #x90 15 0 0))
  (emit (ppc-ps-madd 4 1 3 2))
  (emit (ppc-psq-st 4 #x18 14 0 0)) ; save (41180000, 418C0000) at +0x18..+0x1C

  ;; ==========================================================================
  ;; Stage 2: GX WGP Draw + EFB Peek + XFB Copy + PE/DEC IRQs + SI
  ;; ==========================================================================
  (emit-li32 18 #xCC008000)       ; r18 = GX WGP VA 0xCC008000
  (emit-li32 19 #xCC001000)       ; r19 = PE regs VA 0xCC001000
  (emit-li32 20 #xCC003000)       ; r20 = PI regs VA 0xCC003000
  (emit-li32 21 #xCC006400)       ; r21 = SI regs VA 0xCC006400
  (emit-li32 22 #xC8005014)       ; r22 = EFB pixel (5, 5) uncached VA 0xC8005014
  (emit-li32 23 #x80200000)       ; r23 = XFB VA 0x80200000

  ;; Unmask PE_INTRCTL (0x000F), PI_INTMR (PE_TOKEN|PE_FINISH|DSP = 0x0640),
  ;; enable MSR.EE (0x8000), and arm DEC = 40
  (emit (ppc-li 4 #x000F))
  (emit (ppc-sth 4 #x0A 19))      ; PE_INTRCTL = 0x000F
  (emit (ppc-li 4 #x0640))
  (emit (ppc-stw 4 #x04 20))      ; PI_INTMR = PE_TOKEN | PE_FINISH | DSP
  (emit (ppc-mfmsr 4))
  (emit (ppc-ori 4 4 #x8000))     ; MSR.EE = 1
  (emit (ppc-mtmsr 4))
  (emit (ppc-li 4 40))
  (emit (ppc-mtspr 22 4))         ; mtdec 40

  ;; Submit live 0x80 QUAD (#x4080C0FF at [0..10]x[0..10], z=50) to WGP
  (emit (ppc-li 4 #x80))
  (emit (ppc-stb 4 0 18))         ; GX_QUADS
  (emit (ppc-li 4 4))
  (emit (ppc-sth 4 0 18))         ; 4 vertices
  (emit-vtx 0  0  50 #x4080C0FF)
  (emit-vtx 10 0  50 #x4080C0FF)
  (emit-vtx 10 10 50 #x4080C0FF)
  (emit-vtx 0  10 50 #x4080C0FF)

  ;; Emit BP 0x48 (PE_TOKEN_INT_ID = 0x1800) and BP 0x45 (PE_DONE)
  (emit-bp #x48 #x001800)
  (emit-bp #x45 #x000000)

  ;; Direct lwz EFB pixel (5, 5) from 0xC8005014 -> FF4080C0
  (emit (ppc-lwz 4 0 22))
  (emit (ppc-stw 4 #x30 14))

  ;; Trigger BP 0x52 EFB-to-XFB copy to MEM1 0x00200000 and read YUYV word
  (emit-bp #x49 #x000000)         ; src (x0=0, y0=0)
  (emit-bp #x4A #x003C0F)         ; w-1=15, h-1=15
  (emit-bp #x4B #x010000)         ; dest=0x00200000 >> 5
  (emit-bp #x4D #x000001)         ; stride=1 (32 bytes/row)
  (emit-bp #x4E #x000000)         ; yscale=0 (1:1)
  (emit-bp #x52 #x004000)         ; copy to XFB (bit 14 = 1)
  (emit (ppc-lwz 4 0 23))         ; read YUYV word from 0x80200000
  (emit (ppc-stw 4 #x34 14))

  ;; Read SI channel 0 status (SIC0INBUFH at 0xCC006404)
  (emit (ppc-lwz 4 #x04 21))
  (emit (ppc-stw 4 #x38 14))

  ;; ==========================================================================
  ;; Stage 3: EXI MemCard + DSP ARAM DMA (ARINT IRQ) + /dev/fs NAND Lifecycle
  ;; ==========================================================================
  (emit-li32 18 #xCC006800)       ; r18 = EXI0 regs VA 0xCC006800
  (emit-li32 19 #xCC005000)       ; r19 = DSP regs VA 0xCC005000
  (emit-li32 21 #xCD000000)       ; r21 = Hollywood IPC regs VA 0xCD000000
  (emit-li32 22 #x00400000)       ; r22 = IPC req block PA 0x00400000
  (emit-li32 23 #x80400000)       ; r23 = IPC req block VA 0x80400000
  (emit-li32 26 #x80300000)       ; r26 = MEM1 ARAM DMA buf VA 0x80300000

  ;; 3a. EXI0 Card ID (0x00 -> 0x00000004)
  (emit (ppc-li 4 #x0080))
  (emit (ppc-stw 4 #x00 18))
  (emit-exi-wr #x00000000 #x15)
  (emit-exi-rd4)
  (emit (ppc-stw 4 #x3C 14))      ; save exi_id at +0x3C
  (emit (ppc-li 4 #x0008))
  (emit (ppc-stw 4 #x00 18))

  ;; Erase sector 0 (0xF1 0x00 0x00)
  (emit (ppc-li 4 #x0080))
  (emit (ppc-stw 4 #x00 18))
  (emit-exi-wr #xF1000000 #x25)
  (emit (ppc-li 4 #x0008))
  (emit (ppc-stw 4 #x00 18))

  ;; Program 4 bytes (#xCAFE1800) to sector 0
  (emit (ppc-li 4 #x0080))
  (emit (ppc-stw 4 #x00 18))
  (emit-exi-wr #xF2000000 #x05)
  (emit-exi-wr #x00000000 #x35)
  (emit-exi-wr #xCAFE1800 #x35)
  (emit (ppc-li 4 #x0008))
  (emit (ppc-stw 4 #x00 18))

  ;; Read back 4 bytes from sector 0
  (emit (ppc-li 4 #x0080))
  (emit (ppc-stw 4 #x00 18))
  (emit-exi-wr #x52000000 #x05)
  (emit-exi-wr #x00000000 #x35)
  (emit-exi-rd4)
  (emit (ppc-stw 4 #x40 14))      ; save exi_read at +0x40
  (emit (ppc-li 4 #x0008))
  (emit (ppc-stw 4 #x00 18))

  ;; 3b. DSP ARAM DMA round-trip (#x1800BEEF) with ARINT 0x500 IRQ
  (emit (ppc-li 4 #x0040))
  (emit (ppc-sth 4 #x0A 19))      ; DSP_CSR = ARINTMSK

  (emit-li32 4 #x1800BEEF)
  (emit (ppc-stw 4 #x00 26))

  ;; DMA 1: MEM1 0x00300000 -> ARAM 0x00000000, 32 bytes
  (emit (ppc-li 4 #x0030))
  (emit (ppc-sth 4 #x20 19))
  (emit (ppc-li 4 #x0000))
  (emit (ppc-sth 4 #x22 19))
  (emit (ppc-sth 4 #x24 19))
  (emit (ppc-sth 4 #x26 19))
  (emit (ppc-sth 4 #x28 19))      ; dir=0: MEM1->ARAM
  (emit (ppc-li 4 #x0020))
  (emit (ppc-sth 4 #x2A 19))      ; 32 bytes, start DMA

  (let ((wait1 *asm-pc*))
    (emit (ppc-lwz 4 #x48 14))
    (emit (ppc-cmpwi 4 1))
    (emit-blt-to wait1))

  ;; DMA 2: ARAM 0x00000000 -> MEM1 0x00300100, 32 bytes
  (emit (ppc-li 4 #x0030))
  (emit (ppc-sth 4 #x20 19))
  (emit (ppc-li 4 #x0100))
  (emit (ppc-sth 4 #x22 19))
  (emit (ppc-li 4 #x0000))
  (emit (ppc-sth 4 #x24 19))
  (emit (ppc-sth 4 #x26 19))
  (emit (ppc-li 4 #x8000))
  (emit (ppc-sth 4 #x28 19))      ; dir=1: ARAM->MEM1
  (emit (ppc-li 4 #x0020))
  (emit (ppc-sth 4 #x2A 19))      ; 32 bytes, start DMA

  (let ((wait2 *asm-pc*))
    (emit (ppc-lwz 4 #x48 14))
    (emit (ppc-cmpwi 4 2))
    (emit-blt-to wait2))

  (emit (ppc-lwz 4 #x100 26))
  (emit (ppc-stw 4 #x4C 14))      ; save aram_word at +0x4C

  ;; 3c. Hollywood /dev/fs NAND lifecycle (#x57494930 = "WII0")
  (emit-li32 4 #x2F646576)        ; "/dev"
  (emit (ppc-stw 4 #x100 23))
  (emit-li32 4 #x2F667300)        ; "/fs\0"
  (emit (ppc-stw 4 #x104 23))

  (emit-li32 4 #x2F746D70)        ; "/tmp"
  (emit (ppc-stw 4 #x120 23))
  (emit-li32 4 #x2F623138)        ; "/b18"
  (emit (ppc-stw 4 #x124 23))
  (emit-li32 4 #x302E6269)        ; "0.bi"
  (emit (ppc-stw 4 #x128 23))
  (emit-li32 4 #x6E000000)        ; "n\0\0\0"
  (emit (ppc-stw 4 #x12C 23))

  ;; FSAttr path at +0x06 ("/tmp/b180.bin\0")
  (emit (ppc-li 4 #x2F74)) (emit (ppc-sth 4 #x206 23))
  (emit (ppc-li 4 #x6D70)) (emit (ppc-sth 4 #x208 23))
  (emit (ppc-li 4 #x2F62)) (emit (ppc-sth 4 #x20A 23))
  (emit (ppc-li 4 #x3138)) (emit (ppc-sth 4 #x20C 23))
  (emit (ppc-li 4 #x302E)) (emit (ppc-sth 4 #x20E 23))
  (emit (ppc-li 4 #x6269)) (emit (ppc-sth 4 #x210 23))
  (emit (ppc-li 4 #x6E00)) (emit (ppc-sth 4 #x212 23))
  (emit (ppc-li 4 3))
  (emit (ppc-stb 4 #x246 23))
  (emit (ppc-stb 4 #x247 23))
  (emit (ppc-stb 4 #x248 23))

  ;; Write payload #x57494930 ("WII0") at 0x80400300
  (emit-li32 4 #x57494930)
  (emit (ppc-stw 4 #x300 23))

  ;; IOS_Open("/dev/fs", 0) -> r24 = fs-fd
  (emit (ppc-li 4 1))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-li 4 0))
  (emit (ppc-stw 4 #x08 23))
  (emit-li32 4 #x00400100)
  (emit (ppc-stw 4 #x0C 23))
  (emit (ppc-li 4 0))
  (emit (ppc-stw 4 #x10 23))
  (emit-ipc-call)
  (emit (ppc-addi 24 4 0))

  ;; ISFS_CreateFile("/tmp/b180.bin")
  (emit (ppc-li 4 6))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-stw 24 #x08 23))
  (emit (ppc-li 4 #x09))
  (emit (ppc-stw 4 #x0C 23))
  (emit-li32 4 #x00400200)
  (emit (ppc-stw 4 #x10 23))
  (emit (ppc-li 4 76))
  (emit (ppc-stw 4 #x14 23))
  (emit (ppc-li 4 0))
  (emit (ppc-stw 4 #x18 23))
  (emit (ppc-stw 4 #x1C 23))
  (emit-ipc-call)
  (emit (ppc-stw 4 #x50 14))      ; save fs_create at +0x50

  ;; IOS_Open("/tmp/b180.bin", 3) -> r25 = file-fd
  (emit (ppc-li 4 1))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-li 4 0))
  (emit (ppc-stw 4 #x08 23))
  (emit-li32 4 #x00400120)
  (emit (ppc-stw 4 #x0C 23))
  (emit (ppc-li 4 3))
  (emit (ppc-stw 4 #x10 23))
  (emit-ipc-call)
  (emit (ppc-addi 25 4 0))

  ;; IOS_Write(file-fd, 0x00400300, 4)
  (emit (ppc-li 4 4))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-stw 25 #x08 23))
  (emit-li32 4 #x00400300)
  (emit (ppc-stw 4 #x0C 23))
  (emit (ppc-li 4 4))
  (emit (ppc-stw 4 #x10 23))
  (emit-ipc-call)
  (emit (ppc-stw 4 #x54 14))      ; save fs_write at +0x54

  ;; IOS_Seek(file-fd, 0, 0)
  (emit (ppc-li 4 5))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-stw 25 #x08 23))
  (emit (ppc-li 4 0))
  (emit (ppc-stw 4 #x0C 23))
  (emit (ppc-stw 4 #x10 23))
  (emit-ipc-call)
  (emit (ppc-stw 4 #x58 14))      ; save fs_seek at +0x58

  ;; IOS_Read(file-fd, 0x00400320, 4)
  (emit (ppc-li 4 3))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-stw 25 #x08 23))
  (emit-li32 4 #x00400320)
  (emit (ppc-stw 4 #x0C 23))
  (emit (ppc-li 4 4))
  (emit (ppc-stw 4 #x10 23))
  (emit-ipc-call)
  (emit (ppc-stw 4 #x5C 14))      ; save fs_read at +0x5C

  ;; IOS_Close(file-fd) and IOS_Close(fs-fd)
  (emit (ppc-li 4 2))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-stw 25 #x08 23))
  (emit-ipc-call)
  (emit (ppc-stw 4 #x60 14))      ; save fs_close at +0x60

  (emit (ppc-li 4 2))
  (emit (ppc-stw 4 #x00 23))
  (emit (ppc-stw 24 #x08 23))
  (emit-ipc-call)

  ;; Read back payload from VA 0x80400320
  (emit (ppc-lwz 4 #x320 23))
  (emit (ppc-stw 4 #x64 14))      ; save fs_data at +0x64

  ;; Completion marker + spin
  (emit-li32 4 #xB180D00E)
  (emit (ppc-stw 4 #x68 14))
  (emit #x48000000)               ; b 0

  ;; Step live Broadway PPC32 with take-interrupt + run-events until done and DEC fired
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 2500)
                     (or (/= (gc-read32 #x00005068) #xB180D00E)
                         (= (gc-read32 #x00005020) 0)))
          do (if (= (take-interrupt *cpu*) 0)
                 (gc-step-one *cpu* 1)
                 (setq *now* (+ *now* 1)))
             (when (>= *now* *next-event*)
               (run-events))
             (setq steps (+ steps 1)))
    (let ((xfb (gc-read32 #x00005034)))
      (format t "stage1: mem1=~A hwver=~A ios=~A sc=~D srr0-ok=~D r3=~A ps=~A/~A~%"
              (hex (gc-read32 #x00005000) 8)
              (hex (gc-read32 #x00005004) 8)
              (hex (gc-read32 #x00005008) 8)
              (gc-read32 #x0000500C)
              (if (= (gc-read32 #x00005010) sc-ret-va) 1 0)
              (hex (gc-read32 #x00005014) 8)
              (hex (gc-read32 #x00005018) 8)
              (hex (gc-read32 #x0000501C) 8))
      (format t "stage2: dec=~D pe-tok=~D tok=~A pe-fin=~D efb=~A xfb-nz=~D si=~A~%"
              (gc-read32 #x00005020)
              (gc-read32 #x00005024)
              (hex (gc-read32 #x00005028) 8)
              (gc-read32 #x0000502C)
              (hex (gc-read32 #x00005030) 8)
              (if (/= xfb 0) 1 0)
              (hex (gc-read32 #x00005038) 8))
      (format t "stage3: exi=~A/~A arint=~D aram=~A fs=~D/~D/~D/~D/~D:~A~%"
              (hex (gc-read32 #x0000503C) 8)
              (hex (gc-read32 #x00005040) 8)
              (gc-read32 #x00005048)
              (hex (gc-read32 #x0000504C) 8)
              (gc-read32 #x00005050)
              (gc-read32 #x00005054)
              (gc-read32 #x00005058)
              (gc-read32 #x0000505C)
              (gc-read32 #x00005060)
              (hex (gc-read32 #x00005064) 8))
      (format t "done=~A unk=~D unmap=~D~%"
              (hex (gc-read32 #x00005068) 8)
              *io-unknown-count*
              *gc-unmapped*)
      (format t "batch180: done~%"))))
