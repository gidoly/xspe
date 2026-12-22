;;;; wii_lle_live_broadway_full_subsystems_grand_milestone_batch235.lisp - Wii LLE Batch 235:
;;;; Unified Live Dual-CPU Starlet ARM926EJ-S + Broadway PPC32 Full-Subsystems
;;;; Grand Milestone combining Batches 231-234:
;;;;   1. Paired-Singles (HID2=A0000000h, MSR.FP=1), GQR1 (u8) / GQR2 (s16, scale=2),
;;;;      FP64 (fmul/fmadd/fctiwz/stfiwx), 32-byte dcbz, lwarx/stwcx.
;;;;   2. Peripherals: DSP/ARAM DMA roundtrip (MEM1->ARAM->MEM1), AI, SI, EXI ch0.
;;;;   3. Live GX triangle render via WGP (CC008000h), EFB->XFB YUYV copy (00100000h),
;;;;      PE_TOKEN (0235h) / PE_FINISH, PI_INTSR, CP_SR, VI (DCR/TFBL).
;;;;   4. Starlet SRAM IRQ handler (no BL) + Hollywood IPC ACK (A5A50235h) +
;;;;      full on-CPU verification stamping verify = 600D0235h.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun write-ppc-words (pa words)
  (let ((a pa))
    (dolist (w words)
      (sys.gc::gc-write32 a w)
      (setq a (+ a 4)))))

(defun mem1-read32-le (pa)
  (logior (sys.gc::gc-read8 pa)
          (ash (sys.gc::gc-read8 (+ pa 1)) 8)
          (ash (sys.gc::gc-read8 (+ pa 2)) 16)
          (ash (sys.gc::gc-read8 (+ pa 3)) 24)))

(defun gx-bp-insns (reg val)
  (let ((hi (logior (ash (logand reg #xFF) 8) (logand (ash val -16) #xFF)))
        (lo (logand val #xFFFF)))
    `((li 4 #x61) (stb 4 0 18)
      (lis 4 ,hi) (ori 4 4 ,lo) (stw 4 0 18))))

(defun gx-xf-insns (addr val)
  (let ((hi (logand (ash val -16) #xFFFF))
        (lo (logand val #xFFFF)))
    `((li 4 #x10) (stb 4 0 18)
      (li 4 0) (sth 4 0 18)
      (li 4 ,(logand addr #xFFFF)) (sth 4 0 18)
      (lis 4 ,hi) (ori 4 4 ,lo) (stw 4 0 18))))

(defun gx-cp-insns (reg val)
  (let ((hi (logand (ash val -16) #xFFFF))
        (lo (logand val #xFFFF)))
    `((li 4 #x08) (stb 4 0 18)
      (li 4 ,(logand reg #xFF)) (stb 4 0 18)
      (lis 4 ,hi) (ori 4 4 ,lo) (stw 4 0 18))))

(defun gx-vtx-r20-insns (x y z)
  `((li 4 ,x) (sth 4 0 18)
    (li 4 ,y) (sth 4 0 18)
    (li 4 ,z) (sth 4 0 18)
    (stw 20 0 18)))

;;; Shared MEM1 layout:
;;;   IPC mailbox      (PA 00004000h, EA 80004000h):
;;;     +00h: ack_status (A5A50235h LE from Starlet IRQ handler)
;;;     +04h: ipc_done   (00000001h LE from Broadway IRQ handler)
;;;     +08h: status_irq (A5A50235h LE copied by Broadway IRQ handler)
;;;     +0Ch: verify     (BE: 600D0235h pass / DEAD0235h fail)
;;;
;;;   PS/GQR/FP64 buf  (PA 00005000h, EA 80005000h):
;;;     +00h..+23h: PS/GQR inputs (f1, f2, f3, f_q1, q2_s16)
;;;     +28h..+3Fh: FP64 inputs (d1=3.5, d2=-2.25, d3=10.0)
;;;     +40h..+47h: ps_add f1, f2         = 40900000 BFC00000
;;;     +48h..+4Fh: ps_madd f1, f2, f3    = 41680000 41200000
;;;     +50h..+51h: GQR1 u8 raw bytes     = 0C C8
;;;     +58h..+5Fh: GQR1 u8 round-trip    = 41400000 43480000
;;;     +60h..+67h: GQR2 s16 scale=2 load = 40200000 C0400000
;;;     +68h..+6Fh: fmadd d1, d2, d3      = 40010000 00000000
;;;     +70h..+73h: fctiwz(fmul(d1, d2))  = FFFFFFF9
;;;
;;;   dcbz/resv buf    (PA 00005100h, EA 80005100h):
;;;     +00h..+1Fh: 32-byte line pre-filled DEADBEEFh, zeroed by dcbz
;;;     +20h..+23h: atomic word 12340000h -> lwarx/addi 7/stwcx. -> 12340007h
;;;     +24h..+27h: first stwcx. CR       = 20000000h (CR0.EQ=1)
;;;     +28h..+2Bh: second stwcx. CR      = 00000000h (CR0.EQ=0)
;;;
;;;   ARAM DMA buf     (PA 00005200h src, 00005240h dst, 32 bytes)
;;;   Periphs + GX buf (PA 00005300h, EA 80005300h):
;;;     +00h: AR_SIZE|AR_MODE = 00630001h   +20h: VI_DCR         = 00000005h
;;;     +04h: AI_AICR         = 00000052h   +24h: PE_SR (set)    = 0000000Fh
;;;     +08h: AI_AIVR         = 0000AB12h   +28h: PE_TOKEN       = 00000235h
;;;     +0Ch: SI_POLL         = 00F70200h   +2Ch: PE_SR (clr)    = 00000003h
;;;     +10h: EXI0_CSR        = 00000040h   +30h: PI_INTSR&0600h = 00000600h
;;;     +14h: EXI0_MAR        = 00002000h   +34h: CP_SR          = 0000000Ch
;;;     +18h: EXI0_LENGTH     = 00000080h   +38h: EFB (5,5)      = FF2080E0h
;;;     +1Ch: VI_TFBL         = 00100000h   +3Ch: XFB @00100000h = 6FB86F4Fh

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared MEM1 regions and XFB target.
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (* i 4)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005000 (* i 4)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005100 (* i 4)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005200 (* i 4)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005300 (* i 4)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00100000 (* i 4)) 0))

;; Seed PS/GQR inputs and FP64 inputs in MEM1 (big-endian).
(write-ppc-words #x00005000
                 '(#x3FC00000 #x40200000   ; f1      = (1.5f, 2.5f)
                   #x40400000 #xC0800000   ; f2      = (3.0f, -4.0f)
                   #x41200000 #x41A00000   ; f3      = (10.0f, 20.0f)
                   #x41400000 #x43480000   ; f_q1_in = (12.0f, 200.0f)
                   #x000AFFF4 #x00000000   ; q2_s16  = (10, -12)
                   #x400C0000 #x00000000   ; d1      = 3.5
                   #xC0020000 #x00000000   ; d2      = -2.25
                   #x40240000 #x00000000)) ; d3      = 10.0

;; Pre-fill 32-byte dcbz cache line with DEADBEEFh and seed atomic word.
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00005100 (* i 4)) #xDEADBEEF))
(sys.gc::gc-write32 #x00005120 #x12340000)

;; Seed 32-byte ARAM DMA test pattern at PA 00005200h (big-endian).
(write-ppc-words #x00005200
                 '(#x11223344 #x55667788 #x99AABBCC #xDDEEFF00
                   #xCAFEBABE #x01234567 #x89ABCDEF #xA5A50235))

;; Enable GX CP linked FIFO and PE alpha read mode 2; clear EFB [0..15]x[0..15].
(sys.gc::gc-write16 #x0C000002 #x0011)
(sys.gc::gc-write16 #x0C001008 #x0002)
(dotimes (y 16)
  (dotimes (x 16)
    (sys.gc::gc-write32 (+ #x08000000 (* y 4096) (* x 4)) #x00000000)
    (sys.gc::gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; Clear pending Starlet/PI IRQs and hold Broadway in reset until Starlet enables IPC.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Starlet SRAM vectors (000h..01Ch), straight-line IRQ handler (080h..0B0h), main (200h..244h).
(starlet-sram-write32 #x000 #xEA00007E) ; 000: Reset -> main (200h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; 004: UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; 008: SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; 010: DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-sram-write32 #x018 #xEA000018) ; 018: IRQ -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; 01C: FIQ -> B .

;; IRQ handler (080h): straight-line, NO BL so LR_irq is never clobbered.
(starlet-sram-write32 #x080 #xE59FA024) ; 080: LDR R10, =0D800000h (0ACh)
(starlet-sram-write32 #x084 #xE59A8000) ; 084: LDR R8, [R10, #0x00] ; HW_IPC_PPCMSG
(starlet-sram-write32 #x088 #xE59F2020) ; 088: LDR R2, =A5A50235h (0B0h)
(starlet-sram-write32 #x08C #xE5882000) ; 08C: STR R2, [R8, #0x00] ; ack_status
(starlet-sram-write32 #x090 #xE58A8008) ; 090: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x094 #xE3A04015) ; 094: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x098 #xE58A400C) ; 098: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x09C #xE3A04101) ; 09C: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0A0 #xE58A4038) ; 0A0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0A4 #xE25EF004) ; 0A4: SUBS PC, LR, #4
(starlet-sram-write32 #x0A8 #xE1A00000) ; 0A8: NOP
(starlet-sram-write32 #x0AC #x0D800000) ; 0AC: LIT hw_base
(starlet-sram-write32 #x0B0 #xA5A50235) ; 0B0: LIT ack_status

;; Main entry (200h..244h): disable Boot0, enable IPC IRQ, release Broadway, WFI.
(starlet-sram-write32 #x200 #xE59F0038) ; 200: LDR R0, =0D800000h (240h)
(starlet-sram-write32 #x204 #xE3A02A01) ; 204: MOV R2, #0x1000
(starlet-sram-write32 #x208 #xE580218C) ; 208: STR R2, [R0, #0x18C] ; HW_BOOT0
(starlet-sram-write32 #x20C #xE59FD030) ; 20C: LDR SP, =FFFF0E00h (244h)
(starlet-sram-write32 #x210 #xE3A02010) ; 210: MOV R2, #0x10 ; IY1
(starlet-sram-write32 #x214 #xE580200C) ; 214: STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x218 #xE3A02101) ; 218: MOV R2, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x21C #xE580203C) ; 21C: STR R2, [R0, #0x3C] ; HW_ARMIRQMASK
(starlet-sram-write32 #x220 #xE3E02000) ; 220: MVN R2, #0 ; FFFFFFFFh
(starlet-sram-write32 #x224 #xE5802194) ; 224: STR R2, [R0, #0x194] ; HW_RESETS (release Broadway)
(starlet-sram-write32 #x228 #xE321F053) ; 228: MSR CPSR_c, #0x53 (SVC, I=0, F=1)
(starlet-sram-write32 #x22C #xE3A02000) ; 22C: MOV R2, #0
(starlet-sram-write32 #x230 #xEE072F90) ; 230: MCR p15, 0, R2, c7, c0, 4 ; WFI
(starlet-sram-write32 #x234 #xEAFFFFFC) ; 234: B wfi_loop (22Ch)
(starlet-sram-write32 #x240 #x0D800000) ; 240: LIT hw_base
(starlet-sram-write32 #x244 #xFFFF0E00) ; 244: LIT sp_top

;; 2. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (00004000h)
    (li 8 #x00)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50235h
    (li 8 #x08) (stwbrx 12 11 8)         ; status_irq = A5A50235h
    (li 9 1)
    (li 8 #x04) (stwbrx 9 11 8)          ; ipc_done = 1
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG.IPC
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; 3. Broadway main at physical 00010000h (EA 80010000h):
(let ((prog
       (append
        '(;; === 1. Paired-Singles, GQR1/GQR2, FP64, dcbz, lwarx/stwcx. ===
          ;; Enable MSR.FP (0x2000) and MSR.EE (0x8000)
          (mfmsr 4) (ori 4 4 #xA000) (mtmsr 4)
          ;; HID2 = LSQE|PSE (0xA0000000)
          (lis 4 #xA000) (mtspr 920 4)
          ;; GQR0 = 0 (float32), GQR1 = u8 scale=0, GQR2 = s16 scale=2
          (li 4 0) (mtspr 912 4)
          (lis 4 #x0004) (ori 4 4 #x0004) (mtspr 913 4)
          (lis 4 #x0207) (ori 4 4 #x0207) (mtspr 914 4)
          ;; r12 = PS/GQR/FP64 buffer EA (80005000h)
          (lis 12 #x8000) (ori 12 12 #x5000)
          (psq_l 1 #x00 12 0 0)           ; (1.5, 2.5)
          (psq_l 2 #x08 12 0 0)           ; (3.0, -4.0)
          (psq_l 3 #x10 12 0 0)           ; (10.0, 20.0)
          (ps_add 4 1 2) (psq_st 4 #x40 12 0 0)       ; (4.5, -1.5)
          (ps_madd 5 1 2 3) (psq_st 5 #x48 12 0 0)    ; (14.5, 10.0)
          ;; GQR1 u8 round-trip
          (psq_l 6 #x18 12 0 0)           ; (12.0, 200.0)
          (psq_st 6 #x50 12 0 1)          ; raw bytes 0C C8
          (psq_l 7 #x50 12 0 1)           ; dequantize -> (12.0, 200.0)
          (psq_st 7 #x58 12 0 0)
          ;; GQR2 s16 scale=2 load of (10, -12) -> (2.5, -3.0)
          (psq_l 8 #x20 12 0 2)
          (psq_st 8 #x60 12 0 0)
          ;; FP64 fmadd + fmul + fctiwz + stfiwx
          (lfd 1 #x28 12)                 ; d1 = 3.5
          (lfd 2 #x30 12)                 ; d2 = -2.25
          (lfd 3 #x38 12)                 ; d3 = 10.0
          (fmadd 4 1 2 3) (stfd 4 #x68 12) ; 2.125 = 40010000 00000000
          (fmul 5 1 2)                     ; -7.875
          (fctiwz 6 5)                     ; -7 = FFFFFFF9h
          (li 8 #x70) (stfiwx 6 12 8)
          ;; dcbz (32 bytes at 80005100h) + lwarx/stwcx. (at 80005120h)
          (lis 12 #x8000) (ori 12 12 #x5100)
          (dcbz 0 12)
          (addi 11 12 #x20)
          (lwarx 7 0 11) (addi 7 7 7)
          (stwcx. 7 0 11)                 ; succeeds: CR0.EQ=1
          (mfcr 15) (stw 15 #x24 12)      ; 20000000h
          (addi 7 7 1)
          (stwcx. 7 0 11)                 ; fails (unreserved): CR0.EQ=0
          (mfcr 16) (stw 16 #x28 12)      ; 00000000h
          ;; === 2. Peripherals: DSP/ARAM DMA, AI, SI, EXI ===
          (lis 11 #x8000) (ori 11 11 #x5300)
          ;; DSP/ARAM (CC005000h)
          (lis 12 #xCC00) (ori 12 12 #x5000)
          (li 4 #x0063) (sth 4 #x12 12)    ; AR_SIZE = 0063h
          (lhz 6 #x12 12) (lhz 7 #x16 12) ; AR_SIZE, AR_MODE (0001h)
          (slwi 6 6 16) (or 6 6 7)
          (stw 6 #x00 11)                  ; [5300h] = 00630001h
          ;; ARAM DMA #1: MEM1 (00005200h) -> ARAM (00000000h), 32 bytes
          (li 4 0) (sth 4 #x20 12)
          (li 4 #x5200) (sth 4 #x22 12)
          (li 4 0) (sth 4 #x24 12) (sth 4 #x26 12) (sth 4 #x28 12)
          (li 4 #x0020) (sth 4 #x2A 12)
          ;; ARAM DMA #2: ARAM (00000000h) -> MEM1 (00005240h), 32 bytes
          (li 4 0) (sth 4 #x20 12)
          (li 4 #x5240) (sth 4 #x22 12)
          (li 4 0) (sth 4 #x24 12) (sth 4 #x26 12)
          (ori 4 4 #x8000) (sth 4 #x28 12)
          (li 4 #x0020) (sth 4 #x2A 12)
          ;; AI (CC006C00h)
          (lis 12 #xCC00) (ori 12 12 #x6C00)
          (li 4 #x0052) (stw 4 #x00 12)    ; AICR
          (lwz 7 #x00 12) (stw 7 #x04 11)
          (li 4 0) (ori 4 4 #xAB12) (stw 4 #x04 12) ; AIVR
          (lwz 7 #x04 12) (stw 7 #x08 11)
          ;; SI (CC006400h)
          (lis 12 #xCC00) (ori 12 12 #x6400)
          (lis 4 #x00F7) (ori 4 4 #x0200) (stw 4 #x30 12) ; SIPOLL
          (lwz 7 #x30 12) (stw 7 #x0C 11)
          ;; EXI ch0 (CC006800h)
          (lis 12 #xCC00) (ori 12 12 #x6800)
          (li 4 #x0040) (stw 4 #x00 12) (lwz 7 #x00 12) (stw 7 #x10 11)
          (li 4 #x2000) (stw 4 #x04 12) (lwz 7 #x04 12) (stw 7 #x14 11)
          (li 4 #x0080) (stw 4 #x08 12) (lwz 7 #x08 12) (stw 7 #x18 11)
          ;; === 3. Live GX Triangle + EFB->XFB + PE_TOKEN/PE_FINISH + VI ===
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (li 4 #x0005) (sth 4 #x02 22)    ; VI_DCR = ENB | NIN
          (lis 4 #x0010) (stw 4 #x1C 22)   ; VI_TFBL = 00100000h
          (lwz 7 #x1C 22) (stw 7 #x1C 11)
          (lhz 7 #x02 22) (stw 7 #x20 11)
          ;; Clear PI_INTSR and enable PE_TOKEN/PE_FINISH in PE_SR
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (li 4 -1) (stw 4 0 3)
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (li 4 #x0003) (sth 4 #x0A 22)
          ;; Vertex color RGBA8 = 2080E0FFh in r20, WGP base in r18
          (lis 20 #x2080) (ori 20 20 #xE0FF)
          (lis 18 #xCC00) (ori 18 18 #x8000))
        ;; Identity position matrix 0 (XF 0..11) + pos mtx index 0
        (gx-xf-insns 0 #x3F800000)
        (gx-xf-insns 1 0) (gx-xf-insns 2 0) (gx-xf-insns 3 0)
        (gx-xf-insns 4 0) (gx-xf-insns 5 #x3F800000) (gx-xf-insns 6 0) (gx-xf-insns 7 0)
        (gx-xf-insns 8 0) (gx-xf-insns 9 0) (gx-xf-insns 10 #x3F800000) (gx-xf-insns 11 0)
        (gx-xf-insns #x1018 0)
        ;; Ortho projection
        (gx-xf-insns #x1020 #x3F800000) (gx-xf-insns #x1021 0)
        (gx-xf-insns #x1022 #x3F800000) (gx-xf-insns #x1023 0)
        (gx-xf-insns #x1024 #x3F800000) (gx-xf-insns #x1025 0)
        (gx-xf-insns #x1026 1)
        ;; Viewport
        (gx-xf-insns #x101A #x3F800000) (gx-xf-insns #x101B #x3F800000)
        (gx-xf-insns #x101C #x3F800000) (gx-xf-insns #x101D #x43AB0000)
        (gx-xf-insns #x101E #x43AB0000) (gx-xf-insns #x101F 0)
        ;; Color channel 0: unlit vertex color
        (gx-xf-insns #x1009 1) (gx-xf-insns #x100E 1) (gx-xf-insns #x1010 1)
        ;; BP scissor, genmode, PE_CONTROL, ZMODE, blend, alpha compare, TEV0
        (gx-bp-insns #x59 #x02ACAB)
        (gx-bp-insns #x20 #x156156)
        (gx-bp-insns #x21 #x165165)
        (gx-bp-insns #x00 #x000000)
        (gx-bp-insns #x43 #x000000)
        (gx-bp-insns #x40 #x000017)
        (gx-bp-insns #x41 #x000018)
        (gx-bp-insns #xF3 #x3F0000)
        (gx-bp-insns #x28 #x000000)
        (gx-bp-insns #xF6 #x000004)
        (gx-bp-insns #xF7 #x00000E)
        (gx-bp-insns #xC0 #x08FFFA)
        (gx-bp-insns #xC1 #x08FFD0)
        ;; CP VCD_LO/HI, VAT0 A/B/C (pos s16 XYZ, col0 RGBA8)
        (gx-cp-insns #x50 #x00002200)
        (gx-cp-insns #x60 #x00000000)
        (gx-cp-insns #x70 #x00014007)
        (gx-cp-insns #x80 #x00000000)
        (gx-cp-insns #x90 #x00000000)
        ;; Draw 0x90 TRIANGLES count=3: (0,0)-(15,0)-(0,15) at z=100 with color r20
        '((li 4 #x90) (stb 4 0 18)
          (li 4 3) (sth 4 0 18))
        (gx-vtx-r20-insns 0 0 100)
        (gx-vtx-r20-insns 15 0 100)
        (gx-vtx-r20-insns 0 15 100)
        ;; EFB-to-XFB copy (8x8 from (2,2)) into MEM1 PA 00100000h
        (gx-bp-insns #x49 #x000802)
        (gx-bp-insns #x4A #x001C07)
        (gx-bp-insns #x4B #x008000)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x004003)
        ;; Emit PE_TOKEN (BP 48h = 0235h) and PE_FINISH (BP 45h = 0002h)
        (gx-bp-insns #x48 #x000235)
        (gx-bp-insns #x45 #x000002)
        '(;; Read PE_SR, PE_TOKEN, PI_INTSR PE bits, W1C PE_SR, CP_SR, EFB, XFB
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x24 11)  ; PE_SR set (000Fh)
          (lhz 7 #x0E 22) (stw 7 #x28 11)  ; PE_TOKEN (0235h)
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (lwz 7 0 3) (andi. 7 7 #x0600)
          (stw 7 #x30 11)                  ; PI_INTSR & 0600h (0600h)
          (li 4 #x000F) (sth 4 #x0A 22)    ; W1C bits 2..3
          (lhz 7 #x0A 22) (stw 7 #x2C 11)  ; PE_SR clr (0003h)
          (lis 22 #xCC00)
          (lhz 7 #x00 22) (stw 7 #x34 11)  ; CP_SR (000Ch)
          (lis 22 #xC800)
          (lwz 21 #x5014 22) (stw 21 #x38 11) ; EFB (5,5) = FF2080E0h
          (lis 22 #x8010)
          (lwz 23 0 22) (stw 23 #x3C 11)   ; XFB @100000h = 6FB86F4Fh
          ;; === 4. Hollywood IPC Handshake + Full On-CPU Verification ===
          (li 4 -1) (stw 4 0 3)            ; clear PI_INTSR
          (li 4 #x4000) (stw 4 4 3)        ; PI_INTMR = +int-acr+
          (lis 3 #xCD00)
          (lis 4 #x4000) (stw 4 #x34 3)    ; HW_PPCIRQMASK = +hw-irq-ipc+
          (lis 5 #x8000) (ori 5 5 #x4000)  ; r5 = IPC mailbox EA
          (lis 6 #x0000) (ori 6 6 #x4000)
          (stw 6 0 3)                      ; HW_IPC_PPCMSG = 00004000h
          (li 6 #x11) (stw 6 4 3)          ; HW_IPC_PPCCTRL = IY1|X1
          wait_ipc
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0)
          (beq wait_ipc)
          ;; Verify IPC ACK status
          (li 8 #x08) (lwbrx 7 5 8)
          (lis 9 #xA5A5) (ori 9 9 #x0235)
          (cmpw 7 9) (bne fail)
          ;; Reload r11 (periphs+GX) and r12 (PS/GQR/FP64) after IPC IRQ clobbered r8..r12
          (lis 12 #x8000) (ori 12 12 #x5000)
          (lwz 7 #x40 12) (lis 9 #x4090) (cmpw 7 9) (bne fail) ; ps_add[0] = 4.5f
          (lwz 7 #x4C 12) (lis 9 #x4120) (cmpw 7 9) (bne fail) ; ps_madd[1] = 10.0f
          (lwz 7 #x58 12) (lis 9 #x4140) (cmpw 7 9) (bne fail) ; GQR1 rt[0] = 12.0f
          (lwz 7 #x64 12) (lis 9 #xC040) (cmpw 7 9) (bne fail) ; GQR2[1] = -3.0f
          (lwz 7 #x68 12) (lis 9 #x4001) (cmpw 7 9) (bne fail) ; fmadd hi = 2.125
          (lwz 7 #x70 12) (lis 9 #xFFFF) (ori 9 9 #xFFF9) (cmpw 7 9) (bne fail) ; fctiwz = -7
          ;; dcbz + lwarx/stwcx.
          (lis 12 #x8000) (ori 12 12 #x5100)
          (lwz 7 #x00 12) (cmpwi 7 0) (bne fail)
          (lwz 7 #x1C 12) (cmpwi 7 0) (bne fail)
          (lwz 7 #x20 12) (lis 9 #x1234) (ori 9 9 #x0007) (cmpw 7 9) (bne fail)
          (lwz 7 #x24 12) (lis 9 #x2000) (cmpw 7 9) (bne fail)
          (lwz 7 #x28 12) (cmpwi 7 0) (bne fail)
          ;; ARAM DMA round-trip spot checks (first and last word)
          (lis 12 #x8000) (ori 12 12 #x5240)
          (lwz 7 #x00 12) (lis 9 #x1122) (ori 9 9 #x3344) (cmpw 7 9) (bne fail)
          (lwz 7 #x1C 12) (lis 9 #xA5A5) (ori 9 9 #x0235) (cmpw 7 9) (bne fail)
          ;; Peripherals + GX/PE/VI
          (lis 11 #x8000) (ori 11 11 #x5300)
          (lwz 7 #x00 11) (lis 9 #x0063) (ori 9 9 #x0001) (cmpw 7 9) (bne fail)
          (lwz 7 #x04 11) (cmpwi 7 #x0052) (bne fail)
          (lwz 7 #x08 11) (lis 9 #x0000) (ori 9 9 #xAB12) (cmpw 7 9) (bne fail)
          (lwz 7 #x0C 11) (lis 9 #x00F7) (ori 9 9 #x0200) (cmpw 7 9) (bne fail)
          (lwz 7 #x10 11) (cmpwi 7 #x0040) (bne fail)
          (lwz 7 #x1C 11) (lis 9 #x0010) (cmpw 7 9) (bne fail)
          (lwz 7 #x20 11) (cmpwi 7 #x0005) (bne fail)
          (lwz 7 #x24 11) (cmpwi 7 #x000F) (bne fail)
          (lwz 7 #x28 11) (cmpwi 7 #x0235) (bne fail)
          (lwz 7 #x2C 11) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x30 11) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x34 11) (cmpwi 7 #x000C) (bne fail)
          (lwz 7 #x38 11) (lis 9 #xFF20) (ori 9 9 #x80E0) (cmpw 7 9) (bne fail)
          (lwz 7 #x3C 11) (lis 9 #x6FB8) (ori 9 9 #x6F4F) (cmpw 7 9) (bne fail)
          ;; Live XFB pixel check
          (lis 12 #x8010)
          (lwz 7 0 12) (lis 9 #x6FB8) (ori 9 9 #x6F4F) (cmpw 7 9) (bne fail)
          (lis 9 #x600D) (ori 9 9 #x0235)
          (stw 9 #x0C 5)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0235)
          (stw 9 #x0C 5)
          spin
          (b spin)))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 6144 4)

(format t "ps-gqr-fp: add ~8,'0X:~8,'0X madd ~8,'0X:~8,'0X u8 ~2,'0X~2,'0X gqr1 ~8,'0X:~8,'0X gqr2 ~8,'0X:~8,'0X fmadd ~8,'0X:~8,'0X fctiwz ~8,'0X~%"
        (sys.gc::gc-read32 #x00005040)
        (sys.gc::gc-read32 #x00005044)
        (sys.gc::gc-read32 #x00005048)
        (sys.gc::gc-read32 #x0000504C)
        (sys.gc::gc-read8 #x00005050)
        (sys.gc::gc-read8 #x00005051)
        (sys.gc::gc-read32 #x00005058)
        (sys.gc::gc-read32 #x0000505C)
        (sys.gc::gc-read32 #x00005060)
        (sys.gc::gc-read32 #x00005064)
        (sys.gc::gc-read32 #x00005068)
        (sys.gc::gc-read32 #x0000506C)
        (sys.gc::gc-read32 #x00005070))
(format t "mem-resv: dcbz ~8,'0X:~8,'0X val ~8,'0X cr1 ~8,'0X cr2 ~8,'0X~%"
        (sys.gc::gc-read32 #x00005100)
        (sys.gc::gc-read32 #x0000511C)
        (sys.gc::gc-read32 #x00005120)
        (sys.gc::gc-read32 #x00005124)
        (sys.gc::gc-read32 #x00005128))
(format t "aram-dma: ~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005240)
        (sys.gc::gc-read32 #x00005244)
        (sys.gc::gc-read32 #x00005248)
        (sys.gc::gc-read32 #x0000524C)
        (sys.gc::gc-read32 #x00005250)
        (sys.gc::gc-read32 #x00005254)
        (sys.gc::gc-read32 #x00005258)
        (sys.gc::gc-read32 #x0000525C))
(format t "periph: ar ~8,'0X ai ~8,'0X:~8,'0X si ~8,'0X exi0 ~8,'0X:~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005300)
        (sys.gc::gc-read32 #x00005304)
        (sys.gc::gc-read32 #x00005308)
        (sys.gc::gc-read32 #x0000530C)
        (sys.gc::gc-read32 #x00005310)
        (sys.gc::gc-read32 #x00005314)
        (sys.gc::gc-read32 #x00005318))
(format t "gx-vi-pe: cp ~8,'0X tfbl ~8,'0X dcr ~8,'0X pe ~8,'0X:~8,'0X:~8,'0X:~8,'0X efb ~8,'0X xfb ~8,'0X~%"
        (sys.gc::gc-read32 #x00005334)
        (sys.gc::gc-read32 #x0000531C)
        (sys.gc::gc-read32 #x00005320)
        (sys.gc::gc-read32 #x00005324)
        (sys.gc::gc-read32 #x00005328)
        (sys.gc::gc-read32 #x0000532C)
        (sys.gc::gc-read32 #x00005330)
        (sys.gc::gc-read32 #x00005338)
        (sys.gc::gc-read32 #x0000533C))
(format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00004004)
        (sys.gc::gc-read32 #x0000400C))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
