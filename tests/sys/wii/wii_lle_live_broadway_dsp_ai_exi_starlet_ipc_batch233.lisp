;;;; wii_lle_live_broadway_dsp_ai_exi_starlet_ipc_batch233.lisp - Wii LLE Batch 233:
;;;; Live Dual-CPU Starlet ARM926EJ-S + Broadway PPC32 Hardware Peripheral Suite
;;;; (DSP ARAM Register Readback & 32-Byte ARAM DMA Roundtrip, AI Control/Volume/IT,
;;;; SI Poll/EXILK, EXI Channel 0 & 1 Control/MAR/Length) and Hollywood IPC Ping/ACK
;;;; Verification via starlet-step-dual.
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

;;; Shared MEM1 IPC mailbox (PA 00004000h, Starlet 00004000h, Broadway EA 80004000h):
;;;   +00h: ack_status  (A5A50233h LE from Starlet IRQ handler)
;;;   +04h: ipc_done    (00000001h LE from Broadway IRQ handler)
;;;   +08h: status_irq  (A5A50233h LE copied from ack_status by Broadway IRQ handler)
;;;   +0Ch: verify (BE) (600D0233h if all checks pass, DEAD0233h on failure)
;;;
;;; DSP / ARAM DMA buffer (PA 00005000h, Broadway EA 80005000h):
;;;   +00h..+1Fh: 32-byte source pattern (8 big-endian words)
;;;   +40h..+5Fh: 32-byte destination buffer filled by MEM1->ARAM->MEM1 DMA roundtrip
;;;
;;; Peripheral readback buffer (PA 00005100h, Broadway EA 80005100h):
;;;   +00h: (AR_SIZE << 16) | AR_MODE    = 00630001h
;;;   +04h: AR_REFRESH                   = 00000123h
;;;   +08h: AI AICR                      = 00000052h
;;;   +0Ch: AI AIVR                      = 0000AB12h
;;;   +10h: AI AIIT                      = 00001234h
;;;   +14h: SI SIPOLL                    = 00F70200h
;;;   +18h: SI SIEXILK                   = 12345678h
;;;   +1Ch: EXI ch0 CSR                  = 00000040h
;;;   +20h: EXI ch0 MAR                  = 00002000h
;;;   +24h: EXI ch0 LENGTH               = 00000080h
;;;   +28h: EXI ch1 CSR                  = 00000020h
;;;   +2Ch: EXI ch1 MAR                  = 00003000h

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared MEM1 mailbox, DMA buffers, and readback buffer.
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (* i 4)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005000 (* i 4)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005100 (* i 4)) 0))

;; Seed 32-byte ARAM DMA test pattern at PA 00005000h (big-endian).
(write-ppc-words #x00005000
                 '(#x11223344 #x55667788 #x99AABBCC #xDDEEFF00
                   #xCAFEBABE #x01234567 #x89ABCDEF #xA5A50233))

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
(starlet-sram-write32 #x088 #xE59F2020) ; 088: LDR R2, =A5A50233h (0B0h)
(starlet-sram-write32 #x08C #xE5882000) ; 08C: STR R2, [R8, #0x00] ; ack_status
(starlet-sram-write32 #x090 #xE58A8008) ; 090: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x094 #xE3A04015) ; 094: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x098 #xE58A400C) ; 098: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x09C #xE3A04101) ; 09C: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0A0 #xE58A4038) ; 0A0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0A4 #xE25EF004) ; 0A4: SUBS PC, LR, #4
(starlet-sram-write32 #x0A8 #xE1A00000) ; 0A8: NOP
(starlet-sram-write32 #x0AC #x0D800000) ; 0AC: LIT hw_base
(starlet-sram-write32 #x0B0 #xA5A50233) ; 0B0: LIT ack_status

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
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50233h
    (li 8 #x08) (stwbrx 12 11 8)         ; status_irq = A5A50233h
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
;;    Enables MSR.EE, programs DSP/ARAM DMA (MEM1->ARAM->MEM1 32B roundtrip),
;;    AI, SI, and EXI ch0/ch1 registers, saves all readbacks to PA 00005100h,
;;    exchanges IPC ping/ACK with Starlet, reloads r12, and verifies every word.
(let ((prog
       '(;; Enable MSR.EE (0x8000)
         (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4)
         ;; r11 = readback buffer EA (80005100h)
         (lis 11 #x8000) (ori 11 11 #x5100)
         ;; --- DSP / ARAM registers & DMA roundtrip (0xCC005000, 16-bit) ---
         (lis 12 #xCC00) (ori 12 12 #x5000)
         (li 4 #x0063) (sth 4 #x12 12)    ; AR_SIZE = 0063h
         (li 4 #x0123) (sth 4 #x1A 12)    ; AR_REFRESH = 0123h
         (lhz 6 #x12 12)                  ; read AR_SIZE (expect 0063h)
         (lhz 7 #x16 12)                  ; read AR_MODE (bit 0 ready -> expect 0001h)
         (slwi 6 6 16) (or 6 6 7)
         (stw 6 #x00 11)                  ; [5100h] = 00630001h
         (lhz 7 #x1A 12)                  ; read AR_REFRESH (expect 0123h)
         (stw 7 #x04 11)                  ; [5104h] = 00000123h
         ;; ARAM DMA #1: MEM1 (00005000h) -> ARAM (00000000h), 32 bytes
         (li 4 0)
         (sth 4 #x20 12)                  ; AR_DMA_MMADDR_H = 0000h
         (li 4 #x5000) (sth 4 #x22 12)    ; AR_DMA_MMADDR_L = 5000h
         (li 4 0)
         (sth 4 #x24 12)                  ; AR_DMA_ARADDR_H = 0000h
         (sth 4 #x26 12)                  ; AR_DMA_ARADDR_L = 0000h
         (sth 4 #x28 12)                  ; AR_DMA_CNT_H = 0000h (dir=0: MEM1->ARAM)
         (li 4 #x0020) (sth 4 #x2A 12)    ; AR_DMA_CNT_L = 0020h (starts DMA #1)
         ;; ARAM DMA #2: ARAM (00000000h) -> MEM1 (00005040h), 32 bytes
         (li 4 0)
         (sth 4 #x20 12)                  ; AR_DMA_MMADDR_H = 0000h
         (li 4 #x5040) (sth 4 #x22 12)    ; AR_DMA_MMADDR_L = 5040h
         (li 4 0)
         (sth 4 #x24 12)                  ; AR_DMA_ARADDR_H = 0000h
         (sth 4 #x26 12)                  ; AR_DMA_ARADDR_L = 0000h
         (li 4 0) (ori 4 4 #x8000)
         (sth 4 #x28 12)                  ; AR_DMA_CNT_H = 8000h (dir=1: ARAM->MEM1)
         (li 4 #x0020) (sth 4 #x2A 12)    ; AR_DMA_CNT_L = 0020h (starts DMA #2)
         ;; --- AI registers (0xCC006C00, 32-bit) ---
         (lis 12 #xCC00) (ori 12 12 #x6C00)
         (li 4 #x0052) (stw 4 #x00 12)    ; AICR = AISFR(48kHz)|AIINTVLD|AIDFR
         (lwz 7 #x00 12) (stw 7 #x08 11)  ; [5108h] = 00000052h
         (li 4 0) (ori 4 4 #xAB12)
         (stw 4 #x04 12)                  ; AIVR = 0000AB12h
         (lwz 7 #x04 12) (stw 7 #x0C 11)  ; [510Ch] = 0000AB12h
         (li 4 #x1234) (stw 4 #x0C 12)    ; AIIT = 00001234h
         (lwz 7 #x0C 12) (stw 7 #x10 11)  ; [5110h] = 00001234h
         ;; --- SI registers (0xCC006400, 32-bit) ---
         (lis 12 #xCC00) (ori 12 12 #x6400)
         (lis 4 #x00F7) (ori 4 4 #x0200)
         (stw 4 #x30 12)                  ; SIPOLL = 00F70200h
         (lwz 7 #x30 12) (stw 7 #x14 11)  ; [5114h] = 00F70200h
         (lis 4 #x1234) (ori 4 4 #x5678)
         (stw 4 #x3C 12)                  ; SIEXILK = 12345678h
         (lwz 7 #x3C 12) (stw 7 #x18 11)  ; [5118h] = 12345678h
         ;; --- EXI registers (0xCC006800, 32-bit, ch0 & ch1) ---
         (lis 12 #xCC00) (ori 12 12 #x6800)
         (li 4 #x0040) (stw 4 #x00 12)    ; EXI0 CSR = 00000040h
         (lwz 7 #x00 12) (stw 7 #x1C 11)  ; [511Ch] = 00000040h
         (li 4 #x2000) (stw 4 #x04 12)    ; EXI0 MAR = 00002000h
         (lwz 7 #x04 12) (stw 7 #x20 11)  ; [5120h] = 00002000h
         (li 4 #x0080) (stw 4 #x08 12)    ; EXI0 LENGTH = 00000080h
         (lwz 7 #x08 12) (stw 7 #x24 11)  ; [5124h] = 00000080h
         (li 4 #x0020) (stw 4 #x14 12)    ; EXI1 CSR = 00000020h
         (lwz 7 #x14 12) (stw 7 #x28 11)  ; [5128h] = 00000020h
         (li 4 #x3000) (stw 4 #x18 12)    ; EXI1 MAR = 00003000h
         (lwz 7 #x18 12) (stw 7 #x2C 11)  ; [512Ch] = 00003000h
         ;; --- Set up PI & Hollywood IPC interrupts ---
         (lis 3 #xCC00) (ori 3 3 #x3000)
         (li 4 -1) (stw 4 0 3)            ; clear PI_INTSR
         (li 4 #x4000) (stw 4 4 3)        ; PI_INTMR = +int-acr+
         (lis 3 #xCD00)
         (lis 4 #x4000) (stw 4 #x34 3)    ; HW_PPCIRQMASK = +hw-irq-ipc+
         (lis 5 #x8000) (ori 5 5 #x4000)  ; r5 = IPC mailbox EA (80004000h)
         ;; Send IPC ping to Starlet SRAM IRQ handler (FFFF0018h)
         (lis 6 #x0000) (ori 6 6 #x4000)
         (stw 6 0 3)                      ; HW_IPC_PPCMSG = 00004000h
         (li 6 #x11) (stw 6 4 3)          ; HW_IPC_PPCCTRL = IY1|X1
         wait_ipc
         (li 8 #x04) (lwbrx 7 5 8)
         (cmpwi 7 0)
         (beq wait_ipc)
         ;; Verify IPC ACK status
         (li 8 #x08) (lwbrx 7 5 8)
         (lis 9 #xA5A5) (ori 9 9 #x0233)
         (cmpw 7 9) (bne fail)
         ;; Reload r12 (DMA buffer EA) and r11 (readback buffer EA) after IPC IRQ clobbered r8..r12
         (lis 12 #x8000) (ori 12 12 #x5000)
         (lis 11 #x8000) (ori 11 11 #x5100)
         ;; Verify all 8 ARAM DMA roundtripped words match source
         (lwz 7 #x40 12) (lis 9 #x1122) (ori 9 9 #x3344) (cmpw 7 9) (bne fail)
         (lwz 7 #x44 12) (lis 9 #x5566) (ori 9 9 #x7788) (cmpw 7 9) (bne fail)
         (lwz 7 #x48 12) (lis 9 #x99AA) (ori 9 9 #xBBCC) (cmpw 7 9) (bne fail)
         (lwz 7 #x4C 12) (lis 9 #xDDEE) (ori 9 9 #xFF00) (cmpw 7 9) (bne fail)
         (lwz 7 #x50 12) (lis 9 #xCAFE) (ori 9 9 #xBABE) (cmpw 7 9) (bne fail)
         (lwz 7 #x54 12) (lis 9 #x0123) (ori 9 9 #x4567) (cmpw 7 9) (bne fail)
         (lwz 7 #x58 12) (lis 9 #x89AB) (ori 9 9 #xCDEF) (cmpw 7 9) (bne fail)
         (lwz 7 #x5C 12) (lis 9 #xA5A5) (ori 9 9 #x0233) (cmpw 7 9) (bne fail)
         ;; Verify DSP/ARAM, AI, SI, and EXI readbacks
         (lwz 7 #x00 11) (lis 9 #x0063) (ori 9 9 #x0001) (cmpw 7 9) (bne fail)
         (lwz 7 #x04 11) (li 9 #x0123) (cmpw 7 9) (bne fail)
         (lwz 7 #x08 11) (li 9 #x0052) (cmpw 7 9) (bne fail)
         (lwz 7 #x0C 11) (li 9 0) (ori 9 9 #xAB12) (cmpw 7 9) (bne fail)
         (lwz 7 #x10 11) (li 9 #x1234) (cmpw 7 9) (bne fail)
         (lwz 7 #x14 11) (lis 9 #x00F7) (ori 9 9 #x0200) (cmpw 7 9) (bne fail)
         (lwz 7 #x18 11) (lis 9 #x1234) (ori 9 9 #x5678) (cmpw 7 9) (bne fail)
         (lwz 7 #x1C 11) (li 9 #x0040) (cmpw 7 9) (bne fail)
         (lwz 7 #x20 11) (li 9 #x2000) (cmpw 7 9) (bne fail)
         (lwz 7 #x24 11) (li 9 #x0080) (cmpw 7 9) (bne fail)
         (lwz 7 #x28 11) (li 9 #x0020) (cmpw 7 9) (bne fail)
         (lwz 7 #x2C 11) (li 9 #x3000) (cmpw 7 9) (bne fail)
         (lis 9 #x600D) (ori 9 9 #x0233)
         (stw 9 #x0C 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0233)
         (stw 9 #x0C 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 2048 4)

(format t "aram-dma: ~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005040)
        (sys.gc::gc-read32 #x00005044)
        (sys.gc::gc-read32 #x00005048)
        (sys.gc::gc-read32 #x0000504C)
        (sys.gc::gc-read32 #x00005050)
        (sys.gc::gc-read32 #x00005054)
        (sys.gc::gc-read32 #x00005058)
        (sys.gc::gc-read32 #x0000505C))
(format t "dsp-ar: size-mode ~8,'0X refresh ~8,'0X~%"
        (sys.gc::gc-read32 #x00005100)
        (sys.gc::gc-read32 #x00005104))
(format t "ai: aicr ~8,'0X aivr ~8,'0X aiit ~8,'0X~%"
        (sys.gc::gc-read32 #x00005108)
        (sys.gc::gc-read32 #x0000510C)
        (sys.gc::gc-read32 #x00005110))
(format t "si: poll ~8,'0X exilk ~8,'0X~%"
        (sys.gc::gc-read32 #x00005114)
        (sys.gc::gc-read32 #x00005118))
(format t "exi: ch0 ~8,'0X:~8,'0X:~8,'0X ch1 ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x0000511C)
        (sys.gc::gc-read32 #x00005120)
        (sys.gc::gc-read32 #x00005124)
        (sys.gc::gc-read32 #x00005128)
        (sys.gc::gc-read32 #x0000512C))
(format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00004004)
        (sys.gc::gc-read32 #x0000400C))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
