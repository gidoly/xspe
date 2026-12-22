;;;; wii_hle_ppc_exi_sram_cp_aram_batch209.lisp - Wii/GC HLE/MLE Batch 209:
;;;;   Live Broadway PPC32 guest execution (entry VA 0x80010000) with a real-mode
;;;;   0x500 External Interrupt handler driving:
;;;;     1) EXI Ch0 Dev1 (0xCC006800): read RTC (0x20000000), read initial SRAM
;;;;        header (0x20000100 -> 0x002CFFD0), write 4 bytes to SRAM (0xA0000100 ->
;;;;        0xB209FACE), read back SRAM verifying exact round-trip, and read IPL
;;;;        Font ROM address (0x00100000) with ROMDIS set.
;;;;     2) DSP ARAM DMA (0xCC005020..0xCC00502A) + ARINT 0x500 IRQ: seed 64 bytes
;;;;        in MEM1 0x001A0000, DMA MEM1 -> ARAM 0x00001000, DMA ARAM 0x00001000
;;;;        -> MEM1 0x001A0100, observe ARINT in real-mode 0x500 handler (irq=2,
;;;;        PI_INTSR bit 6 = 0x40), W1C-ack DSP_CSR, and verify 64/64 bytes match.
;;;;     3) CP Command Processor Registers (0xCC000000..0xCC00003E): read CP_SR
;;;;        (0x000C) and program/read back FIFO BASE/END/HI/LO/DIST/WPTR/RPTR/BP
;;;;        with unk=0 and unmap=0.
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
(defun ppc-andi-dot (ra rs imm)
  (logior (ash 28 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-lwz (rd d ra)
  (logior (ash 32 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-lhz (rd d ra)
  (logior (ash 40 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-sth (rs d ra)
  (logior (ash 44 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-cmpwi (ra simm)
  (logior (ash 11 26) (ash (logand ra 31) 16) (logand simm #xFFFF)))
(defun ppc-mfmsr (rd)
  (logior #x7C0000A6 (ash (logand rd 31) 21)))
(defun ppc-mtmsr (rs)
  (logior #x7C000124 (ash (logand rs 31) 21)))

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
(defun emit-bne-to (target)
  (let ((rel (logand (- target *asm-pc*) #xFFFC)))
    (emit (logior (ash 16 26) (ash 4 21) (ash 2 16) rel))))
(defun patch-bc (at target)
  (let ((old (gc-read32 at))
        (rel (logand (- target at) #xFFFC)))
    (gc-write32 at (logior (logand old #xFFFF0000) rel))
    nil))

(defun emit-exi-wr32 (val)
  (emit-li32 4 val)
  (emit (ppc-stw 4 #x10 18))          ; EXI0_DATA
  (emit (ppc-li 4 #x35))              ; TSTART(1) | RW=write(4) | TLEN=3(#x30)
  (emit (ppc-stw 4 #x0C 18)))         ; EXI0_CR

(defun emit-exi-rd32 (res-off)
  (emit (ppc-li 4 #x31))              ; TSTART(1) | RW=read(0) | TLEN=3(#x30)
  (emit (ppc-stw 4 #x0C 18))          ; EXI0_CR
  (emit (ppc-lwz 4 #x10 18))          ; EXI0_DATA
  (emit (ppc-stw 4 res-off 14)))

(defun emit-cp-wr32 (off val)
  (emit (ppc-li 4 (logand val #xFFFF)))
  (emit (ppc-sth 4 off 20))
  (emit (ppc-li 4 (logand (ash val -16) #xFFFF)))
  (emit (ppc-sth 4 (+ off 2) 20)))

(defun emit-cp-rd32 (off res-off)
  (emit (ppc-lhz 4 off 20))           ; lo half
  (emit (ppc-lhz 5 (+ off 2) 20))     ; hi half
  (emit (ppc-sth 5 res-off 14))       ; big-endian hi
  (emit (ppc-sth 4 (+ res-off 2) 14))) ; big-endian lo

(defun hex (v w) (format nil "~V,'0X" w v))

(gc-reset)
(setq *dol-entry* #x80010000)
(dol-boot)

;; Zero result buffer (0x5000..0x50FF)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))

;; Seed 64 bytes in MEM1 0x001A0000 and zero destination 0x001A0100
(dotimes (i 64)
  (gc-write8 (+ #x001A0000 i) (logand (+ #xA0 (logxor i #x5A)) #xFF))
  (gc-write8 (+ #x001A0100 i) 0))

;; Install real-mode 0x500 External Interrupt handler (uses r8..r12, disjoint from main r14..r20)
(setq *asm-pc* #x00000500)
(emit (ppc-li 12 #x5000))             ; r12 = result buffer PA 0x00005000
(emit (ppc-lis 11 #x0C00))
(emit (ppc-ori 11 11 #x3000))          ; r11 = PI regs PA 0x0C003000
(emit (ppc-lwz 10 #x00 11))            ; r10 = PI_INTSR

;; Check DSP (bit 6 = 0x0040)
(emit (ppc-andi-dot 9 10 #x0040))
(let ((skip-dsp (emit-beq)))
  (emit (ppc-stw 10 #x04 12))          ; save PI_INTSR seen at +0x04
  (emit (ppc-lis 8 #x0C00))
  (emit (ppc-ori 8 8 #x5000))          ; r8 = DSP regs PA 0x0C005000
  (emit (ppc-lhz 9 #x0A 8))            ; r9 = DSP_CSR (0x0C00500A)
  (emit (ppc-stw 9 #x00 12))           ; save DSP_CSR seen at +0x00
  (emit (ppc-li 9 #x0864))             ; W1C ARINT(0x20), keep DSPInit(0x800)|ARINTMSK(0x40)|HALT(0x04)
  (emit (ppc-sth 9 #x0A 8))            ; acknowledge DSP_CSR
  (emit (ppc-lwz 9 #x08 12))           ; ar-irq-cnt++ at +0x08
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #x08 12))
  (patch-bc skip-dsp *asm-pc*))

(emit #x4C000064)                      ; rfi

;; Assemble live Broadway PPC32 guest program at VA 0x80010000 (PA 0x00010000)
(setq *asm-pc* #x00010000)
(emit-li32 14 #x80005000)              ; r14 = result buffer VA 0x80005000
(emit-li32 17 #xCC003000)              ; r17 = PI regs VA 0xCC003000
(emit-li32 18 #xCC006800)              ; r18 = EXI0 regs VA 0xCC006800
(emit-li32 19 #xCC005000)              ; r19 = DSP regs VA 0xCC005000
(emit-li32 20 #xCC000000)              ; r20 = CP regs VA 0xCC000000

;; ============================================================================
;; Part 1: EXI Ch0 Dev1 RTC + SRAM Read/Write + IPL Font ROM (with ROMDIS)
;; ============================================================================
;; 1a. Read RTC (0x20000000)
(emit (ppc-li 4 #x2100))               ; ROMDIS(0x2000) | CS1(0x100)
(emit (ppc-stw 4 #x00 18))
(emit-exi-wr32 #x20000000)
(emit-exi-rd32 #x14)
(emit (ppc-li 4 #x2000))               ; deselect CS1
(emit (ppc-stw 4 #x00 18))

;; 1b. Read initial SRAM[0..3] (0x20000100 -> expect 002CFFD0)
(emit (ppc-li 4 #x2100))
(emit (ppc-stw 4 #x00 18))
(emit-exi-wr32 #x20000100)
(emit-exi-rd32 #x18)
(emit (ppc-li 4 #x2000))
(emit (ppc-stw 4 #x00 18))

;; 1c. Write SRAM[0..3] (0xA0000100 <- 0xB209FACE)
(emit (ppc-li 4 #x2100))
(emit (ppc-stw 4 #x00 18))
(emit-exi-wr32 #xA0000100)
(emit-exi-wr32 #xB209FACE)
(emit (ppc-li 4 #x2000))
(emit (ppc-stw 4 #x00 18))

;; 1d. Read back SRAM[0..3] (0x20000100 -> expect B209FACE)
(emit (ppc-li 4 #x2100))
(emit (ppc-stw 4 #x00 18))
(emit-exi-wr32 #x20000100)
(emit-exi-rd32 #x1C)
(emit (ppc-li 4 #x2000))
(emit (ppc-stw 4 #x00 18))

;; 1e. Read IPL Font ROM (0x00100000 with ROMDIS -> expect 00000000)
(emit (ppc-li 4 #x2100))
(emit (ppc-stw 4 #x00 18))
(emit-exi-wr32 #x00100000)
(emit-exi-rd32 #x20)
(emit (ppc-li 4 #x2000))
(emit (ppc-stw 4 #x00 18))

;; ============================================================================
;; Part 2: DSP ARAM DMA (MEM1 -> ARAM -> MEM1) + ARINT 0x500 IRQ
;; ============================================================================
(emit-li32 4 #xFFFFFFFF)
(emit (ppc-stw 4 #x00 17))             ; W1C clear all PI_INTSR bits
(emit (ppc-li 4 #x40))
(emit (ppc-stw 4 #x04 17))             ; PI_INTMR = DSP (bit 6)
(emit (ppc-li 4 #x0844))
(emit (ppc-sth 4 #x0A 19))             ; DSP_CSR = DSPInit | ARINTMSK | HALT
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x8000))            ; MSR.EE = 1
(emit (ppc-mtmsr 4))

;; 2a. DMA write: MEM1 0x001A0000 -> ARAM 0x00001000 (64 bytes)
(emit (ppc-li 4 #x001A))
(emit (ppc-sth 4 #x20 19))             ; AR_DMA_MMADDR_H
(emit (ppc-li 4 #x0000))
(emit (ppc-sth 4 #x22 19))             ; AR_DMA_MMADDR_L
(emit (ppc-li 4 #x0000))
(emit (ppc-sth 4 #x24 19))             ; AR_DMA_ARADDR_H
(emit (ppc-li 4 #x1000))
(emit (ppc-sth 4 #x26 19))             ; AR_DMA_ARADDR_L
(emit (ppc-li 4 #x0000))
(emit (ppc-sth 4 #x28 19))             ; AR_DMA_CNT_H (dir=0: MEM1 -> ARAM)
(emit (ppc-li 4 #x0040))
(emit (ppc-sth 4 #x2A 19))             ; AR_DMA_CNT_L (start 64-byte DMA)

(let ((wait-ar1 *asm-pc*))
  (emit (ppc-lwz 4 #x08 14))
  (emit (ppc-cmpwi 4 1))
  (emit-bne-to wait-ar1))

;; 2b. DMA read: ARAM 0x00001000 -> MEM1 0x001A0100 (64 bytes)
(emit (ppc-li 4 #x001A))
(emit (ppc-sth 4 #x20 19))             ; AR_DMA_MMADDR_H
(emit (ppc-li 4 #x0100))
(emit (ppc-sth 4 #x22 19))             ; AR_DMA_MMADDR_L
(emit (ppc-li 4 #x0000))
(emit (ppc-sth 4 #x24 19))             ; AR_DMA_ARADDR_H
(emit (ppc-li 4 #x1000))
(emit (ppc-sth 4 #x26 19))             ; AR_DMA_ARADDR_L
(emit (ppc-li 4 #x8000))
(emit (ppc-sth 4 #x28 19))             ; AR_DMA_CNT_H (dir=1: ARAM -> MEM1)
(emit (ppc-li 4 #x0040))
(emit (ppc-sth 4 #x2A 19))             ; AR_DMA_CNT_L (start 64-byte DMA)

(let ((wait-ar2 *asm-pc*))
  (emit (ppc-lwz 4 #x08 14))
  (emit (ppc-cmpwi 4 2))
  (emit-bne-to wait-ar2))

;; Record post-IRQ DSP_CSR and PI_INTSR
(emit (ppc-lhz 4 #x0A 19))
(emit (ppc-stw 4 #x0C 14))             ; DSP_CSR after W1C (expect 00000844)
(emit (ppc-lwz 4 #x00 17))
(emit (ppc-stw 4 #x10 14))             ; PI_INTSR after W1C (expect 00010000)

;; ============================================================================
;; Part 3: CP Command Processor Registers (0xCC000000..0xCC00003E)
;; ============================================================================
(emit (ppc-lhz 4 #x00 20))             ; CP_SR (expect 0000000C)
(emit (ppc-stw 4 #x24 14))
(emit (ppc-li 4 0))
(emit (ppc-sth 4 #x02 20))             ; CP_CR = 0 (keep GPReadEnable off)

(emit-cp-wr32 #x20 #x00180000)         ; CP_FIFO_BASE
(emit-cp-wr32 #x24 #x0018FFE0)         ; CP_FIFO_END
(emit-cp-wr32 #x28 #x0000C000)         ; CP_FIFO_HI
(emit-cp-wr32 #x2C #x00004000)         ; CP_FIFO_LO
(emit-cp-wr32 #x30 #x00000080)         ; CP_FIFO_DIST
(emit-cp-wr32 #x34 #x00180100)         ; CP_FIFO_WPTR
(emit-cp-wr32 #x38 #x00180080)         ; CP_FIFO_RPTR
(emit-cp-wr32 #x3C #x00180200)         ; CP_FIFO_BP

(emit-cp-rd32 #x20 #x28)
(emit-cp-rd32 #x24 #x2C)
(emit-cp-rd32 #x28 #x30)
(emit-cp-rd32 #x2C #x34)
(emit-cp-rd32 #x30 #x38)
(emit-cp-rd32 #x34 #x3C)
(emit-cp-rd32 #x38 #x40)
(emit-cp-rd32 #x3C #x44)

;; Completion marker + spin
(emit-li32 4 #xB209D00E)
(emit (ppc-stw 4 #xF0 14))
(emit #x48000000)                      ; b 0

;; Step live Broadway PPC32 with take-interrupt + run-events
(let ((steps 0)
      (aram-match 0))
  (declare (type u32 steps aram-match))
  (loop while (and (< steps 2000)
                   (/= (gc-read32 #x000050F0) #xB209D00E))
        do (if (= (take-interrupt *cpu*) 0)
               (gc-step-one *cpu* 1)
               (setq *now* (+ *now* 1)))
           (when (>= *now* *next-event*)
             (run-events))
           (setq steps (+ steps 1)))
  ;; Verify all 64 bytes of ARAM DMA round-trip match MEM1 source
  (dotimes (i 64)
    (when (= (gc-read8 (+ #x001A0100 i)) (gc-read8 (+ #x001A0000 i)))
      (setq aram-match (+ aram-match 1))))
  (format t "exi: rtc=~A sram0=~A sram1=~A font=~A~%"
          (hex (gc-read32 #x00005014) 8)
          (hex (gc-read32 #x00005018) 8)
          (hex (gc-read32 #x0000501C) 8)
          (hex (gc-read32 #x00005020) 8))
  (format t "aram: csr=~A/~A pi=~A/~A irq=~D match=~D/64~%"
          (hex (gc-read32 #x00005000) 8)
          (hex (gc-read32 #x0000500C) 8)
          (hex (gc-read32 #x00005004) 8)
          (hex (gc-read32 #x00005010) 8)
          (gc-read32 #x00005008)
          aram-match)
  (format t "cp: sr=~A base=~A end=~A hi=~A lo=~A dist=~A wptr=~A rptr=~A bp=~A~%"
          (hex (gc-read32 #x00005024) 4)
          (hex (gc-read32 #x00005028) 8)
          (hex (gc-read32 #x0000502C) 8)
          (hex (gc-read32 #x00005030) 8)
          (hex (gc-read32 #x00005034) 8)
          (hex (gc-read32 #x00005038) 8)
          (hex (gc-read32 #x0000503C) 8)
          (hex (gc-read32 #x00005040) 8)
          (hex (gc-read32 #x00005044) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x000050F0) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch209: done~%"))
