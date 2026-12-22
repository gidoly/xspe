;;;; coupled_arm9_boot9_crypto_timer_pxi.lisp - Batch 53 live coupled ARM9+ARM11 LLE integration test:
;;;;   Live ARM9 Boot9-style security chain + ARM11 Core 0 PXI handoff via lle-step:
;;;;   - Boot9 lower/upper sentinel & OTP (#x10012000) key read -> AES_KEYFIFO + CFG9_SYSPROT9 (#x10000000) sticky lockout
;;;;   - AES-128-CBC encrypt (NIST SP 800-38A F.2.1, 2 blocks) + IRQ9 #15 ack
;;;;   - ARM9 SHA-256 (#x1000A000) over AES-128-CBC ciphertext + IRQ9 #21 ack
;;;;   - ARM9 RSA modexp (#x1000B000, slot 0 write-protect) over SHA-256 H0 + IRQ9 #22 ack
;;;;   - ARM9 Timer 0 -> Timer 1 cascade (#x10003000) + WFI wake on IRQ9 #8/#9
;;;;   - PXI9->11 (#x10008000 -> #x10163000) security digest + key-ready token handoff & PXI_SYNC9 -> GIC SPI #x50 wake
;;;;   - Live ARM11 Core 0 wakes from WFI, acks GIC SPI #x50, pops & verifies digest/token, and parks cleanly
;;;;   Verifies zero faults (*lle-fault* == 0), clean IRQ/GIC (arm-irq-line == 0, GICC_IAR == 1023),
;;;;   and zero unmapped accesses (*lle-unmapped* == u0) across the entire live coupled run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail* *emit-pc* *emit-lit*)
         (type u8 *emit-arm9*))
(defparameter *fail* 0)
(defparameter *emit-pc* 0)
(defparameter *emit-lit* 0)
(defparameter *emit-arm9* 0)

(defun check-eq (id got exp)
  (declare (type u32 id got exp))
  (when (/= got exp)
    (say 0 "FAIL #" (udec id) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun gic-enable-core-id (id core)
  (declare (type u32 id) (type u8 core))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (tw   (logand id #xFFFFFFFC))
         (tb   (* (logand id 3) 8))
         (tmask (ash 1 core)))
    (declare (type u32 word bit tw tb tmask))
    (setq *bus-master* (arm11-core-master core))
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (when (>= id 32)
      (lle-write32 0 (+ #x17E01800 tw)
                   (logior (lle-read32 0 (+ #x17E01800 tw)) (ash tmask tb))))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1)
    (setq *bus-master* 0))
  nil)

(defun emit-w (word)
  (declare (type u32 word))
  (lle-write32 *emit-arm9* *emit-pc* word)
  (setq *emit-pc* (+ *emit-pc* 4))
  nil)

(defun emit-lit (rd val)
  (declare (type u32 rd val))
  (let ((off (- *emit-lit* (+ *emit-pc* 8))))
    (declare (type u32 off))
    (lle-write32 *emit-arm9* *emit-lit* val)
    (setq *emit-lit* (+ *emit-lit* 4))
    (emit-w (logior #xE59F0000 (ash (logand rd #xF) 12) (logand off #xFFF))))
  nil)

(defun emit-mov (rd imm8)
  (declare (type u32 rd imm8))
  (emit-w (logior #xE3A00000 (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-strb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5C00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-strh (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE1C000B0
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand (ash off -4) #xF) 8)
                  (logand off #xF)))
  nil)

(defun emit-eor (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0200000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (logand rm #xF)))
  nil)

(defun emit-orr (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (logand rm #xF)))
  nil)

(defun emit-wfi ()
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun test-coupled-arm9-boot9-crypto-timer-pxi ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (arm9-log #x08004000)
        (arm11-log #x1FF80400)
        (arm9-park-pc 0)
        (arm11-park-pc 0))
    (declare (type u64 u0) (type u32 arm9-log arm11-log arm9-park-pc arm11-park-pc))

    ;; Seed OTP (#x10012000..#x1001200F) with NIST SP 800-38A F.2.1 128-bit AES key
    (mem-write 32 (+ +otp+ #x00) #x2B7E1516 :le)
    (mem-write 32 (+ +otp+ #x04) #x28AED2A6 :le)
    (mem-write 32 (+ +otp+ #x08) #xABF71588 :le)
    (mem-write 32 (+ +otp+ #x0C) #x09CF4F3C :le)

    ;; Seed Boot9 lower (#xFFFF0000) and upper (#xFFFF8000) sentinels
    (mem-write 32 (+ +boot9+ #x0000) #xB0090001 :le)
    (mem-write 32 (+ +boot9+ #x8000) #xB0098001 :le)

    ;; Enable GIC SPI #x50 (PXI_SYNC9) on ARM11 Core 0
    (gic-enable-core-id #x50 0)

    ;; Clear ARM9 IRQ_IF and enable IRQ9 #8 (TM0), #9 (TM1), #15 (AES), #21 (SHA), #22 (RSA)
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000 (logior (ash 1 8) (ash 1 9) (ash 1 15) (ash 1 21) (ash 1 22)))

    ;; Zero ARM9 and ARM11 result log buffers
    (dotimes (i 16)
      (lle-write32 1 (+ arm9-log (* i 4)) 0))
    (dotimes (i 8)
      (lle-write32 0 (+ arm11-log (* i 4)) 0))

    ;; ---- Assemble live ARM11 Core 0 program at #x1FF80100 (literal pool #x1FF80300) ----
    (setq *emit-arm9* 0
          *emit-pc* #x1FF80100
          *emit-lit* #x1FF80300)

    ;; r0 = PXI11 (#x10163000), r10 = GICC (#x17E00100), r11 = arm11-log (#x1FF80400)
    (emit-lit 0 #x10163000)
    (emit-lit 10 #x17E00100)
    (emit-lit 11 arm11-log)
    ;; Enable PXI11 FIFO (bit 15) and PXI_SYNC11 IRQ enable (bit 31), then halt in WFI
    (emit-lit 1 #x00008000)
    (emit-str 1 0 #x004)    ; PXI_CNT11
    (emit-lit 1 #x80000000)
    (emit-str 1 0 #x000)    ; PXI_SYNC11 IRQ_EN
    (emit-wfi)

    ;; Woke on GIC SPI #x50 from ARM9 PXI_SYNC9: ack IAR/EOIR, pop 4 PXI words, verify match
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x50
    (emit-str 3 11 #x000)   ; arm11-log[0] = #x50
    (emit-str 3 10 #x010)   ; GICC_EOIR
    (emit-ldrb 2 0 #x000)   ; PXI_SYNC11 byte 0 -> #xB9
    (emit-str 2 11 #x004)   ; arm11-log[1] = #xB9
    (emit-ldr 4 0 #x00C)    ; PXI_RECV11 word 0: SHA-256 H0 (#x0C9230B2)
    (emit-str 4 11 #x008)   ; arm11-log[2]
    (emit-ldr 5 0 #x00C)    ; PXI_RECV11 word 1: SHA-256 H1 (#x869B3671)
    (emit-str 5 11 #x00C)   ; arm11-log[3]
    (emit-ldr 6 0 #x00C)    ; PXI_RECV11 word 2: RSA result (#xFDFE2B06)
    (emit-str 6 11 #x010)   ; arm11-log[4]
    (emit-ldr 7 0 #x00C)    ; PXI_RECV11 word 3: key-ready token (#xB009CAFE)
    (emit-str 7 11 #x014)   ; arm11-log[5]
    ;; Live on-CPU match check: (word0 ^ #x0C9230B2) | (word3 ^ #xB009CAFE) == 0
    (emit-lit 1 #x0C9230B2)
    (emit-eor 8 4 1)
    (emit-lit 1 #xB009CAFE)
    (emit-eor 9 7 1)
    (emit-orr 8 8 9)
    (emit-str 8 11 #x018)   ; arm11-log[6] = 0 on match

    (setq arm11-park-pc *emit-pc*)
    (emit-park)

    ;; ---- Assemble live ARM9 Boot9 security program at #x00000100 (literal pool #x00000500) ----
    (setq *emit-arm9* 1
          *emit-pc* #x00000100
          *emit-lit* #x00000500)

    ;; r10 = IRQ9 (#x10001000), r11 = arm9-log (#x08004000)
    (emit-lit 10 #x10001000)
    (emit-lit 11 arm9-log)

    ;; 1) Read Boot9 upper/lower sentinels and OTP key into AES keyslot #x11, then lock CFG9_SYSPROT9
    (emit-lit 1 #xFFFF8000)
    (emit-ldr 2 1 #x000)    ; Boot9 upper sentinel (#xB0098001)
    (emit-str 2 11 #x000)   ; arm9-log[0]
    (emit-lit 1 #xFFFF0000)
    (emit-ldr 2 1 #x000)    ; Boot9 lower sentinel (#xB0090001)
    (emit-str 2 11 #x004)   ; arm9-log[1]

    (emit-lit 0 #x10009000) ; AES base
    (emit-mov 2 #x91)       ; AES_KEYCNT = slot #x11 | FIFO flush (bit 7)
    (emit-strb 2 0 #x011)
    (emit-lit 1 #x10012000) ; OTP base
    (emit-ldr 2 1 #x000) (emit-str 2 0 #x100) ; AES_KEYFIFO word 0
    (emit-ldr 2 1 #x004) (emit-str 2 0 #x100) ; AES_KEYFIFO word 1
    (emit-ldr 2 1 #x008) (emit-str 2 0 #x100) ; AES_KEYFIFO word 2
    (emit-ldr 2 1 #x00C) (emit-str 2 0 #x100) ; AES_KEYFIFO word 3

    ;; Lock Boot9 upper 32 KiB (bit 0) + OTP (bit 1) via CFG9_SYSPROT9 and verify sticky-1 latch
    (emit-lit 1 #x10000000)
    (emit-mov 2 #x03)
    (emit-strb 2 1 #x000)
    (emit-mov 2 #x00)
    (emit-strb 2 1 #x000)   ; sticky-1: must remain 3
    (emit-ldrb 2 1 #x000)
    (emit-str 2 11 #x008)   ; arm9-log[2] = #x00000003

    ;; 2) AES-128-CBC Encrypt (NIST SP 800-38A F.2.1, 2 blocks) + IRQ9 #15 ack
    (emit-mov 2 #x11)
    (emit-strb 2 0 #x010)   ; AES_KEYSEL = slot #x11
    (emit-lit 2 #x00010203) (emit-str 2 0 #x020) ; IV word 0
    (emit-lit 2 #x04050607) (emit-str 2 0 #x024) ; IV word 1
    (emit-lit 2 #x08090A0B) (emit-str 2 0 #x028) ; IV word 2
    (emit-lit 2 #x0C0D0E0F) (emit-str 2 0 #x02C) ; IV word 3
    (emit-lit 2 #x00020000)
    (emit-str 2 0 #x004)    ; AES_BLKCNT = 2 blocks
    (emit-lit 2 #xE8C00C00) ; START | IRQ_EN | mode 5 (CBC enc) | IN_BE | OUT_BE | flush FIFOs
    (emit-str 2 0 #x000)
    ;; Plaintext block 1
    (emit-lit 2 #x6BC1BEE2) (emit-str 2 0 #x008)
    (emit-lit 2 #x2E409F96) (emit-str 2 0 #x008)
    (emit-lit 2 #xE93D7E11) (emit-str 2 0 #x008)
    (emit-lit 2 #x7393172A) (emit-str 2 0 #x008)
    ;; Plaintext block 2
    (emit-lit 2 #xAE2D8A57) (emit-str 2 0 #x008)
    (emit-lit 2 #x1E03AC9C) (emit-str 2 0 #x008)
    (emit-lit 2 #x9EB76FAC) (emit-str 2 0 #x008)
    (emit-lit 2 #x45AF8E51) (emit-str 2 0 #x008)
    ;; Observe & ack IRQ9 #15 (#x00008000)
    (emit-ldr 3 10 #x004)
    (emit-str 3 11 #x00C)   ; arm9-log[3] = #x00008000
    (emit-str 3 10 #x004)   ; W1C ack

    ;; 3) SHA-256 (#x1000A000) over all 8 AES-128-CBC ciphertext words + IRQ9 #21 ack
    (emit-lit 4 #x10009000) ; AES base
    (emit-lit 0 #x1000A000) ; ARM9 SHA1 base
    (emit-mov 1 #x0D)       ; INIT | IRQ_EN | OUT_BE | SHA-256
    (emit-str 1 0 #x000)
    ;; Pop 8 ciphertext words from AES_RDFIFO -> SHA_INFIFO; log C1[0] and C2[0]
    (emit-ldr 2 4 #x00C) (emit-str 2 11 #x010) (emit-str 2 0 #x080) ; C1[0] = #x7649ABAC
    (emit-ldr 2 4 #x00C) (emit-str 2 0 #x080)
    (emit-ldr 2 4 #x00C) (emit-str 2 0 #x080)
    (emit-ldr 2 4 #x00C) (emit-str 2 0 #x080)
    (emit-ldr 2 4 #x00C) (emit-str 2 11 #x014) (emit-str 2 0 #x080) ; C2[0] = #x5086CB9B
    (emit-ldr 2 4 #x00C) (emit-str 2 0 #x080)
    (emit-ldr 2 4 #x00C) (emit-str 2 0 #x080)
    (emit-ldr 2 4 #x00C) (emit-str 2 0 #x080)
    (emit-mov 1 #x0E)       ; FINAL | IRQ_EN | OUT_BE | SHA-256 -> raises IRQ9 #21
    (emit-str 1 0 #x000)
    (emit-ldr 3 10 #x004)
    (emit-str 3 11 #x018)   ; arm9-log[6] = #x00200000 (IRQ9 #21)
    (emit-str 3 10 #x004)   ; W1C ack
    (emit-ldr 6 0 #x040)    ; r6 = SHA-256 H0 (#x0C9230B2)
    (emit-str 6 11 #x01C)   ; arm9-log[7]
    (emit-ldr 7 0 #x044)    ; r7 = SHA-256 H1 (#x869B3671)
    (emit-str 7 11 #x020)   ; arm9-log[8]

    ;; 4) RSA Modexp (#x1000B000): r6^3 mod #xFFFFFFFB = #xFDFE2B06 + slot write-protect + IRQ9 #22 ack
    (emit-lit 0 #x1000B000)
    (emit-mov 1 #x02)       ; IRQ_EN, slot 0
    (emit-str 1 0 #x000)
    (emit-lit 1 #xFFFFFFFB)
    (emit-str 1 0 #x4FC)    ; RSA_MOD[63]
    (emit-mov 1 #x03)
    (emit-str 1 0 #x200)    ; RSA_EXPFIFO = 3 (latches KEY_SET)
    (emit-mov 1 #x03)
    (emit-str 1 0 #x100)    ; RSA_SLOTCNT[0] = KEY_SET | WRITE_PROTECT
    (emit-str 6 0 #x8FC)    ; RSA_TXT[63] = SHA-256 H0
    (emit-mov 1 #x03)       ; IRQ_EN | START -> runs modexp & raises IRQ9 #22
    (emit-str 1 0 #x000)
    (emit-ldr 3 10 #x004)
    (emit-str 3 11 #x024)   ; arm9-log[9] = #x00400000 (IRQ9 #22)
    (emit-str 3 10 #x004)   ; W1C ack
    (emit-ldr 8 0 #x8FC)    ; r8 = RSA result (#xFDFE2B06)
    (emit-str 8 11 #x028)   ; arm9-log[10]

    ;; 5) ARM9 Timer 0 -> Timer 1 Cascade (#x10003000) + WFI wake on IRQ9 #8/#9
    (emit-lit 0 #x10003000)
    (emit-lit 1 #x0000FFFF)
    (emit-strh 1 0 #x004)   ; TM1_VAL reload = #xFFFF (wraps on 1st TM0 overflow)
    (emit-mov 1 #xC4)
    (emit-strh 1 0 #x006)   ; TM1_CNT = START | IRQ_EN | COUNT_UP
    (emit-lit 1 #x0000FF00)
    (emit-strh 1 0 #x000)   ; TM0_VAL reload = #xFF00 (256 cycles = 2 ARM9 steps)
    (emit-mov 1 #xC0)
    (emit-strh 1 0 #x002)   ; TM0_CNT = START | IRQ_EN | prescaler /1
    (emit-wfi)
    ;; Woke on Timer 0 (#8) + Timer 1 (#9) overflow: stop timers and ack IRQ9 #8/#9
    (emit-mov 1 #x00)
    (emit-strh 1 0 #x002)   ; stop TM0
    (emit-strh 1 0 #x006)   ; stop TM1
    (emit-ldr 3 10 #x004)
    (emit-str 3 11 #x02C)   ; arm9-log[11] = #x00000300 (IRQ9 #8 | #9)
    (emit-str 3 10 #x004)   ; W1C ack

    ;; 6) Send security digest + RSA result + key-ready token over PXI9->11 and wake ARM11 Core 0
    (emit-lit 0 #x10008000)
    (emit-lit 1 #x00008000)
    (emit-str 1 0 #x004)    ; PXI_CNT9 FIFO enable
    (emit-str 6 0 #x008)    ; PXI_SEND9 word 0 = SHA-256 H0 (#x0C9230B2)
    (emit-str 7 0 #x008)    ; PXI_SEND9 word 1 = SHA-256 H1 (#x869B3671)
    (emit-str 8 0 #x008)    ; PXI_SEND9 word 2 = RSA result (#xFDFE2B06)
    (emit-lit 1 #xB009CAFE)
    (emit-str 1 0 #x008)    ; PXI_SEND9 word 3 = key-ready token (#xB009CAFE)
    (emit-lit 1 #x2000B900) ; bit 29 = pulse ARM11 GIC SPI #x50, sync byte = #xB9
    (emit-str 1 0 #x000)    ; PXI_SYNC9 -> wakes WFI-halted ARM11 Core 0

    (setq arm9-park-pc *emit-pc*)
    (emit-park)

    ;; Launch both CPUs live in Supervisor mode (IRQ/FIQ masked so WFI wakes inline)
    (setf (arm-pc *arm11-0*) #x1FF80100
          (arm-cpsr *arm11-0*) #xD3
          (arm-halted *arm11-0*) 0
          (arm-pc *arm9*) #x00000100
          (arm-cpsr *arm9*) #xD3
          (arm-halted *arm9*) 0)

    ;; Phase 1: after 16 lle-steps, ARM11 Core 0 is halted in WFI while ARM9 is running Boot9 chain
    (dotimes (i 16) (lle-step))
    (check-eq 1 (arm-halted *arm11-0*) 1)
    (check-eq 2 (arm-halted *arm9*) 0)

    ;; Phase 2: step until ARM9 finishes crypto+timer+PXI and ARM11 wakes, verifies, and parks
    (dotimes (i 400) (lle-step))

    ;; Verify both CPUs reached their park loops with clean IRQ/GIC state
    (check-eq 3  (arm-pc *arm9*) arm9-park-pc)
    (check-eq 4  (arm-pc *arm11-0*) arm11-park-pc)
    (check-eq 5  (arm-halted *arm9*) 0)
    (check-eq 6  (arm-halted *arm11-0*) 0)
    (check-eq 7  (arm-irq-line *arm9*) 0)
    (check-eq 8  (arm-irq-line *arm11-0*) 0)
    (check-eq 9  (lle-read32 1 #x10001004) 0)
    (check-eq 10 (lle-read32 0 #x17E0010C) 1023)

    ;; Verify ARM9 Boot9/OTP/SYSPROT9, AES-128-CBC, SHA-256, RSA, and Timer 0/1 cascade log
    (check-eq 11 (lle-read32 1 (+ arm9-log #x00)) #xB0098001) ; Boot9 upper before lock
    (check-eq 12 (lle-read32 1 (+ arm9-log #x04)) #xB0090001) ; Boot9 lower
    (check-eq 13 (lle-read32 1 (+ arm9-log #x08)) #x00000003) ; CFG9_SYSPROT9 sticky-1
    (check-eq 14 (lle-read32 1 (+ arm9-log #x0C)) #x00008000) ; AES IRQ9 #15
    (check-eq 15 (lle-read32 1 (+ arm9-log #x10)) #x7649ABAC) ; NIST F.2.1 CBC C1[0]
    (check-eq 16 (lle-read32 1 (+ arm9-log #x14)) #x5086CB9B) ; NIST F.2.1 CBC C2[0]
    (check-eq 17 (lle-read32 1 (+ arm9-log #x18)) #x00200000) ; SHA IRQ9 #21
    (check-eq 18 (lle-read32 1 (+ arm9-log #x1C)) #x0C9230B2) ; SHA-256 H0
    (check-eq 19 (lle-read32 1 (+ arm9-log #x20)) #x869B3671) ; SHA-256 H1
    (check-eq 20 (lle-read32 1 (+ arm9-log #x24)) #x00400000) ; RSA IRQ9 #22
    (check-eq 21 (lle-read32 1 (+ arm9-log #x28)) #xFDFE2B06) ; RSA H0^3 mod #xFFFFFFFB
    (check-eq 22 (lle-read32 1 (+ arm9-log #x2C)) #x00000300) ; Timer 0 (#8) + Timer 1 (#9) IRQ9

    ;; Verify ARM11 Core 0 wake, GIC SPI #x50, PXI sync byte, popped digest/token, and on-CPU match
    (check-eq 23 (lle-read32 0 (+ arm11-log #x00)) #x00000050) ; GICC_IAR SPI #x50
    (check-eq 24 (lle-read32 0 (+ arm11-log #x04)) #x000000B9) ; PXI_SYNC11 byte 0
    (check-eq 25 (lle-read32 0 (+ arm11-log #x08)) #x0C9230B2) ; SHA-256 H0
    (check-eq 26 (lle-read32 0 (+ arm11-log #x0C)) #x869B3671) ; SHA-256 H1
    (check-eq 27 (lle-read32 0 (+ arm11-log #x10)) #xFDFE2B06) ; RSA result
    (check-eq 28 (lle-read32 0 (+ arm11-log #x14)) #xB009CAFE) ; key-ready token
    (check-eq 29 (lle-read32 0 (+ arm11-log #x18)) #x00000000) ; on-CPU match diff == 0

    ;; Verify zero faults and zero unmapped accesses across the entire live coupled run
    (check-eq 30 *lle-fault* 0)
    (check-eq 31 (if (= *lle-unmapped* u0) 1 0) 1)

    ;; Verify post-lockout hardware enforcement: Boot9 lower stays readable, Boot9 upper + OTP locked, RSA slot 0 write-protected
    (check-eq 32 (lle-read32 1 #xFFFF0000) #xB0090001)
    (check-eq 33 (lle-read32 1 #xFFFF8000) 0)
    (check-eq 34 (lle-read32 1 #x10012000) 0)
    (lle-write32 1 #x1000B4FC #x12345678)
    (check-eq 35 (lle-read32 1 #x1000B4FC) #xFFFFFFFB))
  nil)

(defun main ()
  (test-coupled-arm9-boot9-crypto-timer-pxi)
  (when (/= *fail* 0)
    (error "ctr_lle_coupled_arm9_boot9_crypto_timer_pxi failed"))
  (say 0 "ctr_lle_coupled_arm9_boot9_crypto_timer_pxi: PASS")
  nil)

(main)
