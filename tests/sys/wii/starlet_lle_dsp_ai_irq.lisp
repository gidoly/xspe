;;;; starlet_lle_dsp_ai_irq.lisp - Wii LLE Slice 18: Broadway/Hollywood DSP mailboxes, ARAM DMA & AI streaming/IRQ.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun pi-ai () (ldb (byte 1 5) (sys.gc::gc-read32 #x0C003000)))
(defun pi-dsp () (ldb (byte 1 6) (sys.gc::gc-read32 #x0C003000)))
(defun pass-cycles (n)
  (incf sys.gc::*now* n)
  (when (>= sys.gc::*now* sys.gc::*next-event*) (sys.gc::run-events)))

(gc-reset)
(starlet-reset)

;; Disable boot0 ROM so FFFF0000h exposes Starlet SRAM offset 0.
(sys.gc::hw-write32 #x18C #x1000)
;; Clear initial PI causes so only AI/DSP drive +INT-AI+/+INT-DSP+.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)

(format t "dsp-init: csr=~4,'0X pi=~D~%" (sys.gc::gc-read16 #x0C00500A) (pi-dsp))

;; Vector table at FFFF0000h (Starlet SRAM offset 0):
(starlet-sram-write32 #x000 #xEA000006) ; Reset -> B 0x20
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UNDEF -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; RSVD  -> B .
(starlet-sram-write32 #x018 #xEAFFFFFE) ; IRQ   -> B .
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; Starlet ARM926EJ-S program: configure AI (0D806C00h) and read back via mirror (0D006C00h).
(starlet-sram-write32 #x020 #xE59FA038) ; LDR R10, =0D806C00h (AI_BASE)
(starlet-sram-write32 #x024 #xE59FB038) ; LDR R11, =0D006C00h (AI_MIRROR)
(starlet-sram-write32 #x028 #xE59F0038) ; LDR R0,  =00003456h (AIVR)
(starlet-sram-write32 #x02C #xE58A0004) ; STR R0, [R10, #0x04] (AI_VR)
(starlet-sram-write32 #x030 #xE59F0034) ; LDR R0,  =000012C0h (AIIT=4800)
(starlet-sram-write32 #x034 #xE58A000C) ; STR R0, [R10, #0x0C] (AI_IT)
(starlet-sram-write32 #x038 #xE3A00027) ; MOV R0, #0x27 (SCRESET|AIINTMSK|AISFR|PSTAT)
(starlet-sram-write32 #x03C #xE58A0000) ; STR R0, [R10, #0x00] (AI_CR)
(starlet-sram-write32 #x040 #xE59B1000) ; LDR R1, [R11, #0x00] (AI_CR mirror -> 00000007)
(starlet-sram-write32 #x044 #xE59A2004) ; LDR R2, [R10, #0x04] (AI_VR -> 00003456)
(starlet-sram-write32 #x048 #xE59B300C) ; LDR R3, [R11, #0x0C] (AI_IT mirror -> 000012C0)
(starlet-sram-write32 #x04C #xE59A4008) ; LDR R4, [R10, #0x08] (AI_SCNT -> 00000000)
(starlet-sram-write32 #x050 #xEAFFFFFE) ; B . (done)
(starlet-sram-write32 #x060 #x0D806C00) ; AI_BASE
(starlet-sram-write32 #x064 #x0D006C00) ; AI_MIRROR
(starlet-sram-write32 #x068 #x00003456) ; AIVR_VAL
(starlet-sram-write32 #x06C #x000012C0) ; AIIT_VAL

(starlet-step 20)

(format t "ai-regs: cr=~8,'0X/~8,'0X vr=~8,'0X it=~8,'0X sc=~D~%"
        (aref (arm-r *starlet*) 1)
        (sys.gc::gc-read32 #x0C006C00)
        (aref (arm-r *starlet*) 2)
        (aref (arm-r *starlet*) 3)
        (aref (arm-r *starlet*) 4))

;; Advance 0.1s at 48 kHz -> 4800 samples, AIINT raises PI +INT-AI+, W1C ack via 0D806C00h clears it.
(pass-cycles (floor sys.gc::+cpu-hz+ 10))
(let ((cr1 (starlet-phys-read32 #x0D806C00))
      (sc1 (starlet-phys-read32 #x0D006C08))
      (pi0 (pi-ai)))
  (starlet-phys-write32 #x0D806C00 #x0F) ; W1C AIINT, keep PSTAT|AISFR|AIINTMSK
  (format t "ai-irq: cr=~8,'0X sc=~D pi=~D/~D ack=~8,'0X~%"
          cr1 sc1 pi0 (pi-ai) (starlet-phys-read32 #x0D806C00)))

;; Switch to 32 kHz (AISFR=0) + DSFR (bit 6) + SCRESET via 0D806C00h, verify counter and PSTAT=0 freeze.
(starlet-phys-write32 #x0D806C00 #x61)
(pass-cycles (floor sys.gc::+cpu-hz+ 10))
(let ((cr (starlet-phys-read32 #x0D806C00))
      (sc (starlet-phys-read32 #x0D806C08)))
  (starlet-phys-write32 #x0D806C00 #x40)
  (pass-cycles (floor sys.gc::+cpu-hz+ 10))
  (format t "ai-32k: cr=~8,'0X sc=~D stop=~D~%"
          cr sc (starlet-phys-read32 #x0D806C08)))

;; Broadway DSP (0C005000h): CPU->DSP mailbox and DSP->CPU mailbox handshake.
(sys.gc::gc-write16 #x0C005000 #x8054)
(sys.gc::gc-write16 #x0C005002 #x4348)
(let ((mb-in (logior (ash (sys.gc::gc-read16 #x0C005000) 16)
                     (sys.gc::gc-read16 #x0C005002)))
      (sent sys.gc::*dsp-mails-sent*))
  (sys.gc::gc-write16 #x0C00500A #x0000) ; DSPInit 1->0 & HALT=0 delivers #x80544348
  (let* ((hi (sys.gc::gc-read16 #x0C005004))
         (lo (sys.gc::gc-read16 #x0C005006))
         (after (sys.gc::gc-read16 #x0C005004)))
    (format t "dsp-mb: in=~8,'0X sent=~D out=~4,'0X~4,'0X after=~4,'0X~%"
            mb-in sent hi lo after)))

;; Broadway DSP ARAM/MRAM DMA round-trip and ARINT/ARINTMSK PI +INT-DSP+ gating.
(sys.gc::mem-write 32 #x2000 #xDEADBEEF)
(sys.gc::gc-write32 #x0C005020 #x2000)
(sys.gc::gc-write32 #x0C005024 #x0400)
(sys.gc::gc-write32 #x0C005028 32)
(sys.gc::gc-write16 #x0C00500A #x0000) ; clear DSPInitCode (bit 10) while DMA busy
(pass-cycles 32)
(let ((csr-wr (sys.gc::gc-read16 #x0C00500A))
      (pi0 (pi-dsp)))
  (sys.gc::gc-write16 #x0C00500A #x0040) ; enable ARINTMSK
  (let ((pi1 (pi-dsp)))
    (sys.gc::gc-write16 #x0C00500A #x0060) ; W1C ARINT
    (let ((pi2 (pi-dsp)))
      (sys.gc::gc-write32 #x0C005020 #x2040)
      (sys.gc::gc-write32 #x0C005024 #x0400)
      (sys.gc::gc-write32 #x0C005028 (logior #x80000000 32))
      (pass-cycles 32)
      (let ((csr-rd (sys.gc::gc-read16 #x0C00500A))
            (pi3 (pi-dsp)))
        (sys.gc::gc-write16 #x0C00500A #x0020) ; W1C ARINT, clear ARINTMSK
        (format t "dsp-ardma: wr=~4,'0X rd=~4,'0X data=~8,'0X pi=~D/~D/~D/~D/~D~%"
                csr-wr csr-rd (sys.gc::mem-read 32 #x2040)
                pi0 pi1 pi2 pi3 (pi-dsp))))))

(format t "err: starlet-unmapped ~D gc-unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*gc-unmapped* sys.gc::*io-unknown-count*)
