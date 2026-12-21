;;;; ai_irq.lisp - shared GameCube/Wii AI (0C006C00h) registers, SCRESET, counter, AIINTVLD, and PI +INT-AI+ IRQ routing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live games.

(in-package :sys.gc)

(defun ai-pi-bit ()
  (if (/= (logand *pi-cause* +int-ai+) 0) 1 0))

(defun ai-pass (n)
  (incf *now* n)
  (when (>= *now* *next-event*) (run-events)))

(gc-reset)
;; Clear initial PI causes so only AI drives +INT-AI+
(gc-write32 #x0C003000 #xFFFFFFFF)

;; 1. Reset defaults
(format t "ai-rst: cr=~8,'0X vr=~8,'0X sc=~8,'0X it=~8,'0X pi=~D~%"
        (gc-read32 #x0C006C00) (gc-read32 #x0C006C04)
        (gc-read32 #x0C006C08) (gc-read32 #x0C006C0C)
        (ai-pi-bit))

;; 2. AIVR/AIIT R/W, AICR bit retention (DSFR, AIINTVLD, AIINTMSK, AFR; upper bits masked), AISCNT read-only
(gc-write32 #x0C006C04 #x00003456)
(gc-write32 #x0C006C0C 4800)
(gc-write32 #x0C006C00 #xFF000056)
(gc-write32 #x0C006C08 #x12345678)
(format t "ai-rw: vr=~8,'0X it=~8,'0X cr=~8,'0X sc-ro=~D~%"
        (gc-read32 #x0C006C04) (gc-read32 #x0C006C0C)
        (gc-read32 #x0C006C00) (gc-read32 #x0C006C08))

;; 3. AIINTVLD (bit 4) suppresses AIINT when counter reaches AIIT at 48 kHz
(gc-write32 #x0C006C00 #x17)
(ai-pass (floor +cpu-hz+ 10))
(format t "ai-vld: cr=~8,'0X sc=~D pi=~D~%"
        (gc-read32 #x0C006C00) (gc-read32 #x0C006C08) (ai-pi-bit))

;; 4. SCRESET (bit 5) resets AISCNT & self-clears; AIINT -> AIINTMSK -> PI +INT-AI+ -> W1C clear
(gc-write32 #x0C006C00 #x23)
(let ((cr0 (gc-read32 #x0C006C00))
      (sc0 (gc-read32 #x0C006C08)))
  (ai-pass (floor +cpu-hz+ 10))
  (let ((cr1 (gc-read32 #x0C006C00))
        (sc1 (gc-read32 #x0C006C08))
        (pi0 (ai-pi-bit)))
    (gc-write32 #x0C006C00 #x07) ; enable AIINTMSK, preserve AIINT
    (let ((cr2 (gc-read32 #x0C006C00))
          (pi1 (ai-pi-bit)))
      (gc-write32 #x0C006C00 #x0F) ; W1C AIINT, keep PSTAT|AFR|AIINTMSK
      (format t "ai-irq: cr0=~8,'0X sc0=~D cr1=~8,'0X sc1=~D pi=~D/~D/~D cr2=~8,'0X cr3=~8,'0X~%"
              cr0 sc0 cr1 sc1 pi0 pi1 (ai-pi-bit) cr2 (gc-read32 #x0C006C00)))))

;; 5. 32 kHz (AFR=0), DSFR (bit 6), SCRESET, and PSTAT=0 freeze
(gc-write32 #x0C006C00 #x61)
(ai-pass (floor +cpu-hz+ 10))
(let ((cr (gc-read32 #x0C006C00))
      (sc (gc-read32 #x0C006C08)))
  (gc-write32 #x0C006C00 #x40)
  (ai-pass (floor +cpu-hz+ 10))
  (format t "ai-32k: cr=~8,'0X sc=~D stop=~D~%"
          cr sc (gc-read32 #x0C006C08)))

;; 6. Verify no unmapped or unknown I/O accesses
(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)
