;;;; soc_lic.lisp - tests of T210 LIC/ICTLR (6000_4000h-6000_45FFh) and TMR0..9 IRQ wiring (UNVERIFIED live boot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +lic0+ #x60004000)
(defconstant +lic1+ #x60004100)
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun test-lic-fir-routing ()
  (soc-reset)
  ;; Set FIR bit 5 and bit 7 on ICTLR0; enable bit 5 on CPU and bit 7 on COP
  (w32 (+ +lic0+ #x18) #xA0)
  (check "FIR_SET sets FIR and ISR"
         (list (soc-read32 (+ +lic0+ #x14)) (soc-read32 (+ +lic0+ #x10)))
         '(#xA0 #xA0))
  (w32 (+ +lic0+ #x24) #x20)
  (w32 (+ +lic0+ #x34) #x80)
  (check "CPU/COP VIRQ routing before IEP_CLASS"
         (list (soc-read32 (+ +lic0+ #x00)) (soc-read32 (+ +lic0+ #x04))
               (soc-read32 (+ +lic0+ #x08)) (soc-read32 (+ +lic0+ #x0C))
               (lic-cop-irq-pending-p) (lic-cop-fiq-pending-p))
         '(#x20 #x80 0 0 1 0))
  ;; Move CPU bit 5 to FIQ via CPU_IEP_CLASS (#x2C), keeping COP bit 7 as IRQ
  (w32 (+ +lic0+ #x2C) #x20)
  (check "CPU_IEP_CLASS routes bit 5 to VFIQ_CPU"
         (list (soc-read32 (+ +lic0+ #x00)) (soc-read32 (+ +lic0+ #x08)))
         '(0 #x20))
  ;; Move COP bit 7 to FIQ via COP_IEP_CLASS (#x3C)
  (w32 (+ +lic0+ #x3C) #x80)
  (check "COP_IEP_CLASS routes bit 7 to VFIQ_COP"
         (list (soc-read32 (+ +lic0+ #x04)) (soc-read32 (+ +lic0+ #x0C))
               (lic-cop-irq-pending-p) (lic-cop-fiq-pending-p))
         '(0 #x80 0 1))
  ;; Clear FIR bit 5, disable CPU bit 5, clear FIR bit 7
  (w32 (+ +lic0+ #x1C) #x20)
  (w32 (+ +lic0+ #x28) #x20)
  (w32 (+ +lic0+ #x1C) #x80)
  (check "FIR_CLR and CPU_IER_CLR clear pending and enable"
         (list (soc-read32 (+ +lic0+ #x14)) (soc-read32 (+ +lic0+ #x10))
               (soc-read32 (+ +lic0+ #x20)) (lic-cop-fiq-pending-p))
         '(0 0 0 0))
  ;; Verify ICTLR1 independence
  (w32 (+ +lic1+ #x18) #x100)
  (check "ICTLR1 FIR independent from ICTLR0"
         (list (soc-read32 (+ +lic0+ #x14)) (soc-read32 (+ +lic1+ #x14)))
         '(0 #x100)))

(defun test-lic-tmr-irq ()
  (soc-reset)
  ;; Enable IRQ 0 (TMR1) on both CPU and COP in ICTLR0
  (w32 (+ +lic0+ #x24) 1)
  (w32 (+ +lic0+ #x34) 1)
  ;; Arm TMR1 one-shot: EN=1 (bit 31), PTV=5 us
  (w32 #x60005000 (logior (ash 1 31) 5))
  (tmr-tick 4)
  (check "TMR1 before expiry: LIC ISR bit 0 clear"
         (list (logand (soc-read32 (+ +lic0+ #x10)) 1)
               (soc-read32 (+ +lic0+ #x00))
               (soc-read32 (+ +lic0+ #x04)))
         '(0 0 0))
  (tmr-tick 2)
  (check "TMR1 expiry asserts LIC ISR bit 0, VIRQ_CPU, VIRQ_COP"
         (list (logand (soc-read32 (+ +lic0+ #x10)) 1)
               (soc-read32 (+ +lic0+ #x00))
               (soc-read32 (+ +lic0+ #x04))
               (lic-cop-irq-pending-p))
         '(1 1 1 1))
  ;; Clear TMR1 IRQ via PCR W1C bit 30
  (w32 #x60005004 (ash 1 30))
  (check "TMR1 W1C clears LIC ISR bit 0, VIRQ_CPU, VIRQ_COP"
         (list (logand (soc-read32 (+ +lic0+ #x10)) 1)
               (soc-read32 (+ +lic0+ #x00))
               (soc-read32 (+ +lic0+ #x04))
               (lic-cop-irq-pending-p))
         '(0 0 0 0))
  (check "zero unmapped accesses" *soc-unmapped* 0))

(test-lic-fir-routing)
(test-lic-tmr-irq)
(format t "nx_soc_lic: all passed~%")
