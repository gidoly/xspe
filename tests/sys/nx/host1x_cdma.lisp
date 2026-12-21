;;;; host1x_cdma.lisp - tests for T210 Host1x IRQ wiring to GIC SPI 65 (IRQ 97) and minimal CDMA pushbuffer execution (UNVERIFIED live).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun test-host1x-cdma ()
  (soc-reset)
  ;; Set syncpt 0 threshold to 2 and enable its CPU0 threshold interrupt
  (w32 #x50003380 2)          ; SYNCPT_THRESH_0 = 2
  (w32 #x50003020 1)          ; SYNCPT_THRESH_INT_ENABLE_CPU0_0 bit 0
  (check "initial syncpt 0 and host1x irq are 0"
         (list (soc-read32 #x50003080) (dev-irq *host1x*)) '(0 0))
  ;; Enable GIC distributor + SPI 65 (IRQ 97 = 32 + 65) in ISENABLER3 (bit 1)
  (w32 #x50041000 1)          ; GICD_CTLR enable
  (w32 #x5004110C (ash 1 1))  ; GICD_ISENABLER3 bit 1 -> IRQ 97
  (let ((pb (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)))
    (setf (aref pb 0) #x40000000   ; IMM offset=0x00 (INCR_SYNCPT), imm=0
          (aref pb 1) #x20000001   ; NONINCR offset=0x00 (INCR_SYNCPT), count=1
          (aref pb 2) 0)           ; syncpt 0
    (th1x-exec-pushbuf *host1x* pb 3))
  (check "CDMA IMM + NONINCR advances syncpt 0 to 2 and asserts host1x irq"
         (list (soc-read32 #x50003080) (dev-irq *host1x*)) '(2 1))
  (soc-irqs)
  (check "soc-irqs asserts GIC SPI 65 (IRQ 97) in ISPENDR3"
         (logbitp 1 (soc-read32 #x5004120C)) t)
  ;; Raise threshold to 5 -> clears dev-irq back to 0
  (w32 #x50003380 5)
  (check "raising threshold to 5 clears host1x dev-irq"
         (dev-irq *host1x*) 0)
  (soc-irqs)
  (check "soc-irqs deasserts GIC SPI 65 (IRQ 97) in ISPENDR3"
         (logbitp 1 (soc-read32 #x5004120C)) nil))

(test-host1x-cdma)
