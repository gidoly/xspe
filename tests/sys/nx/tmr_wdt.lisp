;;;; tmr_wdt.lisp - tests of T210 TMRUS, TMR0..9, LIC/GIC IRQ routing, and WDT0..4 unlock (UNVERIFIED live boot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +tmr+ #x60005000)
(defconstant +lic1+ #x60004100)
(defconstant +lic4+ #x60004400)
(defconstant +gicd-ispendr2+ #x50041208)
(defconstant +gicd-ispendr5+ #x50041214)

(defun w32 (pa v) (soc-write32 pa v +all+))

(defun test-tmrus ()
  (soc-reset)
  (check "TMRUS_CNTR_1US starts at 0" (soc-read32 (+ +tmr+ #x010)) 0)
  (soc-advance 25)
  (w32 (+ +tmr+ #x010) #xDEADBEEF)
  (check "TMRUS_CNTR_1US tracks soc-advance and ignores writes"
         (soc-read32 (+ +tmr+ #x010))
         25)
  (w32 (+ +tmr+ #x014) #x0000000F)
  (w32 (+ +tmr+ #x03C) #x00000001)
  (check "TMRUS_USEC_CFG and TMRUS_CNTR_FREEZE are R/W"
         (list (soc-read32 (+ +tmr+ #x014))
               (soc-read32 (+ +tmr+ #x03C)))
         '(#x0000000F #x00000001)))

(defun test-tmr-oneshot-and-irq ()
  (soc-reset)
  ;; Enable LIC1 IRQ 41 (bit 9) on CPU; TMR3 is at offset #x50 (index 2, IRQ 41, GIC ID 73)
  (w32 (+ +lic1+ #x24) (ash 1 9))
  ;; Arm TMR3 one-shot: EN=1 (bit 31), PTV=6 us
  (w32 (+ +tmr+ #x050) (logior (ash 1 31) 6))
  (tmr-tick 5)
  (check "TMR3 before expiry: cnt=1, no IRQ in shared/LIC/GIC"
         (list (logand (soc-read32 (+ +tmr+ #x054)) #x1FFFFFFF)
               (logbitp 30 (soc-read32 (+ +tmr+ #x054)))
               (logbitp 2 (soc-read32 (+ +tmr+ #x1A0)))
               (logbitp 9 (soc-read32 (+ +lic1+ #x10)))
               (logbitp 9 (soc-read32 +gicd-ispendr2+)))
         '(1 nil nil nil nil))
  (tmr-tick 2)
  (check "TMR3 expiry: EN cleared, PCR/shared/LIC/GIC asserted"
         (list (logbitp 31 (soc-read32 (+ +tmr+ #x050)))
               (logbitp 30 (soc-read32 (+ +tmr+ #x054)))
               (logbitp 2 (soc-read32 (+ +tmr+ #x1A0)))
               (logbitp 9 (soc-read32 (+ +lic1+ #x10)))
               (logbitp 9 (soc-read32 (+ +lic1+ #x00)))
               (logbitp 9 (soc-read32 +gicd-ispendr2+)))
         '(nil t t t t t))
  ;; Clear TMR3 IRQ via PCR W1C bit 30
  (w32 (+ +tmr+ #x054) (ash 1 30))
  (check "TMR3 W1C clears PCR/shared/LIC/GIC"
         (list (logbitp 30 (soc-read32 (+ +tmr+ #x054)))
               (logbitp 2 (soc-read32 (+ +tmr+ #x1A0)))
               (logbitp 9 (soc-read32 (+ +lic1+ #x10)))
               (logbitp 9 (soc-read32 +gicd-ispendr2+)))
         '(nil nil nil nil)))

(defun test-tmr-periodic-tmr0 ()
  (soc-reset)
  ;; Enable LIC4 IRQ 156 (bit 28) on CPU; TMR0 is at offset #x88 (index 9, IRQ 156, GIC ID 188)
  (w32 (+ +lic4+ #x24) (ash 1 28))
  ;; Arm TMR0 periodic: EN=1 (bit 31), PER=1 (bit 30), PTV=4 us (period 5 us)
  (w32 (+ +tmr+ #x088) (logior (ash 3 30) 4))
  (tmr-tick 5)
  (check "TMR0 periodic expiry reloads cnt=4 and asserts LIC/GIC"
         (list (logbitp 31 (soc-read32 (+ +tmr+ #x088)))
               (logand (soc-read32 (+ +tmr+ #x08C)) #x1FFFFFFF)
               (logbitp 9 (soc-read32 (+ +tmr+ #x1A0)))
               (logbitp 28 (soc-read32 (+ +lic4+ #x10)))
               (logbitp 28 (soc-read32 +gicd-ispendr5+)))
         '(t 4 t t t))
  ;; W1C clears IRQ while keeping timer running for next period
  (w32 (+ +tmr+ #x08C) (ash 1 30))
  (tmr-tick 5)
  (check "TMR0 periodic fires again after W1C"
         (list (logand (soc-read32 (+ +tmr+ #x08C)) #x1FFFFFFF)
               (logbitp 9 (soc-read32 (+ +tmr+ #x1A0)))
               (logbitp 28 (soc-read32 +gicd-ispendr5+)))
         '(4 t t)))

(defun test-wdt-unlock ()
  (soc-reset)
  ;; Configure WDT0 (#x100) and WDT4 (#x180)
  (w32 (+ +tmr+ #x100) #x00001052)
  (w32 (+ +tmr+ #x180) #x00002031)
  (check "WDT0/WDT4 CONFIG R/W and WO regs read 0"
         (list (soc-read32 (+ +tmr+ #x100))
               (soc-read32 (+ +tmr+ #x180))
               (soc-read32 (+ +tmr+ #x104))
               (soc-read32 (+ +tmr+ #x108))
               (soc-read32 (+ +tmr+ #x10C)))
         '(#x00001052 #x00002031 0 0 0))
  ;; Start WDT0 (COMMAND bit 0 = START_COUNTER) and verify STATUS loads CURRENT_COUNT and is RO
  (w32 (+ +tmr+ #x108) 1)
  (w32 (+ +tmr+ #x104) 0)
  (check "WDT0 START sets STATUS bit 0 and STATUS is RO"
         (soc-read32 (+ +tmr+ #x104))
         #x51)
  ;; DISABLE without unlock is ignored
  (w32 (+ +tmr+ #x108) 2)
  (check "WDT0 DISABLE ignored while locked"
         (soc-read32 (+ +tmr+ #x104))
         #x51)
  ;; Wrong unlock pattern does not unlock
  (w32 (+ +tmr+ #x10C) #x1234)
  (w32 (+ +tmr+ #x108) 2)
  (check "WDT0 DISABLE ignored after wrong unlock pattern"
         (soc-read32 (+ +tmr+ #x104))
         #x51)
  ;; Start WDT4 to check independence
  (w32 (+ +tmr+ #x188) 1)
  ;; Valid unlock pattern #xC45A allows DISABLE and clears unlock latch
  (w32 (+ +tmr+ #x10C) #xC45A)
  (w32 (+ +tmr+ #x108) 2)
  (check "WDT0 DISABLE succeeds with #xC45A without affecting WDT4"
         (list (soc-read32 (+ +tmr+ #x104))
               (soc-read32 (+ +tmr+ #x184)))
         '(0 #x31))
  ;; Re-start WDT0 and confirm unlock latch was consumed
  (w32 (+ +tmr+ #x108) 1)
  (w32 (+ +tmr+ #x108) 2)
  (check "WDT0 unlock latch consumed after disable"
         (soc-read32 (+ +tmr+ #x104))
         #x51)
  (check "zero unmapped accesses" *soc-unmapped* 0))

(test-tmrus)
(test-tmr-oneshot-and-irq)
(test-tmr-periodic-tmr0)
(test-wdt-unlock)
(format t "nx_tmr_wdt: all passed~%")
