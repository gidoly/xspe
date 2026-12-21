;;;; adsp_ptmr.lisp - ADSP Cortex-A9 private timer, watchdog, PL310, and MMU permission checks (lle).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-adsp-ptmr
  (:use :cl :core :lib :dev :dev.irq.gic :isa.a32 :sys.nx.soc :sys.nx.adsp))
(in-package :test-nx-adsp-ptmr)

(defun check (label got want)
  (if (equal got want)
      (progn (host-write-string "ok ") (host-write-string label) (host-newline))
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun ap-pair (ap2 ap10 afe write-p user-p)
  (multiple-value-list (sys.nx.adsp::adsp-ap-allowed-p ap2 ap10 afe write-p user-p)))

(soc-reset)
(adsp-power-reset)

;; 1. Private timer (0x00C0_0600..0x00C0_060C): prescaler, auto-reload, IRQ enable, W1C, PPI 29
(adsp-write-any #x00C00600 4 1)                                     ; LOAD = COUNTER = 1
(adsp-write-any #x00C00608 4 #x0107)                                ; prescaler=1, IRQ en, auto-reload, enable
(sys.nx.adsp::adsp-ptmr-tick)                                        ; div 0 -> 1 (no decrement)
(sys.nx.adsp::adsp-ptmr-tick)                                        ; div 2 > 1 -> COUNTER 1 -> 0
(check "ptmr prescaler: counts down after prescaler+1 ticks"
       (list (adsp-read-any #x00C00604 4) (adsp-read-any #x00C0060C 4))
       '(0 0))
(sys.nx.adsp::adsp-ptmr-tick)                                        ; div 0 -> 1
(sys.nx.adsp::adsp-ptmr-tick)                                        ; div 2 > 1 -> status=1, reload COUNTER=1
(sys.nx.adsp::adsp-lines)
(check "ptmr auto-reload: sets status, reloads counter, raises PPI 29"
       (list (adsp-read-any #x00C00604 4)
             (adsp-read-any #x00C0060C 4)
             (logbitp 29 (gic-dist-read *adsp-gic* 0 0 #x200)))
       '(1 1 t))
(adsp-write-any #x00C0060C 4 1)                                     ; W1C status
(sys.nx.adsp::adsp-lines)
(check "ptmr W1C: clears status and deasserts PPI 29"
       (list (adsp-read-any #x00C0060C 4)
             (logbitp 29 (gic-dist-read *adsp-gic* 0 0 #x200)))
       '(0 nil))
(adsp-write-any #x00C00600 4 0)                                     ; LOAD = COUNTER = 0
(adsp-write-any #x00C00608 4 #x0001)                                ; one-shot, IRQ disabled, enable
(sys.nx.adsp::adsp-ptmr-tick)
(sys.nx.adsp::adsp-lines)
(check "ptmr one-shot: disables timer and masks PPI 29 when IRQ disabled"
       (list (logbitp 0 (adsp-read-any #x00C00608 4))
             (adsp-read-any #x00C0060C 4)
             (logbitp 29 (gic-dist-read *adsp-gic* 0 0 #x200)))
       '(nil 1 nil))

;; 2. Watchdog (0x00C0_0620..0x00C0_0634): timer mode PPI 30, W1C, watchdog mode reset status, disable sequence
(adsp-write-any #x00C00620 4 0)                                     ; LOAD = COUNTER = 0
(adsp-write-any #x00C00628 4 #x0005)                                ; timer mode, IRQ en, enable
(sys.nx.adsp::adsp-ptmr-tick)
(sys.nx.adsp::adsp-lines)
(check "wdog timer mode: sets status, raises PPI 30, leaves reset status clear"
       (list (adsp-read-any #x00C0062C 4)
             (adsp-read-any #x00C00630 4)
             (logbitp 30 (gic-dist-read *adsp-gic* 0 0 #x200)))
       '(1 0 t))
(adsp-write-any #x00C0062C 4 1)                                     ; W1C status
(sys.nx.adsp::adsp-lines)
(check "wdog W1C: clears status and deasserts PPI 30"
       (list (adsp-read-any #x00C0062C 4)
             (logbitp 30 (gic-dist-read *adsp-gic* 0 0 #x200)))
       '(0 nil))
(adsp-write-any #x00C00620 4 0)                                     ; LOAD = COUNTER = 0
(adsp-write-any #x00C00628 4 #x000B)                                ; watchdog mode, auto-reload, enable
(sys.nx.adsp::adsp-ptmr-tick)
(check "wdog mode: sets reset status and auto-reloads"
       (list (adsp-read-any #x00C00630 4) (adsp-read-any #x00C00624 4))
       '(1 0))
(adsp-write-any #x00C00634 4 #x12345678)
(adsp-write-any #x00C00634 4 #x00000000)
(adsp-write-any #x00C00634 4 #x87654321)
(check "wdog disable: broken sequence keeps watchdog mode bit 3"
       (logbitp 3 (adsp-read-any #x00C00628 4)) t)
(adsp-write-any #x00C00634 4 #x12345678)
(adsp-write-any #x00C00634 4 #x87654321)
(check "wdog disable: 0x12345678 then 0x87654321 clears mode bit 3"
       (logbitp 3 (adsp-read-any #x00C00628 4)) nil)

;; 3. PL310 (0x00C0_2000..0x00C0_2FFF): ID/type read-only, ctrl writable, maintenance/sync read 0
(check "pl310: ID and cache type reset values"
       (list (adsp-read-any #x00C02000 4) (adsp-read-any #x00C02004 4))
       '(#x410000C9 #x9E440440))
(adsp-write-any #x00C02000 4 #xDEADBEEF)
(adsp-write-any #x00C02004 4 #xCAFEBABE)
(adsp-write-any #x00C02100 4 1)
(check "pl310: ID/type read-only, ctrl writable"
       (list (adsp-read-any #x00C02000 4)
             (adsp-read-any #x00C02004 4)
             (adsp-read-any #x00C02100 4))
       '(#x410000C9 #x9E440440 1))
(check "pl310: maintenance and sync read 0"
       (list (sys.nx.adsp::pl310-read #x730)
             (sys.nx.adsp::pl310-read #x77C)
             (sys.nx.adsp::pl310-read #x7BC)
             (sys.nx.adsp::pl310-read #x7FC))
       '(0 0 0 0))

;; 4. MMU permission checks (adsp-ap-allowed-p and adsp-mmu-translate)
(check "mmu ap: AFE=0 kernel and user permissions"
       (list (ap-pair 0 1 nil t nil)
             (ap-pair 0 1 nil nil t)
             (ap-pair 0 2 nil nil t)
             (ap-pair 0 2 nil t t)
             (ap-pair 1 1 nil nil nil)
             (ap-pair 1 1 nil t nil)
             (ap-pair 1 2 nil nil t)
             (ap-pair 1 2 nil t t))
       '((t nil) (nil nil) (t nil) (nil nil) (t nil) (nil nil) (t nil) (nil nil)))
(check "mmu ap: AFE=1 access flag fault when AP[0]=0"
       (list (ap-pair 0 2 t nil nil)
             (ap-pair 0 3 t t t)
             (ap-pair 1 3 t t t))
       '((nil t) (t nil) (nil nil)))

(let ((cp (arm-cp15 *adsp*))
      (l1 #x80100000))
  (dotimes (i 4096) (dev-dma-write32 (+ l1 (* 4 i)) 0))
  (dev-dma-write32 (+ l1 (* 4 #x100)) (logior #x80200000 (ash 2 10) 2))               ; AP=010: priv RW, user RO
  (dev-dma-write32 (+ l1 (* 4 #x101)) (logior #x80300000 (ash 1 15) (ash 1 10) 2))    ; AP=101: priv RO, user none
  (setf (aref cp +cp15-ttbr0+) l1
        (aref cp +cp15-ttbr1+) 0
        (aref cp +cp15-ttbcr+) 0
        (aref cp +cp15-dacr+) #x1
        (aref cp +cp15-control+) (logior (aref cp +cp15-control+) 1))
  (check "mmu translate: AP=010 allows kernel write and user read, faults user write"
         (list (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10000040 t nil))
               (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10000040 nil t))
               (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10000040 t t)))
         '((#x80200040 0) (#x80200040 0) (0 13)))
  (check "mmu translate: AP=101 allows kernel read, faults user read and kernel write"
         (list (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10100040 nil nil))
               (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10100040 nil t))
               (multiple-value-list (sys.nx.adsp::adsp-mmu-translate #x10100040 t nil)))
         '((#x80300040 0) (0 13) (0 13))))
