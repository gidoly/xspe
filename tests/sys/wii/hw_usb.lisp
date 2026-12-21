;;;; hw_usb.lisp - Wii LLE Slice 28 tests: Hollywood USB EHCI/OHCI0/OHCI1 MMIO and IRQ.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live Wii titles.

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))

(gc-reset)
(dol-boot)

;; 1. EHCI capability registers (RO) on 0D040000h and mirror 0D840000h
(let ((cap (r32 #x0D040000))
      (hcs (r32 #x0D040004))
      (hcc (r32 #x0D840008)))
  (w32 #x0D040000 #xFFFFFFFF)
  (w32 #x0D040004 #xFFFFFFFF)
  (w32 #x0D040008 #xFFFFFFFF)
  (format t "ehci-cap: cap ~8,'0X hcs ~8,'0X hcc ~8,'0X ro ~8,'0X/~8,'0X/~8,'0X~%"
          cap hcs hcc (r32 #x0D840000) (r32 #x0D840004) (r32 #x0D040008)))

;; 2. EHCI operational regs, HCHalted toggling with USBCMD.RS, and HCRESET self-clear
(let ((s0 (r32 #x0D040014)))
  (w32 #x0D040024 #x10001000)
  (w32 #x0D840028 #x10002000)
  (w32 #x0D040050 #x00000001)
  (w32 #x0D040010 #x00000001) ; RS=1 -> HCHalted clears
  (let ((s1 (r32 #x0D840014))
        (pb (r32 #x0D840024))
        (ab (r32 #x0D040028))
        (cf (r32 #x0D840050)))
    (w32 #x0D040010 #x00000002) ; HCRESET=1 -> self-clears, resets ops, HCHalted=1
    (format t "ehci-op: s0 ~X s1 ~X pb ~8,'0X ab ~8,'0X cf ~X rst ~X/~X/~X~%"
            s0 s1 pb ab cf
            (r32 #x0D040010) (r32 #x0D040014) (r32 #x0D040050))))

;; 3. EHCI IRQ routing (+hw-irq-ehci+ = 0x10) and W1C USBSTS
(w32 #x0C003000 #xFFFFFFFF)
(w32 #x0D000030 #xFFFFFFFF)
(w32 #x0D000038 #xFFFFFFFF)
(w32 #x0D000034 +hw-irq-ehci+)
(setq *hw-ehci-sts* #x00000001)
(w32 #x0D040018 #x00000001) ; USBINTR bit 0 -> raises +hw-irq-ehci+
(let ((pf0 (r32 #x0D000030))
      (af0 (r32 #x0D000038))
      (pi0 (r32 #x0C003000)))
  (w32 #x0D040014 #x00000001) ; W1C USBSTS bit 0 -> clears IRQ
  (format t "ehci-irq: ppc ~X arm ~X pi ~X post ~X/~X/~X~%"
          pf0 af0 pi0 (r32 #x0D000030) (r32 #x0D000038) (r32 #x0C003000)))

;; 4. OHCI0 (0D050000h / 0D850000h) regs, W1S/W1C enable, HCR self-clear, and IRQ (+hw-irq-ohci0+ = 0x20)
(let ((rev0 (r32 #x0D050000)))
  (w32 #x0D050000 #xFFFFFFFF)
  (w32 #x0D050004 #x00000080)
  (w32 #x0D850018 #x10003000)
  (w32 #x0D050010 #x00000006) ; W1S bits 1,2
  (w32 #x0D850014 #x00000002) ; W1C bit 1 -> leaves bit 2
  (let ((e0 (r32 #x0D050010))
        (c0 (r32 #x0D850004))
        (h0 (r32 #x0D050018)))
    (w32 #x0D000034 +hw-irq-ohci0+)
    (setf (aref *hw-ohci-intsts* 0) #x00000004)
    (w32 #x0D050010 #x80000004) ; set MIE (bit 31) and refresh IRQ
    (let ((pf (r32 #x0D000030))
          (pi0 (r32 #x0C003000)))
      (w32 #x0D050008 #x00000001) ; HCR self-clear resets OHCI0 & clears IRQ
      (format t "ohci0: rev ~8,'0X/~8,'0X c ~X h ~8,'0X e ~X irq ~X/~X post ~X/~X/~X~%"
              rev0 (r32 #x0D850000) c0 h0 e0 pf pi0
              (r32 #x0D050008) (r32 #x0D050010) (r32 #x0D000030)))))

;; 5. OHCI1 (0D060000h / 0D860000h) regs, IRQ (+hw-irq-ohci1+ = 0x40), and W1C HcInterruptStatus
(let ((rev1 (r32 #x0D060000)))
  (w32 #x0D060010 #x80000040) ; W1S MIE (bit 31) + bit 6
  (w32 #x0D860018 #x10004000)
  (w32 #x0D000034 +hw-irq-ohci1+)
  (setf (aref *hw-ohci-intsts* 1) #x00000040)
  (w32 #x0D060010 #x00000000) ; refresh IRQ
  (let ((pf (r32 #x0D000030))
        (af (r32 #x0D000038))
        (pi1 (r32 #x0C003000)))
    (w32 #x0D86000C #x00000040) ; W1C status via mirror
    (format t "ohci1: rev ~8,'0X h ~8,'0X irq ~X/~X/~X post ~X/~X~%"
            rev1 (r32 #x0D060018) pf af pi1
            (r32 #x0D06000C) (r32 #x0D000030))))

;; 6. hw-reset restores all USB state cleanly
(w32 #x0D040010 #x00000001)
(w32 #x0D040050 #x00000001)
(w32 #x0D050004 #x000000C0)
(w32 #x0D060018 #x10005000)
(hw-reset)
(format t "hw-usb-reset: ehci ~X/~X/~X ohci ~X/~X~%"
        (r32 #x0D040010) (r32 #x0D040014) (r32 #x0D040050)
        (r32 #x0D050004) (r32 #x0D060018))

(format t "hw-usb-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
