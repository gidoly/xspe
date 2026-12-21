;;;; xusb_sysctr.lisp - tests of T210 SYSCTR0 (700F_0000h) and XUSB complex windows (7009_0000h..7009_FFFFh, 700D_0000h..700D_9FFFh).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun test-sysctr ()
  (soc-reset)
  (check "SYSCTR0 reset defaults are zero"
         (list (soc-read32 #x700F0000) (soc-read32 #x700F0004)
               (soc-read32 #x700F0008) (soc-read32 #x700F000C)
               (soc-read32 #x700F0020))
         '(0 0 0 0 0))
  ;; CNTSR (04h) is read-only status
  (w32 #x700F0004 #xDEADBEEF)
  (check "SYSCTR0 CNTSR is RO (write ignored)" (soc-read32 #x700F0004) 0)
  ;; CNTFID0 (20h) stores 19.2 MHz base frequency
  (w32 #x700F0020 19200000)
  (check "SYSCTR0 CNTFID0 stores 19200000" (soc-read32 #x700F0020) 19200000)
  ;; Disabled counter holds CNTCV0/1 while *soc-us* advances
  (w32 #x700F0008 #x00001000)
  (w32 #x700F000C #x00000002)
  (soc-advance 250)
  (check "SYSCTR0 disabled holds count across soc-advance"
         (list (soc-read32 #x700F0008) (soc-read32 #x700F000C))
         '(#x00001000 #x00000002))
  ;; Enable CNTCR.EN (bit 0) -> 19.2 counts/us
  (w32 #x700F0000 1)
  (soc-advance 500)
  (check "SYSCTR0 enabled advances monotonically at 19.2 MHz"
         (list (soc-read32 #x700F0000) (soc-read32 #x700F0008) (soc-read32 #x700F000C))
         '(1 #x00003580 #x00000002))
  (soc-advance 500)
  (check "SYSCTR0 64-bit count continues advancing across multiple advances"
         (soc-counter)
         (+ (ash 2 32) #x00001000 19200))
  ;; Software write to CNTCV0/1 updates *ctr-base* and carries across 32-bit boundary
  (w32 #x700F0008 #xFFFFFF00)
  (w32 #x700F000C #x00000005)
  (soc-advance 100)
  (check "SYSCTR0 CNTCV0/1 software write carries across 32-bit boundary"
         (list (soc-read32 #x700F0008) (soc-read32 #x700F000C))
         '(#x00000680 #x00000006))
  ;; Disable and verify byte-lane masked write
  (w32 #x700F0000 0)
  (soc-write32 #x700F0008 #x12345678 #x0000FF00)
  (check "SYSCTR0 CNTCV0 byte-lane mask write"
         (list (soc-read32 #x700F0008) (soc-read32 #x700F000C))
         '(#x00005680 #x00000006))
  ;; Reset clears SYSCTR0 registers and counter base
  (soc-reset)
  (check "soc-reset clears SYSCTR0 registers and counter base"
         (list (soc-read32 #x700F0000) (soc-read32 #x700F0008)
               (soc-read32 #x700F000C) (soc-read32 #x700F0020) *ctr-base*)
         '(0 0 0 0 0))
  (check "sysctr test unmapped count is 0" *soc-unmapped* 0))

(defun test-xusb-blocks ()
  (soc-reset)
  (check "soc-xusb-block-p and soc-xusb-block map all 7 windows and reject hole"
         (list (soc-xusb-block #x7009F000) (soc-xusb-block #x70099000)
               (soc-xusb-block #x70098000) (soc-xusb-block #x70090000)
               (soc-xusb-block #x700D9000) (soc-xusb-block #x700D8000)
               (soc-xusb-block #x700D0000) (soc-xusb-block-p #x7009A000))
         '(0 1 2 3 4 5 6 nil))
  ;; Reset defaults across all 7 blocks
  (check "XUSB_PADCTL/IPFS/CFG/xHCI/DEV reset defaults match TRM"
         (list (soc-read32 #x7009F024) (soc-read32 #x70099000) (soc-read32 #x70099180)
               (soc-read32 #x70098000) (soc-read32 #x70090024) (soc-read32 #x70090420)
               (soc-read32 #x700D9000) (soc-read32 #x700D9180) (soc-read32 #x700D8000)
               (soc-read32 #x700D0000) (soc-read32 #x700D0058))
         '(#xE0000FFF 8 #x800E8E40 #x0FAC10DE #x00000801 #x00000200
           8 #x800E8E40 #x0FAD10DE #x00020001 0))
  ;; RO PCI vendor/device IDs and device controller SPARAM
  (w32 #x70098000 #xDEADBEEF)
  (w32 #x700D8000 #xDEADBEEF)
  (w32 #x700D0000 #xDEADBEEF)
  (check "XUSB host/dev PCI CFG_0 and dev SPARAM are RO"
         (list (soc-read32 #x70098000) (soc-read32 #x700D8000) (soc-read32 #x700D0000))
         '(#x0FAC10DE #x0FAD10DE #x00020001))
  ;; PADCTL UPHY PLL P0 status bits follow enable/cal bits
  (let ((lock-before (logbitp 15 (soc-read32 #x7009F360))))
    (w32 #x7009F360 (logior #x01900017 (ash 1 3)))
    (w32 #x7009F364 1)
    (w32 #x7009F37C (logior #x00070333 (ash 1 12)))
    (check "XUSB_PADCTL UPHY PLL P0 lock and calibration status bits follow enable"
           (list lock-before
                 (logbitp 15 (soc-read32 #x7009F360))
                 (logbitp 1 (soc-read32 #x7009F364))
                 (logbitp 31 (soc-read32 #x7009F37C)))
           '(nil t t t)))
  ;; Host Falcon CSB via ARU_C11_CSBRANGE (41Ch) + window 800h-9FFh
  (w32 #x7009841C (ash #x101A14 -9))
  (w32 #x70098814 5)
  (check "XUSB CSB L2IMEMOP_TRIG latches VLD in L2IMEMOP_RESULT"
         (soc-read32 #x70098818)
         #x80000005)
  ;; Start host Falcon (HLE) -> populates xHCI capability registers and clears CNR
  (w32 #x7009841C 0)
  (w32 #x70098900 2)
  (check "XUSB Falcon STARTCPU starts HLE firmware and populates xHCI caps"
         (list (soc-read32 #x70098900) (soc-read32 #x70090000) (soc-read32 #x70090004)
               (soc-read32 #x70090014) (soc-read32 #x70090018) (soc-read32 #x70090024))
         '(0 #x01000020 #x09000120 #x00000C00 #x00000800 1))
  ;; xHCI USBCMD.RS toggles HCH and HCRST resets operational registers
  (w32 #x70090020 1)
  (let ((sts-run (soc-read32 #x70090024)))
    (w32 #x70090020 2)
    (check "XUSB xHCI USBCMD.RS toggles HCH and HCRST resets op regs"
           (list sts-run (soc-read32 #x70090020) (soc-read32 #x70090024))
           '(0 0 1)))
  ;; R/W isolation across host/dev IPFS and dev EP_STCHG RW1C
  (w32 #x70099000 #x1234)
  (w32 #x700D0050 #xA)
  (w32 #x700D005C #x2)
  (check "XUSB host/dev IPFS AXI_BAR0_SZ isolation and dev EP_STCHG RW1C"
         (list (soc-read32 #x70099000) (soc-read32 #x700D9000)
               (soc-read32 #x700D0050) (soc-read32 #x700D005C))
         '(#x1234 8 #xA 8))
  ;; soc-reset restores XUSB blocks and stops HLE firmware
  (soc-reset)
  (check "soc-reset restores XUSB blocks and clears firmware state"
         (list (soc-read32 #x70090000) (soc-read32 #x70090024)
               (soc-read32 #x70099000) (soc-read32 #x700D0050)
               (soc-read32 #x700D005C) (logbitp 15 (soc-read32 #x7009F360)))
         '(0 #x801 8 0 0 nil))
  (check "xusb test unmapped count is 0" *soc-unmapped* 0))

(test-sysctr)
(test-xusb-blocks)
(format t "nx_xusb_sysctr: all passed~%")
