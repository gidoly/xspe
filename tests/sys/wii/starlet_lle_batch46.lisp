;;;; starlet_lle_batch46.lisp - Wii LLE Batch 46: Hollywood EHCI HCRESET full
;;;; state reset & dual-IRQ deassertion, OHCI0 HCR controller reset & OHCI1
;;;; isolation, SDHC0 CMD8/non-RAM SDMA/SW_RESET_ALL & SDHC1 isolation, and
;;;; HW_OTP_CMD index wrap / RO HW_OTP_DATA & HW_VERSION / HW_RESETS hold.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; 1. Hollywood EHCI HCRESET (0D040010h bit 1) resets operational state,
;;    self-clears, re-asserts HCHalted, and clears PPC/ARM EHCI IRQ flags.
;; UNVERIFIED against live Hollywood EHCI hardware.
(gc-reset)
(starlet-reset)
(arm-bus-write32 #x0D040010 #x00000001) ; USBCMD.RS = 1
(arm-bus-write32 #x0D040018 #x0000003F) ; USBINTR all enabled
(setq sys.gc::*hw-ehci-sts* #x00000005)
(sys.gc::hw-ehci-update-irq)
(arm-bus-write32 #x0D04001C #x00001234) ; FRINDEX
(arm-bus-write32 #x0D040024 #x10010000) ; PERIODICLISTBASE
(arm-bus-write32 #x0D040028 #x10020000) ; ASYNCLISTADDR
(arm-bus-write32 #x0D040050 #x00000001) ; CONFIGFLAG
(arm-bus-write32 #x0D040054 #x00001005) ; PORTSC[0]
(arm-bus-write32 #x0D040060 #x00001005) ; PORTSC[3]
(arm-bus-write32 #x0D80003C sys.gc::+hw-irq-ehci+)
(let ((sts0 (arm-bus-read32 #x0D040014))
      (pf0 (ldb (byte 1 4) sys.gc::*hw-ppc-irq-flag*))
      (af0 (ldb (byte 1 4) sys.gc::*hw-arm-irq-flag*))
      (al0 (arm-irq-line *starlet*)))
  (arm-bus-write32 #x0D040010 #x00000002) ; HCRESET
  (format t "ehci-rst: pre ~X/~D/~D/~D cmd ~X sts ~X regs ~X/~X/~X/~X/~X ports ~X/~X irq ~D/~D/~D~%"
          sts0 pf0 af0 al0
          (arm-bus-read32 #x0D040010)
          (arm-bus-read32 #x0D040014)
          (arm-bus-read32 #x0D040018)
          (arm-bus-read32 #x0D04001C)
          (arm-bus-read32 #x0D040024)
          (arm-bus-read32 #x0D040028)
          (arm-bus-read32 #x0D040050)
          (arm-bus-read32 #x0D040054)
          (arm-bus-read32 #x0D040060)
          (ldb (byte 1 4) sys.gc::*hw-ppc-irq-flag*)
          (ldb (byte 1 4) sys.gc::*hw-arm-irq-flag*)
          (arm-irq-line *starlet*)))

;; 2. Hollywood OHCI0 HCR (0D050008h bit 0) resets all OHCI0 regs & IRQs while
;;    leaving OHCI1 (0D060000h) state and IRQ flags untouched.
;; UNVERIFIED against live Hollywood OHCI hardware.
(gc-reset)
(starlet-reset)
(arm-bus-write32 #x0D050004 #x00000080)
(arm-bus-write32 #x0D050010 #x80000004)
(setf (aref sys.gc::*hw-ohci-intsts* 0) #x00000004)
(arm-bus-write32 #x0D050018 #x10030000)
(arm-bus-write32 #x0D050034 #x27782EDF)
(arm-bus-write32 #x0D050050 #x00008000)
(arm-bus-write32 #x0D050054 #x00000103)
(arm-bus-write32 #x0D050058 #x00000105)
(sys.gc::hw-ohci-update-irq 0)
(arm-bus-write32 #x0D060004 #x00000090)
(arm-bus-write32 #x0D060010 #x80000004)
(setf (aref sys.gc::*hw-ohci-intsts* 1) #x00000004)
(arm-bus-write32 #x0D060018 #x10031000)
(arm-bus-write32 #x0D060034 #x27782EDF)
(arm-bus-write32 #x0D060050 #x00008000)
(arm-bus-write32 #x0D060054 #x00000103)
(arm-bus-write32 #x0D060058 #x00000105)
(sys.gc::hw-ohci-update-irq 1)
(let ((p5 (ldb (byte 1 5) sys.gc::*hw-ppc-irq-flag*))
      (a5 (ldb (byte 1 5) sys.gc::*hw-arm-irq-flag*))
      (p6 (ldb (byte 1 6) sys.gc::*hw-ppc-irq-flag*))
      (a6 (ldb (byte 1 6) sys.gc::*hw-arm-irq-flag*)))
  (arm-bus-write32 #x0D050008 #x00000001) ; OHCI0 HCR
  (format t "ohci-rst: pre ~D/~D/~D/~D o0 ~X/~X/~X/~X/~X/~X/~X/~X/~X o1 ~X/~X/~X/~X irq ~D/~D/~D/~D~%"
          p5 a5 p6 a6
          (arm-bus-read32 #x0D050004)
          (arm-bus-read32 #x0D050008)
          (arm-bus-read32 #x0D05000C)
          (arm-bus-read32 #x0D050010)
          (arm-bus-read32 #x0D050018)
          (arm-bus-read32 #x0D050034)
          (arm-bus-read32 #x0D050050)
          (arm-bus-read32 #x0D050054)
          (arm-bus-read32 #x0D050058)
          (arm-bus-read32 #x0D060004)
          (arm-bus-read32 #x0D060018)
          (arm-bus-read32 #x0D060050)
          (arm-bus-read32 #x0D060054)
          (ldb (byte 1 5) sys.gc::*hw-ppc-irq-flag*)
          (ldb (byte 1 5) sys.gc::*hw-arm-irq-flag*)
          (ldb (byte 1 6) sys.gc::*hw-ppc-irq-flag*)
          (ldb (byte 1 6) sys.gc::*hw-arm-irq-flag*)))

;; 3. Hollywood SDHC0 CMD8 R7 echo & INT_STATUS_EN gating, non-RAM SDMA guard,
;;    and SW_RESET_ALL (0D07002Ch bit 24) with SDHC1 isolation.
;; UNVERIFIED against live Hollywood SDHC hardware.
(gc-reset)
(starlet-reset)
(arm-bus-write32 #x0D070008 #x000001AA)
(arm-bus-write32 #x0D07000C #x08000000) ; CMD8 with INT_STATUS_EN = 0
(let ((r0a (arm-bus-read32 #x0D070010))
      (st0a (arm-bus-read32 #x0D070030)))
  (arm-bus-write32 #x0D070034 #x00000003) ; INT_STATUS_EN
  (arm-bus-write32 #x0D070038 #x00000003) ; INT_SIGNAL_EN
  (arm-bus-write32 #x0D070008 #x00000255)
  (arm-bus-write32 #x0D07000C #x08000000) ; CMD8 enabled
  (let ((r0b (arm-bus-read32 #x0D070010))
        (st0b (arm-bus-read32 #x0D070030))
        (p7a (ldb (byte 1 7) sys.gc::*hw-ppc-irq-flag*))
        (a7a (ldb (byte 1 7) sys.gc::*hw-arm-irq-flag*)))
    (arm-bus-write32 #x0D070000 #x20000000) ; non-RAM SYSADDR
    (arm-bus-write32 #x0D070004 #x00010004) ; BLKCNT=1, BLKSIZE=4
    (arm-bus-write32 #x0D070008 #x00000000)
    (arm-bus-write32 #x0D07000C #x11200011) ; CMD17 read + DATA_PRESENT + DMA_EN
    (let ((r0c (arm-bus-read32 #x0D070010))
          (sa (arm-bus-read32 #x0D070000))
          (st0c (arm-bus-read32 #x0D070030)))
      ;; Arm SDHC1 IRQ before resetting SDHC0.
      (arm-bus-write32 #x0D080034 #x00000001)
      (arm-bus-write32 #x0D080038 #x00000001)
      (arm-bus-write32 #x0D08000C #x00000000)
      (arm-bus-write32 #x0D07002C #x01000000) ; SDHC0 SW_RESET_ALL
      (format t "sdhc-rst: c8 ~X/~X/~X/~X/~D/~D dma ~X/~X/~X s0 ~X/~X/~X/~X/~X/~X/~X irq ~D/~D/~X/~D/~D~%"
              r0a st0a r0b st0b p7a a7a
              r0c sa st0c
              (arm-bus-read32 #x0D070000)
              (arm-bus-read32 #x0D070004)
              (arm-bus-read32 #x0D070010)
              (arm-bus-read32 #x0D070030)
              (arm-bus-read32 #x0D070034)
              (arm-bus-read32 #x0D070038)
              (arm-bus-read32 #x0D07002C)
              (ldb (byte 1 7) sys.gc::*hw-ppc-irq-flag*)
              (ldb (byte 1 7) sys.gc::*hw-arm-irq-flag*)
              (arm-bus-read32 #x0D080030)
              (ldb (byte 1 8) sys.gc::*hw-ppc-irq-flag*)
              (ldb (byte 1 8) sys.gc::*hw-arm-irq-flag*)))))

;; 4. Hollywood HW_OTP_CMD index wrap (bits 4:0), RO HW_OTP_DATA/HW_VERSION,
;;    and HW_RESETS active-low RSTB_CPU/SRSTB_CPU Broadway hold in starlet-step-dual.
;; UNVERIFIED against live Hollywood OTP/reset hardware.
(gc-reset)
(starlet-reset)
(starlet-set-otp-word 3 #x13579BDF)
(starlet-set-otp-word 31 #x2468ACE0)
(arm-bus-write32 #x0D8001EC #x80000023) ; wraps bit 5 -> slot 3
(let ((o3 (arm-bus-read32 #x0D8001F0)))
  (arm-bus-write32 #x0D8001EC #x8000003F) ; wraps bit 5 -> slot 31
  (arm-bus-write32 #x0D8001F0 #xDEADBEEF) ; RO
  (arm-bus-write32 #x0D800214 #x99999999) ; RO
  (let ((o31 (arm-bus-read32 #x0D8001F0))
        (ver (arm-bus-read32 #x0D800214)))
    (arm-bus-write32 #x0D800194 #x00000000)
    (let ((r0 (if (sys.gc::hw-ppc-in-reset-p) 1 0)))
      (arm-bus-write32 #x0D800194 #x00000010)
      (let ((r1 (if (sys.gc::hw-ppc-in-reset-p) 1 0)))
        (arm-bus-write32 #x0D800194 #x00000020)
        (let ((r2 (if (sys.gc::hw-ppc-in-reset-p) 1 0)))
          (arm-bus-write32 #x0D800194 #x00000030)
          (let ((r3 (if (sys.gc::hw-ppc-in-reset-p) 1 0)))
            (arm-bus-write32 #x0D800194 #x00000010)
            (let ((n0 sys.gc::*now*)
                  (cpi sys.gc::*cpi*))
              (starlet-step-dual 2 0)
              (format t "otp-rst: otp ~8,'0X/~8,'0X ver ~8,'0X rst ~D/~D/~D/~D hold ~D/~D~%"
                      o3 o31 ver r0 r1 r2 r3
                      (if (= (- sys.gc::*now* n0) (* 2 cpi)) 1 0)
                      *starlet-ppc-was-reset*))))))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
