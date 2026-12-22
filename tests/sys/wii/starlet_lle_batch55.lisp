;;;; starlet_lle_batch55.lisp - Wii LLE Batch 55: Hollywood HW_TIMER/HW_ALARM 32-bit
;;;; wraparound/one-shot/disarm/immediate-fire dual IRQs, misc/PLL/OTP/HW_VERSION RO
;;;; mirror symmetry & subword non-relatch guard, Starlet SRAM subword/boot0 RO/SRNPROT
;;;; high-mirror & SCTLR.A alignment abort checks, and /dev/net/kd/time, /dev/stm/immediate,
;;;; /dev/di bounds and round-trip guards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; 1. Hollywood HW_TIMER / HW_ALARM 32-bit wraparound, one-shot, disarm, and immediate-fire dual IRQs.
;; UNVERIFIED against live Hollywood timer alarm edge timing.
(gc-reset)
(starlet-reset)
(sys.gc::hw-write32 #x010 #xFFFFFFF0)
(sys.gc::hw-write32 #x014 #x00000010)
(let ((p0 (logand (sys.gc::hw-read32 #x030) sys.gc::+hw-irq-timer+))
      (a0 (logand (sys.gc::hw-read32 #x038) sys.gc::+hw-irq-timer+)))
  (sys.gc::hw-write32 #x010 #x00000012)
  (let ((p1 (logand (sys.gc::hw-read32 #x030) sys.gc::+hw-irq-timer+))
        (a1 (logand (sys.gc::hw-read32 #x038) sys.gc::+hw-irq-timer+)))
    ;; Clear W1C and verify one-shot behavior.
    (sys.gc::hw-write32 #x030 sys.gc::+hw-irq-timer+)
    (sys.gc::hw-write32 #x038 sys.gc::+hw-irq-timer+)
    (sys.gc::hw-write32 #x010 #x00000020)
    (let ((p2 (logand (sys.gc::hw-read32 #x030) sys.gc::+hw-irq-timer+))
          (a2 (logand (sys.gc::hw-read32 #x038) sys.gc::+hw-irq-timer+)))
      ;; Disarm by writing 0 to HW_ALARM.
      (sys.gc::hw-write32 #x014 #x00000050)
      (sys.gc::hw-write32 #x014 0)
      (sys.gc::hw-write32 #x010 #x00000060)
      (let ((p3 (logand (sys.gc::hw-read32 #x030) sys.gc::+hw-irq-timer+))
            (a3 (logand (sys.gc::hw-read32 #x038) sys.gc::+hw-irq-timer+)))
        ;; Immediate fire when HW_ALARM equals current HW_TIMER.
        (sys.gc::hw-write32 #x014 #x00000060)
        (let ((p4 (logand (sys.gc::hw-read32 #x030) sys.gc::+hw-irq-timer+))
              (a4 (logand (sys.gc::hw-read32 #x038) sys.gc::+hw-irq-timer+)))
          (format t "timer: pre ~X/~X wrap ~X/~X oneshot ~X/~X disarm ~X/~X imm ~X/~X~%"
                  p0 a0 p1 a1 p2 a2 p3 a3 p4 a4))))))

;; 2. Hollywood SPARE/DIFLAGS/CLOCKS/RESETS/COMPAT/PLLAI/VERSION RO mirror symmetry
;; and HW_OTP_CMD subword non-relatch + HW_OTP_DATA RO guard.
;; UNVERIFIED against live Hollywood OTP/PLL register behavior.
(gc-reset)
(starlet-reset)
(starlet-mmio-write32 #x0D000180 #x11223344)
(starlet-mmio-write32 #x0D800184 #x55667788)
(starlet-mmio-write32 #x0D000188 #x99AABBCC)
(starlet-mmio-write32 #x0D800190 #x13579BDF)
(starlet-mmio-write32 #x0D000194 #xFFFFFFCF)
(starlet-mmio-write32 #x0D800198 #x2468ACE0)
(starlet-mmio-write32 #x0D0001CC #x00112233)
(starlet-mmio-write32 #x0D8001D0 #x44556677)
(starlet-mmio-write32 #x0D000214 #xDEADBEEF)
(starlet-set-otp-word 0 #xCAFEBABE)
(starlet-set-otp-word 31 #x01020304)
(starlet-mmio-write32 #x0D8001EC #x80000000)
(let ((otp0 (starlet-mmio-read32 #x0D0001F0)))
  (starlet-mmio-write32 #x0D0001F0 #xFFFFFFFF)
  ;; Subword write of byte 0 (#x1F = slot 31) must mask out bit 31 and NOT re-latch OTP data.
  (starlet-phys-write8 #x0D8001EC #x1F)
  (let ((otp-sub (starlet-mmio-read32 #x0D0001F0)))
    (starlet-mmio-write32 #x0D0001EC #x8000001F)
    (let ((otp31 (starlet-mmio-read32 #x0D8001F0))
          (rst-p (if (sys.gc::hw-ppc-in-reset-p) 1 0)))
      (format t "misc-regs: sp ~X/~X/~X clk ~X rst ~X/~D cmp ~X pll ~X/~X ver ~X otp ~X/~X/~X~%"
              (starlet-mmio-read32 #x0D800180)
              (starlet-mmio-read32 #x0D000184)
              (starlet-mmio-read32 #x0D800188)
              (starlet-mmio-read32 #x0D000190)
              (starlet-mmio-read32 #x0D800194)
              rst-p
              (starlet-mmio-read32 #x0D000198)
              (starlet-mmio-read32 #x0D8001CC)
              (starlet-mmio-read32 #x0D0001D0)
              (starlet-mmio-read32 #x0D800214)
              otp0 otp-sub otp31))))

;; 3. Starlet SRAM subword R/W, boot0 RO vs SRNPROT high-bank mirror, and CP15 SCTLR.A alignment aborts.
;; UNVERIFIED against live Starlet ARM926EJ-S alignment abort timing.
(gc-reset)
(starlet-reset)
(starlet-phys-write8  #x0D400010 #xAB)
(starlet-phys-write16 #x0D400012 #xCDEF)
(starlet-phys-write32 #x0D400014 #x12345678)
(starlet-boot0-write32 #x00000 #x89ABCDEF)
(starlet-phys-write32 #xFFFF0000 #x00000000)
(let ((b0-ro (starlet-phys-read32 #xFFFF0000)))
  (starlet-mmio-write32 #x0D80018C #x1000)
  (starlet-mmio-write32 #x0D800060 0)
  (starlet-phys-write32 #xFFFF0000 #x55AA33CC)
  (let ((hi-sram (starlet-sram-read32 #x10000)))
    (setf (aref (arm-cp15 *starlet*) +cp15-control+) #x2002)
    (let ((v16 (starlet-read16 #x10000001))
          (f1  *starlet-mmu-faults*)
          (df1 (aref (arm-cp15 *starlet*) +cp15-dfsr+))
          (fa1 (aref (arm-cp15 *starlet*) +cp15-far+)))
      (setf (arm-exc *starlet*) 0)
      (starlet-write32 #x10000002 #xDEADBEEF)
      (let ((f2     *starlet-mmu-faults*)
            (df2    (aref (arm-cp15 *starlet*) +cp15-dfsr+))
            (fa2    (aref (arm-cp15 *starlet*) +cp15-far+))
            (ex2-ok (if (= (arm-exc *starlet*) +exc-alignment+) 1 0)))
        (format t "sram-align: rw ~X/~X/~X b0 ~X hi ~X a16 ~X/~D/~X/~X a32 ~D/~X/~X/~D~%"
                (starlet-phys-read8  #x0D400010)
                (starlet-phys-read16 #x0D400012)
                (starlet-phys-read32 #x0D400014)
                b0-ro hi-sram
                v16 f1 df1 fa1
                f2 df2 fa2 ex2-ok)))))

;; 4. IOS /dev/net/kd/time, /dev/stm/immediate, and /dev/di round-trips and wrap guards.
;; UNVERIFIED against live IOS error codes for wrapping pointers.
(gc-reset)
(starlet-reset)
(let ((inb  #x10025000)
      (outb #x10025040))
  (sys.gc::gc-write32 inb #x12345678)
  (let ((k-sr (sys.gc::ios-kd-time-ioctl #x17 inb 4 outb 4)))
    (sys.gc::gc-write32 inb #x00000001)
    (sys.gc::gc-write32 (+ inb 4) #x00000E10)
    (let ((k-so  (sys.gc::ios-kd-time-ioctl #x18 inb 8 outb 4))
          (k-gu  (sys.gc::ios-kd-time-ioctl #x14 0 0 outb 12))
          (u-hi  (sys.gc::gc-read32 (+ outb 4)))
          (u-lo  (sys.gc::gc-read32 (+ outb 8)))
          (k-gt  (sys.gc::ios-kd-time-ioctl #x15 0 0 outb 12))
          (rtc   (sys.gc::gc-read32 (+ outb 8)))
          (k-ge  (sys.gc::ios-kd-time-ioctl #x19 0 0 outb 8))
          (k-wrp (sys.gc::ios-kd-time-ioctl #x14 0 0 #xFFFFFFF8 12)))
      (sys.gc::gc-write32 inb 3)
      (let ((s-dim (sys.gc::ios-stm-ioctl #x5001 inb 4 outb 4))
            (s-get (sys.gc::ios-stm-ioctl #x5002 0 0 outb 4))
            (dim-v (sys.gc::gc-read32 outb))
            (s-ver (sys.gc::ios-stm-ioctl #x7001 0 0 outb 4))
            (s-wrp (sys.gc::ios-stm-ioctl #x7001 0 0 #xFFFFFFFF 4))
            (s-sht (sys.gc::ios-stm-ioctl #x7001 0 0 outb 2))
            (d-inq (sys.gc::ios-handle-di-ioctl #x12 0 0 outb 32))
            (inq-w (sys.gc::gc-read32 (+ outb 4)))
            (d-cvr (sys.gc::ios-handle-di-ioctl #x88 0 0 outb 4))
            (cvr-v (sys.gc::gc-read32 outb))
            (d-wrp (sys.gc::ios-handle-di-ioctl #x12 0 0 #xFFFFFFF0 32)))
        (format t "ios-misc: kd ~D/~D/~D/~X/~X/~D/~X/~D/~X stm ~D/~D/~D/~D/~X/~X di ~D/~X/~D/~D/~X~%"
                k-sr k-so k-gu u-hi u-lo k-gt rtc k-ge k-wrp
                s-dim s-get dim-v s-ver s-wrp s-sht
                d-inq inq-w d-cvr cvr-v d-wrp)))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
