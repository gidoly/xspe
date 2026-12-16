;;;; w12_tegra.lisp - Wave 12 Tegra X1 LLE register & IRQ tests (DFLL reset table, MC/EMC IRQ & MRR, APBDMA CHAN_WT, I2C reset & INT_SET, TSEC IDLESTATE).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.soc.tegra)

(defparameter *w12-tegra-fails* 0)

(defun w12-check (label got want)
  (let ((ok (equal got want)))
    (format t "~:[FAIL~;ok~] ~A~:[ (got ~S, want ~S)~;~2*~]~%" ok label ok got want)
    (unless ok (incf *w12-tegra-fails*))))

(defconstant +all+ #xFFFFFFFF)

;;; ---- 1. DFLL: T210 CL-DVFS reset table (UNVERIFIED) ----
(let ((d (make-tegra-dfll)))
  (tdfll-reset d)
  (w12-check "dfll T210 reset CONFIG/PARAMS/FREQ_REQ/DROOP/OUTPUT_CFG/I2C_CFG"
             (list (tdfll-read d #x04 0) (tdfll-read d #x08 0) (tdfll-read d #x14 0)
                   (tdfll-read d #x1C 0) (tdfll-read d #x20 0) (tdfll-read d #x40 0))
             '(#x00000006 #x000000F0 #x0000FF40 #x00000810 #x50200000 #x0010F000))
  (w12-check "dfll T210 reset THROTTLE/CC4/CLK_DIVISOR"
             (list (tdfll-read d #x64 0) (tdfll-read d #x68 0) (tdfll-read d #x74 0) (tdfll-read d #x16C 0))
             '(#x00000006 #xFF402000 #x00000101 #x00190001)))

;;; ---- 2. EMC: temc-reset, INTMASK/INTSTATUS IRQ, MR6 (UNVERIFIED) ----
(let ((e (make-tegra-emc)))
  (temc-reset e)
  (w12-check "emc reset clears dev-irq" (dev-irq e) 0)
  (temc-write e #x04 #x10 +all+)
  (w12-check "emc INTMASK CLKCHANGE_COMPLETE raises dev-irq" (dev-irq e) 0)
  (temc-write e #x00 #x10 +all+)
  (w12-check "emc INTSTATUS W1C keeps dev-irq clear" (dev-irq e) 0)
  (temc-write e #xEC (ash 6 16) +all+)
  (w12-check "emc MR6 Erista Samsung HB-MGCH revision byte" (logand (temc-read e #xEC) #xFF) #x05)
  (temc-write e #xEC (ash 8 16) +all+)
  (w12-check "emc MR8 density preserved" (logand (temc-read e #xEC) #xFF) #x10)
  (temc-reset e)
  (w12-check "emc temc-reset clears INTMASK and MRR"
             (list (temc-read e #x04) (temc-read e #xEC) (dev-irq e))
             '(0 0 0)))

;;; ---- 3. APB DMA: T210 CHAN_WT_REG0..3 reset values (UNVERIFIED) ----
(let ((a (make-tegra-apbdma)))
  (tapb-reset a)
  (w12-check "apbdma CHAN_WT_REG0..3 reset to 0x11111111"
             (list (tapb-read a #x44) (tapb-read a #x48) (tapb-read a #x4C) (tapb-read a #x50))
             '(#x11111111 #x11111111 #x11111111 #x11111111)))

;;; ---- 4. I2C: T210 reset defaults & INTERRUPT_SET (0x78) (UNVERIFIED) ----
(let ((c (make-tegra-i2c)))
  (ti2c-reset c)
  (w12-check "i2c T210 reset SL_CNFG, CLK_DIVISOR, BUS_CLEAR_CONFIG"
             (list (ti2c-read c #x20) (ti2c-read c #x6C) (ti2c-read c #x84))
             '(#x00000004 #x00190001 #x00090004))
  (ti2c-write c #x64 #x80 +all+)
  (ti2c-write c #x78 #x80 +all+)
  (w12-check "i2c INTERRUPT_SET raises INT_STATUS bit 7 and dev-irq"
             (list (logand (ti2c-read c #x68) #x80) (dev-irq c))
             '(#x80 1))
  (ti2c-write c #x68 #x80 +all+)
  (w12-check "i2c INT_STATUS W1C clears bit 7 and dev-irq"
             (list (logand (ti2c-read c #x68) #x80) (dev-irq c))
             '(0 0)))

;;; ---- 5. TSEC: FALCON_IDLESTATE (UNVERIFIED) ----
(let ((ts (make-tegra-tsec)))
  (ttsec-reset ts)
  (w12-check "tsec FALCON_IDLESTATE reads idle (0)" (ttsec-read ts #x104C) 0))

;;; ---- 6. DSI: panel DCS brightness, CTRL, CABC, inversion, SWRESET (UNVERIFIED) ----
(defun w12-dsi-read1 (s cmd)
  (tdsi-write s (* 4 #x0A) (logior #x37 (ash 1 8)) +all+)
  (tdsi-write s (* 4 #x13) 2 +all+)
  (tdsi-write s (* 4 #x0A) (logior #x06 (ash cmd 8)) +all+)
  (tdsi-write s (* 4 #x13) 2 +all+)
  (tdsi-write s (* 4 #x0F) 8 +all+)
  (tdsi-read s (* 4 #x09))
  (tdsi-read s (* 4 #x09))
  (logand (tdsi-read s (* 4 #x09)) #xFF))

(let ((s (make-tegra-dsi)))
  (tdsi-reset s)
  (tdsi-write s (* 4 #x0A) (logior #x15 (ash #x51 8) (ash #xC8 16)) +all+)
  (tdsi-write s (* 4 #x0A) (logior #x15 (ash #x53 8) (ash #x24 16)) +all+)
  (tdsi-write s (* 4 #x0A) (logior #x15 (ash #x55 8) (ash #x02 16)) +all+)
  (tdsi-write s (* 4 #x0A) (logior #x05 (ash #x21 8)) +all+)
  (tdsi-write s (* 4 #x13) 2 +all+)
  (w12-check "dsi DCS WRDISBV/WRCTRLD/WRCABC/INVON readback"
             (list (w12-dsi-read1 s #x52) (w12-dsi-read1 s #x54)
                   (w12-dsi-read1 s #x56) (w12-dsi-read1 s #x0D))
             '(#xC8 #x24 #x02 #x20))
  (tdsi-write s (* 4 #x0A) (logior #x05 (ash #x01 8)) +all+)
  (tdsi-write s (* 4 #x13) 2 +all+)
  (w12-check "dsi DCS SWRESET clears panel brightness, CTRL, CABC, inversion, power"
             (list (w12-dsi-read1 s #x0A) (w12-dsi-read1 s #x52) (w12-dsi-read1 s #x54)
                   (w12-dsi-read1 s #x56) (w12-dsi-read1 s #x0D))
             '(#x80 0 0 0 0)))

(when (/= *w12-tegra-fails* 0)
  (error "w12_tegra failed: ~D checks failed" *w12-tegra-fails*))
