;;;; parts.lisp - the I2C parts of the Switch's board, each a kind of the register-addressed slave.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each part is the baseline slave (i2c.lisp) with what it adds: the values
;;;; its registers hold after reset, and the registers that do something.
;;;; The register numbers and the values a driver checks come from the
;;;; parts' datasheets as [HEKATE]'s bdk/power and bdk/thermal headers name
;;;; them (the datasheets themselves were not read here: *unverified*).
;;;; A value that a datasheet would give as a measurement (a temperature,
;;;; a cell voltage, a charge) is the model's own choice of a powered
;;;; handheld on a full battery, said so where it is set.

(in-package :dev.bus.i2c)

;;; ---- MAX77620: the PMIC ------------------------------------------------------------------------
;;; MAX77620 registers as [HEKATE] bdk/power/max77620.h names them: STATSD
;;; (14h) has a bit set for each step-down regulator that is NOT in
;;; regulation; each LDO's CFG2 (LDOn at 24h + 2n) has POK (bit 3) while it
;;; is; CID4 (5Ch) is the OTP version, 35h on the original Switch's part
;;; (max7762x.c checks it before it sets its defaults).

(defconstant +max77620-irqtop+ #x05)
(defconstant +max77620-statsd+ #x14)
(defconstant +max77620-sd0+ #x16)
(defconstant +max77620-sd3+ #x19)
(defconstant +max77620-ldo0-cfg1+ #x23)
(defconstant +max77620-ldo0-cfg2+ #x24)
(defconstant +max77620-ldo8-cfg2+ #x34)
(defconstant +max77620-onoffcnfg1+ #x41)
(defconstant +max77620-cid4+ #x5C)

;; Observable MAX77620 ONOFFCNFG1 latches: SFT_RST (bit 7) and PWR_OFF (bit 1) (UNVERIFIED live boot)
(declaim (type u32 *max77620-sft-rst* *max77620-pwr-off*))
(defparameter *max77620-sft-rst* 0)
(defparameter *max77620-pwr-off* 0)

(defun max77620-reset (bus i)
  (declare (type i2c-bus bus) (type u32 i))
  (setq *max77620-sft-rst* 0 *max77620-pwr-off* 0)
  (setf (i2c-reg8 bus i +max77620-irqtop+) 0)
  (setf (i2c-reg8 bus i +max77620-statsd+) 0)
  (dotimes (n 9)                                  ; LDO0-LDO8: in regulation
    (setf (i2c-reg8 bus i (+ +max77620-ldo0-cfg2+ (* 2 n))) #x08))
  (setf (i2c-reg8 bus i +max77620-cid4+) #x35)
  nil)

(defun max77620-written (bus i reg)
  (declare (type i2c-bus bus) (type u32 i reg))
  (let ((v (i2c-reg8 bus i reg)))
    (cond
      ;; SD0..3 (16h..19h): non-zero voltage clears STATSD bit n (in regulation); 0 sets bit n
      ((and (>= reg +max77620-sd0+) (<= reg +max77620-sd3+))
       (let ((bit (ash 1 (- reg +max77620-sd0+)))
             (st (i2c-reg8 bus i +max77620-statsd+)))
         (setf (i2c-reg8 bus i +max77620-statsd+)
               (if (= v 0) (logior st bit) (logand st (lognot bit))))))
      ;; CNFG1_LDO0..8 (23h + 2n) / CNFG2_LDO0..8 (24h + 2n): update POK (bit 3 in CFG2)
      ((and (>= reg +max77620-ldo0-cfg1+) (<= reg +max77620-ldo8-cfg2+))
       (if (= (logand (- reg +max77620-ldo0-cfg1+) 1) 0)
           (let ((cfg2-reg (+ reg 1))
                 (cfg2 (i2c-reg8 bus i (+ reg 1))))
             (setf (i2c-reg8 bus i cfg2-reg)
                   (if (/= (logand v #xC0) 0)
                       (logior cfg2 #x08)
                       (logand cfg2 (lognot #x08)))))
           (when (/= (logand (i2c-reg8 bus i (- reg 1)) #xC0) 0)
             (setf (i2c-reg8 bus i reg) (logior v #x08)))))
      ;; ONOFFCNFG1 (41h): bit 7 SFT_RST (latched & self-clearing), bit 1 PWR_OFF (latched)
      ((= reg +max77620-onoffcnfg1+)
       (when (logbitp 7 v)
         (setq *max77620-sft-rst* 1)
         (setf (i2c-reg8 bus i +max77620-onoffcnfg1+) (logand v #x7F)))
       (when (logbitp 1 v)
         (setq *max77620-pwr-off* 1)))))
  nil)

(defun max77620-read (bus i reg)
  (declare (type i2c-bus bus) (type u32 i reg))
  ;; IRQTOP (05h): read-to-clear
  (when (= reg +max77620-irqtop+)
    (setf (i2c-reg8 bus i +max77620-irqtop+) 0))
  nil)

;;; ---- MAX77620's real-time clock, at its own address --------------------------------------------
;;; MAX77620 RTC registers as [HEKATE] bdk/rtc/max77620-rtc.h names them:
;;; UPDATE0 (04h): WRITE_UPDATE (bit 0) moves the written time registers
;;; (07h-0Dh) into the counter, READ_UPDATE (bit 4) the counter into them;
;;; both bits clear themselves. An update takes up to 16 ms: [LINUXRTC]
;;; rtc-max77686.c waits 16000 us after it asks for one on the MAX77620,
;;; [HEKATE] max77620-rtc.c 16 ms; neither reads UPDATE1. UPDATE1 (05h)
;;; holds the update done flags: here UDF (bit 0) for a write update and
;;; RBUDF (bit 1) for a read update; an update request clears them and
;;; sets its own; a read does not clear them. Horizon's pcv, after a read
;;; update, waits 20 ms and polls 05h until bit 1 is set (seen in its I2C
;;; traffic: 00h, 01h, 10h and 11h each polled until its time-out, 02h
;;; and FFh taken at the first read). The bit names and UDF's place are
;;; *(unverified)*: no public source gives UPDATE1's bits (Linux's
;;; max77686-private.h has 05h as reserved on the MAX77686), and the
;;; MAX77620 datasheet was not read (the reason: analog.com and the
;;; mirrors refuse automated clients). The counter here is the registers
;;; themselves: no time passes on it; each update is done at once, not
;;; after its 16 ms (no reader polls sooner).

(defconstant +max77620-rtc-update0+ #x04)
(defconstant +max77620-rtc-update1+ #x05)

(defun max77620-rtc-reset (bus i)
  (declare (type i2c-bus bus) (type u32 i))
  (setf (i2c-reg8 bus i #x03) #x03)               ; CONTROL: binary, 24-hour
  nil)

(defun max77620-rtc-written (bus i reg)
  (declare (type i2c-bus bus) (type u32 i reg))
  (when (= reg +max77620-rtc-update0+)
    (let ((v (i2c-reg8 bus i reg)))
      (unless (= (logand v #x11) 0)
        (setf (i2c-reg8 bus i +max77620-rtc-update1+) (logior (if (logbitp 0 v) 1 0) (if (logbitp 4 v) 2 0))))
      (setf (i2c-reg8 bus i reg) (logand v #xEE))))
  nil)

;;; ---- MAX77621: a CPU or GPU regulator ----------------------------------------------------------
;;; MAX77621 registers: VOUT_REG (00h), VOUT_DVS_REG (01h), CONTROL1_REG (02h),
;;; CONTROL2_REG (03h), CONFIG_REG (04h), CHIPID1_REG (05h = 21h), CHIPID2_REG (06h = 01h)
;;; (UNVERIFIED live boot).

(defun max77621-reset (bus i)
  (declare (type i2c-bus bus) (type u32 i))
  (setf (i2c-reg8 bus i #x00) #xB7                ; VOUT_REG: enabled, default rail voltage
        (i2c-reg8 bus i #x01) #xB7                ; VOUT_DVS_REG
        (i2c-reg8 bus i #x02) #x00                ; CONTROL1_REG
        (i2c-reg8 bus i #x03) #x00                ; CONTROL2_REG
        (i2c-reg8 bus i #x04) #x00                ; CONFIG_REG
        (i2c-reg8 bus i #x05) #x21                ; CHIPID1_REG
        (i2c-reg8 bus i #x06) #x01)               ; CHIPID2_REG
  nil)

;;; ---- BQ24193: the charger ----------------------------------------------------------------------
;;; BQ24193: eleven 8-bit registers, each read back as written.

(defun bq24193-reset (bus i)
  (declare (type i2c-bus bus) (type u32 i) (ignorable bus i))
  nil)

;;; ---- MAX17050: the fuel gauge ------------------------------------------------------------------
;;; MAX17050: 16-bit registers, low byte first on the bus ([HEKATE]
;;; bdk/power/max17050.h): RepSOC (06h) in 1/256 %, TEMP (08h) in 1/256 °C,
;;; VCELL (09h) and AvgVCELL (19h) in 78.125 µV *(unverified)*, AvgCurrent
;;; (0Bh). The model's battery: full (100 %), 25 °C, 4.2 V, no current.

(defun max17050-reset (bus i)
  (declare (type i2c-bus bus) (type u32 i))
  (i2c-set-reg16 bus i #x06 #x6400)               ; RepSOC 100 %
  (i2c-set-reg16 bus i #x08 #x1900)               ; TEMP 25 °C
  (i2c-set-reg16 bus i #x09 #xD200)               ; VCELL 4.2 V
  (i2c-set-reg16 bus i #x19 #xD200)               ; AvgVCELL
  nil)

;;; ---- TMP451: the temperature sensor ------------------------------------------------------------
;;; TMP451: ([HEKATE] bdk/thermal/tmp451.h): the local (PCB, 00h) and
;;; remote (SoC, 01h) temperatures in whole °C, their fractions at 15h and
;;; 10h. The model's temperatures: 30 °C on the board, 40 °C on the SoC.

(defun tmp451-reset (bus i)
  (declare (type i2c-bus bus) (type u32 i))
  (setf (i2c-reg8 bus i #x00) 30 (i2c-reg8 bus i #x01) 40)
  nil)
;;; ---- BM92T36: the USB Power Delivery controller -------------------------------------------------
;;; BM92T36 ([HEKATE] bdk/power/bm92t36.c, bm92t36_get_version): 16-bit registers, low byte first;
;;; FW_TYPE (4Bh) reads 03h then 06h (version 36h), MAN_ID (4Dh) 04B5h (ROHM), DEV_ID (4Eh) 03B0h.
;;; STATUS1 (03h) has INSERT (bit 7) clear: no cable is in the port, the model's choice of a handheld on
;;; its battery. At reset, ALERT_STATUS (02h) asserts power-on PLUGPULL (0008h, active-low ALERT pin
;;; asserted until cleared on read; alula/tegra_slopemu bm92t36.c, UNVERIFIED). A command written to
;;; COMMAND (05h, the code twice: SYS_RESET 0D0Dh ...) completes at once: ALERT_STATUS (02h) CMD_DONE
;;; (bit 2), STATUS1's LASTCMD (6:4) 0, complete; a read of ALERT_STATUS clears it
;;; ([L4TBM92] bm92txx.c: ALERT_CMD_DONE, STATUS1_LASTCMD, bm92t_system_reset_auto's "Clear alerts" read).

(defun bm92t36-reset (bus i)
  (declare (type i2c-bus bus) (type u32 i))
  (i2c-set-reg16 bus i #x02 #x0008)               ; ALERT_STATUS: power-on PLUGPULL alert (alula/tegra_slopemu bm92t36.c, UNVERIFIED)
  (i2c-set-reg16 bus i #x4B #x0603)               ; FW_TYPE: version 36h
  (i2c-set-reg16 bus i #x4D #x04B5)               ; MAN_ID: ROHM
  (i2c-set-reg16 bus i #x4E #x03B0)               ; DEV_ID: BM92T
  nil)

(defun bm92t36-written (bus i reg)
  (declare (type i2c-bus bus) (type u32 i reg))
  (when (= reg #x05)
    ;; SYS_RESET (0D0Dh): the part starts again and reports the port anew, a pull (PLUGPULL, bit 3) with
    ;; STATUS1's INSERT clear *(unverified: the model's reading of a reset with no cable)*
    (i2c-set-reg16 bus i #x02 (logior (i2c-reg16 bus i #x02) 4 (if (= (i2c-reg16 bus i #x05) #x0D0D) 8 0)))
    (i2c-set-reg16 bus i #x03 (logand (i2c-reg16 bus i #x03) (lognot #x70))))
  nil)

(defun bm92t36-read (bus i reg)
  (declare (type i2c-bus bus) (type u32 i reg))
  (when (= reg #x02) (i2c-set-reg16 bus i #x02 0))
  nil)
