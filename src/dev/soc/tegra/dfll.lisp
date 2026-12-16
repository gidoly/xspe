;;;; dfll.lisp - Tegra's DFLL (CL-DVFS): the CPU clock's closed loop, and its monitor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The registers ([T210TRM] 6.1, "CL-DVFS Registers"; [LINUXDFLL]
;;;; clk-dfll.c uses the same):
;;;;
;;;;   00h CTRL: MODE (1:0): 0 disabled, 1 open loop, 2 closed loop (6.1.1)
;;;;   04h CONFIG: DIV (7:0), the loop's sample rate divider (6.1.2)
;;;;   14h FREQ_REQ: MULT (6:0), FREQ_VALID (7), SCALE (15:8),
;;;;       FORCE (27:16), FORCE_ENABLE (28) (6.1.6)
;;;;   20h OUTPUT_CFG: I2C_ENABLE (30), the output's SAFE, MAX and MIN
;;;;       (29:24, 21:16, 13:8) (6.1.9)
;;;;   24h OUTPUT_FORCE: VALUE (5:0), ENABLE (6) (6.1.10)
;;;;   28h MONITOR_CTRL: the monitor's source, 6 the DVCO's frequency (6.1.11)
;;;;   2Ch MONITOR_DATA: VAL (15:0), NEW (16), read only (6.1.12)
;;;;   48h I2C_STS: REQ_PENDING (0), I2C_LAST_VALUE (6:1), the last output
;;;;       sent to the PMIC, read only (6.1.15)
;;;;
;;;; In the closed loop the DVCO runs at MULT x (the reference / 2)
;;;; ([T210TRM] 6.1.6), and the monitor counts its cycles in 4 cycles of
;;;; the reference (the unit of DROOP_CTRL's MIN_FREQ, 6.1.8; [LINUXDFLL]
;;;; REF_CLK_CYC_PER_DVCO_SAMPLE, dfll_calc_monitored_rate), so VAL =
;;;; 2 x MULT. The reference is 51 MHz ([LINUXDFLL] REF_CLOCK_RATE). The
;;;; loop's sample rate is the reference divided by 32 x DIV ([T210TRM]
;;;; 6.1.2). The monitor gives the sample that ended last: VAL "is updated
;;;; every sample period" while a source is selected, and NEW "is set to
;;;; '1' whenever a new sample is generated" and is "cleared on reads"
;;;; ([T210TRM] 6.1.12). The maintainer chose (B): the TRM decides these.
;;;; The lock time is in no source: the TRM gives the registers only (its
;;;; chapter 6 says that it is not a programming guide) and not the
;;;; integrator's time. The maintainer chose, *(unverified)*: the loop locks
;;;; in one sample: the first sample that starts after the loop is closed
;;;; or FREQ_REQ changes gives the new rate, an earlier one the rate
;;;; before. The rate before the closed loop, in the open loop or with
;;;; FREQ_VALID clear, is 0: the open loop's rate comes from the output's
;;;; force value and the DVCO's tuning, which are not described. The time
;;;; is the machine's, in microseconds (the NOW argument).

;;;; The output (an index in the LUT at 200h, the PMIC's voltage codes,
;;;; [T210TRM] 6.1.19) is sent at once while I2C_ENABLE is set and the loop
;;;; runs: I2C_STS says no request pending and, as the last output,
;;;; OUTPUT_FORCE's value when it is enabled, else MIN (the integrator,
;;;; which moves the output between MIN and MAX, is not described: the
;;;; loop sits at its floor, *(unverified)*). No byte reaches the PMIC on
;;;; the I2C bus: the voltage is not modelled. The other registers hold
;;;; what is written.

(in-package :dev.soc.tegra)

(defconstant +dfll-ref-mhz+ 51)           ; REF_CLOCK_RATE / 1000000

(defstruct (tegra-dfll (:include dev) (:conc-name tdfll-))
  (read-k 0 :type (unsigned-byte 64))     ; the sample at the last read of MONITOR_DATA
  (req-k 0 :type (unsigned-byte 64))      ; the sample in which the loop or its request last changed
  (old 0 :type (unsigned-byte 32)))       ; the monitored value before that change

(defun tdfll-reset (d)
  "reset DFLL registers to Tegra X1 defaults (alula/tegra_slopemu dvfs.c; UNVERIFIED on live hardware)"
  (declare (type tegra-dfll d))
  (dev-reset d)
  (setf (dev-reg d #x04) #x00000006
        (dev-reg d #x08) #x000000F0
        (dev-reg d #x14) #x0000FF40
        (dev-reg d #x1C) #x00000810
        (dev-reg d #x20) #x50200000
        (dev-reg d #x40) #x0010F000
        (dev-reg d #x64) #x00000006
        (dev-reg d #x68) #xFF402000
        (dev-reg d #x6C) #xFF402000
        (dev-reg d #x70) #xFF402000
        (dev-reg d #x74) #x00000101
        (dev-reg d #x16C) #x00190001)
  (setf (tdfll-read-k d) 0 (tdfll-req-k d) 0 (tdfll-old d) 0 (dev-irq d) 0)
  nil)

(defun tdfll-sample (d now)
  "the index of the sample in progress at NOW (microseconds): the reference's cycles / (32 x DIV)"
  (declare (type tegra-dfll d) (type u64 now))
  (floor (* now +dfll-ref-mhz+) (* 32 (max 1 (ldb (byte 8 0) (dev-read d #x04))))))

(defun tdfll-rate (d)
  "the monitored value of the loop as it is set now: 2 x MULT in the closed loop with a valid request, else 0"
  (declare (type tegra-dfll d))
  (let ((req (dev-read d #x14)))
    (if (and (= (ldb (byte 2 0) (dev-read d 0)) 2) (logbitp 7 req)) (* 2 (ldb (byte 7 0) req)) 0)))

(defun tdfll-output (d)
  "the output the loop sends: OUTPUT_FORCE's value when enabled, else OUTPUT_CFG's MIN"
  (declare (type tegra-dfll d))
  (let ((force (dev-read d #x24)))
    (if (logbitp 6 force) (ldb (byte 6 0) force) (ldb (byte 6 8) (dev-read d #x20)))))

(defun tdfll-monitor (d now)
  "MONITOR_DATA at NOW: the value of the sample that ended last, NEW when one ended since the last read"
  (declare (type tegra-dfll d) (type u64 now))
  (let* ((k (tdfll-sample d now))
         (new (if (> k (tdfll-read-k d)) 1 0))
         ;; the sample that ended last is K - 1; it has the new rate when it started after the change
         (val (cond ((/= (dev-read d #x28) 6) 0)
                    ((>= k (+ (tdfll-req-k d) 2)) (tdfll-rate d))
                    (t (tdfll-old d)))))
    (setf (tdfll-read-k d) k)
    (logior (ash new 16) val)))

(defun tdfll-read (d off now)
  "read DFLL register at OFF (refuses offsets >= 0x400 by name, returning 0; UNVERIFIED)"
  (declare (type tegra-dfll d) (type u32 off) (type u64 now))
  (cond ((>= off #x400)
         (dev-refuse d 0 "tegra dfll: read at undescribed offset " (hex off 4) " (>= 0400h): reads 0")
         0)
        ((= off #x2C) (tdfll-monitor d now))
        ((= off #x48)
         (if (and (/= (ldb (byte 2 0) (dev-read d 0)) 0) (logbitp 30 (dev-read d #x20))) (ash (tdfll-output d) 1) 0))
        (t (dev-read d off))))

(defun tdfll-write (d off v mask now)
  "a write; a change of CTRL's mode or of FREQ_REQ starts a new lock (the rate before it kept until then); refuses offsets >= 0x400 by name"
  (declare (type tegra-dfll d) (type u32 off v mask) (type u64 now))
  (cond ((>= off #x400)
         (dev-refuse d 1 "tegra dfll: write at undescribed offset " (hex off 4) " (>= 0400h): dropped"))
        ((not (or (= off #x2C) (= off #x48)))
         (let ((before (tdfll-rate d)))
           (dev-store d off v mask)
           (when (and (or (= off 0) (= off #x14)) (/= (tdfll-rate d) before))
             (let ((k (tdfll-sample d now)))
               ;; the rate the monitor said: the old one until the lock
               (setf (tdfll-old d) (if (>= k (+ (tdfll-req-k d) 2)) before (tdfll-old d))
                     (tdfll-req-k d) k))))))
  nil)
