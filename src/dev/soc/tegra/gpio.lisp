;;;; gpio.lisp - Tegra's GPIO block: eight banks of four ports, plain and masked registers, an interrupt line a bank.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The general-purpose pins of src/dev/io/gpio with Tegra's register layout,
;;;; as [HEKATE] bdk/soc/gpio.c drives it; the interrupt registers checked
;;;; against [T210TRM] 9.13.5-9.13.8 (when INT_STA latches: src/dev/io/gpio),
;;;; the rest *unverified* beyond that use. Port P (A = 0 ... EE = 29) is in bank
;;;; P/4 at 100h * bank + 4 * (P mod 4) from each register's base:
;;;;
;;;;   00h CNF (1: GPIO, 0: the pin's special function)   80h its masked form
;;;;   10h OE                                              90h
;;;;   20h OUT                                             A0h
;;;;   30h IN (read only)
;;;;   40h INT_STA                                         C0h (masked W1C)
;;;;   50h INT_ENB                                         D0h
;;;;   60h INT_LVL (src/dev/io/gpio's layout)              E0h (masked lvl 7:0)
;;;;   70h INT_CLR: a 1 clears that pin's INT_STA
;;;;   B0h DB_CTRL, F0h DB_CNT: debounce, kept (a debounced pin changes at once)
;;;;
;;;; A masked register writes the pins whose bit is set in 15:8 with bits
;;;; 7:0 (the T210 TRM *unverified*: [HEKATE] does not use them); C0h clears
;;;; latched INT_STA bits where both mask (15:8) and value (7:0) are 1, and
;;;; E0h updates INT_LVL bits 7:0 while preserving EDGE (15:8) and DELTA (23:16)
;;;; (UNVERIFIED, derived from alula/tegra_slopemu hw/arm/tegra2/ppsb/gpio/gpio.c).
;;;; Bank B's interrupt is line B of DEV-IRQ.

(in-package :dev.soc.tegra)

(defstruct (tegra-gpio (:include gpio) (:conc-name tgpio-)))

(defun tgpio-port (off)
  "the port of the register at byte offset OFF"
  (declare (type u32 off))
  (+ (* 4 (ldb (byte 3 8) off)) (ldb (byte 2 2) off)))

(defun tgpio-update-irq (g)
  (declare (type tegra-gpio g))
  (let ((lines 0))
    (dotimes (b 8)
      (when (= (gpio-irq-ports g (* 4 b) 4) 1) (setq lines (logior lines (ash 1 b)))))
    (setf (dev-irq g) lines))
  nil)

(defun tgpio-read (g off)
  (declare (type tegra-gpio g) (type u32 off))
  (if (>= off #x800)
      0
      (let ((p (tgpio-port off)) (reg (logand off #xF0)))
        (cond ((or (= reg #x00) (= reg #x80)) (aref (gpio-cnf g) p))
              ((or (= reg #x10) (= reg #x90)) (aref (gpio-oe g) p))
              ((or (= reg #x20) (= reg #xA0)) (aref (gpio-out g) p))
              ((= reg #x30) (gpio-level g p))
              ((or (= reg #x40) (= reg #xC0)) (aref (gpio-int-sta g) p))
              ((or (= reg #x50) (= reg #xD0)) (aref (gpio-int-enb g) p))
              ((= reg #x60) (aref (gpio-int-lvl g) p))
              ((= reg #xE0) (logand (aref (gpio-int-lvl g) p) #xFF))
              ((= reg #x70) 0)
              (t (dev-read g off))))))

(defmacro tgpio-masked (place v)
  "a masked register write: the pins bits 15:8 of V select take bits 7:0"
  `(let ((m (ldb (byte 8 8) ,v)))
     (setf ,place (logior (logand ,place (logxor #xFF m)) (logand ,v m)))))

(defun tgpio-write (g off v mask)
  (declare (type tegra-gpio g) (type u32 off v mask))
  (when (< off #x800)
    (let* ((p (tgpio-port off)) (reg (logand off #xF0))
           (w (dev-merge (tgpio-read g off) v mask)) (b (logand w #xFF)))
      (cond ((= reg #x00) (setf (aref (gpio-cnf g) p) b))
            ((= reg #x10) (setf (aref (gpio-oe g) p) b))
            ((= reg #x20) (setf (aref (gpio-out g) p) b))
            ((= reg #x30) nil)
            ((= reg #x40) (setf (aref (gpio-int-sta g) p) b))
            ((= reg #x50) (setf (aref (gpio-int-enb g) p) b))
            ((= reg #x60) (setf (aref (gpio-int-lvl g) p) (logand w #xFFFFFF)))
            ((= reg #x70) (setf (aref (gpio-int-sta g) p) (logand (aref (gpio-int-sta g) p) (logxor #xFF b))))
            ((= reg #x80) (tgpio-masked (aref (gpio-cnf g) p) (logand v mask)))
            ((= reg #x90) (tgpio-masked (aref (gpio-oe g) p) (logand v mask)))
            ((= reg #xA0) (tgpio-masked (aref (gpio-out g) p) (logand v mask)))
            ((= reg #xB0) (tgpio-masked (dev-reg g off) (logand v mask)))
            ((= reg #xC0)
             (let* ((w0 (logand v mask))
                    (clr (logand (ldb (byte 8 8) w0) (logand w0 #xFF))))
               (setf (aref (gpio-int-sta g) p)
                     (logand (aref (gpio-int-sta g) p) (logxor #xFF clr)))))
            ((= reg #xD0) (tgpio-masked (aref (gpio-int-enb g) p) (logand v mask)))
            ((= reg #xE0)
             (let* ((w0 (logand v mask))
                    (m (ldb (byte 8 8) w0))
                    (cur (aref (gpio-int-lvl g) p)))
               (setf (aref (gpio-int-lvl g) p)
                     (logior (logand cur (logxor #xFFFFFF m)) (logand w0 m)))))
            (t (dev-store g off v mask)))
      (gpio-update g p)
      (tgpio-update-irq g)))
  nil)

(defun tgpio-drive (g port pins level)
  "the board drives PINS of PORT to LEVEL"
  (declare (type tegra-gpio g) (type u32 port pins level))
  (gpio-drive g port pins level)
  (tgpio-update-irq g))

(defun tgpio-reset (g)
  "reset Tegra GPIO configuration and interrupt state while preserving board-driven levels"
  (declare (type tegra-gpio g))
  (gpio-reset g)
  (tgpio-update-irq g))
