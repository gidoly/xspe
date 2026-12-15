;;;; sample.lisp - instructional input controller: MMIO latch over abstract lib:hid state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how to model a HID/pad/keyboard controller under src/dev/input/:
;;;;   - Derive from DEV (:include dev) for status/latch/IRQ registers.
;;;;   - Sample the abstract HID state (src/lib/hid.lisp: HOST-HID-SAMPLE, HOST-HID-AXIS)
;;;;     instead of referencing SDL, X11, evdev, RawInput, or hostisa.input.*.

(in-package :dev.input.sample)

(defconstant +reg-ctrl+ #x00)       ; bit 0: irq-on-change
(defconstant +reg-status+ #x04)     ; bit 0: connected, bit 1: latched-irq (W1C)
(defconstant +reg-buttons+ #x08)    ; latched button mask from slot 0
(defconstant +reg-axis-lx+ #x0C)    ; latched left-stick X (s16 in low 16 bits)

(defstruct (sample-input (:include dev) (:conc-name sinp-))
  (slot 0 :type u32)
  (last-buttons 0 :type u32))

(defun sample-input-reset (d)
  (declare (type sample-input d))
  (dev-reset d)
  (setf (sinp-last-buttons d) 0)
  nil)

(defun sample-input-poll (d)
  "Sample abstract HID slot into MMIO latch registers."
  (declare (type sample-input d))
  (let* ((raw (host-hid-sample (sinp-slot d)))
         (buttons (wrap 32 raw))
         (connected (logand (ash raw -32) 1))
         (lx (wrap 16 (host-hid-axis (sinp-slot d) hid-lx))))
    (declare (type u64 raw) (type u32 buttons connected lx))
    (setf (dev-reg d +reg-buttons+) buttons
          (dev-reg d +reg-axis-lx+) lx)
    (if (= connected 1)
        (dev-set-bits d +reg-status+ 1)
        (dev-clear-bits d +reg-status+ 1))
    (when (and (/= buttons (sinp-last-buttons d)) (logbitp 0 (dev-reg d +reg-ctrl+)))
      (dev-set-bits d +reg-status+ 2)
      (setf (dev-irq d) 1))
    (setf (sinp-last-buttons d) buttons))
  nil)

(defun sample-input-read (d off)
  (declare (type sample-input d) (type u32 off))
  (dev-read d off))

(defun sample-input-write (d off v mask)
  (declare (type sample-input d) (type u32 off v mask))
  (case (logand off #xFFC)
    (#.+reg-status+
     (dev-w1c d +reg-status+ (logand v 2) mask)
     (when (= (logand (dev-reg d +reg-status+) 2) 0)
       (setf (dev-irq d) 0)))
    (otherwise
     (dev-store d off v mask)))
  nil)
