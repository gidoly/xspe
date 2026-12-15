;;;; sample.lisp - instructional audio device: declarative MMIO + core:audio voice bank.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how to model a memory-mapped sound chip in src/dev/audio/:
;;;;   - Derive device state from DEV (:include dev) for register file, IRQ, and refusals.
;;;;   - Represent voices via DEFAUDBANK and mix/clamp via core's AUD-Q15 / AUD-SAT16.
;;;;   - Keep zero host audio backend references (no SDL, ALSA, PulseAudio, or hostisa.*).

(in-package :dev.audio.sample)

(defconstant +reg-ctrl+ #x00)      ; bit 0: enable, bit 1: irq-enable
(defconstant +reg-status+ #x04)    ; bit 0: period-done (W1C)
(defconstant +reg-gain+ #x08)      ; Q15 master gain (0..32767)
(defconstant +reg-sample+ #x0C)    ; signed 16-bit input sample (low 16 bits)
(defconstant +rf-unsupported+ 0)

(defaudbank sample-voices 4 saud-)

(defstruct (sample-audio (:include dev) (:conc-name sa-))
  (voices (make-sample-voices) :type sample-voices)
  (ctrl 0 :type u32)
  (gain 32767 :type s32)
  (last-out 0 :type s32))

(defun sample-audio-reset (a)
  (declare (type sample-audio a))
  (dev-reset a)
  (setf (sa-ctrl a) 0 (sa-gain a) 32767 (sa-last-out a) 0)
  (dotimes (v 4)
    (setf (aref (saud-phase (sa-voices a)) v) 0
          (aref (saud-out (sa-voices a)) v) 0))
  nil)

(defun sample-audio-read (a off)
  (declare (type sample-audio a) (type u32 off))
  (case (logand off #xFFC)
    (#.+reg-ctrl+ (sa-ctrl a))
    (#.+reg-gain+ (wrap 32 (sa-gain a)))
    (otherwise (dev-read a off))))

(defun sample-audio-write (a off v mask)
  (declare (type sample-audio a) (type u32 off v mask))
  (case (logand off #xFFC)
    (#.+reg-ctrl+
     (setf (sa-ctrl a) (dev-merge (sa-ctrl a) v mask)))
    (#.+reg-status+
     (dev-w1c a +reg-status+ v mask)
     (when (= (logand (dev-reg a +reg-status+) 1) 0)
       (setf (dev-irq a) 0)))
    (#.+reg-gain+
     (setf (sa-gain a) (logand (dev-merge (wrap 32 (sa-gain a)) v mask) #x7FFF)))
    (#.+reg-sample+
     (let ((s (sext 16 (logand v #xFFFF))))
       (setf (aref (saud-out (sa-voices a)) 0) s)))
    (otherwise
     (when (>= off #x100)
       (dev-refuse a +rf-unsupported+ "sample-audio: unimplemented register ~X" off))
     (dev-store a off v mask)))
  nil)

(defun sample-audio-step (a)
  "Mix active voices into core's Q15/16-bit audio range and raise period IRQ if enabled."
  (declare (type sample-audio a))
  (when (= (logand (sa-ctrl a) 1) 0)
    (setf (sa-last-out a) 0)
    (return-from sample-audio-step 0))
  (let ((acc 0))
    (declare (type s32 acc))
    (dotimes (v 4)
      (setq acc (+ acc (aref (saud-out (sa-voices a)) v))))
    (let ((out (aud-sat16 (aud-q15 acc (sa-gain a)))))
      (setf (sa-last-out a) out)
      (dev-set-bits a +reg-status+ 1)
      (when (logbitp 1 (sa-ctrl a))
        (setf (dev-irq a) 1))
      out)))
