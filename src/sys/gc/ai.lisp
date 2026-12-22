;;;; ai.lisp - the audio interface: its control register, the streaming sample counter and its interrupt.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DOLPHIN] Source/Core/Core/HW/AudioInterface.cpp. The registers
;;;; at 0C006C00h, 32 bits each:
;;;;
;;;;   00 AICR  PSTAT (0: the stream plays), AISFR (1: the stream's rate,
;;;;            1 48 kHz, 0 32 kHz), AIINTMSK (2), AIINT (3, cleared by a
;;;;            write of 1), AIINTVLD (4: 1 no interrupt), SCRESET (5: the
;;;;            counter to 0), AIDFR (6: the DSP's rate)
;;;;   04 AIVR  the stream's volume, kept as written
;;;;   08 AISCNT the stream's samples since its counter's reset
;;;;   0C AIIT  the count AIINT is raised at
;;;;
;;;; The counter runs while PSTAT is set, at the stream's rate on the
;;;; machine's clock; it reaching AIIT raises AIINT (unless AIINTVLD), the
;;;; line to the PI with its mask. There is no disc stream and no sound out
;;;; (the samples are counted, not made: a gap).

(in-package :sys.gc)

(declaim (type u32 *aicr* *aivr* *aiscnt* *aiit*) (type u64 *ai-start*))
(defparameter *aicr* 0)
(defparameter *aivr* 0)
(defparameter *aiscnt* 0)              ; the count when the stream last started or was read
(defparameter *aiit* 0)
(defparameter *ai-start* 0)            ; the cycle *AISCNT* was taken at

(defun ai-rate () (if (logbitp 1 *aicr*) 48000 32000))

(defun ai-count ()
  "the sample counter now"
  (if (logbitp 0 *aicr*)
      (wrap 32 (+ *aiscnt* (floor (* (- *now* *ai-start*) (ai-rate)) +cpu-hz+)))
      *aiscnt*))

(defun ai-schedule ()
  "the event at the cycle the counter reaches AIIT, while it plays"
  (let ((cnt (ai-count)))
    (declare (type u32 cnt))
    (if (and (logbitp 0 *aicr*) (> *aiit* cnt))
        (let* ((rem (- *aiit* cnt))
               (cycles (ceiling (* (the u64 rem) +cpu-hz+) (ai-rate))))
          (declare (type u32 rem) (type u64 cycles))
          (sched-in ev-ai (max 1 cycles)))
        (sched-cancel ev-ai)))
  nil)

(defun ai-update-interrupts ()
  (pi-set +int-ai+ (if (and (logbitp 3 *aicr*) (logbitp 2 *aicr*)) 1 0))
  nil)

(defun ai-event ()
  (unless (logbitp 4 *aicr*) (setq *aicr* (logior *aicr* 8)))
  (ai-update-interrupts)
  nil)

(defun ai-reset ()
  (setq *aicr* 0 *aivr* 0 *aiscnt* 0 *aiit* 0 *ai-start* *now*)
  (sched-cancel ev-ai)
  nil)

(defun ai-read32 (off)
  (declare (type u32 off))
  (case off
    (#x00 *aicr*)
    (#x04 *aivr*)
    (#x08 (ai-count))
    (#x0C *aiit*)
    (t (io-unknown +dev-ai+ off 32 0 0) 0)))

(defun ai-write32 (off v)
  (declare (type u32 off v))
  (case off
    (#x00
     (let ((count (ai-count)))
       (declare (type u32 count))
       (setq *aiscnt* (if (logbitp 5 v) 0 count) *ai-start* *now*
             *aicr* (logior (logand v (logior 1 2 4 16 64)) (if (logbitp 3 v) 0 (logand *aicr* 8))))
       (ai-schedule)
       (ai-update-interrupts)))
    (#x04 (setq *aivr* v))
    (#x08 nil)
    (#x0C (setq *aiit* v) (ai-schedule))
    (t (io-unknown +dev-ai+ off 32 1 v)))
  nil)
