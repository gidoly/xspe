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

(declaim (type u32 *aiscnt*) (type u64 *ai-start*))
(defparameter *aiscnt* 0)              ; the count when the stream last started or was read
(defparameter *ai-start* 0)            ; the cycle *AISCNT* was taken at

;; (no offset wraps: an offset with no register is counted)
(defdevice ai :size #x100000000 :aligned t :order :be :lanes t
  :rest (progn (io-unknown +dev-ai+ off 32 0 0) 0)
  :rest-write ((io-unknown +dev-ai+ off 32 1 v)))
(defdevreg ai aicr #x00 :var *aicr*
  :fields ((pstat 0) (aisfr 1) (aiintmsk 2) (aiint 3 1 :w1c) (aiintvld 4) (screset 5 1 :act ((setq *aiscnt* 0))) (aidfr 6))
  :write ((unless (logbitp 5 written) (setq *aiscnt* (ai-count-of old)))
          (setq *ai-start* *now*)
          (ai-schedule)
          (ai-update-interrupts)))
(defdevreg ai aivr #x04 :var *aivr*)
(defdevreg ai aiscnt #x08 :access :ro :read (ai-count) :moves t)
(defdevreg ai aiit #x0C :var *aiit* :write ((ai-schedule)))
(define-device-access ai :read ai-read32 :write ai-write-masked :parts (ai-part-read ai-part-write))
(defun ai-write32 (off v) (declare (type u32 off v)) (ai-write-masked off v #xFFFFFFFF))

(defun ai-rate () (if (logbitp 1 *aicr*) 48000 32000))

(defun ai-count-of (cr)
  "the sample counter now, as the control register CR runs it"
  (declare (type u32 cr))
  (if (logbitp 0 cr)
      (wrap 32 (+ *aiscnt* (floor (* (- *now* *ai-start*) (if (logbitp 1 cr) 48000 32000)) +cpu-hz+)))
      *aiscnt*))

(defun ai-count () (ai-count-of *aicr*))

(defun ai-schedule ()
  "the event at the cycle the counter reaches AIIT, while it plays"
  (if (and (logbitp 0 *aicr*) (> *aiit* (ai-count)))
      (sched-in ev-ai (- (ceiling (* (- *aiit* *aiscnt*) +cpu-hz+) (ai-rate)) (- *now* *ai-start*)))
      (sched-cancel ev-ai))
  nil)

(defun ai-update-interrupts ()
  (pi-set +int-ai+ (if (and (logbitp 3 *aicr*) (logbitp 2 *aicr*)) 1 0))
  nil)

(defun ai-event ()
  (with-time-bucket-void (:audio)
    (unless (logbitp 4 *aicr*) (setq *aicr* (logior *aicr* 8)))
    (ai-update-interrupts))
  nil)

(defun ai-reset ()
  (ai-registers-reset)
  (setq *aiscnt* 0 *ai-start* *now*)
  (sched-cancel ev-ai)
  nil)

