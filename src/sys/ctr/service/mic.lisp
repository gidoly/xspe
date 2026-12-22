;;;; mic.lisp - mic:u, the microphone of a console in a quiet room: silence, sampled at the rate asked.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Azahar's core/hle/service/mic/mic_u.cpp [AZAHAR] for the commands and
;;;; the settings a game keeps, ScarletNX's src/3ds/services/mic.c [SCARLETNX]
;;;; for the samples' place and pace (unverified on a console). The kit has no
;;;; microphone: what is sampled is silence, the same on every run.
;;;;
;;;;   * MapSharedMem lends a memory block (its handle) of a size; while
;;;;     StartSampling's part of it (from an offset, a size) runs, 15 samples
;;;;     at a time are written there at the rate asked ((16756991 / 512) /
;;;;     (n + 1) Hz: 32728, 16364, 10909, 8182) in the encoding asked: PCM8 and
;;;;     PCM16 unsigned (silence 80h, 8000h), PCM8 and PCM16 signed (0). The
;;;;     block's last word holds the offset after the last sample, from the
;;;;     part's start; the part never reaches that word. A looping part starts
;;;;     again at its end, one that does not stays full. The buffer full event
;;;;     (GetBufferFullEvent) is signalled each time the part fills.
;;;;   * An encoding or a rate past the four is refused: E0E0AC01 (the console's
;;;;     own answer is not known), said.
;;;;   * The gain, power, clamp and closed-shell setting are kept and read back.
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::mic" :services ("mic:u") :commands ())

(defconstant +mic-unit+ 15)                   ; samples written at a time
(defconstant +mic-refused+ #xE0E0AC01)

(declaim (type u32 *mic-block* *mic-shared-size* *mic-encoding* *mic-rate* *mic-start* *mic-size* *mic-loop*
               *mic-offset* *mic-sampling* *mic-event* *mic-gain* *mic-power* *mic-clamp* *mic-shell*
               *mic-units*)
         (type u64 *mic-next*))
(defparameter *mic-block* 0)          ; the lent block's object, 0 for none
(defparameter *mic-shared-size* 0)
(defparameter *mic-encoding* 0)
(defparameter *mic-rate* 0)
(defparameter *mic-start* 0)
(defparameter *mic-size* 0)
(defparameter *mic-loop* 0)
(defparameter *mic-offset* 0)
(defparameter *mic-sampling* 0)
(defparameter *mic-event* 0)          ; the buffer full event, made at the first request for it
(defparameter *mic-gain* 0)
(defparameter *mic-power* 0)
(defparameter *mic-clamp* 0)
(defparameter *mic-shell* 0)
(defparameter *mic-units* 0)          ; units written, for the run's summary
(defparameter *mic-next* 0)           ; the tick the next unit is due at, 0 when not sampling

(defun mic-reset ()
  (setq *mic-block* 0 *mic-shared-size* 0 *mic-sampling* 0 *mic-next* 0 *mic-event* 0 *mic-gain* 0 *mic-power* 0
        *mic-clamp* 0 *mic-shell* 0 *mic-units* 0 *mic-offset* 0)
  nil)

(defun mic-hz () (case (logand *mic-rate* 3) (0 32728) (1 16364) (2 10909) (t 8182)))
(defun mic-unit-ticks () (floor (* +mic-unit+ +cpu-hz+) (mic-hz)))

(defun mic-write (units)
  "UNITS units of silence at the part's next place; the offset word; the event when the part filled"
  (declare (type u32 units))
  (when (and (/= *mic-block* 0) (>= *mic-shared-size* 4) (<= *mic-start* (- *mic-shared-size* 4)))
    (let* ((va (block-va *mic-block*)) (room (min *mic-size* (- *mic-shared-size* 4 *mic-start*)))
           (wide (logand *mic-encoding* 1)) (signed (logand *mic-encoding* 2))
           (bytes (* units +mic-unit+ (+ wide 1))) (full nil))
      (declare (type u32 va room wide signed bytes))
      (unless (= va 0)
        (dotimes (k bytes)
          (when (< *mic-offset* room)
            ;; unsigned silence is the middle of the range: 80h, or 00h 80h for 16 bits
            (wr8 (+ va *mic-start* *mic-offset*)
                 (if (or (/= signed 0) (and (= wide 1) (= (logand *mic-offset* 1) 0))) 0 #x80))
            (setq *mic-offset* (+ *mic-offset* 1))
            (when (= *mic-offset* room)
              (setq full t)
              (when (= *mic-loop* 1) (setq *mic-offset* 0)))))
        (wr32 (+ va *mic-shared-size* -4) *mic-offset*)
        (when full (signal-obj *mic-event*)))))
  (setq *mic-units* (+ *mic-units* units))
  nil)

(defun mic-due (now)
  "the units owed by the tick NOW written: at most 100 ms of them, the rest of a long wait left out"
  (declare (type u64 now))
  (when (and (/= *mic-next* 0) (>= now *mic-next*))
    (let* ((unit (mic-unit-ticks)) (owed (+ 1 (floor (- now *mic-next*) unit))) (most (floor (mic-hz) 150)))
      (declare (type u64 unit owed) (type u32 most))
      (setq *mic-next* (+ *mic-next* (* owed unit)))
      (mic-write (min owed most))))
  nil)

(defun mic-next-event () (if (= *mic-next* 0) #xFFFFFFFFFFFFFFFF *mic-next*))

(defun mic-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  nil)

(defun mic-refuse (rate n)
  "an encoding (RATE 0) or a rate (RATE 1) N past the four the console has: refused, said"
  (declare (type u32 rate n))
  (if (= rate 0)
      (say 0 "ctr: mic:u: the encoding " (udec n) " is none of the console's (0 to 3): refused (E0E0AC01)")
      (say 0 "ctr: mic:u: the rate " (udec n) " is none of the console's (0 to 3): refused (E0E0AC01)"))
  (ipc-error +mic-refused+)
  nil)

(defun mic-run ()
  (case *ipc-cmd*
    (#x01 (let ((size (in 1)) (o (handle-of-kind (in 3) +o-block+)))   ; MapSharedMem(size; the block)
            (declare (type u32 size o))
            (unless (= o 0) (setq *mic-block* o *mic-shared-size* (min size (ob o))))
            (mic-reply 1 0)))
    (#x02 (setq *mic-block* 0 *mic-shared-size* 0) (mic-reply 1 0)) ; UnmapSharedMem
    (#x03 (let ((enc (in 1)) (rate (in 2)) (start (in 3)) (size (in 4)) (loop-it (logand (in 5) #xFF)))
            (declare (type u32 enc rate start size loop-it))     ; StartSampling(encoding, rate, offset, size, loop)
            (cond ((> enc 3) (mic-refuse 0 enc))
                  ((> rate 3) (mic-refuse 1 rate))
                  (t (setq *mic-encoding* enc *mic-rate* rate *mic-start* start *mic-size* size
                           *mic-loop* (if (= loop-it 0) 0 1) *mic-offset* 0 *mic-sampling* 1
                           *mic-next* (+ *ticks* (mic-unit-ticks)))
                     (mic-reply 1 0)))))
    (#x04 (let ((rate (in 1))) (declare (type u32 rate))  ; AdjustSampling(rate)
            (if (> rate 3) (mic-refuse 1 rate) (progn (setq *mic-rate* rate) (mic-reply 1 0)))))
    (#x05 (setq *mic-sampling* 0 *mic-next* 0) (mic-reply 1 0))   ; StopSampling
    (#x06 (mic-reply 2 0) (out 2 *mic-sampling*))         ; IsSampling
    (#x07 (when (= *mic-event* 0) (setq *mic-event* (event-new 0)))  ; GetBufferFullEvent: one copied handle
          (let ((h (copy-handle *mic-event*)))
            (declare (type u32 h))
            (if (= h 0) (ipc-error +r-out-of-handles+) (progn (mic-reply 1 2) (out 2 0) (out 3 h)))))
    (#x08 (setq *mic-gain* (logand (in 1) #xFF)) (mic-reply 1 0))
    (#x09 (mic-reply 2 0) (out 2 *mic-gain*))
    (#x0A (setq *mic-power* (if (= (logand (in 1) #xFF) 0) 0 1)) (mic-reply 1 0))
    (#x0B (mic-reply 2 0) (out 2 *mic-power*))
    (#x0C (let ((d (in 2)) (a (in 3))) (declare (type u32 d a))   ; SetIirFilterMic(size; a buffer): given back
            (mic-reply 1 2) (out 2 d) (out 3 a)))
    (#x0D (setq *mic-clamp* (if (= (logand (in 1) #xFF) 0) 0 1)) (mic-reply 1 0))
    (#x0E (mic-reply 2 0) (out 2 *mic-clamp*))
    (#x0F (setq *mic-shell* (if (= (logand (in 1) #xFF) 0) 0 1)) (mic-reply 1 0))
    (#x10 (mic-reply 1 0))                                ; SetClientVersion
    (t (ipc-unknown (iface-of "xspe::ctr::mic") *ipc-cmd*)))
  nil)

(defun ipc-mic () (mic-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x0C #x0D #x0E #x0F #x10))
    (ctr-body-add "xspe::ctr::mic" c 'ipc-mic)))
