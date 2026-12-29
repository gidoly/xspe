;;;; syncpt.lisp - the host1x syncpoints that the GPU's channels increment and wait for, and the channels' numbers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/nvdrv.c (syncpt_read,
;;;; syncpt_add, syncpt_promise, syncpt_alloc; [SCARLETNX]).
;;;;
;;;; A syncpoint is a counter of the hardware (host1x): +SYNCPT-IDS+ of
;;;; them, each with the value it has reached and the value that the
;;;; submissions promise it will reach (the maximum). A value is reached
;;;; when the counter is at it or past it across the 32-bit wrap. The
;;;; channels' streams and the end of each job increment them (puller.lisp),
;;;; and the system's CPU too (nvdrv's SYNCPT_INCR). The maintainer chose
;;;; this place (PR #221, question 2): the syncpoints are the GPU device's,
;;;; and the system keeps no syncpoint state.
;;;;
;;;; A channel has a number from +SYNCPT-FIRST+ to +CHANNELS+ - 1, and its
;;;; syncpoint is the one of the same id: (maxwell-channel-open) takes the
;;;; lowest free id, (maxwell-channel-close ch) gives it back. The ids
;;;; below +SYNCPT-FIRST+ are the system's own. The ids stop at 128 because
;;;; NVIDIA's stream library has room for 128 ids, and an id past them
;;;; writes into the program's heap (ScarletNX's lesson). None free is
;;;; fatal in ScarletNX; here it is said once and the channel is not
;;;; opened.
;;;;
;;;;   * (maxwell-syncpt-read id), (maxwell-syncpt-max id): the value, the
;;;;     promised maximum; 0 for an id past the table
;;;;   * (maxwell-syncpt-reached-p id value)
;;;;   * (maxwell-syncpt-incr id): one increment -> T, or NIL for an id
;;;;     past the table. The caller runs the queue again (maxwell-run).
;;;;   * (maxwell-syncpt-promise id n): the maximum raised by N, from at
;;;;     least the value -> the new maximum (a fence's value)

(in-package :dev.gpu.nvgpu)

(defconstant +syncpt-ids+ 256)          ; ScarletNX's SYNCPT_IDS: a wait for an id past them does not wait
(defconstant +syncpt-first+ 20)         ; the first id a channel takes
(defconstant +channels+ 128)            ; the channels' ids end here: NVIDIA's stream library has room for 128
(defconstant +no-syncpt+ #xFFFFFFFF)

(declaim (type (simple-array (unsigned-byte 32) (256)) *sp-val* *sp-max*)
         (type (simple-array (unsigned-byte 64) (256)) *sp-gva*)
         (type (simple-array (unsigned-byte 8) (256)) *sp-used*)
         (type (unsigned-byte 64) *sp-gva-lo* *sp-gva-hi*)
         (type (unsigned-byte 8) *sp-said*))
(defparameter *sp-val* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sp-max* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sp-gva* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *sp-used* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))   ; a channel has it
(defparameter *sp-gva-lo* 0)            ; bounding range of active user-syncpoint GPU VAs (0 when none)
(defparameter *sp-gva-hi* 0)
(defparameter *sp-said* 0)              ; 1 once "no channel free" is said

(defun mx-syncpt-reset ()
  (dotimes (i +syncpt-ids+)
    (setf (aref *sp-val* i) 0 (aref *sp-max* i) 0 (aref *sp-gva* i) 0 (aref *sp-used* i) 0))
  (setq *sp-gva-lo* 0 *sp-gva-hi* 0 *sp-said* 0)
  nil)

(defun mx-syncpt-gva-bounds ()
  "recompute [*sp-gva-lo*, *sp-gva-hi*) over active user-syncpoint shims"
  (let ((lo 0) (hi 0))
    (declare (type (unsigned-byte 64) lo hi))
    (dotimes (i +syncpt-ids+)
      (let ((a (aref *sp-gva* i)))
        (declare (type (unsigned-byte 64) a))
        (when (/= a 0)
          (when (or (= lo 0) (< a lo)) (setq lo a))
          (when (> (+ a #x1000) hi) (setq hi (+ a #x1000))))))
    (setq *sp-gva-lo* lo *sp-gva-hi* hi))
  nil)

(defun maxwell-syncpt-gva (id)
  (declare (type (unsigned-byte 32) id))
  (if (< id +syncpt-ids+) (aref *sp-gva* id) 0))

(defun maxwell-syncpt-set-gva (id gva)
  (declare (type (unsigned-byte 32) id) (type (unsigned-byte 64) gva))
  (when (< id +syncpt-ids+)
    (setf (aref *sp-gva* id) gva)
    (mx-syncpt-gva-bounds))
  nil)

(defun mx-syncpt-shim-find (gva)
  "syncpoint id whose user-syncpoint page contains GVA, or +NO-SYNCPT+"
  (declare (type (unsigned-byte 64) gva))
  (if (or (= *sp-gva-lo* 0) (< gva *sp-gva-lo*) (>= gva *sp-gva-hi*))
      +no-syncpt+
      (let ((found +no-syncpt+))
        (declare (type (unsigned-byte 32) found))
        (dotimes (i +syncpt-ids+)
          (let ((base (aref *sp-gva* i)))
            (declare (type (unsigned-byte 64) base))
            (when (and (= found +no-syncpt+) (/= base 0) (>= gva base) (< gva (+ base #x1000)))
              (setq found i))))
        found)))

(defun maxwell-syncpt-read (id)
  (declare (type (unsigned-byte 32) id))
  (if (< id +syncpt-ids+) (aref *sp-val* id) 0))

(defun maxwell-syncpt-max (id)
  (declare (type (unsigned-byte 32) id))
  (if (>= id +syncpt-ids+)
      0
      (let ((max (aref *sp-max* id))
            (val (aref *sp-val* id)))
        (declare (type (unsigned-byte 32) max val))
        (if (> (sext 32 (wrap 32 (- val max))) 0) val max))))

(defun maxwell-syncpt-reached-p (id value)
  (declare (type (unsigned-byte 32) id value))
  (not (logbitp 31 (wrap 32 (- (maxwell-syncpt-read id) value)))))

;; a machine whose host1x is a device of its own has the sync points there: its GPU's channels tell it of each
;; increment (src/sys/nx/gpuchan defines the hook again)
(declaim (notinline mx-syncpt-moved))
(defun mx-syncpt-moved (id)
  "syncpoint ID was incremented. Here nothing"
  (declare (type (unsigned-byte 32) id) (ignore id))
  nil)

(defun maxwell-syncpt-incr (id)
  "syncpoint ID moves by one -> T, or NIL for an id past the table.
   Writes only *SP-VAL* so *SP-MAX* remains single-writer under sched_lock."
  (declare (type (unsigned-byte 32) id))
  (if (>= id +syncpt-ids+)
      nil
      (let ((v (wrap 32 (+ (aref *sp-val* id) 1))))
        (declare (type (unsigned-byte 32) v))
        (setf (aref *sp-val* id) v)
        (mx-syncpt-moved id)
        t)))

(defun maxwell-syncpt-promise (id n)
  "the promised maximum raised by N, from at least the value -> what a fence handed back now will reach"
  (declare (type (unsigned-byte 32) id n))
  (if (>= id +syncpt-ids+)
      0
      (let ((m (maxwell-syncpt-max id)))
        (declare (type (unsigned-byte 32) m))
        (setf (aref *sp-max* id) (wrap 32 (+ m n))))))

(defun maxwell-syncpt-alloc ()
  "allocate the lowest free syncpoint id from +SYNCPT-FIRST+ to +CHANNELS+ - 1, its maximum its value -> the
   id, or 0 when none is free (said once)"
  (let ((id 0))
    (declare (type (unsigned-byte 32) id))
    (dotimes (k (- +channels+ +syncpt-first+))
      (when (and (= id 0) (= (aref *sp-used* (+ k +syncpt-first+)) 0)) (setq id (+ k +syncpt-first+))))
    (if (= id 0)
        (when (= *sp-said* 0)
          (setq *sp-said* 1)
          (say 0 "maxwell: all " (udec (- +channels+ +syncpt-first+)) " channels are open (NVIDIA's stream library "
               "has room for " (udec +channels+) " syncpoint ids): a channel is not opened"))
        (setf (aref *sp-used* id) 1 (aref *sp-max* id) (aref *sp-val* id)))
    id))

(defun maxwell-syncpt-free (id)
  "release an allocated syncpoint id in [+SYNCPT-FIRST+, +CHANNELS+)"
  (declare (type (unsigned-byte 32) id))
  (when (and (>= id +syncpt-first+) (< id +channels+))
    (setf (aref *sp-used* id) 0))
  nil)

(defun maxwell-channel-open ()
  "a channel: the lowest free id from +SYNCPT-FIRST+ to +CHANNELS+ - 1, its syncpoint's maximum its value -> the
   id, or 0 when none is free (said once)"
  (maxwell-syncpt-alloc))
