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

(in-package :isa.sm53)

(defconstant +syncpt-ids+ 256)          ; ScarletNX's SYNCPT_IDS: a wait for an id past them does not wait
(defconstant +syncpt-first+ 20)         ; the first id a channel takes
(defconstant +channels+ 128)            ; the channels' ids end here: NVIDIA's stream library has room for 128
(defconstant +no-syncpt+ #xFFFFFFFF)

(declaim (type (simple-array (unsigned-byte 32) (256)) *sp-val* *sp-max*)
         (type (simple-array (unsigned-byte 8) (256)) *sp-used*)
         (type (unsigned-byte 8) *sp-said*))
(defparameter *sp-val* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sp-max* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sp-used* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))   ; a channel has it
(defparameter *sp-said* 0)              ; 1 once "no channel free" is said

(defun mx-syncpt-reset ()
  (dotimes (i +syncpt-ids+) (setf (aref *sp-val* i) 0 (aref *sp-max* i) 0 (aref *sp-used* i) 0))
  (setq *sp-said* 0)
  nil)

(defun maxwell-syncpt-read (id)
  (declare (type (unsigned-byte 32) id))
  (if (< id +syncpt-ids+) (aref *sp-val* id) 0))

(defun maxwell-syncpt-max (id)
  (declare (type (unsigned-byte 32) id))
  (if (< id +syncpt-ids+) (aref *sp-max* id) 0))

(defun maxwell-syncpt-reached-p (id value)
  (declare (type (unsigned-byte 32) id value))
  (not (logbitp 31 (wrap 32 (- (maxwell-syncpt-read id) value)))))

(defun maxwell-syncpt-incr (id)
  "syncpoint ID moves by one -> T, or NIL for an id past the table"
  (declare (type (unsigned-byte 32) id))
  (if (>= id +syncpt-ids+)
      nil
      (let ((v (wrap 32 (+ (aref *sp-val* id) 1))))
        (declare (type (unsigned-byte 32) v))
        (setf (aref *sp-val* id) v)
        (when (logbitp 31 (wrap 32 (- (aref *sp-max* id) v)))         ; the CPU promises nothing first
          (setf (aref *sp-max* id) v))
        t)))

(defun maxwell-syncpt-promise (id n)
  "the promised maximum raised by N, from at least the value -> what a fence handed back now will reach"
  (declare (type (unsigned-byte 32) id n))
  (if (>= id +syncpt-ids+)
      0
      (progn (when (logbitp 31 (wrap 32 (- (aref *sp-max* id) (aref *sp-val* id))))
               (setf (aref *sp-max* id) (aref *sp-val* id)))
             (setf (aref *sp-max* id) (wrap 32 (+ (aref *sp-max* id) n))))))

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
