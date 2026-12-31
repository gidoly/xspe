;;;; unit_spawn_bound.lisp - lowered :threads-host test: os-unit-count bounds sched-host-spawn-unlocked and skips in O(1) once running.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sched)

(declaim (type (unsigned-byte 32) *usb-ready-calls* *usb-max-u* *usb-runs*)
         (type (simple-array (unsigned-byte 8) (2)) *usb-ready*))
(defparameter *usb-ready-calls* 0)
(defparameter *usb-max-u* 0)
(defparameter *usb-runs* 0)
(defparameter *usb-ready* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))

(defun os-setup (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) nil)
(defun os-unit-count () 2)

(defun os-unit-ready-p (u)
  (declare (type (unsigned-byte 32) u))
  (setq *usb-ready-calls* (+ *usb-ready-calls* 1))
  (when (> u *usb-max-u*) (setq *usb-max-u* u))
  (and (< u 2) (= (aref *usb-ready* u) 1)))

(defun os-unit-recheck (u) (declare (type (unsigned-byte 32) u) (ignore u)) 0)

(defun os-unit-begin (u)
  (declare (type (unsigned-byte 32) u))
  (when (< u 2) (setf (aref *usb-ready* u) 0))
  nil)

(defun os-unit-run (u max)
  (declare (type (unsigned-byte 32) u) (type (unsigned-byte 64) max) (ignore u max))
  1)

(defun os-unit-end (u n)
  (declare (type (unsigned-byte 32) u) (type (unsigned-byte 64) n) (ignore u n))
  (setq *usb-runs* (+ *usb-runs* 1))
  (sched-lock-signal thread-max)
  nil)

(define-entry main "main" ()
  (sched-host-set 1)
  (sched-threads-reset)
  (setq *sched-stop* sched-stop-running)
  (let ((ok 1))
    (declare (type (unsigned-byte 32) ok))
    (sched-lock-enter +sched-lc-ext+)
    ;; Phase 1: neither unit is ready; spawn scans only 0..1 (< os-unit-count = 2) and stays pending
    (setq *usb-ready-calls* 0 *usb-max-u* 0)
    (sched-host-spawn-unlocked +sched-lc-ext+)
    (when (or (/= *usb-ready-calls* 2) (/= *usb-max-u* 1) (= *sched-unit-spawn-pending* 0))
      (setq ok 0))
    ;; Phase 2: mark both units ready and spawn them
    (setf (aref *usb-ready* 0) 1 (aref *usb-ready* 1) 1)
    (sched-host-spawn-unlocked +sched-lc-ext+)
    (when (or (/= (aref *unit-host* 0) 1) (/= (aref *unit-host* 1) 1)
              (/= *sched-unit-spawn-pending* 0) (> *usb-max-u* 1))
      (setq ok 0))
    ;; Phase 3: all declared units are running; repeated spawn calls must skip in O(1) with 0 ready checks
    (let ((before *usb-ready-calls*))
      (declare (type (unsigned-byte 32) before))
      (dotimes (k 10)
        (sched-host-spawn-unlocked +sched-lc-ext+))
      (when (/= *usb-ready-calls* before)
        (setq ok 0)))
    ;; Phase 4: reassigning a unit worker re-arms *sched-unit-spawn-pending*
    (sched-unit-assign-worker 0 0)
    (when (= *sched-unit-spawn-pending* 0)
      (setq ok 0))
    (sched-host-spawn-unlocked +sched-lc-ext+)
    (when (/= *sched-unit-spawn-pending* 0)
      (setq ok 0))
    (setq *sched-stop* sched-stop-exit)
    (sched-lock-leave)
    (if (= ok 1)
        (host-write-string "lower_sched_unit_spawn_bound: PASS")
        (host-write-string "lower_sched_unit_spawn_bound: FAIL"))
    (host-newline))
  nil)
