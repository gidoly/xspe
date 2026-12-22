;;;; cv_requeue.lisp - regression test for Horizon CV->mutex wait-bucket requeue.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.horizon.kernel)

(defun test-cv-requeue ()
  (kernel-reset)
  (vm-reset)
  (let* ((mtx-addr #x06100000)
         (cv-key #x06101000)
         (dl #x12345678))
    (declare (type (unsigned-byte 64) mtx-addr cv-key dl))
    (vm-change mtx-addr #x1000 7 ms-normal perm-rw ma-all 0)
    (let* ((owner (thread-new #x10000 0 #x07000000 44 0))
           (waiter (thread-new #x10000 0 #x07010000 44 0))
           (owner-tag (handle-new owner))
           (waiter-tag (handle-new waiter)))
      (declare (type (unsigned-byte 32) owner waiter owner-tag waiter-tag))
      (thread-start owner)
      (thread-start waiter)
      ;; Owner holds the guest mutex word in wide memory
      (ww32 mtx-addr owner-tag)
      ;; Waiter blocks on wait-cv with deadline dl (warg0/warg1 set after sched-block)
      (sched-block waiter wait-cv cv-key dl)
      (setf (aref *thr-warg0* waiter) mtx-addr
            (aref *thr-warg1* waiter) waiter-tag)
      (unless (= (sched-waiter wait-cv cv-key 2) waiter)
        (error "expected waiter in wait-cv bucket before cv-take-mutex"))
      ;; Signaled CV transfers waiter to wait-lock bucket for mtx-addr
      (cv-take-mutex waiter)
      (unless (= (sched-waiter wait-cv cv-key 2) thread-max)
        (error "waiter leaked in old wait-cv bucket after cv-take-mutex"))
      (unless (= (sched-waiter wait-lock mtx-addr 2) waiter)
        (error "waiter missing: mapped=~S state=~D wait=~D wobj=~X wr32=~X live=~S tobj=~D owner-tag=~X"
               (vm-mapped mtx-addr 4) (aref *thr-state* waiter) (aref *thr-wait* waiter)
               (aref *thr-wobj* waiter) (wr32 mtx-addr) (lock-tag-live-p owner-tag)
               (thread-object owner-tag) owner-tag))
      (unless (= (aref *thr-deadline* waiter) dl)
        (error "deadline not preserved across cv-take-mutex"))
      (sched-wake waiter rc-ok)
      (format t "horizon_cv_requeue: PASS~%"))))

(test-cv-requeue)
