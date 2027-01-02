;;;; sema.lisp - the kernel's semaphores.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A semaphore's count (its first, current and maximum values in the
;;;; object's values 0 to 2) and its waiters, in the order of their waits or by
;;;; priority (attribute 100h), with the console's checks and errors ([PPSSPP]
;;;; sceKernelSemaphore.cpp, read for facts; [PSPAUTOTESTS] threads/semaphores):
;;;; any count and maximum are taken at creation; a wait takes its count at once
;;;; when nobody waits before it; a signal past the maximum (the waiters'
;;;; counting as taken) is refused, else every waiter whose count is there
;;;; takes it, in order, those it does not fit passed over.

(in-package :sys.psp)

(defconstant +sema-attr-priority+ #x100)
;; SceKernelSemaInfo's size [PSPSDK]
(defconstant +sema-info-size+ 56)

;; let the waiters of semaphore UID go whose count is there: again and again the first in its order
;; (FIFO, or by priority) whose count fits takes it, those it does not fit passed over ([PPSSPP]
;; sceKernelSignalSema); STOP 1: only while the very first fits (after a waiter's timeout)
(defun sema-serve (uid stop)
  (declare (type u32 uid stop))
  (let ((k (ko-slot uid +tmid-sema+)))
    (when (>= k 0)
      (let ((prio (if (= (logand (aref *ko-attr* k) +sema-attr-priority+) 0) 0 1)))
        (loop
          (let ((n -1))
            (declare (type (signed-byte 32) n))
            (dotimes (i +max-threads+)
              (when (and (kcore-waits-for i +wt-sema+ uid) (or (= stop 1) (<= (aref *th-wait-val* i) (ko-v k 1)))
                         (or (< n 0) (kcore-before i n prio)))
                (setq n i)))
            (when (or (< n 0) (> (aref *th-wait-val* n) (ko-v k 1))) (return))
            (setf (ko-v k 1) (- (ko-v k 1) (aref *th-wait-val* n)))
            (kcore-resume n 0))))))
  nil)

(defphle #xD6DA4BA1 "sceKernelCreateSema" (name attr init max opt)
  (cond ((= name 0) +sce-error-error+)
        ((>= attr #x200) +sce-error-illegal-attr+)
        (t (let ((k (ko-new +tmid-sema+ name attr)))
             (if (< k 0)
                 +sce-error-no-memory+
                 (progn (setf (ko-v k 0) (sext 32 init) (ko-v k 1) (sext 32 init) (ko-v k 2) (sext 32 max))
                        (aref *ko-uid* k)))))))
(defphle #x28B6489C "sceKernelDeleteSema" (uid)
  (let ((k (ko-slot uid +tmid-sema+)))
    (if (< k 0)
        +sce-error-unknown-semid+
        (progn (kcore-release-all +wt-sema+ uid +sce-error-wait-delete+) (setf (aref *ko-type* k) 0) 0))))
(defphle #x3F53E640 "sceKernelSignalSema" (uid signal)
  (let ((k (ko-slot uid +tmid-sema+)))
    (cond ((< k 0) +sce-error-unknown-semid+)
          ((> (- (+ (ko-v k 1) (sext 32 signal)) (kcore-waiters +wt-sema+ uid)) (ko-v k 2)) +sce-error-sema-ovf+)
          (t (setf (ko-v k 1) (+ (ko-v k 1) (sext 32 signal)))
             (sema-serve uid 0)
             (hle-eat 900)                ; [PPSSPP] sceKernelSignalSema
             0))))
(defun sema-wait (uid count timeout)
  (declare (type u32 uid count timeout))
  (let ((k (ko-slot uid +tmid-sema+)) (n (sext 32 count)))
    ;; 900 cycles, 500 more past the count's check [PPSSPP] __KernelWaitSema
    (hle-eat (if (<= n 0) 900 1400))
    (cond ((> *ge-cb-depth* 0) +sce-error-illegal-context+)
          ((<= n 0) +sce-error-illegal-count+)
          ((< k 0) +sce-error-unknown-semid+)
          ((> n (ko-v k 2)) +sce-error-illegal-count+)
          ((and (>= (ko-v k 1) n) (= (kcore-waiters +wt-sema+ uid) 0))
           (setf (ko-v k 1) (- (ko-v k 1) n)) 0)
          (t (kcore-wait +wt-sema+ uid n timeout)))))
(defphle #x4E3A1105 "sceKernelWaitSema" (uid count timeout) (sema-wait uid count timeout))
(defphle #x6D212BAC "sceKernelWaitSemaCB" (uid count timeout) (sema-wait uid count timeout))
(defphle #x58B1F937 "sceKernelPollSema" (uid count)
  (let ((k (ko-slot uid +tmid-sema+)) (n (sext 32 count)))
    (cond ((<= n 0) +sce-error-illegal-count+)
          ((< k 0) +sce-error-unknown-semid+)
          ((and (>= (ko-v k 1) n) (= (kcore-waiters +wt-sema+ uid) 0))
           (setf (ko-v k 1) (- (ko-v k 1) n)) 0)
          (t +sce-error-sema-zero+))))
(defphle #x8FFDF9A2 "sceKernelCancelSema" (uid count numptr)
  (let ((k (ko-slot uid +tmid-sema+)) (n (sext 32 count)))
    (cond ((< k 0) +sce-error-unknown-semid+)
          ((> n (ko-v k 2)) +sce-error-illegal-count+)
          (t (when (/= numptr 0) (put32 (logand numptr #x1FFFFFFF) (kcore-waiters +wt-sema+ uid)))
             (setf (ko-v k 1) (if (< n 0) (ko-v k 0) n))
             (kcore-release-all +wt-sema+ uid +sce-error-wait-cancel+)
             0))))
(defphle #xBC6FEBC5 "sceKernelReferSemaStatus" (uid info)
  (let ((k (ko-slot uid +tmid-sema+)) (p (logand info #x1FFFFFFF)))
    (cond ((< k 0) +sce-error-unknown-semid+)
          ((= (mem-read 32 p :le) 0) 0)
          (t (put32 p +sema-info-size+) (ko-put-name k (+ p 4)) (put32 (+ p 36) (aref *ko-attr* k))
             (put32 (+ p 40) (wrap 32 (ko-v k 0))) (put32 (+ p 44) (wrap 32 (ko-v k 1)))
             (put32 (+ p 48) (wrap 32 (ko-v k 2))) (put32 (+ p 52) (kcore-waiters +wt-sema+ uid))
             0))))
