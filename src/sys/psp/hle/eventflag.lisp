;;;; eventflag.lisp - the kernel's event flags.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An event flag's pattern (its first and current values in the object's
;;;; values 0 and 1) and its waiters, in the order of their waits, each with the
;;;; bits it waits for, how (AND or OR 1h, clearing its bits 20h or all 10h) and
;;;; where the pattern goes when it is let go: on a match the pattern before it
;;;; clears, else (a timeout, a cancel, a deletion) the pattern then. One waiter
;;;; at a time unless the attribute 200h allows more. The console's checks and
;;;; errors [PPSSPP] sceKernelEventFlag.cpp, read for facts; [PSPAUTOTESTS]
;;;; threads/events.

(in-package :sys.psp)

(defconstant +evf-attr-multi+ #x200)
(defconstant +evf-or+ #x01)
(defconstant +evf-clearall+ #x10)
(defconstant +evf-clear+ #x20)
;; SceKernelEventFlagInfo's size [PSPSDK]
(defconstant +evf-info-size+ 52)

;; does pattern PAT meet BITS in MODE
(defun evf-matches (pat bits mode)
  (declare (type u32 pat bits mode))
  (if (= (logand mode +evf-or+) 0) (= (logand bits pat) bits) (/= (logand bits pat) 0)))

;; event flag K's pattern against BITS in MODE: on a match the pattern written to OUT (0 none) and
;; cleared as MODE says -> 1, else 0
(defun evf-apply (k bits mode out)
  (declare (type u32 k bits mode out))
  (let ((pat (wrap 32 (ko-v k 1))))
    (if (evf-matches pat bits mode)
        (progn
          (when (/= out 0) (put32 (logand out #x1FFFFFFF) pat))
          (when (/= (logand mode +evf-clear+) 0) (setf (ko-v k 1) (logand pat (wrap 32 (lognot bits)))))
          (when (/= (logand mode +evf-clearall+) 0) (setf (ko-v k 1) 0))
          1)
        0)))

;; a waiter I let go without a match: the pattern then written where it asked
(defun evf-put-pattern (i uid)
  (declare (type u32 i uid))
  (let ((k (ko-slot uid +tmid-eventflag+)) (out (aref *th-wait-out* i)))
    (when (and (>= k 0) (/= out 0)) (put32 (logand out #x1FFFFFFF) (wrap 32 (ko-v k 1)))))
  nil)

;; every waiter of UID let go with RESULT, the pattern written for each -> how many
(defun evf-release-all (uid result)
  (declare (type u32 uid result))
  (let ((n 0))
    (dotimes (i +max-threads+)
      (when (kcore-waits-for i +wt-eventflag+ uid) (evf-put-pattern i uid) (kcore-resume i result) (setq n (1+ n))))
    n))

(defphle #x55C20A00 "sceKernelCreateEventFlag" (name attr init opt)
  (cond ((= name 0) +sce-error-error+)
        ((or (/= (logand attr #x100) 0) (>= attr #x300)) +sce-error-illegal-attr+)
        (t (let ((k (ko-new +tmid-eventflag+ name attr)))
             (if (< k 0)
                 +sce-error-no-memory+
                 (progn (setf (ko-v k 0) init (ko-v k 1) init) (aref *ko-uid* k)))))))
(defphle #xEF9E4C70 "sceKernelDeleteEventFlag" (uid)
  (let ((k (ko-slot uid +tmid-eventflag+)))
    (if (< k 0)
        +sce-error-unknown-evfid+
        (progn (evf-release-all uid +sce-error-wait-delete+) (setf (aref *ko-type* k) 0) 0))))
;; a set lets go every waiter it now matches, in their order
(defphle #x1FB15A32 "sceKernelSetEventFlag" (uid bits)
  (let ((k (ko-slot uid +tmid-eventflag+)))
    (if (< k 0)
        +sce-error-unknown-evfid+
        (progn
          (setf (ko-v k 1) (logior (wrap 32 (ko-v k 1)) bits))
          (let ((seq 0))
            (declare (type u64 seq))
            (loop
              (let ((n -1))
                (declare (type (signed-byte 32) n))
                (dotimes (i +max-threads+)
                  (when (and (kcore-waits-for i +wt-eventflag+ uid) (> (aref *th-wait-seq* i) seq)
                             (or (< n 0) (< (aref *th-wait-seq* i) (aref *th-wait-seq* n))))
                    (setq n i)))
                (when (< n 0) (return))
                (setq seq (aref *th-wait-seq* n))
                (let ((v (aref *th-wait-val* n)))
                  (when (= (evf-apply k (wrap 32 v) (wrap 32 (ash v -32)) (aref *th-wait-out* n)) 1)
                    (kcore-resume n 0))))))
          (hle-eat 430)                 ; [PPSSPP] sceKernelSetEventFlag
          0))))
(defphle #x812346E4 "sceKernelClearEventFlag" (uid bits)
  (let ((k (ko-slot uid +tmid-eventflag+)))
    (if (< k 0)
        +sce-error-unknown-evfid+
        (progn (setf (ko-v k 1) (logand (wrap 32 (ko-v k 1)) bits)) (hle-eat 430) 0))))   ; [PPSSPP]
(defun evf-wait (uid bits mode out timeout)
  (declare (type u32 uid bits mode out timeout))
  (let ((k (ko-slot uid +tmid-eventflag+)))
    (cond ((> *ge-cb-depth* 0) +sce-error-illegal-context+)
          ((/= (logand mode (wrap 32 (lognot (logior +evf-or+ +evf-clear+ +evf-clearall+)))) 0) +sce-error-illegal-mode+)
          ((= bits 0) +sce-error-evf-ilpat+)
          ((< k 0) +sce-error-unknown-evfid+)
          ;; 500 cycles when it matches or waits [PPSSPP] sceKernelWaitEventFlag
          ((= (evf-apply k bits mode out) 1) (hle-eat 500) 0)
          ((and (> (kcore-waiters +wt-eventflag+ uid) 0) (= (logand (aref *ko-attr* k) +evf-attr-multi+) 0))
           +sce-error-evf-multi+)
          (t (setf (aref *th-wait-out* *th-cur*) out)
             (let ((r (kcore-wait +wt-eventflag+ uid (logior bits (ash mode 32)) timeout)))
               (when (= r 0) (hle-eat 500))
               r)))))
(defphle #x402FCF22 "sceKernelWaitEventFlag" (uid bits mode out timeout) (evf-wait uid bits mode out timeout))
(defphle #x328C546A "sceKernelWaitEventFlagCB" (uid bits mode out timeout) (evf-wait uid bits mode out timeout))
(defphle #x30FD48F0 "sceKernelPollEventFlag" (uid bits mode out)
  (let ((k (ko-slot uid +tmid-eventflag+)))
    (cond ((/= (logand mode (wrap 32 (lognot (logior +evf-or+ +evf-clear+ +evf-clearall+)))) 0) +sce-error-illegal-mode+)
          ((and (/= (logand mode +evf-clear+) 0) (/= (logand mode +evf-clearall+) 0)) +sce-error-illegal-mode+)
          ((= bits 0) +sce-error-evf-ilpat+)
          ((progn (hle-eat 360) (< k 0)) +sce-error-unknown-evfid+)     ; [PPSSPP] sceKernelPollEventFlag
          ((= (evf-apply k bits mode out) 1) 0)
          (t (when (/= out 0) (put32 (logand out #x1FFFFFFF) (wrap 32 (ko-v k 1))))
             (if (and (> (kcore-waiters +wt-eventflag+ uid) 0) (= (logand (aref *ko-attr* k) +evf-attr-multi+) 0))
                 +sce-error-evf-multi+
                 +sce-error-evf-cond+)))))
(defphle #xCD203292 "sceKernelCancelEventFlag" (uid pattern numptr)
  (let ((k (ko-slot uid +tmid-eventflag+)))
    (if (< k 0)
        +sce-error-unknown-evfid+
        (progn
          (when (/= numptr 0) (put32 (logand numptr #x1FFFFFFF) (kcore-waiters +wt-eventflag+ uid)))
          (setf (ko-v k 1) pattern)
          (evf-release-all uid +sce-error-wait-cancel+)
          (hle-eat 580)                 ; [PPSSPP] sceKernelCancelEventFlag
          0))))
(defphle #xA66B0120 "sceKernelReferEventFlagStatus" (uid info)
  (let ((k (ko-slot uid +tmid-eventflag+)) (p (logand info #x1FFFFFFF)))
    (cond ((< k 0) +sce-error-unknown-evfid+)
          ((= (mem-read 32 p :le) 0) 0)
          (t (put32 p +evf-info-size+) (ko-put-name k (+ p 4)) (put32 (+ p 36) (aref *ko-attr* k))
             (put32 (+ p 40) (wrap 32 (ko-v k 0))) (put32 (+ p 44) (wrap 32 (ko-v k 1)))
             (put32 (+ p 48) (kcore-waiters +wt-eventflag+ uid))
             0))))
