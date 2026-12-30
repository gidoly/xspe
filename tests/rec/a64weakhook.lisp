;;;; a64weakhook.lisp - test stub defining OS.HORIZON.KERNEL::OS-WEAK-CALL before src/rec/a64.lisp
;;;; so DEFINE-A64-GUEST wires :weak-call into REC-RUN for rec_a64_weak_call.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.horizon.kernel)

(declaim (type (unsigned-byte 64) *wc-weak-hits* *wc-strong-hits* *wc-not-weak-hits*))
(defparameter *wc-weak-hits* 0)
(defparameter *wc-strong-hits* 0)
(defparameter *wc-not-weak-hits* 0)

(defun os-weak-call (cpu)
  "test :weak-call handler:
   - SVC #x1E: lock-free completion (x0 = 7, pc += 4, exc = 0) -> 1
   - SVC #x22: strengthened completion (x0 = #x55, pc += 4, exc = 0) -> 2
   - other SVCs (e.g. #x21): not weak (pc, exc unchanged) -> 0"
  (declare (type a64 cpu))
  (let* ((pc (a64-pc cpu))
         (n (ldb (byte 16 5) (host-wmem-read32 pc))))
    (declare (type (unsigned-byte 64) pc) (type (unsigned-byte 32) n))
    (cond
      ((= n #x1E)
       (setf (aref (a64-x cpu) 0) 7
             (a64-pc cpu) (wrap 64 (+ pc 4))
             (a64-exc cpu) 0)
       (setq *wc-weak-hits* (+ *wc-weak-hits* 1))
       1)
      ((= n #x22)
       (setf (aref (a64-x cpu) 0) #x55
             (a64-pc cpu) (wrap 64 (+ pc 4))
             (a64-exc cpu) 0)
       (setq *wc-strong-hits* (+ *wc-strong-hits* 1))
       2)
      (t
       (setq *wc-not-weak-hits* (+ *wc-not-weak-hits* 1))
       0))))
