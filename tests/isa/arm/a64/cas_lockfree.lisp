;;;; cas_lockfree.lisp - verify A64 :a64-cas store-exclusives and LSE atomics avoid software line-locked.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.a64)

(defun tree-has-sym (form name)
  (cond ((symbolp form) (string= (symbol-name form) name))
        ((consp form) (or (tree-has-sym (car form) name) (tree-has-sym (cdr form) name)))
        (t nil)))

(defun check-no-line-lock (label form)
  (let* ((exp (macroexpand-1 form))
         (has-ll (or (tree-has-sym exp "LINE-LOCKED")
                     (tree-has-sym exp "HOST-LINE-LOCK"))))
    (format t "~A: line-locked=~A~%" label (if has-ll 1 0))))

(defun test-a64-cas-lockfree ()
  ;; 1. Verify macro expansions under :a64-cas emit hardware CAS/RMW directly without line-locked
  (check-no-line-lock "stx1-el0-32" '(stx1-el0 32))
  (check-no-line-lock "stx1-el0-64" '(stx1-el0 64))
  (check-no-line-lock "stxp-cas-32" '(stxp-cas 32))
  (check-no-line-lock "stxp-cas-64" '(stxp-cas 64))
  (check-no-line-lock "lse-rmw-32" '(lse-rmw 32 :add 1))
  (check-no-line-lock "lse-rmw-64" '(lse-rmw 64 :cas 2 1))

  ;; 2. Verify host-wmem-cas128 & host-wmem-cmpxchg128 aligned and unaligned semantics
  (let ((ea #x10000)
        (ea-un #x10008))
    (core:wmem-write 64 ea #x1122334455667788)
    (core:wmem-write 64 (+ ea 8) #x99AABBCCDDEEFF00)
    (let* ((ok1 (core:host-wmem-cas128 ea #x1122334455667788 #x99AABBCCDDEEFF00 #xCAFEBABE12345678 #xDEADBEEF87654321))
           (ok2 (core:host-wmem-cas128 ea #x1122334455667788 #x99AABBCCDDEEFF00 1 2))
           (lo (core:wmem-read 64 ea))
           (hi (core:wmem-read 64 (+ ea 8))))
      (format t "cas128-aligned: ok1=~D ok2=~D lo=#x~X hi=#x~X~%" ok1 ok2 lo hi))
    (core:wmem-write 64 ea-un #x0102030405060708)
    (core:wmem-write 64 (+ ea-un 8) #x1112131415161718)
    (let* ((ok3 (core:host-wmem-cas128 ea-un #x0102030405060708 #x1112131415161718 #xAAAABBBBCCCCDDDD #xEEEEFFFF00001111))
           (lo (core:wmem-read 64 ea-un))
           (hi (core:wmem-read 64 (+ ea-un 8))))
      (format t "cas128-unaligned: ok3=~D lo=#x~X hi=#x~X~%" ok3 lo hi))))

(test-a64-cas-lockfree)
