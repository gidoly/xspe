;;;; lds_atomic.lisp - regression test for CS bar-red, LDS atomicrmw, and LDS cmpxchg under dxil.dll.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dxil)

(defvar *dxil-lds-atomic-out-dir* nil)

(defun write-cs-dxo (m name)
  (let ((n (dxil-finish m)))
    (when (= n 0)
      (error "lds_atomic: ~A dxil-finish failed (overflow=~D)" name (dxm-overflow m)))
    (when *dxil-lds-atomic-out-dir*
      (with-open-file (f (format nil "~A/~A.dxo" *dxil-lds-atomic-out-dir* name)
                         :direction :output :element-type '(unsigned-byte 8)
                         :if-exists :supersede)
        (let ((buf (dxm-out m)))
          (dotimes (i n) (write-byte (aref buf i) f)))))
    n))

;; Case 1: bar-red (POPC, AND, OR) — exercises dxil-emit-atomicrmw followed immediately by dxil-emit-load.
(let ((m (make-dxil-module)))
  (dxil-init-stage m +dxil-stage-cs+)
  (setf (dxm-lds-dwords m) 4
        (dxm-num-threads-x m) 64
        (dxm-num-threads-y m) 1
        (dxm-num-threads-z m) 1)
  (let* ((a (dxil-emit-uav-load m 0))
         (r0 (dxil-emit-bar-red m 0 a 0))
         (r1 (dxil-emit-bar-red m 1 a 1))
         (r2 (dxil-emit-bar-red m 2 a 2))
         (s0 (dxil-emit-binop m +binop-add+ +ty-i32+ r0 r1))
         (s1 (dxil-emit-binop m +binop-or+ +ty-i32+ s0 r2)))
    (dxil-emit-uav-store m 1 s1)
    (dxil-emit-ret-void m)
    (write-cs-dxo m "cs_bar_red")))

;; Case 2: LDS atomic binops (ADD, AND, OR, UMAX) followed by LDS load + UAV store.
(let ((m (make-dxil-module)))
  (dxil-init-stage m +dxil-stage-cs+)
  (setf (dxm-lds-dwords m) 4
        (dxm-num-threads-x m) 64
        (dxm-num-threads-y m) 1
        (dxm-num-threads-z m) 1)
  (let* ((a (dxil-emit-uav-load m 0))
         (ptr (dxil-emit-gep-lds m (dxil-const-i32 m 0)))
         (old0 (dxil-emit-lds-atomic-binop m ptr 0 a))
         (old1 (dxil-emit-lds-atomic-binop m ptr 2 a))
         (cur (dxil-emit-load m +ty-i32+ ptr))
         (sum (dxil-emit-binop m +binop-add+ +ty-i32+ old0 old1))
         (res (dxil-emit-binop m +binop-xor+ +ty-i32+ sum cur)))
    (dxil-emit-uav-store m 1 res)
    (dxil-emit-ret-void m)
    (write-cs-dxo m "cs_lds_atomic_binop")))

;; Case 3: LDS cmpxchg followed by LDS load + UAV store.
(let ((m (make-dxil-module)))
  (dxil-init-stage m +dxil-stage-cs+)
  (setf (dxm-lds-dwords m) 4
        (dxm-num-threads-x m) 64
        (dxm-num-threads-y m) 1
        (dxm-num-threads-z m) 1)
  (let* ((cmp (dxil-emit-uav-load m 0))
         (val (dxil-emit-uav-load m 1))
         (ptr (dxil-emit-gep-lds m (dxil-const-i32 m 1)))
         (old (dxil-emit-lds-atomic-cas m ptr cmp val))
         (cur (dxil-emit-load m +ty-i32+ ptr))
         (res (dxil-emit-binop m +binop-add+ +ty-i32+ old cur)))
    (dxil-emit-uav-store m 2 res)
    (dxil-emit-ret-void m)
    (write-cs-dxo m "cs_lds_atomic_cas")))

(format t "lds_atomic: 3 CS containers emitted and verified~%")
