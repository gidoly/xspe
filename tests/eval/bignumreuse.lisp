;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; bignumreuse.lisp - live duplicate bignums and tight-loop transient bignum churn past CTIL_MAX_BIGNUMS (1 << 20).

(defun fill-live-dups (n)
  (let ((v (make-array n))
        (u32-base #x80000000)
        (u64-base #xFFFFFFFF00000000)
        (wide-base (ash 1 130)))
    (dotimes (i n)
      (let ((k (mod i 16)))
        (setf (svref v i)
              (cond ((< k 4) (+ u32-base k))
                    ((< k 8) (- -1000 k))
                    ((< k 12) (+ u64-base k))
                    (t (+ wide-base k))))))
    v))

(defun churn-distinct (n)
  (let ((x 0))
    (dotimes (i n)
      (setq x (+ #x80000000 i)))
    x))

(defun check-edges ()
  (let ((ht (make-hash-table :test 'eql))
        (edges (list (- (ash 1 130)) (- (ash 1 64)) -257 -256 -1 0
                     #x7FFFFFFF #x80000000 #xFFFFFFFF #x100000000
                     #xFFFFFFFFFFFFFFFF (ash 1 130))))
    (dolist (e edges)
      (setf (gethash (+ e 0) ht) (* e 2)))
    ;; Trigger GC via transient distinct bignum churn, then verify interned keys still match
    (let ((last (churn-distinct 1200000))
          (ok 0))
      (dolist (e edges)
        (when (eql (gethash (+ (- e 1) 1) ht) (* e 2))
          (incf ok)))
      (values last ok (length edges)))))

(let ((v (fill-live-dups 1200000)))
  (multiple-value-bind (last ok total) (check-edges)
    (format t "dups=~D match=~A churn=~D edges=~D/~D~%"
            (length v)
            (and (eql (svref v 0) #x80000000)
                 (eql (svref v 0) (svref v 16))
                 (eql (svref v 4) -1004)
                 (eql (svref v 4) (svref v 20))
                 (eql (svref v 8) #xFFFFFFFF00000008)
                 (eql (svref v 8) (svref v 24))
                 (eql (svref v 12) (+ (ash 1 130) 12))
                 (eql (svref v 12) (svref v 28))
                 (< (- (ash 1 64)) (- (ash 1 63)) 0))
            last ok total)))
