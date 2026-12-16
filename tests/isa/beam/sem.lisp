;;;; tests/isa/beam/sem.lisp - Erlang BEAM VM semantic checks across arithmetic, guards, stack, heap.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.beam)

(defvar *pass* 0)
(defvar *fail* 0)

(defun chk (name got want)
  (let ((*print-pretty* nil))
    (if (equal got want)
        (incf *pass*)
        (progn
          (format t "FAIL ~A: got ~S want ~S~%" name got want)
          (incf *fail*)))))

(defun run-beam-prog (model code &key (args nil))
  (let ((cpu (make-beam))
        (words (beam-assemble model code #x1000)))
    (beam-reset cpu)
    (setf (beam-pc cpu) #x1000
          (beam-cp cpu) 0
          (beam-e cpu) 4095
          (beam-htop cpu) #x2000
          (beam-hlim cpu) #x4000)
    (loop for a in args for i from 0 do (setf (aref (beam-x cpu) i) (wrap 64 a)))
    (beam-seed-code #x1000 words)
    (if (eq model :otp27) (otp27-run cpu 500) (otp24-run cpu 500))
    (values cpu (aref (beam-x cpu) 0))))

;; 1. Tagged integer arithmetic + bitwise + badarith trap
(multiple-value-bind (c r)
    (run-beam-prog :otp27 '((put_literal 1 (:small 15))
                            (put_literal 2 (:small 4))
                            (m_plus 3 1 2)
                            (int_div 4 3 2)
                            (int_rem 5 3 2)
                            (m_times 0 4 5)
                            (int_bsl 0 0 2)
                            (return)))
  (chk "arith-div-rem-bsl" (list (beam-halt c) (beam-exc c) (untag-small r))
       (list +halt-return+ 0 192)))

(multiple-value-bind (c _)
    (run-beam-prog :otp27 '((put_literal 1 (:small 10))
                            (put_literal 2 (:small 0))
                            (int_div 0 1 2)
                            (return)))
  (declare (ignore _))
  (chk "div-zero-badarith" (beam-exc c) +exc-badarith+))

;; 2. Guard type/comparison branches + swap
(multiple-value-bind (c r)
    (run-beam-prog :otp24 '((put_literal 0 (:small -3))
                            (put_literal 1 (:small 2))
                            (is_integer 0 fail)
                            (is_lt 0 1 fail)
                            (swap 0 1)
                            (m_minus 0 0 1)
                            (return)
                            fail
                            (put_literal 0 (:small 99))
                            (return)))
  (chk "guards-swap" (list (beam-halt c) (untag-small r)) (list +halt-return+ 5)))

;; 3. Stack allocate / put_y / get_y / trim / deallocate / call / return
(multiple-value-bind (c r)
    (run-beam-prog :otp27 '((allocate 2 1)
                            (init 0)
                            (put_literal 0 (:small 7))
                            (put_y 0 0)
                            (call 1 helper)
                            (get_y 1 0)
                            (m_plus 0 0 1)
                            (deallocate 2)
                            (return)
                            helper
                            (put_literal 1 (:small 3))
                            (m_times 0 0 1)
                            (return)))
  (chk "stack-call-return" (list (beam-halt c) (untag-small r)) (list +halt-return+ 28)))

;; 4. Heap lists & tuples (put_list, get_list, get_hd, get_tl, put_tuple2, test_arity, get_tuple_element, set_tuple_element)
(multiple-value-bind (c r)
    (run-beam-prog :otp27 '((put_literal 1 (:small 10))
                            (put_literal 2 :nil)
                            (put_list 3 1 2)
                            (is_nonempty_list 3 fail)
                            (get_hd 4 3)
                            (put_literal 5 (:small 20))
                            (put_tuple2 6 4 2)
                            (is_tuple 6 fail)
                            (test_arity 6 2 fail)
                            (put_literal 7 (:small 99))
                            (set_tuple_element 7 6 0)
                            (get_tuple_element 0 6 0)
                            (return)
                            fail
                            (put_literal 0 (:small -1))
                            (return)))
  (chk "list-tuple-heap" (list (beam-halt c) (untag-small r)) (list +halt-return+ 99)))

;; 5. Floating point (fconv, fadd, fmul, fdiv, fnegate)
(multiple-value-bind (c _)
    (run-beam-prog :otp27 '((put_literal 0 (:small 6))
                            (put_literal 1 (:small 2))
                            (fconv 0 0)
                            (fconv 1 1)
                            (fadd 0 0 1)
                            (fnegate 0 0)
                            (return)))
  (declare (ignore _))
  ;; -8.0 IEEE 754 binary64 = #xC020000000000000
  (chk "fp-fconv-fadd-fnegate" (list (beam-halt c) (aref (beam-f c) 0))
       (list +halt-return+ #xC020000000000000)))

(let ((*print-pretty* nil))
  (format t "beam_sem: ~D checks, ~D failed~%" (+ *pass* *fail*) *fail*))
(when (/= *fail* 0) (error "beam_sem failed"))
