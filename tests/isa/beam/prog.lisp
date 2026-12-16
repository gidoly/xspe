;;;; tests/isa/beam/prog.lisp - Erlang BEAM factorial + cons-list sum + tuple program (eval & lowered C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.beam)

(defvar *cpu* (make-beam))
(declaim (type beam *cpu*))

(defmacro seed-beam (base-addr code)
  (let ((words (beam-assemble :otp27 code base-addr)))
    `(with-isa (beam)
       ,@(loop for w in words for i from 0 collect `(set-mem 64 (+ ,base-addr ,(* i 8)) ,w)))))

(define-entry main "main" ()
  (let ((cpu *cpu*)
        (steps 0)
        (res 0))
    (declare (type beam cpu) (type (unsigned-byte 32) steps) (type (unsigned-byte 64) res))
    (beam-reset cpu)
    (setf (beam-pc cpu) #x1000
          (beam-cp cpu) 0
          (beam-e cpu) 4095
          (beam-htop cpu) #x2000
          (beam-hlim cpu) #x4000)
    (seed-beam #x1000
               ;; main: build list [10, 20, 30], sum it via loop, add fact(5)=120 -> 180
               ((put_literal 1 (:small 30))
                (put_literal 2 :nil)
                (put_list 2 1 2)
                (put_literal 1 (:small 20))
                (put_list 2 1 2)
                (put_literal 1 (:small 10))
                (put_list 0 1 2)
                (put_literal 1 (:small 0))
                (allocate 1 2)
                (call 2 sum_list)
                (put_y 0 0)
                (put_literal 0 (:small 5))
                (put_literal 1 (:small 1))
                (call 2 fact)
                (get_y 1 0)
                (m_plus 0 0 1)
                (deallocate 1)
                (return)
                sum_list
                (is_nonempty_list 0 sum_done)
                (get_list 2 0 0)
                (m_plus 1 1 2)
                (call_only 2 sum_list)
                sum_done
                (move 0 1)
                (return)
                fact
                (put_literal 2 (:small 1))
                (is_ge 2 0 fact_step)
                (move 0 1)
                (return)
                fact_step
                (m_times 1 1 0)
                (m_minus 0 0 2)
                (call_only 2 fact)))
    (setq steps (otp27-run cpu 500))
    (setq res (untag-small (aref (beam-x cpu) 0)))
    (host-write-string "beam: halt ")
    (host-write-dec (beam-halt cpu))
    (host-write-string ", exc ")
    (host-write-dec (beam-exc cpu))
    (host-write-string ", steps ")
    (host-write-dec steps)
    (host-write-string ", res ")
    (host-write-dec res)
    (host-newline))
  0)
