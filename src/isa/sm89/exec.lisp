;;;; exec.lisp - SM89 as a guest: the executor, decoder and one warp's step.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sm89)

(defun sm89-illegal (cpu insn)
  (declare (type sm89 cpu) (type (unsigned-byte 128) insn) (ignore insn))
  (with-isa (sm89) (raise :illegal)))

(define-executor sm89-execute sm89 :illegal sm89-illegal)
(define-decoder sm89-decode sm89)

(defmacro sm89-guard (insn)
  "1 where the guard of INSN holds: its predicate, of UP for the uniform-guarded encodings"
  (let ((uniform (loop for i in (isa-insn-list 'sm89) for k from 0
                       when (member (insn-name i) *sm89-uniform-guarded*) collect k)))
    `(let ((n (bit-field ,insn 12 3)))
       (logxor (bit-at ,insn 15)
               ,(if uniform
                    `(case (sm89-decode ,insn) (,uniform (upred n)) (t (pred n)))
                    '(pred n))))))

(defun sm89-lane-step (cpu insn pc)
  (declare (type sm89 cpu) (type (unsigned-byte 128) insn) (type (unsigned-byte 64) pc))
  (with-isa (sm89)
    (setf (sm89-pc cpu) pc (sm89-exc cpu) 0)
    (step-begin)
    (when (= (sm89-guard insn) 1)
      (sm89-execute cpu insn))
    (when (= (sm89-exc cpu) 0) (step-end))))

(defun sm89-warp-step (w)
  (declare (type sm89-warp w))
  (let* ((pc (sm89-warp-pc w))
         (insn (with-isa (sm89) (mem 128 pc))))
    (dotimes (lane +warp+)
      (when (and (= (sm89-warp-exc w) 0) (= (bit-at (sm89-warp-mask w) lane) 1))
        (let ((cpu (aref (sm89-warp-lanes w) lane)))
          (sm89-lane-step cpu insn pc)
          (setf (sm89-warp-exc w) (sm89-exc cpu)))))
    (when (= (sm89-warp-exc w) 0)
      (setf (sm89-warp-pc w) (wrap 64 (+ pc 16))))))
