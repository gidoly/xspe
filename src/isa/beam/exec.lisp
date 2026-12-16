;;;; exec.lisp - Erlang BEAM decoder, executor, step, and run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.beam)

(defun beam-illegal (cpu insn)
  (declare (type beam cpu) (ignore insn))
  (with-isa (beam) (raise :illegal)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((missing (remove-if (lambda (o) (member (beam-op-mnemonic o) *beam-defined*))
                            (beam-optab))))
    (when missing
      (error "BEAM optab rows without DEFBEAM: ~{~(~A~)~^ ~}" (mapcar #'beam-op-mnemonic missing))))

  (defun beam-sym (isa suffix)
    (intern (concatenate 'string (symbol-name isa) "-" suffix) :isa.beam))

  (defun beam-cpu-forms (m)
    (let ((isa (beam-model-isa m)))
      `((define-executor ,(beam-sym isa "EXECUTE") ,isa :illegal beam-illegal)
        (define-decoder ,(beam-sym isa "DECODE") ,isa)
        (defun ,(beam-sym isa "STEP") (cpu)
          (declare (type beam cpu))
          (with-isa (,isa)
            (let ((insn (mem 64 (insn-pc))))
              (step-begin)
              (,(beam-sym isa "EXECUTE") cpu insn)
              (setf (beam-steps cpu) (wrap 32 (+ (beam-steps cpu) 1)))
              (when (= (beam-exc cpu) 0)
                (step-end))))
          nil)
        (defun ,(beam-sym isa "RUN") (cpu max)
          (declare (type beam cpu) (type (unsigned-byte 32) max))
          (let ((n 0))
            (declare (type (unsigned-byte 32) n))
            (loop
              (when (or (/= (beam-halt cpu) +halt-run+) (/= (beam-exc cpu) 0) (>= n max))
                (return n))
              (,(beam-sym isa "STEP") cpu)
              (setq n (+ n 1)))))))))

(defmacro define-beam-cpus ()
  `(progn ,@(loop for m in (beam-models) append (beam-cpu-forms m))))

(define-beam-cpus)

(defmacro beam-step (model cpu)
  `(,(beam-sym (beam-model-isa model) "STEP") ,cpu))

(defmacro beam-run (model cpu max)
  `(,(beam-sym (beam-model-isa model) "RUN") ,cpu ,max))
