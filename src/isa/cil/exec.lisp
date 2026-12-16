;;;; exec.lisp - .NET CIL decoder, executor, variable instruction length, step, and run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(defun cil-illegal (cpu insn)
  (declare (type cil cpu) (ignore insn))
  (with-isa (cil) (raise :illegal)))

;; 48-bit little-endian instruction window at guest byte address A
(defmacro cil-fetch (a)
  (let ((g (gensym "A")))
    `(let ((,g ,a))
       (logior ,@(loop for k below 6 collect `(ash (mem 8 (+ ,g ,k)) ,(* 8 k)))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cil-length-groups (prefix)
    (let ((h nil))
      (dolist (o (cil-optab) (sort h #'< :key #'car))
        (when (and (eql (cil-op-prefix o) prefix)
                   (not (eq (cil-op-mnemonic o) 'switch)))
          (let* ((l (cil-op-length o))
                 (c (assoc l h)))
            (if c (push (cil-op-opcode o) (cdr c))
                  (push (list l (cil-op-opcode o)) h)))))))

  ;; Verify every optab row has a DEFCIL before defining decoders/executors
  (let ((missing (remove-if (lambda (o) (member (cil-op-mnemonic o) *cil-defined*))
                            (cil-optab))))
    (when missing
      (error "CIL optab rows without DEFCIL: ~{~(~A~)~^ ~}" (mapcar #'cil-op-mnemonic missing)))))

(defmacro define-cil-length ()
  `(defun cil-insn-length (cpu insn)
     (declare (type cil cpu) (type (unsigned-byte 48) insn) (ignorable cpu))
     (with-isa (cil)
       (case (ldb (byte 8 0) insn)
         (#x45 (wrap 32 (+ 5 (* 4 (mem 32 (+ (insn-pc) 1))))))
         (#xFE (case (ldb (byte 8 8) insn)
                 ,@(mapcar (lambda (c) `(,(cdr c) ,(car c))) (cil-length-groups #xFE))
                 (otherwise 2)))
         ,@(mapcar (lambda (c) `(,(cdr c) ,(car c))) (cil-length-groups nil))
         (otherwise 1)))))

(define-cil-length)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cil-sym (isa suffix)
    (intern (concatenate 'string (symbol-name isa) "-" suffix) :isa.cil))

  (defun cil-cpu-forms (m)
    (let ((isa (cil-model-isa m)))
      `((define-executor ,(cil-sym isa "EXECUTE") ,isa :illegal cil-illegal)
        (define-decoder ,(cil-sym isa "DECODE") ,isa)
        (defun ,(cil-sym isa "STEP") (cpu)
          (declare (type cil cpu))
          (with-isa (,isa)
            (let ((insn (cil-fetch (insn-pc))))
              (step-begin (cil-insn-length cpu insn))
              (,(cil-sym isa "EXECUTE") cpu insn)
              (setf (cil-steps cpu) (wrap 32 (+ (cil-steps cpu) 1)))
              (when (= (cil-exc cpu) 0)
                (step-end))))
          nil)
        (defun ,(cil-sym isa "RUN") (cpu max)
          (declare (type cil cpu) (type (unsigned-byte 32) max))
          (let ((n 0))
            (declare (type (unsigned-byte 32) n))
            (loop
              (when (or (/= (cil-halt cpu) +halt-run+) (/= (cil-exc cpu) 0) (>= n max))
                (return n))
              (,(cil-sym isa "STEP") cpu)
              (setq n (+ n 1)))))))))

(defmacro define-cil-cpus ()
  `(progn ,@(loop for m in (cil-models) append (cil-cpu-forms m))))

(define-cil-cpus)

(defmacro cil-step (model cpu)
  `(,(cil-sym (cil-model-isa model) "STEP") ,cpu))

(defmacro cil-run (model cpu max)
  `(,(cil-sym (cil-model-isa model) "RUN") ,cpu ,max))
