;;;; defsm.lisp - SM89 encodings (gen/enc.lisp) and DEFSM89, an instruction's semantics on its encoding.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isa/nvsass/sm86-defsm.lisp for Ada Lovelace (SM89): DEFSM89ENC records
;;;; each 128-bit encoding verified against [DOCUMENTSASS] sm_89_instructions.txt,
;;;; DEFSM89 defines a single instruction on its encoding, and DEFSM89-ALU expands
;;;; one body across all operand forms (-rr -ri -rc -ir -cr -ur -ru) and their
;;;; uniform datapath counterparts (uBASE-*).

(in-package :isa.nvsass)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *sm89-encodings* nil "((name encoding sail form docsass) ...), the last defined first")

  (defun sm89-encoding (name)
    (or (second (assoc name *sm89-encodings*))
        (error "no SM89 encoding ~S in src/isa/nvsass/gen" name)))

  (defun sm89-encodings () (reverse *sm89-encodings*)))

(defmacro defsm89enc (name encoding &key sail form docsass)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *sm89-encodings* (cons (list ',name ,encoding ,sail ,form ,docsass)
                                  (remove ',name *sm89-encodings* :key #'first)))
     ',name))

(defmacro defsm89 (name &rest options-and-body)
  `(definsn sm89 ,name ,(sm89-encoding name) ,@options-and-body))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *sm89-alu-forms* '("RR" "RI" "RC" "IR" "CR" "UR" "RU"))

  (defvar *sm89-ualu* nil
    "the uniform forms of DEFSM89-ALU: the uniform datapath's ALU encodings (asm.lisp)")

  (defvar *sm89-uniform-guarded* nil
    "the encodings whose guard is a uniform predicate (exec.lisp)")

  (defun sm89-enc-field-p (name field)
    "does encoding NAME have the field FIELD (a symbol)?"
    (and (search (concatenate 'string " " (string-downcase (symbol-name field)) ":")
                 (concatenate 'string " " (sm89-encoding name)))
         t))

  (defun sm89-alu-encodings (base)
    "((name uniform form) ...): the encodings BASE-<form> and uBASE-<form> of the table"
    (let ((out nil) (b (symbol-name base)))
      (dolist (e (sm89-encodings) (nreverse out))
        (let* ((n (symbol-name (first e))) (dash (position #\- n :from-end t)))
          (when dash
            (let ((head (subseq n 0 dash)) (form (subseq n (+ dash 1))))
              (when (member form *sm89-alu-forms* :test #'string=)
                (cond ((string= head b) (push (list (first e) 0 form) out))
                      ((string= head (concatenate 'string "U" b)) (push (list (first e) 1 form) out))))))))))

  (defun sm89-missing-operand-p (name body)
    (let ((missing (remove-if (lambda (f) (sm89-enc-field-p name f)) '(ra rb rc imm cbuf-bank cbuf-offset ub uc))))
      (labels ((in (x) (if (consp x) (or (in (car x)) (in (cdr x))) (and x (member x missing)))))
        (and (in body) t))))

  (defun sm89-operands (name u form)
    "the alist of DEFSM89-ALU's operand symbols for encoding NAME (uniform U, FORM)"
    (let* ((r (lambda (f) (if (= u 1) `(reg ugpr (wrap 6 ,f)) `(reg gpr ,f))))
           (r-next (lambda (f) (if (= u 1)
                                   `(reg ugpr (if (= (wrap 6 ,f) 63) 63 (wrap 6 (+ ,f 1))))
                                   `(reg gpr (if (= ,f 255) 255 (wrap 8 (+ ,f 1)))))))
           (cb '(cbuf cbuf-bank cbuf-offset))
           (cb-next '(cbuf cbuf-bank (+ cbuf-offset 4)))
           (ub '(reg ugpr (wrap 6 ub)))
           (uc '(reg ugpr (wrap 6 uc)))
           (uc-next '(reg ugpr (if (= (wrap 6 uc) 63) 63 (wrap 6 (+ uc 1)))))
           (bc (cond ((string= form "RR") (list (funcall r 'rb) (funcall r 'rc) (funcall r-next 'rb) (funcall r-next 'rc)))
                     ((string= form "RI") (list (funcall r 'rb) 'imm (funcall r-next 'rb) nil))
                     ((string= form "RC") (list (funcall r 'rb) cb (funcall r-next 'rb) cb-next))
                     ((string= form "IR") (list 'imm (funcall r 'rc) nil (funcall r-next 'rc)))
                     ((string= form "CR") (list cb (funcall r 'rc) cb-next (funcall r-next 'rc)))
                     ((string= form "UR") (list ub (funcall r 'rc) (funcall r-next 'ub) (funcall r-next 'rc)))
                     (t (list (funcall r 'rb) uc (funcall r-next 'rb) uc-next)))))
      (append
       (loop for (f . v) in '((lanes . 15)) unless (sm89-enc-field-p name f) collect (cons f v))
       (list (cons 'op-a (funcall r 'ra))
             (cons 'op-a-next (funcall r-next 'ra))
             (cons 'op-b (first bc)) (cons 'op-c (second bc))
             (cons 'op-b-next (third bc)) (cons 'op-c-next (fourth bc))
             (cons 'abs-a (if (sm89-enc-field-p name 'a-abs) 'a-abs 0))
             (cons 'abs-b (if (sm89-enc-field-p name 'b-abs) 'b-abs 0))
             (cons 'abs-c (if (sm89-enc-field-p name 'c-abs) 'c-abs 0))
             (cons 'neg-a (if (sm89-enc-field-p name 'a-neg) 'a-neg 0))
             (cons 'neg-b (if (sm89-enc-field-p name 'b-neg) 'b-neg 0))
             (cons 'neg-c (if (sm89-enc-field-p name 'c-neg) 'c-neg 0))
             (cons 'uni u))))))

(defmacro defsm89-alu (base (&key doc refused) &body body)
  "one DEFSM89 for each form of BASE and of its uniform instruction"
  (let ((encs (sm89-alu-encodings base)))
    (unless encs (error "no SM89 encoding of the ALU instruction ~S" base))
    `(progn
       (sm89-uniform-guard ,@(loop for (name u) in encs when (= u 1) collect name))
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setq *sm89-ualu* (union ',(loop for (name u) in encs when (= u 1) collect name) *sm89-ualu*)))
       ,@(loop for (name u form) in encs
               for placed = (sublis (sm89-operands name u form) body)
               collect `(defsm89 ,name (:doc ,doc)
                          ,@(cond ((or (member name refused) (sm89-missing-operand-p name placed))
                                   '((raise :not-described)))
                                  ((sm89-enc-field-p name 'cbuf-cx)
                                   `((if (= cbuf-cx 1) (raise :not-described) (progn ,@placed))))
                                  (t placed)))))))

(defmacro sm89-uniform-guard (&rest names)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *sm89-uniform-guarded* (union ',names *sm89-uniform-guarded*))
     nil))

(defmacro set-dst (u v) (if (eql u 1) `(set-reg ugpr (wrap 6 rd) ,v) `(set-reg gpr rd ,v)))
(defmacro set-dst-next (u v)
  (if (eql u 1)
      `(unless (= (wrap 6 rd) 63) (set-reg ugpr (wrap 6 (+ rd 1)) ,v))
      `(unless (= rd 255) (set-reg gpr (wrap 8 (+ rd 1)) ,v))))
(defmacro pred-at (u n neg) `(logxor ,(if (eql u 1) `(upred ,n) `(pred ,n)) ,neg))
(defmacro set-pred-at (u n v) (if (eql u 1) `(set-upred ,n ,v) `(set-pred ,n ,v)))
