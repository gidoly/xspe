;;;; sass128-defsm.lisp - Unified 128-bit NVSASS encodings table and DEF<ISA> / DEF<ISA>-ALU macros.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *sass128-alu-forms* '("RR" "RI" "RC" "IR" "CR" "UR" "RU"))

  (defun %sass128-enc-field-p (encoding field)
    "True when ENCODING string contains FIELD:<width>."
    (and (search (concatenate 'string " " (string-downcase (symbol-name field)) ":")
                 (concatenate 'string " " encoding))
         t))

  (defun %sass128-alu-encodings (encodings base)
    "Return ((name uniform form) ...) from ENCODINGS for BASE-<form> and UBASE-<form>."
    (let ((out nil) (b (symbol-name base)))
      (dolist (e encodings (nreverse out))
        (let* ((n (symbol-name (first e))) (dash (position #\- n :from-end t)))
          (when dash
            (let ((head (subseq n 0 dash)) (form (subseq n (+ dash 1))))
              (when (member form *sass128-alu-forms* :test #'string=)
                (cond ((string= head b) (push (list (first e) 0 form) out))
                      ((string= head (concatenate 'string "U" b)) (push (list (first e) 1 form) out))))))))))

  (defun %sass128-missing-operand-p (encoding body)
    "True if BODY references an operand symbol absent from ENCODING."
    (let ((missing (remove-if (lambda (f) (%sass128-enc-field-p encoding f))
                              '(ra rb rc imm cbuf-bank cbuf-offset ub uc))))
      (labels ((in (x) (if (consp x) (or (in (car x)) (in (cdr x))) (and x (member x missing)))))
        (and (in body) t))))

  (defun %sass128-operands (encoding u form)
    "Build substitution alist of DEF<ISA>-ALU operand symbols for ENCODING, uniform U, FORM."
    (let* ((r (lambda (f) (if (= u 1) `(reg ugpr (wrap 6 ,f)) `(reg gpr ,f))))
           (r-next (lambda (f) (if (= u 1)
                                   `(reg ugpr (if (= (wrap 6 ,f) 63) 63 (wrap 6 (+ ,f 1))))
                                   `(reg gpr (if (= ,f 255) 255 (wrap 8 (+ ,f 1)))))))
           (cb '(cbuf cbuf-bank cbuf-offset))
           (cb-next '(cbuf cbuf-bank (+ cbuf-offset 4)))
           (ub '(reg ugpr ub))
           (ub-next '(reg ugpr (if (= (wrap 6 ub) 63) 63 (wrap 6 (+ ub 1)))))
           (uc '(reg ugpr uc))
           (uc-next '(reg ugpr (if (= (wrap 6 uc) 63) 63 (wrap 6 (+ uc 1)))))
           (bc (cond ((string= form "RR") (list (funcall r 'rb) (funcall r-next 'rb) (funcall r 'rc) (funcall r-next 'rc)))
                     ((string= form "RI") (list (funcall r 'rb) (funcall r-next 'rb) 'imm nil))
                     ((string= form "RC") (list (funcall r 'rb) (funcall r-next 'rb) cb cb-next))
                     ((string= form "IR") (list 'imm nil (funcall r 'rc) (funcall r-next 'rc)))
                     ((string= form "CR") (list cb cb-next (funcall r 'rc) (funcall r-next 'rc)))
                     ((string= form "UR") (list ub ub-next (funcall r 'rc) (funcall r-next 'rc)))
                     (t (list (funcall r 'rb) (funcall r-next 'rb) uc uc-next))))
           (second-is-c (member form '("RI" "RC" "RU") :test #'string=))
           (neg-b (if (%sass128-enc-field-p encoding 'b-neg) 'b-neg 0))
           (neg-c (if (%sass128-enc-field-p encoding 'c-neg) 'c-neg 0))
           (abs-b (if (%sass128-enc-field-p encoding 'b-abs) 'b-abs 0))
           (abs-c (if (%sass128-enc-field-p encoding 'c-abs) 'c-abs 0)))
      (append
       (loop for (f . v) in '((lanes . 15)) unless (%sass128-enc-field-p encoding f) collect (cons f v))
       (list (cons 'op-a (funcall r 'ra))
             (cons 'op-a-next (funcall r-next 'ra))
             (cons 'op-b (first bc)) (cons 'op-b-next (second bc))
             (cons 'op-c (third bc)) (cons 'op-c-next (fourth bc))
             (cons 'op-second (if second-is-c (third bc) (first bc)))
             (cons 'neg-a (if (%sass128-enc-field-p encoding 'a-neg) 'a-neg 0))
             (cons 'neg-b neg-b)
             (cons 'neg-c neg-c)
             (cons 'neg-second (if second-is-c neg-c neg-b))
             (cons 'abs-a (if (%sass128-enc-field-p encoding 'a-abs) 'a-abs 0))
             (cons 'abs-b abs-b)
             (cons 'abs-c abs-c)
             (cons 'abs-second (if second-is-c abs-c abs-b))
             (cons 'uni u))))))

(defmacro define-sass128-defsm (isa)
  "Define encoding table, DEF<ISA>ENC, DEF<ISA>, DEF<ISA>-ALU, and guard sets for ISA."
  (let* ((isa-sym (%sass128-sym isa))
         (encs-var (%sass128-gvar isa-sym "-ENCODINGS"))
         (ualu-var (%sass128-gvar isa-sym "-UALU"))
         (uguard-var (%sass128-gvar isa-sym "-UNIFORM-GUARDED"))
         (enc-fn (%sass128-sym isa-sym "-ENCODING"))
         (encs-fn (%sass128-sym isa-sym "-ENCODINGS"))
         (defenc-mac (%sass128-sym "DEF" isa-sym "ENC"))
         (def-mac (%sass128-sym "DEF" isa-sym))
         (defalu-mac (%sass128-sym "DEF" isa-sym "-ALU"))
         (field-fn (%sass128-sym isa-sym "-ENC-FIELD-P"))
         (alu-encs-fn (%sass128-sym isa-sym "-ALU-ENCODINGS"))
         (missing-fn (%sass128-sym isa-sym "-MISSING-OPERAND-P"))
         (ops-fn (%sass128-sym isa-sym "-OPERANDS"))
         (uguard-mac (%sass128-sym isa-sym "-UNIFORM-GUARD"))
         (err-missing-enc (concatenate 'string "no " (symbol-name isa-sym) " encoding ~S in src/isa/nvsass/gen"))
         (err-missing-alu (concatenate 'string "no " (symbol-name isa-sym) " encoding of the ALU instruction ~S")))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (defvar ,encs-var nil "((name encoding sail form docsass) ...), the last defined first")
         (defvar ,ualu-var nil "uniform forms of DEF<ISA>-ALU")
         (defvar ,uguard-var nil "encodings whose guard is a uniform predicate")

         (defun ,enc-fn (name)
           (or (second (assoc name ,encs-var))
               (error ,err-missing-enc name)))

         (defun ,encs-fn () (reverse ,encs-var))

         (defun ,field-fn (name field)
           (%sass128-enc-field-p (,enc-fn name) field))

         (defun ,alu-encs-fn (base)
           (%sass128-alu-encodings (,encs-fn) base))

         (defun ,missing-fn (name body)
           (%sass128-missing-operand-p (,enc-fn name) body))

         (defun ,ops-fn (name u form)
           (%sass128-operands (,enc-fn name) u form)))

       (defmacro ,defenc-mac (name encoding &key sail form docsass)
         (list 'eval-when '(:compile-toplevel :load-toplevel :execute)
               (list 'setq ',encs-var
                     (list 'cons (list 'list (list 'quote name) encoding sail form docsass)
                           (list 'remove (list 'quote name) ',encs-var :key '#'first)))
               (list 'quote name)))

       (defmacro ,def-mac (name &rest options-and-body)
         (list* 'definsn ',isa-sym name (,enc-fn name) options-and-body))

       (defmacro ,uguard-mac (&rest names)
         (list 'eval-when '(:compile-toplevel :load-toplevel :execute)
               (list 'setq ',uguard-var (list 'union (list 'quote names) ',uguard-var))
               nil))

       (defmacro ,defalu-mac (base (&key doc refused) &body body)
         (let ((encs (,alu-encs-fn base)))
           (unless encs (error ,err-missing-alu base))
           (let ((unames (loop for (n u) in encs when (= u 1) collect n)))
             (list* 'progn
                    (list* ',uguard-mac unames)
                    (list 'eval-when '(:compile-toplevel :load-toplevel :execute)
                          (list 'setq ',ualu-var (list 'union (list 'quote unames) ',ualu-var)))
                    (loop for (name u form) in encs
                          for placed = (sublis (,ops-fn name u form) body)
                          collect (list* ',def-mac name (list :doc doc)
                                         (cond ((or (member name refused) (,missing-fn name placed))
                                                '((raise :not-described)))
                                               ((,field-fn name 'cbuf-cx)
                                                (list (list 'if '(= cbuf-cx 1) '(raise :not-described) (list* 'progn placed))))
                                               (t placed)))))))))))

;;; Destination and predicate helpers controlled by UNI (0 = GPR/PR, 1 = UGPR/UPR).
(defmacro set-dst (u v)
  (if (eql u 1) `(set-reg ugpr (wrap 6 rd) ,v) `(set-reg gpr rd ,v)))

(defmacro set-dst-next (u v)
  (if (eql u 1)
      `(unless (= (wrap 6 rd) 63) (set-reg ugpr (wrap 6 (+ rd 1)) ,v))
      `(unless (= rd 255) (set-reg gpr (wrap 8 (+ rd 1)) ,v))))

(defmacro pred-at (u n neg)
  (let ((v (gensym "V")))
    `(let ((,v ,(if (eql u 1) `(upred ,n) `(pred ,n))))
       (if (= ,neg 1) (- 1 ,v) ,v))))

(defmacro set-pred-at (u n v)
  (if (eql u 1) `(set-upred ,n ,v) `(set-pred ,n ,v)))

(defmacro define-sass128-defsm-for-model ()
  `(define-sass128-defsm ,(%sass128-sym (nvsass-model))))

(define-sass128-defsm-for-model)
