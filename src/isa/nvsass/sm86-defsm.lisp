;;;; defsm.lisp - SM86 encodings (generated, gen/enc.lisp) and DEFSM86, an instruction's semantics on its encoding.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; tools/sailscaf writes gen/enc.lisp from ScarletNX's Sail and its decode
;;;; file (src/nx/gpu/shader/sail/sm86.sail, sm86.decode), one line per form:
;;;;
;;;;   (defsm86enc iadd3-rr "... x:1 ... rb:8 ra:8 rd:8 pred-not:1 pred:3 001000010000"
;;;;     :sail "execute_IADD3" :form 0)
;;;;
;;;; The opcode's fixed bits are the decode file's (bits 15-0: the opcode at
;;;; 0-8 and an ALU instruction's form at 9-11, which places its operands);
;;;; a field is a bit range the Sail reads under that form. Its name is the
;;;; manual's (rd, ra, pred, pred-not, p, q, x), the operand's (rb, rc, imm,
;;;; cbuf-offset, cbuf-bank, ub, uc and the a-, b-, c-neg and -abs modifiers,
;;;; by the form: -rr, -ri, -rc, -ir, -cr, -ur, -ru name the kinds of b and
;;;; c), else the Sail's comment's word (tools/sailscaf/sm86.names), else its
;;;; place (bN one bit at N, fNwW W bits from N). DEFSM86ENC records it. The
;;;; semantics are written by hand from gen/stubs.lisp (DEFSM86 takes the
;;;; encoding from the table), as RV64's DEFRV does.
;;;;
;;;; DEFSM86-ALU writes one body for each form of an ALU instruction: for
;;;; each encoding BASE-<form> and its uniform one, uBASE-<form>, in the
;;;; table, it is DEFSM86 with the body's operand symbols put in place:
;;;;
;;;;   OP-A OP-B OP-C  a, b and c as the form gives them: a register (a
;;;;        uniform one in a uniform form, its number 6 bits), the
;;;;        immediate, a constant buffer word, or a uniform register (-ur's
;;;;        b, -ru's c). The places, by the form ([NAK] sm70_encode.rs
;;;;        encode_alu): -rr b at 32 and c at 64; -ri b at 64 and c the
;;;;        immediate; -rc b at 64 and c the constant; -ir b the immediate
;;;;        and c at 64; -cr b the constant and c at 64; -ur b the uniform
;;;;        register and c at 64; -ru b at 64 and c the uniform register
;;;;   OP-C-NEXT  the word after c: the next register (RZ's is RZ), the
;;;;        next constant word (IMAD.WIDE's pair)
;;;;   NEG-A NEG-B NEG-C  the operand's negation field, or 0 where the
;;;;        form has none
;;;;   UNI  1 in a uniform form, else 0: SET-DST, PRED-AT and SET-PRED-AT
;;;;        take it, so that a uniform form writes UR and UP
;;;;   LANES  MOV's lane mask, 15 in a form that has none (UMOV)
;;;;
;;;; :REFUSED names forms whose body is (raise :not-described), each with
;;;; its reason in the file that uses it. A form whose body reads an operand
;;;; that its encoding has no field for is refused too: ScarletNX's decode
;;;; gives some -ri and -ir forms no immediate (FLO.IR, POPC.IR, UIMNMX.RI,
;;;; USEL.RI, USGXT.RI) and UISETP.RI no b, and no source places them. A constant buffer operand that is
;;;; bindless (CBUF-CX, bit 91: its bank a uniform register's, [NAK]
;;;; set_src_cb) is refused in each form, as ScarletNX's translator refuses
;;;; it ("bindless constant buffer operand").

(in-package :isa.nvsass)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *sm86-encodings* nil "((name encoding sail form) ...), the last defined first")

  (defun sm86-encoding (name)
    (or (second (assoc name *sm86-encodings*))
        (error "no SM86 encoding ~S in src/isa/nvsass/gen" name)))

  (defun sm86-encodings () (reverse *sm86-encodings*)))

(defmacro defsm86enc (name encoding &key sail form)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *sm86-encodings* (cons (list ',name ,encoding ,sail ,form)
                                  (remove ',name *sm86-encodings* :key #'first)))
     ',name))

(defmacro defsm86 (name &rest options-and-body)
  `(definsn sm86 ,name ,(sm86-encoding name) ,@options-and-body))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *sm86-alu-forms* '("RR" "RI" "RC" "IR" "CR" "UR" "RU"))

  (defvar *sm86-ualu* nil
    "the uniform forms of DEFSM86-ALU: the uniform datapath's ALU encodings (asm.lisp)")

  (defvar *sm86-uniform-guarded* nil
    "the encodings whose guard is a uniform predicate (exec.lisp): the uniform
     forms of DEFSM86-ALU, and those SM86-UNIFORM-GUARD names")

  (defun sm86-enc-field-p (name field)
    "does encoding NAME have the field FIELD (a symbol)?"
    (and (search (concatenate 'string " " (string-downcase (symbol-name field)) ":")
                 (concatenate 'string " " (sm86-encoding name)))
         t))

  (defun sm86-alu-encodings (base)
    "((name uniform form) ...): the encodings BASE-<form> and uBASE-<form> of the table"
    (let ((out nil) (b (symbol-name base)))
      (dolist (e (sm86-encodings) (nreverse out))
        (let* ((n (symbol-name (first e))) (dash (position #\- n :from-end t)))
          (when dash
            (let ((head (subseq n 0 dash)) (form (subseq n (+ dash 1))))
              (when (member form *sm86-alu-forms* :test #'string=)
                (cond ((string= head b) (push (list (first e) 0 form) out))
                      ((string= head (concatenate 'string "U" b)) (push (list (first e) 1 form) out))))))))))

  (defun sm86-missing-operand-p (name body)
    "does BODY, with its operands in place, read an operand field that encoding NAME does not have? (ScarletNX's
     decode gives some -ri and -ir forms no immediate, FLO.IR, UIMNMX.RI ..., and UISETP.RI no b)"
    (let ((missing (remove-if (lambda (f) (sm86-enc-field-p name f)) '(ra rb rc imm cbuf-bank cbuf-offset ub uc))))
      (labels ((in (x) (if (consp x) (or (in (car x)) (in (cdr x))) (and x (member x missing)))))
        (and (in body) t))))

  (defun sm86-operands (name u form)
    "the alist of DEFSM86-ALU's operand symbols for encoding NAME (uniform U, FORM)"
    (let* ((r (lambda (f) (if (= u 1) `(reg ugpr (wrap 6 ,f)) `(reg gpr ,f))))
           (r-next (lambda (f) (if (= u 1)
                                   `(reg ugpr (if (= (wrap 6 ,f) 63) 63 (wrap 6 (+ ,f 1))))
                                   `(reg gpr (if (= ,f 255) 255 (wrap 8 (+ ,f 1)))))))
           (cb '(cbuf cbuf-bank cbuf-offset))
           (cb-next '(cbuf cbuf-bank (+ cbuf-offset 4)))
           (ub '(reg ugpr ub))
           (ub-next `(reg ugpr (if (= (wrap 6 ub) 63) 63 (wrap 6 (+ ub 1)))))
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
           (neg-b (if (sm86-enc-field-p name 'b-neg) 'b-neg 0))
           (neg-c (if (sm86-enc-field-p name 'c-neg) 'c-neg 0))
           (abs-b (if (sm86-enc-field-p name 'b-abs) 'b-abs 0))
           (abs-c (if (sm86-enc-field-p name 'c-abs) 'c-abs 0)))
      (append
       ;; a field that only some forms have (MOV's lanes: UMOV has none) reads as NAK's value in the others
       (loop for (f . v) in '((lanes . 15)) unless (sm86-enc-field-p name f) collect (cons f v))
       (list (cons 'op-a (funcall r 'ra))
            (cons 'op-a-next (funcall r-next 'ra))
            (cons 'op-b (first bc)) (cons 'op-b-next (second bc))
            (cons 'op-c (third bc)) (cons 'op-c-next (fourth bc))
            (cons 'op-second (if second-is-c (third bc) (first bc)))
            (cons 'neg-a (if (sm86-enc-field-p name 'a-neg) 'a-neg 0))
            (cons 'neg-b neg-b)
            (cons 'neg-c neg-c)
            (cons 'neg-second (if second-is-c neg-c neg-b))
            (cons 'abs-a (if (sm86-enc-field-p name 'a-abs) 'a-abs 0))
            (cons 'abs-b abs-b)
            (cons 'abs-c abs-c)
            (cons 'abs-second (if second-is-c abs-c abs-b))
            (cons 'uni u))))))

(defmacro defsm86-alu (base (&key doc refused) &body body)
  "one DEFSM86 for each form of BASE and of its uniform instruction (the header)"
  (let ((encs (sm86-alu-encodings base)))
    (unless encs (error "no SM86 encoding of the ALU instruction ~S" base))
    `(progn
       (sm86-uniform-guard ,@(loop for (name u) in encs when (= u 1) collect name))
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setq *sm86-ualu* (union ',(loop for (name u) in encs when (= u 1) collect name) *sm86-ualu*)))
       ,@(loop for (name u form) in encs
               for placed = (sublis (sm86-operands name u form) body)
               collect `(defsm86 ,name (:doc ,doc)
                          ,@(cond ((or (member name refused) (sm86-missing-operand-p name placed))
                                   '((raise :not-described)))
                                  ((sm86-enc-field-p name 'cbuf-cx)
                                   `((if (= cbuf-cx 1) (raise :not-described) (progn ,@placed))))
                                  (t placed)))))))

;;; NAMES' guards are uniform predicates
(defmacro sm86-uniform-guard (&rest names)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *sm86-uniform-guarded* (union ',names *sm86-uniform-guarded*))
     nil))

;;; the destination and the predicates of a body, as UNI says: R and P, or
;;; (a uniform form) UR and UP. A UR field is 6 bits ([NAK] set_udst: bits
;;; 16-21 before SM100), so a uniform register number is its low 6 bits
(defmacro set-dst (u v) (if (eql u 1) `(set-reg ugpr (wrap 6 rd) ,v) `(set-reg gpr rd ,v)))
;; the pair's second register: none for RZ and URZ
(defmacro set-dst-next (u v)
  (if (eql u 1)
      `(unless (= (wrap 6 rd) 63) (set-reg ugpr (wrap 6 (+ rd 1)) ,v))
      `(unless (= rd 255) (set-reg gpr (wrap 8 (+ rd 1)) ,v))))
;; predicate n, negated by neg (a field): 0 or 1
(defmacro pred-at (u n neg)
  (let ((v (gensym "V")))
    `(let ((,v ,(if (eql u 1) `(upred ,n) `(pred ,n))))
       (if (= ,neg 1) (- 1 ,v) ,v))))
(defmacro set-pred-at (u n v) (if (eql u 1) `(set-upred ,n ,v) `(set-pred ,n ,v)))
