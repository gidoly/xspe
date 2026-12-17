;;;; asm.lisp - assembling SM86 words and programs from named fields, and a listing of a word (tests, harnesses).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The test programs of SM86 are ours, made from the encodings of
;;;; gen/enc.lisp (no program of a game, no captured word):
;;;;
;;;;   (sm86-assemble 'iadd3-rr :rd 3 :ra 1 :rb 2 :rc 255)
;;;;
;;;; is ISA-ENCODE with NAK's words for an operand that the fields do not
;;;; give ([NAK] sm70_encode.rs set_pred_dst, set_pred_src): the guard PT
;;;; (pred 7); a predicate written, PT (p, q, pred-d, pred-dn: nothing
;;;; written); a predicate read, PT (pred-s, pred-lo, pred-a, pred-b,
;;;; pred-c), but a carry in !PT (carry-0, carry-1 7 with their -not 1:
;;;; false), LOP3's predicate operand !PT (pred-s-all 15), IMNMX's unread
;;;; predicate !PT (pred-x), and MOV's lane mask 0xF (lanes: OpMov's
;;;; quad_lanes, all four lanes). An encoding with no such field gets none.
;;;; One of NAK's bits is in no field, as it is a property of the form and
;;;; not of the instruction: bit 91 of a uniform ALU instruction
;;;; (encode_ualu_base: "All uniform ALU requires bit 91 set"; UMOV is
;;;; encoded as a lane's ALU instruction and has none) and of a lane's ALU
;;;; instruction with a uniform register operand, its -ur and -ru forms
;;;; (encode_alu_ureg). The scheduling bits (105-125) are 0: the
;;;; hardware's issue hints are not described. A field that the encoding
;;;; does not have is an error.
;;;;
;;;;   (sm86-program '((umov-ir :rd 1 :imm 5) loop (uiadd3-ri :rd 1 :ra 1 :imm 1 :rb 63)))
;;;;
;;;; lays out a program's code at CODE: each instruction 16 bytes, in order;
;;;; a symbol in the list is a label of the next instruction. A field's
;;;; value (:to LABEL) is the label's address. It returns the words, a
;;;; vector, and the labels with their addresses, an alist.
;;;;
;;;; SM86-DISASSEMBLE names a word's instruction and lists its nonzero
;;;; fields (core's ISA-LISTING); it is for people, not a format another
;;;; tool reads.

(in-package :isa.nvsass)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *sm86-asm-defaults*
    '((:pred . 7) (:p . 7) (:q . 7) (:pred-d . 7) (:pred-dn . 7)
      (:pred-s . 7) (:pred-lo . 7) (:pred-a . 7) (:pred-b . 7) (:pred-c . 7)
      (:carry-0 . 7) (:carry-0-not . 1) (:carry-1 . 7) (:carry-1-not . 1)
      (:pred-s-all . 15) (:pred-x . 7) (:pred-x-not . 1) (:lanes . 15)
      (:scale . 4) (:cond . 7) (:rd2 . 255))
    "the value of a field the fields do not give (the header)")

  (defun sm86-field-keys (name)
    "the fields of encoding NAME, as keywords"
    (mapcar (lambda (x) (intern (symbol-name (first x)) :keyword)) (insn-fields (find-insn 'sm86 name))))

  (defun sm86-unknown-fields (name fields)
    "the keys of the plist FIELDS that encoding NAME has no field for"
    (let ((have (sm86-field-keys name)))
      (loop for (k) on fields by #'cddr unless (member k have) collect k)))

  (defun sm86-assemble (name &rest fields)
    "the word of instruction NAME with FIELDS (a plist of the encoding's field names as keywords), with the
     defaults of the header"
    (let ((f (copy-list fields)) (have (sm86-field-keys name)))
      (when (sm86-unknown-fields name fields)
        (error "sm86-assemble: ~(~A~) has no field ~S" name (first (sm86-unknown-fields name fields))))
      (dolist (d *sm86-asm-defaults*)
        (when (and (member (car d) have) (eq (getf f (car d) :none) :none))
          (setf (getf f (car d)) (cdr d))))
      (logior (apply #'isa-encode 'sm86 name f)
              (if (or (and (member name *sm86-ualu*) (not (member name '(umov-ir umov-ur))))
                      (sm86-enc-field-p name 'ub) (sm86-enc-field-p name 'uc))
                  (ash 1 91)
                  0))))

  (defun sm86-program (items &key (code 0))
    "ITEMS laid out at CODE (see the header): the words and the labels"
    (let ((labels nil) (insns nil) (n 0))
      (dolist (it items)
        (if (symbolp it)
            (push (cons it (+ code (* 16 n))) labels)
            (progn (push it insns) (incf n))))
      (let ((words (make-array n :initial-element 0)) (k 0))
        (dolist (it (nreverse insns))
          (let ((fields (copy-list (cdr it)))
                (pc (+ code (* 16 k))))
            (loop for (key v) on fields by #'cddr
                  when (and (consp v) (eq (car v) :to))
                    do (let ((at (or (cdr (assoc (second v) labels))
                                     (error "sm86-program: no label ~S" (second v)))))
                         (setf (getf fields key)
                               (if (eq key :target)
                                   (ldb (byte 48 0) (ash (- at (+ pc 16)) -2))
                                   at))))
            (setf (aref words k) (apply #'sm86-assemble (car it) fields))
            (incf k)))
        (values words (reverse labels)))))

  (defun sm86-disassemble (word)
    "WORD as text: its instruction's name and its nonzero fields (core's ISA-LISTING)"
    (isa-listing 'sm86 word)))
