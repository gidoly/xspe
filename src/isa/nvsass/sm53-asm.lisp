;;;; asm.lisp - assembling SM53 words and programs from named fields, and a listing of a word (tests, harnesses).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The test programs of SM53 are ours, made from the encodings of
;;;; gen/enc.lisp (no program of a game, no captured word):
;;;;
;;;;   (sm53-assemble 'iadd-r :rd 3 :ra 1 :rb 2)
;;;;
;;;; is ISA-ENCODE with the guard PT (pred 7) where the fields give no pred,
;;;; and the condition code's test T (cc-test 15) where the encoding has
;;;; one and the fields give none. The encodings with no guard
;;;; (*SM53-UNGUARDED*, flow.lisp) get 0 in bits 16-19, as Mesa writes them
;;;; ([MESAGM107] emitInsn).
;;;;
;;;;   (sm53-program '((mov32i :rd 1 :imm32 5) loop (iadd32i :rd 1 :ra 1 :imm32 1)
;;;;                   (bra :target (:to loop))) :code #x10000)
;;;;
;;;; lays out a program's code: a scheduling word first and at every fourth
;;;; word from it (exec.lisp), then the instructions in order. A symbol in
;;;; the list is a label of the next instruction. A field's value (:to
;;;; LABEL) is the label's place: for TARGET its offset in bytes from the
;;;; next instruction (24 bits), for ADDR its address less the program
;;;; region (REGION), else its address. It returns the words, a vector, and
;;;; the labels with their addresses, an alist. A scheduling word is
;;;; +SM53-SCHED-WORD+: the hardware's issue hints are not described.
;;;;
;;;; SM53-DISASSEMBLE names a word's instruction and lists its nonzero
;;;; fields; it is for people, not a format another tool reads.

(in-package :isa.nvsass)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +sm53-sched-word+ 0)

  (defun sm53-field-p (name field)
    (find field (insn-fields (find name (isa-insn-list 'sm53) :key #'insn-name)) :key #'first
          :test #'string=))

  (defun sm53-assemble (name &rest fields)
    "the word of instruction NAME with FIELDS (a plist of the encoding's field names as keywords), with the
     defaults of the header"
    (let ((name (or (find-symbol (symbol-name name) :isa.nvsass) name))
          (f (copy-list fields)))
      (when (and (sm53-field-p name "PRED") (eq (getf f :pred :none) :none))
        (setf (getf f :pred) (if (member name *sm53-unguarded*) 0 7)))
      (when (and (sm53-field-p name "CC-TEST") (eq (getf f :cc-test :none) :none))
        (setf (getf f :cc-test) 15))
      (apply #'isa-encode 'sm53 name f)))

  (defun sm53-layout (n)
    "the word index of the Nth instruction of a program (a scheduling word before each three)"
    (+ n (floor n 3) 1))

  (defun sm53-program (items &key (code 0) (region 0))
    "ITEMS laid out at CODE (see the header): the words and the labels"
    (let ((labels nil) (insns nil) (n 0))
      (dolist (it items)
        (if (symbolp it)
            (push (cons it (+ code (* 8 (sm53-layout n)))) labels)
            (progn (push (cons (+ code (* 8 (sm53-layout n))) it) insns) (incf n))))
      (setf insns (nreverse insns))
      (let ((words (make-array (if (= n 0) 1 (+ (sm53-layout (- n 1)) 1)) :initial-element +sm53-sched-word+)))
        (dolist (x insns)
          (let* ((pc (car x)) (name (cadr x)) (fields (copy-list (cddr x))))
            (loop for (k v) on fields by #'cddr
                  when (and (consp v) (eq (car v) :to))
                    do (let ((at (or (cdr (assoc (second v) labels))
                                     (error "sm53-program: no label ~S" (second v)))))
                         (setf (getf fields k)
                               (case k
                                 (:target (ldb (byte 24 0) (- at (+ pc 8))))
                                 (:addr (ldb (byte 32 0) (- at region)))
                                 (t at)))))
            (setf (aref words (floor (- pc code) 8)) (apply #'sm53-assemble name fields))))
        (values words (reverse labels)))))

  (defun sm53-disassemble (word)
    "WORD as text: its instruction's name and its nonzero fields (core's ISA-LISTING)"
    (isa-listing 'sm53 word)))
