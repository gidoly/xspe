;;;; defmme2.lisp - the generated encoding (gen/enc.lisp): DEFMME2ENC, DEFMME2WORDS, DEFMME2ENUM and MME2-CODE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; tools/isagen/mme2.lisp writes gen/enc.lisp from Mesa's description of the unit
;;;; ([MESAMME] src/nouveau/mme/mme_tu104.h and mme_tu104.c, MIT):
;;;;
;;;;   (defmme2enc "out1-emit:4 ... end-next:1")   an instruction's 96 bits, bit 95 first
;;;;   (defmme2words 2 1 0)                       the word in memory of bits 0-31, 32-63, 64-95
;;;;   (defmme2enum alu-op (add 0) (addc 1) ...)  the codes of an enumeration
;;;;
;;;; The forms record them. (mme2-code kind name) is a code as a constant,
;;;; an error when the generated file has no such name: the bodies name
;;;; the codes and never write their numbers. DEFMME2 is DEFINSN on the
;;;; generated encoding.

(in-package :isa.nvmme)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *mme2-encoding* nil "the instruction's fields, as DEFINSN takes them")
  (defvar *mme2-words* nil "(w0 w1 w2): the word in memory of bits 0-31, 32-63 and 64-95")
  (defvar *mme2-enums* nil "((kind (name code) ...) ...)")

  (defun mme2-encoding ()
    (or *mme2-encoding* (error "no MME2 encoding: src/isa/nvmme/gen/mme2-enc.lisp is not loaded")))

  (defun mme2-enum (kind)
    (or (cdr (assoc kind *mme2-enums*))
        (error "no MME2 enumeration ~S in src/isa/nvmme/gen/mme2-enc.lisp" kind)))

  (defun mme2-code-of (kind name)
    "the code of NAME, by its name: a test in another package names it too"
    (let ((e (assoc (symbol-name name) (mme2-enum kind) :test #'string=)))
      (if e (second e) (error "no MME2 ~S ~S in src/isa/nvmme/gen/mme2-enc.lisp" kind name)))))

(defmacro defmme2enc (encoding)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *mme2-encoding* ,encoding)
     nil))

(defmacro defmme2words (&rest words)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *mme2-words* ',words)
     nil))

(defmacro defmme2enum (kind &rest codes)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *mme2-enums* (cons (cons ',kind ',codes) (remove ',kind *mme2-enums* :key #'first)))
     ',kind))

(defmacro mme2-code (kind name)
  "the code of NAME in the enumeration KIND (gen/enc.lisp), a constant"
  (mme2-code-of kind name))

(defmacro mme2-word-order (k)
  "the word in memory (0 to 2) that holds bits 32 K to 32 K + 31 of an instruction, a constant"
  (or (nth k *mme2-words*) (error "no MME2 word order: src/isa/nvmme/gen/mme2-enc.lisp is not loaded")))

(defmacro defmme2 (name &rest options-and-body)
  "an instruction of the unit on the generated encoding (gen/enc.lisp)"
  `(definsn nvmme ,name ,(mme2-encoding) ,@options-and-body))
