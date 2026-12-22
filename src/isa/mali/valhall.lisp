;;;; valhall.lisp - the Valhall decoder and encoder for the model's architecture, made from gen/valhall.lisp (load after it).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; On a Bifrost model (v7) none of these exist (bifrost.lisp has its decoder): VA-ARCH refuses it, naming why.
;;;;
;;;;   (va-decode word)               the instruction (its index in (va-instructions)) whose fixed bits the
;;;;                                  64-bit WORD has (an instruction is 8 little-endian bytes), -1 when none
;;;;   (va-say-op index)              prints the instruction's name, NAME.variant (as Arm's XML names it)
;;;;   (va-encode "FADD.f32" :src0 s :src1 t :dest_register_index d)   the word: the fixed bits, each field
;;;;                                  named its value (a constant is checked against the field's width and may
;;;;                                  be a value name of its enumeration, a run-time value gives its low bits),
;;;;                                  the others at their :default
;;;;   (va-field "FADD.f32" "src0" word)   a field of a word
;;;;
;;;; The decoder is core's decision tree (DECODE-TREE) over the instructions' fixed bits; no two of them share
;;;; a word (defva.lisp), so a leaf answers alone. Everything is resolved when it expands: the generated C
;;;; holds the tree and the constants, nothing of the tables.

(in-package :isa.mali)

(defstruct mali-va-state
  (pc 0 :type u64))

(defisa mali-valhall :width 64 :endian :little :state mali-va-state :insn-bytes 8
  :doc "Arm Mali Valhall 64-bit shader ISA (v9+)")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun va-model-p ()
    "does the model have the Valhall ISA (v9 on)? A Bifrost model (v7) gets bifrost.lisp's decoder instead"
    (>= (mali-arch) 9))

  (defun va-insn-symbol (ins)
    (intern (string-upcase (va-ins-name ins)) :isa.mali))

  (defun va-encoding-string (ins)
    "64-bit MSB-first core:definsn encoding string for Valhall instruction INS"
    (let ((fixed (va-ins-fixed ins))
          (match (va-ins-match ins))
          (s (make-string 64 :initial-element #\-)))
      (dotimes (k 64 s)
        (let ((bit (- 63 k)))
          (when (logbitp bit fixed)
            (setf (char s k) (if (logbitp bit match) #\1 #\0)))))))

  (defun va-decode-form (var)
    `(let ((insn ,var))
       (declare (type u64 insn))
       ,(decode-tree (isa-insn-list 'mali-valhall) 0 #'insn-index -1))))

(defmacro va-decode-word (word)
  (va-decode-form word))

(defmacro define-va-decoder ()
  (when (va-model-p)
    `(progn
       ,@(loop for i in (va-instructions)
               collect `(definsn mali-valhall ,(va-insn-symbol i) ,(va-encoding-string i)
                          (:doc ,(va-ins-name i))
                          nil))
       (define-decoder va-decode mali-valhall)
       (defun va-say-op (index)
         (declare (type (signed-byte 32) index))
         (case index
           ,@(loop for i in (va-instructions) for k from 0 collect `(,k (host-write-string ,(va-ins-name i))))
           (otherwise (host-write-string "?")))
         nil))))

(declaim (notinline va-say-op))
(define-va-decoder)

(defmacro va-encode (name &rest fields)
  "the word of instruction NAME with FIELDS (:field value ...)"
  (let* ((consts nil) (terms nil) (ins (va-ins name)))
    (loop for (k v) on fields by #'cddr
          do (let ((f (va-field-of ins (symbol-name k))))
               (if (or (integerp v) (stringp v))
                   (push (list (first f) v) consts)
                   (progn (when (getf (nthcdr 4 f) :exact)
                            (error "~A.~A is fixed (~S)" name (first f) (getf (nthcdr 4 f) :exact)))
                          (push (list (first f) 0) consts)
                          (push `(ash (ldb (byte ,(third f) 0) ,v) ,(second f)) terms)))))
    (let ((const (va-encode-ct name consts)))
      (if terms `(logior ,const ,@(reverse terms)) const))))

(defmacro va-field (name field word)
  "field FIELD of instruction NAME's WORD"
  (let ((f (va-field-of (va-ins name) field)))
    `(bit-field ,word ,(second f) ,(third f))))
