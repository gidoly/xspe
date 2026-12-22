;;;; defeu.lisp - the EU's instruction encodings as Lisp: DEFI915-ENCODING, DEFI915-OP, their lookups, fields in and out of a word.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; gen/eu.lisp (tools/isagen/i915.lisp, from Mesa's src/intel/compiler/gen [MESAINTEL]) has each encoding of an
;;;; EU instruction, flattened, and each opcode:
;;;;
;;;;   (defi915-encoding "Xe" :fields (("HW_OPCODE" (6 0)) ...) :sub-fields (...) :compact-fields (...))
;;;;   (defi915-op "add" :format "BASIC_TWO_SRC" :srcs 2 :props () :hw (("Pre_Xe" 64) ("Xe" 64) ...))
;;;;
;;;; An instruction is 128 bits, two 64-bit halves here (the low, bits 0 to 63, and the high); a compact
;;;; one is 64. A field is one range or more, (high low) bit pairs, the first the value's most
;;;; significant bits; no range crosses bit 64 (gen_compact.cpp's uc_get assumes it). A sub-field's
;;;; bits are relative to the field it is a part of (the comments of pre_xe.json name it: SRC_NR is in
;;;; SRC0_OPERAND's bits ...); which one is the encoder's business, not described yet. The model's
;;;; :eu-encoding names its encoding (gen_compact.cpp: ver < 12 Pre_Xe, ver < 20 Xe, ver < 35 Xe2).
;;;;
;;;; At compile time:
;;;;   (i915-eu-field-spec "HW_OPCODE" [kind] [encoding])  the ranges, KIND :fields (the default),
;;;;                                                       :sub-fields or :compact-fields
;;;;   (i915-op-hw "add" [encoding])     the opcode's number, an error where the encoding has none
;;;;   (i915-op-of-hw 64 [encoding])     the opcode with that number, or nil
;;;;   (i915-eu-put '(("HW_OPCODE" 64) ...) [kind] [encoding])  (lo hi): the halves with the fields set
;;;;   (i915-eu-get "HW_OPCODE" lo hi [kind] [encoding])        a field of the halves
;;;; and for run time:
;;;;   (i915-eu-word :lo "add" ("EXEC_SIZE" 3) ...)   a half of an instruction with constant fields, the
;;;;                                                  opcode's number in HW_OPCODE
;;;;   (i915-eu-opcode lo)                            the HW_OPCODE field of a low half

(in-package :isa.i915)

(defstruct i915-eu-state
  (ip 0 :type u32))

(defisa i915-eu :width 64 :endian :little :state i915-eu-state
  :doc "Intel GPU EU instruction low-half opcode encodings (active model encoding)")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *i915-encodings* nil "((name :fields ... :sub-fields ... :compact-fields ...) ...), the last defined first")
  (defvar *i915-ops* nil "((name . plist) ...), the last defined first")

  (defun i915-eu-op-symbol (name)
    (intern (concatenate 'string "EU-" (string-upcase name)) :isa.i915))

  (defun i915-eu-encoding-string (hw-op)
    "64-bit MSB-first core:definsn encoding string with 7-bit HW_OPCODE in bits [6:0]"
    (let ((s (make-string 64 :initial-element #\-)))
      (dotimes (b 7 s)
        (setf (char s (- 63 b)) (if (logbitp b hw-op) #\1 #\0))))))

(defmacro defi915-encoding (name &rest plist)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (push '(,name ,@plist) *i915-encodings*)
     ,name))

(defmacro defi915-op (name &rest plist)
  (let ((hw (assoc (i915-encoding) (getf plist :hw) :test #'string=)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (push '(,name ,@plist) *i915-ops*))
       ,@(when hw
           `((definsn i915-eu ,(i915-eu-op-symbol name) ,(i915-eu-encoding-string (second hw))
               (:doc ,name)
               nil)))
       ,name)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun i915-encoding-spec (encoding)
    (or (assoc encoding *i915-encodings* :test #'string=)
        (error "no EU encoding ~A (gen/eu.lisp has~{ ~A~})" encoding (reverse (mapcar #'first *i915-encodings*)))))

  (defun i915-eu-field-spec (name &optional (kind :fields) (encoding (i915-encoding)))
    "the ranges ((high low) ...) of field NAME of KIND in ENCODING"
    (let ((f (assoc name (getf (rest (i915-encoding-spec encoding)) kind) :test #'string=)))
      (unless f
        (error "the EU encoding ~A has no ~(~A~) field ~A" encoding kind name))
      (rest f)))

  (defun i915-op-spec (name)
    (or (assoc name *i915-ops* :test #'string=) (error "no EU opcode ~A (gen/eu.lisp)" name)))

  (defun i915-op-hw (name &optional (encoding (i915-encoding)))
    "the number of opcode NAME in ENCODING"
    (i915-encoding-spec encoding)
    (let ((h (assoc encoding (getf (rest (i915-op-spec name)) :hw) :test #'string=)))
      (unless h
        (error "the EU opcode ~A does not exist in the ~A encoding (it does in~{ ~A~})" name encoding
               (mapcar #'first (getf (rest (i915-op-spec name)) :hw))))
      (second h)))

  (defun i915-op-of-hw (number &optional (encoding (i915-encoding)))
    "the name of the opcode whose number in ENCODING is NUMBER, or nil"
    (first (find-if (lambda (o) (let ((h (assoc encoding (getf (rest o) :hw) :test #'string=)))
                                  (and h (= (second h) number))))
                    (reverse *i915-ops*))))

  (defun i915-eu-width (ranges)
    (reduce #'+ (mapcar (lambda (r) (1+ (- (first r) (second r)))) ranges)))

  (defun i915-eu-put (values &optional (kind :fields) (encoding (i915-encoding)))
    "(lo hi): the two 64-bit halves with VALUES ((field value) ...) set, the rest 0"
    (let ((lo 0) (hi 0))
      (dolist (v values (list lo hi))
        (let* ((ranges (i915-eu-field-spec (first v) kind encoding)) (w (i915-eu-width ranges)) (x (second v)))
          (unless (and (integerp x) (< -1 x (ash 1 w)))
            (error "the EU field ~A is ~D bits: ~S does not fit" (first v) w x))
          ;; the last range takes the least significant bits (gen_compact.cpp's uc_set)
          (dolist (r (reverse ranges))
            (let* ((n (1+ (- (first r) (second r)))) (part (ldb (byte n 0) x)))
              (unless (= (floor (first r) 64) (floor (second r) 64))
                (error "the EU field ~A has a range (~D ~D) across bit 64" (first v) (first r) (second r)))
              (if (< (first r) 64)
                  (setq lo (logior lo (ash part (second r))))
                  (setq hi (logior hi (ash part (- (second r) 64)))))
              (setq x (ash x (- n)))))))))

  (defun i915-eu-get (name lo hi &optional (kind :fields) (encoding (i915-encoding)))
    "field NAME of the halves LO and HI"
    (let ((x 0))
      (dolist (r (i915-eu-field-spec name kind encoding) x)
        (let ((n (1+ (- (first r) (second r)))))
          (setq x (logior (ash x n) (if (< (first r) 64)
                                        (ldb (byte n (second r)) lo)
                                        (ldb (byte n (- (second r) 64)) hi)))))))))

(defmacro i915-eu-word (half op &rest values)
  "the HALF (:lo or :hi) of an instruction of opcode OP with constant VALUES ((field value) ...) in the
   model's encoding"
  (let ((w (i915-eu-put (cons (list "HW_OPCODE" (i915-op-hw op)) values))))
    (ecase half (:lo (first w)) (:hi (second w)))))

(defmacro i915-eu-opcode (lo)
  "the HW_OPCODE field of an instruction's low half LO"
  (let ((r (i915-eu-field-spec "HW_OPCODE")))
    (unless (and (null (cdr r)) (< (first (first r)) 64))
      (error "HW_OPCODE is not one range of the low half in ~A" (i915-encoding)))
    `(bit-field ,lo ,(second (first r)) ,(1+ (- (first (first r)) (second (first r)))))))
