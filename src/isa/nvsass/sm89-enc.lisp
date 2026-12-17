;;;; enc.lisp - SM89 as a host: runtime 128-bit encoders, scheduling control codes, and emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isa/rv64/enc.lisp and src/isa/cuda/emit.lisp for Ada Lovelace (SM89):
;;;; DEFINE-SM89-ENCODERS generates a static-subset encoder (SM89-ENC/<NAME> field...)
;;;; for every instruction in gen/enc.lisp, using the same encoding strings as
;;;; the decoder (and setting uniform ALU bit 91 where asm.lisp does).
;;;; SM89-SET-CTRL / SM89-WITH-CTRL pack scheduling control-code bits 105-125
;;;; (stall, yield, write/read barriers, wait mask, reuse) via SM89-CTRL-PACK.
;;;; SM89-EMIT128 writes a 128-bit word little-endian to a byte buffer and
;;;; SM89-MODULE collects emitted 128-bit words in static Lisp.

(in-package :isa.nvsass)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sm89-encoder-name (insn-name)
    "Return the runtime encoder symbol SM89-ENC/<INSN-NAME> in :ISA.NVSASS."
    (intern (concatenate 'string "SM89-ENC/" (symbol-name insn-name)) :isa.nvsass))

  (defun sm89-ualu-bit91-p (name)
    "True when SM89 instruction NAME requires uniform ALU bit 91 set."
    (or (and (member name *sm89-ualu*) (not (member name '(umov-ir umov-ur))))
        (sm89-enc-field-p name 'ub)
        (sm89-enc-field-p name 'uc))))

(defmacro define-sm89-encoders ()
  `(progn
     ,@(loop for i in (isa-insn-list 'sm89)
             for name = (insn-name i)
             for fn = (sm89-encoder-name name)
             for fields = (insn-fields i)
             for base = (logior (insn-match i) (if (sm89-ualu-bit91-p name) (ash 1 91) 0))
             collect `(defun ,fn ,(mapcar #'first fields)
                        (declare ,@(mapcar (lambda (f) `(type (unsigned-byte 64) ,(first f))) fields)
                                 (ignorable ,@(mapcar #'first fields)))
                        (logior ,base
                                ,@(mapcar (lambda (f)
                                            `(ash (ldb (byte ,(third f) 0) ,(first f)) ,(second f)))
                                          fields)))
             collect `(export ',fn :isa.nvsass))))

(define-sm89-encoders)

(defconstant +sm89-ctrl-mask+ (ash #x1FFFFF 105))
(defconstant +sm89-ctrl-clear-mask+ (logxor (1- (ash 1 128)) +sm89-ctrl-mask+))

(defun sm89-set-ctrl (word stall yield wr-bar rd-bar wait-mask reuse)
  "Return 128-bit WORD with scheduling control-code bits 105-125 set."
  (declare (type (unsigned-byte 128) word)
           (type (unsigned-byte 4) stall reuse)
           (type (unsigned-byte 1) yield)
           (type (unsigned-byte 3) wr-bar rd-bar)
           (type (unsigned-byte 6) wait-mask))
  (logior (logand word +sm89-ctrl-clear-mask+)
          (sm89-ctrl-pack stall yield wr-bar rd-bar wait-mask reuse)))

(defmacro sm89-with-ctrl (word &key (stall 0) (yield 0) (wr-bar 7) (rd-bar 7) (wait-mask 0) (reuse 0))
  "Pack scheduling control fields (bits 105-125) onto 128-bit instruction WORD."
  `(sm89-set-ctrl ,word ,stall ,yield ,wr-bar ,rd-bar ,wait-mask ,reuse))

(defun sm89-emit128 (code pos word)
  "Write 128-bit WORD at POS of byte buffer CODE, little-endian; return POS + 16."
  (declare (type (simple-array (unsigned-byte 8) (65536)) code)
           (type (unsigned-byte 32) pos)
           (type (unsigned-byte 128) word))
  (dotimes (i 16)
    (setf (aref code (+ pos i)) (ldb (byte 8 (* 8 i)) word)))
  (+ pos 16))

(defun sm89-emit128-ctrl (code pos word stall yield wr-bar rd-bar wait-mask reuse)
  "Write 128-bit WORD with scheduling control bits 105-125 at POS of CODE; return POS + 16."
  (declare (type (simple-array (unsigned-byte 8) (65536)) code)
           (type (unsigned-byte 32) pos)
           (type (unsigned-byte 128) word)
           (type (unsigned-byte 4) stall reuse)
           (type (unsigned-byte 1) yield)
           (type (unsigned-byte 3) wr-bar rd-bar)
           (type (unsigned-byte 6) wait-mask))
  (sm89-emit128 code pos (sm89-set-ctrl word stall yield wr-bar rd-bar wait-mask reuse)))

(defconstant +sm89-mod-cap+ 4096)

(defstruct (sm89-module (:conc-name sm89m-))
  (words (make-array +sm89-mod-cap+ :element-type '(unsigned-byte 128) :initial-element 0)
   :type (simple-array (unsigned-byte 128) (4096)))
  (count 0 :type (unsigned-byte 32))
  (next-reg 0 :type (unsigned-byte 32))
  (next-pred 0 :type (unsigned-byte 32))
  (overflow 0 :type (unsigned-byte 1)))

(defun sm89-alloc-reg (m)
  "Allocate a virtual lane register index (R0..R254)."
  (declare (type sm89-module m))
  (let ((id (sm89m-next-reg m)))
    (if (< id 255)
        (setf (sm89m-next-reg m) (wrap 32 (+ id 1)))
        (setf (sm89m-overflow m) 1))
    id))

(defun sm89-alloc-pred (m)
  "Allocate a virtual predicate register index (P0..P6)."
  (declare (type sm89-module m))
  (let ((id (sm89m-next-pred m)))
    (if (< id 7)
        (setf (sm89m-next-pred m) (wrap 32 (+ id 1)))
        (setf (sm89m-overflow m) 1))
    id))

(defun sm89-push-word (m word)
  "Append 128-bit instruction WORD to module M."
  (declare (type sm89-module m) (type (unsigned-byte 128) word))
  (let ((i (sm89m-count m)))
    (if (< i +sm89-mod-cap+)
        (progn
          (setf (aref (sm89m-words m) i) word)
          (setf (sm89m-count m) (wrap 32 (+ i 1))))
        (setf (sm89m-overflow m) 1)))
  0)

(defun sm89-push-word-ctrl (m word stall yield wr-bar rd-bar wait-mask reuse)
  "Append 128-bit instruction WORD with control bits 105-125 to module M."
  (declare (type sm89-module m)
           (type (unsigned-byte 128) word)
           (type (unsigned-byte 4) stall reuse)
           (type (unsigned-byte 1) yield)
           (type (unsigned-byte 3) wr-bar rd-bar)
           (type (unsigned-byte 6) wait-mask))
  (sm89-push-word m (sm89-set-ctrl word stall yield wr-bar rd-bar wait-mask reuse)))

(defun sm89-module-bytes (m buf)
  "Emit all words of M little-endian into 65536-byte BUF; return byte count (0 on overflow)."
  (declare (type sm89-module m)
           (type (simple-array (unsigned-byte 8) (65536)) buf))
  (let ((n (sm89m-count m)) (pos 0))
    (declare (type (unsigned-byte 32) n pos))
    (if (or (= (sm89m-overflow m) 1) (> (* n 16) 65536))
        0
        (progn
          (dotimes (i n)
            (setq pos (sm89-emit128 buf pos (aref (sm89m-words m) i))))
          pos))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sm89-encode-word (name &rest fields)
    "Compile-time/eval helper: encode SM89 instruction NAME with keyword FIELDS plist
     (using *SM89-ASM-DEFAULTS* for omitted fields) via its runtime encoder."
    (let* ((insn (find-insn 'sm89 name))
           (f (copy-list fields))
           (have (sm89-field-keys name))
           (stall 0) (yield 0) (wr-bar 7) (rd-bar 7) (wait-mask 0) (reuse 0) (has-ctrl nil)
           (clean nil))
      (when (sm89-unknown-fields name fields)
        (error "sm89-encode-word: ~(~A~) has no field ~S" name (first (sm89-unknown-fields name fields))))
      (loop for (k v) on f by #'cddr do
        (case k
          (:stall (setq stall v has-ctrl t))
          (:yield (setq yield v has-ctrl t))
          (:wr-bar (setq wr-bar v has-ctrl t))
          (:rd-bar (setq rd-bar v has-ctrl t))
          (:wait-mask (setq wait-mask v has-ctrl t))
          (:reuse (setq reuse v has-ctrl t))
          (t (setq clean (append clean (list k v))))))
      (dolist (d *sm89-asm-defaults*)
        (when (and (member (car d) have) (eq (getf clean (car d) :none) :none))
          (setf (getf clean (car d)) (cdr d))))
      (let* ((args (loop for (fname) in (insn-fields insn)
                         for key = (intern (symbol-name fname) :keyword)
                         collect (getf clean key 0)))
             (w (apply (symbol-function (sm89-encoder-name name)) args)))
        (if has-ctrl
            (sm89-set-ctrl w stall yield wr-bar rd-bar wait-mask reuse)
            w))))

  (defun sm89-module-words (m)
    "Compile-time/eval helper: return a fresh vector of the emitted 128-bit words in M."
    (let* ((n (sm89m-count m))
           (out (make-array n :element-type '(unsigned-byte 128) :initial-element 0)))
      (dotimes (i n out)
        (setf (aref out i) (aref (sm89m-words m) i))))))
