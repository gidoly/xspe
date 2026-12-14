;;;; emit.lisp - building PTX modules at run time in a fixed byte buffer (static subset).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isa/spirv/emit.lisp: a CUDA-MODULE holds a fixed-size byte
;;;; buffer of PTX assembly text (.version, .target, .address_size, .visible
;;;; .entry, .reg declarations and instructions). Run-time emitters use the
;;;; static subset (fixed-width integers, structs, typed arrays, no consing).

(in-package :isa.cuda)

(defconstant +cuda-buf-cap+ 65536)

(defstruct (cuda-module (:conc-name cudm-))
  (buf (make-array +cuda-buf-cap+ :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (65536)))
  (len 0 :type (unsigned-byte 32))
  (next-reg 0 :type (unsigned-byte 32))
  (next-pred 0 :type (unsigned-byte 32))
  (overflow 0 :type (unsigned-byte 1)))

(defun cuda-put-byte (m b)
  "Append one ASCII byte B to module M; sets overflow if full."
  (declare (type cuda-module m) (type (unsigned-byte 8) b))
  (let ((i (cudm-len m)))
    (if (< i +cuda-buf-cap+)
        (progn
          (setf (aref (cudm-buf m) i) b)
          (setf (cudm-len m) (wrap 32 (+ i 1))))
        (setf (cudm-overflow m) 1)))
  0)

(defmacro cuda-put-lit (m str)
  "Expand a compile-time literal string STR into byte writes to module M (LF-normalized)."
  (let ((mm (gensym "M")))
    `(let ((,mm ,m))
       ,@(loop for i below (length str)
               for ch = (char str i)
               unless (char= ch #\Return)
                 collect `(cuda-put-byte ,mm ,(char-code ch)))
       0)))

(defun cuda-put-u32 (m v)
  "Append unsigned 32-bit integer V in decimal ASCII to module M."
  (declare (type cuda-module m) (type (unsigned-byte 32) v))
  (if (= v 0)
      (cuda-put-byte m 48)
      (let ((digits (make-array 10 :element-type '(unsigned-byte 8) :initial-element 0))
            (n 0)
            (cur v))
        (declare (type (simple-array (unsigned-byte 8) (10)) digits)
                 (type (unsigned-byte 32) n cur))
        (loop while (> cur 0) do
          (setf (aref digits n) (wrap 8 (+ 48 (mod cur 10))))
          (setq cur (floor cur 10))
          (setq n (wrap 32 (+ n 1))))
        (loop while (> n 0) do
          (setq n (wrap 32 (- n 1)))
          (cuda-put-byte m (aref digits n)))))
  0)

(defun cuda-alloc-reg (m)
  "Allocate a fresh virtual register index."
  (declare (type cuda-module m))
  (let ((id (cudm-next-reg m)))
    (setf (cudm-next-reg m) (wrap 32 (+ id 1)))
    id))

(defun cuda-alloc-pred (m)
  "Allocate a fresh predicate register index."
  (declare (type cuda-module m))
  (let ((id (cudm-next-pred m)))
    (setf (cudm-next-pred m) (wrap 32 (+ id 1)))
    id))

(defun cuda-emit-header (m major minor sm)
  "Emit PTX module header: .version MAJOR.MINOR, .target sm_SM, .address_size 64."
  (declare (type cuda-module m) (type (unsigned-byte 32) major minor sm))
  (cuda-put-lit m ".version ")
  (cuda-put-u32 m major)
  (cuda-put-lit m ".")
  (cuda-put-u32 m minor)
  (cuda-put-lit m "
.target sm_")
  (cuda-put-u32 m sm)
  (cuda-put-lit m "
.address_size 64

")
  0)

(defmacro cuda-emit-entry-begin (m name)
  "Emit the opening of a .visible .entry kernel named NAME (literal string)."
  (let ((mm (gensym "M")))
    `(let ((,mm ,m))
       (cuda-put-lit ,mm ,(concatenate 'string ".visible .entry " name " () {
"))
       0)))

(defun cuda-emit-entry-end (m)
  "Emit ret; and closing brace of an entry kernel."
  (declare (type cuda-module m))
  (cuda-put-lit m "    ret;
}
")
  0)

(defmacro cuda-emit-reg (m ptx-type prefix count)
  "Emit a .reg declaration, e.g. '.reg .u32 %r<16>;'."
  (let ((mm (gensym "M")))
    `(let ((,mm ,m))
       (cuda-put-lit ,mm ,(concatenate 'string "    .reg " ptx-type " %" prefix "<"))
       (cuda-put-u32 ,mm ,count)
       (cuda-put-lit ,mm ">;
")
       0)))

(defun cuda-put-reg-ref (m is-pred idx)
  "Emit %r<idx> (IS-PRED = 0) or %p<idx> (IS-PRED = 1)."
  (declare (type cuda-module m) (type (unsigned-byte 8) is-pred) (type (unsigned-byte 32) idx))
  (cuda-put-byte m 37) ; #\%
  (cuda-put-byte m (if (= is-pred 1) 112 114)) ; #\p or #\r
  (cuda-put-u32 m idx)
  0)

(defun cuda-finish (m)
  "Return the emitted byte length of M, or 0 if M overflowed."
  (declare (type cuda-module m))
  (if (= (cudm-overflow m) 1) 0 (cudm-len m)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun cuda-emit-op-ptx (op rtype)
    "Format the full PTX mnemonic + type suffix for OP on result type RTYPE."
    (let* ((inst (cuda-find-inst op))
           (name (cudi-name inst))
           (fmt (cudi-ptx-fmt inst))
           (ty (cuda-type rtype)))
      (cond
        ((member name '("and.pred" "or.pred" "xor.pred" "not.pred" "setp.eq.pred" "setp.ne.pred")
                 :test #'string=)
         fmt)
        ((member name '("and" "or" "xor" "not" "shl" "bfi" "brev" "popc" "clz" "mov.b")
                 :test #'string=)
         (concatenate 'string fmt (cuda-ptx-type ty :bit t)))
        ((member name '("div.s" "rem.s" "min.s" "max.s" "shr.s" "bfe.s" "bfind.s" "mul.hi.s"
                        "abs" "neg" "setp.lt.s" "setp.le.s" "setp.gt.s" "setp.ge.s")
                 :test #'string=)
         (concatenate 'string fmt (cuda-ptx-type (if (eq (car ty) :bool) '(:int 32) ty) :signed t)))
        ((member name '("setp.eq" "setp.ne" "setp.lt.u" "setp.le.u" "setp.gt.u" "setp.ge.u")
                 :test #'string=)
         (concatenate 'string fmt ".u32"))
        ((member name '("setp.eq.f" "setp.ne.f" "setp.lt.f" "setp.le.f" "setp.gt.f" "setp.ge.f"
                        "setp.equ.f" "setp.neu.f" "setp.ltu.f" "setp.leu.f" "setp.gtu.f" "setp.geu.f"
                        "setp.num.f" "setp.nan.f")
                 :test #'string=)
         (concatenate 'string fmt ".f32"))
        ((string= name "cvt.rzi.u.f") "cvt.rzi.u32.f32")
        ((string= name "cvt.rzi.s.f") "cvt.rzi.s32.f32")
        ((string= name "cvt.rn.f.u")  "cvt.rn.f32.u32")
        ((string= name "cvt.rn.f.s")  "cvt.rn.f32.s32")
        ((string= name "cvt.rn.f.f")  "cvt.rn.f64.f32")
        ((string= name "selp")
         (concatenate 'string "selp" (cuda-ptx-type ty :bit t)))
        (t (concatenate 'string fmt (cuda-ptx-type ty))))))

  (defun cuda-put-str (m str)
    "Compile-time/eval helper: append a Lisp string STR to module M."
    (dotimes (i (length str) 0)
      (cuda-put-byte m (char-code (char str i)))))

  (defun cuda-emit-inst (m op rtype dst &rest srcs)
    "Compile-time/eval helper: emit one formatted PTX instruction line into M.
     DST and SRCS are strings (e.g. \"%r0\", \"%p1\", \"42\")."
    (let* ((mnem (cuda-emit-op-ptx op rtype))
           (line (format nil "    ~A ~A~{, ~A~};~%" mnem dst srcs)))
      (dotimes (i (length line) 0)
        (cuda-put-byte m (char-code (char line i))))))

  (defun cuda-module-text (m)
    "Return the emitted PTX text of module M as a Lisp string (for tests and inspection)."
    (let* ((n (cuda-finish m))
           (s (make-string n)))
      (dotimes (i n s)
        (setf (char s i) (code-char (aref (cudm-buf m) i)))))))
