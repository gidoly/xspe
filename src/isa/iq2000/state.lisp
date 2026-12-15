;;;; state.lisp - Vitesse IQ2000/IQ10 architectural state, helpers, control, memory, and exceptions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.iq2000)

(defstruct (iq2000 (:conc-name iq2000-))
  (gr (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
      :type (simple-array (unsigned-byte 32) (32)))
  (pc 0 :type (unsigned-byte 32))
  (npc 4 :type (unsigned-byte 32))
  (nnpc 8 :type (unsigned-byte 32))
  (nullify 0 :type (unsigned-byte 8))
  (stop 0 :type (unsigned-byte 8))
  (exc 0 :type (unsigned-byte 8))
  (faddr 0 :type (unsigned-byte 32)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun iq-prop (key)
    (model-prop (isa-model 'iq2000) key))
  (defun iq-model-has (feature)
    (model-has-all (isa-model 'iq2000) (list feature)))
  (defun iq-model-value (key)
    (iq-prop key)))

(defcontrol iq2000
  :pc (iq2000-pc cpu)
  :npc (iq2000-npc cpu)
  :addr-width 32
  :insn-bytes 4
  :rel-base :npc)

(defexceptions iq2000
  :place (iq2000-exc cpu)
  :exit (return-from iq-sem 0)
  :kinds ((:illegal 1) (:syscall 2) (:break 3) (:overflow 4) (:unaligned 5)))

(defmem iq2000 :order :big :addr-width 32)

(defmacro iq-u32 (x)
  `(logand ,x #xFFFFFFFF))

(defmacro iq-gr (idx)
  `(let ((r (logand ,idx #x1F)))
     (if (= r 0) 0 (aref (iq2000-gr cpu) r))))

(defmacro iq-set-gr (idx val)
  `(let ((r (logand ,idx #x1F))
         (v (logand ,val #xFFFFFFFF)))
     (when (/= r 0)
       (setf (aref (iq2000-gr cpu) r) v))))

(defmacro iq-sext16 (v)
  `(let ((x (logand ,v #xFFFF)))
     (if (logbitp 15 x) (- x #x10000) x)))

(defmacro iq-sext8 (v)
  `(let ((x (logand ,v #xFF)))
     (if (logbitp 7 x) (- x #x100) x)))

(defmacro iq-s32 (v)
  `(let ((x (logand ,v #xFFFFFFFF)))
     (if (logbitp 31 x) (- x #x100000000) x)))

(defmacro iq-branch-to (target)
  `(setf (iq2000-nnpc cpu) (logand ,target #xFFFFFFFF)))

(defmacro iq-rel-target (off)
  `(logand (+ (iq2000-npc cpu) (* (iq-sext16 ,off) 4)) #xFFFFFFFF))

(defmacro iq-j-target (jmptarg)
  `(logand (logior (logand (iq2000-pc cpu) #xF0000000) (ash ,jmptarg 2)) #xFFFFFFFF))

(defmacro iq-nullify ()
  `(setf (iq2000-nullify cpu) 1))

(defmacro iq-bitset-p (val bit)
  `(logtest (logand ,val #xFFFFFFFF) (ash 1 (logand ,bit #x1F))))

(defmacro iq-ea (base imm)
  `(logand (+ (iq-gr ,base) (iq-sext16 ,imm)) #xFFFFFFFF))
