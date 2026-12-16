;;;; state.lisp - Erlang BEAM process registers, stack, tagged terms, heap, and exceptions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.beam)

;;; Process halt reasons
(defconstant +halt-run+    0)
(defconstant +halt-return+ 1)
(defconstant +halt-error+  2)
(defconstant +halt-wait+   3)

;;; Exception codes
(defconstant +exc-none+       0)
(defconstant +exc-illegal+    1)
(defconstant +exc-badarith+   2)
(defconstant +exc-badmatch+   3)
(defconstant +exc-if-clause+  4)
(defconstant +exc-case-clause+ 5)
(defconstant +exc-badarg+     6)
(defconstant +exc-oob+        7)
(defconstant +exc-refused+    8)

;;; Erlang ERTS 64-bit tagged term encoding (primary 2-bit tags + 4-bit subtags)
(defconstant +tag-mask+    #b11)
(defconstant +tag-header+  #b00)
(defconstant +tag-list+    #b01)
(defconstant +tag-boxed+   #b10)
(defconstant +tag-immed+   #b11)
(defconstant +tag-atom+    #x07)  ; subtag 0111
(defconstant +tag-small+   #x0F)  ; subtag 1111 (60-bit signed fixnum payload << 4 | #xF)
(defconstant +term-nil+    #x3B)  ; [] empty list
(defconstant +hdr-tuple+   #x00)  ; tuple arityval header: (arity << 6) | #x00
(defconstant +hdr-float+   #x18)  ; float boxed header

;;; Tagging helpers (64-bit term representations)
(defmacro tag-small (v) `(wrap 64 (logior (ash ,v 4) +tag-small+)))
(defmacro untag-small (v) `(ash (sext 64 ,v) -4))
(defmacro small-p (v) `(= (logand ,v #xF) +tag-small+))
(defmacro tag-atom (id) `(wrap 64 (logior (ash ,id 6) +tag-atom+)))
(defmacro atom-p (v) `(= (logand ,v #x3F) +tag-atom+))
(defmacro tag-list (addr) `(wrap 64 (logior ,addr +tag-list+)))
(defmacro untag-list (v) `(logand ,v #xFFFFFFFFFFFFFFFC))
(defmacro list-p (v) `(= (logand ,v +tag-mask+) +tag-list+))
(defmacro tag-boxed (addr) `(wrap 64 (logior ,addr +tag-boxed+)))
(defmacro untag-boxed (v) `(logand ,v #xFFFFFFFFFFFFFFFC))
(defmacro boxed-p (v) `(= (logand ,v +tag-mask+) +tag-boxed+))

(defstruct (beam (:conc-name beam-) (:predicate beam-state-p))
  ;; 256 general-purpose X registers (X0..X255) & 32 IEEE 754 F registers
  (x (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0)
     :type (simple-array (unsigned-byte 64) (256)))
  (f (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0)
     :type (simple-array (unsigned-byte 64) (32)))
  ;; Process stack (saved CP and Y0..Yn frame words, grows downward from 4095)
  (stack (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0)
         :type (simple-array (unsigned-byte 64) (4096)))
  (e 4095 :type (unsigned-byte 16))
  (cp 0 :type (unsigned-byte 32))
  (pc 0 :type (unsigned-byte 32))
  (npc 0 :type (unsigned-byte 32))
  (htop 0 :type (unsigned-byte 32))
  (hlim 0 :type (unsigned-byte 32))
  (exc 0 :type (unsigned-byte 8))
  (xarg 0 :type (unsigned-byte 64))
  (halt 0 :type (unsigned-byte 8))
  (steps 0 :type (unsigned-byte 32)))

(defregs beam
  (x :count 256 :width 64 :role :gpr :slot beam-x)
  (f :count 32  :width 64 :role :fpr :slot beam-f)
  (e :width 16)
  (cp :width 32))

(defcontrol beam
  :pc (beam-pc cpu)
  :npc (beam-npc cpu)
  :addr-width 32
  :insn-bytes 8
  :rel-base :pc)

(defexceptions beam
  :place (beam-exc cpu)
  :record ((:address (beam-xarg cpu) 64))
  :kinds ((:illegal     +exc-illegal+)
          (:badarith    +exc-badarith+)
          (:badmatch    +exc-badmatch+)
          (:if-clause   +exc-if-clause+)
          (:case-clause +exc-case-clause+)
          (:badarg      +exc-badarg+)
          (:oob         +exc-oob+)
          (:refused     +exc-refused+)))

(defmem beam :order :le :addr-width 32)

(defun beam-reset (cpu)
  "Reset Erlang BEAM VM registers, stack pointer, heap bounds, and status."
  (declare (type beam cpu))
  (setf (beam-e cpu) 4095
        (beam-cp cpu) 0
        (beam-pc cpu) 0
        (beam-npc cpu) 0
        (beam-htop cpu) 0
        (beam-hlim cpu) 0
        (beam-exc cpu) +exc-none+
        (beam-xarg cpu) 0
        (beam-halt cpu) +halt-run+
        (beam-steps cpu) 0)
  (let ((xs (beam-x cpu))
        (fs (beam-f cpu))
        (st (beam-stack cpu)))
    (declare (type (simple-array (unsigned-byte 64) (256)) xs)
             (type (simple-array (unsigned-byte 64) (32)) fs)
             (type (simple-array (unsigned-byte 64) (4096)) st))
    (dotimes (i 256) (setf (aref xs i) 0))
    (dotimes (i 32) (setf (aref fs i) 0))
    (dotimes (i 4096) (setf (aref st i) 0)))
  nil)
