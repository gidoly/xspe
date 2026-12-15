;;;; state.lisp - Toshiba MeP architectural state: 16x32-bit GPRs, 32 control registers,
;;;;              control bus, hardware repeat state, exceptions, and little-endian memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mep)

;;; Control register indices (Toshiba MeP Core Architecture / ghidra-mep)
(defconstant +cr-pc+   0)
(defconstant +cr-lp+   1)
(defconstant +cr-sar+  2)
(defconstant +cr-rpb+  4)
(defconstant +cr-rpe+  5)
(defconstant +cr-rpc+  6)
(defconstant +cr-hi+   7)
(defconstant +cr-lo+   8)
(defconstant +cr-mb0+  12)
(defconstant +cr-me0+  13)
(defconstant +cr-mb1+  14)
(defconstant +cr-me1+  15)
(defconstant +cr-psw+  16)
(defconstant +cr-id+   17)
(defconstant +cr-tmp+  18)
(defconstant +cr-epc+  19)
(defconstant +cr-exc+  20)
(defconstant +cr-cfg+  21)
(defconstant +cr-npc+  23)
(defconstant +cr-dbg+  24)
(defconstant +cr-depc+ 25)
(defconstant +cr-opt+  26)
(defconstant +cr-rcfg+ 27)
(defconstant +cr-ccfg+ 28)

;;; PSW bit masks
(defconstant +psw-iec+ #x00000001)       ; Interrupt Enable Control

;;; Pending exception codes (mep-exc)
(defconstant +exc-none+    0)
(defconstant +exc-illegal+ 1)
(defconstant +exc-swi+     2)
(defconstant +exc-break+   3)
(defconstant +exc-halt+    4)
(defconstant +exc-sleep+   5)
(defconstant +exc-dbreak+  6)

(defstruct (mep (:conc-name mep-))
  ;; 16 x 32-bit GPRs: r0..r12, r13=$tp, r14=$gp, r15=$sp (no hard-wired zero)
  (r (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
     :type (simple-array (unsigned-byte 32) (16)))
  ;; 32 x 32-bit control registers ($pc, $lp, $sar, $rpb, $rpe, $rpc, $hi, $lo, $psw, ...)
  (cr (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
      :type (simple-array (unsigned-byte 32) (32)))
  ;; Control bus scratchpad (256 x 32-bit words indexed by low 8 bits of cbus16)
  (cbus (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (256)))
  (pc 0 :type (unsigned-byte 32))
  (npc 0 :type (unsigned-byte 32))
  (rep-active 0 :type (unsigned-byte 8))
  (swi-num 0 :type (unsigned-byte 8))
  (exc 0 :type (unsigned-byte 8))
  (stop 0 :type (unsigned-byte 8)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mep-prop (key)
    (model-prop (isa-model 'mep) key))
  (defun mep-model-has (feature)
    (model-has-all (isa-model 'mep) (list feature))))

(defregs mep
  (gpr :count 16 :width 32 :role :gpr :slot mep-r))

(defcontrol mep
  :pc (mep-pc cpu)
  :npc (mep-npc cpu)
  :addr-width 32
  :insn-bytes :variable
  :rel-base :pc)

(defexceptions mep
  :place (mep-exc cpu)
  :exit (return-from mep-sem 0)
  :kinds ((:illegal +exc-illegal+)
          (:swi     +exc-swi+)
          (:break   +exc-break+)
          (:halt    +exc-halt+)
          (:sleep   +exc-sleep+)
          (:dbreak  +exc-dbreak+)))

(defmem mep :order :le :addr-width 32)

(defun mep-read-cr (cpu idx)
  "Read 32-bit control register IDX (0..31); CR0 returns current PC."
  (declare (type mep cpu) (type (unsigned-byte 8) idx))
  (let ((k (logand idx 31)))
    (if (= k +cr-pc+)
        (mep-pc cpu)
        (aref (mep-cr cpu) k))))

(defun mep-write-cr (cpu idx val)
  "Write 32-bit VAL to control register IDX (0..31); CR0 is read-only."
  (declare (type mep cpu) (type (unsigned-byte 8) idx) (type (unsigned-byte 32) val))
  (let ((k (logand idx 31)))
    (unless (= k +cr-pc+)
      (setf (aref (mep-cr cpu) k) (wrap 32 val)))
    0))

;;; N-bit little-endian memory access helpers for code outside an instruction
(defmacro mep-load (n a) `(with-isa (mep) (mem ,n ,a)))
(defmacro mep-store (n a v) `(with-isa (mep) (set-mem ,n ,a ,v)))
