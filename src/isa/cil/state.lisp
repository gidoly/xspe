;;;; state.lisp - .NET CIL machine state: 64-bit evaluation slots, frame pointers, heap, exceptions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

;;; Halt codes
(defconstant +halt-run+      0)
(defconstant +halt-return+   1)
(defconstant +halt-uncaught+ 2)
(defconstant +halt-break+    3)

;;; Exception codes
(defconstant +exc-none+       0)
(defconstant +exc-illegal+    1)
(defconstant +exc-null-ref+   2)
(defconstant +exc-bounds+     3)
(defconstant +exc-div-zero+   4)
(defconstant +exc-overflow+   5)
(defconstant +exc-unresolved+ 6)
(defconstant +exc-refused+    7)

;;; Frame link layout (7 u64 slots stored at lp + nlocals)
(defconstant +frame-link-words+ 7)
(defconstant +frame-pc+         0)
(defconstant +frame-ap+         1)
(defconstant +frame-lp+         2)
(defconstant +frame-sp+         3)
(defconstant +frame-fp+         4)
(defconstant +frame-cb+         5)
(defconstant +frame-mth+        6)

;;; Method header offsets (bytes; 32-bit fields)
(defconstant +mth-code+      0)
(defconstant +mth-nlocals+   4)
(defconstant +mth-nargs+     8)
(defconstant +mth-max-stack+ 12)
(defconstant +mth-ret-kind+  16)
(defconstant +ret-void+      0)
(defconstant +ret-val+       1)

;;; Object / array header layout (bytes; 32-bit fields)
(defconstant +obj-type+   0)
(defconstant +obj-len+    4)
(defconstant +obj-header+ 8)

;;; Field descriptor offsets (bytes; 32-bit fields)
(defconstant +fld-off+  0)
(defconstant +fld-kind+ 4)

(defstruct (cil (:conc-name cil-) (:predicate cil-state-p))
  (slots (make-array 65536 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (65536)))
  (ap 0 :type (unsigned-byte 16))
  (lp 0 :type (unsigned-byte 16))
  (sp 0 :type (unsigned-byte 16))
  (fp 0 :type (unsigned-byte 16))
  (depth 0 :type (unsigned-byte 16))
  (pc 0 :type (unsigned-byte 32))
  (npc 0 :type (unsigned-byte 32))
  (cb 0 :type (unsigned-byte 32))
  (mth 0 :type (unsigned-byte 32))
  (heap 0 :type (unsigned-byte 32))
  (hend 0 :type (unsigned-byte 32))
  (exc 0 :type (unsigned-byte 8))
  (xarg 0 :type (unsigned-byte 32))
  (halt 0 :type (unsigned-byte 8))
  (steps 0 :type (unsigned-byte 32)))

(defregs cil
  (slot :count 65536 :width 64 :role :gpr :slot cil-slots)
  (ap   :width 16)
  (lp   :width 16)
  (sp   :width 16)
  (fp   :width 16))

(defcontrol cil
  :pc (cil-pc cpu)
  :npc (cil-npc cpu)
  :addr-width 32
  :insn-bytes :variable
  :rel-base :npc)

(defexceptions cil
  :place (cil-exc cpu)
  :record ((:address (cil-xarg cpu) 32))
  :kinds ((:illegal    +exc-illegal+)
          (:null-ref   +exc-null-ref+)
          (:bounds     +exc-bounds+)
          (:div-zero   +exc-div-zero+)
          (:overflow   +exc-overflow+)
          (:unresolved +exc-unresolved+)
          (:refused    +exc-refused+)))

(defmem cil :order :le :addr-width 32)

(defun cil-reset (cpu)
  "Reset all CIL machine state registers and clear the 64-bit slot file."
  (declare (type cil cpu))
  (setf (cil-ap cpu)    0
        (cil-lp cpu)    0
        (cil-sp cpu)    0
        (cil-fp cpu)    0
        (cil-depth cpu) 0
        (cil-pc cpu)    0
        (cil-npc cpu)   0
        (cil-cb cpu)    0
        (cil-mth cpu)   0
        (cil-heap cpu)  0
        (cil-hend cpu)  0
        (cil-exc cpu)   +exc-none+
        (cil-xarg cpu)  0
        (cil-halt cpu)  +halt-run+
        (cil-steps cpu) 0)
  (let ((slots (cil-slots cpu)))
    (declare (type (simple-array (unsigned-byte 64) (65536)) slots))
    (dotimes (i 65536)
      (setf (aref slots i) 0)))
  nil)
