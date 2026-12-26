;;;; guest-sm86.lisp - single-ISA SM86 runtime shader translator declaration (host-IR neutral).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exports DEFINE-SM86-TRANSLATOR, instantiating either DEFINE-SPV-TRANSLATOR (:ir :spv)
;;;; or DEFINE-DXIL-TRANSLATOR (:ir :dxil) over the host-neutral SM86 instruction list
;;;; ISA.NVSASS:*SM86-XL-NAMES* and SPH v4 stage interface helpers (SETUP-SPH4, SETUP-DUAL-VS).
;;;; No host translator is instantiated here; each presenter or test invokes DEFINE-SM86-TRANSLATOR
;;;; for its target IR.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*sm86spv-names* define-sm86-translator))
  (defparameter *sm86spv-names* isa.nvsass:*sm86-xl-names*))

(declaim (type (simple-array (unsigned-byte 32) (32)) *sm86-dual-sph*))
(defvar *sm86-dual-sph* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))

(defmacro define-sm86-translator (name &key (ir :spv) hosts (device-modes '(:nan-preserve :denorm-preserve :denorm-flush)))
  "Define an SM86 runtime translator NAME onto IR (:spv or :dxil) plus NAME-SETUP-SPH4 and NAME-SETUP-DUAL-VS."
  (let ((spv (eq ir :spv)))
    (flet ((s (suffix) (gpuxl-sym name suffix)))
      `(progn
         (eval-when (:compile-toplevel :load-toplevel :execute)
           (export '(,name ,(s "XL") ,(intern (format nil "MAKE-~A-XL" (symbol-name name)) (symbol-package name))
                     ,(s "TRANSLATE") ,(s "TRANSLATE-PARTS") ,(s "CODE") ,(s "WORDS") ,(s "COUNT")
                     ,(s "WHY") ,(s "FAIL-PC") ,(s "FAIL-OP") ,(s "ENV") ,(s "RELAXED")
                     ,(s "MODES-MISSING") ,(s "FLOATS") ,(s "STAGE") ,(s "IFACE")
                     ,(s "IN-MAP") ,(s "IN-SCALE") ,(s "OUT-WORD") ,(s "OUT-REG")
                     ,(s "PARTS") ,(s "PART-ENTRY") ,(s "PART-END") ,(s "PART-LAST")
                     ,(s "ARRAY-BASE") ,(s "BANK-MASK") ,(s "UNIT-BASE") ,(s "UNIT-COUNT")
                     ,(s "TEX-USED") ,(s "TEX-WORD") ,(s "TEX-BINDLESS")
                     ,(s "SH") ,(s "CORNER-SLOTS") ,(s "TEX-CORNER-MASK") ,(s "WIN-USED")
                     ,(s "CS-X") ,(s "CS-Y") ,(s "CS-Z") ,(s "CS-LDS")
                     ,(s "SETUP-SPH4") ,(s "SETUP-DUAL-VS"))))
         (,(if spv 'define-spv-translator 'define-dxil-translator) ,name :isa isa.nvsass::sm86
          :combine isa.nvsass:*sm86-modifier-sets* :decode isa.nvsass:sm86-decode :guard isa.nvsass:sm86-guard
          :io (:in isa.nvsass::ain :out isa.nvsass::aout :sv isa.nvsass::sv) :track-handle isa.nvsass:sm86-track-handle
          :names ,isa.nvsass:*sm86-xl-names* :code-words 8192
          :hosts ,(or hosts (if spv '(:spv-float-flush-any :spv-float-any) '(:dxil-float-flush-any :dxil-float-any)))
          ,@(if spv `(:device-modes ,device-modes :uniform-range 16384
                      :arrays ((isa.nvsass::*sm86-cb* :bank-words 16384 :set 1 :storage 2 :banks 18)))
                '(:arrays ((isa.nvsass::*sm86-cb* :bank-words 16384 :banks 18)))))
         (defun ,(s "SETUP-SPH4") (x sph4 stage &optional (parts 1))
           (declare (type ,(s "XL") x) (type (simple-array (unsigned-byte 32) (32)) sph4)
                    (type (unsigned-byte 8) stage parts))
           (let ((ok (isa.nvsass:sm86-sph4-iface sph4 stage (,(s "IFACE") x) (,(s "IN-MAP") x) (,(s "IN-SCALE") x)
                                                 (,(s "OUT-WORD") x) (,(s "OUT-REG") x))))
             (declare (type (unsigned-byte 8) ok))
             (if (= ok 0)
                 (progn (setf (,(s "WHY") x) +gpuxl-why-interface+) 0)
                 (progn (setf (,(s "STAGE") x) stage (,(s "PARTS") x) parts) 1))))
         (defun ,(s "SETUP-DUAL-VS") (x sph-a entry-a end-a sph-b entry-b end-b)
           (declare (type ,(s "XL") x) (type (simple-array (unsigned-byte 32) (32)) sph-a sph-b)
                    (type (unsigned-byte 32) entry-a end-a entry-b end-b))
           (let ((merged *sm86-dual-sph*))
             (dotimes (i 32) (setf (aref merged i) 0))
             (isa.nvsass:sm86-sph4-dual sph-a sph-b merged)
             (setf (aref (,(s "PART-ENTRY") x) 0) entry-a (aref (,(s "PART-END") x) 0) end-a
                   (aref (,(s "PART-ENTRY") x) 1) entry-b (aref (,(s "PART-END") x) 1) end-b)
             (,(s "SETUP-SPH4") x merged (gfx-code shade-stage vertex) 2)))))))
