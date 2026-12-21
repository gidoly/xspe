;;;; mte.lisp - GMI (FEAT_MTE): the tag mask inserted, and undefined on a model without MTE (a64_mte,
;;;; a64_mte_el0).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.a64)

(defvar *cpu* (make-a64))

;; GMI X1, X2, X3: 10011010110 rm:5 000101 rn:5 rd:5
(defconstant +gmi-word+ #x9AC31441)

(defun m-check (label got want)
  (unless (equal got want)
    (error "~A failed: got ~S want ~S" label got want)))

(defun m-step (word &key (x2 0) (x3 0))
  (with-isa (a64) (set-mem 32 #x1000 word))
  (setf (a64-pc *cpu*) #x1000
        (a64-exc *cpu*) 0
        (aref (a64-x *cpu*) 1) 0
        (aref (a64-x *cpu*) 2) x2
        (aref (a64-x *cpu*) 3) x3)
  (a64-step *cpu*))

(with-isa (a64)
  (feature-case
    (:mte
     (m-check "gmi encoding" (isa-encode 'isa.a64::a64 'gmi :rd 1 :rn 2 :rm 3) +gmi-word+)
     ;; X2's allocation tag is 10 (bits 59:56 of #x0A...), X3 is the mask: bit 10 set
     (m-step +gmi-word+ :x2 #x0A00000000000000 :x3 #x1)
     (m-check "gmi tag 10" (aref (a64-x *cpu*) 1) #x401)
     ;; tag 0, no mask bits: bit 0
     (m-step +gmi-word+ :x2 #x0000000000000010 :x3 #x0)
     (m-check "gmi tag 0" (aref (a64-x *cpu*) 1) #x1)
     ;; the mask keeps its other bits
     (m-step +gmi-word+ :x2 #x0F00000000000000 :x3 #x8000000000000000)
     (m-check "gmi keeps the mask" (aref (a64-x *cpu*) 1) #x8000000000008000)
     ;; ADDG X1, X2, #1, #3: the address + 16, the tag 10 + 3
     (m-step (isa-encode 'isa.a64::a64 'addg :rd 1 :rn 2 :uimm6 1 :uimm4 3) :x2 #x0A00000000000010)
     (m-check "addg" (aref (a64-x *cpu*) 1) #x0D00000000000020)
     ;; SUBG X1, X2, #1, #2: the address - 16, the tag still 10 + 2
     (m-step (isa-encode 'isa.a64::a64 'subg :rd 1 :rn 2 :uimm6 1 :uimm4 2) :x2 #x0A00000000000020)
     (m-check "subg" (aref (a64-x *cpu*) 1) #x0C00000000000010)
     ;; IRG X1, X2, X3 with every tag excluded: tag 0, the address kept
     (m-step (isa-encode 'isa.a64::a64 'irg :rd 1 :rn 2 :rm 3) :x2 #x0A00000000000010 :x3 #xFFFF)
     (m-check "irg all excluded" (aref (a64-x *cpu*) 1) #x0000000000000010)
     (format t "mte: gmi addg subg irg run~%"))
    (t
     (m-step +gmi-word+ :x2 #x0A00000000000000 :x3 #x1)
     (dolist (file '(p ffr))
       (m-check "no SVE register file" (regs-file 'a64 file nil) nil))
     (dolist (name '(gmi addg subg irg add-z-p-zz eor3-z-zzz))
       (m-check "no extension instruction" (find name (isa-insn-list 'a64) :key #'insn-name) nil))
     (m-check "gmi undefined" (a64-exc *cpu*) +exc-illegal+)
     (m-check "gmi wrote nothing" (aref (a64-x *cpu*) 1) 0)
     (format t "gmi: undefined without MTE~%"))))
