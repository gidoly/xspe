;;;; x86lane.lisp - the x86-64 forms that move a lane between vector registers of two widths.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host table's :lane-forms (x86.lisp, DEFINE-ISEL-HOST): what lanes.lisp proves and prices for a
;;;; value kept in a lane of a wider register (the upper half of a ymm).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; the forms that move a lane between vector registers of two widths (lanes.lisp, LANE-ACCESS): those of
  ;; register operands only, each a vector or an 8-bit immediate, one vector written, that the build's CPU
  ;; runs and its cost model prices; register forms (an r/m operand as a register)
  (defun x86-lane-forms ()
    (loop for f in (isa.x86:x86-form-list)
          for ops = (isa.x86:x86f-operands f)
          for outs = (remove-if-not (lambda (o) (member (fifth o) '(:w :rw))) ops)
          for ins = (remove-if-not (lambda (o) (member (fifth o) '(:r :rw))) ops)
          when (and (null (isa.x86:x86f-unread f)) (not (isa.x86:x86f-float f)) (isa.x86:x86f-body f)
                    (= (length outs) 1) (eq (third (first outs)) 'isa.x86::vec)
                    (member (second (first outs)) '(:reg :rm))
                    (every (lambda (o) (or (and (eq (third o) 'isa.x86::vec) (member (fourth o) '(128 256 512))
                                                (member (second o) '(:reg :rm :vvvv)))
                                           (and (eq (third o) 'isa.x86::imm) (= (fourth o) 8))))
                           ops)
                    (<= (count 'isa.x86::imm ops :key #'third) 1)
                    (isa.x86:x86-form-host-p f))
            collect (let ((f f) (ops ops) (dest (first outs))
                          (imm (first (find 'isa.x86::imm ops :key #'third))))
                      (list (isa.x86:x86f-name f)
                            (isa.x86::x86-form-cost-units (isa.x86:x86f-name f))
                            (cons (first dest) (fourth dest))
                            (loop for o in ins unless (eq (third o) 'isa.x86::imm) collect (cons (first o) (fourth o)))
                            imm
                            (lambda (i)
                              (multiple-value-bind (w env)
                                  (symexec (isa.x86:x86f-body f)
                                           (mapcar (lambda (o) (cons (first o) (if (eq (first o) imm) i (first o))))
                                                   ops))
                                (declare (ignore w))
                                (let ((e (second (assoc (first dest) env))))
                                  (and e (not (eq e (first dest))) (not (eq e :unknown))
                                       (not (mentions-p e '(:unknown))) (simp e)))))
                            ;; the registers its fields name: EVEX's 5 bits, else 4 (src/isa/x86/state.lisp,
                            ;; DEFREACH; encfit.lisp, X86-ROOM)
                            (if (= (isa.x86::x86e isa.x86::evex (isa.x86:x86f-enc f)) 1) 32 16)))))

  (defun x86-lane-form-runs-p (name model)
    "can CPU MODEL run lane form NAME (its :cpuid features)?"
    (let ((cpuid (isa.x86:x86f-cpuid (isa.x86:find-x86-form name))))
      (if model (core:model-has-all model cpuid) (null cpuid))))

  (defun x86-lane-write-zeroes-p (state file w uw &optional (model nil model-p))
    "prove from x86's ISA semantics whether a VEX/EVEX W-bit write to FILE zeroes bits W..UW-1 of an
     enclosing UW-bit view under MODEL"
    (when (and (eq (core:isa-key state) 'isa.x86::x86) (> uw w))
      (let* ((f (find-if
                 (lambda (fm)
                   (let ((ops (isa.x86:x86f-operands fm))
                         (enc (isa.x86:x86f-enc fm)))
                     (and (null (isa.x86:x86f-unread fm))
                          (not (isa.x86:x86f-float fm))
                          (isa.x86:x86f-fn fm)
                          (fboundp (isa.x86:x86f-fn fm))
                          (isa.x86:x86-form-host-p fm)
                          (or (not model-p) (x86-lane-form-runs-p (isa.x86:x86f-name fm) model))
                          (or (= (isa.x86::x86e isa.x86::vex enc) 1)
                              (= (isa.x86::x86e isa.x86::evex enc) 1))
                          (= (isa.x86:x86f-vlen fm) w)
                          (= (count :w ops :key #'fifth) 1)
                          (every (lambda (o)
                                   (and (eq (third o) 'isa.x86::vec)
                                        (= (fourth o) w)
                                        (member (second o) '(:reg :rm :vvvv))
                                        (member (fifth o) '(:r :w))))
                                 ops))))
                 (isa.x86:x86-form-list)))
             (upper-files
               (let ((*isa-context* state)
                     (out nil))
                 (dolist (vname (core:regs-family state file))
                   (let ((vf (core:regs-file state vname)))
                     (when (eql (core:static-value (core:rf-width vf) nil) uw)
                       (dolist (sb (core:rf-storage-bits state vf))
                         (when (>= (fourth sb) w)
                           (pushnew (first sb) out :test #'eq))))))
                 (nreverse out))))
        (when (and f upper-files)
          (let ((cpu (isa.x86:make-x86))
                (nargs (count-if #'isa.x86:x86-explicit-p (isa.x86:x86f-operands f))))
            (dolist (uf upper-files)
              (setf (aref (funcall (core:rf-slot uf) cpu) 0) 1))
            (apply (symbol-function (isa.x86:x86f-fn f)) cpu (make-list nargs :initial-element 0))
            (every (lambda (uf) (zerop (aref (funcall (core:rf-slot uf) cpu) 0))) upper-files))))))

  (defun x86-upper-clobber-p (&optional (model nil model-p))
    "does VZEROUPPER exist and run under MODEL (clobbering parked upper lanes while preserving lane 0)?"
    (let ((f (gethash 'isa.x86::vzeroupper (isa.x86::x86-mode-forms (isa.x86:x86-mode :x86)))))
      (and f (isa.x86:x86-form-host-p f)
           (or (not model-p) (x86-lane-form-runs-p 'isa.x86::vzeroupper model))))))
