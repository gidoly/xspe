;;;; slotplace.lisp - Recompiler bridge between isel slotmodel + unified B&B placement and rec/vec.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun rec-slot-guest-symbol (reg)
    "Normalize integer guest vector register REG (0..127) to keyword :Gn for slotmodel/placesat."
    (if (integerp reg)
        (intern (format nil "G~D" reg) :keyword)
        reg))

  (defun rec-slot-guest-id (name)
    "Extract integer guest register index from :Gn keyword or integer, else nil."
    (cond ((and (integerp name) (<= 0 name 127)) name)
          ((keywordp name)
           (let ((s (symbol-name name)))
             (when (and (>= (length s) 2) (char= (char s 0) #\G)
                        (every #'digit-char-p (subseq s 1)))
               (let ((n (parse-integer s :start 1)))
                 (when (<= 0 n 127) n)))))
          (t nil)))

  (defun rec-slot-normalize-plan (plan)
    "Replace integer (:reg N) leaves in PLAN with keyword (:reg :GN) for slotmodel/placesat."
    (cond ((atom plan) plan)
          ((eq (car plan) :leaf)
           (let ((x (second plan)))
             (if (and (consp x) (eq (car x) :reg) (integerp (second x)))
                 (list :leaf (list :reg (rec-slot-guest-symbol (second x))))
                 plan)))
          ((eq (car plan) :static)
           (list :static (second plan)
                 (rec-slot-normalize-plan (third plan))
                 (rec-slot-normalize-plan (fourth plan))))
          ((eq (car plan) :op)
           (list* :op (second plan) (third plan) (fourth plan)
                  (mapcar #'rec-slot-normalize-plan (cddddr plan))))
          (t plan)))

  (defun rec-slot-normalize-steps (steps)
    "Normalize integer guest vector targets/reads in block STEPS for slotmodel placement."
    (loop for st in steps
          collect (cond
                    ((and (consp st) (eq (car st) :write))
                     (let ((tgt (second st)))
                       (list :write
                             (if (and (consp tgt) (eq (car tgt) :gpr) (integerp (second tgt)))
                                 (list :gpr (rec-slot-guest-symbol (second tgt)))
                                 tgt)
                             (rec-slot-normalize-plan (third st)))))
                    (t st))))

  (defun rec-slot-home-unit (home)
    "Parse slotmodel HOME keyword (:XMMk or :YMMHk) -> (values kind unit), or (values nil nil)."
    (when (keywordp home)
      (let ((s (symbol-name home)))
        (cond
          ((and (>= (length s) 4) (string= s "XMM" :end1 3)
                (every #'digit-char-p (subseq s 3)))
           (values :vec (parse-integer s :start 3)))
          ((and (>= (length s) 5) (string= s "YMMH" :end1 4)
                (every #'digit-char-p (subseq s 4)))
           (values :park (parse-integer s :start 4)))
          (t (values nil nil))))))

  (defun rec-slot-model (&key (model nil model-p) (abi 'core::sysv-x86-64) move spill)
    "Build isel:SLOT-FILE-MODEL for the recompiler's x86 vector registers using host form costs."
    (let* ((host (isel::isel-host :x86))
           (mv (or move (form-units (rec-vmove-form-name :mov))))
           (sp (or spill (+ (form-units (rec-vmove-form-name :store))
                            (form-units (rec-vmove-form-name :load))))))
      (if model-p
          (isel:slot-file-model 'isa.x86::x86 'isa.x86::xmm :model model :abi abi
                                :host host :move mv :spill sp)
          (isel:slot-file-model 'isa.x86::x86 'isa.x86::xmm :model 'isa.x86::host :abi abi
                                :host host :move mv :spill sp))))

  (defun rec-apply-slot-placement (result)
    "Apply placement RESULT from SOLVE-REGISTER-PLACEMENT to vec.lisp block placement tables."
    (rec-vplace-reset)
    (dolist (a (getf result :assignments))
      (let ((g (rec-slot-guest-id (getf a :name)))
            (file (getf a :file))
            (home (getf a :home)))
        (when (and g (not (eq file :spill)))
          (multiple-value-bind (kind unit) (rec-slot-home-unit home)
            (case kind
              (:vec (rec-vplace-vec g unit))
              (:park (rec-vplace-park g unit))))))))

  (defun rec-place-block-slots (steps &key (model nil model-p) (abi 'core::sysv-x86-64)
                                           move spill
                                           (reserve-temps '((:vec . 3)))
                                           (backend :search)
                                           effort
                                           apply-p
                                           (fuse-p t))
    "Fuse compatible 256-bit pairs in STEPS, extract slotmodel profiles/pair-ops, solve vector
     slot placement via SOLVE-REGISTER-PLACEMENT (:search unified regret B&B or :sat), and
     optionally apply assignments to vec.lisp (:APPLY-P t).
     Returns (values result fused-steps profiles pair-ops)."
    (let* ((host (isel::isel-host :x86))
           (nsteps (rec-slot-normalize-steps steps))
           (fused (if (and fuse-p host (getf host :pair-256-form))
                      (if model-p
                          (isel:fuse-256-block host nsteps :model model)
                          (isel:fuse-256-block host nsteps))
                      nsteps))
           (slot-model (if model-p
                           (rec-slot-model :model model :abi abi :move move :spill spill)
                           (rec-slot-model :abi abi :move move :spill spill)))
           (evex-pred (unless (rec-i386-p)
                        (lambda (op)
                          (let ((f (and (symbolp op) (isa.x86::x86-form-named op))))
                            (and f (> (isa.x86::x86e isa.x86::evex (isa.x86::x86f-enc f)) 0)))))))
      (multiple-value-bind (profiles pair-ops)
          (isel:block-slot-placement-inputs fused :evex-op-p evex-pred)
        (let ((result (isel:solve-register-placement slot-model profiles
                                                     :pair-ops pair-ops
                                                     :reserve-temps reserve-temps
                                                     :backend backend
                                                     :effort effort)))
          (when apply-p
            (rec-apply-slot-placement result))
          (values result fused profiles pair-ops)))))
)
