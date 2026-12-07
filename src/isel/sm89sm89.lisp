;;;; sm89sm89.lisp - SM89 -> SM89: identity pair covering, verification, and SAT proofs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isel/rv64rv64.lisp and src/isel/rv64rv64p.lisp:
;;;; Reads src/isa/sm89 as both guest and host, covers single-GPR SM89
;;;; instructions with the DocumentSASS SM89-SASS host, verifies plans against
;;;; SM89-LANE-STEP execution, and SAT-proves both identity coverings and
;;;; every core-vocabulary alternative generated for SM89 scalar tiles.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(sm89-sm89-tilings verify-sm89 print-sm89-sm89
            prove-sm89-sm89 print-sm89-sm89-proofs
            verify-sm89-scalar-tiles prove-sm89-scalar-tiles)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun sm89-sm89-tilings ()
    "Single-GPR SM89 instructions covered by SM89-INSN-HOST (excluding bare :leaf copies)."
    (remove-if (lambda (x) (and (second x) (consp (third x)) (eq (car (third x)) :leaf)))
               (insn-pair-tilings 'isa.sm89::sm89 (sm89-insn-host))))

  (defun verify-sm89 (name plan dest samples &optional traps)
    (verify-insn-pair 'isa.sm89::sm89 (sm89-insn-host) name plan dest traps samples))

  (defun print-sm89-sm89 (&optional (samples 0))
    (let ((ts (sm89-sm89-tilings)) (*print-pretty* nil))
      (format t "sm89 tiles: ~D (DocumentSASS sm89-sass cost model)~%"
              (length (sm89-insn-tiles)))
      (dolist (x ts)
        (when (second x)
          (format t "~(~A~) [~D]~{ ~(~A~)~}~@[ when~{ ~(~A~)~}~]~@[ verified ~A~]~%"
                  (first x) (second x) (plan-ssa (third x)) (fifth x)
                  (and (> samples 0)
                       (format nil "~D/~D"
                               (verify-sm89 (first x) (third x) (fourth x) samples (sixth x))
                               samples)))))
      (format t "sm89: ~D instructions covered of ~D single-result candidates~%"
              (count-if #'second ts) (length ts))))

  (defun sm89-tree-has-p (tree item)
    (or (equal tree item)
        (and (consp tree)
             (or (sm89-tree-has-p (car tree) item) (sm89-tree-has-p (cdr tree) item)))))

  (defun sm89-finite-f32-assumes (insn body)
    "Finite exponent guards for FP32 ops (avoids prove.lisp NaN-payload free relaxation)."
    (when (and (not (sm89-tree-has-p body :f16))
               (some (lambda (s) (sm89-tree-has-p body s)) '(core::fadd core::fmul core::ffma)))
      (let ((checks nil))
        (dolist (f '(isa.sm89::ra isa.sm89::rb isa.sm89::rc))
          (when (sm89-tree-has-p body `(:reg ,f))
            (push `(< (bit-field (:reg ,f) 23 8) 255) checks)))
        (when (assoc 'isa.sm89::imm (insn-fields insn))
          (push `(< (bit-field isa.sm89::imm 23 8) 255) checks))
        (nreverse checks))))

  (defun prove-sm89-sm89 ()
    (let ((host (sm89-insn-host)))
      (loop for (name cost plan dest guards traps) in (sm89-sm89-tilings)
            when plan
              collect (multiple-value-bind (r us)
                          (timed
                            (let* ((insn (find-insn 'isa.sm89::sm89 name))
                                   (gwrite (cdr (first (guest-writes insn (guest-assumptions insn)))))
                                   (conds (append (mapcar (lambda (tr) `(= ,tr 0)) traps)
                                                  (sm89-finite-f32-assumes insn gwrite)))
                                   (assume (and conds (if (cdr conds) (cons 'and conds) (car conds)))))
                              (prove-write (dest-target dest) gwrite plan :host host
                                           :fields (mapcar (lambda (f) (cons (first f) (third f))) (insn-fields insn))
                                           :assume assume :isa 'isa.sm89::sm89)))
                        (list name r us)))))

  (defun print-sm89-sm89-proofs ()
    (prove-report "sm89 -> sm89" (prove-sm89-sm89)))

  (defun verify-sm89-scalar-tiles (&optional (samples 20))
    "Verify every SM89 scalar tile by encoding to a 128-bit word and running SM89-LANE-STEP."
    (let ((tiles (sm89-scalar-tiles))
          (passed 0) (total (length *sm89-scalar-tile-specs*)) (seed 987654321))
      (flet ((next-u32 ()
               (setq seed (ldb (byte 32 0) (+ (* seed 1664525) 1013904223)))))
        (loop for spec in *sm89-scalar-tile-specs*
              for tile in tiles
              do (let* ((insn-name (getf spec :insn))
                        (params (getf spec :params))
                        (okinds (getf spec :okinds))
                        (pred-out (eq (getf spec :rkind) :bool))
                        (rd (if pred-out 7 10))
                        (ra 1) (rb 2) (rc 3)
                        (pred-d (if pred-out 1 7)) (pred-a 2) (pred-b 3) (pred-s 1)
                        (insn-fields (mapcar #'car
                                             (core::insn-fields
                                              (find insn-name (core::isa-insns (core:find-isa 'isa.sm89::sm89))
                                                    :key #'core::insn-name))))
                        (fields (loop for p in *sm89-neutral-fields*
                                      when (member (car p) insn-fields) collect (cons (car p) (cdr p)))))
                   (flet ((set-f (k v &optional only-if-absent)
                            (let ((c (assoc k fields)))
                              (unless (and only-if-absent c)
                                (if c (setf (cdr c) v) (push (cons k v) fields))))))
                     (dolist (p (getf spec :assume)) (set-f (car p) (cdr p)))
                     (when (member 'isa.sm89::rd insn-fields) (set-f 'isa.sm89::rd rd))
                     (when (and pred-out (member 'isa.sm89::pred-d insn-fields)) (set-f 'isa.sm89::pred-d pred-d))
                     (dolist (pair (list (cons 'isa.sm89::ra ra) (cons 'isa.sm89::rb rb) (cons 'isa.sm89::rc rc)))
                       (when (and (member (car pair) insn-fields)
                                  (not (assoc (car pair) (getf spec :assume))))
                         (set-f (car pair) (cdr pair))))
                     (when (eq insn-name 'isa.sm89::sel-rr) (set-f 'isa.sm89::pred-s pred-s))
                     (when (eq insn-name 'isa.sm89::plop3)
                       (set-f 'isa.sm89::pred-a pred-a)
                       (unless (assoc 'isa.sm89::pred-b (getf spec :assume))
                         (set-f 'isa.sm89::pred-b pred-b))))
                   (let* ((kw-args (loop for (k . v) in fields append (list (intern (symbol-name k) :keyword) v)))
                          (word (apply #'isa.sm89:sm89-encode-word insn-name kw-args))
                          (ok t))
                     (dotimes (s samples)
                       (declare (ignore s))
                       (let* ((cpu (isa.sm89:make-sm89 :lane 0))
                              (vals (mapcar (lambda (k) (if (eq k :bool) (logand (next-u32) 1) (next-u32))) okinds))
                              (env (mapcar #'cons params vals)))
                         (loop for p in params for v in vals do
                           (cond ((eq p 'a) (setf (aref (isa.sm89:sm89-r cpu) ra) v))
                                 ((eq p 'b) (setf (aref (isa.sm89:sm89-r cpu) rb) v))
                                 ((eq p 'c) (setf (aref (isa.sm89:sm89-r cpu) rc) v))
                                 ((eq p 'ps) (setf (isa.sm89:sm89-pr cpu) (dpb v (byte 1 pred-s) (isa.sm89:sm89-pr cpu))))
                                 ((eq p 'pa) (setf (isa.sm89:sm89-pr cpu) (dpb v (byte 1 pred-a) (isa.sm89:sm89-pr cpu))))
                                 ((eq p 'pb) (setf (isa.sm89:sm89-pr cpu) (dpb v (byte 1 pred-b) (isa.sm89:sm89-pr cpu))))))
                         (when (and (eq insn-name 'isa.sm89::shf-rr)
                                    (eql (cdr (assoc 'isa.sm89::ra (getf spec :assume))) 255))
                           (setf (aref (isa.sm89:sm89-r cpu) rc) (cdr (assoc 'a env))))
                         (isa.sm89:sm89-lane-step cpu word #x1000)
                         (let* ((got (if pred-out
                                         (ldb (byte 1 pred-d) (isa.sm89:sm89-pr cpu))
                                         (aref (isa.sm89:sm89-r cpu) rd)))
                                (want-raw (eval (sublis env (getf tile :body))))
                                (want (ldb (byte (if pred-out 1 32) 0) want-raw)))
                           (unless (eql got want)
                             (setq ok nil)
                             (format t "FAIL scalar tile ~S: got ~S want ~S env=~S~%" (getf spec :op) got want env)
                             (return)))))
                     (when ok (incf passed))))))
      (values passed total)))

  (defun prove-sm89-scalar-tiles ()
    "SAT-prove every derived SM89-CORE-ALTERNATIVES rewrite of an SM89 scalar tile against its DEFSM89 body."
    (let ((rows nil))
      (dolist (tile (sm89-scalar-tiles) (nreverse rows))
        (let* ((op (getf tile :op))
               (body (getf tile :body))
               (rkind (getf tile :rkind))
               (w (sm89-kind-width rkind))
               (env (loop for p in (getf tile :params) for k in (getf tile :okinds) for i from 0
                          collect (cons p `(wrap ,(sm89-kind-width k) (:reg ,i)))))
               (alts (remove-duplicates
                      (remove body (append (sm89-core-alternatives body rkind)
                                           (sm89-core-alternatives (explicit-conditions body) rkind))
                              :test #'equal)
                      :test #'equal)))
          (dolist (alt alts)
            (push (list op (prove-same `(wrap ,w ,(sublis env alt)) `(wrap ,w ,(sublis env body)) :reg-width 32) 0)
                  rows)))))))
