;;;; sm89sm89.lisp - SM89 -> SM89: identity pair covering, verification, and SAT proofs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isel/rv64rv64.lisp and src/isel/rv64rv64p.lisp:
;;;; Reads src/isa/sm89 as both guest and host, covers single-GPR SM89
;;;; instructions with the DocumentSASS SM89-SASS host, verifies plans on random
;;;; register/field inputs against the SM89 interpreter, and SAT-proves every
;;;; covering via PROVE-INSN-PAIR. Also verifies the specialized SM89 scalar
;;;; host tiles against 128-bit encoded SM89-LANE-STEP execution and SAT-proves
;;;; every tile alternative.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(sm89-sm89-tilings verify-sm89 print-sm89-sm89
            prove-sm89-sm89 print-sm89-sm89-proofs
            verify-sm89-scalar-tiles prove-sm89-scalar-tiles)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun sm89-sm89-tilings ()
    "For each single-GPR SM89 instruction covered by a host tile (not a bare :leaf
     register copy whose LANES = 15 raise guard lies outside GUEST-GUARDS):
     (name cost plan dest guards)."
    (remove-if (lambda (x)
                 (and (second x) (consp (third x)) (eq (car (third x)) :leaf)))
               (mapcar (lambda (x) (subseq x 0 5))
                       (insn-pair-tilings 'isa.sm89::sm89 (sm89-insn-host)))))

  (defun verify-sm89 (name plan dest samples)
    "VERIFY-INSN-PAIR of SM89 instruction NAME's PLAN over SAMPLES random states."
    (verify-insn-pair 'isa.sm89::sm89 (sm89-insn-host) name plan dest nil samples))

  (defun print-sm89-sm89 (&optional (samples 0))
    "Print SM89 -> SM89 identity pair tilings and optional random sample verification."
    (let ((ts (sm89-sm89-tilings)) (*print-pretty* nil))
      (format t "sm89 tiles: ~D (DocumentSASS sm89-sass cost model)~%"
              (length (sm89-insn-tiles)))
      (dolist (x ts)
        (when (second x)
          (format t "~(~A~) [~D]~{ ~(~A~)~}~@[ when~{ ~(~A~)~}~]~@[ verified ~A~]~%"
                  (first x) (second x) (plan-ssa (third x)) (fifth x)
                  (and (> samples 0)
                       (format nil "~D/~D" (verify-sm89 (first x) (third x) (fourth x) samples) samples)))))
      (format t "sm89: ~D instructions covered of ~D single-result candidates~%"
              (count-if #'second ts) (length ts))))

  (defun prove-sm89-sm89 ()
    "((name status microseconds) ...) for every SM89 -> SM89 covering (PROVE-INSN-PAIR)."
    (prove-insn-pair 'isa.sm89::sm89 (sm89-insn-host) (sm89-sm89-tilings)))

  (defun print-sm89-sm89-proofs ()
    "Run and print SAT proof report for SM89 -> SM89 identity coverings."
    (prove-report "sm89 -> sm89" (prove-sm89-sm89)))

  (defun sm89-eval-body-form (form)
    "Evaluate a scalar SM89 body expression with bound register/predicate symbols."
    (eval form))

  (defun sm89-tile-field-value (spec name default)
    (let ((hit (assoc name (getf spec :assume))))
      (if hit (cdr hit) default)))

  (defun verify-sm89-scalar-tiles (&optional (samples 20))
    "Verify every SM89 scalar tile in *SM89-SCALAR-TILE-SPECS* by encoding it to a
     128-bit SM89 word, running SM89-LANE-STEP on SAMPLES random inputs, and
     comparing against its derived tile body."
    (let ((tiles (sm89-scalar-tiles))
          (passed 0)
          (total (length *sm89-scalar-tile-specs*))
          (seed 987654321))
      (flet ((next-u32 ()
               (setq seed (ldb (byte 32 0) (+ (* seed 1664525) 1013904223)))
               seed))
        (loop for spec in *sm89-scalar-tile-specs*
              for tile in tiles
              do (let* ((insn-name (getf spec :insn))
                        (params (getf spec :params))
                        (okinds (getf spec :okinds))
                        (rkind (getf spec :rkind))
                        (pred-out (eq rkind :bool))
                        (rd (if pred-out 7 10))
                        (ra 1) (rb 2) (rc 3)
                        (pred-d (if pred-out 1 7))
                        (pred-a 2) (pred-b 3) (pred-s 1)
                        (insn-fields (mapcar #'car
                                             (core::insn-fields
                                              (find insn-name (core::isa-insns (core:find-isa 'isa.sm89::sm89))
                                                    :key #'core::insn-name))))
                        (fields (let ((base (loop for p in *sm89-neutral-fields*
                                                  when (member (car p) insn-fields)
                                                    collect (cons (car p) (cdr p)))))
                                  (dolist (p (getf spec :assume))
                                    (let ((cell (assoc (car p) base)))
                                      (if cell (setf (cdr cell) (cdr p)) (push p base))))
                                  (when (member 'isa.sm89::rd insn-fields)
                                    (push (cons 'isa.sm89::rd rd) base))
                                  (when (and pred-out (member 'isa.sm89::pred-d insn-fields))
                                    (push (cons 'isa.sm89::pred-d pred-d) base))
                                  (when (and (member 'isa.sm89::ra insn-fields)
                                             (not (assoc 'isa.sm89::ra (getf spec :assume))))
                                    (push (cons 'isa.sm89::ra ra) base))
                                  (when (and (member 'isa.sm89::rb insn-fields)
                                             (not (assoc 'isa.sm89::rb (getf spec :assume))))
                                    (push (cons 'isa.sm89::rb rb) base))
                                  (when (and (member 'isa.sm89::rc insn-fields)
                                             (not (assoc 'isa.sm89::rc (getf spec :assume))))
                                    (push (cons 'isa.sm89::rc rc) base))
                                  (when (eq insn-name 'isa.sm89::sel-rr)
                                    (push (cons 'isa.sm89::pred-s pred-s) base))
                                  (when (eq insn-name 'isa.sm89::plop3)
                                    (push (cons 'isa.sm89::pred-a pred-a) base)
                                    (unless (assoc 'isa.sm89::pred-b (getf spec :assume))
                                      (push (cons 'isa.sm89::pred-b pred-b) base)))
                                  base))
                        (kw-args (loop for (k . v) in fields
                                       for kw = (intern (symbol-name k) :keyword)
                                       append (list kw v)))
                        (word (apply #'isa.sm89:sm89-encode-word insn-name kw-args))
                        (ok t))
                   (dotimes (s samples)
                     (declare (ignore s))
                     (let* ((cpu (isa.sm89:make-sm89 :lane 0))
                            (vals (mapcar (lambda (k) (if (eq k :bool) (logand (next-u32) 1) (next-u32))) okinds))
                            (env (mapcar #'cons params vals)))
                       ;; Populate SM89 machine registers according to parameter roles
                       (loop for p in params for v in vals do
                         (cond ((eq p 'a) (setf (aref (isa.sm89:sm89-r cpu) ra) v))
                               ((eq p 'b) (setf (aref (isa.sm89:sm89-r cpu) rb) v))
                               ((eq p 'c)
                                ;; SHF-RR puts input A into RC when RA=RZ
                                (if (eq insn-name 'isa.sm89::shf-rr)
                                    (setf (aref (isa.sm89:sm89-r cpu) rc) v)
                                    (setf (aref (isa.sm89:sm89-r cpu) rc) v)))
                               ((eq p 'ps)
                                (setf (isa.sm89:sm89-pr cpu)
                                      (dpb v (byte 1 pred-s) (isa.sm89:sm89-pr cpu))))
                               ((eq p 'pa)
                                (setf (isa.sm89:sm89-pr cpu)
                                      (dpb v (byte 1 pred-a) (isa.sm89:sm89-pr cpu))))
                               ((eq p 'pb)
                                (setf (isa.sm89:sm89-pr cpu)
                                      (dpb v (byte 1 pred-b) (isa.sm89:sm89-pr cpu))))))
                       ;; Special case: shf-rr with ra=255 maps param 'a -> rc!
                       (when (and (eq insn-name 'isa.sm89::shf-rr)
                                  (eql (cdr (assoc 'isa.sm89::ra (getf spec :assume))) 255))
                         (setf (aref (isa.sm89:sm89-r cpu) rc) (cdr (assoc 'a env))))
                       (isa.sm89:sm89-lane-step cpu word #x1000)
                       (let* ((got (if pred-out
                                       (ldb (byte 1 pred-d) (isa.sm89:sm89-pr cpu))
                                       (aref (isa.sm89:sm89-r cpu) rd)))
                              (want-raw (sm89-eval-body-form (sublis env (getf tile :body))))
                              (want (if pred-out (ldb (byte 1 0) want-raw) (ldb (byte 32 0) want-raw))))
                         (unless (eql got want)
                           (setq ok nil)
                           (format t "FAIL scalar tile ~S: got ~S want ~S env=~S~%"
                                   (getf spec :op) got want env)
                           (return)))))
                   (when ok (incf passed)))))
      (values passed total)))

  (defun prove-sm89-scalar-tiles ()
    "SAT-prove every SM89 scalar tile's :alternatives against its derived :body."
    (let ((rows nil))
      (dolist (tile (sm89-scalar-tiles) (nreverse rows))
        (let* ((op (getf tile :op))
               (body (getf tile :body))
               (alts (getf tile :alternatives))
               (params (getf tile :params))
               (okinds (getf tile :okinds))
               (rkind (getf tile :rkind))
               (env (loop for p in params for k in okinds for i from 0
                          collect (cons p `(wrap ,(if (eq k :bool) 1 32) (:reg ,i)))))
               (b1 (let ((x (sublis env body))) (if (eq rkind :bool) `(wrap 1 ,x) `(wrap 32 ,x)))))
          (dolist (alt alts)
            (let* ((a1 (let ((x (sublis env alt))) (if (eq rkind :bool) `(wrap 1 ,x) `(wrap 32 ,x))))
                   (res (prove-same a1 b1 :reg-width 32)))
              (push (list op res 0) rows))))))))
