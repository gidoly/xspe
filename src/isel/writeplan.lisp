;;;; writeplan.lisp - each write of a guest's instructions covered alone and proved: a pair's measure, write by write.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The generic front (front.lisp) under *GUEST-EFFECTS-EACH* (flagview.lisp), the cover and the SAT proof,
;;;; each instruction in a worker with GUEST-PLANS's effort budget and clock stop (autopair.lisp).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(guest-write-plan guest-write-plans print-write-plans)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; ---- each write a result of its own ------------------------------------------------
  ;; A guest whose instructions write a register and its flags (the 6502: A, N, Z, C, V) has few instructions
  ;; whose every write a host with no flags covers. GUEST-WRITE-PLANS takes each write alone, as the front
  ;; gives it (GUEST-EFFECTS under *GUEST-EFFECTS-EACH*: a write it cannot take is refused alone, with its
  ;; reason), covers it with the host's tiles and proves the covering by SAT, under the case's guards and a
  ;; static flag's (*STATIC-FLAGS*). It is the pair's measure, write by write: a recompiler takes an
  ;; instruction only when every write of it has a plan (GUEST-PLANS).

  (defun guest-write-plan (isa host insn sl fl extra-readers memos)
    "the writes of INSN of ISA on HOST, each alone: ((target status cost plan-or-reason) ...), STATUS :proved,
     :refuted (the covering's proof failed: the reason), :no-cover or :refused (the front's reason)"
    (let* ((*guest-effects-each* t)
           (*field-widths* (guest-field-widths isa insn))
           (*guest-effects-why* nil)
           (*uwidth-memo* (make-hash-table :test 'equal))
           (*const-range-memo* (make-hash-table :test 'equal))
           (*synth-cache* (make-hash-table :test 'equal))
           (front (guest-front isa host :slots sl :files fl :extra-readers extra-readers))
           ;; a register's value wrapped to the host's register width (INSN-HOST's :gpr-width), not to 64 bits
           ;; as COVER-STRATEGY's: a host of other registers' width (the 6600's 60) covers none so
           (hw (host-entry host :gpr-width 64))
           (strategy (let ((memo (guest-memo isa insn memos)))
                       (lambda (target e assume guards)
                         (declare (ignore assume guards))
                         (let* ((kind (write-kind target))
                                (x (static-split (simp e))))
                           ;; the value as it is, else its HW-bit wrap, which SIMP would drop where the value
                           ;; fits: the host's tiles' bodies are wrapped so (the 6600's BX forms)
                           (multiple-value-bind (c p) (cover x kind nil memo)
                             (if (or c (not (eq kind :i64)))
                                 (values c p)
                                 (cover `(wrap ,hw ,x) kind nil memo)))))))
           (items (funcall front insn))
           (static-guards (guest-static-flag-guards isa))
           (out nil))
      (when (null items)
        (return-from guest-write-plan
          (list (list nil :refused nil (format nil "no case: ~A" (or *guest-effects-why* "the front takes none of its effects"))))))
      (dolist (item items (nreverse out))
        (destructuring-bind (assume effects guards &optional seed-guards) item
          (declare (ignore seed-guards))
          (let* ((guards (if (functionp guards) (funcall guards) guards))
                 (proof (let ((*guest-effects-each* t))
                          (guest-effects isa insn assume :host host :memory-model #'identity :slots sl :files fl
                                         :extra-readers extra-readers))))
            (let ((seen-targets nil))
              (dolist (e effects)
                (if (eq (car e) :refused)
                    (push (list (cadr e) :refused nil (cddr e)) out)
                    (let* ((occ (count (car e) seen-targets :test #'equal))
                           (_ (push (car e) seen-targets)))
                      (declare (ignore _))
                      (multiple-value-bind (cost plan) (funcall strategy (car e) (cdr e) assume (lambda () guards))
                        (if (null cost)
                            (push (list (car e) :no-cover nil nil) out)
                            (let* ((g (and (listp proof)
                                           (loop for p in proof
                                                 when (equal (car p) (car e))
                                                   do (if (= occ 0) (return p) (decf occ)))))
                                   (r (if g
                                          (prove-writes (list g) (list (cons (car e) plan)) :host host
                                                        :fields *field-widths* :slots sl
                                                        :assume `(and ,@guards ,@static-guards) :isa isa)
                                          (list :unsupported "the proof's effects lack the write"))))
                              (push (if (eq (car r) :proved)
                                        (list (car e) :proved cost plan)
                                        (list (car e) :refuted cost (format nil "~(~A~)" (car r))))
                                    out)))))))))))))

  (defun guest-write-plans (isa host &key names (extra-readers (mapcar #'first (state-fields isa))))
    "GUEST-WRITE-PLAN of every instruction of ISA (or of NAMES) on HOST, in WORKER-COUNT workers, each under the
     effort budget and the clock's stop of GUEST-PLANS: ((name . writes) ...) in the ISA's order; an
     instruction whose search fails is ((name (nil :refused nil reason))). EXTRA-READERS: the state's
     accessors a value may read as pure, by default those of its plain fields (STATE-FIELDS: the 6502's
     interrupt lines, which its cycle bookkeeping reads)"
    (let* ((sl (guest-slots isa))
           (fl (guest-files isa))
           (todo (loop for i in (sort (copy-list (isa-insn-list isa)) #'< :key #'insn-index)
                       when (or (null names) (member (insn-name i) names)) collect i)))
      (with-isel-host (host)
        (let ((*static-p* #'static-p)
              (*uwidth-leaf* (guest-uwidth-leaf-for isa :slots sl))
              (*pure-fns* (guest-readers isa :extra extra-readers))
              (*prove-isa* isa)
              (*tile-source* (let ((source *tile-source*) (mine nil))
                               (lambda () (or mine (setq mine (guest-tiles isa source :slots sl :files fl)))))))
          (funcall *tile-source*)
          (worker-map (lambda (insn)
                        (let ((r (with-effort (*auto-pair-budget*)
                                   (guest-write-plan isa host insn sl fl extra-readers (make-hash-table :test 'equal)))))
                          (cons (insn-name insn)
                                (if (eq r :past-budget)
                                    (list (list nil :refused nil (format nil "past the effort budget of ~D search steps"
                                                                         *auto-pair-budget*)))
                                    r))))
                      todo
                      :what (format nil "the ~(~A~) write plans" (core::isa-key isa))
                      :name #'insn-name :limit *auto-pair-limit*
                      :failed (lambda (insn message)
                                (list (insn-name insn) (list nil :refused nil (auto-pair-reason message)))))))))

  (defun print-write-plans (title rows &key plans)
    "the write coverage of ROWS (GUEST-WRITE-PLANS's): the counts, the instructions whose every write is proved,
     then each write not proved by its reason (the first 8 instructions of each); with PLANS, each proved plan"
    (let* ((writes (loop for r in rows append (cdr r)))
           (proved (count :proved writes :key #'second))
           (refuted (count :refuted writes :key #'second))
           (whole (remove-if-not (lambda (r) (and (cdr r) (every (lambda (w) (eq (second w) :proved)) (cdr r)))) rows))
           (reasons nil)
           (*print-pretty* nil))
      (format t "~A: ~D of ~D writes covered and proved, ~D refuted by the proof; ~D of ~D instructions with every write~%"
              title proved (length writes) refuted (length whole) (length rows))
      (dolist (r rows)
        (dolist (w (cdr r))
          (unless (eq (second w) :proved)
            (let* ((why (case (second w)
                          (:no-cover "no covering: the host's tiles cover none")
                          (:refuted (format nil "refuted by the proof: ~A" (fourth w)))
                          (t (let ((s (fourth w))) (if (> (length s) 90) (subseq s 0 90) s)))))
                   (e (assoc why reasons :test #'string=)))
              (if e (incf (second e)) (push (list why 1 nil) reasons))
              (let ((e (assoc why reasons :test #'string=)))
                (pushnew (first r) (third e)))))))
      (dolist (e (sort reasons #'> :key #'second))
        (let ((ns (reverse (third e))))
          (format t "  ~D ~A:~{ ~(~A~)~}~:[~; ...~]~%" (second e) (first e)
                  (subseq ns 0 (min 8 (length ns))) (> (length ns) 8))))
      (format t "every write proved:~{ ~(~A~)~}~%" (mapcar #'first whole))
      (when plans
        (dolist (r rows)
          (dolist (w (cdr r))
            (when (eq (second w) :proved)
              (format t "  ~(~A~) ~(~S~) [~D]~{ ~(~A~)~}~%" (first r) (first w) (third w) (plan-ssa (fourth w)))))))
      proved)))
