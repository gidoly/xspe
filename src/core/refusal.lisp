;;;; refusal.lisp - what a pair's search says of an instruction beside its plans: why it is refused, what a proof trusts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A pair that searches each variant of an instruction (isel's auto pairs) keeps the variants that
;;;; hold and gives one reason for the rest. A variant whose check says "unsatisfiable guard" is under
;;;; a guard no field value satisfies: what is left of an instruction whose every real way fell.
;;;;
;;;; A proof may trust what it does not prove: a named exact case of the floats, sampled in the run
;;;; (isel's fexact.lisp), or a relaxed rounding. A kept plan's trusts are a note among the pair's
;;;; refusals, "warning: proved given CASE; CASE": the warnings are the notes on whole plans.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*plan-set-features* plan-set-features plan-set-host-features plan-set-extra-features
            plan-set-extra-features-p plan-set-delta-new-ops plan-set-insn-eligible-p plan-set-upgrade-entry-p
            *plan-set-drop-refusals* plan-set-drop-refusals-p)
          :core))

(defun refusal-reason (why kept trivial-p)
  "the refusal text of an instruction of WHY (its variants' and its dropped cases' reasons, in that order)
   and KEPT (its variants kept): the first reason, under \"trivial: \" when each kept variant is TRIVIAL-P,
   \"partial: \" when some other is kept. Where a variant is under an unsatisfiable guard, the reason is a
   dropped case's (the guard noted after it), else that no covering reaches a case a field value takes:
   the cover excluded each branch of its static choices with no cover, and only one no field value takes
   is left. A guard built wrong is refused so too: the unsatisfiable guard stays in the text"
  (let* ((real (find-if (lambda (r) (string/= r "unsatisfiable guard")) why))
         (reason (cond ((not (member "unsatisfiable guard" why :test #'string=)) (first why))
                       (real (format nil "~A (and a variant under an unsatisfiable guard)" real))
                       (t "no covering of a case a field value reaches (the variant left is under an unsatisfiable guard)"))))
    (cond ((not kept) reason)
          ((every trivial-p kept) (format nil "trivial: ~A" reason))
          (t (format nil "partial: ~A" reason)))))

(defun uncovered-text (uncovered)
  "what a search lost of an instruction, UNCOVERED (the last loss first), as one text: the target of a write that
   it had no plan for, and (:form changes why), a form of the instruction without a case, the first of each;
   nil when it lost nothing"
  (let* ((losses (reverse uncovered)) (form (find :form losses :key #'car)) (write (find :form losses :key #'car :test-not #'eq))
         (parts (append (and write (list (format nil "no covering of one of its cases: a write to ~S" write)))
                        (and form (list (format nil "no case for one of its forms, ~:[~{~(~A~) ~A~^, ~}~;the plainest~*~]: ~A" (null (second form))
                                                (loop for (f . v) in (second form) collect f collect v) (third form)))))))
    (and parts (format nil "~{~A~^; ~}" parts))))

(defun static-sides-proved (r1 r2)
  "the status of a proof in two parts (a static test's two values, two writes), R1 and R2 the status of each: the
   first not proved, else (:proved) with what both trust (:exact, :assume) and the first :lemma of either"
  (cond ((not (eq (car r1) :proved)) r1)
        ((not (eq (car r2) :proved)) r2)
        (t (let ((exact (union (getf (cdr r1) :exact) (getf (cdr r2) :exact) :test #'equal))
                 (assumed (or (getf (cdr r1) :assume) (getf (cdr r2) :assume)))
                 (lemma (or (getf (cdr r1) :lemma) (getf (cdr r2) :lemma))))
             (append (list :proved) (and assumed (list :assume assumed)) (and exact (list :exact exact))
                     (and lemma (list :lemma lemma)))))))

(defun proof-trusts (status)
  "what the proof of STATUS, (:proved ...), trusts, a text each: a relaxed rounding (:assume), its exact cases
   (:exact); nil when it trusts nothing or proves nothing. A :lemma is proved, so it is none"
  (and (eq (car status) :proved)
       (append (and (getf (cdr status) :assume) (list (format nil "~(~A~)" (getf (cdr status) :assume))))
               (getf (cdr status) :exact))))

(defparameter *trust-note* "warning: proved given " "what the text of a trust note starts with")

(defun trust-note (name trusts)
  "((NAME text)), the note that NAME's plans are proved given TRUSTS (PROOF-TRUSTS), by name: the order in which a
   proof met them is no news; nil when they trust nothing"
  (and trusts (list (list name (format nil "~A~{~A~^; ~}" *trust-note* (sort (copy-list trusts) #'string<))))))

(defun checked-plans (checked partial)
  "(plans . refusals) of one instruction from CHECKED, (name plans-kept reasons-dropped unsampled-p trusts), and
   PARTIAL, the reason why some of its cases have no plan, or nil"
  (destructuring-bind (name kept why unsampled &optional trusts) checked
    (declare (ignore why))
    (cons (and kept (list (cons name kept)))
          (append (and partial (list (list name partial)))
                  (and kept unsampled (list (list name "warning: proved, 0 samples applied")))
                  (and kept (trust-note name trusts))))))

(defun parse-plan-set-features (s)
  "parse whitespace-separated feature names in string S into a list of keywords, :none for an explicit empty baseline, or nil"
  (when (and (stringp s) (> (length s) 0))
    (let ((out
            (loop with len = (length s)
                  with i = 0
                  with acc = nil
                  while (< i len) do
                    (loop while (and (< i len) (member (char s i) '(#\Space #\Tab #\Newline #\Return)))
                          do (incf i))
                    (let ((start i))
                      (loop while (and (< i len) (not (member (char s i) '(#\Space #\Tab #\Newline #\Return))))
                            do (incf i))
                      (when (> i start)
                        (push (intern (string-upcase (subseq s start i)) :keyword) acc)))
                  finally (return (nreverse acc)))))
      (if (equal out '(:none)) :none out))))

(defvar *plan-set-features* :unbound
  "optional list of host feature keywords (or :none) that the active plan set was built for; :unbound reads --set plan-set-features lazily")

(defun plan-set-features ()
  "list of host feature keywords (or :none) declared for the active plan set (*PLAN-SET-FEATURES*), or nil"
  ;; the setting is read at every call: PLAN-SET-READ calls this under a search's own notes, and a value read once in a
  ;; process would be in the first search's key alone
  (let ((s #+ctil (%setting "plan-set-features") #-ctil nil))
    (when (eq *plan-set-features* :unbound)
      (setq *plan-set-features* (parse-plan-set-features s)))
    *plan-set-features*))

(defvar *plan-set-drop-refusals* :unbound
  "when non-nil, drop refused and partial plan-set entries so they are re-searched locally; :unbound reads --set plan-set-drop-refusals lazily")

(defun plan-set-drop-refusals-p ()
  "T when --set plan-set-drop-refusals is set (or *PLAN-SET-DROP-REFUSALS* is non-nil), else nil"
  ;; the setting is read at every call: PLAN-SET-READ calls this under a search's own notes, so every search's cache key
  ;; sees the setting (same reason as PLAN-SET-FEATURES)
  (let ((s #+ctil (%setting "plan-set-drop-refusals") #-ctil nil))
    (if (eq *plan-set-drop-refusals* :unbound)
        (and (stringp s) (> (length s) 0) (not (string= s "0")))
        (and *plan-set-drop-refusals* t))))

(defun plan-set-host-model ()
  "plist of the loaded :role :host model, or nil when none is loaded"
  (let ((entry (and (boundp '*models*)
                    (find-if (lambda (m) (eq (getf (cdr m) :role) :host)) (symbol-value '*models*)))))
    (and entry (cdr entry))))

(defun plan-set-host-features ()
  "feature list (or :all) of the loaded :role :host model, or nil when none is loaded"
  (getf (plan-set-host-model) :features))

(defun plan-set-extra-features (&optional (host-features (plan-set-host-features)) (set-features (plan-set-features)))
  "list of host feature keywords beyond SET-FEATURES, :all when HOST-FEATURES is :all, or nil when none or SET-FEATURES is nil"
  (cond ((null set-features) nil)
        ((eq set-features :none)
         (cond ((eq host-features :all) :all)
               ((consp host-features) host-features)
               (t nil)))
        ((consp set-features)
         (cond ((eq host-features :all) :all)
               ((consp host-features)
                (remove-if (lambda (f) (member f set-features)) host-features))
               (t nil)))
        (t nil)))

(defun plan-set-extra-features-p (&optional (host-features (plan-set-host-features)) (set-features (plan-set-features)))
  "T when SET-FEATURES is declared and HOST-FEATURES advertises at least one feature beyond it"
  (and (plan-set-extra-features host-features set-features) t))

(defparameter *plan-set-stop-ops* '(crc32-le clmul popcnt clz ctz bitrev)
  "core primitive ops not expanded further when collecting semantic op heads for delta-feature filtering")

(defparameter *plan-set-core-expand-macros*
  '(feature-case model-case model-has machine-feature-case machine-model-case machine-model-has when unless)
  "core/CL conditional model macros expanded when walking DEFINSN semantics")

(defun plan-set-collect-core-ops (form table &optional expand-macros)
  "collect :core-package operator head symbols appearing in FORM into hash-table TABLE"
  (let ((core-pkg (find-package :core))
        (cl-pkg (find-package :cl)))
    (labels ((expand-p (hd)
               (and expand-macros
                    (symbolp hd) (not (keywordp hd))
                    (not (member hd *plan-set-stop-ops*))
                    (or (member hd *plan-set-core-expand-macros*)
                        (and (not (eq (symbol-package hd) cl-pkg))
                             (not (eq (symbol-package hd) core-pkg))))
                    (macro-function hd)))
             (walk (e depth)
               (when (and (consp e) (< depth 32))
                 (let ((hd (car e)))
                   (cond
                     ((or (eq hd 'quote) (eq hd 'declare)) nil)
                     ((eq hd 'if)
                      (let* ((test (second e))
                             (tv (if (and (consp test) (expand-p (car test)))
                                     (macroexpand-1 test)
                                     test)))
                        (cond ((null tv) (walk (fourth e) (1+ depth)))
                              ((eq tv t) (walk (third e) (1+ depth)))
                              (t (walk tv (1+ depth)) (walk (third e) (1+ depth)) (walk (fourth e) (1+ depth))))))
                     ((member hd '(let let*))
                      (when (listp (second e))
                        (dolist (b (second e))
                          (when (consp b) (walk (cdr b) (1+ depth)))))
                      (dolist (sub (cddr e)) (walk sub (1+ depth))))
                     ((and (symbolp hd) (not (keywordp hd)))
                      (when (eq (symbol-package hd) core-pkg)
                        (setf (gethash hd table) t))
                      (when (and expand-macros (eq hd 'crc32-le) (fboundp 'crc32-le-forms))
                        (dolist (alt (crc32-le-forms e)) (walk alt (1+ depth))))
                      (let ((exp-sym (and expand-macros (not (member hd *plan-set-stop-ops*)) (get hd :expansion)))
                            (inp-sym (and expand-macros (not (member hd *plan-set-stop-ops*)) (get hd :in-place))))
                        (cond
                          ((expand-p hd)
                           (let ((ex (macroexpand-1 e)))
                             (if (not (eq ex e))
                                 (walk ex (1+ depth))
                                 (dolist (sub (cdr e)) (walk sub (1+ depth))))))
                          ((and exp-sym (macro-function exp-sym))
                           (walk (macroexpand-1 (cons exp-sym (cddr e))) (1+ depth)))
                          ((and inp-sym (macro-function inp-sym))
                           (walk (macroexpand-1 (cons inp-sym (cdr e))) (1+ depth)))
                          (t (dolist (sub (cdr e)) (walk sub (1+ depth)))))))
                     (t
                      (walk hd (1+ depth))
                      (walk (cdr e) depth)))))))
      (walk form 0))))

(defun plan-set-prop-features (props)
  "combined list of feature keywords from :cpuid, :feature, and :features in PROPS (normalizing atoms to 1-element lists)"
  (let ((out nil))
    (dolist (k '(:cpuid :feature :features) (nreverse out))
      (let ((v (getf props k)))
        (cond ((consp v) (dolist (f v) (unless (member f out) (push f out))))
              (v (unless (member v out) (push v out))))))))

(defun plan-set-delta-new-ops (&optional (host-model (plan-set-host-model)) (set-features (plan-set-features)))
  "hash-table of :core semantic ops unlocked by host DEFINSNs gated on features in HOST-MODEL beyond SET-FEATURES, or nil"
  (let* ((host-features (and host-model (getf host-model :features)))
         (delta (plan-set-extra-features host-features set-features))
         (host-isa (and delta (getf host-model :isa)))
         (insns (and host-isa (fboundp 'find-isa) (find-isa host-isa) (isa-insn-list host-isa))))
    (when insns
      (let ((*isa-context* host-isa)
            (base-ops (make-hash-table :test 'eq))
            (delta-ops (make-hash-table :test 'eq))
            (new-ops (make-hash-table :test 'eq)))
        (dolist (h insns)
          (let* ((props (insn-props h))
                 (unread (or (getf props :unread) (getf props :absent)))
                 (req (plan-set-prop-features props)))
            (unless unread
              (cond ((or (null req)
                         (and (consp set-features) (every (lambda (f) (member f set-features)) req)))
                     (plan-set-collect-core-ops (insn-body h) base-ops t))
                    ((and (or (eq host-features :all)
                              (and (consp host-features) (every (lambda (f) (member f host-features)) req)))
                          (or (eq delta :all)
                              (some (lambda (f) (member f delta)) req)))
                     (plan-set-collect-core-ops (insn-body h) delta-ops t))))))
        (maphash (lambda (k v)
                   (declare (ignore v))
                   (unless (gethash k base-ops)
                     (setf (gethash k new-ops) t)))
                 delta-ops)
        (when (> (hash-table-count new-ops) 0)
          new-ops)))))

(defun plan-set-find-guest-insn (name)
  "find DEFINSN named NAME across loaded ISAs in *ISAS* -> (values insn isa-name)"
  (when (boundp '*isas*)
    (maphash (lambda (isa-name info)
               (let ((insn (gethash name (isa-insns-by-name info))))
                 (when insn (return-from plan-set-find-guest-insn (values insn isa-name)))))
             (symbol-value '*isas*)))
  (values nil nil))

(defun plan-set-insn-eligible-p (name delta-ops)
  "T when guest instruction NAME's expanded semantics intersect DELTA-OPS (a hash-table of newly unlocked host ops, or T)"
  (cond ((null delta-ops) nil)
        ((eq delta-ops t) t)
        ((hash-table-p delta-ops)
         (multiple-value-bind (insn isa-name) (plan-set-find-guest-insn name)
           (when insn
             (let ((*isa-context* isa-name)
                   (gops (make-hash-table :test 'eq))
                   (hit nil))
               (plan-set-collect-core-ops (insn-body insn) gops t)
               (maphash (lambda (k v)
                          (declare (ignore v))
                          (when (gethash k delta-ops) (setq hit t)))
                        gops)
               hit))))
        (t nil)))

(defun plan-set-refusal-note (set name)
  "first non-warning refusal text for NAME in SET's refusals, or nil"
  (second (find-if (lambda (x) (and (eq (first x) name) (not (eql 0 (search "warning: " (second x))))))
                   (cdr set))))

(defun plan-set-upgrade-entry-p (set name delta-ops)
  "T when NAME is partial or refused in SET and should be re-searched (under PLAN-SET-DROP-REFUSALS-P or DELTA-OPS)"
  (and (plan-set-refusal-note set name)
       (or (plan-set-drop-refusals-p)
           (and delta-ops (plan-set-insn-eligible-p name delta-ops)))
       t))

(defun plan-set-holds (set entry checked &optional (delta-ops nil delta-ops-p))
  "(name . (plans . refusals)) of ENTRY, a plan set's (name plan ...), where CHECKED (CHECKED-PLANS') kept each of its
   plans, else nil. The cases without a plan are SET's word; what the proof says is this build's. When
   PLAN-SET-DROP-REFUSALS-P is true, or DELTA-OPS (defaulting to PLAN-SET-DELTA-NEW-OPS) unlocks ops used by a partial
   entry, that entry is not held so the local search can upgrade it."
  (let* ((dops (if delta-ops-p delta-ops (plan-set-delta-new-ops)))
         (partial (plan-set-refusal-note set (first entry))))
    (and (consp checked) (eq (first checked) (first entry)) (second checked) (null (third checked))
         (not (and partial
                   (or (plan-set-drop-refusals-p)
                       (plan-set-insn-eligible-p (first entry) dops))))
         (cons (first entry) (checked-plans checked partial)))))

(defun note-trusts (note)
  "the trusts that NOTE, (name text), names; nil for another note or a refusal"
  (when (eql 0 (search *trust-note* (second note)))
    (loop with text = (second note)
          for from = (length *trust-note*) then (+ to 2)
          for to = (search "; " text :start2 from)
          collect (subseq text from to)
          while to)))

(defun trust-summary (notes)
  "how many instructions of NOTES (a pair's refusals) have plans proved given a trust, then how many each trust
   has, the most first; nil when none has"
  (let ((n 0) (each nil))
    (dolist (note notes)
      (let ((trusts (note-trusts note)))
        (when trusts (incf n))
        (dolist (x trusts)
          (let ((e (assoc x each :test #'string=))) (if e (incf (cdr e)) (push (cons x 1) each))))))
    (and each
         (format nil "~D proved given a case that is sampled, not proved:~{ ~A~^,~}" n
                 (mapcar (lambda (e) (format nil "~A (~D)" (car e) (cdr e)))
                         (stable-sort (nreverse each) #'> :key #'cdr))))))

(defun say-trusts (pair plans notes)
  "on stderr, how many of PLANS, the auto pair PAIR's, are proved given a trust that NOTES name (TRUST-SUMMARY)"
  (let ((given (trust-summary notes)))
    #-ctil (declare (ignorable pair plans given))
    #+ctil (when given (%say (format nil "isel: ~A: ~D instructions with a proved plan, ~A" pair (length plans) given)))
    given))

(defun plan-verdict (name plans notes)
  "one text for NAME of a pair's PLANS and NOTES (its refusals): \"proved\", \"proved given CASE\", with each other
   note after it, or \"none, REASON\""
  (let* ((mine (remove-if-not (lambda (x) (eq (first x) name)) notes))
         (given (find-if #'note-trusts mine)))
    (format nil "~:[none~;proved~]~@[ given ~{~A~^; ~}~]~{, ~A~}" (cdr (assoc name plans)) (and given (note-trusts given))
            (mapcar #'second (remove given mine)))))
