;;;; gpuxlf.lisp - what the generated translators of the GPU hosts share of the control flow: summaries, the static stack, BRX, the walk, the blocks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A GPU translator (spvxl.lisp onto SPIR-V, rdnaxl.lisp onto RDNA) finds a
;;;; program's control flow the same way whatever it writes; that is here,
;;;; once, made from the ISA's description by GPUXLF-FORMS into the
;;;; translator NAME (its state's slots: GPUXLF-SLOTS). At build time, each
;;;; instruction of the translator's names gets its control summary
;;;; (front.lisp, GUEST-FLOW): an instruction that only falls through is
;;;; data, and goes through its variants (gpuxl.lisp); one that branches,
;;;; pushes or pops a token of the control stack (core/flow.lisp, DEFSTACK)
;;;; or ends the lane is flow, and one that writes the register of :role
;;;; :discard (the fragment is discarded: SM53's KIL). For a flow instruction:
;;;;
;;;;   NAME-INFO          its effects' conditions as the fields decide them
;;;;                      (1, 0, -1 read at run time, -2 no plan), the
;;;;                      kinds and targets of its push and pop, the
;;;;                      register its branch target reads, its traps, and
;;;;                      the discard register's new value (FL-DC: 1, 0, -1)
;;;;   NAME-TARGET        its branch target for a register value
;;;;   NAME-COND-EMIT     an effect's condition read at run time (for
;;;;                      +XLE-DISCARD+ the discard register's value), written
;;;;                      by the host (the cover's plan, as a variant's
;;;;                      writes are: the host's leaves and operations)
;;;;
;;;; and for each data instruction NAME-GPR-WRITE: the value it writes to a
;;;; register when the fields decide it. At translation time:
;;;;
;;;;   NAME-DISCOVER      the walk from the entry, with the control stack as
;;;;                      a value (a node of a tree of tokens): a pop goes to
;;;;                      the nearest token of its kind; two paths that reach
;;;;                      an instruction with two stacks, or a push under a
;;;;                      condition read at run time, make the stack dynamic
;;;;                      (NAME-RESTART: the host walks again with
;;;;                      NAME-DYNAMIC 1); a push past the stack's size or a
;;;;                      pop with no token is refused (+GPUXL-WHY-CRS+)
;;;;   NAME-TRACK         a BRX's targets: its register followed back in its
;;;;                      block to the writes the fields decide
;;;;   NAME-NUMBER-BLOCKS the blocks (from the entry, at a target, after an
;;;;                      instruction that branches), each one's words and
;;;;                      how it ends (NAME-I-TERM: +XLT-...+, with its
;;;;                      target, condition and effect), and one more block
;;;;                      with no code that ends the program
;;;;
;;;; How the blocks become code is each host's: spvxlf.lisp structures them
;;;; into SPIR-V constructs (or a fallback loop around a switch);
;;;; rdnaxl.lisp runs them under EXEC masks in sweeps.

(in-package :isel)

(defconstant +xlf-nodes+ 1024 "the static stack's nodes")
(defconstant +xlf-values+ 256 "the BRX targets of a program, in all")
(defconstant +xlf-brx-max+ 64 "one BRX's targets")
(defconstant +xlf-dynamic+ 5 "NAME-FALLBACK: the stack is dynamic")
(defconstant +xlf-none+ #xFFFFFFFF)

;; how an instruction ends its block (NAME-I-TERM)
(defconstant +xlt-none+ 0)
(defconstant +xlt-goto+ 1)
(defconstant +xlt-cond+ 2)
(defconstant +xlt-switch+ 3)
(defconstant +xlt-exit+ 4)
(defconstant +xlt-cexit+ 5)
(defconstant +xlt-pop+ 6)

;; an instruction's effects (NAME-COND-EMIT)
(defconstant +xle-branch+ 0)
(defconstant +xle-push+ 1)
(defconstant +xle-pop+ 2)
(defconstant +xle-end+ 3)
(defconstant +xle-discard+ 4)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun xlf-rename (name form)
    "FORM with each symbol XL-FOO of this package as NAME-FOO"
    (cond ((and (symbolp form) (eq (symbol-package form) (find-package :isel))
                (> (length (symbol-name form)) 3) (string= "XL-" (symbol-name form) :end2 3))
           (gpuxl-sym name (subseq (symbol-name form) 3)))
          ((consp form) (cons (xlf-rename name (car form)) (xlf-rename name (cdr form))))
          (t form)))

  (defun xlf-bool (e)
    "E, a test of the summary (NOT, IF with NIL), as a test of the static subset"
    (cond ((atom e) e)
          ((eq (car e) 'not) `(not ,(xlf-bool (second e))))
          ((and (eq (car e) 'if) (= (length e) 4) (null (fourth e))) `(and ,(xlf-bool (second e)) ,(xlf-bool (third e))))
          ((and (eq (car e) 'if) (= (length e) 4)) `(if ,(xlf-bool (second e)) ,(xlf-bool (third e)) ,(xlf-bool (fourth e))))
          (t e)))

  (defun xlf-leaves (e)
    "the state that E reads: its (:keyword ...) leaves and array words"
    (cond ((atom e) nil)
          ((eq (car e) 'quote) nil)
          ((keywordp (car e)) (list e))
          ((gpuxl-array-word-p e) (list e))
          (t (loop for a in (cdr e) append (xlf-leaves a)))))

  (defun xlf-plan (isa host insn e)
    "the plan (kind :u32) of E over INSN's fields, PC and the state, or nil"
    (let ((*field-widths* (guest-field-widths isa insn))
          (*pure-fns* (guest-readers isa)))
      (with-isel-host (host)
        (let ((*static-p* #'static-p) (*uwidth-leaf* (guest-uwidth-leaf-for isa)))
          (multiple-value-bind (cost plan) (cover (static-split (simp `(wrap 32 ,e))) :u32 nil
                                                  (make-hash-table :test 'equal))
            (and cost plan))))))

  (defun xlf-static-values (steps roots)
    "-> (values vals binds): static values of ROOTS in STEPS (each a form,
     -1 at run time, -2 no plan), collapsing identical static branches and
     sharing multi-use non-atomic sub-choices in BINDS"
    (let ((step-map (make-hash-table :test 'eq)) (memo (make-hash-table :test 'eq))
          (hc (make-hash-table :test 'equal)) (nodes nil) (next-id 0))
      (dolist (s steps) (setf (gethash (first s) step-map) (cdr s)))
      (labels ((eval-step (v)
                 (multiple-value-bind (val hit) (gethash v memo)
                   (cond (hit val) ((eq v :none) -2)
                         (t (setf (gethash v memo)
                                  (destructuring-bind (kind what &rest rest) (gethash v step-map) (declare (ignore kind))
                                    (case what
                                      (:leaf (let ((x (gpuxl-unquote (first rest))))
                                               (cond ((integerp x) (ldb (byte 32 0) x))
                                                     ((or (and (consp x) (keywordp (car x))) (gpuxl-array-word-p x)) -1)
                                                     (t `(ldb (byte 32 0) ,x)))))
                                      (:static (let ((a (eval-step (second rest))) (b (eval-step (third rest))))
                                                 (if (equal a b) a
                                                     (let ((key (list (first rest) a b)))
                                                       (or (gethash key hc)
                                                           (let ((ref (cons :sv next-id)))
                                                             (push (list next-id (first rest) a b) nodes) (incf next-id)
                                                             (setf (gethash key hc) ref)))))))
                                      (t -1)))))))))
        (let ((rvals (mapcar #'eval-step roots)) (node-vec (coerce (reverse nodes) 'vector))
              (counts (make-array next-id :initial-element 0)) (binds nil)
              (bound (make-array next-id :initial-element nil)))
          (labels ((count-ref (x) (when (and (consp x) (eq (car x) :sv)) (incf (aref counts (cdr x)))))
                   (emit (x) (if (and (consp x) (eq (car x) :sv))
                                 (let ((id (cdr x)))
                                   (or (aref bound id) (let ((nd (aref node-vec id))) `(if ,(second nd) ,(emit (third nd)) ,(emit (fourth nd))))))
                                 x)))
            (dolist (rv rvals) (count-ref rv))
            (dotimes (id next-id) (let ((nd (aref node-vec id))) (count-ref (third nd)) (count-ref (fourth nd))))
            (dotimes (id next-id)
              (when (>= (aref counts id) 2)
                (let ((nd (aref node-vec id)) (var (intern (format nil "SV-~D" id) :isel)))
                  (push `(,var (if ,(second nd) ,(emit (third nd)) ,(emit (fourth nd)))) binds) (setf (aref bound id) var))))
            (values (mapcar #'emit rvals) (nreverse binds)))))))

  (defun xlf-static-value (steps v)
    "static value of step V in STEPS (-1 at run time, -2 no plan)"
    (multiple-value-bind (vals binds) (xlf-static-values steps (list v))
      (if binds
          `(let* ,binds (declare (type s64 ,@(mapcar #'first binds))) ,(first vals))
          (first vals))))

  (defun xlf-value (name isa host insn e arrays)
    "-> (values static emit): E's value where the fields decide it (a form:
     the value, -1 at run time, -2 no plan), and the forms writing it -> its id"
    (let ((plan (xlf-plan isa host insn e)))
      (if (null plan)
          (values -2 `(,(gpuxl-sym name "FAIL") x ,+gpuxl-why-plan+))
          (multiple-value-bind (steps roots) (gpuxl-dag (list (cons plan :u32)))
            (if (eq (first roots) :none)
                (values -2 `(,(gpuxl-sym name "FAIL") x ,+gpuxl-why-plan+))
                (values (xlf-static-value steps (first roots))
                        (gpuxl-block name steps (list (first roots)) arrays (list (first roots)))))))))

  (defun xlf-fields (insn)
    (mapcar (lambda (f) `(,(first f) (ldb (byte ,(third f) ,(second f)) word))) (insn-fields insn)))

  (defun xlf-flow-p (summary variants npc end)
    "is the instruction of SUMMARY flow (t), data (nil) or refused flow (:refused)?"
    (cond ((eq (first summary) :flow) (and (second summary) t))
          ;; no summary: data where its variants write neither the next pc nor the end register
          ((and variants
                (notany (lambda (v)
                          (some (lambda (w)
                                  (let ((tg (car w)))
                                    (and (eq (car tg) :slot)
                                         (or (string= (symbol-name (second tg)) (symbol-name npc))
                                             (and end (string= (symbol-name (second tg)) (symbol-name end)))))))
                                (third v)))
                        variants))
           nil)
          (t :refused)))

  (defun xlf-flow-clauses (name isa host insn summary arrays)
    "-> (info cond target): the case clauses of INSN in NAME-INFO,
     NAME-COND-EMIT and NAME-TARGET"
    (let* ((k (insn-index insn))
           (fields (xlf-fields insn))
           (vars (mapcar #'first fields))
           (s (lambda (suffix) (gpuxl-sym name suffix)))
           (bind (lambda (body) `(let (,@fields) (declare (ignorable ,@vars)) ,@body))))
      (destructuring-bind (&key traps branch push pop end discard &allow-other-keys) summary
        (let ((emits nil) (info nil) (target nil))
          (flet ((cond-of (e eff)
                   (multiple-value-bind (st em) (xlf-value name isa host insn e arrays)
                     (push `(,eff ,em) emits)
                     st)))
            ;; the branch, its target and the register it reads
            (when branch
              (let* ((tg (second branch))
                     (raw-leaves (xlf-leaves tg))
                     (split (if (some (lambda (l) (not (eq (car l) :reg))) raw-leaves)
                                (let ((*field-widths* (guest-field-widths isa insn))
                                      (*pure-fns* (guest-readers isa)))
                                  (with-isel-host (host)
                                    (let ((*static-p* #'static-p))
                                      (static-split tg))))
                                tg)))
                (labels ((treg-of (e)
                           (if (and (consp e) (eq (car e) 'if) (null (xlf-leaves (second e))))
                               `(if ,(gpuxl-unquote (second e)) ,(treg-of (third e)) ,(treg-of (fourth e)))
                               (let* ((leaves (xlf-leaves e))
                                      (regs (remove-if-not (lambda (l) (eq (car l) :reg)) leaves)))
                                 (cond ((null leaves) -1)
                                       ((and (= (length leaves) 1) regs)
                                        `(ldb (byte 31 0) ,(gpuxl-unquote (second (first regs)))))
                                       (t -2)))))
                         (targ-of (e)
                           (if (and (consp e) (eq (car e) 'if) (null (xlf-leaves (second e))))
                               `(if ,(gpuxl-unquote (second e)) ,(targ-of (third e)) ,(targ-of (fourth e)))
                               (let* ((leaves (xlf-leaves e))
                                      (regs (remove-if-not (lambda (l) (eq (car l) :reg)) leaves)))
                                 (cond ((null leaves) `(ldb (byte 32 0) ,(gpuxl-unquote e)))
                                       ((and (= (length leaves) 1) regs)
                                        `(ldb (byte 32 0) ,(gpuxl-unquote (subst 'regval (first regs) e :test #'equal))))
                                       (t #xFFFFFFFF))))))
                  (push `(,(funcall s "FL-BC") x) info) (push (cond-of (first branch) +xle-branch+) info)
                  (push `(,(funcall s "FL-TREG") x) info) (push (treg-of split) info)
                  (setq target (targ-of split)))))
            (when push
              (destructuring-bind (c kind tg) push
                (push `(,(funcall s "FL-PC") x) info) (push (cond-of c +xle-push+) info)
                (push `(,(funcall s "FL-PK") x) info) (push kind info)
                (push `(,(funcall s "FL-PT") x) info)
                (push (if (xlf-leaves tg) +xlf-none+ `(ldb (byte 32 0) ,(gpuxl-unquote tg))) info)))
            (when pop
              (push `(,(funcall s "FL-OC") x) info) (push (cond-of (first pop) +xle-pop+) info)
              (push `(,(funcall s "FL-OK") x) info) (push (second pop) info))
            (when end
              (push `(,(funcall s "FL-EC") x) info) (push (cond-of end +xle-end+) info))
            (when discard
              (push `(,(funcall s "FL-DC") x) info) (push (cond-of discard +xle-discard+) info)))
          (list `(,k ,(funcall bind
                               `((setf (,(funcall s "FL-KIND") x) 1
                                       (,(funcall s "FL-TRAP") x)
                                       ,(if traps `(if (or ,@(mapcar (lambda (e) (xlf-bool (gpuxl-unquote e))) traps)) 1 0) 0)
                                       ,@(reverse info)))))
                `(,k ,(funcall bind `((case eff ,@(reverse emits) (otherwise 0)))))
                (and target `(,k ,(funcall bind (list target)))))))))

  (defun xlf-gpr-clause (name insn variants)
    "the case clause of data instruction INSN in NAME-GPR-WRITE: the value
     it writes to register R where the fields decide it, -1 a value read at
     run time (or no variant), -2 no write of R"
    (declare (ignore name))
    (let* ((raw-fields (insn-fields insn))
           (fields (xlf-fields insn)) (vars (mapcar #'first fields))
           (widths (loop for f in raw-fields when (<= (third f) 6) collect (cons (first f) (third f))))
           (domains (loop for w in widths collect (cons (car w) (- (ash 1 (cdr w)) 1))))
           (clauses nil))
      (dolist (v variants)
        (unless (some #'seed-guard-p (second v))
          (destructuring-bind (cost guards writes assume) v
            (declare (ignore cost assume))
            (let* ((preds (dtree-flatten-and (gpuxl-unquote guards)))
                   (gpr-writes (remove-if-not (lambda (w) (eq (car (car w)) :gpr)) writes)) (value -2))
              (when gpr-writes
                (multiple-value-bind (steps roots) (gpuxl-dag (mapcar (lambda (w) (cons (cdr w) :u32)) gpr-writes))
                  (let* ((need-idx (loop for r in roots when (not (eq r :none)) collect r)))
                    (multiple-value-bind (svals binds) (if need-idx (xlf-static-values steps need-idx) (values nil nil))
                      (let ((root-vals (loop for r in roots collect (if (eq r :none) -1 (pop svals)))))
                        (loop for w in (reverse gpr-writes) for val in (reverse root-vals)
                              do (unless (equal val value)
                                   (setq value `(if (= (wrap 32 ,(gpuxl-unquote (second (car w)))) r) ,val ,value))))
                        (when (and binds (consp value))
                          (setq value `(let* ,binds (declare (type s64 ,@(mapcar #'first binds))) ,value))))))))
              (push (cons preds value) clauses)))))
      `(,(insn-index insn) (let (,@fields) (declare (ignorable ,@vars)) ,(dtree-compile (nreverse clauses) domains widths nil nil)))))

  (defun xlf-gpr-flow-clause (insn array-words)
    "Case clause of data instruction INSN in NAME-GPR-FLOW (packed 64-bit flow descriptor), or nil."
    (let* ((fields (xlf-fields insn)) (vars (mapcar #'first fields)) (w (guest-writes insn nil)) (body 0))
      (when (and (consp w) (not (some (lambda (p) (eq (car p) :unsupported)) w)))
        (dolist (p (reverse w))
          (when (and (consp (car p)) (eq (caar p) :reg) (dtree-static-expr-p (second (car p)) vars))
            (let* ((dst (second (car p))) (f (dtree-reg-flow-form (cdr p) dst vars array-words)))
              (unless (eql f 0) (setq body `(if (= (wrap 32 ,dst) r) ,f ,body)))))))
      (unless (eql body 0) `(,(insn-index insn) (let (,@fields) (declare (ignorable ,@vars)) ,body)))))

  (defun xlf-pred-bound-clause (insn pred-slot)
    "-> (values clause safe-p): case clause for INSN in NAME-PRED-BOUND, or SAFE-P=T iff INSN provably never writes PRED-SLOT."
    (let* ((fields (xlf-fields insn)) (vars (mapcar #'first fields)) (w (guest-writes insn nil)) (body 0) (clobber nil))
      (if (or (not (consp w)) (some (lambda (p) (eq (car p) :unsupported)) w))
          (values nil nil)
          (progn
            (dolist (p (reverse w))
              (let* ((lhs (car p)) (dst (if (and (consp lhs) (eq (car lhs) :place)) (second lhs) lhs)))
                (cond ((and (consp dst) (eq (car dst) :flag) (= (length dst) 4) (or (null pred-slot) (string= (symbol-name (second dst)) (symbol-name pred-slot))))
                       (if (dtree-static-expr-p (fourth dst) vars)
                           (let ((f (dtree-pred-bound-form (cdr p) dst vars)))
                             (unless (eql f 0) (setq body `(if (= (wrap 32 ,(fourth dst)) p) ,f ,body))))
                           (setq clobber t)))
                      ((and pred-slot (consp dst) (member (car dst) '(:rf :slot) :test #'eq) (string= (symbol-name (second dst)) (symbol-name pred-slot)))
                       (setq clobber t)))))
            (cond (clobber (values nil nil))
                  ((eql body 0) (values nil t))
                  (t (values `(,(insn-index insn) (let (,@fields) (declare (ignorable ,@vars)) ,body)) nil)))))))

  (defun gpuxlf-slots (code-words)
    "the slots of a translator's state that the walk and the blocks use (CODE-WORDS words)"
    `(;; each word: its instruction, the stack it is reached with (node + 1, 0 not yet), seen,
      ;; a block starts there, its block, how it ends its block (with its target, its condition,
      ;; the effect, a BRX's targets and how far back its register was followed)
      ,(gpuxl-arr-slot 'i-op :s32 code-words) ,(gpuxl-arr-slot 'i-stack :u32 code-words)
      ,(gpuxl-arr-slot 'i-seen :u8 code-words) ,(gpuxl-arr-slot 'i-lead :u8 code-words)
      ,(gpuxl-arr-slot 'i-block :u32 code-words) ,(gpuxl-arr-slot 'i-term :u8 code-words)
      ,(gpuxl-arr-slot 'i-a :u32 code-words) ,(gpuxl-arr-slot 'i-c :s8 code-words)
      ,(gpuxl-arr-slot 'i-eff :u8 code-words) ,(gpuxl-arr-slot 'i-vals :u32 code-words)
      ,(gpuxl-arr-slot 'i-nvals :u32 code-words) ,(gpuxl-arr-slot 'i-from :u32 code-words)
      ,(gpuxl-arr-slot 'vals :u32 +xlf-values+) ,(gpuxl-arr-slot 'rvals :u32 +xlf-values+) (nvals 0 :type u32)
      ;; the static stack's nodes (node 0: no token)
      ,(gpuxl-arr-slot 'st-parent :u32 +xlf-nodes+) ,(gpuxl-arr-slot 'st-kind :u32 +xlf-nodes+)
      ,(gpuxl-arr-slot 'st-target :u32 +xlf-nodes+) ,(gpuxl-arr-slot 'st-depth :u32 +xlf-nodes+)
      (nst 0 :type u32) (cur 0 :type u32)
      ,(gpuxl-arr-slot 'work :u32 code-words) (nwork 0 :type u32)
      ;; the blocks: each one's first and last word
      ,(gpuxl-arr-slot 'b-start :u32 +scfg-blocks+) ,(gpuxl-arr-slot 'b-end :u32 +scfg-blocks+)
      (nblocks 0 :type u32) (exitb 0 :type u32)
      (dynamic 0 :type u8) (restart 0 :type u8)
      ;; the instruction's summary (NAME-INFO)
      (fl-kind 0 :type u8) (fl-trap 0 :type u8) (fl-bc 0 :type s8) (fl-treg 0 :type s32)
      (fl-pc 0 :type s8) (fl-pk 0 :type u32) (fl-pt 0 :type u32) (fl-oc 0 :type s8) (fl-ok 0 :type u32)
      (fl-ec 0 :type s8) (fl-dc 0 :type s8)))

  (defun gpuxlf-forms (name isa host tilings arrays skip decode bytes gzero &key const-read guard)
    "-> (values forms flow): the functions of the translator NAME that read its flow (the summaries, the
     static stack, BRX, the walk, the blocks; see the header), and the indexes of its flow instructions"
    (let* ((ctrl (find-control isa nil)) (npc (and ctrl 'npc)) (end (gpuxl-end-slot isa))
           (stack (core::find-stack isa nil)) (size (if stack (eval (getf stack :size)) 0))
           (arr-words (loop for d in arrays collect (cons (car d) (or (getf (cdr d) :bank-words) 16384))))
           (ge (when (and const-read guard)
                 (let* ((*field-widths* `((word . ,(* 8 bytes)) (pc . 64))) (*pure-fns* (guest-readers isa))
                        (gf (let ((core::*isa-context* isa)) (canon `(,guard word)))))
                   (simp (guest-state-view isa (cdr (assoc 'result (symexec (list `(setq result ,gf))))))))))
           (gpred-form (if ge (dtree-guard-pred-form ge '(word)) 0))
           (gpred-slot (and ge (dtree-guard-pred-slot ge)))
           (info nil) (conds nil) (targets nil) (gprs nil) (flows nil) (pbounds nil) (psafe nil) (flow nil) (refused nil))
      (declare (ignorable npc))
      (dolist (x tilings)
        (let* ((insn (find-insn isa (car x))) (summary (guest-flow isa insn))
               (kind (xlf-flow-p summary (cdr x) 'npc end)))
          (cond ((eq kind :refused) (push (insn-index insn) refused) (push (insn-index insn) flow))
                (kind (destructuring-bind (i c tg) (xlf-flow-clauses name isa host insn summary arrays)
                        (push i info) (push c conds) (when tg (push tg targets)))
                      (push (insn-index insn) flow))
                ((cdr x)
                 (push (xlf-gpr-clause name insn (cdr x)) gprs)
                 (when const-read
                   (let ((fc (xlf-gpr-flow-clause insn arr-words)))
                     (when fc (push fc flows)))
                   (multiple-value-bind (pb safe) (xlf-pred-bound-clause insn gpred-slot)
                     (cond (pb (push pb pbounds)) (safe (push (insn-index insn) psafe)))))))))
      (values
       (xlf-rename
        name        `((defun xl-info (x index word pc)
            "INDEX's summary into the FL- slots: FL-KIND 0 data, 1 flow, 2 flow that is refused"
            (declare (type xl-xl x) (type s32 index) (type (unsigned-byte ,(* 8 bytes)) word) (type u64 pc) (ignorable word pc))
            (setf (xl-fl-kind x) 0 (xl-fl-trap x) 0 (xl-fl-bc x) 0 (xl-fl-treg x) -1 (xl-fl-pc x) 0 (xl-fl-pk x) 0
                  (xl-fl-pt x) 0 (xl-fl-oc x) 0 (xl-fl-ok x) 0 (xl-fl-ec x) 0 (xl-fl-dc x) 0)
            (case index
              ,@(reverse info)
              ,@(and refused `((,refused (setf (xl-fl-kind x) 2))))
              (otherwise nil))
            nil)

          (defun xl-target (index word pc regval)
            "INDEX's branch target (a byte address) where its register is REGVAL"
            (declare (type s32 index) (type (unsigned-byte ,(* 8 bytes)) word) (type u64 pc) (type u32 regval)
                     (ignorable word pc regval))
            (case index ,@(reverse targets) (otherwise #xFFFFFFFF)))

          (defun xl-cond-emit (x index word pc eff)
            "the id of INDEX's condition of effect EFF (+XLE-BRANCH+ ...), a uint, read at run time"
            (declare (type xl-xl x) (type s32 index) (type (unsigned-byte ,(* 8 bytes)) word) (type u64 pc) (type u8 eff)
                     (ignorable word pc eff))
            (let (,@(gpuxl-bindings name))
              (declare ,@(gpuxl-hook :declare) (ignorable ,@(gpuxl-hook :bound)))
              (case index ,@(reverse conds) (otherwise (xl-fail x ,+gpuxl-why-plan+)))))

          (defun xl-gpr-write (index word pc r)
            "the value data instruction INDEX writes to register R where the fields
             decide it; -1 one read at run time, -2 no write of R"
            (declare (type s32 index) (type (unsigned-byte ,(* 8 bytes)) word) (type u64 pc) (type u32 r) (ignorable word pc r))
            (case index ,@(reverse gprs) (otherwise -1)))

          ,@(when const-read
              `((defun xl-gpr-flow (insn-index word r)
                  "packed 64-bit register-flow descriptor for data instruction INSN-INDEX writing R (0 unknown)"
                  (declare (type s32 insn-index) (type (unsigned-byte ,(* 8 bytes)) word) (type u32 r) (ignorable word r))
                  (case insn-index ,@(reverse flows) (otherwise 0)))
                (defun xl-pred-bound (insn-index word p)
                  "packed 64-bit predicate-bound descriptor for data instruction INSN-INDEX writing flag P (fail-closed)"
                  (declare (type s32 insn-index) (type (unsigned-byte ,(* 8 bytes)) word) (type u32 p) (ignorable word p))
                  (case insn-index ,@(reverse pbounds) ,@(and psafe `((,(reverse psafe) 0))) (otherwise (dtree-pack-pwrite))))))

          (defun xl-combine (g c)
            "a condition C under the guard G (each 1, 0, -1 at run time, -2 no plan)"
            (declare (type s64 g c))
            (cond ((or (= g -2) (= c -2)) -2)
                  ((or (= g 0) (= c 0)) 0)
                  ((and (= g 1) (= c 1)) 1)
                  (t -1)))

          (defun xl-index (addr n)
            "the word at byte address ADDR, or +XLF-NONE+ out of words 0 .. N - 1"
            (declare (type u32 addr n))
            (if (and (= (mod addr ,bytes) 0) (< (floor addr ,bytes) n)) (floor addr ,bytes) ,+xlf-none+))

          ;; ---- the static stack ----

          (defun xl-st-push (x s kind target)
            "the node of S with a token (KIND, TARGET) on top; +XLF-NONE+ past stack size, +XLF-NONE+ - 1 past nodes"
            (declare (type xl-xl x) (type u32 s kind target))
            (if (>= (aref (xl-st-depth x) s) ,size) ,+xlf-none+
                (let ((found ,+xlf-none+)) (declare (type u32 found))
                  (loop for k from 1 below (xl-nst x)
                        do (when (and (= (aref (xl-st-parent x) k) s) (= (aref (xl-st-kind x) k) kind) (= (aref (xl-st-target x) k) target))
                             (setq found k)))
                  (cond ((/= found ,+xlf-none+) found)
                        ((>= (xl-nst x) ,+xlf-nodes+) ,(- +xlf-none+ 1))
                        (t (let ((k (xl-nst x)))
                             (setf (aref (xl-st-parent x) k) s (aref (xl-st-kind x) k) kind (aref (xl-st-target x) k) target
                                   (aref (xl-st-depth x) k) (+ (aref (xl-st-depth x) s) 1) (xl-nst x) (+ k 1))
                             k))))))

          (defun xl-st-find (x s kind)
            "the node of S's nearest token of KIND, or +XLF-NONE+"
            (declare (type xl-xl x) (type u32 s kind))
            (let ((at s) (found ,+xlf-none+)) (declare (type u32 at found))
              (loop (when (or (= at 0) (/= found ,+xlf-none+)) (return))
                    (if (= (aref (xl-st-kind x) at) kind) (setq found at) (setq at (aref (xl-st-parent x) at))))
              found))

          (defun xl-enqueue (x i s)
            "word I is reached with stack S: a block starts there, and the walk goes there once"
            (declare (type xl-xl x) (type u32 i s))
            (setf (aref (xl-i-lead x) i) (logior (aref (xl-i-lead x) i) 2))
            (let ((have (aref (xl-i-stack x) i)))
              (cond ((= have 0) (setf (aref (xl-i-stack x) i) (+ s 1) (aref (xl-work x) (xl-nwork x)) i (xl-nwork x) (+ (xl-nwork x) 1)))
                    ((/= have (+ s 1)) (setf (xl-restart x) 1))))
            nil)

          ;; ---- BRX: the register followed back ----

          (defun xl-add-target (x i rv addr n)
            "RV, a value of the register of the BRX at word I, and ADDR, the target it gives"
            (declare (type xl-xl x) (type u32 i rv addr n))
            (let ((first (aref (xl-i-vals x) i)) (have 0)) (declare (type u32 first) (type u1 have))
              (dotimes (k (aref (xl-i-nvals x) i)) (when (= (aref (xl-rvals x) (+ first k)) rv) (setq have 1)))
              (cond ((= have 1) nil)
                    ((= (xl-index addr n) ,+xlf-none+) (xl-fail x ,+gpuxl-why-brx+))
                    ((or (>= (xl-nvals x) ,+xlf-values+) (>= (aref (xl-i-nvals x) i) ,+xlf-brx-max+)) (xl-fail x ,+gpuxl-why-room+))
                    (t (setf (aref (xl-vals x) (xl-nvals x)) addr (aref (xl-rvals x) (xl-nvals x)) rv
                             (xl-nvals x) (+ (xl-nvals x) 1) (aref (xl-i-nvals x) i) (+ (aref (xl-i-nvals x) i) 1))))
              nil))

          (defun xl-track (x i index word pc n)
            "the targets of the BRX at word I (INDEX, WORD at PC): its register's values (see the header)"
            (declare (type xl-xl x) (type u32 i n) (type s32 index) (type (unsigned-byte ,(* 8 bytes)) word) (type u64 pc))
            (let ((r (xl-fl-treg x)) (j i) (known 0) (stop 0)
                  (have-cb 0) (cb-bank 0) (cb-base 0) (cb-sh 0))
              (declare (type s32 r) (type u32 j cb-bank cb-base cb-sh) (type u1 known stop have-cb)
                       (ignorable have-cb cb-bank cb-base cb-sh))
              (setf (aref (xl-i-vals x) i) (xl-nvals x) (aref (xl-i-nvals x) i) 0)
              (cond ((< r 0) (setq stop 1))
                    ,@(and gzero `(((= r ,gzero) (xl-add-target x i 0 (xl-target index word pc 0) n) (setq known 1)))))
              (loop
                (when (or (= known 1) (= stop 1) (= j 0) (/= (xl-why x) 0)) (return))
                (setq j (- j 1))
                (let ((pcj (* j ,bytes)))
                  (declare (type u64 pcj))
                  (when ,(if skip `(/= (,skip pcj 0) 1) t)
                    (let* ((w (aref (xl-code x) j)) (op (,decode w)))
                      (declare (type (unsigned-byte ,(* 8 bytes)) w) (type s32 op))
                      (if (< op 0)
                          (setq stop 1)
                          (progn
                            (xl-info x op w pcj)
                            (cond ((= (xl-fl-kind x) 2) (setq stop 1))
                                  ((= (xl-fl-kind x) 1)
                                   (let ((end-flow (or (/= (xl-fl-bc x) 0) (/= (xl-fl-oc x) 0) (/= (xl-fl-ec x) 0))))
                                     ,@(when const-read
                                         `((when (and (= have-cb 1) (= (xl-fl-bc x) 1) (= (xl-fl-oc x) 0) (= (xl-fl-ec x) 0) (= (xl-fl-pc x) 0))
                                             (let ((gp (let ((word w)) (declare (ignorable word)) ,gpred-form))) (declare (type u32 gp))
                                               (when (= (dtree-gpred-ok gp) 1)
                                                 (let ((gp-idx (dtree-gpred-idx gp)) (gp-pol (dtree-gpred-neg gp)) (k j) (pstop 0))
                                                   (declare (type u32 gp-idx gp-pol k) (type u1 pstop))
                                                   (loop (when (or (= known 1) (= pstop 1) (= k 0) (/= (xl-why x) 0)) (return))
                                                     (setq k (- k 1))
                                                     (let ((pck (* k ,bytes))) (declare (type u64 pck))
                                                       (when ,(if skip `(/= (,skip pck 0) 1) t)
                                                         (let* ((wk (aref (xl-code x) k)) (opk (,decode wk))) (declare (type (unsigned-byte ,(* 8 bytes)) wk) (type s32 opk))
                                                           (if (< opk 0) (setq pstop 1)
                                                               (progn (xl-info x opk wk pck)
                                                                 (cond ((or (= (xl-fl-kind x) 2)
                                                                            (and (= (xl-fl-kind x) 1) (or (/= (xl-fl-bc x) 0) (/= (xl-fl-oc x) 0) (/= (xl-fl-ec x) 0))))
                                                                        (setq pstop 1))
                                                                       ((= (xl-fl-kind x) 1) nil)
                                                                       ((/= (xl-gpr-write opk wk pck (wrap 32 r)) -2) (setq pstop 1))
                                                                       (t (let ((pb (xl-pred-bound opk wk gp-idx))) (declare (type u64 pb))
                                                                            (when (/= pb 0)
                                                                              (if (and (= (xl-guard-static wk) 1) (= (dtree-flow-tag pb) 4)
                                                                                       (= (dtree-pbound-ra pb) (wrap 32 r)) (= (dtree-pbound-pol pb) gp-pol)
                                                                                       (< (dtree-pbound-max pb) ,+xlf-brx-max+))
                                                                                  (progn
                                                                                    (dotimes (tk (+ (dtree-pbound-max pb) 1))
                                                                                      (when (= (xl-why x) 0)
                                                                                        (let* ((boff (wrap 32 (+ cb-base (wrap 32 (ash tk cb-sh)))))
                                                                                               (cw (if (= (logand boff 3) 0) (,const-read (xl-stage x) cb-bank (ash boff -2)) #xFFFFFFFFFFFFFFFF)))
                                                                                          (declare (type u32 boff) (type u64 cw))
                                                                                          (if (> cw #xFFFFFFFF) (xl-fail x ,+gpuxl-why-brx+)
                                                                                              (let ((rv (ldb (byte 32 0) cw))) (declare (type u32 rv))
                                                                                                (xl-add-target x i rv (xl-target index word pc rv) n))))))
                                                                                    (setq known (if (= (xl-why x) 0) 1 0) j k))
                                                                                  (setq pstop 1))))))))))))))))))
                                     (when end-flow (setq stop 1))))
                                  (t (let ((v (xl-gpr-write op w pcj (wrap 32 r))) (g (xl-guard-static w)))
                                       (declare (type s64 v g))
                                       (cond ((or (= v -2) (= g 0)) nil)
                                             ((and (>= v 0) (= have-cb 0) (/= g -2))
                                              (xl-add-target x i (wrap 32 v) (xl-target index word pc (wrap 32 v)) n)
                                              (when (= g 1) (setq known 1)))
                                             ,@(when const-read
                                                 `(((and (>= v 0) (= have-cb 1) (= g 1))
                                                    (let* ((boff (wrap 32 (+ cb-base (wrap 32 (ash (wrap 32 v) cb-sh)))))
                                                           (cw (if (= (logand boff 3) 0) (,const-read (xl-stage x) cb-bank (ash boff -2)) #xFFFFFFFFFFFFFFFF)))
                                                      (declare (type u32 boff) (type u64 cw))
                                                      (if (> cw #xFFFFFFFF)
                                                          (setq stop 1)
                                                          (let ((rv (ldb (byte 32 0) cw)))
                                                            (declare (type u32 rv))
                                                            (xl-add-target x i rv (xl-target index word pc rv) n)
                                                            (when (= (xl-why x) 0) (setq known 1))))))
                                                   ((and (= v -1) (= g 1))
                                                    (let* ((fl (xl-gpr-flow op w (wrap 32 r))) (tag (dtree-flow-tag fl)))
                                                      (declare (type u64 fl) (type u8 tag))
                                                      (cond
                                                        ((and (= have-cb 0) (= tag 1))
                                                         (setq have-cb 1 cb-bank (dtree-flow-bank fl)
                                                               cb-base (dtree-flow-base fl) cb-sh (dtree-flow-cshift fl)
                                                               r (dtree-flow-ra fl)))
                                                        ((and (= tag 2) (or (= have-cb 1) (and (= (dtree-flow-sh fl) 0) (= (dtree-flow-add fl) 0))))
                                                         (let ((sh (dtree-flow-sh fl)) (add (dtree-flow-add fl)))
                                                           (declare (type u32 sh add))
                                                           (if (>= (+ cb-sh sh) 32)
                                                               (setq stop 1)
                                                               (setq cb-base (wrap 32 (+ cb-base (wrap 32 (ash add cb-sh))))
                                                                     cb-sh (+ cb-sh sh) r (dtree-flow-ra fl)))))
                                                        ((and (= have-cb 1) (= tag 3))
                                                         (let ((bmax (dtree-flow-bound fl))) (declare (type u32 bmax))
                                                           (if (>= bmax ,+xlf-brx-max+) (setq stop 1)
                                                               (progn
                                                                 (dotimes (tk (+ bmax 1))
                                                                   (when (= (xl-why x) 0)
                                                                     (let* ((boff (wrap 32 (+ cb-base (wrap 32 (ash tk cb-sh)))))
                                                                            (cw (if (= (logand boff 3) 0) (,const-read (xl-stage x) cb-bank (ash boff -2)) #xFFFFFFFFFFFFFFFF)))
                                                                       (declare (type u32 boff) (type u64 cw))
                                                                       (if (> cw #xFFFFFFFF) (xl-fail x ,+gpuxl-why-brx+)
                                                                           (let ((rv (ldb (byte 32 0) cw))) (declare (type u32 rv))
                                                                             (xl-add-target x i rv (xl-target index word pc rv) n))))))
                                                                 (when (= (xl-why x) 0) (setq known 1))))))
                                                        (t (setq stop 1)))
                                                      ,@(and gzero
                                                             `((when (and (= have-cb 1) (= known 0) (= stop 0) (= r ,gzero))
                                                                 (let ((cw (if (= (logand cb-base 3) 0) (,const-read (xl-stage x) cb-bank (ash cb-base -2)) #xFFFFFFFFFFFFFFFF)))
                                                                   (declare (type u64 cw))
                                                                   (if (> cw #xFFFFFFFF)
                                                                       (setq stop 1)
                                                                       (let ((rv (ldb (byte 32 0) cw)))
                                                                         (declare (type u32 rv))
                                                                         (xl-add-target x i rv (xl-target index word pc rv) n)
                                                                         (when (= (xl-why x) 0) (setq known 1))))))))))))
                                             (t (setq stop 1))))))))))))
              (setf (aref (xl-i-from x) i) j)
              (when (= known 0) (xl-fail x ,+gpuxl-why-brx+))
              nil))

          ;; ---- the walk ----

          (defun xl-step (x i s index word pc n)
            "flow instruction INDEX at word I with stack S: its successors -> 1 when it
             runs on into word I + 1 (XL-CUR the stack there)"
            (declare (type xl-xl x) (type u32 i s n) (type s32 index) (type (unsigned-byte ,(* 8 bytes)) word) (type u64 pc))
            (let* ((g (xl-guard-static word))
                   (pc-c (xl-combine g (xl-fl-pc x))) (oc (xl-combine g (xl-fl-oc x)))
                   (bc (xl-combine g (xl-fl-bc x))) (ec (xl-combine g (xl-fl-ec x))) (dc (xl-combine g (xl-fl-dc x)))
                   (dyn (xl-dynamic x)) (cur s) (falls 1))
              (declare (type s64 g pc-c oc bc ec dc) (type u8 dyn) (type u32 cur) (type u1 falls))
              (setf (xl-cur x) s)
              (cond ((= g -2) (xl-fail x ,+gpuxl-why-plan+) 0)
                    ((= g 0) 1)
                    ((= (xl-fl-trap x) 1) (xl-fail x ,+gpuxl-why-trap+) 0)
                    ((or (= pc-c -2) (= oc -2) (= bc -2) (= ec -2) (= dc -2)) (xl-fail x ,+gpuxl-why-plan+) 0)
                    (t
                     ;; a push: a token on the stack, or (dynamic) its target a block
                     (unless (= pc-c 0)
                       (let ((tg (xl-index (xl-fl-pt x) n)))
                         (declare (type u32 tg))
                         (cond ((= tg ,+xlf-none+) (xl-fail x ,+gpuxl-why-flow+))
                               ((= dyn 1) (xl-enqueue x tg 0))
                               ((= pc-c -1) (setf (xl-restart x) 1))
                               (t (let ((ns (xl-st-push x cur (xl-fl-pk x) tg)))
                                    (declare (type u32 ns))
                                    (cond ((= ns ,+xlf-none+) (xl-fail x ,+gpuxl-why-crs+))
                                          ((= ns ,(- +xlf-none+ 1)) (xl-fail x ,+gpuxl-why-room+))
                                          (t (setq cur ns))))))))
                     ;; a pop: to its token's target (static), or the stack's at run time
                     (unless (= oc 0)
                       (if (= dyn 1)
                           (progn
                             (setf (aref (xl-i-c x) i) oc (aref (xl-i-eff x) i) ,+xle-pop+
                                   (aref (xl-i-term x) i) ,+xlt-pop+ (aref (xl-i-a x) i) (xl-fl-ok x))
                             (setq ec 0))
                           (let ((tk (xl-st-find x cur (xl-fl-ok x))))
                             (declare (type u32 tk))
                             (cond ((/= tk ,+xlf-none+)
                                    (xl-enqueue x (aref (xl-st-target x) tk) (aref (xl-st-parent x) tk))
                                    (setf (aref (xl-i-c x) i) oc (aref (xl-i-eff x) i) ,+xle-pop+
                                          (aref (xl-i-term x) i) (if (= oc 1) ,+xlt-goto+ ,+xlt-cond+)
                                          (aref (xl-i-a x) i) (aref (xl-st-target x) tk))
                                    (setq ec 0))
                                   ((= ec 0)
                                    (xl-fail x ,+gpuxl-why-crs+)))))
                       (when (= oc 1) (setq falls 0)))
                     ;; a branch: to its target, or (a register's) the targets that its values give
                     (unless (= bc 0)
                       (setf (aref (xl-i-c x) i) bc (aref (xl-i-eff x) i) ,+xle-branch+)
                       (cond ((= (xl-fl-treg x) -1)
                              (let ((tg (xl-index (xl-target index word pc 0) n)))
                                (declare (type u32 tg))
                                (if (= tg ,+xlf-none+)
                                    (xl-fail x ,+gpuxl-why-flow+)
                                    (progn (xl-enqueue x tg cur)
                                           (setf (aref (xl-i-term x) i) (if (= bc 1) ,+xlt-goto+ ,+xlt-cond+)
                                                 (aref (xl-i-a x) i) tg)))))
                             ((= (xl-fl-treg x) -2)
                              (xl-fail x ,+gpuxl-why-flow+))
                             (t
                              (xl-track x i index word pc n)
                              (let ((first (aref (xl-i-vals x) i)))
                                (declare (type u32 first))
                                (dotimes (k (aref (xl-i-nvals x) i))
                                  (xl-enqueue x (xl-index (aref (xl-vals x) (+ first k)) n) cur)))
                              (setf (aref (xl-i-term x) i) ,+xlt-switch+)))
                       (when (= bc 1) (setq falls 0)))
                     ;; an end
                     (unless (= ec 0)
                       (setf (aref (xl-i-c x) i) ec (aref (xl-i-eff x) i) ,+xle-end+
                             (aref (xl-i-term x) i) (if (= ec 1) ,+xlt-exit+ ,+xlt-cexit+))
                       (when (= ec 1) (setq falls 0)))
                     ;; a block starts after a branch that may not be taken
                     (when (and (= falls 1) (/= (aref (xl-i-term x) i) ,+xlt-none+) (< (+ i 1) n))
                       (setf (aref (xl-i-lead x) (+ i 1)) (logior (aref (xl-i-lead x) (+ i 1)) 1)))
                     (setf (xl-cur x) cur)
                     falls))))

          (defun xl-discover (x n entry)
            "the words that run from ENTRY, each with its stack (see the header)"
            (declare (type xl-xl x) (type u32 n entry))
            (dotimes (i n)
              (setf (aref (xl-i-seen x) i) 0 (aref (xl-i-stack x) i) 0 (aref (xl-i-term x) i) 0
                    (aref (xl-i-lead x) i) 0 (aref (xl-i-nvals x) i) 0 (aref (xl-i-op x) i) -1))
            (setf (xl-nst x) 1 (aref (xl-st-depth x) 0) 0 (aref (xl-st-parent x) 0) 0 (xl-nvals x) 0 (xl-nwork x) 0
                  (xl-restart x) 0)
            (if (>= entry n)
                (xl-fail x ,+gpuxl-why-open+)
                (xl-enqueue x entry 0))
            (loop
              (when (or (= (xl-nwork x) 0) (/= (xl-why x) 0) (= (xl-restart x) 1)) (return))
              (setf (xl-nwork x) (- (xl-nwork x) 1))
              (let* ((i (aref (xl-work x) (xl-nwork x))) (s (- (aref (xl-i-stack x) i) 1)) (go 1))
                (declare (type u32 i s) (type u1 go))
                (loop
                  (when (or (= go 0) (/= (xl-why x) 0) (= (xl-restart x) 1)) (return))
                  (setf (aref (xl-i-seen x) i) 1)
                  (let ((pc (* i ,bytes)) (next 1))
                    (declare (type u64 pc) (type u1 next))
                    (setf (xl-pc x) i (xl-op x) -1)
                    (when ,(if skip `(/= (,skip pc 0) 1) t)
                      (let* ((word (aref (xl-code x) i)) (index (,decode word)))
                        (declare (type (unsigned-byte ,(* 8 bytes)) word) (type s32 index))
                        (setf (xl-op x) index (aref (xl-i-op x) i) index)
                        (if (< index 0)
                            (progn (xl-fail x ,+gpuxl-why-encoding+) (setq next 0))
                            (progn
                              (xl-info x index word pc)
                              (cond ((= (xl-fl-kind x) 0) nil)
                                    ((= (xl-fl-kind x) 2) (xl-fail x ,+gpuxl-why-flow+) (setq next 0))
                                    (t (setq next (xl-step x i s index word pc n) s (xl-cur x))))))))
                    (cond ((or (= next 0) (/= (xl-why x) 0)) (setq go 0))
                          ((>= (+ i 1) n) (xl-fail x ,+gpuxl-why-open+) (setq go 0))
                          (t (let ((have (aref (xl-i-stack x) (+ i 1))))
                               (cond ((= have 0) (setf (aref (xl-i-stack x) (+ i 1)) (+ s 1)) (setq i (+ i 1)))
                                     ((= have (+ s 1)) (setq go 0))
                                     (t (setf (xl-restart x) 1) (setq go 0))))))))))
            nil)

          ;; ---- the blocks ----
          (defun xl-number-blocks (x n entry)
            "the blocks of the words seen, numbered from ENTRY's (0): each one's first and last word
             (XL-B-START, XL-B-END) and each word's block (XL-I-BLOCK); XL-EXITB, after them, is the block with
             no code that ends the program (the target of an EXIT under a condition), XL-NBLOCKS counts it"
            (declare (type xl-xl x) (type u32 n entry))
            (let ((nb 1))
              (declare (type u32 nb))
              ;; a BRX's register was followed back to a write: no external jump into its block in between
              (dotimes (i n)
                (when (and (= (aref (xl-i-seen x) i) 1) (= (aref (xl-i-term x) i) ,+xlt-switch+))
                  (loop for k from (+ (aref (xl-i-from x) i) 1) to i
                        do (when (/= (logand (aref (xl-i-lead x) k) 2) 0) (xl-fail x ,+gpuxl-why-brx+)))))
              (setf (aref (xl-i-lead x) entry) (logior (aref (xl-i-lead x) entry) 2) (aref (xl-i-block x) entry) 0)
              (dotimes (i n)
                (when (and (/= (aref (xl-i-lead x) i) 0) (= (aref (xl-i-seen x) i) 1) (/= i entry))
                  (if (>= nb (- +scfg-blocks+ 1)) (xl-fail x ,+gpuxl-why-room+)
                      (progn (setf (aref (xl-i-block x) i) nb) (setq nb (+ nb 1))))))
              (when (= (xl-why x) 0)
                ;; each block's words: to an instruction that ends it, or to the next block
                (dotimes (i n)
                  (when (and (/= (aref (xl-i-lead x) i) 0) (= (aref (xl-i-seen x) i) 1))
                    (let ((b (aref (xl-i-block x) i)) (j i)) (declare (type u32 b j))
                      (loop (when (or (/= (aref (xl-i-term x) j) ,+xlt-none+) (>= (+ j 1) n)
                                      (= (aref (xl-i-seen x) (+ j 1)) 0) (/= (aref (xl-i-lead x) (+ j 1)) 0))
                              (return))
                            (setq j (+ j 1)))
                      (setf (aref (xl-b-start x) b) i (aref (xl-b-end x) b) j)
                      (dotimes (k (+ (- j i) 1)) (setf (aref (xl-i-block x) (+ i k)) b)))))
                (setf (xl-nblocks x) (+ nb 1) (xl-exitb x) nb))
              nil))

          (defun xl-other (x e)
            "A value of the BRX register at word E that none of its targets has (fallthrough case)."
            (declare (type xl-xl x) (type u32 e))
            (let ((v 0) (first (aref (xl-i-vals x) e)) (clash 1))
              (declare (type u32 v first) (type u1 clash))
              (loop
                (when (= clash 0) (return))
                (setq clash 0)
                (dotimes (k (aref (xl-i-nvals x) e))
                  (when (= (aref (xl-rvals x) (+ first k)) v) (setq clash 1)))
                (when (= clash 1) (setq v (+ v 1))))
              v))))
       flow)))

  (defun gpuxlf-raw-cond-form (eff-expr &optional (name nil))
    "Form selecting the raw summary condition slot for effect EFF-EXPR (in XL- space when NAME is nil)."
    (flet ((s (suffix) (if name (gpuxl-sym name suffix) (intern (concatenate 'string "XL-" suffix) :isel))))
      `(case ,eff-expr
         (,+xle-branch+ (,(s "FL-BC") x))
         (,+xle-pop+ (,(s "FL-OC") x))
         (otherwise (,(s "FL-EC") x)))))

  (defun gpuxlf-discard-form (bytes disc-k harness-form one-form)
    "Shared XL-DISCARD form (in XL- space) for SPIR-V and DXIL backends."
    `(defun xl-discard (x index word pc)
       (declare (type xl-xl x) (type s32 index) (type (unsigned-byte ,(* 8 bytes)) word) (type u64 pc))
       (let ((c (xl-combine (xl-guard-static word) (xl-fl-dc x))))
         (declare (type s64 c) (ignorable c))
         ,(if disc-k
              `(cond ((= c 0) nil)
                     ((and (= ,harness-form 0) (/= (xl-stage x) (gfx-code shade-stage fragment)))
                      (xl-fail x ,+gpuxl-why-flow+))
                     ((= c 1) (xl-slot-store x ,disc-k ,one-form))
                     (t (xl-slot-store x ,disc-k
                                       (xl-select x (xl-cond-id x index word pc ,+xle-discard+ (xl-fl-dc x))
                                                  ,one-form (xl-slot-load x ,disc-k)))))
              `(xl-fail x ,+gpuxl-why-flow+))
         nil)))

  (defun gpuxlf-dyn-stack-forms (size &key dry-p bindings decls dvar ld st c32 c1 cmp-eq cmp-ult band bor add1 sel)
    "Shared XL-DYN-PUSH and XL-DYN-POP forms (in XL- space) parameterized by backend IR emission builders."
    `((defun xl-dyn-push (x c kind target)
        (declare (type xl-xl x) (type u32 c kind target))
        ,@(when dry-p '((when (= (xl-dry x) 1) (return-from xl-dyn-push nil))))
        (let* (,@bindings (d ,(funcall ld '(xl-depth x))))
          (declare ,@decls (type u32 d))
          (dotimes (k ,size)
            (let* ((at ,(funcall cmp-eq 'd (funcall c32 'k)))
                   (hit (if (= c 0) at ,(funcall band 'at 'c))))
              (declare (type u32 at hit))
              (let ((kptr ,(funcall dvar 'k 0)))
                (declare (type u32 kptr))
                ,(funcall st 'kptr (funcall sel 'hit (funcall c32 'kind) (funcall ld 'kptr))))
              (let ((tptr ,(funcall dvar 'k 1)))
                (declare (type u32 tptr))
                ,(funcall st 'tptr (funcall sel 'hit (funcall c32 'target) (funcall ld 'tptr))))))
          (let* ((room ,(funcall cmp-ult 'd (funcall c32 size)))
                 (ok (if (= c 0) room ,(funcall band 'room 'c))))
            ,(funcall st '(xl-depth x) (funcall sel 'ok (funcall add1 'd) 'd)))
          nil))
      (defun xl-dyn-pop (x c kind next)
        (declare (type xl-xl x) (type u32 c kind next))
        ,@(when dry-p '((when (= (xl-dry x) 1) (return-from xl-dyn-pop 0))))
        (let* (,@bindings
               (d ,(funcall ld '(xl-depth x))) (at d)
               (found ,(funcall c1 0)) (tg ,(funcall c32 '(xl-exitb x))))
          (declare ,@decls (type u32 d at found tg))
          (dotimes (k ,size)
            (let* ((below ,(funcall cmp-ult (funcall c32 'k) 'd))
                   (same ,(funcall cmp-eq (funcall ld (funcall dvar 'k 0)) (funcall c32 'kind)))
                   (hit ,(funcall band 'below 'same)))
              (declare (type u32 below same hit))
              (setq at ,(funcall sel 'hit (funcall c32 'k) 'at)
                    tg ,(funcall sel 'hit (funcall ld (funcall dvar 'k 1)) 'tg)
                    found ,(funcall bor 'found 'hit))))
          (let ((upd (if (= c 0) found ,(funcall band 'found 'c))))
            ,(funcall st '(xl-depth x) (funcall sel 'upd 'at 'd)))
          (if (= c 0) tg ,(funcall sel 'c 'tg (funcall c32 'next)))))))

  (defun gpuxlf-block-body-forms (bytes skip other-const &key on-exit tail)
    "Shared block instruction loop and terminator condition/switch setup (in XL- space)."
    `((loop for i from (aref (xl-b-start x) b) to e
            do (let ((pc (* i ,bytes)))
                 (declare (type u64 pc))
                 (setf (xl-pc x) i (xl-op x) (aref (xl-i-op x) i))
                 (when ,(if skip `(/= (,skip pc 0) 1) t)
                   (let ((word (aref (xl-code x) i)) (index (aref (xl-i-op x) i)))
                     (declare (type (unsigned-byte ,(* 8 bytes)) word) (type s32 index))
                     (xl-info x index word pc)
                     (if (= (xl-fl-kind x) 0)
                         (xl-insn x index word pc)
                         (progn
                           (when (and (= (aref (xl-i-term x) i) ,+xlt-none+) (/= (xl-fl-dc x) 0))
                             (xl-discard x index word pc))
                           (let ((c (xl-combine (xl-guard-static word) (xl-fl-pc x))))
                             (declare (type s64 c))
                             (when (and (= (xl-dynamic x) 1) (/= c 0))
                               (xl-dyn-push x (if (= c 1) 0 (xl-cond-id x index word pc ,+xle-push+ (xl-fl-pc x)))
                                            (xl-fl-pk x)
                                            (aref (xl-i-block x) (xl-index (xl-fl-pt x) n)))))))))))
      (let ((tm (aref (xl-i-term x) e)) (pc (* e ,bytes)) (word (aref (xl-code x) e))
            (index (aref (xl-i-op x) e))
            ,@(when tail '((next (if (< (+ e 1) n) (aref (xl-i-block x) (+ e 1)) (xl-exitb x))))))
        (declare (type u8 tm) (type u64 pc) (type (unsigned-byte ,(* 8 bytes)) word) (type s32 index)
                 ,@(when tail '((type u32 next))))
        (unless (= tm ,+xlt-none+) (xl-info x index word pc))
        (when (and (/= tm ,+xlt-none+) (/= (xl-fl-dc x) 0)) (xl-discard x index word pc))
        (let ((raw ,(gpuxlf-raw-cond-form '(aref (xl-i-eff x) e))))
          (declare (type s64 raw))
          (cond ,@(when on-exit `(((= tm ,+xlt-exit+) ,on-exit)))
                ((or (= tm ,+xlt-cond+) (= tm ,+xlt-cexit+) (and (= tm ,+xlt-pop+) (/= (aref (xl-i-c x) e) 1)))
                 (setf (xl-cnd x) (xl-cond-id x index word pc (aref (xl-i-eff x) e) raw)))
                ((= tm ,+xlt-switch+)
                 (let ((sel (xl-gpr-load x (wrap 32 (xl-fl-treg x)))))
                   (declare (type u32 sel))
                   (unless (= (aref (xl-i-c x) e) 1)
                     (setq sel (xl-select x (xl-cond-id x index word pc ,+xle-branch+ raw) sel ,other-const)))
                   (setf (xl-sel x) sel)))
                (t nil)))
        ,@tail
        nil))))
