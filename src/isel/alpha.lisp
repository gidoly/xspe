;;;; alpha.lisp - the Alpha as an isel host: tiles from any model's DEFALPHA semantics, for any guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host layer of src/isa/alpha (docs/isa.md, "As a host"), written
;;;; once for every Alpha model: a model's tiles are made from its own
;;;; semantics by the builder every DEFINSN host shares (host.lisp:
;;;; INSN-TILES, INSN-LEAF-P, WIDTH-NORMAL), with what is the Alpha's own:
;;;;
;;;;  - The registers R0-R31 are the GPRs (:reg n), 64 bits; R31 reads as
;;;;    zero and a write to it is dropped (core's :zero), which the
;;;;    assumptions on register fields (guest.lisp) take care of. No
;;;;    condition codes: a compare writes a register.
;;;;  - The cycle counter. Every instruction adds its cycles to PCC's low
;;;;    bits (src/isa/alpha/lat.lisp). That write is not the instruction's
;;;;    result: it falls away from a tile, and the tile says it clobbers
;;;;    PCC (:clobbers (:pcc)); a translator adds a block's guest cycles
;;;;    itself.
;;;;  - The lock flag. A store clears it when it hits the locked range
;;;;    (src/isa/alpha/int.lisp, decision I). That write falls away from
;;;;    the store's tile, which says it clobbers the lock (:clobbers
;;;;    (:lock)).
;;;;  - Traps. An integer /V instruction on a model with :precise-traps
;;;;    (ev6 and later) raises: a tile with its trap condition. Before the
;;;;    EV6 the trap is held in the shadow (state.lisp): the instruction
;;;;    writes the summary and the shadow flag, other state, and is no
;;;;    tile.
;;;;  - Floating point. F0-F31 are the ISA's second register class (DEFREGS
;;;;    :role :fpr; host.lisp): an F register numbered by a field is an
;;;;    operand or result of kind :fpr. An IEEE or VAX operation reads FPCR
;;;;    (DNZ, DYN for /D) and sets its exception bits: the tile reads the
;;;;    host's FPCR, which holds the guest's on an Alpha host (the
;;;;    maintainer chose decision M: the F file a register class of the
;;;;    generic matcher), and its write falls away as a clobber
;;;;    (:clobbers (:fpcr)); a translator keeps a live guest FPCR in the
;;;;    host's. On a model before the EV6 an FP trap is held in the shadow
;;;;    (other state): no tile there.
;;;;  - Constants. A value of the instruction's fields alone (IMPLVER's and
;;;;    AMASK's of another model, a literal) is known when it is translated:
;;;;    a register operand takes it as a leaf (ALPHA-LEAF-P), which the
;;;;    translator loads from R31 and pays for (ALPHA-LEAF-COST: LDA, LDAH
;;;;    and LDA, or the five of a 64-bit value). The pair reads the guest's
;;;;    fields as known (INSN-PAIR-TILINGS :static-fields).
;;;;
;;;; Prices: src/isa/alpha/cost.lisp (each model's repeat rate and
;;;; latency, decision J).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(alpha-insn-result alpha-host alpha-tiles alpha-tile-of alpha-gpr-width))

  (defun alpha-gpr-width (isa)
    "the bits an Alpha GPR holds, derived from DEFREGS via HOST-GPR-WIDTH"
    (or (host-gpr-width isa) 64))

  (defun alpha-zero-reg (isa role)
    "the wired-zero register number of ISA's DEFREGS file with ROLE (:gpr or :fpr), or nil"
    (let ((f (find role (core::find-regs isa) :key #'core::rf-role)))
      (and f (core::rf-zero f))))

  (defun alpha-rf-write-p (w name)
    "is W (a symexec write) a write of the Alpha register NAME: (:place (:rf NAME))?"
    (and (consp (car w)) (eq (caar w) :place) (consp (second (car w)))
         (eq (car (second (car w))) :rf)
         (string= (symbol-name (second (second (car w)))) name)
         (null (cddr (second (car w))))))

  (defun fpcr-read-p (x)
    "is X a read of FPCR or of one of its fields?"
    (and (consp x) (member (car x) '(:rf :flag)) (symbolp (second x))
         (string= (symbol-name (second x)) "FPCR")))

  (defun alpha-reads-other-p (x isa)
    "does X read state a tile does not carry: other than a GPR, an F register
     numbered by a field, and FPCR (header)?"
    (labels ((drop (y)
               (cond ((fpcr-read-p y) 0)
                     ((or (atom y) (eq (car y) 'quote)) y)
                     (t (mapcar #'drop y)))))
      (reads-other-state-p (drop x) isa)))

  (defvar *alpha-insn-results* (make-hash-table :test 'eq)
    "an instruction -> ALPHA-INSN-RESULT's values, as a list: the pair asks for an instruction's
     several times (its tile, its guest side, its clobbers)")

  (defun alpha-insn-result-assume (insn assume)
    "-> the key of INSN's one write besides PCC, LOCK and FPCR under ASSUME, its value,
     the trap conditions, and the clobbers (:pcc, :lock, :fpcr); nil otherwise"
    (multiple-value-bind (w0 traps) (guest-writes insn assume :traps t)
      (let* ((isa (insn-isa insn))
             (w1 (latest-writes w0))
             (lock (some (lambda (x) (alpha-rf-write-p x "LOCK")) w1))
             (fpcr (some (lambda (x) (alpha-rf-write-p x "FPCR")) w1))
             (w (remove-if (lambda (x) (or (alpha-rf-write-p x "PCC") (alpha-rf-write-p x "LOCK")
                                           (alpha-rf-write-p x "FPCR")))
                           w1))
             (key (and w (result-key (first w) isa))) (e (cdr (first w))))
        (when (and (= (length w) 1) (not (eq e :unknown)) (consp key) (not (member :unknown traps))
                   (not (alpha-reads-other-p e isa)) (notany (lambda (tr) (alpha-reads-other-p tr isa)) traps)
                   (result-key-p key e))
          (values key e traps (append '(:pcc) (and lock '(:lock)) (and fpcr '(:fpcr))))))))

  (defun alpha-insn-result (insn)
    "-> the key of INSN's one write besides the cycle counter's, the lock's
     and FPCR's ((:reg f), (:rf f f) or (:effect mem-write)), its value, the
     trap conditions, and the clobbers (:pcc, :lock, :fpcr); nil when it
     writes anything else or reads other state"
    (values-list (or (gethash insn *alpha-insn-results*)
                     (setf (gethash insn *alpha-insn-results*)
                           (multiple-value-list (alpha-insn-result-assume insn (guest-assumptions insn)))))))

  (defun alpha-zero-clean-1 (x)
    "one bottom-up pass of exact zero-folding identities for zero-register aliases"
    (if (or (atom x) (eq (car x) 'quote))
        x
        (let ((y (cons (car x) (mapcar #'alpha-zero-clean-1 (cdr x)))))
          (case (car y)
            (+ (let ((args (remove 0 (cdr y))))
                 (cond ((null args) 0) ((null (cdr args)) (car args)) (t (cons '+ args)))))
            (- (cond ((and (= (length y) 3) (eql (second y) 0)) `(- ,(third y)))
                     ((and (= (length y) 3) (eql (third y) 0)) (second y))
                     ((and (= (length y) 2) (eql (second y) 0)) 0)
                     (t y)))
            (* (if (member 0 (cdr y)) 0 y))
            (logand (if (member 0 (cdr y)) 0 y))
            (logior (let ((args (remove 0 (cdr y))))
                      (cond ((null args) 0) ((null (cdr args)) (car args)) (t (cons 'logior args)))))
            (logxor (let ((args (remove 0 (cdr y))))
                      (cond ((null args) 0) ((null (cdr args)) (car args)) (t (cons 'logxor args)))))
            (logandc2 (cond ((and (= (length y) 3) (eql (second y) 0)) 0)
                            ((and (= (length y) 3) (eql (third y) 0)) (second y))
                            (t y)))
            (logorc2 (cond ((and (= (length y) 3) (eql (second y) 0)) `(lognot ,(third y)))
                           ((and (= (length y) 3) (eql (third y) 0)) -1)
                           (t y)))
            (ash (cond ((eql (second y) 0) 0)
                       ((eql (third y) 0) (second y))
                       (t y)))
            ((wrap sext) (if (eql (third y) 0) 0 y))
            (t y)))))

  (defun alpha-zero-clean (x)
    "exact zero-folding identities iterated to a fixed point"
    (loop for y = x then z
          for z = (alpha-zero-clean-1 y)
          until (equal z y)
          finally (return y)))

  (defun alpha-body-closed-p (x)
    "T when X has no leftover (:reg ...) or non-FPCR (:rf ...) register reference"
    (cond ((atom x) (not (eq x :unknown)))
          ((eq (car x) 'quote) t)
          ((fpcr-read-p x) t)
          ((member (car x) '(:reg :rf :flag :slot)) nil)
          (t (every #'alpha-body-closed-p (cdr x)))))

  (defun alpha-build-tile (insn assume &key op fixed)
    "derive one Alpha tile from DEFINSN INSN under ASSUME (with optional OP name and FIXED fields),
     recording :insn, :fixed, :raw and :clobbers alongside the standard tile plist"
    (multiple-value-bind (key e0 traps0 clobbers) (alpha-insn-result-assume insn assume)
      (when key
        (let* ((store (eq (car key) :effect))
               (isa (insn-isa insn))
               (files (operand-files isa))
               (z-gpr (alpha-zero-reg isa :gpr))
               (z-fpr (alpha-zero-reg isa :fpr))
               (fname (fpr-file-name isa))
               ;; fold fixed wired-zero register fields (:zero 31 in DEFREGS) to 0 before normalization
               (zsub (loop for (f . v) in fixed
                           append (append (when (and z-gpr (= v z-gpr)) (list (cons (list :reg f) 0)))
                                          (when (and z-fpr fname (= v z-fpr)) (list (cons (list :rf fname f) 0))))))
               (e (if zsub (sublis zsub e0 :test #'equal) e0))
               (traps (if zsub (mapcar (lambda (tr) (sublis zsub tr :test #'equal)) traps0) traps0))
               (body (let ((b (width-normal e insn key)))
                       (if zsub (alpha-zero-clean b) b)))
               (tr (mapcar (lambda (x) (width-normal `(b2i ,x) insn)) traps))
               (fixed-names (mapcar #'car fixed))
               (regs (loop for f in (insn-fields insn)
                           when (and (not (member (first f) fixed-names))
                                     (or (tree-has (list :reg (first f)) body) (tree-has (list :reg (first f)) tr)))
                             collect (first f)))
               (fregs (loop for f in (insn-fields insn)
                            for file = (and (not (member (first f) fixed-names))
                                            (not (member (first f) regs))
                                            (find-if (lambda (fl) (or (tree-has (list :rf fl (first f)) body)
                                                                      (tree-has (list :rf fl (first f)) tr)))
                                                     files))
                            when file collect (cons (first f) file)))
               (imms (loop for f in (insn-fields insn)
                           when (and (not (member (first f) fixed-names))
                                     (not (member (first f) regs)) (not (assoc (first f) fregs))
                                     (or (tree-has (first f) body) (tree-has (first f) tr)))
                             collect f))
               (vars (append (mapcar (lambda (r) (cons (list :reg r) r)) regs)
                             (mapcar (lambda (r) (cons (list :rf (cdr r) (car r)) (car r))) fregs)))
               (final-body (sublis vars body :test #'equal))
               (final-raw (sublis vars e :test #'equal)))
          (when (alpha-body-closed-p final-body)
            (list :op (or op (insn-name insn))
                  :rkind (cond (store :effect) ((eq (car key) :rf) (file-kind (second key) isa)) (t :i64))
                  :params (append regs (mapcar #'car fregs) (mapcar #'first imms))
                  :okinds (append (mapcar (lambda (r) (declare (ignore r)) :i64) regs)
                                  (mapcar (lambda (r) (file-kind (cdr r) isa)) fregs)
                                  (mapcar (lambda (f) (list :field (third f))) imms))
                  :body final-body
                  :raw final-raw
                  :traps (sublis vars tr :test #'equal)
                  :insn (insn-name insn)
                  :fixed fixed
                  :clobbers clobbers))))))

  (defun alpha-tree-size (x)
    "number of AST atoms/nodes in X"
    (if (atom x) 1 (+ 1 (loop for y in x sum (alpha-tree-size y)))))

  (defun alpha-trivial-alias-p (body params okinds)
    "T when a zero-register alias collapses to a constant, a bare parameter, or a wrapped parameter"
    (declare (ignore okinds))
    (or (integerp body)
        (member body params)
        (and (consp body) (eq (car body) 'wrap) (member (third body) params))))

  (defun alpha-canon-key (tl)
    "parameter-name-independent deduplication key (body . okinds) for TL"
    (let* ((params (getf tl :params))
           (sub (loop for p in params for i from 0
                      collect (cons p (intern (format nil "P~D" i) :isel)))))
      (cons (sublis sub (getf tl :body) :test #'eq) (getf tl :okinds))))

  (defvar *alpha-tiles* (make-hash-table :test 'eq) "a model's ISA -> its tiles")
  (defvar *alpha-tile-index* (make-hash-table :test 'eq) "a model's ISA -> hash table of :op -> tile")

  (defun alpha-tiles (isa)
    "the tiles of Alpha model ISA, derived from its DEFINSNs and DEFREGS :zero register aliases"
    (or (gethash isa *alpha-tiles*)
        (let* ((m (intern (symbol-name isa) :keyword))
               (z-gpr (alpha-zero-reg isa :gpr))
               (z-fpr (alpha-zero-reg isa :fpr))
               (base nil)
               (seen (make-hash-table :test #'equal))
               (alias-best (make-hash-table :test #'equal))
               (alias-order nil))
          ;; 1. Base tiles from every DEFINSN
          (dolist (i (isa-insn-list isa))
            (let ((tl (alpha-build-tile i (guest-assumptions i))))
              (when tl
                (push tl base)
                (setf (gethash (alpha-canon-key tl) seen) t))))
          (setq base (nreverse base))
          ;; 2. Zero-register aliases derived automatically from DEFREGS :zero (R31 / F31)
          (dolist (tl base)
            (when (and (null (getf tl :traps)) (not (eq (getf tl :rkind) :effect)))
              (let* ((i (find-insn isa (getf tl :insn)))
                     (assume0 (guest-assumptions i)))
                (loop for p in (getf tl :params)
                      for k in (getf tl :okinds)
                      for z = (cond ((and (eq k :i64) z-gpr) z-gpr)
                                    ((and (eq k :fpr) z-fpr) z-fpr)
                                    (t nil))
                      when z
                        do (let* ((op (intern (format nil "~A/~A~D" (symbol-name (insn-name i)) (symbol-name p) z)
                                              :isa.alpha))
                                  (assume (cons (cons p z) (remove p assume0 :key #'car)))
                                  (atl (alpha-build-tile i assume :op op :fixed (list (cons p z)))))
                             (when (and atl (null (getf atl :traps))
                                        (getf atl :params)
                                        (not (tree-has nil (getf atl :body)))
                                        (<= (alpha-tree-size (getf atl :body)) 10)
                                        (not (alpha-trivial-alias-p (getf atl :body) (getf atl :params) (getf atl :okinds))))
                               (let ((key (alpha-canon-key atl)))
                                 (unless (gethash key seen)
                                   (let ((c (or (isa.alpha::alpha-insn-cost-units m (insn-name i)) 1))
                                         (old (gethash key alias-best)))
                                     (cond ((null old)
                                            (setf (gethash key alias-best) (cons c atl))
                                            (push key alias-order))
                                           ((< c (car old))
                                            (setf (gethash key alias-best) (cons c atl)))))))))))))
          (let* ((aliases (loop for key in (nreverse alias-order) collect (cdr (gethash key alias-best))))
                 (all (append base aliases))
                 (idx (make-hash-table :test #'equal)))
            (dolist (tl all) (setf (gethash (getf tl :op) idx) tl))
            (setf (gethash isa *alpha-tile-index*) idx
                  (gethash isa *alpha-tiles*) all)))))

  (defun alpha-tile-of (isa op)
    (alpha-tiles isa)
    (gethash op (gethash isa *alpha-tile-index*)))

  (defun alpha-tile-cost (isa)
    "a tile's price: its instruction's price on the model (src/isa/alpha/cost.lisp),
     2 more for one that can trap"
    (let ((m (intern (symbol-name isa) :keyword)))
      (lambda (op kind)
        (declare (ignore kind))
        (let* ((tl (alpha-tile-of isa op))
               (insn-op (or (and tl (getf tl :insn)) op)))
          (+ (or (isa.alpha::alpha-insn-cost-units m insn-op) 1)
             (if (and tl (getf tl :traps)) 2 0))))))

  (defun alpha-operand-value (isa)
    "operand X as an Alpha form sees it: a register its DEFREGS GPR width, a field its own"
    (let ((w (alpha-gpr-width isa)))
      (lambda (kind x)
        (cond ((member kind '(:i64 :fpr)) `(wrap ,w ,x))
              ((and (consp kind) (eq (car kind) :field)) `(wrap ,(second kind) ,x))
              (t x)))))

  (defun alpha-leaf-p (expr kind fields)
    "INSN-LEAF-P, and for a register operand a constant: a value of the
     instruction's fields alone, known when it is translated (STATIC-P under
     the pair's *FIELD-WIDTHS*), which the translator loads (header)"
    (or (insn-leaf-p expr kind fields)
        (and (eq kind :i64) (static-p expr))))

  (defun alpha-constant-range (expr)
    "-> lo, hi of the constant EXPR: over every value of the fields it reads
     (*FIELD-WIDTHS*) when they are 16 bits or fewer together, else
     CONST-RANGE's"
    (let* ((fs (remove-if-not (lambda (f) (tree-has (car f) expr)) *field-widths*))
           (bits (reduce #'+ fs :key #'cdr)))
      (if (and fs (<= bits 16))
          (let ((fn (eval `(lambda ,(mapcar #'car fs) ,expr))) (lo nil) (hi nil))
            (dotimes (k (ash 1 bits) (values lo hi))
              (let ((v (apply fn (loop with r = k for f in fs
                                       collect (prog1 (ldb (byte (cdr f) 0) r) (setq r (ash r (- (cdr f)))))))))
                (setq lo (if lo (min lo v) v) hi (if hi (max hi v) v)))))
          (const-range expr))))

  (defun alpha-leaf-cost (isa)
    "a leaf's price on model ISA: a register and an immediate field nothing;
     a constant its load from R31 by the values it can take
     (ALPHA-CONSTANT-RANGE): LDA's 16-bit displacement, LDAH and LDA for 32
     bits, else the two halves and the shift between (LDAH LDA SLL LDAH LDA)"
    (let ((m (intern (symbol-name isa) :keyword)))
      (flet ((price (op) (or (isa.alpha::alpha-insn-cost-units m (intern (symbol-name op) :isa.alpha)) 1)))
        (lambda (expr kind)
          (if (or (not (eq kind :i64)) (insn-leaf-p expr kind nil))
              0
              (multiple-value-bind (lo hi) (alpha-constant-range expr)
                (cond ((and lo (<= (- (ash 1 15)) lo) (< hi (ash 1 15))) (price 'lda))
                      ((and lo (<= (- (ash 1 31)) lo) (< hi (ash 1 31))) (+ (price 'ldah) (price 'lda)))
                      (t (+ (* 2 (+ (price 'ldah) (price 'lda))) (price 'sll.i))))))))))

  (defun alpha-host (isa)
    "the host table (tile.lisp) of Alpha model ISA: a DEFINSN host's, with
     its tiles (the cycle counter's and lock's writes apart), its constants
     (ALPHA-LEAF-P), DEFREGS-derived width/operand view, and prices"
    (insn-host isa :tiles (lambda () (alpha-tiles isa)) :cost (alpha-tile-cost isa)
                   :leaf-p #'alpha-leaf-p :leaf-cost (alpha-leaf-cost isa)
                   :operand (alpha-operand-value isa))))
