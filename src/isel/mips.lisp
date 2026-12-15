;;;; mips.lisp - MIPS as an isel host: tiles from any MIPS model's DEFMIPS semantics, for any guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host layer of src/isa/mips (docs/isa.md, "As a host"), written once
;;;; for every MIPS model (src/isa/mips/model.lisp): a model's tiles are made
;;;; from that model's own semantics, the ones its interpreter runs, by the
;;;; builder every DEFINSN host shares (host.lisp: INSN-TILES, INSN-LEAF-P,
;;;; INSN-TILE-COST, WIDTH-NORMAL). A pair's front-end (mipsmips.lisp) binds
;;;; them to the generic matcher (tile.lisp: *TILE-SOURCE*, *LEAF-P*,
;;;; *BIND-TARGET*). What is MIPS's own here:
;;;;
;;;;  - Exceptions. MIPS instructions raise exceptions on data (an address
;;;;    error, an overflow): (if TEST (raise ...) BODY). SYMEXEC-TRAPS
;;;;    reads such a form as BODY under the trap condition TEST: the value
;;;;    is the instruction's when no TEST holds, and the plan carries the
;;;;    conditions (a recompiler tests them and leaves for the interpreter,
;;;;    which raises). A tile whose instruction can trap (:traps) may only
;;;;    cover a guest instruction that traps on the same inputs: the pair
;;;;    offers trapping tiles only to trapping guest instructions, and
;;;;    verification checks that the host traps only where the guest does.
;;;;  - 32-bit results. A 32-bit MIPS operation reads its operands modulo
;;;;    2^32 and writes (wrap 64 (sext 32 v)) [MIPSIV] 1.4. WIDTH-TIDY writes
;;;;    every value in a normal form where wraps and sign extensions that do
;;;;    not change the bits read are gone (under (sext 32 x) or (wrap 32 x),
;;;;    only x's low 32 bits matter through + - * and the logic operations),
;;;;    and MIPS-BIND-TARGET lets a tile's register operand that the tile
;;;;    uses only modulo 2^32 take any value with the right low 32 bits: the
;;;;    subtree is covered as the 32-bit result (wrap 64 (sext 32 x)), which
;;;;    the 32-bit instructions produce.
;;;;
;;;; Not done (what a complete MIPS host needs, docs/isa.md's checklist): a
;;;; cost model (every tile costs 1 here, 2 for one that can trap, so that a
;;;; non-trapping instruction is preferred), constants in registers (lui/ori
;;;; pairs as leaves of kind :i64), the instructions that read or write
;;;; other state than GPRs and memory (HI/LO, the FPU, VU0, the 128-bit
;;;; halves: symexec reads their accessors as effects, so they are neither
;;;; tiles nor covered), a register map, emitters and the recompiler
;;;; (src/rec for a MIPS host), and the run-time encoders' use
;;;; (src/isa/mips/enc.lisp has them).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(mips-gpr-width mips-tiles mips-tile-of mips-tile-cost mips-host mips-bind-target
            mips-pair-host mips-guest-result mips-mips-image))

  ;; ---- register width and zero register from DEFREGS -----------------------------

  (defun mips-gpr-width (isa)
    "the GPR width of MIPS model ISA, derived from its DEFREGS (:gpr)"
    (or (host-gpr-width isa) 64))

  (defun mips-zero-reg (isa)
    "the hardwired zero register index of MIPS model ISA from DEFREGS (:zero), or nil"
    (let ((f (find :gpr (core::find-regs isa) :key #'core::rf-role)))
      (and f (or (core::rf-zero-reads f) (core::rf-zero f)))))

  ;; ---- operands a tile reads only modulo 2^32 ------------------------------------

  (defun mod-uses (var x &optional m)
    "the largest number of low bits of VAR that X reads (M: of X's own
     value, nil all), or nil when unbounded"
    (cond ((eq x var) (or m :all))
          ((atom x) 0)
          ((eq (car x) 'quote) 0)
          (t (flet ((sub (y n) (mod-uses var y n))
                    (maxu (a b) (if (or (eq a :all) (eq b :all)) :all (max a b))))
               (let ((r (cond ((and (member (car x) '(wrap sext bswap)) (integerp (second x)))
                               (sub (third x) (if m (min m (second x)) (second x))))
                              ((member (car x) '(+ - * logand logior logxor lognot))
                               (reduce #'maxu (mapcar (lambda (y) (sub y m)) (cdr x)) :initial-value 0))
                              ((and (eq (car x) 'ash) (integerp (third x)) (>= (third x) 0))
                               (sub (second x) m))
                              ((member (car x) '(mem-read))
                               (sub (third x) 32))
                              ((eq (car x) 'mem-write)
                               (maxu (sub (third x) 32) (sub (fourth x) (second x))))
                              (t (reduce #'maxu (mapcar (lambda (y) (sub y nil)) (cdr x)) :initial-value 0)))))
                 r)))))

  ;; ---- deriving MIPS tiles from DEFINSNs (base + zero-register aliases) ----------

  (defun mips-fold-zero (x)
    "exact algebraic identities for 0 after substituting a hardwired zero register"
    (if (or (atom x) (eq (car x) 'quote))
        x
        (let ((x (cons (car x) (mapcar #'mips-fold-zero (cdr x)))))
          (case (car x)
            (- (if (and (= (length x) 3) (eql (second x) 0)) `(- ,(third x)) x))
            ((+ logior logxor)
             (let ((args (remove 0 (cdr x))))
               (cond ((null args) 0) ((null (cdr args)) (car args)) (t (cons (car x) args)))))
            (logand (if (member 0 (cdr x)) 0 x))
            (t x)))))

  (defun mips-build-tile (isa insn &optional op fixed)
    "derive one tile from MIPS DEFINSN INSN with FIXED ((field . val) ...) assignments,
     recording :insn, :dest, :tied, :fixed, :fields, and :raw for soundness verification"
    (let* ((zreg (mips-zero-reg isa))
           (base (remove-if (lambda (a) (assoc (car a) fixed)) (guest-assumptions insn)))
           (assume (append fixed base))
           (zsub (loop for (f . v) in fixed
                       when (and zreg (eql v zreg))
                         collect (cons (list :reg f) 0))))
      (multiple-value-bind (w0 traps) (guest-writes insn assume :traps t)
        (let* ((w (latest-writes w0))
               (key (and w (result-key (first w) isa)))
               (e0 (and w (cdr (first w))))
               (e-raw (if zsub (sublis zsub e0 :test #'equal) e0))
               (e (if zsub (mips-fold-zero e-raw) e-raw))
               (traps (if zsub
                          (mapcar (lambda (tr) (mips-fold-zero (sublis zsub tr :test #'equal))) traps)
                          traps)))
          (when (and (= (length w) 1) (not (eq e :unknown)) (consp key) (not (member :unknown traps))
                     (not (reads-other-state-p e isa))
                     (notany (lambda (tr) (reads-other-state-p tr isa)) traps)
                     (result-key-p key e))
            (let* ((store (eq (car key) :effect))
                   (files (operand-files isa))
                   (body (width-normal e insn key))
                   (tr (mapcar (lambda (x) (width-normal `(b2i ,x) insn)) traps))
                   (regs (loop for f in (insn-fields insn)
                               when (and (not (assoc (first f) fixed))
                                         (or (tree-has (list :reg (first f)) body)
                                             (tree-has (list :reg (first f)) tr)))
                                 collect (first f)))
                   (fregs (loop for f in (insn-fields insn)
                                for file = (and (not (assoc (first f) fixed))
                                                (not (member (first f) regs))
                                                (find-if (lambda (fl)
                                                           (or (tree-has (list :rf fl (first f)) body)
                                                               (tree-has (list :rf fl (first f)) tr)))
                                                         files))
                                when file collect (cons (first f) file)))
                   (imms (loop for f in (insn-fields insn)
                               when (and (not (assoc (first f) fixed))
                                         (not (member (first f) regs))
                                         (not (assoc (first f) fregs))
                                         (or (tree-has (first f) body) (tree-has (first f) tr)))
                                 collect f))
                   (vars (append (mapcar (lambda (r) (cons (list :reg r) r)) regs)
                                 (mapcar (lambda (r) (cons (list :rf (cdr r) (car r)) (car r))) fregs)))
                   (dest (and (eq (car key) :reg) (second key)))
                   (tied (and dest (position dest regs)))
                   (params (append regs (mapcar #'car fregs) (mapcar #'first imms))))
              (list :op (or op (insn-name insn))
                    :rkind (cond (store :effect) ((eq (car key) :rf) (file-kind (second key) isa)) (t :i64))
                    :params params
                    :okinds (append (mapcar (lambda (r) (declare (ignore r)) :i64) regs)
                                    (mapcar (lambda (r) (file-kind (cdr r) isa)) fregs)
                                    (mapcar (lambda (f) (list :field (third f))) imms))
                    :body (sublis vars body :test #'equal)
                    :raw (sublis vars e-raw :test #'equal)
                    :traps (sublis vars tr :test #'equal)
                    :insn (insn-name insn)
                    :dest dest
                    :tied tied
                    :fixed fixed
                    :fields params)))))))

  (defun mips-trivial-alias-p (body params okinds)
    "T when a zero-register alias collapses to a constant or a single-register identity pass-through"
    (or (integerp body)
        (and (= (length params) 1) (eq (first okinds) :i64)
             (or (eq body (first params))
                 (and (consp body) (eq (car body) 'wrap) (eq (third body) (first params)))))))

  (defvar *mips-tiles* (make-hash-table :test 'eq) "a MIPS model ISA -> its derived tiles")
  (defvar *mips-tile-index* (make-hash-table :test 'eq) "a MIPS model ISA -> (op -> tile) hash table")

  (defun mips-tiles (isa)
    "all tiles of MIPS model ISA derived from its DEFINSNs: every single-result base
     instruction plus non-trivial zero-register aliases (derived from DEFREGS :zero)"
    (or (gethash isa *mips-tiles*)
        (let ((insns (isa-insn-list isa))
              (zreg (mips-zero-reg isa))
              (seen (make-hash-table :test #'equal))
              (idx (make-hash-table :test #'equal))
              (base nil)
              (aliases nil))
          (dolist (i insns)
            (let ((tl (mips-build-tile isa i)))
              (when tl
                (push tl base)
                (setf (gethash (cons (getf tl :body) (getf tl :okinds)) seen) t))))
          (setq base (nreverse base))
          (when zreg
            (dolist (tl base)
              (when (and (eq (getf tl :rkind) :i64) (null (getf tl :traps)))
                (let ((insn (find-insn isa (getf tl :insn))))
                  (loop for p in (getf tl :params) for k in (getf tl :okinds)
                        when (and (eq k :i64) (not (eq p (getf tl :dest))))
                          do (let* ((aop (intern (format nil "~A/~A~D"
                                                         (symbol-name (insn-name insn))
                                                         (symbol-name p) zreg)
                                                 (symbol-package (insn-name insn))))
                                    (atl (mips-build-tile isa insn aop (list (cons p zreg)))))
                               (when (and atl (null (getf atl :traps))
                                          (not (mips-trivial-alias-p (getf atl :body)
                                                                     (getf atl :params)
                                                                     (getf atl :okinds)))
                                          (not (gethash (cons (getf atl :body) (getf atl :okinds)) seen)))
                                 (setf (gethash (cons (getf atl :body) (getf atl :okinds)) seen) t)
                                 (push atl aliases))))))))
          (let ((all (append base (nreverse aliases))))
            (dolist (tl all) (setf (gethash (getf tl :op) idx) tl))
            (setf (gethash isa *mips-tile-index*) idx
                  (gethash isa *mips-tiles*) all)))))

  (defun mips-tile-of (isa op)
    "O(1) lookup of tile OP in MIPS model ISA"
    (mips-tiles isa)
    (gethash op (gethash isa *mips-tile-index*)))

  (defun mips-tile-cost (isa)
    "the cost of a tile of MIPS model ISA: 1, 2 for one that can trap"
    (lambda (op kind)
      (declare (ignore kind))
      (let ((tl (mips-tile-of isa op)))
        (if (and tl (getf tl :traps)) 2 1))))

  (defun mips-bind-target (tile var kind sub &optional (w 64))
    "what a tile's operand VAR of KIND bound to SUB must cover: on a 32-bit MIPS
     host, WIDTH-BIND-TARGET 32; on a 64-bit MIPS host, SUB itself when it is a
     register value or a field, (wrap 64 (sext 32 SUB)) when the tile reads VAR
     only modulo 2^32, (wrap 64 SUB) when modulo 2^64, else :reject"
    (if (= w 32)
        (funcall (width-bind-target 32) tile var kind sub)
        (cond ((not (eq kind :i64)) sub)
              ((and (consp sub) (or (eq (car sub) :reg)
                                    (and (eq (car sub) 'wrap) (eql (second sub) w))))
               sub)
              (t (let ((u (mod-uses var (getf tile :body))))
                   (cond ((and (integerp u) (<= u 32))
                          (let ((*uwidth-leaf* (lambda (x) (and (consp x) (eq (car x) :reg) w))))
                            (simp (width-tidy `(wrap ,w (sext 32 ,sub))))))
                         ((and (integerp u) (<= u w)) `(wrap ,w ,sub))
                         (t :reject)))))))

  (defun mips-host (isa)
    "the host table of MIPS model ISA: derived DEFINSN tiles, cost, and
     DEFREGS-derived GPR width bind target"
    (let ((w (mips-gpr-width isa)))
      (insn-host isa
                 :tiles (lambda () (mips-tiles isa))
                 :cost (mips-tile-cost isa)
                 :bind-target (if (= w 32)
                                  (width-bind-target 32)
                                  (lambda (tile var kind sub) (mips-bind-target tile var kind sub w))))))

  ;; ---- 32-bit guest image on 64-bit MIPS host -----------------------------------

  (defun mips-image (x)
    "a 32-bit guest's expression X (registers read as (wrap 32 (:reg r)))
     with comparisons of 32-bit values made comparisons of their 64-bit images"
    (cond ((atom x) x)
          ((eq (car x) 'quote) x)
          (t (let ((x (cons (car x) (mapcar #'mips-image (cdr x)))))
               (flet ((form-p (y op) (and (consp y) (eq (car y) op) (eql (second y) 32))))
                 (cond ((and (member (car x) '(< <= > >= = /=)) (= (length x) 3)
                             (every (lambda (y) (form-p y 'wrap)) (cdr x)))
                        (cons (car x) (mapcar (lambda (y) `(wrap 64 (sext 32 ,y))) (cdr x))))
                       ((and (member (car x) '(< <= > >= = /=)) (= (length x) 3)
                             (every (lambda (y) (form-p y 'sext)) (cdr x)))
                        (cons (car x) (mapcar (lambda (y) `(sext 64 (wrap 64 ,y))) (cdr x))))
                       (t x)))))))

  (defun image-bits-p (x)
    "is X, made of host registers holding images, an image itself: bits 63..31 all equal?"
    (cond ((and (consp x) (eq (car x) :reg)) t)
          ((and (consp x) (member (car x) '(logand logior logxor)))
           (and (some #'image-bits-p (cdr x))
                (every (lambda (y) (or (image-bits-p y) (let ((w (uwidth y))) (and w (<= w 31))))) (cdr x))))
          ((and (consp x) (eq (car x) 'lognot)) (image-bits-p (second x)))
          (t nil)))

  (defun sext-images (x)
    "X with the sign extensions of 32 bits that the images make redundant"
    (cond ((atom x) x)
          ((and (eq (car x) 'sext) (eql (second x) 32) (consp (third x)) (eq (car (third x)) :reg))
           (list 'sext 64 (third x)))
          ((and (eq (car x) 'sext) (eql (second x) 32) (image-bits-p (third x)))
           (list 'wrap 64 (sext-images (third x))))
          (t (mapcar #'sext-images x))))

  (defun mips-image-unify (pattern subject vars bindings)
    "read a tile's (sext 32 v) operand against a guest's (sext 64 (:reg r)) image"
    (if (and (eq (car pattern) 'sext) (= (length pattern) 3) (eql (second pattern) 32)
             (member (third pattern) vars)
             (consp subject) (eq (car subject) 'sext) (= (length subject) 3) (eql (second subject) 64)
             (consp (third subject)) (eq (car (third subject)) :reg))
        (unify (third pattern) (third subject) vars bindings)
        :none))

  (defun mips-pair-host (guest host)
    "the host table of MIPS GUEST on MIPS HOST, with MIPS-IMAGE-UNIFY for 32-on-64 images"
    (if (and (= (mips-xlen guest) 32) (= (mips-xlen host) 64))
        (list* :unify-hook #'mips-image-unify (mips-host host))
        (mips-host host)))

  (defun mips-to-host (guest e insn)
    "E, a value or a store of GUEST's instruction INSN, in the MIPS host's terms"
    (if (= (mips-xlen guest) 64)
        (width-normal e insn)
        (let* ((regs (loop for f in (insn-fields insn) collect (cons (list :reg (first f)) `(wrap 32 (:reg ,(first f))))))
               (x (mips-image (sublis regs e :test #'equal)))
               (x (if (and (consp x) (eq (car x) 'mem-write)) x `(sext 32 ,x))))
          (width-normal (let ((*uwidth-leaf* (guest-uwidth-leaf insn))) (sext-images (width-normal x insn))) insn))))

  (defun mips-guest-result (guest insn)
    "-> register field written (nil for a store), host-normal value, host-normal traps; nil when none"
    (multiple-value-bind (dest e traps ok) (mips-guest-raw insn)
      (when ok
        (values dest (mips-to-host guest e insn)
                (mapcar (lambda (tr) (mips-to-host guest `(b2i ,tr) insn)) traps)))))

  (defun mips-mips-image (guest host)
    "a 32-bit guest's register on a 64-bit MIPS host: sign-extended to 64 bits; else nil"
    (and (= (mips-xlen guest) 32) (= (mips-xlen host) 64)
         (lambda (x) `(wrap 64 (sext 32 ,x))))))
