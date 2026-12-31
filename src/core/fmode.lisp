;;;; fmode.lisp - float modes: where an ISA's floating point weakens or leaves IEEE 754, declared once.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An ISA's float semantics are the primitives of float.lisp with its own rules around them (its NaNs,
;;;; flush to zero, clamping). Those rules stay in the ISA's files, where the interpreter runs them. A
;;;; float mode says the same thing once more, as data: what a solver, a cover or a prover needs to know of
;;;; the rules without reading them back from the code (the maintainer's rule: each ISA describes exactly
;;;; where it weakens or breaks IEEE semantics, and the deviations are part of its description, never a
;;;; hand case of a pair). IEEE 754 is the mode with no key. One ISA may declare several modes (A64's
;;;; FPCR, Alpha's instruction qualifiers): a mode is named, and its keys say what its controls select.
;;;;
;;;; (DEFFLOAT-MODE isa name key value ...), the keys:
;;;;
;;;;   :formats      the formats the mode computes in (:f16 :f32 :f64)
;;;;   :control      the state that selects the mode's variants: (slot (field pos width) ...), or a list of such
;;;;                 (the Allegrex VFPU's prefixes, three registers)
;;;;   :reset        that state's value under which the kit's own code runs, where the ISA is a host
;;;;                 (FLOAT-MODE-WORD sets a mode's fields in it)
;;;;   :depends      of the registers that the guest's code changes as it runs, the bits that a block's results can depend
;;;;                 on, for each of the build's modes: ((:hle (slot FIELD ...) ...) (:mle ...) (:lle ...)), a FIELD (name
;;;;                 pos width), or t for every bit but those that the hardware holds constant (DEFREGS :keep). The rest is
;;;;                 a don't-care: a block's key has none of it (modekey.lisp). isel plans what reads a mode's field of
;;;;                 these registers at each of its values, not only at the start's (EVERY-SEED-VALUE)
;;;;   :stale-at-fault  of the same registers, written as :depends is, the bits that a fault inside a block may show with an
;;;;                 older operation's value: what a later one of the block overwrites needs no computing, though a load or
;;;;                 a store stands between. Whatever reads the register itself, and the block's end, find them right
;;;;   :rounding     the modes it rounds in: a list of core's keywords (:rne :rna :rtz :rup :rdn), with
;;;;                 :field (pos width) and :codes, the keyword of each value of the field, where a
;;;;                 control selects it; or one keyword, a mode fixed (PS2 VU :rtz)
;;;;   :nan-rule     which NaN an operation on NaNs gives: :first-operand (the first NaN operand quieted),
;;;;                 :snan-first (the first signalling NaN quieted, else the first quiet NaN), :default
;;;;                 (always the default NaN), :none (no NaN: :inf-nan :clamp-max)
;;;;   :default-nan  the NaN an invalid operation gives, by format: ((:f32 . bits) (:f64 . bits));
;;;;                 :core where it is float.lisp's (FDEFAULT-NAN: sign 0, the quiet bit only)
;;;;   :dn           where a control replaces every NaN result by the default NaN: (field pos)
;;;;   :snan         how a signalling NaN operand is taken: :quieted (its quiet bit set, invalid raised)
;;;;   :daz          a subnormal operand read as a zero of its sign: nil (never), t (always), or the
;;;;                 control's field (pos) that selects it; :daz-flag, the sticky flag it sets, if any
;;;;   :ftz          a subnormal result written as a zero of its sign: nil, t or (pos); :ftz-tiny
;;;;                 :before or :after rounding (the tininess it tests)
;;;;   :tininess     :before or :after rounding, for the underflow flag
;;;;   :exceptions   the flags: (:slot slot :sticky ((flag bit) ...)) with flag one of :invalid :divzero
;;;;                 :overflow :underflow :inexact, :denormal (a denormal operand) and :nan (a NaN operand); :traps
;;;;                 nil where none is ever taken
;;;;   :inf-nan      :ieee, :clamp-max (no infinity or NaN: the largest finite value instead), or :extended (the
;;;;                 greatest exponent is one more binade of numbers, the largest of them where a result is past it)
;;;;   :denormals    :ieee or :none
;;;;   :fused        t where the mode has a fused multiply-add
;;;;   :fma-nan-order the NaN rule's operand order in a fused multiply-add A*B + C: a list of :addend,
;;;;                 :first, :second (A64: (:addend :first :second)); without it, :first :second :addend
;;;;   :fma-qnan-addend-invalid   t where a quiet NaN addend with infinity times zero gives the default NaN
;;;;
;;;; Keys a mode of one family needs and others do not:
;;;;
;;;;   :rounding-except   ((primitive . mode) ...): the operations that round otherwise (the EE FPU's quotient
;;;;                      and root, to nearest)
;;;;   :invalid-result    what an invalid operation gives where the mode has no NaN: :magnitude (the
;;;;                      operation on the operands' magnitudes, the EE's root of a negative number)
;;;;   :nan-rule          also :last-operand (the last NaN operand's: the Alpha's Fb before Fa)
;;;;   :snan              also :trap (an invalid operation trap, the Alpha without /S)
;;;;   :daz-otherwise     what a denormal operand is where :daz does not hold (:trap: the Alpha)
;;;;   :ftz-sign          :positive where a flushed result is +0 whatever its sign (the Alpha's true zero)
;;;;   :zero              :positive where every zero result is +0, an exact one too (the SPU's singles)
;;;;   :underflow, :inexact   :trap or :zero / nil: what those exceptions do in the mode (Alpha's /U, /I)
;;;;   :exceptions        also :last (the flags of the last operation, beside the sticky ones: FCR31),
;;;;                      :per-lane (a vector unit's per-lane flags: the VUs' MAC) and :slices W (the sticky ones
;;;;                      once for each W bits of the slot, the operation's lane there: the SPU's FPSCR)
;;;;
;;;; FLOAT-MODE gives a mode's keys; FLOAT-MODE-KEY one of them. Nothing in the kit reads a mode at run
;;;; time: isel reads them when it searches (src/isel/fnan.lisp: a guest's NaN rule on a host's).

(in-package :core)

(defvar *float-modes* nil
  "((isa name . keys) ...): every DEFFLOAT-MODE, the latest first")

(defmacro deffloat-mode (isa name &rest keys)
  "ISA's float mode NAME (a keyword) with KEYS (the header): data, read by isel"
  `(progn
     (setq *float-modes* (cons (list* ',isa ',name ',keys)
                               (remove-if (lambda (m) (and (eq (first m) ',isa) (eq (second m) ',name)))
                                          *float-modes*)))
     ',name))

(defun float-mode (isa &optional name)
  "the keys of ISA's float mode NAME, or of its first declared mode without NAME; nil for none (IEEE 754)"
  (let ((m (find-if (lambda (m) (and (eq (first m) isa) (or (null name) (eq (second m) name))))
                    (reverse *float-modes*))))
    (cddr m)))

(defun float-mode-key (isa key &optional name)
  "KEY of ISA's float mode NAME (FLOAT-MODE)"
  (getf (float-mode isa name) key))

(defun float-mode-fault (isa slots)
  "what is wrong with SLOTS, ((slot field...) ...) of ISA's registers: a slot named twice, or (slot field) for bits that
   the register has not; nil for nothing"
  (loop for ((slot . fields) . more) on slots
        for width = (rf-width (regs-file isa slot))
        when (assoc slot more :test #'same-name-p) return slot
        do (loop for f in fields
                 unless (or (eq f t) (and (<= 0 (second f)) (<= 1 (third f)) (<= (+ (second f) (third f)) width)))
                   do (return-from float-mode-fault (list slot f)))))

(defun float-mode-bits (isa key mode)
  "((slot . mask) ...): what KEY of ISA's float mode, a list for each of the build's modes, says for MODE; nil when it isn't
   declared"
  (let* ((modes (float-mode-key isa key))
         (slots (cdr (or (assoc mode modes) (and modes (error "~S's ~S says nothing of ~S" isa key mode)))))
         (fault (float-mode-fault isa slots)))
    (when fault (error "~S's ~S for ~S: ~S twice, or no bits of that register" isa key mode fault))
    (loop for (slot . fields) in slots
          collect (cons slot
                        (reduce #'logior
                                (mapcar (lambda (f)
                                          (if (eq f t)
                                              (logandc2 (1- (ash 1 (rf-width (regs-file isa slot)))) (regs-constant isa slot))
                                              (ash (1- (ash 1 (third f))) (second f))))
                                        fields))))))

(defun float-mode-depends (isa &optional (mode (getf (find-model 'build nil) :mode :mle)))
  "((slot . mask) ...): the bits that a block's results can depend on in MODE (:hle, :mle or :lle; the build's, :mle where
   there is no build), of the registers that ISA's code changes (:depends); nil when none is declared"
  (float-mode-bits isa :depends mode))

(defun float-mode-stale-at-fault (isa &optional (mode (getf (find-model 'build nil) :mode :mle)))
  "((slot . mask) ...): the bits that a fault inside a block may show stale in MODE (:stale-at-fault). One that a block's
   results depend on is an error: the handler's blocks would be found by it"
  (let ((depends (float-mode-depends isa mode)))
    (loop for (slot . mask) in (float-mode-bits isa :stale-at-fault mode)
          for both = (logand mask (or (cdr (assoc slot depends :test #'same-name-p)) 0))
          unless (zerop both)
            do (error "~S in ~S: bits #x~X of ~S are both :depends and :stale-at-fault" isa mode both slot)
          collect (cons slot mask))))

(defun float-mode-control-fields (isa)
  "(slot pos width) of each field that ISA's float mode declares in :control, of one register or a list of them"
  (let ((ctrl (float-mode-key isa :control)))
    (loop for c in (if (and (consp ctrl) (symbolp (car ctrl))) (list ctrl) ctrl)
          when (and (consp c) (symbolp (car c)))
            append (loop for f in (cdr c)
                         when (and (consp f) (integerp (second f)) (integerp (third f)))
                           collect (list (car c) (second f) (third f))))))

(defun float-mode-default-nan (isa fmt &optional name)
  "the bits of the NaN ISA's mode gives for an invalid operation in FMT, or nil where it declares none"
  (let ((d (float-mode-key isa :default-nan name)))
    (cond ((eq d :core) (ieee-dnan (float-desc fmt)))
          ((consp d) (cdr (assoc fmt d)))
          (t nil))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(float-mode-ftz-daz-field float-mode-dn-bit float-mode-host-ftz-word) :core))

(defun float-mode-dn-bit (isa &optional name)
  "When ISA's DEFFLOAT-MODE declares :control (slot ...) and :dn (pos) (or :dn (field pos))
   as a single control bit POS of SLOT, return (values slot pos); else (values nil nil)."
  (let* ((m (float-mode isa name))
         (ctrl (getf m :control))
         (dn (getf m :dn))
         (pos (cond ((and (consp dn) (= (length dn) 1) (integerp (first dn))) (first dn))
                    ((and (consp dn) (= (length dn) 2) (symbolp (first dn)) (integerp (second dn))) (second dn))
                    (t nil))))
    (if (and (consp ctrl) (symbolp (car ctrl)) (integerp pos) (>= pos 0))
        (values (car ctrl) pos)
        (values nil nil))))

(defun float-mode-ftz-daz-field (isa &optional name)
  "When ISA's DEFFLOAT-MODE declares :control (slot ...), :daz (pos), and :ftz (pos) on the same single
   control bit POS of SLOT with signed-zero FTZ (:ftz-sign nil) and non-trapping DAZ (:daz-otherwise nil),
   return (values slot pos ftz-tiny exc-slot); else (values nil nil nil nil)."
  (let* ((m (float-mode isa name))
         (ctrl (getf m :control))
         (daz (getf m :daz))
         (ftz (getf m :ftz))
         (exc (getf m :exceptions)))
    (if (and (consp ctrl) (symbolp (car ctrl))
             (consp daz) (= (length daz) 1) (integerp (first daz))
             (consp ftz) (= (length ftz) 1) (integerp (first ftz))
             (= (first daz) (first ftz))
             (null (getf m :ftz-sign))
             (null (getf m :daz-otherwise)))
        (values (car ctrl) (first daz) (getf m :ftz-tiny) (and (consp exc) (getf exc :slot)))
        (values nil nil nil nil))))

(defun float-mode-host-ftz-word (isa reset-word &optional name)
  "When host ISA's DEFFLOAT-MODE declares both :daz (dpos) and :ftz (fpos) as single control bits
   with signed-zero FTZ (:ftz-sign nil) and non-trapping DAZ (:daz-otherwise nil),
   return (values (logior reset-word (ash 1 dpos) (ash 1 fpos)) ftz-tiny); else (values 0 nil)."
  (let* ((want (if (symbolp isa) (symbol-name isa) ""))
         (entry (find-if (lambda (m)
                           (and (string-equal (symbol-name (first m)) want)
                                (or (null name) (eq (second m) name))))
                         (reverse *float-modes*)))
         (m (cddr entry))
         (daz (getf m :daz))
         (ftz (getf m :ftz)))
    (if (and (consp daz) (= (length daz) 1) (integerp (first daz)) (<= 0 (first daz) 31)
             (consp ftz) (= (length ftz) 1) (integerp (first ftz)) (<= 0 (first ftz) 31)
             (null (getf m :ftz-sign))
             (null (getf m :daz-otherwise)))
        (values (logior reset-word (ash 1 (first daz)) (ash 1 (first ftz)))
                (getf m :ftz-tiny))
        (values 0 nil))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *grv-float-model* :exact "the build's float model: :exact or :unsafe (XSPE_FLOAT_MODEL)")

  (defun fp-fmt-bits (fmt)
    "FMT's (magnitude-mask infinity quiet-bit) as integers for :f32 or :f64"
    (ecase fmt
      (:f32 (list #x7FFFFFFF #x7F800000 #x00400000))
      (:f64 (list #x7FFFFFFFFFFFFFFF #x7FF0000000000000 #x0008000000000000))))

  (defun fp-and-parts (x)
    "conjuncts of X, whether written as (and ...) or IF-FORMS' (if p q nil)"
    (cond ((and (consp x) (eq (car x) 'and) (cdr x))
           (mapcan #'fp-and-parts (cdr x)))
          ((and (consp x) (eq (car x) 'if) (= (length x) 4) (null (fourth x)))
           (cons (second x) (if (eq (third x) t) nil (fp-and-parts (third x)))))
          (t (list x))))

  (defun fp-or-parts (x)
    "disjuncts of X, whether written as (or ...) or IF-FORMS' (if p t/p q)"
    (cond ((and (consp x) (eq (car x) 'or) (cdr x))
           (mapcan #'fp-or-parts (cdr x)))
          ((and (consp x) (eq (car x) 'if) (= (length x) 4)
                (or (eq (third x) t) (equal (third x) (second x))))
           (append (fp-or-parts (second x)) (when (fourth x) (fp-or-parts (fourth x)))))
          (t (list x))))

  (defun fp-not-arg (x)
    "the negated test when X is (not P) or (if P nil t), else nil"
    (cond ((and (consp x) (eq (car x) 'not) (= (length x) 2)) (second x))
          ((and (consp x) (eq (car x) 'if) (= (length x) 4) (null (third x)) (eq (fourth x) t))
           (second x))
          (t nil)))

  (defun fp-nan-disjunction-ops (x &optional (pred 'fnan-p))
    "when X is a disjunction of (PRED FMT OP) in one format FMT, return (values ops fmt); else nil"
    (let ((parts (fp-or-parts x)) (fmt nil) (ops nil))
      (when (and parts
                 (every (lambda (p)
                          (and (consp p) (eq (car p) pred) (= (length p) 3)
                               (member (second p) '(:f32 :f64))
                               (or (null fmt) (eq fmt (second p)))
                               (progn (setq fmt (second p)) (push (third p) ops) t)))
                        parts))
        (values (nreverse ops) fmt))))

  (defun fp-fma-qnan-addend-inf0-p (cond fmt a b c)
    "does COND test (fnan-p FMT C) & (not (fsnan-p FMT C)) & inf*0(A, B)?"
    (let ((parts (fp-and-parts cond)))
      (flet ((pair-p (x p1 p2)
               (let ((cs (fp-and-parts x)))
                 (and (= (length cs) 2)
                      (or (and (equal (first cs) p1) (equal (second cs) p2))
                          (and (equal (first cs) p2) (equal (second cs) p1)))))))
        (when (= (length parts) 3)
          (let ((has-nan (find `(fnan-p ,fmt ,c) parts :test #'equal))
                (has-not-snan (find-if (lambda (p) (equal (fp-not-arg p) `(fsnan-p ,fmt ,c))) parts)))
            (when (and has-nan has-not-snan)
              (let ((rest (find-if (lambda (p) (and (not (eq p has-nan)) (not (eq p has-not-snan)))) parts)))
                (when rest
                  (let ((disj (fp-or-parts rest)))
                    (and (= (length disj) 2)
                         (or (and (pair-p (first disj) `(finf-p ,fmt ,a) `(fzero-p ,fmt ,b))
                                  (pair-p (second disj) `(fzero-p ,fmt ,a) `(finf-p ,fmt ,b)))
                             (and (pair-p (first disj) `(fzero-p ,fmt ,a) `(finf-p ,fmt ,b))
                                  (pair-p (second disj) `(finf-p ,fmt ,a) `(fzero-p ,fmt ,b))))))))))))))

  (defun fp-snan-first-repair-form (fmt ops x ind q &optional lane)
    "arch-neutral :snan-first NaN repair of OPS from exact value X, indefinite NaN IND, and default NaN Q.
     LANE true uses signed lane compares over values below 2^(w-1)."
    (destructuring-bind (mag inf quiet) (fp-fmt-bits fmt)
      (let* ((w (if (eq fmt :f32) 32 64))
             (gt (lambda (m c) (if lane `(> (sext ,w ,m) (sext ,w ,c)) `(> ,m ,c))))
             (v `(if (= ,x ,ind)
                     ,(reduce (lambda (o rest) `(if (= ,o ,ind) ,x ,rest)) ops :from-end t :initial-value q)
                     ,x)))
        (if (second ops)
            (let ((a (first ops)) (b (second ops)))
              `(if (if ,(funcall gt `(logand ,a ,mag) (1- (logior inf quiet)))
                       (if ,(funcall gt `(logand ,b ,mag) inf)
                           ,(if lane
                                `(> (sext ,w ,(logior inf quiet)) (sext ,w (logand ,b ,mag)))
                                `(< (logand ,b ,mag) ,(logior inf quiet)))
                           nil)
                       nil)
                   (logior ,b ,quiet)
                   ,v))
            v))))

  (defun fp-unwrap-abs-if (expr &optional lane-w)
    "When EXPR is (if TEST (wrap k A) (wrap k B)) or (wrap k (if TEST A B)) with k = 31 (:f32) or 63 (:f64),
     return (values inner k mag); else nil."
    (flet ((valid-k (k)
             (and (member k '(31 63)) (or (null lane-w) (= lane-w (1+ k))))))
      (cond ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
                  (consp (third expr)) (eq (car (third expr)) 'wrap) (= (length (third expr)) 3)
                  (consp (fourth expr)) (eq (car (fourth expr)) 'wrap) (= (length (fourth expr)) 3)
                  (eql (second (third expr)) (second (fourth expr)))
                  (valid-k (second (third expr))))
             (let ((k (second (third expr))))
               (values `(if ,(second expr) ,(third (third expr)) ,(third (fourth expr))) k (1- (ash 1 k)))))
            ((and (consp expr) (eq (car expr) 'wrap) (= (length expr) 3) (valid-k (second expr))
                  (consp (third expr)) (eq (car (third expr)) 'if) (= (length (third expr)) 4))
             (let ((k (second expr)))
               (values (third expr) k (1- (ash 1 k))))))))

  (defun fp-round-away-non-nan-body (fmt a &optional lane-w)
    "Non-NaN body of FP-ROUND-AWAY-FORM for :f32/:f64 input A, using only :rtz and :rup."
    (let ((w (if (eq fmt :f32) 32 64)))
      (destructuring-bind (mag inf quiet) (fp-fmt-bits fmt)
        (declare (ignore inf quiet))
        (let* ((sign (ash 1 (1- w)))
               (half (if (= w 32) #x3F000000 #x3FE0000000000000))
               (one (if (= w 32) #x3F800000 #x3FF0000000000000))
               (y `(logand ,a ,mag))
               (t0 `(fround-int ,fmt :rtz ,y))
               (c0 `(fround-int ,fmt :rup ,y))
               (dlo `(wrap ,w (- ,y ,t0)))
               (dhi `(wrap ,w (- ,c0 ,y))))
          (if lane-w
              (flet ((gt (p q) `(> (sext ,w ,p) (sext ,w ,q))))
                `(logior (logand ,a ,sign)
                         (if ,(gt one y)
                             (if ,(gt half y) 0 ,one)
                             (if ,(gt dhi dlo) ,t0 ,c0))))
              `(logior (logand ,a ,sign)
                       (if (< ,y ,one)
                           (if (< ,y ,half) 0 ,one)
                           (if (< ,dlo ,dhi) ,t0 ,c0))))))))

  (defun fp-round-away-form (expr &optional lane-w)
    "Bit-exact arch-neutral IEEE 754 roundToIntegralTiesToAway (:rna) for :f32/:f64 using only :rtz and :rup.
     Matches (fround-int FMT :rna A) or its NaN-quieted form (optionally wrapped in (wrap W ...)).
     Proof: for non-NaN magnitude y = |A| >= 1, t = trunc(y) and c = ceil(y) share exponent binade or
     c = t + 2^s exactly in raw bit patterns, so y - t < c - y iff frac(y) < 0.5 (no overflow, < 2^(w-1))."
    (let* ((wrapped (and (consp expr) (eq (car expr) 'wrap) (= (length expr) 3) (member (second expr) '(32 64))))
           (ow (and wrapped (second expr)))
           (e (if wrapped (third expr) expr))
           (fmt nil) (a nil) (quiet-nan nil))
      (cond ((and (consp e) (eq (car e) 'fround-int) (= (length e) 4)
                  (member (second e) '(:f32 :f64)) (eq (third e) :rna))
             (setq fmt (second e) a (fourth e) quiet-nan nil))
            ((and (consp e) (eq (car e) 'if) (= (length e) 4)
                  (consp (second e)) (eq (car (second e)) 'fnan-p) (= (length (second e)) 3)
                  (member (second (second e)) '(:f32 :f64))
                  (consp (third e)) (eq (car (third e)) 'fquiet) (= (length (third e)) 3)
                  (eq (second (third e)) (second (second e)))
                  (equal (third (third e)) (third (second e)))
                  (let* ((f4 (fourth e))
                         (fw (if (and (consp f4) (eq (car f4) 'wrap) (= (length f4) 3)
                                      (eql (second f4) (if (eq (second (second e)) :f32) 32 64)))
                                 (third f4) f4)))
                    (and (consp fw) (eq (car fw) 'fround-int) (= (length fw) 4)
                         (eq (second fw) (second (second e))) (eq (third fw) :rna)
                         (equal (fourth fw) (third (second e))))))
             (setq fmt (second (second e)) a (third (second e)) quiet-nan t)))
      (when fmt
        (let ((w (if (eq fmt :f32) 32 64)))
          (when (and (or (null ow) (= ow w)) (or (null lane-w) (= lane-w w)))
            (destructuring-bind (mag inf quiet) (fp-fmt-bits fmt)
              (let* ((dnan (logior inf quiet))
                     (y `(logand ,a ,mag))
                     (nan-val (if quiet-nan `(logior ,a ,quiet) dnan))
                     (body (fp-round-away-non-nan-body fmt a lane-w))
                     (res (if lane-w
                              `(if (> (sext ,w ,y) (sext ,w ,inf)) ,nan-val ,body)
                              `(if (> ,y ,inf) ,nan-val ,body))))
                (list (if wrapped `(wrap ,ow ,res) res)))))))))

  (defun fp-cvt-rna-form (expr &optional lane-w)
    "Arch-neutral IEEE 754 :rna float-to-integer conversion as :rtz of (fround-int FMT :rna A)."
    (let* ((wrapped (and (consp expr) (eq (car expr) 'wrap) (= (length expr) 3) (integerp (second expr))))
           (ow (and wrapped (second expr)))
           (c (if wrapped (third expr) expr)))
      (when (and (consp c) (eq (car c) 'fcvt-to-int) (= (length c) 6)
                 (member (second c) '(:f32 :f64)) (eq (third c) :rna)
                 (integerp (fifth c)) (integerp (sixth c)))
        (let ((w (if (eq (second c) :f32) 32 64)))
          (when (or (null lane-w) (= lane-w w))
            (let ((r `(fcvt-to-int ,(second c) :rtz (fround-int ,(second c) :rna ,(fourth c)) ,(fifth c) ,(sixth c))))
              (list (if wrapped `(wrap ,ow ,r) r))))))))

  (defun fp-bit-class-rewrite (expr fmt lane-w)
    "Rewrite IEEE class predicates (fnan-p/finf-p/fzero-p/fsnan-p/fsubnormal-p/fquiet/fsign/fdefault-nan),
     finfinity constants, and exponent threshold tests in EXPR to flat bit operations (FMT nil: both :f32/:f64)."
    (let ((memo (make-hash-table :test 'eq)))
      (labels ((walk (x)
                 (cond ((or (atom x) (eq (car x) 'quote)) x)
                       ((multiple-value-bind (hit ok) (gethash x memo)
                          (when ok (return-from walk hit))))
                       (t (let ((res
                                  (cond
                                    ((and (member (car x) '(finfinity finf-p fzero-p fnan-p fsnan-p fsubnormal-p fquiet fsign))
                                          (= (length x) 3) (member (second x) '(:f32 :f64))
                                          (or (null fmt) (eq (second x) fmt)))
                                     (let* ((f (second x))
                                            (w (if (eq f :f32) 32 64))
                                            (fb (if (= w 32) 23 52))
                                            (sign (ash 1 (1- w)))
                                            (a (walk (third x))))
                                       (destructuring-bind (mag inf quiet) (fp-fmt-bits f)
                                         (flet ((gt (p q) (if lane-w `(> (sext ,w ,p) (sext ,w ,q)) `(> ,p ,q)))
                                                (lt (p q) (if lane-w `(> (sext ,w ,q) (sext ,w ,p)) `(< ,p ,q))))
                                           (case (car x)
                                             (finfinity (if (integerp a) (if (= a 0) inf (logior sign inf)) x))
                                             (finf-p `(= (logand ,a ,mag) ,inf))
                                             (fzero-p `(= (logand ,a ,mag) 0))
                                             (fnan-p (gt `(logand ,a ,mag) inf))
                                             (fsnan-p `(if ,(gt `(logand ,a ,mag) inf) ,(lt `(logand ,a ,mag) (logior inf quiet)) nil))
                                             (fsubnormal-p `(if (/= (logand ,a ,mag) 0) ,(lt `(logand ,a ,mag) (ash 1 fb)) nil))
                                             (fquiet `(logior ,a ,quiet))
                                             (fsign `(bit-at ,a ,(1- w))))))))
                                    ((and (eq (car x) 'fdefault-nan) (= (length x) 2) (member (second x) '(:f32 :f64))
                                          (or (null fmt) (eq (second x) fmt)))
                                     (destructuring-bind (mag inf quiet) (fp-fmt-bits (second x))
                                       (declare (ignore mag))
                                       (logior inf quiet)))
                                    ((and fmt (eq (car x) '>) (= (length x) 3) (eql (third x) 1)
                                          (consp (second x)) (eq (car (second x)) 'bit-field) (= (length (second x)) 4)
                                          (eql (third (second x)) (if (eq fmt :f32) 23 52))
                                          (eql (fourth (second x)) (if (eq fmt :f32) 8 11)))
                                     (destructuring-bind (mag inf quiet) (fp-fmt-bits fmt)
                                       (declare (ignore inf quiet))
                                       (let* ((w (if (eq fmt :f32) 32 64))
                                              (exp1-max (1- (ash 2 (if (= w 32) 23 52))))
                                              (a (walk (second (second x)))))
                                         (if lane-w `(> (sext ,w (logand ,a ,mag)) (sext ,w ,exp1-max)) `(> (logand ,a ,mag) ,exp1-max)))))
                                    ((and fmt (eq (car x) '-) (= (length x) 3))
                                     `(wrap ,(if (eq fmt :f32) 32 64) (- ,(walk (second x)) ,(walk (third x)))))
                                    (t (cons (car x) (mapcar #'walk (cdr x)))))))
                            (setf (gethash x memo) res))))))
        (walk expr))))

  (defun fp-fcvt-overflow-test (to from rm a)
    "Exact IEEE 754 overflow predicate for narrowing (fcvt TO FROM RM A); nil for widening conversions."
    (when (and (eq to :f32) (eq from :f64))
      (let ((mag `(logand ,a #x7FFFFFFFFFFFFFFF)))
        (case rm
          (:rne `(if (< ,mag #x7FF0000000000000) (>= ,mag #x47EFFFFFF0000000) nil))
          (:rtz `(if (< ,mag #x7FF0000000000000) (>= ,mag #x47F0000000000000) nil))
          (:rup `(if (< ,mag #x7FF0000000000000)
                     (if (= (bit-at ,a 63) 0) (> ,mag #x47EFFFFFE0000000) (>= ,mag #x47F0000000000000))
                     nil))
          (:rdn `(if (< ,mag #x7FF0000000000000)
                     (if (/= (bit-at ,a 63) 0) (> ,mag #x47EFFFFFE0000000) (>= ,mag #x47F0000000000000))
                     nil))))))

  (defun fp-fcvt-tiny-before-test (to from a)
    "Exact IEEE 754 tininess-before-rounding predicate (0 < |A| < 2^emin(TO)) for narrowing (fcvt TO FROM RM A);
     nil for widening conversions (which are never tiny)."
    (let ((spec (cond ((and (eq to :f32) (eq from :f64)) '(#x7FFFFFFFFFFFFFFF #x3810000000000000))
                      ((and (eq to :f16) (eq from :f32)) '(#x7FFFFFFF #x38800000))
                      ((and (eq to :f16) (eq from :f64)) '(#x7FFFFFFFFFFFFFFF #x3F10000000000000)))))
      (when spec
        `(if (/= (logand ,a ,(first spec)) 0) (< (logand ,a ,(first spec)) ,(second spec)) nil))))

  (defun fp-unroll-fcvt-vmap (expr)
    "Unroll a constant-index VMAP containing :f32/:f64 fcvt or constant integer table lookups (e.g.
     recip/rsqrt estimates) into scalar lane expressions."
    (let* ((w64 (and (consp expr) (eq (car expr) 'wrap) (= (length expr) 3) (eql (second expr) 64)))
           (vm (if w64 (third expr) expr)))
      (when (and (consp vm) (eq (car vm) 'vmap) (= (length vm) 4)
                 (member (second vm) '(32 64)) (integerp (fourth vm))
                 (consp (third vm)) (eq (car (third vm)) 'lambda)
                 (consp (second (third vm))) (= (length (second (third vm))) 1))
        (let* ((w (second vm))
               (ivar (first (second (third vm))))
               (body (third (third vm)))
               (idx-vec (fourth vm))
               (seen (make-hash-table :test 'eq))
               (saw-fcvt nil) (saw-nan nil) (saw-tbl nil))
          (labels ((scan (e)
                     (when (and (consp e) (not (eq (car e) 'quote)) (not (gethash e seen)))
                       (setf (gethash e seen) t)
                       (cond ((and (eq (car e) 'fcvt) (= (length e) 5)
                                   (member (second e) '(:f32 :f64)) (member (third e) '(:f32 :f64)))
                              (setq saw-fcvt t))
                             ((and (eq (car e) 'fnan-p) (= (length e) 3) (member (second e) '(:f32 :f64)))
                              (setq saw-nan t))
                             ((and (eq (car e) 'aref) (= (length e) 3)
                                   (symbolp (second e)) (boundp (second e)) (vectorp (symbol-value (second e))))
                              (setq saw-tbl t)))
                       (dolist (c (cdr e)) (scan c)))))
            (when (or (and w64 (= w 32)) (not w64))
              (scan body)
              (when (or saw-fcvt (and saw-nan saw-tbl))
                (labels ((beta-let (e)
                           (cond ((or (atom e) (eq (car e) 'quote)) e)
                                 ((and (member (car e) '(let let*)) (= (length e) 3) (listp (second e)))
                                  (let ((res (third e)))
                                    (dolist (b (if (eq (car e) 'let*) (second e) (reverse (second e))))
                                      (when (and (consp b) (= (length b) 2))
                                        (setq res (subst (beta-let (second b)) (first b) res))))
                                    (beta-let res)))
                                 (t (cons (car e) (mapcar #'beta-let (cdr e)))))))
                  (flet ((lane (k) `(wrap ,w ,(beta-let (subst (ldb (byte w (* k w)) idx-vec) ivar body)))))
                    (cond ((and w64 (= w 32)) (list `(logior ,(lane 0) (ash ,(lane 1) 32))))
                          ((= w 64) (list `(set-lane-le 64 ,(lane 0) 1 ,(lane 1))
                                          `(logior ,(lane 0) (ash ,(lane 1) 64))))
                          ((= w 32)
                           (let ((lo `(logior ,(lane 0) (ash ,(lane 1) 32)))
                                 (hi `(logior ,(lane 2) (ash ,(lane 3) 32))))
                             (list `(set-lane-le 64 ,lo 1 ,hi) `(logior ,lo (ash ,hi 64)))))))))))))))

  (defun fp-scalar-table-alternatives (expr)
    "Arch-neutral scalar decompositions for:
     0. Scalar denormal flush (fdaz/fftz :f32/:f64 X) -> zero-exponent sign-preserve test.
     1. Right rotates of vector register leaves or 4+-addend sums -> wrapped left rotate.
     2. Modular sums of 4+ addends (wrap W (+ a b c d ...)) -> binary modular addition chain.
     3. Constant integer table lookup (logand (aref TBL IDX) 255) (256 or 384 entries) -> 8-bit lane lookup.
     4. Pure bit-op float estimate trees (if (fnan-p FMT X) ...) with no float arithmetic -> flat bit ops."
    (cond
      ((and (consp expr) (member (car expr) '(fdaz fftz)) (= (length expr) 3)
            (member (second expr) '(:f32 :f64)))
       (let ((f64 (eq (second expr) :f64)) (v (third expr)))
         (list `(if (= (logand ,v ,(if f64 #x7FF0000000000000 #x7F800000)) 0)
                    (logand ,v ,(if f64 #x8000000000000000 #x80000000))
                    ,v))))
      ;; 128-bit equality against 0 or (ones 128) lowered to 64-bit lo/hi reduction
      ((and (consp expr) (eq (car expr) 'b2i) (= (length expr) 2)
            (consp (second expr)) (eq (car (second expr)) '=) (= (length (second expr)) 3))
       (let ((lhs (second (second expr))) (rhs (third (second expr))))
         (cond ((eql rhs #xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF)
                (list `(b2i (= (logand (wrap 64 ,lhs) (wrap 64 (ash ,lhs -64))) #xFFFFFFFFFFFFFFFF))))
               ((and (eql rhs 0) (consp lhs) (member (car lhs) '(vmap vsplat set-lane-le)))
                (list `(b2i (= (logior (wrap 64 ,lhs) (wrap 64 (ash ,lhs -64))) 0)))))))
      ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
            (consp (second expr)) (eq (car (second expr)) '=) (= (length (second expr)) 3))
       (let ((lhs (second (second expr))) (rhs (third (second expr))))
         (cond ((eql rhs #xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF)
                (list `(if (= (logand (wrap 64 ,lhs) (wrap 64 (ash ,lhs -64))) #xFFFFFFFFFFFFFFFF)
                           ,(third expr) ,(fourth expr))))
               ((and (eql rhs 0) (consp lhs) (member (car lhs) '(vmap vsplat set-lane-le)))
                (list `(if (= (logior (wrap 64 ,lhs) (wrap 64 (ash ,lhs -64))) 0)
                           ,(third expr) ,(fourth expr)))))))
      ;; Variable-index lane extraction from 128-bit vector -> 64-bit half select + single shift
      ((and (consp expr) (eq (car expr) 'lane-le) (= (length expr) 4)
            (member (second expr) '(8 16 32)) (not (integerp (fourth expr))))
       (let* ((w (second expr)) (vec (third expr)) (idx (fourth expr))
              (half (/ 64 w)) (sh (ecase w (8 3) (16 4) (32 5))))
         (list `(wrap ,w (ash (if (< ,idx ,half) (wrap 64 ,vec) (wrap 64 (ash ,vec -64)))
                              (- (logand (ash ,idx ,sh) 63)))))))
      ((and (consp expr) (eq (car expr) 'rotr) (= (length expr) 4)
            (member (second expr) '(8 16 32 64)) (integerp (fourth expr))
            (consp (third expr))
            (or (eq (car (third expr)) ':rf)
                (and (eq (car (third expr)) '+) (> (length (third expr)) 2))))
       (let ((w (second expr)))
         (list `(rotl ,w (wrap ,w ,(third expr)) ,(mod (- w (fourth expr)) w)))))
      ((and (consp expr) (eq (car expr) 'wrap) (= (length expr) 3) (member (second expr) '(8 16 32 64))
            (consp (third expr)) (eq (car (third expr)) '+)
            (>= (count-if-not #'integerp (cdr (third expr))) 3))
       (let ((w (second expr)))
         (list (reduce (lambda (a b) `(wrap ,w (+ ,a ,b))) (cdr (third expr))))))
      ((and (consp expr) (eq (car expr) 'logand) (= (length expr) 3) (eql (third expr) 255)
            (consp (second expr)) (eq (car (second expr)) 'aref) (= (length (second expr)) 3)
            (symbolp (second (second expr))) (boundp (second (second expr)))
            (vectorp (symbol-value (second (second expr)))))
       (let* ((tbl (second (second expr)))
              (vec (symbol-value tbl))
              (idx (third (second expr)))
              (b (gensym "B")))
         (cond ((= (length vec) 256)
                (list `(wrap 8 (wrap 64 (vmap 8 (lambda (,b) (logand (aref ,tbl ,b) 255))
                                              (wrap 64 (logand ,idx 255)))))))
               ((= (length vec) 384)
                (list `(if (< ,idx 256)
                           (wrap 8 (wrap 64 (vmap 8 (lambda (,b) (logand (aref ,tbl ,b) 255))
                                                  (wrap 64 (logand ,idx 255)))))
                           (wrap 8 (wrap 64 (vmap 8 (lambda (,b) (logand (aref ,tbl (+ 256 (logand ,b 127))) 255))
                                                  (wrap 64 (logand ,idx 127)))))))))))
      ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
            (consp (second expr)) (eq (car (second expr)) 'fnan-p) (= (length (second expr)) 3)
            (member (second (second expr)) '(:f32 :f64)))
       (let ((seen (make-hash-table :test 'eq))
             (saw-tbl nil) (saw-fop nil) (saw-class nil))
         (labels ((scan (e)
                    (when (and (consp e) (not (eq (car e) 'quote)) (not (gethash e seen)))
                      (setf (gethash e seen) t)
                      (cond ((and (eq (car e) 'aref) (= (length e) 3)
                                  (symbolp (second e)) (boundp (second e)) (vectorp (symbol-value (second e))))
                             (setq saw-tbl t))
                            ((member (car e) '(fadd fsub fmul fdiv fsqrt ffma fcvt fcvt-to-int int-to-f fround-int fflags))
                             (setq saw-fop t))
                            ((and (member (car e) '(finf-p fzero-p finfinity fsign))
                                  (= (length e) 3) (member (second e) '(:f32 :f64)))
                             (setq saw-class t)))
                      (dolist (c (cdr e)) (scan c)))))
           (scan expr)
           (when (or saw-tbl (and saw-class (not saw-fop)))
             (list (fp-bit-class-rewrite expr nil nil))))))))

  (defun fp-fcvt-alternatives (expr fcvt-fn)
    "Rewrite a guest float-format conversion (if (fnan-p FROM X) NAN-BRANCH TAIL) containing (fcvt TO FROM RM X)
     using host exact conversion FCVT-FN (TO FROM RM X -> host form with NaN payload conversion)."
    (let ((unr (fp-unroll-fcvt-vmap expr)))
      (when unr (return-from fp-fcvt-alternatives unr)))
    (let* ((wrapped (and (consp expr) (eq (car expr) 'wrap) (= (length expr) 3) (integerp (second expr))))
           (ow (and wrapped (second expr)))
           (inner (if wrapped (third expr) expr)))
      (when (and (consp inner) (eq (car inner) 'fcvt) (= (length inner) 5)
                 (member (second inner) '(:f32 :f64)) (member (third inner) '(:f32 :f64))
                 (keywordp (fourth inner)))
        (let ((h (funcall fcvt-fn (second inner) (third inner) (fourth inner) (fifth inner))))
          (when h
            (let ((res `(if ,(fp-bit-class-rewrite `(fnan-p ,(third inner) ,(fifth inner)) nil nil)
                            ,(fp-bit-class-rewrite `(fdefault-nan ,(second inner)) nil nil)
                            ,h)))
              (return-from fp-fcvt-alternatives (list (if wrapped `(wrap ,ow ,res) res)))))))
      (when (and (consp inner) (eq (car inner) 'if) (= (length inner) 4)
                 (consp (second inner)) (eq (car (second inner)) 'fnan-p) (= (length (second inner)) 3)
                 (member (second (second inner)) '(:f32 :f64)))
        (let* ((from (second (second inner)))
               (x (third (second inner)))
               (nan-branch (third inner))
               (tail (fourth inner))
               (seen (make-hash-table :test 'eq))
               (found nil))
          (labels ((find-fcvt (e)
                     (when (and (consp e) (not (eq (car e) 'quote)) (null found) (not (gethash e seen)))
                       (setf (gethash e seen) t)
                       (if (and (eq (car e) 'fcvt) (= (length e) 5) (member (second e) '(:f32 :f64))
                                (eq (third e) from) (keywordp (fourth e)) (equal (fifth e) x))
                           (setq found e)
                           (dolist (c (cdr e)) (find-fcvt c))))))
            (find-fcvt tail))
          (when found
            (let* ((to (second found))
                   (rm (fourth found))
                   (h (funcall fcvt-fn to from rm x)))
              (when h
                (let ((smemo (make-hash-table :test 'eq)))
                  (labels ((subst-fcvt (e)
                             (cond ((equal e found) h)
                                   ((or (atom e) (eq (car e) 'quote)) e)
                                   ((multiple-value-bind (hit ok) (gethash e smemo)
                                      (when ok (return-from subst-fcvt hit))))
                                   (t (setf (gethash e smemo) (cons (car e) (mapcar #'subst-fcvt (cdr e))))))))
                    (let* ((new-tail (subst-fcvt (fp-bit-class-rewrite tail nil nil)))
                           (new-test (fp-bit-class-rewrite (second inner) nil nil))
                           (new-nan (fp-bit-class-rewrite nan-branch nil nil))
                           (res (if (equal tail found)
                                    (if (and (consp nan-branch) (eq (car nan-branch) 'logior))
                                        h
                                        `(if ,new-test ,new-nan ,h))
                                    `(if ,new-test ,new-nan ,new-tail))))
                      (list (if wrapped `(wrap ,ow ,res) res))))))))))))

  (defun fp-guarded-nan-tree (expr fmt a b exact-fn &optional lane-w)
    "Rewrite a 2-operand :snan-first guarded float decision tree (if NAN-TEST NAN-BRANCH BODY) whose BODY is
     a nested IF tree ending in IEEE fadd/fsub/fmul/fdiv/ffma leaves (e.g. extended mul, recip/rsqrt step).
     Replaces NaN selection with flat :snan-first bit ops and each float leaf via EXACT-FN. Returns list or nil."
    (when (and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
               (consp (fourth expr)) (eq (car (fourth expr)) 'if))
      (destructuring-bind (mag inf quiet) (fp-fmt-bits fmt)
        (let ((w (if (eq fmt :f32) 32 64)) (changed nil) (ok t))
          (labels ((gt (p q) (if lane-w `(> (sext ,w ,p) (sext ,w ,q)) `(> ,p ,q)))
                   (nanb (v) (gt `(logand ,v ,mag) inf))
                   (snanb (v)
                     `(if ,(gt `(logand ,v ,mag) inf)
                          ,(if lane-w
                               `(> (sext ,w ,(logior inf quiet)) (sext ,w (logand ,v ,mag)))
                               `(< (logand ,v ,mag) ,(logior inf quiet)))
                          nil))
                   (rw-leaf (x)
                     (let* ((wr (and (consp x) (eq (car x) 'wrap) (= (length x) 3) (eql (second x) w)))
                            (inner (if wr (third x) x)))
                       (cond ((and (consp inner) (eq (car inner) 'if) (= (length inner) 4))
                              `(if ,(fp-bit-class-rewrite (second inner) fmt lane-w)
                                   ,(rw-leaf (third inner))
                                   ,(rw-leaf (fourth inner))))
                             ((and (consp inner) (member (car inner) '(fadd fsub fmul fdiv ffma))
                                   (eq (second inner) fmt) (keywordp (third inner)))
                              (let* ((args (mapcar (lambda (arg) (fp-bit-class-rewrite arg fmt lane-w)) (cdddr inner)))
                                     (inst (funcall exact-fn (list* (car inner) (second inner) (third inner) args))))
                                (if inst (progn (setq changed t) inst) (progn (setq ok nil) inner))))
                             (t (fp-bit-class-rewrite inner fmt lane-w))))))
            (let ((new-body (rw-leaf (fourth expr))))
              (when (and ok changed)
                (list `(if (if ,(nanb a) t ,(nanb b))
                           (if ,(snanb a) (logior ,a ,quiet)
                               (if ,(snanb b) (logior ,b ,quiet)
                                   (if ,(nanb a) (logior ,a ,quiet) (logior ,b ,quiet))))
                           ,new-body)))))))))

  (defun pack-byte-chunk-16 (vec offset)
    "Pack 16 bytes from VEC starting at OFFSET (zero-padded past length) into a 128-bit little-endian integer."
    (let ((n (length vec)) (v 0))
      (dotimes (i 16 v)
        (let ((idx (+ offset i)))
          (when (< idx n)
            (setq v (logior v (ash (logand (aref vec idx) 255) (* 8 i)))))))))

  (defun const-byte-table-lookup-form (vec x)
    "Lower an 8-bit lane lookup (aref VEC X) over a constant byte table (length <= 256, entries 0..255)
     into 16-byte masked chunked lookups (saturating-add + 16-byte lane-lookup + bitwise-or)."
    (let ((n (length vec)))
      (when (and (<= 1 n 256) (every (lambda (b) (and (integerp b) (<= 0 b 255))) vec))
        (let* ((nchunks (ceiling n 16))
               (chunks (loop for j below nchunks
                             for tbl = (pack-byte-chunk-16 vec (* 16 j))
                             for d = (if (= j 0) x `(wrap 8 (- ,x ,(* 16 j))))
                             for c = `(wrap 8 (saturate 0 255 (+ ,d 112)))
                             collect `(if (= (logand ,c 128) 128) 0 (lane-le 8 ,tbl (logand ,c 15))))))
          (list (if (= nchunks 1) (first chunks) (reduce (lambda (a b) `(logior ,a ,b)) chunks)))))))

  (defun byte-table-lookup-form (expr lane-w)
    "Arch-neutral lane decompositions:
     1. Variable-count lane rotate (rotl W X Y) -> shift-left OR shift-right (branchless, exact at y=0).
     2. 8-bit variable arithmetic right shift -> sign-biased logical right shifts.
     3. 32-bit NaN-guarded lane fmax/fmin -> ordered float min/max or comparisons with signed-zero tie-break.
     4. Nested 16-byte lane-le lookups / constant byte tables (aref TBL X) -> saturating-add chunked lookups."
    (when (consp expr)
      (let* ((wr (and (eq (car expr) 'wrap) (= (length expr) 3) (eql (second expr) lane-w)))
             (uw (if wr (third expr) expr)))
        ;; Variable-count lane rotate
        (when (and (member lane-w '(8 16 32 64)) (consp uw) (eq (car uw) 'rotl) (= (length uw) 4)
                   (eql (second uw) lane-w) (not (integerp (fourth uw))))
          (let* ((w lane-w) (x (third uw)) (y (fourth uw)) (m (1- w))
                 (k `(logand ,y ,m))
                 (r `(logand (wrap ,w (- ,w ,k)) ,m)))
            (return-from byte-table-lookup-form
              (list `(logior (wrap ,w (ash ,x ,k)) (ash ,x (- ,r)))))))
        ;; 8-bit variable arithmetic right shift: floor((u - 128) / 2^n) = floor(u / 2^n) - (128 / 2^n)
        (when (and (eql lane-w 8) (consp uw) (eq (car uw) 'ash) (= (length uw) 3)
                   (consp (second uw)) (eq (car (second uw)) 'sext) (eql (second (second uw)) 8)
                   (consp (third uw)) (eq (car (third uw)) '-) (= (length (third uw)) 2)
                   (not (integerp (second (third uw)))))
          (let ((x (third (second uw))) (n (second (third uw))))
            (when (and (consp n)
                       (or (and (eq (car n) 'bit-field) (eql (third n) 0) (eql (fourth n) 3))
                           (and (eq (car n) 'logand) (eql (third n) 7))))
              (return-from byte-table-lookup-form
                (list `(wrap 8 (- (ash (logxor ,x 128) (- ,n)) (ash 128 (- ,n)))))))))
        ;; 32-bit shifted negated float comparison bit: (ash (- 1 (fle/flt/feq/funord :f32 a b)) k) -> masked select
        (when (and (eql lane-w 32) (consp uw) (eq (car uw) 'ash) (= (length uw) 3)
                   (integerp (third uw)) (<= 0 (third uw) 31)
                   (consp (second uw)) (eq (car (second uw)) '-) (= (length (second uw)) 3)
                   (eql (second (second uw)) 1)
                   (consp (third (second uw))) (member (car (third (second uw))) '(fle flt feq funord))
                   (= (length (third (second uw))) 4) (eq (second (third (second uw))) :f32))
          (let ((cmp (third (second uw))) (k (third uw)))
            (return-from byte-table-lookup-form
              (list `(logand (if (= ,cmp 1) 0 #xFFFFFFFF) ,(ash 1 k))))))
        ;; 32-bit NaN-guarded lane fmax / fmin
        (when (and (eql lane-w 32) (eq (car expr) 'if) (= (length expr) 4)
                   (consp (second expr)) (eq (car (second expr)) 'or) (= (length (second expr)) 3))
          (let* ((tail (fourth expr))
                 (tail (if (and (consp tail) (eq (car tail) 'wrap) (eql (second tail) 32)) (third tail) tail))
                 (flush (and (consp tail) (eq (car tail) 'fftz) (eq (second tail) :f32)))
                 (op (if flush (third tail) tail)))
            (when (and (consp op) (member (car op) '(fmax fmin)) (= (length op) 4) (eq (second op) :f32))
              (let* ((a (third op)) (b (fourth op))
                     (is-max (eq (car op) 'fmax))
                     (comb (if is-max 'logand 'logior))
                     (test-rw (fp-bit-class-rewrite (second expr) :f32 32))
                     (nan-rw (fp-bit-class-rewrite (third expr) :f32 32))
                     (core1 (if is-max
                                `(logand (if (= (flt :f32 ,b ,a) 1) ,a ,b) (if (= (flt :f32 ,a ,b) 1) ,b ,a))
                                `(logior (if (= (flt :f32 ,a ,b) 1) ,a ,b) (if (= (flt :f32 ,b ,a) 1) ,b ,a))))
                     (core2 (if is-max
                                `(if (= (flt :f32 ,b ,a) 1) ,a (if (= (flt :f32 ,a ,b) 1) ,b (,comb ,a ,b)))
                                `(if (= (flt :f32 ,a ,b) 1) ,a (if (= (flt :f32 ,b ,a) 1) ,b (,comb ,a ,b))))))
                (flet ((wrap-flush (v) (if flush `(fftz :f32 ,v) v)))
                  (return-from byte-table-lookup-form
                    (list `(if ,test-rw ,nan-rw ,(wrap-flush core1))
                          `(if ,test-rw ,nan-rw ,(wrap-flush core2)))))))))))
    (when (and (eql lane-w 8) (consp expr))
      (let* ((uw (if (and (eq (car expr) 'wrap) (= (length expr) 3) (eql (second expr) 8)) (third expr) expr)))
        (when (and (consp uw) (eq (car uw) 'aref) (= (length uw) 3)
                   (symbolp (second uw)) (boundp (second uw)) (vectorp (symbol-value (second uw))))
          (let ((alt (const-byte-table-lookup-form (symbol-value (second uw)) (third uw))))
            (when alt (return-from byte-table-lookup-form alt)))))
      (when (and (eq (car expr) 'if) (= (length expr) 4))
        (let ((x nil) (tbls nil) (cur expr) (k 0))
          (loop while (and (consp cur) (eq (car cur) 'if) (= (length cur) 4) (< k 16))
                do (let ((test (second cur)) (then (third cur)))
                     (if (and (consp test) (eq (car test) '<) (= (length test) 3)
                              (eql (third test) (* 16 (1+ k)))
                              (or (null x) (equal (second test) x))
                              (consp then) (eq (car then) 'lane-le) (= (length then) 4)
                              (eql (second then) 8)
                              (let ((idx (fourth then)))
                                (or (equal idx `(logand ,(second test) 15))
                                    (equal idx `(wrap 4 ,(second test))))))
                         (progn (setq x (second test))
                                (push (third then) tbls)
                                (setq cur (fourth cur))
                                (incf k))
                         (return))))
          (when (and (> k 0) (<= k 8))
            (let* ((tbls (nreverse tbls))
                   (chunks (loop for tbl in tbls for j from 0
                                 for d = (if (= j 0) x `(wrap 8 (- ,x ,(* 16 j))))
                                 for c = `(wrap 8 (saturate 0 255 (+ ,d 112)))
                                 collect `(if (= (logand ,c 128) 128) 0 (lane-le 8 ,tbl (logand ,c 15)))))
                   (res (if (= k 1) (first chunks) (reduce (lambda (a b) `(logior ,a ,b)) chunks))))
              (if (eql cur 0)
                  (list res)
                  (let* ((m `(wrap 8 (saturate 0 255 (+ ,x ,(- 128 (* 16 k))))))
                         (mask `(if (> (sext 8 0) (sext 8 ,m)) 255 0)))
                    (list `(logior ,res (logand ,mask ,cur)))))))))))

  (defun byte-table-chunks (table)
    "List of (chunk-index . 128-bit-packed-bytes) for each non-zero 16-byte chunk of 256-entry byte TABLE."
    (let ((v (if (vectorp table) table (coerce table 'vector))))
      (loop for j below (ceiling (length v) 16)
            for packed = (pack-byte-chunk-16 v (* 16 j))
            unless (zerop packed) collect (cons j packed))))

  (defun vec-byte-perm-form (s indices)
    "Express a 16-byte constant permutation of 128-bit vector S (INDICES a list of 16 byte indices 0..15)
     as a masked 8-bit lane lookup."
    (let ((ctrl 0) (cvar (gensym "C")))
      (loop for idx in indices for i from 0
            do (setq ctrl (logior ctrl (ash (logand idx 15) (* 8 i)))))
      `(vmap 8 (lambda (,cvar) (if (= (logand ,cvar 128) 128) 0 (lane-le 8 ,s (logand ,cvar 15)))) ,ctrl)))

  (defun vec-crypto-table-alternatives (expr)
    "Arch-neutral 128-bit vector decompositions for:
     0. Constant-index :f32/:f64 conversion and table-estimate lane map unrolling.
     1. Byte-permuted constant table lookups (e.g. ShiftRows + S-box) -> unary 8-bit table map of permute.
     2. Column-mixed GF(2^8) xtime maps (MixColumns: 2*(a0^a1) ^ a1 ^ a2 ^ a3).
     3. 32-bit lane 256/384-entry constant table lookups -> 8-bit byte-table map."
    (let ((unr (fp-unroll-fcvt-vmap expr)))
      (when unr (return-from vec-crypto-table-alternatives unr)))
    (let* ((w64 (and (consp expr) (eq (car expr) 'wrap) (= (length expr) 3) (eql (second expr) 64)))
           (e (if w64 (third expr) expr)))
      (flet ((wrap-out (r) (if w64 `(wrap 64 ,r) r)))
        (cond
          ;; Variable-index lane insertion (set-lane-le W VEC IDX VAL) -> masked lane-index blend
          ((and (consp e) (eq (car e) 'set-lane-le) (= (length e) 5)
                (member (second e) '(8 16 32)) (not (integerp (fourth e))))
           (let* ((w (second e)) (vec (third e)) (idx (fourth e)) (val (fifth e))
                  (n (/ 128 w)) (kconst 0) (ov (gensym "O")) (kv (gensym "K")))
             (dotimes (i n) (setq kconst (logior kconst (ash i (* i w)))))
             (list (wrap-out `(vmap ,w (lambda (,ov ,kv) (if (= ,kv ,idx) ,val ,ov)) ,vec ,kconst)))))
          ;; 8-bit variable-count lane rotate -> byte shift-left OR byte shift-right
          ((and (consp e) (eq (car e) 'vmap) (= (length e) 5) (eql (second e) 8)
                (consp (third e)) (eq (car (third e)) 'lambda) (= (length (second (third e))) 2)
                (let* ((ps (second (third e))) (b (third (third e)))
                       (b (if (and (consp b) (eq (car b) 'wrap) (eql (second b) 8)) (third b) b)))
                  (and (consp b) (eq (car b) 'rotl) (= (length b) 4) (eql (second b) 8)
                       (eq (third b) (first ps)) (eq (fourth b) (second ps)))))
           (let ((a (fourth e)) (b (fifth e)) (x (gensym "X")) (y (gensym "Y")))
             (list (wrap-out
                    `(logior (vmap 8 (lambda (,x ,y) (wrap 8 (ash ,x (bit-field ,y 0 3)))) ,a ,b)
                             (vmap 8 (lambda (,x ,y) (ash ,x (- (bit-field ,y 0 3))))
                                   ,a (vmap 8 (lambda (,y) (wrap 8 (- 8 (bit-field ,y 0 3)))) ,b)))))))
          ;; 8-bit variable-count arithmetic right shift -> sign-biased logical right shifts
          ((and (consp e) (eq (car e) 'vmap) (= (length e) 5) (eql (second e) 8)
                (consp (third e)) (eq (car (third e)) 'lambda) (= (length (second (third e))) 2)
                (let* ((ps (second (third e))) (b (third (third e)))
                       (b (if (and (consp b) (eq (car b) 'wrap) (eql (second b) 8)) (third b) b)))
                  (and (consp b) (eq (car b) 'ash) (= (length b) 3)
                       (equal (second b) `(sext 8 ,(first ps)))
                       (equal (third b) `(- (bit-field ,(second ps) 0 3))))))
           (let ((a (fourth e)) (b (fifth e)) (x (gensym "X")) (y (gensym "Y")) (u (gensym "U")) (v (gensym "V")))
             (list (wrap-out
                    `(vmap 8 (lambda (,u ,v) (wrap 8 (- ,u ,v)))
                           (vmap 8 (lambda (,x ,y) (ash ,x (- (bit-field ,y 0 3))))
                                 (vmap 8 (lambda (,x) (logxor ,x 128)) ,a) ,b)
                           (vmap 8 (lambda (,y)
                                     (if (= (logand (logand ,y 7) 128) 128)
                                         0
                                         (lane-le 8 #x0102040810204080 (logand (logand ,y 7) 15))))
                                 ,b))))))
          ;; 8-bit index-driven vmap: ShiftRows+S-box or MixColumns
          ((and (consp e) (eq (car e) 'vmap) (= (length e) 4) (eql (second e) 8)
                (consp (third e)) (eq (car (third e)) 'lambda)
                (consp (second (third e))) (= (length (second (third e))) 1)
                (eql (fourth e) #x0F0E0D0C0B0A09080706050403020100))
           (let* ((ivar (first (second (third e))))
                  (raw (third (third e)))
                  (body (if (and (consp raw) (eq (car raw) 'wrap) (= (length raw) 3) (eql (second raw) 8))
                            (third raw) raw)))
             (cond
               ((and (consp body) (eq (car body) 'aref) (= (length body) 3)
                     (symbolp (second body)) (boundp (second body)) (vectorp (symbol-value (second body)))
                     (consp (third body)) (eq (car (third body)) 'aes-shift-byte) (= (length (third body)) 4)
                     (eq (third (third body)) ivar) (member (fourth (third body)) '(1 -1)))
                (let* ((tbl (second body))
                       (s (second (third body)))
                       (dir (fourth (third body)))
                       (perm (vec-byte-perm-form s (loop for i below 16
                                                         collect (+ (* 4 (mod (+ (floor i 4) (* dir (mod i 4))) 4))
                                                                    (mod i 4)))))
                       (bvar (gensym "B")))
                  (list (wrap-out `(vmap 8 (lambda (,bvar) (aref ,tbl ,bvar)) ,perm)))))
               ((and (consp body) (eq (car body) 'aes-mix-byte) (= (length body) 4)
                     (eq (third body) ivar) (null (fourth body)))
                (let* ((s (second body))
                       (bvar (gensym "B")))
                  (flet ((col-rot (shift)
                           (vec-byte-perm-form
                            s (loop for i below 16
                                    collect (+ (* 4 (floor i 4)) (mod (+ (mod i 4) shift) 4))))))
                    (let* ((r1 (col-rot 1)) (r2 (col-rot 2)) (r3 (col-rot 3))
                           (m2 `(vmap 8 (lambda (,bvar)
                                          (logxor (wrap 8 (+ ,bvar ,bvar))
                                                  (logand (if (> (sext 8 0) (sext 8 ,bvar)) 255 0) #x1B)))
                                      (logxor ,s ,r1))))
                      (list (wrap-out `(logxor (logxor ,m2 ,r1) (logxor ,r2 ,r3)))))))))))
          ;; 32-bit lane constant table lookup (256/384 entries, hoisted or LET-bound lane reads)
          ((and (consp e) (eq (car e) 'vmap) (= (length e) 4) (eql (second e) 32)
                (consp (third e)) (eq (car (third e)) 'lambda)
                (consp (second (third e))) (= (length (second (third e))) 1))
           (let ((xvar (first (second (third e))))
                 (cur (third (third e)))
                 (src (fourth e)))
             ;; Unwrap nested (wrap 32 ...) and single-binding LET/LET* aliasing (lane-le 32 SRC ivar)
             (loop
               (cond ((and (consp cur) (eq (car cur) 'wrap) (= (length cur) 3) (eql (second cur) 32))
                      (setq cur (third cur)))
                     ((and (consp cur) (member (car cur) '(let let*)) (= (length cur) 3)
                           (consp (second cur)) (= (length (second cur)) 1) (consp (first (second cur))))
                      (let ((v (first (first (second cur)))) (val (second (first (second cur)))))
                        (cond ((and (consp val) (eq (car val) 'lane-le) (= (length val) 4)
                                    (eql (second val) 32) (eq (fourth val) xvar))
                               (setq src (third val) xvar v cur (third cur)))
                              ((eq val xvar)
                               (setq xvar v cur (third cur)))
                              (t (return)))))
                     (t (return))))
             ;; the lane's wrap taken into the IF's other arm, as SIMP writes it
             (when (and (consp cur) (eq (car cur) 'if) (= (length cur) 4) (consp (fourth cur))
                        (eq (car (fourth cur)) 'wrap) (= (length (fourth cur)) 3) (eql (second (fourth cur)) 32))
               (setq cur (list 'if (second cur) (third cur) (third (fourth cur)))))
             (when (and (consp cur) (eq (car cur) 'if) (= (length cur) 4)
                        (eql (third cur) #xFFFFFFFF)
                        (consp (fourth cur)) (eq (car (fourth cur)) 'ash) (= (length (fourth cur)) 3)
                        (eql (third (fourth cur)) 23)
                        (consp (second (fourth cur))) (eq (car (second (fourth cur))) 'aref)
                        (= (length (second (fourth cur))) 3)
                        (symbolp (second (second (fourth cur))))
                        (boundp (second (second (fourth cur))))
                        (vectorp (symbol-value (second (second (fourth cur))))))
               (let* ((tbl-sym (second (second (fourth cur))))
                      (vec (symbol-value tbl-sym))
                      (idx-e (third (second (fourth cur))))
                      (b (gensym "B")) (xv (gensym "X")) (l0 (gensym "L0")) (l1 (gensym "L1")))
                 (cond
                   ((and (= (length vec) 256)
                         (every (lambda (v) (and (integerp v) (<= 256 v 511))) vec)
                         (or (equal (second cur) `(= (bit-at ,xvar 31) 0))
                             (equal (second cur) `(= (ash ,xvar -31) 0)))
                         (or (equal idx-e `(bit-field ,xvar 23 8))
                             (equal idx-e `(logand (ash ,xvar -23) 255))))
                    (let* ((idx-v `(vmap 32 (lambda (,xv) (logand (ash ,xv -23) 255)) ,src))
                           (lo-v `(vmap 8 (lambda (,b) (logand (aref ,tbl-sym ,b) 255)) ,idx-v)))
                      (list (wrap-out
                             `(vmap 32 (lambda (,xv ,l0)
                                         (if (> (sext 32 0) (sext 32 ,xv))
                                             (wrap 32 (ash (logior 256 (logand ,l0 255)) 23))
                                             #xFFFFFFFF))
                                    ,src ,lo-v)))))
                   ((and (= (length vec) 384)
                         (every (lambda (v) (and (integerp v) (<= 256 v 511))) vec)
                         (or (equal (second cur) `(= (bit-field ,xvar 30 2) 0))
                             (equal (second cur) `(= (ash ,xvar -30) 0)))
                         (let ((ie (if (and (consp idx-e) (eq (car idx-e) 'logand) (eql (third idx-e) 511))
                                       (second idx-e) idx-e)))
                           (and (consp ie) (eq (car ie) '-) (eql (third ie) 128))))
                    (let* ((idx-v `(vmap 32 (lambda (,xv) (logand (ash ,xv -23) 255)) ,src))
                           (lo0-v `(vmap 8 (lambda (,b) (logand (aref ,tbl-sym (logand ,b 127)) 255)) ,idx-v))
                           (lo1-v `(vmap 8 (lambda (,b) (logand (aref ,tbl-sym (+ ,b 128)) 255)) ,idx-v)))
                      (list (wrap-out
                             `(vmap 32 (lambda (,xv ,l0 ,l1)
                                         (if (= (ash ,xv -30) 0)
                                             #xFFFFFFFF
                                             (wrap 32 (ash (logior 256
                                                                   (logand (if (> (sext 32 0) (sext 32 ,xv)) ,l1 ,l0)
                                                                           255))
                                                           23))))
                                    ,src ,lo0-v ,lo1-v))))))))))))))

  (defun fp-lane-fma-rule-form (expr w host-fn)
    "Arch-neutral 32-bit lane FMA / negated-FMA rule (first NaN of A, B, C quieted, default NaN #x7FC00000
     on invalid, optional fftz) lowered via HOST-FN (op fmt mode args -> (values host-x ind own)).
     Handles both (ffma :f32 M A C B) and (if (fnan-p :f32 R) R (logxor R #x80000000)) where
     R = (ffma :f32 M A C (logxor B #x80000000))."
    (when (and (= w 32) (consp expr) (eq (car expr) 'if) (= (length expr) 4))
      (destructuring-bind (test nan rest) (cdr expr)
        (let* ((tail (if (and (consp rest) (eq (car rest) 'wrap) (eql (second rest) 32)) (third rest) rest))
               (flush (and (consp tail) (eq (car tail) 'fftz) (eq (second tail) :f32)))
               (body (if flush (third tail) tail))
               (negated nil)
               (op-form body))
          ;; Negated FMA: (if (fnan-p :f32 R) R (logxor R #x80000000))
          (when (and (consp body) (eq (car body) 'if) (= (length body) 4)
                     (consp (second body)) (eq (car (second body)) 'fnan-p) (eq (second (second body)) :f32)
                     (equal (third body) (third (second body)))
                     (consp (fourth body)) (eq (car (fourth body)) 'logxor) (= (length (fourth body)) 3)
                     (or (and (equal (second (fourth body)) (third body)) (eql (third (fourth body)) #x80000000))
                         (and (equal (third (fourth body)) (third body)) (eql (second (fourth body)) #x80000000))))
            (setq negated t op-form (third body)))
          (when (and (consp op-form) (eq (car op-form) 'ffma) (= (length op-form) 6)
                     (eq (second op-form) :f32) (keywordp (third op-form)))
            (destructuring-bind (fmt mode a c raw-b) (cdr op-form)
              (declare (ignore fmt))
              (let ((b (if (and negated (consp raw-b) (eq (car raw-b) 'logxor) (= (length raw-b) 3))
                           (cond ((eql (third raw-b) #x80000000) (second raw-b))
                                 ((eql (second raw-b) #x80000000) (third raw-b))
                                 (t raw-b))
                           raw-b)))
                (multiple-value-bind (nops nfmt) (fp-nan-disjunction-ops test 'fnan-p)
                  (when (and (eq nfmt :f32) (equal nops (list a b c))
                             (equal nan `(fquiet :f32 (if (fnan-p :f32 ,a) ,a (if (fnan-p :f32 ,b) ,b ,c)))))
                  (multiple-value-bind (x ind own) (funcall host-fn 'ffma :f32 mode (list a c raw-b))
                    ;; OWN: the host's own choice among NaN operands, taken where its invalid NaN is the rule's
                    (when (and x (or (not own) (eql ind #x7FC00000)))
                      (let* ((nanp (lambda (v) `(> (logand ,v #x7FFFFFFF) #x7F800000)))
                             (out0 (if flush `(if (= (logand ,x #x7F800000) 0) (logand ,x #x80000000) ,x) x))
                             (out (if negated `(logxor ,out0 #x80000000) out0)))
                        (list
                         (cond (negated
                                `(if ,(funcall nanp a) (logior ,a #x00400000)
                                     (if ,(funcall nanp b) (logior ,b #x00400000)
                                         (if ,(funcall nanp c) (logior ,c #x00400000)
                                             (if (= ,x ,ind) #x7FC00000 ,out)))))
                               (own `(if ,(funcall nanp a) (logior ,a #x00400000)
                                         (if ,(funcall nanp b) (logior ,b #x00400000) ,out)))
                               (t (let ((x1 `(if (= ,x ,ind)
                                                 (if (= ,a ,ind) ,x (if (= ,c ,ind) ,x (if (= ,b ,ind) ,x #x7FC00000)))
                                                 ,out)))
                                    `(if ,(funcall nanp a) ,x1
                                         (if ,(funcall nanp b)
                                             (if ,(funcall nanp c) (logior ,b #x00400000) ,x1)
                                             ,x1))))))))))))))))))

;; ---- a fused result rounded to odd and narrowed to a single, from results to nearest ----------------------
  ;; A single-precision fused multiply-add of doubles is x = a*c + b rounded once: x rounded to odd in binary64,
  ;; then to nearest even in binary32 [BOLDO08]. A host that rounds to nearest alone has r = RN(x), and x - r is
  ;; exact as a sum of doubles [BoldoMuller11, Algorithm 4, ErrFma]: with p = RN(a*c), q = a*c - p, TwoSum(b, q) =
  ;; s1 + e1 and TwoSum(p, s1) = s2 + e2, it is ((s2 - r) + e2) + e1, the inner two exact. Its rounded sum e has the
  ;; sign of x - r, and is 0 only where that is. r is one of the two doubles about an inexact x, so x rounded to odd
  ;; is r where r's last bit is set and else r's neighbour on e's side: one less in magnitude where e's sign is not
  ;; r's, then the last bit set, gives both.
  ;; The rule is the narrowed value's, not the double's, so it needs none of ErrFma's bounds on the exponents:
  ;;  - an error below the subnormals (|a*c| < 2^-968, where q may be inexact) matters only where |x| is a single
  ;;    or half the least one, |r| >= 2^-150: r is b there, and p + q has a*c's sign, unless p is a zero. So p's last
  ;;    bit is set where it is a zero of two operands that are not (the first guard). Under 2^-150 every double of
  ;;    x's sign narrows to that zero, and r has x's sign, a zero too;
  ;;  - where p or a sum overflows with r finite, |r| >= 2^970 and each neighbour of r narrows to the infinity;
  ;;  - e an infinity or a NaN (r one, or an overflow above) takes no step (the second guard): an infinity's
  ;;    neighbour is a NaN, and hosts differ in the sign of an invalid operation's NaN.
  ;; It holds in no other mode of the narrowing: a directed one reads the values under 2^-150. The same step takes a
  ;; sum's, a product's or a root's error (TwoSum, fma(a, b, -r), fma(-r, r, a)), but not a quotient's fma(-r, b, a):
  ;; that falls under the subnormals where a and b are both small and r is not, and its sign is then lost.

  (defun fp-fused-odd-steps (a c b prim name)
    "-> the value (above) that narrows to nearest even as A*C + B rounded to odd does, over the steps ((name . form)
     ...), the second value: (PRIM op . args) the form of a binary64 operation to nearest (nil: none), (NAME k) the
     k-th step's name; nil without a form"
    (let ((k 0) (steps nil) (ok t) (sign (ash 1 63)))
      (labels ((mag (x) `(logand ,x #x7FFFFFFFFFFFFFFF))
               (bind (form)
                 (let ((n (funcall name (incf k)))) (if form (push (cons n form) steps) (setq ok nil)) n))
               (op (o x y) (bind (funcall prim o x y)))
               (two (x y)
                 (let* ((s (op 'fadd x y)) (v (op 'fsub s x)))
                   (cons s (op 'fadd (op 'fsub x (op 'fsub s v)) (op 'fsub y v))))))
        (let* ((r (bind (funcall prim 'ffma a c b)))
               (p (op 'fmul a c))
               (q (bind (funcall prim 'ffma a c `(logxor ,p ,sign))))
               (nonzero (bind `(if (= ,(mag p) 0) (if (= ,(mag a) 0) ,p (if (= ,(mag c) 0) ,p (logior ,p 1))) ,p)))
               (t1 (two b q))
               (t2 (two nonzero (car t1)))
               (e (op 'fadd (op 'fadd (op 'fsub (car t2) r) (cdr t2)) (cdr t1))))
          (and ok (values `(if (< (wrap 64 (- ,(mag e) 1)) #x7FEFFFFFFFFFFFFF)
                               (logior (wrap 64 (- ,r (ash (logxor ,r ,e) -63))) 1)
                               ,r)
                          (nreverse steps)))))))

  (defun fp-fused-single-steps (a c b prim cvt name)
    "-> the name of the binary64 of A*C + B rounded once to nearest even in binary32, and its steps
     (FP-FUSED-ODD-STEPS): (CVT to from x) the form of a conversion to nearest"
    (multiple-value-bind (odd steps) (fp-fused-odd-steps a c b prim name)
      (let* ((o (funcall name 0)) (s (funcall name -1))
             (narrow (and odd (funcall cvt :f32 :f64 o)))
             (wide (and narrow (funcall cvt :f64 :f32 narrow))))
        (and wide (values s (append steps (list (cons o odd) (cons s wide))))))))

  (defun fp-fused-odd (a c b)
    "FP-FUSED-ODD-STEPS in the core vocabulary, one LET*"
    (multiple-value-bind (odd steps)
        (fp-fused-odd-steps a c b (lambda (op &rest args) `(,op :f64 :rne ,@args))
                            (lambda (k) (intern (format nil "%ODD~D" k) :core)))
      `(let* ,(mapcar (lambda (s) (list (car s) (cdr s))) steps) ,odd)))

  (defun fp-odd-operation (odd mode simp-fn)
    "the operation Z, (OP :f64 :rtz . ARGS), that ODD rounds to odd [BOLDO08]: Z with its last bit set where it is
     inexact, and OP in MODE where Z is a zero; nil for another form (SIMP-FN: the caller's normal form)"
    (let ((z (and (consp odd) (eq (car odd) 'if) (consp (third odd)) (eq (car (third odd)) 'logior)
                  (second (third odd)))))
      (and (consp z) (eq (third z) :rtz)
           (equal (funcall simp-fn odd)
                  (funcall simp-fn `(if (/= (logand (fflags ,(first z) :f64 :rtz ,@(cdddr z)) +fflag-inexact+) 0)
                                        (logior ,z 1)
                                        (if (fzero-p :f64 ,z) (,(first z) :f64 ,mode ,@(cdddr z)) ,z))))
           z)))

  (defun fp-fused-single (form simp-fn)
    "FORM, (fcvt :f32 :f64 :rne ODD) of a fused multiply-add rounded to odd, from results to nearest; nil for
     another form"
    (let ((z (fp-odd-operation (fifth form) :rne simp-fn)))
      (and z (eq (car z) 'ffma) `(fcvt :f32 :f64 :rne ,(apply #'fp-fused-odd (cdddr z))))))

  (defun fp-fused-odd-edges ()
    "operands (a c b) of FP-FUSED-ODD at its edges, in every sign: an exact result, a zero one, a power of two with
     the error on its other side (1 less 2^-60, which no guard's loss shows: a step there moves the double by far
     less than half a unit of the single), ties of the narrowing (at 1, at half the least single, at the largest)
     broken by a product that is tiny, rounds to a zero or is under the subnormals, a product whose own error
     decides, cancellations, a product or a sum past the largest double, infinities and NaNs"
    (flet ((p2 (e &optional (m 0)) (logior (ash (+ 1023 e) 52) m)))
      (let* ((one (p2 0)) (max #x7FEFFFFFFFFFFFFF) (inf #x7FF0000000000000) (nan #x7FF8000000000001)
             (tie (p2 0 #x10000000)) (up (p2 0 1))
             (ties (list 0 tie (p2 0 #x30000000) (p2 -150) (p2 -149 (ash 1 51)) (p2 127 #xFFFFFF0000000) (p2 -600)))
             (edges (append
                     (loop for (a c) in (list (list (p2 -600) (p2 -600)) (list (p2 -537) (p2 -538)) (list (p2 -80) one)
                                              (list (p2 -537 1) (p2 -537 1)))
                           append (mapcar (lambda (b) (list a c b)) ties))
                     (list (list one one (p2 -60)) (list one one one) (list 0 one 0) (list tie one (p2 -80))
                           (list tie up (p2 -52)) (list tie up (p2 -52 (ash 1 29))) (list up up (p2 0 2))
                           (list (p2 0 (ash 1 22)) (p2 -1 (- (ash 1 52) (ash 1 23))) one)
                           (list (p2 1023) (p2 1) max) (list (p2 1023) (p2 0 (ash 1 51)) max) (list max max max)
                           (list max one max) (list inf one one) (list inf one inf) (list inf 0 one) (list one one inf)
                           (list nan one one) (list one one nan) (list one one #x7FF0000000000001)))))
        (loop for (a c b) in edges
              append (loop for s below 8
                           collect (list (logxor a (ash (logand s 1) 63)) (logxor c (ash (bit-at s 1) 63))
                                         (logxor b (ash (bit-at s 2) 63))))))))

  (defun fp-fused-odd-differences (tuples &optional (spell #'fp-fused-odd))
    "-> (the operands where they differ . the operands taken): A*C + B rounded to odd and narrowed to nearest even
     against the form (SPELL a c b) narrowed so, at the edges, at each (a c b) of TUPLES, and at its a and c with a
     b that cancels their product but for its last bits"
    (let ((want (eval `(function (lambda (a c b)
                         (let ((z (ffma :f64 :rtz a c b)))
                           (fcvt :f32 :f64 :rne
                                 (if (/= (logand (fflags ffma :f64 :rtz a c b) +fflag-inexact+) 0) (logior z 1)
                                     (if (fzero-p :f64 z) (ffma :f64 :rne a c b) z))))))))
          (got (eval `(function (lambda (a c b) (fcvt :f32 :f64 :rne ,(funcall spell 'a 'c 'b))))))
          (all (append (fp-fused-odd-edges)
                       (loop for (a c b) in tuples
                             collect (list a c b)
                             collect (list a c (logxor (fmul :f64 :rne a c) (ash 1 63) (logand b 3)))))))
      (cons (remove-if (lambda (x) (eql (apply want x) (apply got x))) all) all)))

  (defun fp-directed-fadd64-p (x)
    "Does expression DAG X contain a direct (fadd :f64 :rup/:rtz ...)?"
    (let ((seen (make-hash-table :test 'eq)))
      (labels ((walk (e)
                 (when (and (consp e) (not (eq (car e) 'quote)) (not (gethash e seen)))
                   (setf (gethash e seen) t)
                   (or (and (eq (car e) 'fadd) (eq (second e) :f64) (member (third e) '(:rup :rtz)))
                       (walk (car e))
                       (walk (cdr e))))))
        (walk x))))

  (defun fp-truncated-single-p (x)
    "Does expression DAG X hold an arithmetic operation on singles toward zero, and no such sum of doubles?"
    (let ((seen (make-hash-table :test 'eq)) (single nil))
      (labels ((walk (e)
                 (when (and (consp e) (not (eq (car e) 'quote)) (not (gethash e seen)))
                   (setf (gethash e seen) t)
                   (when (and (eq (car e) 'fadd) (eq (second e) :f64)) (return-from fp-truncated-single-p nil))
                   (when (and (member (car e) '(fadd fsub fmul fdiv fsqrt ffma)) (eq (second e) :f32) (eq (third e) :rtz))
                     (setq single t))
                   (walk (car e))
                   (walk (cdr e)))))
        (walk x)
        single)))

  (defun fp-default-nan-form (expr q exact-fn)
    "Rewrite a :default-nan guest float op (if NAN-TEST Q (if (fnan-p FMT OP) Q TAIL)) or
     (if (fnan-p FMT OP) Q TAIL), where TAIL is OP or (fftz FMT OP), into
     (if (> (logand X MAG) INF) Q [TAIL with X]), where X is the host exact tile of OP."
    (labels ((same-const-p (v) (or (eql v q) (and (symbolp v) (constantp v) (eql (symbol-value v) q))))
           (match-inner (inner test)
             (when (and (consp inner) (eq (car inner) 'if) (= (length inner) 4) (same-const-p (third inner))
                        (consp (second inner)) (eq (car (second inner)) 'fnan-p) (= (length (second inner)) 3))
               (let* ((fmt (second (second inner)))
                      (op (third (second inner)))
                      (tail (fourth inner))
                      (flush (and (consp tail) (eq (car tail) 'fftz) (= (length tail) 3)
                                  (eq (second tail) fmt) (equal (third tail) op))))
                 (when (and (member fmt '(:f32 :f64)) (or flush (equal tail op))
                            (consp op) (member (car op) '(fadd fsub fmul fdiv fsqrt))
                            (eq (second op) fmt) (keywordp (third op)))
                   (let ((ok (if (null test)
                                 t
                                 (multiple-value-bind (nops nfmt) (fp-nan-disjunction-ops test 'fnan-p)
                                   (let ((args (cdddr op)))
                                     (and (eq nfmt fmt) (= (length nops) (length args))
                                          (every (lambda (a) (member a nops :test #'equal)) args)))))))
                     (when ok
                       (let ((x (funcall exact-fn op)))
                         (when x
                           (destructuring-bind (mag inf quiet) (fp-fmt-bits fmt)
                             (declare (ignore quiet))
                             (list `(if (> (logand ,x ,mag) ,inf)
                                        ,q
                                        ,(if flush `(fftz ,fmt ,x) x)))))))))))))
      (when (and (consp expr) (eq (car expr) 'if) (= (length expr) 4) (same-const-p (third expr)))
        (or (match-inner expr nil)
            (match-inner (fourth expr) (second expr))))))

  (defun float-call-p (x)
    "Is X a call of one of core's float primitives (second arg a known float format keyword)?"
    (and (consp x) (symbolp (car x)) (consp (cdr x)) (keywordp (second x))
         (assoc (second x) *float-formats*) t))

  (defun has-float-call-p (x)
    "Does X contain a call of one of core's float primitives (possibly inside LET/PROGN/IF)?"
    (cond ((atom x) nil)
          ((eq (car x) 'quote) nil)
          ((float-call-p x) t)
          ((and (member (car x) '(let let*)) (consp (cdr x)) (listp (second x)))
           (or (some (lambda (b) (and (consp b) (has-float-call-p (second b)))) (second x))
               (some #'has-float-call-p (cddr x))))
          ((member (car x) '(progn block))
           (some #'has-float-call-p (if (eq (car x) 'block) (cddr x) (cdr x))))
          ((and (eq (car x) 'if) (consp (cdr x)))
           (or (has-float-call-p (third x)) (and (cdddr x) (has-float-call-p (fourth x)))))
          (t nil)))

  (defun fp-mode-operands (form)
    "The operands of FORM, (OP FMT MODE . ARGS) of fadd fsub fmul fdiv (two) or fsqrt (one) in :f32 or
     :f64 with a constant MODE; nil for another form."
    (when (and (consp form) (member (second form) '(:f32 :f64)) (keywordp (third form)))
      (let ((args (cdddr form)))
        (case (car form)
          ((fadd fsub fmul fdiv) (and (= (length args) 2) args))
          (fsqrt (and (= (length args) 1) args))
          (t nil)))))

  (defun fp-snan-first-arm-p (fmt test nan ops simp-fn)
    "Are TEST and NAN the :snan-first rule of OPS (one or two operands of FMT)?"
    (let ((a (first ops)) (b (second ops)) (w (if (eq fmt :f32) 32 64)))
      (flet ((same (x forms) (member (funcall simp-fn x) (mapcar simp-fn forms) :test #'equal)))
        (if b
            (let ((q `(fquiet ,fmt (if (fsnan-p ,fmt ,a) ,a (if (fsnan-p ,fmt ,b) ,b (if (fnan-p ,fmt ,a) ,a ,b))))))
              (and (same test (list `(if (fnan-p ,fmt ,a) (fnan-p ,fmt ,a) (fnan-p ,fmt ,b))))
                   (same nan (list q `(wrap ,w ,q)))
                   t))
            (and (same test (list `(fnan-p ,fmt ,a)))
                 (same nan (list `(fquiet ,fmt ,a) `(wrap ,w (fquiet ,fmt ,a))))
                 t)))))

  (defun fp-mode-nan-dispatch (expr isa exact-fn simp-fn &optional lane-w)
    "Match a guest's binary32/binary64 NaN-rule form under ISA's declared float mode (:default or :snan-first)
     against host exact tile callback EXACT-FN (op -> values x ind own). When LANE-W is non-nil, operates
     on a vector lane of width LANE-W."
    (let ((rule (and isa (float-mode-key isa :nan-rule))))
      (cond
        ((and (null lane-w) (eq rule :default) (consp expr) (eq (car expr) 'if) (= (length expr) 4)
              (or (and (consp (second expr)) (eq (car (second expr)) 'fnan-p))
                  (and (consp (fourth expr)) (eq (car (fourth expr)) 'if)
                       (consp (second (fourth expr))) (eq (car (second (fourth expr))) 'fnan-p))))
         (let* ((fnan (if (and (consp (second expr)) (eq (car (second expr)) 'fnan-p))
                          (second expr)
                          (second (fourth expr))))
                (q (float-mode-default-nan isa (second fnan))))
           (when q
             (mapcar simp-fn (fp-default-nan-form expr q (lambda (op) (values (funcall exact-fn op))))))))
        ((and (eq rule :snan-first) (consp expr) (eq (car expr) 'if) (= (length expr) 4))
         (destructuring-bind (test nan raw-tail) (cdr expr)
           (let* ((tail (if (and lane-w (consp raw-tail) (eq (car raw-tail) 'wrap) (eql (second raw-tail) lane-w))
                            (third raw-tail) raw-tail))
                  (ops (fp-mode-operands tail))
                  (fmt (and ops (second tail)))
                  (q (and fmt (or (null lane-w) (= lane-w (if (eq fmt :f32) 32 64)))
                          (float-mode-default-nan isa fmt))))
             (cond
               ((and ops q (fp-snan-first-arm-p fmt test nan ops simp-fn))
                (multiple-value-bind (x ind own) (funcall exact-fn tail)
                  (when (and x (or (null lane-w) (not own)))
                    (let ((rep (fp-snan-first-repair-form fmt ops x ind q (not (null lane-w)))))
                      (list (if lane-w rep (funcall simp-fn rep)))))))
               ((and (consp tail) (eq (car tail) 'if))
                (multiple-value-bind (nops nfmt) (fp-nan-disjunction-ops test 'fnan-p)
                  (when (and nfmt (or (null lane-w) (= lane-w (if (eq nfmt :f32) 32 64)))
                             (= (length nops) 2) (fp-snan-first-arm-p nfmt test nan nops simp-fn))
                    (let ((res (fp-guarded-nan-tree expr nfmt (first nops) (second nops)
                                                    (lambda (leaf) (values (funcall exact-fn leaf)))
                                                    lane-w)))
                      (if lane-w res (mapcar simp-fn res)))))))))))))

  (defun fp-cmp-clean (x)
    "Simplify inlined IEEE float compare decision trees to core FEQ/FLT/FLE predicates
     (exact, including NaN semantics: IEEE FEQ/FLT/FLE return 0 on any NaN)."
    (cond
      ((or (atom x) (eq (car x) 'quote)) x)
      (t
       (let ((x (cons (car x) (mapcar #'fp-cmp-clean (cdr x)))))
         (cond
           ((and (eq (car x) 'if) (= (length x) 4)
                 (consp (second x)) (eq (car (second x)) '=) (eql (third (second x)) 1)
                 (consp (second (second x))) (eq (car (second (second x))) 'if)
                 (eql (third (second (second x))) 1) (eql (fourth (second (second x))) 0))
            (fp-cmp-clean `(if ,(second (second (second x))) ,(third x) ,(fourth x))))
           ((and (eq (car x) 'or) (= (length x) 3)
                 (consp (second x)) (eq (car (second x)) '=) (eql (third (second x)) 1)
                 (consp (third x)) (eq (car (third x)) '=) (eql (third (third x)) 1)
                 (consp (second (second x))) (consp (second (third x))))
            (let ((p1 (second (second x))) (p2 (second (third x))))
              (cond ((and (eq (car p1) 'feq) (eq (car p2) 'flt) (eq (second p1) (second p2))
                          (or (and (equal (third p1) (third p2)) (equal (fourth p1) (fourth p2)))
                              (and (equal (third p1) (fourth p2)) (equal (fourth p1) (third p2)))))
                     `(= (fle ,(second p2) ,(third p2) ,(fourth p2)) 1))
                    ((and (eq (car p2) 'feq) (eq (car p1) 'flt) (eq (second p1) (second p2))
                          (or (and (equal (third p1) (third p2)) (equal (fourth p1) (fourth p2)))
                              (and (equal (third p1) (fourth p2)) (equal (fourth p1) (third p2)))))
                     `(= (fle ,(second p1) ,(third p1) ,(fourth p1)) 1))
                    (t x))))
           ((and (eq (car x) 'or) (= (length x) 3)
                 (consp (second x)) (eq (car (second x)) 'if)
                 (consp (third x)) (eq (car (third x)) 'if)
                 (equal (second (second x)) (second (third x))))
            (fp-cmp-clean `(if ,(second (second x))
                               (or ,(third (second x)) ,(third (third x)))
                               (or ,(fourth (second x)) ,(fourth (third x))))))
           ((and (eq (car x) 'if) (= (length x) 4) (null (third x))
                 (consp (second x)) (eq (car (second x)) 'or) (= (length (second x)) 3)
                 (consp (second (second x))) (eq (car (second (second x))) 'fnan-p)
                 (consp (third (second x))) (eq (car (third (second x))) 'fnan-p)
                 (eq (second (second (second x))) (second (third (second x))))
                 (consp (fourth x)) (eq (car (fourth x)) 'if) (= (length (fourth x)) 4))
            (let* ((fmt (second (second (second x))))
                   (a (third (second (second x))))
                   (b (third (third (second x))))
                   (inner (fourth x)))
              (cond
                ((and (equal (second inner) `(= (feq ,fmt ,a ,b) 1))
                      (eq (third inner) t) (null (fourth inner)))
                 `(= (feq ,fmt ,a ,b) 1))
                ((and (equal (second inner) `(= (feq ,fmt ,a ,b) 1))
                      (eq (third inner) t)
                      (consp (fourth inner)) (eq (car (fourth inner)) 'if)
                      (equal (second (fourth inner)) `(= (flt ,fmt ,a ,b) 1))
                      (null (third (fourth inner))) (eq (fourth (fourth inner)) t))
                 `(= (fle ,fmt ,b ,a) 1))
                ((and (equal (second inner) `(= (feq ,fmt ,a ,b) 1))
                      (null (third inner))
                      (consp (fourth inner)) (eq (car (fourth inner)) 'if)
                      (equal (second (fourth inner)) `(= (flt ,fmt ,a ,b) 1))
                      (null (third (fourth inner))) (eq (fourth (fourth inner)) t))
                 `(= (flt ,fmt ,b ,a) 1))
                ((and (equal (second inner) `(= (feq ,fmt ,a ,b) 1))
                      (null (third inner))
                      (consp (fourth inner)) (eq (car (fourth inner)) 'if)
                      (equal (second (fourth inner)) `(= (flt ,fmt ,a ,b) 1))
                      (eq (third (fourth inner)) t) (null (fourth (fourth inner))))
                 `(= (flt ,fmt ,a ,b) 1))
                ((and (equal (second inner) `(= (feq ,fmt ,a ,b) 1))
                      (eq (third inner) t)
                      (consp (fourth inner)) (eq (car (fourth inner)) 'if)
                      (equal (second (fourth inner)) `(= (flt ,fmt ,a ,b) 1))
                      (eq (third (fourth inner)) t) (null (fourth (fourth inner))))
                 `(= (fle ,fmt ,a ,b) 1))
                (t x))))
           ((and (eq (car x) 'if) (= (length x) 4)
                 (consp (second x)) (eq (car (second x)) 'if))
            (let ((c (second (second x))) (a (third (second x))) (b (fourth (second x))))
              (cond ((and (eq a t) (null b)) (fp-cmp-clean `(if ,c ,(third x) ,(fourth x))))
                    ((and (null a) (eq b t)) (fp-cmp-clean `(if ,c ,(fourth x) ,(third x))))
                    (t x))))
           ((and (eq (car x) 'if) (= (length x) 4) (eql (third x) 1) (eql (fourth x) 0)
                 (consp (second x)) (eq (car (second x)) '=) (eql (third (second x)) 1)
                 (consp (second (second x))) (member (car (second (second x))) '(feq flt fle)))
            (second (second x)))
           (t x))))))

  (defun fp-strip-nan-guard (x)
    "Strip an outer NaN-propagation guard (IF (OR (FNAN-P ...) ...) nan-branch core-op) from an inlined
     FP expression, returning (values core-expr finite-p). Exact expressions without a NaN guard return
     (values x nil)."
    (labels ((has-fnan (e)
               (cond ((eq e 'fnan-p) t)
                     ((atom e) nil)
                     ((eq (car e) 'quote) nil)
                     (t (or (has-fnan (car e)) (has-fnan (cdr e))))))
             (nan-guard-p (c)
               (and (consp c)
                    (or (eq (car c) 'fnan-p)
                        (and (eq (car c) 'or) (every #'nan-guard-p (cdr c)))))))
      (cond
        ((and (consp x) (eq (car x) 'if) (= (length x) 4) (nan-guard-p (second x))
              (not (has-fnan (fourth x))))
         (values (fourth x) t))
        ((and (consp x) (member (car x) '(fneg fabs)) (= (length x) 3))
         (multiple-value-bind (inner fin) (fp-strip-nan-guard (third x))
           (values (list (car x) (second x) inner) fin)))
        ((and (consp x) (eq (car x) 'wrap) (= (length x) 3))
         (multiple-value-bind (inner fin) (fp-strip-nan-guard (third x))
           (values (list 'wrap (second x) inner) fin)))
        ((and (consp x) (eq (car x) 'if) (= (length x) 4)
              (consp (second x)) (eq (car (second x)) 'and) (has-fnan (second x)))
         (multiple-value-bind (inner fin) (fp-strip-nan-guard (fourth x))
           (if fin (values inner t) (values x nil))))
        (t (values x nil)))))

  (defun fp-clean-wraps (x)
    "Remove redundant (wrap 32/64 ...) around core FP primitives whose result already has that width."
    (cond
      ((or (atom x) (eq (car x) 'quote)) x)
      (t
       (let ((x (cons (car x) (mapcar #'fp-clean-wraps (cdr x)))))
         (cond
           ((and (eq (car x) 'wrap) (= (length x) 3) (integerp (second x)) (consp (third x)))
            (let* ((w (second x)) (e (third x))
                   (ew (cond ((and (member (car e) '(fadd fsub fmul fdiv fsqrt ffma fmax fmin fabs fneg fround-int int-to-f))
                                   (member (second e) '(:f32 :f64)))
                              (if (eq (second e) :f32) 32 64))
                             ((and (eq (car e) 'fcvt) (member (second e) '(:f32 :f64)))
                              (if (eq (second e) :f32) 32 64))
                             ((and (eq (car e) 'wrap) (eql (second e) w)) w)
                             (t nil))))
              (if (eql ew w) e x)))
           ((and (eq (car x) 'wrap) (eql (second x) 31) (= (length x) 3))
            `(fabs :f32 ,(if (and (consp (third x)) (eq (car (third x)) 'wrap) (eql (second (third x)) 32))
                             (third (third x)) (third x))))
           ((and (eq (car x) 'wrap) (eql (second x) 63) (= (length x) 3))
            `(fabs :f64 ,(if (and (consp (third x)) (eq (car (third x)) 'wrap) (eql (second (third x)) 64))
                             (third (third x)) (third x))))
           ((and (eq (car x) 'logxor) (= (length x) 3) (eql (third x) #x80000000))
            `(fneg :f32 ,(if (and (consp (second x)) (eq (car (second x)) 'wrap) (eql (second (second x)) 32))
                             (third (second x)) (second x))))
           ((and (eq (car x) 'logxor) (= (length x) 3) (eql (third x) #x8000000000000000))
            `(fneg :f64 ,(if (and (consp (second x)) (eq (car (second x)) 'wrap) (eql (second (second x)) 64))
                             (third (second x)) (second x))))
           (t x))))))

  (defun fp-invalid-guard (op fmt args)
    "IEEE 754 invalid-operation predicate for core FP primitive OP on non-NaN ARGS of format FMT."
    (case op
      (fadd (destructuring-bind (a b) args
              `(and (finf-p ,fmt ,a) (finf-p ,fmt ,b) (/= (fsign ,fmt ,a) (fsign ,fmt ,b)))))
      (fsub (destructuring-bind (a b) args
              `(and (finf-p ,fmt ,a) (finf-p ,fmt ,b) (= (fsign ,fmt ,a) (fsign ,fmt ,b)))))
      (fmul (destructuring-bind (a b) args
              `(or (and (finf-p ,fmt ,a) (fzero-p ,fmt ,b))
                   (and (fzero-p ,fmt ,a) (finf-p ,fmt ,b)))))
      (fdiv (destructuring-bind (a b) args
              `(or (and (fzero-p ,fmt ,a) (fzero-p ,fmt ,b))
                   (and (finf-p ,fmt ,a) (finf-p ,fmt ,b)))))
      (fsqrt (destructuring-bind (a) args
               `(and (not (fzero-p ,fmt ,a)) (= (fsign ,fmt ,a) 1))))
      (ffma (destructuring-bind (a b c) args
              `(or (and (finf-p ,fmt ,a) (fzero-p ,fmt ,b))
                   (and (fzero-p ,fmt ,a) (finf-p ,fmt ,b))
                   (and (or (finf-p ,fmt ,a) (finf-p ,fmt ,b))
                        (finf-p ,fmt ,c)
                        (/= (logxor (fsign ,fmt ,a) (fsign ,fmt ,b)) (fsign ,fmt ,c))))))
      (t nil)))

  (defun fp-inject-invalid (expr &optional (q32 #x7FC00000) (q64 #x7FF8000000000000))
    "Make IEEE default-NaN invalid-op result explicit around leaf IEEE primitives in EXPR."
    (cond
      ((atom expr) expr)
      ((and (eq (car expr) 'if) (= (length expr) 4))
       `(if ,(second expr) ,(third expr) ,(fp-inject-invalid (fourth expr) q32 q64)))
      ((and (eq (car expr) 'wrap) (= (length expr) 3))
       `(wrap ,(second expr) ,(fp-inject-invalid (third expr) q32 q64)))
      ((and (member (car expr) '(fadd fsub fmul fdiv fsqrt ffma))
            (member (second expr) '(:f32 :f64)) (keywordp (third expr)))
       (let* ((fmt (second expr))
              (qnan (if (eq fmt :f32) q32 q64))
              (inv (fp-invalid-guard (car expr) fmt (cdddr expr))))
         (if inv `(if ,inv ,qnan ,expr) expr)))
      (t expr)))

  (defun fp-rm-keyword (rm)
    "Convert integer rounding-mode index RM (0..4) to core's keyword (:rne :rna :rtz :rup :rdn)."
    (if (and (integerp rm) (<= 0 rm 4)) (nth rm *rounding-modes*) rm))

  (defun fp-canon-rm (expr)
    "Replace integer rounding-mode indices with keywords in core IEEE primitives and fold (logxor x 0)."
    (cond
      ((or (atom expr) (eq (car expr) 'quote)) expr)
      (t
       (let ((x (cons (car expr) (mapcar #'fp-canon-rm (cdr expr)))))
         (cond
           ((and (member (car x) '(fadd fsub fmul fdiv fsqrt ffma fround-int int-to-f))
                 (>= (length x) 4) (member (second x) '(:f32 :f64)) (integerp (third x)))
            (list* (car x) (second x) (fp-rm-keyword (third x)) (cdddr x)))
           ((and (eq (car x) 'fcvt-to-int) (= (length x) 6) (member (second x) '(:f32 :f64)) (integerp (third x)))
            (list* 'fcvt-to-int (second x) (fp-rm-keyword (third x)) (cdddr x)))
           ((and (eq (car x) 'fcvt) (= (length x) 5) (member (second x) '(:f32 :f64))
                 (member (third x) '(:f32 :f64)) (integerp (fourth x)))
            (list 'fcvt (second x) (third x) (fp-rm-keyword (fourth x)) (fifth x)))
           ((and (eq (car x) 'logxor) (= (length x) 3) (eql (third x) 0)) (second x))
           ((and (eq (car x) 'logxor) (= (length x) 3) (eql (second x) 0)) (third x))
           (t x))))))

  (defun fp-unfold-first-nan (expr)
    "Normalize first-NaN-operand guards (IF (OR/IF (FNAN-P F a) ...) (FQUIET F ...) rest) into nested
     (IF (FNAN-P F a) (FQUIET F a) ...) and merge nested same-QNaN invalid-op guards."
    (labels ((merge-inv (e)
               (if (and (consp e) (eq (car e) 'if) (= (length e) 4) (integerp (third e))
                        (consp (fourth e)) (eq (car (fourth e)) 'if) (= (length (fourth e)) 4)
                        (eql (third (fourth e)) (third e)))
                   (merge-inv `(if (or ,(second e) ,(second (fourth e))) ,(third e) ,(fourth (fourth e))))
                   e))
             (quiet-args (e fmt)
               (let ((inner (if (and (consp e) (eq (car e) 'logand) (= (length e) 3)
                                     (eql (third e) #xFFFFFFFFE0000000))
                                (second e) e)))
                 (when (and (consp inner) (eq (car inner) 'fquiet) (eq (second inner) fmt))
                   (labels ((collect-if (x)
                              (if (and (consp x) (eq (car x) 'if) (= (length x) 4)
                                       (consp (second x)) (eq (car (second x)) 'fnan-p)
                                       (eq (second (second x)) fmt)
                                       (equal (third x) (third (second x))))
                                  (cons (third x) (collect-if (fourth x)))
                                  (list x))))
                     (collect-if (third inner)))))))
      (if (and (consp expr) (eq (car expr) 'if) (= (length expr) 4))
          (multiple-value-bind (ops fmt) (fp-nan-disjunction-ops (second expr) 'fnan-p)
            (let ((qops (and fmt (quiet-args (third expr) fmt))))
              (if (and ops qops (equal (remove-duplicates ops :test #'equal)
                                       (remove-duplicates qops :test #'equal)))
                  (let* ((uniq (remove-duplicates qops :test #'equal :from-end t))
                         (tail (merge-inv (fourth expr)))
                         (cut (and (consp (third expr)) (eq (car (third expr)) 'logand)
                                   (eql (third (third expr)) #xFFFFFFFFE0000000))))
                    (reduce (lambda (v rest)
                              `(if (fnan-p ,fmt ,v)
                                   ,(if cut `(logand (fquiet ,fmt ,v) #xFFFFFFFFE0000000) `(fquiet ,fmt ,v))
                                   ,rest))
                            uniq :from-end t :initial-value tail))
                  (merge-inv expr))))
          expr)))

  (defun fp-project-single-odd (expr)
    "Project a binary64 single-rounded-via-round-to-odd body (fcvt :f64 :f32 :rne (fcvt :f32 :f64 :rne
     <odd-op>)) and its :f64 NaN/invalid guards to canonical :f32 form (exact under single inputs/output)."
    (labels ((odd-op (e)
               (when (and (consp e) (eq (car e) 'fcvt) (eq (second e) :f64) (eq (third e) :f32) (eq (fourth e) :rne)
                          (consp (fifth e)) (eq (car (fifth e)) 'fcvt) (eq (second (fifth e)) :f32)
                          (eq (third (fifth e)) :f64) (eq (fourth (fifth e)) :rne))
                 (let ((odd (fifth (fifth e))))
                   (when (and (consp odd) (eq (car odd) 'if) (= (length odd) 4)
                              (consp (third odd)) (eq (car (third odd)) 'logior) (eql (third (third odd)) 1)
                              (consp (second (third odd)))
                              (member (car (second (third odd))) '(fadd fsub fmul fdiv fsqrt ffma))
                              (eq (second (second (third odd))) :f64))
                     (let ((prim (second (third odd))))
                       (list* (car prim) :f32 :rne
                              (mapcar (lambda (a)
                                        (if (and (consp a) (eq (car a) 'logxor) (= (length a) 3)
                                                 (eql (third a) #x8000000000000000))
                                            `(fneg :f32 ,(second a))
                                            a))
                                      (cdddr prim))))))))
             (to32 (e)
               (cond
                 ((atom e) (if (eql e #x7FF8000000000000) #x7FC00000 e))
                 ((eq (car e) 'quote) e)
                 ((and (eq (car e) 'logand) (= (length e) 3) (eql (third e) #xFFFFFFFFE0000000)
                       (consp (second e)) (eq (car (second e)) 'fquiet) (eq (second (second e)) :f64))
                  `(fquiet :f32 ,(third (second e))))
                 ((and (eq (car e) 'logxor) (= (length e) 3) (eql (third e) #x8000000000000000))
                  `(fneg :f32 ,(to32 (second e))))
                 ((member (car e) '(fnan-p fsnan-p finf-p fzero-p fsign fquiet))
                  (if (eq (second e) :f64) (list* (car e) :f32 (mapcar #'to32 (cddr e))) e))
                 ((odd-op e))
                 (t (cons (car e) (mapcar #'to32 (cdr e)))))))
      (to32 expr)))

  (defun guest-split-trap-core (e trap-place static-fn simp-fn split-fn)
    "split viewed trap expression E into dynamic trap tree and promoted static guards -> (values tree guards),
     :always when every path traps unconditionally; returns E unchanged if nothing static is promoted or dropped"
    (let ((guards nil))
      (labels ((spell (x)
                 (cond ((atom x) x)
                       ((equal x trap-place) 0)
                       ((eq (car x) 'quote) x)
                       ((and (eq (car x) 'b2i) (consp (second x)) (eq (car (second x)) 'if) (= (length (second x)) 4)
                             (or (eq (third (second x)) t) (equal (third (second x)) (second (second x)))))
                        (spell `(logior (b2i ,(second (second x))) (b2i ,(fourth (second x))))))
                       (t (cons (car x) (mapcar #'spell (cdr x))))))
               (flat (x) (if (and (consp x) (eq (car x) 'logior)) (mapcan #'flat (cdr x)) (list x)))
               (always-p (x)
                 (or (and (integerp x) (/= x 0))
                     (and (consp x) (eq (car x) 'logior) (some #'always-p (cdr x)))))
               (guard (g path) (push (if path `(or (not (and ,@(reverse path))) ,g) g) guards))
               (leaf (x path)
                 (let* ((terms (flat x))
                        (dynamic (remove-if static-fn terms)))
                   (dolist (s terms)
                     (when (and (funcall static-fn s) (not (eql s 0)))
                       (guard (if (and (consp s) (eq (car s) 'b2i) (= (length s) 2))
                                  `(not ,(second s)) `(= ,s 0))
                              path)))
                   (cond ((null dynamic) 0) ((cdr dynamic) (cons 'logior dynamic)) (t (first dynamic)))))
               (walk (x path)
                 (cond ((and (consp x) (eq (car x) 'if) (= (length x) 4) (funcall static-fn (second x)))
                        (let* ((c (second x)) (a (walk (third x) (cons c path)))
                               (b (walk (fourth x) (cons `(not ,c) path))))
                          (cond ((and (eq a :always) (eq b :always)) :always)
                                ((eq a :always) (guard `(not ,c) path) b)
                                ((eq b :always) (guard c path) a)
                                ((equal a b) a)
                                (t (list 'if c a b)))))
                       ((always-p x) :always)
                       (t (leaf x path)))))
        (let ((tree (walk (funcall split-fn (funcall simp-fn (spell e))) nil)))
          (values (if (or guards (eq tree :always) (eql tree 0)) tree e) (nreverse guards))))))

  (defun fp-nan-test-p (test fmt)
    "does TEST hold only where an operand or the result is a NaN: (fnan-p FMT x), (fsnan-p FMT x), infinity times zero,
     any of these with more conditions, or a disjunction of such?"
    (every (lambda (p)
             (let ((parts (fp-and-parts p)))
               (flet ((has (&rest preds) (some (lambda (q) (and (consp q) (member (car q) preds) (eq (second q) fmt))) parts)))
                 (or (has 'fnan-p 'fsnan-p) (and (has 'finf-p) (has 'fzero-p))
                     (and (cdr parts) (some (lambda (q) (fp-nan-test-p q fmt)) parts))))))
           (fp-or-parts test)))

  (defun fp-nan-fast-core (expr lw fmt)
    "the vector FP op that lane EXPR gives where nothing is a NaN -> (values op-form outer guarded): OUTER the
     flushes (fftz) and sign flips around it, outermost first; GUARDED when a NaN test (FP-NAN-TEST-P) was stepped over"
    (let ((outer nil) (guarded nil) (cur expr) (sign (ash 1 (1- lw))))
      (loop
        (cond ((atom cur) (return))
              ((and (eq (car cur) 'wrap) (eql (second cur) lw)) (setq cur (third cur)))
              ((and (eq (car cur) 'if) (= (length cur) 4) (fp-nan-test-p (second cur) fmt)) (setq guarded t cur (fourth cur)))
              ((and (eq (car cur) 'fftz) (eq (second cur) fmt))
               (push (lambda (x) `(fftz ,fmt ,x)) outer) (setq cur (third cur)))
              ((and (eq (car cur) 'fneg) (eq (second cur) fmt))
               (push (lambda (x) `(logxor ,x ,sign)) outer) (setq cur (third cur)))
              ((and (eq (car cur) 'logxor) (= (length cur) 3) (member sign (cdr cur)))
               (push (lambda (x) `(logxor ,x ,sign)) outer)
               (setq cur (if (eql (second cur) sign) (third cur) (second cur))))
              (t (return))))
      (values cur (nreverse outer) guarded)))

  (defun fp-vmap-lane-tiles (tiles)
    "Extract exact 32/64-bit lane tile views from :v128 VMAP tiles in TILES."
    (loop for tl in tiles
          for b = (getf tl :body)
          when (and (eq (getf tl :rkind) :v128)
                    (consp b) (eq (car b) 'vmap) (member (second b) '(32 64))
                    (consp (third b)) (eq (car (third b)) 'lambda))
            collect (list :exact t :rkind (second b)
                          :params (second (third b)) :body (third (third b)))))

  (defun fp-seed-covers-bit-zero-p (guards slot bit)
    "T when GUARDS contains a (CORE:SEED s pos width val) covering bit BIT of SLOT with value 0."
    (some (lambda (g)
            (and (consp g) (eq (car g) 'seed) (= (length g) 5)
                 (symbolp (second g)) (same-name-p (second g) slot)
                 (integerp (third g)) (integerp (fourth g)) (integerp (fifth g))
                 (<= (third g) bit (+ (third g) (fourth g) -1))
                 (= (ldb (byte 1 (- bit (third g))) (fifth g)) 0)))
          guards))

  (defun fp-variant-seeded-trap-p (v)
    "T when variant V is a (:trap) fast-path variant whose CORE:SEED guards seed BOTH
     (float-mode-ftz-daz-field isa) = 0 AND (float-mode-dn-bit isa) = 0 on the same
     control slot for a declared DEFFLOAT-MODE in *FLOAT-MODES*, so keeping it lets
     dynamic FTZ+DAZ strip DN=1 without affecting ISAs that lack a combined FTZ+DN mode."
    (and (consp v) (consp (cdr v)) (consp (cddr v))
         (assoc '(:trap) (third v) :test #'equal)
         (let ((guards (second v)))
           (some (lambda (m)
                   (multiple-value-bind (fz-slot fz-pos) (float-mode-ftz-daz-field (first m) (second m))
                     (when (and fz-slot (integerp fz-pos))
                       (multiple-value-bind (dn-slot dn-pos) (float-mode-dn-bit (first m) (second m))
                         (and dn-slot (integerp dn-pos)
                              (same-name-p fz-slot dn-slot)
                              (fp-seed-covers-bit-zero-p guards fz-slot fz-pos)
                              (fp-seed-covers-bit-zero-p guards dn-slot dn-pos))))))
                 *float-modes*))
         t))

  (defun fp-logior-nan-p (e mag inf)
    "T when E is a LOGIOR expression containing an integer constant with all INF exponent bits
     set and a non-zero significand (guaranteeing the result is always a NaN in that format)."
    (and (consp e) (eq (car e) 'logior)
         (some (lambda (k)
                 (or (and (integerp k) (= (logand k inf) inf) (> (logand k mag) inf))
                     (fp-logior-nan-p k mag inf)))
               (cdr e))))

  (defun fp-cheaper-variants (fast exact)
    "Keep variants in FAST that are strictly cheaper than the matching guard variant in EXACT,
     or are seeded (:trap) NaN-fast variants (whose un-CSE'd plan-cost double-charges the shared FP op
     and which enable dynamic FTZ+DAZ DN=1 stripping)."
    (when (and (listp fast) (listp exact))
      (loop for v in fast
            for e = (and (consp v) (find (second v) exact :key #'second :test #'equal))
            when (and (consp v) (integerp (first v))
                      (or (null e) (< (first v) (first e)) (fp-variant-seeded-trap-p v)))
              collect v)))

  (defun fp-static-if-test-p (x)
    "T when X is a pure static predicate (e.g. (= ftype 0) or (if (= ftype 0) (= opc 1) nil)) with no runtime state or FP class ops."
    (cond ((or (integerp x) (symbolp x)) t)
          ((and (consp x) (eq (car x) 'quote) (= (length x) 2)) (integerp (second x)))
          ((consp x)
           (and (member (car x) '(= /= eql < <= > >= and or not if bit-field bit-at logand))
                (every #'fp-static-if-test-p (cdr x))))
          (t nil)))

  (defun fp-scalar-nan-fast-expr (expr exact-scalar-fn simp-fn)
    "Lower a scalar FP expression EXPR (single :f32/:f64 fadd/fsub/fmul/fdiv/fsqrt/ffma, fround-int,
     fcvt between :f32/:f64, or fmax/fmin under a FP-NAN-TEST-P guard, or per-arm inside static IF cases)
     to (values fast-expr trap-expr matched-p). ONLY matches true host exact scalar tiles for arithmetic
     (so ffma only matches fused FMA, never unfused mul+add)."
    (cond
      ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
            (fp-static-if-test-p (second expr)))
       (multiple-value-bind (y1 t1 ok1) (fp-scalar-nan-fast-expr (third expr) exact-scalar-fn simp-fn)
         (multiple-value-bind (y2 t2 ok2) (fp-scalar-nan-fast-expr (fourth expr) exact-scalar-fn simp-fn)
           (if (or ok1 ok2)
               (values `(if ,(second expr) ,(if ok1 y1 (third expr)) ,(if ok2 y2 (fourth expr)))
                       `(if ,(second expr) ,(if ok1 t1 0) ,(if ok2 t2 0))
                       t)
               (values expr 0 nil)))))
      (t
       (let* ((wrapped (and (consp expr) (eq (car expr) 'wrap) (= (length expr) 3)
                            (member (second expr) '(32 64))))
              (wrap-w (and wrapped (second expr)))
              (inner (if wrapped (third expr) expr))
              (fmts (if wrap-w
                        (list (cons wrap-w (if (= wrap-w 32) :f32 :f64)))
                        '((32 . :f32) (64 . :f64)))))
         ;; FCVT between :f32 and :f64 under (if (fnan-p FROM A) NAN-ARM (fcvt TO FROM RM A))
         (when (and (consp inner) (eq (car inner) 'if) (= (length inner) 4)
                    (consp (second inner)) (eq (car (second inner)) 'fnan-p) (= (length (second inner)) 3)
                    (member (second (second inner)) '(:f32 :f64)))
           (let* ((from (second (second inner)))
                  (a (third (second inner)))
                  (tail (fourth inner))
                  (tail-unw (if (and (consp tail) (eq (car tail) 'wrap) (= (length tail) 3)
                                     (member (second tail) '(32 64)))
                                (third tail) tail)))
             (when (and (consp tail-unw) (eq (car tail-unw) 'fcvt) (= (length tail-unw) 5)
                        (member (second tail-unw) '(:f32 :f64))
                        (eq (third tail-unw) from) (not (eq (second tail-unw) from))
                        (equal (fifth tail-unw) a))
               (let* ((to (second tail-unw))
                      (rm0 (fourth tail-unw))
                      (rm (if (keywordp rm0) rm0 (fp-rm-keyword rm0))))
                 (when (keywordp rm)
                   (destructuring-bind (to-mag to-inf to-quiet) (fp-fmt-bits to)
                     (declare (ignore to-quiet))
                     (when (fp-logior-nan-p (third inner) to-mag to-inf)
                       (let* ((y0 (funcall simp-fn inner))
                              (y (if wrap-w `(wrap ,wrap-w ,y0) y0)))
                         (return-from fp-scalar-nan-fast-expr
                           (values (funcall simp-fn y)
                                   `(b2i (> (logand ,y0 ,to-mag) ,to-inf))
                                   t))))))))))
         (dolist (pair fmts (values expr 0 nil))
           (let ((lw (car pair)) (fmt (cdr pair)))
             (multiple-value-bind (cur outer guarded) (fp-nan-fast-core inner lw fmt)
               (when (and guarded (consp cur))
                 (destructuring-bind (mag inf quiet) (fp-fmt-bits fmt)
                   (declare (ignore quiet))
                   (cond
                     ((and (member (car cur) '(fadd fsub fmul fdiv fsqrt ffma))
                           (eq (second cur) fmt))
                      (let* ((rm0 (third cur))
                             (rm (if (keywordp rm0) rm0 (fp-rm-keyword rm0)))
                             (x (and (keywordp rm) (funcall exact-scalar-fn (car cur) fmt rm (cdddr cur)))))
                        (when x
                          (let ((y x))
                            (dolist (f (reverse outer)) (setq y (funcall f y)))
                            (when wrap-w (setq y `(wrap ,wrap-w ,y)))
                            (return (values (funcall simp-fn y)
                                            `(b2i (> (logand ,x ,mag) ,inf))
                                            t))))))
                     ((and (eq (car cur) 'fround-int) (= (length cur) 4) (eq (second cur) fmt))
                      (let* ((rm0 (third cur))
                             (rm (if (keywordp rm0) rm0 (fp-rm-keyword rm0)))
                             (a (fourth cur)))
                        (cond
                          ((member rm '(:rne :rdn :rup :rtz))
                           (let* ((x (funcall simp-fn `(if (fnan-p ,fmt ,a) (fquiet ,fmt ,a) (fround-int ,fmt ,rm ,a))))
                                  (y x))
                             (dolist (f (reverse outer)) (setq y (funcall f y)))
                             (when wrap-w (setq y `(wrap ,wrap-w ,y)))
                             (return (values (funcall simp-fn y)
                                             `(b2i (> (logand ,x ,mag) ,inf))
                                             t))))
                          ((eq rm :rna)
                           (let* ((x (funcall simp-fn (fp-round-away-non-nan-body fmt a)))
                                  (y x))
                             (dolist (f (reverse outer)) (setq y (funcall f y)))
                             (when wrap-w (setq y `(wrap ,wrap-w ,y)))
                             (return (values (funcall simp-fn y)
                                             (funcall simp-fn `(b2i (> (logand ,a ,mag) ,inf)))
                                             t)))))))
                     ((and (member (car cur) '(fmax fmin)) (= (length cur) 4) (eq (second cur) fmt))
                      (let* ((a (third cur)) (b (fourth cur))
                             (x (funcall simp-fn (ieee-minmax-join (car cur) fmt a b)))
                             (y x))
                        (dolist (f (reverse outer)) (setq y (funcall f y)))
                        (when wrap-w (setq y `(wrap ,wrap-w ,y)))
                        (return (values (funcall simp-fn y)
                                        `(funord ,fmt ,a ,b)
                                        t))))))))))))))

  (defun fp-nan-fast-guard-writes (writes isa exact-lane-fn simp-fn &optional exact-scalar-fn)
    "when WRITES is a single :v128 VMAP or scalar FP write under a guest NaN rule (:snan-first, :default,
     :first-operand) around one exact FP op (fadd/fsub/fmul/fdiv/fsqrt/ffma on :f32/:f64), its result
     flushed or negated or not, return a fast-path guarded write pair ((target . Y) ((:trap) . nan(X))),
     X the host's value and Y what the guest makes of it, so non-NaN inputs skip the rule and rare NaN
     cases jump to COLD-EXACT; nil otherwise. X is a NaN whenever an operand is one, so the pair holds
     under any NaN rule"
    (when (and (= (length writes) 1)
               (member (float-mode-key isa :nan-rule) '(:snan-first :default :first-operand)))
      (let* ((w0 (first writes)) (target (car w0)) (expr (cdr w0))
             (wrap-w (and (consp expr) (eq (car expr) 'wrap) (= (length expr) 3)
                          (integerp (second expr)) (> (second expr) 0) (second expr)))
             (vexpr (if wrap-w (third expr) expr)))
        (cond
          ((and (consp vexpr) (eq (car vexpr) 'vmap) (member (second vexpr) '(32 64))
                (or (null wrap-w) (= (mod wrap-w (second vexpr)) 0))
                (consp (third vexpr)) (eq (car (third vexpr)) 'lambda))
           (let* ((lw (second vexpr)) (fmt (if (= lw 32) :f32 :f64))
                  (params (second (third vexpr))) (vecs (cdddr vexpr)))
             (multiple-value-bind (cur outer guarded) (fp-nan-fast-core (third (third vexpr)) lw fmt)
               (when (and guarded (consp cur) (member (car cur) '(fadd fsub fmul fdiv fsqrt ffma))
                          (eq (second cur) fmt))
                 (let* ((rm0 (third cur))
                        (rm (if (keywordp rm0) rm0 (fp-rm-keyword rm0)))
                        (x (and rm (funcall exact-lane-fn (car cur) fmt rm (cdddr cur)))))
                   (when x
                     (let* ((raw0 (list* 'vmap lw (list 'lambda params (funcall simp-fn x)) vecs))
                            (raw (if wrap-w `(wrap ,wrap-w ,raw0) raw0))
                            (y x)
                            (mask (1- (ash 1 lw)))
                            (trap (list 'vmap lw (list 'lambda '(a b) `(if (= (funord ,fmt a b) 1) ,mask 0)) raw raw)))
                       (dolist (f (reverse outer)) (setq y (funcall f y)))
                       (let* ((val0 (list* 'vmap lw (list 'lambda params (funcall simp-fn y)) vecs))
                              (val (if wrap-w `(wrap ,wrap-w ,val0) val0)))
                         (list (cons target val)
                               (cons '(:trap) trap))))))))))
          (exact-scalar-fn
           (multiple-value-bind (y trap ok) (fp-scalar-nan-fast-expr expr exact-scalar-fn simp-fn)
             (when ok (list (cons target y) (cons '(:trap) trap)))))))))

  ;; ---- the ordinary case of an operation that records its flags -------------------------------------------
  ;; A guest whose float mode keeps sticky exceptions writes them, and what else it says of the result (its
  ;; class, whether it was rounded and which way), beside the value: every NaN rule, overflow and tiny result
  ;; is an arm of that write. Most results are ordinary: the exact result T rounded to odd (the operation
  ;; toward zero, its last bit set where it is inexact) is a normal number of the result's format under its
  ;; greatest binade. Then no operand is a NaN or an infinity, nothing is invalid, divided by zero, overflows
  ;; or is tiny (before rounding or after), so the only exception is inexact, and where its sticky bit is set
  ;; already no sticky bit moves. FP-ORDINARY-WRITES reads the instruction's own writes so: each test of
  ;; another case is false, the enables (:traps) are 0 (a seed). Its (:trap) value is not 0 where the result
  ;; is not ordinary: the recompiled code leaves for the interpreter there. Nothing here is trusted: the pair
  ;; is a candidate, which the prover checks against the instruction (PROVE-TRAP-WRITES).

  (defun fp-flag-const (x)
    "X, a flag's mask or its place, as its number: a number, a constant's name, a LOGIOR or a difference of
     these; else nil"
    (cond ((integerp x) x)
          ((and (symbolp x) (boundp x) (integerp (symbol-value x))) (symbol-value x))
          ((and (consp x) (member (car x) '(logior -)))
           (let ((ks (mapcar #'fp-flag-const (cdr x)))) (and (every #'identity ks) (apply (car x) ks))))
          (t nil)))

  (defun fp-flag-word-p (x)
    "is X made of FFLAGS' words and of tests placed beside their bits?"
    (cond ((fp-flag-const x) t)
          ((atom x) nil)
          (t (case (car x)
               (fflags t)
               ((logior logand) (every #'fp-flag-word-p (cdr x)))
               (ash (and (integerp (third x)) (consp (second x)) (or (eq (car (second x)) 'b2i) (fp-flag-word-p (second x)))))
               (b2i t)
               (if (and (= (length x) 4) (fp-flag-word-p (third x)) (fp-flag-word-p (fourth x))))
               (t nil)))))

  (defun fp-flag-read (word k &optional (kept #x1F))
    "the test that WORD (FP-FLAG-WORD-P) has its bit K, nil: never, t: always. KEPT: the flags of FFLAGS itself
     that may be set (an ordinary case has the inexact one alone)"
    (flet ((either (p q) (cond ((null p) q) ((null q) p) ((equal p q) p) ((or (eq p t) (eq q t)) t) (t `(if ,p t ,q)))))
      (let ((n (fp-flag-const word)))
        (if n
            (/= (logand n k) 0)
            (ecase (car word)
              (fflags (cond ((= (logand k kept) 0) nil)
                            ((/= k +fflag-divzero+) `(/= (logand ,word ,(if (= k +fflag-inexact+) '+fflag-inexact+ k)) 0))
                            ;; a finite number that is not zero over a zero (IEEE 754-2019 7.3)
                            ((eq (second word) 'fdiv)
                             (destructuring-bind (fmt rm a b &rest tiny) (cddr word)
                               (declare (ignore rm tiny))
                               `(and (fzero-p ,fmt ,b) (not (fzero-p ,fmt ,a)) (not (finf-p ,fmt ,a)) (not (fnan-p ,fmt ,a)))))))
              (b2i (and (= k 1) (second word)))
              (ash (and (>= k (ash 1 (third word))) (fp-flag-read (second word) (ash k (- (third word))) kept)))
              (logior (reduce #'either (mapcar (lambda (y) (fp-flag-read y k kept)) (cdr word))))
              (logand (let ((ps (remove t (mapcar (lambda (y) (fp-flag-read y k kept)) (cdr word)))))
                        (cond ((member nil ps) nil) ((null ps) t) (t (reduce (lambda (p q) `(if ,p ,q nil)) ps)))))
              (if (let ((p (fp-flag-read (third word) k kept)) (q (fp-flag-read (fourth word) k kept)))
                    (if (equal p q) p `(if ,(second word) ,p ,q)))))))))

  (defun fp-flag-composed (test)
    "TEST, (/= (logand WORD K) 0) or =, K one flag and WORD made of other words (FP-FLAG-WORD-P), as the tests of
     that flag in each FFLAGS of WORD; nil for another test (one of FFLAGS alone too)"
    (let ((w (and (consp test) (member (car test) '(= /=)) (= (length test) 3) (eql (third test) 0)
                  (consp (second test)) (eq (car (second test)) 'logand) (= (length (second test)) 3) (second test))))
      (when (and w (consp (second w)) (not (eq (car (second w)) 'fflags)))
        (let ((k (fp-flag-const (third w))))
          (when (and k (plusp k) (= (logcount k) 1) (fp-flag-word-p (second w))) ; LOGCOUNT counts a negative number's zeros
            (let ((read (fp-flag-read (second w) k)))
              (if (eq (car test) '/=) (or read '(= 0 1)) `(not ,read))))))))

  (defun fp-ordinary-form (x inexact-bit enables &optional zero)
    "X, a value of an instruction, in an ordinary case (ZERO: where its result is an exact zero) -> (values form
     inexact): INEXACT-BIT the place of the
     sticky inexact flag in its slot, ENABLES (first . last) those of the exceptions' enables; INEXACT the test
     under which the instruction would set that flag, nil where it never does. A field that a DPB of another
     field was put beside is read from under it"
    (let ((memo (make-hash-table :test 'eq)) (inexact nil))
      (labels ((clear-p (x)
                 ;; the test that the sticky inexact flag is not set yet
                 (and (consp x) (eq (car x) '=) (eql (third x) 0) (consp (second x)) (eq (car (second x)) 'bit-at)
                      (eql (fp-flag-const (third (second x))) inexact-bit)))
               (raises-p (x) (and (consp x) (eq (car x) 'if) (= (length x) 4) (clear-p (second x))))
               (under (x mask)
                 ;; X, read at the bits of MASK alone, without the fields put beside them
                 (loop for (w p) = (and (consp x) (eq (car x) 'dpb) (consp (third x)) (mapcar #'fp-flag-const (cdr (third x))))
                       ;; a field whose place the instruction word gives may be any of them
                       while (and w p (= (logand mask (ash (1- (ash 1 w)) p)) 0))
                       do (setq x (fourth x)))
                 x)
               (rounded-p (c q)
                 ;; C the test that an operation is not inexact, (not (/= (logand (fflags . OP) inexact) 0)), Q that
                 ;; its results in two modes are two: false where C holds
                 (let* ((raised (and (consp c) (eq (car c) 'not) (consp (second c)) (eq (car (second c)) '/=) (second (second c))))
                        (word (and (consp raised) (eq (car raised) 'logand) (eql (fp-flag-const (third raised)) +fflag-inexact+)
                                   (second raised)))
                        (op (and (consp word) (eq (car word) 'fflags) (cdr word))))
                   (flet ((same-p (x) (and (consp x) (eq (car x) (car op)) (equal (cdddr x) (remove-if #'keywordp (cdddr op))))))
                     (and op (consp q) (eq (car q) '/=) (same-p (second q)) (same-p (third q))))))
               (choice (c p q)
                 (cond ((null c) q) ((eq c t) p) ((equal p q) p) ((and (eq p t) (null q)) c)
                       ((and (null p) (rounded-p c q)) q)
                       (t (list 'if c p q))))
               (test (x)
                 (cond ((atom x) x)
                       ;; of no operand and no result, but that a zero is one
                       ((member (car x) '(fnan-p fsnan-p finf-p fzero-p fsubnormal-p))
                        (and zero (eq (car x) 'fzero-p) (has-float-call-p (third x))))
                       ;; a zero narrows to one number in every mode
                       ((and zero (eq (car x) '/=) (has-float-call-p (second x)) (has-float-call-p (third x))) nil)
                       ;; an exponent field under a constant: a narrower format's denormals
                       ((and (eq (car x) '<) (integerp (third x)) (consp (second x)) (eq (car (second x)) 'bit-field)
                             (equal (cddr (second x)) '(52 11)))
                        nil)
                       ((clear-p x) nil)
                       ((and (eq (car x) 'if) (= (length x) 4))
                        (let ((c (test (second x))))
                          (case c ((nil) (test (fourth x))) ((t) (test (third x)))
                            (t (choice c (test (third x)) (test (fourth x)))))))
                       ((and (eq (car x) '=) (eql (third x) 1) (consp (second x)) (eq (car (second x)) 'b2i))
                        (test (second (second x))))
                       ((and (member (car x) '(= /=)) (= (length x) 3) (eql (third x) 0) (consp (second x))
                             (eq (car (second x)) 'logand) (= (length (second x)) 3))
                        (let* ((w (second x)) (k (and (not (integerp (second w))) (fp-flag-const (third w))))
                               (yes (if (and k (plusp k) (= (logcount k) 1) (fp-flag-word-p (second w)))
                                        (let ((r (fp-flag-read (walk (second w)) k (if zero 0 +fflag-inexact+))))
                                          (if (and (consp r) (eq (car r) 'if)) (test r) r))
                                        (let ((v (walk w))) (if (integerp v) (/= v 0) `(/= ,v 0))))))
                          (cond ((eq (car x) '/=) yes) ((member yes '(nil t)) (not yes)) (t `(not ,yes)))))
                       (t (mapcar #'walk x))))
               (walk (x)
                 (cond ((or (atom x) (member (car x) '(quote byte))) (or (and (consp x) (static x)) x))
                       ((gethash x memo))
                       (t (setf (gethash x memo) (walk1 x)))))
               (static (x)
                 ;; (byte W P), its place a number
                 (and (eq (car x) 'byte) (fp-flag-const (third x)) `(byte ,(second x) ,(fp-flag-const (third x)))))
               (walk1 (x)
                 (case (car x)
                   (if (let ((c (test (second x))))
                         (when (and c (raises-p (third x))) (setq inexact c))
                         (case c ((nil) (walk (fourth x))) ((t) (walk (third x)))
                           (t (choice c (walk (third x)) (walk (fourth x)))))))
                   (b2i (let ((c (test (second x)))) (case c ((nil) 0) ((t) 1) (t (list 'b2i c)))))
                   ((bit-field bit-at)
                    (let ((p (fp-flag-const (third x))) (w (if (eq (car x) 'bit-at) 1 (fp-flag-const (fourth x)))))
                      (cond ((not (and p w)) (cons (car x) (mapcar #'walk (cdr x))))
                            ((and (<= (car enables) p) (<= (+ p w -1) (cdr enables))) 0)
                            (t (list* (car x) (under (walk (second x)) (ash (1- (ash 1 w)) p)) p (cdddr x))))))
                   (logand (let ((a (mapcar #'walk (cdr x))))
                             (cond ((member 0 a) 0)
                                   ((and (= (length a) 2) (integerp (second a))) `(logand ,(under (first a) (second a)) ,(second a)))
                                   (t (cons 'logand a)))))
                   (t (cons (car x) (mapcar #'walk (cdr x)))))))
        (let ((form (walk x)))
          (values form inexact)))))

  (defun fp-unsigned-value (v)
    "V, a float instruction's result, without the changes of its sign"
    (let ((sign (ash 1 63)))
      (loop while (and (consp v) (or (and (eq (car v) 'fneg) (eq (second v) :f64)) (eq (car v) 'wrap)
                                     (and (eq (car v) 'logxor) (member sign (cdr v)))))
            do (setq v (if (member (car v) '(fneg wrap)) (third v) (if (eql (second v) sign) (third v) (second v)))))
      v))

  (defun fp-zero-writes (writes spell-fn)
    "WRITES of an instruction whose result is an exact zero (FP-ORDINARY-FORM), with the (:trap) write that is 0
     there: the operation's results rounded up and down are zeros, of either sign. SPELL-FN (value) on the host's
     operations. nil where no operation's result is written"
    (dolist (e writes nil)
      (let* ((v (fp-unsigned-value (cdr e))) (op v))
        ;; a zero narrows to itself
        (loop while (and (consp op) (eq (car op) 'fcvt)) do (setq op (fifth op)))
        (when (and (consp op) (member (car op) '(fadd fsub fmul fdiv ffma)) (eq (second op) :f64))
          (flet ((under (mode) `(,(car op) :f64 ,mode ,@(cdddr op))))
            (return (append (mapcar (lambda (e) (cons (car e) (funcall spell-fn (subst op v (cdr e) :test #'equal)))) writes)
                            (list (cons '(:trap) (funcall spell-fn `(b2i (/= (wrap 63 (logior ,(under :rup) ,(under :rdn))) 0))))))))))))

  (defun fp-ordinary-result (value)
    "VALUE, a float instruction's result in an ordinary case -> (values odd result least greatest map not): ODD the
     exact result rounded to odd, or toward zero where the format has no narrower one to round to after it; RESULT
     what VALUE rounds, without its sign's changes; LEAST and GREATEST the exponent fields, in binary64, between
     which ODD is ordinary (GREATEST not); MAP ((form . form) ...): what the instruction says of the narrowing, as
     comparisons of ODD and RESULT, two patterns of one sign. Of a conversion to an integer ODD is the operand,
     the fields those of the integer's range, RESULT the conversion to 64 bits: inexact where the integer as a
     number is another, and NOT the test of -0, which is not ordinary: the integer has no sign to keep. nil for a value of another form"
    (let ((v (fp-unsigned-value value)) (sign (ash 1 63)))
      (when (consp v)
        (let ((n (and (eq (car v) 'fcvt) (eq (second v) :f64) (eq (third v) :f32) (fifth v))))
          (cond ((and (consp n) (eq (car n) 'fcvt) (eq (second n) :f32) (eq (third n) :f64))
                 (let* ((x (fifth n)) (mode (fourth n))
                        (last (and (consp x) (eq (car x) 'if) (equal (third x) `(logior ,(fourth x) 1))))
                        (odd (if last `(logior ,(fourth x) (b2i ,(second x))) x))
                        (d `(fcvt :f64 :f32 ,(fourth v) (fcvt :f32 :f64 ,mode ,odd)))
                        (word `(fflags fcvt :f32 :f64 ,mode ,x)))
                   (values odd d 897 1150
                           (list (cons `(/= (logand ,word +fflag-inexact+) 0) `(/= ,odd ,d))
                                 (cons `(/= (logand (,@word :tiny :before) +fflag-inexact+) 0) `(/= ,odd ,d))
                                 (cons `(/= (fcvt :f32 :f64 ,mode ,x) (fcvt :f32 :f64 :rtz ,x)) `(< ,odd ,d))
                                 (cons v d)))))
                ((and (member (car v) '(fadd fsub fmul fdiv fsqrt ffma int-to-f)) (eq (second v) :f64))
                 (values `(,(car v) :f64 :rtz ,@(cdddr v)) v 1 2046 nil))
                ((and (eq (car v) 'fcvt-to-int) (eq (second v) :f64) (= (length v) 6) (eql (fifth v) (lognot (sixth v))))
                 (flet ((long (mode) `(wrap 64 (fcvt-to-int :f64 ,mode ,(fourth v) ,(- (ash 1 63)) ,(1- (ash 1 63))))))
                   (let ((x (fourth v)) (mode (fp-rm-keyword (third v))) (k (integer-length (sixth v))))
                     ;; a number with a fraction under 2^K may round to it, but toward zero: one binade less there
                     (values x (long mode) 0 (+ 1023 (if (or (eq mode :rtz) (> k 53)) k (1- k)))
                             (list (cons `(/= (logand (fflags ,@v) +fflag-inexact+) 0) `(/= (int-to-f :f64 :rne (sext 64 ,(long mode))) ,x))
                                   (cons v (long mode)) (cons `(fcvt-to-int :f64 :rtz ,@(cdddr v)) (long :rtz)))
                             `(= ,x ,sign)))))
                (t nil))))))

  (defun fp-ordinary-spell (x value-fn)
    "X, a value in an ordinary case, on the host's own operations: VALUE-FN (operation) the host's exact value of a
     float operation in its mode, or nil where it has none. The host's rule for NaNs is part of that value (no
     operand is one here). An operation is inexact where its results rounded up and down are two"
    (let ((memo (make-hash-table :test 'eq)))
      (labels ((value (op) (or (funcall value-fn op) op))
               (walk (x)
                 (cond ((or (atom x) (eq (car x) 'quote)) x)
                       ((gethash x memo))
                       (t (setf (gethash x memo) (walk1 x)))))
               (walk1 (x)
                 (let ((word (and (eq (car x) '/=) (eql (third x) 0) (consp (second x)) (eq (car (second x)) 'logand)
                                  (eql (fp-flag-const (third (second x))) +fflag-inexact+) (second (second x)))))
                   (cond ((and (consp word) (eq (car word) 'fflags) (not (eq (second word) 'fcvt)))
                          (destructuring-bind (op fmt mode &rest args) (cdr word)
                            (declare (ignore mode))
                            (let ((args (mapcar #'walk (remove-if #'keywordp args)))) ; without :tiny's
                              `(/= ,(value (list* op fmt :rup args)) ,(value (list* op fmt :rdn args))))))
                         ((and (eq (car x) 'fsign) (eq (second x) :f64)) `(bit-at ,(walk (third x)) 63))
                         ((member (car x) '(fadd fsub fmul fdiv fsqrt ffma fcvt int-to-f)) (value (cons (car x) (mapcar #'walk (cdr x)))))
                         (t (let ((form (cons (car x) (mapcar #'walk (cdr x)))))
                              (if (and (eq (car x) '/=) (equal (second form) (third form))) nil form)))))))
        (walk x))))

  (defun fp-ordinary-writes (writes isa value-fn simp-fn &optional zero)
    "WRITES, an instruction's ((place . value) ...), as they are where its result is ordinary (above; ZERO: where
     it is an exact zero), with the (:trap) write that is 0 there, on the host's operations (FP-ORDINARY-SPELL's VALUE-FN) -> (values writes seed),
     SEED (SLOT POS WIDTH 0) the enables', off; nil for writes that keep no sticky inexact flag of a rounded result
     and for a mode whose :traps are names, not the enables' first and last bit"
    (let* ((exc (float-mode-key isa :exceptions)) (slot (getf exc :slot)) (traps (getf exc :traps))
           (bit (second (assoc :inexact (getf exc :sticky))))
           (w (and bit (integerp (first traps)) (find-if (lambda (w) (and (eq (caar w) :slot) (same-name-p (second (car w)) slot))) writes)))
           (enables (and w (cons (first traps) (second traps)))) (inexact nil) (out nil))
      (when w
        (dolist (e writes)
          (multiple-value-bind (form i) (fp-ordinary-form (cdr e) bit enables zero)
            (when (eq e w) (setq inexact i))
            (push (cons (car e) form) out)))
        (setq out (nreverse out) enables (list (second (car w)) (first traps) (1+ (- (second traps) (first traps))) 0))
        (when zero
          (let ((all (fp-zero-writes out (lambda (x) (funcall simp-fn (fp-ordinary-spell x value-fn))))))
            (return-from fp-ordinary-writes (and all (values all enables)))))
        (dolist (e out nil)
          (multiple-value-bind (odd result least greatest map not) (fp-ordinary-result (cdr e))
            (when (and odd inexact)
              (flet ((spelled (x)
                       (dolist (m map) (setq x (subst (cdr m) (car m) x :test #'equal)))
                       (funcall simp-fn (fp-ordinary-spell x value-fn))))
                (return
                  (values (append (mapcar (lambda (e) (cons (car e) (spelled (cdr e)))) out)
                                  (list (cons '(:trap)
                                              (spelled `(logior (b2i (<= ,(- greatest least)
                                                                         (wrap 11 (- (bit-field ,odd 52 11) ,least))))
                                                                ,@(and not `((b2i ,not)))
                                                                (logand (b2i ,inexact)
                                                                        (b2i (= (bit-at (:slot ,(second (car w))) ,bit) 0))))))))
                          enables)))))))))

  (defun fp-ordinary-items (items isa value-fn simp-fn &optional zero)
    "ITEMS, an instruction's cases ((assume writes stores guards) ...), those of ordinary results (ZERO: of exact
     zeros): the writes of each (FP-ORDINARY-WRITES), the enables' seed among its guards; a case without them is left out"
    (loop for (assume writes stores guards) in items
          for (ordinary seed) = (multiple-value-list (fp-ordinary-writes writes isa value-fn simp-fn zero))
          when ordinary collect (list assume ordinary stores (append guards (list (cons 'seed seed))))))

  (defun fp-ordinary-plans (search-fn items isa value-fn simp-fn)
    "the plans ((cost ...) ...) of ITEMS, an instruction's cases, SEARCH-FN's (cases) of each set: those of ordinary
     results (FP-ORDINARY-ITEMS) stand first where they are the cheaper, and behind them what takes the results
     that they leave: the plans of every case, or where there are none those of an exact zero"
    (flet ((ordinary (zero)
             (let ((cases (fp-ordinary-items items isa value-fn simp-fn zero))) (and cases (funcall search-fn cases)))))
      (let ((exact (funcall search-fn items)) (fast (ordinary nil)))
        (cond ((and fast (null exact)) (append fast (ordinary t)))
              ((and fast (< (caar fast) (caar exact))) (append fast exact))
              (t exact)))))

  (defun fp-prune-unused-seeds (isa insn seeds guards writes &optional body-override)
    "Prune DEFFLOAT-MODE :control seed guards from SEEDS whose bits are never read by INSN's body
     after specializing on the static field constraints in GUARDS and active (:static) arms of WRITES.
     ISA-neutral and fail-closed: any control slot that escapes to an opaque call or whose reachability
     cannot be statically decided retains all of its seeds."
    (let ((ctrl-fields (and isa seeds (or insn body-override) (float-mode-control-fields isa))))
      (if (null ctrl-fields)
          seeds
          (let* ((fields (and insn (insn-fields insn)))
                 (ctrl-slots nil)
                 (used-bits (make-hash-table :test 'equal))
                 (escaped (make-hash-table :test 'equal))
                 (constraints nil))
            (dolist (cf ctrl-fields)
              (let ((k (string-upcase (symbol-name (first cf)))))
                (pushnew k ctrl-slots :test #'string=)))
            (labels
                ((slot-key (sym) (and (symbolp sym) (string-upcase (symbol-name sym))))
                 (ctrl-slot-key (sym)
                   (let ((k (slot-key sym)))
                     (and k (member k ctrl-slots :test #'string=) k)))
                 (field-spec (sym)
                   (and (symbolp sym)
                        (find sym fields :key #'first :test #'same-name-p)))
                 (static-live-cond (p)
                   (cond ((null p) nil)
                         ((and (consp p) (eq (car p) :static) (= (length p) 4))
                          (let ((c (second p))
                                (t1 (static-live-cond (third p)))
                                (t2 (static-live-cond (fourth p))))
                            (cond ((and (eq t1 t) (eq t2 t)) t)
                                  ((and (null t1) (null t2)) nil)
                                  ((null t2) (if (eq t1 t) c `(and ,c ,t1)))
                                  ((null t1) (if (eq t2 t) `(not ,c) `(and (not ,c) ,t2)))
                                  (t `(or ,(if (eq t1 t) c `(and ,c ,t1))
                                          ,(if (eq t2 t) `(not ,c) `(and (not ,c) ,t2)))))))
                         (t t)))
                 (pure-field-expr-p (e &optional env)
                   (cond ((or (integerp e) (eq e t) (null e)) t)
                         ((and (consp e) (eq (car e) 'quote) (= (length e) 2)) (integerp (second e)))
                         ((symbolp e) (and (not (assoc e env :test #'same-name-p)) (field-spec e) t))
                         ((and (consp e) (symbolp (car e)))
                          (let ((nm (symbol-name (car e)))
                                (len (length e)))
                            (and (cond ((or (string-equal nm "AND") (string-equal nm "OR")) t)
                                       ((string-equal nm "NOT") (= len 2))
                                       ((or (string-equal nm "EQL") (string-equal nm "BIT-AT")) (= len 3))
                                       ((string-equal nm "BIT-FIELD") (= len 4))
                                       ((member nm '("=" "/=" "<" "<=" ">" ">=") :test #'string-equal) (>= len 3))
                                       ((string-equal nm "LOGAND") (>= len 2))
                                       (t nil))
                                 (every (lambda (sub) (pure-field-expr-p sub env)) (cdr e)))))
                         (t nil)))
                 (collect-expr-fields (e acc)
                   (cond ((symbolp e)
                          (let ((sp (field-spec e)))
                            (if (and sp (not (member sp acc :test #'eq)))
                                (cons sp acc)
                                acc)))
                         ((and (consp e) (not (eq (car e) 'quote)))
                          (dolist (sub (cdr e) acc)
                            (setq acc (collect-expr-fields sub acc))))
                         (t acc)))
                 (eval-field-expr (e fenv)
                   (cond ((integerp e) e)
                         ((or (eq e t) (null e)) e)
                         ((and (consp e) (eq (car e) 'quote) (= (length e) 2)) (second e))
                         ((symbolp e)
                          (let ((hit (assoc e fenv :test #'same-name-p)))
                            (if hit (cdr hit) nil)))
                         ((and (consp e) (symbolp (car e)))
                          (let ((nm (symbol-name (car e))))
                            (cond
                              ((string-equal nm "AND")
                               (every (lambda (x) (eval-field-expr x fenv)) (cdr e)))
                              ((string-equal nm "OR")
                               (some (lambda (x) (eval-field-expr x fenv)) (cdr e)))
                              ((string-equal nm "NOT")
                               (not (eval-field-expr (second e) fenv)))
                              (t
                               (let ((vs (mapcar (lambda (x) (eval-field-expr x fenv)) (cdr e))))
                                 (when (every #'integerp vs)
                                   (cond
                                     ((string-equal nm "=") (apply #'= vs))
                                     ((string-equal nm "EQL") (eql (first vs) (second vs)))
                                     ((string-equal nm "/=") (apply #'/= vs))
                                     ((string-equal nm "<") (apply #'< vs))
                                     ((string-equal nm "<=") (apply #'<= vs))
                                     ((string-equal nm ">") (apply #'> vs))
                                     ((string-equal nm ">=") (apply #'>= vs))
                                     ((string-equal nm "LOGAND") (apply #'logand vs))
                                     ((string-equal nm "BIT-AT")
                                      (when (>= (second vs) 0) (ldb (byte 1 (second vs)) (first vs))))
                                     ((string-equal nm "BIT-FIELD")
                                      (when (and (>= (second vs) 0) (>= (third vs) 0))
                                        (ldb (byte (third vs) (second vs)) (first vs))))
                                     (t nil))))))))
                         (t nil)))
                 (satisfiable-p (test-expr &optional env)
                   (if (or (null constraints) (not (pure-field-expr-p test-expr env)))
                       t
                       (let* ((rel-fields (collect-expr-fields test-expr nil))
                              (rel-cons nil)
                              (changed t))
                         (loop while changed do
                           (setq changed nil)
                           (dolist (c constraints)
                             (unless (member c rel-cons :test #'eq)
                               (let ((cf (collect-expr-fields c nil)))
                                 (when (some (lambda (sp) (member sp rel-fields :test #'eq)) cf)
                                   (push c rel-cons)
                                   (dolist (sp cf)
                                     (unless (member sp rel-fields :test #'eq)
                                       (push sp rel-fields)
                                       (setq changed t))))))))
                         (if (or (null rel-fields)
                                 (some (lambda (sp) (> (third sp) 4)) rel-fields)
                                 (> (reduce #'* rel-fields :key (lambda (sp) (ash 1 (third sp))) :initial-value 1) 64))
                             t
                             (labels ((search-sat (rem fenv)
                                        (if (null rem)
                                            (and (eval-field-expr test-expr fenv)
                                                 (every (lambda (c) (eval-field-expr c fenv)) rel-cons)
                                                 t)
                                            (let* ((sp (first rem))
                                                   (lim (ash 1 (third sp))))
                                              (dotimes (v lim nil)
                                                (when (search-sat (rest rem) (cons (cons (first sp) v) fenv))
                                                  (return t)))))))
                               (search-sat rel-fields nil))))))
                 (mark-bits (sk pos w)
                   (when (and sk (integerp pos) (integerp w) (>= pos 0) (> w 0))
                     (setf (gethash sk used-bits)
                           (logior (gethash sk used-bits 0) (ash (1- (ash 1 w)) pos)))))
                 (mark-escaped (sk)
                   (when sk (setf (gethash sk escaped) t)))
                 (expr-ctrl-slot (e env)
                   (cond ((symbolp e) (cdr (assoc e env :test #'eq)))
                         ((and (consp e) (symbolp (car e)) (= (length e) 2)
                               (or (member (car e) '(:rf :slot))
                                   (string-equal (symbol-name (car e)) "REG")))
                          (ctrl-slot-key (second e)))
                         ((and (consp e) (eq (car e) 'the) (= (length e) 3))
                          (expr-ctrl-slot (third e) env))
                         (t nil)))
                 (walk (e env)
                   (cond
                     ((null e) nil)
                     ((symbolp e)
                      (let ((hit (assoc e env :test #'eq)))
                        (if hit
                            (when (cdr hit) (mark-escaped (cdr hit)))
                            (let ((sk (ctrl-slot-key e)))
                              (when sk (mark-escaped sk))))))
                     ((atom e) nil)
                     ((eq (car e) 'quote) nil)
                     ((not (symbolp (car e)))
                      (dolist (sub e) (walk sub env)))
                     (t
                      (let* ((hd (car e))
                             (nm (symbol-name hd)))
                        (cond
                          ((string-equal nm "DECLARE") nil)
                          ((string-equal nm "THE") (walk (third e) env))
                          ((string-equal nm "PROGN")
                           (dolist (sub (cdr e)) (walk sub env)))
                          ((or (string-equal nm "AND") (string-equal nm "OR") (string-equal nm "NOT"))
                           (dolist (sub (cdr e)) (walk sub env)))
                          ((or (string-equal nm "LET") (string-equal nm "LET*"))
                           (let ((inner env)
                                 (seq (string-equal nm "LET*")))
                             (dolist (b (second e))
                               (let* ((var (if (consp b) (first b) b))
                                      (val (and (consp b) (second b)))
                                      (bind-env (if seq inner env))
                                      (sk (expr-ctrl-slot val bind-env)))
                                 (unless sk (walk val bind-env))
                                 (push (cons var sk) inner)))
                             (dolist (sub (cddr e)) (walk sub inner))))
                          ((string-equal nm "IF")
                           (let ((test (second e)))
                             (walk test env)
                             (when (satisfiable-p test env)
                               (walk (third e) env))
                             (when (and (cdddr e) (satisfiable-p `(not ,test) env))
                               (walk (fourth e) env))))
                          ((string-equal nm "WHEN")
                           (let ((test (second e)))
                             (walk test env)
                             (when (satisfiable-p test env)
                               (dolist (sub (cddr e)) (walk sub env)))))
                          ((string-equal nm "UNLESS")
                           (let ((test (second e)))
                             (walk test env)
                             (when (satisfiable-p `(not ,test) env)
                               (dolist (sub (cddr e)) (walk sub env)))))
                          ((string-equal nm "COND")
                           (let ((prev-false nil))
                             (dolist (cl (cdr e))
                               (when (consp cl)
                                 (let* ((test (first cl))
                                        (cond-expr (if (eq test t)
                                                       (if prev-false `(and ,@prev-false) t)
                                                       (if prev-false `(and ,@prev-false ,test) test))))
                                   (unless (eq test t) (walk test env))
                                   (when (or (eq cond-expr t) (satisfiable-p cond-expr env))
                                     (dolist (sub (cdr cl)) (walk sub env)))
                                   (unless (eq test t)
                                     (push `(not ,test) prev-false)))))))
                          ((string-equal nm "CASE")
                           (let ((key-expr (second e))
                                 (prev-false nil))
                             (walk key-expr env)
                             (dolist (cl (cddr e))
                               (when (consp cl)
                                 (let* ((keys (first cl))
                                        (is-default (or (eq keys t) (eq keys 'otherwise)))
                                        (key-test (cond
                                                    (is-default
                                                     (if prev-false `(and ,@prev-false) t))
                                                    ((integerp keys)
                                                     `(eql ,key-expr ,keys))
                                                    ((and (consp keys) (every #'integerp keys))
                                                     `(or ,@(mapcar (lambda (k) `(eql ,key-expr ,k)) keys)))
                                                    (t t))))
                                   (when (or (eq key-test t) (satisfiable-p key-test env))
                                     (dolist (sub (cdr cl)) (walk sub env)))
                                   (unless (or is-default (eq key-test t))
                                     (push `(not ,key-test) prev-false)))))))
                          ((and (or (member hd '(:rf :slot)) (string-equal nm "REG"))
                                (= (length e) 2))
                           (let ((sk (ctrl-slot-key (second e))))
                             (when sk (mark-escaped sk))))
                          ((and (or (string-equal nm "REG") (string-equal nm "SET-REG"))
                                (> (length e) 2))
                           (dolist (sub (cddr e)) (walk sub env)))
                          ((and (string-equal nm "BIT-AT") (= (length e) 3))
                           (let ((sk (expr-ctrl-slot (second e) env)))
                             (if sk
                                 (if (integerp (third e))
                                     (mark-bits sk (third e) 1)
                                     (progn (mark-escaped sk) (walk (third e) env)))
                                 (progn (walk (second e) env) (walk (third e) env)))))
                          ((and (string-equal nm "BIT-FIELD") (= (length e) 4))
                           (let ((sk (expr-ctrl-slot (second e) env)))
                             (if sk
                                 (if (and (integerp (third e)) (integerp (fourth e)))
                                     (mark-bits sk (third e) (fourth e))
                                     (progn (mark-escaped sk) (walk (third e) env) (walk (fourth e) env)))
                                 (progn (walk (second e) env) (walk (third e) env) (walk (fourth e) env)))))
                          ((and (string-equal nm "LDB") (= (length e) 3)
                                (consp (second e)) (symbolp (car (second e)))
                                (string-equal (symbol-name (car (second e))) "BYTE")
                                (= (length (second e)) 3))
                           (let ((sk (expr-ctrl-slot (third e) env)))
                             (if sk
                                 (if (and (integerp (second (second e))) (integerp (third (second e))))
                                     (mark-bits sk (third (second e)) (second (second e)))
                                     (progn (mark-escaped sk)
                                            (walk (second (second e)) env)
                                            (walk (third (second e)) env)))
                                 (progn (walk (second (second e)) env)
                                        (walk (third (second e)) env)
                                        (walk (third e) env)))))
                          ((and (string-equal nm "LOGBITP") (= (length e) 3))
                           (let ((sk (expr-ctrl-slot (third e) env)))
                             (if sk
                                 (if (integerp (second e))
                                     (mark-bits sk (second e) 1)
                                     (progn (mark-escaped sk) (walk (second e) env)))
                                 (progn (walk (second e) env) (walk (third e) env)))))
                          ((and (or (eq hd :flag) (string-equal nm "REG-FIELD")) (= (length e) 3))
                           (let ((sk (ctrl-slot-key (second e))))
                             (when sk (mark-escaped sk))))
                          ((member nm '("FADD" "FSUB" "FMUL" "FDIV" "FSQRT" "FFMA" "FFMA-SCALE"
                                        "FMAX" "FMIN" "FROUND-INT" "FCVT" "FCVT-TO-INT" "INT-TO-F"
                                        "FEQ" "FLT" "FLE" "FUNORD" "FFLAGS" "FNAN-P" "FSNAN-P"
                                        "FSUBNORMAL-P" "FINF-P" "FZERO-P" "FQUIET" "FDEFAULT-NAN"
                                        "FDAZ" "FFTZ" "FABS" "FNEG" "FROUND-PARTS" "FCONST")
                                   :test #'string-equal)
                           (dolist (sub (cdr e)) (walk sub env)))
                          ((get hd :expansion)
                           (let ((exp (macroexpand-1 (list* (get hd :expansion) (cddr e)))))
                             (walk exp env)))
                          ((macro-function hd)
                           (let ((exp (macroexpand-1 e)))
                             (if (equal exp e)
                                 (dolist (sub (cdr e)) (walk sub env))
                                 (walk exp env))))
                          ((member nm '("+" "-" "*" "/" "TRUNCATE" "FLOOR" "CEILING" "REM" "MOD"
                                        "MIN" "MAX" "ABS" "1+" "1-"
                                        "LOGAND" "LOGIOR" "LOGXOR" "LOGNOT" "LOGANDC1" "LOGANDC2"
                                        "LOGTEST" "LOGCOUNT" "INTEGER-LENGTH"
                                        "ASH" "WRAP" "SEXT" "ZEXT" "DPB" "BYTE" "ONES" "B2I"
                                        "ROTL" "ROTR" "BSWAP"
                                        "=" "/=" "EQL" "EQ" "EQUAL" "<" "<=" ">" ">="
                                        "ZEROP" "PLUSP" "MINUSP" "ODDP" "EVENP" "NULL"
                                        "VALUES" "RAISE" "SETQ" "SETF")
                                   :test #'string-equal)
                           (dolist (sub (cdr e)) (walk sub env)))
                          (t
                           ;; Unknown function call (without :expansion) may read any control register on cpu: fail-closed.
                           (dolist (sk ctrl-slots) (mark-escaped sk)))))))))
              ;; Collect static constraints from variant guards and (:static) write trees.
              ;; A NIL arm in (:static c plan nil) only skips that write, so write-derived
              ;; reachability is the OR of all non-trap writes' live conditions; if any
              ;; non-trap write is unconditional (t) or non-pure, add no write constraint.
              (dolist (g guards)
                (when (and (consp g) (not (eq (car g) 'seed)) (pure-field-expr-p g))
                  (push g constraints)))
              (let ((write-conds nil)
                    (any-uncond nil))
                (dolist (w writes)
                  (unless (and (consp (car w)) (eq (caar w) :trap))
                    (let ((lc (static-live-cond (cdr w))))
                      (cond ((or (eq lc t) (not (pure-field-expr-p lc)))
                             (setq any-uncond t))
                            (lc
                             (push lc write-conds))))))
                (when (and (not any-uncond) write-conds)
                  (push (if (null (cdr write-conds))
                            (first write-conds)
                            `(or ,@(nreverse write-conds)))
                        constraints)))
              ;; Fail-closed: if any connected component of constraints is unsatisfiable,
              ;; return SEEDS unchanged without pruning.
              (unless (every #'satisfiable-p constraints)
                (return-from fp-prune-unused-seeds seeds))
              (let ((*isa-context* isa))
                (dolist (form (or body-override (insn-body insn)))
                  (walk form nil)))
              (remove-if (lambda (g)
                           (when (and (consp g) (eq (car g) 'seed) (= (length g) 5)
                                      (symbolp (second g)) (integerp (third g)) (integerp (fourth g)))
                             (let* ((slot (second g))
                                    (pos (third g))
                                    (w (fourth g))
                                    (sk (ctrl-slot-key slot)))
                               (and sk
                                    (some (lambda (cf)
                                            (and (same-name-p (first cf) slot)
                                                 (= (second cf) pos)
                                                 (= (third cf) w)))
                                          ctrl-fields)
                                    (not (gethash sk escaped))
                                    (= (logand (gethash sk used-bits 0) (ash (1- (ash 1 w)) pos)) 0)))))
                         seeds))))))

  ;; Pre-export core RVSDG (grv) and float-lowering symbols before src/isel/package.lisp loads.
  (export '(*grv-float-model* defgrv-kind grv-kind-list grv-kind-number grv-kind-prop
            grv-reset grv grv-root +grv-none+
            float-call-p has-float-call-p fp-mode-operands fp-snan-first-arm-p fp-mode-nan-dispatch
            fp-fmt-bits fp-and-parts fp-or-parts fp-not-arg fp-nan-disjunction-ops
            fp-fma-qnan-addend-inf0-p fp-snan-first-repair-form fp-default-nan-form fp-unwrap-abs-if
            fp-round-away-non-nan-body fp-round-away-form fp-cvt-rna-form fp-bit-class-rewrite fp-guarded-nan-tree
            fp-fcvt-overflow-test fp-fcvt-tiny-before-test fp-fcvt-alternatives fp-scalar-table-alternatives
            byte-table-lookup-form byte-table-chunks vec-crypto-table-alternatives
            fp-lane-fma-rule-form fp-directed-fadd64-p fp-truncated-single-p
            fp-cmp-clean fp-strip-nan-guard fp-clean-wraps fp-invalid-guard fp-inject-invalid
            fp-rm-keyword fp-canon-rm fp-unfold-first-nan fp-project-single-odd
            fp-fused-single-steps fp-fused-odd fp-odd-operation fp-fused-single fp-fused-odd-differences
            guest-split-trap-core fp-nan-fast-core fp-nan-fast-guard-writes fp-ordinary-writes fp-ordinary-plans fp-flag-composed
            fp-vmap-lane-tiles fp-cheaper-variants fp-scalar-nan-fast-expr fp-prune-unused-seeds)
          :core))
