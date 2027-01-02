;;;; floatprove.lisp - host-neutral IEEE 754 formal SAT bit-blasting and exact axioms.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Provides exact bit-vector AIG translation for IEEE 754 binary interchange formats
;;;; (:f16, :bf16, :f32, :f64) parameterized only by four AIG callbacks installed via
;;;; FP-SAT-INIT (zero ISA, host, or selector coupling):
;;;;   - Bit/sign/canonicalization/flush: fneg, fabs, fcopysign, fsign, fquiet,
;;;;     fdefault-nan, finfinity, fcanon, fdaz, fftz.
;;;;   - Classification: fnan-p, fsnan-p, finf-p, fzero-p, fsubnormal-p.
;;;;   - Comparisons & min/max: feq, flt, fle, funord, fcmp-signals, fmin, fmax,
;;;;     fminnum, fmaxnum, plus their exact invalid-flag words.
;;;;   - Conversions (all 4 formats, constant or symbolic rounding mode 0..4):
;;;;     fcvt-to-int (+ flags), int-to-f (+ flags, including :f16 overflow),
;;;;     fround-int, and fcvt (+ flags, all 16 pairs of :f16/:bf16/:f32/:f64).
;;;;   - Exact power-of-two scaling (fmul/fdiv by any pattern with zero fraction, all
;;;;     4 formats, all rounding modes, exact subnormals and overflow, zero sampling).
;;;;   - Full bit-blasted IEEE 754 arithmetic (fadd, fsub, fmul, fdiv, fsqrt, ffma)
;;;;     for :f16 and :bf16.
;;;;   - Exact IEEE 754-2019 invalid-flag bit-blasting and structural/sign-symmetry/
;;;;     identity SAT axioms for uninterpreted :f32/:f64 arithmetic.
;;;;   - Proof status classifier (PROVE-PROOF-KIND: :proved vs :sampled).

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(fp-sat-init fp-format-spec fp-format-width fp-small-arith-p
            fp-bv-fnonfinite fp-bv-fzero fp-bv-fnan fp-bv-fsnan fp-bv-finf fp-bv-fsubnormal
            fp-bv-fneg fp-bv-fabs fp-bv-fcopysign fp-bv-fsign fp-bv-fquiet
            fp-bv-fdefault-nan fp-bv-finfinity fp-bv-fcanon fp-bv-flush-subnormal
            fp-bv-total-lt fp-bv-fcmp fp-bv-fminmax fp-bv-cmp-minmax-flags
            fp-bv-invalid-flag fp-bv-fnan-result
            fp-bv-ieee-inc fp-bv-rshift-sticky fp-bv-clz fp-bv-unpack fp-bv-ieee-round
            fp-bv-fcvt-to-int fp-bv-int-to-f fp-bv-int-to-f-flags fp-bv-fround-int fp-bv-fcvt
            fp-bv-pow2-candidate-p fp-bv-scale
            fp-bv-add fp-bv-sub fp-bv-mul fp-bv-div fp-bv-sqrt fp-bv-fma
            fp-bv-arith-facts fp-bv-pair-axioms fp-bv-format-axioms fp-bv-mode-axioms
            fp-tree-has-const-p fp-host-ieee-nan-p prove-proof-kind))

  ;; ---- AIG hooks (bound once by the prover at load time) --------------------------------

  (defvar *fp-aig-and* nil)
  (defvar *fp-aig-or* nil)
  (defvar *fp-aig-xor* nil)
  (defvar *fp-aig-mux* nil)

  (defun fp-sat-init (and-fn or-fn xor-fn mux-fn)
    "Install the four AIG primitive callbacks used by the IEEE 754 bit-blaster."
    (setq *fp-aig-and* and-fn
          *fp-aig-or* or-fn
          *fp-aig-xor* xor-fn
          *fp-aig-mux* mux-fn)
    t)

  (defun fp-and (a b) (funcall *fp-aig-and* a b))
  (defun fp-or (a b) (funcall *fp-aig-or* a b))
  (defun fp-xor (a b) (funcall *fp-aig-xor* a b))
  (defun fp-mux (s a b) (funcall *fp-aig-mux* s a b))
  (defun fp-not (a) (logxor 1 a))

  ;; ---- self-contained bit-vector primitives (sign-extended LSB-first simple-vectors) ----

  (defun fp-bv-bit (v i) (svref v (min i (1- (length v)))))

  (defun fp-bv-make (n fn)
    (let ((v (make-array (max n 1) :initial-element 0)))
      (dotimes (i n v) (setf (svref v i) (funcall fn i)))))

  (defun fp-bv-const (k)
    (let ((n (1+ (integer-length k))))
      (fp-bv-make n (lambda (i) (if (logbitp i k) 1 0)))))

  (defun fp-bv-trim (v)
    (let ((n (length v)))
      (loop while (and (> n 1) (eql (svref v (1- n)) (svref v (- n 2)))) do (decf n))
      (if (= n (length v)) v (fp-bv-make n (lambda (i) (svref v i))))))

  (defun fp-bv-unsigned (bits)
    (let ((n (length bits)))
      (fp-bv-make (1+ n) (lambda (i) (if (< i n) (svref bits i) 0)))))

  (defun fp-bv-low (v n)
    (fp-bv-make (1+ n) (lambda (i) (if (< i n) (fp-bv-bit v i) 0))))

  (defun fp-bv-not (v)
    (fp-bv-make (length v) (lambda (i) (fp-not (svref v i)))))

  (defun fp-bva-add (a b cin need)
    (let* ((len (1+ (max (length a) (length b))))
           (n (if need (max 1 (min need len)) len))
           (v (make-array n :initial-element 0))
           (c cin))
      (dotimes (i n v)
        (let* ((x (fp-bv-bit a i)) (y (fp-bv-bit b i)) (xy (fp-xor x y)))
          (setf (svref v i) (fp-xor xy c))
          (setq c (fp-or (fp-and x y) (fp-and xy c)))))))

  (defun fp-bva-neg (a need) (fp-bva-add (fp-bv-not a) (fp-bv-const 0) 1 need))
  (defun fp-bva-sub (a b need) (fp-bva-add a (fp-bv-not b) 1 need))

  (defun fp-bv-mux (sel a b need)
    (case sel
      (1 a)
      (0 b)
      (t
        (let* ((len (max (length a) (length b)))
               (n (if need (max 1 (min need len)) len)))
          (fp-bv-make n (lambda (i) (fp-mux sel (fp-bv-bit a i) (fp-bv-bit b i))))))))

  (defun fp-bv-zerop (v)
    (let ((r 1))
      (dotimes (i (length v) r)
        (setq r (fp-and r (fp-not (svref v i)))))))

  (defun fp-bv-eq (a b)
    (let ((n (max (length a) (length b))) (r 1))
      (dotimes (i n r)
        (setq r (fp-and r (fp-not (fp-xor (fp-bv-bit a i) (fp-bv-bit b i))))))))

  (defun fp-bv-ult-arr (a b w)
    "Literal: unsigned W-bit array A < unsigned W-bit array B."
    (let ((lt 0))
      (dotimes (i w lt)
        (let* ((ai (svref a i)) (bi (svref b i))
               (eqi (fp-not (fp-xor ai bi)))
               (here (fp-and (fp-not ai) bi)))
          (setq lt (fp-or here (fp-and eqi lt)))))))

  (defun fp-bv-lt (a b)
    "Literal: signed two's-complement vector A < B."
    (let* ((n (max (length a) (length b)))
           (sa (fp-bv-bit a (1- n)))
           (sb (fp-bv-bit b (1- n)))
           (lt 0))
      (dotimes (i (1- n))
        (let* ((ai (fp-bv-bit a i)) (bi (fp-bv-bit b i))
               (eqi (fp-not (fp-xor ai bi)))
               (here (fp-and (fp-not ai) bi)))
          (setq lt (fp-or here (fp-and eqi lt)))))
      (fp-or (fp-and sa (fp-not sb))
             (fp-and (fp-not (fp-xor sa sb)) lt))))

  (defun fp-bv-lits-lt (a b)
    "Pure compile-time canonical order on two equal-length AIG literal arrays."
    (dotimes (i (length a) nil)
      (let ((ai (svref a i)) (bi (svref b i)))
        (unless (= ai bi) (return (< ai bi))))))

  (defun fp-bv-mul-u (a b)
    "Unsigned product of literal arrays A (width WA) and B (width WB) -> literal array of width WA+WB.
     Canonicalizes equal-width operand order by AIG literal ID so a*b and b*a share identical cones."
    (let ((wa (length a)) (wb (length b)))
      (when (and (= wa wb) (fp-bv-lits-lt b a))
        (rotatef a b))
      (let* ((w (+ wa wb))
             (acc (fp-bv-make (1+ w) (lambda (i) (declare (ignore i)) 0))))
        (dotimes (j wb)
          (let ((bj (svref b j)))
            (unless (eql bj 0)
              (let ((pp (fp-bv-make (1+ w)
                                    (lambda (i)
                                      (if (and (>= i j) (< (- i j) wa))
                                          (fp-and bj (svref a (- i j)))
                                          0)))))
                (setq acc (fp-bva-add acc pp 0 (1+ w)))))))
        (fp-bv-make w (lambda (i) (fp-bv-bit acc i))))))

  ;; ---- format descriptors ---------------------------------------------------------------

  (defun fp-format-spec (fmt)
    "For an IEEE binary interchange format (:f16, :bf16, :f32, :f64) ->
     (values width exp-bits frac-bits bias max-exp default-nan); nil for other formats."
    (case fmt
      (:f16  (values 16  5 10   15   31 #x7E00))
      (:bf16 (values 16  8  7  127  255 #x7FC0))
      (:f32  (values 32  8 23  127  255 #x7FC00000))
      (:f64  (values 64 11 52 1023 2047 #x7FF8000000000000))
      (t nil)))

  (defun fp-format-width (fmt)
    "Bit width of IEEE interchange format FMT, or nil."
    (case fmt (:f16 16) (:bf16 16) (:f32 32) (:f64 64) (t nil)))

  (defun fp-small-arith-p (fmt)
    "Formats small enough to bit-blast full IEEE 754 arithmetic directly in SAT."
    (and (member fmt '(:f16 :bf16)) t))

  (defun fp-fmt-from-w (fmt-or-w)
    (if (keywordp fmt-or-w) fmt-or-w (ecase fmt-or-w (32 :f32) (64 :f64))))

  ;; ---- exact classification & bit-level sign/canonicalization primitives ----------------

  (defun fp-bv-fnonfinite (v fmt)
    "Literal: pattern V of FMT has exponent all ones (infinity or NaN)."
    (multiple-value-bind (w we wm) (fp-format-spec (fp-fmt-from-w fmt))
      (declare (ignore we))
      (let ((e 1))
        (loop for i from wm below (1- w) do (setq e (fp-and e (fp-bv-bit v i))))
        e)))

  (defun fp-bv-fzero (v fmt)
    "Literal: pattern V of FMT is +0 or -0."
    (let ((w (fp-format-width (fp-fmt-from-w fmt))) (r 1))
      (dotimes (i (1- w) r)
        (setq r (fp-and r (fp-not (fp-bv-bit v i)))))))

  (defun fp-bv-fnan (v fmt)
    "Literal: pattern V of FMT is a NaN (exponent all ones, fraction nonzero)."
    (multiple-value-bind (w we wm) (fp-format-spec (fp-fmt-from-w fmt))
      (declare (ignore w we))
      (let ((f 0))
        (dotimes (i wm) (setq f (fp-or f (fp-bv-bit v i))))
        (fp-and (fp-bv-fnonfinite v fmt) f))))

  (defun fp-bv-fsnan (v fmt)
    "Literal: pattern V of FMT is a signaling NaN (NaN with quiet bit clear)."
    (multiple-value-bind (w we wm) (fp-format-spec (fp-fmt-from-w fmt))
      (declare (ignore w we))
      (fp-and (fp-bv-fnan v fmt) (fp-not (fp-bv-bit v (1- wm))))))

  (defun fp-bv-finf (v fmt)
    "Literal: pattern V of FMT is +inf or -inf."
    (fp-and (fp-bv-fnonfinite v fmt) (fp-not (fp-bv-fnan v fmt))))

  (defun fp-bv-fsubnormal (v fmt)
    "Literal: pattern V of FMT is a subnormal (exponent zero, fraction nonzero)."
    (multiple-value-bind (w we wm) (fp-format-spec (fp-fmt-from-w fmt))
      (declare (ignore we))
      (let ((ez 1) (fnz 0))
        (loop for i from wm below (1- w) do (setq ez (fp-and ez (fp-not (fp-bv-bit v i)))))
        (dotimes (i wm) (setq fnz (fp-or fnz (fp-bv-bit v i))))
        (fp-and ez fnz))))

  (defun fp-bv-fneg (v fmt)
    (let ((w (fp-format-width fmt)))
      (fp-bv-make (1+ w) (lambda (i)
                           (cond ((= i (1- w)) (fp-not (fp-bv-bit v i)))
                                 ((< i w) (fp-bv-bit v i))
                                 (t 0))))))

  (defun fp-bv-fabs (v fmt)
    (let ((w (fp-format-width fmt)))
      (fp-bv-make (1+ w) (lambda (i) (if (< i (1- w)) (fp-bv-bit v i) 0)))))

  (defun fp-bv-fcopysign (a b fmt)
    (let ((w (fp-format-width fmt)))
      (fp-bv-make (1+ w) (lambda (i)
                           (cond ((< i (1- w)) (fp-bv-bit a i))
                                 ((= i (1- w)) (fp-bv-bit b i))
                                 (t 0))))))

  (defun fp-bv-fsign (v fmt)
    (let ((w (fp-format-width fmt)))
      (fp-bv-unsigned (vector (fp-bv-bit v (1- w))))))

  (defun fp-bv-fquiet (v fmt)
    (multiple-value-bind (w we wm) (fp-format-spec fmt)
      (declare (ignore we))
      (let ((q (1- wm)))
        (fp-bv-make (1+ w) (lambda (i)
                             (cond ((= i q) 1)
                                   ((< i w) (fp-bv-bit v i))
                                   (t 0)))))))

  (defun fp-bv-fdefault-nan (fmt)
    (multiple-value-bind (w we wm bias maxe dnan) (fp-format-spec fmt)
      (declare (ignore w we wm bias maxe))
      (fp-bv-const dnan)))

  (defun fp-bv-finfinity (sign-bv fmt)
    (multiple-value-bind (w we wm) (fp-format-spec fmt)
      (declare (ignore we))
      (let ((s (fp-bv-bit sign-bv 0)))
        (fp-bv-make (1+ w) (lambda (i)
                             (cond ((< i wm) 0)
                                   ((< i (1- w)) 1)
                                   ((= i (1- w)) s)
                                   (t 0)))))))

  (defun fp-bv-fcanon (v fmt)
    "Interchange formats have no unnormals: F-CANON is the W-bit identity."
    (fp-bv-low v (fp-format-width fmt)))

  (defun fp-bv-flush-subnormal (v fmt)
    "Exact FDAZ/FFTZ: if exponent of V in FMT is 0, return zero of V's sign, else V."
    (multiple-value-bind (w we wm) (fp-format-spec fmt)
      (declare (ignore we))
      (let ((ez 1))
        (loop for i from wm below (1- w) do (setq ez (fp-and ez (fp-not (fp-bv-bit v i)))))
        (fp-bv-make (1+ w) (lambda (i)
                             (cond ((< i (1- w)) (fp-and (fp-not ez) (fp-bv-bit v i)))
                                   ((= i (1- w)) (fp-bv-bit v i))
                                   (t 0)))))))

  ;; ---- exact IEEE 754 comparisons & min/max ---------------------------------------------

  (defun fp-bv-total-lt (a b fmt)
    "Literal: non-NaN A < non-NaN B in IEEE total order (-inf < ... < -0 < +0 < ... < +inf)."
    (let* ((w (fp-format-width fmt))
           (sa (fp-bv-bit a (1- w)))
           (sb (fp-bv-bit b (1- w)))
           (ma (fp-bv-make (1- w) (lambda (i) (fp-bv-bit a i))))
           (mb (fp-bv-make (1- w) (lambda (i) (fp-bv-bit b i))))
           (ma-lt-mb (fp-bv-ult-arr ma mb (1- w)))
           (mb-lt-ma (fp-bv-ult-arr mb ma (1- w)))
           (same-sign-lt (fp-mux sa mb-lt-ma ma-lt-mb)))
      (fp-or (fp-and sa (fp-not sb))
             (fp-and (fp-not (fp-xor sa sb)) same-sign-lt))))

  (defun fp-bv-fcmp (op a b fmt)
    "Exact 1-bit unsigned vector for IEEE 754 FEQ, FLT, FLE, FUNORD, FCMP-SIGNALS."
    (let* ((na (fp-bv-fnan a fmt))
           (nb (fp-bv-fnan b fmt))
           (unord (fp-or na nb)))
      (if (member op '(funord fcmp-signals))
          (fp-bv-unsigned (vector unord))
          (let* ((ordered (fp-not unord))
                 (both-zero (fp-and (fp-bv-fzero a fmt) (fp-bv-fzero b fmt)))
                 (w (fp-format-width fmt))
                 (bit (ecase op
                        (feq (fp-and ordered (fp-or both-zero (fp-bv-eq (fp-bv-low a w) (fp-bv-low b w)))))
                        (flt (fp-and ordered (fp-and (fp-not both-zero) (fp-bv-total-lt a b fmt))))
                        (fle (fp-and ordered (fp-or both-zero (fp-not (fp-bv-total-lt b a fmt))))))))
            (fp-bv-unsigned (vector bit))))))

  (defun fp-bv-fminmax (op a b fmt &key host-p host-nan-fn)
    "Exact W-bit unsigned vector for IEEE 754-2019 FMIN/FMAX and 754-2008 FMINNUM/FMAXNUM.
     Matches core's IEEE-MINMAX bit-for-bit (-0 < +0, qNaN/sNaN rules); on the host side
     (HOST-P t) delegates NaN results to HOST-NAN-FN rather than assuming default-NaN bits."
    (multiple-value-bind (w we wm bias maxe dnan) (fp-format-spec fmt)
      (declare (ignore we wm bias maxe))
      (let* ((av (fp-bv-low a w))
             (bv (fp-bv-low b w))
             (na (fp-bv-fnan av fmt))
             (nb (fp-bv-fnan bv fmt))
             (lt (fp-bv-total-lt av bv fmt))
             (max-p (member op '(fmax fmaxnum)))
             (num-p (member op '(fminnum fmaxnum)))
             (ord-res (if max-p (fp-bv-mux lt bv av nil) (fp-bv-mux lt av bv nil)))
             (is-nan (if num-p
                         (fp-or (fp-or (fp-bv-fsnan av fmt) (fp-bv-fsnan bv fmt)) (fp-and na nb))
                         (fp-or na nb)))
             (nan-out (if (not host-p)
                          (fp-bv-const dnan)
                          (funcall host-nan-fn is-nan (list av bv)))))
        (if num-p
            (fp-bv-low (fp-bv-mux is-nan nan-out
                                  (fp-bv-mux na bv (fp-bv-mux nb av ord-res nil) nil) nil)
                       w)
            (fp-bv-low (fp-bv-mux is-nan nan-out ord-res nil) w)))))

  (defun fp-bv-cmp-minmax-flags (a b fmt)
    "Exact 5-bit IEEE exception flags for FEQ/FLT/FLE/FUNORD/FMIN/FMAX/FMINNUM/FMAXNUM:
     invalid (bit 0) iff either operand is a signaling NaN."
    (let ((inv (fp-or (fp-bv-fsnan a fmt) (fp-bv-fsnan b fmt))))
      (fp-bv-make 6 (lambda (i) (if (= i 0) inv 0)))))

  (defun fp-bv-invalid-flag (op fmt operands)
    "Exact IEEE 754-2019 7.2 invalid-operation literal for OP on OPERANDS in FMT."
    (let ((w (fp-format-width fmt)))
      (flet ((snan (vs) (let ((r 0)) (dolist (v vs r) (setq r (fp-or r (fp-bv-fsnan v fmt))))))
             (nan (v) (fp-bv-fnan v fmt))
             (inf (v) (fp-bv-finf v fmt))
             (zero (v) (fp-bv-fzero v fmt))
             (sign (v) (fp-bv-bit v (1- w))))
        (case op
          ((fadd fsub)
           (destructuring-bind (a b) operands
             (let ((opp (fp-xor (sign a) (sign b))))
               (fp-or (snan operands)
                      (fp-and (fp-and (inf a) (inf b)) (if (eq op 'fadd) opp (fp-not opp)))))))
          (fmul
           (destructuring-bind (a b) operands
             (fp-or (snan operands)
                    (fp-or (fp-and (zero a) (inf b)) (fp-and (inf a) (zero b))))))
          (fdiv
           (destructuring-bind (a b) operands
             (fp-or (snan operands)
                    (fp-or (fp-and (zero a) (zero b)) (fp-and (inf a) (inf b))))))
          (fsqrt
           (destructuring-bind (a) operands
             (fp-or (snan operands) (fp-and (fp-not (nan a)) (fp-and (sign a) (fp-not (zero a)))))))
          (ffma
           (destructuring-bind (a b c) operands
             (let* ((any-nan (fp-or (nan a) (fp-or (nan b) (nan c))))
                    (inv-prod (fp-or (fp-and (zero a) (inf b)) (fp-and (inf a) (zero b))))
                    (inf-prod (fp-and (fp-or (inf a) (inf b)) (fp-not inv-prod))))
               (fp-or (snan operands)
                      (fp-and (fp-not any-nan)
                              (fp-or inv-prod
                                     (fp-and (fp-and inf-prod (inf c))
                                             (fp-xor (fp-xor (sign a) (sign b)) (sign c)))))))))
          ((fcvt fround-int fmin fmax fminnum fmaxnum feq flt fle funord) (snan operands))
          (t nil)))))

  (defun fp-bv-fnan-result (op fmt operands)
    "Literal: OP's IEEE result on OPERANDS in FMT is a NaN."
    (let ((w (fp-format-width (fp-fmt-from-w fmt)))
          (fmt (fp-fmt-from-w fmt)))
      (flet ((nan (vs) (let ((r 0)) (dolist (v vs r) (setq r (fp-or r (fp-bv-fnan v fmt))))))
             (sign (v) (fp-bv-bit v (1- w)))
             (inf (v) (fp-bv-finf v fmt))
             (zero (v) (fp-bv-fzero v fmt))
             (last-n (n) (nthcdr (- (length operands) n) operands)))
        (case op
          ((fadd fsub)
           (destructuring-bind (a b) (last-n 2)
             (let ((opp (fp-xor (sign a) (sign b))))
               (fp-or (nan (list a b))
                      (fp-and (fp-and (inf a) (inf b)) (if (eq op 'fadd) opp (fp-not opp)))))))
          (fmul
           (destructuring-bind (a b) (last-n 2)
             (fp-or (nan (list a b)) (fp-or (fp-and (zero a) (inf b)) (fp-and (inf a) (zero b))))))
          (fdiv
           (destructuring-bind (a b) (last-n 2)
             (fp-or (nan (list a b)) (fp-or (fp-and (zero a) (zero b)) (fp-and (inf a) (inf b))))))
          (fsqrt
           (destructuring-bind (a) (last-n 1)
             (fp-or (nan (list a)) (fp-and (sign a) (fp-not (zero a))))))
          (ffma
           (destructuring-bind (a b c) (last-n 3)
             (let* ((inv-prod (fp-or (fp-and (zero a) (inf b)) (fp-and (inf a) (zero b))))
                    (inf-prod (fp-and (fp-or (inf a) (inf b)) (fp-not inv-prod))))
               (fp-or (nan (list a b c))
                      (fp-or inv-prod
                             (fp-and (fp-and inf-prod (inf c))
                                     (fp-xor (fp-xor (sign a) (sign b)) (sign c))))))))
          ((flt fle feq fcvt fround-int fmin fmax) (nan operands))
          ((fminnum fmaxnum)
           (destructuring-bind (a b) (last-n 2)
             (fp-or (fp-or (fp-bv-fsnan a fmt) (fp-bv-fsnan b fmt))
                    (fp-and (fp-bv-fnan a fmt) (fp-bv-fnan b fmt)))))
          (t (let ((r 0)) (dolist (v operands r) (setq r (fp-or r (fp-bv-fnonfinite v fmt))))))))))

  ;; ---- exact rounding & normalization building blocks -----------------------------------

  (defun fp-bv-ieee-inc (rm sign lsb rbit sticky)
    "Literal: 1 iff magnitude cut after LSB with round bit RBIT and STICKY rounds up in mode RM.
     RM may be a constant code 0..4 (:rne :rna :rtz :rup :rdn) OR a symbolic BV holding 0..4."
    (let ((rne (fp-and rbit (fp-or sticky lsb)))
          (rna rbit)
          (rup (fp-and (fp-or rbit sticky) (fp-not sign)))
          (rdn (fp-and (fp-or rbit sticky) sign)))
      (if (integerp rm)
          (case rm (0 rne) (1 rna) (2 0) (3 rup) (t rdn))
          (fp-mux (fp-bv-eq rm (fp-bv-const 0)) rne
                  (fp-mux (fp-bv-eq rm (fp-bv-const 1)) rna
                          (fp-mux (fp-bv-eq rm (fp-bv-const 2)) 0
                                  (fp-mux (fp-bv-eq rm (fp-bv-const 3)) rup rdn)))))))

  (defun fp-bv-rshift-sticky (m s sbits)
    "Right-shift unsigned N-bit literal array M by the low SBITS bits of vector S.
     Returns (values q-arr rbit sticky)."
    (let* ((n (length m)) (x m) (r 0) (st 0))
      (dotimes (j sbits (values x r st))
        (let* ((step (ash 1 j))
               (sel (fp-bv-bit s j))
               (old-x x)
               (new-r (if (<= step n) (svref old-x (1- step)) 0))
               (dropped (fp-or st r)))
          (dotimes (i (min (1- step) n))
            (setq dropped (fp-or dropped (svref old-x i))))
          (setq x (fp-bv-make n (lambda (i)
                                  (fp-mux sel (if (< (+ i step) n) (svref old-x (+ i step)) 0)
                                          (svref old-x i))))
                r (fp-mux sel new-r r)
                st (fp-mux sel dropped st))))))

  (defun fp-bv-clz (arr)
    "Normalize unsigned N-bit literal array ARR so its leading 1 reaches bit N-1.
     Returns (values norm-arr lz-bv) where LZ-BV is the unsigned leading-zero count."
    (let* ((n (length arr))
           (k (max 1 (integer-length (max 1 (1- n)))))
           (cur arr)
           (bits (make-array k :initial-element 0)))
      (loop for j from (1- k) downto 0
            do (let ((step (ash 1 j)))
                 (if (< step n)
                     (let ((top 1))
                       (loop for i from (- n step) below n do (setq top (fp-and top (fp-not (svref cur i)))))
                       (let ((old cur))
                         (setq cur (fp-bv-make n (lambda (i)
                                                   (fp-mux top (if (>= i step) (svref old (- i step)) 0)
                                                           (svref old i))))))
                       (setf (svref bits j) top))
                     (setf (svref bits j) 0))))
      (values cur (fp-bv-unsigned bits))))

  (defun fp-bv-unpack (v fmt)
    "Unpack W-bit pattern V of FMT -> (values sign is-nan is-inf is-zero e-msb norm-sig).
     For finite nonzero V: NORM-SIG is a P-bit array (P = wm+1) with bit P-1 = 1, and
     V = (-1)^sign * NORM-SIG * 2^(e-msb - wm)."
    (multiple-value-bind (w we wm bias) (fp-format-spec fmt)
      (let* ((a (fp-bv-low v w))
             (sign (fp-bv-bit a (1- w)))
             (frac (fp-bv-make wm (lambda (i) (fp-bv-bit a i))))
             (frac-nz 0)
             (be (fp-bv-make (1+ we) (lambda (i) (if (< i we) (fp-bv-bit a (+ wm i)) 0))))
             (be-zero (fp-bv-zerop be))
             (be-max 1))
        (dotimes (i wm) (setq frac-nz (fp-or frac-nz (svref frac i))))
        (dotimes (i we) (setq be-max (fp-and be-max (svref be i))))
        (let* ((is-nan (fp-and be-max frac-nz))
               (is-inf (fp-and be-max (fp-not frac-nz)))
               (is-zero (fp-and be-zero (fp-not frac-nz)))
               (p (1+ wm)))
          (multiple-value-bind (norm-frac lz) (fp-bv-clz frac)
            (let* ((sig-sub (fp-bv-make p (lambda (i) (if (> i 0) (svref norm-frac (1- i)) 0))))
                   (sig-nrm (fp-bv-make p (lambda (i) (if (< i wm) (svref frac i) 1))))
                   (norm-sig (fp-bv-make p (lambda (i) (fp-mux be-zero (svref sig-sub i) (svref sig-nrm i)))))
                   (e-nrm (fp-bva-sub be (fp-bv-const bias) nil))
                   (e-sub (fp-bva-sub (fp-bv-const (- bias)) lz nil))
                   (e-msb (fp-bv-mux be-zero e-sub e-nrm nil)))
              (values sign is-nan is-inf is-zero e-msb norm-sig)))))))

  (defun fp-bv-ieee-round (fmt rm sign e-msb sig &key want-flags)
    "Round nonzero normalized (-1)^SIGN * SIG * 2^(E-MSB - (N - 1)) (N-bit array SIG with
     bit N-1 = 1) to FMT in rounding mode RM (constant 0..4 or symbolic BV).
     Returns (values bits-bv overflow-lit uf-before-lit uf-after-lit inexact-lit)."
    (multiple-value-bind (w we wm bias maxe) (fp-format-spec fmt)
      (declare (ignore we))
      (let* ((p (1+ wm))
             (emin (- 1 bias))
             (n0 (length sig))
             (src (if (< n0 p)
                      (let ((pad (- p n0)))
                        (fp-bv-make p (lambda (i) (if (>= i pad) (svref sig (- i pad)) 0))))
                      sig))
             (n (length src))
             (q-norm (fp-bv-make p (lambda (i) (svref src (+ (- n p) i)))))
             (lsb-n (svref q-norm 0))
             (rbit-n (if (> n p) (svref src (- n p 1)) 0))
             (sticky-n (let ((st 0))
                         (dotimes (i (max 0 (- n p 1)) st) (setq st (fp-or st (svref src i))))))
             (inc-n (fp-bv-ieee-inc rm sign lsb-n rbit-n sticky-n))
             (q2-n (fp-bva-add (fp-bv-unsigned q-norm) (fp-bv-const 0) inc-n (+ p 2)))
             (carry-n (fp-bv-bit q2-n p))
             (e-out-n (fp-bva-add (fp-bva-add e-msb (fp-bv-const bias) carry-n nil) (fp-bv-const 0) 0 nil))
             (ovf-n (fp-not (fp-bv-lt e-out-n (fp-bv-const maxe))))
             (ovf-inf (fp-bv-ieee-inc rm sign 0 1 1))
             (normal-bits
               (fp-bv-make (1+ w)
                           (lambda (i)
                             (cond ((< i wm) (fp-mux ovf-n (fp-not ovf-inf) (fp-and (fp-not carry-n) (fp-bv-bit q2-n i))))
                                   ((= i wm) (fp-mux ovf-n ovf-inf (fp-bv-bit e-out-n 0)))
                                   ((< i (1- w)) (fp-mux ovf-n 1 (fp-bv-bit e-out-n (- i wm))))
                                   ((= i (1- w)) sign)
                                   (t 0)))))
             ;; Subnormal / tiny branch: e-msb < emin
             (tiny (fp-bv-lt e-msb (fp-bv-const emin)))
             (d (fp-bva-sub (fp-bv-const emin) e-msb nil))
             (d-gt-p (fp-bv-lt (fp-bv-const p) d))
             (sbits (integer-length p))
             (extra-st (fp-or rbit-n sticky-n)))
        (multiple-value-bind (qs-raw r-raw st-raw) (fp-bv-rshift-sticky q-norm d sbits)
          (let* ((qs (fp-bv-make p (lambda (i) (fp-and (fp-not d-gt-p) (svref qs-raw i)))))
                 (rbit-s (fp-and (fp-not d-gt-p) r-raw))
                 (sticky-s (fp-or d-gt-p (fp-or st-raw extra-st)))
                 (inc-s (fp-bv-ieee-inc rm sign (svref qs 0) rbit-s sticky-s))
                 (q2-s (fp-bva-add (fp-bv-unsigned qs) (fp-bv-const 0) inc-s (+ p 2)))
                 (carry-s (fp-bv-bit q2-s wm))
                 (sub-bits
                   (fp-bv-make (1+ w)
                               (lambda (i)
                                 (cond ((< i wm) (fp-and (fp-not carry-s) (fp-bv-bit q2-s i)))
                                       ((= i wm) carry-s)
                                       ((< i (1- w)) 0)
                                       ((= i (1- w)) sign)
                                       (t 0)))))
                 (bits (fp-bv-mux tiny sub-bits normal-bits nil)))
            (if (not want-flags)
                bits
                (let* ((inex-n (fp-or ovf-n (fp-or rbit-n sticky-n)))
                       (inex-s (fp-or rbit-s sticky-s))
                       (inexact (fp-mux tiny inex-s inex-n))
                       (overflow (fp-and (fp-not tiny) ovf-n))
                       (uf-before (fp-and tiny inex-s))
                       (below-m1 (fp-bv-lt e-msb (fp-bv-const (1- emin))))
                       (tiny-after (fp-or below-m1 (fp-not carry-n)))
                       (uf-after (fp-and tiny (fp-and inex-s tiny-after))))
                  (values bits overflow uf-before uf-after inexact))))))))

  ;; ---- exact conversions (all 4 formats, constant or symbolic rounding mode) ------------

  (defun fp-bv-fcvt-to-int (fmt rm a lo hi &optional flags)
    "Exact IEEE 754 bit-blasting of (fcvt-to-int FMT RM A LO HI) for :f16/:bf16/:f32/:f64.
     RM may be constant 0..4 or a symbolic BV. FLAGS true returns the 5-bit flags word."
    (multiple-value-bind (w we wm bias) (fp-format-spec fmt)
      (let* ((k (max (integer-length (abs lo)) (integer-length (abs hi))))
             (av (fp-bv-low a w))
             (sign (fp-bv-bit av (1- w)))
             (frac (fp-bv-make wm (lambda (i) (fp-bv-bit av i))))
             (frac-nz 0)
             (be (fp-bv-make (1+ we) (lambda (i) (if (< i we) (fp-bv-bit av (+ wm i)) 0))))
             (be-zero (fp-bv-zerop be))
             (be-max 1))
        (dotimes (i wm) (setq frac-nz (fp-or frac-nz (svref frac i))))
        (dotimes (i we) (setq be-max (fp-and be-max (svref be i))))
        (let* ((is-nan (fp-and be-max frac-nz))
               (is-zero (fp-and be-zero (fp-not frac-nz)))
               (ge-k (fp-or be-max (fp-not (fp-bv-lt be (fp-bv-const (+ bias k))))))
               (lt-half (fp-bv-lt be (fp-bv-const (1- bias))))
               (ge-wm (fp-not (fp-bv-lt be (fp-bv-const (+ bias wm)))))
               (tiny-mag (fp-bv-unsigned (vector (fp-and (fp-not is-zero) (fp-bv-ieee-inc rm sign 0 0 1)))))
               (m (fp-bv-make (1+ wm) (lambda (i) (if (< i wm) (svref frac i) 1))))
               (s (fp-bva-sub (fp-bv-const (+ bias wm)) be nil))
               (cut 0)
               (mag-frac
                 (multiple-value-bind (q rbit sticky) (fp-bv-rshift-sticky m s (integer-length (1+ wm)))
                   (setq cut (fp-or rbit sticky))
                   (let* ((inc (fp-bv-ieee-inc rm sign (svref q 0) rbit sticky))
                          (fw (min k wm))
                          (qu (fp-bv-make (+ fw 2) (lambda (i) (if (< i fw) (svref q i) 0)))))
                     (fp-bva-add qu (fp-bv-const 0) inc (+ fw 2)))))
               (mag (if (> k wm)
                        (let* ((sh (fp-bva-sub be (fp-bv-const (+ bias wm)) nil))
                               (shbits (integer-length (1- (- k wm))))
                               (u (fp-bv-make k (lambda (i) (if (<= i wm) (svref m i) 0)))))
                          (dotimes (j shbits)
                            (let* ((step (ash 1 j)) (sel (fp-bv-bit sh j)) (old u))
                              (setq u (fp-bv-make k (lambda (i)
                                                      (fp-mux sel (if (< i step) 0 (svref old (- i step)))
                                                              (svref old i)))))))
                          (let ((mag-int (fp-bv-unsigned u)))
                            (fp-bv-mux lt-half tiny-mag (fp-bv-mux ge-wm mag-int mag-frac nil) nil)))
                        (fp-bv-mux lt-half tiny-mag mag-frac nil)))
               (v (fp-bv-mux sign (fp-bva-neg mag nil) mag nil))
               (v-lo (fp-bv-const lo))
               (v-hi (fp-bv-const hi)))
          (if flags
              (let* ((invalid (fp-or is-nan (fp-or ge-k (fp-or (fp-bv-lt v v-lo) (fp-bv-lt v-hi v)))))
                     (inexact (fp-mux lt-half (fp-not is-zero) (fp-and (fp-not ge-wm) cut))))
                (fp-bv-make 6 (lambda (i) (case i (0 invalid) (4 (fp-and (fp-not invalid) inexact)) (t 0)))))
              (let* ((clamped (fp-bv-mux (fp-bv-lt v v-lo) v-lo (fp-bv-mux (fp-bv-lt v-hi v) v-hi v nil) nil))
                     (sat (fp-bv-mux sign v-lo v-hi nil))
                     (non-nan (fp-bv-mux ge-k sat clamped nil)))
                (fp-bv-trim (fp-bv-mux is-nan (fp-bv-const 0) non-nan nil))))))))

  (defun fp-bv-int-to-f (fmt rm v &optional flags)
    "Exact IEEE 754 bit-blasting of (int-to-f FMT RM V) for :f16/:bf16/:f32/:f64.
     V is read as a 65-bit two's-complement integer; handles overflow for :f16."
    (multiple-value-bind (w we wm bias maxe) (fp-format-spec fmt)
      (declare (ignore we))
      (let* ((p (1+ wm))
             (v65 (fp-bv-low v 65))
             (sign (fp-bv-bit v65 64))
             (mag (fp-bv-mux sign (fp-bva-neg (fp-bv-make 66 (lambda (i) (fp-bv-bit v65 (min i 64)))) 66) v65 66))
             (n (fp-bv-make 65 (lambda (i) (fp-bv-bit mag i))))
             (zero (fp-bv-zerop n)))
        (multiple-value-bind (norm lz) (fp-bv-clz n)
          (let* ((lsb (svref norm (- 65 p)))
                 (rbit (svref norm (- 64 p)))
                 (sticky (let ((r 0)) (dotimes (i (- 64 p) r) (setq r (fp-or r (svref norm i))))))
                 (inc (fp-bv-ieee-inc rm sign lsb rbit sticky))
                 (sig (fp-bva-add (fp-bv-unsigned (fp-bv-make p (lambda (i) (svref norm (+ (- 65 p) i)))))
                                 (fp-bv-const 0) inc (+ p 2)))
                 (carry (fp-bv-bit sig p))
                 (e (fp-bva-add (fp-bva-sub (fp-bv-const (+ bias 64)) lz nil) (fp-bv-const 0) carry nil))
                 (ovf (fp-and (fp-not zero) (fp-not (fp-bv-lt e (fp-bv-const maxe)))))
                 (ovf-inf (fp-bv-ieee-inc rm sign 0 1 1)))
            (if flags
                (let ((inex (fp-and (fp-not zero) (fp-or ovf (fp-or rbit sticky)))))
                  (fp-bv-make 6 (lambda (i) (case i (2 ovf) (4 inex) (t 0)))))
                (let ((bits (fp-bv-make w
                                        (lambda (i)
                                          (cond ((< i wm)
                                                 (fp-mux ovf (fp-not ovf-inf) (fp-and (fp-not carry) (fp-bv-bit sig i))))
                                                ((= i wm) (fp-mux ovf ovf-inf (fp-bv-bit e 0)))
                                                ((< i (1- w)) (fp-mux ovf 1 (fp-bv-bit e (- i wm))))
                                                (t sign))))))
                  (fp-bv-mux zero (fp-bv-const 0) (fp-bv-unsigned bits) nil))))))))

  (defun fp-bv-int-to-f-flags (fmt rm v)
    "Exact 5-bit flags for (fflags int-to-f FMT RM V) across :f16/:bf16/:f32/:f64."
    (fp-bv-int-to-f fmt rm v t))

  (defun fp-bv-fround-int (fmt rm a &key host-p host-nan-fn)
    "Exact IEEE 754 bit-blasting of (fround-int FMT RM A) for :f16/:bf16/:f32/:f64."
    (multiple-value-bind (w we wm bias maxe dnan) (fp-format-spec fmt)
      (declare (ignore maxe))
      (let* ((av (fp-bv-low a w))
             (sign (fp-bv-bit av (1- w)))
             (frac (fp-bv-make wm (lambda (i) (fp-bv-bit av i))))
             (frac-nz 0)
             (be (fp-bv-make (1+ we) (lambda (i) (if (< i we) (fp-bv-bit av (+ wm i)) 0))))
             (be-zero (fp-bv-zerop be))
             (be-max 1))
        (dotimes (i wm) (setq frac-nz (fp-or frac-nz (svref frac i))))
        (dotimes (i we) (setq be-max (fp-and be-max (svref be i))))
        (let* ((is-nan (fp-and be-max frac-nz))
               (is-zero (fp-and be-zero (fp-not frac-nz)))
               (ge-wm (fp-not (fp-bv-lt be (fp-bv-const (+ bias wm)))))
               (keep (fp-or is-zero ge-wm))
               (lt-one (fp-bv-lt be (fp-bv-const bias)))
               (eq-half (fp-bv-eq be (fp-bv-const (1- bias))))
               (inc-small (fp-bv-ieee-inc rm sign 0 eq-half (fp-mux eq-half frac-nz 1)))
               (res-small (fp-bv-make (1+ w)
                                      (lambda (i)
                                        (cond ((< i wm) 0)
                                              ((< i (1- w)) (if (logbitp (- i wm) bias) inc-small 0))
                                              ((= i (1- w)) sign)
                                              (t 0)))))
               (m (fp-bv-make (1+ wm) (lambda (i) (if (< i wm) (svref frac i) 1))))
               (s (fp-bva-sub (fp-bv-const (+ bias wm)) be nil))
               (sbits (integer-length (1+ wm)))
               (inc-mid
                 (multiple-value-bind (q rbit sticky) (fp-bv-rshift-sticky m s sbits)
                   (fp-bv-ieee-inc rm sign (svref q 0) rbit sticky)))
               (step (let ((v (fp-bv-make (1+ wm) (lambda (i) (if (= i 0) 1 0)))))
                       (dotimes (j sbits v)
                         (let* ((k (ash 1 j)) (sel (fp-bv-bit s j)) (old v))
                           (setq v (fp-bv-make (1+ wm)
                                               (lambda (i)
                                                 (fp-mux sel (if (< i k) 0 (svref old (- i k))) (svref old i)))))))))
               (below (let ((b (make-array (1+ wm) :initial-element 0)))
                        (loop for i from (1- wm) downto 0
                              do (setf (svref b i) (fp-or (svref b (1+ i)) (svref step (1+ i)))))
                        b))
               (body-base (fp-bv-make w (lambda (i)
                                          (cond ((< i wm) (fp-and (svref frac i) (fp-not (svref below i))))
                                                ((< i (1- w)) (svref be (- i wm)))
                                                (t 0)))))
               (body-inc (fp-bv-make w (lambda (i) (if (<= i wm) (fp-and inc-mid (svref step i)) 0))))
               (body (fp-bva-add body-base body-inc 0 (1- w)))
               (res-mid (fp-bv-make (1+ w)
                                    (lambda (i)
                                      (cond ((< i (1- w)) (svref body i))
                                            ((= i (1- w)) sign)
                                            (t 0)))))
               (non-nan (fp-bv-mux keep av (fp-bv-mux lt-one res-small res-mid nil) nil))
               (nan-val (if (not host-p)
                            (fp-bv-const dnan)
                            (funcall host-nan-fn is-nan av))))
          (fp-bv-low (fp-bv-mux is-nan nan-val non-nan nil) w)))))

  (defun fp-bv-fcvt (to-fmt from-fmt rm a &key host-p host-nan-fn flags tiny)
    "Exact IEEE 754 bit-blasting of (fcvt TO-FMT FROM-FMT RM A) across all 16 pairs of
     :f16/:bf16/:f32/:f64. FLAGS true returns the 5-bit flags word (TINY :before or :after)."
    (multiple-value-bind (wt wet wmt biast maxet dnant) (fp-format-spec to-fmt)
      (declare (ignore wet wmt biast maxet))
      (let* ((wf (fp-format-width from-fmt))
             (av (fp-bv-low a wf))
             (is-snan (fp-bv-fsnan av from-fmt)))
        ;; Fast path: :bf16 -> :f32 (same 8-bit exponent & bias 127; exact shift by 16 on non-NaN!)
        (when (and (eq to-fmt :f32) (eq from-fmt :bf16))
          (let ((is-nan (fp-bv-fnan av :bf16)))
            (when flags
              (return-from fp-bv-fcvt (fp-bv-make 6 (lambda (i) (if (= i 0) is-snan 0)))))
            (let* ((widened (fp-bv-make 33 (lambda (i)
                                             (cond ((< i 16) 0)
                                                   ((< i 32) (fp-bv-bit av (- i 16)))
                                                   (t 0)))))
                   (nan-val (if (not host-p) (fp-bv-const dnant) (funcall host-nan-fn is-nan av))))
              (return-from fp-bv-fcvt (fp-bv-low (fp-bv-mux is-nan nan-val widened nil) 32)))))
        ;; Same-format identity
        (when (eq to-fmt from-fmt)
          (let ((is-nan (fp-bv-fnan av from-fmt)))
            (when flags
              (return-from fp-bv-fcvt (fp-bv-make 6 (lambda (i) (if (= i 0) is-snan 0)))))
            (let ((nan-val (if (not host-p) (fp-bv-const dnant) (funcall host-nan-fn is-nan av))))
              (return-from fp-bv-fcvt (fp-bv-low (fp-bv-mux is-nan nan-val av nil) wt)))))
        ;; General exact conversion via unpack + ieee-round
        (multiple-value-bind (sign is-nan is-inf is-zero e-msb norm-sig) (fp-bv-unpack av from-fmt)
          (multiple-value-bind (rounded ovf uf-before uf-after inexact)
              (fp-bv-ieee-round to-fmt rm sign e-msb norm-sig :want-flags flags)
            (let ((special (fp-or is-nan (fp-or is-inf is-zero))))
              (if flags
                  (let* ((fin (fp-not special))
                         (uf (if (eq tiny :before) uf-before uf-after)))
                    (fp-bv-make 6 (lambda (i)
                                    (case i
                                      (0 is-snan)
                                      (2 (fp-and fin ovf))
                                      (3 (fp-and fin uf))
                                      (4 (fp-and fin inexact))
                                      (t 0)))))
                  (let* ((nan-val (if (not host-p) (fp-bv-const dnant) (funcall host-nan-fn is-nan av)))
                         (inf-val (fp-bv-finfinity (fp-bv-unsigned (vector sign)) to-fmt))
                         (zero-val (fp-bv-make (1+ wt) (lambda (i) (if (= i (1- wt)) sign 0)))))
                    (fp-bv-low (fp-bv-mux is-nan nan-val
                                          (fp-bv-mux is-inf inf-val
                                                     (fp-bv-mux is-zero zero-val rounded nil) nil) nil)
                               wt)))))))))

  ;; ---- exact power-of-two scaling (all 4 formats, zero multiplier) ----------------------

  (defun fp-bv-pow2-candidate-p (v fmt)
    "True when every fraction bit of V in FMT is statically constant 0 (so V is 0, inf, or ±2^k)."
    (multiple-value-bind (w we wm) (fp-format-spec fmt)
      (declare (ignore w we))
      (dotimes (i wm t)
        (unless (eql (fp-bv-bit v i) 0) (return nil)))))

  (defun fp-bv-scale (fmt rm x p &key divide-p host-p host-nan-fn)
    "Exact IEEE 754 bit-blasting of (fmul FMT RM X P) or (fdiv FMT RM X P) when P has all
     fraction bits statically 0 (zero, infinity, or ±2^k). Exact across all 4 formats, all
     rounding modes, subnormals, overflow, and special values."
    (multiple-value-bind (w we wm bias maxe dnan) (fp-format-spec fmt)
      (declare (ignore maxe))
      (let* ((xv (fp-bv-low x w))
             (pv (fp-bv-low p w))
             (sp (fp-bv-bit pv (1- w)))
             (bep (fp-bv-make (1+ we) (lambda (i) (if (< i we) (fp-bv-bit pv (+ wm i)) 0))))
             (p-zero (fp-bv-zerop bep))
             (p-inf (let ((e 1)) (dotimes (i we e) (setq e (fp-and e (svref bep i)))))))
        (multiple-value-bind (sx nan-x inf-x zero-x ex sig-x) (fp-bv-unpack xv fmt)
          (let* ((s (fp-xor sx sp))
                 (ep (fp-bva-sub bep (fp-bv-const bias) nil))
                 (e-out (if divide-p (fp-bva-sub ex ep nil) (fp-bva-add ex ep 0 nil)))
                 (invalid (if divide-p
                              (fp-or (fp-and inf-x p-inf) (fp-and zero-x p-zero))
                              (fp-or (fp-and inf-x p-zero) (fp-and zero-x p-inf))))
                 (is-nan (fp-or nan-x invalid))
                 (is-inf (if divide-p (fp-or inf-x p-zero) (fp-or inf-x p-inf)))
                 (is-zero (if divide-p (fp-or zero-x p-inf) (fp-or zero-x p-zero)))
                 (rounded (fp-bv-ieee-round fmt rm s e-out sig-x))
                 (nan-val (if (not host-p) (fp-bv-const dnan) (funcall host-nan-fn is-nan (list xv pv))))
                 (inf-val (fp-bv-finfinity (fp-bv-unsigned (vector s)) fmt))
                 (zero-val (fp-bv-make (1+ w) (lambda (i) (if (= i (1- w)) s 0)))))
            (fp-bv-low (fp-bv-mux is-nan nan-val
                                  (fp-bv-mux is-inf inf-val
                                             (fp-bv-mux is-zero zero-val rounded nil) nil) nil)
                       w))))))

  ;; ---- full bit-blasted IEEE 754 arithmetic for :f16 and :bf16 --------------------------

  (defun fp-bv-zero-sign-cancel (rm)
    "Sign literal of an exact zero cancellation (a + -a): 1 iff RM is :rdn (code 4)."
    (if (integerp rm) (if (= rm 4) 1 0) (fp-bv-eq rm (fp-bv-const 4))))

  (defun fp-bv-add-parts (fmt rm sa za ea ma sb zb eb mb)
    "Exact IEEE 754 sum of two normalized (or zero) signed significands MA, MB of equal width W
     with leading-1 exponents EA, EB, rounded once to FMT in mode RM."
    (let* ((w (fp-format-width fmt))
           (mw (length ma))
           (rdn (fp-bv-zero-sign-cancel rm))
           (both-z (fp-and za zb))
           (z-sign (fp-mux rdn (fp-or sa sb) (fp-and sa sb)))
           (z-both-val (fp-bv-make (1+ w) (lambda (i) (if (= i (1- w)) z-sign 0))))
           (only-a (fp-bv-ieee-round fmt rm sa ea ma))
           (only-b (fp-bv-ieee-round fmt rm sb eb mb))
           ;; Swap so hi has >= exponent
           (swap (fp-bv-lt ea eb))
           (s-hi (fp-mux swap sb sa)) (s-lo (fp-mux swap sa sb))
           (e-hi (fp-bv-mux swap eb ea nil)) (e-lo (fp-bv-mux swap ea eb nil))
           (m-hi (fp-bv-make mw (lambda (i) (fp-mux swap (svref mb i) (svref ma i)))))
           (m-lo (fp-bv-make mw (lambda (i) (fp-mux swap (svref ma i) (svref mb i)))))
           (diff (fp-bva-sub e-hi e-lo nil))
           (lim (+ mw 2))
           (huge (fp-bv-lt (fp-bv-const lim) diff))
           (sbits (integer-length (1+ lim)))
           (lo-pad (fp-bv-make (+ mw 2) (lambda (i) (if (>= i 2) (svref m-lo (- i 2)) 0)))))
      (multiple-value-bind (q-lo r-lo st-lo) (fp-bv-rshift-sticky lo-pad diff sbits)
        (let* ((aw (+ mw 3))
               (st-bit (fp-or huge (fp-or r-lo st-lo)))
               (a-aln (fp-bv-unsigned (fp-bv-make aw (lambda (i) (if (>= i 3) (svref m-hi (- i 3)) 0)))))
               (b-aln (fp-bv-unsigned (fp-bv-make aw (lambda (i)
                                                       (cond ((= i 0) st-bit)
                                                             (t (fp-and (fp-not huge) (svref q-lo (1- i)))))))))
               (same-s (fp-not (fp-xor s-hi s-lo)))
               ;; Same-sign sum
               (sum-v (fp-bva-add a-aln b-aln 0 (+ aw 2)))
               (sum-top (fp-bv-bit sum-v aw))
               (sum-norm (fp-bv-make (1+ aw)
                                     (lambda (i)
                                       (fp-mux sum-top (fp-bv-bit sum-v i)
                                               (if (> i 0) (fp-bv-bit sum-v (1- i)) 0)))))
               (sum-e (fp-bva-add e-hi (fp-bv-const 0) sum-top nil))
               ;; Opposite-sign difference
               (a-lt-b (fp-bv-lt a-aln b-aln))
               (eq-ab (fp-bv-eq a-aln b-aln))
               (diff-sign (fp-mux a-lt-b s-lo s-hi))
               (diff-v (fp-bv-mux a-lt-b (fp-bva-sub b-aln a-aln (1+ aw)) (fp-bva-sub a-aln b-aln (1+ aw)) (1+ aw)))
               (diff-arr (fp-bv-make aw (lambda (i) (fp-bv-bit diff-v i)))))
          (multiple-value-bind (diff-norm lz) (fp-bv-clz diff-arr)
            (let* ((diff-e (fp-bva-sub e-hi lz nil))
                   (sum-res (fp-bv-ieee-round fmt rm s-hi sum-e sum-norm))
                   (diff-cancel (fp-bv-make (1+ w) (lambda (i) (if (= i (1- w)) rdn 0))))
                   (diff-nz-res (fp-bv-ieee-round fmt rm diff-sign diff-e diff-norm))
                   (diff-res (fp-bv-mux eq-ab diff-cancel diff-nz-res nil))
                   (core-res (fp-bv-mux same-s sum-res diff-res nil)))
              (fp-bv-low (fp-bv-mux both-z z-both-val
                                    (fp-bv-mux za only-b (fp-bv-mux zb only-a core-res nil) nil) nil)
                         w)))))))

  (defun fp-bv-add (fmt rm a b &key host-p host-nan-fn)
    "Full exact IEEE 754 bit-blasted addition for :f16/:bf16."
    (multiple-value-bind (w we wm bias maxe dnan) (fp-format-spec fmt)
      (declare (ignore we wm bias maxe))
      (let ((av (fp-bv-low a w)) (bv (fp-bv-low b w)))
        (multiple-value-bind (sa nan-a inf-a zero-a ea ma) (fp-bv-unpack av fmt)
          (multiple-value-bind (sb nan-b inf-b zero-b eb mb) (fp-bv-unpack bv fmt)
            (let* ((inv (fp-and (fp-and inf-a inf-b) (fp-xor sa sb)))
                   (is-nan (fp-or (fp-or nan-a nan-b) inv))
                   (nan-val (if (not host-p) (fp-bv-const dnan) (funcall host-nan-fn is-nan (list av bv))))
                   (core (fp-bv-add-parts fmt rm sa zero-a ea ma sb zero-b eb mb)))
              (fp-bv-low (fp-bv-mux is-nan nan-val
                                    (fp-bv-mux inf-a av (fp-bv-mux inf-b bv core nil) nil) nil)
                         w)))))))

  (defun fp-bv-sub (fmt rm a b &key host-p host-nan-fn)
    "Full exact IEEE 754 bit-blasted subtraction for :f16/:bf16."
    (let* ((w (fp-format-width fmt))
           (bv (fp-bv-low b w))
           (nb (fp-bv-mux (fp-bv-fnan bv fmt) bv (fp-bv-fneg bv fmt) nil)))
      (fp-bv-add fmt rm a nb :host-p host-p :host-nan-fn host-nan-fn)))

  (defun fp-bv-mul (fmt rm a b &key host-p host-nan-fn)
    "Full exact IEEE 754 bit-blasted multiplication for :f16/:bf16."
    (multiple-value-bind (w we wm bias maxe dnan) (fp-format-spec fmt)
      (declare (ignore we bias maxe))
      (let ((av (fp-bv-low a w)) (bv (fp-bv-low b w)) (p (1+ wm)))
        (multiple-value-bind (sa nan-a inf-a zero-a ea ma) (fp-bv-unpack av fmt)
          (multiple-value-bind (sb nan-b inf-b zero-b eb mb) (fp-bv-unpack bv fmt)
            (let* ((s (fp-xor sa sb))
                   (inv (fp-or (fp-and inf-a zero-b) (fp-and zero-a inf-b)))
                   (is-nan (fp-or (fp-or nan-a nan-b) inv))
                   (is-inf (fp-or inf-a inf-b))
                   (is-zero (fp-or zero-a zero-b))
                   (prod (fp-bv-mul-u ma mb))
                   (p2 (* 2 p))
                   (top (svref prod (1- p2)))
                   (norm (fp-bv-make p2 (lambda (i)
                                          (fp-mux top (svref prod i) (if (> i 0) (svref prod (1- i)) 0)))))
                   (e-out (fp-bva-add (fp-bva-add ea eb 0 nil) (fp-bv-const 0) top nil))
                   (rounded (fp-bv-ieee-round fmt rm s e-out norm))
                   (nan-val (if (not host-p) (fp-bv-const dnan) (funcall host-nan-fn is-nan (list av bv))))
                   (inf-val (fp-bv-finfinity (fp-bv-unsigned (vector s)) fmt))
                   (zero-val (fp-bv-make (1+ w) (lambda (i) (if (= i (1- w)) s 0)))))
              (fp-bv-low (fp-bv-mux is-nan nan-val
                                    (fp-bv-mux is-inf inf-val
                                               (fp-bv-mux is-zero zero-val rounded nil) nil) nil)
                         w)))))))

  (defun fp-bv-div (fmt rm a b &key host-p host-nan-fn)
    "Full exact IEEE 754 bit-blasted division for :f16/:bf16."
    (multiple-value-bind (w we wm bias maxe dnan) (fp-format-spec fmt)
      (declare (ignore we bias maxe))
      (let ((av (fp-bv-low a w)) (bv (fp-bv-low b w)) (p (1+ wm)))
        (multiple-value-bind (sa nan-a inf-a zero-a ea ma) (fp-bv-unpack av fmt)
          (multiple-value-bind (sb nan-b inf-b zero-b eb mb) (fp-bv-unpack bv fmt)
            (let* ((s (fp-xor sa sb))
                   (inv (fp-or (fp-and inf-a inf-b) (fp-and zero-a zero-b)))
                   (is-nan (fp-or (fp-or nan-a nan-b) inv))
                   (is-inf (fp-or inf-a zero-b))
                   (is-zero (fp-or zero-a inf-b))
                   (lt (fp-bv-ult-arr ma mb p))
                   (e-q (fp-bva-sub (fp-bva-sub ea eb nil) (fp-bv-unsigned (vector lt)) nil))
                   (rem (fp-bv-unsigned (fp-bv-make (1+ p)
                                                    (lambda (i)
                                                      (fp-mux lt (if (> i 0) (svref ma (1- i)) 0)
                                                              (if (< i p) (svref ma i) 0))))))
                   (div (fp-bv-unsigned mb))
                   (qbits (make-array (1+ p) :initial-element 0)))
              (loop for i from p downto 0
                    do (let* ((ge (fp-not (fp-bv-lt rem div)))
                              (sub (fp-bva-sub rem div (+ p 2)))
                              (next (fp-bv-mux ge sub rem (+ p 2))))
                         (setf (svref qbits i) ge)
                         (setq rem (if (> i 0)
                                       (fp-bv-make (+ p 2) (lambda (k) (if (> k 0) (fp-bv-bit next (1- k)) 0)))
                                       next))))
              (let* ((sticky (fp-not (fp-bv-zerop rem)))
                     (qs (fp-bv-make (+ p 2) (lambda (i) (if (= i 0) sticky (svref qbits (1- i))))))
                     (rounded (fp-bv-ieee-round fmt rm s e-q qs))
                     (nan-val (if (not host-p) (fp-bv-const dnan) (funcall host-nan-fn is-nan (list av bv))))
                     (inf-val (fp-bv-finfinity (fp-bv-unsigned (vector s)) fmt))
                     (zero-val (fp-bv-make (1+ w) (lambda (i) (if (= i (1- w)) s 0)))))
                (fp-bv-low (fp-bv-mux is-nan nan-val
                                      (fp-bv-mux is-inf inf-val
                                                 (fp-bv-mux is-zero zero-val rounded nil) nil) nil)
                           w))))))))

  (defun fp-bv-sqrt (fmt rm a &key host-p host-nan-fn)
    "Full exact IEEE 754 bit-blasted square root for :f16/:bf16."
    (multiple-value-bind (w we wm bias maxe dnan) (fp-format-spec fmt)
      (declare (ignore we bias maxe))
      (let ((av (fp-bv-low a w)) (p (1+ wm)))
        (multiple-value-bind (sa nan-a inf-a zero-a ea ma) (fp-bv-unpack av fmt)
          (let* ((is-nan (fp-or nan-a (fp-and sa (fp-not zero-a))))
                 (odd (fp-bv-bit ea 0))
                 (e-half (fp-bv-make (max 1 (1- (length ea))) (lambda (i) (fp-bv-bit ea (1+ i)))))
                 (rad (fp-bv-make (1+ p)
                                  (lambda (i)
                                    (fp-mux odd (if (> i 0) (svref ma (1- i)) 0)
                                            (if (< i p) (svref ma i) 0)))))
                 (root (fp-bv-const 0))
                 (rem (fp-bv-const 0)))
            (loop for k from p downto 0
                  do (let* ((hi-idx (+ (* 2 k) 1))
                            (lo-idx (* 2 k))
                            (b-hi (if (>= hi-idx (1+ p)) (svref rad (- hi-idx (1+ p))) 0))
                            (b-lo (if (>= lo-idx (1+ p)) (svref rad (- lo-idx (1+ p))) 0))
                            (rw (+ (length rem) 2))
                            (r4 (fp-bv-make rw (lambda (i) (case i
                                                             (0 b-lo)
                                                             (1 b-hi)
                                                             (t (fp-bv-bit rem (- i 2)))))))
                            (tw (+ (length root) 2))
                            (trial (fp-bv-make tw (lambda (i) (case i
                                                                (0 1)
                                                                (1 0)
                                                                (t (fp-bv-bit root (- i 2)))))))
                            (ge (fp-not (fp-bv-lt r4 trial)))
                            (sub (fp-bva-sub r4 trial nil)))
                       (setq rem (fp-bv-trim (fp-bv-mux ge sub r4 nil))
                             root (fp-bv-trim (fp-bv-make (1+ (length root))
                                                          (lambda (i) (if (= i 0) ge (fp-bv-bit root (1- i)))))))))
            (let* ((sticky (fp-not (fp-bv-zerop rem)))
                   (rs (fp-bv-make (+ p 2) (lambda (i) (if (= i 0) sticky (fp-bv-bit root (1- i))))))
                   (rounded (fp-bv-ieee-round fmt rm 0 e-half rs))
                   (nan-val (if (not host-p) (fp-bv-const dnan) (funcall host-nan-fn is-nan (list av))))
                   (zero-val (fp-bv-make (1+ w) (lambda (i) (if (= i (1- w)) sa 0)))))
              (fp-bv-low (fp-bv-mux is-nan nan-val
                                    (fp-bv-mux zero-a zero-val
                                               (fp-bv-mux inf-a av rounded nil) nil) nil)
                         w)))))))

  (defun fp-bv-fma (fmt rm a b c &key host-p host-nan-fn)
    "Full exact IEEE 754 bit-blasted fused multiply-add for :f16/:bf16."
    (multiple-value-bind (w we wm bias maxe dnan) (fp-format-spec fmt)
      (declare (ignore we bias maxe))
      (let ((av (fp-bv-low a w)) (bv (fp-bv-low b w)) (cv (fp-bv-low c w)) (p (1+ wm)))
        (multiple-value-bind (sa nan-a inf-a zero-a ea ma) (fp-bv-unpack av fmt)
          (multiple-value-bind (sb nan-b inf-b zero-b eb mb) (fp-bv-unpack bv fmt)
            (multiple-value-bind (sc nan-c inf-c zero-c ec mc) (fp-bv-unpack cv fmt)
              (let* ((sp (fp-xor sa sb))
                     (inv-p (fp-or (fp-and inf-a zero-b) (fp-and zero-a inf-b)))
                     (inf-p (fp-and (fp-or inf-a inf-b) (fp-not inv-p)))
                     (zero-p (fp-and (fp-or zero-a zero-b) (fp-not inv-p)))
                     (inv-sum (fp-and (fp-and inf-p inf-c) (fp-xor sp sc)))
                     (is-nan (fp-or (fp-or nan-a (fp-or nan-b nan-c)) (fp-or inv-p inv-sum)))
                     (prod (fp-bv-mul-u ma mb))
                     (p2 (* 2 p))
                     (top (svref prod (1- p2)))
                     (mp (fp-bv-make p2 (lambda (i) (fp-mux top (svref prod i) (if (> i 0) (svref prod (1- i)) 0)))))
                     (ep (fp-bva-add (fp-bva-add ea eb 0 nil) (fp-bv-const 0) top nil))
                     (mc2 (fp-bv-make p2 (lambda (i) (if (>= i p) (svref mc (- i p)) 0))))
                     (core (fp-bv-add-parts fmt rm sp zero-p ep mp sc zero-c ec mc2))
                     (nan-val (if (not host-p) (fp-bv-const dnan) (funcall host-nan-fn is-nan (list av bv cv))))
                     (inf-p-val (fp-bv-finfinity (fp-bv-unsigned (vector sp)) fmt)))
                (fp-bv-low (fp-bv-mux is-nan nan-val
                                      (fp-bv-mux inf-p inf-p-val (fp-bv-mux inf-c cv core nil) nil) nil)
                           w))))))))

  ;; ---- exact IEEE 754-2019 SAT axioms for uninterpreted :f32/:f64 arithmetic ------------

  (defun fp-bv-arith-facts (op fmt rm operands result)
    "List of sound IEEE 754-2019 AIG constraint literals for an uninterpreted :f32/:f64
     arithmetic application OP in FMT/RM on OPERANDS giving RESULT (zero sampling)."
    (unless (keywordp rm)
      (return-from fp-bv-arith-facts nil))
    (multiple-value-bind (w we wm bias maxe dnan) (fp-format-spec fmt)
      (declare (ignore we maxe))
      (let* ((other (fp-bv-fnan-result op fmt operands))
             (facts nil)
             (r (fp-bv-low result w))
             (one-bits (ash bias wm)))
        ;; Non-NaN when no NaN operand and not invalid; guest NaN is default NaN.
        (push (fp-or other (fp-not (fp-bv-fnan r fmt))) facts)
        (when (member op '(fadd fsub fmul fdiv fsqrt ffma fround-int))
          (push (fp-or (fp-not other) (fp-bv-fnan r fmt)) facts)
          (push (fp-or (fp-not other) (fp-bv-eq r (fp-bv-const dnan))) facts))
        ;; fadd: infinite operand -> that infinity; zero identity (IEEE 754-2019 6.3)
        (when (and (eq op 'fadd) (= (length operands) 2))
          (destructuring-bind (a b) operands
            (dolist (v operands)
              (push (fp-or (fp-or other (fp-not (fp-bv-finf v fmt))) (fp-bv-eq r v)) facts))
            (let* ((za (fp-bv-fzero a fmt)) (zb (fp-bv-fzero b fmt))
                   (sa (fp-bv-bit a (1- w))) (sb (fp-bv-bit b (1- w)))
                   (rdn-p (eq rm :rdn))
                   (zsign (if rdn-p (fp-or sa sb) (fp-and sa sb)))
                   (zres (fp-bv-make (1+ w) (lambda (i) (if (= i (1- w)) zsign 0)))))
              ;; a + ±0 = a when a != 0 (and not NaN); ±0 + b = b when b != 0
              (push (fp-or (fp-or other (fp-not (fp-and zb (fp-not za)))) (fp-bv-eq r a)) facts)
              (push (fp-or (fp-or other (fp-not (fp-and za (fp-not zb)))) (fp-bv-eq r b)) facts)
              (when (keywordp rm)
                (push (fp-or (fp-not (fp-and za zb)) (fp-bv-eq r zres)) facts))
              (let ((opposite (fp-bv-eq a (fp-bv-fneg b fmt))) (split (fp-xor sa sb)))
                ;; a zero only of zeros or of a number less itself: a sum of two of the format's numbers is a multiple
                ;; of its least one, so none is rounded to zero (IEEE 754-2019 7.5: a tiny sum is exact)
                (push (fp-or (fp-or other (fp-not (fp-bv-fzero r fmt))) (fp-or (fp-and za zb) opposite)) facts)
                ;; and a number less itself is one, its sign the mode's: - toward minus infinity alone (6.3)
                (push (fp-or (fp-or other (fp-not opposite))
                             (fp-bv-eq r (fp-bv-make (1+ w) (lambda (i) (if (and rdn-p (= i (1- w))) 1 0)))))
                      facts)
                ;; of numbers of one sign: that sign, and no less than either, which is a number of the format, so no
                ;; rounding goes under it (4.3)
                (push (fp-or (fp-or other split) (fp-not (fp-xor (fp-bv-bit r (1- w)) sa))) facts)
                (dolist (v operands)
                  (push (fp-or (fp-or other split)
                               (fp-not (fp-bv-ult-arr (fp-bv-low r (1- w)) (fp-bv-low v (1- w)) (1- w))))
                        facts))))))
        ;; fsqrt: ±0 -> ±0, +inf -> +inf, +1.0 -> +1.0, and sign(r) = sign(a) when non-NaN
        (when (and (eq op 'fsqrt) (= (length operands) 1))
          (let ((a (first operands)))
            (push (fp-or other (fp-not (fp-xor (fp-bv-bit r (1- w)) (fp-bv-bit a (1- w))))) facts)
            (push (fp-or (fp-not (fp-bv-fzero a fmt)) (fp-bv-eq r a)) facts)
            (push (fp-or (fp-not (fp-and (fp-bv-finf a fmt) (fp-not (fp-bv-bit a (1- w))))) (fp-bv-eq r a)) facts)
            (push (fp-or (fp-not (fp-bv-eq a (fp-bv-const one-bits))) (fp-bv-eq r (fp-bv-const one-bits))) facts)))
        ;; fmul: IEEE 754-2019 6.3 sign(a * b) = sign(a) XOR sign(b) when non-NaN
        (when (and (eq op 'fmul) (= (length operands) 2))
          (destructuring-bind (a b) operands
            (let ((s (fp-xor (fp-bv-bit a (1- w)) (fp-bv-bit b (1- w)))))
              (push (fp-or other (fp-not (fp-xor (fp-bv-bit r (1- w)) s))) facts)
              ;; an infinite operand's product is infinite (6.1), and a zero times a number is a zero (6.3)
              (push (fp-or (fp-or other (fp-not (fp-or (fp-bv-finf a fmt) (fp-bv-finf b fmt)))) (fp-bv-finf r fmt)) facts)
              (push (fp-or (fp-or other (fp-not (fp-or (fp-bv-fzero a fmt) (fp-bv-fzero b fmt)))) (fp-bv-fzero r fmt)) facts))))
        ;; fdiv: IEEE 754-2019 6.3 sign(a / b) = sign(a) XOR sign(b); 0 / finite_nz -> ±0; x / ±1 -> ±x;
        ;; x / 0 and inf / x -> an infinity, x / inf -> a zero (7.3, 6.1)
        (when (and (eq op 'fdiv) (= (length operands) 2))
          (destructuring-bind (a b) operands
            (let* ((s (fp-xor (fp-bv-bit a (1- w)) (fp-bv-bit b (1- w))))
                   (zres (fp-bv-make (1+ w) (lambda (i) (if (= i (1- w)) s 0)))))
              (push (fp-or other (fp-not (fp-xor (fp-bv-bit r (1- w)) s))) facts)
              (push (fp-or (fp-or other (fp-not (fp-or (fp-bv-fzero a fmt) (fp-bv-finf b fmt)))) (fp-bv-eq r zres)) facts)
              (push (fp-or (fp-or other (fp-not (fp-or (fp-bv-fzero b fmt) (fp-bv-finf a fmt)))) (fp-bv-finf r fmt)) facts)
              (push (fp-or (fp-or other (fp-not (fp-bv-eq b (fp-bv-const one-bits)))) (fp-bv-eq r a)) facts)
              (push (fp-or (fp-or other (fp-not (fp-bv-eq b (fp-bv-const (logior (ash 1 (1- w)) one-bits)))))
                           (fp-bv-eq r (fp-bv-fneg a fmt)))
                    facts))))
        ;; ffma: when a or b is ±0 and c is nonzero (and non-NaN/non-invalid), ffma(a, b, c) = c; and with c a zero too
        ;; it is the zero that the sum of the two zeros is (6.3)
        (when (and (eq op 'ffma) (= (length operands) 3))
          (destructuring-bind (a b c) operands
            (let* ((pz (fp-or (fp-bv-fzero a fmt) (fp-bv-fzero b fmt)))
                   (cnz (fp-not (fp-bv-fzero c fmt)))
                   (sp (fp-xor (fp-bv-bit a (1- w)) (fp-bv-bit b (1- w)))) (sc (fp-bv-bit c (1- w)))
                   (zsign (if (eq rm :rdn) (fp-or sp sc) (fp-and sp sc))))
              (push (fp-or (fp-or other (fp-not (fp-and pz cnz))) (fp-bv-eq r c)) facts)
              ;; an infinite addend is the result, an infinite factor's product is, by its sign (6.1)
              (push (fp-or (fp-or other (fp-not (fp-bv-finf c fmt))) (fp-bv-eq r c)) facts)
              (push (fp-or (fp-or other (fp-not (fp-or (fp-bv-finf a fmt) (fp-bv-finf b fmt))))
                           (fp-and (fp-bv-finf r fmt) (fp-not (fp-xor (fp-bv-bit r (1- w)) sp))))
                    facts)
              (push (fp-or (fp-or other (fp-or (fp-not pz) cnz))
                           (fp-bv-eq r (fp-bv-make (1+ w) (lambda (i) (if (= i (1- w)) zsign 0)))))
                    facts)
              ;; of numbers of P digits (the bits under them no unknowns, but 0) the result is a zero or no less than the
              ;; addend's power of two over 2^2P: a product no nearer to the addend than its half leaves that half, and
              ;; one nearer is a multiple of that number; which is one of the format, so no rounding goes under it (4.3)
              (let ((low (loop for i below wm while (every (lambda (v) (eql (fp-bv-bit v i) 0)) operands) count t)) (we (- w 1 wm)))
                (when (> low 0)
                  (flet ((field (v) (fp-bv-make (1+ we) (lambda (i) (if (< i we) (fp-bv-bit v (+ wm i)) 0)))))
                    (push (fp-or (fp-or other (fp-bv-fzero r fmt))
                                 (fp-not (fp-bv-ult-arr (fp-bva-add (field r) (fp-bv-const (* 2 (- (1+ wm) low))) 0 (1+ we)) (field c) (1+ we))))
                          facts)))))))
        facts)))

  (defun fp-bv-pair-axioms (entries)
    "Pairwise formal IEEE 754-2019 sign-symmetry axioms across uninterpreted float entries
     ((key operands result host out other) ...), zero sampling."
    (let ((r 1))
      (flet ((ops-eq (xs ys)
               (let ((s 1)) (loop for u in xs for v in ys do (setq s (fp-and s (fp-bv-eq u v)))) s))
             (neg (v fmt) (fp-bv-fneg v fmt)))
        (loop for (a . rest) on entries
              do (let* ((ka (first a)) (op (first ka)) (fmt (second ka)) (rm (third ka)))
                   (when (and (keywordp rm) (fp-format-width fmt) (member op '(fadd fmul fdiv ffma)))
                     (dolist (b rest)
                       (when (equal ka (first b))
                         (let* ((xs (second a)) (ys (second b))
                                (ra (third a)) (rb (third b))
                                (ok (fp-and (fp-not (sixth a)) (fp-not (sixth b))))
                                (sym-rm (member rm '(:rne :rtz :rna))))
                           (case op
                             ((fmul fdiv)
                              (destructuring-bind (x1 x2) xs
                                (let* ((nx1 (neg x1 fmt)) (nx2 (neg x2 fmt))
                                       (same-both (ops-eq (list nx1 nx2) ys))
                                       (same-both-sw (and (eq op 'fmul) (ops-eq (list nx2 nx1) ys))))
                                  (setq r (fp-and r (fp-or (fp-not (fp-and ok (if same-both-sw (fp-or same-both same-both-sw) same-both)))
                                                           (fp-bv-eq ra rb))))
                                  (when sym-rm
                                    (let ((one-neg (fp-or (ops-eq (list nx1 x2) ys) (ops-eq (list x1 nx2) ys))))
                                      (when (eq op 'fmul)
                                        (setq one-neg (fp-or one-neg (fp-or (ops-eq (list x2 nx1) ys) (ops-eq (list nx2 x1) ys)))))
                                      (setq r (fp-and r (fp-or (fp-not (fp-and ok one-neg))
                                                               (fp-bv-eq ra (neg rb fmt))))))))))
                             (fadd
                              (when sym-rm
                                (destructuring-bind (x1 x2) xs
                                  (let* ((nx1 (neg x1 fmt)) (nx2 (neg x2 fmt))
                                         (both-neg (fp-or (ops-eq (list nx1 nx2) ys) (ops-eq (list nx2 nx1) ys)))
                                         (nz (fp-not (fp-bv-fzero ra fmt))))
                                    (setq r (fp-and r (fp-or (fp-not (fp-and ok (fp-and nz both-neg)))
                                                             (fp-bv-eq ra (neg rb fmt)))))))))
                             (ffma
                              (destructuring-bind (x1 x2 x3) xs
                                (let* ((nx1 (neg x1 fmt)) (nx2 (neg x2 fmt)) (nx3 (neg x3 fmt))
                                       (neg-ab (fp-or (ops-eq (list nx1 nx2 x3) ys) (ops-eq (list nx2 nx1 x3) ys))))
                                  (setq r (fp-and r (fp-or (fp-not (fp-and ok neg-ab)) (fp-bv-eq ra rb))))
                                  (when sym-rm
                                    (let ((neg-all (fp-or (fp-or (ops-eq (list nx1 x2 nx3) ys) (ops-eq (list x1 nx2 nx3) ys))
                                                          (fp-or (ops-eq (list x2 nx1 nx3) ys) (ops-eq (list nx2 x1 nx3) ys))))
                                          (nz (fp-not (fp-bv-fzero ra fmt))))
                                      (setq r (fp-and r (fp-or (fp-not (fp-and ok (fp-and nz neg-all)))
                                                               (fp-bv-eq ra (neg rb fmt))))))))))))))))))
      r))

  (defun fp-bv-format-axioms (entries)
    "The literal: one operation rounded toward zero on the same finite numbers held as :f32 and as :f64, ENTRIES as
     FP-BV-PAIR-AXIOMS', zero sampling. The single is the double cut to a single: every single is a double, so
     cutting the exact result to a double first and then to a single cuts it once (IEEE 754-2019 4.3.2; a sum, a
     product, a quotient, a root or a fused product and sum of singles is within the double's range, and is not
     rounded to a zero there unless it is one)."
    (let ((lit 1))
      (flet ((same (s d) ; the single S finite and D its double
               (fp-and (fp-not (fp-or (fp-bv-fnan s :f32) (fp-bv-finf s :f32)))
                       (fp-bv-eq (fp-bv-low d 64) (fp-bv-low (fp-bv-fcvt :f64 :f32 2 s) 64))))
             (all (xs ys fn) (let ((s 1)) (loop for u in xs for v in ys do (setq s (fp-and s (funcall fn u v)))) s)))
        (dolist (a entries lit)
          (when (and (eq (second (first a)) :f32) (eq (third (first a)) :rtz)
                     (member (car (first a)) '(fadd fsub fmul fdiv fsqrt ffma)))
            (dolist (b entries)
              (when (and (eq (car (first b)) (car (first a))) (eq (second (first b)) :f64) (eq (third (first b)) :rtz))
                (let* ((xs (second a)) (ys (second b))
                       (one (all xs ys #'same)))
                  (when (member (car (first a)) '(fadd fmul ffma))
                    (setq one (fp-or one (all (list* (second xs) (first xs) (cddr xs)) ys #'same))))
                  (unless (eql one 0)
                    (setq lit (fp-and lit (fp-or (fp-or (fp-not one) (fp-bv-fnan (third a) :f32))
                                                 (fp-bv-eq (fp-bv-low (third a) 32)
                                                           (fp-bv-low (fp-bv-fcvt :f32 :f64 2 (third b)) 32))))))))))))))

  (defun fp-bv-mode-axioms (entries)
    "The literal: one operation on equal operands (swapped ones too, as its key allows) in two rounding modes,
     ENTRIES as FP-BV-PAIR-AXIOMS', zero sampling. The results are one number, or two neighbours of the format
     between which the exact result lies (IEEE 754-2019 4.3: a rounding gives the format's value below or above
     it, and an exact result itself). So up is not under the others and down not over them, toward zero has the
     least magnitude, and an infinity toward zero, whose neighbour is no number, is one in every mode. Two zeros
     may differ in sign (6.3)."
    (let ((lit 1))
      (labels ((ops-eq (xs ys)
                 (let ((s 1)) (loop for u in xs for v in ys do (setq s (fp-and s (fp-bv-eq u v)))) s))
               (greater (mode sign) ; may MODE's result of a number of SIGN have the greater magnitude of the two?
                 (case mode (:rtz 0) (:rup (fp-not sign)) (:rdn sign) (t 1)))
               (lesser (mode sign) (case mode (:rup sign) (:rdn (fp-not sign)) (t 1)))
               (next-p (x y w)
                 ;; is the magnitude X that of Y and one?
                 (let ((carry 1) (r 1))
                   (dotimes (i (1- w) (fp-and r (fp-not carry)))
                     (let ((b (fp-bv-bit y i)))
                       (setq r (fp-and r (fp-not (fp-xor (fp-bv-bit x i) (fp-xor b carry))))
                             carry (fp-and b carry)))))))
        (loop for (a . rest) on entries
              for ka = (first a) for ma = (car (last ka)) for w = (fp-format-width (second ka))
              when (and w (keywordp ma) (member (car ka) '(fadd fsub fmul fdiv fsqrt ffma fcvt)))
                do (dolist (b rest)
                     (let ((mb (car (last (first b)))))
                       (when (and (keywordp mb) (not (eq ma mb)) (equal (butlast ka) (butlast (first b))))
                         (let* ((xs (second a)) (ys (second b)) (ra (third a)) (rb (third b)) (fmt (second ka))
                                (sign (fp-bv-bit ra (1- w)))
                                (same (if (member (car ka) '(fadd fmul ffma))
                                          (fp-or (ops-eq xs ys) (ops-eq (list* (second xs) (first xs) (cddr xs)) ys))
                                          (ops-eq xs ys)))
                                (numbers (fp-and same (fp-not (fp-or (fp-bv-fnan ra fmt) (fp-bv-fnan rb fmt))))))
                           (unless (eql numbers 0)
                             (let* ((next (fp-or (fp-and (fp-and (greater ma sign) (lesser mb sign)) (next-p ra rb w))
                                                 (fp-and (fp-and (greater mb sign) (lesser ma sign)) (next-p rb ra w))))
                                    (one-sign (fp-not (fp-xor sign (fp-bv-bit rb (1- w)))))
                                    (zeros (fp-and (fp-bv-fzero ra fmt) (fp-bv-fzero rb fmt)))
                                    (one (fp-bv-eq (fp-bv-low ra w) (fp-bv-low rb w))))
                               (setq lit (fp-and lit (fp-or (fp-not numbers)
                                                            (fp-or zeros (fp-or one (fp-and one-sign next)))))))))))))
        lit)))

  ;; ---- proof status classifier & tree constant check ------------------------------------

  (defun fp-tree-has-const-p (x magic)
    "True when DAG X contains integer constant MAGIC (scalar or low 64-bit lane of a vector)."
    (let ((seen nil) (n 0))
      (labels ((walk (y)
                 (cond ((integerp y) (or (= y magic) (= (ldb (byte 64 0) y) magic)))
                       ((consp y)
                        (unless (and seen (gethash y seen))
                          (when (and (null seen) (> (incf n) 64))
                            (setq seen (make-hash-table :test 'eq)))
                          (when seen (setf (gethash y seen) t))
                          (or (walk (car y)) (walk (cdr y)))))
                       (t nil))))
        (walk x))))

  (defun fp-host-ieee-nan-p (host)
    "True when HOST's :fenv declares :nan :preserve (IEEE 754 ordered NaN comparisons)."
    (and (consp host) (eq (getf (getf host :fenv) :nan) :preserve)))

  (defun prove-proof-kind (status)
    "Classify a prover STATUS list:
     :proved when formally SAT-proved with zero sample-checked :exact cases;
     :sampled when :proved modulo sample-checked :exact or :sampled flags;
     otherwise (car status) (:refuted, :unknown, :unsupported)."
    (cond ((not (consp status)) status)
          ((eq (car status) :proved)
           (if (or (getf (cdr status) :sampled) (getf (cdr status) :exact)) :sampled :proved))
          (t (car status)))))
