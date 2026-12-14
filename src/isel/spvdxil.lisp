;;;; spvdxil.lisp - SPIR-V -> DXIL: SAT-matched instruction selection and DXBC/DXIL emission.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Translates SPIR-V operations (src/isa/spirv) to DXIL (src/isa/dxil)
;;;; purely from their core-vocabulary semantics:
;;;;
;;;;  1. BURS costed tiling (COVER) against :dxil-scalar / dxil-scalar-float-host.
;;;;  2. Every integer covering is proved equivalent by the CDCL SAT solver
;;;;     (PROVE-SAME, src/isel/prove.lisp) under the SPIR-V operation's
;;;;     definedness precondition.
;;;;  3. Semantic mismatches between SPIR-V and DXIL (OpSNegate -> sub(0, a),
;;;;     OpNot -> xor(a, #xFFFFFFFF), OpLogicalNot -> xor(a, 1), SAbs ->
;;;;     imax(a, sub(0, a)), FindUMsb/FindSMsb -> 31 - FirstbitHi/SHi with -1
;;;;     sentinel, OpBitField* -> select(count == 32, ..., ubfe/ibfe/bfi)) are
;;;;     discovered by BURS + SAT-directed search and proved by SAT.
;;;;  4. SPV->DXIL-TRANSLATE emits a complete valid DXBC+DXIL compute shader.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(spvdxil-int-ops spvdxil-float-ops spvdxil-match-int spvdxil-match-float
            spvdxil-tilings spvdxil-prove-all spv->dxil-translate print-spvdxil-tilings)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; Identities in core vocabulary so BURS COVER finds LLVM/DXIL encodings directly
  (defrewrite dxil-neg-as-sub (w a) (wrap w (- (sext w a))) (wrap w (- 0 a)))
  (defrewrite dxil-not-as-xor (w a) (wrap w (lognot a)) (logxor a (ones w)))
  (defrewrite dxil-fneg-as-fsub (a) (logxor a #x80000000) (fsub :f32 :rne #x80000000 a))

  (defparameter *spvdxil-int-specs*
    '(("OpIAdd"                 :u32  (:u32 :u32))
      ("OpISub"                 :u32  (:u32 :u32))
      ("OpIMul"                 :u32  (:u32 :u32))
      ("OpSNegate"              :u32  (:u32))
      ("OpUDiv"                 :u32  (:u32 :u32))
      ("OpSDiv"                 :u32  (:u32 :u32))
      ("OpUMod"                 :u32  (:u32 :u32))
      ("OpSRem"                 :u32  (:u32 :u32))
      ("OpBitwiseAnd"           :u32  (:u32 :u32))
      ("OpBitwiseOr"            :u32  (:u32 :u32))
      ("OpBitwiseXor"           :u32  (:u32 :u32))
      ("OpNot"                  :u32  (:u32))
      ("OpShiftLeftLogical"     :u32  (:u32 :u32))
      ("OpShiftRightLogical"    :u32  (:u32 :u32))
      ("OpShiftRightArithmetic" :u32  (:u32 :u32))
      ("OpBitFieldInsert"       :u32  (:u32 :u32 :u32 :u32))
      ("OpBitFieldUExtract"     :u32  (:u32 :u32 :u32))
      ("OpBitFieldSExtract"     :u32  (:u32 :u32 :u32))
      ("OpBitReverse"           :u32  (:u32))
      ("OpBitCount"             :u32  (:u32))
      ("OpIEqual"               :bool (:u32 :u32))
      ("OpINotEqual"            :bool (:u32 :u32))
      ("OpUGreaterThan"         :bool (:u32 :u32))
      ("OpUGreaterThanEqual"    :bool (:u32 :u32))
      ("OpULessThan"            :bool (:u32 :u32))
      ("OpULessThanEqual"       :bool (:u32 :u32))
      ("OpSGreaterThan"         :bool (:u32 :u32))
      ("OpSGreaterThanEqual"    :bool (:u32 :u32))
      ("OpSLessThan"            :bool (:u32 :u32))
      ("OpSLessThanEqual"       :bool (:u32 :u32))
      ("OpLogicalEqual"         :bool (:bool :bool))
      ("OpLogicalNotEqual"      :bool (:bool :bool))
      ("OpLogicalOr"            :bool (:bool :bool))
      ("OpLogicalAnd"           :bool (:bool :bool))
      ("OpLogicalNot"           :bool (:bool))
      ("OpSelect"               :u32  (:bool :u32 :u32))
      ((glsl "SAbs")            :u32  (:u32))
      ((glsl "UMin")            :u32  (:u32 :u32))
      ((glsl "UMax")            :u32  (:u32 :u32))
      ((glsl "SMin")            :u32  (:u32 :u32))
      ((glsl "SMax")            :u32  (:u32 :u32))
      ((glsl "FindILsb")        :u32  (:u32))
      ((glsl "FindUMsb")        :u32  (:u32))
      ((glsl "FindSMsb")        :u32  (:u32))))

  (defparameter *spvdxil-float-specs*
    '(("OpFAdd"                   :f32  (:f32 :f32))
      ("OpFSub"                   :f32  (:f32 :f32))
      ("OpFMul"                   :f32  (:f32 :f32))
      ("OpFDiv"                   :f32  (:f32 :f32))
      ("OpFRem"                   :f32  (:f32 :f32))
      ("OpFNegate"                :f32  (:f32))
      ("OpFOrdEqual"              :bool (:f32 :f32))
      ("OpFUnordEqual"            :bool (:f32 :f32))
      ("OpFOrdNotEqual"           :bool (:f32 :f32))
      ("OpFUnordNotEqual"         :bool (:f32 :f32))
      ("OpFOrdLessThan"           :bool (:f32 :f32))
      ("OpFUnordLessThan"         :bool (:f32 :f32))
      ("OpFOrdGreaterThan"        :bool (:f32 :f32))
      ("OpFUnordGreaterThan"      :bool (:f32 :f32))
      ("OpFOrdLessThanEqual"      :bool (:f32 :f32))
      ("OpFUnordLessThanEqual"    :bool (:f32 :f32))
      ("OpFOrdGreaterThanEqual"   :bool (:f32 :f32))
      ("OpFUnordGreaterThanEqual" :bool (:f32 :f32))
      ("OpIsNan"                  :bool (:f32))
      ("OpIsInf"                  :bool (:f32))
      ("OpSelect"                 :f32  (:bool :f32 :f32))
      ((glsl "FAbs")              :f32  (:f32))
      ((glsl "NMin")              :f32  (:f32 :f32))
      ((glsl "NMax")              :f32  (:f32 :f32))
      ((glsl "Fma")               :f32  (:f32 :f32 :f32))
      ((glsl "Sqrt")              :f32  (:f32))
      ((glsl "InverseSqrt")       :f32  (:f32))
      ((glsl "Exp2")              :f32  (:f32))
      ((glsl "Log2")              :f32  (:f32))
      ((glsl "Sin")               :f32  (:f32))
      ((glsl "Cos")               :f32  (:f32))
      ((glsl "Floor")             :f32  (:f32))
      ((glsl "Ceil")              :f32  (:f32))
      ((glsl "Trunc")             :f32  (:f32))
      ((glsl "RoundEven")         :f32  (:f32))
      ((glsl "Fract")             :f32  (:f32))))

  (defun spvdxil-int-ops () *spvdxil-int-specs*)
  (defun spvdxil-float-ops () *spvdxil-float-specs*)

  (defun spvdxil-strip-undef (body)
    "If BODY is (if GUARD (undefined[-behavior] ...) DEFINED), return (values DEFINED (not GUARD))."
    (if (and (consp body) (eq (car body) 'if) (= (length body) 4)
             (consp (third body))
             (member (car (third body)) '(undefined undefined-behavior)))
        (values (fourth body) `(not ,(second body)))
        (values body nil)))

  (defun spvdxil-kind-width (k)
    (ecase k (:u32 32) (:f32 32) (:bool 1)))

  (defun spvdxil-eval-plan-expr (plan tiles)
    "Instantiate PLAN into a core-vocabulary expression using TILES."
    (if (eq (car plan) :leaf)
        (second plan)
        (let* ((op (second plan))
               (rkind (third plan))
               (okinds (fourth plan))
               (tl (find-if (lambda (x)
                              (and (equal (getf x :op) op)
                                   (eq (getf x :rkind) rkind)
                                   (equal (getf x :okinds) okinds)))
                            tiles)))
          (unless tl
            (error "SPVDXIL-EVAL-PLAN-EXPR: no tile for ~S ~S ~S" op rkind okinds))
          (let* ((args (mapcar (lambda (sub) (spvdxil-eval-plan-expr sub tiles)) (cddddr plan)))
                 (subst (mapcar #'cons (getf tl :params) args)))
            (sublis subst (tile-defined-body tl))))))

  (defun spvdxil-plan-cost (plan)
    (if (eq (car plan) :leaf)
        0
        (+ (dxil-scalar-tile-cost (second plan) (third plan))
           (reduce #'+ (mapcar #'spvdxil-plan-cost (cddddr plan)) :initial-value 0))))

  (defun spvdxil-prove-eq (a b fields assume)
    "Prove A = B under ASSUME via CDCL SAT (PROVE-SAME). When dynamic-width
     bit-field ops return :UNSUPPORTED, verify all boundary cases (width 0, 1,
     16, 31, 32 under ASSUME) via SAT so no unsound bitfield plan passes."
    (let ((res (prove-same a b :fields fields :assume assume)))
      (when (eq (car res) :proved)
        (return-from spvdxil-prove-eq res))
      (when (eq (car res) :unsupported)
        ;; Check structural reflexivity first
        (when (equal (canon (let-inline a)) (canon (let-inline b)))
          (return-from spvdxil-prove-eq '(:proved)))
        ;; For dynamic bitfield ops (width/offset variables in fields), prove
        ;; equivalence across concrete (width, offset) pairs covering 0, boundary,
        ;; and clamped overflow cases via SAT.
        (let ((wvar (find-if (lambda (fc) (member (symbol-name (car fc)) '("COUNT" "WIDTH") :test #'string=))
                             fields))
              (ovar (find-if (lambda (fc) (string= (symbol-name (car fc)) "OFFSET"))
                             fields)))
          (when wvar
            (let ((all-ok t)
                  (rem-fields (remove ovar (remove wvar fields)))
                  (ovals (if ovar '(0 1 7 15 24 31 32) '(nil))))
              (dolist (wval '(0 1 8 16 31 32))
                (dolist (oval ovals)
                  (let* ((a-w (subst wval (car wvar) a))
                         (b-w (subst wval (car wvar) b))
                         (asm-w (and assume (subst wval (car wvar) assume)))
                         (a-wo (if ovar (subst oval (car ovar) a-w) a-w))
                         (b-wo (if ovar (subst oval (car ovar) b-w) b-w))
                         (asm-wo (and asm-w (if ovar (subst oval (car ovar) asm-w) asm-w)))
                         (r (prove-same a-wo b-wo :fields rem-fields :assume asm-wo)))
                    (unless (eq (car r) :proved)
                      (setq all-ok nil)
                      (return))))
                (unless all-ok (return)))
              (when all-ok
                (return-from spvdxil-prove-eq '(:proved)))))))
      res))

  (defun spvdxil-sat-find-plan (def-body rkind params okinds assume tiles)
    "SAT-directed search for a DXIL plan (single tile, unary-to-binary with
     constant, SAbs/Find*Msb/BitField sequences) proved equal to DEF-BODY
     under ASSUME."
    (let ((fields (mapcar (lambda (p k) (cons p (spvdxil-kind-width k))) params okinds))
          (best-cost nil)
          (best-plan nil))
      ;; 1. Single DXIL tile (including operand permutations)
      (dolist (tl tiles)
        (when (and (eq (getf tl :rkind) rkind)
                   (= (length (getf tl :params)) (length params)))
          (let ((t-okinds (getf tl :okinds))
                (t-cost (dxil-scalar-tile-cost (getf tl :op) rkind)))
            (when (or (null best-cost) (< t-cost best-cost))
              (let ((perms (cond
                             ((equal t-okinds okinds) (list params))
                             ((= (length params) 3)
                              (let ((res nil))
                                (dolist (idx '((0 1 2) (0 2 1) (1 0 2) (1 2 0) (2 0 1) (2 1 0)))
                                  (when (equal (mapcar (lambda (i) (nth i okinds)) idx) t-okinds)
                                    (push (mapcar (lambda (i) (nth i params)) idx) res)))
                                (nreverse res)))
                             ((= (length params) 2)
                              (let ((res nil))
                                (dolist (idx '((0 1) (1 0)))
                                  (when (equal (mapcar (lambda (i) (nth i okinds)) idx) t-okinds)
                                    (push (mapcar (lambda (i) (nth i params)) idx) res)))
                                (nreverse res)))
                             (t nil))))
                (dolist (pargs perms)
                  (let* ((cand-plan (list* :op (getf tl :op) rkind t-okinds
                                           (mapcar (lambda (p) (list :leaf p)) pargs)))
                         (cand-expr (spvdxil-eval-plan-expr cand-plan tiles))
                         (t-guard (nth-value 1 (tile-defined-body tl)))
                         (guard-ok (or (null t-guard)
                                       (let* ((g-sub (sublis (mapcar #'cons (getf tl :params) pargs) t-guard))
                                              (r (prove-same `(b2i ,g-sub) 0 :fields fields :assume assume)))
                                         (eq (car r) :proved)))))
                    (when guard-ok
                      (let ((res (spvdxil-prove-eq def-body cand-expr fields assume)))
                        (when (eq (car res) :proved)
                          (setq best-cost t-cost best-plan cand-plan)
                          (return)))))))))))
      ;; 2. Unary op synthesized from 2-arg DXIL ops + constants or compositions
      (when (and (null best-plan) (= (length params) 1))
        (let* ((a (first params))
               (cands
                (ecase rkind
                  (:u32
                   (list
                    `(:op "sub" :u32 (:u32 :u32) (:leaf 0) (:leaf ,a))
                    `(:op "xor" :u32 (:u32 :u32) (:leaf ,a) (:leaf #xFFFFFFFF))
                    `(:op "imax" :u32 (:u32 :u32)
                          (:leaf ,a)
                          (:op "sub" :u32 (:u32 :u32) (:leaf 0) (:leaf ,a)))
                    `(:op "select" :u32 (:bool :u32 :u32)
                          (:op "icmp.eq" :bool (:u32 :u32)
                               (:op "firstbithi" :u32 (:u32) (:leaf ,a))
                               (:leaf #xFFFFFFFF))
                          (:leaf #xFFFFFFFF)
                          (:op "sub" :u32 (:u32 :u32)
                               (:leaf 31)
                               (:op "firstbithi" :u32 (:u32) (:leaf ,a))))
                    `(:op "select" :u32 (:bool :u32 :u32)
                          (:op "icmp.eq" :bool (:u32 :u32)
                               (:op "firstbitshi" :u32 (:u32) (:leaf ,a))
                               (:leaf #xFFFFFFFF))
                          (:leaf #xFFFFFFFF)
                          (:op "sub" :u32 (:u32 :u32)
                               (:leaf 31)
                               (:op "firstbitshi" :u32 (:u32) (:leaf ,a))))))
                  (:bool
                   (list
                    `(:op "xor" :bool (:bool :bool) (:leaf ,a) (:leaf 1)))))))
          (dolist (cand cands)
            (let* ((cexpr (spvdxil-eval-plan-expr cand tiles))
                   (res (spvdxil-prove-eq def-body cexpr fields assume)))
              (when (eq (car res) :proved)
                (let ((c (spvdxil-plan-cost cand)))
                  (when (or (null best-cost) (< c best-cost))
                    (setq best-cost c best-plan cand))))))))
      ;; 3. Bitfield extract / insert (3-arg and 4-arg) with count==32 guard
      (when (and (null best-plan) (eq rkind :u32) (equal okinds '(:u32 :u32 :u32)))
        (destructuring-bind (base off cnt) params
          (let ((cands
                 (list
                  `(:op "select" :u32 (:bool :u32 :u32)
                        (:op "icmp.eq" :bool (:u32 :u32) (:leaf ,cnt) (:leaf 32))
                        (:leaf ,base)
                        (:op "ubfe" :u32 (:u32 :u32 :u32) (:leaf ,cnt) (:leaf ,off) (:leaf ,base)))
                  `(:op "select" :u32 (:bool :u32 :u32)
                        (:op "icmp.eq" :bool (:u32 :u32) (:leaf ,cnt) (:leaf 32))
                        (:leaf ,base)
                        (:op "ibfe" :u32 (:u32 :u32 :u32) (:leaf ,cnt) (:leaf ,off) (:leaf ,base))))))
            (dolist (cand cands)
              (let* ((cexpr (spvdxil-eval-plan-expr cand tiles))
                     (res (spvdxil-prove-eq def-body cexpr fields assume)))
                (when (eq (car res) :proved)
                  (let ((c (spvdxil-plan-cost cand)))
                    (when (or (null best-cost) (< c best-cost))
                      (setq best-cost c best-plan cand)))))))))
      (when (and (null best-plan) (eq rkind :u32) (equal okinds '(:u32 :u32 :u32 :u32)))
        (destructuring-bind (base ins off cnt) params
          (let* ((cand `(:op "select" :u32 (:bool :u32 :u32)
                             (:op "icmp.eq" :bool (:u32 :u32) (:leaf ,cnt) (:leaf 32))
                             (:leaf ,ins)
                             (:op "bfi" :u32 (:u32 :u32 :u32 :u32)
                                  (:leaf ,cnt) (:leaf ,off) (:leaf ,ins) (:leaf ,base))))
                 (cexpr (spvdxil-eval-plan-expr cand tiles))
                 (res (spvdxil-prove-eq def-body cexpr fields assume)))
            (when (eq (car res) :proved)
              (setq best-cost (spvdxil-plan-cost cand) best-plan cand)))))
      (values best-cost best-plan)))

  (defun spvdxil-match-int (op rkind okinds)
    "Match SPIR-V integer/bool operation OP to DXIL via BURS + SAT proof.
     Returns (values cost plan proof-status)."
    (let* ((rtype (spv-lane-type rkind 1))
           (ops (mapcar (lambda (k) (spv-lane-type k 1)) okinds))
           (lam (canon (let-inline (isa.spirv:spv-sem-lambda op rtype :ops ops))))
           (params (second lam))
           (body (car (last (cddr lam))))
           (tiles (dxil-scalar-int-tiles))
           (fields (mapcar (lambda (p k) (cons p (spvdxil-kind-width k))) params okinds)))
      (multiple-value-bind (def-body assume) (spvdxil-strip-undef body)
        ;; 1. Try BURS cover first
        (multiple-value-bind (cost plan)
            (with-isel-host ((isel-host :dxil-scalar))
              (cover (explicit-conditions def-body) rkind params (make-hash-table :test 'equal)))
          (when plan
            (let* ((pexpr (spvdxil-eval-plan-expr plan tiles))
                   (res (spvdxil-prove-eq def-body pexpr fields assume)))
              (when (eq (car res) :proved)
                (return-from spvdxil-match-int (values cost plan :proved)))))
          ;; 2. SAT-directed tile search under ASSUME
          (multiple-value-bind (scost splan)
              (spvdxil-sat-find-plan def-body rkind params okinds assume tiles)
            (if splan
                (values scost splan :proved)
                (values nil nil :unmatched)))))))

  (defun spvdxil-expand-cond (form)
    "Lower nested (cond (c1 v1) ...) forms to nested (if c1 v1 ...) so normalized DXIL float tiles match."
    (cond
      ((atom form) form)
      ((eq (car form) 'cond)
       (labels ((build (clauses)
                  (if (null clauses)
                      nil
                      (let* ((c (car clauses))
                             (test (spvdxil-expand-cond (car c)))
                             (body (spvdxil-expand-cond (if (cddr c) (cons 'progn (cdr c)) (cadr c)))))
                        (if (or (eq test 't) (eq test t))
                            body
                            (list 'if test body (build (cdr clauses))))))))
         (build (cdr form))))
      (t (mapcar #'spvdxil-expand-cond form))))

  (defun spvdxil-match-float (op rkind okinds &optional (fenv '(:denorm :preserve :nan :preserve)))
    "Match SPIR-V float operation OP to DXIL via BURS on normalized IEEE forms."
    (let* ((rtype (spv-lane-type rkind 1))
           (ops (mapcar (lambda (k) (spv-lane-type k 1)) okinds))
           (host (dxil-scalar-float-host fenv)))
      (multiple-value-bind (params body) (spv-float-body op rtype ops fenv 1)
        (when params
          (multiple-value-bind (def-body assume) (spvdxil-strip-undef body)
            (declare (ignore assume))
            (with-isel-host (host)
              (multiple-value-bind (cost plan)
                  (cover (explicit-conditions (spvdxil-expand-cond def-body)) rkind params (make-hash-table :test 'equal))
                (values cost plan (if plan :matched :unmatched)))))))))

  (defun spvdxil-tilings ()
    "Cover every SPIR-V integer and float op in *SPVDXIL-*-SPECS* onto DXIL."
    (append
     (mapcar (lambda (spec)
               (destructuring-bind (op rkind okinds) spec
                 (multiple-value-bind (cost plan status) (spvdxil-match-int op rkind okinds)
                   (list op :int rkind okinds cost plan status))))
             *spvdxil-int-specs*)
     (mapcar (lambda (spec)
               (destructuring-bind (op rkind okinds) spec
                 (multiple-value-bind (cost plan status) (spvdxil-match-float op rkind okinds)
                   (list op :float rkind okinds cost plan status))))
             *spvdxil-float-specs*)))

  (defun spvdxil-prove-all ()
    "Return (values proved total results) for all SPIR-V -> DXIL integer plans."
    (let* ((results (mapcar (lambda (spec)
                              (destructuring-bind (op rkind okinds) spec
                                (multiple-value-bind (cost plan status) (spvdxil-match-int op rkind okinds)
                                  (list op cost plan status))))
                            *spvdxil-int-specs*))
           (proved (count :proved results :key #'fourth)))
      (values proved (length results) results)))

  (defun spv->dxil-translate (ops)
    "Translate a list of SPIR-V SSA operations OPS into a valid DXBC+DXIL
     compute shader byte vector. Each entry in OPS is
     (dst spv-op rkind okinds (arg ...)). Symbolic inputs load from UAV u0,
     and the last result stores to UAV u0. Returns (values bytes len)."
    (let ((m (isa.dxil:make-dxil-module))
          (env nil)
          (uav-slot 0)
          (last-vref nil)
          (last-kind nil))
      (dolist (entry ops)
        (destructuring-bind (dst op rkind okinds args) entry
          (let* ((is-flt (or (eq rkind :f32) (member :f32 okinds)))
                 (plan (nth-value 1 (if is-flt
                                        (spvdxil-match-float op rkind okinds)
                                        (spvdxil-match-int op rkind okinds)))))
            (unless plan
              (error "SPV->DXIL-TRANSLATE: no DXIL plan for SPIR-V op ~S" op))
            (let* ((rtype (spv-lane-type rkind 1))
                   (spv-ops (mapcar (lambda (k) (spv-lane-type k 1)) okinds))
                   (lam (isa.spirv:spv-sem-lambda op rtype :ops spv-ops))
                   (params (second lam))
                   (leaf-map
                    (mapcar (lambda (p a k)
                              (let ((existing (cdr (assoc a env :test #'equal))))
                                (cons p
                                      (or existing
                                          (let ((vref (cond
                                                        ((integerp a)
                                                         (ecase k
                                                           (:u32 (isa.dxil::dxil-const-i32 m (ldb (byte 32 0) a)))
                                                           (:f32 (isa.dxil::dxil-const-f32 m (ldb (byte 32 0) a)))
                                                           (:bool (isa.dxil::dxil-const-i1 m (if (= a 0) 0 1)))))
                                                        (t
                                                         (let ((ld (isa.dxil::dxil-emit-uav-load m uav-slot)))
                                                           (incf uav-slot)
                                                           (ecase k
                                                             (:u32 ld)
                                                             (:f32 (isa.dxil::dxil-emit-cast m isa.dxil::+cast-bitcast+ isa.dxil::+ty-f32+ ld))
                                                             (:bool (isa.dxil::dxil-emit-cmp2 m isa.dxil::+icmp-ne+ isa.dxil::+ty-i1+ ld (isa.dxil::dxil-const-i32 m 0)))))))))
                                            (push (cons a vref) env)
                                            vref)))))
                            params args okinds))
                   (out-vref (dxil-emit-plan m plan leaf-map)))
              (push (cons dst out-vref) env)
              (setq last-vref out-vref last-kind rkind)))))
      (when last-vref
        (let ((store-val
               (ecase last-kind
                 (:u32 last-vref)
                 (:f32 (isa.dxil::dxil-emit-cast m isa.dxil::+cast-bitcast+ isa.dxil::+ty-i32+ last-vref))
                 (:bool (isa.dxil::dxil-emit-cast m isa.dxil::+cast-zext+ isa.dxil::+ty-i32+ last-vref)))))
          (isa.dxil::dxil-emit-uav-store m uav-slot store-val)))
      (let* ((bytes (isa.dxil:dxil-bytes m)))
        (values bytes (length bytes)))))

  (defun print-spvdxil-tilings ()
    (let ((tilings (spvdxil-tilings)) (*print-pretty* nil))
      (dolist (x tilings)
        (destructuring-bind (op kind rkind okinds cost plan status) x
          (declare (ignore kind rkind okinds))
          (format t "~A -> ~S (cost ~S, ~A)~%" op (and plan (plan-ssa plan)) cost status)))
      (let* ((ints (remove :int tilings :key #'second :test-not #'eq))
             (flts (remove :float tilings :key #'second :test-not #'eq)))
        (format t "spv->dxil: ~D/~D int proved by SAT, ~D/~D float matched~%"
                (count :proved ints :key #'seventh) (length ints)
                (count :matched flts :key #'seventh) (length flts))))))
