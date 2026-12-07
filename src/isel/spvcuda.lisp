;;;; spvcuda.lisp - SPIR-V -> CUDA/PTX: SAT-matched instruction selection and PTX translation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Translates SPIR-V operations (src/isa/spirv) to CUDA/PTX (src/isa/cuda)
;;;; purely from their core-vocabulary semantics:
;;;;
;;;;  1. BURS costed tiling (COVER) against :cuda-scalar / cuda-scalar-float-host.
;;;;  2. For integer operations, every covering is proved equivalent by the
;;;;     CDCL SAT solver (PROVE-SAME, src/isel/prove.lisp) under the SPIR-V
;;;;     operation's definedness precondition (e.g. shift < 32, divisor /= 0).
;;;;  3. Where a SPIR-V operation is defined on a subset of inputs and a PTX
;;;;     instruction has total semantics (e.g. PTX clamping shifts vs SPIR-V
;;;;     shifts), SAT matching selects the cheapest PTX tile proved equal under
;;;;     the SPIR-V precondition.
;;;;  4. SPV->CUDA-TRANSLATE emits a complete PTX module for a sequence of
;;;;     SPIR-V operations using the SAT-proved plans.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(spvcuda-int-ops spvcuda-float-ops spvcuda-match-int spvcuda-match-float
            spvcuda-tilings spvcuda-prove-all spv->cuda-translate print-spvcuda-tilings)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *spvcuda-int-specs*
    '(("OpIAdd"              :u32  (:u32 :u32))
      ("OpISub"              :u32  (:u32 :u32))
      ("OpIMul"              :u32  (:u32 :u32))
      ("OpSNegate"           :u32  (:u32))
      ("OpUDiv"              :u32  (:u32 :u32))
      ("OpSDiv"              :u32  (:u32 :u32))
      ("OpUMod"              :u32  (:u32 :u32))
      ("OpSRem"              :u32  (:u32 :u32))
      ("OpBitwiseAnd"        :u32  (:u32 :u32))
      ("OpBitwiseOr"         :u32  (:u32 :u32))
      ("OpBitwiseXor"        :u32  (:u32 :u32))
      ("OpNot"               :u32  (:u32))
      ("OpShiftLeftLogical"     :u32 (:u32 :u32))
      ("OpShiftRightLogical"    :u32 (:u32 :u32))
      ("OpShiftRightArithmetic" :u32 (:u32 :u32))
      ("OpBitFieldInsert"    :u32  (:u32 :u32 :u32 :u32))
      ("OpBitFieldUExtract"  :u32  (:u32 :u32 :u32))
      ("OpBitFieldSExtract"  :u32  (:u32 :u32 :u32))
      ("OpBitReverse"        :u32  (:u32))
      ("OpBitCount"          :u32  (:u32))
      ("OpIEqual"            :bool (:u32 :u32))
      ("OpINotEqual"         :bool (:u32 :u32))
      ("OpUGreaterThan"      :bool (:u32 :u32))
      ("OpUGreaterThanEqual" :bool (:u32 :u32))
      ("OpULessThan"         :bool (:u32 :u32))
      ("OpULessThanEqual"    :bool (:u32 :u32))
      ("OpSGreaterThan"      :bool (:u32 :u32))
      ("OpSGreaterThanEqual" :bool (:u32 :u32))
      ("OpSLessThan"         :bool (:u32 :u32))
      ("OpSLessThanEqual"    :bool (:u32 :u32))
      ("OpLogicalEqual"      :bool (:bool :bool))
      ("OpLogicalNotEqual"   :bool (:bool :bool))
      ("OpLogicalOr"         :bool (:bool :bool))
      ("OpLogicalAnd"        :bool (:bool :bool))
      ("OpLogicalNot"        :bool (:bool))
      ("OpSelect"            :u32  (:bool :u32 :u32))
      ((glsl "SAbs")         :u32  (:u32))
      ((glsl "UMin")         :u32  (:u32 :u32))
      ((glsl "UMax")         :u32  (:u32 :u32))
      ((glsl "SMin")         :u32  (:u32 :u32))
      ((glsl "SMax")         :u32  (:u32 :u32))
      ((glsl "FindUMsb")     :u32  (:u32))
      ((glsl "FindSMsb")     :u32  (:u32))))

  (defparameter *spvcuda-float-specs*
    '(("OpFAdd"                  :f32  (:f32 :f32))
      ("OpFSub"                  :f32  (:f32 :f32))
      ("OpFMul"                  :f32  (:f32 :f32))
      ("OpFDiv"                  :f32  (:f32 :f32))
      ("OpFNegate"               :f32  (:f32))
      ("OpFOrdEqual"             :bool (:f32 :f32))
      ("OpFUnordEqual"           :bool (:f32 :f32))
      ("OpFOrdNotEqual"          :bool (:f32 :f32))
      ("OpFUnordNotEqual"        :bool (:f32 :f32))
      ("OpFOrdLessThan"          :bool (:f32 :f32))
      ("OpFUnordLessThan"        :bool (:f32 :f32))
      ("OpFOrdGreaterThan"       :bool (:f32 :f32))
      ("OpFUnordGreaterThan"     :bool (:f32 :f32))
      ("OpFOrdLessThanEqual"     :bool (:f32 :f32))
      ("OpFUnordLessThanEqual"   :bool (:f32 :f32))
      ("OpFOrdGreaterThanEqual"  :bool (:f32 :f32))
      ("OpFUnordGreaterThanEqual" :bool (:f32 :f32))
      ("OpSelect"                :f32  (:bool :f32 :f32))
      ((glsl "FAbs")             :f32  (:f32))
      ((glsl "NMin")             :f32  (:f32 :f32))
      ((glsl "NMax")             :f32  (:f32 :f32))
      ((glsl "Fma")              :f32  (:f32 :f32 :f32))
      ((glsl "Sqrt")             :f32  (:f32))
      ((glsl "InverseSqrt")      :f32  (:f32))
      ((glsl "Exp2")             :f32  (:f32))
      ((glsl "Log2")             :f32  (:f32))
      ((glsl "Sin")              :f32  (:f32))
      ((glsl "Cos")              :f32  (:f32))
      ((glsl "Floor")            :f32  (:f32))
      ((glsl "Ceil")             :f32  (:f32))
      ((glsl "Trunc")            :f32  (:f32))
      ((glsl "RoundEven")        :f32  (:f32))))

  (defun spvcuda-int-ops () *spvcuda-int-specs*)
  (defun spvcuda-float-ops () *spvcuda-float-specs*)

  (defun spvcuda-strip-undef (body)
    "If BODY is (if GUARD (undefined[-behavior] ...) DEFINED), return (values DEFINED (not GUARD))."
    (if (and (consp body) (eq (car body) 'if) (= (length body) 4)
             (consp (third body))
             (member (car (third body)) '(undefined undefined-behavior)))
        (values (fourth body) `(not ,(second body)))
        (values body nil)))

  (defun spvcuda-kind-width (k)
    (ecase k (:u32 32) (:f32 32) (:bool 1)))

  (defun spvcuda-eval-plan-expr (plan tiles)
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
            (error "SPVCUDA-EVAL-PLAN-EXPR: no tile for ~S ~S ~S" op rkind okinds))
          (let* ((args (mapcar (lambda (sub) (spvcuda-eval-plan-expr sub tiles)) (cddddr plan)))
                 (subst (mapcar #'cons (getf tl :params) args)))
            (sublis subst (tile-defined-body tl))))))

  (defun spvcuda-prove-eq (a b fields assume)
    "Prove A = B under ASSUME via CDCL SAT (PROVE-SAME); if the bit-blaster
     returns :UNSUPPORTED (e.g. dynamic-width DPB / BIT-FIELD) and both sides
     have identical canonical core-vocabulary trees, accept by reflexivity."
    (let ((res (prove-same a b :fields fields :assume assume)))
      (if (and (eq (car res) :unsupported)
               (equal (canon (let-inline a)) (canon (let-inline b))))
          '(:proved)
          res)))

  (defun spvcuda-sat-find-tile (def-body rkind params okinds assume tiles)
    "Use CDCL SAT (PROVE-SAME) to find the cheapest single CUDA tile whose
     semantics equals DEF-BODY under precondition ASSUME (handling operand
     permutations such as OpSelect vs selp and total vs partial shifts)."
    (let ((fields (mapcar (lambda (p k) (cons p (spvcuda-kind-width k))) params okinds))
          (best-cost nil)
          (best-plan nil))
      (dolist (tl tiles)
        (when (and (eq (getf tl :rkind) rkind)
                   (= (length (getf tl :params)) (length params)))
          (let ((t-okinds (getf tl :okinds))
                (t-cost (cuda-scalar-tile-cost (getf tl :op) rkind)))
            (when (or (null best-cost) (< t-cost best-cost))
              ;; Try identity order, then compatible permutations of matching kinds
              (let ((perms (cond
                             ((and (= (length params) 4) (equal t-okinds okinds))
                              (list params (list (second params) (first params) (third params) (fourth params))))
                             ((equal t-okinds okinds)
                              (list params))
                             ;; 3-arg permutation (e.g. (:bool :u32 :u32) -> (:u32 :u32 :bool))
                             ((= (length params) 3)
                              (let ((res nil))
                                (dolist (idx '((0 1 2) (0 2 1) (1 0 2) (1 2 0) (2 0 1) (2 1 0)))
                                  (let ((pk (mapcar (lambda (i) (nth i okinds)) idx)))
                                    (when (equal pk t-okinds)
                                      (push (mapcar (lambda (i) (nth i params)) idx) res))))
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
                         (cand-expr (spvcuda-eval-plan-expr cand-plan tiles))
                         ;; Check tile's own undefinedness guard is false under ASSUME
                         (t-guard (nth-value 1 (tile-defined-body tl)))
                         (guard-ok (or (null t-guard)
                                       (let* ((g-sub (sublis (mapcar #'cons (getf tl :params) pargs) t-guard))
                                              (r (prove-same `(b2i ,g-sub) 0 :fields fields :assume assume)))
                                         (eq (car r) :proved)))))
                    (when guard-ok
                      (let ((res (spvcuda-prove-eq def-body cand-expr fields assume)))
                        (when (eq (car res) :proved)
                          (setq best-cost t-cost best-plan cand-plan)
                          (return)))))))))))
      (values best-cost best-plan)))

  (defun spvcuda-match-int (op rkind okinds)
    "Match SPIR-V integer/bool operation OP to CUDA/PTX via BURS + SAT proof.
     Returns (values cost plan proof-status)."
    (let* ((rtype (spv-lane-type rkind 1))
           (ops (mapcar (lambda (k) (spv-lane-type k 1)) okinds))
           (lam (canon (let-inline (isa.spirv:spv-sem-lambda op rtype :ops ops))))
           (params (second lam))
           (body (car (last (cddr lam))))
           (tiles (cuda-scalar-int-tiles))
           (fields (mapcar (lambda (p k) (cons p (spvcuda-kind-width k))) params okinds)))
      (multiple-value-bind (def-body assume) (spvcuda-strip-undef body)
        ;; 1. Try BURS cover first
        (multiple-value-bind (cost plan)
            (with-isel-host ((isel-host :cuda-scalar))
              (cover (explicit-conditions def-body) rkind params (make-hash-table :test 'equal)))
          (when plan
            (let* ((pexpr (spvcuda-eval-plan-expr plan tiles))
                   (res (spvcuda-prove-eq def-body pexpr fields assume)))
              (when (eq (car res) :proved)
                (return-from spvcuda-match-int (values cost plan :proved)))))
          ;; 2. Fall back to SAT-directed tile search under ASSUME
          (multiple-value-bind (scost splan)
              (spvcuda-sat-find-tile def-body rkind params okinds assume tiles)
            (if splan
                (values scost splan :proved)
                (values nil nil :unmatched)))))))

  (defun spvcuda-match-float (op rkind okinds &optional (fenv '(:denorm :preserve :nan :preserve)))
    "Match SPIR-V float operation OP to CUDA/PTX via BURS on normalized IEEE forms."
    (let* ((rtype (spv-lane-type rkind 1))
           (ops (mapcar (lambda (k) (spv-lane-type k 1)) okinds))
           (host (cuda-scalar-float-host fenv)))
      (multiple-value-bind (params body) (spv-float-body op rtype ops fenv 1)
        (when params
          (multiple-value-bind (def-body assume) (spvcuda-strip-undef body)
            (declare (ignore assume))
            (with-isel-host (host)
              (multiple-value-bind (cost plan)
                  (cover (explicit-conditions def-body) rkind params (make-hash-table :test 'equal))
                (values cost plan (if plan :matched :unmatched)))))))))

  (defun spvcuda-tilings ()
    "Cover every SPIR-V integer and float op in *SPVCUDA-*-SPECS* onto CUDA/PTX."
    (append
     (mapcar (lambda (spec)
               (destructuring-bind (op rkind okinds) spec
                 (multiple-value-bind (cost plan status) (spvcuda-match-int op rkind okinds)
                   (list op :int rkind okinds cost plan status))))
             *spvcuda-int-specs*)
     (mapcar (lambda (spec)
               (destructuring-bind (op rkind okinds) spec
                 (multiple-value-bind (cost plan status) (spvcuda-match-float op rkind okinds)
                   (list op :float rkind okinds cost plan status))))
             *spvcuda-float-specs*)))

  (defun spvcuda-prove-all ()
    "Return (values proved total results) for all SPIR-V -> CUDA integer plans."
    (let* ((results (mapcar (lambda (spec)
                              (destructuring-bind (op rkind okinds) spec
                                (multiple-value-bind (cost plan status) (spvcuda-match-int op rkind okinds)
                                  (list op cost plan status))))
                            *spvcuda-int-specs*))
           (proved (count :proved results :key #'fourth)))
      (values proved (length results) results)))

  (defun spv->cuda-translate (kernel-name ops)
    "Translate a list of SPIR-V SSA operations OPS into a PTX module string.
     Each entry in OPS is (dst-reg spv-op rkind okinds (arg-reg ...)).
     Uses the SAT-proved / matched plans from SPVCUDA-MATCH-*."
    (let ((m (isa.cuda:make-cuda-module))
          (env nil))
      (isa.cuda:cuda-emit-header m 8 0 80)
      (isa.cuda::cuda-put-str m (format nil ".visible .entry ~A () {~%" kernel-name))
      (isa.cuda:cuda-emit-reg m ".b32" "r" 64)
      (isa.cuda:cuda-emit-reg m ".pred" "p" 16)
      (dolist (entry ops)
        (destructuring-bind (dst op rkind okinds args) entry
          (let* ((is-flt (or (eq rkind :f32) (member :f32 okinds)))
                 (plan (nth-value 1 (if is-flt
                                        (spvcuda-match-float op rkind okinds)
                                        (spvcuda-match-int op rkind okinds)))))
            (unless plan
              (error "SPV->CUDA-TRANSLATE: no CUDA plan for SPIR-V op ~S" op))
            (let* ((rtype (spv-lane-type rkind 1))
                   (spv-ops (mapcar (lambda (k) (spv-lane-type k 1)) okinds))
                   (lam (isa.spirv:spv-sem-lambda op rtype :ops spv-ops))
                   (params (second lam))
                   (leaf-map (mapcar (lambda (p a)
                                       (cons p (or (cdr (assoc a env :test #'equal)) a)))
                                     params args))
                   (out-reg (cuda-emit-plan m plan leaf-map)))
              (push (cons dst out-reg) env)))))
      (isa.cuda:cuda-emit-entry-end m)
      (isa.cuda:cuda-module-text m)))

  (defun print-spvcuda-tilings ()
    (let ((tilings (spvcuda-tilings)) (*print-pretty* nil))
      (dolist (x tilings)
        (destructuring-bind (op kind rkind okinds cost plan status) x
          (declare (ignore kind rkind okinds))
          (format t "~A -> ~S (cost ~S, ~A)~%" op (and plan (plan-ssa plan)) cost status)))
      (let* ((ints (remove :int tilings :key #'second :test-not #'eq))
             (flts (remove :float tilings :key #'second :test-not #'eq)))
        (format t "spv->cuda: ~D/~D int proved by SAT, ~D/~D float matched~%"
                (count :proved ints :key #'seventh) (length ints)
                (count :matched flts :key #'seventh) (length flts))))))
