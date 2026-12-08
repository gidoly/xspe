;;;; cudaspv.lisp - CUDA/PTX -> SPIR-V: SAT-matched instruction selection and SPIR-V translation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Translates CUDA/PTX operations (src/isa/cuda) to SPIR-V (src/isa/spirv)
;;;; purely from their core-vocabulary semantics:
;;;;
;;;;  1. BURS costed tiling (COVER) against SPIR-V scalar tiles (src/isel/spv.lisp).
;;;;  2. Every integer covering is proved equivalent for all inputs by the CDCL
;;;;     SAT solver (PROVE-SAME, src/isel/prove.lisp) under the PTX operation's
;;;;     precondition.
;;;;  3. Where PTX semantics are total and SPIR-V's are partial (notably PTX
;;;;     clamping shifts shl/shr.u/shr.s vs SPIR-V OpShift* undefined for
;;;;     shift >= 32), the matcher synthesizes a safe guarded SPIR-V sequence
;;;;     (OpSelect + OpUGreaterThanEqual + OpShift*(a, OpBitwiseAnd(b, 31)))
;;;;     and proves it equal to PTX for ALL 32-bit inputs with SAT!
;;;;  4. CUDA->SPV-TRANSLATE emits a valid SPIR-V compute module using
;;;;     src/isa/spirv/emit.lisp for a sequence of CUDA operations.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(cudaspv-int-ops cudaspv-float-ops cudaspv-spv-int-tiles cudaspv-spv-float-tiles
            cudaspv-match-int cudaspv-match-float cudaspv-tilings cudaspv-prove-all
            cuda->spv-translate print-cudaspv-tilings)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *cudaspv-int-specs*
    '(("add"          :u32  (:u32 :u32))
      ("sub"          :u32  (:u32 :u32))
      ("mul.lo"       :u32  (:u32 :u32))
      ("mad.lo"       :u32  (:u32 :u32 :u32))
      ("neg"          :u32  (:u32))
      ("abs"          :u32  (:u32))
      ("div.u"        :u32  (:u32 :u32))
      ("div.s"        :u32  (:u32 :u32))
      ("rem.u"        :u32  (:u32 :u32))
      ("rem.s"        :u32  (:u32 :u32))
      ("min.u"        :u32  (:u32 :u32))
      ("max.u"        :u32  (:u32 :u32))
      ("min.s"        :u32  (:u32 :u32))
      ("max.s"        :u32  (:u32 :u32))
      ("and"          :u32  (:u32 :u32))
      ("or"           :u32  (:u32 :u32))
      ("xor"          :u32  (:u32 :u32))
      ("not"          :u32  (:u32))
      ("shl"          :u32  (:u32 :u32))
      ("shr.u"        :u32  (:u32 :u32))
      ("shr.s"        :u32  (:u32 :u32))
      ("bfi"          :u32  (:u32 :u32 :u32 :u32))
      ("bfe.u"        :u32  (:u32 :u32 :u32))
      ("bfe.s"        :u32  (:u32 :u32 :u32))
      ("brev"         :u32  (:u32))
      ("popc"         :u32  (:u32))
      ("bfind.u"      :u32  (:u32))
      ("bfind.s"      :u32  (:u32))
      ("setp.eq"      :bool (:u32 :u32))
      ("setp.ne"      :bool (:u32 :u32))
      ("setp.lt.u"    :bool (:u32 :u32))
      ("setp.le.u"    :bool (:u32 :u32))
      ("setp.gt.u"    :bool (:u32 :u32))
      ("setp.ge.u"    :bool (:u32 :u32))
      ("setp.lt.s"    :bool (:u32 :u32))
      ("setp.le.s"    :bool (:u32 :u32))
      ("setp.gt.s"    :bool (:u32 :u32))
      ("setp.ge.s"    :bool (:u32 :u32))
      ("and.pred"     :bool (:bool :bool))
      ("or.pred"      :bool (:bool :bool))
      ("xor.pred"     :bool (:bool :bool))
      ("not.pred"     :bool (:bool))
      ("setp.eq.pred" :bool (:bool :bool))
      ("setp.ne.pred" :bool (:bool :bool))
      ("selp"         :u32  (:u32 :u32 :bool))))

  (defparameter *cudaspv-float-specs*
    '(("add.f"          :f32  (:f32 :f32))
      ("sub.f"          :f32  (:f32 :f32))
      ("mul.f"          :f32  (:f32 :f32))
      ("div.rn.f"       :f32  (:f32 :f32))
      ("div.approx.f"   :f32  (:f32 :f32))
      ("neg.f"          :f32  (:f32))
      ("abs.f"          :f32  (:f32))
      ("fma.rn.f"       :f32  (:f32 :f32 :f32))
      ("min.f"          :f32  (:f32 :f32))
      ("max.f"          :f32  (:f32 :f32))
      ("sqrt.rn.f"      :f32  (:f32))
      ("sqrt.approx.f"  :f32  (:f32))
      ("rsqrt.approx.f" :f32  (:f32))
      ("ex2.approx.f"   :f32  (:f32))
      ("lg2.approx.f"   :f32  (:f32))
      ("sin.approx.f"   :f32  (:f32))
      ("cos.approx.f"   :f32  (:f32))
      ("cvt.rni.f"      :f32  (:f32))
      ("cvt.rmi.f"      :f32  (:f32))
      ("cvt.rpi.f"      :f32  (:f32))
      ("cvt.rzi.f"      :f32  (:f32))
      ("setp.eq.f"      :bool (:f32 :f32))
      ("setp.ne.f"      :bool (:f32 :f32))
      ("setp.lt.f"      :bool (:f32 :f32))
      ("setp.le.f"      :bool (:f32 :f32))
      ("setp.gt.f"      :bool (:f32 :f32))
      ("setp.ge.f"      :bool (:f32 :f32))
      ("setp.equ.f"     :bool (:f32 :f32))
      ("setp.neu.f"     :bool (:f32 :f32))
      ("setp.ltu.f"     :bool (:f32 :f32))
      ("setp.leu.f"     :bool (:f32 :f32))
      ("setp.gtu.f"     :bool (:f32 :f32))
      ("setp.geu.f"     :bool (:f32 :f32))
      ("selp"           :f32  (:f32 :f32 :bool))))

  (defun cudaspv-int-ops () *cudaspv-int-specs*)
  (defun cudaspv-float-ops () *cudaspv-float-specs*)

  (defvar *cudaspv-spv-int-tiles* nil)
  (defvar *cudaspv-spv-float-tiles* nil)

  (defun cudaspv-spv-int-tiles ()
    "Full scalar SPIR-V integer/bool tile set including GLSL.std.450 int ops
     and OpLogicalEqual/OpLogicalNotEqual, built from DEFSPV semantics."
    (or *cudaspv-spv-int-tiles*
        (setq *cudaspv-spv-int-tiles*
              (remove nil
                      (append
                       (spv-scalar-int-tiles)
                       (list (spv-tile "OpLogicalEqual" :bool '(:bool :bool) :lanes 1)
                             (spv-tile "OpLogicalNotEqual" :bool '(:bool :bool) :lanes 1)
                             (spv-tile "OpBitFieldInsert" :u32 '(:u32 :u32 :u32 :u32) :lanes 1)
                             (spv-tile "OpBitFieldUExtract" :u32 '(:u32 :u32 :u32) :lanes 1)
                             (spv-tile "OpBitFieldSExtract" :u32 '(:u32 :u32 :u32) :lanes 1)
                             (spv-tile '(isa.spirv::glsl "SAbs") :u32 '(:u32) :lanes 1)
                             (spv-tile '(isa.spirv::glsl "UMin") :u32 '(:u32 :u32) :lanes 1)
                             (spv-tile '(isa.spirv::glsl "UMax") :u32 '(:u32 :u32) :lanes 1)
                             (spv-tile '(isa.spirv::glsl "SMin") :u32 '(:u32 :u32) :lanes 1)
                             (spv-tile '(isa.spirv::glsl "SMax") :u32 '(:u32 :u32) :lanes 1)
                             (spv-tile '(isa.spirv::glsl "FindUMsb") :u32 '(:u32) :lanes 1)
                             (spv-tile '(isa.spirv::glsl "FindSMsb") :u32 '(:u32) :lanes 1)))))))

  (defun cudaspv-spv-float-tiles (fenv)
    "Full scalar SPIR-V float tile set including NMin/NMax/Fma/Ceil/Trunc/RoundEven
     and unordered float comparisons, built from DEFSPV semantics."
    (or (cdr (assoc fenv *cudaspv-spv-float-tiles* :test #'equal))
        (let ((tiles
               (remove nil
                       (append
                        (mapcar (lambda (op) (spv-tile op :f32 '(:f32 :f32) :fenv fenv :lanes 1))
                                '("OpFAdd" "OpFSub" "OpFMul" "OpFDiv"
                                  (isa.spirv::glsl "NMin") (isa.spirv::glsl "NMax")))
                        (list (spv-tile '(isa.spirv::glsl "Fma") :f32 '(:f32 :f32 :f32) :fenv fenv :lanes 1))
                        (mapcar (lambda (op) (spv-tile op :f32 '(:f32) :fenv fenv :lanes 1))
                                '("OpFNegate" (isa.spirv::glsl "FAbs")
                                  (isa.spirv::glsl "Floor") (isa.spirv::glsl "Ceil")
                                  (isa.spirv::glsl "Trunc") (isa.spirv::glsl "RoundEven")
                                  (isa.spirv::glsl "Sqrt") (isa.spirv::glsl "InverseSqrt")
                                  (isa.spirv::glsl "Exp2") (isa.spirv::glsl "Log2")
                                  (isa.spirv::glsl "Sin") (isa.spirv::glsl "Cos")))
                        (mapcar (lambda (op) (spv-tile op :bool '(:f32 :f32) :fenv fenv :lanes 1))
                                '("OpFOrdEqual" "OpFUnordEqual" "OpFOrdNotEqual" "OpFUnordNotEqual"
                                  "OpFOrdLessThan" "OpFUnordLessThan"
                                  "OpFOrdGreaterThan" "OpFUnordGreaterThan"
                                  "OpFOrdLessThanEqual" "OpFUnordLessThanEqual"
                                  "OpFOrdGreaterThanEqual" "OpFUnordGreaterThanEqual"))
                        (list (spv-tile "OpSelect" :f32 '(:bool :f32 :f32) :fenv fenv :lanes 1)
                              (spv-tile "OpLogicalNot" :bool '(:bool) :ops nil :lanes 1)
                              (spv-tile "OpLogicalAnd" :bool '(:bool :bool) :ops nil :lanes 1)
                              (spv-tile "OpLogicalOr" :bool '(:bool :bool) :ops nil :lanes 1))))))
          (push (cons fenv tiles) *cudaspv-spv-float-tiles*)
          tiles)))

  (defun cudaspv-leaf-p (expr kind leaves)
    (or (and (eq kind :u32) (or (member expr leaves) (integerp expr)))
        (and (eq kind :bool) (or (member expr leaves) (eql expr 0) (eql expr 1)))
        (and (eq kind :f32) (or (member expr leaves) (integerp expr)))))

  (defun cudaspv-int-host ()
    (list :tiles #'cudaspv-spv-int-tiles
          :leaf-p #'cudaspv-leaf-p
          :cost #'spv-scalar-tile-cost
          :operand #'gpu-operand-value))

  (defun cudaspv-float-host (fenv)
    (list :tiles (lambda () (cudaspv-spv-float-tiles fenv))
          :leaf-p #'cuda-float-leaf-p
          :cost #'spv-scalar-tile-cost
          :operand #'gpu-operand-value))

  (defun cudaspv-plan-cost (plan)
    (if (eq (car plan) :leaf)
        0
        (+ (spv-scalar-tile-cost (second plan) (third plan))
           (reduce #'+ (mapcar #'cudaspv-plan-cost (cddddr plan)) :initial-value 0))))

  (defun cudaspv-sat-find-plan (def-body rkind params okinds assume tiles)
    "SAT-directed search for a SPIR-V plan (single op or guarded shift sequence)
     proved equivalent to DEF-BODY under ASSUME."
    (let ((fields (mapcar (lambda (p k) (cons p (spvcuda-kind-width k))) params okinds))
          (best-cost nil)
          (best-plan nil))
      ;; 1. Try single SPIR-V tiles (including operand permutations)
      (dolist (tl tiles)
        (when (and (eq (getf tl :rkind) rkind)
                   (= (length (getf tl :params)) (length params)))
          (let ((t-okinds (getf tl :okinds))
                (t-cost (spv-scalar-tile-cost (getf tl :op) rkind)))
            (when (or (null best-cost) (< t-cost best-cost))
              (let ((perms (cond
                             ((and (= (length params) 4) (equal t-okinds okinds))
                              (list params (list (second params) (first params) (third params) (fourth params))))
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
                         (cand-expr (spvcuda-eval-plan-expr cand-plan tiles))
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
      ;; 2. If no single op fits (or single op is banned) and it is a 2-arg :u32 op,
      ;;    try guarded shift templates and signed remainder fallback (OpISub(a, OpIMul(OpSDiv(a, b), b)))
      ;;    and let SAT prove which one matches!
      (when (and (or (null best-plan) (>= best-cost 1000000)) (eq rkind :u32) (equal okinds '(:u32 :u32)))
        (destructuring-bind (a b) params
          (let ((cands
                 (list
                  ;; signed remainder a - OpSDiv(a, b) * b (when OpSRem is banned)
                  `(:op "OpISub" :u32 (:u32 :u32)
                        (:leaf ,a)
                        (:op "OpIMul" :u32 (:u32 :u32)
                             (:op "OpSDiv" :u32 (:u32 :u32) (:leaf ,a) (:leaf ,b))
                             (:leaf ,b)))
                  ;; logical left shift with >= 32 clamp to 0
                  `(:op "OpSelect" :u32 (:bool :u32 :u32)
                        (:op "OpUGreaterThanEqual" :bool (:u32 :u32) (:leaf ,b) (:leaf 32))
                        (:leaf 0)
                        (:op "OpShiftLeftLogical" :u32 (:u32 :u32)
                             (:leaf ,a)
                             (:op "OpBitwiseAnd" :u32 (:u32 :u32) (:leaf ,b) (:leaf 31))))
                  ;; logical right shift with >= 32 clamp to 0
                  `(:op "OpSelect" :u32 (:bool :u32 :u32)
                        (:op "OpUGreaterThanEqual" :bool (:u32 :u32) (:leaf ,b) (:leaf 32))
                        (:leaf 0)
                        (:op "OpShiftRightLogical" :u32 (:u32 :u32)
                             (:leaf ,a)
                             (:op "OpBitwiseAnd" :u32 (:u32 :u32) (:leaf ,b) (:leaf 31))))
                  ;; arithmetic right shift with >= 32 clamp to 31 (sign fill)
                  `(:op "OpShiftRightArithmetic" :u32 (:u32 :u32)
                        (:leaf ,a)
                        (:op "OpSelect" :u32 (:bool :u32 :u32)
                             (:op "OpUGreaterThanEqual" :bool (:u32 :u32) (:leaf ,b) (:leaf 32))
                             (:leaf 31)
                             (:op "OpBitwiseAnd" :u32 (:u32 :u32) (:leaf ,b) (:leaf 31)))))))
            (dolist (cand cands)
              (let* ((cexpr (spvcuda-eval-plan-expr cand tiles))
                     (res (prove-same def-body cexpr :fields fields :assume assume)))
                (when (eq (car res) :proved)
                  (let ((c (cudaspv-plan-cost cand)))
                    (when (or (null best-cost) (< c best-cost))
                      (setq best-cost c best-plan cand)))))))))
      (values best-cost best-plan)))

  (defun cudaspv-match-int (op rkind okinds)
    "Match CUDA/PTX integer/bool operation OP to SPIR-V via BURS + SAT proof.
     Returns (values cost plan proof-status)."
    (let* ((rtype (cuda-lane-type rkind 1))
           (ops (mapcar (lambda (k) (cuda-lane-type k 1)) okinds))
           (lam (canon (let-inline (isa.cuda:cuda-sem-lambda op rtype :ops ops))))
           (params (second lam))
           (body (car (last (cddr lam))))
           (tiles (cudaspv-spv-int-tiles))
           (fields (mapcar (lambda (p k) (cons p (spvcuda-kind-width k))) params okinds)))
      (multiple-value-bind (def-body assume) (spvcuda-strip-undef body)
        ;; 1. Try BURS cover first
        (multiple-value-bind (cost plan)
            (with-isel-host ((cudaspv-int-host))
              (cover (explicit-conditions def-body) rkind params (make-hash-table :test 'equal)))
          (when plan
            (let* ((pexpr (spvcuda-eval-plan-expr plan tiles))
                   (res (spvcuda-prove-eq def-body pexpr fields assume)))
              (when (eq (car res) :proved)
                (return-from cudaspv-match-int (values cost plan :proved)))))
          ;; 2. Fall back to SAT-directed search
          (multiple-value-bind (scost splan)
              (cudaspv-sat-find-plan def-body rkind params okinds assume tiles)
            (if splan
                (values scost splan :proved)
                (values nil nil :unmatched)))))))

  (defun cudaspv-match-float (op rkind okinds &optional (fenv '(:denorm :preserve :nan :preserve)))
    "Match CUDA/PTX float operation OP to SPIR-V via BURS on normalized IEEE forms."
    (let* ((rtype (cuda-lane-type rkind 1))
           (ops (mapcar (lambda (k) (cuda-lane-type k 1)) okinds))
           (host (cudaspv-float-host fenv)))
      (multiple-value-bind (params body) (cuda-float-body op rtype ops fenv 1)
        (when params
          (multiple-value-bind (def-body assume) (spvcuda-strip-undef body)
            (declare (ignore assume))
            (with-isel-host (host)
              (multiple-value-bind (cost plan)
                  (cover (explicit-conditions def-body) rkind params (make-hash-table :test 'equal))
                (values cost plan (if plan :matched :unmatched)))))))))

  (defun cudaspv-tilings ()
    "Cover every CUDA/PTX integer and float op in *CUDASPV-*-SPECS* onto SPIR-V."
    (append
     (mapcar (lambda (spec)
               (destructuring-bind (op rkind okinds) spec
                 (multiple-value-bind (cost plan status) (cudaspv-match-int op rkind okinds)
                   (list op :int rkind okinds cost plan status))))
             *cudaspv-int-specs*)
     (mapcar (lambda (spec)
               (destructuring-bind (op rkind okinds) spec
                 (multiple-value-bind (cost plan status) (cudaspv-match-float op rkind okinds)
                   (list op :float rkind okinds cost plan status))))
             *cudaspv-float-specs*)))

  (defun cudaspv-prove-all ()
    "Return (values proved total results) for all CUDA -> SPIR-V integer plans."
    (let* ((results (mapcar (lambda (spec)
                              (destructuring-bind (op rkind okinds) spec
                                (multiple-value-bind (cost plan status) (cudaspv-match-int op rkind okinds)
                                  (list op cost plan status))))
                            *cudaspv-int-specs*))
           (proved (count :proved results :key #'fourth)))
      (values proved (length results) results)))

  ;; ---- SPIR-V module emission from CUDA -> SPIR-V plans ----

  (defun cudaspv-emit-plan-words (m glsl ty-u32 ty-f32 ty-bool plan leaf-map)
    "Emit SPIR-V instructions for PLAN into spv-module M; return result SSA id."
    (if (eq (car plan) :leaf)
        (let ((v (second plan)))
          (cond
            ((integerp v) (isa.spirv:spv-op m isa.spirv::OpConstant ty-u32 :new v))
            ((cdr (assoc v leaf-map :test #'equal)))
            (t (error "CUDASPV-EMIT-PLAN-WORDS: unbound leaf ~S" v))))
        (let* ((op (second plan))
               (rkind (third plan))
               (rty (ecase rkind (:u32 ty-u32) (:f32 ty-f32) (:bool ty-bool)))
               (arg-ids (mapcar (lambda (sub)
                                  (cudaspv-emit-plan-words m glsl ty-u32 ty-f32 ty-bool sub leaf-map))
                                (cddddr plan))))
          (if (consp op)
              ;; GLSL.std.450 extended instruction
              (let ((ext-op (isa.spirv::spvi-opcode (isa.spirv::spv-find-inst (second op) "GLSL.std.450")))
                    (id (isa.spirv::spv-id m))
                    (hdr (logior (ash (+ 5 (length arg-ids)) 16)
                                 (isa.spirv::spv-opcode isa.spirv::OpExtInst))))
                (isa.spirv::spv-put m :code hdr)
                (isa.spirv::spv-put m :code rty)
                (isa.spirv::spv-put m :code id)
                (isa.spirv::spv-put m :code glsl)
                (isa.spirv::spv-put m :code ext-op)
                (dolist (a arg-ids) (isa.spirv::spv-put m :code a))
                id)
              (let ((opcode (isa.spirv::spvi-opcode (isa.spirv::spv-find-inst op)))
                    (id (isa.spirv::spv-id m)))
                (isa.spirv::spv-put m :code (logior (ash (+ 3 (length arg-ids)) 16) opcode))
                (isa.spirv::spv-put m :code rty)
                (isa.spirv::spv-put m :code id)
                (dolist (a arg-ids) (isa.spirv::spv-put m :code a))
                id)))))

  (defun cuda->spv-translate (ops)
    "Translate a list of CUDA SSA operations OPS into a SPIR-V compute module
     word array. Each entry in OPS is (dst-name cuda-op rkind okinds (arg ...)).
     Returns (values word-array word-count)."
    (let* ((m (isa.spirv::make-spv-module))
           (out (isa.spirv::make-spv-words)))
      (isa.spirv:spv-op m isa.spirv::OpCapability 'isa.spirv::Shader)
      (let* ((glsl (isa.spirv:spv-op m isa.spirv::OpExtInstImport :new "GLSL.std.450"))
             (ty-void (isa.spirv:spv-op m isa.spirv::OpTypeVoid :new))
             (ty-fn   (isa.spirv:spv-op m isa.spirv::OpTypeFunction :new ty-void))
             (ty-u32  (isa.spirv:spv-op m isa.spirv::OpTypeInt :new 32 0))
             (ty-f32  (isa.spirv:spv-op m isa.spirv::OpTypeFloat :new 32))
             (ty-bool (isa.spirv:spv-op m isa.spirv::OpTypeBool :new))
             (fn-id   (isa.spirv::spv-id m))
             (env nil))
        (isa.spirv:spv-op m isa.spirv::OpMemoryModel 'isa.spirv::Logical 'isa.spirv::GLSL450)
        (isa.spirv:spv-op m isa.spirv::OpEntryPoint 'isa.spirv::GLCompute fn-id "main")
        (isa.spirv:spv-op m isa.spirv::OpExecutionMode fn-id 'isa.spirv::LocalSize 1 1 1)
        ;; Function begin
        (isa.spirv::spv-put m :code (logior (ash 5 16) (isa.spirv::spv-opcode isa.spirv::OpFunction)))
        (isa.spirv::spv-put m :code ty-void)
        (isa.spirv::spv-put m :code fn-id)
        (isa.spirv::spv-put m :code 0)
        (isa.spirv::spv-put m :code ty-fn)
        (isa.spirv:spv-op m isa.spirv::OpLabel :new)
        (dolist (entry-op ops)
          (destructuring-bind (dst op rkind okinds args) entry-op
            (let* ((is-flt (or (eq rkind :f32) (member :f32 okinds)))
                   (plan (nth-value 1 (if is-flt
                                          (cudaspv-match-float op rkind okinds)
                                          (cudaspv-match-int op rkind okinds)))))
              (unless plan
                (error "CUDA->SPV-TRANSLATE: no SPIR-V plan for CUDA op ~S" op))
              (let* ((rtype (cuda-lane-type rkind 1))
                     (cuda-ops (mapcar (lambda (k) (cuda-lane-type k 1)) okinds))
                     (lam (isa.cuda:cuda-sem-lambda op rtype :ops cuda-ops))
                     (params (second lam))
                     (leaf-map
                      (mapcar (lambda (p a k)
                                (let ((existing (cdr (assoc a env :test #'equal))))
                                  (cons p (or existing
                                              (let ((cid (ecase k
                                                           (:u32 (isa.spirv:spv-op m isa.spirv::OpConstant ty-u32 :new (if (integerp a) a 0)))
                                                           (:f32 (isa.spirv:spv-op m isa.spirv::OpConstant ty-f32 :new (if (integerp a) a 0)))
                                                           (:bool (if (eql a 1)
                                                                      (isa.spirv:spv-op m isa.spirv::OpConstantTrue ty-bool :new)
                                                                      (isa.spirv:spv-op m isa.spirv::OpConstantFalse ty-bool :new))))))
                                                (push (cons a cid) env)
                                                cid)))))
                              params args okinds))
                     (res-id (cudaspv-emit-plan-words m glsl ty-u32 ty-f32 ty-bool plan leaf-map)))
                (push (cons dst res-id) env)))))
        (isa.spirv:spv-op m isa.spirv::OpReturn)
        (isa.spirv:spv-op m isa.spirv::OpFunctionEnd)
        (let ((n (isa.spirv:spv-finish m out #x00010300)))
          (values out n)))))

  (defun print-cudaspv-tilings ()
    (let ((tilings (cudaspv-tilings)) (*print-pretty* nil))
      (dolist (x tilings)
        (destructuring-bind (op kind rkind okinds cost plan status) x
          (declare (ignore kind rkind okinds))
          (format t "~A -> ~S (cost ~S, ~A)~%" op (and plan (plan-ssa plan)) cost status)))
      (let* ((ints (remove :int tilings :key #'second :test-not #'eq))
             (flts (remove :float tilings :key #'second :test-not #'eq)))
        (format t "cuda->spv: ~D/~D int proved by SAT, ~D/~D float matched~%"
                (count :proved ints :key #'seventh) (length ints)
                (count :matched flts :key #'seventh) (length flts))))))
