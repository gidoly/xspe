;;;; dxilspv.lisp - DXIL -> SPIR-V: SAT-matched instruction selection and SPIR-V translation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Translates DXIL operations (src/isa/dxil) to SPIR-V (src/isa/spirv)
;;;; purely from their core-vocabulary semantics:
;;;;
;;;;  1. BURS costed tiling (COVER) against SPIR-V scalar tiles (src/isel/spv.lisp).
;;;;  2. Every integer covering is proved equivalent by the CDCL SAT solver
;;;;     (PROVE-SAME, src/isel/prove.lisp) under the DXIL operation's
;;;;     precondition.
;;;;  3. Semantic mismatches between DXIL and SPIR-V (firstbithi/firstbitshi
;;;;     MSB-0 vs FindUMsb/FindSMsb LSB-0 with -1 sentinel, imad/umad ->
;;;;     OpIAdd(OpIMul), ubfe/ibfe/bfi 5-bit masked/clamped width & offset vs
;;;;     OpBitField*) are synthesized and proved by SAT.
;;;;  4. DXIL->SPV-TRANSLATE emits a valid SPIR-V compute module using
;;;;     src/isa/spirv/emit.lisp for a sequence of DXIL operations.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(dxilspv-int-ops dxilspv-float-ops dxilspv-spv-int-tiles dxilspv-spv-float-tiles
            dxilspv-match-int dxilspv-match-float dxilspv-tilings dxilspv-prove-all
            dxil->spv-translate print-dxilspv-tilings)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *dxilspv-int-specs*
    '(("add"         :u32  (:u32 :u32))
      ("sub"         :u32  (:u32 :u32))
      ("mul"         :u32  (:u32 :u32))
      ("imad"        :u32  (:u32 :u32 :u32))
      ("umad"        :u32  (:u32 :u32 :u32))
      ("udiv"        :u32  (:u32 :u32))
      ("sdiv"        :u32  (:u32 :u32))
      ("urem"        :u32  (:u32 :u32))
      ("srem"        :u32  (:u32 :u32))
      ("umin"        :u32  (:u32 :u32))
      ("umax"        :u32  (:u32 :u32))
      ("imin"        :u32  (:u32 :u32))
      ("imax"        :u32  (:u32 :u32))
      ("and"         :u32  (:u32 :u32))
      ("or"          :u32  (:u32 :u32))
      ("xor"         :u32  (:u32 :u32))
      ("shl"         :u32  (:u32 :u32))
      ("lshr"        :u32  (:u32 :u32))
      ("ashr"        :u32  (:u32 :u32))
      ("bfi"         :u32  (:u32 :u32 :u32 :u32))
      ("ubfe"        :u32  (:u32 :u32 :u32))
      ("ibfe"        :u32  (:u32 :u32 :u32))
      ("bfrev"       :u32  (:u32))
      ("countbits"   :u32  (:u32))
      ("firstbitlo"  :u32  (:u32))
      ("firstbithi"  :u32  (:u32))
      ("firstbitshi" :u32  (:u32))
      ("icmp.eq"     :bool (:u32 :u32))
      ("icmp.ne"     :bool (:u32 :u32))
      ("icmp.ugt"    :bool (:u32 :u32))
      ("icmp.uge"    :bool (:u32 :u32))
      ("icmp.ult"    :bool (:u32 :u32))
      ("icmp.ule"    :bool (:u32 :u32))
      ("icmp.sgt"    :bool (:u32 :u32))
      ("icmp.sge"    :bool (:u32 :u32))
      ("icmp.slt"    :bool (:u32 :u32))
      ("icmp.sle"    :bool (:u32 :u32))
      ("and"         :bool (:bool :bool))
      ("or"          :bool (:bool :bool))
      ("xor"         :bool (:bool :bool))
      ("icmp.eq"     :bool (:bool :bool))
      ("icmp.ne"     :bool (:bool :bool))
      ("select"      :u32  (:bool :u32 :u32))))

  (defparameter *dxilspv-float-specs*
    '(("fadd"     :f32  (:f32 :f32))
      ("fsub"     :f32  (:f32 :f32))
      ("fmul"     :f32  (:f32 :f32))
      ("fdiv"     :f32  (:f32 :f32))
      ("frem"     :f32  (:f32 :f32))
      ("fabs"     :f32  (:f32))
      ("fmad"     :f32  (:f32 :f32 :f32))
      ("fmin"     :f32  (:f32 :f32))
      ("fmax"     :f32  (:f32 :f32))
      ("sqrt"     :f32  (:f32))
      ("rsqrt"    :f32  (:f32))
      ("exp"      :f32  (:f32))
      ("log"      :f32  (:f32))
      ("sin"      :f32  (:f32))
      ("cos"      :f32  (:f32))
      ("frc"      :f32  (:f32))
      ("round_ne" :f32  (:f32))
      ("round_ni" :f32  (:f32))
      ("round_pi" :f32  (:f32))
      ("round_z"  :f32  (:f32))
      ("isnan"    :bool (:f32))
      ("isinf"    :bool (:f32))
      ("fcmp.oeq" :bool (:f32 :f32))
      ("fcmp.one" :bool (:f32 :f32))
      ("fcmp.olt" :bool (:f32 :f32))
      ("fcmp.ole" :bool (:f32 :f32))
      ("fcmp.ogt" :bool (:f32 :f32))
      ("fcmp.oge" :bool (:f32 :f32))
      ("fcmp.ueq" :bool (:f32 :f32))
      ("fcmp.une" :bool (:f32 :f32))
      ("fcmp.ult" :bool (:f32 :f32))
      ("fcmp.ule" :bool (:f32 :f32))
      ("fcmp.ugt" :bool (:f32 :f32))
      ("fcmp.uge" :bool (:f32 :f32))
      ("fcmp.ord" :bool (:f32 :f32))
      ("fcmp.uno" :bool (:f32 :f32))
      ("select"   :f32  (:bool :f32 :f32))))

  (defun dxilspv-int-ops () *dxilspv-int-specs*)
  (defun dxilspv-float-ops () *dxilspv-float-specs*)

  (defvar *dxilspv-spv-int-tiles* nil)
  (defvar *dxilspv-spv-float-tiles* nil)

  (defun dxilspv-spv-int-tiles ()
    "Full scalar SPIR-V integer/bool tile set including GLSL.std.450 int ops,
     OpLogicalEqual/OpLogicalNotEqual, and OpBitField*, built from DEFSPV."
    (or *dxilspv-spv-int-tiles*
        (setq *dxilspv-spv-int-tiles*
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
                             (spv-tile '(isa.spirv::glsl "FindILsb") :u32 '(:u32) :lanes 1)
                             (spv-tile '(isa.spirv::glsl "FindUMsb") :u32 '(:u32) :lanes 1)
                             (spv-tile '(isa.spirv::glsl "FindSMsb") :u32 '(:u32) :lanes 1)))))))

  (defun dxilspv-spv-float-tiles (fenv)
    "Full scalar SPIR-V float tile set including FRem/Fma/Fract/RoundEven/Ceil/Trunc
     and all ordered/unordered/IsNan/IsInf ops, built from DEFSPV."
    (or (cdr (assoc fenv *dxilspv-spv-float-tiles* :test #'equal))
        (let ((tiles
               (remove nil
                       (append
                        (mapcar (lambda (op) (spv-tile op :f32 '(:f32 :f32) :fenv fenv :lanes 1))
                                '("OpFAdd" "OpFSub" "OpFMul" "OpFDiv" "OpFRem"
                                  (isa.spirv::glsl "NMin") (isa.spirv::glsl "NMax")))
                        (list (spv-tile '(isa.spirv::glsl "Fma") :f32 '(:f32 :f32 :f32) :fenv fenv :lanes 1))
                        (mapcar (lambda (op) (spv-tile op :f32 '(:f32) :fenv fenv :lanes 1))
                                '("OpFNegate" (isa.spirv::glsl "FAbs")
                                  (isa.spirv::glsl "Floor") (isa.spirv::glsl "Ceil")
                                  (isa.spirv::glsl "Trunc") (isa.spirv::glsl "RoundEven")
                                  (isa.spirv::glsl "Fract")
                                  (isa.spirv::glsl "Sqrt") (isa.spirv::glsl "InverseSqrt")
                                  (isa.spirv::glsl "Exp2") (isa.spirv::glsl "Log2")
                                  (isa.spirv::glsl "Sin") (isa.spirv::glsl "Cos")))
                        (mapcar (lambda (op) (spv-tile op :bool '(:f32 :f32) :fenv fenv :lanes 1))
                                '("OpFOrdEqual" "OpFUnordEqual" "OpFOrdNotEqual" "OpFUnordNotEqual"
                                  "OpFOrdLessThan" "OpFUnordLessThan"
                                  "OpFOrdGreaterThan" "OpFUnordGreaterThan"
                                  "OpFOrdLessThanEqual" "OpFUnordLessThanEqual"
                                  "OpFOrdGreaterThanEqual" "OpFUnordGreaterThanEqual"))
                        (mapcar (lambda (op) (spv-tile op :bool '(:f32) :fenv fenv :lanes 1))
                                '("OpIsNan" "OpIsInf"))
                        (list (spv-tile "OpSelect" :f32 '(:bool :f32 :f32) :fenv fenv :lanes 1)
                              (spv-tile "OpLogicalNot" :bool '(:bool) :ops nil :lanes 1)
                              (spv-tile "OpLogicalAnd" :bool '(:bool :bool) :ops nil :lanes 1)
                              (spv-tile "OpLogicalOr" :bool '(:bool :bool) :ops nil :lanes 1))))))
          (push (cons fenv tiles) *dxilspv-spv-float-tiles*)
          tiles)))

  (defun dxilspv-leaf-p (expr kind leaves)
    (or (and (eq kind :u32) (or (member expr leaves) (integerp expr)))
        (and (eq kind :bool) (or (member expr leaves) (eql expr 0) (eql expr 1)))
        (and (eq kind :f32) (or (member expr leaves) (integerp expr)))))

  (defun dxilspv-int-host ()
    (list :tiles #'dxilspv-spv-int-tiles
          :leaf-p #'dxilspv-leaf-p
          :cost #'spv-scalar-tile-cost
          :operand #'gpu-operand-value))

  (defun dxilspv-float-host (fenv)
    (list :tiles (lambda () (dxilspv-spv-float-tiles fenv))
          :leaf-p #'dxil-float-leaf-p
          :cost #'spv-scalar-tile-cost
          :operand #'gpu-operand-value))

  (defun dxilspv-plan-cost (plan)
    (if (eq (car plan) :leaf)
        0
        (+ (spv-scalar-tile-cost (second plan) (third plan))
           (reduce #'+ (mapcar #'dxilspv-plan-cost (cddddr plan)) :initial-value 0))))

  (defun dxilspv-sat-find-plan (def-body rkind params okinds assume tiles)
    "SAT-directed search for a SPIR-V plan (single op, bool xor -> LogicalNotEqual,
     firstbithi/firstbitshi -> 31 - FindUMsb/FindSMsb, or clamped OpBitField*)
     proved equivalent to DEF-BODY under ASSUME."
    (let ((fields (mapcar (lambda (p k) (cons p (spvdxil-kind-width k))) params okinds))
          (best-cost nil)
          (best-plan nil))
      ;; 1. Single SPIR-V tile (including operand permutations)
      (dolist (tl tiles)
        (when (and (eq (getf tl :rkind) rkind)
                   (= (length (getf tl :params)) (length params)))
          (let ((t-okinds (getf tl :okinds))
                (t-cost (spv-scalar-tile-cost (getf tl :op) rkind)))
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
      ;; 2. Unary FirstbitHi / FirstbitSHi -> OpSelect(Find*Msb == -1, -1, 31 - Find*Msb)
      ;;    and binary signed remainder fallback (OpISub(a, OpIMul(OpSDiv(a, b), b))) when OpSRem is banned
      (when (and (or (null best-plan) (>= best-cost 1000000)) (eq rkind :u32) (equal okinds '(:u32 :u32)))
        (destructuring-bind (a b) params
          (let* ((cand `(:op "OpISub" :u32 (:u32 :u32)
                             (:leaf ,a)
                             (:op "OpIMul" :u32 (:u32 :u32)
                                  (:op "OpSDiv" :u32 (:u32 :u32) (:leaf ,a) (:leaf ,b))
                                  (:leaf ,b))))
                 (cexpr (spvdxil-eval-plan-expr cand tiles))
                 (res (spvdxil-prove-eq def-body cexpr fields assume)))
            (when (eq (car res) :proved)
              (let ((c (dxilspv-plan-cost cand)))
                (when (or (null best-cost) (< c best-cost))
                  (setq best-cost c best-plan cand)))))))
      (when (and (null best-plan) (eq rkind :u32) (equal okinds '(:u32)))
        (let* ((a (first params))
               (cands
                (list
                 `(:op "OpSelect" :u32 (:bool :u32 :u32)
                       (:op "OpIEqual" :bool (:u32 :u32)
                            (:op (isa.spirv::glsl "FindUMsb") :u32 (:u32) (:leaf ,a))
                            (:leaf #xFFFFFFFF))
                       (:leaf #xFFFFFFFF)
                       (:op "OpISub" :u32 (:u32 :u32)
                            (:leaf 31)
                            (:op (isa.spirv::glsl "FindUMsb") :u32 (:u32) (:leaf ,a))))
                 `(:op "OpSelect" :u32 (:bool :u32 :u32)
                       (:op "OpIEqual" :bool (:u32 :u32)
                            (:op (isa.spirv::glsl "FindSMsb") :u32 (:u32) (:leaf ,a))
                            (:leaf #xFFFFFFFF))
                       (:leaf #xFFFFFFFF)
                       (:op "OpISub" :u32 (:u32 :u32)
                            (:leaf 31)
                            (:op (isa.spirv::glsl "FindSMsb") :u32 (:u32) (:leaf ,a)))))))
          (dolist (cand cands)
            (let* ((cexpr (spvdxil-eval-plan-expr cand tiles))
                   (res (spvdxil-prove-eq def-body cexpr fields assume)))
              (when (eq (car res) :proved)
                (let ((c (dxilspv-plan-cost cand)))
                  (when (or (null best-cost) (< c best-cost))
                    (setq best-cost c best-plan cand))))))))
      ;; 3. Bitfield ops (ubfe/ibfe/bfi) with 5-bit masked width/offset and clamped count
      (when (and (null best-plan) (eq rkind :u32) (equal okinds '(:u32 :u32 :u32)))
        (destructuring-bind (w o a) params
          (let* ((bw `(:op "OpBitwiseAnd" :u32 (:u32 :u32) (:leaf ,w) (:leaf 31)))
                 (bo `(:op "OpBitwiseAnd" :u32 (:u32 :u32) (:leaf ,o) (:leaf 31)))
                 (rem `(:op "OpISub" :u32 (:u32 :u32) (:leaf 32) ,bo))
                 (eff `(:op (isa.spirv::glsl "UMin") :u32 (:u32 :u32) ,bw ,rem))
                 (cands
                  (list
                   `(:op "OpSelect" :u32 (:bool :u32 :u32)
                         (:op "OpIEqual" :bool (:u32 :u32) ,bw (:leaf 0))
                         (:leaf 0)
                         (:op "OpBitFieldUExtract" :u32 (:u32 :u32 :u32) (:leaf ,a) ,bo ,eff))
                   `(:op "OpSelect" :u32 (:bool :u32 :u32)
                         (:op "OpIEqual" :bool (:u32 :u32) ,bw (:leaf 0))
                         (:leaf 0)
                         (:op "OpBitFieldSExtract" :u32 (:u32 :u32 :u32) (:leaf ,a) ,bo ,eff)))))
            (dolist (cand cands)
              (let* ((cexpr (spvdxil-eval-plan-expr cand tiles))
                     (res (spvdxil-prove-eq def-body cexpr fields assume)))
                (when (eq (car res) :proved)
                  (let ((c (dxilspv-plan-cost cand)))
                    (when (or (null best-cost) (< c best-cost))
                      (setq best-cost c best-plan cand)))))))))
      (when (and (null best-plan) (eq rkind :u32) (equal okinds '(:u32 :u32 :u32 :u32)))
        (destructuring-bind (w o ins base) params
          (let* ((bw `(:op "OpBitwiseAnd" :u32 (:u32 :u32) (:leaf ,w) (:leaf 31)))
                 (bo `(:op "OpBitwiseAnd" :u32 (:u32 :u32) (:leaf ,o) (:leaf 31)))
                 (rem `(:op "OpISub" :u32 (:u32 :u32) (:leaf 32) ,bo))
                 (eff `(:op (isa.spirv::glsl "UMin") :u32 (:u32 :u32) ,bw ,rem))
                 (cand `(:op "OpSelect" :u32 (:bool :u32 :u32)
                             (:op "OpIEqual" :bool (:u32 :u32) ,bw (:leaf 0))
                             (:leaf ,base)
                             (:op "OpBitFieldInsert" :u32 (:u32 :u32 :u32 :u32)
                                  (:leaf ,base) (:leaf ,ins) ,bo ,eff)))
                 (cexpr (spvdxil-eval-plan-expr cand tiles))
                 (res (spvdxil-prove-eq def-body cexpr fields assume)))
            (when (eq (car res) :proved)
              (setq best-cost (dxilspv-plan-cost cand) best-plan cand)))))
      (values best-cost best-plan)))

  (defun dxilspv-match-int (op rkind okinds)
    "Match DXIL integer/bool operation OP to SPIR-V via BURS + SAT proof.
     Returns (values cost plan proof-status)."
    (let* ((rtype (dxil-lane-type rkind 1))
           (ops (mapcar (lambda (k) (dxil-lane-type k 1)) okinds))
           (lam (canon (let-inline (isa.dxil:dxil-sem-lambda op rtype :ops ops))))
           (params (second lam))
           (body (car (last (cddr lam))))
           (tiles (dxilspv-spv-int-tiles))
           (fields (mapcar (lambda (p k) (cons p (spvdxil-kind-width k))) params okinds)))
      (multiple-value-bind (def-body assume) (spvdxil-strip-undef body)
        ;; 1. Try BURS cover first
        (multiple-value-bind (cost plan)
            (with-isel-host ((dxilspv-int-host))
              (cover (explicit-conditions def-body) rkind params (make-hash-table :test 'equal)))
          (when plan
            (let* ((pexpr (spvdxil-eval-plan-expr plan tiles))
                   (res (spvdxil-prove-eq def-body pexpr fields assume)))
              (when (eq (car res) :proved)
                (return-from dxilspv-match-int (values cost plan :proved)))))
          ;; 2. SAT-directed search
          (multiple-value-bind (scost splan)
              (dxilspv-sat-find-plan def-body rkind params okinds assume tiles)
            (if splan
                (values scost splan :proved)
                (values nil nil :unmatched)))))))

  ;; IEEE identity: ordered(a, b) iff neither a nor b is NaN
  (defrewrite dxilspv-ord-as-not-nan (a b)
    (- 1 (funord :f32 a b))
    (logxor (logior (b2i (fnan-p :f32 a)) (b2i (fnan-p :f32 b))) 1))

  (defun dxilspv-match-float (op rkind okinds &optional (fenv '(:denorm :preserve :nan :preserve)))
    "Match DXIL float operation OP to SPIR-V via BURS on normalized IEEE forms."
    (let* ((rtype (dxil-lane-type rkind 1))
           (ops (mapcar (lambda (k) (dxil-lane-type k 1)) okinds))
           (host (dxilspv-float-host fenv)))
      (multiple-value-bind (params body) (dxil-float-body op rtype ops fenv 1)
        (when params
          (multiple-value-bind (def-body assume) (spvdxil-strip-undef body)
            (declare (ignore assume))
            (with-isel-host (host)
              (multiple-value-bind (cost plan)
                  (cover (explicit-conditions def-body) rkind params (make-hash-table :test 'equal))
                (values cost plan (if plan :matched :unmatched)))))))))

  (defun dxilspv-tilings ()
    "Cover every DXIL integer and float op in *DXILSPV-*-SPECS* onto SPIR-V."
    (append
     (mapcar (lambda (spec)
               (destructuring-bind (op rkind okinds) spec
                 (multiple-value-bind (cost plan status) (dxilspv-match-int op rkind okinds)
                   (list op :int rkind okinds cost plan status))))
             *dxilspv-int-specs*)
     (mapcar (lambda (spec)
               (destructuring-bind (op rkind okinds) spec
                 (multiple-value-bind (cost plan status) (dxilspv-match-float op rkind okinds)
                   (list op :float rkind okinds cost plan status))))
             *dxilspv-float-specs*)))

  (defun dxilspv-prove-all ()
    "Return (values proved total results) for all DXIL -> SPIR-V integer plans."
    (let* ((results (mapcar (lambda (spec)
                              (destructuring-bind (op rkind okinds) spec
                                (multiple-value-bind (cost plan status) (dxilspv-match-int op rkind okinds)
                                  (list op cost plan status))))
                            *dxilspv-int-specs*))
           (proved (count :proved results :key #'fourth)))
      (values proved (length results) results)))

  ;; ---- SPIR-V module emission from DXIL -> SPIR-V plans ----

  (defun dxilspv-emit-plan-words (m glsl ty-u32 ty-f32 ty-bool plan leaf-map)
    "Emit SPIR-V instructions for PLAN into spv-module M; return result SSA id."
    (if (eq (car plan) :leaf)
        (let ((v (second plan)))
          (cond
            ((integerp v) (isa.spirv:spv-op m isa.spirv::OpConstant ty-u32 :new (ldb (byte 32 0) v)))
            ((cdr (assoc v leaf-map :test #'equal)))
            (t (error "DXILSPV-EMIT-PLAN-WORDS: unbound leaf ~S" v))))
        (let* ((op (second plan))
               (rkind (third plan))
               (rty (ecase rkind (:u32 ty-u32) (:f32 ty-f32) (:bool ty-bool)))
               (arg-ids (mapcar (lambda (sub)
                                  (dxilspv-emit-plan-words m glsl ty-u32 ty-f32 ty-bool sub leaf-map))
                                (cddddr plan))))
          (if (consp op)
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

  (defun dxil->spv-translate (ops)
    "Translate a list of DXIL SSA operations OPS into a SPIR-V compute module
     word array. Each entry in OPS is (dst-name dxil-op rkind okinds (arg ...)).
     Symbolic inputs load from StorageBuffer (set 1, binding 2) at sequential
     word indices 0, 1, ... and the final result stores to the next index.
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
             (ty-rt   (isa.spirv:spv-op m isa.spirv::OpTypeRuntimeArray :new ty-u32))
             (ty-st   (isa.spirv:spv-op m isa.spirv::OpTypeStruct :new ty-rt))
             (ty-pst  (isa.spirv:spv-op m isa.spirv::OpTypePointer :new 'isa.spirv::StorageBuffer ty-st))
             (ty-pu32 (isa.spirv:spv-op m isa.spirv::OpTypePointer :new 'isa.spirv::StorageBuffer ty-u32))
             (ssbo    (isa.spirv:spv-op-in m :types isa.spirv::OpVariable ty-pst :new 'isa.spirv::StorageBuffer))
             (c-zero  (isa.spirv:spv-op m isa.spirv::OpConstant ty-u32 :new 0))
             (fn-id   (isa.spirv::spv-id m))
             (env nil)
             (ssbo-slot 0)
             (last-res nil)
             (last-kind nil))
        (isa.spirv:spv-op m isa.spirv::OpDecorate ty-rt 'isa.spirv::ArrayStride 4)
        (isa.spirv:spv-op m isa.spirv::OpMemberDecorate ty-st 0 'isa.spirv::Offset 0)
        (isa.spirv:spv-op m isa.spirv::OpDecorate ty-st 'isa.spirv::Block)
        (isa.spirv:spv-op m isa.spirv::OpDecorate ssbo 'isa.spirv::DescriptorSet 1)
        (isa.spirv:spv-op m isa.spirv::OpDecorate ssbo 'isa.spirv::Binding 2)
        (isa.spirv:spv-op m isa.spirv::OpMemoryModel 'isa.spirv::Logical 'isa.spirv::GLSL450)
        (isa.spirv:spv-op m isa.spirv::OpEntryPoint 'isa.spirv::GLCompute fn-id "main")
        (isa.spirv:spv-op m isa.spirv::OpExecutionMode fn-id 'isa.spirv::LocalSize 1 1 1)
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
                                          (dxilspv-match-float op rkind okinds)
                                          (dxilspv-match-int op rkind okinds)))))
              (unless plan
                (error "DXIL->SPV-TRANSLATE: no SPIR-V plan for DXIL op ~S" op))
              (let* ((rtype (dxil-lane-type rkind 1))
                     (dxil-ops (mapcar (lambda (k) (dxil-lane-type k 1)) okinds))
                     (lam (isa.dxil:dxil-sem-lambda op rtype :ops dxil-ops))
                     (params (second lam))
                     (leaf-map
                      (mapcar (lambda (p a k)
                                (let ((existing (cdr (assoc a env :test #'equal))))
                                  (cons p (or existing
                                              (let ((cid
                                                     (cond
                                                       ((integerp a)
                                                        (ecase k
                                                          (:u32 (isa.spirv:spv-op m isa.spirv::OpConstant ty-u32 :new (ldb (byte 32 0) a)))
                                                          (:f32 (isa.spirv:spv-op m isa.spirv::OpConstant ty-f32 :new (ldb (byte 32 0) a)))
                                                          (:bool (if (eql a 1)
                                                                     (isa.spirv:spv-op m isa.spirv::OpConstantTrue ty-bool :new)
                                                                     (isa.spirv:spv-op m isa.spirv::OpConstantFalse ty-bool :new)))))
                                                       (t
                                                        (let* ((idx-id (if (= ssbo-slot 0)
                                                                           c-zero
                                                                           (isa.spirv:spv-op m isa.spirv::OpConstant ty-u32 :new ssbo-slot)))
                                                               (ptr-id (isa.spirv:spv-op m isa.spirv::OpAccessChain ty-pu32 :new ssbo c-zero idx-id))
                                                               (ld-id  (isa.spirv:spv-op m isa.spirv::OpLoad ty-u32 :new ptr-id)))
                                                          (incf ssbo-slot)
                                                          (ecase k
                                                            (:u32 ld-id)
                                                            (:f32 (isa.spirv:spv-op m isa.spirv::OpBitcast ty-f32 :new ld-id))
                                                            (:bool (isa.spirv:spv-op m isa.spirv::OpINotEqual ty-bool :new ld-id c-zero))))))))
                                                (push (cons a cid) env)
                                                cid)))))
                              params args okinds))
                     (res-id (dxilspv-emit-plan-words m glsl ty-u32 ty-f32 ty-bool plan leaf-map)))
                (push (cons dst res-id) env)
                (setq last-res res-id last-kind rkind)))))
        (when last-res
          (let* ((store-val
                  (ecase last-kind
                    (:u32 last-res)
                    (:f32 (isa.spirv:spv-op m isa.spirv::OpBitcast ty-u32 :new last-res))
                    (:bool (let ((c-one (isa.spirv:spv-op m isa.spirv::OpConstant ty-u32 :new 1)))
                             (isa.spirv:spv-op m isa.spirv::OpSelect ty-u32 :new last-res c-one c-zero)))))
                 (out-idx (if (= ssbo-slot 0)
                              c-zero
                              (isa.spirv:spv-op m isa.spirv::OpConstant ty-u32 :new ssbo-slot)))
                 (out-ptr (isa.spirv:spv-op m isa.spirv::OpAccessChain ty-pu32 :new ssbo c-zero out-idx)))
            (isa.spirv:spv-op m isa.spirv::OpStore out-ptr store-val)))
        (isa.spirv:spv-op m isa.spirv::OpReturn)
        (isa.spirv:spv-op m isa.spirv::OpFunctionEnd)
        (let ((n (isa.spirv:spv-finish m out #x00010300)))
          (values out n)))))

  (defun print-dxilspv-tilings ()
    (let ((tilings (dxilspv-tilings)) (*print-pretty* nil))
      (dolist (x tilings)
        (destructuring-bind (op kind rkind okinds cost plan status) x
          (declare (ignore kind rkind okinds))
          (format t "~A -> ~S (cost ~S, ~A)~%" op (and plan (plan-ssa plan)) cost status)))
      (let* ((ints (remove :int tilings :key #'second :test-not #'eq))
             (flts (remove :float tilings :key #'second :test-not #'eq)))
        (format t "dxil->spv: ~D/~D int proved by SAT, ~D/~D float matched~%"
                (count :proved ints :key #'seventh) (length ints)
                (count :matched flts :key #'seventh) (length flts))))))
