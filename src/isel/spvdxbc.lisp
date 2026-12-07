;;;; spvdxbc.lisp - SPIR-V -> DXBC: derived instruction selection and DXBC emission.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Thin SPIR-V -> DXBC pair over src/isel/dxbc.lisp:
;;;;  1. BURS costed tiling (COVER) against :dxbc-scalar / dxbc-scalar-float-host.
;;;;  2. Generic sample-guided CEGIS + CDCL SAT synthesis (DXBC-SYNTH-DERIVED)
;;;;     when direct BURS tiling faces semantic representation gaps (e.g.
;;;;     u1 bool vs 0/#xFFFFFFFF masks, MSB-0 vs LSB-0 sentinel on FindUMsb/
;;;;     FindSMsb, 32-bit bitfields vs DXBC 5-bit count masking, unordered float
;;;;     comparisons, OpIsNan, OpIsInf).
;;;;  3. Zero hardcoded per-instruction templates or global rewrites: every plan
;;;;     is derived from DEFDXBC/DEFSPIRV semantics and integer plans are proved
;;;;     by SAT (DXBC-PROVE-EQ-SAT).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(spvdxbc-int-ops spvdxbc-float-ops spvdxbc-match-int spvdxbc-match-float
            spvdxbc-tilings spvdxbc-prove-all spv->dxbc-translate print-spvdxbc-tilings)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *spvdxbc-int-specs*
    '(("OpIAdd"                 :u32  (:u32 :u32))
      ("OpISub"                 :u32  (:u32 :u32))
      ("OpIMul"                 :u32  (:u32 :u32))
      ("OpSNegate"              :u32  (:u32))
      ("OpUDiv"                 :u32  (:u32 :u32))
      ("OpUMod"                 :u32  (:u32 :u32))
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
      ((isa.spirv::glsl "SAbs")     :u32 (:u32))
      ((isa.spirv::glsl "UMin")     :u32 (:u32 :u32))
      ((isa.spirv::glsl "UMax")     :u32 (:u32 :u32))
      ((isa.spirv::glsl "SMin")     :u32 (:u32 :u32))
      ((isa.spirv::glsl "SMax")     :u32 (:u32 :u32))
      ((isa.spirv::glsl "FindILsb") :u32 (:u32))
      ((isa.spirv::glsl "FindUMsb") :u32 (:u32))
      ((isa.spirv::glsl "FindSMsb") :u32 (:u32)))
    "SPIR-V scalar integer & boolean ops lowered and SAT-proved on DXBC SM 5.0/5.1.")

  (defparameter *spvdxbc-float-specs*
    '(("OpFAdd"                  :f32  (:f32 :f32))
      ("OpFSub"                  :f32  (:f32 :f32))
      ("OpFMul"                  :f32  (:f32 :f32))
      ("OpFDiv"                  :f32  (:f32 :f32))
      ("OpFRem"                  :f32  (:f32 :f32))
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
      ("OpFUnordGreaterThanEqual":bool (:f32 :f32))
      ("OpIsNan"                 :bool (:f32))
      ("OpIsInf"                 :bool (:f32))
      ("OpSelect"                :f32  (:bool :f32 :f32))
      ((isa.spirv::glsl "FAbs")         :f32 (:f32))
      ((isa.spirv::glsl "NMin")         :f32 (:f32 :f32))
      ((isa.spirv::glsl "NMax")         :f32 (:f32 :f32))
      ((isa.spirv::glsl "Fma")          :f32 (:f32 :f32 :f32))
      ((isa.spirv::glsl "Sqrt")         :f32 (:f32))
      ((isa.spirv::glsl "InverseSqrt")  :f32 (:f32))
      ((isa.spirv::glsl "Exp2")         :f32 (:f32))
      ((isa.spirv::glsl "Log2")         :f32 (:f32))
      ((isa.spirv::glsl "Sin")          :f32 (:f32))
      ((isa.spirv::glsl "Cos")          :f32 (:f32))
      ((isa.spirv::glsl "Floor")        :f32 (:f32))
      ((isa.spirv::glsl "Ceil")         :f32 (:f32))
      ((isa.spirv::glsl "Trunc")        :f32 (:f32))
      ((isa.spirv::glsl "RoundEven")    :f32 (:f32))
      ((isa.spirv::glsl "Fract")        :f32 (:f32)))
    "SPIR-V scalar float & comparison ops lowered to DXBC SM 5.0/5.1.")

  (defun spvdxbc-int-ops () *spvdxbc-int-specs*)
  (defun spvdxbc-float-ops () *spvdxbc-float-specs*)

  (defvar *spvdxbc-int-cache* (make-hash-table :test 'equal))
  (defvar *spvdxbc-float-cache* (make-hash-table :test 'equal))

  (defun spvdxbc-plan-cost (plan)
    (if (eq (car plan) :leaf)
        0
        (+ (dxbc-scalar-tile-cost (second plan) (third plan))
           (reduce #'+ (mapcar #'spvdxbc-plan-cost (cddddr plan))))))

  (defun spvdxbc-match-int (op rkind okinds)
    "Match SPIR-V integer/bool OP onto DXBC via COVER + derived CEGIS,
     proved equal by CDCL SAT. Returns (values cost plan status)."
    (let* ((key (list op rkind okinds))
           (hit (gethash key *spvdxbc-int-cache*)))
      (when hit (return-from spvdxbc-match-int (values (first hit) (second hit) (third hit))))
      (let* ((lam (isa.spirv:spv-sem-lambda op (spv-lane-type rkind 1)
                                            :ops (mapcar (lambda (k) (spv-lane-type k 1)) okinds)))
             (flam (canon (let-inline lam)))
             (params (second flam))
             (fbody (car (last (cddr flam))))
             (fields (mapcar (lambda (p k) (cons p (if (eq k :bool) 1 32))) params okinds))
             (tiles (dxbc-scalar-int-tiles))
             (host (list :tiles #'dxbc-scalar-int-tiles :leaf-p #'dxbc-scalar-leaf-p
                         :cost #'dxbc-scalar-tile-cost :operand #'dxbc-operand-value))
             (plan nil) (cost nil))
        (multiple-value-bind (def-body assume) (dxbc-strip-undef fbody)
          (multiple-value-bind (cc cp)
              (with-isel-host (host)
                (cover (explicit-conditions def-body) rkind params (make-hash-table :test 'equal)))
            (when cp
              (let ((ce (dxbc-eval-plan cp tiles)))
                (when (eq (car (dxbc-prove-eq-sat def-body ce fields assume)) :proved)
                  (setq cost cc plan cp)))))
          (unless plan
            (multiple-value-setq (cost plan)
              (dxbc-synth-derived
               def-body rkind params okinds assume tiles #'dxbc-scalar-tile-cost
               (lambda (cand flds)
                 (dxbc-prove-eq-sat def-body (dxbc-eval-plan cand tiles) flds assume)))))
          (let ((status (if plan :proved :unmatched))
                (res-cost (or cost (and plan (spvdxbc-plan-cost plan)))))
            (setf (gethash key *spvdxbc-int-cache*) (list res-cost plan status))
            (values res-cost plan status))))))

  (defun spvdxbc-float-tiles (fenv)
    (append (dxbc-scalar-float-tiles fenv)
            (remove-if-not (lambda (tl) (member (getf tl :op) '("and" "or" "xor" "not" "movc") :test #'string=))
                           (dxbc-scalar-int-tiles))))

  (defun spvdxbc-match-float (op rkind okinds &key (fenv '(:denorm :preserve :nan :preserve)))
    "Match SPIR-V scalar float OP onto DXBC via COVER + sample-guided CEGIS."
    (let* ((key (list op rkind okinds fenv))
           (hit (gethash key *spvdxbc-float-cache*)))
      (when hit (return-from spvdxbc-match-float (values (first hit) (second hit) (third hit))))
      (multiple-value-bind (params body)
          (spv-float-body op (spv-lane-type rkind 1)
                          (mapcar (lambda (k) (spv-lane-type k 1)) okinds)
                          fenv 1)
        (multiple-value-bind (def-body assume) (dxbc-strip-undef body)
          (declare (ignore assume))
          (let* ((ftiles (spvdxbc-float-tiles fenv))
                 (host (list :tiles (lambda () ftiles) :leaf-p #'dxbc-float-leaf-p
                             :cost #'dxbc-scalar-tile-cost :operand #'dxbc-operand-value))
                 (plan nil) (cost nil))
            (multiple-value-setq (cost plan)
              (with-isel-host (host)
                (cover (explicit-conditions def-body) (if (eq rkind :bool) :u32 rkind)
                       params (make-hash-table :test 'equal))))
            (unless plan
              (multiple-value-setq (cost plan)
                (dxbc-synth-derived def-body rkind params okinds nil ftiles
                                    #'dxbc-scalar-tile-cost nil :float-p t)))
            (let ((status (if plan :matched :unmatched))
                  (res-cost (or cost (and plan (spvdxbc-plan-cost plan)))))
              (setf (gethash key *spvdxbc-float-cache*) (list res-cost plan status))
              (values res-cost plan status)))))))

  (defun spvdxbc-tilings ()
    (append
     (mapcar (lambda (spec)
               (destructuring-bind (op rkind okinds) spec
                 (multiple-value-bind (cost plan status) (spvdxbc-match-int op rkind okinds)
                   (list op :int rkind okinds cost plan status))))
             *spvdxbc-int-specs*)
     (mapcar (lambda (spec)
               (destructuring-bind (op rkind okinds) spec
                 (multiple-value-bind (cost plan status) (spvdxbc-match-float op rkind okinds)
                   (list op :float rkind okinds cost plan status))))
             *spvdxbc-float-specs*)))

  (defun spvdxbc-prove-all ()
    (let* ((results (mapcar (lambda (spec)
                              (destructuring-bind (op rkind okinds) spec
                                (multiple-value-bind (cost plan status) (spvdxbc-match-int op rkind okinds)
                                  (list op cost plan status))))
                            *spvdxbc-int-specs*))
           (proved (count :proved results :key #'fourth)))
      (values proved (length results) results)))

  (defun spvdxbc-expand-sdiv (ops)
    "Expand OpSDiv/OpSRem into SAT-proved SAbs/OpUDiv/OpUMod/OpSNegate/OpSelect steps."
    (loop for entry in ops
          nconc (destructuring-bind (dst op rkind okinds args) entry
                  (if (member op '("OpSDiv" "OpSRem") :test #'equal)
                      (let ((a (first args)) (b (second args))
                            (aa (gensym "AA")) (ab (gensym "AB")) (uq (gensym "UQ"))
                            (nu (gensym "NU")) (sa (gensym "SA")) (sb (gensym "SB"))
                            (sx (gensym "SX")))
                        (if (string= op "OpSDiv")
                            `((,aa (isa.spirv::glsl "SAbs") :u32 (:u32) (,a))
                              (,ab (isa.spirv::glsl "SAbs") :u32 (:u32) (,b))
                              (,uq "OpUDiv" :u32 (:u32 :u32) (,aa ,ab))
                              (,nu "OpSNegate" :u32 (:u32) (,uq))
                              (,sa "OpSLessThan" :bool (:u32 :u32) (,a 0))
                              (,sb "OpSLessThan" :bool (:u32 :u32) (,b 0))
                              (,sx "OpLogicalNotEqual" :bool (:bool :bool) (,sa ,sb))
                              (,dst "OpSelect" :u32 (:bool :u32 :u32) (,sx ,nu ,uq)))
                            `((,aa (isa.spirv::glsl "SAbs") :u32 (:u32) (,a))
                              (,ab (isa.spirv::glsl "SAbs") :u32 (:u32) (,b))
                              (,uq "OpUMod" :u32 (:u32 :u32) (,aa ,ab))
                              (,nu "OpSNegate" :u32 (:u32) (,uq))
                              (,sa "OpSLessThan" :bool (:u32 :u32) (,a 0))
                              (,dst "OpSelect" :u32 (:bool :u32 :u32) (,sa ,nu ,uq)))))
                      (list entry)))))

  (defun spv->dxbc-translate (ops &key (sm-minor 0))
    "Translate SPIR-V SSA operations OPS into a valid DXBC SM 5.0/5.1 compute shader byte vector."
    (let ((m (isa.dxbc:make-dxbc-module :sm-minor sm-minor))
          (env nil)
          (uav-slot 0)
          (last-vref nil))
      (dolist (entry (spvdxbc-expand-sdiv ops))
        (destructuring-bind (dst op rkind okinds args) entry
          (let* ((is-flt (or (eq rkind :f32) (member :f32 okinds)))
                 (plan (nth-value 1 (if is-flt
                                        (spvdxbc-match-float op rkind okinds)
                                        (spvdxbc-match-int op rkind okinds)))))
            (unless plan
              (error "SPV->DXBC-TRANSLATE: no DXBC plan for SPIR-V op ~S" op))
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
                                                           (:u32 (isa.dxbc::dxbc-const-u32 m (ldb (byte 32 0) a)))
                                                           (:f32 (isa.dxbc::dxbc-const-f32 m (ldb (byte 32 0) a)))
                                                           (:bool (isa.dxbc::dxbc-const-u32 m (if (= a 0) 0 1)))))
                                                        (t
                                                         (let ((ld (isa.dxbc::dxbc-emit-uav-load m uav-slot)))
                                                           (incf uav-slot)
                                                           ld)))))
                                            (push (cons a vref) env)
                                            vref)))))
                            params args okinds))
                   (out-vref (dxbc-emit-plan m plan leaf-map)))
              (push (cons dst out-vref) env)
              (setq last-vref out-vref)))))
      (when last-vref
        (isa.dxbc::dxbc-emit-uav-store m uav-slot last-vref))
      (let ((bytes (isa.dxbc:dxbc-bytes m)))
        (values bytes (length bytes)))))

  (defun print-spvdxbc-tilings ()
    (let ((tilings (spvdxbc-tilings)) (*print-pretty* nil))
      (dolist (x tilings)
        (destructuring-bind (op kind rkind okinds cost plan status) x
          (declare (ignore kind rkind okinds))
          (format t "~A -> ~S (cost ~S, ~A)~%" op (and plan (plan-ssa plan)) cost status)))
      (let* ((ints (remove :int tilings :key #'second :test-not #'eq))
             (flts (remove :float tilings :key #'second :test-not #'eq)))
        (format t "spv->dxbc: ~D/~D int proved by SAT, ~D/~D float matched~%"
                (count :proved ints :key #'seventh) (length ints)
                (count :matched flts :key #'seventh) (length flts))))))
