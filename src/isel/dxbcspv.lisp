;;;; dxbcspv.lisp - DXBC -> SPIR-V: derived instruction selection and SPIR-V translation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Thin DXBC SM 5.0/5.1 -> SPIR-V pair over src/isel/dxbc.lisp & spv.lisp:
;;;;  1. Host tile sets built directly from DEFSPIRV via SPV-TILE.
;;;;  2. BURS COVER + generic structural/CEGIS synthesis (DXBC-SYNTH-STRUCTURED,
;;;;     DXBC-SYNTH-DERIVED) with zero hardcoded instruction recipes.
;;;;  3. Every integer covering is proved equal by CDCL SAT (DXBC-PROVE-EQ-SAT),
;;;;     including guarded udiv.q/udiv.r, 5-bit masked shifts, and ubfe/ibfe/bfi.
;;;;  4. DXBC->SPV-TRANSLATE emits a valid SPIR-V compute module.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(dxbcspv-int-ops dxbcspv-float-ops dxbcspv-spv-int-tiles dxbcspv-spv-float-tiles
            dxbcspv-match-int dxbcspv-match-float dxbcspv-tilings dxbcspv-prove-all
            dxbc->spv-translate print-dxbcspv-tilings)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun dxbcspv-int-ops ()
    "Scalar DXBC SM 5.0/5.1 integer operations supported on SPIR-V
     (excludes imul.hi/umul.hi which yield multi-result extended structs)."
    (remove-if (lambda (s) (member (first s) '("imul.hi" "umul.hi") :test #'string=))
               (dxbc-int-ops)))

  (defun dxbcspv-float-ops () (dxbc-float-ops))

  (defvar *dxbcspv-spv-int-tiles* nil)
  (defvar *dxbcspv-spv-float-tiles* nil)
  (defvar *dxbcspv-int-cache* (make-hash-table :test 'equal))
  (defvar *dxbcspv-float-cache* (make-hash-table :test 'equal))

  (defun dxbcspv-spv-int-tiles ()
    "SPIR-V scalar integer, bitfield, GLSL.std.450, and bool tiles derived from DEFSPIRV."
    (or *dxbcspv-spv-int-tiles*
        (setq *dxbcspv-spv-int-tiles*
              (remove nil
                      (append
                       (spv-scalar-int-tiles)
                       (list (spv-tile "OpCopyObject" :u32 '(:u32) :lanes 1)
                             (spv-tile "OpLogicalEqual" :bool '(:bool :bool) :lanes 1)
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

  (defun dxbcspv-spv-float-tiles (&optional (fenv '(:denorm :preserve :nan :preserve)))
    "SPIR-V scalar float, GLSL.std.450, and supporting bool/bitcast tiles."
    (or (cdr (assoc fenv *dxbcspv-spv-float-tiles* :test #'equal))
        (let ((tiles (remove nil
                             (append
                              (spv-scalar-float-tiles fenv)
                              (list (spv-tile "OpCopyObject" :f32 '(:f32) :fenv fenv :lanes 1)
                                    (spv-tile '(isa.spirv::glsl "NMin") :f32 '(:f32 :f32) :fenv fenv :lanes 1)
                                    (spv-tile '(isa.spirv::glsl "NMax") :f32 '(:f32 :f32) :fenv fenv :lanes 1)
                                    (spv-tile '(isa.spirv::glsl "Ceil") :f32 '(:f32) :fenv fenv :lanes 1)
                                    (spv-tile '(isa.spirv::glsl "Trunc") :f32 '(:f32) :fenv fenv :lanes 1)
                                    (spv-tile '(isa.spirv::glsl "RoundEven") :f32 '(:f32) :fenv fenv :lanes 1))
                              (remove-if-not (lambda (tl) (member (getf tl :op)
                                                                  '("OpIEqual" "OpINotEqual" "OpSelect" "OpNot"
                                                                    "OpBitwiseAnd" "OpBitwiseOr" "OpBitwiseXor"
                                                                    "OpLogicalNot" "OpLogicalAnd" "OpLogicalOr"
                                                                    "OpSNegate")
                                                                  :test #'equal))
                                             (spv-scalar-int-tiles))))))
          (push (cons fenv tiles) *dxbcspv-spv-float-tiles*)
          tiles)))

  (defun dxbcspv-plan-cost (plan)
    (if (eq (car plan) :leaf)
        0
        (+ (spv-scalar-tile-cost (second plan) (third plan))
           (reduce #'+ (mapcar #'dxbcspv-plan-cost (cddddr plan))))))

  (defun dxbcspv-match-int (op rkind okinds)
    "Match DXBC integer OP onto SPIR-V via COVER + structured CEGIS, proved by SAT."
    (let* ((key (list op rkind okinds))
           (hit (gethash key *dxbcspv-int-cache*)))
      (when hit (return-from dxbcspv-match-int (values (first hit) (second hit) (third hit))))
      (let* ((lam (isa.dxbc:dxbc-sem-lambda op (dxbc-lane-type rkind 1)
                                            :ops (mapcar (lambda (k) (dxbc-lane-type k 1)) okinds)))
             (flam (canon (let-inline lam)))
             (params (second flam))
             (fbody (car (last (cddr flam))))
             (fields (mapcar (lambda (p k) (cons p (if (eq k :bool) 1 32))) params okinds))
             (tiles (dxbcspv-spv-int-tiles))
             (host (list :tiles #'dxbcspv-spv-int-tiles :leaf-p #'spv-scalar-leaf-p
                         :cost #'spv-scalar-tile-cost :operand #'spv-operand-value))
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
              (dxbc-synth-structured
               lam rkind okinds tiles #'spv-scalar-tile-cost
               (lambda (cand db flds asm)
                 (dxbc-prove-eq-sat db (dxbc-eval-plan cand tiles) flds asm))
               :strict-types t)))
          (let ((status (if plan :proved :unmatched))
                (res-cost (or cost (and plan (dxbcspv-plan-cost plan)))))
            (setf (gethash key *dxbcspv-int-cache*) (list res-cost plan status))
            (values res-cost plan status))))))

  (defun dxbcspv-match-float (op rkind okinds &key (fenv '(:denorm :preserve :nan :preserve)))
    "Match DXBC float/comparison OP onto SPIR-V via COVER + sample-guided CEGIS."
    (let* ((key (list op rkind okinds fenv))
           (hit (gethash key *dxbcspv-float-cache*)))
      (when hit (return-from dxbcspv-match-float (values (first hit) (second hit) (third hit))))
      (multiple-value-bind (params def-body) (dxbc-float-body op rkind okinds fenv 1)
        (let* ((tiles (dxbcspv-spv-float-tiles fenv))
               (host (list :tiles (lambda () tiles) :leaf-p #'spv-float-leaf-p
                           :cost #'spv-scalar-tile-cost :operand #'spv-operand-value))
               (plan nil) (cost nil))
          (multiple-value-setq (cost plan)
            (with-isel-host (host)
              (cover (explicit-conditions def-body) rkind params (make-hash-table :test 'equal))))
          (unless plan
            (multiple-value-setq (cost plan)
              (dxbc-synth-derived def-body rkind params okinds nil tiles
                                  #'spv-scalar-tile-cost nil :float-p t :strict-types t)))
          (let ((status (if plan :matched :unmatched))
                (res-cost (or cost (and plan (dxbcspv-plan-cost plan)))))
            (setf (gethash key *dxbcspv-float-cache*) (list res-cost plan status))
            (values res-cost plan status))))))

  (defun dxbcspv-tilings ()
    (append
     (mapcar (lambda (spec)
               (destructuring-bind (op rkind okinds) spec
                 (multiple-value-bind (cost plan status) (dxbcspv-match-int op rkind okinds)
                   (list op :int rkind okinds cost plan status))))
             (dxbcspv-int-ops))
     (mapcar (lambda (spec)
               (destructuring-bind (op rkind okinds) spec
                 (multiple-value-bind (cost plan status) (dxbcspv-match-float op rkind okinds)
                   (list op :float rkind okinds cost plan status))))
             (dxbcspv-float-ops))))

  (defun dxbcspv-prove-all ()
    (let* ((results (mapcar (lambda (spec)
                              (destructuring-bind (op rkind okinds) spec
                                (multiple-value-bind (cost plan status) (dxbcspv-match-int op rkind okinds)
                                  (list op cost plan status))))
                            (dxbcspv-int-ops)))
           (proved (count :proved results :key #'fourth)))
      (values proved (length results) results)))

  (defun dxbcspv-emit-plan-words (m glsl ty-u32 ty-f32 ty-bool plan leaf-map &optional (expected-kind :u32))
    "Emit SPIR-V instructions for PLAN into spv-module M; return result SSA id."
    (if (eq (car plan) :leaf)
        (let ((v (second plan)))
          (cond
            ((integerp v)
             (ecase expected-kind
               (:f32 (isa.spirv:spv-op m isa.spirv::OpConstant ty-f32 :new (ldb (byte 32 0) v)))
               (:u32 (isa.spirv:spv-op m isa.spirv::OpConstant ty-u32 :new (ldb (byte 32 0) v)))
               (:bool (if (= v 0)
                          (isa.spirv:spv-op m isa.spirv::OpConstantFalse ty-bool :new)
                          (isa.spirv:spv-op m isa.spirv::OpConstantTrue ty-bool :new)))))
            ((cdr (assoc v leaf-map :test #'equal)))
            (t (error "DXBCSPV-EMIT-PLAN-WORDS: unbound leaf ~S" v))))
        (let* ((op (second plan))
               (rkind (third plan))
               (okinds (fourth plan))
               (rty (ecase rkind (:u32 ty-u32) (:f32 ty-f32) (:bool ty-bool)))
               (arg-ids (mapcar (lambda (sub ok)
                                  (dxbcspv-emit-plan-words m glsl ty-u32 ty-f32 ty-bool sub leaf-map ok))
                                (cddddr plan) okinds)))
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

  (defun dxbc->spv-translate (ops)
    "Translate a list of DXBC SM 5.0/5.1 SSA operations OPS into a SPIR-V
     compute module word array. Each entry in OPS is
     (dst-name dxbc-op rkind okinds (arg ...)). Returns (values word-array word-count)."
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
                                          (dxbcspv-match-float op rkind okinds)
                                          (dxbcspv-match-int op rkind okinds)))))
              (unless plan
                (error "DXBC->SPV-TRANSLATE: no SPIR-V plan for DXBC op ~S" op))
              (let* ((rtype (dxbc-lane-type rkind 1))
                     (dxbc-ops (mapcar (lambda (k) (dxbc-lane-type k 1)) okinds))
                     (lam (isa.dxbc:dxbc-sem-lambda op rtype :ops dxbc-ops))
                     (params (second lam))
                     (leaf-map
                      (mapcar (lambda (p a k)
                                (let ((existing (cdr (assoc a env :test #'equal))))
                                  (cons p (or existing
                                              (let ((cid (ecase k
                                                           (:u32 (isa.spirv:spv-op m isa.spirv::OpConstant ty-u32 :new (if (integerp a) (ldb (byte 32 0) a) 0)))
                                                           (:f32 (isa.spirv:spv-op m isa.spirv::OpConstant ty-f32 :new (if (integerp a) (ldb (byte 32 0) a) 0))))))
                                                (push (cons a cid) env)
                                                cid)))))
                              params args okinds))
                     (res-id (dxbcspv-emit-plan-words m glsl ty-u32 ty-f32 ty-bool plan leaf-map)))
                (push (cons dst res-id) env)))))
        (isa.spirv:spv-op m isa.spirv::OpReturn)
        (isa.spirv:spv-op m isa.spirv::OpFunctionEnd)
        (let ((n (isa.spirv:spv-finish m out #x00010300)))
          (values out n)))))

  (defun print-dxbcspv-tilings ()
    (let ((tilings (dxbcspv-tilings)) (*print-pretty* nil))
      (dolist (x tilings)
        (destructuring-bind (op kind rkind okinds cost plan status) x
          (declare (ignore kind rkind okinds))
          (format t "~A -> ~S (cost ~S, ~A)~%" op (and plan (plan-ssa plan)) cost status)))
      (let* ((ints (remove :int tilings :key #'second :test-not #'eq))
             (flts (remove :float tilings :key #'second :test-not #'eq)))
        (format t "dxbc->spv: ~D/~D int proved by SAT, ~D/~D float matched~%"
                (count :proved ints :key #'seventh) (length ints)
                (count :matched flts :key #'seventh) (length flts))))))
