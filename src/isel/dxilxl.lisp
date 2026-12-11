;;;; dxilxl.lisp - generated run-time translator of a shader ISA onto DXIL bitcode: fetch, decode, plans, guards, module.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isel/spvxl.lisp over src/isel/gpuxl.lisp and
;;;; src/isa/dxil/emit.lisp: builds a static-Lisp run-time translator
;;;; (DEFINE-DXIL-TRANSLATOR) from a guest ISA's description and DXIL host
;;;; tables (:dxil-gpu, *dxil-gpu-float-hosts*), producing valid DXBC+DXIL
;;;; Shader Model 6.0 containers (compute harness or VS/PS graphics stages).

(in-package :isel)

(defconstant +dxilxl-why-encoding+ +gpuxl-why-encoding+)
(defconstant +dxilxl-why-plan+ +gpuxl-why-plan+)
(defconstant +dxilxl-why-flow+ +gpuxl-why-flow+)
(defconstant +dxilxl-why-end+ +gpuxl-why-end+)
(defconstant +dxilxl-why-memory+ +gpuxl-why-memory+)
(defconstant +dxilxl-why-range+ +gpuxl-why-range+)
(defconstant +dxilxl-why-open+ +gpuxl-why-open+)
(defconstant +dxilxl-why-file+ +gpuxl-why-file+)
(defconstant +dxilxl-why-float+ +gpuxl-why-float+)
(defconstant +dxilxl-why-interface+ +gpuxl-why-interface+)
(defconstant +dxilxl-why-texture+ +gpuxl-why-texture+)
(defconstant +dxilxl-why-trap+ +gpuxl-why-trap+)
(defconstant +dxilxl-why-crs+ +gpuxl-why-crs+)
(defconstant +dxilxl-why-brx+ +gpuxl-why-brx+)
(defconstant +dxilxl-why-room+ +gpuxl-why-room+)
(defconstant +dxilxl-why-unlisted+ +gpuxl-why-unlisted+)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-dxil-translator))

  (defun dxilxl-ty-id (kind)
    (ecase kind
      (:u32 'isa.dxil:+ty-i32+)
      (:f32 'isa.dxil:+ty-f32+)
      (:bool 'isa.dxil:+ty-i1+)))

  (defun dxilxl-body-mentions-p (form package names)
    "True when FORM or any expanded macro from PACKAGE references a symbol in NAMES."
    (cond ((atom form) nil)
          ((eq (car form) 'quote) nil)
          ((and (symbolp (car form)) (member (symbol-name (car form)) names :test #'string=)) t)
          ((and (symbolp (car form)) (eq (symbol-package (car form)) package) (macro-function (car form)))
           (dxilxl-body-mentions-p (macroexpand-1 form) package names))
          (t (loop for f on form thereis (dxilxl-body-mentions-p (car f) package names)))))

  (defun dxilxl-float-insn-p (form package)
    (dxilxl-body-mentions-p form package
                            '("FADD" "FSUB" "FMUL" "FFMA" "FDIV" "FSQRT" "FAPPROX" "FCVT" "INT-TO-F"
                              "FCVT-TO-INT" "FROUND-INT" "FLT" "FLE" "FEQ" "FUNORD" "FMIN" "FMAX")))

  (defun dxilxl-relaxed-p (form package)
    (dxilxl-body-mentions-p form package '("FAPPROX" "CANON" "FNEG")))

  (defun dxilxl-float-op-p (key)
    "True when operation KEY computes with or produces a float."
    (destructuring-bind (op kind nargs) key
      (declare (ignore nargs))
      (or (eq kind :f32)
          (and (consp op) (eq (car op) :tex) (not (eq (second op) :query)))
          (and (stringp op)
               (or (and (> (length op) 1) (char-equal (char op 0) #\f))
                   (member op '("sqrt" "rsqrt" "exp" "log" "sin" "cos" "isnan" "isinf"
                                "bitcast" "sitofp" "uitofp")
                           :test #'string-equal))))))

  (defun dxilxl-leaf-form (name x kind arrays)
    "Form producing SSA value reference for matcher leaf X of KIND."
    (flet ((s (suffix) (gpuxl-sym name suffix)))
      (cond ((eq kind :handle)
             (cond ((and (consp x) (eq (car x) :rf) (gpuxl-io-file-p (second x) :handles))
                    `(,(s "HANDLE-UNIT") x (wrap 32 ,(third x))))
                   ((and (consp x) (eq (car x) :reg))
                    `(,(s "HANDLE-REG-UNIT") x (wrap 32 ,(second x))))
                   (t `(,(s "FAIL") x ,+dxilxl-why-texture+))))
            ((and (eq kind :f32) (integerp x))
             `(progn (setf (,(s "FLOATS") x) 1)
                     (,(s "CONST-F32") x ,(ldb (byte 32 0) x))))
            ((eq kind :f32)
             `(progn (setf (,(s "FLOATS") x) 1)
                     (,(s "BITCAST") x isa.dxil:+ty-f32+ ,(dxilxl-leaf-form name x :u32 arrays))))
            ((integerp x)
             (if (eq kind :bool)
                 `(,(s "CONST-I1") x ,(if (= x 0) 0 1))
                 `(,(s "CONST-I32") x ,(ldb (byte 32 0) x))))
            ((and (consp x) (eq (car x) :reg)) `(,(s "GPR-LOAD") x (wrap 32 ,(second x))))
            ((and (consp x) (eq (car x) :slot) (not (gpuxl-slot-p (second x))))
             `(,(s "FAIL") x ,(if (string= (symbol-name (second x)) "NPC") +dxilxl-why-flow+ +dxilxl-why-end+)))
            ((and (consp x) (eq (car x) :slot)) `(,(s "SLOT-LOAD") x ,(gpuxl-slot-index name (second x))))
            ((and (consp x) (eq (car x) :rf) (cddr x) (gpuxl-io-file-p (second x) :in)
                  (not (mentions-p (third x) '(:reg :rf :slot))))
             `(,(s "IN-LOAD") x (wrap 32 ,(third x))))
            ((and (consp x) (eq (car x) :rf) (cddr x) (gpuxl-ufile-entry (second x))
                  (not (mentions-p (third x) '(:reg :rf :slot))))
             `(,(s "UF-LOAD") x ,(gpuxl-ufile-index (second x)) (wrap 32 ,(third x))))
            ((and (consp x) (eq (car x) :rf) (cddr x) (gpuxl-io-file-p (second x) :out)
                  (not (mentions-p (third x) '(:reg :rf :slot))))
             `(,(s "OUT-LOAD") x (wrap 32 ,(third x))))
            ((and (consp x) (eq (car x) :rf)) `(,(s "FAIL") x ,+dxilxl-why-file+))
            ((gpuxl-array-word-p x)
             (let ((k (position (second x) arrays :key #'car)))
               (unless k (error "define-dxil-translator ~S: undeclared array ~S" name (second x)))
               `(,(s "ARRAY-LOAD") x ,k (wrap 32 ,(third x)))))
            ((eq kind :bool) `(,(s "CONST-I1") x (if (= ,x 0) 0 1)))
            (t `(,(s "CONST-I32") x (wrap 32 ,x))))))

  (defun dxilxl-op-form (name key any-nan-envs)
    "Macroexpand-time static-Lisp emission form for step operation KEY (op kind nargs)."
    (destructuring-bind (op kind nargs) key
      (declare (ignore nargs))
      (cond
        ((and (consp op) (eq (car op) :window))
         (if (string-equal (third op) "bufferload")
             `(,(gpuxl-sym name "WINDOW-LOAD") x a)
             `(,(gpuxl-sym name "WINDOW-STORE") x a b)))
        ((and (consp op) (eq (car op) :array))
         (let ((k (position (second op) *gpuxl-arrays* :key #'car)))
           (unless k (error "define-dxil-translator ~S: undeclared array ~S" name (second op)))
           `(,(gpuxl-sym name "ARRAY-AT") x ,k a)))
        ((and (consp op) (eq (car op) :tex))
         (destructuring-bind (what dim mode flags k) (cdr op)
           `(,(gpuxl-sym name "TEX") x ,(ecase what (:sample 0) (:fetch 1) (:gather 2) (:query 3))
             ,dim ,mode ,flags ,k
             ,@(subseq '(a b c d e f) 0 nargs) ,@(make-list (- 6 nargs) :initial-element 0))))
        (t
         (let* ((inst (isa.dxil:dxil-find-inst op))
                (ikind (isa.dxil::dxili-kind inst))
                (code (isa.dxil::dxili-code inst))
                (ty-id (dxilxl-ty-id kind)))
           (ecase ikind
             (:binop  `(isa.dxil:dxil-emit-binop m ,code ,ty-id a b))
             ((:icmp :fcmp) `(isa.dxil:dxil-emit-cmp2 m ,code isa.dxil:+ty-i1+ a b))
             (:select `(isa.dxil:dxil-emit-select m ,ty-id a b c))
             (:cast   `(isa.dxil:dxil-emit-cast m ,code ,ty-id a))
             (:dxop-unary
              (if (eq kind :f32)
                  `(isa.dxil:dxil-emit-dxop1 m isa.dxil::+dfn-unary-f32+ isa.dxil::+ty-fn-u1f+ ,code a)
                  `(isa.dxil:dxil-emit-dxop1 m isa.dxil::+dfn-unary-i32+ isa.dxil::+ty-fn-u1i+ ,code a)))
             (:dxop-unarybits
              `(isa.dxil:dxil-emit-dxop1 m isa.dxil::+dfn-unarybits-i32+ isa.dxil::+ty-fn-u1i+ ,code a))
             (:dxop-special
              `(isa.dxil:dxil-emit-dxop1 m isa.dxil::+dfn-special-f32+ isa.dxil::+ty-fn-spf+ ,code a))
             (:dxop-binary
              (if (eq kind :f32)
                  `(isa.dxil::dxil-emit-dxop2 m isa.dxil::+dfn-binary-f32+ isa.dxil::+ty-fn-b2f+ ,code a b)
                  `(isa.dxil::dxil-emit-dxop2 m isa.dxil::+dfn-binary-i32+ isa.dxil::+ty-fn-b2i+ ,code a b)))
             (:dxop-tertiary
              ;; DXIL dx.op.fma (47) only overloads double (f64); on f32 only FMad (46) is valid
              ;; and is permitted under :any-nan hosts; exact hosts refuse.
              (cond ((and (eq kind :f32) (= code isa.dxil::+dxop-fma+))
                     (if any-nan-envs
                         `(if (or ,@(mapcar (lambda (e) `(= (,(gpuxl-sym name "ENV") x) ,e)) any-nan-envs))
                              (isa.dxil::dxil-emit-dxop3 m isa.dxil::+dfn-tertiary-f32+ isa.dxil::+ty-fn-t3f+
                                                          isa.dxil::+dxop-fmad+ a b c)
                              (progn (,(gpuxl-sym name "FAIL") x ,+dxilxl-why-float+) 0))
                         `(progn (,(gpuxl-sym name "FAIL") x ,+dxilxl-why-float+) 0)))
                    ((eq kind :f32)
                     `(isa.dxil::dxil-emit-dxop3 m isa.dxil::+dfn-tertiary-f32+ isa.dxil::+ty-fn-t3f+ ,code a b c))
                    (t `(isa.dxil::dxil-emit-dxop3 m isa.dxil::+dfn-tertiary-i32+ isa.dxil::+ty-fn-t3i+ ,code a b c))))
             (:dxop-quaternary
              `(isa.dxil::dxil-emit-dxop4 m isa.dxil::+dfn-quaternary-i32+ isa.dxil::+ty-fn-q4i+ ,code a b c d))))))))

  (defun dxilxl-emitter ()
    "GPUXL emitter hooks for DXIL bitcode emission."
    (list :leaf-form #'dxilxl-leaf-form
          :bind (lambda (name) `((m (,(gpuxl-sym name "M") x))))
          :declare '((type isa.dxil:dxil-module m))
          :bound '(m)
          :begin (lambda (name) `((setf (,(gpuxl-sym name "TEX-ID") x) 0)))))

  (defun dxilxl-array-banks (decl)
    "Number of constant banks exposed for dynamic indexing on array DECL (default 4, max 18)."
    (let ((n (or (getf (cdr decl) :banks) 4)))
      (and (integerp n) (<= 1 n 18) n)))

  (defun dxilxl-array-cost (decl)
    (if (dxilxl-array-banks decl) 4 1000000))

  (defun dxilxl-entries (hosts)
    "Resolve HOSTS into (name table fenv policy) tuples."
    (or (loop for h in hosts
              for table = (isel-host h)
              for fenv = (or (getf table :fenv)
                             (when (member h '(:dxil-float-flush :dxil-float-flush-any))
                               '(:denorm :flush :nan :preserve)))
              for policy = (or (getf table :policy)
                               (if (member h '(:dxil-float-any :dxil-float-flush-any)) :any-nan :exact))
              collect (list h table fenv policy))
        (list (list :dxil-gpu (isel-host :dxil-gpu) nil :exact))))

  (defun dxilxl-sig-setup-form (name in-count out-count)
    "Generate static-Lisp helper registering DXIL VS/PS signatures and viewId state from IFACE."
    (declare (ignore in-count out-count))
    (flet ((s (suffix) (gpuxl-sym name suffix)))
      `(defun ,(s "SETUP-GFX-SIGS") (x)
         (declare (type ,(s "XL") x))
         (let ((m (,(s "M") x))
               (f (,(s "IFACE") x))
               (in-reg 0) (out-reg 0) (in-scalars 0) (out-scalars 0))
           (declare (type isa.dxil:dxil-module m) (type shade-iface f)
                    (type u32 in-reg out-reg in-scalars out-scalars))
           (dotimes (slot 32)
             (setf (aref (,(s "SIG-IN") x) slot) #xFFFFFFFF
                   (aref (,(s "SIG-OUT") x) slot) #xFFFFFFFF)
             (let ((k (aref (sif-in-kind f) slot)))
               (declare (type u8 k))
               (unless (= k (gfx-code shade-slot none))
                 (let ((idx (aref (sif-in-index f) slot))
                       (interp (aref (sif-in-interp f) slot)))
                   (declare (type u8 idx interp))
                   (cond ((= k (gfx-code shade-slot frag-coord))
                          (setf (aref (,(s "SIG-IN") x) slot)
                                (isa.dxil:dxil-add-sig-in m isa.dxil:+dxil-sem-sv-position+ 0 1 4 in-reg #x0F 0)))
                         (t
                          (let ((inp (if (= (,(s "STAGE") x) (gfx-code shade-stage vertex))
                                         0
                                         (if (= interp (gfx-code shade-interp flat)) 1 2))))
                            (setf (aref (,(s "SIG-IN") x) slot)
                                  (isa.dxil:dxil-add-sig-in m isa.dxil:+dxil-sem-texcoord+ idx 0 inp in-reg #x0F #x0F)))))
                   (setq in-reg (+ in-reg 1) in-scalars (+ in-scalars 4))))))
           (dotimes (slot 32)
             (let ((k (aref (sif-out-kind f) slot)))
               (declare (type u8 k))
               (unless (= k (gfx-code shade-slot none))
                 (let ((idx (aref (sif-out-index f) slot)))
                   (declare (type u8 idx))
                   (cond ((= k (gfx-code shade-slot position))
                          (setf (aref (,(s "SIG-OUT") x) slot)
                                (isa.dxil:dxil-add-sig-out m isa.dxil:+dxil-sem-sv-position+ 0 1 4 out-reg #x0F #x0F)))
                         ((= k (gfx-code shade-slot color))
                          (setf (aref (,(s "SIG-OUT") x) slot)
                                (isa.dxil:dxil-add-sig-out m isa.dxil:+dxil-sem-sv-target+ idx 64 0 out-reg #x0F #x0F)))
                         (t
                          (let ((sem (if (= (,(s "STAGE") x) (gfx-code shade-stage vertex))
                                         isa.dxil:+dxil-sem-texcoord+
                                         isa.dxil:+dxil-sem-sv-target+))
                                (sv (if (= (,(s "STAGE") x) (gfx-code shade-stage vertex)) 0 64))
                                (inp (if (= (,(s "STAGE") x) (gfx-code shade-stage vertex)) 2 0)))
                            (setf (aref (,(s "SIG-OUT") x) slot)
                                  (isa.dxil:dxil-add-sig-out m sem idx sv inp out-reg #x0F #x0F)))))
                   (setq out-reg (+ out-reg 1) out-scalars (+ out-scalars 4))))))
           (when (> in-scalars 0)
             (let* ((out-words (max 1 (ash (+ out-scalars 31) -5)))
                    (nwords (min (- isa.dxil::+dxil-max-viewid+ 2) (* in-scalars out-words)))
                    (vv (isa.dxil:dxm-viewid-vals m)))
               (declare (type u32 out-words nwords))
               (dotimes (k in-scalars)
                 (let ((base (+ 2 (* k out-words))))
                   (dotimes (w out-words)
                     (let* ((left (if (> out-scalars (* w 32)) (- out-scalars (* w 32)) 0))
                            (bits (min 32 left))
                            (wmask (cond ((= bits 0) 0)
                                         ((= bits 32) #xFFFFFFFF)
                                         (t (- (ash 1 bits) 1)))))
                       (when (< (+ base w) isa.dxil::+dxil-max-viewid+)
                         (setf (aref vv (+ base w)) wmask))))))
               (isa.dxil:dxil-set-viewid-arr m in-scalars out-scalars nwords)))
           nil))))

  (defmacro define-dxil-translator (name &key isa (host :dxil-gpu) hosts names decode guard skip arrays io
                                              track-handle (code-words 4096) (uniform-range 8256) (combine 1))
    "Define a static-Lisp run-time translator NAME from guest ISA onto DXIL bitcode."
    (let* ((combine (if (and combine (symbolp combine)) (symbol-value combine) combine))
           (entries (dxilxl-entries (or hosts (list host))))
           (host-table (second (first entries)))
           (all-tilings (mapcar (lambda (e)
                                  (guest-search isa (gpuxl-array-host (second e) arrays #'dxilxl-array-cost)
                                                :names names :combine combine))
                                entries))
           (gfile (gpuxl-gpr-file isa))
           (gcount (core::rf-count gfile))
           (gzero (core::rf-zero gfile))
           (end (gpuxl-end-slot isa))
           (*gpuxl-arrays* arrays)
           (*gpuxl-emitter* (dxilxl-emitter))
           (*gpuxl-io* io)
           (*gpuxl-ufiles*
            (let ((base 0))
              (loop for f in (core::find-regs isa nil)
                    when (and (core::rf-count f) (core::rf-uniform f)
                              (not (eq (core::rf-role f) :gpr))
                              (not (member (core::rf-name f) (list (getf io :in) (getf io :out) (getf io :handles))
                                           :test #'core::same-name-p)))
                      collect (prog1 (list (guest-slot-sym (core::rf-name f)) (core::rf-count f) (core::rf-zero f) base)
                                (incf base (core::rf-count f))))))
           (uf-count (reduce #'+ *gpuxl-ufiles* :key #'second :initial-value 0))
           (uf-zeros (loop for u in *gpuxl-ufiles* when (third u) collect (+ (fourth u) (third u))))
           (in-count (gpuxl-io-count isa (getf io :in)))
           (out-count (gpuxl-io-count isa (getf io :out)))
           (*gpuxl-slots* (remove-if (lambda (s) (or (eq (car s) 'npc) (and end (eq (car s) end))))
                                     (guest-slots isa)))
           (nslots (length *gpuxl-slots*))
           (disc (gpuxl-discard-slot isa))
           (disc-k (and disc (gpuxl-slot-index name disc)))
           (huf (min uf-count (max 0 (- 128 nslots 32))))
           (hregs (- 128 nslots huf))
           (ctrl (find-control isa nil))
           (width (core::isa-width (core::find-isa isa)))
           (bytes (getf ctrl :insn-bytes))
           (range uniform-range)
           (guard-plan (and guard (gpuxl-guard-plan isa host-table guard)))
           (*gpuxl-rows* nil) (*gpuxl-ops* nil) (*gpuxl-max-steps* 1) (*gpuxl-max-tests* 1)
           (fns nil) (cases nil))
      (multiple-value-bind (flow-forms flow)
          (dxilxl-flow-forms name isa host-table (first all-tilings) arrays skip decode bytes gzero)
        (dolist (x (remove-if (lambda (x) (member (insn-index (find-insn isa (car x))) flow)) (first all-tilings)))
          (let* ((insn (find-insn isa (car x)))
                 (pkg (symbol-package (insn-name insn)))
                 (why (if (dxilxl-float-insn-p (insn-body insn) pkg) +dxilxl-why-float+ +dxilxl-why-plan+))
                 (made nil) (arms nil))
            (loop for e in entries for tl in all-tilings for k from 0
                  do (let* ((variants (cdr (assoc (car x) tl)))
                            (relaxed (and (eq (fourth e) :any-nan) (dxilxl-relaxed-p (insn-body insn) pkg)))
                            (old (assoc variants made :test #'equal))
                            (fn (cond ((null variants) nil)
                                      (old (cdr old))
                                      (t (let ((f (gpuxl-sym name (format nil "I~D-~D" (insn-index insn) k))))
                                           (push (gpuxl-insn-emitter name f insn variants end 'npc arrays why width) fns)
                                           (push (cons variants f) made)
                                           f)))))
                       (push `(,k ,(cond ((null fn) `(,(gpuxl-sym name "FAIL") x ,why))
                                         (relaxed `(progn (setf (,(gpuxl-sym name "RELAXED") x)
                                                                (+ (,(gpuxl-sym name "RELAXED") x) 1))
                                                          (,fn x word pc)))
                                         (t `(,fn x word pc))))
                             arms)))
            (push `(,(insn-index insn) (case (,(gpuxl-sym name "ENV") x)
                                         ,@(reverse arms)
                                         (otherwise (,(gpuxl-sym name "FAIL") x ,why))))
                  cases)))
        (flet ((s (suffix) (gpuxl-sym name suffix)))
          (let* ((guard-fns (gpuxl-guard-forms name guard-plan arrays width))
                 (rows (reverse *gpuxl-rows*))
                 (table (or (loop for r in rows append r) (list 0 0 0 0 0 0 0)))
                 (ops (reverse *gpuxl-ops*))
                 (nmax *gpuxl-max-steps*) (tmax *gpuxl-max-tests*)
                 (tab (s "*STEPS*"))
                 (dyn-size (let ((st (core::find-stack isa nil))) (if st (eval (getf st :size)) 0))))
            `(progn
               (defstruct (,(s "XL") (:conc-name ,(s "")))
                 (m (isa.dxil:make-dxil-module) :type isa.dxil:dxil-module)
                 (count 0 :type u32)
                 (code (make-array ,code-words :element-type '(unsigned-byte ,width) :initial-element 0)
                  :type (simple-array (unsigned-byte ,width) (,code-words)))
                 (why 0 :type u8) (fail-pc 0 :type u32) (fail-op -1 :type s32)
                 (env 0 :type u8) (relaxed 0 :type u32) (floats 0 :type u1) (harness 0 :type u1) (dry 0 :type u1)
                 (any-dynamic 0 :type u1) (pc 0 :type u32) (op -1 :type s32) (hbase 0 :type u32)
                 ;; Alloca pointers (0 when unallocated) and Pass-1 usage flags
                 (gpr (make-array ,gcount :element-type '(unsigned-byte 32) :initial-element 0)
                  :type (simple-array (unsigned-byte 32) (,gcount)))
                 (gpr-used (make-array ,gcount :element-type '(unsigned-byte 8) :initial-element 0)
                  :type (simple-array (unsigned-byte 8) (,gcount)))
                 (ufs (make-array ,(max uf-count 1) :element-type '(unsigned-byte 32) :initial-element 0)
                  :type (simple-array (unsigned-byte 32) (,(max uf-count 1))))
                 (uf-used (make-array ,(max uf-count 1) :element-type '(unsigned-byte 8) :initial-element 0)
                  :type (simple-array (unsigned-byte 8) (,(max uf-count 1))))
                 (slots (make-array ,(max nslots 1) :element-type '(unsigned-byte 32) :initial-element 0)
                  :type (simple-array (unsigned-byte 32) (,(max nslots 1))))
                 (slot-used (make-array ,(max nslots 1) :element-type '(unsigned-byte 8) :initial-element 0)
                  :type (simple-array (unsigned-byte 8) (,(max nslots 1))))
                 (banks (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
                  :type (simple-array (unsigned-byte 32) (64)))
                 (bank-mask 0 :type u64)
                 ;; Stage interface state
                 (stage 0 :type u8)
                 (iface (make-shade-iface) :type shade-iface)
                 (sig-in (make-array 32 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF)
                  :type (simple-array (unsigned-byte 32) (32)))
                 (sig-out (make-array 32 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF)
                  :type (simple-array (unsigned-byte 32) (32)))
                 (in-map (make-array ,(max in-count 1) :element-type '(unsigned-byte 16) :initial-element 0)
                  :type (simple-array (unsigned-byte 16) (,(max in-count 1))))
                 (in-scale (make-array ,(max in-count 1) :element-type '(unsigned-byte 16) :initial-element 0)
                  :type (simple-array (unsigned-byte 16) (,(max in-count 1))))
                 (out-word (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0)
                  :type (simple-array (unsigned-byte 16) (128)))
                 (out-reg (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0)
                  :type (simple-array (unsigned-byte 16) (128)))
                 (outs (make-array ,(max out-count 1) :element-type '(unsigned-byte 32) :initial-element 0)
                  :type (simple-array (unsigned-byte 32) (,(max out-count 1))))
                 (out-used (make-array ,(max out-count 1) :element-type '(unsigned-byte 8) :initial-element 0)
                  :type (simple-array (unsigned-byte 8) (,(max out-count 1))))
                 ;; Texture unit state (t0..t19 / s0..s19)
                 (unit-base 0 :type u8) (unit-count 20 :type u8) (tex-used 0 :type u32)
                 (tex-word (make-array 20 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF)
                  :type (simple-array (unsigned-byte 32) (20)))
                 (tex-bindless (make-array 20 :element-type '(unsigned-byte 64) :initial-element 0)
                  :type (simple-array (unsigned-byte 64) (20)))
                 (tex-dim (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0)
                  :type (simple-array (unsigned-byte 8) (20)))
                 (tex-flags (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0)
                  :type (simple-array (unsigned-byte 8) (20)))
                 (tex-has-dim (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0)
                  :type (simple-array (unsigned-byte 8) (20)))
                 (tex-need-smp (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0)
                  :type (simple-array (unsigned-byte 8) (20)))
                 (tex-need-cmp (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0)
                  :type (simple-array (unsigned-byte 8) (20)))
                 (srv-handles (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0)
                  :type (simple-array (unsigned-byte 32) (20)))
                 (smp-handles (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0)
                  :type (simple-array (unsigned-byte 32) (20)))
                 (tex-key (make-array 11 :element-type '(unsigned-byte 32) :initial-element 0)
                  :type (simple-array (unsigned-byte 32) (11)))
                 (tex-id 0 :type u32)
                 ;; Global buffer window UAV state
                 (win-used 0 :type u1)
                 (win-handle 0 :type u32)
                 ;; Multi-part state
                 (parts 1 :type u8) (cur-part 0 :type u8)
                 (part-entry (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
                  :type (simple-array (unsigned-byte 32) (4)))
                 (part-end (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
                  :type (simple-array (unsigned-byte 32) (4)))
                 (part-last (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
                  :type (simple-array (unsigned-byte 32) (4)))
                 ;; Step table state
                 (ids (make-array ,nmax :element-type '(unsigned-byte 32) :initial-element 0)
                  :type (simple-array (unsigned-byte 32) (,nmax)))
                 (live (make-array ,nmax :element-type '(unsigned-byte 8) :initial-element 0)
                  :type (simple-array (unsigned-byte 8) (,nmax)))
                 (tv (make-array ,tmax :element-type '(unsigned-byte 8) :initial-element 0)
                  :type (simple-array (unsigned-byte 8) (,tmax)))
                 ,@(dxilxl-flow-slots code-words (core::find-stack isa nil)))

               (declaim (type (simple-array (unsigned-byte 32) (,(length table))) ,tab))
               (defparameter ,tab
                 (make-array ,(length table) :element-type '(unsigned-byte 32) :initial-contents ',table))

               (defun ,(s "WORDS") (x)
                 "Byte vector array backing the finished DXBC+DXIL container."
                 (declare (type ,(s "XL") x))
                 (isa.dxil:dxm-out (,(s "M") x)))

               ,(gpuxl-fail-form name)

               (defun ,(s "CONST-I32") (x v)
                 (declare (type ,(s "XL") x) (type u32 v))
                 (if (= (,(s "DRY") x) 1) #x40000000 (logior (isa.dxil:dxil-const-i32 (,(s "M") x) v) #x40000000)))

               (defun ,(s "CONST-F32") (x bits)
                 (declare (type ,(s "XL") x) (type u32 bits))
                 (if (= (,(s "DRY") x) 1) #x40000000 (logior (isa.dxil:dxil-const-f32 (,(s "M") x) bits) #x40000000)))

               (defun ,(s "CONST-I1") (x v)
                 (declare (type ,(s "XL") x) (type u8 v))
                 (if (= (,(s "DRY") x) 1) #x40000000 (logior (isa.dxil:dxil-const-i1 (,(s "M") x) v) #x40000000)))

               (defun ,(s "BITCAST") (x ty val)
                 (declare (type ,(s "XL") x) (type u32 ty val))
                 (if (= (,(s "DRY") x) 1)
                     #x40000000
                     (logior (isa.dxil:dxil-emit-cast (,(s "M") x) isa.dxil::+cast-bitcast+ ty (logand val #xBFFFFFFF))
                             #x40000000)))

               (defun ,(s "GPR-LOAD") (x r)
                 (declare (type ,(s "XL") x) (type u32 r))
                 (cond ((>= r ,gcount) (,(s "FAIL") x ,+dxilxl-why-file+))
                       ,@(and gzero `(((= r ,gzero) (,(s "CONST-I32") x 0))))
                       ((= (,(s "DRY") x) 1) (setf (aref (,(s "GPR-USED") x) r) 1) #x40000000)
                       (t (logior (isa.dxil:dxil-emit-load (,(s "M") x) isa.dxil:+ty-i32+ (aref (,(s "GPR") x) r))
                                  #x40000000))))

               (defun ,(s "GPR-STORE") (x r v)
                 (declare (type ,(s "XL") x) (type u32 r v) (ignorable v))
                 (cond ((>= r ,gcount) (,(s "FAIL") x ,+dxilxl-why-file+))
                       ,@(and gzero `(((= r ,gzero) 0)))
                       ((= (,(s "DRY") x) 1) (setf (aref (,(s "GPR-USED") x) r) 1) 0)
                       (t (isa.dxil:dxil-emit-store (,(s "M") x) (aref (,(s "GPR") x) r) (logand v #xBFFFFFFF)) 0)))

               (defun ,(s "UF-LOAD") (x fi r)
                 (declare (type ,(s "XL") x) (type u32 fi r) (ignorable x fi r))
                 ,(if *gpuxl-ufiles*
                      `(case fi
                         ,@(loop for (uname cnt z base) in *gpuxl-ufiles* for k from 0
                                 collect `(,k (cond ((>= r ,cnt) (,(s "FAIL") x ,+dxilxl-why-file+))
                                                    ,@(and z `(((= r ,z) (,(s "CONST-I32") x 0))))
                                                    (t (let ((slot (+ ,base r)))
                                                         (if (= (,(s "DRY") x) 1)
                                                             (progn (setf (aref (,(s "UF-USED") x) slot) 1) #x40000000)
                                                             (logior (isa.dxil:dxil-emit-load
                                                                      (,(s "M") x) isa.dxil:+ty-i32+
                                                                      (aref (,(s "UFS") x) slot))
                                                                     #x40000000)))))))
                         (otherwise (,(s "FAIL") x ,+dxilxl-why-file+)))
                      `(,(s "FAIL") x ,+dxilxl-why-file+)))

               (defun ,(s "UF-STORE") (x fi r v)
                 (declare (type ,(s "XL") x) (type u32 fi r v) (ignorable x fi r v))
                 ,(if *gpuxl-ufiles*
                      `(case fi
                         ,@(loop for (uname cnt z base) in *gpuxl-ufiles* for k from 0
                                 collect `(,k (cond ((>= r ,cnt) (,(s "FAIL") x ,+dxilxl-why-file+))
                                                    ,@(and z `(((= r ,z) 0)))
                                                    (t (let ((slot (+ ,base r)))
                                                         (if (= (,(s "DRY") x) 1)
                                                             (setf (aref (,(s "UF-USED") x) slot) 1)
                                                             (isa.dxil:dxil-emit-store (,(s "M") x) (aref (,(s "UFS") x) slot)
                                                                                       (logand v #xBFFFFFFF)))
                                                         0)))))
                         (otherwise (,(s "FAIL") x ,+dxilxl-why-file+)))
                      `(,(s "FAIL") x ,+dxilxl-why-file+)))

               (defun ,(s "SLOT-LOAD") (x k)
                 (declare (type ,(s "XL") x) (type u32 k))
                 (if (= (,(s "DRY") x) 1)
                     (progn (setf (aref (,(s "SLOT-USED") x) k) 1) #x40000000)
                     (logior (isa.dxil:dxil-emit-load (,(s "M") x) isa.dxil:+ty-i32+ (aref (,(s "SLOTS") x) k))
                             #x40000000)))

               (defun ,(s "SLOT-STORE") (x k v)
                 (declare (type ,(s "XL") x) (type u32 k v))
                 (if (= (,(s "DRY") x) 1)
                     (setf (aref (,(s "SLOT-USED") x) k) 1)
                     (isa.dxil:dxil-emit-store (,(s "M") x) (aref (,(s "SLOTS") x) k) (logand v #xBFFFFFFF)))
                 0)

               (defun ,(s "IN-COMPONENT") (x e)
                 (declare (type ,(s "XL") x) (type u32 e))
                 (let ((slot (ash e -2))
                       (col (ldb (byte 8 0) (logand e 3))))
                   (declare (type u32 slot) (type u8 col))
                   (if (or (>= slot 32) (= (aref (,(s "SIG-IN") x) slot) #xFFFFFFFF))
                       (,(s "FAIL") x ,+dxilxl-why-interface+)
                       (isa.dxil:dxil-emit-load-input (,(s "M") x) (aref (,(s "SIG-IN") x) slot) 0 col))))

               (defun ,(s "IN-LOAD") (x i)
                 (declare (type ,(s "XL") x) (type u32 i))
                 (if (or (>= i ,(max in-count 1)) (= (,(s "HARNESS") x) 1) (= (aref (,(s "IN-MAP") x) i) 0))
                     (,(s "FAIL") x ,+dxilxl-why-interface+)
                     (let ((k (aref (,(s "IN-SCALE") x) i)))
                       (declare (type u32 k))
                       (when (/= k 0)
                         (when (or (> k ,(max in-count 1)) (= (aref (,(s "IN-MAP") x) (- k 1)) 0))
                           (return-from ,(s "IN-LOAD") (,(s "FAIL") x ,+dxilxl-why-interface+))))
                       (setf (,(s "FLOATS") x) 1)
                       (if (= (,(s "DRY") x) 1)
                           #x40000000
                           (let ((m (,(s "M") x))
                                 (f (,(s "IN-COMPONENT") x (- (aref (,(s "IN-MAP") x) i) 1))))
                             (declare (type isa.dxil:dxil-module m) (type u32 f))
                             (when (/= k 0)
                               (setq f (isa.dxil:dxil-emit-binop m isa.dxil::+binop-mul+ isa.dxil:+ty-f32+
                                                                 f (,(s "IN-COMPONENT") x (- (aref (,(s "IN-MAP") x) (- k 1)) 1)))))
                             (logior (isa.dxil:dxil-emit-cast m isa.dxil::+cast-bitcast+ isa.dxil:+ty-i32+ f)
                                     #x40000000))))))

               (defun ,(s "OUT-LOAD") (x i)
                 (declare (type ,(s "XL") x) (type u32 i))
                 (cond ((>= i ,(max out-count 1)) (,(s "FAIL") x ,+dxilxl-why-file+))
                       ((= (,(s "DRY") x) 1) (setf (aref (,(s "OUT-USED") x) i) 1) #x40000000)
                       (t (logior (isa.dxil:dxil-emit-load (,(s "M") x) isa.dxil:+ty-i32+ (aref (,(s "OUTS") x) i))
                                  #x40000000))))

               (defun ,(s "OUT-STORE") (x i v)
                 (declare (type ,(s "XL") x) (type u32 i v))
                 (cond ((>= i ,(max out-count 1)) (,(s "FAIL") x ,+dxilxl-why-file+))
                       ((= (,(s "DRY") x) 1) (setf (aref (,(s "OUT-USED") x) i) 1) 0)
                       (t (isa.dxil:dxil-emit-store (,(s "M") x) (aref (,(s "OUTS") x) i) (logand v #xBFFFFFFF)) 0)))

               (defun ,(s "ARRAY-LOAD") (x a i)
                 (declare (type ,(s "XL") x) (type u32 a i))
                 (case a
                   ,@(loop for decl in arrays for k from 0
                           for bank-words = (getf (cdr decl) :bank-words)
                           collect
                           `(,k (let ((bank (floor i ,bank-words)) (w (mod i ,bank-words)))
                                  (declare (type u32 bank w))
                                  (cond ((or (>= (* w 4) ,range) (>= bank 48))
                                         (,(s "FAIL") x ,+dxilxl-why-range+))
                                        (t
                                         (setf (,(s "BANK-MASK") x) (logior (,(s "BANK-MASK") x) (ash 1 bank)))
                                         (if (= (,(s "DRY") x) 1)
                                             #x40000000
                                             (let* ((m (,(s "M") x))
                                                    (ret (isa.dxil:dxil-emit-cbuf-load
                                                          m (aref (,(s "BANKS") x) bank)
                                                          (isa.dxil:dxil-const-i32 m (floor w 4))))
                                                    (fv (isa.dxil:dxil-emit-extractval m isa.dxil:+ty-f32+ ret (mod w 4))))
                                               (declare (type isa.dxil:dxil-module m) (type u32 ret fv))
                                               (logior (isa.dxil:dxil-emit-cast m isa.dxil::+cast-bitcast+ isa.dxil:+ty-i32+ fv)
                                                       #x40000000))))))))
                   (otherwise (,(s "FAIL") x ,+dxilxl-why-range+))))

               (defun ,(s "ARRAY-AT") (x a i)
                 "Word I (runtime SSA vref) of declared array A -> SSA i32 vref."
                 (declare (type ,(s "XL") x) (type u32 a i))
                 (case a
                   ,@(loop for decl in arrays for k from 0
                           for bank-words = (getf (cdr decl) :bank-words)
                           for banks = (dxilxl-array-banks decl)
                           collect
                           (if (and banks (integerp bank-words) (> bank-words 0) (= (logcount bank-words) 1))
                               (let ((shift (1- (integer-length bank-words)))
                                     (mask (1- bank-words))
                                     (max-words (floor range 4)))
                                 `(,k (cond ((= (,(s "DRY") x) 1)
                                             (dotimes (b ,banks)
                                               (setf (,(s "BANK-MASK") x) (logior (,(s "BANK-MASK") x) (ash 1 b))))
                                             #x40000000)
                                            (t
                                             (let* ((m (,(s "M") x))
                                                    (c0 (isa.dxil:dxil-const-i32 m 0))
                                                    (bank (isa.dxil:dxil-emit-binop
                                                           m isa.dxil::+binop-lshr+ isa.dxil:+ty-i32+
                                                           i (isa.dxil:dxil-const-i32 m ,shift)))
                                                    (w (isa.dxil:dxil-emit-binop
                                                        m isa.dxil::+binop-and+ isa.dxil:+ty-i32+
                                                        i (isa.dxil:dxil-const-i32 m ,mask)))
                                                    (vec (isa.dxil:dxil-emit-binop
                                                          m isa.dxil::+binop-lshr+ isa.dxil:+ty-i32+
                                                          w (isa.dxil:dxil-const-i32 m 2)))
                                                    (comp (isa.dxil:dxil-emit-binop
                                                           m isa.dxil::+binop-and+ isa.dxil:+ty-i32+
                                                           w (isa.dxil:dxil-const-i32 m 3)))
                                                    (in-w (isa.dxil:dxil-emit-cmp2
                                                           m isa.dxil::+icmp-ult+ isa.dxil:+ty-i1+
                                                           w (isa.dxil:dxil-const-i32 m ,max-words)))
                                                    (c-vec (isa.dxil:dxil-emit-select m isa.dxil:+ty-i32+ in-w vec c0))
                                                    (eq1 (isa.dxil:dxil-emit-cmp2
                                                          m isa.dxil::+icmp-eq+ isa.dxil:+ty-i1+
                                                          comp (isa.dxil:dxil-const-i32 m 1)))
                                                    (eq2 (isa.dxil:dxil-emit-cmp2
                                                          m isa.dxil::+icmp-eq+ isa.dxil:+ty-i1+
                                                          comp (isa.dxil:dxil-const-i32 m 2)))
                                                    (eq3 (isa.dxil:dxil-emit-cmp2
                                                          m isa.dxil::+icmp-eq+ isa.dxil:+ty-i1+
                                                          comp (isa.dxil:dxil-const-i32 m 3)))
                                                    (acc c0))
                                               (declare (type isa.dxil:dxil-module m)
                                                        (type u32 c0 bank w vec comp in-w c-vec eq1 eq2 eq3 acc))
                                               (dotimes (b ,banks)
                                                 (let* ((ret (isa.dxil:dxil-emit-cbuf-load
                                                              m (aref (,(s "BANKS") x) b) c-vec))
                                                        (w0 (isa.dxil:dxil-emit-cast
                                                             m isa.dxil::+cast-bitcast+ isa.dxil:+ty-i32+
                                                             (isa.dxil:dxil-emit-extractval m isa.dxil:+ty-f32+ ret 0)))
                                                        (w1 (isa.dxil:dxil-emit-cast
                                                             m isa.dxil::+cast-bitcast+ isa.dxil:+ty-i32+
                                                             (isa.dxil:dxil-emit-extractval m isa.dxil:+ty-f32+ ret 1)))
                                                        (w2 (isa.dxil:dxil-emit-cast
                                                             m isa.dxil::+cast-bitcast+ isa.dxil:+ty-i32+
                                                             (isa.dxil:dxil-emit-extractval m isa.dxil:+ty-f32+ ret 2)))
                                                        (w3 (isa.dxil:dxil-emit-cast
                                                             m isa.dxil::+cast-bitcast+ isa.dxil:+ty-i32+
                                                             (isa.dxil:dxil-emit-extractval m isa.dxil:+ty-f32+ ret 3)))
                                                        (s23 (isa.dxil:dxil-emit-select m isa.dxil:+ty-i32+ eq3 w3 w2))
                                                        (s13 (isa.dxil:dxil-emit-select m isa.dxil:+ty-i32+ eq2 s23 w1))
                                                        (val (isa.dxil:dxil-emit-select m isa.dxil:+ty-i32+ eq1 s13 w0))
                                                        (hit (isa.dxil:dxil-emit-cmp2
                                                              m isa.dxil::+icmp-eq+ isa.dxil:+ty-i1+
                                                              bank (isa.dxil:dxil-const-i32 m b))))
                                                   (declare (type u32 ret w0 w1 w2 w3 s23 s13 val hit))
                                                   (setq acc (isa.dxil:dxil-emit-select
                                                              m isa.dxil:+ty-i32+ hit val acc))))
                                               (isa.dxil:dxil-emit-select m isa.dxil:+ty-i32+ in-w acc c0))))))
                               `(,k (,(s "FAIL") x ,+dxilxl-why-range+))))
                   (otherwise (,(s "FAIL") x ,+dxilxl-why-range+))))

               (defun ,(s "WINDOW-LOAD") (x addr)
                 "Load 32-bit word from global UAV buffer window at 4-byte-aligned address ADDR."
                 (declare (type ,(s "XL") x) (type u32 addr))
                 (let* ((m (,(s "M") x))
                        (widx (isa.dxil:dxil-emit-binop m isa.dxil::+binop-lshr+ isa.dxil:+ty-i32+
                                                        addr (isa.dxil:dxil-const-i32 m 2))))
                   (declare (type isa.dxil:dxil-module m) (type u32 widx))
                   (isa.dxil:dxil-emit-uav-load-handle m (,(s "WIN-HANDLE") x) widx)))

               (defun ,(s "WINDOW-STORE") (x addr val)
                 "Store 32-bit VAL into global UAV buffer window at 4-byte-aligned address ADDR."
                 (declare (type ,(s "XL") x) (type u32 addr val))
                 (let* ((m (,(s "M") x))
                        (widx (isa.dxil:dxil-emit-binop m isa.dxil::+binop-lshr+ isa.dxil:+ty-i32+
                                                        addr (isa.dxil:dxil-const-i32 m 2))))
                   (declare (type isa.dxil:dxil-module m) (type u32 widx))
                   (isa.dxil:dxil-emit-uav-store-handle m (,(s "WIN-HANDLE") x) widx val)
                   0))

               (defun ,(s "HANDLE-UNIT") (x i)
                 "Allocate or look up DXIL texture unit slot for handle file word I -> unit + 1 (0 on overflow)."
                 (declare (type ,(s "XL") x) (type u32 i))
                 (let ((n (min (,(s "UNIT-COUNT") x) 20)))
                   (dotimes (k n)
                     (when (= (aref (,(s "TEX-WORD") x) k) i)
                       (return-from ,(s "HANDLE-UNIT") (logior (+ (,(s "UNIT-BASE") x) k 1) #x40000000)))
                     (when (= (aref (,(s "TEX-WORD") x) k) #xFFFFFFFF)
                       (setf (aref (,(s "TEX-WORD") x) k) i
                             (aref (,(s "TEX-BINDLESS") x) k) 0)
                       (return-from ,(s "HANDLE-UNIT") (logior (+ (,(s "UNIT-BASE") x) k 1) #x40000000))))
                   (,(s "FAIL") x ,+dxilxl-why-texture+)))

               (defun ,(s "HANDLE-REG-UNIT") (x r)
                 "Allocate or look up DXIL texture unit slot for bindless handle GPR R -> unit + 1 (0 on failure)."
                 (declare (type ,(s "XL") x) (type u32 r) (ignorable r))
                 ,(if track-handle
                      `(let ((tag (,track-handle (,(s "CODE") x) (,(s "I-BLOCK") x) (,(s "B-START") x)
                                                 (,(s "B-END") x) (,(s "I-TERM") x) (,(s "I-A") x)
                                                 (,(s "EXITB") x) (,(s "PC") x) r)))
                         (declare (type (unsigned-byte 64) tag))
                         (when (= tag 0) (return-from ,(s "HANDLE-REG-UNIT") (,(s "FAIL") x ,+dxilxl-why-texture+)))
                         (let ((n (min (,(s "UNIT-COUNT") x) 20)))
                           (dotimes (k n)
                             (when (and (= (aref (,(s "TEX-WORD") x) k) #xFFFFFFFE)
                                        (= (aref (,(s "TEX-BINDLESS") x) k) tag))
                               (return-from ,(s "HANDLE-REG-UNIT") (logior (+ (,(s "UNIT-BASE") x) k 1) #x40000000)))
                             (when (= (aref (,(s "TEX-WORD") x) k) #xFFFFFFFF)
                               (setf (aref (,(s "TEX-WORD") x) k) #xFFFFFFFE
                                     (aref (,(s "TEX-BINDLESS") x) k) tag)
                               (return-from ,(s "HANDLE-REG-UNIT") (logior (+ (,(s "UNIT-BASE") x) k 1) #x40000000))))
                           (,(s "FAIL") x ,+dxilxl-why-texture+)))
                      `(,(s "FAIL") x ,+dxilxl-why-texture+)))

               (defun ,(s "TEX-NOTE") (x what dim mode flags u)
                 "Record and validate Pass-1 resource requirements for texture op WHAT on 1-based unit U."
                 (declare (type ,(s "XL") x) (type u32 what dim mode flags u))
                 (when (or (= u 0) (> u 20))
                   (return-from ,(s "TEX-NOTE") (,(s "FAIL") x ,+dxilxl-why-texture+)))
                 (let ((slot (- u 1))
                       (frag (= (,(s "STAGE") x) (gfx-code shade-stage fragment)))
                       (f (,(s "IFACE") x)))
                   (declare (type u32 slot) (type shade-iface f))
                   (when (and (/= what 3) (logtest flags +shade-sample-array+)
                              (/= dim (gfx-code shade-dim dim-2d)))
                     (return-from ,(s "TEX-NOTE") (,(s "FAIL") x ,+dxilxl-why-texture+)))
                   (cond
                     ((= what 0)
                      (when (or (= mode (gfx-code shade-lod gradient))
                                (and (not frag) (= mode (gfx-code shade-lod bias))))
                        (return-from ,(s "TEX-NOTE") (,(s "FAIL") x ,+dxilxl-why-texture+))))
                     ((= what 1)
                      (when (= dim (gfx-code shade-dim dim-cube))
                        (return-from ,(s "TEX-NOTE") (,(s "FAIL") x ,+dxilxl-why-texture+))))
                     ((= what 2)
                      (when (or (= dim (gfx-code shade-dim dim-1d)) (= dim (gfx-code shade-dim dim-3d)))
                        (return-from ,(s "TEX-NOTE") (,(s "FAIL") x ,+dxilxl-why-texture+)))))
                   (unless (= what 3)
                     (when (= (aref (,(s "TEX-HAS-DIM") x) slot) 1)
                       (when (or (/= (aref (,(s "TEX-DIM") x) slot) dim)
                                 (/= (logand (aref (,(s "TEX-FLAGS") x) slot) +shade-sample-shadow+)
                                     (logand flags +shade-sample-shadow+)))
                         (return-from ,(s "TEX-NOTE") (,(s "FAIL") x ,+dxilxl-why-texture+))))
                     (setf (aref (,(s "TEX-HAS-DIM") x) slot) 1
                           (aref (,(s "TEX-DIM") x) slot) dim
                           (aref (,(s "TEX-FLAGS") x) slot) flags
                           (aref (sif-sampler-dim f) slot) dim
                           (aref (sif-sampler-flags f) slot) flags))
                   (when (or (= what 0) (= what 2))
                     (setf (aref (,(s "TEX-NEED-SMP") x) slot) 1))
                   (when (logtest flags +shade-sample-shadow+)
                     (setf (aref (,(s "TEX-NEED-CMP") x) slot) 1))
                   (setf (,(s "TEX-USED") x) (logior (,(s "TEX-USED") x) (ash 1 slot))))
                 #x40000000)

               (defun ,(s "TEX") (x what dim mode flags k u a b c d e)
                 "Emit or reuse component K of DXIL texture operation WHAT on 1-based unit U -> SSA vref."
                 (declare (type ,(s "XL") x) (type u32 what dim mode flags k u a b c d e))
                 (when (or (= u 0) (> u 20))
                   (return-from ,(s "TEX") (,(s "FAIL") x ,+dxilxl-why-texture+)))
                 (let ((m (,(s "M") x))
                       (key (,(s "TEX-KEY") x))
                       (same 1)
                       (slot (- u 1)))
                   (declare (type isa.dxil:dxil-module m) (type u32 same slot))
                   (unless (= (,(s "TEX-ID") x) 0)
                     (when (or (/= (aref key 0) what) (/= (aref key 1) dim) (/= (aref key 2) mode)
                               (/= (aref key 3) flags) (/= (aref key 4) u) (/= (aref key 5) a)
                               (/= (aref key 6) b) (/= (aref key 7) c) (/= (aref key 8) d)
                               (/= (aref key 9) e))
                       (setq same 0)))
                   (when (or (= (,(s "TEX-ID") x) 0) (= same 0))
                     (let* ((srv (aref (,(s "SRV-HANDLES") x) slot))
                            (smp (aref (,(s "SMP-HANDLES") x) slot))
                            (frag (= (,(s "STAGE") x) (gfx-code shade-stage fragment)))
                            (shadow (logtest flags +shade-sample-shadow+)))
                       (declare (type u32 srv smp))
                       (setf (aref key 0) what (aref key 1) dim (aref key 2) mode (aref key 3) flags
                             (aref key 4) u (aref key 5) a (aref key 6) b (aref key 7) c
                             (aref key 8) d (aref key 9) e
                             (,(s "TEX-ID") x)
                             (case what
                               (0
                                (let* ((kind (if (and (not frag) (= mode (gfx-code shade-lod implicit)))
                                                 (gfx-code shade-lod explicit)
                                                 mode))
                                       (lod-v (if (= mode kind) e (isa.dxil:dxil-const-f32 m 0)))
                                       (c0 a)
                                       (c1 (if (= dim (gfx-code shade-dim dim-1d))
                                               (isa.dxil:dxil-const-f32 m #x3F000000)
                                               b))
                                       (c2 (if (or (= dim (gfx-code shade-dim dim-3d))
                                                   (= dim (gfx-code shade-dim dim-cube))
                                                   (logtest flags +shade-sample-array+))
                                               c
                                               (isa.dxil:dxil-const-undef m isa.dxil:+ty-f32+)))
                                       (c3 (isa.dxil:dxil-const-undef m isa.dxil:+ty-f32+)))
                                  (declare (type u8 kind) (type u32 lod-v c0 c1 c2 c3))
                                  (if shadow
                                      (if (= kind (gfx-code shade-lod implicit))
                                          (isa.dxil:dxil-emit-sample-cmp m srv smp c0 c1 c2 c3 d)
                                          (isa.dxil:dxil-emit-sample-cmplz m srv smp c0 c1 c2 c3 d))
                                      (case kind
                                        (0 (isa.dxil:dxil-emit-sample m srv smp c0 c1 c2 c3))
                                        (1 (isa.dxil:dxil-emit-sample-bias m srv smp c0 c1 c2 c3 lod-v))
                                        (t (isa.dxil:dxil-emit-sample-level m srv smp c0 c1 c2 c3 lod-v))))))
                               (1
                                (let ((c0 a)
                                      (c1 (if (= dim (gfx-code shade-dim dim-1d)) (isa.dxil:dxil-const-i32 m 0) b))
                                      (c2 (if (or (= dim (gfx-code shade-dim dim-3d))
                                                  (logtest flags +shade-sample-array+))
                                              c
                                              (isa.dxil:dxil-const-i32 m 0))))
                                  (isa.dxil:dxil-emit-texture-load m srv d c0 c1 c2)))
                               (2
                                (let ((c0 a)
                                      (c1 b)
                                      (c2 (if (or (= dim (gfx-code shade-dim dim-cube))
                                                  (logtest flags +shade-sample-array+))
                                              c
                                              (isa.dxil:dxil-const-undef m isa.dxil:+ty-f32+)))
                                      (c3 (isa.dxil:dxil-const-undef m isa.dxil:+ty-f32+)))
                                  (if shadow
                                      (isa.dxil:dxil-emit-texture-gather-cmp m srv smp c0 c1 c2 c3 mode d)
                                      (isa.dxil:dxil-emit-texture-gather m srv smp c0 c1 c2 c3 mode))))
                               (otherwise
                                (isa.dxil:dxil-emit-get-dimensions m srv a))))))
                   (cond ((= what 3)
                          (if (and (= k 2) (/= (aref (,(s "TEX-DIM") x) slot) (gfx-code shade-dim dim-3d)))
                              (isa.dxil:dxil-const-i32 m 1)
                              (isa.dxil:dxil-emit-extractval m isa.dxil:+ty-i32+ (,(s "TEX-ID") x) k)))
                         ((and (= what 0) (logtest flags +shade-sample-shadow+))
                          (if (= k 3)
                              (isa.dxil:dxil-const-i32 m #x3F800000)
                              (isa.dxil:dxil-emit-cast
                               m isa.dxil::+cast-bitcast+ isa.dxil:+ty-i32+
                               (isa.dxil:dxil-emit-extractval m isa.dxil:+ty-f32+ (,(s "TEX-ID") x) 0))))
                         (t
                          (isa.dxil:dxil-emit-cast
                           m isa.dxil::+cast-bitcast+ isa.dxil:+ty-i32+
                           (isa.dxil:dxil-emit-extractval m isa.dxil:+ty-f32+ (,(s "TEX-ID") x) k))))))

               (defun ,(s "STEP-OP") (x k a b c d e f)
                 (declare (type ,(s "XL") x) (type u32 k a b c d e f) (ignorable a b c d e f))
                 (let ((m (,(s "M") x)))
                   (declare (type isa.dxil:dxil-module m) (ignorable m))
                   (when (= (,(s "DRY") x) 1)
                     (case k
                       ,@(loop for key in ops for i from 0
                               for op = (first key)
                               when (and (consp op) (eq (car op) :tex))
                                 collect `(,i (progn
                                                ,@(when (not (eq (second op) :query))
                                                    `((setf (,(s "FLOATS") x) 1)))
                                                (,(s "TEX-NOTE") x ,(ecase (second op) (:sample 0) (:fetch 1) (:gather 2) (:query 3))
                                                 ,(third op) ,(fourth op) ,(fifth op) (logand a #xBFFFFFFF))))
                               when (and (consp op) (eq (car op) :window))
                                 collect `(,i (progn (setf (,(s "WIN-USED") x) 1) #x40000000))
                               when (and (consp op) (eq (car op) :array))
                                 collect `(,i (,(s "ARRAY-AT") x ,(or (position (second op) arrays :key #'car) 0) 0))
                               when (and (not (and (consp op) (eq (car op) :tex))) (dxilxl-float-op-p key))
                                 collect `(,i (setf (,(s "FLOATS") x) 1) #x40000000))
                       (otherwise 0))
                     (return-from ,(s "STEP-OP") #x40000000))
                   (let ((a (logand a #xBFFFFFFF))
                         (b (logand b #xBFFFFFFF))
                         (c (logand c #xBFFFFFFF))
                         (d (logand d #xBFFFFFFF))
                         (e (logand e #xBFFFFFFF))
                         (f (logand f #xBFFFFFFF)))
                     (declare (type u32 a b c d e f) (ignorable a b c d e f))
                     (logior (case k
                               ,@(let ((any-envs (loop for e in entries for i from 0
                                                       when (eq (fourth e) :any-nan) collect i)))
                                   (loop for key in ops for i from 0
                                         collect `(,i ,(if (dxilxl-float-op-p key)
                                                           `(progn (setf (,(s "FLOATS") x) 1) ,(dxilxl-op-form name key any-envs))
                                                           (dxilxl-op-form name key any-envs)))))
                               (otherwise 0))
                             #x40000000))))

               ,@(gpuxl-run-forms name tab)
               ,@guard-fns
               ,@(reverse fns)

               (defun ,(s "DISPATCH") (x index word pc)
                 (declare (type ,(s "XL") x) (type s32 index) (type (unsigned-byte ,width) word) (type u64 pc))
                 (case index
                   ,@(reverse cases)
                   (otherwise (,(s "FAIL") x ,+dxilxl-why-unlisted+) 0)))

               (defun ,(s "INSN") (x index word pc)
                 (declare (type ,(s "XL") x) (type s32 index) (type (unsigned-byte ,width) word) (type u64 pc))
                 (let ((g (,(s "GUARD-STATIC") word)) (m (,(s "M") x)) (guarded 0))
                   (declare (type s64 g) (type isa.dxil:dxil-module m) (type u1 guarded))
                   (cond ((= g 0) 0)
                         ((= g -2) (,(s "FAIL") x ,+dxilxl-why-plan+))
                         (t
                          (unless (= g 1)
                            (let ((ge (,(s "GUARD-EMIT") x word)))
                              (declare (type u32 ge))
                              (when (= (,(s "DRY") x) 0)
                                (let* ((cond-v (,(s "BOOL") x ge))
                                       (cur-bb (isa.dxil:dxil-begin-block m)))
                                  (declare (type u32 cond-v cur-bb))
                                  (setq guarded 1)
                                  (isa.dxil:dxil-emit-br-cond m cond-v (+ cur-bb 1) (+ cur-bb 2))))))
                          (,(s "DISPATCH") x index word pc)
                          (when (= guarded 1)
                            (isa.dxil:dxil-emit-br m (+ (isa.dxil:dxil-begin-block m) 1)))
                          0))))

               ,@flow-forms

               ,(dxilxl-sig-setup-form name in-count out-count)

               (defun ,(s "HARNESS-AT") (x word)
                 (declare (type ,(s "XL") x) (type u32 word))
                 (let ((m (,(s "M") x)))
                   (isa.dxil:dxil-emit-binop m isa.dxil::+binop-add+ isa.dxil:+ty-i32+
                                             (,(s "HBASE") x) (isa.dxil:dxil-const-i32 m word))))

               (defun ,(s "HARNESS-INIT") (x)
                 (declare (type ,(s "XL") x))
                 (let ((m (,(s "M") x))
                       (c0 (isa.dxil:dxil-const-i32 (,(s "M") x) 0)))
                   (declare (type isa.dxil:dxil-module m) (type u32 c0))
                   (isa.dxil::dxil-ensure-uav-handle m)
                   (let* ((gid (isa.dxil:dxil-emit-thread-id m 0))
                          (base (isa.dxil:dxil-emit-binop m isa.dxil::+binop-mul+ isa.dxil:+ty-i32+
                                                          gid (isa.dxil:dxil-const-i32 m 256))))
                     (setf (,(s "HBASE") x) base))
                   (dotimes (k 128)
                     (let ((alloca-v
                            (cond ((< k ,hregs) (if (and ,(if gzero `(/= k ,gzero) t) (< k ,gcount))
                                                    (aref (,(s "GPR") x) k)
                                                    0))
                                  ,@(when (> huf 0)
                                      `(((and (>= k ,hregs) (< k ,(+ hregs huf)))
                                         (let ((u (- k ,hregs)))
                                           (if (member u ',uf-zeros) 0 (aref (,(s "UFS") x) u))))))
                                  (t (aref (,(s "SLOTS") x) (- k ,(+ hregs huf)))))))
                       (declare (type u32 alloca-v))
                       (when (/= alloca-v 0)
                         (isa.dxil:dxil-emit-store m alloca-v
                                                   (isa.dxil:dxil-emit-uav-load-vref m (,(s "HARNESS-AT") x k))))))
                   (when (> ,gcount ,hregs)
                     (loop for r from ,hregs below ,gcount
                           do (when (/= (aref (,(s "GPR") x) r) 0)
                                (isa.dxil:dxil-emit-store m (aref (,(s "GPR") x) r) c0))))
                   (when (> ,uf-count ,huf)
                     (loop for u from ,huf below ,uf-count
                           do (when (/= (aref (,(s "UFS") x) u) 0)
                                (isa.dxil:dxil-emit-store m (aref (,(s "UFS") x) u) c0))))
                   nil))

               (defun ,(s "HARNESS-FINI") (x)
                 (declare (type ,(s "XL") x))
                 (let ((m (,(s "M") x)))
                   (dotimes (k 128)
                     (let ((alloca-v
                            (cond ((< k ,hregs) (if (and ,(if gzero `(/= k ,gzero) t) (< k ,gcount))
                                                    (aref (,(s "GPR") x) k)
                                                    0))
                                  ,@(when (> huf 0)
                                      `(((and (>= k ,hregs) (< k ,(+ hregs huf)))
                                         (let ((u (- k ,hregs)))
                                           (if (member u ',uf-zeros) 0 (aref (,(s "UFS") x) u))))))
                                  (t (aref (,(s "SLOTS") x) (- k ,(+ hregs huf)))))))
                       (declare (type u32 alloca-v))
                       (let ((val (if (= alloca-v 0)
                                      (isa.dxil:dxil-emit-uav-load-vref m (,(s "HARNESS-AT") x k))
                                      (isa.dxil:dxil-emit-load m isa.dxil:+ty-i32+ alloca-v))))
                         (isa.dxil:dxil-emit-uav-store-vref m (,(s "HARNESS-AT") x (+ 128 k)) val))))
                   nil))

               (defun ,(s "DISCARD-END") (x)
                 (declare (type ,(s "XL") x))
                 ,(if disc-k
                      `(let ((m (,(s "M") x)) (v (aref (,(s "SLOTS") x) ,disc-k)))
                         (declare (type isa.dxil:dxil-module m) (type u32 v))
                         (when (and (/= v 0) (= (,(s "STAGE") x) (gfx-code shade-stage fragment)))
                           (let* ((dv (isa.dxil:dxil-emit-load m isa.dxil:+ty-i32+ v))
                                  (cond-v (,(s "BOOL") x dv)))
                             (isa.dxil:dxil-emit-discard m cond-v))))
                      nil)
                 nil)

               (defun ,(s "OUTPUTS") (x)
                 (declare (type ,(s "XL") x))
                 (let* ((m (,(s "M") x)) (f (,(s "IFACE") x))
                        (z (isa.dxil:dxil-const-f32 m 0)))
                   (declare (type isa.dxil:dxil-module m) (type shade-iface f) (type u32 z))
                   (dotimes (slot 32)
                     (let ((sig (aref (,(s "SIG-OUT") x) slot)))
                       (declare (type u32 sig))
                       (unless (= sig #xFFFFFFFF)
                         (dotimes (k 4)
                           (let ((w (aref (,(s "OUT-WORD") x) (+ (* 4 slot) k)))
                                 (r (aref (,(s "OUT-REG") x) (+ (* 4 slot) k)))
                                 (fv z))
                             (declare (type u32 w r fv))
                             (cond ((and (/= w 0) (<= w ,(max out-count 1)) (/= (aref (,(s "OUTS") x) (- w 1)) 0))
                                    (setq fv (isa.dxil:dxil-emit-cast m isa.dxil::+cast-bitcast+ isa.dxil:+ty-f32+
                                                                      (logand (,(s "OUT-LOAD") x (- w 1)) #xBFFFFFFF))))
                                   ((and (/= r 0) (< (- r 1) ,gcount) (/= (aref (,(s "GPR") x) (- r 1)) 0))
                                    (setq fv (isa.dxil:dxil-emit-cast m isa.dxil::+cast-bitcast+ isa.dxil:+ty-f32+
                                                                      (logand (,(s "GPR-LOAD") x (- r 1)) #xBFFFFFFF))))
                                   (t nil))
                             (isa.dxil:dxil-emit-store-output m sig 0 k fv))))))
                   nil))

               (defun ,(s "ENTRY-BLOCK") (x)
                 (declare (type ,(s "XL") x))
                 (let* ((m (,(s "M") x))
                        (c0 (isa.dxil:dxil-const-i32 m 0))
                        (cb-id 0)
                        (srv-id 0)
                        (smp-id 0))
                   (declare (type isa.dxil:dxil-module m) (type u32 c0 cb-id srv-id smp-id))
                   (dotimes (b 48)
                     (when (logbitp b (,(s "BANK-MASK") x))
                       (isa.dxil:dxil-add-res m isa.dxil:+dxil-res-cbv+ cb-id b 0 ,range)
                       (setf (aref (,(s "BANKS") x) b)
                             (isa.dxil:dxil-emit-create-handle m isa.dxil:+dxil-res-cbv+ cb-id b))
                       (setq cb-id (+ cb-id 1))))
                   (when (= (,(s "WIN-USED") x) 1)
                     (let ((win-id (if (= (,(s "HARNESS") x) 1) 1 0)))
                       (declare (type u32 win-id))
                       (isa.dxil:dxil-add-res m isa.dxil:+dxil-res-uav+ win-id win-id 12 0)
                       (setf (,(s "WIN-HANDLE") x)
                             (isa.dxil:dxil-emit-create-handle m isa.dxil:+dxil-res-uav+ win-id win-id))))
                   (dotimes (slot 20)
                     (when (logbitp slot (,(s "TEX-USED") x))
                       (let* ((dim (aref (,(s "TEX-DIM") x) slot))
                              (tflags (aref (,(s "TEX-FLAGS") x) slot))
                              (shape (cond ((and (= dim (gfx-code shade-dim dim-2d))
                                                 (logtest tflags +shade-sample-array+))
                                            isa.dxil:+dxil-shape-tex2darray+)
                                           ((= dim (gfx-code shade-dim dim-3d)) isa.dxil:+dxil-shape-tex3d+)
                                           ((= dim (gfx-code shade-dim dim-cube)) isa.dxil:+dxil-shape-texcube+)
                                           (t isa.dxil:+dxil-shape-tex2d+))))
                         (declare (type u8 dim shape))
                         (isa.dxil:dxil-add-res m isa.dxil:+dxil-res-srv+ srv-id slot shape 0)
                         (setf (aref (,(s "SRV-HANDLES") x) slot)
                               (isa.dxil:dxil-emit-create-handle m isa.dxil:+dxil-res-srv+ srv-id slot))
                         (setq srv-id (+ srv-id 1))
                         (when (= (aref (,(s "TEX-NEED-SMP") x) slot) 1)
                           (isa.dxil:dxil-add-res m isa.dxil:+dxil-res-smp+ smp-id slot 0
                                                  (aref (,(s "TEX-NEED-CMP") x) slot))
                           (setf (aref (,(s "SMP-HANDLES") x) slot)
                                 (isa.dxil:dxil-emit-create-handle m isa.dxil:+dxil-res-smp+ smp-id slot))
                           (setq smp-id (+ smp-id 1))))))
                   (dotimes (r ,gcount)
                     (when (= (aref (,(s "GPR-USED") x) r) 1)
                       (setf (aref (,(s "GPR") x) r) (isa.dxil:dxil-emit-alloca m isa.dxil:+ty-i32+))))
                   (dotimes (u ,(max uf-count 1))
                     (when (= (aref (,(s "UF-USED") x) u) 1)
                       (setf (aref (,(s "UFS") x) u) (isa.dxil:dxil-emit-alloca m isa.dxil:+ty-i32+))))
                   (dotimes (k ,(max nslots 1))
                     (when (= (aref (,(s "SLOT-USED") x) k) 1)
                       (setf (aref (,(s "SLOTS") x) k) (isa.dxil:dxil-emit-alloca m isa.dxil:+ty-i32+))))
                   (dotimes (o ,(max out-count 1))
                     (when (= (aref (,(s "OUT-USED") x) o) 1)
                       (setf (aref (,(s "OUTS") x) o) (isa.dxil:dxil-emit-alloca m isa.dxil:+ty-i32+))))
                   (when (= (,(s "ANY-DYNAMIC") x) 1)
                     (setf (,(s "DEPTH") x) (isa.dxil:dxil-emit-alloca m isa.dxil:+ty-i32+))
                     (isa.dxil:dxil-emit-store m (,(s "DEPTH") x) c0)
                     (dotimes (k ,(max dyn-size 1))
                       (setf (aref (,(s "DKIND") x) k) (isa.dxil:dxil-emit-alloca m isa.dxil:+ty-i32+)
                             (aref (,(s "DTARGET") x) k) (isa.dxil:dxil-emit-alloca m isa.dxil:+ty-i32+))
                       (isa.dxil:dxil-emit-store m (aref (,(s "DKIND") x) k) c0)
                       (isa.dxil:dxil-emit-store m (aref (,(s "DTARGET") x) k) c0)))
                   (if (= (,(s "HARNESS") x) 1)
                       (,(s "HARNESS-INIT") x)
                       (progn
                         (dotimes (r ,gcount)
                           (when (/= (aref (,(s "GPR") x) r) 0) (isa.dxil:dxil-emit-store m (aref (,(s "GPR") x) r) c0)))
                         (dotimes (u ,(max uf-count 1))
                           (when (/= (aref (,(s "UFS") x) u) 0) (isa.dxil:dxil-emit-store m (aref (,(s "UFS") x) u) c0)))))
                   (dotimes (k ,(max nslots 1))
                     (when (/= (aref (,(s "SLOTS") x) k) 0)
                       (unless (= (,(s "HARNESS") x) 1)
                         (isa.dxil:dxil-emit-store m (aref (,(s "SLOTS") x) k) c0))))
                   (dotimes (o ,(max out-count 1))
                     (when (/= (aref (,(s "OUTS") x) o) 0) (isa.dxil:dxil-emit-store m (aref (,(s "OUTS") x) o) c0)))
                   (isa.dxil:dxil-emit-br m 1)
                   nil))

               (defun ,(s "WALK") (x)
                 (declare (type ,(s "XL") x))
                 (let ((np (min (,(s "PARTS") x) 4)))
                   (declare (type u32 np))
                   (dotimes (k np)
                     (when (= (,(s "WHY") x) 0)
                       (setf (,(s "CUR-PART") x) k)
                       (,(s "FLOW") x (aref (,(s "PART-END") x) k) (aref (,(s "PART-ENTRY") x) k))
                       (let ((last 0))
                         (declare (type u32 last))
                         (dotimes (b (,(s "EXITB") x))
                           (setq last (max last (aref (,(s "B-END") x) b))))
                         (setf (aref (,(s "PART-LAST") x) k) last)))))
                 nil)

               (defun ,(s "TRANSLATE-ENV") (x harness)
                 (declare (type ,(s "XL") x) (type u1 harness))
                 (let* ((m (,(s "M") x))
                        (dx-stage (cond ((= harness 1) isa.dxil:+dxil-stage-cs+)
                                        ((= (,(s "STAGE") x) (gfx-code shade-stage vertex)) isa.dxil:+dxil-stage-vs+)
                                        ((= (,(s "STAGE") x) (gfx-code shade-stage fragment)) isa.dxil:+dxil-stage-ps+)
                                        (t isa.dxil:+dxil-stage-cs+))))
                   (declare (type isa.dxil:dxil-module m) (type u8 dx-stage))
                   (setf (,(s "HARNESS") x) harness
                         (,(s "WHY") x) 0 (,(s "FAIL-PC") x) 0 (,(s "FAIL-OP") x) -1 (,(s "COUNT") x) 0
                         (,(s "FLOATS") x) 0 (,(s "RELAXED") x) 0 (,(s "BANK-MASK") x) 0
                         (,(s "TEX-USED") x) 0 (,(s "TEX-ID") x) 0
                         (,(s "WIN-USED") x) 0 (,(s "WIN-HANDLE") x) 0
                         (,(s "DYNAMIC") x) 0 (,(s "ANY-DYNAMIC") x) 0)
                   (dotimes (i ,gcount) (setf (aref (,(s "GPR") x) i) 0 (aref (,(s "GPR-USED") x) i) 0))
                   (dotimes (i ,(max uf-count 1)) (setf (aref (,(s "UFS") x) i) 0 (aref (,(s "UF-USED") x) i) 0))
                   (dotimes (i ,(max nslots 1)) (setf (aref (,(s "SLOTS") x) i) 0 (aref (,(s "SLOT-USED") x) i) 0))
                   (dotimes (i ,(max out-count 1)) (setf (aref (,(s "OUTS") x) i) 0 (aref (,(s "OUT-USED") x) i) 0))
                   (dotimes (i 64) (setf (aref (,(s "BANKS") x) i) 0))
                   (dotimes (i 20)
                     (setf (aref (,(s "TEX-WORD") x) i) #xFFFFFFFF
                           (aref (,(s "TEX-BINDLESS") x) i) 0
                           (aref (,(s "TEX-DIM") x) i) 0
                           (aref (,(s "TEX-FLAGS") x) i) 0
                           (aref (,(s "TEX-HAS-DIM") x) i) 0
                           (aref (,(s "TEX-NEED-SMP") x) i) 0
                           (aref (,(s "TEX-NEED-CMP") x) i) 0
                           (aref (,(s "SRV-HANDLES") x) i) 0
                           (aref (,(s "SMP-HANDLES") x) i) 0))
                   ;; Pass 1: discover control flow and record live allocas/CBVs/output flags
                   (setf (,(s "DRY") x) 1)
                   (,(s "WALK") x)
                   (unless (= (,(s "WHY") x) 0)
                     (return-from ,(s "TRANSLATE-ENV") 0))
                   ;; Pass 2: build DXIL module in Entry Block 0 + body blocks + exit block
                   (isa.dxil:dxil-init-stage m dx-stage)
                   (when (and (= harness 0) (/= dx-stage isa.dxil:+dxil-stage-cs+))
                     (,(s "SETUP-GFX-SIGS") x))
                   (,(s "ENTRY-BLOCK") x)
                   (setf (,(s "DRY") x) 0)
                   (,(s "WALK") x)
                   (when (/= (,(s "WHY") x) 0)
                     (return-from ,(s "TRANSLATE-ENV") 0))
                   (when (= (isa.dxil:dxm-overflow m) 1)
                     (,(s "FAIL") x ,+dxilxl-why-room+)
                     (return-from ,(s "TRANSLATE-ENV") 0))
                   (let ((k (isa.dxil:dxil-finish m)))
                     (when (or (= k 0) (= (isa.dxil:dxm-overflow m) 1))
                       (,(s "FAIL") x ,+dxilxl-why-room+)
                       (return-from ,(s "TRANSLATE-ENV") 0))
                     (setf (,(s "COUNT") x) k)
                     k)))

               (defun ,(s "TRANSLATE") (x n entry harness)
                 (declare (type ,(s "XL") x) (type u32 n entry) (type u1 harness))
                 (setf (,(s "PARTS") x) 1 (aref (,(s "PART-ENTRY") x) 0) entry (aref (,(s "PART-END") x) 0) n)
                 (,(s "TRANSLATE-PARTS") x harness))

               (defun ,(s "TRANSLATE-PARTS") (x harness)
                 (declare (type ,(s "XL") x) (type u1 harness))
                 (let ((k 0) (count 0))
                   (declare (type u8 k) (type u32 count))
                   (loop
                     (setf (,(s "ENV") x) k)
                     (setq count (,(s "TRANSLATE-ENV") x harness))
                     (when (or (/= count 0) (>= (+ k 1) ,(length entries))
                               (not (or (= (,(s "WHY") x) ,+dxilxl-why-plan+)
                                        (= (,(s "WHY") x) ,+dxilxl-why-float+))))
                       (return count))
                     (setq k (+ k 1))))))))))))
