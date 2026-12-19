;;;; grvxl.lisp - unified host-neutral GPU shader translator front end: gpuxl/gpuxlf -> core:grv RVSDG graphs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Replaces bespoke per-IR run-time translators (rdnaxl.lisp, dxilxl.lisp/dxilxlf.lisp, and next spvxl.lisp)
;;;; with one host-neutral front end over gpuxl.lisp and gpuxlf.lisp:
;;;;   1. Build time: DEFINE-GRV-TRANSLATOR searches the guest ISA's DEFINSN semantics against core:grv's own
;;;;      declared node kinds (:grv-gpu-int, :grv-gpu-mem, :grv-gpu-float*, built from core:grv's kinds and
;;;;      host-gpu.lisp's scalar guest view) and compiles each instruction into gpuxl step-table rows.
;;;;   2. Run time (static Lisp, C99-lowerable):
;;;;      - Pass 1 (dry = 1): walks control flow across all shader parts (gpuxlf.lisp), discovers blocks and
;;;;        dynamic control stacks, validates plans/banks/textures/stage I/O, and records touched/written state.
;;;;      - Pass 2 (dry = 0): builds a pure SSA core:grv RVSDG graph (straight-line SSA for single-block parts,
;;;;        or a single theta loop with a balanced binary gamma block dispatcher carrying only the written guest
;;;;        state + dynamic CRS stack for arbitrary multi-block CFGs, loops, switches, and multi-part shaders).
;;;;      - Hands the finished core:grv graph to the selected grv back end (:rdna -> grvrdna-compile;
;;;;        :dxil -> grvdxil-compile-iface; extensible to :spv / :sm89 / :adreno).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(grv-gpu-int-tiles grv-gpu-window-tiles grv-gpu-mem-tiles grv-gpu-float-tiles
            grv-gpu-int-host grv-gpu-float-host
            define-grv-translator define-rdna-translator define-dxil-translator
            define-sm89-translator define-grv-stage-translator))

  ;; ---- build time: host-neutral core:grv GPU host views -------------------------------------------

  (defvar *grv-gpu-int-tiles* nil)
  (defvar *grv-gpu-window-tiles* nil)
  (defvar *grv-gpu-mem-tiles* nil)
  (defvar *grv-gpu-float-tiles* nil)

  (defun grv-gpu-int-tiles ()
    "32-bit integer and boolean core:grv kinds (from GRV-OP-TILES) plus bounded bitfield aliases as 1-lane GPU tiles."
    (or *grv-gpu-int-tiles*
        (setq *grv-gpu-int-tiles*
              (append
               (loop for tl in (grv-op-tiles)
                     when (and (member (getf tl :rkind) '(:u32 :bool))
                               (every (lambda (k) (member k '(:u32 :bool))) (getf tl :okinds))
                               (not (member (getf tl :op) '("udiv" "urem" "sdiv" "srem") :test #'string=)))
                       collect (append tl (list :lanes 1)))
               (list
                (list :op "ubfe" :rkind :u32 :params '(a o w) :okinds '(:u32 :u32 :u32) :lanes 1
                      :body '(if (or (= w 0) (> o 31) (> w 31) (> (+ o w) 32)) (undefined 32)
                                 (bit-field a o w)))
                (list :op "ibfe" :rkind :u32 :params '(a o w) :okinds '(:u32 :u32 :u32) :lanes 1
                      :body '(if (or (= w 0) (> o 31) (> w 31) (> (+ o w) 32)) (undefined 32)
                                 (wrap 32 (sext w (bit-field a o w))))))))))

  (defun grv-gpu-window-tiles ()
    "Host-neutral 32-bit word-aligned global memory window load/store tiles."
    (or *grv-gpu-window-tiles*
        (setq *grv-gpu-window-tiles*
              (list (list :op '(:window :load) :rkind :u32 :params '(addr) :okinds '(:u32) :lanes 1
                          :body '(le-mem 32 (logand (wrap 32 addr) #xFFFFFFFC)))
                    (list :op '(:window :store) :rkind :effect :params '(addr value) :okinds '(:u32 :u32) :lanes 1
                          :body '(le-store 32 (logand (wrap 32 addr) #xFFFFFFFC) (wrap 32 value)))))))

  (defun grv-gpu-mem-tiles ()
    "32-bit integer core:grv tiles plus global window load/store tiles."
    (or *grv-gpu-mem-tiles*
        (setq *grv-gpu-mem-tiles* (append (grv-gpu-int-tiles) (grv-gpu-window-tiles)))))

  (defun grv-gpu-float-body (body params okinds rkind fenv)
    "Normalize float kind BODY under FENV (:denorm :preserve or :flush) for host-neutral tile matching."
    (let ((b body))
      (when (eq (getf fenv :denorm) :flush)
        (let ((subs (loop for p in params for k in okinds when (eq k :f32) collect (cons p `(fdaz :f32 ,p)))))
          (when subs (setq b (sublis subs b))))
        (when (eq rkind :f32) (setq b `(fftz :f32 ,b))))
      (canon (apply-gpu-float-rules (float-literals b)))))

  (defun grv-gpu-float-kind-sig (name type params)
    "Result and operand tile kinds (:f32/:u32/:bool) for float core:grv kind NAME."
    (cond ((member name '("i2f" "u2f" "h2f") :test #'string=) (values :f32 '(:u32)))
          ((member name '("f2i" "f2u" "f2h") :test #'string=) (values :u32 '(:f32)))
          ((eq type :bool) (values :bool (mapcar (constantly :f32) params)))
          (t (values :f32 (mapcar (constantly :f32) params)))))

  (defun grv-gpu-float-tiles (fenv)
    "Host-neutral f32 core:grv kinds under FENV plus fabs, f32 select, zero-cost bitcast, and texture tiles."
    (or (cdr (assoc fenv *grv-gpu-float-tiles* :test #'equal))
        (let ((tiles nil))
          (dolist (entry (grv-kind-list))
            (let* ((op (first entry)) (p (rest entry))
                   (tp (getf p :type)) (params (getf p :params)) (okinds (getf p :okinds)))
              (when (and (getf p :float) (getf p :fold) params
                         (member (getf p :set) '(:base :lift))
                         (member tp '(:u32 :bool))
                         (every (lambda (k) (eq k :u32)) okinds)
                         (not (member op '("fpack-unorm8" "funpack-unorm8" "fpow") :test #'string=)))
                (multiple-value-bind (rk oks) (grv-gpu-float-kind-sig op tp params)
                  (let* ((raw (getf p :body))
                         (body (grv-gpu-float-body raw params oks rk fenv)))
                    (push (list :op op :rkind rk :params params :okinds oks :lanes 1 :body body) tiles)
                    ;; Also expose explicit NaN-propagating min/max form matching core's fminnum/fmaxnum
                    (when (member op '("fmin" "fmax") :test #'string=)
                      (let* ((cmp (if (string= op "fmin") '(flt :f32 b a) '(flt :f32 a b)))
                             (alt `(if (fnan-p :f32 a) b (if (fnan-p :f32 b) a (if (= ,cmp 1) b a)))))
                        (push (list :op op :rkind rk :params '(a b) :okinds '(:f32 :f32) :lanes 1
                                    :body (grv-gpu-float-body alt '(a b) '(:f32 :f32) rk fenv))
                              tiles))))))))
          (let ((out (append
                      (nreverse tiles)
                      (list
                       (list :op :fabs :rkind :f32 :params '(a) :okinds '(:f32) :lanes 1
                             :body (grv-gpu-float-body '(fabs :f32 a) '(a) '(:f32) :f32 fenv))
                       (list :op "select" :rkind :f32 :params '(c a b) :okinds '(:bool :f32 :f32) :lanes 1
                             :body '(if (= c 1) a b))
                       (list :op :bitcast :rkind :u32 :params '(a) :okinds '(:f32) :lanes 1
                             :body '(wrap 32 a)))
                      (gpu-tex-tiles))))
            (push (cons fenv out) *grv-gpu-float-tiles*)
            out))))

  (defun grv-gpu-cost (op kind)
    "Uniform tile cost for host-neutral core:grv selection (zero cost for bitcast identity)."
    (declare (ignore kind))
    (if (eq op :bitcast) 0 1))

  (defun grv-gpu-alternatives (expr kind)
    "Host-neutral core:grv scalar alternatives over GPU-DXIL-BIT-ALTERNATIVES."
    (let ((base (gpu-dxil-bit-alternatives expr kind)))
      (when (consp expr)
        (cond
          ;; Integer/bool comparisons: flip > and >= to < and <=, bool = and /= to bxor/bnot
          ((and (eq (car expr) 'b2i) (= (length expr) 2) (consp (second expr)))
           (let ((c (second expr)))
             (case (first c)
               (>  (when (= (length c) 3) (push `(b2i (< ,(third c) ,(second c))) base)))
               (>= (when (= (length c) 3) (push `(b2i (<= ,(third c) ,(second c))) base)))
               (=  (when (and (= (length c) 3) (eql (uwidth (second c)) 1) (eql (uwidth (third c)) 1))
                     (push `(logxor (logxor ,(second c) ,(third c)) 1) base)))
               (/= (when (and (= (length c) 3) (eql (uwidth (second c)) 1) (eql (uwidth (third c)) 1))
                     (push `(logxor ,(second c) ,(third c)) base)))
               (fnan-p (when (and (= (length c) 3) (eq (second c) :f32))
                         (push `(logxor (feq :f32 ,(third c) ,(third c)) 1) base)))
               (finf-p (when (and (= (length c) 3) (eq (second c) :f32))
                         (push `(b2i (= (logand ,(third c) #x7FFFFFFF) #x7F800000)) base))))))
          ;; clz / ctz -> core:grv clz / popcnt
          ((and (eq (car expr) 'clz) (eql (second expr) 32) (= (length expr) 3))
           (push `(- 32 (integer-length ,(third expr))) base))
          ((and (eq (car expr) 'ctz) (eql (second expr) 32) (= (length expr) 3))
           (let ((v (third expr)))
             (push `(logcount (logand (wrap 32 (lognot ,v)) (wrap 32 (- ,v 1)))) base)))
          ;; Unordered float test -> NaN(a) | NaN(b)
          ((and (eq (car expr) 'funord) (eq (second expr) :f32) (= (length expr) 4))
           (let ((a (third expr)) (b (fourth expr)))
             (push `(logior (logxor (feq :f32 ,a ,a) 1) (logxor (feq :f32 ,b ,b) 1)) base)))
          ;; Flushed NaN/Inf predicates strip redundant fdaz
          ((and (eq (car expr) 'fnan-p) (eq (second expr) :f32) (= (length expr) 3)
                (consp (third expr)) (eq (car (third expr)) 'fdaz) (= (length (third expr)) 3))
           (push `(fnan-p :f32 ,(third (third expr))) base))
          ;; Guarded fcvt-to-int -> core:grv's saturating f2u / f2i
          ((and (eq kind :u32) (eq (car expr) 'if) (= (length expr) 4)
                (mentions-p expr '(fcvt-to-int)))
           (let ((f (find-if (lambda (x) (and (consp x) (eq (car x) 'fcvt-to-int)))
                             (list (third expr) (fourth expr)))))
             (when (and f (eq (second f) :f32) (eq (third f) :rtz))
               (cond ((and (eql (fifth f) 0) (eql (sixth f) 4294967295))
                      (push `(fcvt-to-int :f32 :rtz ,(fourth f) 0 4294967295) base))
                     ((and (eql (fifth f) -2147483648) (eql (sixth f) 2147483647))
                      (push `(wrap 32 (fcvt-to-int :f32 :rtz ,(fourth f) -2147483648 2147483647)) base))))))))
      base))

  (defun grv-gpu-any-nan-alternatives (expr kind)
    "GRV-GPU-ALTERNATIVES plus :any-nan FLOAT-RELAXATIONS and fsub(-0.0, a)."
    (let ((out (append (float-relaxations expr) (grv-gpu-alternatives expr kind))))
      (when (and (eq kind :f32) (consp expr) (eq (car expr) 'logxor)
                 (= (length expr) 3) (eql (third expr) #x80000000))
        (push `(fsub :f32 :rne #x80000000 ,(second expr)) out))
      out))

  (defun grv-gpu-int-host ()
    "Host table of the host-neutral 32-bit integer core:grv lane view (:grv-gpu-int)."
    (list :tiles #'grv-gpu-int-tiles :leaf-p #'gpu-scalar-leaf-p :cost #'grv-gpu-cost
          :operand #'gpu-operand-value :write-kind #'gpu-scalar-write-kind
          :unify-hook #'grv-op-unify-hook :alternatives #'grv-gpu-alternatives))

  (define-isel-host :grv-gpu-int
    :tiles grv-gpu-int-tiles :leaf-p gpu-scalar-leaf-p :cost grv-gpu-cost
    :operand gpu-operand-value :write-kind gpu-scalar-write-kind
    :unify-hook grv-op-unify-hook :alternatives grv-gpu-alternatives)

  (define-isel-host :grv-gpu-mem
    :tiles grv-gpu-mem-tiles :leaf-p gpu-scalar-leaf-p :cost grv-gpu-cost
    :operand gpu-operand-value :write-kind gpu-scalar-write-kind
    :unify-hook grv-op-unify-hook :alternatives grv-gpu-alternatives
    :memory (:order :le :read le-mem :write le-store :address-width 32))

  (defun grv-gpu-float-host (fenv &optional (policy :exact))
    "Host table of host-neutral core:grv integer + window + float + texture tiles under FENV and POLICY."
    (check-type policy (member :exact :any-nan))
    (list :fenv fenv :policy policy
          :tiles (lambda () (append (grv-gpu-mem-tiles) (grv-gpu-float-tiles fenv)))
          :leaf-p #'gpu-scalar-leaf-p :cost #'grv-gpu-cost :operand #'gpu-operand-value
          :bind-target #'gpu-scalar-bind-target :write-kind #'gpu-scalar-write-kind
          :unify-hook #'grv-op-unify-hook
          :memory '(:order :le :read le-mem :write le-store :address-width 32)
          :alternatives (ecase policy
                          (:exact #'grv-gpu-alternatives)
                          (:any-nan #'grv-gpu-any-nan-alternatives))))

  (dolist (spec '((:grv-gpu-float :preserve :exact)
                  (:grv-gpu-float-flush :flush :exact)
                  (:grv-gpu-float-any :preserve :any-nan)
                  (:grv-gpu-float-flush-any :flush :any-nan)))
    (let ((h (cons (first spec)
                   (grv-gpu-float-host (list :denorm (second spec) :nan :preserve) (third spec)))))
      (setq *isel-hosts* (cons h (remove (car h) *isel-hosts* :key #'car)))))

  (defun grvxl-resolve-host (h)
    "Map legacy per-IR GPU host keywords (:dxil-gpu, :dxil-float*) to host-neutral :grv-gpu-* hosts."
    (case h
      (:dxil-gpu :grv-gpu-mem)
      (:dxil-float :grv-gpu-float)
      (:dxil-float-flush :grv-gpu-float-flush)
      (:dxil-float-any :grv-gpu-float-any)
      (:dxil-float-flush-any :grv-gpu-float-flush-any)
      (otherwise h)))

  (defun grvxl-entries (hosts)
    "Resolve HOSTS into (name table fenv policy) tuples."
    (loop for raw in hosts
          for h = (grvxl-resolve-host raw)
          for table = (if (keywordp h) (isel-host h) h)
          collect (list h table (getf table :fenv) (or (getf table :policy) :exact))))

  (defun grvxl-array-banks (decl max-banks)
    (let ((n (or (getf (cdr decl) :banks) max-banks)))
      (and (integerp n) (<= 1 n 18) n)))

  (defun grvxl-array-cost (decl)
    (if (grvxl-array-banks decl 4) 4 1000000))

  ;; ---- build time: gpuxl emitter hooks onto core:grv ----------------------------------------------

  (defun grvxl-float-op-p (key)
    "True when operation KEY computes with or produces a float."
    (destructuring-bind (op kind nargs) key
      (declare (ignore nargs))
      (or (eq kind :f32)
          (eq op :fabs)
          (and (consp op) (eq (car op) :tex) (not (eq (second op) :query)))
          (and (stringp op) (grv-kind-prop op :float) t))))

  (defun grvxl-leaf-form (name x kind arrays)
    "Form emitting an encoded core:grv node (+ id 1, 0 = none) for gpuxl leaf X of KIND."
    (flet ((s (suffix) (gpuxl-sym name suffix)))
      (cond ((eq kind :handle) (gpuxl-common-leaf-form name x kind arrays))
            ((and (eq kind :f32) (integerp x))
             `(progn (setf (,(s "FLOATS") x) 1) (,(s "CONST-U32") x ,(ldb (byte 32 0) x))))
            ((eq kind :f32)
             `(progn (setf (,(s "FLOATS") x) 1) ,(grvxl-leaf-form name x :u32 arrays)))
            ((integerp x)
             (if (eq kind :bool)
                 `(,(s "CONST-BOOL") x ,(if (= x 0) 0 1))
                 `(,(s "CONST-U32") x ,(ldb (byte 32 0) x))))
            (t (or (gpuxl-common-leaf-form name x kind arrays :io-p (not (null *gpuxl-io*)))
                   (if (eq kind :bool)
                       `(,(s "CONST-BOOL") x (if (= ,x 0) 0 1))
                       `(,(s "CONST-U32") x (wrap 32 ,x))))))))

  (defun grvxl-op-form (name key)
    "Form emitting one core:grv step operation KEY = (op kind nargs) -> encoded node id (+ id 1)."
    (destructuring-bind (op kind nargs) key
      (declare (ignore kind))
      (flet ((s (suffix) (gpuxl-sym name suffix)))
        (cond
          ((eq op :bitcast) 'a)
          ((eq op :fabs)
           `(if (= (,(s "DRY") x) 1) 1 (+ 1 (grv "and" (- a 1) (grv "const" :imm #x7FFFFFFF)))))
          ((and (consp op) (eq (car op) :window))
           (if (eq (second op) :load)
               `(,(s "WINDOW-LOAD") x a)
               `(,(s "WINDOW-STORE") x a b)))
          ((and (consp op) (eq (car op) :array))
           (let ((k (position (second op) *gpuxl-arrays* :key #'car)))
             (unless k (error "define-grv-translator ~S: undeclared array ~S" name (second op)))
             `(,(s "ARRAY-AT") x ,k a)))
          ((and (consp op) (eq (car op) :tex))
           (destructuring-bind (what dim mode flags comp) (cdr op)
             (let ((wcode (ecase what (:sample 0) (:fetch 1) (:gather 2) (:query 3)))
                   (rest-args (loop for sym in (subseq '(b c d e f) 0 (max 0 (- nargs 1)))
                                    collect `(if (= ,sym 0) 0 (- ,sym 1)))))
               `(,(s "TEX") x ,wcode ,dim ,mode ,flags ,comp a
                 ,@rest-args ,@(make-list (max 0 (- 5 (max 0 (- nargs 1)))) :initial-element 0)))))
          (t
           (let ((args (loop for sym in (subseq '(a b c d e f) 0 nargs) collect `(- ,sym 1))))
             `(if (= (,(s "DRY") x) 1)
                  1
                  (+ 1 (grv ,op ,@args)))))))))

  (defun grvxl-emitter ()
    "GPUXL emitter hooks for building core:grv RVSDG nodes."
    (list :leaf-form #'grvxl-leaf-form
          :bind (lambda (name) (declare (ignore name)) nil)
          :declare nil
          :bound nil
          :begin (lambda (name) `((setf (,(gpuxl-sym name "TEX-ID") x) 0)))))

  ;; ---- build time: control-flow forms over gpuxlf.lisp --------------------------------------------

  (defun grvxl-flow-slots (code-words stack)
    (let ((size (if stack (eval (getf stack :size)) 0)))
      `(,@(gpuxlf-slots code-words)
        (cnd 0 :type u32) (sel 0 :type u32) (next-blk 0 :type u32) (lastb 0 :type u32)
        (depth 0 :type u32)
        ,(gpuxl-arr-slot 'dstack :u32 (+ 1 (* 2 (max size 1)))))))

  (defun grvxl-flow-forms (name isa host tilings arrays skip decode bytes gzero &key allow-discard allow-dynamic)
    (let* ((stack (core::find-stack isa nil))
           (size (if (and allow-dynamic stack) (eval (getf stack :size)) 0))
           (disc (and allow-discard (gpuxl-discard-slot isa)))
           (disc-k (and disc (gpuxl-slot-index name disc))))
      (multiple-value-bind (shared flow) (gpuxlf-forms name isa host tilings arrays skip decode bytes gzero)
        (values
         (append
          shared
          (xlf-rename
           name
           `((defun xl-bool (x u)
               "Convert encoded u32/bool grv node ref U (+ id 1) to a raw core:grv +grv-bool+ node id."
               (declare (type xl-xl x) (type u32 u))
               (if (or (= (xl-dry x) 1) (= u 0))
                   0
                   (let ((n (- u 1)))
                     (declare (type u32 n))
                     (if (= (aref *grv-type* n) +grv-bool+)
                         n
                         (grv "ne" n (grv "const" :imm 0))))))

             (defun xl-cond-id (x index word pc eff c)
               "Encoded (+ 1 id) core:grv +grv-bool+ node of INDEX's guard AND condition of EFF (C static)."
               (declare (type xl-xl x) (type s32 index) (type (unsigned-byte ,(* 8 bytes)) word) (type u64 pc)
                        (type u8 eff) (type s64 c))
               (let* ((g-ref (if (= (xl-guard-static word) -1) (xl-guard-emit x word) 0))
                      (c-ref (if (= c -1) (xl-cond-emit x index word pc eff) 0)))
                 (declare (type u32 g-ref c-ref))
                 (if (= (xl-dry x) 1)
                     0
                     (let ((gb (if (/= g-ref 0) (xl-bool x g-ref) +grv-none+))
                           (cb (if (/= c-ref 0) (xl-bool x c-ref) +grv-none+)))
                       (declare (type u32 gb cb))
                       (+ 1 (cond ((and (/= gb +grv-none+) (/= cb +grv-none+)) (grv "band" gb cb))
                                  ((/= gb +grv-none+) gb)
                                  ((/= cb +grv-none+) cb)
                                  (t (grv-make (grv-kind "const") +grv-bool+ 1 0 0 0 0))))))))

             (defun xl-select (x c a b)
               "Encoded u32 grv select on encoded bool ref C (+ 1 id) between encoded refs A and B."
               (declare (type xl-xl x) (type u32 c a b))
               (if (= (xl-dry x) 1)
                   1
                   (+ 1 (grv "select" (- c 1) (- a 1) (- b 1)))))

             ,(gpuxlf-discard-form bytes disc-k '(xl-harness x) '(xl-const-u32 x 1))

             ,@(if (> size 0)
                   (gpuxlf-dyn-stack-forms
                    size :dry-p t
                    :dvar (lambda (k w) (if (= w 0) `(+ 1 ,k) `(+ ,(+ 1 size) ,k)))
                    :ld (lambda (p) `(aref (xl-dstack x) ,p))
                    :st (lambda (p v) `(setf (aref (xl-dstack x) ,p) ,v))
                    :c32 (lambda (v) `(grv "const" :imm ,v))
                    :c1 (lambda (v) `(+ 1 (grv-make (grv-kind "const") +grv-bool+ ,v 0 0 0 0)))
                    :cmp-eq (lambda (a b) `(+ 1 (grv "eq" ,a ,b)))
                    :cmp-ult (lambda (a b) `(+ 1 (grv "ult" ,a ,b)))
                    :band (lambda (a b) `(+ 1 (grv "band" (- ,a 1) (- ,b 1))))
                    :bor (lambda (a b) `(+ 1 (grv "bor" (- ,a 1) (- ,b 1))))
                    :add1 (lambda (a) `(grv "add" ,a (grv "const" :imm 1)))
                    :sel (lambda (c a b) `(grv "select" (- ,c 1) ,a ,b)))
                   '((defun xl-dyn-push (x c kind target)
                       (declare (type xl-xl x) (type u32 c kind target) (ignore x c kind target))
                       nil)
                     (defun xl-dyn-pop (x c kind next)
                       (declare (type xl-xl x) (type u32 c kind next) (ignore x c kind next))
                       (grv "const" :imm 0))))

             (defun xl-emit-block (x b n)
               "Emit guest basic block B into core:grv (or dry-run when XL-DRY=1) and set XL-NEXT-BLK."
               (declare (type xl-xl x) (type u32 b n))
               (let ((e (aref (xl-b-end x) b)))
                 (declare (type u32 e))
                 ,@(gpuxlf-block-body-forms
                    bytes skip '(xl-const-u32 x (xl-other x e))
                    :tail
                    `((when (= (xl-dry x) 0)
                        (cond ((= tm ,+xlt-none+) (setf (xl-next-blk x) (grv "const" :imm next)))
                              ((= tm ,+xlt-goto+)
                               (setf (xl-next-blk x)
                                     (grv "const" :imm (aref (xl-i-block x) (aref (xl-i-a x) e)))))
                              ((= tm ,+xlt-cond+)
                               (setf (xl-next-blk x)
                                     (grv "select" (- (xl-cnd x) 1)
                                          (grv "const" :imm (aref (xl-i-block x) (aref (xl-i-a x) e)))
                                          (grv "const" :imm next))))
                              ((= tm ,+xlt-cexit+)
                               (setf (xl-next-blk x)
                                     (grv "select" (- (xl-cnd x) 1)
                                          (grv "const" :imm (xl-exitb x))
                                          (grv "const" :imm next))))
                              ((= tm ,+xlt-pop+)
                               (setf (xl-next-blk x)
                                     (xl-dyn-pop x (if (= (aref (xl-i-c x) e) 1) 0 (xl-cnd x))
                                                 (aref (xl-i-a x) e) next)))
                              ((= tm ,+xlt-switch+)
                               (let ((first (aref (xl-i-vals x) e))
                                     (nc (aref (xl-i-nvals x) e))
                                     (nb-node (grv "const" :imm next))
                                     (sv (- (xl-sel x) 1)))
                                 (declare (type u32 first nc nb-node sv))
                                 (dotimes (k nc)
                                   (let* ((addr (aref (xl-vals x) (+ first k)))
                                          (rv (aref (xl-rvals x) (+ first k)))
                                          (tg (aref (xl-i-block x) (xl-index addr n))))
                                     (declare (type u32 addr rv tg))
                                     (setq nb-node (grv "select" (grv "eq" sv (grv "const" :imm rv))
                                                        (grv "const" :imm tg) nb-node))))
                                 (setf (xl-next-blk x) nb-node)))
                              (t (setf (xl-next-blk x) (grv "const" :imm (xl-exitb x)))))))))
               nil))))
         flow))))

  ;; ---- build time: backend compile form dispatch --------------------------------------------------

  (defun grvxl-backend-compile-form (name backend max-dwords any-nan-envs range)
    (flet ((s (suffix) (gpuxl-sym name suffix)))
      (ecase backend
        (:rdna
         `(progn
            (setq *grvrdna-no-params* 1)
            (let ((ndw (grvrdna-compile)))
              (declare (type u32 ndw))
              (setq *grvrdna-no-params* 0)
              (cond ((= ndw 0)
                     (,(s "FAIL") x (if (= *grvrdna-why* 1) ,+gpuxl-why-plan+ ,+gpuxl-why-room+)))
                    ((> ndw ,max-dwords)
                     (,(s "FAIL") x ,+gpuxl-why-room+))
                    (t
                     (dotimes (i ndw) (setf (aref (,(s "OUT") x) i) (aref *rd-code* i)))
                     (setf (,(s "COUNT") x) ndw
                           (,(s "VGPRS") x) *grvrdna-vgprs*
                           (,(s "SGPRS") x) *grvrdna-sgprs*))))))
        (:grv
         `(setf (,(s "COUNT") x) *grv-n*))
        (:sm89
         `(let ((ndw (grvsm89-compile-words)))
            (declare (type u32 ndw))
            (cond ((= ndw 0)
                   (,(s "FAIL") x (if (= *grvsm89-why-code* 2) ,+gpuxl-why-plan+ ,+gpuxl-why-room+)))
                  ((> ndw ,max-dwords)
                   (,(s "FAIL") x ,+gpuxl-why-room+))
                  (t
                   (dotimes (i ndw) (setf (aref (,(s "OUT") x) i) (grvsm89-word i)))
                   (setf (,(s "COUNT") x) ndw
                         (,(s "GPRS") x) (grvsm89-gpr-count))))))
        (:dxil
         (let ((cs (intern "+DXIL-STAGE-CS+" :isa.dxil))
               (vs (intern "+DXIL-STAGE-VS+" :isa.dxil))
               (ps (intern "+DXIL-STAGE-PS+" :isa.dxil)))
           `(let* ((dx-stage (cond ((= (,(s "HARNESS") x) 1) ,cs)
                                   ((= (,(s "STAGE") x) (gfx-code shade-stage vertex)) ,vs)
                                   ((= (,(s "STAGE") x) (gfx-code shade-stage fragment)) ,ps)
                                   (t ,cs)))
                   (rel ,(if any-nan-envs
                             `(if (or ,@(mapcar (lambda (e) `(= (,(s "ENV") x) ,e)) any-nan-envs)) 1 0)
                             0))
                   (nb (grvdxil-compile-iface dx-stage (,(s "IFACE") x) (,(s "IN-ATTR-TYPES") x)
                                              (,(s "OUT-RT-TYPES") x) (,(s "TEX-TYPES") x) rel ,range)))
              (declare (type u32 dx-stage rel nb))
              (if (= nb 0)
                  (,(s "FAIL") x (cond ((= *grvdxil-why* 1) ,+gpuxl-why-float+)
                                       ((= *grvdxil-why* 2) ,+gpuxl-why-plan+)
                                       ((= *grvdxil-why* 3) ,+gpuxl-why-range+)
                                       (t ,+gpuxl-why-room+)))
                  (progn
                    (when (> *gd-approx* 0)
                      (setf (,(s "RELAXED") x) (max (,(s "RELAXED") x) 1)))
                    (setf (,(s "COUNT") x) nb))))))))))

;;; ---- shared static-Lisp runtime helpers (C99-lowerable, shared across all grvxl translators) ---

(defun grvxl-in-i32-p (f stage in-attr-types slot)
  "1 when stage input SLOT of SHADE-IFACE F carries integer (i32/u32) data rather than float."
  (declare (type shade-iface f) (type u8 stage) (type u32 in-attr-types slot))
  (if (>= slot 32)
      0
      (let ((k (aref (sif-in-kind f) slot))
            (idx (aref (sif-in-index f) slot)))
        (declare (type u8 k idx))
        (cond ((or (= k (gfx-code shade-slot vertex-id))
                   (= k (gfx-code shade-slot instance-id))
                   (= k (gfx-code shade-slot front-facing)))
               1)
              ((and (= stage (gfx-code shade-stage vertex))
                    (= k (gfx-code shade-slot attribute))
                    (< idx 16)
                    (/= (logand (ash in-attr-types (- (* 2 idx))) 3) 0))
               1)
              (t 0)))))

(defun grvxl-tex-invalid-p (what dim mode flags frag int-p)
  "1 when texture operation (WHAT 0=sample,1=fetch,2=gather,3=query) violates resource/stage rules."
  (declare (type u32 what dim mode flags) (type u8 frag int-p))
  (if (or (and (/= int-p 0) (logtest flags +shade-sample-shadow+))
          (and (/= what 3) (logtest flags +shade-sample-array+) (/= dim (gfx-code shade-dim dim-2d)))
          (case what
            (0 (or (and (/= int-p 0) (= dim (gfx-code shade-dim dim-cube)))
                   (= mode (gfx-code shade-lod gradient))
                   (and (= frag 0) (= mode (gfx-code shade-lod bias)))))
            (1 (= dim (gfx-code shade-dim dim-cube)))
            (2 (or (= dim (gfx-code shade-dim dim-1d)) (= dim (gfx-code shade-dim dim-3d))))
            (t nil)))
      1 0))

(defun grvxl-array-at-cbank (nbanks shift mask max-words idx)
  "Emit core:grv select chain loading dword IDX from dynamic constant banks 0..NBANKS-1 -> raw grv node."
  (declare (type u32 nbanks shift mask max-words idx))
  (let* ((c0 (grv "const" :imm 0))
         (bank (grv "shr" idx (grv "const" :imm shift)))
         (w (grv "and" idx (grv "const" :imm mask)))
         (in-w (grv "ult" w (grv "const" :imm max-words)))
         (cw (grv "select" in-w w c0))
         (acc c0))
    (declare (type u32 c0 bank w in-w cw acc))
    (dotimes (b nbanks)
      (let ((val (grv "cbank" cw :imm b)))
        (declare (type u32 val))
        (setq acc (grv "select" (grv "eq" bank (grv "const" :imm b)) val acc))))
    (grv "select" in-w acc c0)))

;;; ---- build time: DEFINE-GRV-TRANSLATOR macro ---------------------------------------------------

(defmacro define-grv-translator (name &key isa (host :grv-gpu-int) hosts (backend :rdna)
                                           decode guard skip arrays io track-handle names
                                           (combine 2) (code-words 4096) (max-dwords 16384)
                                           (max-banks 2) (uniform-range 8256))
    "Generate a host-neutral static-Lisp run-time translator NAME from guest ISA onto core:grv, lowered by BACKEND."
    (let* ((combine (if (and combine (symbolp combine)) (symbol-value combine) combine))
           (entries (grvxl-entries (or hosts (list host))))
           (host-tab (second (first entries)))
           (rdna-p (eq backend :rdna))
           (arr-cost (if rdna-p (lambda (d) (declare (ignore d)) 4) #'grvxl-array-cost))
           (all-tilings (mapcar (lambda (e)
                                  (pair-search (format nil "grvxl ~(~A~) ~(~A~) ~(~A~)"
                                                       name (core::isa-key (core::find-isa isa)) (first e))
                                               (lambda ()
                                                 (guest-search isa (gpuxl-array-host (second e) arrays arr-cost)
                                                               :names names :combine combine))))
                                entries))
           (gpr (gpuxl-gpr-file isa))
           (gcount (core::rf-count gpr))
           (gzero (core::rf-zero gpr))
           (width (core::isa-width (core::find-isa isa)))
           (bytes (floor width 8))
           (end (gpuxl-end-slot isa))
           (*gpuxl-io* io)
           (*gpuxl-ufiles* (gpuxl-collect-ufiles isa io))
           (uf-count (reduce #'+ *gpuxl-ufiles* :key #'second :initial-value 0))
           (uf-zeros (loop for u in *gpuxl-ufiles* when (third u) collect (+ (fourth u) (third u))))
           (in-count (gpuxl-io-count isa (getf io :in)))
           (out-count (gpuxl-io-count isa (getf io :out)))
           (slots (remove-if (lambda (s) (or (eq (car s) 'npc) (and end (eq (car s) end))))
                             (guest-slots isa)))
           (nslots (length slots))
           (huf (min uf-count (max 0 (- 128 nslots 32))))
           (hregs (- 128 nslots huf))
           (disc (and (not rdna-p) (gpuxl-discard-slot isa)))
           (disc-k (and disc (position (symbol-name disc) slots :key (lambda (s) (symbol-name (car s))) :test #'string=)))
           (dyn-size (let ((st (core::find-stack isa nil))) (if (and (not rdna-p) st) (eval (getf st :size)) 0)))
           (any-nan-envs (loop for e in entries for i from 0 when (eq (fourth e) :any-nan) collect i))
           (tab (gpuxl-sym name "STEPS")))
      (let ((*gpuxl-slots* slots)
            (*gpuxl-arrays* arrays)
            (*gpuxl-rows* nil) (*gpuxl-ops* nil) (*gpuxl-max-steps* 1) (*gpuxl-max-tests* 1)
            (*gpuxl-emitter* (grvxl-emitter)))
        (multiple-value-bind (flow-forms flow)
            (grvxl-flow-forms name isa host-tab (first all-tilings) arrays skip decode bytes gzero
                              :allow-discard (not rdna-p) :allow-dynamic (not rdna-p))
          (multiple-value-bind (fns cases)
              (gpuxl-multi-host-emitters name isa entries all-tilings flow end arrays width
                                         #'gpu-float-insn-p
                                         (lambda (body pkg e)
                                           (declare (ignore e))
                                           (gpu-relaxed-p body pkg '("FAPPROX" "CANON" "FNEG"))))
            (let* ((guard-forms (gpuxl-guard-forms name (and guard (gpuxl-guard-plan isa host-tab guard)) arrays width))
                   (rows (reverse *gpuxl-rows*))
                   (ops (reverse *gpuxl-ops*))
                   (flat (or (loop for r in rows append r) (list 0 0 0 0 0 0 0)))
                   (msteps (max *gpuxl-max-steps* 1))
                   (mtests (max *gpuxl-max-tests* 1))
                   (arr-words (mapcar (lambda (d) (or (getf (cdr d) :bank-words) 16384)) arrays)))
              (flet ((s (suffix) (gpuxl-sym name suffix)))
                `(progn
                   (defstruct (,(s "XL") (:conc-name ,(intern (format nil "~A-" (symbol-name name)) :isel)))
                     ,@(when rdna-p `(,(gpuxl-arr-slot 'out :u32 max-dwords) (vgprs 1 :type u32) (sgprs 24 :type u32)))
                     ,@(when (eq backend :sm89) `(,(gpuxl-arr-slot 'out :u32 max-dwords) (gprs 0 :type u32)))
                     ,@(gpuxl-core-slots code-words width msteps mtests)
                     ,@(gpuxl-stage-slots gcount uf-count nslots in-count out-count :unit-count 20)
                     (harness 0 :type u1) (dry 0 :type u1) (any-dynamic 0 :type u1) (guard-node 0 :type u32)
                     ,(gpuxl-arr-slot 'gpr-used :u8 gcount) ,(gpuxl-arr-slot 'gpr-wr :u8 gcount)
                     ,(gpuxl-arr-slot 'uf-used :u8 (max uf-count 1)) ,(gpuxl-arr-slot 'uf-wr :u8 (max uf-count 1))
                     ,(gpuxl-arr-slot 'slot-used :u8 (max nslots 1)) ,(gpuxl-arr-slot 'slot-wr :u8 (max nslots 1))
                     ,(gpuxl-arr-slot 'out-used :u8 (max out-count 1)) ,(gpuxl-arr-slot 'out-wr :u8 (max out-count 1))
                     (in-attr-types 0 :type u32) (out-rt-types 0 :type u32) (tex-types 0 :type u64)
                     ,(gpuxl-arr-slot 'tex-dim :u8 20) ,(gpuxl-arr-slot 'tex-flags :u8 20)
                     ,(gpuxl-arr-slot 'tex-has-dim :u8 20) ,(gpuxl-arr-slot 'tex-key :u32 10)
                     (win-used 0 :type u1) ,(gpuxl-arr-slot 'win-lds :u32 64) (nwin-ld 0 :type u32)
                     (hbase 0 :type u32) (mem 0 :type u32) (cur-part 0 :type u8)
                     ,(gpuxl-arr-slot 'live-kind :u8 256) ,(gpuxl-arr-slot 'live-idx :u32 256)
                     (nvars 0 :type u32) ,(gpuxl-arr-slot 'save-vals :u32 3072)
                     ,@(grvxl-flow-slots code-words (and (not rdna-p) (core::find-stack isa nil))))

                   ,@(gpuxl-table-def-forms tab flat)

                   ,@(when (eq backend :dxil)
                       `((defun ,(s "WORDS") (x)
                           "Byte vector backing the finished DXBC+DXIL container."
                           (declare (type ,(s "XL") x) (ignore x))
                           (,(intern "DXM-OUT" :isa.dxil) *gd-m*))))

                   ,(gpuxl-fail-form name)

                   (defun ,(s "CONST-U32") (x v)
                     (declare (type ,(s "XL") x) (type u32 v))
                     (if (= (,(s "DRY") x) 1) 1 (+ 1 (grv "const" :imm v))))

                   (defun ,(s "CONST-BOOL") (x v)
                     (declare (type ,(s "XL") x) (type u32 v))
                     (if (= (,(s "DRY") x) 1)
                         1
                         (+ 1 (grv-make (grv-kind "const") +grv-bool+ (if (= v 0) 0 1) 0 0 0 0))))

                   (macrolet ((ssa-ld (arr used idx)
                                (list 'if (list '= (list ',(s "DRY") 'x) 1)
                                      (list 'progn (list 'setf (list 'aref (list used 'x) idx) 1) 1)
                                      (list '+ 1 (list 'aref (list arr 'x) idx))))
                              (ssa-st (arr used wr idx v)
                                (list 'if (list '= (list ',(s "DRY") 'x) 1)
                                      (list 'progn (list 'setf (list 'aref (list used 'x) idx) 1
                                                               (list 'aref (list wr 'x) idx) 1) 0)
                                      (list 'let (list (list 'nv (list '- v 1))
                                                       (list 'gn (list ',(s "GUARD-NODE") 'x)))
                                            '(declare (type u32 nv gn))
                                            (list 'setf (list 'aref (list arr 'x) idx)
                                                  (list 'if '(/= gn 0)
                                                        (list 'grv "select" '(- gn 1) 'nv (list 'aref (list arr 'x) idx))
                                                        'nv))
                                            0))))

                     (defun ,(s "GPR-LOAD") (x r)
                       (declare (type ,(s "XL") x) (type u32 r))
                       (cond ((>= r ,gcount) (,(s "FAIL") x ,+gpuxl-why-file+))
                             ,@(and gzero `(((= r ,gzero) (,(s "CONST-U32") x 0))))
                             (t (ssa-ld ,(s "GPR") ,(s "GPR-USED") r))))

                     (defun ,(s "GPR-STORE") (x r v)
                       (declare (type ,(s "XL") x) (type u32 r v))
                       (cond ((>= r ,gcount) (,(s "FAIL") x ,+gpuxl-why-file+))
                             ,@(and gzero `(((= r ,gzero) 0)))
                             (t (ssa-st ,(s "GPR") ,(s "GPR-USED") ,(s "GPR-WR") r v))))

                     (defun ,(s "UF-LOAD") (x fi r)
                       (declare (type ,(s "XL") x) (type u32 fi r) (ignorable x fi r))
                       ,(if *gpuxl-ufiles*
                            `(case fi
                               ,@(loop for (uname cnt z base) in *gpuxl-ufiles* for k from 0
                                       collect `(,k (cond ((>= r ,cnt) (,(s "FAIL") x ,+gpuxl-why-file+))
                                                          ,@(and z `(((= r ,z) (,(s "CONST-U32") x 0))))
                                                          (t (ssa-ld ,(s "UFS") ,(s "UF-USED") (+ ,base r))))))
                               (otherwise (,(s "FAIL") x ,+gpuxl-why-file+)))
                            `(,(s "FAIL") x ,+gpuxl-why-file+)))

                     (defun ,(s "UF-STORE") (x fi r v)
                       (declare (type ,(s "XL") x) (type u32 fi r v) (ignorable x fi r v))
                       ,(if *gpuxl-ufiles*
                            `(case fi
                               ,@(loop for (uname cnt z base) in *gpuxl-ufiles* for k from 0
                                       collect `(,k (cond ((>= r ,cnt) (,(s "FAIL") x ,+gpuxl-why-file+))
                                                          ,@(and z `(((= r ,z) 0)))
                                                          (t (ssa-st ,(s "UFS") ,(s "UF-USED") ,(s "UF-WR") (+ ,base r) v)))))
                               (otherwise (,(s "FAIL") x ,+gpuxl-why-file+)))
                            `(,(s "FAIL") x ,+gpuxl-why-file+)))

                     (defun ,(s "SLOT-LOAD") (x k)
                       (declare (type ,(s "XL") x) (type u32 k))
                       (if (>= k ,(max nslots 1))
                           (,(s "FAIL") x ,+gpuxl-why-file+)
                           (ssa-ld ,(s "SLOTS") ,(s "SLOT-USED") k)))

                     (defun ,(s "SLOT-STORE") (x k v)
                       (declare (type ,(s "XL") x) (type u32 k v))
                       (if (>= k ,(max nslots 1))
                           (,(s "FAIL") x ,+gpuxl-why-file+)
                           (ssa-st ,(s "SLOTS") ,(s "SLOT-USED") ,(s "SLOT-WR") k v)))

                     (defun ,(s "OUT-LOAD") (x i)
                       (declare (type ,(s "XL") x) (type u32 i))
                       (if (>= i ,(max out-count 1))
                           (,(s "FAIL") x ,+gpuxl-why-file+)
                           (ssa-ld ,(s "OUTS") ,(s "OUT-USED") i)))

                     (defun ,(s "OUT-STORE") (x i v)
                       (declare (type ,(s "XL") x) (type u32 i v))
                       (if (>= i ,(max out-count 1))
                           (,(s "FAIL") x ,+gpuxl-why-file+)
                           (ssa-st ,(s "OUTS") ,(s "OUT-USED") ,(s "OUT-WR") i v))))

                   (defun ,(s "IN-LOAD") (x i)
                     (declare (type ,(s "XL") x) (type u32 i))
                     (if (or (>= i ,(max in-count 1)) (= (,(s "HARNESS") x) 1) (= (aref (,(s "IN-MAP") x) i) 0))
                         (,(s "FAIL") x ,+gpuxl-why-interface+)
                         (let* ((e (- (aref (,(s "IN-MAP") x) i) 1))
                                (k (aref (,(s "IN-SCALE") x) i))
                                (slot0 (ash e -2))
                                (f (,(s "IFACE") x))
                                (is-i32 (grvxl-in-i32-p f (,(s "STAGE") x) (,(s "IN-ATTR-TYPES") x) slot0)))
                           (declare (type u32 e k slot0) (type shade-iface f) (type u8 is-i32))
                           (when (or (>= slot0 32) (= (aref (sif-in-kind f) slot0) (gfx-code shade-slot none)))
                             (return-from ,(s "IN-LOAD") (,(s "FAIL") x ,+gpuxl-why-interface+)))
                           (when (/= k 0)
                             (when (or (> k ,(max in-count 1)) (= (aref (,(s "IN-MAP") x) (- k 1)) 0))
                               (return-from ,(s "IN-LOAD") (,(s "FAIL") x ,+gpuxl-why-interface+)))
                             (let ((s2 (ash (- (aref (,(s "IN-MAP") x) (- k 1)) 1) -2)))
                               (declare (type u32 s2))
                               (when (or (>= s2 32) (= (aref (sif-in-kind f) s2) (gfx-code shade-slot none)))
                                 (return-from ,(s "IN-LOAD") (,(s "FAIL") x ,+gpuxl-why-interface+)))))
                           (when (= is-i32 0) (setf (,(s "FLOATS") x) 1))
                           (if (= (,(s "DRY") x) 1)
                               1
                               (let ((v (grv "input" :imm e)))
                                 (declare (type u32 v))
                                 (when (and (= is-i32 0) (/= k 0))
                                   (setq v (grv "fmul" v (grv "input" :imm (- (aref (,(s "IN-MAP") x) (- k 1)) 1)))))
                                 (+ 1 v))))))

                   (defun ,(s "ARRAY-LOAD") (x k index)
                     "Load static word INDEX from constant array K."
                     (declare (type ,(s "XL") x) (type u32 k index))
                     (let ((bw (case k ,@(loop for w in arr-words for i from 0 collect `(,i ,w)) (otherwise 0))))
                       (declare (type u32 bw))
                       (if (= bw 0)
                           (,(s "FAIL") x ,+gpuxl-why-range+)
                           (let ((bank (floor index bw)) (word (mod index bw)))
                             (declare (type u32 bank word))
                             (if ,(if rdna-p
                                      `(>= bank ,max-banks)
                                      `(or (>= (* word 4) ,uniform-range) (>= bank 20)))
                                 (,(s "FAIL") x ,+gpuxl-why-range+)
                                 (progn
                                   (setf (,(s "BANK-MASK") x) (logior (,(s "BANK-MASK") x) (ash 1 bank)))
                                   (if (= (,(s "DRY") x) 1)
                                       1
                                       ,(if rdna-p
                                            `(+ 1 (grv "load" (grv "state0" :imm (+ 1 bank))
                                                       (grv "const" :imm (* 4 word)) :imm (+ 1 bank)))
                                            `(+ 1 (grv "cbank" (grv "const" :imm word) :imm bank))))))))))

                   (defun ,(s "ARRAY-AT") (x k idx-ref)
                     "Load dynamic word IDX-REF from constant array K."
                     (declare (type ,(s "XL") x) (type u32 k idx-ref))
                     ,(if rdna-p
                          `(let ((bw (case k ,@(loop for w in arr-words for i from 0 collect `(,i ,w)) (otherwise 0))))
                             (declare (type u32 bw))
                             (if (= bw 0)
                                 (,(s "FAIL") x ,+gpuxl-why-range+)
                                 (if (= (,(s "DRY") x) 1)
                                     1
                                     (let* ((idx (- idx-ref 1)) (mask (- bw 1)) (sh (if (= bw 16384) 14 0))
                                            (off (grv "shl" (grv "and" idx (grv "const" :imm mask)) (grv "const" :imm 2)))
                                            (v0 (grv "load" (grv "state0" :imm 1) off :imm 1)))
                                       (declare (type u32 idx mask sh off v0))
                                       (if (and (> ,max-banks 1) (/= sh 0))
                                           (let* ((bk (grv "shr" idx (grv "const" :imm sh)))
                                                  (v1 (grv "load" (grv "state0" :imm 2) off :imm 2)))
                                             (declare (type u32 bk v1))
                                             (+ 1 (grv "select" (grv "eq" bk (grv "const" :imm 0)) v0 v1)))
                                           (+ 1 v0))))))
                          `(case k
                             ,@(loop for decl in arrays for i from 0
                                     for bw = (getf (cdr decl) :bank-words)
                                     for nb = (grvxl-array-banks decl max-banks)
                                     collect
                                     (if (and nb (integerp bw) (> bw 0) (= (logcount bw) 1))
                                         `(,i (if (= (,(s "DRY") x) 1)
                                                  (progn (dotimes (b ,nb)
                                                           (setf (,(s "BANK-MASK") x)
                                                                 (logior (,(s "BANK-MASK") x) (ash 1 b))))
                                                         1)
                                                  (+ 1 (grvxl-array-at-cbank ,nb ,(1- (integer-length bw))
                                                                             ,(1- bw) ,(floor uniform-range 4)
                                                                             (- idx-ref 1)))))
                                         `(,i (,(s "FAIL") x ,+gpuxl-why-range+))))
                             (otherwise (,(s "FAIL") x ,+gpuxl-why-range+)))))

                   (defun ,(s "FLUSH-WIN-LDS") (x)
                     "Order any pending window loads before a subsequent store or region close."
                     (declare (type ,(s "XL") x))
                     (let ((nl (,(s "NWIN-LD") x)))
                       (declare (type u32 nl))
                       (when (> nl 0)
                         (grv-stage 0 (,(s "MEM") x))
                         (dotimes (i nl) (grv-stage (+ 1 i) (aref (,(s "WIN-LDS") x) i)))
                         (setf (,(s "MEM") x) (grv-join (+ 1 nl)) (,(s "NWIN-LD") x) 0)))
                     nil)

                   (defun ,(s "WINDOW-LOAD") (x addr-ref)
                     (declare (type ,(s "XL") x) (type u32 addr-ref))
                     (if (= (,(s "DRY") x) 1)
                         (progn (setf (,(s "WIN-USED") x) 1) 1)
                         (let* ((wb (if (= (,(s "HARNESS") x) 1) 1 0))
                                (ld (grv "load" (,(s "MEM") x) (- addr-ref 1) :imm wb))
                                (nl (,(s "NWIN-LD") x)))
                           (declare (type u32 wb ld nl))
                           (when (>= nl 64) (,(s "FLUSH-WIN-LDS") x) (setq nl 0))
                           (setf (aref (,(s "WIN-LDS") x) nl) ld (,(s "NWIN-LD") x) (+ nl 1))
                           (+ 1 ld))))

                   (defun ,(s "WINDOW-STORE") (x addr-ref val-ref)
                     (declare (type ,(s "XL") x) (type u32 addr-ref val-ref))
                     (if (= (,(s "DRY") x) 1)
                         (progn (setf (,(s "WIN-USED") x) 1) 1)
                         (progn
                           (,(s "FLUSH-WIN-LDS") x)
                           (let ((wb (if (= (,(s "HARNESS") x) 1) 1 0))
                                 (m0 (,(s "MEM") x)) (gn (,(s "GUARD-NODE") x)))
                             (declare (type u32 wb m0 gn))
                             (if (= gn 0)
                                 (setf (,(s "MEM") x) (grv "store" m0 (- addr-ref 1) (- val-ref 1) :imm wb))
                                 (let ((rt (grv-region-open)))
                                   (declare (type u32 rt))
                                   (grv-stage 0 (grv "store" m0 (- addr-ref 1) (- val-ref 1) :imm wb))
                                   (grv-region-close rt 1)
                                   (let ((re (grv-region-open)))
                                     (declare (type u32 re))
                                     (grv-stage 0 m0)
                                     (grv-region-close re 1)
                                     (setf (,(s "MEM") x) (grv-out (grv-gamma (- gn 1) rt re) 0 +grv-state+))))))
                           1)))

                   ,@(gpuxl-handle-unit-forms name track-handle :tag-bit 0)

                   (defun ,(s "TEX-NOTE") (x what dim mode flags u)
                     "Record and validate Pass-1 resource requirements for texture op WHAT on 1-based unit U."
                     (declare (type ,(s "XL") x) (type u32 what dim mode flags u))
                     (when (or (= u 0) (> u 20))
                       (return-from ,(s "TEX-NOTE") (,(s "FAIL") x ,+gpuxl-why-texture+)))
                     (let* ((slot (- u 1))
                            (frag (if (= (,(s "STAGE") x) (gfx-code shade-stage fragment)) 1 0))
                            (f (,(s "IFACE") x))
                            (int-p (if (/= (logand (ash (,(s "TEX-TYPES") x) (- (* 2 slot))) 3) 0) 1 0)))
                       (declare (type u32 slot) (type shade-iface f) (type u8 frag int-p))
                       (when (/= (grvxl-tex-invalid-p what dim mode flags frag int-p) 0)
                         (return-from ,(s "TEX-NOTE") (,(s "FAIL") x ,+gpuxl-why-texture+)))
                       (unless (= what 3)
                         (when (and (= (aref (,(s "TEX-HAS-DIM") x) slot) 1)
                                    (or (/= (aref (,(s "TEX-DIM") x) slot) dim)
                                        (/= (logand (aref (,(s "TEX-FLAGS") x) slot) +shade-sample-shadow+)
                                            (logand flags +shade-sample-shadow+))))
                           (return-from ,(s "TEX-NOTE") (,(s "FAIL") x ,+gpuxl-why-texture+)))
                         (setf (aref (,(s "TEX-HAS-DIM") x) slot) 1 (aref (,(s "TEX-DIM") x) slot) dim
                               (aref (,(s "TEX-FLAGS") x) slot) flags
                               (aref (sif-sampler-dim f) slot) dim (aref (sif-sampler-flags f) slot) flags))
                       (setf (,(s "TEX-USED") x) (logior (,(s "TEX-USED") x) (ash 1 slot))))
                     1)

                   (defun ,(s "TEX") (x what dim mode flags comp u a b c d e)
                     "Emit or reuse component COMP of core:grv sample node WHAT on 1-based unit U -> encoded ref."
                     (declare (type ,(s "XL") x) (type u32 what dim mode flags comp u a b c d e))
                     (when (= (,(s "DRY") x) 1)
                       (return-from ,(s "TEX") (,(s "TEX-NOTE") x what dim mode flags u)))
                     (when (or (= u 0) (> u 20))
                       (return-from ,(s "TEX") (,(s "FAIL") x ,+gpuxl-why-texture+)))
                     (let ((key (,(s "TEX-KEY") x)) (slot (- u 1)))
                       (declare (type u32 slot))
                       (when (or (= (,(s "TEX-ID") x) 0)
                                 (/= (aref key 0) what) (/= (aref key 1) dim) (/= (aref key 2) mode)
                                 (/= (aref key 3) flags) (/= (aref key 4) u) (/= (aref key 5) a)
                                 (/= (aref key 6) b) (/= (aref key 7) c) (/= (aref key 8) d) (/= (aref key 9) e))
                         (let* ((imm (logior slot (ash dim 8) (ash mode 12) (ash flags 16) (ash what 24)))
                                (na (case what (3 1) (1 4) (2 4) (otherwise 5))))
                           (declare (type u32 imm na))
                           (grv-stage 0 a)
                           (when (> na 1) (grv-stage 1 b))
                           (when (> na 2) (grv-stage 2 c))
                           (when (> na 3) (grv-stage 3 d))
                           (when (> na 4) (grv-stage 4 e))
                           (setf (aref key 0) what (aref key 1) dim (aref key 2) mode (aref key 3) flags
                                 (aref key 4) u (aref key 5) a (aref key 6) b (aref key 7) c (aref key 8) d
                                 (aref key 9) e
                                 (,(s "TEX-ID") x) (+ 1 (grv-make-n (grv-kind "sample") +grv-tuple+ imm na)))))
                       (+ 1 (grv-out (- (,(s "TEX-ID") x) 1) comp +grv-u32+))))

                   (defun ,(s "STEP-OP") (x op a b c d e f)
                     (declare (type ,(s "XL") x) (type u32 op a b c d e f) (ignorable a b c d e f))
                     (case op
                       ,@(loop for key in ops for i from 0
                               collect `(,i ,(if (grvxl-float-op-p key)
                                                 `(progn (setf (,(s "FLOATS") x) 1) ,(grvxl-op-form name key))
                                                 (grvxl-op-form name key))))
                       (otherwise 0)))

                   ,@(gpuxl-run-forms name tab)
                   ,@guard-forms
                   ,@(reverse fns)
                   ,(gpuxl-dispatch-form name width cases)

                   (defun ,(s "INSN") (x index word pc)
                     (declare (type ,(s "XL") x) (type s32 index) (type (unsigned-byte ,width) word) (type u64 pc))
                     (let ((g (,(s "GUARD-STATIC") word)))
                       (declare (type s64 g))
                       (cond ((= g 0) 0)
                             ((= g -2) (,(s "FAIL") x ,+gpuxl-why-guard+))
                             ((= g 1)
                              (setf (,(s "GUARD-NODE") x) 0)
                              (,(s "DISPATCH") x index word pc))
                             (t
                              (let ((ge (,(s "GUARD-EMIT") x word)))
                                (declare (type u32 ge))
                                (when (= (,(s "WHY") x) 0)
                                  (setf (,(s "GUARD-NODE") x)
                                        (if (= (,(s "DRY") x) 1) 0 (+ 1 (,(s "BOOL") x ge))))
                                  (,(s "DISPATCH") x index word pc)
                                  (setf (,(s "GUARD-NODE") x) 0))
                                0)))))

                   ,@flow-forms

                   (defun ,(s "LIVE-GET") (x k)
                     (declare (type ,(s "XL") x) (type u32 k))
                     (let ((kind (aref (,(s "LIVE-KIND") x) k)) (idx (aref (,(s "LIVE-IDX") x) k)))
                       (declare (type u8 kind) (type u32 idx))
                       (case kind
                         (0 (aref (,(s "GPR") x) idx))
                         (1 (aref (,(s "SLOTS") x) idx))
                         (2 (aref (,(s "UFS") x) idx))
                         (3 (aref (,(s "OUTS") x) idx))
                         (otherwise (aref (,(s "DSTACK") x) idx)))))

                   (defun ,(s "LIVE-SET") (x k val)
                     (declare (type ,(s "XL") x) (type u32 k val))
                     (let ((kind (aref (,(s "LIVE-KIND") x) k)) (idx (aref (,(s "LIVE-IDX") x) k)))
                       (declare (type u8 kind) (type u32 idx))
                       (case kind
                         (0 (setf (aref (,(s "GPR") x) idx) val))
                         (1 (setf (aref (,(s "SLOTS") x) idx) val))
                         (2 (setf (aref (,(s "UFS") x) idx) val))
                         (3 (setf (aref (,(s "OUTS") x) idx) val))
                         (otherwise (setf (aref (,(s "DSTACK") x) idx) val))))
                     nil)

                   (defun ,(s "EMIT-DISPATCH") (x lo hi n blk depth)
                     "Balanced binary gamma tree dispatching active block BLK in [LO, HI)."
                     (declare (type ,(s "XL") x) (type u32 lo hi n blk depth))
                     (cond
                       ((>= depth 11) (,(s "FAIL") x ,+gpuxl-why-room+))
                       ((<= (- hi lo) 1)
                        (,(s "EMIT-BLOCK") x lo n)
                        (,(s "FLUSH-WIN-LDS") x))
                       (t
                        (let* ((mid (ash (+ lo hi) -1))
                               (nv (,(s "NVARS") x))
                               (sb (* depth 256))
                               (p (grv "ult" blk (grv "const" :imm mid))))
                          (declare (type u32 mid nv sb p))
                          (dotimes (k nv) (setf (aref (,(s "SAVE-VALS") x) (+ sb k)) (,(s "LIVE-GET") x k)))
                          (setf (aref (,(s "SAVE-VALS") x) (+ sb nv)) (,(s "MEM") x))
                          (let ((rt (grv-region-open)))
                            (declare (type u32 rt))
                            (,(s "EMIT-DISPATCH") x lo mid n blk (+ depth 1))
                            (grv-stage 0 (,(s "NEXT-BLK") x))
                            (dotimes (k nv) (grv-stage (+ 1 k) (,(s "LIVE-GET") x k)))
                            (grv-stage (+ 1 nv) (,(s "MEM") x))
                            (grv-region-close rt (+ nv 2))
                            (dotimes (k nv) (,(s "LIVE-SET") x k (aref (,(s "SAVE-VALS") x) (+ sb k))))
                            (setf (,(s "MEM") x) (aref (,(s "SAVE-VALS") x) (+ sb nv)))
                            (let ((re (grv-region-open)))
                              (declare (type u32 re))
                              (,(s "EMIT-DISPATCH") x mid hi n blk (+ depth 1))
                              (grv-stage 0 (,(s "NEXT-BLK") x))
                              (dotimes (k nv) (grv-stage (+ 1 k) (,(s "LIVE-GET") x k)))
                              (grv-stage (+ 1 nv) (,(s "MEM") x))
                              (grv-region-close re (+ nv 2))
                              (let ((g (grv-gamma p rt re)))
                                (declare (type u32 g))
                                (setf (,(s "NEXT-BLK") x) (grv-out g 0 +grv-u32+))
                                (dotimes (k nv) (,(s "LIVE-SET") x k (grv-out g (+ 1 k) +grv-u32+)))
                                (setf (,(s "MEM") x) (grv-out g (+ 1 nv) +grv-state+))))))))
                     nil)

                   (defun ,(s "HARNESS-COPY") (x)
                     "Emit 1-VGPR theta loop copying all 128 harness words in[0..127] -> out[128..255]."
                     (declare (type ,(s "XL") x))
                     (let* ((hb (,(s "HBASE") x)) (m0 (,(s "MEM") x))
                            (r (grv-theta-open 2))
                            (k (grv-arg r 0 +grv-u32+)) (s (grv-arg r 1 +grv-state+))
                            (off (grv "add" hb (grv "shl" k (grv "const" :imm 2))))
                            (ld (grv "load" s off :imm 0)))
                       (declare (type u32 hb m0 r k s off ld))
                       (grv-stage 0 s) (grv-stage 1 ld)
                       (let* ((jn (grv-join 2))
                              (st (grv "store" jn (grv "add" off (grv "const" :imm 512)) ld :imm 0))
                              (kn (grv "add" k (grv "const" :imm 1)))
                              (rep (grv "ult" kn (grv "const" :imm 128))))
                         (declare (type u32 jn st kn rep))
                         (grv-stage 0 kn) (grv-stage 1 st) (grv-stage 2 rep)
                         (grv-region-close r 3)
                         (grv-stage 0 (grv "const" :imm 0)) (grv-stage 1 m0)
                         (setf (,(s "MEM") x) (grv-out (grv-theta r 2) 1 +grv-state+))))
                     nil)

                   (defun ,(s "STATE-INIT") (x)
                     "Initialize SSA state for either compute harness (HARNESS=1) or graphics stage (HARNESS=0)."
                     (declare (type ,(s "XL") x))
                     (let ((c0 (grv "const" :imm 0)))
                       (declare (type u32 c0))
                       (setf (,(s "MEM") x) (grv "state0" :imm 0) (,(s "NWIN-LD") x) 0)
                       (when (= (,(s "ANY-DYNAMIC") x) 1)
                         (dotimes (k ,(+ 1 (* 2 (max dyn-size 1)))) (setf (aref (,(s "DSTACK") x) k) c0)))
                       (dotimes (i ,(max out-count 1)) (setf (aref (,(s "OUTS") x) i) c0))
                       (if (= (,(s "HARNESS") x) 0)
                           (progn
                             (dotimes (r ,gcount) (setf (aref (,(s "GPR") x) r) c0))
                             (dotimes (u ,(max uf-count 1)) (setf (aref (,(s "UFS") x) u) c0))
                             (dotimes (k ,(max nslots 1)) (setf (aref (,(s "SLOTS") x) k) c0)))
                           (let* ((gid (grv "add" (grv "shl" (grv "group-id" :imm 0) (grv "const" :imm 6))
                                            (grv "local-id" :imm 0)))
                                  (hb (grv "shl" gid (grv "const" :imm 10))))
                             (declare (type u32 gid hb))
                             (setf (,(s "HBASE") x) hb)
                             (,(s "HARNESS-COPY") x)
                             (let ((m0 (,(s "MEM") x)) (nld 0))
                               (declare (type u32 m0 nld))
                               (grv-stage 0 m0)
                               (dotimes (r ,gcount)
                                 (when (= (aref (,(s "GPR-USED") x) r) 1)
                                   (if (and (< r ,hregs) ,(if gzero `(/= r ,gzero) t))
                                       (let ((ld (grv "load" m0 (grv "add" hb (grv "const" :imm (* 4 r))) :imm 0)))
                                         (declare (type u32 ld))
                                         (setf (aref (,(s "GPR") x) r) ld)
                                         (setq nld (+ nld 1)) (grv-stage nld ld))
                                       (setf (aref (,(s "GPR") x) r) c0))))
                               ,@(when (> uf-count 0)
                                   `((dotimes (u ,uf-count)
                                       (when (= (aref (,(s "UF-USED") x) u) 1)
                                         (if (and (< u ,huf) ,@(mapcar (lambda (z) `(/= u ,z)) uf-zeros))
                                             (let ((ld (grv "load" m0 (grv "add" hb (grv "const" :imm (* 4 (+ ,hregs u)))) :imm 0)))
                                               (declare (type u32 ld))
                                               (setf (aref (,(s "UFS") x) u) ld)
                                               (setq nld (+ nld 1)) (grv-stage nld ld))
                                             (setf (aref (,(s "UFS") x) u) c0))))))
                               (dotimes (k ,(max nslots 1))
                                 (when (= (aref (,(s "SLOT-USED") x) k) 1)
                                   (if (< (+ ,hregs ,huf k) 128)
                                       (let ((ld (grv "load" m0 (grv "add" hb (grv "const" :imm (* 4 (+ ,hregs ,huf k)))) :imm 0)))
                                         (declare (type u32 ld))
                                         (setf (aref (,(s "SLOTS") x) k) ld)
                                         (setq nld (+ nld 1)) (grv-stage nld ld))
                                       (setf (aref (,(s "SLOTS") x) k) c0))))
                               (when (> nld 0) (setf (,(s "MEM") x) (grv-join (+ 1 nld))))))))
                     nil)

                   (defun ,(s "STATE-FINI") (x)
                     "Finalize outputs (harness stores, or fragment discard + stage outputs) and set grv-root."
                     (declare (type ,(s "XL") x))
                     (,(s "FLUSH-WIN-LDS") x)
                     (let ((st (,(s "MEM") x)))
                       (declare (type u32 st))
                       (if (= (,(s "HARNESS") x) 1)
                           (let ((hb (,(s "HBASE") x)))
                             (declare (type u32 hb))
                             (dotimes (r ,hregs)
                               (when (and (< r ,gcount) ,(if gzero `(/= r ,gzero) t) (= (aref (,(s "GPR-WR") x) r) 1))
                                 (setq st (grv "store" st (grv "add" hb (grv "const" :imm (+ 512 (* 4 r))))
                                               (aref (,(s "GPR") x) r) :imm 0))))
                             ,@(when (> huf 0)
                                 `((dotimes (u ,huf)
                                     (when (and (< u ,uf-count) ,@(mapcar (lambda (z) `(/= u ,z)) uf-zeros)
                                                (= (aref (,(s "UF-WR") x) u) 1))
                                       (setq st (grv "store" st (grv "add" hb (grv "const" :imm (+ 512 (* 4 (+ ,hregs u)))))
                                                     (aref (,(s "UFS") x) u) :imm 0))))))
                             (dotimes (k ,(max nslots 1))
                               (when (and (< (+ ,hregs ,huf k) 128) (= (aref (,(s "SLOT-WR") x) k) 1))
                                 (setq st (grv "store" st (grv "add" hb (grv "const" :imm (+ 512 (* 4 (+ ,hregs ,huf k)))))
                                               (aref (,(s "SLOTS") x) k) :imm 0)))))
                           (let ((f (,(s "IFACE") x)) (c0 (grv "const" :imm 0)))
                             (declare (type shade-iface f) (type u32 c0))
                             ,@(when disc-k
                                 `((when (and (= (aref (,(s "SLOT-WR") x) ,disc-k) 1)
                                              (= (,(s "STAGE") x) (gfx-code shade-stage fragment)))
                                     (setq st (grv "kill" st (,(s "BOOL") x (+ 1 (aref (,(s "SLOTS") x) ,disc-k))))))))
                             (dotimes (slot 32)
                               (let ((kind (aref (sif-out-kind f) slot)))
                                 (declare (type u8 kind))
                                 (unless (= kind (gfx-code shade-slot none))
                                   (let ((klim (if (or (= kind (gfx-code shade-slot depth))
                                                       (= kind (gfx-code shade-slot clip-distance))
                                                       (= kind (gfx-code shade-slot point-size)))
                                                   1 4)))
                                     (declare (type u32 klim))
                                     (dotimes (k klim)
                                       (let ((w (aref (,(s "OUT-WORD") x) (+ (* 4 slot) k)))
                                             (r (aref (,(s "OUT-REG") x) (+ (* 4 slot) k)))
                                             (val c0))
                                         (declare (type u32 w r val))
                                         (cond ((and (/= w 0) (<= w ,(max out-count 1)) (= (aref (,(s "OUT-WR") x) (- w 1)) 1))
                                                (setq val (aref (,(s "OUTS") x) (- w 1))))
                                               ((and (/= r 0) (< (- r 1) ,gcount) (= (aref (,(s "GPR-WR") x) (- r 1)) 1))
                                                (setq val (aref (,(s "GPR") x) (- r 1)))))
                                         (setq st (grv "output" st val :imm (+ (* 4 slot) k)))))))))))
                       (setf (,(s "MEM") x) st)
                       (grv-root st))
                     nil)

                   (defun ,(s "ADD-LIVE") (x kind idx)
                     "Append one written state variable (KIND, IDX) to the CFG live-variable table."
                     (declare (type ,(s "XL") x) (type u8 kind) (type u32 idx))
                     (let ((nv (,(s "NVARS") x)))
                       (declare (type u32 nv))
                       (if (>= nv 252)
                           (,(s "FAIL") x ,+gpuxl-why-room+)
                           (setf (aref (,(s "LIVE-KIND") x) nv) kind
                                 (aref (,(s "LIVE-IDX") x) nv) idx
                                 (,(s "NVARS") x) (+ nv 1))))
                     nil)

                   (defun ,(s "COLLECT-LIVE") (x)
                     "Collect all written guest state (and dynamic CRS stack if active) for CFG theta/gamma."
                     (declare (type ,(s "XL") x))
                     (setf (,(s "NVARS") x) 0)
                     (dotimes (r ,gcount)
                       (when (and (= (aref (,(s "GPR-WR") x) r) 1) ,(if gzero `(/= r ,gzero) t))
                         (,(s "ADD-LIVE") x 0 r)))
                     (dotimes (k ,(max nslots 1))
                       (when (= (aref (,(s "SLOT-WR") x) k) 1) (,(s "ADD-LIVE") x 1 k)))
                     ,@(when (> uf-count 0)
                         `((dotimes (u ,uf-count)
                             (when (and (= (aref (,(s "UF-WR") x) u) 1)
                                        ,@(mapcar (lambda (z) `(/= u ,z)) uf-zeros))
                               (,(s "ADD-LIVE") x 2 u)))))
                     ,@(when (> out-count 0)
                         `((dotimes (i ,out-count)
                             (when (= (aref (,(s "OUT-WR") x) i) 1) (,(s "ADD-LIVE") x 3 i)))))
                     ,@(when (> dyn-size 0)
                         `((when (= (,(s "ANY-DYNAMIC") x) 1)
                             (dotimes (k ,(+ 1 (* 2 dyn-size))) (,(s "ADD-LIVE") x 4 k)))))
                     nil)

                   (defun ,(s "WALK-PART") (x n entry)
                     "Discover CFG and dry-run (DRY=1) or emit core:grv subgraph (DRY=0) for one shader part."
                     (declare (type ,(s "XL") x) (type u32 n entry))
                     (let ((m (min n ,code-words)))
                       (declare (type u32 m))
                       (when (or (= (,(s "DRY") x) 1) (> (,(s "PARTS") x) 1))
                         (setf (,(s "DYNAMIC") x) 0 (,(s "CND") x) 0 (,(s "SEL") x) 0)
                         (,(s "DISCOVER") x m entry)
                         (when (and (= (,(s "WHY") x) 0) (= (,(s "RESTART") x) 1))
                           ,(if rdna-p
                                `(,(s "FAIL") x ,+gpuxl-why-dynamic+)
                                `(progn (setf (,(s "DYNAMIC") x) 1 (,(s "ANY-DYNAMIC") x) 1)
                                        (,(s "DISCOVER") x m entry))))
                         (when (= (,(s "WHY") x) 0) (,(s "NUMBER-BLOCKS") x m entry)))
                       (when (= (,(s "WHY") x) 0)
                         (let ((nb (,(s "EXITB") x)))
                           (declare (type u32 nb))
                           (if (= (,(s "DRY") x) 1)
                               (let ((last 0))
                                 (declare (type u32 last))
                                 (dotimes (b nb)
                                   (setq last (max last (aref (,(s "B-END") x) b)))
                                   (when (= (,(s "WHY") x) 0) (,(s "EMIT-BLOCK") x b m)))
                                 (setf (aref (,(s "PART-LAST") x) (,(s "CUR-PART") x)) last))
                               (let ((straight (if (and (= nb 1)
                                                        (= (aref (,(s "I-TERM") x) (aref (,(s "B-END") x) 0)) ,+xlt-exit+))
                                                   1 0)))
                                 (declare (type u1 straight))
                                 (if (= straight 1)
                                     (progn (,(s "EMIT-BLOCK") x 0 m) (,(s "FLUSH-WIN-LDS") x))
                                     (progn
                                       (when (= (,(s "NVARS") x) 0) (,(s "COLLECT-LIVE") x))
                                       (when (= (,(s "WHY") x) 0)
                                         (,(s "FLUSH-WIN-LDS") x)
                                         (let* ((nv (,(s "NVARS") x))
                                                (ncarry (+ nv 2))
                                                (r (grv-theta-open ncarry))
                                                (blk (grv-arg r 0 +grv-u32+)))
                                           (declare (type u32 nv ncarry r blk))
                                           (dotimes (k nv) (setf (aref (,(s "SAVE-VALS") x) k) (,(s "LIVE-GET") x k)))
                                           (setf (aref (,(s "SAVE-VALS") x) nv) (,(s "MEM") x))
                                           (dotimes (k nv) (,(s "LIVE-SET") x k (grv-arg r (+ 1 k) +grv-u32+)))
                                           (setf (,(s "MEM") x) (grv-arg r (+ 1 nv) +grv-state+))
                                           (,(s "EMIT-DISPATCH") x 0 nb m blk 1)
                                           (when (= (,(s "WHY") x) 0)
                                             (let ((rep (grv "ne" (,(s "NEXT-BLK") x) (grv "const" :imm nb))))
                                               (declare (type u32 rep))
                                               (grv-stage 0 (,(s "NEXT-BLK") x))
                                               (dotimes (k nv) (grv-stage (+ 1 k) (,(s "LIVE-GET") x k)))
                                               (grv-stage (+ 1 nv) (,(s "MEM") x))
                                               (grv-stage ncarry rep)
                                               (grv-region-close r (+ ncarry 1))
                                               (grv-stage 0 (grv "const" :imm 0))
                                               (dotimes (k nv) (grv-stage (+ 1 k) (aref (,(s "SAVE-VALS") x) k)))
                                               (grv-stage (+ 1 nv) (aref (,(s "SAVE-VALS") x) nv))
                                               (let ((th (grv-theta r ncarry)))
                                                 (declare (type u32 th))
                                                 (dotimes (k nv) (,(s "LIVE-SET") x k (grv-out th (+ 1 k) +grv-u32+)))
                                                 (setf (,(s "MEM") x) (grv-out th (+ 1 nv) +grv-state+))))))))))))))
                     nil)

                   (defun ,(s "TRANSLATE-ENV") (x harness)
                     "Translate all parts of X under current ENV onto core:grv -> backend output count, or 0."
                     (declare (type ,(s "XL") x) (type u1 harness))
                     (setf (,(s "HARNESS") x) harness
                           (,(s "COUNT") x) 0 (,(s "WHY") x) 0 (,(s "FAIL-PC") x) 0 (,(s "FAIL-OP") x) -1
                           (,(s "PC") x) 0 (,(s "OP") x) -1 (,(s "DYNAMIC") x) 0 (,(s "ANY-DYNAMIC") x) 0
                           (,(s "FLOATS") x) 0 (,(s "RELAXED") x) 0 (,(s "BANK-MASK") x) 0
                           (,(s "TEX-USED") x) 0 (,(s "TEX-ID") x) 0 (,(s "WIN-USED") x) 0
                           (,(s "DRY") x) 1 (,(s "GUARD-NODE") x) 0 (,(s "NVARS") x) 0 (,(s "DEPTH") x) 0
                           ,@(when rdna-p `((,(s "VGPRS") x) 1 (,(s "SGPRS") x) 24)))
                     (dotimes (r ,gcount)
                       (setf (aref (,(s "GPR") x) r) 0 (aref (,(s "GPR-USED") x) r) 0 (aref (,(s "GPR-WR") x) r) 0))
                     (dotimes (u ,(max uf-count 1))
                       (setf (aref (,(s "UFS") x) u) 0 (aref (,(s "UF-USED") x) u) 0 (aref (,(s "UF-WR") x) u) 0))
                     (dotimes (k ,(max nslots 1))
                       (setf (aref (,(s "SLOTS") x) k) 0 (aref (,(s "SLOT-USED") x) k) 0 (aref (,(s "SLOT-WR") x) k) 0))
                     (dotimes (i ,(max out-count 1))
                       (setf (aref (,(s "OUTS") x) i) 0 (aref (,(s "OUT-USED") x) i) 0 (aref (,(s "OUT-WR") x) i) 0))
                     (dotimes (i 20)
                       (setf (aref (,(s "TEX-WORD") x) i) #xFFFFFFFF (aref (,(s "TEX-BINDLESS") x) i) 0
                             (aref (,(s "TEX-DIM") x) i) 0 (aref (,(s "TEX-FLAGS") x) i) 0
                             (aref (,(s "TEX-HAS-DIM") x) i) 0))
                     (let ((np (min (,(s "PARTS") x) 4)))
                       (declare (type u32 np))
                       ;; Pass 1: CFG walk + dry run across all parts
                       (dotimes (k np)
                         (when (= (,(s "WHY") x) 0)
                           (setf (,(s "CUR-PART") x) k)
                           (,(s "WALK-PART") x (aref (,(s "PART-END") x) k) (aref (,(s "PART-ENTRY") x) k))))
                       ;; Pass 2: build core:grv RVSDG graph and lower through target back end
                       (when (= (,(s "WHY") x) 0)
                         (setf (,(s "DRY") x) 0)
                         (grv-reset)
                         (setq *grv-group-log2* 6)
                         (,(s "STATE-INIT") x)
                         (dotimes (k np)
                           (when (= (,(s "WHY") x) 0)
                             (setf (,(s "CUR-PART") x) k)
                             (,(s "WALK-PART") x (aref (,(s "PART-END") x) k) (aref (,(s "PART-ENTRY") x) k))))
                         (when (= (,(s "WHY") x) 0)
                           (,(s "STATE-FINI") x)
                           (if (/= *grv-full* 0)
                               (,(s "FAIL") x ,+gpuxl-why-room+)
                               ,(grvxl-backend-compile-form name backend max-dwords any-nan-envs uniform-range)))))
                     (when (/= (,(s "WHY") x) 0) (setf (,(s "COUNT") x) 0))
                     (,(s "COUNT") x))

                   ,@(if rdna-p
                         `((defun ,(s "TRANSLATE") (x n)
                             "Translate words 0..N-1 of NAME-CODE via core:grv -> backend output count, or 0."
                             (declare (type ,(s "XL") x) (type u32 n))
                             (setf (,(s "PARTS") x) 1 (aref (,(s "PART-ENTRY") x) 0) 0 (aref (,(s "PART-END") x) 0) n
                                   (,(s "ENV") x) 0)
                             (,(s "TRANSLATE-ENV") x 1)))
                         (gpuxl-translate-entry-forms name (length entries)))))))))))

(defmacro define-rdna-translator (name &key isa (host :grv-gpu-int) decode guard skip arrays names
                                            (combine 2) (code-words 4096) (max-dwords 16384))
  "Backward-compatible wrapper lowering guest ISA through core:grv (DEFINE-GRV-TRANSLATOR) onto grvrdna."
  `(define-grv-translator ,name :isa ,isa :host ,host :backend :rdna
     :decode ,decode :guard ,guard :skip ,skip :arrays ,arrays :names ,names
     :combine ,combine :code-words ,code-words :max-dwords ,max-dwords :max-banks 2))

(defmacro define-dxil-translator (name &key isa (host :grv-gpu-mem) hosts names decode guard skip arrays io
                                            track-handle (code-words 4096) (uniform-range 8256) (combine 1))
  "Backward-compatible wrapper lowering guest ISA through core:grv (DEFINE-GRV-TRANSLATOR) onto grvdxil."
  `(define-grv-translator ,name :isa ,isa :host ,host :hosts ,hosts :backend :dxil
     :names ,names :decode ,decode :guard ,guard :skip ,skip :arrays ,arrays :io ,io
     :track-handle ,track-handle :code-words ,code-words :uniform-range ,uniform-range :combine ,combine))

(defmacro define-sm89-translator (name &key isa (host :grv-gpu-mem) hosts names decode guard skip arrays io
                                            track-handle (code-words 4096) (max-dwords 16384) (combine 1))
  "Lower guest ISA through core:grv (DEFINE-GRV-TRANSLATOR) onto SM89 SASS via grvsm89."
  `(define-grv-translator ,name :isa ,isa :host ,host :hosts ,hosts :backend :sm89
     :names ,names :decode ,decode :guard ,guard :skip ,skip :arrays ,arrays :io ,io
     :track-handle ,track-handle :code-words ,code-words :max-dwords ,max-dwords :combine ,combine))

(defmacro define-grv-stage-translator (name &key isa (host :grv-gpu-mem) hosts names decode guard skip arrays io
                                                 track-handle (code-words 4096) (combine 1))
  "Lower guest ISA graphics stage through DEFINE-GRV-TRANSLATOR leaving the finished core:grv graph live."
  `(define-grv-translator ,name :isa ,isa :host ,host :hosts ,hosts :backend :grv
     :names ,names :decode ,decode :guard ,guard :skip ,skip :arrays ,arrays :io ,io
     :track-handle ,track-handle :code-words ,code-words :combine ,combine))
