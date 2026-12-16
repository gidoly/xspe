;;;; cost.lisp - cost models: what a host instruction class costs on one machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The matcher (docs/isel.md) picks the cheapest host translation of a
;;;; guest operation, so it needs a price for every host instruction form.
;;;; A cost model prices the instruction classes of one host ISA on one
;;;; machine; each target maps its own forms to classes (x86-form-cost in
;;;; src/isa/x86/cost.lisp, spv-op-cost in src/isa/spirv/cost.lisp).
;;;; The models are generated from ucas (tools/costgen, docs/cost.md), and the
;;;; build loads one per host ISA (XSPE_COST_CPU, XSPE_COST_GPU), which is the
;;;; one *COST-CPU* / *COST-GPU* name: a model's :ROLE says which (:cpu for a
;;;; CPU host such as x86-64, :gpu for a GPU one such as SPIR-V), so a new
;;;; host ISA's models need nothing here (docs/isa.md).
;;;;
;;;;   (defcostmodel znver4 :isa :x86 :role :cpu :unit :cycle :doc "..." :props (...)
;;;;     :rows ((:alu (:x 1 0.25 1 "ALU0 ALU1 ALU2 ALU3" :d)) ...))
;;;;
;;;; A row is (class (width latency reciprocal-throughput uops ports source)
;;;; ...); width :x is a scalar or 128-bit form, :y 256-bit, :z 512-bit.
;;;; Latency and uops may be nil (not known). The numbers are in the model's
;;;; :unit: cycles for a CPU, fadd issues for a GPU.
;;;;
;;;; COST-UNITS turns an entry into the one integer the matcher sums:
;;;;
;;;;   units = round(1000 * reciprocal throughput) + round(latency)
;;;;
;;;; Throughput decides (a thousandth of a unit is the resolution), and the
;;;; latency, worth a thousandth as much a cycle, breaks ties: of two forms
;;;; with the same throughput the one with the shorter dependency chain
;;;; wins. An unknown latency adds nothing.
;;;;
;;;; The generic CPU model (cost/generic.lisp, GENERIC-CPU, generated from
;;;; ucas's x86-64 cores) prices kinds of operation instead of one ISA's
;;;; classes. A host with no model of its own prices a form by what its
;;;; semantics do: COST-SEM-KINDS reads the kinds of a DEFINSN body's
;;;; operations (*COST-SEM-KINDS*), COST-SEM-ENTRY prices the form as the
;;;; dearest of them other than :alu, or as an :alu when that is all it
;;;; does (a move is one too). One instruction of a RISC host is one
;;;; operation plus operand plumbing (an address add under a load, a compare
;;;; under a branch), which costs nothing of its own there: summing would
;;;; price it twice, and a load is cheaper than an add in throughput.
;;;; x86, whose forms have ucas classes, maps them to kinds by the model's
;;;; :kinds instead (src/isa/x86/cost.lisp).

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defstruct (cost-entry (:conc-name cost-))
    lat            ; latency (nil: not known)
    rtp            ; reciprocal throughput: the model's unit per instruction
    uops           ; fused-domain uops (nil: not known)
    ports          ; the execution ports, a string ("" or nil: not known)
    src)           ; where the numbers come from (the model file's legend)

  (defstruct (cost-model (:conc-name costm-))
    name           ; "ZNVER4"
    isa            ; the host ISA: :x86 :spirv ...
    role           ; :cpu or :gpu: the *COST-CPU* or *COST-GPU* it becomes
    unit           ; :cycle :fadd
    doc props
    (classes (make-hash-table :test 'eq))    ; class -> ((width . cost-entry) ...)
    (commands nil))                          ; DEFVKCOST: (((command . group) gpu-fit cpu-fit) ...)

  (defvar *cost-models* nil "every cost model loaded, the last defined first")
  (defvar *cost-cpu* nil "the CPU host's model the build selected (XSPE_COST_CPU), a symbol")
  (defvar *cost-gpu* nil "the GPU host's model the build selected (XSPE_COST_GPU), a symbol")
  (defvar *cost-gpu-device* nil
    "the model of the build's own GPU and why, (model . why), src/isa/vk/gpus.lisp's; nil in a build without Vulkan")

  (defun cost-key (name)
    (string-upcase (if (symbolp name) (symbol-name name) name)))

  (defun find-cost-model (name &optional (errorp t))
    "the model NAME (a symbol or a string, any case); a model passes through"
    (if (cost-model-p name)
        name
        (or (find (cost-key name) *cost-models* :key #'costm-name :test #'string=)
            (and errorp (error "no cost model ~A is loaded" name)))))

  (defun register-cost-model (name isa role unit doc props rows)
    (unless (member role '(:cpu :gpu))
      (error "cost model ~A of ~S: :role must be :cpu or :gpu, not ~S" name isa role))
    (let ((m (make-cost-model :name (cost-key name) :isa isa :role role :unit unit :doc doc :props props)))
      (dolist (row rows)
        (setf (gethash (car row) (costm-classes m))
              (mapcar (lambda (w)
                        (destructuring-bind (width lat rtp uops ports src) w
                          (cons width (make-cost-entry :lat lat :rtp rtp :uops uops
                                                       :ports ports :src src))))
                      (cdr row))))
      (setq *cost-models*
            (cons m (remove (costm-name m) *cost-models* :key #'costm-name :test #'string=)))
      (case role
        (:cpu (setq *cost-cpu* name))
        (:gpu (setq *cost-gpu* name)))
      ;; a model of its host ISA, as every model is (model.lisp, docs/norm.md topic 9)
      (register-model name (list* :family isa :role :cost :cost-role role :doc doc props))
      m))

  (defun cost-class-entry (model class &optional (width :x))
    "the entry of CLASS at WIDTH in MODEL, or nil if the model lacks it"
    (cdr (assoc width (gethash class (costm-classes (find-cost-model model))))))

  (defun cost-model-classes (model)
    "the classes MODEL prices, in no particular order"
    (let ((out nil))
      (maphash (lambda (k v) (declare (ignore v)) (push k out)) (costm-classes (find-cost-model model)))
      out))

  ;; DEFCOSTKINDS: what a kind of core's vocabulary (*COST-SEM-KINDS*: :fadd, :mul, :div32 ...) is in an ISA's cost
  ;; classes, so that one item of work, written once in core's kinds, has a price on a model of any ISA (a GPU slot
  ;; and the CPU's, docs/multigpu.md). An ISA without a map prices a kind as the class of its name (core's generic
  ;; CPU model, whose classes are the kinds; a Voodoo's :pixel).
  (defvar *cost-kinds* nil
    "ISA -> (:widths ((width bits feature) ...) :rows ((kind class lane-bits) ...)), DEFCOSTKINDS's")

  (defun register-cost-kinds (isa widths rows &optional vector-files)
    (setq *cost-kinds* (cons (list isa :widths widths :rows rows :vector-files vector-files)
                             (remove isa *cost-kinds* :key #'car)))
    isa)

  (defun cost-kind-units (model kind)
    "the units of one item of KIND (a kind of core's vocabulary) on MODEL: a vector class's reciprocal throughput
     over its lanes, at the cheapest width the model's :features allow. nil, and why, when the model cannot price it"
    (let* ((m (find-cost-model model))
           (map (cdr (assoc (costm-isa m) *cost-kinds*)))
           (row (and map (assoc kind (getf map :rows))))
           (class (if row (second row) kind))
           (bits (and row (third row)))
           (feats (getf (costm-props m) :features))
           (best nil))
      (if (null bits)
          (let ((e (cost-class-entry m class)))
            (when (and e (cost-rtp e)) (setq best (cost-rtp e))))
          (dolist (w (getf map :widths))
            (destructuring-bind (width vbits feature) w
              (let ((e (cost-class-entry m class width)))
                (when (and e (cost-rtp e)
                           (or (null feature) (member feature feats :test #'string=)))
                  (let ((u (/ (float (cost-rtp e) 1d0) (floor vbits bits))))
                    (when (or (null best) (< u best)) (setq best u))))))))
      (if best
          (values best nil)
          (values nil (format nil "~(~A~) has no class ~(~S~)~@[ (core's ~(~S~))~]"
                              (costm-name m) class (and row kind))))))

  (defun cost-units (entry)
    "the integer the matcher sums: 1000 per unit of reciprocal throughput, plus
     the latency in units as the tie-break (nil for no entry)"
    (and entry
         (+ (round (* 1000 (cost-rtp entry)))
            (if (cost-lat entry) (round (cost-lat entry)) 0)))))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *cost-sem-kinds*
    '((:alu + - 1+ 1- logand logior logxor lognot logandc1 logandc2 logorc1 logorc2
       lognand lognor logeqv = /= < > <= >= zerop logtest bswap add-overflow carry-out
       borrow-out sub-overflow absdiff avgr saturate sats satu even-parity
       fneg fabs fcopysign)
      (:setcc b2i)
      (:shift ash rotl rotr)
      (:mul *)
      (:mulh mulh)
      (:div truncate floor ceiling round rem mod /)
      (:bitcnt popcnt clz ctz cls bitrev)
      (:load mem mem-read)
      (:store set-mem mem-write)
      (:branch branch-to)
      (:fadd fadd fsub)
      (:fmul fmul)
      (:fma ffma)
      (:fdiv fdiv)
      (:fsqrt fsqrt)
      (:fminmax fmin fmax fminnum fmaxnum)
      (:fcmp feq flt fle funord)
      (:fcvt fcvt)
      (:cvt-f2i fcvt-to-int)
      (:cvt-i2f int-to-f)
      (:fround fround-int)
      (:libm frem))
    "(kind operator...): the generic model's kind of each operator of the core
     vocabulary (docs/lisp.md), by name in any package. :div becomes :div32
     or :div64 by the width it is wrapped to, :fdiv and :fsqrt :fdiv32 ...
     by their format. Others (WRAP, SEXT, REG, SET-REG, IF, WHEN, LET,
     fields) cost nothing of their own.")

  (defun cost-sem-op-kind (op)
    (and (symbolp op)
         (car (find-if (lambda (row) (member (symbol-name op) (cdr row) :key #'symbol-name :test #'string=))
                       *cost-sem-kinds*))))

  (defun cost-sem-expand-p (op)
    "true when OP names a macro of an ISA's own package: the walker of
     COST-SEM-KINDS expands it to see the core operations in its body. A
     macro of CORE or COMMON-LISP keeps its name: the core vocabulary is
     priced by name (*COST-SEM-KINDS*), not by its expansion"
    (and (symbolp op)
         (not (cost-sem-op-kind op))
         (macro-function op)
         (let ((pkg (symbol-package op)))
           (and pkg (not (member (package-name pkg) '("CORE" "COMMON-LISP") :test #'string=))))))

  (defun cost-sem-pow2-p (d)
    "true when D is a constant power of two: a division by it is a shift and
     its remainder a mask (a 680x0 rotate's (mod n 32)), not a divide"
    (and (integerp d) (> d 0) (zerop (logand d (1- d)))))

  (defparameter *cost-sem-pure* '(wrap sext zext bit-at bit-field ones if when unless cond progn and or not)
    "operators of core's vocabulary that compute a value from their operands alone, reading no state: an
     operation on constants and encoding fields through them is the encoding's, not the core's work")

  (defparameter *cost-sem-effect-kinds* '(:load :store :branch)
    "the kinds of operations on state (a memory read or write, a branch): each is its kind whatever its
     operands, an absolute address or target too. Only a value computed from constants of the encoding alone
     is the decoder's (COST-SEM-STATIC-P)")

  ;; An environment of the static test: the variables bound inside the body, innermost first, each a symbol
  ;; (bound to a value) or (symbol . :static) (bound to a constant of the encoding). A variable the body
  ;; binds is what its binding makes it (a field it shadows too); a free one is a field of the encoding
  ;; unless VALUES names it as a runtime register or non-immediate operand (COST-SEM-INSN-VALUES).

  (defun cost-sem-insn-values (isa insn)
    "the free symbols of INSN (or of ISA when INSN is nil) that name runtime values rather than encoding
     constants: INSN's non-immediate operands (INSN-OPERANDS, excluding IMM/REL/ONE) and ISA's declared
     registers (REGS-NAMES) not shadowed by INSN's own encoding fields (INSN-FIELDS)"
    (let* ((key (or isa (and insn (insn-isa insn)) *isa-context*))
           (fields (and insn (mapcar #'first (insn-fields insn))))
           (ops (and insn
                     (loop for o in (insn-operands insn)
                           when (and (consp o) (symbolp (first o))
                                     (not (and (symbolp (third o))
                                               (member (symbol-name (third o)) '("IMM" "REL" "ONE")
                                                       :test #'string=))))
                             collect (first o))))
           (regs (and key
                      (remove-if (lambda (s) (member s fields :test #'same-name-p))
                                 (regs-names key)))))
      (append ops regs)))

  (defun cost-sem-var-static-p (x env &optional values)
    "is the variable X a constant of the encoding in ENV: bound so, or free (a field) and not a runtime
     register or non-immediate operand in VALUES"
    (let ((b (member-if (lambda (e) (if (consp e) (eq (car e) x) (eq e x))) env)))
      (if b
          (consp (car b))
          (or (constantp x)
              (not (member x values :test #'same-name-p))))))

  (defun cost-sem-assigned-p (var forms)
    "is VAR a target of a SETQ, PSETQ or SETF in FORMS (a value it takes after its binding)?"
    (labels ((walk (x)
               (and (consp x) (not (eq (car x) 'quote))
                    (or (and (member (car x) '(setq psetq setf))
                             (loop for (target) on (cdr x) by #'cddr thereis (eq target var)))
                        (and (listp (cdr x)) (some #'walk (cdr x)))))))
      (some #'walk forms)))

  (defun cost-sem-let-env (x env &optional values)
    "ENV with the bindings of the LET or LET* X: a variable bound to a constant of the encoding and never
     assigned after is static, any other a value"
    (let ((d env))
      (dolist (b (second x) d)
        (let ((v (if (consp b) (first b) b)) (init (and (consp b) (second b))))
          (when (symbolp v)
            (setq d (cons (if (and (cost-sem-static-p init (if (eq (car x) 'let*) d env) values)
                                   (not (cost-sem-assigned-p v (cddr x))))
                              (cons v :static)
                              v)
                          d)))))))

  (defun cost-sem-lambda-vars (x)
    "the variables a LAMBDA form X binds (its lambda list's symbols but the &-keywords)"
    (loop for v in (second x)
          for s = (if (consp v) (car v) v)
          when (and (symbolp s) s (char/= (char (symbol-name s) 0) #\&)) collect s))

  (defun cost-sem-lambda-env (x args env &optional values)
    "ENV with the variables of the LAMBDA form X, applied to ARGS (a VMAP's operands after it): each static
     when its operand is a constant of the encoding (a lane index of a constant vector), else a value (a lane
     of a register); every one a value when ARGS do not match them one to one"
    (let ((vars (cost-sem-lambda-vars x)))
      (if (and args (= (length vars) (length args)) (= (length vars) (length (second x))))
          (append (loop for v in vars for a in args
                        collect (if (cost-sem-static-p a env values) (cons v :static) v))
                  env)
          (append vars env))))

  (defun cost-sem-static-p (x env &optional values)
    "is X a constant of the encoding: a number, a field (a free variable not in VALUES) or a variable ENV
     binds to such a constant and never sets after (COST-SEM-VAR-STATIC-P), or a pure operation (a kind's
     operator, *COST-SEM-PURE*'s, CL's function, an ISA's macro so expanded) on such constants. A read of
     state (REG, MEM ...), a memory write, a branch or another call is not"
    (cond ((or (numberp x) (keywordp x) (null x) (eq x t)) t)
          ((symbolp x) (cost-sem-var-static-p x env values))
          ((atom x) t)
          ((eq (car x) 'quote) t)
          ((not (symbolp (car x))) nil)
          ((cost-sem-expand-p (car x)) (cost-sem-static-p (macroexpand-1 x) env values))
          ;; a LAMBDA's parameters are bound to values it is applied to, not fields of the encoding
          ((eq (car x) 'lambda)
           (every (lambda (f) (cost-sem-static-p f (append (cost-sem-lambda-vars x) env) values)) (cddr x)))
          ((member (car x) '(let let*))
           (let ((d (cost-sem-let-env x env values)))
             (every (lambda (f) (cost-sem-static-p f d values)) (cddr x))))
          ;; a memory read or write, a branch: an effect, never the encoding's
          ((member (cost-sem-op-kind (car x)) *cost-sem-effect-kinds*) nil)
          ((or (cost-sem-op-kind (car x))
               (member (symbol-name (car x)) *cost-sem-pure* :key #'symbol-name :test #'string=)
               (and (eq (symbol-package (car x)) (find-package :common-lisp)) (fboundp (car x))
                    (not (macro-function (car x)))))
           (every (lambda (a) (cost-sem-static-p a env values)) (cdr x)))
          (t nil)))

  (defun cost-sem-kinds (body &optional (width 64) isa insn)
    "the kinds of the operations BODY (semantics forms, unexpanded; or an INSN-INFO) performs,
     without duplicates; WIDTH: the integer width of the value in hand (a
     WRAP or SEXT narrows it), for a division. An ISA's own macro is
     expanded (COST-SEM-EXPAND-P), an ISA's function with an expansion (its
     :EXPANSION, a macro of its arguments after the state's) walked through
     that, and a list in the operator's place (a LET's bindings, a COND's
     clauses) is walked as well. An operation on constants of the encoding
     alone (COST-SEM-STATIC-P: ADD (immediate)'s (* 12 SH)) is none: the
     decoder's. When INSN (or ISA) is given, its non-immediate operands and
     declared registers (COST-SEM-INSN-VALUES) are runtime values.
     Second value: the register files BODY writes (SET-REG, SET-REG-EXT)"
    (when (insn-info-p body)
      (setq insn body isa (or isa (insn-isa insn)) body (insn-body insn)))
    (let ((out nil) (written nil) (rt-syms (cost-sem-insn-values isa insn)))
      (labels ((walk (x w dyn)
                 (when (and (consp x) (not (eq (car x) 'quote)))
                   (cond
                     ((consp (car x))
                      (walk (car x) w dyn)
                      (do ((y (cdr x) (cdr y))) ((not (consp y))) (walk (car y) w dyn)))
                     ((eq (car x) 'build-case)
                      (let ((c (model-clause (cdr x) (lambda (k) (member k (build-features))))))
                        (when c (dolist (f (cdr c)) (walk f w dyn)))))
                     ((and isa (eq (car x) 'feature-case))
                      (let* ((fs (model-features (isa-model isa)))
                             (c (model-clause (cdr x) (lambda (k) (or (eq fs :all) (member k fs))))))
                        (when c (dolist (f (cdr c)) (walk f w dyn)))))
                     ((and isa (eq (car x) 'model-case))
                      (let* ((m (isa-model isa))
                             (c (model-clause (cdr x) (lambda (k) (same-name-p k m)))))
                        (when c (dolist (f (cdr c)) (walk f w dyn)))))
                     ((member (car x) '(let let*))
                      ;; each init in the variables bound before it (LET*) or none (LET), the body in all
                      (let ((d dyn))
                        (dolist (b (second x))
                          (when (consp b)
                            (dolist (init (cdr b)) (walk init w d))
                            (when (eq (car x) 'let*)
                              (setq d (cost-sem-let-env (list* 'let* (list b) (cddr x)) d rt-syms)))))
                        (let ((body-env (if (eq (car x) 'let*) d (cost-sem-let-env x dyn rt-syms))))
                          (dolist (f (cddr x)) (walk f w body-env)))))
                     ;; a MACROLET: each definition's body and its own body, a definition
                     ;; no call (the 680x0's WITH-EA defines %EA-FIELDS, a global macro too)
                     ((eq (car x) 'macrolet)
                      (dolist (d (second x))
                        (when (consp d) (dolist (f (cddr d)) (walk f w dyn))))
                      (dolist (f (cddr x)) (walk f w dyn)))
                     ((member (car x) '(dotimes dolist))
                      (when (consp (second x))
                        (dolist (e (cdr (second x))) (walk e w dyn)))
                      ;; its variable: a constant of the encoding when its count or list is one
                      (let ((d (if (and (consp (second x)) (symbolp (first (second x))))
                                   (cons (if (cost-sem-static-p (second (second x)) dyn rt-syms)
                                             (cons (first (second x)) :static)
                                             (first (second x)))
                                         dyn)
                                   dyn)))
                        (dolist (f (cddr x)) (walk f w d))))
                     ;; a LAMBDA reached alone: its parameters hold values (WALK-OP pairs a VMAP's with its operands)
                     ((eq (car x) 'lambda)
                      (dolist (f (cddr x)) (walk f w (append (cost-sem-lambda-vars x) dyn))))
                     ((cost-sem-expand-p (car x))
                      (walk (macroexpand-1 x) w dyn))
                     ;; an ISA's function of (state args...) whose expansion it declares (A64's DEFFP helpers)
                     ((and (symbolp (car x)) (not (cost-sem-op-kind (car x))) (get (car x) :expansion)
                           (consp (cdr x)))
                      (walk (macroexpand-1 (cons (get (car x) :expansion) (cddr x))) w dyn))
                     (t (walk-op x w dyn)))))
               (walk-op (x w dyn)
                   (let* ((op (car x))
                          (name (and (symbolp op) (symbol-name op)))
                          (kind (cost-sem-op-kind op)))
                     (when (and (member name '("SET-REG" "SET-REG-EXT") :test #'equal) (symbolp (second x)))
                       (pushnew (second x) written :test #'same-name-p))
                     (when (and kind (not (member kind *cost-sem-effect-kinds*))
                                (every (lambda (a) (cost-sem-static-p a dyn rt-syms)) (cdr x)))
                       (setq kind nil))
                     (case kind
                       (:div (setq kind (cond ((not (cost-sem-pow2-p (third x))) (if (<= w 32) :div32 :div64))
                                              ((member name '("MOD" "REM") :test #'equal) :alu)
                                              (t :shift))))
                       ((:fdiv :fsqrt)
                        (setq kind (if (eq (second x) :f32)
                                       (if (eq kind :fdiv) :fdiv32 :fsqrt32)
                                       (if (eq kind :fdiv) :fdiv64 :fsqrt64)))))
                     (when kind (pushnew kind out))
                     (let ((w (if (and (member name '("WRAP" "SEXT") :test #'equal) (integerp (second x)))
                                  (second x)
                                  w)))
                       (do ((y (cdr x) (cdr y))) ((not (consp y)))
                         (let ((a (car y)))
                           (if (and (consp a) (eq (car a) 'lambda) (listp (cdr y)))
                               ;; a LAMBDA applied to the operands after it (a VMAP's lanes): its parameters
                               ;; are the values they hold, a lane of a register dynamic, a constant's lane not
                               (dolist (f (cddr a))
                                 (walk f w (cost-sem-lambda-env a (cdr y) dyn rt-syms)))
                               (walk a w dyn))))))))
        (dolist (form body) (walk form width nil)))
      (values (nreverse out) written)))

  (defun cost-sem-entry (body &optional (model 'generic-cpu) isa insn)
    "-> the entry BODY (semantics forms, or an INSN-INFO) is priced at under MODEL, a model of
     kinds (GENERIC-CPU) or of an ISA's classes: its dearest operation's other
     than :alu (the plumbing), :alu when it has no other; and that kind's
     class. A body that writes a vector file of the model's ISA (DEFCOSTKINDS's
     :VECTOR-FILES) takes the vector class of each kind its rows give one
     (lane bits), else the kind's own"
    (when (insn-info-p body)
      (setq insn body isa (or isa (insn-isa insn)) body (insn-body insn)))
    (multiple-value-bind (kinds written) (cost-sem-kinds body 64 isa insn)
      (let* ((m (find-cost-model model))
             (map (cdr (assoc (costm-isa m) *cost-kinds*)))
             (vector (and map (intersection written (getf map :vector-files) :test #'same-name-p)))
             (best nil) (best-kind nil))
        (dolist (k (or (remove :alu kinds) '(:alu)))
          (let* ((row (and vector (assoc k (getf map :rows))))
                 (c (if (and row (third row)) (second row) k))
                 (e (cost-class-entry m c)))
            (when (and e (or (null best) (> (cost-units e) (cost-units best))))
              (setq best e best-kind c))))
        (values best best-kind)))))

(defmacro defcostkinds (isa &key widths rows vector-files)
  "the cost classes of ISA for the kinds of core's vocabulary: ROWS ((kind class lane-bits) ...), LANE-BITS nil for
   a scalar class (its :x row, one item), else the bits of one item in a vector class; WIDTHS ((width bits feature)
   ...), the vector widths of the ISA's rows and the feature of the model's :features each needs (nil: none);
   VECTOR-FILES, the register files (DEFREGS) of its vector registers: an instruction that writes one is priced
   at its kinds' vector classes (COST-SEM-ENTRY)"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (register-cost-kinds ,isa ',widths ',rows ',vector-files)))

(defmacro defcostmodel (name &key isa role unit doc props rows)
  "Define cost model NAME of host ISA (a keyword); ROLE :cpu makes it the
   build's *COST-CPU*, :gpu its *COST-GPU*. See the file's header for ROWS."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (register-cost-model ',name ,isa ,role ,unit ,doc ',props ',rows)
     ',name))

;;;; Vulkan commands. A GPU model can also price the Vulkan commands that
;;;; record its work, measured on the card (tools/vkcost): for each command
;;;; and group (the pipeline, the source memory, the load and store ops ...),
;;;; the fit cost = A + B1*C1 + B2*C2 ... in ns, of the GPU time and of the
;;;; CPU time, as costgen writes them after the model's DEFCOSTMODEL:
;;;;
;;;;   (defvkcost ad102 "vkCmdCopyBuffer" "src device-local"
;;;;     :gpu (:points 9 :resid 0.12 :terms ((:a 140 3.1) (:bytes 0.0024 1e-05)))
;;;;     :cpu (:points 9 :resid 0.03 :terms ((:a 24 0.2))))
;;;;
;;;; A term is (category value stderr), A's category :a; :points is how many
;;;; measured cases the fit has, :resid its worst relative residual. The
;;;; categories are bytes, pixels, dst-pixels, vertices, draws, sets,
;;;; color-attachments, buffer-barriers, image-barriers, groups-of-64 and
;;;; command-buffers (tools/vkcost/fit.py).

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun register-command-cost (model command group gpu cpu)
    (let ((m (find-cost-model model)) (key (cons command group)))
      (setf (costm-commands m)
            (append (remove key (costm-commands m) :key #'car :test #'equal)
                    (list (list key gpu cpu))))
      key))

  (defun cost-command-groups (model command)
    "the groups MODEL has a measured price of Vulkan COMMAND (a string) in, in its order"
    (loop for e in (costm-commands (find-cost-model model))
          when (string= (car (car e)) command) collect (cdr (car e))))

  (defun cost-fit-price (fit counts)
    "FIT's price at COUNTS, a plist of categories (:bytes 4096 :vertices 3): A, plus
     each term's price times its count, 0 for a category COUNTS lacks; nil for no fit"
    (and fit
         (let ((sum 0))
           (dolist (term (getf fit :terms) sum)
             (setq sum (+ sum (* (second term)
                                 (if (eq (first term) :a) 1 (or (getf counts (first term)) 0)))))))))

  (defun cost-command-price (model command &key group counts (metric :gpu))
    "ns of one Vulkan COMMAND (a string) under MODEL's measured fits: the GPU
     time (METRIC :gpu) or the CPU time (:cpu), of GROUP's fit at COUNTS (see
     COST-FIT-PRICE); with no GROUP, the median over the command's groups (the
     pipeline or the memory not known). nil when MODEL has no price of COMMAND
     or GROUP, or none of METRIC."
    (let* ((m (find-cost-model model))
           (fits (loop for e in (costm-commands m)
                       when (and (string= (car (car e)) command)
                                 (or (null group) (string= (cdr (car e)) group)))
                         collect (if (eq metric :cpu) (third e) (second e))))
           (prices (sort (remove nil (mapcar (lambda (f) (cost-fit-price f counts)) fits)) #'<))
           (n (length prices)))
      (cond ((zerop n) nil)
            ((oddp n) (nth (floor n 2) prices))
            (t (/ (+ (nth (1- (floor n 2)) prices) (nth (floor n 2) prices)) 2))))))

(defmacro defvkcost (model command group &key gpu cpu)
  "The measured price of Vulkan COMMAND in GROUP under cost model MODEL (defined
   before it): GPU and CPU fits (see above, COST-COMMAND-PRICE)."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (register-command-cost ',model ,command ,group ',gpu ',cpu)))

;;; ---- host API calls as commands that wait: the shared vocabulary (docs/hostisa.md) --------------------
;;;
;;; A host API's call, wherever the API is described (an ISA of src/isa: vk's generated vkQueuePresentKHR, mtl's,
;;; i915's DRM ioctls; or a host-only one of src/hostisa: XCB, kevent, ALSA), says how it blocks in one vocabulary,
;;; read by the frame's solver (src/isel/hostisa.lisp):
;;;   :kind      :issue (returns at once, may give an event), :wait (blocks until one), :poll (asks, never
;;;              blocks), :sync (an issue and its wait in one call that cannot be split), :work (the kit's own CPU)
;;;   :on        what a :wait or :sync blocks on: :vblank :fence :period :round-trip :kernel :queue :display
;;;   :operands :reads :writes   its operands (names and kinds), the resources whose state it reads and writes
;;;   :gives :takes              the event an issue gives, the event a wait or poll takes
;;;   :holds                     (resource :until event): lent to the device until the event
;;;   :fd                        its event's wait is a file descriptor (joins the deadline wait)
;;;   :splits                    its finer calls, in order, a coarse call's meaning
;;;   :on-mode                   per mode of a resource ((:fifo :may-wait :queue) ...)
;;;   :cost (:cpu NS :p99 NS :per ((COUNT NS-A-THOUSAND) ...))   a host-only call's measured CPU
;;;   :cost-by-codec ((CODEC :cpu NS :p99 NS) ...)               per-codec measured costs (media back ends)
;;;   :cost-by-size  ((SIZE  :cpu NS :gpu NS) ...)               per-size measured costs (media engines)
;;;   :price (MODEL GROUP)       a call whose CPU is a cost model's measured fit (DEFVKCOST): COST-COMMAND-PRICE
;;;   :p99 NS                    a :price's 99th percentile, or an event's (:after's)
;;;   :after NS                  an event's arrival after its source's moment (a completion after its vblank)
;;;   :late NS                   a deadline wait's lateness
;;; DEFAPICALL API COMMAND PROPS: API a keyword (:vk, :x11-xcb, :unix), COMMAND a string (the API's own name: the
;;; registry's "vkQueuePresentKHR", or the host table's "present-pixmap").

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *api-call-fields*
    '(:kind :on :operands :reads :writes :gives :takes :holds :fd :splits :on-mode :cost :cost-by-codec
      :cost-by-size :price :p99 :after :late :doc))
  (defvar *api-calls* nil "(((api . command) . props) ...), the last first")

  (defun register-api-call (api command props)
    (loop for (k v) on props by #'cddr
          do (unless (member k *api-call-fields*)
               (error "~A's call ~A: ~S is not a field of a call's waits (*API-CALL-FIELDS*)" api command k))
             (when (and (eq k :kind) (not (member v '(:issue :wait :poll :sync :work))))
               (error "~A's call ~A: :kind ~S" api command v)))
    (setq *api-calls* (cons (cons (cons api command) props)
                            (remove-if (lambda (c) (and (eq (caar c) api) (string= (cdar c) command))) *api-calls*)))
    command)

  (defun api-call-props (api command)
    "the waits' fields of API's COMMAND (a string), or nil when it has none"
    (cdr (find-if (lambda (c) (and (eq (caar c) api) (string= (cdar c) command))) *api-calls*))))

(defmacro defapicall (api command &rest props)
  "how host API's COMMAND blocks and what it costs, in the shared vocabulary above"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (register-api-call ,api ,command ',props)))

;;; ---- configure-time driver bans ---------------------------------------------------------------
;;;
;;; Recorded in <build>/gen/vklimits.lisp by cmake/vkdevice.cmake from
;;; tools/ctil/resolute/vulkan/bans.h for SPIR-V/GLSL instructions, features,
;;; limits, and formats fixed by the build:
;;;   (driver-ban line action kind name breaks)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *driver-bans* nil "(line action kind name breaks) of each ban that holds for the build's driver")

  (defun driver-banned (kind name)
    "the ban line (or t when line is 0) of an off ban on NAME of KIND, or nil"
    (let ((b (find-if (lambda (b) (and (eq (second b) :off) (eq (third b) kind) (string= (fourth b) name)))
                      *driver-bans*)))
      (and b (or (first b) 0)))))

(defmacro driver-ban (line action kind name breaks)
  "record a configure-time driver ban in *DRIVER-BANS* (vklimits.lisp)"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *driver-bans* (append *driver-bans* (list (list ,line ,action ,kind ,name ,breaks))))
     nil))
