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

  (defun cost-sem-kinds (body &optional (width 64))
    "the kinds of the operations BODY (semantics forms, unexpanded) performs,
     without duplicates; WIDTH: the integer width of the value in hand (a
     WRAP or SEXT narrows it), for a division. An ISA's own macro is
     expanded (COST-SEM-EXPAND-P), and a list in the operator's place (a
     LET's bindings, a COND's clauses) is walked as well"
    (let ((out nil))
      (labels ((walk (x w)
                 (when (and (consp x) (not (eq (car x) 'quote)))
                   (cond
                     ((consp (car x))
                      (walk (car x) w)
                      (do ((y (cdr x) (cdr y))) ((not (consp y))) (walk (car y) w)))
                     ((cost-sem-expand-p (car x))
                      (walk (macroexpand-1 x) w))
                     (t (walk-op x w)))))
               (walk-op (x w)
                   (let* ((op (car x))
                          (name (and (symbolp op) (symbol-name op)))
                          (kind (cost-sem-op-kind op)))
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
                       (do ((y (cdr x) (cdr y))) ((not (consp y))) (walk (car y) w))))))
        (dolist (form body) (walk form width)))
      (nreverse out)))

  (defun cost-sem-entry (body &optional (model 'generic-cpu))
    "-> the entry BODY (semantics forms) is priced at under MODEL, a model of
     kinds (GENERIC-CPU): its dearest operation's other than :alu (the
     plumbing), :alu when it has no other; and that kind"
    (let ((best nil) (best-kind nil))
      (dolist (k (or (remove :alu (cost-sem-kinds body)) '(:alu)))
        (let ((e (cost-class-entry model k)))
          (when (and e (or (null best) (> (cost-units e) (cost-units best))))
            (setq best e best-kind k))))
      (values best best-kind))))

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
