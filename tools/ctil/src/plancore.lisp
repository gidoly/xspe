;;;; plancore.lisp - ctil's plan of an independent loop, from the build CPU's cost model, in the static subset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ctil's lowering (tools/ctil/c/indep.c, lw_independent) maps a loop declared (independent)
;;;; onto the host (docs/ctil.md, "Independent loops"). lower.c decides nothing by cost: it counts
;;;; the facts of the loop and asks this engine, which decides from the cost model of the BUILD CPU
;;;; (the CPU that runs ctil: cmake/hostcpu.cmake's model) and the pool's measured costs
;;;; (src/core/cost/pool.lisp). The plans:
;;;;
;;;;   serial   the ordinary loop
;;;;   lanes    the loop under CTIL_LANES, for the C compiler's SIMD lanes (a leaf body only)
;;;;   workers  the body as a function of (context, i), its iterations on the pool's threads
;;;;   split    both: n < T ? (serial or lanes) : workers, when the count is not a constant and T
;;;;            is in its type's range (PLNG-THRESHOLD, PLNG-SMALL)
;;;;
;;;; The facts (PLNG-BEGIN, PLNG-FACT), all counts, from the lowering of the body (the body's
;;;; operations, and those of the functions it calls, as lower.c lowered them):
;;;;   - the operations by class (+PLNK-ALU+ ... +PLNK-WIDE+), each at the depth of the inner loops of
;;;;     no constant count around it: 0 (once each iteration), 1, 2 (two or more). An inner loop of a
;;;;     constant count multiplies its operations instead;
;;;;   - a leaf body (lanes are a choice), the nesting in other independent loops (a loop inside a
;;;;     worker runs there: no workers), the count (a constant, or the bits of its type), the bytes
;;;;     of context a worker copies, the widest value of the body in bits (the lanes' element).
;;;;
;;;; The prices, all in thousandths of a cycle of the model's core:
;;;;   - an operation: COST-UNITS of its class's row in the model (src/core/cost.lisp: 1000 per cycle
;;;;     of reciprocal throughput, plus the latency): the body as a stream of independent operations;
;;;;     a call of a Lisp function, the pool's :call (the function's own operations count apart);
;;;;   - an iteration: the sum, an inner loop of no constant count +PLNK-TRIP+ times;
;;;;   - lanes: the vector's bits (the model's features: avx2 256, sse2 128) over the widest value;
;;;;   - workers: the pool's :start and the copy of the context once, then each iteration the pool's
;;;;     :item and its share of the work, 1 / :threads.
;;;; The plans are domains of a passplan table (src/core/passplan.lisp, PP-RT-TABLE), the solve
;;;; picks among them by those prices (PLNK-DECIDE): domain 0 the plan of one thread (serial or
;;;; lanes), 1 the workers, 2 on one for each GPU slot ctil calibrated (PLNG-GPU-SLOT). A constant
;;;; count is the domain PP-RT-PICK-ITEMS picks for it; a count known at run time is the lower
;;;; envelope of the domains' prices over the counts of its type (PP-RT-ENVELOPE), lower.c's cascade
;;;; of tests of the count (PLNG-SEGS). Of the CPU alone that is the split: the workers from the
;;;; count where n * (small - item / threads - pool item) > start.
;;;;
;;;; This file is an engine (docs/ctil.md, "Engines"): ctil lowers the entries (PLNG-...) into
;;;; ctil2 and ctil, and lower.c calls their C through the engine table. btil has none and keeps
;;;; the fixed plan (a leaf: lanes; the outermost other: workers; else serial). Its load-time part
;;;; (the prices, from the model and the pool's entry) runs once, when ctil lowers this file: the
;;;; entries read only the integers it leaves.
;;;;
;;;; A GPU slot's domain (Phase 1.5) has the slot's own memory, and the facts gpudisp measured of it
;;;; (ctil_gpu_probe, tools/btil/src/gpudisp.c) are its prices as they are: the launch (launch_fs),
;;;; the copies between the host's memory and the slot's (the transfers' rate, from copy_mbps and
;;;; stage_mbps as the dispatch takes them), an iteration at the device's rate (ops * op_fs) and one
;;;; alone in a lane (ops * lane_fs: the domain's item latency, PP-RT-EXEC-COST's floor). The CPU's
;;;; clock probe (ctil_cpu_probe's cycle_fs, fs per core cycle = 1000 thousandths of a cycle) turns
;;;; femtoseconds into the model's thousandths of a cycle, the unit of the table. Uncalibrated (no slot),
;;;; the table has the CPU's two domains: the plans are those of before. The body is the kernel
;;;; lower.c's kernel lowering (tools/ctil/c/kern.c) makes, its calls inlined: the facts priced are
;;;; the calls' too.

(in-package :isel)

;;; ---- codes: what lower.c gives and takes (lower.c's PF_ and PLAN_ names, in the same order) ----

(defconstant +plnk-alu+ 0 "integer add, subtract, logic, min and max, of 64 bits at most")
(defconstant +plnk-mul+ 1 "integer multiply")
(defconstant +plnk-div+ 2 "integer divide, remainder, floor and the like")
(defconstant +plnk-shift+ 3 "shifts and bit fields (ash, ldb, dpb)")
(defconstant +plnk-branch+ 4 "compares and branches (if, =, <, ...)")
(defconstant +plnk-load8+ 5 "a load of an array element or a slot of 8 bits")
(defconstant +plnk-load16+ 6)
(defconstant +plnk-load32+ 7)
(defconstant +plnk-load64+ 8 "64 bits, a pointer, or wider")
(defconstant +plnk-store8+ 9 "a store of 8 bits")
(defconstant +plnk-store16+ 10)
(defconstant +plnk-store32+ 11)
(defconstant +plnk-store64+ 12)
(defconstant +plnk-fadd+ 13 "float add, subtract, compare, convert")
(defconstant +plnk-fmul+ 14 "float multiply")
(defconstant +plnk-fdiv+ 15 "float divide and square root")
(defconstant +plnk-call+ 16 "a call of a Lisp function (its operations count apart)")
(defconstant +plnk-host+ 17 "a call of a host function")
(defconstant +plnk-loop+ 18 "an inner loop met")
(defconstant +plnk-wide+ 19 "integer operation of more than 64 bits")
(defconstant +plnk-classes+ 20)
(defconstant +plnk-depths+ 3 "0: once each iteration; 1: in an inner loop of no constant count; 2: in two or more")

(defconstant +plnk-serial+ 0)
(defconstant +plnk-lanes+ 1)
(defconstant +plnk-workers+ 2)
(defconstant +plnk-split+ 3 "n < threshold: the small plan (PLNG-SMALL), else workers")
(defconstant +plnk-gpu+ 4 "n >= threshold: calibrated CPU-vs-GPU runtime dispatch (PLNG-GPU-*)")

;; GPU eligibility refusal codes (PLNG-GPU-REFUSE -> lower.c)
(defconstant +plnk-gpu-ok+ 0 "eligible for GPU dispatch")
(defconstant +plnk-gpu-uncal+ 1 "uncalibrated: no GPU/CPU probe prices")
(defconstant +plnk-gpu-nest+ 2 "nested inside an enclosing independent loop")
(defconstant +plnk-gpu-not-leaf+ 3 "non-leaf body (inner loop or call) that no kernel lowering took")
(defconstant +plnk-gpu-call+ 4 "calls a Lisp function that no kernel lowering inlined")
(defconstant +plnk-gpu-host+ 5 "calls a host function")
(defconstant +plnk-gpu-wide+ 6 "integer wider than 64 bits")
(defconstant +plnk-gpu-f64+ 7 "uses 64-bit float (f64)")
(defconstant +plnk-gpu-struct+ 8 "uses struct/string/aggregate capture")
(defconstant +plnk-gpu-global+ 9 "writes global scalar state")
(defconstant +plnk-gpu-indirect+ 10 "uses indirect array/pointer access")
(defconstant +plnk-gpu-no-int64+ 11 "uses 64-bit integer without device Int64 support")
(defconstant +plnk-gpu-kernel+ 12 "the kernel lowering refused the body (lower.c says why)")
(defconstant +plnk-gpu-price+ 13 "CPU is cheaper than GPU at loop count/type")

;; Loop GPU-eligibility flags bitmask (PLNG-GPU-FLAGS), from the kernel lowering (tools/ctil/c/kern.c)
(defconstant +plnk-flag-f64+ 1)
(defconstant +plnk-flag-struct+ 2)
(defconstant +plnk-flag-global+ 4)
(defconstant +plnk-flag-no-kernel+ 8 "the kernel lowering refused the body")
(defconstant +plnk-flag-indirect+ 16)
(defconstant +plnk-flag-int64+ 32)
(defconstant +plnk-flag-kernel+ 64
  "the kernel lowering took the body: its calls inlined, its inner loops thetas, the checks of its C (an index,
   a narrowing, a divisor) in the kernel, an iteration that fails one run again on the CPU")

(defconstant +plnk-trip+ 16
  "the iterations of an inner loop whose count is not a constant: no fact says it (a guess; a later
   step can give the count's range as a fact)")
(defconstant +plnk-fact-max+ #xFFFFF "a fact above it counts as it: no product overflows 64 bits")
(defconstant +plnk-wide-alus+ 4
  "an operation on more than 64 bits: two words and a carry or a borrow between them (kit_add128 and
   the like, ctilrt.h), about 4 integer operations")

;;; ---- the prices: computed once, when ctil loads this file ------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *plnk-rows*
    '((0 :alu) (1 :imul :mul) (2 :div64 :div) (3 :shift) (4 :br :branch)
      (5 :load) (6 :load) (7 :load) (8 :load) (9 :store) (10 :store) (11 :store) (12 :store)
      (13 :vfadd :fadd) (14 :vfmul :fmul) (15 :vfdivd :fdiv64))
    "(class row...): the rows of a cost model that price each class of operation, the first that the
     model has: an x86 model's class (src/isa/x86/cost/<model>.lisp), else the generic model's kind
     (src/core/cost/generic.lisp)")

  (defun plnk-model ()
    "the build CPU's cost model (the one the build loaded before this file)"
    (find-cost-model *cost-cpu*))

  (defun plnk-row-price (rows)
    "COST-UNITS of the first of ROWS that the model has"
    (let ((e (some (lambda (r) (cost-class-entry (plnk-model) r)) rows)))
      (unless e
        (error "plancore: cost model ~A has none of the rows ~S" (costm-name (plnk-model)) rows))
      (cost-units e)))

  (defun plnk-host-threads ()
    "the build host's online logical CPU count from --set plnk-host-threads=N, or nil when unset"
    (let ((s (core::build-setting "plnk-host-threads")))
      (when (and (stringp s) (> (length s) 0))
        (let ((n (parse-integer s :junk-allowed t)))
          (when (and (integerp n) (> n 0)) n)))))

  (defun plnk-pool-entry ()
    (core::pool-costs (costm-name (plnk-model)) (plnk-host-threads)))

  (defun plnk-pool (key)
    "the pool's cost KEY on the model's machine, in thousandths of a cycle (:threads as it is); 0 when
     the model has no entry in src/core/cost/pool.lisp. :threads uses the build host's online thread
     count when provided (--set plnk-host-threads=N) rather than hardcoding the measured SKU's."
    (let ((p (plnk-pool-entry)))
      (cond ((null p) 0)
            ((eq key :threads) (or (plnk-host-threads) (getf p :threads)))
            (t (round (* 1000 (getf p key)))))))

  (defun plnk-prices ()
    (let ((v (make-array +plnk-classes+ :element-type '(unsigned-byte 32) :initial-element 0)))
      (dolist (r *plnk-rows*)
        (setf (aref v (car r)) (plnk-row-price (cdr r))))
      (setf (aref v +plnk-call+) (plnk-pool :call)
            (aref v +plnk-host+) (plnk-pool :call)
            (aref v +plnk-loop+) (plnk-row-price '(:br :branch))
            (aref v +plnk-wide+) (* +plnk-wide-alus+ (aref v +plnk-alu+)))
      (dotimes (k +plnk-classes+)
        (unless (< (aref v k) #x1000000)
          (error "plancore: the price of class ~D, ~D, is not below 2^24 (PLNK-ITEM-COST)" k (aref v k))))
      v))

  (defun plnk-vector-bits ()
    "the widest vector the C compiler gives the lanes, from the model's features: 256 for AVX2 (also
     with AVX-512: clang and GCC prefer 256-bit vectors on those cores unless told), 128 for SSE2
     and for a model that names no features (the generic one: x86-64's baseline)"
    (let ((f (getf (costm-props (plnk-model)) :features)))
      (if (or (member "avx2" f :test #'string=) (member "avx" f :test #'string=)) 256 128))))

(declaim (type (simple-array (unsigned-byte 32) (20)) *plnk-price*))
(defparameter *plnk-price* (plnk-prices) "each class's price, in thousandths of a cycle")
(defconstant +plnk-vbits+ (plnk-vector-bits))
(defconstant +plnk-threads+ (max 1 (or (plnk-pool :threads) 1)))
(defconstant +plnk-measured+ (if (plnk-pool-entry) 1 0)
  "1 when the pool was measured on the model's machine: else the fixed plan")
(defconstant +plnk-start+ (plnk-pool :start))
(defconstant +plnk-item+ (plnk-pool :item))

(when (= +plnk-measured+ 0)
  (warn "plancore: cost model ~A has no pool costs (src/core/cost/pool.lisp): ctil plans its loops by ~
         the fixed rule" (costm-name (plnk-model))))

;;; ---- the store ----------------------------------------------------------------------------------

(defconstant +plnk-facts+ (* +plnk-classes+ +plnk-depths+))

(defconstant +plnk-gpu-max+ 6 "GPU slots the table has domains for: 8 (+PP-RT-MAX-DOMAINS+) but the CPU's two")
(defconstant +plnk-dom-small+ 0 "the domains of the table: the plan of one thread")
(defconstant +plnk-dom-workers+ 1 "the workers")
(defconstant +plnk-dom-gpu+ 2 "GPU slot K's domain: 2 + K, its memory 1 + K (the host's is 0)")

(defstore plnkg *plnkg*
  (leaf) (nest) (has-const) (count) (cbits) (ctx) (wmax)
  (facts +plnk-facts+)
  (small) (threshold nil (unsigned-byte 32)) (item nil (unsigned-byte 64))
  ;; the last decision's segments: from count SEG-FROM, plan SEG-PLAN (+PLNK-SERIAL+ to +PLNK-GPU+), on the
  ;; GPU slot SEG-SLOT (its probe's index)
  (nseg) (seg-from +pp-rt-max-segs+) (seg-plan +pp-rt-max-segs+) (seg-slot +pp-rt-max-segs+)
  (gpu-ok)
  (gpu-flags)
  (gpu-refuse)
  ;; the calibrated GPU slots (PLNG-GPU-SLOT): ctil_gpu_probe's index and measures, int64 1 with shaderInt64
  (gpu-n)
  (gpu-index +plnk-gpu-max+)
  (gpu-launch-fs +plnk-gpu-max+ (unsigned-byte 64))
  (gpu-op-fs +plnk-gpu-max+ (unsigned-byte 64))
  (gpu-lane-fs +plnk-gpu-max+ (unsigned-byte 64))
  (gpu-mbps +plnk-gpu-max+ (unsigned-byte 64))
  (gpu-int64 +plnk-gpu-max+)
  ;; the loop's kernel as a calibration measured it on slot K (PLNG-GPU-KERNEL): an iteration alone and an
  ;; iteration at its largest count, in place of the probes' lane and rate; GPU-MEASURED 1 when the reported
  ;; slot's prices are those (else the lane probe's, a lower bound)
  (gpu-kset +plnk-gpu-max+)
  (gpu-klat +plnk-gpu-max+ (unsigned-byte 64))
  (gpu-kper +plnk-gpu-max+ (unsigned-byte 64))
  (gpu-measured)
  (cpu-op-fs nil (unsigned-byte 64))
  (gpu-bytes)
  (gpu-up-bytes nil (unsigned-byte 64))
  (gpu-rb-bytes nil (unsigned-byte 64))
  (gpu-fixed-bytes nil (unsigned-byte 64))
  (gpu-xfer-set)
  (gpu-xfer-fs nil (unsigned-byte 64))
  (gpu-eff-launch nil (unsigned-byte 64))
  (gpu-per nil (unsigned-byte 64))
  (gpu-lat nil (unsigned-byte 64))
  (cpu-per nil (unsigned-byte 64)))

(defmacro plnkg (slot &optional i)
  "the store's SLOT (element I of an array)"
  (if i
      `(aref (,(intern (format nil "PLNKG-~A" slot) :isel) *plnkg*) ,i)
      `(,(intern (format nil "PLNKG-~A" slot) :isel) *plnkg*)))

;;; ---- the decision -----------------------------------------------------------------------------

(defun plnk-item-cost ()
  "an iteration's cost: each class's operations at their price, an inner loop's +PLNK-TRIP+ times"
  (let ((sum 0))
    (declare (type (unsigned-byte 64) sum))
    (dotimes (k +plnk-classes+)
      ;; a price is below 2^24 (16000 cycles: a row's dearest is a divide's tens), a fact at most
      ;; +PLNK-FACT-MAX+ (PLNG-FACT): each product fits 52 bits, their sum 58
      (let ((p (the (unsigned-byte 24) (aref *plnk-price* k)))
            (f0 (the (unsigned-byte 20) (plnkg facts (* k +plnk-depths+))))
            (f1 (the (unsigned-byte 20) (plnkg facts (+ (* k +plnk-depths+) 1))))
            (f2 (the (unsigned-byte 20) (plnkg facts (+ (* k +plnk-depths+) 2)))))
        (declare (type (unsigned-byte 24) p) (type (unsigned-byte 20) f0 f1 f2))
        (setq sum (the (unsigned-byte 64)
                       (+ sum (* p f0) (* p +plnk-trip+ f1) (* p +plnk-trip+ +plnk-trip+ f2))))))
    sum))

(defun plnk-lanes ()
  "the lanes of a vector for the widest value of the body: at least 1"
  (let ((w (plnkg wmax)) (e 8))
    (declare (type (unsigned-byte 32) w e))
    (loop while (and (< e w) (< e 64)) do (setq e (* e 2)))
    (max 1 (floor +plnk-vbits+ e))))

(defun plnk-total-ops ()
  "weighted operation count of one iteration across all classes and inner loop depths"
  (let ((sum 0))
    (declare (type (unsigned-byte 64) sum))
    (dotimes (k +plnk-classes+)
      (let* ((f0 (the (unsigned-byte 20) (plnkg facts (* k +plnk-depths+))))
             (f1 (the (unsigned-byte 20) (plnkg facts (+ (* k +plnk-depths+) 1))))
             (f2 (the (unsigned-byte 20) (plnkg facts (+ (* k +plnk-depths+) 2))))
             (w (if (= k +plnk-wide+) +plnk-wide-alus+ 1)))
        (declare (type (unsigned-byte 20) f0 f1 f2) (type (unsigned-byte 64) w))
        (setq sum (the (unsigned-byte 64)
                       (+ sum (* w (+ f0 (* +plnk-trip+ f1) (* +plnk-trip+ +plnk-trip+ f2))))))))
    sum))

(defun plnk-item-bytes ()
  "bytes transferred per iteration (upload + readback with staging widening: 4x for writable
   u8/i8, 2x for writable u16/i16, 1x for 32/64-bit or read-only)"
  (when (= (plnkg gpu-xfer-set) 1)
    (return-from plnk-item-bytes
      (the (unsigned-byte 64) (+ (plnkg gpu-up-bytes) (plnkg gpu-rb-bytes) (plnkg gpu-bytes)))))
  (let ((sum (the (unsigned-byte 64) (plnkg gpu-bytes))))
    (declare (type (unsigned-byte 64) sum))
    (dotimes (i 4)
      (let* ((bw (the (unsigned-byte 64) (ash 1 (the (unsigned-byte 2) i))))
             (lk (+ +plnk-load8+ i))
             (sk (+ +plnk-store8+ i))
             (lf0 (the (unsigned-byte 20) (plnkg facts (* lk +plnk-depths+))))
             (lf1 (the (unsigned-byte 20) (plnkg facts (+ (* lk +plnk-depths+) 1))))
             (lf2 (the (unsigned-byte 20) (plnkg facts (+ (* lk +plnk-depths+) 2))))
             (sf0 (the (unsigned-byte 20) (plnkg facts (* sk +plnk-depths+))))
             (sf1 (the (unsigned-byte 20) (plnkg facts (+ (* sk +plnk-depths+) 1))))
             (sf2 (the (unsigned-byte 20) (plnkg facts (+ (* sk +plnk-depths+) 2))))
             (ln (+ lf0 (* +plnk-trip+ lf1) (* +plnk-trip+ +plnk-trip+ lf2)))
             (sn (+ sf0 (* +plnk-trip+ sf1) (* +plnk-trip+ +plnk-trip+ sf2)))
             ;; Writable 8-bit/16-bit elements widen to 32-bit staging words (4x / 2x); read-only stays 1x.
             (wb (if (and (< i 2) (> sn 0)) 4 bw))
             (n (+ (* (if (> sn 0) wb bw) ln) (* wb sn))))
        (declare (type (unsigned-byte 64) bw ln sn wb n) (type (unsigned-byte 20) lf0 lf1 lf2 sf0 sf1 sf2))
        (setq sum (the (unsigned-byte 64) (+ sum n)))))
    sum))

(defun plnk-class-count (cls)
  "total operations of fact class CLS across depths 0..2"
  (declare (type u32 cls))
  (let ((f0 (the (unsigned-byte 20) (plnkg facts (* cls +plnk-depths+))))
        (f1 (the (unsigned-byte 20) (plnkg facts (+ (* cls +plnk-depths+) 1))))
        (f2 (the (unsigned-byte 20) (plnkg facts (+ (* cls +plnk-depths+) 2)))))
    (declare (type (unsigned-byte 20) f0 f1 f2))
    (the (unsigned-byte 32) (+ f0 f1 f2))))

;; the table of the loop being planned (PLNK-TABLE) and its envelope's segments (PP-RT-ENVELOPE)
(declaim (type pp-rt-table *plnk-tbl*) (type pp-rt-env *plnk-env*))
(defvar *plnk-tbl* (make-pp-rt-table) "the passplan table of the loop being planned")
(defvar *plnk-env* (make-pp-rt-env) "its lower envelope over the counts of its type")

(defun plnk-gpu-int64-slots ()
  "the calibrated slots with shaderInt64"
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (k (plnkg gpu-n))
      (when (/= (plnkg gpu-int64 k) 0) (setq n (+ n 1))))
    n))

(defun plnk-gpu-refuse ()
  "check GPU eligibility and record +PLNK-GPU-*+ refusal code in (PLNKG GPU-REFUSE) -> code (0 = eligible)"
  (let* ((flags (plnkg gpu-flags))
         (why
           (cond
             ((or (/= (plnkg gpu-ok) 1) (= (plnkg gpu-n) 0) (= (plnkg cpu-op-fs) 0))
              +plnk-gpu-uncal+)
             ((/= (plnkg nest) 0) +plnk-gpu-nest+)
             ((> (plnk-class-count +plnk-host+) 0) +plnk-gpu-host+)
             ((/= (logand flags +plnk-flag-global+) 0) +plnk-gpu-global+)
             ((/= (logand flags +plnk-flag-f64+) 0) +plnk-gpu-f64+)
             ((/= (logand flags +plnk-flag-struct+) 0) +plnk-gpu-struct+)
             ((/= (logand flags +plnk-flag-indirect+) 0) +plnk-gpu-indirect+)
             ((/= (logand flags +plnk-flag-no-kernel+) 0) +plnk-gpu-kernel+)
             ;; a kernel the lowering took has its calls inlined and its inner loops as thetas
             ((and (> (plnk-class-count +plnk-call+) 0) (= (logand flags +plnk-flag-kernel+) 0))
              +plnk-gpu-call+)
             ((and (/= (plnkg leaf) 1) (= (logand flags +plnk-flag-kernel+) 0))
              +plnk-gpu-not-leaf+)
             ;; a kernel computes in 64 bits, and traps (to the CPU) where a value would pass them
             ((and (> (plnk-class-count +plnk-wide+) 0) (= (logand flags +plnk-flag-kernel+) 0))
              +plnk-gpu-wide+)
             ((and (/= (logand flags +plnk-flag-int64+) 0) (= (plnk-gpu-int64-slots) 0))
              +plnk-gpu-no-int64+)
             (t +plnk-gpu-ok+))))
    (declare (type (unsigned-byte 32) flags why))
    (setf (plnkg gpu-refuse) why)
    why))

(defun plnk-gpu-eligible-p ()
  "1 when calibrated GPU prices are available and the loop satisfies all GPU eligibility rules"
  (if (= (plnk-gpu-refuse) +plnk-gpu-ok+) 1 0))

(defun plnk-cycles-to-fs (mcycles cycle-fs)
  "convert MCYCLES (thousandths of a core cycle) to femtoseconds via calibrated CPU CYCLE-FS (fs per core cycle)"
  (declare (type (unsigned-byte 64) mcycles cycle-fs))
  (let* ((q (floor mcycles 1000))
         (r (mod mcycles 1000))
         (hi (if (> q #xFFFFFFFF) #xFFFFFFFF q))
         (fs (+ (* hi cycle-fs) (floor (* r cycle-fs) 1000))))
    (declare (type (unsigned-byte 64) q r hi fs))
    (max 1 fs)))

(defun plnk-fs-to-mc (fs)
  "FS femtoseconds in the table's unit, thousandths of a core cycle (1000 mcycles = 1 core cycle = cpu-cycle-fs fs)"
  (declare (type (unsigned-byte 64) fs))
  (let* ((cy (max 1 (plnkg cpu-op-fs)))
         (q (floor fs cy))
         (r (mod fs cy)))
    (declare (type (unsigned-byte 64) cy q r))
    (pp-rt-sat-add (pp-rt-sat-mul q 1000) (floor (pp-rt-sat-mul r 1000) cy))))

(defun plnk-mbps-per-kib-fs (mbps)
  "a KiB's time at MBPS megabytes a second, in femtoseconds (0: no rate measured)"
  (declare (type (unsigned-byte 64) mbps))
  (if (= mbps 0) 0 (floor (* 1024 1000000000) mbps)))

(defun plnk-dom (d mem launch per lat avail)
  "domain D of the table: in memory MEM, its launch, an item's price, one item alone's; AVAIL 1 when the loop
   may run there"
  (declare (type u32 d mem avail) (type (unsigned-byte 64) launch per lat))
  (let ((tbl *plnk-tbl*) (i (+ (* d 32) +pp-op-dispatch+)))
    (declare (type u32 i))
    (setf (aref (pprt-dom-mem tbl) d) mem
          (aref (pprt-dom-cap tbl) d) 0
          (aref (pprt-dom-min-bytes tbl) d) 0
          (aref (pprt-dom-op-mask tbl) d) (ash 1 +pp-op-dispatch+)
          (aref (pprt-dom-launch tbl) d) launch
          (aref (pprt-dom-per-item tbl) i) per
          (aref (pprt-dom-item-lat tbl) i) lat)
    (pp-rt-set-domain-avail tbl d avail)
    nil))

(defun plnk-table (small wrk-p start wper gpu-p ops)
  "the table of the loop: SMALL the plan of one thread's price of an iteration; the workers when WRK-P, START
   and WPER; when GPU-P each calibrated slot, OPS an iteration's operations"
  (declare (type (unsigned-byte 64) small start wper ops) (type u32 wrk-p gpu-p))
  (let* ((tbl *plnk-tbl*)
         (ns (if (= gpu-p 1) (plnkg gpu-n) 0))
         (int64-p (/= (logand (plnkg gpu-flags) +plnk-flag-int64+) 0))
         (op (min ops #xFFFFFFFF)))
    (declare (type u32 ns) (type (unsigned-byte 64) op))
    (setf (pprt-ndomains tbl) (+ +plnk-dom-gpu+ ns) (pprt-nmems tbl) (+ 1 ns) (pprt-dom-avail tbl) 0)
    (plnk-dom +plnk-dom-small+ 0 0 small 0 1)
    (plnk-dom +plnk-dom-workers+ 0 start wper 0 wrk-p)
    (dotimes (k ns)
      (let ((pk (plnk-fs-to-mc (plnk-mbps-per-kib-fs (plnkg gpu-mbps k))))
            (m (+ k 1)))
        (declare (type (unsigned-byte 64) pk) (type u32 m))
        (plnk-dom (+ +plnk-dom-gpu+ k) m
                  (plnk-fs-to-mc (plnkg gpu-launch-fs k))
                  (max 1 (plnk-fs-to-mc (if (= (plnkg gpu-kset k) 1)
                                            (plnkg gpu-kper k)
                                            (pp-rt-sat-mul ops (plnkg gpu-op-fs k)))))
                  ;; an iteration's chain in one lane: the kernel's measure, else the probe's lane (both factors
                  ;; below 2^32)
                  (plnk-fs-to-mc (if (= (plnkg gpu-kset k) 1)
                                     (plnkg gpu-klat k)
                                     (* op (min (plnkg gpu-lane-fs k) #xFFFFFFFF))))
                  (if (and (/= (plnkg gpu-kset k) 2) (or (not int64-p) (/= (plnkg gpu-int64 k) 0))) 1 0))
        ;; the copies between the host's memory and the slot's, each way at the measured rate
        (setf (aref (pprt-xfer-launch tbl) m) 0 (aref (pprt-xfer-per-kib tbl) m) pk (aref (pprt-xfer-bmask tbl) m) 0
              (aref (pprt-xfer-launch tbl) (* m 8)) 0 (aref (pprt-xfer-per-kib tbl) (* m 8)) pk
              (aref (pprt-xfer-bmask tbl) (* m 8)) 0)))
    nil))

(defun plnk-item-in ()
  "the bytes an iteration moves to the GPU"
  (if (= (plnkg gpu-xfer-set) 1) (pp-rt-sat-add (plnkg gpu-up-bytes) (plnkg gpu-bytes)) (plnk-item-bytes)))

(defun plnk-item-out ()
  "the bytes an iteration moves back"
  (if (= (plnkg gpu-xfer-set) 1) (plnkg gpu-rb-bytes) 0))

(defun plnk-seg (from plan slot)
  "a segment of the decision: from count FROM, PLAN (on GPU slot SLOT); the same plan as the last one's
   lengthens it"
  (declare (type (unsigned-byte 64) from) (type u32 plan slot))
  (let ((s (plnkg nseg)))
    (declare (type u32 s))
    (when (and (or (= s 0) (/= (plnkg seg-plan (- s 1)) plan)) (< s +pp-rt-max-segs+))
      (setf (plnkg seg-from s) (min from #xFFFFFFFF) (plnkg seg-plan s) plan (plnkg seg-slot s) slot
            (plnkg nseg) (+ s 1))))
  nil)

(defun plnk-dom-plan (d small-plan)
  "the plan of domain D (#xFFFFFFFF, none legal: the plan of one thread)"
  (declare (type u32 d small-plan))
  (cond ((= d +plnk-dom-workers+) +plnk-workers+)
        ((and (>= d +plnk-dom-gpu+) (/= d #xFFFFFFFF)) +plnk-gpu+)
        (t small-plan)))

(defun plnk-gpu-report (k ops ctx-b item-b cpu-best-per)
  "the prices --plan-debug says and CTIL_GPU_FOR_KERNEL is given, of slot K, in femtoseconds"
  (declare (type u32 k) (type (unsigned-byte 64) ops ctx-b item-b cpu-best-per))
  (let* ((mbps (plnkg gpu-mbps k))
         (ctx-move (if (and (> ctx-b 0) (> mbps 0)) (floor (* (min ctx-b #xFFFFFFFF) 1000000000) mbps) 0))
         (item-move (if (and (> item-b 0) (> mbps 0)) (floor (* (min item-b #xFFFFFFFF) 1000000000) mbps) 0)))
    (declare (type (unsigned-byte 64) mbps ctx-move item-move))
    (setf (plnkg gpu-eff-launch) (pp-rt-sat-add (plnkg gpu-launch-fs k) ctx-move)
          (plnkg gpu-per) (max 1 (pp-rt-sat-add (if (= (plnkg gpu-kset k) 1)
                                                    (plnkg gpu-kper k)
                                                    (pp-rt-sat-mul ops (plnkg gpu-op-fs k)))
                                                item-move))
          (plnkg gpu-lat) (if (= (plnkg gpu-kset k) 1)
                              (plnkg gpu-klat k)
                              (* (min ops #xFFFFFFFF) (min (plnkg gpu-lane-fs k) #xFFFFFFFF)))
          (plnkg gpu-measured) (if (= (plnkg gpu-kset k) 1) 1 0)
          (plnkg gpu-xfer-fs) item-move
          (plnkg cpu-per) cpu-best-per)
    nil))

(defun plnk-decide ()
  "the plan of the loop of the facts: its segments (PLNG-SEGS), and +PLNK-SERIAL+, +PLNK-LANES+, +PLNK-WORKERS+
   or +PLNK-GPU+ when it is one, +PLNK-SPLIT+ when they are more (then THRESHOLD and SMALL: the second's count
   and the first's plan)"
  (let* ((c (plnk-item-cost))
         (small-plan (if (= (plnkg leaf) 1) +plnk-lanes+ +plnk-serial+))
         (small (if (= (plnkg leaf) 1) (floor c (plnk-lanes)) c))
         (share (floor c +plnk-threads+))
         ;; the context, copied once: its 8-byte words at a store's price
         (start (+ +plnk-start+ (* (ceiling (plnkg ctx) 8) (aref *plnk-price* +plnk-store64+))))
         (wper (+ share +plnk-item+))
         (gpu-p (plnk-gpu-eligible-p))
         ;; a loop inside a worker runs there: no workers; nor on one thread
         (wrk-p (if (and (= +plnk-measured+ 1) (= (plnkg nest) 0) (> +plnk-threads+ 1)) 1 0))
         ;; the pool not measured: the fixed rule (btil's) where one thread's plan is the CPU's
         (one-plan (cond
                     ((= +plnk-measured+ 1) small-plan)
                     ((= (plnkg leaf) 1) +plnk-lanes+)
                     ((= (plnkg nest) 0) +plnk-workers+)
                     (t +plnk-serial+)))
         (ops (max 1 (plnk-total-ops)))
         (in-b (plnk-item-in))
         (out-b (plnk-item-out))
         (ctx-b (pp-rt-sat-add (min (the (unsigned-byte 64) (plnkg ctx)) #xFFFFFFFF) (plnkg gpu-fixed-bytes)))
         (max-n (cond
                  ((= (plnkg has-const) 1) (plnkg count))
                  ((>= (plnkg cbits) 32) #xFFFFFFFF)
                  (t (- (ash 1 (the (unsigned-byte 5) (plnkg cbits))) 1))))
         (gpu-slot #xFFFFFFFF))
    (declare (type (unsigned-byte 64) c small share start wper ops in-b out-b ctx-b max-n)
             (type u32 small-plan gpu-p wrk-p one-plan gpu-slot))
    (setf (plnkg item) c (plnkg small) small-plan (plnkg threshold) 0 (plnkg nseg) 0
          (plnkg gpu-eff-launch) 0 (plnkg gpu-per) 0 (plnkg gpu-lat) 0 (plnkg cpu-per) 0 (plnkg gpu-xfer-fs) 0)
    (plnk-table small wrk-p start wper gpu-p ops)
    (if (= (plnkg has-const) 1)
        (let ((d (pp-rt-pick-items *plnk-tbl* +pp-op-dispatch+ max-n ctx-b in-b out-b 0 0)))
          (declare (type u32 d))
          (when (and (>= d +plnk-dom-gpu+) (/= d #xFFFFFFFF))
            (setq gpu-slot (- d +plnk-dom-gpu+)))
          (plnk-seg 1 (if (= d +plnk-dom-small+) one-plan (plnk-dom-plan d small-plan))
                    (if (= gpu-slot #xFFFFFFFF) 0 (plnkg gpu-index gpu-slot))))
        (let ((ns (pp-rt-envelope *plnk-tbl* +pp-op-dispatch+ max-n ctx-b in-b out-b 0 0 *plnk-env*)))
          (declare (type u32 ns))
          (dotimes (i ns)
            (let ((d (aref (ppe-dom *plnk-env*) i)))
              (declare (type u32 d))
              (when (and (>= d +plnk-dom-gpu+) (/= d #xFFFFFFFF) (= gpu-slot #xFFFFFFFF))
                (setq gpu-slot (- d +plnk-dom-gpu+)))
              (plnk-seg (aref (ppe-from *plnk-env*) i)
                        (if (= d +plnk-dom-small+) one-plan (plnk-dom-plan d small-plan))
                        (if (and (>= d +plnk-dom-gpu+) (/= d #xFFFFFFFF)) (plnkg gpu-index (- d +plnk-dom-gpu+)) 0))))
          ;; the pool runs a loop of one iteration in its caller: no test for so few
          (when (and (>= (plnkg nseg) 2) (<= (plnkg seg-from 1) 2) (= (plnkg seg-plan 1) +plnk-workers+)
                     (/= (plnkg seg-plan 0) +plnk-gpu+))
            (dotimes (i (- (plnkg nseg) 1))
              (setf (plnkg seg-from i) (if (= i 0) 1 (plnkg seg-from (+ i 1)))
                    (plnkg seg-plan i) (plnkg seg-plan (+ i 1))
                    (plnkg seg-slot i) (plnkg seg-slot (+ i 1))))
            (setf (plnkg nseg) (- (plnkg nseg) 1)))
          (when (= ns 0)
            (plnk-seg 1 one-plan 0))))
    ;; the GPU's prices (of its first segment's slot, or of the cheapest slot for the largest count), and why not
    (when (= gpu-p 1)
      (let* ((cpu-cy (plnkg cpu-op-fs))
             (cpu-small-fs (plnk-cycles-to-fs small cpu-cy))
             (cpu-wrk-per (if (= wrk-p 1) (plnk-cycles-to-fs wper cpu-cy) cpu-small-fs))
             (k gpu-slot))
        (declare (type (unsigned-byte 64) cpu-cy cpu-small-fs cpu-wrk-per) (type u32 k))
        (when (= k #xFFFFFFFF)
          (setq k 0)
          (let ((best 0) (seen 0))
            (declare (type (unsigned-byte 128) best) (type u32 seen))
            (dotimes (j (plnkg gpu-n))
              (let ((d (+ +plnk-dom-gpu+ j)))
                (declare (type u32 d))
                (when (pp-rt-items-legal-p *plnk-tbl* d +pp-op-dispatch+ (max 1 max-n) ctx-b in-b)
                  (let ((cj (pp-rt-items-cost *plnk-tbl* d +pp-op-dispatch+ (max 1 max-n) ctx-b in-b out-b 0 0)))
                    (declare (type (unsigned-byte 128) cj))
                    (when (or (= seen 0) (< cj best)) (setq best cj k j seen 1))))))))
        (plnk-gpu-report k ops ctx-b (pp-rt-sat-add in-b out-b) (min cpu-small-fs cpu-wrk-per))
        (when (= gpu-slot #xFFFFFFFF)
          (setf (plnkg gpu-refuse) +plnk-gpu-price+))))
    (when (>= (plnkg nseg) 2)
      (setf (plnkg threshold) (plnkg seg-from 1))
      (when (or (= (plnkg seg-plan 0) +plnk-serial+) (= (plnkg seg-plan 0) +plnk-lanes+))
        (setf (plnkg small) (plnkg seg-plan 0))))
    (if (= (plnkg nseg) 1) (plnkg seg-plan 0) +plnk-split+)))

;;; ---- the entries: what lower.c calls ---------------------------------------------------------

(defmacro plan-entry (name c-name lambda-list &body body)
  "an entry of the plan, for lower.c: ctil lowers it into itself, as plnc_C-NAME (core's
   DEFINE-ENGINE-ENTRY), and lower.c calls that C through the engine table"
  `(define-engine-entry plancore ,name ,c-name ,lambda-list ,@body))

(plan-entry plng-begin "begin" (leaf nest has-const count cbits ctx wmax)
  "a new loop: LEAF 1 for a leaf body, NEST the independent loops around it, HAS-CONST 1 and COUNT
   for a constant count, else CBITS the bits of the count's type; CTX the bytes of context a worker
   copies, WMAX the widest value of the body in bits; its facts all 0"
  (declare (type u32 leaf nest has-const count cbits ctx wmax))
  (setf (plnkg leaf) leaf (plnkg nest) nest (plnkg has-const) has-const (plnkg count) count
        (plnkg cbits) cbits (plnkg ctx) ctx (plnkg wmax) wmax
        (plnkg gpu-bytes) 0 (plnkg gpu-up-bytes) 0 (plnkg gpu-rb-bytes) 0
        (plnkg gpu-fixed-bytes) 0 (plnkg gpu-xfer-set) 0 (plnkg gpu-xfer-fs) 0
        (plnkg gpu-flags) 0 (plnkg gpu-refuse) 0 (plnkg gpu-measured) 0)
  (dotimes (k +plnk-facts+) (setf (plnkg facts k) 0))
  (dotimes (k +plnk-gpu-max+) (setf (plnkg gpu-kset k) 0))
  0)

(plan-entry plng-fact "fact" (class depth n)
  "N operations of CLASS at DEPTH (0 to 2) of the body: they add to those given before"
  (declare (type u32 class depth n))
  (when (and (< class +plnk-classes+) (< depth +plnk-depths+))
    (let ((at (+ (* class +plnk-depths+) depth)))
      (declare (type u32 at))
      (setf (plnkg facts at) (min +plnk-fact-max+ (+ (plnkg facts at) (min n +plnk-fact-max+))))))
  0)

(plan-entry plng-decide "decide" ()
  "the plan of the loop of the facts given: +PLNK-SERIAL+, +PLNK-LANES+, +PLNK-WORKERS+ or +PLNK-GPU+ for
   every count, else +PLNK-SPLIT+: a cascade of its segments (PLNG-SEGS)"
  (plnk-decide))

(plan-entry plng-segs "segs" ()
  "the last decision's segments: the counts it splits into, each on a plan"
  (plnkg nseg))

(plan-entry plng-seg-from "seg_from" (i)
  "the first count of segment I (the first's is 1; the last runs to the count's largest)"
  (declare (type u32 i))
  (plnkg seg-from (min i (- +pp-rt-max-segs+ 1))))

(plan-entry plng-seg-plan "seg_plan" (i)
  "the plan of segment I: +PLNK-SERIAL+, +PLNK-LANES+, +PLNK-WORKERS+ or +PLNK-GPU+"
  (declare (type u32 i))
  (plnkg seg-plan (min i (- +pp-rt-max-segs+ 1))))

(plan-entry plng-seg-slot "seg_slot" (i)
  "the GPU slot (ctil_gpu_probe's index) of segment I, a GPU one"
  (declare (type u32 i))
  (plnkg seg-slot (min i (- +pp-rt-max-segs+ 1))))

(plan-entry plng-threshold "threshold" ()
  "the last decision's second segment's first count (0: one segment)"
  (plnkg threshold))

(plan-entry plng-small "small" ()
  "the last decision's plan of one thread: +PLNK-SERIAL+ or +PLNK-LANES+"
  (plnkg small))

(plan-entry plng-item "item" ()
  "the last decision's cost of an iteration, in thousandths of a cycle"
  (plnkg item))

(plan-entry plng-gpu-cal "gpu_cal" (ok cpu-cycle-fs)
  "start a calibration: OK 1 and CPU-CYCLE-FS ctil_cpu_probe's cycle_fs (femtoseconds per CPU core cycle, i.e.
   1000 thousandths of a cycle), no GPU slot yet (PLNG-GPU-SLOT adds them); OK 0, or 0, resets to CPU plans"
  (declare (type u32 ok) (type u64 cpu-cycle-fs))
  (setf (plnkg gpu-n) 0)
  (if (and (= ok 1) (> cpu-cycle-fs 0))
      (setf (plnkg gpu-ok) 1 (plnkg cpu-op-fs) cpu-cycle-fs)
      (setf (plnkg gpu-ok) 0 (plnkg cpu-op-fs) 0))
  (plnkg gpu-ok))

(plan-entry plng-gpu-slot "gpu_slot" (index launch-fs op-fs lane-fs copy-mbps int64)
  "a calibrated GPU slot, its domain in the table: ctil_gpu_probe's INDEX, LAUNCH-FS, OP-FS (an operation over
   the device's lanes), LANE-FS (one in a lane that runs alone) and the copies' rate COPY-MBPS as the dispatch
   takes it; INT64 1 with shaderInt64. A slot with no operation's or lane's price is none -> the slots"
  (declare (type u32 index int64) (type u64 launch-fs op-fs lane-fs copy-mbps))
  (when (and (= (plnkg gpu-ok) 1) (> op-fs 0) (> lane-fs 0) (< (plnkg gpu-n) +plnk-gpu-max+))
    (let ((k (plnkg gpu-n)))
      (declare (type u32 k))
      (setf (plnkg gpu-index k) index (plnkg gpu-launch-fs k) launch-fs (plnkg gpu-op-fs k) op-fs
            (plnkg gpu-lane-fs k) lane-fs (plnkg gpu-mbps k) copy-mbps (plnkg gpu-int64 k) (if (= int64 0) 0 1)
            (plnkg gpu-n) (+ k 1))))
  (plnkg gpu-n))

(plan-entry plng-gpu-kernel "gpu_kernel" (index lat-fs per-fs)
  "the loop's kernel as a calibration measured it on slot INDEX (ctil_gpu_probe's index): LAT-FS an iteration
   alone, PER-FS an iteration at its largest count; they take the place of the probe's lane and rate for this loop
   (PLNG-BEGIN forgets them) -> 1 when INDEX is a calibrated slot"
  (declare (type u32 index) (type u64 lat-fs per-fs))
  (let ((r 0))
    (declare (type u32 r))
    (dotimes (k (plnkg gpu-n))
      (when (= (plnkg gpu-index k) index)
        (if (and (= lat-fs 0) (= per-fs 0))
            (setf (plnkg gpu-kset k) 2 (plnkg gpu-klat k) 0 (plnkg gpu-kper k) 0 r 1)
            (setf (plnkg gpu-kset k) 1 (plnkg gpu-klat k) lat-fs (plnkg gpu-kper k) (max 1 per-fs) r 1))))
    r))

(plan-entry plng-gpu-measured "gpu_measured" ()
  "1 when the last decision's reported GPU prices are its kernel's measures (PLNG-GPU-KERNEL), 0 when the lane
   probe's: a lower bound of a kernel's"
  (plnkg gpu-measured))

(plan-entry plng-doms "doms" ()
  "the last decision's table: its domains (one thread, the workers, then each calibrated slot's)"
  (pprt-ndomains *plnk-tbl*))

(plan-entry plng-dom-row "dom_row" (d k)
  "the last decision's domain D: available (K 0), memory (1), launch (2), an item's price (3), one item alone (4),
   kind (5: 0 one thread, 1 the workers, 2 a GPU slot), the slot's probe index (6); prices in the model's
   thousandths of a cycle"
  (declare (type u32 d k))
  (let* ((tbl *plnk-tbl*) (dd (min d (- +pp-rt-max-domains+ 1))) (i (+ (* dd 32) +pp-op-dispatch+)))
    (declare (type u32 dd i))
    (case k
      (0 (if (logbitp dd (pprt-dom-avail tbl)) 1 0))
      (1 (aref (pprt-dom-mem tbl) dd))
      (2 (aref (pprt-dom-launch tbl) dd))
      (3 (aref (pprt-dom-per-item tbl) i))
      (4 (aref (pprt-dom-item-lat tbl) i))
      (5 (min dd +plnk-dom-gpu+))
      (t (if (>= dd +plnk-dom-gpu+) (plnkg gpu-index (- dd +plnk-dom-gpu+)) 0)))))

(plan-entry plng-xfer-kib "xfer_kib" (m)
  "the last decision's copies between the host's memory and memory M (1 on): a KiB's price each way"
  (declare (type u32 m))
  (aref (pprt-xfer-per-kib *plnk-tbl*) (min (* (min m 7) 8) 63)))

(plan-entry plng-loop-row "loop_row" (k)
  "the last decision's loop: the bytes copied once to a GPU (K 0), an iteration's in (1) and back (2)"
  (declare (type u32 k))
  (the u64 (min (case k
                  (0 (pp-rt-sat-add (the (unsigned-byte 64) (plnkg ctx)) (plnkg gpu-fixed-bytes)))
                  (1 (plnk-item-in))
                  (t (plnk-item-out)))
                #xFFFFFFFFFFFFFFFF)))

(plan-entry plng-fs-to-mc "fs_to_mc" (fs)
  "FS femtoseconds in the table's unit (1000 mcycles = CPU core cycle_fs; 0 uncalibrated)"
  (declare (type u64 fs))
  (if (= (plnkg cpu-op-fs) 0) 0 (the u64 (min (plnk-fs-to-mc fs) #xFFFFFFFFFFFFFFFF))))

(plan-entry plng-gpu-ok "gpu_ok" ()
  "1 when PLNG-GPU-CAL and PLNG-GPU-SLOT gave a GPU's prices: a loop may be planned on one, its kernel worth
   lowering"
  (if (and (= (plnkg gpu-ok) 1) (> (plnkg gpu-n) 0)) 1 0))

(plan-entry plng-gpu-flags "gpu_flags" (flags)
  "set GPU-eligibility bitmask (+PLNK-FLAG-*+) for the current loop"
  (declare (type u32 flags))
  (setf (plnkg gpu-flags) flags)
  flags)

(plan-entry plng-gpu-refuse "gpu_refuse" ()
  "the last decision's GPU refusal code (+PLNK-GPU-*+, 0 when chosen)"
  (plnkg gpu-refuse))

(plan-entry plng-gpu-bytes "gpu_bytes" (bytes)
  "additional host-device transfer bytes per iteration for the current loop"
  (declare (type u32 bytes))
  (setf (plnkg gpu-bytes) bytes)
  bytes)

(plan-entry plng-gpu-xfer "gpu_xfer" (up-bytes rb-bytes)
  "set split upload and readback staging bytes per iteration for the current loop"
  (declare (type u64 up-bytes rb-bytes))
  (setf (plnkg gpu-up-bytes) up-bytes
        (plnkg gpu-rb-bytes) rb-bytes
        (plnkg gpu-xfer-set) 1)
  (the u64 (min #xFFFFFFFFFFFFFFFF (+ up-bytes rb-bytes))))

(plan-entry plng-gpu-arr "gpu_arr" (bytes elem-bits writable)
  "accumulate one array's widened staging bytes per iteration (4x writable u8/i8, 2x writable u16/i16, 1x else)"
  (declare (type u64 bytes) (type u32 elem-bits writable))
  (let* ((mult (cond ((and (/= writable 0) (<= elem-bits 8)) 4)
                     ((and (/= writable 0) (<= elem-bits 16)) 2)
                     (t 1)))
         (wb (the u64 (min #xFFFFFFFFFFFFFFFF (* bytes mult))))
         (up (the u64 (min #xFFFFFFFFFFFFFFFF (+ (plnkg gpu-up-bytes) wb)))))
    (declare (type u64 mult wb up))
    (setf (plnkg gpu-up-bytes) up
          (plnkg gpu-xfer-set) 1)
    (when (/= writable 0)
      (setf (plnkg gpu-rb-bytes)
            (the u64 (min #xFFFFFFFFFFFFFFFF (+ (plnkg gpu-rb-bytes) wb)))))
    (the u64 (min #xFFFFFFFFFFFFFFFF (+ up (plnkg gpu-rb-bytes))))))

(plan-entry plng-gpu-fixed "gpu_fixed" (bytes elem-bits writable)
  "accumulate one non-sliced array's full widened upload (+ readback if writable) bytes copied once per dispatch"
  (declare (type u64 bytes) (type u32 elem-bits writable))
  (let* ((mult (cond ((and (/= writable 0) (<= elem-bits 8)) 4)
                     ((and (/= writable 0) (<= elem-bits 16)) 2)
                     (t 1)))
         (wb (pp-rt-sat-mul bytes mult))
         (tot (if (/= writable 0) (pp-rt-sat-add wb wb) wb))
         (acc (pp-rt-sat-add (plnkg gpu-fixed-bytes) tot)))
    (declare (type u64 mult wb tot acc))
    (setf (plnkg gpu-fixed-bytes) acc
          (plnkg gpu-xfer-set) 1)
    acc))

(plan-entry plng-gpu-xfer-fs "gpu_xfer_fs" ()
  "the last decision's per-item host-device transfer cost in femtoseconds"
  (plnkg gpu-xfer-fs))

(plan-entry plng-gpu-launch "gpu_launch" ()
  "the last decision's calibrated GPU launch + context transfer cost, in femtoseconds (of its first GPU
   segment's slot, or of the slot cheapest for the largest count when none)"
  (plnkg gpu-eff-launch))

(plan-entry plng-gpu-per "gpu_per" ()
  "the last decision's calibrated GPU per-item compute + transfer cost, in femtoseconds"
  (plnkg gpu-per))

(plan-entry plng-gpu-lat "gpu_lat" ()
  "the last decision's GPU time of one iteration alone in a lane (its operations at the lane's time), in
   femtoseconds: the least a kernel of fewer iterations than lanes costs past its launch"
  (plnkg gpu-lat))

(plan-entry plng-cpu-per "cpu_per" ()
  "the last decision's calibrated best CPU per-item cost, in femtoseconds"
  (plnkg cpu-per))

;; the evaluator runs ctil's C of the entries above from here on, when ctil was built from this file
#+ctil (%engine 'plancore)
