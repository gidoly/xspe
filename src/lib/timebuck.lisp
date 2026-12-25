;;;; timebuck.lisp - declarative opt-in subsystem time buckets (--stats-time).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declares exclusive wall-time subsystem buckets once via DEFINE-TIME-BUCKETS.
;;;; Out of that single declaration come:
;;;;   - dense compile-time bucket IDs (+TB-OTHER+, +TB-CPU+, ...) and TIME-BUCKET-ID
;;;;   - fixed-size static u64 accumulators (zero runtime consing, ctil-friendly)
;;;;   - transition-based exclusive time accounting with same-bucket elision
;;;;     (nested calls into the already-active bucket perform zero clock reads)
;;;;   - startup self-calibration of probe cost (ns/probe and estimated total overhead)
;;;;   - a single end-of-run "run: time ..." summary line
;;;;
;;;; Strictly opt-in via --stats-time 1 (KIT_STATS_TIME=1; default 0): when off,
;;;; WITH-TIME-BUCKET / WITH-TIME-BUCKET-VOID / WITH-TIME-BUCKET-ID check a single
;;;; static u8 flag and execute zero clock calls.

(in-package :lib)

(define-host-setting "STATS_TIME" "N"
  "print end-of-run subsystem time breakdown and self-measured probe overhead (0 = off, 1 = on)")

(defconstant +tb-none+ #xFFFFFFFF)
(defconstant +tb-cal-pairs+ 256)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *time-bucket-specs* nil
    "Declared time buckets in slot order: ((KEY LABEL DOC) ...).")

  (defun time-bucket-id (key)
    "Compile-time integer slot ID for declared time bucket KEY."
    (let ((pos (position key *time-bucket-specs* :key #'first :test #'eq)))
      (unless pos
        (error "unknown time bucket ~S (declared: ~S)" key (mapcar #'first *time-bucket-specs*)))
      pos)))

(defmacro define-time-buckets (&rest specs)
  "Declare the fixed table of exclusive subsystem time buckets once:
   ((KEY LABEL DOC) ...), where slot 0 is the root/unattributed bucket."
  (let* ((n (length specs))
         (consts (loop for (key label doc) in specs
                       for i from 0
                       collect `(defconstant ,(intern (format nil "+TB-~A+" (symbol-name key)) :lib) ,i ,doc)))
         ;; Print non-root buckets in declared order, then root (:other, slot 0) last.
         (display-order (append (loop for (key label doc) in (cdr specs)
                                      for i from 1
                                      collect (list i label))
                                (when specs
                                  (list (list 0 (second (car specs))))))))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setq *time-bucket-specs* ',specs))
       (defconstant +tb-count+ ,n)
       ,@consts
       (declaim (type u8 *tb-enabled* *tb-inited* *tb-active*)
                (type u32 *tb-cur*)
                (type u64 *tb-start-ns* *tb-ts* *tb-total-ns* *tb-probes* *tb-probe-ns-x10*)
                (type (simple-array (unsigned-byte 64) (,n)) *tb-ns* *tb-calls*))
       (defparameter *tb-enabled* 0
         "0 = disabled (default); 1 = record subsystem time buckets and print summary at end of run.")
       (defparameter *tb-inited* 0
         "0 = STATS_TIME setting not yet read; 1 = initialized or explicitly configured.")
       (defparameter *tb-active* 0
         "1 while a run window is actively accumulating time between TIME-BUCKETS-START and -FINISH.")
       (defparameter *tb-cur* 0
         "Currently active exclusive bucket slot index.")
       (defparameter *tb-start-ns* 0)
       (defparameter *tb-ts* 0)
       (defparameter *tb-total-ns* 0)
       (defparameter *tb-probes* 0)
       (defparameter *tb-probe-ns-x10* 0
         "Self-measured cost per probe transition in tenths of a nanosecond.")
       (defparameter *tb-ns*
         (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0))
       (defparameter *tb-calls*
         (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0))

       (defun time-buckets-clear ()
         "Zero all bucket accumulators and probe counts without changing enable state."
         (setq *tb-cur* 0 *tb-start-ns* 0 *tb-ts* 0 *tb-total-ns* 0 *tb-probes* 0)
         (dotimes (i +tb-count+)
           (setf (aref *tb-ns* i) 0
                 (aref *tb-calls* i) 0))
         nil)

       (defun time-buckets-reset ()
         "Zero all bucket accumulators, calibration, and init/enable flags."
         (setq *tb-enabled* 0 *tb-inited* 0 *tb-active* 0 *tb-probe-ns-x10* 0)
         (time-buckets-clear))

       (defun time-buckets-enable (on)
         "Programmatically enable (ON /= 0) or disable (ON = 0) subsystem time buckets."
         (declare (type u32 on))
         (setq *tb-inited* 1
               *tb-enabled* (if (/= on 0) 1 0))
         nil)

       (defun time-buckets-init ()
         "Read the declarative STATS_TIME host setting once (0 = off, 1 = on)."
         (when (= *tb-inited* 0)
           (setq *tb-inited* 1)
           (when (/= (host-setting-given "STATS_TIME") 0)
             (let ((b0 (host-setting-byte "STATS_TIME" 0))
                   (b1 (host-setting-byte "STATS_TIME" 1)))
               (declare (type s32 b0 b1))
               (cond ((and (= b0 48) (< b1 0)) (setq *tb-enabled* 0))
                     ((and (= b0 49) (< b1 0)) (setq *tb-enabled* 1))
                     (t
                      (setq *tb-enabled* 0)
                      (host-write-string "run: --stats-time '")
                      (let ((k 0))
                        (declare (type u32 k))
                        (loop
                          (let ((b (host-setting-byte "STATS_TIME" k)))
                            (declare (type s32 b))
                            (when (< b 0) (return))
                            (host-write-char (logand (wrap 32 b) #xFF))
                            (setq k (wrap 32 (+ k 1))))
                          (when (>= k 64) (return))))
                      (host-write-string "' is not 0 or 1; using 0")
                      (host-newline))))))
         nil)

       (defun time-bucket-enter (id)
         "Switch the active exclusive bucket to ID -> previous bucket ID (+TB-NONE+ if unchanged).
          Skips the clock read when inactive, invalid ID, or already inside ID."
         (declare (type u32 id))
         (let ((prev *tb-cur*))
           (declare (type u32 prev))
           (if (and (/= *tb-active* 0) (< id +tb-count+) (/= id prev))
               (let ((now (host-dev-now-ns)))
                 (declare (type u64 now))
                 (when (>= now *tb-ts*)
                   (setf (aref *tb-ns* prev)
                         (wrap 64 (+ (aref *tb-ns* prev) (wrap 64 (- now *tb-ts*))))))
                 (setf (aref *tb-calls* id) (wrap 64 (+ (aref *tb-calls* id) 1)))
                 (setq *tb-probes* (wrap 64 (+ *tb-probes* 1))
                       *tb-cur* id
                       *tb-ts* now)
                 prev)
               +tb-none+)))

       (defun time-bucket-leave (prev)
         "Restore the active exclusive bucket to PREV.
          Skips the clock read when inactive or already in PREV."
         (declare (type u32 prev))
         (let ((cur *tb-cur*))
           (declare (type u32 cur))
           (when (and (/= *tb-active* 0) (< prev +tb-count+) (/= cur prev))
             (let ((now (host-dev-now-ns)))
               (declare (type u64 now))
               (when (>= now *tb-ts*)
                 (setf (aref *tb-ns* cur)
                       (wrap 64 (+ (aref *tb-ns* cur) (wrap 64 (- now *tb-ts*))))))
               (setq *tb-probes* (wrap 64 (+ *tb-probes* 1))
                     *tb-cur* prev
                     *tb-ts* now))))
         nil)

       (defun time-buckets-calibrate ()
         "Self-measure probe transition cost over +TB-CAL-PAIRS+ enter/leave pairs -> tenths of ns/probe."
         (time-buckets-clear)
         (setq *tb-active* 1 *tb-cur* 0 *tb-ts* (host-dev-now-ns))
         (let ((c0 (host-dev-now-ns)))
           (declare (type u64 c0))
           (dotimes (i +tb-cal-pairs+)
             (let ((prev (time-bucket-enter ,(if (> n 1) 1 0))))
               (declare (type u32 prev))
               (time-bucket-leave prev)))
           (let* ((c1 (host-dev-now-ns))
                  (cal-ns (if (>= c1 c0) (wrap 64 (- c1 c0)) 0))
                  (nprobes (* +tb-cal-pairs+ 2))
                  (ns-x10 (if (> cal-ns 1000000000000000)
                              (* (floor cal-ns nprobes) 10)
                              (floor (* cal-ns 10) nprobes))))
             (declare (type u64 c1 cal-ns nprobes ns-x10))
             (setq *tb-probe-ns-x10* ns-x10)))
         (setq *tb-active* 0)
         (time-buckets-clear)
         *tb-probe-ns-x10*)

       (defun time-buckets-start ()
         "If enabled, self-calibrate probe overhead and begin accumulating run time."
         (time-buckets-init)
         (when (/= *tb-enabled* 0)
           (time-buckets-calibrate)
           (let ((now (host-dev-now-ns)))
             (declare (type u64 now))
             (setf (aref *tb-calls* 0) 1)
             (setq *tb-active* 1 *tb-cur* 0 *tb-start-ns* now *tb-ts* now)))
         nil)

       (defun time-buckets-finish ()
         "If active, flush the final exclusive interval and stop accumulating."
         (when (/= *tb-active* 0)
           (let ((now (host-dev-now-ns))
                 (cur *tb-cur*))
             (declare (type u64 now) (type u32 cur))
             (when (>= now *tb-ts*)
               (setf (aref *tb-ns* cur)
                     (wrap 64 (+ (aref *tb-ns* cur) (wrap 64 (- now *tb-ts*))))))
             (setq *tb-total-ns* (if (>= now *tb-start-ns*) (wrap 64 (- now *tb-start-ns*)) 0)
                   *tb-active* 0)))
         nil)

       (defun time-buckets-probe-ns ()
         "Estimated total probe overhead in nanoseconds (probes * self-measured ns/probe)."
         (let ((q (floor *tb-probes* 10))
               (r (mod *tb-probes* 10)))
           (declare (type u64 q r))
           (wrap 64 (+ (wrap 64 (* q *tb-probe-ns-x10*))
                       (floor (wrap 64 (* r *tb-probe-ns-x10*)) 10)))))

       (defun tb-write-tenths (x)
         "Write integer X representing tenths as WHOLE.FRAC."
         (declare (type u64 x))
         (host-write-udec (floor x 10))
         (host-write-char 46)
         (host-write-udec (mod x 10))
         nil)

       (defun tb-pct10 (part total)
         "PART / TOTAL in tenths of a percent (0..1000), overflow-safe for large u64 totals."
         (declare (type u64 part total))
         (cond ((= total 0) 0)
               ((> part 10000000000000)
                (floor (floor part 1000) (max 1 (floor total 1000000))))
               (t (floor (* part 1000) total))))

       (defun tb-write-bucket (label ns calls total)
         "Write one 'LABEL MSms (PCT%, CALLSx)' entry."
         (declare (type string label) (type u64 ns calls total))
         (host-write-string " ")
         (host-write-string label)
         (host-write-string " ")
         (prof-write-ms ns)
         (host-write-string "ms (")
         (tb-write-tenths (tb-pct10 ns total))
         (host-write-string "%, ")
         (host-write-udec calls)
         (host-write-string "x)")
         nil)

       (defun time-buckets-summary ()
         "When enabled, print one crisp summary line with all declared buckets and probe overhead."
         (when (/= *tb-enabled* 0)
           (let ((sum 0)
                 (probe-ns (time-buckets-probe-ns)))
             (declare (type u64 sum probe-ns))
             (dotimes (i +tb-count+)
               (setq sum (wrap 64 (+ sum (aref *tb-ns* i)))))
             (let ((total (if (> sum 0) sum *tb-total-ns*)))
               (declare (type u64 total))
               (host-write-string "run: time total ")
               (prof-write-ms total)
               (host-write-string "ms |")
               ,@(loop for (id label) in display-order
                       collect `(tb-write-bucket ,label (aref *tb-ns* ,id) (aref *tb-calls* ,id) total))
               (host-write-string " | probe ~")
               (prof-write-ms probe-ns)
               (host-write-string "ms (")
               (tb-write-tenths (tb-pct10 probe-ns total))
               (host-write-string "%, ")
               (host-write-udec *tb-probes*)
               (host-write-string "x")
               (tb-write-tenths *tb-probe-ns-x10*)
               (host-write-string "ns)")
               (host-newline))))
         nil))))

(define-time-buckets
  (:other     "other"     "unattributed run-loop, scheduler, and host glue time")
  (:cpu       "cpu"       "translated / guest CPU block execution")
  (:translate "translate" "JIT block translation and linking")
  (:step      "step"      "stepped / interpreted CPU instruction execution")
  (:rsp       "rsp"       "coprocessor / RSP execution on the CPU thread")
  (:dev-exit  "dev-exit"  "device I/O register accesses from CPU")
  (:draw      "draw"      "GPU command processing and software/host rasterization")
  (:media     "media"     "media / movie decoding (PS1 MDEC, video decoders)")
  (:audio     "audio"     "audio / SPU mixing and DMA")
  (:present   "present"   "frame scanout, conversion, and display presentation")
  (:wait      "wait"      "frame pacing, host deadline waits, and idle sync"))

(defmacro with-time-bucket ((bucket) &body body)
  "Execute BODY while billing exclusive monotonic time to declared BUCKET.
Zero clock calls and zero consing when *TB-ENABLED* is 0.
BODY must not perform an early non-local exit (RETURN-FROM / RETURN) across the wrapper."
  (let ((id (time-bucket-id bucket))
        (prev (gensym "TB-PREV-"))
        (res (gensym "TB-RES-")))
    `(let ((,prev (if (= *tb-enabled* 0) +tb-none+ (time-bucket-enter ,id))))
       (declare (type u32 ,prev))
       (let ((,res (progn ,@body)))
         (when (/= ,prev +tb-none+)
           (time-bucket-leave ,prev))
         ,res))))

(defmacro with-time-bucket-void ((bucket) &body body)
  "Execute BODY for effect while billing exclusive monotonic time to declared BUCKET.
Zero clock calls and zero consing when *TB-ENABLED* is 0.
BODY must not perform an early non-local exit (RETURN-FROM / RETURN) across the wrapper."
  (let ((id (time-bucket-id bucket))
        (prev (gensym "TB-PREV-")))
    `(let ((,prev (if (= *tb-enabled* 0) +tb-none+ (time-bucket-enter ,id))))
       (declare (type u32 ,prev))
       (progn ,@body)
       (when (/= ,prev +tb-none+)
         (time-bucket-leave ,prev))
       nil)))

(defmacro with-time-bucket-id ((id-expr) &body body)
  "Execute BODY while billing exclusive monotonic time to dynamic bucket ID-EXPR (+TB-NONE+ = no switch).
Zero clock calls and zero ID-EXPR evaluation when *TB-ENABLED* is 0.
BODY must not perform an early non-local exit (RETURN-FROM / RETURN) across the wrapper."
  (let ((prev (gensym "TB-PREV-"))
        (res (gensym "TB-RES-")))
    `(let ((,prev (if (= *tb-enabled* 0) +tb-none+ (time-bucket-enter ,id-expr))))
       (declare (type u32 ,prev))
       (let ((,res (progn ,@body)))
         (when (/= ,prev +tb-none+)
           (time-bucket-leave ,prev))
         ,res))))

(defmacro with-time-bucket-id-void ((id-expr) &body body)
  "Execute BODY for effect while billing exclusive monotonic time to dynamic bucket ID-EXPR (+TB-NONE+ = no switch).
Zero clock calls and zero ID-EXPR evaluation when *TB-ENABLED* is 0.
BODY must not perform an early non-local exit (RETURN-FROM / RETURN) across the wrapper."
  (let ((prev (gensym "TB-PREV-")))
    `(let ((,prev (if (= *tb-enabled* 0) +tb-none+ (time-bucket-enter ,id-expr))))
       (declare (type u32 ,prev))
       (progn ,@body)
       (when (/= ,prev +tb-none+)
         (time-bucket-leave ,prev))
       nil)))
