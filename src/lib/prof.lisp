;;;; prof.lisp - arch-neutral periodic runtime profiling counters (--stats).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Cross-console, cross-GPU-backend runtime counters using fixed-size static
;;;; arrays (zero runtime consing, ctil-friendly u32/u64 globals). Tracks:
;;;;   - presents & frame-time summary (avg, min, max, slow frames > threshold)
;;;;   - GPU submits / finishes (count + total ns, attributed by site ID 0..15)
;;;;   - dispatches (count, batches, wait ns, skipped buckets 0..7)
;;;;   - texture / buffer uploads (count + total bytes)
;;;;   - waits (count + total ns, attributed by caller slot 0..15)
;;;;   - generic phase timers (count + total ns + peak ns, slots 0..15)

(in-package :lib)

(define-host-setting "STATS" "N"
  "print periodic runtime profiling stats every N presents (0 = off)")

(defconstant +prof-max-sites+ 16)
(defconstant +prof-max-skip-reasons+ 8)
(defconstant +prof-max-wait-callers+ 16)
(defconstant +prof-max-phases+ 16)
(defconstant +prof-default-interval+ 600)
(defconstant +prof-default-slow-ns+ 20000000)

(defconstant +prof-u64-max+ #xFFFFFFFFFFFFFFFF)

(declaim (type u32 *prof-enabled* *prof-inited*)
         (type u64 *prof-frames* *prof-win-frames* *prof-frame-ns-n*
               *prof-frame-ns-sum* *prof-frame-ns-min* *prof-frame-ns-max*
               *prof-slow-frames* *prof-slow-thresh-ns* *prof-last-present-ns*
               *prof-finishes* *prof-finish-ns*
               *prof-dispatches* *prof-dispatch-batches* *prof-dispatch-wait-ns*
               *prof-uploads* *prof-upload-bytes*
               *prof-waits* *prof-wait-ns*)
         (type (simple-array (unsigned-byte 64) (16))
               *prof-finish-site-n* *prof-finish-site-ns*
               *prof-wait-caller-n* *prof-wait-caller-ns*
               *prof-phase-n* *prof-phase-ns*
               *prof-phase-count* *prof-phase-max-ns*)
         (type (simple-array (unsigned-byte 64) (8))
               *prof-dispatch-skipped*))

(defparameter *prof-enabled* 0
  "0 = disabled; >0 = emit periodic report every N presented frames.")
(defparameter *prof-inited* 0
  "0 = STATS setting not yet read; 1 = initialized or explicitly configured.")

(defparameter *prof-frames* 0)
(defparameter *prof-win-frames* 0)
(defparameter *prof-frame-ns-n* 0)
(defparameter *prof-frame-ns-sum* 0)
(defparameter *prof-frame-ns-min* +prof-u64-max+)
(defparameter *prof-frame-ns-max* 0)
(defparameter *prof-slow-frames* 0)
(defparameter *prof-slow-thresh-ns* +prof-default-slow-ns+)
(defparameter *prof-last-present-ns* 0)

(defparameter *prof-finishes* 0)
(defparameter *prof-finish-ns* 0)
(defparameter *prof-finish-site-n*
  (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *prof-finish-site-ns*
  (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))

(defparameter *prof-dispatches* 0)
(defparameter *prof-dispatch-batches* 0)
(defparameter *prof-dispatch-wait-ns* 0)
(defparameter *prof-dispatch-skipped*
  (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))

(defparameter *prof-uploads* 0)
(defparameter *prof-upload-bytes* 0)

(defparameter *prof-waits* 0)
(defparameter *prof-wait-ns* 0)
(defparameter *prof-wait-caller-n*
  (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *prof-wait-caller-ns*
  (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))

(defparameter *prof-phase-n*
  (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *prof-phase-ns*
  (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *prof-phase-count*
  (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *prof-phase-max-ns*
  (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))

(defun prof-reset-window ()
  "Zero per-window counters while preserving total frame count, last timestamp, and settings."
  (setq *prof-win-frames* 0
        *prof-frame-ns-n* 0
        *prof-frame-ns-sum* 0
        *prof-frame-ns-min* +prof-u64-max+
        *prof-frame-ns-max* 0
        *prof-slow-frames* 0
        *prof-finishes* 0
        *prof-finish-ns* 0
        *prof-dispatches* 0
        *prof-dispatch-batches* 0
        *prof-dispatch-wait-ns* 0
        *prof-uploads* 0
        *prof-upload-bytes* 0
        *prof-waits* 0
        *prof-wait-ns* 0)
  (dotimes (i +prof-max-sites+)
    (setf (aref *prof-finish-site-n* i) 0
          (aref *prof-finish-site-ns* i) 0))
  (dotimes (i +prof-max-skip-reasons+)
    (setf (aref *prof-dispatch-skipped* i) 0))
  (dotimes (i +prof-max-wait-callers+)
    (setf (aref *prof-wait-caller-n* i) 0
          (aref *prof-wait-caller-ns* i) 0))
  (dotimes (i +prof-max-phases+)
    (setf (aref *prof-phase-n* i) 0
          (aref *prof-phase-ns* i) 0
          (aref *prof-phase-count* i) 0
          (aref *prof-phase-max-ns* i) 0))
  nil)

(defun prof-reset ()
  "Zero all profiling counters and reset window and init state."
  (setq *prof-frames* 0
        *prof-last-present-ns* 0
        *prof-inited* 0)
  (prof-reset-window))

(defun prof-enable (interval)
  "Set periodic reporting interval in presents (0 disables profiling)."
  (declare (type u32 interval))
  (setq *prof-inited* 1
        *prof-enabled* interval)
  nil)

(defun prof-init ()
  "Read the declarative STATS host setting once and enable periodic reporting if > 0."
  (when (= *prof-inited* 0)
    (setq *prof-inited* 1)
    (when (/= (host-setting-given "STATS") 0)
      (let ((val 0)
            (k 0)
            (digits 0))
        (declare (type u32 val k digits))
        (loop
          (let ((b (host-setting-byte "STATS" k)))
            (declare (type s32 b))
            (when (or (< b 48) (> b 57))
              (return))
            (let ((d (logand (wrap 32 (- b 48)) 15)))
              (declare (type u32 d))
              (setq val (wrap 32 (+ (wrap 32 (* val 10)) d))
                    digits (wrap 32 (+ digits 1))
                    k (wrap 32 (+ k 1))))
            (when (>= k 10)
              (return))))
        (when (and (> digits 0) (> val 0))
          (prof-enable val)))))
  nil)

(defun prof-record-finish (site ns)
  "Record a submit/finish event attributed to SITE (0..15) taking NS nanoseconds."
  (declare (type u32 site) (type u64 ns))
  (when (/= *prof-enabled* 0)
    (setq *prof-finishes* (wrap 64 (+ *prof-finishes* 1))
          *prof-finish-ns* (wrap 64 (+ *prof-finish-ns* ns)))
    (when (< site +prof-max-sites+)
      (setf (aref *prof-finish-site-n* site)
            (wrap 64 (+ (aref *prof-finish-site-n* site) 1)))
      (setf (aref *prof-finish-site-ns* site)
            (wrap 64 (+ (aref *prof-finish-site-ns* site) ns)))))
  nil)

(defun prof-record-dispatch (count batches wait-ns)
  "Record COUNT dispatches executed across BATCHES with WAIT-NS waiting nanoseconds."
  (declare (type u64 count batches wait-ns))
  (when (/= *prof-enabled* 0)
    (setq *prof-dispatches* (wrap 64 (+ *prof-dispatches* count))
          *prof-dispatch-batches* (wrap 64 (+ *prof-dispatch-batches* batches))
          *prof-dispatch-wait-ns* (wrap 64 (+ *prof-dispatch-wait-ns* wait-ns))))
  nil)

(defun prof-record-dispatch-skip (reason)
  "Record a skipped dispatch under bucket REASON (0..7)."
  (declare (type u32 reason))
  (when (and (/= *prof-enabled* 0) (< reason +prof-max-skip-reasons+))
    (setf (aref *prof-dispatch-skipped* reason)
          (wrap 64 (+ (aref *prof-dispatch-skipped* reason) 1))))
  nil)

(defun prof-record-upload (bytes)
  "Record a texture or buffer upload of BYTES bytes."
  (declare (type u64 bytes))
  (when (/= *prof-enabled* 0)
    (setq *prof-uploads* (wrap 64 (+ *prof-uploads* 1))
          *prof-upload-bytes* (wrap 64 (+ *prof-upload-bytes* bytes))))
  nil)

(defun prof-record-wait (caller ns)
  "Record a wait event attributed to CALLER slot (0..15) taking NS nanoseconds."
  (declare (type u32 caller) (type u64 ns))
  (when (/= *prof-enabled* 0)
    (setq *prof-waits* (wrap 64 (+ *prof-waits* 1))
          *prof-wait-ns* (wrap 64 (+ *prof-wait-ns* ns)))
    (when (< caller +prof-max-wait-callers+)
      (setf (aref *prof-wait-caller-n* caller)
            (wrap 64 (+ (aref *prof-wait-caller-n* caller) 1)))
      (setf (aref *prof-wait-caller-ns* caller)
            (wrap 64 (+ (aref *prof-wait-caller-ns* caller) ns)))))
  nil)

(defun prof-record-phase (slot ns)
  "Record a generic phase timer sample in SLOT (0..15) taking NS nanoseconds."
  (declare (type u32 slot) (type u64 ns))
  (when (and (/= *prof-enabled* 0) (< slot +prof-max-phases+))
    (setf (aref *prof-phase-n* slot)
          (wrap 64 (+ (aref *prof-phase-n* slot) 1)))
    (setf (aref *prof-phase-ns* slot)
          (wrap 64 (+ (aref *prof-phase-ns* slot) ns)))
    (setf (aref *prof-phase-count* slot)
          (wrap 64 (+ (aref *prof-phase-count* slot) 1)))
    (when (> ns (aref *prof-phase-max-ns* slot))
      (setf (aref *prof-phase-max-ns* slot) ns)))
  nil)

(defmacro with-prof-phase ((phase-id) &body body)
  "Execute BODY, recording elapsed monotonic time in PHASE-ID when profiling is enabled.
Zero clock calls and zero consing when *PROF-ENABLED* is 0."
  (let ((id (gensym "PHASE-ID-"))
        (t0 (gensym "T0-"))
        (t1 (gensym "T1-"))
        (res (gensym "RES-")))
    `(if (= *prof-enabled* 0)
         (progn ,@body)
         (let* ((,id ,phase-id)
                (,t0 (host-dev-now-ns))
                (,res (progn ,@body))
                (,t1 (host-dev-now-ns)))
           (declare (type u32 ,id) (type u64 ,t0 ,t1))
           (when (>= ,t1 ,t0)
             (prof-record-phase ,id (wrap 64 (- ,t1 ,t0))))
           ,res))))

(defmacro with-prof-phase-void ((phase-id) &body body)
  "Execute BODY for effect, recording elapsed monotonic time in PHASE-ID when profiling is enabled.
Zero clock calls and zero consing when *PROF-ENABLED* is 0; does not bind BODY's return value."
  (let ((id (gensym "PHASE-ID-"))
        (t0 (gensym "T0-"))
        (t1 (gensym "T1-")))
    `(progn
       (if (= *prof-enabled* 0)
           (progn ,@body)
           (let ((,id ,phase-id)
                 (,t0 (host-dev-now-ns)))
             (declare (type u32 ,id) (type u64 ,t0))
             (progn ,@body)
             (let ((,t1 (host-dev-now-ns)))
               (declare (type u64 ,t1))
               (when (>= ,t1 ,t0)
                 (prof-record-phase ,id (wrap 64 (- ,t1 ,t0)))))))
       nil)))

(defun prof-write-ms (ns)
  "Write NS nanoseconds as integer.HH ms using integer arithmetic only."
  (declare (type u64 ns))
  (let* ((total-h (floor ns 10000))
         (whole (floor total-h 100))
         (frac (mod total-h 100)))
    (declare (type u64 total-h whole frac))
    (host-write-udec whole)
    (host-write-char 46)
    (when (< frac 10)
      (host-write-char 48))
    (host-write-udec frac))
  nil)

(defun prof-report ()
  "Print a deterministic summary of the current profiling window."
  (let* ((avg-ns (if (> *prof-frame-ns-n* 0)
                     (floor *prof-frame-ns-sum* *prof-frame-ns-n*)
                     0))
         (min-ns (if (= *prof-frame-ns-min* +prof-u64-max+)
                     0
                     *prof-frame-ns-min*))
         (skip-total 0)
         (thresh-ms (floor *prof-slow-thresh-ns* 1000000)))
    (declare (type u64 avg-ns min-ns skip-total thresh-ms))
    (dotimes (i +prof-max-skip-reasons+)
      (setq skip-total (wrap 64 (+ skip-total (aref *prof-dispatch-skipped* i)))))
    ;; Frame summary line
    (host-write-string "prof: ")
    (host-write-udec *prof-win-frames*)
    (host-write-string " frames (avg ")
    (prof-write-ms avg-ns)
    (host-write-string " ms, min ")
    (prof-write-ms min-ns)
    (host-write-string " ms, max ")
    (prof-write-ms *prof-frame-ns-max*)
    (host-write-string " ms, ")
    (host-write-udec *prof-slow-frames*)
    (host-write-string " slow >")
    (host-write-udec thresh-ms)
    (host-write-string "ms)")
    (host-newline)
    ;; Finishes & dispatches line
    (host-write-string "prof: ")
    (host-write-udec *prof-finishes*)
    (host-write-string " finishes (")
    (prof-write-ms *prof-finish-ns*)
    (host-write-string " ms) | ")
    (host-write-udec *prof-dispatches*)
    (host-write-string " dispatches in ")
    (host-write-udec *prof-dispatch-batches*)
    (host-write-string " batches (")
    (prof-write-ms *prof-dispatch-wait-ns*)
    (host-write-string " ms wait, ")
    (host-write-udec skip-total)
    (host-write-string " skipped)")
    (host-newline)
    ;; Uploads & waits line
    (host-write-string "prof: ")
    (host-write-udec *prof-uploads*)
    (host-write-string " uploads (")
    (host-write-udec *prof-upload-bytes*)
    (host-write-string " bytes) | ")
    (host-write-udec *prof-waits*)
    (host-write-string " waits (")
    (prof-write-ms *prof-wait-ns*)
    (host-write-string " ms)")
    (host-newline)
    ;; Per-site finish breakdown
    (dotimes (i +prof-max-sites+)
      (let ((n (aref *prof-finish-site-n* i)))
        (declare (type u64 n))
        (when (> n 0)
          (host-write-string "prof:   finish site ")
          (host-write-udec i)
          (host-write-string ": ")
          (host-write-udec n)
          (host-write-string " (")
          (prof-write-ms (aref *prof-finish-site-ns* i))
          (host-write-string " ms)")
          (host-newline))))
    ;; Per-reason dispatch skip breakdown
    (dotimes (i +prof-max-skip-reasons+)
      (let ((n (aref *prof-dispatch-skipped* i)))
        (declare (type u64 n))
        (when (> n 0)
          (host-write-string "prof:   dispatch skip ")
          (host-write-udec i)
          (host-write-string ": ")
          (host-write-udec n)
          (host-newline))))
    ;; Per-caller wait breakdown
    (dotimes (i +prof-max-wait-callers+)
      (let ((n (aref *prof-wait-caller-n* i)))
        (declare (type u64 n))
        (when (> n 0)
          (host-write-string "prof:   wait caller ")
          (host-write-udec i)
          (host-write-string ": ")
          (host-write-udec n)
          (host-write-string " (")
          (prof-write-ms (aref *prof-wait-caller-ns* i))
          (host-write-string " ms)")
          (host-newline))))
    ;; Per-slot phase breakdown
    (dotimes (i +prof-max-phases+)
      (let ((n (aref *prof-phase-n* i)))
        (declare (type u64 n))
        (when (> n 0)
          (host-write-string "prof:   phase ")
          (host-write-udec i)
          (host-write-string ": ")
          (host-write-udec n)
          (host-write-string " (")
          (prof-write-ms (aref *prof-phase-ns* i))
          (host-write-string " ms, max ")
          (prof-write-ms (aref *prof-phase-max-ns* i))
          (host-write-string " ms)")
          (host-newline)))))
  nil)

(defun prof-present (now-ns)
  "Record a presented frame at monotonic timestamp NOW-NS (0 = query host-dev-now-ns).
Emits a periodic report and resets window counters every *PROF-ENABLED* frames."
  (declare (type u64 now-ns))
  (when (= *prof-inited* 0)
    (prof-init))
  (when (/= *prof-enabled* 0)
    (let ((ts (if (= now-ns 0) (host-dev-now-ns) now-ns)))
      (declare (type u64 ts))
      (setq *prof-frames* (wrap 64 (+ *prof-frames* 1))
            *prof-win-frames* (wrap 64 (+ *prof-win-frames* 1)))
      (when (and (> *prof-last-present-ns* 0) (>= ts *prof-last-present-ns*))
        (let ((dt (wrap 64 (- ts *prof-last-present-ns*))))
          (declare (type u64 dt))
          (setq *prof-frame-ns-n* (wrap 64 (+ *prof-frame-ns-n* 1))
                *prof-frame-ns-sum* (wrap 64 (+ *prof-frame-ns-sum* dt)))
          (when (< dt *prof-frame-ns-min*)
            (setq *prof-frame-ns-min* dt))
          (when (> dt *prof-frame-ns-max*)
            (setq *prof-frame-ns-max* dt))
          (when (> dt *prof-slow-thresh-ns*)
            (setq *prof-slow-frames* (wrap 64 (+ *prof-slow-frames* 1))))))
      (setq *prof-last-present-ns* ts)
      (when (= (mod *prof-win-frames* *prof-enabled*) 0)
        (prof-report)
        (prof-reset-window))))
  nil)
