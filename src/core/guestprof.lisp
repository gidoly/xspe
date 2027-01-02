;;;; guestprof.lisp - declarative guest CPU profiler: instruction classes, quiet stretches and hot loops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Profiles each emulated CPU by guest activity (not host wall time):
;;;;   - Six mutually exclusive instruction classes per CPU, each split by whether other CPUs are quiet:
;;;;       :timer-poll  closed read-only loop reading fixed timer address(es) (and no other device)
;;;;       :timer-dev   closed read-only loop reading fixed timer and other device address(es)
;;;;       :dev-poll    closed read-only loop reading fixed non-timer device address(es)
;;;;       :ram-loop    closed read-only loop reading fixed RAM data address(es) (flag poll)
;;;;       :halted      CPU halted / idle ticks (GUEST-PROF-HALT)
;;;;       :work        everything else: writes, loops whose read address set changes turn to turn
;;;;                    (checksums, strcmp, RAM walks with a timer check, device-register scans),
;;;;                    plain register-only countdown delay loops (a wait kind not separated here),
;;;;                    and the first two warm-up turns before cycle length and address signature lock.
;;;;   - Value-blind reads: the profiler inspects read addresses, not read values, so a read-only loop
;;;;     that drains one fixed FIFO register and only accumulates the result classifies as :dev-poll.
;;;;     When that register is non-quiet (the default for unannotated registers), it never forms a
;;;;     quiet stretch.
;;;;   - Histogram of quiet-stretch lengths (24 log2 buckets of count and total instructions, plus max)
;;;;     where a CPU stays in one quiet non-work class without external changes, measuring skip potential.
;;;;   - Top 10 most frequent wait/poll loops by canonical PC (minimum PC in the cycle) with class,
;;;;     instruction count and turn count, kept in a fixed 64-slot Space-Saving heavy-hitter table
;;;;     (zero heap allocation). A loop that enters by evicting a minimum slot carries an upper error
;;;;     bound ERR (true count lies in [insns - err, insns]), printed as err<=ERR on that row.
;;;;
;;;; Instruction fetches and PC-relative literal loads:
;;;;   - Note RAM reads on data loads only, never instruction fetches. On a unified fetch/data bus, wrap
;;;;     instruction fetches in (GUEST-PROF-IN-FETCH ...) so fetches suppress all read notes.
;;;;   - A PC-relative literal load reads a fixed address each turn, so it never breaks the address
;;;;     signature of :timer-poll, :timer-dev, :dev-poll, or :ram-loop, nor hides moving data loads in
;;;;     a checksum or scan. In a pure countdown loop whose only data load is a literal pool in writable
;;;;     RAM, that constant address repeats each turn (keep constants in :rom or omit ROM from RAM notes).
;;;;
;;;; Pay for what you use (XSPE_GUEST_PROFILE, OFF by default):
;;;;   When (BUILD-HAS :GUEST-PROFILE) is nil, every struct, global, helper and hook expands to nothing
;;;;   (and wrappers expand to their body), emitting zero code, zero data and zero checks.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+gp-work+ +gp-ram-loop+ +gp-dev-poll+ +gp-timer-dev+ +gp-timer-poll+ +gp-halted+
            +gp-classes+ +gp-hist-buckets+ +gp-ring-size+ +gp-max-loop+ +gp-loop-slots+ +gp-top-n+
            *gp-active* *gp-in-fetch* *gp-last-step-flags*
            when-guest-profile if-guest-profile
            define-guest-prof-cpu define-guest-prof-reads with-guest-prof-busmap
            guest-prof-step guest-prof-halt guest-prof-skip guest-prof-recompiled
            guest-prof-ext-change guest-prof-in-fetch
            guest-prof-note-timer-read guest-prof-note-dev-read guest-prof-note-ram-read
            guest-prof-note-ram-write guest-prof-note-dev-write
            guest-prof-flush guest-prof-reset guest-prof-report
            guest-prof-insns guest-prof-insns-quiet guest-prof-recompiled-insns
            guest-prof-stretch-max guest-prof-hist-count guest-prof-hist-insns
            guest-prof-loop-pc guest-prof-loop-class guest-prof-loop-insns
            guest-prof-loop-turns guest-prof-loop-err))

  (defun gp-cpu-sym (name fmt)
    (intern (format nil fmt (symbol-name name)) (symbol-package name)))

  (defun gp-class-id-form (cls)
    (case cls
      (:work '+gp-work+)
      (:ram-loop '+gp-ram-loop+)
      (:dev-poll '+gp-dev-poll+)
      (:timer-dev '+gp-timer-dev+)
      (:timer-poll '+gp-timer-poll+)
      (:halted '+gp-halted+)
      (t cls)))

  (defun gp-body-form (body)
    (cond ((null body) '(progn))
          ((null (cdr body)) (car body))
          (t `(progn ,@body)))))

(defmacro define-guest-prof-body (on-forms off-forms)
  "Select ON-FORMS when XSPE_GUEST_PROFILE=ON, else OFF-FORMS (evaluates BUILD-HAS once, zero gensyms when OFF)."
  (if (build-has :guest-profile) on-forms off-forms))

(define-guest-prof-body
  (progn
   (defmacro when-guest-profile (&body body) (gp-body-form body))
   (defmacro if-guest-profile (then &optional else) (declare (ignore else)) then)
   (eval-when (:compile-toplevel :load-toplevel :execute)
     (defun gp-busmap-add-hook (props key form)
       (if (null form)
           props
           (let ((cur (getf props key)))
             (if cur
                 (let ((copy (copy-list props)))
                   (setf (getf copy key) `(progn ,cur ,form))
                   copy)
                 (append props (list key form))))))

     (defun gp-busmap-line (line io-reads)
       (destructuring-bind (name base . rest) line
         (let* ((has-size (not (and (consp base) (eq (car base) :decode))))
                (head (if has-size (list name base (car rest)) (list name base)))
                (props (if has-size (cdr rest) rest))
                (is-ram (not (null (getf props :ram))))
                (is-rom (not (null (getf props :rom))))
                (mirror (getf props :mirror))
                (io-entry (assoc name io-reads :test #'same-name-p)))
           (cond
             (is-ram
              (let* ((flat (getf props :ram))
                     ;; a mirrored line's word by its place in the flat memory, so that two lines' are not taken for one
                     (addr-form (cond ((not (and (integerp mirror) (> mirror 0) (= (logcount mirror) 1))) 'a)
                                      ((member flat '(0 t)) `(logand a ,(1- mirror)))
                                      (t `(+ ,flat (logand a ,(1- mirror))))))
                     (p1 (gp-busmap-add-hook props :before-read `(guest-prof-note-ram-read ,addr-form)))
                     (p2 (gp-busmap-add-hook p1 :before-write '(guest-prof-note-ram-write))))
                (append head p2)))
             (is-rom
              line)
             (t
              (let* ((can-read (or (getf props :read) (getf props :map) (getf props :value)))
                     (can-write (or (getf props :write) (getf props :map) (getf props :value)))
                     (rd-form (cond (io-entry (cdr io-entry))
                                    ((and can-read (not (getf props :before-read)))
                                     '(guest-prof-note-dev-read a 0))
                                    (t nil)))
                     (p1 (gp-busmap-add-hook props :before-read rd-form))
                     (p2 (if can-write (gp-busmap-add-hook p1 :before-write '(guest-prof-note-dev-write)) p1)))
                (append head p2))))))))

   (defconstant +gp-work+ 0)
   (defconstant +gp-ram-loop+ 1)
   (defconstant +gp-dev-poll+ 2)
   (defconstant +gp-timer-dev+ 3)
   (defconstant +gp-timer-poll+ 4)
   (defconstant +gp-halted+ 5)
   (defconstant +gp-classes+ 6)
   (defconstant +gp-hist-buckets+ 24)
   (defconstant +gp-ring-size+ 128)
   (defconstant +gp-ring-mask+ 127)
   (defconstant +gp-max-loop+ 64)
   (defconstant +gp-loop-slots+ 64)
   (defconstant +gp-top-n+ 10)

   ;; per-step bus/memory access flag bits
   (defconstant +gp-f-timer-rd+ 1)
   (defconstant +gp-f-dev-rd+ 2)
   (defconstant +gp-f-dev-nonquiet+ 4)
   (defconstant +gp-f-ram-rd+ 8)
   (defconstant +gp-f-ram-wr+ 16)
   (defconstant +gp-f-dev-wr+ 32)

   ;; domain tags for read-address signature mixing (RAM, timer, other device)
   (defconstant +gp-dom-ram+ #x9E3779B97F4A7C15)
   (defconstant +gp-dom-timer+ #xD1B54A32D192ED03)
   (defconstant +gp-dom-dev+ #x94D049BB133111EB)

   (declaim (type u8 *gp-active* *gp-in-fetch* *gp-step-flags* *gp-last-step-flags*)
            (type u64 *gp-step-addr-sig*))
   (defparameter *gp-active* 0 "1 while inside a GUEST-PROF-STEP")
   (defparameter *gp-in-fetch* 0 "1 while fetching an instruction on a unified bus")
   (defparameter *gp-step-flags* 0 "bitmask of accesses observed during the current step")
   (defparameter *gp-last-step-flags* 0 "bitmask of accesses observed during the most recently completed step")
   (defparameter *gp-step-addr-sig* 0 "commutative hash sum of all data/device/timer read addresses in the step")
   (define-run-variables *gp-active* *gp-in-fetch* *gp-step-flags* *gp-last-step-flags* *gp-step-addr-sig*)

   (defstruct (gp-cpu (:conc-name gp-))
     (insns (make-array 6 :element-type '(unsigned-byte 64) :initial-element 0)
            :type (simple-array (unsigned-byte 64) (6)))
     (quiet (make-array 6 :element-type '(unsigned-byte 64) :initial-element 0)
            :type (simple-array (unsigned-byte 64) (6)))
     (recompiled 0 :type (unsigned-byte 64))
     (hist-cnt (make-array 24 :element-type '(unsigned-byte 64) :initial-element 0)
               :type (simple-array (unsigned-byte 64) (24)))
     (hist-insns (make-array 24 :element-type '(unsigned-byte 64) :initial-element 0)
                 :type (simple-array (unsigned-byte 64) (24)))
     (stretch-cur 0 :type (unsigned-byte 64))
     (stretch-max 0 :type (unsigned-byte 64))
     (stretch-cls 0 :type (unsigned-byte 8))
     (ring-pc (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0)
              :type (simple-array (unsigned-byte 64) (128)))
     (ring-fl (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)
              :type (simple-array (unsigned-byte 8) (128)))
     (ring-asig (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0)
                :type (simple-array (unsigned-byte 64) (128)))
     (ring-head 0 :type (unsigned-byte 32))
     (ring-len 0 :type (unsigned-byte 32))
     (match-d 0 :type (unsigned-byte 32))
     (match-run 0 :type (unsigned-byte 32))
     (lpc (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
          :type (simple-array (unsigned-byte 64) (64)))
     (lcls (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
           :type (simple-array (unsigned-byte 8) (64)))
     (lins (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
           :type (simple-array (unsigned-byte 64) (64)))
     (lturns (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
             :type (simple-array (unsigned-byte 64) (64)))
     (lerr (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
           :type (simple-array (unsigned-byte 64) (64))))

   (defun gp-mix-addr (addr dom)
     "cheap bijective mix of a 64-bit read address ADDR with domain tag DOM for per-turn signature"
     (declare (type u64 addr dom))
     (let* ((x (logxor addr dom))
            (y (wrap 64 (* (logxor x (ash x -30)) #xBF58476D1CE4E5B9))))
       (declare (type u64 x y))
       (logxor y (ash y -27))))

   (defun gp-bucket-of (len)
     "log2 histogram bucket index in 0..23 for stretch length LEN (> 0)"
     (declare (type u64 len))
     (let ((il (integer-length len)))
       (declare (type u32 il))
       (if (= il 0) 0 (min (- +gp-hist-buckets+ 1) (1- il)))))

   (defun gp-flush-state (st)
     "commit any open quiet stretch in ST to its log2 histogram and reset stretch-cur"
     (declare (type gp-cpu st))
     (let ((len (gp-stretch-cur st)))
       (declare (type u64 len))
       (when (> len 0)
         (let ((b (gp-bucket-of len)))
           (declare (type u32 b))
           (setf (aref (gp-hist-cnt st) b) (+ (aref (gp-hist-cnt st) b) 1)
                 (aref (gp-hist-insns st) b) (+ (aref (gp-hist-insns st) b) len))
           (when (> len (gp-stretch-max st))
             (setf (gp-stretch-max st) len))
           (setf (gp-stretch-cur st) 0))))
     nil)

   (defun gp-reset-ring (st)
     (declare (type gp-cpu st))
     (setf (gp-ring-len st) 0
           (gp-match-d st) 0
           (gp-match-run st) 0)
     nil)

   (defun gp-reset-state (st)
     "zero every counter, histogram bucket, ring and loop entry in ST"
     (declare (type gp-cpu st))
     (dotimes (i +gp-classes+)
       (setf (aref (gp-insns st) i) 0
             (aref (gp-quiet st) i) 0))
     (dotimes (i +gp-hist-buckets+)
       (setf (aref (gp-hist-cnt st) i) 0
             (aref (gp-hist-insns st) i) 0))
     (setf (gp-recompiled st) 0
           (gp-stretch-cur st) 0
           (gp-stretch-max st) 0
           (gp-stretch-cls st) 0
           (gp-ring-head st) 0
           (gp-ring-len st) 0
           (gp-match-d st) 0
           (gp-match-run st) 0)
     (dotimes (i +gp-ring-size+)
       (setf (aref (gp-ring-pc st) i) 0
             (aref (gp-ring-fl st) i) 0
             (aref (gp-ring-asig st) i) 0))
     (dotimes (i +gp-loop-slots+)
       (setf (aref (gp-lpc st) i) 0
             (aref (gp-lcls st) i) 0
             (aref (gp-lins st) i) 0
             (aref (gp-lturns st) i) 0
             (aref (gp-lerr st) i) 0))
     nil)

   (defun gp-loop-hit (st pc cls add-insns add-turns)
     "Space-Saving 64-slot heavy-hitter table keyed by (PC, CLS); LERR records eviction overestimate bound"
     (declare (type gp-cpu st) (type u64 pc add-insns add-turns) (type u8 cls))
     (let ((lpc (gp-lpc st))
           (lcls (gp-lcls st))
           (lins (gp-lins st))
           (lturns (gp-lturns st))
           (lerr (gp-lerr st))
           (empty +gp-loop-slots+)
           (min-i 0)
           (min-v #xFFFFFFFFFFFFFFFF))
       (declare (type u32 empty min-i) (type u64 min-v))
       (dotimes (i +gp-loop-slots+)
         (let ((cnt (aref lins i)))
           (declare (type u64 cnt))
           (cond ((= cnt 0)
                  (when (= empty +gp-loop-slots+) (setq empty i)))
                 ((and (= (aref lpc i) pc) (= (aref lcls i) cls))
                  (setf (aref lins i) (+ cnt add-insns)
                        (aref lturns i) (+ (aref lturns i) add-turns))
                  (return-from gp-loop-hit nil))
                 ((< cnt min-v)
                  (setq min-v cnt min-i i)))))
       (if (< empty +gp-loop-slots+)
           (setf (aref lpc empty) pc
                 (aref lcls empty) cls
                 (aref lins empty) add-insns
                 (aref lturns empty) add-turns
                 (aref lerr empty) 0)
           (setf (aref lpc min-i) pc
                 (aref lcls min-i) cls
                 (aref lins min-i) (+ min-v add-insns)
                 (aref lturns min-i) add-turns
                 (aref lerr min-i) min-v)))
     nil)

   (defun gp-credit-stretch (st cls n)
     (declare (type gp-cpu st) (type u8 cls) (type u64 n))
     (when (and (> (gp-stretch-cur st) 0) (/= (gp-stretch-cls st) cls))
       (gp-flush-state st))
     (setf (gp-stretch-cls st) cls
           (gp-stretch-cur st) (+ (gp-stretch-cur st) n))
     nil)

   (defun gp-record-step (st pc flags asig others-quiet)
     "classify one executed instruction at PC with per-step access FLAGS and read-address signature ASIG"
     (declare (type gp-cpu st) (type u64 pc asig) (type u8 flags others-quiet))
     ;; Any device write breaks wait/poll loops and ends the current quiet stretch.
     (when (logbitp 5 flags)
       (gp-reset-ring st)
       (gp-flush-state st)
       (setf (aref (gp-insns st) +gp-work+) (+ (aref (gp-insns st) +gp-work+) 1))
       (when (/= others-quiet 0)
         (setf (aref (gp-quiet st) +gp-work+) (+ (aref (gp-quiet st) +gp-work+) 1)))
       (return-from gp-record-step nil))
     (let* ((head (gp-ring-head st))
            (rlen (gp-ring-len st))
            (lim (min rlen +gp-max-loop+))
            (rpc (gp-ring-pc st))
            (rfl (gp-ring-fl st))
            (ras (gp-ring-asig st))
            (md (gp-match-d st))
            (mrun (gp-match-run st))
            (d 0)
            (cls +gp-work+)
            (qstretch 0)
            (min-pc pc))
       (declare (type u32 head rlen lim md mrun d) (type u8 cls qstretch) (type u64 min-pc))
       ;; Prefer staying locked to the active cycle distance MD if it still matches PC.
       (if (and (> md 0) (<= md lim) (= (aref rpc (logand (+ head (- +gp-ring-size+ md)) +gp-ring-mask+)) pc))
           (setq d md
                 mrun (if (<= mrun +gp-max-loop+) (1+ mrun) mrun))
           (progn
             (loop for k from 1 to lim do
               (when (= (aref rpc (logand (+ head (- +gp-ring-size+ k)) +gp-ring-mask+)) pc)
                 (setq d k)
                 (return)))
             (if (> d 0)
                 (setq md d mrun 1)
                 (setq md 0 mrun 0))))
       (setf (gp-match-d st) md (gp-match-run st) mrun)
       ;; Classify as a loop only from the 2nd repeated turn on (MRUN > D and 2*D steps in ring).
       (when (and (> d 0) (> mrun d) (>= rlen (* 2 d)))
         (let ((cfl flags)
               (casig asig)
               (pasig 0))
           (declare (type u8 cfl) (type u64 casig pasig))
           ;; Current turn: current step plus the D-1 steps before HEAD.
           (loop for k from 1 below d do
             (let ((idx (logand (+ head (- +gp-ring-size+ k)) +gp-ring-mask+)))
               (declare (type u32 idx))
               (setq cfl (logior cfl (aref rfl idx))
                     casig (wrap 64 (+ casig (aref ras idx))))
               (let ((p (aref rpc idx)))
                 (declare (type u64 p))
                 (when (< p min-pc) (setq min-pc p)))))
           ;; Previous turn: the D steps at distances D .. 2*D-1 before HEAD.
           (loop for k from d below (* 2 d) do
             (let ((idx (logand (+ head (- +gp-ring-size+ k)) +gp-ring-mask+)))
               (declare (type u32 idx))
               (setq pasig (wrap 64 (+ pasig (aref ras idx))))))
           (let ((has-tmr (logbitp 0 cfl))
                 (has-dev (logbitp 1 cfl))
                 (has-nq (logbitp 2 cfl))
                 (has-ram (logbitp 3 cfl))
                 (has-rwr (logbitp 4 cfl)))
             ;; Require both no writes and identical read-address signature across consecutive turns.
             (cond ((or has-rwr (/= casig pasig))
                    (setq cls +gp-work+ qstretch 0))
                   ((and has-tmr has-dev)
                    (setq cls +gp-timer-dev+ qstretch (if has-nq 0 1)))
                   (has-tmr
                    (setq cls +gp-timer-poll+ qstretch 1))
                   (has-dev
                    (setq cls +gp-dev-poll+ qstretch (if has-nq 0 1)))
                   (has-ram
                    (setq cls +gp-ram-loop+ qstretch 1))
                   (t
                    (setq cls +gp-work+ qstretch 0))))))
       ;; Credit instruction counters, stretch histogram and hot-loop table.
       (setf (aref (gp-insns st) cls) (+ (aref (gp-insns st) cls) 1))
       (when (/= others-quiet 0)
         (setf (aref (gp-quiet st) cls) (+ (aref (gp-quiet st) cls) 1)))
       (if (/= qstretch 0)
           (gp-credit-stretch st cls 1)
           (gp-flush-state st))
       (when (/= cls +gp-work+)
         (gp-loop-hit st min-pc cls 1 (if (= pc min-pc) 1 0)))
       ;; Push current step into the 128-entry ring.
       (setf (aref rpc head) pc
             (aref rfl head) flags
             (aref ras head) asig
             (gp-ring-head st) (logand (1+ head) +gp-ring-mask+)
             (gp-ring-len st) (if (< rlen +gp-ring-size+) (1+ rlen) rlen)))
     nil)

   (defun gp-record-halt (st count others-quiet)
     "record COUNT halted/idle ticks for ST"
     (declare (type gp-cpu st) (type u64 count) (type u8 others-quiet))
     (when (> count 0)
       (gp-reset-ring st)
       (setf (aref (gp-insns st) +gp-halted+) (+ (aref (gp-insns st) +gp-halted+) count))
       (when (/= others-quiet 0)
         (setf (aref (gp-quiet st) +gp-halted+) (+ (aref (gp-quiet st) +gp-halted+) count)))
       (gp-credit-stretch st +gp-halted+ count))
     nil)

   (defun gp-record-skip (st pc cls count turns others-quiet)
     "record COUNT wait-turn skipped instructions of class CLS at PC (with TURNS iterations)"
     (declare (type gp-cpu st) (type u64 pc count turns) (type u8 cls others-quiet))
     (when (> count 0)
       (setf (aref (gp-insns st) cls) (+ (aref (gp-insns st) cls) count))
       (when (/= others-quiet 0)
         (setf (aref (gp-quiet st) cls) (+ (aref (gp-quiet st) cls) count)))
       (if (/= cls +gp-work+)
           (progn
             (gp-credit-stretch st cls count)
             (gp-loop-hit st pc cls count turns))
           (gp-flush-state st)))
     nil)

   (defun gp-record-recompiled (st count)
     "record COUNT instructions executed in recompiled blocks (not individually profiled)"
     (declare (type gp-cpu st) (type u64 count))
     (when (> count 0)
       (gp-flush-state st)
       (gp-reset-ring st)
       (setf (gp-recompiled st) (+ (gp-recompiled st) count)))
     nil)

   (defun gp-record-ext-change (st)
     "external event/interrupt/shared write occurred: end open stretch and reset cycle ring"
     (declare (type gp-cpu st))
     (gp-flush-state st)
     (gp-reset-ring st)
     nil)

   (defun gp-pct10 (part total)
     "PART / TOTAL in tenths of a percent (0..1000), overflow-safe for u64"
     (declare (type u64 part total))
     (cond ((= total 0) 0)
           ((> part #x003FFFFFFFFFFFFF) (floor part (max 1 (floor total 1000))))
           (t (floor (* part 1000) total))))

   (defun gp-write-pct (part total)
     (declare (type u64 part total))
     (let ((p10 (gp-pct10 part total)))
       (declare (type u64 p10))
       (host-write-udec (floor p10 10))
       (host-write-string ".")
       (host-write-udec (mod p10 10))
       (host-write-string "%"))
     nil)

   (defun gp-write-class-name (cls)
     (declare (type u8 cls))
     (cond ((= cls +gp-timer-poll+) (host-write-string "timer-poll"))
           ((= cls +gp-timer-dev+)  (host-write-string "timer-dev"))
           ((= cls +gp-dev-poll+)   (host-write-string "dev-poll"))
           ((= cls +gp-ram-loop+)   (host-write-string "ram-loop"))
           ((= cls +gp-halted+)     (host-write-string "halted"))
           (t                       (host-write-string "work")))
     nil)

   (defun gp-write-class-entry (st cls total)
     (declare (type gp-cpu st) (type u8 cls) (type u64 total))
     (let ((n (aref (gp-insns st) cls))
           (q (aref (gp-quiet st) cls)))
       (declare (type u64 n q))
       (host-write-string " ")
       (gp-write-class-name cls)
       (host-write-string "=")
       (host-write-udec n)
       (host-write-string "(")
       (gp-write-pct n total)
       (host-write-string ",q=")
       (host-write-udec q)
       (host-write-string ")"))
     nil)

   (defun gp-report-body (st hex-digits)
     "print summary (after prefix), class breakdown, quiet-stretch histogram and top 10 loops for ST;
      if any instructions ran in recompiled blocks, say so plainly instead of printing misleading shares"
     (declare (type gp-cpu st) (type u8 hex-digits))
     (let ((total 0) (qtot 0) (rec (gp-recompiled st)))
       (declare (type u64 total qtot rec))
       (dotimes (i +gp-classes+)
         (setq total (+ total (aref (gp-insns st) i))
               qtot (+ qtot (aref (gp-quiet st) i))))
       (when (> rec 0)
         (host-write-string "incomplete: recompiled=")
         (host-write-udec rec)
         (host-write-string " instructions ran in recompiled blocks (not profiled; rerun with --interp); observed=")
         (host-write-udec total)
         (host-newline)
         (return-from gp-report-body nil))
       (host-write-string "total=")
       (host-write-udec total)
       (host-write-string " others_quiet=")
       (host-write-udec qtot)
       (host-write-string " (")
       (gp-write-pct qtot total)
       (host-write-string ")")
       (host-newline)
       (host-write-string "  class")
       (gp-write-class-entry st +gp-timer-poll+ total)
       (gp-write-class-entry st +gp-timer-dev+ total)
       (gp-write-class-entry st +gp-dev-poll+ total)
       (gp-write-class-entry st +gp-ram-loop+ total)
       (gp-write-class-entry st +gp-halted+ total)
       (gp-write-class-entry st +gp-work+ total)
       (host-newline)
       (host-write-string "  stretch max=")
       (host-write-udec (gp-stretch-max st))
       (dotimes (b +gp-hist-buckets+)
         (let ((cnt (aref (gp-hist-cnt st) b)))
           (declare (type u64 cnt))
           (when (> cnt 0)
             (host-write-string " b")
             (host-write-udec b)
             (host-write-string "=")
             (host-write-udec cnt)
             (host-write-string "/")
             (host-write-udec (aref (gp-hist-insns st) b)))))
       (host-newline)
       ;; Top 10 loops by instruction count descending (tie-break: smaller PC), tracked via a 64-bit mask.
       (let ((used 0)
             (lpc (gp-lpc st))
             (lcls (gp-lcls st))
             (lins (gp-lins st))
             (lturns (gp-lturns st))
             (lerr (gp-lerr st)))
         (declare (type u64 used))
         (dotimes (rank +gp-top-n+)
           (let ((best +gp-loop-slots+)
                 (best-ins 0)
                 (best-pc #xFFFFFFFFFFFFFFFF))
             (declare (type u32 best) (type u64 best-ins best-pc))
             (dotimes (i +gp-loop-slots+)
               (unless (logbitp i used)
                 (let ((ins (aref lins i)))
                   (declare (type u64 ins))
                   (when (and (> ins 0)
                              (or (> ins best-ins)
                                  (and (= ins best-ins) (< (aref lpc i) best-pc))))
                     (setq best i best-ins ins best-pc (aref lpc i))))))
             (when (= best +gp-loop-slots+) (return))
             (setq used (logior used (ash 1 best)))
             (host-write-string "  loop #")
             (host-write-udec (1+ rank))
             (host-write-string " pc=")
             (host-write-hex (aref lpc best) hex-digits)
             (host-write-string " class=")
             (gp-write-class-name (aref lcls best))
             (host-write-string " insns=")
             (host-write-udec best-ins)
             (host-write-string " turns=")
             (host-write-udec (aref lturns best))
             (let ((err (aref lerr best)))
               (declare (type u64 err))
               (when (> err 0)
                 (host-write-string " err<=")
                 (host-write-udec err)))
             (host-newline)))))
     nil)

   ;; Declarative macros (active branch: XSPE_GUEST_PROFILE=ON)
   (defmacro define-guest-prof-cpu (name &key label (quiet-others 1) (pc-bits 32))
     "Declare a profiled guest CPU NAME. Generates fixed-size state and per-CPU helpers."
     (unless (member pc-bits '(16 24 32 64))
       (error "define-guest-prof-cpu ~A: :pc-bits must be 16, 24, 32 or 64, got ~S" name pc-bits))
     (let ((state-var (gp-cpu-sym name "*GP-CPU-~A*"))
           (fn-finish (gp-cpu-sym name "GP-FINISH-~A"))
           (fn-halt   (gp-cpu-sym name "GP-HALT-~A"))
           (fn-skip   (gp-cpu-sym name "GP-SKIP-~A"))
           (fn-rec    (gp-cpu-sym name "GP-RECOMPILED-~A"))
           (fn-ext    (gp-cpu-sym name "GP-EXT-~A"))
           (fn-flush  (gp-cpu-sym name "GP-FLUSH-~A"))
           (fn-reset  (gp-cpu-sym name "GP-RESET-~A"))
           (fn-report (gp-cpu-sym name "GP-REPORT-~A"))
           (lbl (or label (string-downcase (symbol-name name)))))
       `(progn
          (declaim (type gp-cpu ,state-var))
          (defparameter ,state-var (make-gp-cpu))
          (define-run-variables ,state-var)
          (defun ,fn-finish (pc fl sg)
            (declare (type u64 pc sg) (type u8 fl))
            (gp-record-step ,state-var pc fl sg (if (/= ,quiet-others 0) 1 0)))
          (defun ,fn-halt (n)
            (declare (type u64 n))
            (gp-record-halt ,state-var n (if (/= ,quiet-others 0) 1 0)))
          (defun ,fn-skip (pc cls n turns)
            (declare (type u64 pc n turns) (type u8 cls))
            (gp-record-skip ,state-var pc cls n turns (if (/= ,quiet-others 0) 1 0)))
          (defun ,fn-rec (n)
            (declare (type u64 n))
            (gp-record-recompiled ,state-var n))
          (defun ,fn-ext () (gp-record-ext-change ,state-var))
          (defun ,fn-flush () (gp-flush-state ,state-var))
          (defun ,fn-reset () (gp-reset-state ,state-var))
          (defun ,fn-report ()
            (gp-flush-state ,state-var)
            (host-write-string ,(format nil "guestprof cpu=~A " lbl))
            (gp-report-body ,state-var ,(floor pc-bits 4))))))

   (defmacro define-guest-prof-reads (name (addr) &body entries)
     "Declare a bus/device read classifier (NAME ADDR) for machines without DEFINE-WAIT-QUIET."
     (let ((i-sym (intern "I" (symbol-package name))))
       `(defun ,name (,addr)
          (declare (type u32 ,addr))
          (when (and (/= *gp-active* 0) (= *gp-in-fetch* 0))
            (cond ,@(loop for entry in entries
                          collect
                          (destructuring-bind (base size &key (count 1) stride (kind :dev) (until 1)) entry
                            (unless (and (integerp base) (integerp size) (> size 0))
                              (error "define-guest-prof-reads ~A: bad range (~S ~S)" name base size))
                            (unless (member kind '(:timer :dev))
                              (error "define-guest-prof-reads ~A: bad :kind ~S (want :timer or :dev)" name kind))
                            (let ((action (if (eq kind :timer)
                                              `(guest-prof-note-timer-read ,addr)
                                              `(guest-prof-note-dev-read ,addr (if (/= ,until 0) 1 0)))))
                              (if (= count 1)
                                  `((< (wrap 32 (- ,addr ,base)) ,size) ,action)
                                  (progn
                                    (unless (and (integerp count) (> count 1) (integerp stride) (>= stride size))
                                      (error "define-guest-prof-reads ~A: bad :count ~S :stride ~S at ~X" name count stride base))
                                    (let ((pow2 (and (> stride 0) (= (logcount stride) 1))))
                                      `((and (< (wrap 32 (- ,addr ,base)) ,(* count stride))
                                             (< ,(if pow2
                                                     `(logand (wrap 32 (- ,addr ,base)) ,(1- stride))
                                                     `(mod (wrap 32 (- ,addr ,base)) ,stride))
                                                ,size))
                                        (let ((,i-sym ,(if pow2
                                                           `(ash (wrap 32 (- ,addr ,base)) ,(- (integer-length (1- stride))))
                                                           `(floor (wrap 32 (- ,addr ,base)) ,stride))))
                                          (declare (type u32 ,i-sym) (ignorable ,i-sym))
                                          ,action))))))))
                  (t (guest-prof-note-dev-read ,addr 0))))
          nil)))

   (defmacro with-guest-prof-busmap ((&key io-reads) busmap-form)
     "Wrap a DEFBUSMAP form to inject RAM/device profiling hooks from its existing line declarations."
     (destructuring-bind (op prefix opts &rest lines) busmap-form
       `(,op ,prefix ,opts ,@(mapcar (lambda (l) (gp-busmap-line l io-reads)) lines))))

   (defmacro guest-prof-in-fetch (&body body)
     (let ((prev (gensym "GP-IF-")) (res (gensym "GP-RES-")))
       `(let ((,prev *gp-in-fetch*))
          (declare (type u8 ,prev))
          (setq *gp-in-fetch* 1)
          (let ((,res ,(gp-body-form body)))
            (setq *gp-in-fetch* ,prev)
            ,res))))

   (defmacro guest-prof-note-timer-read (addr)
     `(when (and (/= *gp-active* 0) (= *gp-in-fetch* 0))
        (setq *gp-step-flags* (logior *gp-step-flags* +gp-f-timer-rd+)
              *gp-step-addr-sig* (wrap 64 (+ *gp-step-addr-sig* (gp-mix-addr (wrap 64 ,addr) +gp-dom-timer+))))))

   (defmacro guest-prof-note-dev-read (addr quiet-p)
     `(when (and (/= *gp-active* 0) (= *gp-in-fetch* 0))
        (setq *gp-step-flags* (logior *gp-step-flags*
                                      (if (/= ,quiet-p 0) +gp-f-dev-rd+
                                          (logior +gp-f-dev-rd+ +gp-f-dev-nonquiet+)))
              *gp-step-addr-sig* (wrap 64 (+ *gp-step-addr-sig* (gp-mix-addr (wrap 64 ,addr) +gp-dom-dev+))))))

   (defmacro guest-prof-note-ram-read (addr)
     `(when (and (/= *gp-active* 0) (= *gp-in-fetch* 0))
        (setq *gp-step-flags* (logior *gp-step-flags* +gp-f-ram-rd+)
              *gp-step-addr-sig* (wrap 64 (+ *gp-step-addr-sig* (gp-mix-addr (wrap 64 ,addr) +gp-dom-ram+))))))

   (defmacro guest-prof-note-ram-write ()
     '(when (/= *gp-active* 0)
        (setq *gp-step-flags* (logior *gp-step-flags* +gp-f-ram-wr+))))

   (defmacro guest-prof-note-dev-write ()
     '(when (/= *gp-active* 0)
        (setq *gp-step-flags* (logior *gp-step-flags* +gp-f-dev-wr+))))

   (defmacro guest-prof-step (name pc &body body)
     (let ((pc-v (gensym "GP-PC-")) (pa (gensym "GP-PA-"))
           (pf (gensym "GP-PF-")) (ps (gensym "GP-PS-"))
           (fl (gensym "GP-FL-")) (sg (gensym "GP-SG-"))
           (fn (gp-cpu-sym name "GP-FINISH-~A")))
       `(let ((,pc-v (wrap 64 ,pc)) (,pa *gp-active*) (,pf *gp-step-flags*) (,ps *gp-step-addr-sig*))
          (declare (type u64 ,pc-v ,ps) (type u8 ,pa ,pf))
          (setq *gp-active* 1 *gp-step-flags* 0 *gp-step-addr-sig* 0)
          ,@body
          (let ((,fl *gp-step-flags*) (,sg *gp-step-addr-sig*))
            (declare (type u8 ,fl) (type u64 ,sg))
            (setq *gp-last-step-flags* ,fl *gp-active* ,pa *gp-step-flags* ,pf *gp-step-addr-sig* ,ps)
            (,fn ,pc-v ,fl ,sg))
          nil)))

   (defmacro guest-prof-halt (name count)
     `(,(gp-cpu-sym name "GP-HALT-~A") (wrap 64 ,count)))

   (defmacro guest-prof-skip (name pc cls count &optional (turns 1))
     `(,(gp-cpu-sym name "GP-SKIP-~A") (wrap 64 ,pc) ,(gp-class-id-form cls) (wrap 64 ,count) (wrap 64 ,turns)))

   (defmacro guest-prof-recompiled (name count)
     `(,(gp-cpu-sym name "GP-RECOMPILED-~A") (wrap 64 ,count))))
  (progn
   ;; Inactive branch (XSPE_GUEST_PROFILE=OFF): flat-arg no-op macros allocating zero gensyms and emitting zero C.
   (defmacro when-guest-profile (&body body) (declare (ignore body)) nil)
   (defmacro if-guest-profile (then &optional else) (declare (ignore then)) else)
   (defmacro define-guest-prof-cpu (&rest args) (declare (ignore args)) '(progn))
   (defmacro define-guest-prof-reads (name &rest args)
     (declare (ignore args))
     `(defmacro ,name (&rest a) (declare (ignore a)) '(progn)))
   (defmacro with-guest-prof-busmap (opts busmap-form) (declare (ignore opts)) busmap-form)
   (defmacro guest-prof-in-fetch (&body body) (gp-body-form body))
   (defmacro guest-prof-note-timer-read (addr) (declare (ignore addr)) '(progn))
   (defmacro guest-prof-note-dev-read (addr quiet-p) (declare (ignore addr quiet-p)) '(progn))
   (defmacro guest-prof-note-ram-read (addr) (declare (ignore addr)) '(progn))
   (defmacro guest-prof-note-ram-write () '(progn))
   (defmacro guest-prof-note-dev-write () '(progn))
   (defmacro guest-prof-step (name pc &body body) (declare (ignore name pc)) (gp-body-form body))
   (defmacro guest-prof-halt (name count) (declare (ignore name count)) '(progn))
   (defmacro guest-prof-skip (name pc cls count &rest more) (declare (ignore name pc cls count more)) '(progn))
   (defmacro guest-prof-recompiled (name count) (declare (ignore name count)) '(progn))))

;;; ---- Generated single-CPU action and read-only inspection macros (declared once) -----------------

(defmacro define-gp-cpu-ops (&rest specs)
  "Define zero-cost-when-OFF single-CPU action macros from one table: (NAME FN-FMT)."
  `(progn
     ,@(mapcar (lambda (s)
                 (let ((name (car s)) (fmt (cadr s)))
                   (if (build-has :guest-profile)
                       `(defmacro ,name (cpu) `(,(gp-cpu-sym cpu ,fmt)))
                       `(defmacro ,name (cpu) (declare (ignore cpu)) '(progn)))))
               specs)))

(define-gp-cpu-ops
  (guest-prof-ext-change "GP-EXT-~A")
  (guest-prof-flush      "GP-FLUSH-~A")
  (guest-prof-reset      "GP-RESET-~A")
  (guest-prof-report     "GP-REPORT-~A"))

(defmacro define-gp-accessors (&rest specs)
  "Define zero-cost-when-OFF read-only inspection macros from one table: (NAME SLOT [:arg :class|:index])."
  `(progn
     ,@(mapcar (lambda (s)
                 (let ((name (car s)) (slot (cadr s)) (arg (getf (cddr s) :arg)))
                   (if (build-has :guest-profile)
                       (cond ((eq arg :class)
                              `(defmacro ,name (cpu cls)
                                 `(aref (,',slot ,(gp-cpu-sym cpu "*GP-CPU-~A*")) ,(gp-class-id-form cls))))
                             ((eq arg :index)
                              `(defmacro ,name (cpu idx)
                                 `(aref (,',slot ,(gp-cpu-sym cpu "*GP-CPU-~A*")) ,idx)))
                             (t
                              `(defmacro ,name (cpu)
                                 `(,',slot ,(gp-cpu-sym cpu "*GP-CPU-~A*")))))
                       `(defmacro ,name (&rest a) (declare (ignore a)) 0))))
               specs)))

(define-gp-accessors
  (guest-prof-insns            gp-insns       :arg :class)
  (guest-prof-insns-quiet      gp-quiet       :arg :class)
  (guest-prof-recompiled-insns gp-recompiled)
  (guest-prof-stretch-max      gp-stretch-max)
  (guest-prof-hist-count       gp-hist-cnt    :arg :index)
  (guest-prof-hist-insns       gp-hist-insns  :arg :index)
  (guest-prof-loop-pc          gp-lpc         :arg :index)
  (guest-prof-loop-class       gp-lcls        :arg :index)
  (guest-prof-loop-insns       gp-lins        :arg :index)
  (guest-prof-loop-turns       gp-lturns      :arg :index)
  (guest-prof-loop-err         gp-lerr        :arg :index))
