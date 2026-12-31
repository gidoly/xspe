;;;; unit.lisp - a machine's units (DEFUNIT, core/unit.lisp): windowed processors and queued item streams, planned by CORE:CONCPLAN.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine declares its units once with DEFUNIT (src/core/unit.lisp):
;;;;   1. Windowed ISA units (:isa, :span, :clock, :window): small processors beside the main one running in windows
;;;;      of guest time (DEFINE-UNIT-WINDOWS).
;;;;   2. Stream units (:body, :items, :batch, :arity): non-ISA work queues (GPU draw/raster, audio mix, DMA) running
;;;;      queued host-function items in bounded batches (DEFINE-UNIT-STREAM).
;;;;
;;;; Both kinds consult CORE:CONCPLAN (SCHED-CONC-UNIT-WANT-THREAD-P, OS-UNIT-ROLE, SCHED-CONC-SYNC-SPIN-BUDGET,
;;;; SCHED-CONC-OBSERVE-WAIT) at start and syncpoints:
;;;;   * On builds without :threads-host, stream push expands directly to BODY and sync to NIL (zero overhead).
;;;;   * Under --deterministic, 1-core, threadless, or micro-work hosts, concplan resolves to +CC-EXEC-FIBER+
;;;;     (inline/turns, zero worker threads spawned).
;;;;   * On multi-core / 2-SMT hosts when parallelism pays, each unit spawns its worker thread pinned by its
;;;;     declared :ROLE (:compute / :latency / :io-wait) and drains at NAME-SYNC / NAME-THREAD-REST.
;;;;
;;;; What the unit changes of the main processor's state stands in its declaration (:LEAVES), each with the FORM that does it on
;;;; the main processor's thread. On the unit's thread it waits for the edge or syncpoint, by its KIND:
;;;;
;;;;   (NAME :last ((KEY N) VALUE) FORM)   the last VALUE (1 to 255) for each KEY below N
;;;;   (NAME :each (AT BYTES END) FORM)    each line of BYTES that an AT lies in, once; every line below END when they were
;;;;                                       more than +UNIT-LEFT-LINES+
;;;;   (NAME :once () FORM)                once, however often
;;;;
;;;; in the order of the declaration. Everywhere else (NAME ...) is FORM at once.
;;;;
;;;; DEFINE-UNIT-WINDOWS (for windowed ISA units) and DEFINE-UNIT-STREAM (for stream units) declare each unit's
;;;; state and macros before callers; DEFINE-UNIT-RUNS (alias DEFINE-UNIT-WINDOW-RUNS) generates all worker hooks
;;;; (OS-UNIT-READY-P, OS-UNIT-BEGIN, OS-UNIT-RUN, OS-UNIT-END, OS-UNIT-ROLE) and NAME-THREAD-START / sync helpers.
;;;;
;;;; Lock contract (host mode, SCHED-HOST-MODE-P; Issue #5135):
;;;;   * Unlocked-caller forms (sched_lock MUST NOT be held; acquiring it twice deadlocks a non-recursive host mutex,
;;;;     or traps immediately when *SCHED-LOCK-PROF* or *SCHED-LOCK-CHECK* is enabled):
;;;;       NAME-PUSH, NAME-SYNC, NAME-THREAD-REST, NAME-AT-EDGE, NAME-CAUGHT-UP, UNITS-REST,
;;;;       NAME-THREAD-START, NAME-STREAM-RESET.
;;;;   * Locked-caller forms on :STREAM units (sched_lock MUST be held on entry and remains held on return;
;;;;     for system-call handlers running inside OS-CALL on Horizon/LV2):
;;;;       NAME-PUSH-LOCKED, NAME-SYNC-LOCKED, NAME-THREAD-REST-LOCKED.
;;;;     Fast paths (ring space available on an active worker, or idle sync with no in-flight work) complete under
;;;;     the caller's held lock with zero extra unlock/lock round-trips. Slow paths (ring full, worker wait, inline
;;;;     drain, or :LEAVES delivery) may release and re-acquire sched_lock, preserve *THR-CURRENT*, keep
;;;;     *SCHED-UNLOCKED* balanced, and yield cleanly to any other thread's SCHED-STOP-WORLD before returning with
;;;;     sched_lock held; callers must not carry checked kernel state across a *-LOCKED push or sync.
;;;;   * Where :BODY and :LEAVES run (host mode):
;;;;       - :BODY always runs with sched_lock released (on the worker thread, during inline drain when the worker is
;;;;         parked, or in 1-core inline mode serialized by *NAME-BUSY*), so SCHED-UNIT-LOCKED inside :BODY is safe.
;;;;       - :LEAVES always run on the caller's thread at NAME-SYNC / NAME-SYNC-LOCKED / NAME-THREAD-REST /
;;;;         NAME-THREAD-REST-LOCKED / UNITS-REST (never inside push when threaded), with sched_lock released and
;;;;         tracked in *SCHED-UNLOCKED*, so re-entrant leaf NAME-PUSH / NAME-SYNC and SCHED-UNIT-LOCKED work
;;;;         identically from locked and unlocked callers.

(in-package :sched)

(defconstant +unit-lag+ 8 "windows that a unit may be behind before the main processor waits, a power of two")
(defconstant +unit-left-lines+ 512 "lines that windows leave one by one")
(defconstant +unit-joined+ 4 "windows that one still waiting may grow to: fewer wakes, and no first window later")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *unit-slot-base* 0 "First sched unit slot used by DEFUNIT-declared scheduled units (0 by default).")
  (defun unit-number (name) (+ *unit-slot-base* (position name (units-scheduled))))
  (defun unit-threaded-form (name)
    "T in a run that has the unit on its own thread; nil in a build without them"
    (and (member :threads-host (core::build-features)) `(= ,(unit-symbol name "*~A-THREAD*") 1)))
  (defun unit-defer-form (name)
    "T on the unit's assigned worker thread or while running its body/span inline on the calling thread
     (each host thread only ever reads/writes its own slot in *NAME-INLINE*, so this is race-free)"
    (let ((threaded (unit-threaded-form name)))
      (and threaded
           `(and ,threaded
                 (or (= (host-sched-self) (unit-who (aref *unit-worker* ,(unit-number name))))
                     (= (aref ,(unit-symbol name "*~A-INLINE*") (host-sched-self)) 1))))))
  (defun unit-worker-active-form (thread)
    "T under sched_lock when this unit's worker can make progress (threaded mode active, neither stopped nor world-stopped)"
    `(and (= ,thread 1) (= *sched-stop* sched-stop-running) (= *sched-world-stop* 0)))

  (defun unit-wait-form (uid waiters wait-mask test &optional taking locked-expr)
    "Under sched_lock: wait while TEST holds on the calling host thread's own slot (working for
     thread-max, guest host threads, and unit worker threads), coordinating with *SCHED-UNLOCKED* /
     *SCHED-WORLD-STOP* when an unlocked non-main thread (/= thread-max) waits without owning TAKING.
     When LOCKED-EXPR is T (or evaluates non-zero at runtime), the caller entered holding sched_lock
     (not counted in *SCHED-UNLOCKED*), so *SCHED-UNLOCKED* is left untouched and the caller parks
     if another thread owns *SCHED-WORLD-STOP* before returning. Uses CORE:CONCPLAN's bounded
     spin-before-sleep budget when priced and feeds observed wait duration into unit UID's disjoint
     EWMA wait-kind slot (16..31)."
    (let ((w-me (gensym "ME"))
          (w-rel (gensym "REL"))
          (w-kind (gensym "WK"))
          (w-t0 (gensym "T0"))
          (w-t1 (gensym "T1"))
          (w-dt (gensym "DT"))
          (w-bud (gensym "BUD"))
          (w-mhz (gensym "MHZ"))
          (w-left (gensym "LEFT"))
          (w-way (gensym "WAY"))
          (w-sl (gensym "SL"))
          (always-locked (eq locked-expr t)))
      `(let ((,w-me (host-sched-self))
             ,@(unless always-locked `((,w-rel 0))))
         (declare (type (unsigned-byte 32) ,w-me)
                  ,@(unless always-locked `((type (unsigned-byte 8) ,w-rel))))
         ;; Any unlocked thread counted in *sched-unlocked* (guest host thread, unit worker, or the main
         ;; thread inside an unlocked locked-stream :BODY/:LEAVES where *sched-main-unlocked* > 0) must mark
         ;; itself at a safe point (*sched-unlocked* - 1) before waiting or yielding to a stop-the-world owner
         ;; — unless it currently owns *NAME-TAKING* (parking while owning *NAME-TAKING* would deadlock the
         ;; stop-the-world owner waiting in units-rest / NAME-WAIT).
         ;; A locked caller (e.g. inside os-call) is NOT counted in *sched-unlocked* and must not touch it.
         ,@(unless always-locked
             `((when (and ,@(when locked-expr `((= ,locked-expr 0)))
                          (or (/= ,w-me thread-max) (> *sched-main-unlocked* 0))
                          (> *sched-unlocked* 0)
                          (not (and (= *sched-world-stop* 1) (= *sched-world-who* ,w-me)))
                          ,@(when taking `((/= ,taking (+ ,w-me 1))))
                          (or ,test (= *sched-world-stop* 1)))
                 (setq ,w-rel 1)
                 (when (= ,w-me thread-max)
                   (setq *sched-main-unlocked* (- *sched-main-unlocked* 1)))
                 (sched-host-relocked))))
         (when ,test
           (let* ((,w-kind (sched-conc-unit-wait-kind ,uid))
                  (,w-t0 (host-sched-usec))
                  (,w-bud (sched-conc-sync-spin-budget ,w-kind))
                  (,w-mhz (wait-price (guest-timeout) :mhz)))
             (declare (type (unsigned-byte 8) ,w-kind)
                      (type (unsigned-byte 32) ,w-mhz)
                      (type (unsigned-byte 64) ,w-t0 ,w-bud))
             (when (and (> ,w-bud 0) (> ,w-mhz 0))
               (let ((,w-left ,w-bud)
                     (,w-way (if (> (ccrt-mwait-turn-ns *sched-conc-table*) 0)
                                 wait-way-spin-mwaitx
                                 wait-way-spin-pause)))
                 (declare (type (unsigned-byte 64) ,w-left) (type (unsigned-byte 8) ,w-way))
                 (loop while (and (> ,w-left 0) ,test
                                  (not (and (= *sched-world-stop* 1) (/= *sched-world-who* ,w-me)))) do
                   (let ((,w-sl (min ,w-left 1000)))
                     (declare (type (unsigned-byte 64) ,w-sl))
                     (sched-lock-leave)
                     (host-wait-run ,w-sl ,w-way ,w-mhz)
                     (sched-lock-enter +sched-lc-unit-sync+)
                     (setq ,w-left (- ,w-left ,w-sl))))
                 (unless ,test
                   (setq *sched-conc-spin-hits* (+ *sched-conc-spin-hits* 1)))))
             (when ,test
               (setq ,waiters (+ ,waiters 1))
               (sched-wmask-add ,wait-mask ,w-me)
               (loop while ,test do
                 (if (= *sched-world-stop* 1)
                     (sched-park-world-wait ,w-me +sched-lc-unit-sync+)
                     (sched-lock-wait ,w-me 0 +sched-lc-unit-sync+)))
               (sched-wmask-del ,wait-mask ,w-me)
               (setq ,waiters (- ,waiters 1)))
             (let* ((,w-t1 (host-sched-usec))
                    (,w-dt (min (if (> ,w-t1 ,w-t0) (- ,w-t1 ,w-t0) 1) #xFFFFFFFF)))
               (declare (type (unsigned-byte 64) ,w-t1 ,w-dt))
               (sched-conc-observe-wait ,w-kind (* ,w-dt 1000) 1))))
         ,@(unless always-locked
             `((when (= ,w-rel 1)
                 (loop while (= *sched-world-stop* 1) do (sched-park-world-wait ,w-me +sched-lc-unit-sync+))
                 (when (= ,w-me thread-max)
                   (setq *sched-main-unlocked* (+ *sched-main-unlocked* 1)))
                 (setq *sched-unlocked* (+ *sched-unlocked* 1)))))
         ,@(when locked-expr
             `((when (and ,@(unless always-locked `((/= ,locked-expr 0)))
                          ,@(when taking `((/= ,taking (+ ,w-me 1)))))
                 (loop while (and (= *sched-world-stop* 1) (/= *sched-world-who* ,w-me)) do
                   (sched-park-world-wait ,w-me +sched-lc-unit-sync+))))))))

  (defun unit-left-var (unit left stage &optional (what ""))
    "a variable of LEFT: at STAGE own the unit's in its window, done of the windows that ended, taken the main processor's copy"
    (intern (format nil "*~A-~A~A*" (symbol-name (first left)) (symbol-name stage) what) (unit-get unit :package)))

  (defun unit-left-vars (unit)
    "((variable type value) ...) for all that UNIT leaves"
    (loop for left in (unit-get unit :leaves)
          append (loop for stage in '(own done taken)
                       append (ecase (second left)
                                (:last (let ((n (second (first (third left)))))
                                         `((,(unit-left-var unit left stage) (simple-array (unsigned-byte 8) (,n)) (make-array ,n :element-type '(unsigned-byte 8) :initial-element 0)))))
                                (:each `((,(unit-left-var unit left stage) (simple-array (unsigned-byte 32) (,+unit-left-lines+))
                                          (make-array ,+unit-left-lines+ :element-type '(unsigned-byte 32) :initial-element 0))
                                         (,(unit-left-var unit left stage "-N") (unsigned-byte 32) 0)
                                         (,(unit-left-var unit left stage "-FULL") (unsigned-byte 8) 0)))
                                (:once `((,(unit-left-var unit left stage) (unsigned-byte 8) 0)))))))

  (defun unit-left-args (left)
    "its arguments, ((name type) ...)"
    (let ((args (third left)))
      (ecase (second left)
        (:last `((,(first (first args)) (unsigned-byte 8)) (,(second args) (unsigned-byte 8))))
        (:each `((,(first args) (unsigned-byte 32))))
        (:once nil))))

  (defun unit-left-do (left values)
    "its FORM, for VALUES"
    (let ((args (unit-left-args left)))
      (if args
          `(let ,(loop for (name) in args for v in values collect (list name v))
             (declare ,@(loop for (name type) in args collect `(type ,type ,name)))
             ,(fourth left))
          (fourth left))))

  (defun unit-left-stage (unit left)
    "the function that has LEFT wait on UNIT's thread, by its body"
    (let ((own (unit-left-var unit left 'own)) (n (unit-left-var unit left 'own "-N")) (full (unit-left-var unit left 'own "-FULL")) (names (mapcar #'first (unit-left-args left))))
      (ecase (second left)
        (:last `((setf (aref ,own ,(first names)) ,(second names))))
        (:each `((let ((line (logand ,(first names) ,(- #x100000000 (second (third left))))))
                   (declare (type (unsigned-byte 32) line))
                   (unless (and (> ,n 0) (= (aref ,own (- ,n 1)) line))
                     (if (< ,n +unit-left-lines+)
                         (setf (aref ,own ,n) line ,n (+ ,n 1))
                         (setq ,full 1))))))
        (:once `((setq ,own 1))))))

  (defun unit-left-function (unit left) (intern (format nil "~A-WAITS" (symbol-name (first left))) (unit-get unit :package)))

  (defun unit-left-ended (unit left pending)
    "the lock held, a window ended: what waited goes to that of the windows before"
    (flet ((v (stage &optional (what "")) (unit-left-var unit left stage what)))
      (ecase (second left)
        (:last `(dotimes (k ,(second (first (third left))))
                  (let ((value (aref ,(v 'own) k)))
                    (declare (type (unsigned-byte 8) value))
                    (unless (= value 0) (setf (aref ,(v 'done) k) value (aref ,(v 'own) k) 0 ,pending 1)))))
        (:each `(progn
                  (when (= ,(v 'own "-FULL") 1) (setq ,(v 'done "-FULL") 1 ,(v 'own "-FULL") 0 ,(v 'own "-N") 0 ,pending 1))
                  (when (> ,(v 'own "-N") 0)
                    (setq ,pending 1)
                    (when (= ,(v 'done "-FULL") 0)
                      (dotimes (k ,(v 'own "-N"))
                        (let ((line (aref ,(v 'own) k)) (n ,(v 'done "-N")))
                          (declare (type (unsigned-byte 32) line n))
                          (unless (and (> n 0) (= (aref ,(v 'done) (- n 1)) line))
                            (if (< n +unit-left-lines+)
                                (setf (aref ,(v 'done) n) line ,(v 'done "-N") (+ n 1))
                                (setq ,(v 'done "-FULL") 1))))))
                    (setq ,(v 'own "-N") 0))))
        (:once `(when (= ,(v 'own) 1) (setq ,(v 'done) 1 ,(v 'own) 0 ,pending 1))))))

  (defun unit-left-taken (unit left)
    "the lock held: what the windows left, to the main processor's copy"
    (flet ((v (stage &optional (what "")) (unit-left-var unit left stage what)))
      (ecase (second left)
        (:last `(dotimes (k ,(second (first (third left)))) (setf (aref ,(v 'taken) k) (aref ,(v 'done) k) (aref ,(v 'done) k) 0)))
        (:each `(progn
                  (setq ,(v 'taken "-FULL") ,(v 'done "-FULL") ,(v 'taken "-N") ,(v 'done "-N"))
                  (when (= ,(v 'done "-FULL") 0) (dotimes (k ,(v 'done "-N")) (setf (aref ,(v 'taken) k) (aref ,(v 'done) k))))
                  (setq ,(v 'done "-FULL") 0 ,(v 'done "-N") 0)))
        (:once `(setq ,(v 'taken) ,(v 'done) ,(v 'done) 0)))))

  (defun unit-stream-inline-form (body args submitted completed work-ns work-samples &optional (worked t))
    "inline non-threaded execution of one :STREAM item with low-overhead runtime self-timing"
    (let ((g-t0 (gensym "T0")) (g-sp (gensym "SP")))
      `(let ((,g-t0 0) (,g-sp 0))
         (declare (type (unsigned-byte 64) ,g-t0) (type (unsigned-byte 8) ,g-sp))
         (setq ,submitted (+ ,submitted 1) ,completed (+ ,completed 1))
         (when (or (< ,work-samples 8) (= (logand ,completed 63) 0))
           (setq ,g-sp 1 ,g-t0 (host-sched-usec)))
         (,body ,@args)
         (when (and (= ,g-sp 1) ,worked)
           (setq ,work-ns (sched-conc-observe-work ,work-ns ,g-t0 (host-sched-usec))
                 ,work-samples (+ ,work-samples 1)))
         nil)))

  (defun unit-left-done (unit left)
    "on the main processor's thread, no lock held: the FORMs of its copy"
    (flet ((v (&optional (what "")) (unit-left-var unit left 'taken what)))
      (ecase (second left)
        (:last `(dotimes (k ,(second (first (third left))))
                  (let ((value (aref ,(v) k)))
                    (declare (type (unsigned-byte 8) value))
                    (unless (= value 0)
                      (setf (aref ,(v) k) 0)
                      ,(unit-left-do left '(k value))))))
        (:each (destructuring-bind (bytes end) (rest (third left))
                 (let ((shift (- (integer-length bytes) 1)))
                   `(progn
                      (if (= ,(v "-FULL") 1)
                          (dotimes (k (ash ,end ,(- shift))) ,(unit-left-do left `((ash k ,shift))))
                          (dotimes (k ,(v "-N")) ,(unit-left-do left `((aref ,(v) k)))))
                      (setq ,(v "-N") 0 ,(v "-FULL") 0)))))
        (:once `(when (= ,(v) 1) (setq ,(v) 0) ,(unit-left-do left nil)))))))

(defmacro define-unit-slot-base (base)
  "Reserve sched unit slots 0..BASE-1 for machine-owned units before DEFUNIT-declared scheduled units."
  (unless (and (integerp base) (<= 0 base) (< base unit-max))
    (error "define-unit-slot-base: ~S is outside 0..~D" base (- unit-max 1)))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *unit-slot-base* ,base)))

(defmacro define-unit-windows (name)
  "see the header"
  (unless (and (eq (unit-kind name) :isa) (unit-get name :span))
    (error "define-unit-windows: unit ~A is not a windowed :isa unit" name))
  (flet ((s (fmt) (unit-symbol name fmt)))
    (let* ((u8 '(unsigned-byte 8)) (u32 '(unsigned-byte 32)) (u64 '(unsigned-byte 64))
           (times `(make-array ,+unit-lag+ :element-type '(unsigned-byte 64) :initial-element 0))
           (window (s "+~A-WINDOW+")) (thread (s "*~A-THREAD*")) (given (s "*~A-GIVEN*")) (edge (s "*~A-EDGE*"))
           (threaded (unit-threaded-form name)) (defer (unit-defer-form name))
           (vars `((,thread ,u8 0) (,(s "*~A-TURNS*") ,u8 0) (,(s "*~A-IN-FLIGHT*") ,u8 0) (,(s "*~A-WINDOWS*") ,u64 0)
                   ;; runtime self-timing EWMA (ns, 0 = unmeasured) and sampling state
                   (,(s "*~A-WORK-NS*") ,u64 0) (,(s "*~A-WORK-SAMPLES*") ,u64 0)
                   ,@(when threaded
                       `((,(s "*~A-WORK-TICK*") ,u32 0) (,(s "*~A-WORK-SAMPLE-P*") ,u8 0) (,(s "*~A-WORK-LAST-NS*") ,u64 0)))
                   ;; the time up to which the unit was given its windows, and the one it runs: from when, and how much
                   (,edge ,u64 ,window) (,given ,u64 0) (,(s "*~A-FROM*") ,u64 0) (,(s "*~A-QUOTA*") ,u64 0)
                   ;; the machinery's lock guards these: active turn, per-thread inline flags, waiting callers, serialized :leaves take (host-sched-self + 1), pending leaves, queued windows
                   (,(s "*~A-BUSY*") ,u8 0)
                   (,(s "*~A-INLINE*") (simple-array ,u8 (,(+ thread-max 1 unit-max))) (make-array ,(+ thread-max 1 unit-max) :element-type '(unsigned-byte 8) :initial-element 0))
                   (,(s "*~A-WAITERS*") ,u32 0)
                   (,(s "*~A-WAIT-MASK*") (simple-array ,u64 (6)) (make-array 6 :element-type '(unsigned-byte 64) :initial-element 0))
                   (,(s "*~A-TAKING*") ,u32 0) (,(s "*~A-PENDING*") ,u8 0)
                   (,(s "*~A-Q-HEAD*") ,u8 0) (,(s "*~A-Q-TAIL*") ,u8 0) (,(s "*~A-Q-COUNT*") ,u8 0)
                   (,(s "*~A-Q-FROM*") (simple-array ,u64 (,+unit-lag+)) ,times) (,(s "*~A-Q-QUOTA*") (simple-array ,u64 (,+unit-lag+)) ,times)
                   ,@(unit-left-vars name))))
      `(progn
         (defconstant ,window ,(unit-get name :window))
         (declaim ,@(loop for (var type) in vars collect `(type ,type ,var)))
         ,@(loop for (var nil value) in vars collect `(defparameter ,var ,value))
         (define-run-variables ,@(mapcar #'first vars))
         (defun ,(s "~A-WINDOWS-RESET") ()
           ,@(when threaded `((sched-lock-enter +sched-lc-unit-sync+)))
           ,@(loop for (var type value) in vars
                   unless (member var (list thread (s "*~A-TURNS*") (s "*~A-WINDOWS*")))
                     collect (if (eq (first type) 'simple-array) `(dotimes (k ,(first (third type))) (setf (aref ,var k) 0)) `(setq ,var ,value)))
           ,@(when threaded `((sched-lock-leave)))
           nil)
         (defmacro ,(s "~A-THREADED-P") () ',threaded)
         (defmacro ,(s "~A-WINDOWED-P") () '(/= ,thread 0))
         (defmacro ,(s "~A-SIDE-P") () ',defer)
         (defmacro ,(s "~A-NOW") () ',(if defer `(if ,defer ,(s "*~A-FROM*") ,(unit-get name :clock)) (unit-get name :clock)))
         (defmacro ,(s "~A-FROM-NOW") () '(setq ,given ,(unit-get name :clock) ,edge (+ ,(unit-get name :clock) ,window)))
         (defmacro ,(s "~A-THREAD-REST") () ',(and threaded `(when ,threaded (,(s "~A-WAIT")))))
         (defmacro ,(s "~A-SYNC") () '(when (/= ,thread 0) (if ,threaded (,(s "~A-WAIT")) (,(s "~A-TURN")))))
         (defmacro ,(s "~A-AT-EDGE") () '(if ,threaded (,(s "~A-EDGE")) (,(s "~A-TURN"))))
         (defmacro ,(s "~A-CAUGHT-UP") () '(when (/= ,thread 0) (if ,threaded (progn (,(s "~A-EDGE")) (,(s "~A-WAIT"))) (,(s "~A-TURN")))))
         ,@(loop for left in (unit-get name :leaves)
                 for args = (unit-left-args left)
                 for given = (subseq '(one two) 0 (length args))
                 collect `(defun ,(unit-left-function name left) ,(mapcar #'first args)
                            (declare ,@(loop for (arg type) in args collect `(type ,type ,arg)))
                            ,@(unit-left-stage name left)
                            nil)
                 collect `(defmacro ,(first left) ,given
                            (unit-left-call ',name ',(first left) (list ,@given))))))))

(defmacro define-unit-stream (name)
  "declare state and macros for a :STREAM unit NAME (DEFUNIT :body ...), in its package"
  (unless (eq (unit-kind name) :stream)
    (error "define-unit-stream: unit ~A is not a :stream unit" name))
  (flet ((s (fmt) (unit-symbol name fmt)))
    (let* ((u8 '(unsigned-byte 8)) (u32 '(unsigned-byte 32)) (u64 '(unsigned-byte 64))
           (cap (unit-get name :items))
           (batch (unit-get name :batch))
           (arity (unit-get name :arity))
           (body (unit-get name :body))
           (threaded (unit-threaded-form name))
           (defer (unit-defer-form name))
           (thread (s "*~A-THREAD*")) (flying (s "*~A-IN-FLIGHT*")) (taking (s "*~A-TAKING*")) (busy (s "*~A-BUSY*"))
           (submitted (s "*~A-SUBMITTED*")) (completed (s "*~A-COMPLETED*")) (syncs (s "*~A-SYNCS*"))
           (worked (unit-get name :worked))
           (work-ns-var (s "*~A-WORK-NS*")) (work-samples (s "*~A-WORK-SAMPLES*"))
           (enqueues (s "*~A-ENQUEUES*")) (pn (s "*~A-P-N*"))
           (params (loop for k below arity collect (intern (format nil "A~D" k) (unit-get name :package))))
           (q-arrs (when threaded
                     (loop for k below arity
                           collect `(,(s (format nil "*~~A-Q-A~D*" k)) (simple-array ,u64 (,cap))
                                     (make-array ,cap :element-type '(unsigned-byte 64) :initial-element 0)))))
           (b-arrs (when threaded
                     (loop for k below arity
                           collect `(,(s (format nil "*~~A-B-A~D*" k)) (simple-array ,u64 (,batch))
                                     (make-array ,batch :element-type '(unsigned-byte 64) :initial-element 0)))))
           (p-arrs (when threaded
                     (loop for k below arity
                           collect `(,(s (format nil "*~~A-P-A~D*" k)) (simple-array ,u64 (,batch))
                                     (make-array ,batch :element-type '(unsigned-byte 64) :initial-element 0)))))
           (vars `((,thread ,u8 0) (,flying ,u8 0) (,submitted ,u64 0) (,completed ,u64 0) (,syncs ,u64 0) (,enqueues ,u64 0)
                   (,work-ns-var ,u64 0) (,work-samples ,u64 0)
                   ,@(when threaded
                       `((,busy ,u8 0)
                         (,(s "*~A-WORK-TICK*") ,u32 0) (,(s "*~A-WORK-SAMPLE-P*") ,u8 0) (,(s "*~A-WORK-LAST-NS*") ,u64 0)
                         (,(s "*~A-INLINE*") (simple-array ,u8 (,(+ thread-max 1 unit-max))) (make-array ,(+ thread-max 1 unit-max) :element-type '(unsigned-byte 8) :initial-element 0))
                         (,(s "*~A-WAITERS*") ,u32 0)
                         (,(s "*~A-WAIT-MASK*") (simple-array ,u64 (6)) (make-array 6 :element-type '(unsigned-byte 64) :initial-element 0))
                         (,taking ,u32 0)
                         (,(s "*~A-PENDING*") ,u8 0)
                         (,(s "*~A-Q-HEAD*") ,u32 0) (,(s "*~A-Q-TAIL*") ,u32 0) (,(s "*~A-Q-COUNT*") ,u32 0)
                         (,(s "*~A-B-N*") ,u32 0) (,pn ,u32 0)
                         ,@q-arrs ,@b-arrs ,@p-arrs
                         ,@(unit-left-vars name))))))
      `(progn
         (defconstant ,(s "+~A-ITEMS+") ,cap)
         (defconstant ,(s "+~A-BATCH+") ,batch)
         (declaim ,@(loop for (var type) in vars collect `(type ,type ,var)))
         ,@(loop for (var nil value) in vars collect `(defparameter ,var ,value))
         (define-run-variables ,@(mapcar #'first vars))
         (defun ,(s "~A-STREAM-RESET") ()
           "the machine's reset, after NAME-SYNC"
           ,@(when threaded `((sched-lock-enter +sched-lc-unit-sync+)))
           ,@(loop for (var type value) in vars
                   unless (eq var thread)
                     collect (if (eq (first type) 'simple-array)
                                 `(dotimes (k ,(first (third type))) (setf (aref ,var k) 0))
                                 `(setq ,var ,value)))
           ,@(when threaded `((sched-lock-leave)))
           nil)
         (defmacro ,(s "~A-THREADED-P") () ',threaded)
         (defmacro ,(s "~A-SIDE-P") () ',defer)
         (defmacro ,(s "~A-THREAD-REST") () ',(and threaded `(when (or ,threaded (/= ,flying 0) (/= ,busy 0)) (,(s "~A-WAIT")))))
         (defmacro ,(s "~A-SYNC") () ',(and threaded `(when (or ,threaded (/= ,flying 0) (/= ,busy 0)) (,(s "~A-WAIT")))))
         (defmacro ,(s "~A-THREAD-REST-LOCKED") ()
           ',(and threaded `(when (and (sched-host-mode-p) (or ,threaded (/= ,flying 0) (/= ,busy 0))) (,(s "~A-WAIT-LOCKED")))))
         (defmacro ,(s "~A-SYNC-LOCKED") ()
           ',(and threaded `(when (and (sched-host-mode-p) (or ,threaded (/= ,flying 0) (/= ,busy 0))) (,(s "~A-WAIT-LOCKED")))))
         (defmacro ,(s "~A-PUSH") ,params
           ,(if threaded
                `(list 'if ',threaded
                       (list ',(s "~A-ENQUEUE") ,@params)
                       (unit-stream-inline-form ',body (list ,@params) ',submitted ',completed ',work-ns-var ',work-samples ',worked))
                `(list 'progn
                       (list 'setq ',submitted (list '+ ',submitted 1) ',completed (list '+ ',completed 1))
                       (list ',body ,@params)
                       nil)))
         (defmacro ,(s "~A-FLUSH") ()
           ',(and threaded `(when (> ,pn 0) (,(s "~A-ENQUEUE-BATCH")))))
         (defmacro ,(s "~A-STAGE") ,params
           ,(if threaded
                `(let ((tmps (list ,@(loop for k below arity collect `(gensym ,(format nil "S~D-" k)))))
                       (idx (gensym "IDX-")))
                   (list 'if ',threaded
                         (list 'let (mapcar #'list tmps (list ,@params))
                               (list 'declare (cons 'type (cons '(unsigned-byte 64) tmps)))
                               (list 'let (list (list idx ',pn))
                                     (list 'declare (list 'type '(unsigned-byte 32) idx))
                                     ,@(loop for k below arity
                                             collect `(list 'setf (list 'aref ',(s (format nil "*~~A-P-A~D*" k)) idx) (nth ,k tmps)))
                                     (list 'setq ',pn (list '+ idx 1))
                                     (list 'when (list '>= ',pn ,batch)
                                           (list ',(s "~A-ENQUEUE-BATCH"))))
                               nil)
                         (list 'progn
                               (list 'setq ',submitted (list '+ ',submitted 1) ',completed (list '+ ',completed 1))
                               (list ',body ,@params)
                               nil)))
                `(list 'progn
                       (list 'setq ',submitted (list '+ ',submitted 1) ',completed (list '+ ',completed 1))
                       (list ',body ,@params)
                       nil)))
         (defmacro ,(s "~A-PUSH-LOCKED") ,params
           ,(if threaded
                `(list 'cond
                       (list ',threaded
                             (list ',(s "~A-ENQUEUE-LOCKED") ,@params))
                       (list '(sched-host-mode-p)
                             (list ',(s "~A-INLINE-LOCKED") ,@params))
                       (list 't
                             (unit-stream-inline-form ',body (list ,@params) ',submitted ',completed ',work-ns-var ',work-samples ',worked)))
                `(list 'progn
                       (list 'setq ',submitted (list '+ ',submitted 1) ',completed (list '+ ',completed 1))
                       (list ',body ,@params)
                       nil)))
         ,@(loop for left in (unit-get name :leaves)
                 for args = (unit-left-args left)
                 for given = (subseq '(one two) 0 (length args))
                 append (if threaded
                            `((defun ,(unit-left-function name left) ,(mapcar #'first args)
                                (declare ,@(loop for (arg type) in args collect `(type ,type ,arg)))
                                ,@(unit-left-stage name left)
                                nil)
                              (defmacro ,(first left) ,given
                                (unit-left-call ',name ',(first left) (list ,@given))))
                            `((defmacro ,(first left) ,given
                                (unit-left-call ',name ',(first left) (list ,@given))))))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun unit-left-call (unit name values)
    "(NAME VALUES) as it is written: at once, or staged on UNIT's worker thread / inline drain"
    (let ((left (assoc name (unit-get unit :leaves))) (defer (unit-defer-form unit)))
      (if defer
          `(if ,defer (,(unit-left-function unit left) ,@values) ,(unit-left-do left values))
          (unit-left-do left values))))

  (defun unit-window-functions (name)
    "the main processor's side for a windowed ISA unit"
    (flet ((s (fmt) (unit-symbol name fmt)))
      (let* ((clock (unit-get name :clock)) (idle (unit-get name :idle)) (leaves (unit-get name :leaves)) (window (s "+~A-WINDOW+"))
            (thread (s "*~A-THREAD*")) (turns (s "*~A-TURNS*")) (flying (s "*~A-IN-FLIGHT*")) (windows (s "*~A-WINDOWS*")) (edge (s "*~A-EDGE*")) (given (s "*~A-GIVEN*"))
            (busy (s "*~A-BUSY*")) (inline (s "*~A-INLINE*"))
            (waiters (s "*~A-WAITERS*")) (wmask (s "*~A-WAIT-MASK*")) (taking (s "*~A-TAKING*")) (pending (s "*~A-PENDING*"))
            (head (s "*~A-Q-HEAD*")) (tail (s "*~A-Q-TAIL*")) (count (s "*~A-Q-COUNT*")) (q-from (s "*~A-Q-FROM*")) (q-quota (s "*~A-Q-QUOTA*"))
            (ufrom (s "*~A-FROM*")) (uquota (s "*~A-QUOTA*"))
            (defer (unit-defer-form name))
            (active-w (unit-worker-active-form thread))
            (ntasks (+ 1 (length (units-scheduled))))
            (work-ns-hint (or (unit-get name :work-ns) 0))
            (work-ns-var (s "*~A-WORK-NS*"))
            (work-samples (s "*~A-WORK-SAMPLES*"))
            (switches (or (unit-get name :switches) 1))
            (uid (unit-number name)))
        `((defun ,(s "~A-DRAIN-LOCKED") ()
            "the lock held: what the windows that ended left, to the main processor's copy -> 1 if any"
            (if (= ,pending 0)
                0
                (progn ,@(loop for l in leaves collect (unit-left-taken name l)) (setq ,pending 0) 1)))
          (defun ,(s "~A-TAKE") () ,@(loop for l in leaves collect (unit-left-done name l)) nil)
          (defun ,(s "~A-DRAIN-INLINE-LOCKED") ()
            "the lock held, worker parked (stopped or world-stopped): wait for any active turn to end,
             then drain queued windows inline with *NAME-BUSY*=1 and *NAME-INLINE*[tid]=1 so :LEAVES stage
             into *DONE* in FIFO order without overflowing the ring or racing with a woken worker"
            (let ((tid (host-sched-self)))
              (declare (type (unsigned-byte 32) tid))
              ,(unit-wait-form uid waiters wmask `(or (/= ,busy 0) (/= (aref *unit-running* ,uid) 0)) taking)
              (loop while (and (> ,count 0) (not ,active-w)) do
                (if (or (/= ,busy 0) (/= (aref *unit-running* ,uid) 0))
                    ,(unit-wait-form uid waiters wmask `(or (/= ,busy 0) (/= (aref *unit-running* ,uid) 0)) taking)
                    (progn
                      (let ((f (aref ,q-from ,head))
                            (q (aref ,q-quota ,head))
                            (sp (if (or (< ,work-samples 8) (= (logand ,windows 15) 0)) 1 0))
                            (t0 0) (t1 0))
                        (declare (type (unsigned-byte 64) f q t0 t1) (type (unsigned-byte 8) sp))
                        (setq ,head (logand (+ ,head 1) (- +unit-lag+ 1))
                              ,count (- ,count 1)
                              ,ufrom f
                              ,uquota q
                              ,busy 1)
                        (setf (aref ,inline tid) 1)
                        (sched-lock-leave)
                        (when (= sp 1) (setq t0 (host-sched-usec)))
                        (,(unit-get name :span) (wrap 32 q))
                        (when (= sp 1) (setq t1 (host-sched-usec)))
                        (sched-lock-enter +sched-lc-unit-sync+)
                        (when (= sp 1)
                          (setq ,work-ns-var (sched-conc-observe-work ,work-ns-var t0 t1)
                                ,work-samples (+ ,work-samples 1)))
                        (setf (aref ,inline tid) 0)
                        ,@(loop for l in leaves collect (unit-left-ended name l pending))
                        (setq ,windows (+ ,windows 1)
                              ,busy 0)
                        (when (> ,waiters 0) (sched-wmask-wake-all ,wmask)))
                      ,(unit-wait-form uid waiters wmask `(or (/= ,busy 0) (/= (aref *unit-running* ,uid) 0)) taking))))
              (when (and (> ,count 0) ,active-w) (sched-unit-wake ,uid)))
            nil)
          (defun ,(s "~A-WAIT") ()
            "the main processor's thread: all windows end, and what they left is done (no-op from the unit's own thread)"
            (when ,(if defer `(not ,defer) t)
              (let ((has 0) (me (+ (host-sched-self) 1)))
                (declare (type (unsigned-byte 8) has) (type (unsigned-byte 32) me))
                (sched-lock-enter +sched-lc-unit-sync+)
                (if (and (= ,flying 0) (= ,taking 0))
                    (sched-lock-leave)
                    (progn
                      (loop while (or (> ,count 0) (/= ,busy 0) (/= (aref *unit-running* ,uid) 0)
                                      (and (/= ,taking 0) (/= ,taking me))) do
                        (if ,active-w
                            ,(unit-wait-form uid waiters wmask
                               `(or (and ,active-w (or (> ,count 0) (/= ,busy 0) (/= (aref *unit-running* ,uid) 0)))
                                    (and (/= ,taking 0) (/= ,taking me)))
                               taking)
                            (progn
                              (when (or (> ,count 0) (/= ,busy 0) (/= (aref *unit-running* ,uid) 0))
                                (,(s "~A-DRAIN-INLINE-LOCKED")))
                              (when (and (/= ,taking 0) (/= ,taking me))
                                ,(unit-wait-form uid waiters wmask `(and (/= ,taking 0) (/= ,taking me)) taking)))))
                      (if (= ,taking me)
                          (sched-lock-leave)
                          (progn
                            (setq has (,(s "~A-DRAIN-LOCKED")))
                            (if (= has 1)
                                (progn
                                  (setq ,taking me)
                                  (loop while (= has 1) do
                                    (sched-lock-leave)
                                    (,(s "~A-TAKE"))
                                    (sched-lock-enter +sched-lc-unit-sync+)
                                    (setq has (,(s "~A-DRAIN-LOCKED"))))
                                  (setq ,taking 0)
                                  (when (and (= ,count 0) (= ,busy 0) (= (aref *unit-running* ,uid) 0) (= ,pending 0))
                                    (setq ,flying 0))
                                  (when (> ,waiters 0) (sched-wmask-wake-all ,wmask))
                                  (sched-lock-leave))
                                (progn
                                  (when (and (= ,count 0) (= ,busy 0) (= (aref *unit-running* ,uid) 0) (= ,pending 0))
                                    (setq ,flying 0))
                                  (sched-lock-leave)))))))))
            nil)
          (defun ,(s "~A-EDGE") ()
            "the main processor's time reached an edge: what the windows that ended left, and the next one"
            (let* ((from ,given) (now ,clock) (has 0) (active (if (or (= now from) ,idle) 0 1)) (me (+ (host-sched-self) 1)))
              (declare (type (unsigned-byte 64) from now) (type (unsigned-byte 8) has active) (type (unsigned-byte 32) me))
              (setq ,given now ,edge (+ now ,window))
              (sched-lock-enter +sched-lc-unit-sync+)
              (if (and (= active 0) (= ,flying 0) (= ,taking 0))
                  (sched-lock-leave)
                  (progn
                    (loop while (or (and (= active 1) (>= ,count +unit-lag+))
                                    (and (/= ,pending 0) (/= ,taking 0) (/= ,taking me))) do
                      (if ,active-w
                          ,(unit-wait-form uid waiters wmask
                             `(or (and (= active 1) ,active-w (>= ,count +unit-lag+))
                                  (and (/= ,pending 0) (/= ,taking 0) (/= ,taking me)))
                             taking)
                          (progn
                            (when (and (= active 1) (>= ,count +unit-lag+))
                              (,(s "~A-DRAIN-INLINE-LOCKED")))
                            (when (and (/= ,pending 0) (/= ,taking 0) (/= ,taking me))
                              ,(unit-wait-form uid waiters wmask `(and (/= ,pending 0) (/= ,taking 0) (/= ,taking me)) taking)))))
                    (when (= ,taking 0)
                      (setq has (,(s "~A-DRAIN-LOCKED")))
                      (when (= has 1) (setq ,taking me)))
                    (if (= active 1)
                        (let ((quota (- now from)) (last (logand (+ ,tail (- +unit-lag+ 1)) (- +unit-lag+ 1))))
                          (declare (type (unsigned-byte 64) quota) (type (unsigned-byte 8) last))
                          ;; the last one, when it waits behind another, grows
                          (if (and (>= ,count 2) (<= (+ (aref ,q-quota last) quota) (* +unit-joined+ ,window)))
                              (setf (aref ,q-quota last) (+ (aref ,q-quota last) quota))
                              (progn
                                (setf (aref ,q-from ,tail) from (aref ,q-quota ,tail) quota)
                                (setq ,tail (logand (+ ,tail 1) (- +unit-lag+ 1)) ,count (+ ,count 1))
                                (when (and (= ,count 1) ,active-w) (sched-unit-wake ,uid))))
                          (setq ,flying 1))
                        (when (and (= ,count 0) (= ,busy 0) (= (aref *unit-running* ,uid) 0) (= ,pending 0) (= ,taking 0))
                          (setq ,flying 0)))
                    (if (= has 1)
                        (progn
                          (loop while (= has 1) do
                            (sched-lock-leave)
                            (,(s "~A-TAKE"))
                            (sched-lock-enter +sched-lc-unit-sync+)
                            (setq has (,(s "~A-DRAIN-LOCKED"))))
                          (setq ,taking 0)
                          (when (and (= ,count 0) (= ,busy 0) (= (aref *unit-running* ,uid) 0) (= ,pending 0))
                            (setq ,flying 0))
                          (when (> ,waiters 0) (sched-wmask-wake-all ,wmask))
                          (sched-lock-leave))
                        (sched-lock-leave)))))
            nil)
          (defun ,(s "~A-TURN") ()
            "the unit's turn on the main processor's thread: the time since its last one. None when it has had that: an event runs
             with :CLOCK at its deadline, which both may have passed"
            (let ((from ,given) (now ,clock))
              (declare (type (unsigned-byte 64) from now))
              (when (> now from)
                (setq ,given now ,edge (+ now ,window))
                (unless ,idle
                  (setq ,windows (+ ,windows 1))
                  ,(if (unit-threaded-form name)
                       `(let ((sp (if (or (< ,work-samples 8) (= (logand ,windows 15) 0)) 1 0))
                              (t0 0))
                          (declare (type (unsigned-byte 8) sp) (type (unsigned-byte 64) t0))
                          (when (= sp 1) (setq t0 (host-sched-usec)))
                          (,(unit-get name :span) (wrap 32 (- now from)))
                          (when (= sp 1)
                            (setq ,work-ns-var (sched-conc-observe-work ,work-ns-var t0 (host-sched-usec))
                                  ,work-samples (+ ,work-samples 1))))
                       `(,(unit-get name :span) (wrap 32 (- now from)))))))
            nil)
          (defun ,(s "~A-THREAD-START") ()
            "select execution mode via CORE:CONCPLAN and assign/start a worker thread when threaded wins"
            (setq ,thread (if (= ,turns 1) 2 0) ,given ,clock ,edge (+ ,clock ,window))
            ,@(when (unit-threaded-form name)
                `((let ((want (if (and (= (sched-conc-unit-want-thread-p ,ntasks
                                            (if (> ,work-ns-var 0) ,work-ns-var ,work-ns-hint)
                                            ,switches 0) 1)
                                       (>= (sched-conc-unit-worker-budget) 1)
                                       ,(unit-get name :apart))
                                  1 0)))
                    (declare (type (unsigned-byte 8) want))
                    (sched-lock-enter +sched-lc-unit-sync+)
                    (if (= want 1)
                        (let ((w (sched-unit-assign-worker ,uid ,*unit-slot-base*)))
                          (declare (type (unsigned-byte 32) w))
                          (setq *sched-stop* sched-stop-running)
                          (if (= (aref *unit-host* w) 1)
                              (progn
                                (sched-lock-signal (unit-who w))
                                (setq ,thread 1)
                                (sched-lock-leave))
                              (progn
                                (setf (aref *unit-host* w) 1)
                                (sched-lock-leave)
                                (let ((rc (host-sched-start (unit-who w))))
                                  (declare (type (signed-byte 32) rc))
                                  (sched-lock-enter +sched-lc-unit-sync+)
                                  (if (>= rc 0)
                                      (setq ,thread 1)
                                      (progn
                                        (setf (aref *unit-host* w) 0)
                                        (sched-unit-clear-worker ,uid)
                                        (setq ,thread 2)))
                                  (sched-lock-leave)))))
                        (progn
                          (sched-unit-clear-worker ,uid)
                          (sched-lock-leave)))
                    (when (and (= want 1) (= ,thread 2))
                      (lib:say 0 ,(format nil "~(~A~): the host started no thread for it: it takes turns with the main processor" name))))))
            nil)))))

  (defun unit-stream-functions (name)
    "the main processor's side for a :STREAM unit"
    (flet ((s (fmt) (unit-symbol name fmt)))
      (let* ((threaded (unit-threaded-form name))
             (cap (unit-get name :items))
             (arity (unit-get name :arity))
             (body (unit-get name :body))
             (batch-body (unit-get name :batch-body))
             (leaves (unit-get name :leaves))
             (thread (s "*~A-THREAD*")) (flying (s "*~A-IN-FLIGHT*"))
             (submitted (s "*~A-SUBMITTED*")) (completed (s "*~A-COMPLETED*")) (syncs (s "*~A-SYNCS*"))
             (enqueues (s "*~A-ENQUEUES*")) (pn (s "*~A-P-N*"))
             (busy (s "*~A-BUSY*")) (inline (s "*~A-INLINE*"))
             (waiters (s "*~A-WAITERS*")) (wmask (s "*~A-WAIT-MASK*")) (taking (s "*~A-TAKING*"))
             (pending (s "*~A-PENDING*"))
             (head (s "*~A-Q-HEAD*")) (tail (s "*~A-Q-TAIL*")) (count (s "*~A-Q-COUNT*"))
             (defer (unit-defer-form name))
             (active-w (unit-worker-active-form thread))
             (params (loop for k below arity collect (intern (format nil "A~D" k) (unit-get name :package))))
             (ntasks (+ 1 (length (units-scheduled))))
             (work-ns-hint (or (unit-get name :work-ns) 0))
             (worked (unit-get name :worked))
             (work-ns-var (s "*~A-WORK-NS*"))
             (work-samples (s "*~A-WORK-SAMPLES*"))
             (switches (or (unit-get name :switches) 1))
             (uid (unit-number name)))
        (if (not threaded)
            `((defun ,(s "~A-THREAD-START") ()
                (setq ,thread 0)
                nil)
              (defun ,(s "~A-THREAD-ARM") ()
                (setq ,thread 0)
                nil))
            `((defun ,(s "~A-DRAIN-LOCKED") ()
                "the lock held: move pending :LEAVES from worker to main processor copy -> 1 if any"
                (if (= ,pending 0)
                    0
                    (progn ,@(loop for l in leaves collect (unit-left-taken name l)) (setq ,pending 0) 1)))
              (defun ,(s "~A-TAKE") () ,@(loop for l in leaves collect (unit-left-done name l)) nil)
              (defun ,(s "~A-DRAIN-INLINE-LOCKED") (locked-caller)
                "the lock held, worker parked (stopped or world-stopped): wait for any active turn to end,
                 then drain queued items inline under *NAME-BUSY*=1 and *NAME-INLINE*[tid]=1 so :LEAVES stage
                 into *DONE* in strict FIFO order after any prior worker :LEAVES. LOCKED-CALLER=1 marks callers
                 that entered holding sched_lock (not counted in *SCHED-UNLOCKED*)."
                (declare (type (unsigned-byte 8) locked-caller))
                (let ((tid (host-sched-self)))
                  (declare (type (unsigned-byte 32) tid))
                  ,(unit-wait-form uid waiters wmask `(or (/= ,busy 0) (/= (aref *unit-running* ,uid) 0)) taking 'locked-caller)
                  (loop while (and (> ,count 0) (not ,active-w)
                                   (not (and (= *sched-world-stop* 1)
                                             (/= *sched-world-who* tid)
                                             (/= ,taking (+ tid 1))))) do
                    (if (or (/= ,busy 0) (/= (aref *unit-running* ,uid) 0))
                        ,(unit-wait-form uid waiters wmask `(or (/= ,busy 0) (/= (aref *unit-running* ,uid) 0)) taking 'locked-caller)
                        (progn
                          (let ,(loop for p in params for k from 0
                                      collect `(,p (aref ,(s (format nil "*~~A-Q-A~D*" k)) ,head)))
                            (declare ,@(loop for p in params collect `(type (unsigned-byte 64) ,p)))
                            (let ((track-u (if (and (/= locked-caller 0)
                                                    (= *sched-world-stop* 0)
                                                    (/= ,taking (+ tid 1)))
                                               1 0))
                                  (sp (if (or (< ,work-samples 8) (= (logand ,completed 63) 0)) 1 0))
                                  (t0 0) (t1 0))
                              (declare (type (unsigned-byte 8) track-u sp) (type (unsigned-byte 64) t0 t1))
                              (setq ,head (logand (+ ,head 1) ,(- cap 1))
                                    ,count (- ,count 1)
                                    ,busy 1)
                              (setf (aref ,inline tid) 1)
                              (when (= track-u 1)
                                (setq *sched-unlocked* (+ *sched-unlocked* 1))
                                (when (= tid thread-max)
                                  (setq *sched-main-unlocked* (+ *sched-main-unlocked* 1))))
                              (sched-lock-leave)
                              (when (= sp 1) (setq t0 (host-sched-usec)))
                              (,body ,@params)
                              (when (= sp 1) (setq t1 (host-sched-usec)))
                              (sched-lock-enter +sched-lc-unit-sync+)
                              (when (and (= sp 1) ,worked)
                                (setq ,work-ns-var (sched-conc-observe-work ,work-ns-var t0 t1)
                                      ,work-samples (+ ,work-samples 1)))
                              (when (= track-u 1)
                                (when (= tid thread-max)
                                  (setq *sched-main-unlocked* (- *sched-main-unlocked* 1)))
                                (sched-host-relocked))
                              (setf (aref ,inline tid) 0)
                              ,@(loop for l in leaves collect (unit-left-ended name l pending))
                              (setq ,completed (+ ,completed 1)
                                    ,busy 0)
                              (when (> ,waiters 0) (sched-wmask-wake-all ,wmask))))
                          ,(unit-wait-form uid waiters wmask `(or (/= ,busy 0) (/= (aref *unit-running* ,uid) 0)) taking 'locked-caller))))
                  (when (and (> ,count 0) ,active-w)
                    (sched-unit-wake ,uid)
                    (when (and (= ,busy 0) (= (aref *unit-host* (aref *unit-worker* ,uid)) 0))
                      (setq ,thread 0)
                      (sched-unit-clear-worker ,uid)
                      (when (> ,waiters 0) (sched-wmask-wake-all ,wmask)))))
                nil)
              ,@(loop for locked-p in '(nil t)
                      for fn-name = (if locked-p (s "~A-WAIT-LOCKED") (s "~A-WAIT"))
                      for doc = (if locked-p
                                    "sched_lock held on entry and exit: drain all queued and in-flight stream items and apply any deferred :LEAVES unlocked on the caller thread, preserving *THR-CURRENT*."
                                    "sched_lock not held: drain all queued and in-flight stream items and apply any deferred :LEAVES on the caller thread (no-op if called re-entrantly from the unit's own worker thread or inline body).")
                      collect
                        `(defun ,fn-name ()
                           ,doc
                           (unless (or ,defer (= (aref ,inline (host-sched-self)) 1))
                             ,@(unless locked-p `((when (> ,pn 0) (,(s "~A-ENQUEUE-BATCH")))))
                             (let ((has 0)
                                   (tid (host-sched-self))
                                   (me (+ (host-sched-self) 1))
                                   ,@(when locked-p `((saved-cur *thr-current*))))
                               (declare (type (unsigned-byte 8) has)
                                        (type (unsigned-byte 32) tid me ,@(when locked-p '(saved-cur))))
                               ,@(unless locked-p `((sched-lock-enter +sched-lc-unit-sync+)))
                               (if (and (= ,flying 0) (= ,taking 0) (= ,busy 0))
                                   ,(if locked-p 'nil '(sched-lock-leave))
                                   (progn
                                     (loop while (or (> ,count 0) (/= ,busy 0) (/= (aref *unit-running* ,uid) 0)
                                                     (and (/= ,taking 0) (/= ,taking me))
                                                     (and (= *sched-world-stop* 1) (/= *sched-world-who* tid) (/= ,taking me))) do
                                       (cond
                                         ((and (= *sched-world-stop* 1) (/= *sched-world-who* tid) (/= ,taking me))
                                          ,(unit-wait-form uid waiters wmask
                                             `(and (= *sched-world-stop* 1) (/= *sched-world-who* tid))
                                             taking (if locked-p t nil)))
                                         (,active-w
                                          (when (and (> ,count 0) (= ,busy 0) (= (aref *unit-host* (aref *unit-worker* ,uid)) 0))
                                            (sched-unit-wake ,uid)
                                            (when (= (aref *unit-host* (aref *unit-worker* ,uid)) 0)
                                              (setq ,thread 0)
                                              (sched-unit-clear-worker ,uid)
                                              (when (> ,waiters 0) (sched-wmask-wake-all ,wmask))))
                                          (when ,active-w
                                            ,(unit-wait-form uid waiters wmask
                                               `(or (and ,active-w (or (> ,count 0) (/= ,busy 0) (/= (aref *unit-running* ,uid) 0)))
                                                    (and (/= ,taking 0) (/= ,taking me)))
                                               taking (if locked-p t nil))))
                                         (t
                                          (when (or (> ,count 0) (/= ,busy 0) (/= (aref *unit-running* ,uid) 0))
                                            (,(s "~A-DRAIN-INLINE-LOCKED") ,(if locked-p 1 0)))
                                          (when (and (/= ,taking 0) (/= ,taking me))
                                            ,(unit-wait-form uid waiters wmask `(and (/= ,taking 0) (/= ,taking me))
                                                             taking (if locked-p t nil))))))
                                     (when ,threaded
                                       (setq ,syncs (+ ,syncs 1)))
                                     (if (= ,taking me)
                                         ,(if locked-p
                                              '(progn (setq *thr-current* saved-cur) nil)
                                              '(sched-lock-leave))
                                         (progn
                                           (setq has (,(s "~A-DRAIN-LOCKED")))
                                           (if (= has 1)
                                               ,(if locked-p
                                                    `(let ((track-u (if (= *sched-world-stop* 0) 1 0)))
                                                       (declare (type (unsigned-byte 8) track-u))
                                                       (setq ,taking me)
                                                       (when (= track-u 1)
                                                         (setq *sched-unlocked* (+ *sched-unlocked* 1))
                                                         (when (= tid thread-max)
                                                           (setq *sched-main-unlocked* (+ *sched-main-unlocked* 1))))
                                                       (loop while (= has 1) do
                                                         (sched-lock-leave)
                                                         (,(s "~A-TAKE"))
                                                         (sched-lock-enter +sched-lc-unit-sync+)
                                                         (setq has (,(s "~A-DRAIN-LOCKED"))))
                                                       (setq ,taking 0)
                                                       (when (and (= ,count 0) (= ,busy 0) (= (aref *unit-running* ,uid) 0) (= ,pending 0))
                                                         (setq ,flying 0))
                                                       (when (> ,waiters 0) (sched-wmask-wake-all ,wmask))
                                                       (when (= track-u 1)
                                                         (when (= tid thread-max)
                                                           (setq *sched-main-unlocked* (- *sched-main-unlocked* 1)))
                                                         (sched-host-relocked))
                                                       (loop while (and (= *sched-world-stop* 1) (/= *sched-world-who* tid)) do
                                                         (sched-park-world-wait tid +sched-lc-unit-sync+))
                                                       (setq *thr-current* saved-cur))
                                                    `(progn
                                                       (setq ,taking me)
                                                       (loop while (= has 1) do
                                                         (sched-lock-leave)
                                                         (,(s "~A-TAKE"))
                                                         (sched-lock-enter +sched-lc-unit-sync+)
                                                         (setq has (,(s "~A-DRAIN-LOCKED"))))
                                                       (setq ,taking 0)
                                                       (when (and (= ,count 0) (= ,busy 0) (= (aref *unit-running* ,uid) 0) (= ,pending 0))
                                                         (setq ,flying 0))
                                                       (when (> ,waiters 0) (sched-wmask-wake-all ,wmask))
                                                       (sched-lock-leave)))
                                               (progn
                                                 (when (and (= ,count 0) (= ,busy 0) (= (aref *unit-running* ,uid) 0) (= ,pending 0))
                                                   (setq ,flying 0))
                                                 ,@(if locked-p
                                                       `((loop while (and (= *sched-world-stop* 1) (/= *sched-world-who* tid)) do
                                                           (sched-park-world-wait tid +sched-lc-unit-sync+))
                                                         (setq *thr-current* saved-cur))
                                                       `((sched-lock-leave)))))))))))
                           nil))
              ,@(loop for locked-p in '(nil t)
                      for fn-name = (if locked-p (s "~A-ENQUEUE-LOCKED") (s "~A-ENQUEUE"))
                      for doc = (if locked-p
                                    "sched_lock held on entry and exit: enqueue one item into the bounded DOD ring with zero lock churn on the fast path; waits/drains safely on backpressure or parked worker while preserving *THR-CURRENT*."
                                    "sched_lock not held: enqueue one item into the bounded DOD ring; waits under concplan sync policy only when full. Never drains :LEAVES. Rejects pushes from the unit's own worker thread or inline body.")
                      collect
                        `(defun ,fn-name ,params
                           ,doc
                           (declare ,@(loop for p in params collect `(type (unsigned-byte 64) ,p)))
                           (when ,defer
                             (lib:say 0 ,(format nil "~(~A~): push from its own unit thread" name))
                             ,@(unless locked-p `((sched-lock-enter +sched-lc-unit-sync+)))
                             (sched-host-stop sched-stop-exception)
                             ,@(unless locked-p `((sched-lock-leave)))
                             (return-from ,fn-name nil))
                           ,@(unless locked-p `((when (> ,pn 0) (,(s "~A-ENQUEUE-BATCH")))))
                           (let ((tid (host-sched-self))
                                 (me (+ (host-sched-self) 1))
                                 ,@(when locked-p `((saved-cur *thr-current*))))
                             (declare (type (unsigned-byte 32) tid me ,@(when locked-p '(saved-cur))))
                             ,@(unless locked-p `((sched-lock-enter +sched-lc-unit-sync+)))
                             (loop
                               (when (and (= *sched-world-stop* 1) (/= *sched-world-who* tid) (/= ,taking me))
                                 ,(unit-wait-form uid waiters wmask `(and (= *sched-world-stop* 1) (/= *sched-world-who* tid))
                                                  taking (if locked-p t nil)))
                               (when (and ,active-w (>= ,count ,cap))
                                 ,(unit-wait-form uid waiters wmask `(and ,active-w (>= ,count ,cap))
                                                  taking (if locked-p t nil)))
                               (when (and (not ,active-w)
                                          (not (and (= *sched-world-stop* 1) (/= *sched-world-who* tid) (/= ,taking me))))
                                 (,(s "~A-DRAIN-INLINE-LOCKED") ,(if locked-p 1 0)))
                               (cond
                                 ((and (= *sched-world-stop* 1) (/= *sched-world-who* tid) (/= ,taking me))
                                  nil)
                                 ((not ,active-w)
                                  (when (and (= ,count 0) (= ,busy 0) (= (aref *unit-running* ,uid) 0))
                                    (let ((track-u ,(if locked-p `(if (and (= *sched-world-stop* 0) (/= ,taking me)) 1 0) 0))
                                          (sp (if (or (< ,work-samples 8) (= (logand ,completed 63) 0)) 1 0))
                                          (t0 0) (t1 0))
                                      (declare (type (unsigned-byte 8) track-u sp) (type (unsigned-byte 64) t0 t1))
                                      (setq ,submitted (+ ,submitted 1)
                                            ,enqueues (+ ,enqueues 1)
                                            ,busy 1
                                            ,flying 1)
                                      (setf (aref ,inline tid) 1)
                                      (when (= track-u 1)
                                        (setq *sched-unlocked* (+ *sched-unlocked* 1))
                                        (when (= tid thread-max)
                                          (setq *sched-main-unlocked* (+ *sched-main-unlocked* 1))))
                                      (sched-lock-leave)
                                      (when (= sp 1) (setq t0 (host-sched-usec)))
                                      (,body ,@params)
                                      (when (= sp 1) (setq t1 (host-sched-usec)))
                                      (sched-lock-enter +sched-lc-unit-sync+)
                                      (when (and (= sp 1) ,worked)
                                        (setq ,work-ns-var (sched-conc-observe-work ,work-ns-var t0 t1)
                                              ,work-samples (+ ,work-samples 1)))
                                      (when (= track-u 1)
                                        (when (= tid thread-max)
                                          (setq *sched-main-unlocked* (- *sched-main-unlocked* 1)))
                                        (sched-host-relocked))
                                      (setf (aref ,inline tid) 0)
                                      ,@(loop for l in leaves collect (unit-left-ended name l pending))
                                      (setq ,completed (+ ,completed 1)
                                            ,busy 0)
                                      (when (and (= ,count 0) (= (aref *unit-running* ,uid) 0) (= ,pending 0) (= ,taking 0))
                                        (setq ,flying 0))
                                      (when (and (> ,count 0) ,active-w)
                                        (sched-unit-wake ,uid)
                                        (when (and (= ,busy 0) (= (aref *unit-host* (aref *unit-worker* ,uid)) 0))
                                          (setq ,thread 0)
                                          (sched-unit-clear-worker ,uid)
                                          (when (> ,waiters 0) (sched-wmask-wake-all ,wmask))
                                          (,(s "~A-DRAIN-INLINE-LOCKED") ,(if locked-p 1 0))
                                          (when (and (= ,count 0) (= ,busy 0) (= (aref *unit-running* ,uid) 0) (= ,pending 0) (= ,taking 0))
                                            (setq ,flying 0))))
                                      (when (> ,waiters 0) (sched-wmask-wake-all ,wmask))
                                      ,@(when locked-p
                                          `((loop while (and (= *sched-world-stop* 1) (/= *sched-world-who* tid) (/= ,taking me)) do
                                              (sched-park-world-wait tid +sched-lc-unit-sync+))
                                            (setq *thr-current* saved-cur)))
                                      (return))))
                                 ((< ,count ,cap)
                                  ,@(loop for p in params for k from 0
                                          collect `(setf (aref ,(s (format nil "*~~A-Q-A~D*" k)) ,tail) ,p))
                                  (setq ,tail (logand (+ ,tail 1) ,(- cap 1))
                                        ,count (+ ,count 1)
                                        ,submitted (+ ,submitted 1)
                                        ,enqueues (+ ,enqueues 1)
                                        ,flying 1)
                                  (when (or (= ,count 1) (= (aref *unit-host* (aref *unit-worker* ,uid)) 0))
                                    (sched-unit-wake ,uid))
                                  (when (and (= ,busy 0) (= (aref *unit-host* (aref *unit-worker* ,uid)) 0))
                                    ;; Lazy host-sched-start failed (matching NAME-THREAD-START fallback): drop back to
                                    ;; inline mode and drain so NAME-WAIT / NAME-WAIT-LOCKED can never hang.
                                    (setq ,thread 0)
                                    (sched-unit-clear-worker ,uid)
                                    (when (> ,waiters 0) (sched-wmask-wake-all ,wmask))
                                    (,(s "~A-DRAIN-INLINE-LOCKED") ,(if locked-p 1 0))
                                    (when (and (= ,count 0) (= ,busy 0) (= (aref *unit-running* ,uid) 0) (= ,pending 0) (= ,taking 0))
                                      (setq ,flying 0))
                                    ,@(when locked-p
                                        `((loop while (and (= *sched-world-stop* 1) (/= *sched-world-who* tid) (/= ,taking me)) do
                                            (sched-park-world-wait tid +sched-lc-unit-sync+)))))
                                  ,@(when locked-p
                                      `((setq *thr-current* saved-cur)))
                                  (return))))
                             ,@(unless locked-p `((sched-lock-leave))))
                           nil))
              (defun ,(s "~A-ENQUEUE-BATCH") ()
                "sched_lock not held: flush all staged items in *NAME-P-A* into the bounded DOD ring under one lock acquisition (or inline if worker is parked)."
                (let ((total ,pn))
                  (declare (type (unsigned-byte 32) total))
                  (when (= total 0)
                    (return-from ,(s "~A-ENQUEUE-BATCH") nil))
                  (when ,defer
                    (lib:say 0 ,(format nil "~(~A~): push from its own unit thread" name))
                    (sched-lock-enter +sched-lc-unit-sync+)
                    (sched-host-stop sched-stop-exception)
                    (sched-lock-leave)
                    (return-from ,(s "~A-ENQUEUE-BATCH") nil))
                  (setq ,pn 0)
                  (let ((tid (host-sched-self))
                        (me (+ (host-sched-self) 1))
                        (pos 0))
                    (declare (type (unsigned-byte 32) tid me pos))
                    (sched-lock-enter +sched-lc-unit-sync+)
                    (loop while (< pos total) do
                      (when (and (= *sched-world-stop* 1) (/= *sched-world-who* tid) (/= ,taking me))
                        ,(unit-wait-form uid waiters wmask `(and (= *sched-world-stop* 1) (/= *sched-world-who* tid))
                                         taking nil))
                      (when (and ,active-w (>= ,count ,cap))
                        ,(unit-wait-form uid waiters wmask `(and ,active-w (>= ,count ,cap))
                                         taking nil))
                      (when (and (not ,active-w)
                                 (not (and (= *sched-world-stop* 1) (/= *sched-world-who* tid) (/= ,taking me))))
                        (,(s "~A-DRAIN-INLINE-LOCKED") 0))
                      (cond
                        ((and (= *sched-world-stop* 1) (/= *sched-world-who* tid) (/= ,taking me))
                         nil)
                        ((not ,active-w)
                         (when (and (= ,count 0) (= ,busy 0) (= (aref *unit-running* ,uid) 0))
                           (let ((rem (- total pos))
                                 (sp (if (or (< ,work-samples 8) (= (logand ,completed 63) 0)) 1 0))
                                 (t0 0) (t1 0))
                             (declare (type (unsigned-byte 32) rem) (type (unsigned-byte 8) sp) (type (unsigned-byte 64) t0 t1))
                             (setq ,submitted (+ ,submitted rem)
                                   ,enqueues (+ ,enqueues 1)
                                   ,busy 1
                                   ,flying 1)
                             (setf (aref ,inline tid) 1)
                             (sched-lock-leave)
                             (when (= sp 1) (setq t0 (host-sched-usec)))
                             ,(if batch-body
                                  `(if (= pos 0)
                                       (,batch-body rem ,@(loop for k below arity
                                                                collect (s (format nil "*~~A-P-A~D*" k))))
                                       (dotimes (i rem)
                                         (let ((idx (+ pos i)))
                                           (declare (type (unsigned-byte 32) idx))
                                           (,body ,@(loop for k below arity
                                                          collect `(aref ,(s (format nil "*~~A-P-A~D*" k)) idx))))))
                                  `(dotimes (i rem)
                                     (let ((idx (+ pos i)))
                                       (declare (type (unsigned-byte 32) idx))
                                       (,body ,@(loop for k below arity
                                                      collect `(aref ,(s (format nil "*~~A-P-A~D*" k)) idx))))))
                             (when (= sp 1) (setq t1 (host-sched-usec)))
                             (sched-lock-enter +sched-lc-unit-sync+)
                             (when (and (= sp 1) ,worked)
                               (setq ,work-ns-var (sched-conc-observe-work ,work-ns-var t0 t1)
                                     ,work-samples (+ ,work-samples 1)))
                             (setf (aref ,inline tid) 0)
                             ,@(loop for l in leaves collect (unit-left-ended name l pending))
                             (setq ,completed (+ ,completed rem)
                                   ,busy 0
                                   pos total)
                             (when (and (= ,count 0) (= (aref *unit-running* ,uid) 0) (= ,pending 0) (= ,taking 0))
                               (setq ,flying 0))
                             (when (and (> ,count 0) ,active-w)
                               (sched-unit-wake ,uid)
                               (when (and (= ,busy 0) (= (aref *unit-host* (aref *unit-worker* ,uid)) 0))
                                 (setq ,thread 0)
                                 (sched-unit-clear-worker ,uid)
                                 (when (> ,waiters 0) (sched-wmask-wake-all ,wmask))
                                 (,(s "~A-DRAIN-INLINE-LOCKED") 0)
                                 (when (and (= ,count 0) (= ,busy 0) (= (aref *unit-running* ,uid) 0) (= ,pending 0) (= ,taking 0))
                                   (setq ,flying 0))))
                             (when (> ,waiters 0) (sched-wmask-wake-all ,wmask)))))
                        ((< ,count ,cap)
                         (let* ((avail (- ,cap ,count))
                                (rem (- total pos))
                                (take (if (< rem avail) rem avail))
                                (was-empty (= ,count 0)))
                           (declare (type (unsigned-byte 32) avail rem take))
                           (dotimes (i take)
                             (let ((dst (logand (+ ,tail i) ,(- cap 1)))
                                   (src (+ pos i)))
                               (declare (type (unsigned-byte 32) dst src))
                               ,@(loop for k below arity
                                       collect `(setf (aref ,(s (format nil "*~~A-Q-A~D*" k)) dst)
                                                      (aref ,(s (format nil "*~~A-P-A~D*" k)) src)))))
                           (setq ,tail (logand (+ ,tail take) ,(- cap 1))
                                 ,count (+ ,count take)
                                 ,submitted (+ ,submitted take)
                                 ,enqueues (+ ,enqueues 1)
                                 ,flying 1
                                 pos (+ pos take))
                           (when (or was-empty (= (aref *unit-host* (aref *unit-worker* ,uid)) 0))
                             (sched-unit-wake ,uid))
                           (when (and (= ,busy 0) (= (aref *unit-host* (aref *unit-worker* ,uid)) 0))
                             ;; Lazy host-sched-start failed (matching NAME-ENQUEUE / NAME-THREAD-START fallback):
                             ;; drop back to inline mode and drain so NAME-WAIT / NAME-SYNC can never hang.
                             (setq ,thread 0)
                             (sched-unit-clear-worker ,uid)
                             (when (> ,waiters 0) (sched-wmask-wake-all ,wmask))
                             (,(s "~A-DRAIN-INLINE-LOCKED") 0)
                             (when (and (= ,count 0) (= ,busy 0) (= (aref *unit-running* ,uid) 0) (= ,pending 0) (= ,taking 0))
                               (setq ,flying 0)))))))
                    (sched-lock-leave)))
                nil)
              (defun ,(s "~A-INLINE-LOCKED") ,params
                "sched_lock held on entry and exit, host mode with *NAME-THREAD*=0 (1-core/fiber inline):
                 serialize against *NAME-BUSY*, release sched_lock around BODY (tracking *SCHED-UNLOCKED*),
                 and restore *THR-CURRENT* so BODY (including SCHED-UNIT-LOCKED) never double-locks."
                (declare ,@(loop for p in params collect `(type (unsigned-byte 64) ,p)))
                (let ((tid (host-sched-self))
                      (me (+ (host-sched-self) 1))
                      (saved-cur *thr-current*))
                  (declare (type (unsigned-byte 32) tid me saved-cur))
                  (when (= (aref ,inline tid) 1)
                    (lib:say 0 ,(format nil "~(~A~): push from its own unit thread" name))
                    (sched-host-stop sched-stop-exception)
                    (return-from ,(s "~A-INLINE-LOCKED") nil))
                  (loop while (or (/= ,busy 0)
                                  (and (= *sched-world-stop* 1) (/= *sched-world-who* tid) (/= ,taking me))) do
                    ,(unit-wait-form uid waiters wmask
                       `(or (/= ,busy 0)
                            (and (= *sched-world-stop* 1) (/= *sched-world-who* tid) (/= ,taking me)))
                       taking t))
                  (let ((track-u (if (and (= *sched-world-stop* 0) (/= ,taking me)) 1 0))
                        (sp (if (or (< ,work-samples 8) (= (logand ,completed 63) 0)) 1 0))
                        (t0 0) (t1 0))
                    (declare (type (unsigned-byte 8) track-u sp) (type (unsigned-byte 64) t0 t1))
                    (setq ,submitted (+ ,submitted 1)
                          ,busy 1)
                    (setf (aref ,inline tid) 1)
                    (when (= track-u 1)
                      (setq *sched-unlocked* (+ *sched-unlocked* 1))
                      (when (= tid thread-max)
                        (setq *sched-main-unlocked* (+ *sched-main-unlocked* 1))))
                    (sched-lock-leave)
                    (when (= sp 1) (setq t0 (host-sched-usec)))
                    (,body ,@params)
                    (when (= sp 1) (setq t1 (host-sched-usec)))
                    (sched-lock-enter +sched-lc-unit-sync+)
                    (when (and (= sp 1) ,worked)
                      (setq ,work-ns-var (sched-conc-observe-work ,work-ns-var t0 t1)
                            ,work-samples (+ ,work-samples 1)))
                    (when (= track-u 1)
                      (when (= tid thread-max)
                        (setq *sched-main-unlocked* (- *sched-main-unlocked* 1)))
                      (sched-host-relocked))
                    (setf (aref ,inline tid) 0)
                    (setq ,completed (+ ,completed 1)
                          ,busy 0)
                    (when (> ,waiters 0) (sched-wmask-wake-all ,wmask))
                    (loop while (and (= *sched-world-stop* 1) (/= *sched-world-who* tid) (/= ,taking me)) do
                      (sched-park-world-wait tid +sched-lc-unit-sync+))
                    (setq *thr-current* saved-cur)))
                nil)
              (defun ,(s "~A-THREAD-START") ()
                "drain any in-flight work, select execution mode via CORE:CONCPLAN, and assign/start a worker when threaded wins"
                (,(s "~A-WAIT"))
                (let ((want (if (and (= (sched-conc-unit-want-thread-p ,ntasks
                                          (if (> ,work-ns-var 0) ,work-ns-var ,work-ns-hint)
                                          ,switches 0) 1)
                                     (>= (sched-conc-unit-worker-budget) 1)
                                     ,(unit-get name :apart))
                                1 0)))
                  (declare (type (unsigned-byte 8) want))
                  (sched-lock-enter +sched-lc-unit-sync+)
                  (setq ,thread 0)
                  (if (= want 1)
                      (let ((w (sched-unit-assign-worker ,uid ,*unit-slot-base*)))
                        (declare (type (unsigned-byte 32) w))
                        (setq *sched-stop* sched-stop-running)
                        (if (= (aref *unit-host* w) 1)
                            (progn
                              (sched-lock-signal (unit-who w))
                              (setq ,thread 1)
                              (sched-lock-leave))
                            (progn
                              (setf (aref *unit-host* w) 1)
                              (sched-lock-leave)
                              (let ((rc (host-sched-start (unit-who w))))
                                (declare (type (signed-byte 32) rc))
                                (sched-lock-enter +sched-lc-unit-sync+)
                                (if (>= rc 0)
                                    (setq ,thread 1)
                                    (progn
                                      (setf (aref *unit-host* w) 0)
                                      (sched-unit-clear-worker ,uid)))
                                (sched-lock-leave)))))
                      (progn
                        (sched-unit-clear-worker ,uid)
                        (sched-lock-leave))))
                  nil)
              (defun ,(s "~A-THREAD-ARM") ()
                "select execution mode via CORE:CONCPLAN and assign a worker slot without eagerly spawning the thread (spawns lazily on first push)"
                (,(s "~A-WAIT"))
                (let ((want (if (and (sched-host-mode-p)
                                     (= (sched-conc-unit-want-thread-p ,ntasks
                                          (if (> ,work-ns-var 0) ,work-ns-var ,work-ns-hint)
                                          ,switches 0) 1)
                                     (>= (sched-conc-unit-worker-budget) 1)
                                     ,(unit-get name :apart))
                                1 0)))
                  (declare (type (unsigned-byte 8) want))
                  (sched-lock-enter +sched-lc-unit-sync+)
                  (if (= want 1)
                      (progn
                        (sched-unit-assign-worker ,uid ,*unit-slot-base*)
                        (setq ,thread 1))
                      (progn
                        (sched-unit-clear-worker ,uid)
                        (setq ,thread 0)))
                  (sched-lock-leave))
                nil))))))

  (defun unit-window-hooks (names &optional prefix)
    "the machinery's hooks (hooks.lisp) across all scheduled units (windowed ISA and :STREAM);
     with PREFIX, emits <PREFIX>OS-UNIT-* in the current package so a machine with pre-existing
     units in slots 0..*UNIT-SLOT-BASE*-1 can delegate slots >= *UNIT-SLOT-BASE* cleanly."
    (flet ((each (none f) `(case u ,@(loop for name in names collect `(,(unit-number name) ,@(funcall f (lambda (fmt) (unit-symbol name fmt)) name))) (t ,none)))
           (h (base) (if prefix (intern (format nil "~A~A" (symbol-name prefix) (symbol-name base))) base)))
      `((defun ,(h 'os-unit-count) () ,(+ *unit-slot-base* (length names)))
        (defun ,(h 'os-unit-ready-p) (u)
          (declare (type (unsigned-byte 32) u))
          (or ,@(loop for name in names
                      collect `(and (= u ,(unit-number name)) (> ,(unit-symbol name "*~A-Q-COUNT*") 0) (= ,(unit-symbol name "*~A-BUSY*") 0)))))
        (defun ,(h 'os-unit-begin) (u)
          (declare (type (unsigned-byte 32) u))
          ,(each nil (lambda (s name)
                       (if (eq (unit-kind name) :stream)
                           (let* ((cap (unit-get name :items))
                                  (batch (unit-get name :batch))
                                  (arity (unit-get name :arity))
                                  (head (funcall s "*~A-Q-HEAD*"))
                                  (count (funcall s "*~A-Q-COUNT*"))
                                  (bn (funcall s "*~A-B-N*"))
                                  (busy (funcall s "*~A-BUSY*"))
                                  (waiters (funcall s "*~A-WAITERS*"))
                                  (wmask (funcall s "*~A-WAIT-MASK*")))
                             `((let ((n (if (< ,count ,batch) ,count ,batch)))
                                 (declare (type (unsigned-byte 32) n))
                                 (dotimes (i n)
                                   (let ((idx (logand (+ ,head i) ,(- cap 1))))
                                     (declare (type (unsigned-byte 32) idx))
                                     ,@(loop for k below arity
                                             collect `(setf (aref ,(funcall s (format nil "*~~A-B-A~D*" k)) i)
                                                            (aref ,(funcall s (format nil "*~~A-Q-A~D*" k)) idx)))))
                                 (setq ,head (logand (+ ,head n) ,(- cap 1))
                                       ,count (- ,count n)
                                       ,bn n
                                       ,(funcall s "*~A-WORK-SAMPLE-P*")
                                       (if (or (< ,(funcall s "*~A-WORK-SAMPLES*") 8)
                                               (= (logand ,(funcall s "*~A-WORK-TICK*") 15) 0))
                                           1 0)
                                       ,(funcall s "*~A-WORK-TICK*") (+ ,(funcall s "*~A-WORK-TICK*") 1)
                                       ,busy 1)
                                 (when (> ,waiters 0) (sched-wmask-wake-all ,wmask)))))
                           `((setq ,(funcall s "*~A-FROM*") (aref ,(funcall s "*~A-Q-FROM*") ,(funcall s "*~A-Q-HEAD*"))
                                   ,(funcall s "*~A-QUOTA*") (aref ,(funcall s "*~A-Q-QUOTA*") ,(funcall s "*~A-Q-HEAD*"))
                                   ,(funcall s "*~A-WORK-SAMPLE-P*")
                                   (if (or (< ,(funcall s "*~A-WORK-SAMPLES*") 8)
                                           (= (logand ,(funcall s "*~A-WORK-TICK*") 15) 0))
                                       1 0)
                                   ,(funcall s "*~A-WORK-TICK*") (+ ,(funcall s "*~A-WORK-TICK*") 1)
                                   ,(funcall s "*~A-BUSY*") 1)))))
          nil)
        (defun ,(h 'os-unit-run) (u max)
          (declare (type (unsigned-byte 32) u) (type (unsigned-byte 64) max) (ignore max))
          ,(each 0 (lambda (s name)
                     (if (eq (unit-kind name) :stream)
                         (let* ((arity (unit-get name :arity))
                                (body (unit-get name :body))
                                (batch-body (unit-get name :batch-body))
                                (bn (funcall s "*~A-B-N*")))
                           (if batch-body
                               `((let ((n ,bn) (done 0) (sp ,(funcall s "*~A-WORK-SAMPLE-P*")) (t0 0))
                                   (declare (type (unsigned-byte 32) n) (type (unsigned-byte 64) done t0) (type (unsigned-byte 8) sp))
                                   (when (= sp 1) (setq t0 (host-sched-usec)))
                                   (,batch-body n ,@(loop for k below arity
                                                          collect (funcall s (format nil "*~~A-B-A~D*" k))))
                                   (when (= sp 1)
                                     (let* ((t1 (host-sched-usec))
                                            (dt (if (> t1 t0) (- t1 t0) 0))
                                            (cap-dt (if (> dt 1000000) 1000000 dt)))
                                       (declare (type (unsigned-byte 64) t1 dt cap-dt))
                                       (setq ,(funcall s "*~A-WORK-LAST-NS*") (if (> cap-dt 0) (* cap-dt 1000) 500))))
                                   (setq done n)
                                   done))
                               `((let ((n ,bn) (done 0) (sp ,(funcall s "*~A-WORK-SAMPLE-P*")) (t0 0))
                                   (declare (type (unsigned-byte 32) n) (type (unsigned-byte 64) done t0) (type (unsigned-byte 8) sp))
                                   (when (= sp 1) (setq t0 (host-sched-usec)))
                                   (dotimes (i n)
                                     (,body ,@(loop for k below arity
                                                    collect `(aref ,(funcall s (format nil "*~~A-B-A~D*" k)) i))))
                                   (when (= sp 1)
                                     (let* ((t1 (host-sched-usec))
                                            (dt (if (> t1 t0) (- t1 t0) 0))
                                            (cap-dt (if (> dt 1000000) 1000000 dt)))
                                       (declare (type (unsigned-byte 64) t1 dt cap-dt))
                                       (setq ,(funcall s "*~A-WORK-LAST-NS*") (if (> cap-dt 0) (* cap-dt 1000) 500))))
                                   (setq done n)
                                   done))))
                         `((let ((before ,(unit-get name :ran))
                                 (sp ,(funcall s "*~A-WORK-SAMPLE-P*"))
                                 (t0 0))
                             (declare (type (unsigned-byte 64) before t0) (type (unsigned-byte 8) sp))
                             (when (= sp 1) (setq t0 (host-sched-usec)))
                             (,(unit-get name :span) (wrap 32 ,(funcall s "*~A-QUOTA*")))
                             (when (= sp 1)
                               (let* ((t1 (host-sched-usec))
                                      (dt (if (> t1 t0) (- t1 t0) 0))
                                      (cap-dt (if (> dt 1000000) 1000000 dt)))
                                 (declare (type (unsigned-byte 64) t1 dt cap-dt))
                                 (setq ,(funcall s "*~A-WORK-LAST-NS*") (if (> cap-dt 0) (* cap-dt 1000) 500))))
                             (- ,(unit-get name :ran) before)))))))
        (defun ,(h 'os-unit-end) (u n)
          (declare (type (unsigned-byte 32) u) (type (unsigned-byte 64) n) (ignore n))
          ,(each nil (lambda (s name)
                       (if (eq (unit-kind name) :stream)
                           `(,@(loop for l in (unit-get name :leaves) collect (unit-left-ended name l (funcall s "*~A-PENDING*")))
                             (when (and (= ,(funcall s "*~A-WORK-SAMPLE-P*") 1) ,(unit-get name :worked))
                               (setq ,(funcall s "*~A-WORK-NS*")
                                     (sched-conc-ema-work ,(funcall s "*~A-WORK-NS*") ,(funcall s "*~A-WORK-LAST-NS*"))
                                     ,(funcall s "*~A-WORK-SAMPLES*") (+ ,(funcall s "*~A-WORK-SAMPLES*") 1)))
                             (setq ,(funcall s "*~A-WORK-SAMPLE-P*") 0
                                   ,(funcall s "*~A-COMPLETED*") (+ ,(funcall s "*~A-COMPLETED*") ,(funcall s "*~A-B-N*"))
                                   ,(funcall s "*~A-B-N*") 0
                                   ,(funcall s "*~A-BUSY*") 0)
                             (when (and (= ,(funcall s "*~A-Q-COUNT*") 0)
                                        (= ,(funcall s "*~A-PENDING*") 0)
                                        (= ,(funcall s "*~A-TAKING*") 0))
                               (setq ,(funcall s "*~A-IN-FLIGHT*") 0))
                             (when (> ,(funcall s "*~A-WAITERS*") 0) (sched-wmask-wake-all ,(funcall s "*~A-WAIT-MASK*"))))
                           `(,@(loop for l in (unit-get name :leaves) collect (unit-left-ended name l (funcall s "*~A-PENDING*")))
                             (when (= ,(funcall s "*~A-WORK-SAMPLE-P*") 1)
                               (setq ,(funcall s "*~A-WORK-NS*")
                                     (sched-conc-ema-work ,(funcall s "*~A-WORK-NS*") ,(funcall s "*~A-WORK-LAST-NS*"))
                                     ,(funcall s "*~A-WORK-SAMPLES*") (+ ,(funcall s "*~A-WORK-SAMPLES*") 1)
                                     ,(funcall s "*~A-WORK-SAMPLE-P*") 0))
                             (setq ,(funcall s "*~A-Q-HEAD*") (logand (+ ,(funcall s "*~A-Q-HEAD*") 1) (- +unit-lag+ 1))
                                   ,(funcall s "*~A-Q-COUNT*") (- ,(funcall s "*~A-Q-COUNT*") 1)
                                   ,(funcall s "*~A-WINDOWS*") (+ ,(funcall s "*~A-WINDOWS*") 1)
                                   ,(funcall s "*~A-BUSY*") 0)
                             (when (> ,(funcall s "*~A-WAITERS*") 0) (sched-wmask-wake-all ,(funcall s "*~A-WAIT-MASK*")))))))
          nil)
        (defun ,(h 'os-unit-role) (u)
          (declare (type (unsigned-byte 32) u))
          (case u
            ,@(loop for name in names collect `(,(unit-number name) ,(unit-role-code name)))
            (t +cc-role-compute+))))))

  (defun unit-say-plan-form (names)
    "Emit SCHED-UNITS-SAY-PLAN reporting detected host threads and how declared units map to workers or inline."
    (let ((threads (loop for name in names collect (unit-symbol name "*~A-THREAD*")))
          (labels (loop for name in names collect (string-downcase (symbol-name name))))
          (uids (loop for name in names collect (unit-number name))))
      `(defun sched-units-say-plan ()
         (let ((ht (sched-conc-host-threads-detected))
               (nworkers 0)
               (inline-n 0)
               (first-grp 1))
           (declare (type (unsigned-byte 32) ht nworkers inline-n first-grp))
           (host-write-string "units: ")
           (host-write-udec ht)
           (host-write-string (if (= ht 1) " host thread, " " host threads, "))
           (dotimes (w unit-max)
             (let ((in-w 0))
               (declare (type (unsigned-byte 32) in-w))
               ,@(loop for th in threads for lbl in labels for u in uids
                       collect `(when (and (= ,th 1) (= (aref *unit-worker* ,u) w))
                                  (if (= in-w 0)
                                      (progn
                                        (when (= first-grp 0) (host-write-string ", "))
                                        (setq first-grp 0 nworkers (+ nworkers 1)))
                                      (host-write-string "+"))
                                  (host-write-string ,lbl)
                                  (setq in-w (+ in-w 1))))))
           (if (= nworkers 0)
               (progn
                 ,@(loop for lbl in labels for k from 0
                         append (append (when (> k 0) `((host-write-string "+")))
                                        `((host-write-string ,lbl))))
                 (host-write-string " inline")
                 (when (/= *sched-conc-deterministic* 0)
                   (host-write-string " (--deterministic)")))
               (progn
                 (host-write-string " on ")
                 (host-write-udec nworkers)
                 (host-write-string (if (= nworkers 1) " worker" " workers"))
                 ,@(loop for th in threads for lbl in labels
                         collect `(when (/= ,th 1)
                                    (host-write-string (if (= inline-n 0) "; inline: " "+"))
                                    (host-write-string ,lbl)
                                    (setq inline-n (+ inline-n 1))))))
           (host-newline))
         nil))))

(defmacro define-unit-window-runs (&key prefix)
  "generate scheduler hooks and per-unit runtime functions for all declared windowed and stream units"
  (let ((all (units-scheduled))
        (win (units-windowed))
        (stm (units-stream)))
    (when (> (+ *unit-slot-base* (length all)) unit-max)
      (error "define-unit-runs: ~D scheduled units from base ~D exceed UNIT-MAX (~D)"
             (length all) *unit-slot-base* unit-max))
    `(progn ,@(when (member :threads-host (core::build-features)) (unit-window-hooks all prefix))
            ,@(loop for name in win append (unit-window-functions name))
            ,@(loop for name in stm append (unit-stream-functions name))
            ,@(when (and all (not prefix)) (list (unit-say-plan-form all))))))

(defmacro define-unit-runs (&key prefix)
  "unified alias for DEFINE-UNIT-WINDOW-RUNS covering both windowed ISA and :STREAM units"
  (if prefix `(define-unit-window-runs :prefix ,prefix) '(define-unit-window-runs)))
