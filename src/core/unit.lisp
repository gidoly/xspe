;;;; unit.lisp - a unit of a machine that another processor may run: its program, its state and what it touches, declared once.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine may have a small processor beside its main one, with a memory of its own, and the host one that is good at just
;;;; that. The machine says what the unit is, and nothing of who runs it or how:
;;;;
;;;;   (defunit NAME
;;;;     :isa ISA :cpu FORM :step FUNCTION       ; its instructions, its state, and one of them by the machine itself, (FUNCTION cpu)
;;;;     :code (PLACE BYTES :read [:new VAR])    ; where its instructions are; VAR is 1 when they may have changed since it was cleared
;;;;     :memory ((PLACE BYTES KIND ...) ...)    ; what else it touches, KIND :read and :write
;;;;     :registers ((READ WRITE) (N DEVICE) ...) ; the functions by which its instructions reach registers by number: from N on they
;;;;                                             ; are the words of DEVICE (DEFDEVICE)
;;;;     :ran FORM                               ; how many instructions it ran, which the machine counts
;;;;     :pages (FROM TO)                        ; guest memory that is nobody's, for the way to another processor and back
;;;;     :lost FORM                              ; done when that processor is lost and nobody can say what :MEMORY is
;;;;     ;; for a machine whose unit may run in windows of its time (src/core/sched/unit.lisp), all but :APART needed:
;;;;     :clock FORM :window N                   ; the machine's time, and how much of it is a window
;;;;     :span FUNCTION                          ; (FUNCTION n): the unit runs N of that time
;;;;     :idle FORM                              ; T while it has nothing to run
;;;;     :apart FORM                             ; T when this run may have it on a host thread (left out: always)
;;;;     :leaves ((NAME KIND ARGS FORM) ...))    ; what it changes of the main processor's: FORM does it there, NAME is called for it
;;;;
;;;; PLACE is an address in guest memory. All that follows from it is derived where it is used:
;;;;
;;;;   (unit-get NAME KEY)      what the declaration has for KEY, each PLACE its number
;;;;   (unit-words NAME)        the registers that are only words while the unit runs, ((READ (n) ...) (WRITE (n mask) ...)): a read
;;;;                            that neither changes anything nor moves with time, a write that keeps bits which a read gives back and
;;;;                            does no more, by the DEFDEVREGs; and no register whose read has another one that is so written. So a
;;;;                            copy of them made before a run is right until its end, and goes back by WRITE whether the unit wrote
;;;;                            it or not. Asked after the last DEFDEVREG
;;;;
;;;; DEFUNIT makes these of the machine's, by its name:
;;;;
;;;;   *NAME-RUNNER*            who runs it: 0 the host's own processor; 1 another; 2 the own one for a while, as the other does not
;;;;                            pay: until :RAN is *NAME-HOST-UNTIL*
;;;;   (NAME-UNIT-OPEN check)   another processor takes it, up to frame CHECK with the machine's own steps beside it -> 1; 0 there is
;;;;                            one, and the host gives it not, which is said; 2 this kit has no code for one
;;;;   (NAME-UNIT-STEPS max)    at most MAX instructions there -> how many ran; 0: the next one is :STEP's
;;;;   (NAME-UNIT-HOME)         what is there of its state comes back
;;;;   (NAME-UNIT-CLOSE)        the run's end
;;;;
;;;; Here they do nothing. Who writes a unit's code for another processor defines them again. The machine runs its unit by
;;;; UNIT-STEPS, UNIT-AGAIN and UNIT-HOME.
;;;;
;;;; That is within a run of the unit. When a run is, by the machine's time, and on which host thread, is the windows' affair: a
;;;; unit on a thread of its own may have its instructions run by another processor from there.
;;;;
;;;; A unit whose work is a host function over queued items (a GPU command stream, an audio mixer, a DMA/display queue) is
;;;; declared without :ISA:
;;;;
;;;;   (defunit NAME
;;;;     :body FUNCTION                          ; (FUNCTION a0 ...) runs one item (1..4 u64 arguments, :arity defaults to 2)
;;;;     :batch-body FUNCTION                    ; optional (FUNCTION n a0-arr ...) runs a batch of N items directly on the worker
;;;;     :items N                                ; ring capacity, power of two 4..65536 (default 64)
;;;;     :batch N                                ; max items staged/popped per lock acquisition (default min(16, items))
;;;;     :arity K                                ; 1..4 u64 arguments per item (default 2)
;;;;     :apart FORM                             ; T when this run may offload onto a host thread (default T)
;;;;     :leaves ((NAME KIND ARGS FORM) ...))    ; deferred main-thread effects drained at NAME-SYNC
;;;;
;;;; Both :ISA and :STREAM units accept optional CORE:CONCPLAN / CORE:PASSPLAN solver metadata:
;;;;   :role (:compute | :latency | :io-wait)    ; thread placement class (default :compute)
;;;;   :work-ns N :work-max-ns N :switches N     ; optional turn work (ns) hint (omit to self-time at runtime) and switches per turn
;;;;   :reads (...) :writes (...)                ; declarative state read/write tags
;;;;   :syncs ((NAME :wait-ns N :wait-p99-ns N :waiters N :late-weight N :fd-mux-p BOOL) ...)
;;;;   :pass-op KEYWORD                          ; optional passplan execution-domain op
;;;;
;;;;   (units-rest)             before the host drops or changes code that units run: each that is on a thread of its own rests

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(defunit unit-get unit-kind unit-symbol unit-words unit-steps unit-again unit-home
            units-windowed units-stream units-scheduled units-rest
            unit-role-code unit-conc-tasks unit-conc-syncs *units*))

  (defvar *units* nil "((NAME . plist) ...), each unit declared, in order")

  (defun unit-place (where place bytes kinds known)
    "(PLACE BYTES KIND ...) with PLACE's number, each kind one of KNOWN"
    (let ((at (eval place)))
      ;; another processor moves whole quadwords, and finds an address in a power of two by its low bits
      (unless (and (integerp at) (= 0 (mod at 16))) (error "~A: ~S is ~S, no address of a quadword" where place at))
      (unless (and (integerp bytes) (>= bytes 16) (= (logcount bytes) 1)) (error "~A: ~S bytes at ~S: no power of two from 16 on" where bytes place))
      (loop for k in kinds by (lambda (l) (if (eq (car l) :new) (cddr l) (cdr l)))
            do (unless (member k known) (error "~A: ~S is not one of ~{~S~^, ~}" where k known)))
      (let ((new (member :new kinds)))
        (when (and new (or (null (second new)) (not (symbolp (second new))) (keywordp (second new))))
          (error "~A: ~S has :new and no variable after it" where place)))
      (unless (intersection '(:read :write) kinds) (error "~A: ~S is neither read nor written" where place))
      (list* at bytes kinds)))

  (defun unit-apart-check (where ranges)
    "no two of RANGES, ((KEY FROM TO) ...), have a byte in common"
    (loop for ((key from to) . rest) on ranges
          do (loop for (other from2 to2) in rest
                   do (when (and (< from to2) (< from2 to))
                        (error "~A: ~S, ~X to ~X, and ~S, ~X to ~X, have memory in common" where key from to other from2 to2)))))

  (defun unit-left-check (where left)
    "what stands in :LEAVES has a kind that is known, and its arguments"
    (let* ((kind (second left)) (args (third left)) (size (case kind (:last (second (first args))) (:each (second args)))))
      (unless (and (= (length left) 4) (symbolp (first left))
                   (case kind
                     (:last (and (= (length args) 2) (consp (first args)) (integerp size) (<= 1 size 256)))
                     (:each (and (= (length args) 3) (integerp size) (> size 0) (= (logcount size) 1)))
                     (:once (null args))))
        (error "~A: what :leaves has as ~S is none of (NAME :last ((KEY N) VALUE) FORM), (NAME :each (AT BYTES END) FORM), (NAME :once () FORM)" where left))))

  (defun unit-meta-check (where role work-ns work-max-ns switches syncs)
    "validate shared concplan/passplan solver metadata for a unit"
    (unless (member role '(:compute :latency :io-wait))
      (error "~A: :role ~S is not one of :compute, :latency, :io-wait" where role))
    (when work-ns
      (unless (and (integerp work-ns) (> work-ns 0))
        (error "~A: :work-ns ~S is not a positive integer" where work-ns)))
    (when work-max-ns
      (unless (and (integerp work-max-ns) (> work-max-ns 0)
                   (or (null work-ns) (>= work-max-ns work-ns)))
        (error "~A: :work-max-ns ~S is not a positive integer >= :work-ns (~S)" where work-max-ns work-ns)))
    (unless (and (integerp switches) (>= switches 0))
      (error "~A: :switches ~S is not a non-negative integer" where switches))
    (dolist (s syncs)
      (unless (and (consp s) (symbolp (first s)) (evenp (length (rest s))))
        (error "~A: :syncs entry ~S is not (NAME &key wait-ns wait-p99-ns waiters late-weight fd-mux-p)" where s))
      (destructuring-bind (sname &key (wait-ns 10000) (wait-p99-ns nil p99-p) (waiters 1) (late-weight 2) fd-mux-p) s
        (declare (ignore fd-mux-p))
        (unless (and (integerp wait-ns) (> wait-ns 0))
          (error "~A: :syncs ~S :wait-ns ~S is not a positive integer" where sname wait-ns))
        (when p99-p
          (unless (and (integerp wait-p99-ns) (>= wait-p99-ns wait-ns))
            (error "~A: :syncs ~S :wait-p99-ns ~S is not an integer >= :wait-ns (~D)" where sname wait-p99-ns wait-ns)))
        (unless (and (integerp waiters) (> waiters 0))
          (error "~A: :syncs ~S :waiters ~S is not a positive integer" where sname waiters))
        (unless (and (integerp late-weight) (> late-weight 0))
          (error "~A: :syncs ~S :late-weight ~S is not a positive integer" where sname late-weight)))))

  (defun unit-declare (name options)
    (let ((where (format nil "defunit ~A" name)))
      (if (and (getf options :body) (not (getf options :isa)))
          (destructuring-bind (&key body batch-body (items 64) batch (arity 2) (apart t) leaves
                                    (role :compute) (work-ns nil) (work-max-ns nil work-max-p) (switches 1)
                                    reads writes syncs pass-op) options
            (unless (and (symbolp body) (not (keywordp body)))
              (error "~A: :body ~S is not a function name" where body))
            (when batch-body
              (unless (and (symbolp batch-body) (not (keywordp batch-body)))
                (error "~A: :batch-body ~S is not a function name" where batch-body)))
            (unless (and (integerp items) (<= 4 items 65536) (= (logcount items) 1))
              (error "~A: :items ~S is not a power of two from 4 to 65536" where items))
            (let ((b (or batch (min 16 items)))
                  (wmax (if work-max-p work-max-ns (and (integerp work-ns) (* 4 work-ns)))))
              (unless (and (integerp b) (<= 1 b items))
                (error "~A: :batch ~S is not from 1 to :items (~D)" where b items))
              (unless (and (integerp arity) (<= 1 arity 4))
                (error "~A: :arity ~S is not from 1 to 4" where arity))
              (dolist (l leaves) (unit-left-check where l))
              (unit-meta-check where role work-ns wmax switches syncs)
              (setq *units*
                    (append (remove name *units* :key #'car :test #'same-name-p)
                            (list (list name :package (package-name *package*) :kind :stream
                                             :body body :batch-body batch-body :items items :batch b :arity arity :apart apart :leaves leaves
                                             :role role :work-ns work-ns :work-max-ns wmax :switches switches
                                             :reads reads :writes writes :syncs syncs :pass-op pass-op))))
              name))
          (destructuring-bind (&key isa cpu step code memory registers ran pages lost clock window span (idle nil idle-given) (apart t) leaves
                                    (role :compute) (work-ns nil) (work-max-ns nil work-max-p) (switches 1)
                                    reads writes syncs pass-op) options
            (loop for (key value) in `((:isa ,isa) (:cpu ,cpu) (:step ,step) (:code ,code) (:memory ,memory) (:ran ,ran) (:pages ,pages) (:lost ,lost))
                  do (unless value (error "~A: ~S is needed" where key)))
            (find-isa isa)
            (unless (and (= (length pages) 2) (every #'integerp pages) (< (first pages) (second pages)) (= 0 (mod (first pages) 65536)))
              (error "~A: :pages ~S is not (FROM TO), FROM a multiple of 64 KiB" where pages))
            (when registers
              (unless (and (= (length (first registers)) 2) (rest registers)) (error "~A: :registers ~S is not ((READ WRITE) (N DEVICE) ...)" where registers))
              (loop for ((from) (next)) on (rest registers)
                    do (when (and next (<= next from)) (error "~A: the registers from ~D on come after those from ~D on" where next from))))
            (when (or clock window span idle-given leaves)
              (loop for (key value) in `((:clock ,clock) (:window ,window) (:span ,span) (:idle ,idle-given))
                    do (unless value (error "~A: ~S is needed too for a unit in windows of time" where key)))
              (unless (and (integerp window) (<= 1 window #xFFFF)) (error "~A: :window ~S is not from 1 to ~D" where window #xFFFF))
              (dolist (l leaves) (unit-left-check where l)))
            (let ((wmax (if work-max-p work-max-ns (and (integerp work-ns) (* 4 work-ns)))))
              (unit-meta-check where role work-ns wmax switches syncs)
              (let ((code (unit-place where (first code) (second code) (cddr code) '(:read :new)))
                    (memory (loop for (place bytes . kinds) in memory collect (unit-place where place bytes kinds '(:read :write)))))
                (unit-apart-check where (list* (list :code (first code) (+ (first code) (second code))) (cons :pages pages)
                                               (loop for (at bytes) in memory collect (list :memory at (+ at bytes)))))
                (setq *units*
                      (append (remove name *units* :key #'car :test #'same-name-p)
                              (list (list name :package (package-name *package*) :kind :isa
                                               :isa isa :cpu cpu :step step :code code :memory memory
                                               :registers registers :ran ran :pages pages :lost lost
                                               :clock clock :window window :span span :idle idle :apart apart :leaves leaves
                                               :role role :work-ns work-ns :work-max-ns wmax :switches switches
                                               :reads reads :writes writes :syncs syncs :pass-op pass-op)))))
              name)))))

  (defun unit-entry (name)
    (or (assoc name *units* :test #'same-name-p)
        (error "no unit ~A is declared (DEFUNIT); there are ~{~A~^, ~}" name (mapcar #'car *units*))))

  (defun unit-get (name key) (getf (cdr (unit-entry name)) key))

  (defun unit-kind (name)
    "the unit's kind: :ISA (guest-ISA processor) or :STREAM (host-function item queue)"
    (or (unit-get name :kind) :isa))

  (defun units-windowed () "the names of the units that a machine runs in windows of time, in order"
    (loop for (name . has) in *units* when (getf has :span) collect name))

  (defun units-stream () "the names of the stream units (:BODY item queues), in order"
    (loop for (name . has) in *units* when (eq (getf has :kind) :stream) collect name))

  (defun units-scheduled () "the names of all scheduled units (windowed ISA and stream units), in order: a place in it is the unit's number there"
    (loop for (name . has) in *units* when (or (getf has :span) (eq (getf has :kind) :stream)) collect name))

  (defun unit-role-code (name)
    "the +CC-ROLE-*+ runtime code for unit NAME's declared :ROLE"
    (case (unit-get name :role)
      (:latency +cc-role-latency+)
      (:io-wait +cc-role-io-wait+)
      (t +cc-role-compute+)))

  (defun unit-conc-tasks (&optional (main-work-ns 500000))
    "derive CORE:CONCPLAN tasks (main processor + all scheduled units) from DEFUNIT declarations"
    (cons (make-conc-task :id 0 :role :latency :work-ns main-work-ns :work-max-ns (* 2 main-work-ns)
                          :switches 1 :label "main")
          (loop for name in (units-scheduled)
                for id from 1
                for w = (or (unit-get name :work-ns) 50000)
                collect (make-conc-task :id id
                                        :role (or (unit-get name :role) :compute)
                                        :work-ns w
                                        :work-max-ns (max w (or (unit-get name :work-max-ns) (* 4 w)))
                                        :switches (or (unit-get name :switches) 1)
                                        :label (string-downcase (symbol-name name))))))

  (defun unit-conc-syncs ()
    "derive CORE:CONCPLAN syncpoints from declared :SYNCS on all scheduled units"
    (let ((out nil) (id 1))
      (dolist (name (units-scheduled))
        (dolist (s (unit-get name :syncs))
          (destructuring-bind (sname &key (wait-ns 10000) (wait-p99-ns nil p99-p) (waiters 1) (late-weight 2) fd-mux-p) s
            (push (make-conc-sync :id id
                                  :wait-ns wait-ns
                                  :wait-p99-ns (if p99-p wait-p99-ns (* 4 wait-ns))
                                  :waiters waiters
                                  :late-weight late-weight
                                  :fd-mux-p fd-mux-p
                                  :label (format nil "~(~A~).~(~A~)" name sname))
                  out)
            (incf id))))
      (nreverse out)))

  (defun unit-symbol (name fmt)
    "the symbol FMT, with the unit's name for its ~A, of the package that declares the unit NAME"
    (intern (format nil fmt (symbol-name (first (unit-entry name)))) (unit-get name :package)))

  (defun unit-read-form (device at)
    "what a read of DEVICE at AT gives"
    (let ((r (find-if (lambda (r) (member at (reg-offsets r))) (device-registers device))))
      (if r
          (reg-read-form device r (when (getf r :indexed) (floor (- at (getf r :offset)) (getf r :stride))))
          (getf (cdr (device-entry device)) :rest))))

  (defun unit-reads-place-p (form place)
    "is the register PLACE (DEVREG-PLACE) in FORM? One of several whose number FORM reckons is taken for each of them. What a
     function reads that FORM calls is not seen"
    (cond ((equal form place) t)
          ((atom form) nil)
          ((eq (car form) 'devreg) (unit-reads-place-p (apply #'devreg-place (cdr form)) place))
          ((and (eq (car form) 'aref) (consp place) (equal (second form) (second place)) (not (integerp (third form)))) t)
          (t (loop for l = form then (cdr l) while (consp l) thereis (unit-reads-place-p (car l) place)))))

  (defun unit-words (name)
    "see the header"
    (destructuring-bind (&optional functions &rest places) (unit-get name :registers)
      (let ((reads nil) (writes nil) (forms nil) (stores nil))
        (loop for ((from device) (next)) on places
              do (loop for at from 0 below (getf (cdr (device-entry device)) :size) by 4
                       for n from from
                       until (and next (>= n next))
                       do (unless (or (devreg-read-changes-p device at) (devreg-moves-p device at))
                            (push (list n) reads)
                            (push (list n (unit-read-form device at)) forms)
                            (let ((store (devreg-plain-store device at)))
                              (when (and store (equal (first store) (unit-read-form device at)))
                                (push (list n (first store)) stores)
                                (push (list n (second store)) writes))))))
        ;; a write in a run changes the copy of its own word alone: a register that gives another written one's bits is no word
        (loop for (n form) in forms
              do (when (loop for (m place) in stores thereis (and (/= m n) (unit-reads-place-p form place)))
                   (setq reads (remove n reads :key #'first) writes (remove n writes :key #'first))))
        (and functions (list (cons (first functions) (nreverse reads)) (cons (second functions) (nreverse writes))))))))

(defmacro defunit (name &rest options)
  (if (and (getf options :body) (not (getf options :isa)))
      `(eval-when (:compile-toplevel :load-toplevel :execute) (unit-declare ',name ',options))
      (flet ((own (fmt) (intern (format nil fmt (symbol-name name)))))
        (let ((runner (own "*~A-RUNNER*")) (until (own "*~A-HOST-UNTIL*"))
              (open (own "~A-UNIT-OPEN")) (steps (own "~A-UNIT-STEPS")) (home (own "~A-UNIT-HOME")) (close (own "~A-UNIT-CLOSE")))
          `(progn
             (eval-when (:compile-toplevel :load-toplevel :execute) (unit-declare ',name ',options))
             (declaim (type u8 ,runner) (type u64 ,until) (notinline ,open ,steps ,home ,close))
             (defparameter ,runner 0)
             (defparameter ,until 0)
             (define-run-variables ,runner ,until)
             (defun ,open (check) (declare (type u32 check) (ignore check)) 2)
             (defun ,steps (max) (declare (type u32 max) (ignore max)) 0)
             (defun ,home () nil)
             (defun ,close () nil))))))

(defmacro unit-steps (name max own)
  "at most MAX instructions of the unit NAME by who runs it -> how many ran; 0: the next one is its :STEP's. OWN is that on the
   host's own processor"
  `(if (= ,(unit-symbol name "*~A-RUNNER*") 1) (,(unit-symbol name "~A-UNIT-STEPS") ,max) ,own))

(defmacro unit-again (name)
  "the host's own processor has had its while: the other one is asked again"
  (let ((runner (unit-symbol name "*~A-RUNNER*")))
    `(when (and (= ,runner 2) (>= ,(unit-get name :ran) ,(unit-symbol name "*~A-HOST-UNTIL*"))) (setq ,runner 1))))

(defmacro unit-home (name)
  "a run's end: whoever looks at the unit between two of its runs finds it whole"
  `(if (= ,(unit-symbol name "*~A-RUNNER*") 1) (,(unit-symbol name "~A-UNIT-HOME")) (unit-again ,name)))

(defmacro units-rest ()
  "see the header"
  `(progn ,@(mapcar (lambda (name) (list (unit-symbol name "~A-THREAD-REST"))) (units-scheduled)) nil))
