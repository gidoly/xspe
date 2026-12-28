;;;; wait.lisp - the waits ctil knows: how strict each is, and how its time is spent.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A wait is declared once, with the clock it is measured on (microseconds):
;;;;
;;;;   (defwait guest-sleep :clock host-sched-usec :strength :weak)
;;;;   (defwait device-delay :clock host-sched-usec :strength :strong)
;;;;
;;;;   (wait-until (guest-sleep) deadline)    until the clock reads DEADLINE
;;;;   (wait-for (guest-sleep) usec)          USEC from where the wait starts
;;;;
;;;; :strong (a device's timing, an ATA PIO poll): as written. The clock is read
;;;; where the form is, nothing moves across the wait, and it never ends before
;;;; its deadline nor later than one turn of a loop on the time-stamp counter.
;;;;
;;;; :weak (the HLE's waits): it may start before the work before it and end
;;;; after its deadline, so that less of the host's time is lost. ctil moves the
;;;; clock read of a WAIT-FOR up to the head of the body it is in when the forms
;;;; before it read no clock, wait for nothing and call no host function but
;;;; those LOCK-FREE-HOSTS lists (tools/btil/src/lower.c, "weak waits"): the
;;;; wait and that work then overlap. Only the description's own forms are
;;;; moved over, never guest code.
;;;;
;;;; How the time is spent is chosen among candidates, each priced (WAIT-PLAN):
;;;;
;;;;   sleep          the OS's sleep: no CPU, late by what the resolute measured
;;;;   spin pause     a loop of lfence, rdtsc, pause: the core busy, late by up
;;;;                  to one turn
;;;;   spin mwaitx    a loop of lfence, rdtsc, monitorx and mwaitx with its timer
;;;;                  (AMD): the core idle between the reads
;;;;   sleep + spin   the sleep until the OS's lateness before the deadline,
;;;;                  then a spin
;;;;
;;;; A candidate costs its lateness times the wait's :late-weight plus the CPU
;;;; time it keeps busy, in nanoseconds (a strong wait's weight makes lateness
;;;; dearer than any CPU). The turns are the host cost model's (core's generic
;;;; kinds :pause, :timestamp, :fence and :timedwait, resolved through
;;;; DEFCOSTKINDS and :kinds) at the model's declared clock (:wait-clock-mhz
;;;; or :clock-mhz); a model with no declared clock prices no spin.

(in-package :core)

(defvar *ctil-waits* nil
  "The waits: ((name :clock f :strength k :late-weight w) ...).")

(defconstant wait-way-sleep 1)          ; the OS's sleep
(defconstant wait-way-spin-pause 2)     ; a loop of lfence, rdtsc, pause
(defconstant wait-way-spin-mwaitx 3)    ; a loop of lfence, rdtsc, monitorx, mwaitx
(defconstant wait-way-sleep-pause 4)    ; the sleep, then the pause loop
(defconstant wait-way-sleep-mwaitx 5)   ; the sleep, then the mwaitx loop

(defconstant wait-strong-late-weight 1000000) ; a nanosecond late costs a millisecond of CPU

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun find-wait (name form)
    (or (assoc name *ctil-waits* :test #'same-name-p)
        (error "~S: no wait ~S is declared (DEFWAIT)" form name)))

  (defun wait-weak-p (name form)
    (eq (getf (cdr (find-wait name form)) :strength) :weak))

  (defun wait-clock-mhz (model)
    "the clock in MHz of CPU cost model MODEL from its declarative properties
     (:wait-clock-mhz or :clock-mhz), or nil when the model declares neither"
    (let ((v (and model (or (cost-model-prop model :wait-clock-mhz nil)
                            (cost-model-prop model :clock-mhz nil)))))
      (and (numberp v) (> v 0) (round v))))

  (defun wait-kind-entry (model kind)
    "the cost entry of wait operation KIND (:fence, :timestamp, :pause,
     :timedwait, or a direct class) in MODEL, resolving through DEFCOSTKINDS
     and :kinds"
    (when model
      (or (cost-class-entry model kind)
          (let* ((map (cdr (assoc (costm-isa model) *cost-kinds*)))
                 (row (and map (assoc kind (getf map :rows)))))
            (and row (cost-class-entry model (second row))))
          (let* ((kinds (or (getf (costm-props model) :kinds)
                            (let ((g (find-cost-model 'generic-cpu nil)))
                              (and g (getf (costm-props g) :kinds)))))
                 (row (and kinds (assoc kind kinds))))
            (loop for c in (cdr row)
                  for e = (cost-class-entry model c)
                  when e return e)))))

  (defun wait-turn-cycles (kinds)
    "the cycles of one turn made of KINDS in the host's model (their
     reciprocal throughputs), or nil"
    (let ((model (and *cost-cpu* (find-cost-model *cost-cpu* nil))) (sum 0))
      (dolist (k kinds sum)
        (let ((e (wait-kind-entry model k)))
          (unless e (return nil))
          (setq sum (+ sum (cost-rtp e)))))))

  (defun wait-prices ()
    "-> (pause-ns mwaitx-ns mwaitx-busy-permille mhz) for the host's model: a
     turn of each spin in nanoseconds (0: that spin is not priced) and the
     share of a timed-wait turn the core is busy"
    (let* ((model (and *cost-cpu* (find-cost-model *cost-cpu* nil)))
           (mhz (wait-clock-mhz model))
           (read (wait-turn-cycles '(:fence :timestamp)))
           (pause (wait-turn-cycles '(:fence :timestamp :pause)))
           (mwaitx (wait-turn-cycles '(:fence :timestamp :timedwait))))
      (if (and mhz read)
          (list (if pause (ceiling (* 1000 pause) mhz) 0)
                (if mwaitx (ceiling (* 1000 mwaitx) mhz) 0)
                (if mwaitx (ceiling (* 1000 read) mwaitx) 1000)
                mhz)
          (list 0 0 1000 0)))))

(defmacro defwait (name &key clock (strength :strong) late-weight)
  (unless (member strength '(:strong :weak))
    (error "DEFWAIT ~S: the strength ~S is not :strong or :weak" name strength))
  (unless clock
    (error "DEFWAIT ~S: no :clock (a host function that reads microseconds)" name))
  (let ((w (or late-weight (if (eq strength :strong) wait-strong-late-weight 1))))
    (unless (and (integerp w) (<= 1 w wait-strong-late-weight))
      (error "DEFWAIT ~S: :late-weight ~S is not a whole number from 1 to ~D" name late-weight
             wait-strong-late-weight))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *ctil-waits*
             (cons (list ',name :clock ',clock :strength ,strength :late-weight ,w)
                   (remove ',name *ctil-waits* :key #'car :test #'same-name-p)))
       ',name)))

(defmacro wait-price ((name) key)
  "a constant of the wait NAME's plan: :late-weight, :pause-ns, :mwaitx-ns,
   :mwaitx-busy or :mhz"
  (let ((w (find-wait name `(wait-price (,name) ,key))))
    (destructuring-bind (pause mwaitx busy mhz) (wait-prices)
      (ecase key
        (:late-weight (getf (cdr w) :late-weight))
        (:pause-ns pause)
        (:mwaitx-ns mwaitx)
        (:mwaitx-busy busy)
        (:mhz mhz)))))

(defmacro wait-until ((name) deadline)
  (let ((w (find-wait name `(wait-until (,name)))) (d (gensym "DEADLINE")) (now (gensym "NOW")))
    `(let ((,d ,deadline) (,now (,(getf (cdr w) :clock))))
       (declare (type (unsigned-byte 64) ,d ,now))
       (when (> ,d ,now)
         (let ((ns (* 1000 (min (- ,d ,now) #xFFFFFFFF))))
           (declare (type (unsigned-byte 64) ns))
           (host-wait-run ns (wait-plan ns (wait-price (,name) :late-weight) (host-wait-late)
                                        (wait-price (,name) :pause-ns) (wait-price (,name) :mwaitx-ns)
                                        (wait-price (,name) :mwaitx-busy))
                          (wait-price (,name) :mhz))))
       nil)))

;; ctil moves the clock read of a weak one up (lower.c, "weak waits"); the
;; macro is what it lowers in place
(defmacro wait-for ((name) usec)
  (let ((w (find-wait name `(wait-for (,name)))))
    `(wait-until (,name) (+ (,(getf (cdr w) :clock)) ,usec))))

(defun wait-plan (ns late-weight late pause-ns mwaitx-ns mwaitx-busy)
  "-> the WAIT-WAY- that waits NS nanoseconds at the least cost: lateness x
   LATE-WEIGHT plus the CPU kept busy. LATE is how late the OS's sleep ends,
   PAUSE-NS and MWAITX-NS a turn of each spin (0: not priced), MWAITX-BUSY the
   share of a mwaitx turn the core works, in thousandths. A tie keeps the
   candidate tried first: sleep, spin pause, sleep + pause, spin mwaitx,
   sleep + mwaitx"
  (declare (type (unsigned-byte 64) ns late) (type (unsigned-byte 32) late-weight pause-ns mwaitx-ns mwaitx-busy))
  (let* ((late (min late #xFFFFFFFF))
         (ns (min ns #xFFFFFFFFFF))
         (best wait-way-sleep)
         (cost (* late-weight late))
         (c 0))
    (declare (type (unsigned-byte 64) late ns best cost c))
    (unless (= pause-ns 0)
      (setq c (+ ns (* late-weight (floor pause-ns 2))))
      (when (< c cost) (setq best wait-way-spin-pause cost c))
      (when (> ns late)
        (setq c (+ late (* late-weight (floor pause-ns 2))))
        (when (< c cost) (setq best wait-way-sleep-pause cost c))))
    (unless (= mwaitx-ns 0)
      (setq c (+ (floor (* ns mwaitx-busy) 1000) (* late-weight (floor mwaitx-ns 2))))
      (when (< c cost) (setq best wait-way-spin-mwaitx cost c))
      (when (> ns late)
        (setq c (+ (floor (* late mwaitx-busy) 1000) (* late-weight (floor mwaitx-ns 2))))
        (when (< c cost) (setq best wait-way-sleep-mwaitx cost c))))
    best))

;; how late the OS's sleep ends on this host, nanoseconds (the resolute
;; measures it once); the reference has no real time
(defhost host-wait-late () (unsigned-byte 64)
  0)

;; wait NS nanoseconds by WAY (WAIT-WAY-), the spins reading the time-stamp
;; counter at MHZ ticks a microsecond
(defhost host-wait-run ((ns (unsigned-byte 64)) (way (unsigned-byte 8)) (mhz (unsigned-byte 32))) nil
  nil)

(lock-free-hosts host-wait-late)
(host-does :thread-join host-wait-run)

;;; GPU-thread wide-memory fault mailbox (tools/ctil/resolute/common/gpuown_mbox.h):
;;; hands guest-CPU wide-memory page faults off to the GPU thread in host-thread mode
;;; (handling inline when self-thread, deterministic, or caller holds sched_lock while GPU is idle).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(host-gpuown-mbox-arm
            host-gpuown-mbox-enter-gpu
            host-gpuown-mbox-leave-gpu
            host-gpuown-mbox-pending-p
            host-gpuown-mbox-submit
            host-gpuown-mbox-take
            host-gpuown-mbox-pa
            host-gpuown-mbox-write
            host-gpuown-mbox-reply)))

(defhost host-gpuown-mbox-arm ((unit-who (unsigned-byte 32)) (on (unsigned-byte 8))) nil
  nil)
(defhost host-gpuown-mbox-enter-gpu () nil
  nil)
(defhost host-gpuown-mbox-leave-gpu () (unsigned-byte 32)
  0)
(defhost host-gpuown-mbox-pending-p () (unsigned-byte 32)
  0)
(defhost host-gpuown-mbox-submit ((pa (unsigned-byte 64)) (is-write (unsigned-byte 32))) (unsigned-byte 32)
  2)
(defhost host-gpuown-mbox-take () (unsigned-byte 32)
  0)
(defhost host-gpuown-mbox-pa () (unsigned-byte 64)
  0)
(defhost host-gpuown-mbox-write () (unsigned-byte 32)
  0)
(defhost host-gpuown-mbox-reply ((res (unsigned-byte 32))) nil
  nil)
(lock-free-hosts host-gpuown-mbox-arm host-gpuown-mbox-enter-gpu host-gpuown-mbox-leave-gpu
                 host-gpuown-mbox-pending-p host-gpuown-mbox-submit host-gpuown-mbox-take
                 host-gpuown-mbox-pa host-gpuown-mbox-write host-gpuown-mbox-reply)

;;; Lightweight lock-free 4 KiB physical wide-memory write-watch (PAGE_READONLY / PROT_READ).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(host-wmem-watch-supported
            host-wmem-watch-arm
            host-wmem-watch-clock
            host-wmem-watch-written-since-p
            host-wmem-watch-note-write
            host-wmem-watch-reset)))

(defhost host-wmem-watch-supported () (unsigned-byte 32)
  0)
(defhost host-wmem-watch-arm ((pa (unsigned-byte 64)) (bytes (unsigned-byte 64))) (signed-byte 32)
  -1)
(defhost host-wmem-watch-clock () (unsigned-byte 64)
  1)
(defhost host-wmem-watch-written-since-p ((pa (unsigned-byte 64)) (bytes (unsigned-byte 64)) (since (unsigned-byte 64)))
  (unsigned-byte 32)
  1)
(defhost host-wmem-watch-note-write ((pa (unsigned-byte 64)) (bytes (unsigned-byte 64))) nil
  nil)
(defhost host-wmem-watch-reset () nil
  nil)
(lock-free-hosts host-wmem-watch-supported host-wmem-watch-arm host-wmem-watch-clock
                 host-wmem-watch-written-since-p host-wmem-watch-note-write host-wmem-watch-reset)
