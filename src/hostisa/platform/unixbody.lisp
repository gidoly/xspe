;;;; unixbody.lisp - Unix platform shared host state and constant/no-op DEFHOST bodies.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declares state shared with tools/ctil/resolute/unix/unix.c once in Lisp via DEFINE-HOST-VAR
;;;; (stop_signal, sched_held, code_chain, dev_last_errno, control_arg) so the kit reads/writes
;;;; those fields inline without crossing a C function boundary, and folds Unix-side constants
;;;; and no-ops directly at lowering time.

(in-package :core)

(declaim (type s32 *host-stop-signal* *host-dev-last-errno*)
         (type u8 *host-sched-held*)
         (type u64 *host-control-arg*)
         (type host-code-chain *host-code-chain*))

(defvar *host-stop-signal* 0)
(define-host-var *host-stop-signal* "stop_signal" :volatile t)

(defvar *host-sched-held* 0)
(define-host-var *host-sched-held* "sched_held" :tls t)

(defvar *host-code-chain* (make-host-code-chain))
(define-host-var *host-code-chain* "code_chain" :tls t)

(defvar *host-dev-last-errno* 0)
(define-host-var *host-dev-last-errno* "dev_last_errno")

(defvar *host-control-arg* 0)
(define-host-var *host-control-arg* "control_arg")

(defhost-if "HOST-STOP-REQUESTED" () *host-stop-signal*)
(defhost-if "HOST-SCHED-HELD" () *host-sched-held*)
(defhost-if "HOST-REC-PENDING-SET" (cell pc gen)
  (setf (host-code-chain-pending-cell *host-code-chain*) cell
        (host-code-chain-pending-pc *host-code-chain*) pc
        (host-code-chain-pending-gen *host-code-chain*) gen)
  nil)
(defhost-if "HOST-REC-PENDING-CELL" () (host-code-chain-pending-cell *host-code-chain*))
(defhost-if "HOST-REC-PENDING-PC" () (host-code-chain-pending-pc *host-code-chain*))
(defhost-if "HOST-REC-PENDING-GEN" () (host-code-chain-pending-gen *host-code-chain*))
(defhost-if "HOST-CODE-CHAIN-NATIVE" () (host-code-chain-native *host-code-chain*))
(defhost-if "HOST-CODE-CHAIN-PROBED" () (host-code-chain-probed *host-code-chain*))
(defhost-if "HOST-CODE-CHAIN-RAS-SET" (p)
  (setf (host-code-chain-ras *host-code-chain*) p)
  nil)
(defhost-if "HOST-CODE-LINK-PROBE-SET" (cell v) nil)
(defhost-if "HOST-DEV-ERRNO" () *host-dev-last-errno*)
(defhost-if "HOST-CONTROL-ARG" () *host-control-arg*)

;; Unix has no hardware OPL FM synth chip (only DOS oplhost.c does).
(defhost-if "HOST-SYNTH-OPEN" (chip) 0)
(defhost-if "HOST-SYNTH-PENDING" () 0)
(defhost-if "HOST-SYNTH-WRITE" (reg val frame) nil)

;;; ---- local time offset via localtime_r (#4166) -------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ux-abi-get (key)
    (let ((m (find-model 'host-os nil)))
      (and m (getf (getf m :abi) key))))
  (defun ux-has-tm-gmtoff-p ()
    (and (ux-abi-get :time-t-size) (ux-abi-get :tm-size)
         (ux-abi-get :tm-isdst-off) (ux-abi-get :tm-gmtoff-off)
         (ux-abi-get :tm-gmtoff-size))))

(declaim (type u8 *unix-tz-said*))
(defvar *unix-tz-said* 0)

(defmacro ux-define-local-offset ()
  (if (ux-has-tm-gmtoff-p)
      (let ((tt-sz (ux-abi-get :time-t-size))
            (tm-sz (ux-abi-get :tm-size))
            (isdst-off (ux-abi-get :tm-isdst-off))
            (gmtoff-off (ux-abi-get :tm-gmtoff-off))
            (gmtoff-sz (ux-abi-get :tm-gmtoff-size)))
        `(progn
           (defos-call unix-localtime-r "localtime_r" ((timep :ptr) (result :ptr)) :ptr :effects (:writes t))
           (declaim (type (simple-array u8 (,(+ 16 tm-sz))) *unix-tz-buf*))
           (defvar *unix-tz-buf* (make-array ,(+ 16 tm-sz) :element-type 'u8 :initial-element 0))
           (define-tls *unix-tz-buf*)
           (define-aligned *unix-tz-buf* 16)
           (defhost-if "HOST-LOCAL-OFFSET" (utc-sec)
             ,(let ((body `(let ((tp (host-buf-addr *unix-tz-buf* 0))
                                 (mp (host-buf-addr *unix-tz-buf* 16)))
                             (declare (type u64 tp mp))
                             ,(if (= tt-sz 8)
                                  '(host-poke64 tp (wrap 64 utc-sec))
                                  '(host-poke32 tp (wrap 32 utc-sec)))
                             (let ((res (unix-localtime-r tp mp)))
                               (declare (type u64 res))
                               (if (= res 0)
                                   (progn
                                     (when (= *unix-tz-said* 0)
                                       (setq *unix-tz-said* 1)
                                       (host-write-string "time: localtime_r failed: using UTC (0)")
                                       (host-newline))
                                     0)
                                   (let ((gmtoff ,(if (= gmtoff-sz 8)
                                                      `(sext 64 (host-peek64 (+ mp ,gmtoff-off)))
                                                      `(sext 32 (host-peek32 (+ mp ,gmtoff-off)))))
                                         (isdst (sext 32 (host-peek32 (+ mp ,isdst-off)))))
                                     (declare (type s64 gmtoff isdst))
                                     (sext 64 (logior (logand (wrap 64 gmtoff) #xFFFFFFFF)
                                                      (if (> isdst 0) (ash 1 32) 0)))))))))
                (if (= tt-sz 4)
                    `(if (or (< utc-sec -2147483648) (> utc-sec 2147483647))
                         0
                         ,body)
                    body)))))
      '(defhost-if "HOST-LOCAL-OFFSET" (utc-sec)
         (when (= *unix-tz-said* 0)
           (setq *unix-tz-said* 1)
           (host-write-string "time: this host cannot report its local time offset: using UTC (0)")
           (host-newline))
         0)))

(ux-define-local-offset)
