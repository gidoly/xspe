;;;; winbody.lisp - Win32 platform shared host state and constant/no-op DEFHOST bodies.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declares state shared with tools/ctil/resolute/win32/win32.c once in Lisp via DEFINE-HOST-VAR
;;;; (sched_held, code_chain, control_arg) and folds Win32 constants and no-ops
;;;; directly into the lowered kit.

(in-package :core)

(declaim (type u8 *host-sched-held*)
         (type u64 *host-control-arg*)
         (type host-code-chain *host-code-chain*))

(defvar *host-sched-held* 0)
(define-host-var *host-sched-held* "sched_held" :tls t)

(defvar *host-code-chain* (make-host-code-chain))
(define-host-var *host-code-chain* "code_chain" :tls t)

(defvar *host-control-arg* 0)
(define-host-var *host-control-arg* "control_arg")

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
(defhost-if "HOST-CONTROL-ARG" () *host-control-arg*)

;; Win32 constants and no-ops.
(defhost-if "HOST-STOP-REQUESTED" () 0)
(defhost-if "HOST-MEM-GUARD" (ea size on) -1)
(defhost-if "HOST-FS-NAME-MAX" () 255)
(defhost-if "HOST-HAND-CLOSE" () 0)
(defhost-if "HOST-SYNTH-OPEN" (chip) 0)
(defhost-if "HOST-SYNTH-PENDING" () 0)
(defhost-if "HOST-SYNTH-WRITE" (reg val frame) nil)
(defhost-if "HOST-FILE-CHMOD-EXEC" (path len) 0)
(defhost-if "HOST-FMEM-DISPLAY" (from size) nil)

;;; ---- local time offset via Win32 TZ APIs (#4166) -----------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun wb-abi-get (key)
    (let ((m (find-model 'host-os nil)))
      (and m (getf (getf m :abi) key))))
  (defun wb-has-tz-p ()
    (and (wb-abi-get :tzi-size) (wb-abi-get :tzi-bias-off)
         (wb-abi-get :tzi-std-bias-off) (wb-abi-get :tzi-dst-bias-off))))

(declaim (type u8 *win-tz-said*))
(defvar *win-tz-said* 0)

(defmacro wb-define-local-offset ()
  (if (wb-has-tz-p)
      (let* ((tzi-sz (wb-abi-get :tzi-size))
             (bias-off (wb-abi-get :tzi-bias-off))
             (std-off (wb-abi-get :tzi-std-bias-off))
             (dst-off (wb-abi-get :tzi-dst-bias-off)))
        `(progn
           (defos-call win-get-tzi "GetTimeZoneInformation" ((tzi :ptr)) u32 :conv :stdcall :effects (:writes t))
           (declaim (type (simple-array u8 (,tzi-sz)) *win-tz-buf*))
           (defvar *win-tz-buf* (make-array ,tzi-sz :element-type 'u8 :initial-element 0))
           (define-tls *win-tz-buf*)
           (define-aligned *win-tz-buf* 8)
           (defhost-if "HOST-LOCAL-OFFSET" (utc-sec)
             (if (or (< utc-sec -11644473600) (> utc-sec 253402300799))
                 0
                 (let* ((p-tzi (host-buf-addr *win-tz-buf* 0))
                        (tz-id (win-get-tzi p-tzi)))
                   (declare (type u64 p-tzi) (type u32 tz-id))
                   (if (= tz-id #xFFFFFFFF)
                       (progn
                         (when (= *win-tz-said* 0)
                           (setq *win-tz-said* 1)
                           (host-write-string "time: GetTimeZoneInformation failed: using UTC (0)")
                           (host-newline))
                         0)
                       (let* ((bias (sext 32 (host-peek32 (+ p-tzi ,bias-off))))
                              (std-bias (sext 32 (host-peek32 (+ p-tzi ,std-off))))
                              (dst-bias (sext 32 (host-peek32 (+ p-tzi ,dst-off))))
                              (dst (if (= tz-id 2) 1 0))
                              (off-sec (- (* (+ bias (if (= dst 1) dst-bias std-bias)) 60))))
                         (declare (type s64 bias std-bias dst-bias off-sec) (type u8 dst))
                         (sext 64 (logior (logand (wrap 64 off-sec) #xFFFFFFFF)
                                          (if (/= dst 0) (ash 1 32) 0))))))))))
      '(defhost-if "HOST-LOCAL-OFFSET" (utc-sec)
         (when (= *win-tz-said* 0)
           (setq *win-tz-said* 1)
           (host-write-string "time: this host cannot report its local time offset: using UTC (0)")
           (host-newline))
         0)))

(wb-define-local-offset)
