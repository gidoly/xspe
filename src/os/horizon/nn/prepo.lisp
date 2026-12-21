;;;; prepo.lisp - nn::prepo without a prepo:u session: PlayReport rate-limited validation/clearing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/prepo.c and prepo.hook ([SCARLETNX]). *(UNVERIFIED)*

(in-package :os.horizon.nn)

(defconstant +rc-prepo-event-id-invalid+ #xA81)     ; 129-5
(defconstant +rc-prepo-send-limit+ #xC81)           ; 129-6
(defconstant +prepo-saves+ 900)
(defconstant +prepo-limit-ns+ 5400000000000)        ; 90 minutes in ns
(defconstant +prepo-event-id+ 32)

(declaim (type (unsigned-byte 64) *hook-sym-prepo-add*))
(defparameter *hook-sym-prepo-add* 0)

(defmacro def-prepo-rings ()
  `(progn
     (declaim (type (unsigned-byte 64) *prepo-saved* *prepo-sent*)
              (type (simple-array (unsigned-byte 64) (,+prepo-saves+)) *prepo-save-at* *prepo-sent-at*))
     (defparameter *prepo-saved* 0)
     (defparameter *prepo-sent* 0)
     (defparameter *prepo-save-at* (make-array ,+prepo-saves+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *prepo-sent-at* (make-array ,+prepo-saves+ :element-type '(unsigned-byte 64) :initial-element 0))))
(def-prepo-rings)

(defun prepo-reset ()
  (setq *prepo-saved* 0 *prepo-sent* 0)
  (dotimes (i +prepo-saves+)
    (setf (aref *prepo-save-at* i) 0 (aref *prepo-sent-at* i) 0))
  nil)

(defun prepo-event-id-ok-p (report)
  "event id at REPORT: 1..31 characters of 0-9, a-z, '_'"
  (declare (type (unsigned-byte 64) report))
  (when (= report 0) (return-from prepo-event-id-ok-p nil))
  (let ((n 0) (ok 1))
    (declare (type (unsigned-byte 32) n ok))
    (loop while (and (< n +prepo-event-id+) (= ok 1)) do
      (let ((ch (wr8 (+ report n))))
        (declare (type (unsigned-byte 8) ch))
        (when (= ch 0) (return))
        (unless (or (and (>= ch 48) (<= ch 57))
                    (and (>= ch 97) (<= ch 122))
                    (= ch 95))
          (setq ok 0))
        (setq n (+ n 1))))
    (and (= ok 1) (> n 0) (< n +prepo-event-id+))))

(defun prepo-restart (buffer capacity)
  "reset BUFFER to an empty MessagePack map (DE 00 00) when CAPACITY >= 3 -> bytes used"
  (declare (type (unsigned-byte 64) buffer capacity))
  (if (or (= buffer 0) (< capacity 3))
      0
      (progn (ww8 buffer #xDE) (ww8 (+ buffer 1) 0) (ww8 (+ buffer 2) 0) 3)))

(defun prepo-over-ring (send-p)
  "record a save (SEND-P 0) or send (SEND-P 1); T when 900 calls occurred within 90 minutes"
  (declare (type (unsigned-byte 8) send-p))
  (let* ((now (* (clock-now) 1000))
         (cnt (if (= send-p 0) *prepo-saved* *prepo-sent*))
         (ring (if (= send-p 0) *prepo-save-at* *prepo-sent-at*))
         (slot (mod cnt +prepo-saves+))
         (over (and (>= cnt +prepo-saves+) (<= (aref ring slot) now)
                    (< (- now (aref ring slot)) +prepo-limit-ns+))))
    (declare (type (unsigned-byte 64) now cnt slot))
    (unless over
      (setf (aref ring slot) now)
      (if (= send-p 0)
          (setq *prepo-saved* (+ cnt 1))
          (setq *prepo-sent* (+ cnt 1))))
    over))

(defhook nnprepo-save-unlimited "_ZN2nn5prepo10PlayReport4SaveEv"
  :family nn-prepo :ret :u32 :args ((report :addr))
  :key :sdk :lo #x000000 :hi #x090000 :layouts ((nn-prepo-play-report 0))
  (if (not (prepo-event-id-ok-p report))
      +rc-prepo-event-id-invalid+
      (progn
        (ww64 (+ report (field nn-prepo-play-report used))
              (prepo-restart (wr64 (+ report (field nn-prepo-play-report buffer)))
                             (wr64 (+ report (field nn-prepo-play-report capacity)))))
        0)))

(defhook nnprepo-save "_ZN2nn5prepo10PlayReport4SaveEv"
  :family nn-prepo :ret :u32 :args ((report :addr))
  :key :sdk :lo #x090000 :hi #x0F0000 :layouts ((nn-prepo-play-report 0))
  (if (prepo-over-ring 0)
      0
      (if (not (prepo-event-id-ok-p report))
          +rc-prepo-event-id-invalid+
          (progn
            (ww64 (+ report (field nn-prepo-play-report used))
                  (prepo-restart (wr64 (+ report (field nn-prepo-play-report buffer)))
                                 (wr64 (+ report (field nn-prepo-play-report capacity)))))
            0))))

(defhook nnprepo-save "_ZN2nn5prepo10PlayReport4SaveEv"
  :family nn-prepo :ret :u32 :args ((report :addr))
  :key :sdk :lo #x0F0000 :hi #xFFFFFFFF :layouts ((nn-prepo-play-report 1)))

(defhook nnprepo-save-user-unlimited "_ZN2nn5prepo10PlayReport4SaveERKNS_7account3UidE"
  :family nn-prepo :ret :u32 :args ((report :addr) (uid :addr))
  :key :sdk :lo #x000000 :hi #x090000 :layouts ((nn-prepo-play-report 0))
  (declare (ignore uid))
  (if (not (prepo-event-id-ok-p report))
      +rc-prepo-event-id-invalid+
      (progn
        (ww64 (+ report (field nn-prepo-play-report used))
              (prepo-restart (wr64 (+ report (field nn-prepo-play-report buffer)))
                             (wr64 (+ report (field nn-prepo-play-report capacity)))))
        0)))

(defhook nnprepo-save-user "_ZN2nn5prepo10PlayReport4SaveERKNS_7account3UidE"
  :family nn-prepo :ret :u32 :args ((report :addr) (uid :addr))
  :key :sdk :lo #x090000 :hi #x0F0000 :layouts ((nn-prepo-play-report 0))
  (declare (ignore uid))
  (if (prepo-over-ring 0)
      0
      (if (not (prepo-event-id-ok-p report))
          +rc-prepo-event-id-invalid+
          (progn
            (ww64 (+ report (field nn-prepo-play-report used))
                  (prepo-restart (wr64 (+ report (field nn-prepo-play-report buffer)))
                                 (wr64 (+ report (field nn-prepo-play-report capacity)))))
            0))))

(defhook nnprepo-save-user "_ZN2nn5prepo10PlayReport4SaveERKNS_7account3UidE"
  :family nn-prepo :ret :u32 :args ((report :addr) (uid :addr))
  :key :sdk :lo #x0F0000 :hi #xFFFFFFFF :layouts ((nn-prepo-play-report 1)))

(defhook nnprepo-send "_ZN2nn5prepo10PlayReport4SendERKNS_7account3UidE"
  :family nn-prepo :ret :void :args ((report :addr) (uid :addr))
  :key :sdk :lo #x0F0000 :hi #xFFFFFFFF :layouts ((nn-prepo-play-report 1) (nn-prepo-async-context 0))
  (declare (ignore uid))
  (let ((out (aref (a64-x cpu) 8)))
    (declare (type (unsigned-byte 64) out))
    (cond ((prepo-over-ring 1)
           (when (/= out 0)
             (ww64 (+ out (field nn-prepo-async-context object)) 0)
             (ww32 (+ out (field nn-prepo-async-context result)) +rc-prepo-send-limit+)))
          ((not (prepo-event-id-ok-p report))
           (hook-original cpu))
          (t
           (ww64 (+ report (field nn-prepo-play-report buffer)) 0)
           (when (/= out 0)
             (ww64 (+ out (field nn-prepo-async-context object)) 0)
             (ww32 (+ out (field nn-prepo-async-context result)) 0)))))
  nil)

(defhook nnprepo-add-session-id "_ZN2nn5prepo12AddSessionIdEPNS0_10PlayReportEPKc"
  :family nn-prepo :ret :u32 :args ((report :addr) (key :addr))
  :key :sdk :lo #x090000 :hi #xFFFFFFFF
  (if (and (/= *hook-sym-prepo-add* 0) (/= *hook-on-kcpu* 0))
      (let* ((kcpu (aref *k-cpu* *thr-current*))
             (sp (aref (a64-x kcpu) 31))
             (id (logand (wrap 64 (- sp 8)) (lognot 15))))
        (declare (type a64 kcpu) (type (unsigned-byte 64) sp id))
        (ww64 id 0)
        (setf (aref (a64-x kcpu) 31) id)
        (let ((ok (hook-call-guest *hook-sym-prepo-add* report key id 0))
              (res (wrap 32 (aref (a64-x kcpu) 0))))
          (declare (type (unsigned-byte 32) ok res))
          (setf (aref (a64-x kcpu) 31) sp)
          (if (/= ok 0) res 0)))
      0))

(defhook nnprepo-request-immediate-transmission "_ZN2nn5prepo28RequestImmediateTransmissionEv"
  :family nn-prepo :ret :u32 :args ()
  0)

(defhook nnprepo-get-transmission-status "_ZN2nn5prepo21GetTransmissionStatusEPNS0_18TransmissionStatusE"
  :family nn-prepo :ret :u32 :args ((status :addr))
  (when (/= status 0) (ww32 status 0))
  0)

(defhook nnprepo-ipc-initialize "_ZN2nn5prepo6detail3ipc10InitializeEv"
  :family nn-prepo :ret :void :args ()
  nil)

(defhook nnprepo-ipc-finalize "_ZN2nn5prepo6detail3ipc8FinalizeEv"
  :family nn-prepo :ret :void :args ()
  nil)
