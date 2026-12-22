;;;; cecd.lisp - cecd:u and cecd:s, StreetPass / Chance Encounter Communications (in-memory box store).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("CECD Services") and Azahar's core/hle/service/cecd/cecd.cpp
;;;; [AZAHAR] (unverified on a console):
;;;;
;;;;   * Two real kernel events: CecInfoEventHandle (#x0F) and
;;;;     ChangeStateEventHandle (#x10), signalled on Start (#x0B) / Stop (#x0C).
;;;;   * In-memory StreetPass file store (8 slots x 256 bytes, keyed by
;;;;     program_id and path_type) backing Open/Read/Write, OpenAndWrite (#x11),
;;;;     OpenAndRead (#x12), and Delete (#x08) so commercial titles can create,
;;;;     read back, and delete StreetPass boxes and outbox/inbox metadata.
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::cecd" :services ("cecd:u" "cecd:s") :commands ())

(defconstant +cecd-max-slots+ 8)
(defconstant +cecd-slot-cap+ 256)
(defconstant +cecd-state-idle+ 1)
(defconstant +cecd-state-active+ 2)

(declaim (type u32 *cecd-state* *cecd-info-event* *cecd-change-event* *cecd-open-slot* *cecd-open-pos*)
         (type (simple-array u8 (8)) *cecd-slot-used*)
         (type (simple-array u32 (8)) *cecd-slot-prog* *cecd-slot-type* *cecd-slot-len*)
         (type (simple-array u8 (2048)) *cecd-slot-data*))

(defparameter *cecd-state* 1)
(defparameter *cecd-info-event* 0)
(defparameter *cecd-change-event* 0)
(defparameter *cecd-open-slot* 8)
(defparameter *cecd-open-pos* 0)
(defparameter *cecd-slot-used* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *cecd-slot-prog* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *cecd-slot-type* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *cecd-slot-len* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *cecd-slot-data* (make-array 2048 :element-type 'u8 :initial-element 0))

(defun cecd-reset ()
  (setq *cecd-state* +cecd-state-idle+ *cecd-info-event* 0 *cecd-change-event* 0
        *cecd-open-slot* +cecd-max-slots+ *cecd-open-pos* 0)
  (dotimes (i +cecd-max-slots+)
    (setf (aref *cecd-slot-used* i) 0 (aref *cecd-slot-prog* i) 0
          (aref *cecd-slot-type* i) 0 (aref *cecd-slot-len* i) 0))
  (dotimes (i 2048) (setf (aref *cecd-slot-data* i) 0))
  nil)

(defun cecd-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun cecd-find-slot (prog ptype)
  (declare (type u32 prog ptype))
  (let ((found +cecd-max-slots+))
    (declare (type u32 found))
    (dotimes (i +cecd-max-slots+)
      (when (and (= found +cecd-max-slots+)
                 (= (aref *cecd-slot-used* i) 1)
                 (= (aref *cecd-slot-prog* i) prog)
                 (= (aref *cecd-slot-type* i) ptype))
        (setq found i)))
    found))

(defun cecd-alloc-slot (prog ptype)
  (declare (type u32 prog ptype))
  (let ((idx (cecd-find-slot prog ptype)))
    (declare (type u32 idx))
    (when (= idx +cecd-max-slots+)
      (dotimes (i +cecd-max-slots+)
        (when (and (= idx +cecd-max-slots+) (= (aref *cecd-slot-used* i) 0))
          (setq idx i)))
      (unless (= idx +cecd-max-slots+)
        (setf (aref *cecd-slot-used* idx) 1
              (aref *cecd-slot-prog* idx) prog
              (aref *cecd-slot-type* idx) ptype
              (aref *cecd-slot-len* idx) 0)))
    idx))

(defun cecd-event-handle (which)
  "0: CecInfoEvent, 1: ChangeStateEvent"
  (declare (type u32 which))
  (let ((o (if (= which 0) *cecd-info-event* *cecd-change-event*)))
    (declare (type u32 o))
    (when (= o 0)
      (setq o (event-new 0))
      (if (= which 0) (setq *cecd-info-event* o) (setq *cecd-change-event* o)))
    (let ((h (copy-handle o)))
      (declare (type u32 h))
      (if (= h 0) (ipc-error +r-out-of-handles+)
          (progn (cecd-reply 1 2) (out 2 0) (out 3 h)))))
  nil)

(defun cecd-write-slot (idx ea size)
  (declare (type u32 idx ea size))
  (let ((n (min size +cecd-slot-cap+)) (base (* idx +cecd-slot-cap+)))
    (declare (type u32 n base))
    (unless (= ea 0)
      (dotimes (i n)
        (setf (aref *cecd-slot-data* (+ base i)) (rd8 (+ ea i)))))
    (setf (aref *cecd-slot-len* idx) n)
    n))

(defun cecd-read-slot (idx ea size)
  (declare (type u32 idx ea size))
  (let ((n (min size (aref *cecd-slot-len* idx))) (base (* idx +cecd-slot-cap+)))
    (declare (type u32 n base))
    (unless (= ea 0)
      (dotimes (i n)
        (wr8 (+ ea i) (aref *cecd-slot-data* (+ base i)))))
    n))

(defun cecd-cmd-open ()
  ;; (in 1)=program_id, (in 2)=path_type, (in 3)=open_flag -> (ok, file_size)
  (let* ((prog (in 1)) (ptype (in 2)) (flag (in 3))
         (idx (if (/= (logand flag #x04) 0) (cecd-alloc-slot prog ptype) (cecd-find-slot prog ptype))))
    (declare (type u32 prog ptype flag idx))
    (if (= idx +cecd-max-slots+)
        (ipc-error +r-not-found+)
        (progn
          (setq *cecd-open-slot* idx *cecd-open-pos* 0)
          (cecd-reply 2 0)
          (out 2 (aref *cecd-slot-len* idx)))))
  nil)

(defun cecd-cmd-read ()
  ;; (in 1)=size, (in 2)=buf_desc, (in 3)=buf_addr -> (ok, read_size)
  (let ((sz (in 1)) (ea (in 3)))
    (declare (type u32 sz ea))
    (if (= *cecd-open-slot* +cecd-max-slots+)
        (ipc-error +r-invalid-state+)
        (let ((n (cecd-read-slot *cecd-open-slot* ea sz)))
          (declare (type u32 n))
          (cecd-reply 2 0)
          (out 2 n))))
  nil)

(defun cecd-cmd-write ()
  ;; (in 1)=size, (in 2)=buf_desc, (in 3)=buf_addr -> (ok)
  (let ((sz (in 1)) (ea (in 3)))
    (declare (type u32 sz ea))
    (if (= *cecd-open-slot* +cecd-max-slots+)
        (ipc-error +r-invalid-state+)
        (progn
          (cecd-write-slot *cecd-open-slot* ea sz)
          (cecd-reply 1 0))))
  nil)

(defun cecd-cmd-delete ()
  ;; (in 1)=program_id, (in 2)=path_type -> (ok)
  (let ((idx (cecd-find-slot (in 1) (in 2))))
    (declare (type u32 idx))
    (unless (= idx +cecd-max-slots+)
      (setf (aref *cecd-slot-used* idx) 0 (aref *cecd-slot-len* idx) 0)
      (when (= *cecd-open-slot* idx) (setq *cecd-open-slot* +cecd-max-slots+)))
    (cecd-reply 1 0))
  nil)

(defun cecd-cmd-open-and-write ()
  ;; (in 1)=buf_size, (in 2)=program_id, (in 3)=path_type, (in 4)=open_flag, (in 5)=pid_desc, (in 6)=pid,
  ;; (in 7)=buf_desc, (in 8)=buf_addr
  (let* ((sz (in 1)) (prog (in 2)) (ptype (in 3)) (ea (in 8))
         (idx (cecd-alloc-slot prog ptype)))
    (declare (type u32 sz prog ptype ea idx))
    (if (= idx +cecd-max-slots+)
        (ipc-error +r-out-of-memory+)
        (progn
          (cecd-write-slot idx ea sz)
          (cecd-reply 1 0))))
  nil)

(defun cecd-cmd-open-and-read ()
  ;; (in 1)=buf_size, (in 2)=program_id, (in 3)=path_type, (in 4)=open_flag, (in 5)=pid_desc, (in 6)=pid,
  ;; (in 7)=buf_desc, (in 8)=buf_addr -> (ok, read_size)
  (let* ((sz (in 1)) (prog (in 2)) (ptype (in 3)) (ea (in 8))
         (idx (cecd-find-slot prog ptype)))
    (declare (type u32 sz prog ptype ea idx))
    (if (= idx +cecd-max-slots+)
        (ipc-error +r-not-found+)
        (let ((n (cecd-read-slot idx ea sz)))
          (declare (type u32 n))
          (cecd-reply 2 0)
          (out 2 n))))
  nil)

(defun cecd-run ()
  (case *ipc-cmd*
    (#x01 (cecd-cmd-open))                                                     ; OpenRawFile
    (#x02 (cecd-cmd-read))                                                     ; ReadRawFile
    ((#x03 #x04) (cecd-reply 2 0))                                             ; ReadMessage / WithHMAC
    (#x05 (cecd-cmd-write))                                                    ; WriteRawFile
    ((#x06 #x07) (cecd-reply 1 0))                                             ; WriteMessage / WithHMAC
    (#x08 (cecd-cmd-delete))                                                   ; Delete
    ((#x09 #x0A) (cecd-reply 1 0))                                             ; SetData / ReadData
    (#x0B (setq *cecd-state* +cecd-state-active+)                              ; Start
          (unless (= *cecd-change-event* 0) (signal-obj *cecd-change-event*))
          (cecd-reply 1 0))
    (#x0C (setq *cecd-state* +cecd-state-idle+)                                ; Stop
          (unless (= *cecd-change-event* 0) (signal-obj *cecd-change-event*))
          (cecd-reply 1 0))
    (#x0D (let ((sz (in 1)) (ea (in 4)))                                       ; GetCecInfoBuffer
            (declare (type u32 sz ea))
            (unless (or (= ea 0) (= sz 0)) (host-mem-zero ea (min sz #x1000)))
            (cecd-reply 1 0)))
    (#x0E (cecd-reply 2 0) (out 2 *cecd-state*))                               ; GetCecdState
    (#x0F (cecd-event-handle 0))                                               ; GetCecInfoEventHandle
    (#x10 (cecd-event-handle 1))                                               ; GetChangeStateEventHandle
    (#x11 (cecd-cmd-open-and-write))                                           ; OpenAndWrite
    (#x12 (cecd-cmd-open-and-read))                                            ; OpenAndRead
    (#x1E (cecd-reply 2 0))                                                    ; GetEventLog
    (#x1F (cecd-reply 2 0))                                                    ; GetEventLogStart
    (t (ipc-unknown (iface-of "xspe::ctr::cecd") *ipc-cmd*)))
  nil)

(defun ipc-cecd () (cecd-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x0C #x0D
               #x0E #x0F #x10 #x11 #x12 #x1E #x1F))
    (ctr-body-add "xspe::ctr::cecd" c 'ipc-cecd)))
