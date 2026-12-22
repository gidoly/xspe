;;;; boss.lisp - boss:U and boss:P, SpotPass / Background Online Service System (offline).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("BOSS Services") and Azahar's core/hle/service/boss/boss.cpp
;;;; [AZAHAR] (unverified on a console):
;;;;
;;;;   * Session & storage: InitializeSession, SetStorageInfo, UnregisterStorage,
;;;;     GetTaskStorageInfo, optout flag, new-arrival flag & event.
;;;;   * Task registry (16 slots keyed by 8-byte task ID): RegisterTask,
;;;;     UnregisterTask, ReconfigureTask, GetTaskIdList, UpdateTaskInterval,
;;;;     UpdateTaskCount, GetTaskInterval, GetTaskCount, StartTask,
;;;;     StartTaskImmediate, StartBgImmediate, StopTask, GetTaskState,
;;;;     GetTaskResult, GetTaskCommErrorCode, GetTaskStatus, GetTaskError,
;;;;     GetTaskServiceStatus, GetTaskInfo.
;;;;   * Properties & NS data: SendProperty, ReceiveProperty, GetNsDataIdList*,
;;;;     ReadNsData / GetNsDataHeaderInfo (offline: no NS data).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::boss" :services ("boss:U" "boss:P") :commands ())

(defconstant +boss-max-tasks+ 16)
(defconstant +boss-state-init+ 0)
(defconstant +boss-state-idle+ 1)
(defconstant +boss-state-running+ 2)
(defconstant +boss-state-finished+ 3)

(declaim (type u64 *boss-prog-id* *boss-extdata-id*)
         (type u32 *boss-storage-size* *boss-media-type* *boss-arrival-event*
               *boss-prop-id* *boss-prop-val*)
         (type u8 *boss-optout* *boss-new-arrival*)
         (type (simple-array u8 (16)) *boss-task-used* *boss-task-state* *boss-task-status*)
         (type (simple-array u32 (16)) *boss-task-id-lo* *boss-task-id-hi*
               *boss-task-interval* *boss-task-count*))

(defparameter *boss-prog-id* 0)
(defparameter *boss-extdata-id* 0)
(defparameter *boss-storage-size* 0)
(defparameter *boss-media-type* 0)
(defparameter *boss-arrival-event* 0)
(defparameter *boss-prop-id* 0)
(defparameter *boss-prop-val* 0)
(defparameter *boss-optout* 0)
(defparameter *boss-new-arrival* 0)
(defparameter *boss-task-used* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *boss-task-state* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *boss-task-status* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *boss-task-id-lo* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *boss-task-id-hi* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *boss-task-interval* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *boss-task-count* (make-array 16 :element-type 'u32 :initial-element 0))

(defun boss-reset ()
  (setq *boss-prog-id* 0 *boss-extdata-id* 0 *boss-storage-size* 0 *boss-media-type* 0
        *boss-arrival-event* 0 *boss-prop-id* 0 *boss-prop-val* 0 *boss-optout* 0
        *boss-new-arrival* 0)
  (dotimes (i +boss-max-tasks+)
    (setf (aref *boss-task-used* i) 0 (aref *boss-task-state* i) 0 (aref *boss-task-status* i) 0
          (aref *boss-task-id-lo* i) 0 (aref *boss-task-id-hi* i) 0
          (aref *boss-task-interval* i) 0 (aref *boss-task-count* i) 0))
  nil)

(defun boss-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun boss-read-task-id-lo (ea len)
  (declare (type u32 ea len))
  (if (or (= ea 0) (= len 0))
      0
      (let ((v 0) (n (min len 4)))
        (declare (type u32 v n))
        (dotimes (i n)
          (setq v (logior v (ash (rd8 (+ ea i)) (* i 8)))))
        v)))

(defun boss-read-task-id-hi (ea len)
  (declare (type u32 ea len))
  (if (or (= ea 0) (<= len 4))
      0
      (let ((v 0) (n (min (- len 4) 4)))
        (declare (type u32 v n))
        (dotimes (i n)
          (setq v (logior v (ash (rd8 (+ ea 4 i)) (* i 8)))))
        v)))

(defun boss-find-task (lo hi)
  "find task matching (LO, HI) -> slot index, or +BOSS-MAX-TASKS+ if absent"
  (declare (type u32 lo hi))
  (let ((found +boss-max-tasks+))
    (declare (type u32 found))
    (dotimes (i +boss-max-tasks+)
      (when (and (= found +boss-max-tasks+)
                 (= (aref *boss-task-used* i) 1)
                 (= (aref *boss-task-id-lo* i) lo)
                 (= (aref *boss-task-id-hi* i) hi))
        (setq found i)))
    found))

(defun boss-alloc-task (lo hi)
  "find existing task or allocate a new slot -> index, or +BOSS-MAX-TASKS+ if full"
  (declare (type u32 lo hi))
  (let ((idx (boss-find-task lo hi)))
    (declare (type u32 idx))
    (when (= idx +boss-max-tasks+)
      (dotimes (i +boss-max-tasks+)
        (when (and (= idx +boss-max-tasks+) (= (aref *boss-task-used* i) 0))
          (setq idx i)))
      (unless (= idx +boss-max-tasks+)
        (setf (aref *boss-task-used* idx) 1
              (aref *boss-task-id-lo* idx) lo
              (aref *boss-task-id-hi* idx) hi
              (aref *boss-task-state* idx) +boss-state-idle+
              (aref *boss-task-status* idx) 0
              (aref *boss-task-interval* idx) 3600
              (aref *boss-task-count* idx) 1)))
    idx))

(defun boss-task-count-active ()
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i +boss-max-tasks+)
      (when (= (aref *boss-task-used* i) 1) (setq n (+ n 1))))
    n))

(defun boss-cmd-register-task ()
  ;; (in 1)=task_id_size, (in 2)=unk_param1, (in 3)=unk_param2, (in 4)=buf_desc, (in 5)=buf_addr
  (let* ((sz (in 1)) (ea (in 5))
         (lo (boss-read-task-id-lo ea sz)) (hi (boss-read-task-id-hi ea sz))
         (idx (boss-alloc-task lo hi)))
    (declare (type u32 sz ea lo hi idx))
    (if (= idx +boss-max-tasks+)
        (ipc-error +r-out-of-memory+)
        (boss-reply 1 0)))
  nil)

(defun boss-cmd-unregister-task ()
  ;; (in 1)=task_id_size, (in 2)=unk, (in 3)=buf_desc, (in 4)=buf_addr
  (let* ((sz (in 1)) (ea (in 4))
         (lo (boss-read-task-id-lo ea sz)) (hi (boss-read-task-id-hi ea sz))
         (idx (boss-find-task lo hi)))
    (declare (type u32 sz ea lo hi idx))
    (if (= idx +boss-max-tasks+)
        (ipc-error +r-not-found+)
        (progn
          (setf (aref *boss-task-used* idx) 0 (aref *boss-task-state* idx) 0)
          (boss-reply 1 0))))
  nil)

(defun boss-cmd-get-task-id-list ()
  ;; writes 8-byte task IDs into static receive buffer 0 if present, returns count in word 2
  (let ((to (receive-buffer 0)) (cap (receive-size 0)) (n 0))
    (declare (type u32 to cap n))
    (dotimes (i +boss-max-tasks+)
      (when (= (aref *boss-task-used* i) 1)
        (when (and (/= to 0) (<= (* (+ n 1) 8) cap))
          (wr32 (+ to (* n 8)) (aref *boss-task-id-lo* i))
          (wr32 (+ to (* n 8) 4) (aref *boss-task-id-hi* i)))
        (setq n (+ n 1))))
    (boss-reply 2 0)
    (out 2 n))
  nil)

(defun boss-cmd-update-task-field (is-count)
  ;; (in 1)=task_id_size, (in 2)=new_value, (in 3)=buf_desc, (in 4)=buf_addr
  (declare (type u32 is-count))
  (let* ((sz (in 1)) (val (in 2)) (ea (in 4))
         (lo (boss-read-task-id-lo ea sz)) (hi (boss-read-task-id-hi ea sz))
         (idx (boss-find-task lo hi)))
    (declare (type u32 sz val ea lo hi idx))
    (if (= idx +boss-max-tasks+)
        (ipc-error +r-not-found+)
        (progn
          (if (= is-count 1)
              (setf (aref *boss-task-count* idx) val)
              (setf (aref *boss-task-interval* idx) val))
          (boss-reply 1 0))))
  nil)

(defun boss-cmd-get-task-field (is-count)
  ;; (in 1)=task_id_size, (in 2)=buf_desc, (in 3)=buf_addr
  (declare (type u32 is-count))
  (let* ((sz (in 1)) (ea (in 3))
         (lo (boss-read-task-id-lo ea sz)) (hi (boss-read-task-id-hi ea sz))
         (idx (boss-find-task lo hi)))
    (declare (type u32 sz ea lo hi idx))
    (if (= idx +boss-max-tasks+)
        (ipc-error +r-not-found+)
        (progn
          (boss-reply 2 0)
          (out 2 (if (= is-count 1) (aref *boss-task-count* idx) (aref *boss-task-interval* idx))))))
  nil)

(defun boss-cmd-start-stop-task (start-p)
  ;; (in 1)=task_id_size, (in 2)=buf_desc, (in 3)=buf_addr
  (declare (type u32 start-p))
  (let* ((sz (in 1)) (ea (in 3))
         (lo (boss-read-task-id-lo ea sz)) (hi (boss-read-task-id-hi ea sz))
         (idx (boss-find-task lo hi)))
    (declare (type u32 sz ea lo hi idx))
    (if (= idx +boss-max-tasks+)
        (ipc-error +r-not-found+)
        (progn
          (if (= start-p 1)
              (setf (aref *boss-task-state* idx) +boss-state-finished+
                    (aref *boss-task-status* idx) 1)
              (setf (aref *boss-task-state* idx) +boss-state-idle+))
          (boss-reply 1 0))))
  nil)

(defun boss-cmd-get-task-state ()
  ;; (in 1)=task_id_size, (in 2)=step_id, (in 3)=buf_desc, (in 4)=buf_addr -> (ok, state, count, 0)
  (let* ((sz (in 1)) (ea (in 4))
         (lo (boss-read-task-id-lo ea sz)) (hi (boss-read-task-id-hi ea sz))
         (idx (boss-find-task lo hi)))
    (declare (type u32 sz ea lo hi idx))
    (if (= idx +boss-max-tasks+)
        (ipc-error +r-not-found+)
        (progn
          (boss-reply 4 0)
          (out 2 (aref *boss-task-state* idx))
          (out 3 (aref *boss-task-count* idx))
          (out 4 0))))
  nil)

(defun boss-cmd-get-task-status ()
  ;; (in 1)=task_id_size, (in 2)=step_id, (in 3)=buf_desc, (in 4)=buf_addr -> (ok, status)
  (let* ((sz (in 1)) (ea (in 4))
         (lo (boss-read-task-id-lo ea sz)) (hi (boss-read-task-id-hi ea sz))
         (idx (boss-find-task lo hi)))
    (declare (type u32 sz ea lo hi idx))
    (if (= idx +boss-max-tasks+)
        (ipc-error +r-not-found+)
        (progn
          (boss-reply 2 0)
          (out 2 (aref *boss-task-status* idx)))))
  nil)

(defun boss-cmd-receive-property ()
  ;; (in 1)=prop_id, (in 2)=buf_size, (in 3)=buf_desc, (in 4)=buf_addr -> (ok, read_size)
  (let ((prop (in 1)) (sz (in 2)) (ea (in 4)))
    (declare (type u32 prop sz ea))
    (unless (or (= ea 0) (= sz 0))
      (host-mem-zero ea (min sz #x100))
      (when (>= sz 4)
        (wr32 ea (if (= prop 5) (boss-task-count-active) *boss-prop-val*))))
    (boss-reply 2 0)
    (out 2 (min sz 4)))
  nil)

(defun boss-run ()
  (case *ipc-cmd*
    (#x01 (setq *boss-prog-id* (u64-of (in 1) (in 2))) (boss-reply 1 0))             ; InitializeSession
    (#x02 (setq *boss-extdata-id* (u64-of (in 1) (in 2))                              ; SetStorageInfo
                *boss-storage-size* (in 3) *boss-media-type* (in 4))
          (boss-reply 1 0))
    (#x03 (setq *boss-extdata-id* 0 *boss-storage-size* 0 *boss-media-type* 0)        ; UnregisterStorage
          (boss-reply 1 0))
    (#x04 (boss-reply 2 0) (out 2 *boss-storage-size*))                               ; GetTaskStorageInfo
    ((#x05 #x06) (boss-reply 1 0))                                                    ; RegisterPrivateRootCa/ClientCert
    (#x07 (boss-reply 2 0) (out 2 *boss-new-arrival*))                                ; GetNewArrivalFlag
    (#x08 (setq *boss-arrival-event* (handle-of-kind (in 2) +o-event+))               ; RegisterNewArrivalEvent
          (boss-reply 1 0))
    (#x09 (setq *boss-optout* (logand (in 1) 1)) (boss-reply 1 0))                    ; SetOptoutFlag
    (#x0A (boss-reply 2 0) (out 2 *boss-optout*))                                     ; GetOptoutFlag
    (#x0B (boss-cmd-register-task))                                                   ; RegisterTask
    (#x0C (boss-cmd-unregister-task))                                                 ; UnregisterTask
    (#x0D (boss-reply 1 0))                                                           ; ReconfigureTask
    (#x0E (boss-cmd-get-task-id-list))                                                ; GetTaskIdList
    (#x0F (boss-reply 1 0))                                                           ; GetStepIdList
    ((#x10 #x11 #x12 #x13) (boss-reply 3 0))                                          ; GetNsDataIdList* (0 offline)
    (#x14 (setq *boss-prop-id* (in 1))                                                ; SendProperty
          (when (and (>= (in 2) 4) (/= (in 4) 0)) (setq *boss-prop-val* (rd32 (in 4))))
          (boss-reply 1 0))
    (#x15 (boss-reply 1 0))                                                           ; SendPropertyHandle
    (#x16 (boss-cmd-receive-property))                                                ; ReceiveProperty
    (#x17 (boss-cmd-update-task-field 0))                                             ; UpdateTaskInterval
    (#x18 (boss-cmd-update-task-field 1))                                             ; UpdateTaskCount
    (#x19 (boss-cmd-get-task-field 0))                                                ; GetTaskInterval
    (#x1A (boss-cmd-get-task-field 1))                                                ; GetTaskCount
    (#x1B (boss-cmd-get-task-status))                                                 ; GetTaskServiceStatus
    ((#x1C #x1D #x1E) (boss-cmd-start-stop-task 1))                                   ; StartTask / Immediate / Bg
    (#x1F (boss-cmd-start-stop-task 0))                                               ; StopTask
    (#x20 (boss-cmd-get-task-state))                                                  ; GetTaskState
    (#x21 (boss-reply 2 0))                                                           ; GetTaskResult
    (#x22 (boss-reply 3 0))                                                           ; GetTaskCommErrorCode
    (#x23 (boss-cmd-get-task-status))                                                 ; GetTaskStatus
    (#x24 (boss-reply 2 0))                                                           ; GetTaskError
    (#x25 (boss-reply 1 0))                                                           ; GetTaskInfo
    ((#x26 #x27 #x28) (ipc-error +r-not-found+))                                      ; Delete/Header/ReadNsData
    (#x29 (boss-reply 1 0))                                                           ; SetNsDataAdditionalInfo
    (#x2A (boss-reply 2 0))                                                           ; GetNsDataAdditionalInfo
    (#x2B (boss-reply 1 0))                                                           ; SetNsDataNewFlag
    (#x2C (boss-reply 2 0))                                                           ; GetNsDataNewFlag
    (#x2D (boss-reply 3 0))                                                           ; GetNsDataLastUpdated
    (#x2E (boss-reply 2 0))                                                           ; GetErrorCode
    (#x2F (boss-reply 1 0))                                                           ; RegisterStorageEntry
    (t (ipc-unknown (iface-of "xspe::ctr::boss") *ipc-cmd*)))
  nil)

(defun ipc-boss () (boss-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x0C #x0D #x0E #x0F
               #x10 #x11 #x12 #x13 #x14 #x15 #x16 #x17 #x18 #x19 #x1A #x1B #x1C #x1D #x1E
               #x1F #x20 #x21 #x22 #x23 #x24 #x25 #x26 #x27 #x28 #x29 #x2A #x2B #x2C #x2D
               #x2E #x2F))
    (ctr-body-add "xspe::ctr::boss" c 'ipc-boss)))
