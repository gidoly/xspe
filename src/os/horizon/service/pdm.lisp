;;;; pdm.lisp - Horizon pdm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for pdm promoted from service/stubs.

(in-package :os.horizon.service)

(defconstant pdm-events-max 32)

(declaim (type (unsigned-byte 32) *pdm-ev-count* *pdm-acct-ev-count* *pdm-op-mode* *pdm-power-state* *pdm-recent-ev* *pdm-suspended-count*)
         (type (simple-array (unsigned-byte 64) (32)) *pdm-ev-id* *pdm-ev-ts* *pdm-ev-uid-lo* *pdm-ev-uid-hi*
               *pdm-acct-ev-uid-lo* *pdm-acct-ev-uid-hi* *pdm-acct-ev-ts*)
         (type (simple-array (unsigned-byte 32) (32)) *pdm-ev-kind* *pdm-acct-ev-kind*)
         (type (simple-array (unsigned-byte 64) (8)) *pdm-suspended-lo* *pdm-suspended-hi*))
(defparameter *pdm-ev-count* 0)
(defparameter *pdm-acct-ev-count* 0)
(defparameter *pdm-op-mode* 0)
(defparameter *pdm-power-state* 0)
(defparameter *pdm-recent-ev* 0)
(defparameter *pdm-suspended-count* 0)
(defparameter *pdm-ev-id* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *pdm-ev-ts* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *pdm-ev-uid-lo* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *pdm-ev-uid-hi* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *pdm-ev-kind* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *pdm-acct-ev-uid-lo* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *pdm-acct-ev-uid-hi* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *pdm-acct-ev-ts* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *pdm-acct-ev-kind* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *pdm-suspended-lo* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *pdm-suspended-hi* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))

(defun pdm-reset ()
  "reset pdm play-event and notification state at boot (services-reset, hooks.lisp)"
  (when (and (/= *pdm-recent-ev* 0) (< *pdm-recent-ev* event-max))
    (event-unref *pdm-recent-ev*))
  (setq *pdm-ev-count* 0 *pdm-acct-ev-count* 0 *pdm-op-mode* 0 *pdm-power-state* 0
        *pdm-recent-ev* 0 *pdm-suspended-count* 0)
  (dotimes (i pdm-events-max)
    (setf (aref *pdm-ev-id* i) 0 (aref *pdm-ev-ts* i) 0
          (aref *pdm-ev-uid-lo* i) 0 (aref *pdm-ev-uid-hi* i) 0
          (aref *pdm-ev-kind* i) 0
          (aref *pdm-acct-ev-uid-lo* i) 0 (aref *pdm-acct-ev-uid-hi* i) 0
          (aref *pdm-acct-ev-ts* i) 0 (aref *pdm-acct-ev-kind* i) 0))
  (dotimes (i 8)
    (setf (aref *pdm-suspended-lo* i) 0 (aref *pdm-suspended-hi* i) 0))
  nil)

(defun pdm-ensure-recent-event ()
  "allocate the persistent recently-played update event if not yet created"
  (when (= *pdm-recent-ev* 0)
    (let ((ev (event-new 0)))
      (declare (type (unsigned-byte 32) ev))
      (when (< ev event-max) (setq *pdm-recent-ev* ev))))
  *pdm-recent-ev*)

(defun pdm-record-event (id kind &optional (uid-lo 0) (uid-hi 0))
  (declare (type (unsigned-byte 64) id uid-lo uid-hi) (type (unsigned-byte 32) kind))
  (let ((idx (mod *pdm-ev-count* pdm-events-max)))
    (declare (type (unsigned-byte 32) idx))
    (setf (aref *pdm-ev-id* idx) id
          (aref *pdm-ev-kind* idx) kind
          (aref *pdm-ev-uid-lo* idx) uid-lo
          (aref *pdm-ev-uid-hi* idx) uid-hi
          (aref *pdm-ev-ts* idx) (clock-now))
    (setq *pdm-ev-count* (+ *pdm-ev-count* 1)))
  (when (and (/= *pdm-recent-ev* 0) (< *pdm-recent-ev* event-max))
    (event-signal *pdm-recent-ev*))
  nil)

(defun pdm-record-account-event (uid-lo uid-hi kind)
  "record a user account lifecycle event into the 32-slot account event ring"
  (declare (type (unsigned-byte 64) uid-lo uid-hi) (type (unsigned-byte 32) kind))
  (let ((idx (mod *pdm-acct-ev-count* pdm-events-max)))
    (declare (type (unsigned-byte 32) idx))
    (setf (aref *pdm-acct-ev-uid-lo* idx) uid-lo
          (aref *pdm-acct-ev-uid-hi* idx) uid-hi
          (aref *pdm-acct-ev-kind* idx) kind
          (aref *pdm-acct-ev-ts* idx) (clock-now))
    (setq *pdm-acct-ev-count* (+ *pdm-acct-ev-count* 1)))
  nil)

(defun pdm-find-suspended (uid-lo uid-hi)
  "return slot index 0..7 of suspended UID, or 8 if not suspended"
  (declare (type (unsigned-byte 64) uid-lo uid-hi))
  (dotimes (i *pdm-suspended-count* 8)
    (when (and (= (aref *pdm-suspended-lo* i) uid-lo)
               (= (aref *pdm-suspended-hi* i) uid-hi))
      (return i))))

(defipc-command "nn::pdm::detail::INotifyService" 0 "NotifyAppletEvent"
  :args ((in-raw (bytes #x18 8)))
  (pdm-record-event (wr64 in-raw) (wr32 (+ in-raw 8)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 2 "NotifyOperationModeChangeEvent"
  :args ((in-raw (bytes #x1 1)))
  (setq *pdm-op-mode* (wr8 in-raw))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 3 "NotifyPowerStateChangeEvent"
  :args ((in-raw (bytes #x1 1)))
  (setq *pdm-power-state* (wr8 in-raw))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 4 "NotifyClearAllEvent"
  (pdm-reset)
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 5 "NotifyEventForDebug"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 6 "SuspendUserAccountEventService"
  :args ((in-raw (bytes #x10 8)))
  (let ((lo (wr64 in-raw))
        (hi (wr64 (+ in-raw 8))))
    (declare (type (unsigned-byte 64) lo hi))
    (when (and (= (pdm-find-suspended lo hi) 8) (< *pdm-suspended-count* 8))
      (setf (aref *pdm-suspended-lo* *pdm-suspended-count*) lo
            (aref *pdm-suspended-hi* *pdm-suspended-count*) hi)
      (setq *pdm-suspended-count* (+ *pdm-suspended-count* 1)))
    (pdm-record-account-event lo hi 1))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 7 "ResumeUserAccountEventService"
  :args ((in-raw (bytes #x10 8)))
  (let* ((lo (wr64 in-raw))
         (hi (wr64 (+ in-raw 8)))
         (idx (pdm-find-suspended lo hi)))
    (declare (type (unsigned-byte 64) lo hi) (type (unsigned-byte 32) idx))
    (when (< idx 8)
      (let ((last (- *pdm-suspended-count* 1)))
        (declare (type (unsigned-byte 32) last))
        (when (< idx last)
          (setf (aref *pdm-suspended-lo* idx) (aref *pdm-suspended-lo* last)
                (aref *pdm-suspended-hi* idx) (aref *pdm-suspended-hi* last)))
        (setf (aref *pdm-suspended-lo* last) 0 (aref *pdm-suspended-hi* last) 0)
        (setq *pdm-suspended-count* last)))
    (pdm-record-account-event lo hi 2))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 8 "NotifyLibraryAppletEvent"
  :args ((in-raw (bytes #x10 8)))
  (pdm-record-event (wr64 in-raw) (wr32 (+ in-raw 8)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 9 "Cmd9"
  :args ((in-raw (bytes #x40 8)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 20 "Cmd20"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 30 "Cmd30"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 100 "Cmd100"
  :args ((in-raw (bytes #x20 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::pdm::detail::INotifyService" 101 "Cmd101"
  :args ((in-raw (bytes #x20 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::pdm::detail::IQueryService" 9 "GetAvailablePlayEventRange"
  :outs ((out-raw (bytes #xc 4)))
  (let* ((live (min *pdm-ev-count* pdm-events-max))
         (first (if (> *pdm-ev-count* pdm-events-max) (- *pdm-ev-count* pdm-events-max) 0))
         (last (if (= live 0) 0 (- *pdm-ev-count* 1))))
    (declare (type (unsigned-byte 32) live first last))
    (out-put out-raw 4 live)
    (out-put (+ out-raw 4) 4 first)
    (out-put (+ out-raw 8) 4 last))
  rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 10 "QueryAccountEvent"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (let* ((start (wr32 in-raw))
         (live (min *pdm-acct-ev-count* pdm-events-max))
         (oldest (if (> *pdm-acct-ev-count* pdm-events-max) (- *pdm-acct-ev-count* pdm-events-max) 0))
         (cap (if (= buf0 0) 0 (min pdm-events-max (floor buf0-size 32))))
         (written 0))
    (declare (type (unsigned-byte 32) start live oldest cap written))
    (sysmisc-zero-buf buf0 buf0-size)
    (dotimes (i live)
      (let ((seq (+ oldest i)))
        (when (and (>= seq start) (< written cap))
          (let ((idx (mod seq pdm-events-max))
                (dst (+ buf0 (* written 32))))
            (ww64 dst (aref *pdm-acct-ev-uid-lo* idx))
            (ww64 (+ dst 8) (aref *pdm-acct-ev-uid-hi* idx))
            (ww32 (+ dst 16) (aref *pdm-acct-ev-kind* idx))
            (ww32 (+ dst 20) (wrap 32 (floor (aref *pdm-acct-ev-ts* idx) 1000000)))
            (setq written (+ written 1))))))
    (out-put out-raw 4 written))
  rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 11 "QueryAccountPlayEvent"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (let ((start (wr32 in-raw))
        (uid-lo (wr64 (+ in-raw 8)))
        (uid-hi (wr64 (+ in-raw 16))))
    (declare (type (unsigned-byte 32) start) (type (unsigned-byte 64) uid-lo uid-hi))
    (pdm-query-events start buf0 buf0-size out-raw uid-lo uid-hi)))

(defipc-command "nn::pdm::detail::IQueryService" 12 "GetAvailableAccountPlayEventRange"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #xc 4)))
  (let* ((live (min *pdm-ev-count* pdm-events-max))
         (first (if (> *pdm-ev-count* pdm-events-max) (- *pdm-ev-count* pdm-events-max) 0))
         (last (if (= live 0) 0 (- *pdm-ev-count* 1))))
    (out-put out-raw 4 live)
    (out-put (+ out-raw 4) 4 first)
    (out-put (+ out-raw 8) 4 last))
  rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 14 "QueryRecentlyPlayedApplication"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (let ((uid-lo (wr64 in-raw))
        (uid-hi (wr64 (+ in-raw 8)))
        (live (min *pdm-ev-count* pdm-events-max))
        (oldest (if (> *pdm-ev-count* pdm-events-max) (- *pdm-ev-count* pdm-events-max) 0))
        (cap (if (= buf0 0) 0 (min pdm-events-max (floor buf0-size 8))))
        (written 0))
    (declare (type (unsigned-byte 64) uid-lo uid-hi) (type (unsigned-byte 32) live oldest cap written))
    (sysmisc-zero-buf buf0 buf0-size)
    (dotimes (i live)
      (when (< written cap)
        (let* ((idx (mod (+ oldest (- live 1 i)) pdm-events-max))
               (app (aref *pdm-ev-id* idx))
               (ev-lo (aref *pdm-ev-uid-lo* idx))
               (ev-hi (aref *pdm-ev-uid-hi* idx))
               (match-uid (or (and (= uid-lo 0) (= uid-hi 0))
                              (and (= ev-lo 0) (= ev-hi 0))
                              (and (= ev-lo uid-lo) (= ev-hi uid-hi))))
               (dup nil))
          (declare (type (unsigned-byte 64) app ev-lo ev-hi))
          (when (and match-uid (/= app 0))
            (dotimes (j written)
              (when (= (wr64 (+ buf0 (* j 8))) app)
                (setq dup t)))
            (unless dup
              (ww64 (+ buf0 (* written 8)) app)
              (setq written (+ written 1)))))))
    (out-put out-raw 4 written))
  rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 15 "GetRecentlyPlayedApplicationUpdateEvent"
  :out-handles ((out-h0 copy))
  (let* ((ev (pdm-ensure-recent-event))
         (h (if (< ev event-max) (event-new-handle ev) 0)))
    (declare (type (unsigned-byte 32) ev h))
    (if (= h 0) rc-out-of-handles (progn (setq out-h0 h) rc-ok))))

(defipc-command "nn::pdm::detail::IQueryService" 17 "QueryLastPlayTime"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (let* ((n-in (if (or (= buf0 0) (= buf1 0)) 0 (min #xFFFFFFFF (floor buf1-size 8))))
         (n-out (if (or (= buf0 0) (= buf1 0)) 0 (min #xFFFFFFFF (floor buf0-size 16))))
         (count (min n-in n-out))
         (live (min *pdm-ev-count* pdm-events-max))
         (oldest (if (> *pdm-ev-count* pdm-events-max) (- *pdm-ev-count* pdm-events-max) 0)))
    (declare (type (unsigned-byte 32) n-in n-out count live oldest))
    (sysmisc-zero-buf buf0 buf0-size)
    (dotimes (k count)
      (let ((app (wr64 (+ buf1 (* k 8))))
            (last-ts 0)
            (dst (+ buf0 (* k 16))))
        (declare (type (unsigned-byte 64) app last-ts dst))
        (dotimes (i live)
          (let ((idx (mod (+ oldest i) pdm-events-max)))
            (when (= (aref *pdm-ev-id* idx) app)
              (setq last-ts (aref *pdm-ev-ts* idx)))))
        (ww64 dst app)
        (ww32 (+ dst 8) (wrap 32 (floor last-ts 1000000)))))
    (out-put out-raw 4 count))
  rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 18 "QueryApplicationPlayStatisticsForSystem"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (pdm-query-sys-stats buf0 buf0-size buf1 buf1-size out-raw))

(defipc-command "nn::pdm::detail::IQueryService" 19 "QueryApplicationPlayStatisticsByUserAccountIdForSystem"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (pdm-query-sys-stats buf0 buf0-size buf1 buf1-size out-raw))

(defipc-command "nn::pdm::detail::IQueryService" 30 "Cmd30"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 31 "Cmd31"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 100 "Cmd100"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 110 "Cmd110"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6) (buf1 #x6) (buf2 #x5))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 118 "Cmd118"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 119 "Cmd119"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defun pdm-query-events (start buf buf-size out-raw &optional (uid-lo 0) (uid-hi 0))
  "fill guest BUF with 16-byte {id, kind, ts-sec} records starting from event index START"
  (declare (type (unsigned-byte 32) start out-raw) (type (unsigned-byte 64) buf buf-size uid-lo uid-hi))
  (let* ((live (min *pdm-ev-count* pdm-events-max))
         (oldest (if (> *pdm-ev-count* pdm-events-max) (- *pdm-ev-count* pdm-events-max) 0))
         (cap (if (= buf 0) 0 (min pdm-events-max (floor buf-size 16))))
         (written 0))
    (declare (type (unsigned-byte 32) live oldest cap written))
    (misc-zero-buf buf buf-size)
    (dotimes (i live)
      (let ((seq (+ oldest i)))
        (when (and (>= seq start) (< written cap))
          (let* ((idx (mod seq pdm-events-max))
                 (ev-lo (aref *pdm-ev-uid-lo* idx))
                 (ev-hi (aref *pdm-ev-uid-hi* idx))
                 (match (or (and (= uid-lo 0) (= uid-hi 0))
                            (and (= ev-lo 0) (= ev-hi 0))
                            (and (= ev-lo uid-lo) (= ev-hi uid-hi)))))
            (when match
              (let ((dst (+ buf (* written 16))))
                (ww64 dst (aref *pdm-ev-id* idx))
                (ww32 (+ dst 8) (aref *pdm-ev-kind* idx))
                (ww32 (+ dst 12) (wrap 32 (floor (aref *pdm-ev-ts* idx) 1000000)))
                (setq written (+ written 1))))))))
    (out-put out-raw 4 written))
  rc-ok)

(defun pdm-query-sys-stats (buf0 buf0-size buf1 buf1-size out-raw)
  "fill BUF0 with 24-byte ApplicationPlayStatistics for each app_id in BUF1"
  (declare (type (unsigned-byte 64) buf0 buf0-size buf1 buf1-size) (type (unsigned-byte 32) out-raw))
  (let* ((n-in (if (or (= buf0 0) (= buf1 0)) 0 (min #xFFFFFFFF (floor buf1-size 8))))
         (n-out (if (or (= buf0 0) (= buf1 0)) 0 (min #xFFFFFFFF (floor buf0-size 24))))
         (count (min n-in n-out))
         (live (min *pdm-ev-count* pdm-events-max))
         (oldest (if (> *pdm-ev-count* pdm-events-max) (- *pdm-ev-count* pdm-events-max) 0)))
    (declare (type (unsigned-byte 32) n-in n-out count live oldest))
    (sysmisc-zero-buf buf0 buf0-size)
    (dotimes (k count)
      (let ((app (wr64 (+ buf1 (* k 8))))
            (launches 0)
            (dst (+ buf0 (* k 24))))
        (declare (type (unsigned-byte 64) app dst) (type (unsigned-byte 32) launches))
        (dotimes (i live)
          (let ((idx (mod (+ oldest i) pdm-events-max)))
            (when (= (aref *pdm-ev-id* idx) app)
              (setq launches (+ launches 1)))))
        (ww64 dst app)
        (ww64 (+ dst 8) (* launches 1000000000))
        (ww64 (+ dst 16) launches)))
    (out-put out-raw 4 count))
  rc-ok)

(defun pdm-query-stats (app-id out-raw)
  "summarize recorded events for APP-ID into 0x48-byte PlayStatistics reply"
  (declare (type (unsigned-byte 64) app-id) (type (unsigned-byte 32) out-raw))
  (misc-zero-raw out-raw #x48)
  (let ((live (min *pdm-ev-count* pdm-events-max))
        (oldest (if (> *pdm-ev-count* pdm-events-max) (- *pdm-ev-count* pdm-events-max) 0))
        (launches 0)
        (first-ts 0)
        (last-ts 0))
    (declare (type (unsigned-byte 32) live oldest launches) (type (unsigned-byte 64) first-ts last-ts))
    (dotimes (i live)
      (let ((idx (mod (+ oldest i) pdm-events-max)))
        (when (= (aref *pdm-ev-id* idx) app-id)
          (setq launches (+ launches 1) last-ts (aref *pdm-ev-ts* idx))
          (when (= first-ts 0) (setq first-ts (aref *pdm-ev-ts* idx))))))
    (out-put out-raw 8 app-id)
    (out-put (+ out-raw 8) 4 (floor first-ts 1000000))
    (out-put (+ out-raw 12) 4 (floor last-ts 1000000))
    (out-put (+ out-raw 24) 4 launches))
  rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 0 "QueryAppletEvent"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (pdm-query-events (wr32 in-raw) buf0 buf0-size out-raw))

(defipc-command "nn::pdm::detail::IQueryService" 4 "QueryPlayStatisticsByApplicationId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x48 8)))
  (pdm-query-stats (wr64 in-raw) out-raw))

(defipc-command "nn::pdm::detail::IQueryService" 5 "QueryPlayStatisticsByApplicationIdAndUserAccountId"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x48 8)))
  (pdm-query-stats (wr64 in-raw) out-raw))

(defipc-command "nn::pdm::detail::IQueryService" 8 "QueryPlayEvent"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (pdm-query-events (wr32 in-raw) buf0 buf0-size out-raw))
