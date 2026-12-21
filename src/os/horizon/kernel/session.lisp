;;;; session.lisp - local IPC sessions and ports: CreateSession, CreatePort, AcceptSession, ConnectToPort, ReplyAndReceive.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Local client/server session pairs (svcCreateSession, 0x40) and local
;;;; ports (svcCreatePort 0x70, svcAcceptSession 0x41, svcConnectToPort 0x72)
;;;; alongside the HLE service sessions (src/os/horizon/ipc/object.lisp).
;;;;
;;;;   * A normal session pair gives a waitable server handle
;;;;     (HANDLE-SERVER-SESSION) and a client handle (HANDLE-CLIENT-SESSION).
;;;;     A light session pair (is_light != 0) gives non-waitable light
;;;;     handles (HANDLE-LIGHT-SERVER-SESSION, HANDLE-LIGHT-CLIENT-SESSION).
;;;;   * SendSyncRequest / SendSyncRequestWithUserBuffer on a
;;;;     HANDLE-CLIENT-SESSION buffers the request on the session, wakes any
;;;;     WaitSynchronization or ReplyAndReceive waiting on the server end,
;;;;     and blocks the client until ReplyAndReceive replies or CloseHandle
;;;;     closes the server end (SessionClosed).
;;;;   * ReplyAndReceive / ReplyAndReceiveWithUserBuffer replies to
;;;;     reply_target (if non-zero) and receives the first ready handle from
;;;;     handles[0..num_handles-1] (pending request or closed client on a
;;;;     server session, pending connection on a server port, or signaled
;;;;     event/thread), blocking up to timeout_ns if none is ready.

(in-package :os.horizon.kernel)

(defconstant handle-server-session 9)
(defconstant handle-client-session 10)
(defconstant handle-light-server-session 11)
(defconstant handle-light-client-session 12)
(defconstant handle-server-port 13)
(defconstant handle-client-port 14)

(defconstant ksess-max 64)
(defconstant kport-max 16)
(defconstant kport-qmax 64)
(defconstant +ipc-msg-size+ #x100)

(defconstant ksess-idle 0)
(defconstant ksess-pending 1)
(defconstant ksess-active 2)

;; top byte of request-park's word for a client waiting on a busy local session
;; (nvdrv 1, vi 2, bsd 3, ldn 4)
(defconstant ksess-park-tag 5)

(defconstant sync-light-session #x40000)

(declaim (type (simple-array (unsigned-byte 8) (64))
               *ksess-used* *ksess-light* *ksess-srv-open* *ksess-cli-open* *ksess-state*)
         (type (simple-array (unsigned-byte 32) (64)) *ksess-client* *ksess-port*)
         (type (simple-array (unsigned-byte 64) (64)) *ksess-msg-buf* *ksess-msg-size*)
         (type (simple-array (unsigned-byte 64) (448)) *ksess-light-regs*)
         (type (simple-array (unsigned-byte 8) (16))
               *kport-used* *kport-light* *kport-srv-open* *kport-cli-open* *kport-named-used*)
         (type (simple-array (unsigned-byte 32) (16))
               *kport-max-sess* *kport-active* *kport-qhead* *kport-qtail* *kport-qlen*)
         (type (simple-array (unsigned-byte 32) (1024)) *kport-queue*)
         (type (simple-array (unsigned-byte 8) (192)) *kport-names*)
         (type (unsigned-byte 32) *ksess-new-srv* *ksess-new-cli*)
         (type (signed-byte 32) *ksess-reply-idx*))

(defparameter *ksess-used* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ksess-light* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ksess-srv-open* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ksess-cli-open* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ksess-state* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ksess-client* (make-array 64 :element-type '(unsigned-byte 32) :initial-element thread-max))
(defparameter *ksess-port* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ksess-msg-buf* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ksess-msg-size* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ksess-light-regs* (make-array 448 :element-type '(unsigned-byte 64) :initial-element 0))

(defparameter *kport-used* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *kport-light* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *kport-srv-open* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *kport-cli-open* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *kport-named-used* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *kport-names* (make-array 192 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *kport-max-sess* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *kport-active* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *kport-qhead* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *kport-qtail* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *kport-qlen* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *kport-queue* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))

(defparameter *ksess-new-srv* 0)
(defparameter *ksess-new-cli* 0)
(defparameter *ksess-reply-idx* -1)

(defun ksess-reset ()
  "free every local session and local port at kernel-reset"
  (dotimes (i ksess-max)
    (setf (aref *ksess-used* i) 0 (aref *ksess-light* i) 0
          (aref *ksess-srv-open* i) 0 (aref *ksess-cli-open* i) 0
          (aref *ksess-state* i) ksess-idle (aref *ksess-client* i) thread-max
          (aref *ksess-port* i) 0 (aref *ksess-msg-buf* i) 0 (aref *ksess-msg-size* i) 0))
  (dotimes (i kport-max)
    (setf (aref *kport-used* i) 0 (aref *kport-light* i) 0
          (aref *kport-srv-open* i) 0 (aref *kport-cli-open* i) 0
          (aref *kport-named-used* i) 0
          (aref *kport-max-sess* i) 0 (aref *kport-active* i) 0
          (aref *kport-qhead* i) 0 (aref *kport-qtail* i) 0 (aref *kport-qlen* i) 0))
  (dotimes (i 448) (setf (aref *ksess-light-regs* i) 0))
  (dotimes (i 192) (setf (aref *kport-names* i) 0))
  (dotimes (i 1024) (setf (aref *kport-queue* i) 0))
  (setq *ksess-new-srv* 0 *ksess-new-cli* 0 *ksess-reply-idx* -1)
  nil)

(defun ksess-copy-msg (dst dst-size src src-size)
  "copy min(dst-size, src-size) bytes from guest SRC to guest DST"
  (declare (type (unsigned-byte 64) dst dst-size src src-size))
  (let ((n (if (< dst-size src-size) dst-size src-size)))
    (declare (type (unsigned-byte 64) n))
    (dotimes (i n) (ww8 (+ dst i) (wr8 (+ src i)))))
  nil)

(defun ksess-resume-senders (s)
  "wake any threads parked waiting for session S to become idle"
  (declare (type (unsigned-byte 32) s))
  (let ((tag (logior (ash ksess-park-tag 56) s)))
    (declare (type (unsigned-byte 64) tag))
    (do-parked-requests (slot obj)
      (when (= obj tag) (request-resume slot))))
  nil)

(defun ksess-signaled-p (s)
  "T when server session S has a pending request or its client end closed"
  (declare (type (unsigned-byte 32) s))
  (and (< s ksess-max) (= (aref *ksess-used* s) 1)
       (or (= (aref *ksess-state* s) ksess-pending) (= (aref *ksess-cli-open* s) 0))))

(defun kport-signaled-p (p)
  "T when server port P has a session awaiting AcceptSession"
  (declare (type (unsigned-byte 32) p))
  (and (< p kport-max) (= (aref *kport-used* p) 1) (> (aref *kport-qlen* p) 0)))

(defun ksess-wake-reply (s)
  "deliver session S's pending request or closed-client status to a waiting ReplyAndReceive thread"
  (declare (type (unsigned-byte 32) s))
  (let ((target (+ sync-server-session s)))
    (declare (type (unsigned-byte 32) target))
    (dotimes (w thread-max)
      (when (and (= (aref *thr-state* w) thread-waiting) (= (aref *thr-wait* w) wait-reply))
        (let ((hit (sync-find-waiter w target)))
          (declare (type (signed-byte 32) hit))
          (when (>= hit 0)
            (cond ((= (aref *ksess-state* s) ksess-pending)
                   (let ((buf (aref *k-reply-buf* w)) (sz (aref *k-reply-size* w)))
                     (declare (type (unsigned-byte 64) buf sz))
                     (when (= buf 0) (setq buf (aref *k-tls* w) sz +ipc-msg-size+))
                     (ksess-copy-msg buf sz (aref *ksess-msg-buf* s) (aref *ksess-msg-size* s)))
                   (setf (aref *ksess-state* s) ksess-active)
                   (k-set-reg w 1 (wrap 64 hit))
                   (sched-wake w rc-ok)
                   (return))
                  ((= (aref *ksess-cli-open* s) 0)
                   (k-set-reg w 1 (wrap 64 hit))
                   (sched-wake w rc-session-closed)
                   (return))))))))
  nil)

(defun ksess-new-pair (light port)
  "allocate a local session pair (LIGHT != 0 for light, PORT = p+1 or 0) -> rc; sets *KSESS-NEW-SRV* and *KSESS-NEW-CLI*"
  (declare (type (unsigned-byte 8) light) (type (unsigned-byte 32) port))
  (let ((s (dotimes (i ksess-max ksess-max)
             (when (= (aref *ksess-used* i) 0)
               (setf (aref *ksess-used* i) 1 (aref *ksess-light* i) light
                     (aref *ksess-srv-open* i) 1 (aref *ksess-cli-open* i) 0
                     (aref *ksess-state* i) ksess-idle (aref *ksess-client* i) thread-max
                     (aref *ksess-port* i) port (aref *ksess-msg-buf* i) 0 (aref *ksess-msg-size* i) 0)
               (return i)))))
    (declare (type (unsigned-byte 32) s))
    (if (= s ksess-max)
        rc-out-of-resource
        (let* ((skind (if (= light 1) handle-light-server-session handle-server-session))
               (ckind (if (= light 1) handle-light-client-session handle-client-session))
               (sh (handle-new-kind skind s))
               (ch (if (= sh 0) 0 (handle-new-kind ckind s))))
          (declare (type (unsigned-byte 32) skind ckind sh ch))
          (cond ((= sh 0) (setf (aref *ksess-used* s) 0) rc-out-of-handles)
                ((= ch 0) (handle-close sh) rc-out-of-handles)
                (t (setf (aref *ksess-cli-open* s) 1)
                   (setq *ksess-new-srv* sh *ksess-new-cli* ch)
                   rc-ok))))))

(defun ksess-close (kind s)
  "close a server or client end of local session S"
  (declare (type (unsigned-byte 32) kind s))
  (when (and (< s ksess-max) (= (aref *ksess-used* s) 1))
    (if (or (= kind handle-server-session) (= kind handle-light-server-session))
        (progn
          (setf (aref *ksess-srv-open* s) 0)
          (when (and (/= (aref *ksess-state* s) ksess-idle) (< (aref *ksess-client* s) thread-max))
            (sched-wake (aref *ksess-client* s) rc-session-closed)
            (setf (aref *ksess-client* s) thread-max (aref *ksess-state* s) ksess-idle))
          (ksess-resume-senders s))
        (progn
          (setf (aref *ksess-cli-open* s) 0)
          (cond ((= kind handle-client-session)
                 (ksess-wake-reply s)
                 (sync-wake (+ sync-server-session s)))
                ((= kind handle-light-client-session)
                 (dotimes (w thread-max)
                   (when (and (= (aref *thr-state* w) thread-waiting)
                              (= (aref *thr-wait* w) wait-reply)
                              (= (aref *thr-wobj* w) (+ sync-light-session s)))
                     (sched-wake w rc-session-closed)))))))
    (when (and (= (aref *ksess-srv-open* s) 0) (= (aref *ksess-cli-open* s) 0))
      (let ((p (aref *ksess-port* s)))
        (declare (type (unsigned-byte 32) p))
        (when (and (> p 0) (<= p kport-max) (> (aref *kport-active* (- p 1)) 0))
          (setf (aref *kport-active* (- p 1)) (- (aref *kport-active* (- p 1)) 1))))
      (setf (aref *ksess-used* s) 0 (aref *ksess-port* s) 0
            (aref *ksess-state* s) ksess-idle (aref *ksess-client* s) thread-max)))
  nil)

(defun kport-close (kind p)
  "close a server or client end of local port P"
  (declare (type (unsigned-byte 32) kind p))
  (when (and (< p kport-max) (= (aref *kport-used* p) 1))
    (if (= kind handle-server-port)
        (progn
          (setf (aref *kport-srv-open* p) 0)
          (loop while (> (aref *kport-qlen* p) 0) do
            (let* ((head (aref *kport-qhead* p))
                   (sh (aref *kport-queue* (+ (* p kport-qmax) head))))
              (declare (type (unsigned-byte 32) head sh))
              (setf (aref *kport-qhead* p) (mod (+ head 1) kport-qmax)
                    (aref *kport-qlen* p) (- (aref *kport-qlen* p) 1))
              (handle-close sh)))
          (sync-wake (+ sync-server-port p)))
        (setf (aref *kport-cli-open* p) 0))
    (when (and (= (aref *kport-srv-open* p) 0) (= (aref *kport-cli-open* p) 0))
      (setf (aref *kport-used* p) 0 (aref *kport-named-used* p) 0 (aref *kport-active* p) 0
            (aref *kport-qhead* p) 0 (aref *kport-qtail* p) 0 (aref *kport-qlen* p) 0)))
  nil)

(defun ksess-send (h msg size)
  "SendSyncRequest / SendSyncRequestWithUserBuffer on local client session handle H -> Result"
  (declare (type (unsigned-byte 32) h) (type (unsigned-byte 64) msg size))
  (let ((s (handle-object h handle-client-session)))
    (declare (type (unsigned-byte 32) s))
    (cond ((= s handle-none) rc-invalid-handle)
          ((= (aref *ksess-srv-open* s) 0) rc-session-closed)
          ((/= (aref *ksess-state* s) ksess-idle)
           (request-park (logior (ash ksess-park-tag 56) s) 0)
           rc-ok)
          (t
           (setf (aref *ksess-client* s) *thr-current*
                 (aref *ksess-msg-buf* s) msg
                 (aref *ksess-msg-size* s) size
                 (aref *ksess-state* s) ksess-pending)
           (sched-block *thr-current* wait-ipc s 0)
           (ksess-wake-reply s)
           (when (ksess-signaled-p s) (sync-wake (+ sync-server-session s)))
           rc-ok))))

(defun ksess-reply (reply-target buf sz)
  "send reply from server buffer BUF (SZ bytes) to REPLY-TARGET if non-zero -> Result"
  (declare (type (unsigned-byte 32) reply-target) (type (unsigned-byte 64) buf sz))
  (if (= reply-target 0)
      rc-ok
      (let ((rs (handle-object reply-target handle-server-session)))
        (declare (type (unsigned-byte 32) rs))
        (cond ((= rs handle-none) rc-invalid-handle)
              ((/= (aref *ksess-state* rs) ksess-active) rc-invalid-state)
              ((= (aref *ksess-cli-open* rs) 0)
               (setf (aref *ksess-client* rs) thread-max (aref *ksess-state* rs) ksess-idle)
               (ksess-resume-senders rs)
               rc-session-closed)
              (t
               (let ((cli (aref *ksess-client* rs)))
                 (declare (type (unsigned-byte 32) cli))
                 (when (< cli thread-max)
                   (ksess-copy-msg (aref *ksess-msg-buf* rs) (aref *ksess-msg-size* rs) buf sz)
                   (sched-wake cli rc-ok))
                 (setf (aref *ksess-client* rs) thread-max (aref *ksess-state* rs) ksess-idle)
                 (ksess-resume-senders rs)
                 rc-ok))))))

(defun ksess-receive (handles num-handles timeout-ns srv-buf srv-size buf sz)
  "receive from HANDLES[0..NUM-HANDLES-1] into BUF (SZ bytes), or block up to TIMEOUT-NS -> Result; sets *KSESS-REPLY-IDX*"
  (declare (type (unsigned-byte 64) handles srv-buf srv-size buf sz)
           (type (signed-byte 32) num-handles)
           (type (signed-byte 64) timeout-ns))
  (let ((me *thr-current*) (bad 0) (hit -1) (hit-rc rc-ok))
    (declare (type (unsigned-byte 32) me hit-rc) (type (unsigned-byte 8) bad) (type (signed-byte 32) hit))
    (dotimes (i num-handles)
      (let ((o (sync-object (word (+ handles (* 4 i))))))
        (declare (type (unsigned-byte 32) o))
        (when (= o sync-none) (setq bad 1))))
    (cond ((= bad 1) (setq *ksess-reply-idx* -1) rc-invalid-handle)
          (t
           (dotimes (i num-handles)
             (let ((o (sync-object (word (+ handles (* 4 i))))))
               (declare (type (unsigned-byte 32) o))
               (when (< hit 0)
                 (cond ((and (>= o sync-server-session) (< o sync-server-port))
                        (let ((s (- o sync-server-session)))
                          (declare (type (unsigned-byte 32) s))
                          (cond ((= (aref *ksess-state* s) ksess-pending)
                                 (ksess-copy-msg buf sz (aref *ksess-msg-buf* s) (aref *ksess-msg-size* s))
                                 (setf (aref *ksess-state* s) ksess-active)
                                 (setq hit i hit-rc rc-ok))
                                ((= (aref *ksess-cli-open* s) 0)
                                 (setq hit i hit-rc rc-session-closed)))))
                       ((sync-ready-p o) (setq hit i hit-rc rc-ok))))))
           (setq *ksess-reply-idx* hit)
           (cond ((>= hit 0) hit-rc)
                 ((= timeout-ns 0) rc-timed-out)
                 ((= (aref *k-cancel* me) 1) (setf (aref *k-cancel* me) 0) rc-cancelled)
                 (t
                  (setf (aref *k-reply-buf* me) srv-buf (aref *k-reply-size* me) srv-size)
                  (sched-block me wait-reply 0 (ns-usec timeout-ns))
                  (setf (aref *thr-warg0* me) handles (aref *thr-warg1* me) num-handles)
                  (sync-snapshot-handles me handles num-handles)
                  rc-ok))))))

(defun reply-and-receive-impl (handles num-handles reply-target timeout-ns srv-buf srv-size user-buf-p)
  "common ReplyAndReceive / ReplyAndReceiveWithUserBuffer body -> Result; sets *KSESS-REPLY-IDX*"
  (declare (type (unsigned-byte 64) handles srv-buf srv-size)
           (type (signed-byte 32) num-handles)
           (type (unsigned-byte 32) reply-target)
           (type (signed-byte 64) timeout-ns)
           (type (unsigned-byte 8) user-buf-p))
  (setq *ksess-reply-idx* -1)
  (let* ((me *thr-current*)
         (buf (if (= user-buf-p 0) (aref *k-tls* me) srv-buf))
         (sz (if (= user-buf-p 0) +ipc-msg-size+ srv-size))
         (r rc-ok))
    (declare (type (unsigned-byte 32) me r) (type (unsigned-byte 64) buf sz))
    (cond ((or (< num-handles 0) (> num-handles 64)) rc-out-of-range)
          ((and (> num-handles 0) (not (vm-mapped handles (* 4 num-handles)))) rc-invalid-pointer)
          ((and (/= user-buf-p 0) (/= (setq r (vm-ipc-user-buffer srv-buf srv-size)) rc-ok)) r)
          ((/= (setq r (ksess-reply reply-target buf sz)) rc-ok) r)
          (t (ksess-receive handles num-handles timeout-ns srv-buf srv-size buf sz)))))

;; svcCreateSession (0x40)
(defsvc create-session
  (let* ((light (if (/= is-light 0) 1 0))
         (r (ksess-new-pair light 0)))
    (declare (type (unsigned-byte 8) light) (type (unsigned-byte 32) r))
    (when (= r rc-ok)
      (setq out-server-session-handle *ksess-new-srv*
            out-client-session-handle *ksess-new-cli*))
    r))

;; svcAcceptSession (0x41)
(defsvc accept-session
  (let ((p (handle-object port handle-server-port)))
    (declare (type (unsigned-byte 32) p))
    (cond ((= p handle-none) rc-invalid-handle)
          ((= (aref *kport-qlen* p) 0) rc-not-found)
          (t
           (let* ((head (aref *kport-qhead* p))
                  (sh (aref *kport-queue* (+ (* p kport-qmax) head))))
             (declare (type (unsigned-byte 32) head sh))
             (setf (aref *kport-qhead* p) (mod (+ head 1) kport-qmax)
                   (aref *kport-qlen* p) (- (aref *kport-qlen* p) 1)
                   out-handle sh)
             rc-ok)))))

;; svcReplyAndReceive (0x43)
(defsvc reply-and-receive
  (let ((r (reply-and-receive-impl handles num-handles reply-target timeout-ns 0 0 0)))
    (setq out-index *ksess-reply-idx*)
    r))

;; svcReplyAndReceiveWithUserBuffer (0x44)
(defsvc reply-and-receive-with-user-buffer
  (let ((r (reply-and-receive-impl handles num-handles reply-target timeout-ns message-buffer message-buffer-size 1)))
    (setq out-index *ksess-reply-idx*)
    r))

;; svcCreatePort (0x70)
(defsvc create-port
  (if (<= max-sessions 0)
      rc-out-of-range
      (let ((p (dotimes (i kport-max kport-max)
                 (when (= (aref *kport-used* i) 0)
                   (setf (aref *kport-used* i) 1
                         (aref *kport-light* i) (if (/= is-light 0) 1 0)
                         (aref *kport-srv-open* i) 1 (aref *kport-cli-open* i) 0
                         (aref *kport-max-sess* i) max-sessions (aref *kport-active* i) 0
                         (aref *kport-qhead* i) 0 (aref *kport-qtail* i) 0 (aref *kport-qlen* i) 0)
                   (return i)))))
        (declare (type (unsigned-byte 32) p))
        (if (= p kport-max)
            rc-out-of-resource
            (let* ((sh (handle-new-kind handle-server-port p))
                   (ch (if (= sh 0) 0 (handle-new-kind handle-client-port p))))
              (declare (type (unsigned-byte 32) sh ch))
              (cond ((= sh 0) (setf (aref *kport-used* p) 0) rc-out-of-handles)
                    ((= ch 0) (handle-close sh) rc-out-of-handles)
                    (t (setf (aref *kport-cli-open* p) 1
                             out-server-handle sh
                             out-client-handle ch)
                       rc-ok)))))))

(defun kport-connect-slot (p)
  "open a new session pair to server port slot P -> Result (client handle in *KSESS-NEW-CLI*)"
  (declare (type (unsigned-byte 32) p))
  (cond ((= (aref *kport-srv-open* p) 0) rc-session-closed)
        ((or (>= (aref *kport-active* p) (aref *kport-max-sess* p))
             (>= (aref *kport-qlen* p) kport-qmax))
         rc-out-of-resource)
        (t
         (let ((r (ksess-new-pair (aref *kport-light* p) (+ p 1))))
           (declare (type (unsigned-byte 32) r))
           (when (= r rc-ok)
             (let ((tail (aref *kport-qtail* p)))
               (declare (type (unsigned-byte 32) tail))
               (setf (aref *kport-active* p) (+ (aref *kport-active* p) 1)
                     (aref *kport-queue* (+ (* p kport-qmax) tail)) *ksess-new-srv*
                     (aref *kport-qtail* p) (mod (+ tail 1) kport-qmax)
                     (aref *kport-qlen* p) (+ (aref *kport-qlen* p) 1))
               (sync-wake (+ sync-server-port p))))
           r))))

(defun kport-connect-named (name-addr)
  "connect to a local named port registered by svcManageNamedPort -> Result (client handle in *KSESS-NEW-CLI*)"
  (declare (type (unsigned-byte 64) name-addr))
  (if (not (vm-mapped name-addr 1))
      rc-invalid-pointer
      (let ((n 0) (bad 0))
        (declare (type (unsigned-byte 32) n) (type (unsigned-byte 8) bad))
        (loop while (< n 12) do
          (if (not (vm-mapped (+ name-addr n) 1))
              (progn (setq bad 1) (return))
              (let ((c (wr8 (+ name-addr n))))
                (when (= c 0) (return))
                (setq n (+ n 1)))))
        (cond ((= bad 1) rc-invalid-pointer)
              ((= n 12) rc-out-of-range)
              ((= n 0) rc-not-found)
              (t
               (dotimes (k kport-max rc-not-found)
                 (when (and (= (aref *kport-used* k) 1) (= (aref *kport-named-used* k) 1))
                   (let ((eq 1))
                     (dotimes (i 12)
                       (when (/= (aref *kport-names* (+ (* k 12) i)) (if (< i n) (wr8 (+ name-addr i)) 0))
                         (setq eq 0)))
                     (when (= eq 1) (return (kport-connect-slot k)))))))))))

;; svcConnectToPort (0x72)
(defsvc connect-to-port
  (let ((p (handle-object port handle-client-port)))
    (declare (type (unsigned-byte 32) p))
    (if (= p handle-none)
        rc-invalid-handle
        (let ((r (kport-connect-slot p)))
          (declare (type (unsigned-byte 32) r))
          (when (= r rc-ok) (setq out-handle *ksess-new-cli*))
          r))))

;; svcSendSyncRequestLight (0x20)
(defsvc send-sync-request-light
  (let ((s (handle-object session-handle handle-light-client-session)))
    (declare (type (unsigned-byte 32) s))
    (cond ((= s handle-none) rc-invalid-handle)
          ((= (aref *ksess-srv-open* s) 0) rc-session-closed)
          ((/= (aref *ksess-state* s) ksess-idle)
           (request-park (logior (ash ksess-park-tag 56) s) 0)
           rc-ok)
          (t
           (let ((me *thr-current*) (base (* s 7)))
             (declare (type (unsigned-byte 32) me base))
             (dotimes (i 7) (setf (aref *ksess-light-regs* (+ base i)) (k-reg me (+ i 1))))
             (setf (aref *ksess-client* s) me (aref *ksess-state* s) ksess-pending)
             (sched-block me wait-ipc s 0)
             (dotimes (w thread-max)
               (when (and (= (aref *thr-state* w) thread-waiting)
                          (= (aref *thr-wait* w) wait-reply)
                          (= (aref *thr-wobj* w) (+ sync-light-session s)))
                 (dotimes (i 7) (k-set-reg w (+ i 1) (aref *ksess-light-regs* (+ base i))))
                 (setf (aref *ksess-state* s) ksess-active)
                 (sched-wake w rc-ok)
                 (return)))
             rc-ok)))))

;; svcReplyAndReceiveLight (0x42)
(defsvc reply-and-receive-light
  (let ((s (handle-object handle handle-light-server-session)))
    (declare (type (unsigned-byte 32) s))
    (cond ((= s handle-none) rc-invalid-handle)
          (t
           (let ((reply-rc rc-ok) (base (* s 7)))
             (declare (type (unsigned-byte 32) reply-rc base))
             (when (= (aref *ksess-state* s) ksess-active)
               (let ((cli (aref *ksess-client* s)))
                 (declare (type (unsigned-byte 32) cli))
                 (if (= (aref *ksess-cli-open* s) 0)
                     (setq reply-rc rc-session-closed)
                     (when (< cli thread-max)
                       (dotimes (i 7) (k-set-reg cli (+ i 1) (k-reg *thr-current* (+ i 1))))
                       (sched-wake cli rc-ok)))
                 (setf (aref *ksess-client* s) thread-max (aref *ksess-state* s) ksess-idle)
                 (ksess-resume-senders s)))
             (cond ((/= reply-rc rc-ok) reply-rc)
                   ((= (aref *ksess-state* s) ksess-pending)
                    (dotimes (i 7) (k-set-reg *thr-current* (+ i 1) (aref *ksess-light-regs* (+ base i))))
                    (setf (aref *ksess-state* s) ksess-active)
                    rc-ok)
                   ((= (aref *ksess-cli-open* s) 0) rc-session-closed)
                   (t
                    (sched-block *thr-current* wait-reply (+ sync-light-session s) 0)
                    (setf (aref *thr-warg0* *thr-current*) 0 (aref *thr-warg1* *thr-current*) 0)
                    rc-ok)))))))

;; svcManageNamedPort (0x71)
(defsvc manage-named-port
  (cond ((<= max-sessions 0) rc-out-of-range)
        ((not (vm-mapped name 1)) rc-invalid-pointer)
        (t
         (let ((n 0) (bad 0))
           (declare (type (unsigned-byte 32) n) (type (unsigned-byte 8) bad))
           (loop while (< n 12) do
             (if (not (vm-mapped (+ name n) 1))
                 (progn (setq bad 1) (return))
                 (let ((c (wr8 (+ name n))))
                   (when (= c 0) (return))
                   (setq n (+ n 1)))))
           (cond ((= bad 1) rc-invalid-pointer)
                 ((or (= n 0) (= n 12)) rc-out-of-range)
                 (t
                  (let ((dup 0))
                    (declare (type (unsigned-byte 8) dup))
                    (dotimes (k kport-max)
                      (when (= (aref *kport-named-used* k) 1)
                        (let ((eq 1))
                          (dotimes (i 12)
                            (when (/= (aref *kport-names* (+ (* k 12) i)) (if (< i n) (wr8 (+ name i)) 0))
                              (setq eq 0)))
                          (when (= eq 1) (setq dup 1)))))
                    (if (= dup 1)
                        rc-busy
                        (let ((p (dotimes (i kport-max kport-max)
                                   (when (= (aref *kport-used* i) 0)
                                     (setf (aref *kport-used* i) 1 (aref *kport-light* i) 0
                                           (aref *kport-srv-open* i) 1 (aref *kport-cli-open* i) 0
                                           (aref *kport-named-used* i) 1
                                           (aref *kport-max-sess* i) max-sessions (aref *kport-active* i) 0
                                           (aref *kport-qhead* i) 0 (aref *kport-qtail* i) 0 (aref *kport-qlen* i) 0)
                                     (dotimes (j 12)
                                       (setf (aref *kport-names* (+ (* i 12) j)) (if (< j n) (wr8 (+ name j)) 0)))
                                     (return i)))))
                          (declare (type (unsigned-byte 32) p))
                          (if (= p kport-max)
                              rc-out-of-resource
                              (let ((sh (handle-new-kind handle-server-port p)))
                                (declare (type (unsigned-byte 32) sh))
                                (if (= sh 0)
                                    (progn (setf (aref *kport-used* p) 0 (aref *kport-named-used* p) 0)
                                           rc-out-of-handles)
                                    (progn (setq out-server-handle sh) rc-ok)))))))))))))

;; svcSendAsyncRequestWithUserBuffer (0x23)
(defsvc send-async-request-with-user-buffer
  (let ((r (vm-ipc-user-buffer message-buffer message-buffer-size)))
    (declare (type (unsigned-byte 32) r))
    (if (/= r rc-ok)
        r
        (let ((s (handle-object session-handle handle-client-session)))
          (declare (type (unsigned-byte 32) s))
          (cond ((= s handle-none) rc-invalid-handle)
                ((= (aref *ksess-srv-open* s) 0) rc-session-closed)
                (t (let ((eh (event-give 1)))
                     (declare (type (unsigned-byte 32) eh))
                     (if (= eh 0)
                         rc-out-of-handles
                         (progn (setq out-event-handle eh) rc-ok)))))))))
