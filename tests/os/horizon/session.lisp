;; Horizon's local IPC sessions and ports (src/os/horizon/kernel/session.lisp):
;; CreateSession, CreatePort, AcceptSession, ConnectToPort, ReplyAndReceive,
;; ReplyAndReceiveWithUserBuffer, SendSyncRequest / WithUserBuffer on a
;; client session, WaitSynchronization, CancelSynchronization, and CloseHandle.
(in-package :os.horizon.kernel)

(defconstant +handles+ #x06100000)
(defconstant +ubuf-cli+ #x10000000)
(defconstant +ubuf-srv+ #x10002000)

(defun cpu (slot) (aref *k-cpu* slot))
(defun xreg (slot i) (aref (a64-x (cpu slot)) i))
(defun call-on (slot fn &rest args)
  "run SVC FN on thread SLOT with ARGS in X0.. -> W0"
  (let ((was *thr-current*))
    (setq *thr-current* slot)
    (loop for a in args for i from 0 do (setf (aref (a64-x (cpu slot)) i) (wrap 64 a)))
    (funcall fn (cpu slot))
    (setq *thr-current* was)
    (wrap 32 (xreg slot 0))))

(defun wait-on (slot hs timeout)
  (let ((was *thr-current*))
    (setq *thr-current* slot)
    (loop for h in hs for i from 0 do (ww32 (+ +handles+ (* 4 i)) h))
    (setf (aref (a64-x (cpu slot)) 1) +handles+
          (aref (a64-x (cpu slot)) 2) (length hs)
          (aref (a64-x (cpu slot)) 3) (wrap 64 timeout))
    (svc-wait-synchronization (cpu slot))
    (setq *thr-current* was)
    (format nil "~X, index ~D" (wrap 32 (xreg slot 0)) (sext 32 (wrap 32 (xreg slot 1))))))

(defun rnr (slot hs reply timeout &optional (ubuf 0) (usz 0))
  (let ((was *thr-current*))
    (setq *thr-current* slot)
    (loop for h in hs for i from 0 do (ww32 (+ +handles+ (* 4 i)) h))
    (if (= ubuf 0)
        (progn
          (setf (aref (a64-x (cpu slot)) 1) +handles+
                (aref (a64-x (cpu slot)) 2) (length hs)
                (aref (a64-x (cpu slot)) 3) reply
                (aref (a64-x (cpu slot)) 4) (wrap 64 timeout))
          (svc-reply-and-receive (cpu slot)))
        (progn
          (setf (aref (a64-x (cpu slot)) 1) ubuf
                (aref (a64-x (cpu slot)) 2) usz
                (aref (a64-x (cpu slot)) 3) +handles+
                (aref (a64-x (cpu slot)) 4) (length hs)
                (aref (a64-x (cpu slot)) 5) reply
                (aref (a64-x (cpu slot)) 6) (wrap 64 timeout))
          (svc-reply-and-receive-with-user-buffer (cpu slot))))
    (setq *thr-current* was)
    (format nil "~X, index ~D" (wrap 32 (xreg slot 0)) (sext 32 (wrap 32 (xreg slot 1))))))

(defvar *fails* 0)
(defun check (what got want)
  (format t "~A: ~S~:[  WRONG, want ~S~;~]~%" what got (equal got want) want)
  (unless (equal got want) (incf *fails*)))

(kernel-reset)
(vm-reset)
(vm-change +handles+ #x1000 7 ms-normal perm-rw ma-all 0)
(vm-change +ubuf-cli+ #x1000 7 ms-normal perm-rw ma-all 0)
(vm-change +ubuf-srv+ #x1000 7 ms-normal perm-rw ma-all 0)
;; set up thread 0 (client) and thread 1 (server)
(defparameter *t0* (thread-new 0 0 #x07000000 44 0))
(defparameter *t1* (thread-new 0 0 #x07100000 44 0))
(thread-start *t0*)
(thread-start *t1*)
(setq *thr-current* *t0*)

(format t "---- CreateSession and WaitSynchronization~%")
(let* ((rc (call-on *t0* #'svc-create-session 0 0 0 #x1234))
       (sh (wrap 32 (xreg *t0* 1)))
       (ch (wrap 32 (xreg *t0* 2)))
       (ss (handle-object sh handle-server-session))
       (cs (handle-object ch handle-client-session)))
  (check "CreateSession normal" (list rc (= ss cs) (< ss ksess-max)) '(0 t t))
  (check "WaitSynchronization server not signaled" (wait-on *t0* (list sh) 0) "EA01, index -1")
  (check "WaitSynchronization client: InvalidHandle" (wait-on *t0* (list ch) 0) "E401, index -1")
  (handle-close ch)
  (check "WaitSynchronization after client closed" (wait-on *t0* (list sh) 0) "0, index 0")
  (check "ReplyAndReceive after client closed" (rnr *t1* (list sh) 0 0) "F601, index 0")
  (handle-close sh)
  (check "session slot freed after both ends closed" (aref *ksess-used* ss) 0))

(let* ((rc (call-on *t0* #'svc-create-session 0 0 1 0))
       (sh (wrap 32 (xreg *t0* 1)))
       (ch (wrap 32 (xreg *t0* 2))))
  (check "CreateSession light handles"
         (list rc
               (/= (handle-object sh handle-light-server-session) handle-none)
               (/= (handle-object ch handle-light-client-session) handle-none)
               (wait-on *t0* (list sh) 0)
               (wait-on *t0* (list ch) 0))
         '(0 t t "E401, index -1" "E401, index -1"))
  (handle-close sh)
  (handle-close ch))

(format t "~%---- local SendSyncRequest and ReplyAndReceive round-trip~%")
(let* ((rc (call-on *t0* #'svc-create-session 0 0 0 0))
       (sh (wrap 32 (xreg *t0* 1)))
       (ch (wrap 32 (xreg *t0* 2)))
       (tls0 (aref *k-tls* *t0*))
       (tls1 (aref *k-tls* *t1*)))
  (declare (ignore rc))
  ;; Client sends first, server receives and replies
  (ww32 tls0 #xCAFE1234)
  (ww32 (+ tls0 4) #xDEADBEEF)
  (check "SendSyncRequest blocks client"
         (list (call-on *t0* #'os.horizon.ipc::svc-send-sync-request ch) (aref *thr-state* *t0*))
         (list 0 thread-waiting))
  (check "WaitSynchronization sees pending request" (wait-on *t1* (list sh) 0) "0, index 0")
  (check "ReplyAndReceive receives request"
         (list (rnr *t1* (list sh) 0 0) (wr32 tls1) (wr32 (+ tls1 4)))
         '("0, index 0" #xCAFE1234 #xDEADBEEF))
  (ww32 tls1 #x87654321)
  (check "ReplyAndReceive replies and times out on 0 handles"
         (list (rnr *t1* '() sh 0) (aref *thr-state* *t0*) (wrap 32 (xreg *t0* 0)) (wr32 tls0))
         (list "EA01, index -1" thread-ready 0 #x87654321))
  ;; Server blocks in ReplyAndReceive first, client sends and wakes it
  (ww32 tls1 0)
  (check "ReplyAndReceive blocks when idle"
         (list (rnr *t1* (list sh) 0 -1) (aref *thr-state* *t1*))
         (list "0, index -1" thread-waiting))
  (ww32 tls0 #x11223344)
  (call-on *t0* #'os.horizon.ipc::svc-send-sync-request ch)
  (check "client SendSyncRequest wakes blocked server with message"
         (list (aref *thr-state* *t1*) (wrap 32 (xreg *t1* 0)) (wrap 32 (xreg *t1* 1)) (wr32 tls1))
         (list thread-ready 0 0 #x11223344))
  (ww32 tls1 #x55667788)
  (rnr *t1* '() sh 0)
  (check "second reply arrives at client" (list (wrap 32 (xreg *t0* 0)) (wr32 tls0)) '(0 #x55667788))
  ;; UserBuffer round-trip + alignment/size/null checks
  (check "ReplyAndReceiveWithUserBuffer misaligned"
         (rnr *t1* '() 0 0 (+ +ubuf-srv+ 4) #x1000) "CC01, index -1")
  (check "ReplyAndReceiveWithUserBuffer size 0"
         (rnr *t1* '() 0 0 +ubuf-srv+ 0) "CA01, index -1")
  (check "ReplyAndReceiveWithUserBuffer null buffer"
         (let ((was *thr-current*))
           (setq *thr-current* *t1*)
           (setf (aref (a64-x (cpu *t1*)) 1) 0
                 (aref (a64-x (cpu *t1*)) 2) #x1000
                 (aref (a64-x (cpu *t1*)) 3) +handles+
                 (aref (a64-x (cpu *t1*)) 4) 0
                 (aref (a64-x (cpu *t1*)) 5) 0
                 (aref (a64-x (cpu *t1*)) 6) 0)
           (svc-reply-and-receive-with-user-buffer (cpu *t1*))
           (setq *thr-current* was)
           (format nil "~X, index ~D" (wrap 32 (xreg *t1* 0)) (sext 32 (wrap 32 (xreg *t1* 1)))))
         "D401, index -1")
  (ww32 +ubuf-cli+ #xAABBCCDD)
  (call-on *t0* #'os.horizon.ipc::svc-send-sync-request-with-user-buffer +ubuf-cli+ #x1000 ch)
  (check "ReplyAndReceiveWithUserBuffer receives"
         (list (rnr *t1* (list sh) 0 0 +ubuf-srv+ #x1000) (wr32 +ubuf-srv+))
         '("0, index 0" #xAABBCCDD))
  (ww32 +ubuf-srv+ #x01020304)
  (rnr *t1* '() sh 0 +ubuf-srv+ #x1000)
  (check "UserBuffer reply reaches client" (list (wrap 32 (xreg *t0* 0)) (wr32 +ubuf-cli+)) '(0 #x01020304))
  ;; Server closes while client waits
  (call-on *t0* #'os.horizon.ipc::svc-send-sync-request ch)
  (handle-close sh)
  (check "closing server wakes blocked client with SessionClosed"
         (list (aref *thr-state* *t0*) (wrap 32 (xreg *t0* 0)))
         (list thread-ready #xF601))
  (check "SendSyncRequest after server closed: SessionClosed"
         (call-on *t0* #'os.horizon.ipc::svc-send-sync-request ch) #xF601)
  (handle-close ch))

(format t "~%---- ReplyAndReceive errors and CancelSynchronization~%")
(let* ((rc (call-on *t0* #'svc-create-session 0 0 0 0))
       (sh (wrap 32 (xreg *t0* 1)))
       (ch (wrap 32 (xreg *t0* 2))))
  (declare (ignore rc))
  (check "ReplyAndReceive 0 handles timeout 0: TimedOut" (rnr *t1* '() 0 0) "EA01, index -1")
  (setf (aref (a64-x (cpu *t1*)) 1) +handles+ (aref (a64-x (cpu *t1*)) 2) (wrap 64 -1)
        (aref (a64-x (cpu *t1*)) 3) 0 (aref (a64-x (cpu *t1*)) 4) 0)
  (let ((was *thr-current*)) (setq *thr-current* *t1*) (svc-reply-and-receive (cpu *t1*)) (setq *thr-current* was))
  (check "ReplyAndReceive num_handles -1: OutOfRange" (wrap 32 (xreg *t1* 0)) #xEE01)
  (setf (aref (a64-x (cpu *t1*)) 1) +handles+ (aref (a64-x (cpu *t1*)) 2) 65
        (aref (a64-x (cpu *t1*)) 3) 0 (aref (a64-x (cpu *t1*)) 4) 0)
  (let ((was *thr-current*)) (setq *thr-current* *t1*) (svc-reply-and-receive (cpu *t1*)) (setq *thr-current* was))
  (check "ReplyAndReceive num_handles 65: OutOfRange" (wrap 32 (xreg *t1* 0)) #xEE01)
  (check "ReplyAndReceive bad reply_target: InvalidHandle" (rnr *t1* (list sh) ch 0) "E401, index -1")
  (check "ReplyAndReceive idle reply_target: InvalidState" (rnr *t1* (list sh) sh 0) "FA01, index -1")
  (check "ReplyAndReceive bad handle in list: InvalidHandle" (rnr *t1* (list #x1234) 0 0) "E401, index -1")
  (ww32 (aref *k-tls* *t0*) #x2468ACE0)
  (call-on *t0* #'os.horizon.ipc::svc-send-sync-request ch)
  (check "ReplyAndReceive bad second handle preserves pending first session"
         (list (rnr *t1* (list sh #x1234) 0 0)
               (rnr *t1* (list sh) 0 0)
               (wr32 (aref *k-tls* *t1*)))
         '("E401, index -1" "0, index 0" #x2468ACE0))
  (rnr *t1* '() sh 0)
  (rnr *t1* (list sh) 0 -1)
  (check "CancelSynchronization wakes ReplyAndReceive"
         (list (call-on *t0* #'svc-cancel-synchronization (aref *k-handle* *t1*))
               (aref *thr-state* *t1*) (wrap 32 (xreg *t1* 0)) (sext 32 (wrap 32 (xreg *t1* 1))))
         (list 0 thread-ready #xEC01 -1))
  (handle-close sh)
  (handle-close ch))

(format t "~%---- CreatePort, ConnectToPort, AcceptSession~%")
(check "CreatePort max_sessions 0: OutOfRange" (call-on *t0* #'svc-create-port 0 0 0 0 0) #xEE01)
(let* ((rc (call-on *t0* #'svc-create-port 0 0 2 0 0))
       (sp (wrap 32 (xreg *t0* 1)))
       (cp (wrap 32 (xreg *t0* 2))))
  (check "CreatePort ok" rc 0)
  (check "AcceptSession empty: NotFound" (call-on *t1* #'svc-accept-session 0 sp) #xF201)
  (check "WaitSynchronization server port idle" (wait-on *t1* (list sp) 0) "EA01, index -1")
  (let* ((rc1 (call-on *t0* #'svc-connect-to-port 0 cp)) (c1 (wrap 32 (xreg *t0* 1)))
         (rc2 (call-on *t0* #'svc-connect-to-port 0 cp)) (c2 (wrap 32 (xreg *t0* 1)))
         (rc3 (call-on *t0* #'svc-connect-to-port 0 cp)))
    (check "ConnectToPort up to max_sessions, 3rd OutOfResource" (list rc1 rc2 rc3) (list 0 0 #xCE01))
    (check "WaitSynchronization server port signaled" (wait-on *t1* (list sp) 0) "0, index 0")
    (let* ((ar1 (call-on *t1* #'svc-accept-session 0 sp)) (s1 (wrap 32 (xreg *t1* 1)))
           (ar2 (call-on *t1* #'svc-accept-session 0 sp)) (s2 (wrap 32 (xreg *t1* 1)))
           (ar3 (call-on *t1* #'svc-accept-session 0 sp)))
      (check "AcceptSession 1, 2, empty" (list ar1 ar2 ar3) (list 0 0 #xF201))
      (handle-close c1)
      (handle-close s1)
      (let* ((rc4 (call-on *t0* #'svc-connect-to-port 0 cp)) (c4 (wrap 32 (xreg *t0* 1)))
             (ar4 (call-on *t1* #'svc-accept-session 0 sp)) (s4 (wrap 32 (xreg *t1* 1))))
        (check "ConnectToPort succeeds again after closing one session" (list rc4 ar4) '(0 0))
        (handle-close c4)
        (handle-close s4))
      (handle-close c2)
      (handle-close s2)))
  (handle-close cp)
  (handle-close sp))

(format t "~%---- resource and handle table limits~%")
(let ((srvs (loop repeat ksess-max
                  collect (let ((r (call-on *t0* #'svc-create-session 0 0 0 0)))
                            (when (= r 0) (handle-close (wrap 32 (xreg *t0* 2))))
                            (list r (wrap 32 (xreg *t0* 1)))))))
  (check "64 CreateSession calls fill session table"
         (list (every (lambda (p) (= (first p) 0)) srvs)
               (call-on *t0* #'svc-create-session 0 0 0 0))
         (list t #xCE01))
  (dolist (p srvs) (handle-close (second p))))

(let ((evs (loop for h = (event-give 0) until (= h 0) collect h)))
  (handle-close (car evs))
  (let ((rc (call-on *t0* #'svc-create-session 0 0 0 0))
        (used (count 1 *ksess-used*)))
    (check "CreateSession with 1 handle free: OutOfHandles, 0 leaked sessions" (list rc used) (list #xD201 0)))
  (mapc #'handle-close (cdr evs)))

(format t "~:[~D FAIL~;PASS~]~%" (= *fails* 0) *fails*)
