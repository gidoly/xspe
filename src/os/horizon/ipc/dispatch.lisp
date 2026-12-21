;;;; dispatch.lisp - each interface's commands to their bodies, the services by name, and the IPC SVCs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; Made at transpile time from the interface table (iface.lisp) and
;;;; the commands' bodies, so it loads after every service: a CASE on the
;;;; interface, then on the command, no table at run time. For each command,
;;;; as ScarletNX's generated dispatchers do (tools/swipc/swipc.c,
;;;; [SCARLETNX]): a domain request with another number of objects than the
;;;; command takes, InvalidInObjectCount; then a request whose pid flag,
;;;; descriptors, copy handles or raw data are not the command's,
;;;; InvalidCmifRequest; a command that takes objects on a plain session,
;;;; NotSupported; then its body, or for a command with none the answer of
;;;; iface.lisp's header. A command the interface does not declare goes to
;;;; its fallback: stub_ok (ipc-stub-ok), quiet_ok (success), ipc_unknown
;;;; (UnknownMethodId), or a function of the service area (defipc-fallback).
;;;; The stand-in (interface 0) answers each command as stub_ok does. The
;;;; services by name are the table's and the aliases (defipc-alias).
;;;;
;;;; The SVCs (Switchbrew "SVC", [SWITCHBREW]; ScarletNX's svc.c):
;;;;
;;;;   * ConnectToNamedPort (0x1F): a session to the service the name at
;;;;     NAME gives, at most 11 characters and a NUL in 12 bytes (else
;;;;     OutOfRange, or InvalidPointer if a page before the NUL is
;;;;     unmapped), one the kit has (else NotFound). As in ScarletNX, a
;;;;     port is any service's name, not "sm:" alone.
;;;;   * SendSyncRequest (0x21): the request in the thread's TLS, its first
;;;;     0x100 bytes, served at once on the calling thread. A service may
;;;;     park it (the kernel's request-park): no reply is written, and the
;;;;     SVC runs again when the wait ends.
;;;;   * SendSyncRequestWithUserBuffer (0x22): the request in the buffer
;;;;     the program gives, all of it. The buffer: an address off a page,
;;;;     InvalidAddress; a size of 0 or not of whole pages, InvalidSize; a
;;;;     range out of the space, or blocks not all of one state that allows
;;;;     IPC user buffers, RW, with no attribute, InvalidCurrentMemory
;;;;     (ScarletNX's ipc.c, ipc_user_buffer). Then as SendSyncRequest.
;;;;   * CloseHandle closes a session (the kernel's, object.lisp).

(in-package :os.horizon.ipc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun iface-dispatch-name (n)
    (intern (format nil "IFACE-~D-DISPATCH" n) (find-package "OS.HORIZON.IPC")))

  (defun fallback-form (name fallback)
    (cond ((string= fallback "stub_ok") '(ipc-stub-ok o))
          ((string= fallback "quiet_ok") 'rc-ok)
          ((string= fallback "ipc_unknown") '(ipc-unknown o))
          ((assoc fallback *ipc-fallbacks* :test #'string=) `(,(cdr (assoc fallback *ipc-fallbacks* :test #'string=)) o))
          (t (error "~A: the fallback ~A is not ported" name fallback))))

  (defun service-word (s)
    "the 8 bytes of the service name S as sm reads them"
    (let ((w 0)) (dotimes (i (length s) w) (setq w (logior w (ash (char-code (char s i)) (* 8 i)))))))

  (defun service-fallback-p (fallback)
    "the fallback is a function of the service area (defipc-fallback), not one of sf's"
    (and (assoc fallback *ipc-fallbacks* :test #'string=) t))

  (defun stand-in-outs (plist)
    "an @unserved command's objects and handles out: a stand-in object of each
     one's interface (ipc-stand-in-obj) and an event no one signals for each
     handle (ipc-stand-in-handle)"
    (mapcan (lambda (a)
              (when (eq (third a) :out)
                (case (fourth a)
                  (:object `((out-obj (ipc-stand-in-obj ,(iface-number (getf (nthcdr 4 a) :interface))))))
                  (:handle `((,(if (= (getf (nthcdr 4 a) :move) 1) 'out-move-h 'out-copy-h) (ipc-stand-in-handle)))))))
            (getf plist :args)))

  (defun command-case (name n entry fallback)
    "the CASE clause of command ENTRY of interface NAME (number N), or nil
     for none: an @unserved command of an interface whose fallback is the
     service's own function goes to that function, as an undeclared one"
    (let* ((id (first entry)) (plist (nthcdr 3 entry)) (fn (ipc-body name id)) (in-objs (getf plist :in-objs))
           (key (logior (ash (+ n 1) 16) (logand id #xFFFF))) (unserved (eql (getf plist :unserved) 1)))
      (cond
        ((and unserved (not fn) (service-fallback-p fallback)) nil)
        ((and (eql (getf plist :nosig) 1) (not fn)) `(,id (ipc-nosig o ,key)))
        (unserved
         `(,id (let ((r (ipc-check o ,in-objs ,(getf plist :pid) ,(getf plist :na) ,(getf plist :nb) ,(getf plist :nx)
                                   ,(getf plist :ncopy) ,(getf plist :in-size) ,(getf plist :tipc-in-size))))
                 (declare (type (unsigned-byte 32) r))
                 (if (/= r 0)
                     r
                     ,(if fn
                          `(,fn o)
                          `(progn (setq *rp-size* ,(getf plist :out-size)) ,@(stand-in-outs plist)
                                  (ipc-todo o ,key)))))))
        (t
         `(,id
           (cond ((not (ipc-objects ,in-objs)) (ipc-bad-objects o))
                 ((not (ipc-counts ,(getf plist :pid) ,(getf plist :na) ,(getf plist :nb) ,(getf plist :nx)
                                   ,(getf plist :ncopy) ,(getf plist :in-size) ,(getf plist :tipc-in-size)))
                  (ipc-bad-request o))
                 ,@(when (> in-objs 0) '(((= *rq-domain* 0) (ipc-bad-objects o))))
                 (t ,(cond (fn `(,fn o))
                           ((= (getf plist :stub) 1) `(progn (setq *rp-size* ,(getf plist :out-size)) rc-ok))
                           (t `(progn (setq *rp-size* ,(getf plist :out-size))
                                      (ipc-todo o ,key))))))))))))

(defun ipc-unknown (o)
  "sf's answer to a command the interface does not have"
  (declare (type (unsigned-byte 32) o))
  (setq *ipc-unknown* (+ *ipc-unknown* 1))
  (when (ipc-say-once (logior (ash (+ (aref *obj-iface* o) 1) 16) (logand *rq-cmd* #xFFFF)))
    (ipc-say 1 "ipc: [unknown] " (say-object o) " cmd " (udec *rq-cmd*) " -> UnknownMethodId"))
  rc-sf-unknown-method)

(defmacro define-ipc-dispatch ()
  (let ((n 0) (fns nil))
    (dolist (f *ipc-ifaces*)
      (incf n)
      (let ((name (first f)) (plist (second f)))
        (push `(defun ,(iface-dispatch-name n) (o)
                 ,(format nil "the commands of ~A" name)
                 (declare (type (unsigned-byte 32) o))
                 (case *rq-cmd*
                   ,@(remove nil (mapcar (lambda (e) (command-case name n e (getf plist :fallback)))
                                         (getf plist :commands)))
                   (t ,(fallback-form name (getf plist :fallback)))))
              fns)))
    `(progn
       ,@(nreverse fns)
       (defun iface-dispatch (o)
         "the request goes to object O's interface -> the result"
         (declare (type (unsigned-byte 32) o))
         (case (aref *obj-iface* o)
           ,@(let ((k 0)) (mapcar (lambda (f) (declare (ignore f)) (incf k) `(,k (,(iface-dispatch-name k) o)))
                                  *ipc-ifaces*))
           (t (ipc-stub-ok o))))
       (defun service-iface (name)
         "the interface that serves the service NAME (its 8 bytes as sm reads them), or 0"
         (declare (type (unsigned-byte 64) name))
         (case name
           ,@(let ((k 0) (cases nil))
               (dolist (f *ipc-ifaces* (nreverse cases))
                 (incf k)
                 (dolist (s (getf (second f) :services))
                   (push `(,(second s) ,k) cases))
                 (dolist (a *ipc-aliases*)
                   (when (string= (second a) (first f))
                     (push `(,(service-word (first a)) ,k) cases)))))
           (t 0)))
       (defun iface-say-name (n)
         "write interface N's name"
         (declare (type (unsigned-byte 32) n))
         (case n
           ,@(let ((k 0)) (mapcar (lambda (f) (incf k) `(,k (host-write-string ,(first f)))) *ipc-ifaces*))
           (t (host-write-string "?")))
         nil)
       (defun iface-ptrbuf (n)
         "the pointer buffer size of interface N (QueryPointerBufferSize)"
         (declare (type (unsigned-byte 32) n))
         (case n
           ,@(let ((k 0) (cases nil))
               (dolist (f *ipc-ifaces* (nreverse cases))
                 (incf k)
                 (let ((pb (getf (second f) :ptrbuf)))
                   (when pb (push `(,k ,pb) cases)))))
           (t +pointer-buffer+)))
       (defconstant +iface-count+ ,n))))

(define-ipc-dispatch)

;;; ---- the SVCs ------------------------------------------------------------------------------------

(defun port-name (a)
  "the name of at most 8 characters at A, NUL-terminated in 12 bytes, as a
   word -> the word; 0 for an empty name or one of 9 to 11 characters (no
   service has one); #xFFFFFFFFFFFFFFFE when an unmapped page stops the read
   before a NUL (InvalidPointer); #xFFFFFFFFFFFFFFFF with no NUL in 12 mapped bytes"
  (declare (type (unsigned-byte 64) a))
  (let ((m (vm-mapped-run a 12)) (n 12) (w 0))
    (declare (type (unsigned-byte 64) m) (type (unsigned-byte 32) n) (type (unsigned-byte 64) w))
    (dotimes (i m)
      (when (and (= n 12) (= (wr8 (+ a i)) 0)) (setq n i)))
    (cond ((= n 12) (if (< m 12) #xFFFFFFFFFFFFFFFE #xFFFFFFFFFFFFFFFF))
          ((> n 8) 0)
          (t (dotimes (i n) (setq w (logior w (ash (wr8 (+ a i)) (* 8 i)))))
             w))))

(defsvc connect-to-named-port
  (let ((lr (kport-connect-named name)))
    (declare (type (unsigned-byte 32) lr))
    (if (/= lr rc-not-found)
        (progn (when (= lr rc-ok) (setq out-handle *ksess-new-cli*)) lr)
        (let ((w (port-name name)))
          (cond ((= w #xFFFFFFFFFFFFFFFE) rc-invalid-pointer)
                ((= w #xFFFFFFFFFFFFFFFF) rc-out-of-range)
                ((or (= w 0) (= (service-iface w) 0)) rc-not-found)
                (t (let ((o (obj-new (service-iface w) w)))
                     (if (= o obj-max)
                         rc-out-of-handles
                         (let ((h (session-new o)))
                           (setq out-handle h)
                           (if (= h 0) rc-out-of-handles rc-ok))))))))))

(defsvc send-sync-request
  (if (/= (handle-object session-handle handle-client-session) handle-none)
      (ksess-send session-handle (aref *k-tls* *thr-current*) +msg-size+)
      (ipc-request session-handle (aref *k-tls* *thr-current*) +msg-size+)))

;; svcSendSyncRequestWithUserBuffer (ScarletNX's svc_SendSyncRequestWithUserBuffer): the buffer as the kernel locks
;; it (the kernel's vm-ipc-user-buffer), then the request in it, of its size
(defsvc send-sync-request-with-user-buffer
  (let ((r (vm-ipc-user-buffer message-buffer message-buffer-size)))
    (declare (type (unsigned-byte 32) r))
    (if (/= r rc-ok)
        r
        (if (/= (handle-object session-handle handle-client-session) handle-none)
            (ksess-send session-handle message-buffer message-buffer-size)
            (ipc-request session-handle message-buffer message-buffer-size)))))

;; svcSendAsyncRequestWithUserBuffer (0x23, UNVERIFIED): validate buffer & session handle, give signaled completion event, serve into user buffer
(defsvc send-async-request-with-user-buffer
  (let ((r (vm-ipc-user-buffer message-buffer message-buffer-size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((and (= (handle-object session-handle handle-session) handle-none)
                (= (handle-object session-handle handle-client-session) handle-none))
           rc-invalid-handle)
          (t
           (let ((ev (event-give 1)))
             (declare (type (unsigned-byte 32) ev))
             (if (= ev 0)
                 rc-out-of-handles
                 (let ((res (if (/= (handle-object session-handle handle-client-session) handle-none)
                                (ksess-send session-handle message-buffer message-buffer-size)
                                (ipc-request session-handle message-buffer message-buffer-size))))
                   (declare (type (unsigned-byte 32) res))
                   (if (= res rc-ok)
                       (progn
                         (setq out-event-handle ev)
                         res)
                       (progn
                         (handle-close ev)
                         (setq out-event-handle 0)
                         res)))))))))
