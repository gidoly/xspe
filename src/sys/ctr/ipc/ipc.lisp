;;;; ipc.lisp - sessions, SendSyncRequest, the srv: port, and the answers of commands the kit does not describe.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A session is an object of the kernel (hle.lisp) whose A is its
;;;; interface's number (iface.lisp). ConnectToPort gives a session of srv:
;;;; (the only named port an application connects to); srv:'s
;;;; GetServiceHandle gives the others (service/srv.lisp).
;;;;
;;;; (ipc-request h): SendSyncRequest on the session H names. The request is
;;;; in the current thread's command buffer (*CB*); a body that must wait
;;;; parks it (IPC-PARK) unanswered, to be sent again; its translate words are
;;;; walked [SCARLETNX src/3ds/ipc/ipc.c] [3DBREW "IPC"] (unverified): a
;;;; process ID descriptor (#x20) gets the application's ID (#x10) in its
;;;; word; handles (copied or moved), static buffers, PXI and mapped buffers
;;;; need nothing more in one process with one address space. Then the
;;;; command's body runs and writes the reply over the request.
;;;;
;;;; A service the kit does not have gets a stand-in session, whose every
;;;; command answers success and zeros in the reply's other words, said once
;;;; for each name (README.md, an open question: the console would not give
;;;; the handle); so does a command the kit does not describe, as ScarletNX's
;;;; system.c answers one [SCARLETNX src/3ds/services/system.c].

(in-package :sys.ctr.hle)

(declaim (type u32 *cb* *ipc-obj* *ipc-cmd* *ipc-count* *ipc-unknown-count* *ipc-todo-count* *ipc-parked*)
         (type (simple-array u8 (32)) *ipc-timed-out*))
(defparameter *cb* 0)                ; the command buffer of the request being answered
(defparameter *ipc-obj* 0)           ; its session
(defparameter *ipc-cmd* 0)           ; its command's id
(defparameter *ipc-count* 0)
(defparameter *ipc-unknown-count* 0)
(defparameter *ipc-todo-count* 0)
(defparameter *ipc-parked* 0)        ; the request's body parked its thread: no reply yet
(defparameter *ipc-timed-out* (make-array 32 :element-type 'u8 :initial-element 0))   ; each thread's last park

;; the stand-in's interface: no command, every one answered by IPC-UNKNOWN
(defctr-interface "xspe::ctr::standin" :services () :commands ())

(defun session-new (iface)
  "a session of interface IFACE -> its object, 0 when the table is full"
  (declare (type u32 iface))
  (let ((o (obj-new +o-session+)))
    (unless (= o 0) (setf (oa o) iface))
    o))

(defun svc-connect-to-port ()
  "ConnectToPort(R1 the port's name) -> R1 a session: srv:, err:f, or a user-created named port"
  (let* ((a (aref (arm-r *cpu*) 1))
         (iface (cond ((and (bytes= a "srv:") (= (rd8 (+ a 4)) 0)) (iface-of "snx::ctr::srv"))
                      ((and (bytes= a "err:f") (= (rd8 (+ a 5)) 0)) (iface-of "xspe::ctr::err"))
                      (t 0))))
    (declare (type u32 a iface))
    (if (/= iface 0)
        (let ((o (session-new iface)))
          (if (= o 0)
              +r-out-of-memory+
              (let ((h (obj-handle o)))
                (setf (aref (arm-r *cpu*) 1) h)
                (if (= h 0) +r-out-of-handles+ +ok+))))
        (let ((p (port-find-name a)))
          (declare (type u32 p))
          (if (/= p 0)
              (port-connect p)
              (progn
                (say 0 "ctr: ConnectToPort " (text a (cstr-len a 12)) ": unknown port")
                +r-not-found+))))))

(defun translate-in ()
  "the request's translate words: a process ID descriptor gets the application's"
  (let* ((h (rd32 *cb*)) (w (+ 1 (logand (ash h -6) #x3F))) (end (+ w (logand h #x3F))))
    (declare (type u32 h w end))
    (loop while (< w end)
          do (let ((d (rd32 (+ *cb* (* 4 w)))))
               (cond ((= (logand d #xF) 0)
                      (when (logbitp 5 d) (wr32 (+ *cb* (* 4 (+ w 1))) #x10))
                      (setq w (+ w 2 (if (logbitp 5 d) 0 (ash d -26)))))
                     (t (setq w (+ w 2)))))))
  nil)

(defun ipc-request (h)
  "SendSyncRequest(H) -> the SVC's result (the command's own is in the reply)"
  (declare (type u32 h))
  (let ((o (handle-obj h)))
    (declare (type u32 o))
    (cond ((= o 0) +r-invalid-handle+)
          ((= (okind o) +o-client-session+) (usess-send-sync o))
          ((/= (okind o) +o-session+) +r-invalid-handle+)
          (t
           (setq *cb* (+ (tls-of *cur*) #x80) *ipc-obj* o *ipc-cmd* (ash (rd32 *cb*) -16)
                 *ipc-count* (+ *ipc-count* 1))
           (when (>= *fmt-verbose* 3)
             (host-write-string "ctr: ipc ")
             (ctr-iface-say (oa o))
             (say 3 " " (hex (rd32 *cb*) 8)))
           (translate-in)
           (setq *ipc-parked* 0)
           (ctr-dispatch (oa o) *ipc-cmd*)
           (if (= *ipc-parked* 1) #xFFFFFFFF +ok+)))))

;;; ---- requests that wait --------------------------------------------------------------------------

(defun ipc-park (until)
  "the request in *CB* waits, unanswered: its thread blocks with the pc back at its SVC (A32 or Thumb),
   R0 still the session, until IPC-WAKE-PARKED or the tick UNTIL (0: none), and then sends it again"
  (declare (type u64 until))
  (let ((c *cpu*))
    (setf (arm-pc c) (wrap 32 (- (arm-pc c) (if (logbitp 5 (arm-cpsr c)) 2 4)))))
  (block-current +w-ipc+ until)
  (setf (aref *ipc-timed-out* *cur*) 0)
  (setq *ipc-parked* 1)
  nil)

(defun ipc-wake-parked ()
  "every parked request is sent again"
  (dotimes (i 32)
    (when (and (= (aref *t-state* i) +t-waiting+) (= (aref *t-wait-kind* i) +w-ipc+)) (make-ready i)))
  nil)

(defun ipc-timed-out (i)
  "thread I's parked request reached its time (thread.lisp's HLE-TICK): sent again, it answers"
  (declare (type u32 i))
  (setf (aref *ipc-timed-out* i) 1)
  (make-ready i)
  nil)

(defun ipc-timed-out-p ()
  "T when the current thread's request comes again because its park's time ended (asked once)"
  (let ((r (= (aref *ipc-timed-out* *cur*) 1)))
    (setf (aref *ipc-timed-out* *cur*) 0)
    r))

(defun ipc-error (r)
  "the reply: the result R alone"
  (declare (type u32 r))
  (wr32 *cb* (logior (ash *ipc-cmd* 16) #x40))
  (wr32 (+ *cb* 4) r)
  nil)

(defun say-session-name (o)
  "the name of session O's service: the stand-in keeps the name it was asked by"
  (declare (type u32 o))
  (if (= (oa o) (iface-of "xspe::ctr::standin"))
      (let ((ea (stage-alloc 16)))
        (unless (= ea 0)
          (wr32 ea (oc o)) (wr32 (+ ea 4) (od o)) (wr8 (+ ea 8) 0)
          (host-write-bytes ea (cstr-len ea 8))))
      (ctr-iface-say (oa o)))
  nil)

(defun ipc-zeros ()
  "the reply's words after the result, 2 to 63, zeros: what a caller reads there is no word of its request"
  (loop for k from 2 below 64 do (wr32 (+ *cb* (* 4 k)) 0))
  nil)

(defun ipc-unknown (iface cmd)
  "a command the kit does not describe: success and zeros (IPC-ZEROS); said once"
  (declare (type u32 iface cmd))
  (setq *ipc-unknown-count* (+ *ipc-unknown-count* 1))
  (when (and (>= *fmt-verbose* 1)
             (first-time-p (logior (ash (if (= iface (iface-of "xspe::ctr::standin")) (+ #x100 (logand (oc *ipc-obj*) #xFF)) iface) 16) cmd)))
    (host-write-string "ctr: ")
    (say-session-name *ipc-obj*)
    (say 1 " command " (hex cmd 4) " (" (hex (rd32 *cb*) 8) ") is not described: answered success, its other "
         "words 0 (once)"))
  (ipc-error +ok+)
  (ipc-zeros)
  nil)

(defun ipc-todo (iface cmd)
  "a command declared with no body yet: success and zeros, said once"
  (declare (type u32 iface cmd))
  (setq *ipc-todo-count* (+ *ipc-todo-count* 1))
  (when (and (>= *fmt-verbose* 1) (first-time-p (logior (ash iface 16) cmd #x80000000)))
    (host-write-string "ctr: ")
    (say-session-name *ipc-obj*)
    (say 1 " command " (hex cmd 4) " has a layout and no body yet: answered success, its other words 0 (once)"))
  (ipc-error +ok+)
  (ipc-zeros)
  nil)

(defun obj-gone (o)
  "object O has no reference left"
  (declare (type u32 o))
  (case (okind o)
    (2 (let ((i (oa o)))                         ; a thread: free once it ended
         (when (= (aref *t-state* i) +t-dead+)
           (setf (aref *t-state* i) +t-free+ (okind o) +o-free+)
           (setq *objects-live* (- *objects-live* 1)))))
    (6 (setf (aref *obj-at* o) 0))
    (9 (session-gone o))                         ; kernel/last.lisp
    (11 (port-server-gone o))                    ; kernel/svc.lisp
    (12 (port-client-gone o))
    (13 (usess-server-gone o))
    (14 (usess-client-gone o)))
  nil)

;;; ---- buffers -------------------------------------------------------------------------------------

(defun receive-buffer (id)
  "the address of the caller's static receive buffer ID (its TLS + #x180 + 8 ID), 0 for none: the
   kernel finds it by its place, so the index the entry's own descriptor carries is not looked at
   (libctru's RecvFrom gives its second buffer index 0) [SCARLETNX src/3ds/services/soc.c]"
  (declare (type u32 id))
  (let ((d (rd32 (+ (tls-of *cur*) #x180 (* 8 id)))))
    (if (= (logand d #xF) 2) (rd32 (+ (tls-of *cur*) #x184 (* 8 id))) 0)))

(defun receive-size (id)
  (declare (type u32 id))
  (ash (rd32 (+ (tls-of *cur*) #x180 (* 8 id))) -14))

(defun copy-handle (o)
  "a new handle to object O for a reply (0 for none)"
  (declare (type u32 o))
  (if (= o 0) 0 (handle-new o)))

(defun event-new (reset)
  "an event object, kept by the kit (a reference) -> its slot"
  (declare (type u32 reset))
  (let ((o (obj-new +o-event+)))
    (unless (= o 0) (setf (ob o) reset) (obj-ref o))
    o))

(defun signal-obj (o)
  "event O signaled, its waiters woken"
  (declare (type u32 o))
  (when (and (/= o 0) (= (okind o) +o-event+))
    (setf (oa o) 1)
    (wake-waiters o))
  nil)
