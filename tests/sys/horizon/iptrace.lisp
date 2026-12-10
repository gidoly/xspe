;; iptrace.lisp - the trace of IPC and svcBreak (*HORIZON-TRACE*, --log 4): src/sys/horizon/ipc/cmif.lisp's
;; TRACE-OUT and TRACE-REFUSED, kernel/thread.lisp's BREAK-TRACE. A short sequence of requests to sm, set,
;; set:sys and time:u, each request's line under the line of the test. The values to check by hand:
;;  - in: the raw data that the request sent (ipcmsg.lisp's REQUEST, little-endian words), also when the
;;    handler zeroes the message (cmd 999 of set); none past 64 bytes, only the size;
;;  - out: set's GetLanguageCode is "en-US" (656E2D5553, 8 bytes); a move handle names its session's
;;    interface; a domain's reply names its objects' ids;
;;  - the result: InvalidHandle E401, InvalidCombination E801 (Switchbrew "Error codes", module 1);
;;  - svcBreak: the 64 bytes at the info, as far as they are mapped (0x20 at the end of a page).
;; The trace off writes nothing, and the reply's words are the same with it on and off.
(in-package :sys.horizon.ipc)

;; the requests and the replies: ipcmsg.lisp

(kernel-reset)
(sys.horizon.kernel::vm-change +msg+ #x1000 7 sys.horizon.kernel::ms-normal sys.horizon.kernel::perm-rw 0 0)
(sys.horizon.kernel::vm-change +name+ #x1000 7 sys.horizon.kernel::ms-normal sys.horizon.kernel::perm-rw 0 0)
(ipc-reset)
(setq *thr-current* 0)

;;; ---- the trace off, then on: the same reply, a line only with the trace on -----------------

(defparameter *sm* (connect "sm:"))
(request 4 1 (name-words "set"))
(send *sm* "sm GetServiceHandle set (the trace off: no line)" 12)
(defparameter *set* (reply-handle))
(request 4 0 '())
(ipc-request *set* +msg+ +msg-size+)
(defparameter *off* (words 12))
(setq *horizon-trace* 1)
(request 4 0 '())
(ipc-request *set* +msg+ +msg-size+)
(format t "set GetLanguageCode: the reply with the trace off and on ~:[differs~;is the same~]~%"
        (equal *off* (words 12)))

;;; ---- requests and replies -------------------------------------------------------------------

(request 4 0 '(0 0) :pid t)
(send *sm* "sm RegisterClient (pid): in 8 bytes, the pid's slot" 8)
(request 4 1 (name-words "set:sys"))
(send *sm* "sm GetServiceHandle set:sys: a move handle" 12)
(defparameter *setsys* (reply-handle))
(request 4 999 '(#x11223344 #x55667788))
(send *set* "set cmd 999 (undeclared): in as sent, though the stub zeroes the message" 12)
(request 4 999 (loop for i below 17 collect i))
(send *set* "set cmd 999, 68 bytes in: the size only" 12)
(request 4 136 '())
(send *setsys* "set:sys GetKeyboardLayout: out 4 bytes" 12)
(tipc-request 1 (name-words "set"))
(send *sm* "sm TIPC GetServiceHandle set" 6)
(handle-close (reply-handle))
(request 5 3 '())
(send *set* "control QueryPointerBufferSize" 12)
(request 5 2 '())
(send *set* "control CloneCurrentObject: a move handle to set" 12)
(handle-close (reply-handle))

;;; ---- objects out: on a session, then in a domain ------------------------------------------------

(request 4 1 (name-words "time:u"))
(send *sm* "sm GetServiceHandle time:u" 12)
(defparameter *time* (reply-handle))
(request 4 0 '())
(send *time* "time:u GetStandardUserSystemClock: an object, as a session's move handle" 12)
(handle-close (reply-handle))
(request 5 0 '())
(send *time* "control ConvertCurrentObjectToDomain" 12)
(request 4 2 '() :domain '(1))
(send *time* "domain object 1 GetStandardSteadyClock: an object, by its id" 16)
(request 4 0 '() :domain '(7))
(send *time* "domain object 7: TargetObjectNotFound" 12)

;;; ---- requests with no reply ------------------------------------------------------------------

(request 4 0 '())
(send #x1234 "a handle that is no session: InvalidHandle" 2)
(request 4 0 '() :move '(#x1234))
(send *set* "a move handle: InvalidCombination" 4)

;;; ---- the trace off again --------------------------------------------------------------------

(setq *horizon-trace* 0)
(request 4 0 '())
(send *set* "set GetLanguageCode, the trace off: no line" 12)
(setq *horizon-trace* 1)

;;; ---- svcBreak (the last: one that is not a notice ends the process) -------------------------

(sys.horizon.kernel::vm-change +buf+ #x1000 3 sys.horizon.kernel::ms-normal sys.horizon.kernel::perm-rw 0 0)
(dotimes (i #x1000) (ww8 (+ +buf+ i) (logand (+ i #x40) #xFF)))
(defun brk (reason info size)
  (let ((cpu (aref *k-cpu* 0)))
    (setf (aref (a64-x cpu) 0) reason (aref (a64-x cpu) 1) info (aref (a64-x cpu) 2) size
          (aref (a64-x cpu) 30) #x08000204 (a64-pc cpu) #x08000104)
    (sys.horizon.kernel::svc-break cpu)))
(format t "svcBreak, a notice: 64 bytes~%")
(brk #x80000000 (+ +buf+ #x10) 4)
(format t "svcBreak, 0x20 bytes before the end of the mapped page~%")
(brk 0 (+ +buf+ #xFE0) #x100)
