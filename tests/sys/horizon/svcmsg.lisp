;; svcmsg.lisp - what the tests of time, acc, am and hid share, after
;; ipcmsg.lisp: a service opened through sm, a request sent with its reply's
;; result, raw words and handles printed, and a check of a value against
;; the one ScarletNX's own tests take from the same service (each test
;; names the ScarletNX test).
(in-package :sys.horizon.ipc)

(defparameter *sm* 0)

(defun lo (v) (ldb (byte 32 0) v))
(defun hi (v) (ldb (byte 32 32) v))
(defun words64 (v) (list (lo v) (hi v)))

(defun boot ()
  "the kernel, IPC and the services as at a launch, thread 0 current, sm open"
  (kernel-reset)
  (sys.horizon.kernel::vm-change #x06000000 #x500000 7 sys.horizon.kernel::ms-normal sys.horizon.kernel::perm-rw 0 0)
  (ipc-reset)
  (setq *thr-current* 0)
  (setq *sm* (connect "sm:")))

(defun open-service (s)
  "a session to the service S through sm -> its handle"
  (request 4 1 (name-words s))
  (ipc-request *sm* +msg+ +msg-size+)
  (let ((h (wr32 (+ +msg+ 12))))
    (format t "sm GetServiceHandle ~A: ~X~%" s (wr32 (+ +msg+ 24)))
    h))

(defparameter *handles* nil "the handles the last reply gave, copy then move")

(defun reply-data ()
  "the byte offset of the reply's CmifOutHeader"
  (let* ((special (logbitp 31 (wr32 (+ +msg+ 4))))
         (sh (if special (wr32 (+ +msg+ 8)) 0))
         (n (+ (ldb (byte 4 1) sh) (ldb (byte 4 5) sh)))
         (off (+ 8 (if special 4 0) (* 4 n))))
    (setq *handles* (loop for i below n collect (wr32 (+ +msg+ 12 (* 4 i)))))
    (* 16 (ceiling off 16))))

;; REPLY32 and REPLY64, not OUT32: the kit's OUT32 (hipc.lisp) appends a word to a reply, in this package too
(defun reply32 (i)
  "raw output word I of the last reply"
  (wr32 (+ +msg+ (reply-data) 16 (* 4 i))))
(defun reply64 (i)
  (logior (reply32 i) (ash (reply32 (+ i 1)) 32)))

;; send the request at +MSG+ on H: print WHAT, the result, N raw output words
;; (none when the result is not 0) and the handles -> the result
(defun ask (h what n)
  (ipc-request h +msg+ +msg-size+)
  (let* ((d (reply-data)) (rc (wr32 (+ +msg+ d 8))))
    (format t "~A: ~X~@[ ~{~8,'0X~^ ~}~]~@[ handles ~{~X~^ ~}~]~%" what rc
            (when (and (= rc 0) (> n 0)) (loop for i below n collect (wr32 (+ +msg+ d 16 (* 4 i)))))
            *handles*)
    rc))

;; a command with raw words RAW on H -> the first handle the reply gave, or 0
(defun ask-h (h cmd raw what &rest keys)
  (apply #'request 4 cmd raw keys)
  (ask h what 0)
  (or (first *handles*) 0))

(defun check (what got want)
  (format t "~:[FAIL~;ok~]: ~A~:[ (~S, not ~S)~;~2*~]~%" (equal got want) what (equal got want) got want))

(defun guest-string (a n)
  "the NUL-terminated string of at most N bytes at A"
  (map 'string #'code-char (loop for i below n for c = (wr8 (+ a i)) until (= c 0) collect c)))

(defun put-string (a s n)
  "S at A, NUL-padded to N bytes"
  (dotimes (i n) (ww8 (+ a i) (if (< i (length s)) (char-code (char s i)) 0))))

;; svcMapSharedMemory on thread 0 -> the result
(defun map-shm (h addr size perm)
  (let ((cpu (aref *k-cpu* 0)))
    (setf (aref (a64-x cpu) 0) h (aref (a64-x cpu) 1) addr (aref (a64-x cpu) 2) size (aref (a64-x cpu) 3) perm)
    (sys.horizon.kernel::svc-map-shared-memory cpu)
    (aref (a64-x cpu) 0)))

;; svcWaitSynchronization on thread 0 of the handles HS, timeout 0 -> "result, index"
(defun poll (hs)
  (let ((cpu (aref *k-cpu* 0)))
    (loop for h in hs for i from 0 do (ww32 (+ +buf+ #x8000 (* 4 i)) h))
    (setf (aref (a64-x cpu) 1) (+ +buf+ #x8000) (aref (a64-x cpu) 2) (length hs) (aref (a64-x cpu) 3) 0)
    (sys.horizon.kernel::svc-wait-synchronization cpu)
    (format nil "~X, index ~D" (aref (a64-x cpu) 0) (sext 32 (wrap 32 (aref (a64-x cpu) 1))))))
