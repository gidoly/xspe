;;;; serve.lisp - a Hurd guest's traps and messages answered, with the shared semantics of src/os/unix.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (define-hurd-dispatch NAME) is (NAME number a0 a1 a2 a3 a4 a5): the result of the trap in rax. mach_msg that
;;;; sends and receives is a remote procedure: the destination port says the object, the message id the routine.
;;;; Each server's decoder and encoder are made from the routine's declaration (gen/rpc.lisp), so no layout is
;;;; written here. A server's body gets its fields by their .defs names and gives the error_t of RetCode, 0 for none.
;;;;
;;;; A port's name is (slot * 256 + 3): the slots of OS.MACH, then the process server, the root and the working
;;;; directory, then one for each Unix descriptor from 0 (src/os/unix keeps the files). How a new program gets these
;;;; names (exec_startup) is not described: the machine that loads it gives them with HURD-PORT.

(in-package :os.hurd)

(defmacro hurd-port (what)
  "the name of the port WHAT: :reply :thread :task :host :proc :root :cwd :stdin :stdout :stderr"
  (let ((slot (position what '(:reply :thread :task :host :proc :root :cwd :stdin :stdout :stderr))))
    (unless slot
      (error "os.hurd: no port ~S" what))
    (+ (* 256 (+ slot 1)) 3)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +fd-slot+ 8 "the slot of descriptor 0")
  (defvar *hurd-servers* nil "((\"routine\" kinds . body) ...)")

  (defun hurd-field-symbol (name suffix)
    (intern (string-upcase (format nil "~A~A" name suffix)) :os.hurd))

  (defun hurd-const (group name)
    (unix-const 'hurd-x86-64 group name)))

;; the kinds of a port: what a routine's destination may be
(defconstant +kind-none+ 0)
(defconstant +kind-task+ 1)
(defconstant +kind-proc+ 2)
(defconstant +kind-root+ 3)
(defconstant +kind-cwd+ 4)
(defconstant +kind-console+ 5)
(defconstant +kind-file+ 6)
(defconstant +kind-other+ 7)

(defun hurd-fd (name)
  "the Unix descriptor of the port NAME, when its kind is a console or a file"
  (declare (type u32 name))
  (wrap 32 (- (ash name -8) +fd-slot+)))

(defun hurd-kind (name)
  (declare (type u32 name))
  (let ((slot (ash name -8)))
    (declare (type u32 slot))
    (cond ((/= (logand name #xFF) 3) +kind-none+)
          ((= name (hurd-port :task)) +kind-task+)
          ((= name (hurd-port :proc)) +kind-proc+)
          ((= name (hurd-port :root)) +kind-root+)
          ((= name (hurd-port :cwd)) +kind-cwd+)
          ((and (>= slot +fd-slot+) (< slot (+ +fd-slot+ 3))) +kind-console+)
          ((and (>= slot (+ +fd-slot+ 3)) (< slot (+ +fd-slot+ +unix-fds+)))
           (if (/= (aref *unix-fd* (- slot +fd-slot+)) 0) +kind-file+ +kind-none+))
          ((and (>= slot 1) (< slot +fd-slot+)) +kind-other+)
          (t +kind-none+))))

(defmacro defhurd-serve (routine (port &rest kinds) &body body)
  "the server of ROUTINE, for a destination PORT of one of KINDS"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *hurd-servers* (cons '(,routine ,port ,kinds ,@body)
                                (remove ,routine *hurd-servers* :key #'car :test #'string=)))
     ,routine))

(defmacro hurd-code (r)
  "a Unix server's result R (minus an errno below 0) as an error_t"
  `(let ((v ,r))
     (if (< v 0) (wrap 32 (- v)) 0)))

(defmacro hurd-error (name)
  (hurd-const :errno name))

(defmacro hurd-open (name)
  (hurd-const :open name))

(defmacro hurd-msg-const (name)
  (hurd-const :msg name))

;;; ---- the servers ---------------------------------------------------------------------------------------------------

(defhurd-serve "io_write" (port +kind-console+ +kind-file+)
  (if (/= offset #xFFFFFFFFFFFFFFFF)
      (progn (say 0 "hurd: io_write at an offset is not described") (hurd-error "ENOSYS"))
      (let ((r (unix-serve "write" hurd-x86-64 (hurd-fd port) data data-cnt)))
        (declare (type s64 r))
        (if (>= r 0) (setq amount (wrap 64 r)))
        (hurd-code r))))

(defhurd-serve "io_read" (port +kind-console+ +kind-file+)
  (if (/= offset #xFFFFFFFFFFFFFFFF)
      (progn (say 0 "hurd: io_read at an offset is not described") (hurd-error "ENOSYS"))
      ;; more than the reply holds inline would be out of line, in memory given to the guest: a short read instead
      (let ((r (unix-serve "read" hurd-x86-64 (hurd-fd port) data
                           (if (< amount data-room) (wrap 32 amount) data-room))))
        (declare (type s64 r))
        (if (>= r 0) (setq data-cnt (wrap 32 r)))
        (hurd-code r))))

(defhurd-serve "io_seek" (port +kind-console+ +kind-file+)
  (let ((r (unix-serve "lseek" hurd-x86-64 (hurd-fd port) offset whence)))
    (declare (type s64 r))
    (if (>= r 0) (setq newp (wrap 64 r)))
    (hurd-code r)))

;; glibc opens with O_TRUNC and then sets the size to 0 itself. dir_lookup here truncates as it opens (the host's
;; files have no truncate), so only the size the file already has is accepted
(defhurd-serve "file_set_size" (port +kind-file+)
  (let ((size (lib::host-fs-size (wrap 32 (- (aref *unix-fd* (hurd-fd port)) 1)))))
    (declare (type s64 size))
    (if (= (wrap 64 size) new_size)
        0
        (progn (say 0 "hurd: file_set_size to another size is not described") (hurd-error "ENOSYS")))))

(defhurd-serve "dir_lookup" (port +kind-root+ +kind-cwd+)
  (let ((path file_name))
    (declare (type u32 path))
    (cond
      ((= (logand flags (hurd-open "O_ACCMODE")) 0)
       (say 0 "hurd: dir_lookup with no read or write access is not described")
       (hurd-error "EINVAL"))
      ((>= (cstr-len file_name file_name-cnt) file_name-cnt)
       (hurd-error "EINVAL"))
      (t
       ;; the name is below the port's directory; it is inline, so the byte before it is its type's, read already
       (when (= (hurd-kind port) +kind-root+)
         (setq path (wrap 32 (- file_name 1)))
         (mem-write 8 path 47))
       (let ((fd (unix-serve "open" hurd-x86-64 path flags mode)))
         (declare (type s64 fd))
         (when (>= fd 0)
           (setq do_retry 1            ; FS_RETRY_NORMAL with an empty name: this is the file [HURD]
                 result (wrap 64 (+ (ash (+ fd +fd-slot+) 8) 3))))
         (hurd-code fd))))))

(defhurd-serve "proc_getpids" (port +kind-proc+)
  ;; the one process: its group has no parent outside it, so it is orphaned (POSIX)
  (setq pid (unix-serve "getpid" hurd-x86-64)
        ppid 0
        orphaned 1)
  0)

(defhurd-serve "proc_mark_exit" (port +kind-proc+)
  (if (/= (logand status #x7F) 0)
      (progn (say 0 "hurd: an end by a signal is not described") (hurd-error "ENOSYS"))
      (progn (setq *unix-status* (logand (ash status -8) #xFF)) 0)))

(defhurd-serve "task_terminate" (port +kind-task+)
  (setq *unix-stopped* 1)
  0)

(defmacro hurd-deallocate (name)
  "the task's right NAME given up: a file's is its close"
  `(let* ((n ,name) (k (hurd-kind n)))
     (declare (type u32 n k))
     (cond ((= k +kind-none+) ,(hurd-const :kern "KERN_INVALID_NAME"))
           ((= k +kind-file+) (hurd-code (unix-serve "close" hurd-x86-64 (hurd-fd n))))
           (t 0))))

(defhurd-serve "mach_port_deallocate" (port +kind-task+)
  (hurd-deallocate (wrap 32 name)))

;;; ---- mach_msg --------------------------------------------------------------------------------------------------

;; the request's items are read in order from P; a type that is not the routine's ends with OK = 0
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun hurd-decode-form (field)
    "the form that reads the item FIELD at P into its variable"
    (destructuring-bind (name code bits count &rest more) field
      (let* ((var (eq count :var))
             (most (if var (first more) count))
             (scalar (and (not var) (= most 1)))
             (symbol (hurd-field-symbol name ""))
             (cnt (hurd-field-symbol name "-cnt")))
        (when (or (eq code :poly) (eq count :ool))
          (error "os.hurd: the request field ~A is not served" name))
        `(if (< (wrap 32 (- end p)) 8)
             (setq ok 0)
             (let* ((w (msg-r32 p))
                    (n (msg-r32 (wrap 32 (+ p 4))))
                    (inline (logand w +type-inline+)))
               (declare (type u32 w n inline))
               (cond
                 ;; an item of a fixed size comes inline; only an array of a variable size may be out of line
                 ((or (/= (logand w #x00FFFFFF) ,(logior code (ash bits 8)))
                      ,(if var `(and (/= inline 0) (> n #x100000)) `(or (= inline 0) (/= n ,most)))
                      (< (wrap 32 (- end p))
                         (if (/= inline 0) (wrap 32 (+ 8 (msg-align (wrap 32 (ash (* n ,bits) -3))))) 16)))
                  (setq ok 0))
                 (t
                  (let ((at (wrap 32 (+ p 8))))
                    (declare (type u32 at))
                    ,@(when var
                        `((if (= inline 0)
                              (let ((a (msg-r64 at)))
                                (declare (type u64 a))
                                (if (> a #xFFFFFFFF) (setq ok 0) (setq at (wrap 32 a))))
                              nil)))
                    ,@(if scalar
                          `((setq ,symbol ,(if (= bits 64) '(msg-r64 at) `(wrap 64 (msg-r32 at)))))
                          `((setq ,symbol at ,cnt n)))
                    (setq p (wrap 32 (+ p (if (/= inline 0)
                                              (wrap 32 (+ 8 (msg-align (wrap 32 (ash (* n ,bits) -3)))))
                                              16))))))))))))

  (defun hurd-server-form (routine)
    "the CASE body for ROUTINE's request: decode, serve, reply"
    (destructuring-bind (name port kinds &rest body) (assoc routine *hurd-servers* :test #'string=)
      (destructuring-bind (subsystem id &key simple in out) (rest (mig-routine name))
        (declare (ignore subsystem))
        (when simple
          (error "os.hurd: ~A has no reply" name))
        (let ((bindings nil) (types nil) (encode nil) (at 48) (complex 0) (var-out nil))
          (dolist (f in)
            (destructuring-bind (fname code bits count &rest more) f
              (declare (ignore code bits))
              (let ((symbol (hurd-field-symbol fname "")))
                (if (and (eql count 1) (not more))
                    (progn (push `(,symbol 0) bindings) (push `(type u64 ,symbol) types))
                    (let ((cnt (hurd-field-symbol fname "-cnt")))
                      (push `(,symbol 0) bindings)
                      (push `(,cnt 0) bindings)
                      (push `(type u32 ,symbol ,cnt) types))))))
          (dolist (f out)
            (destructuring-bind (fname code bits count &rest more) f
              (when var-out
                (error "os.hurd: ~A: an item after a variable array is not served" name))
              (when (<= 16 (if (eq code :poly) 16 code) 18)
                (setq complex 1))
              (let ((symbol (hurd-field-symbol fname ""))
                    (data (+ at 8)))
                (cond
                  ((eq count :var)
                   (let ((cnt (hurd-field-symbol fname "-cnt"))
                         (room (hurd-field-symbol fname "-room")))
                     (setq var-out (list cnt bits))
                     (push `(,symbol (wrap 32 (+ msg ,data))) bindings)
                     (push `(,cnt 0) bindings)
                     (push `(,room (if (< rcv ,data) 0 (min +inline-most+ (logand (wrap 32 (- rcv ,data))
                                                                               #xFFFFFFF8))))
                           bindings)
                     (push `(type u32 ,symbol ,cnt ,room) types)
                     (push `(msg-put-type (wrap 32 (+ msg ,at)) ,code ,bits ,cnt
                                          (logior +type-inline+ +type-long+))
                           encode)
                     ;; the padding after the data is zero
                     (push `(let ((i ,cnt))
                              (declare (type u32 i))
                              (loop while (< i (msg-align ,cnt)) do
                                (mem-write 8 (wrap 32 (+ ,symbol i)) 0)
                                (setq i (wrap 32 (+ i 1)))))
                           encode)))
                  ((= count 1)
                   (push `(,symbol 0) bindings)
                   (push `(type u64 ,symbol) types)
                   (push `(msg-put-type (wrap 32 (+ msg ,at)) ,code ,bits 1 +type-inline+) encode)
                   (push (if (= bits 64)
                             `(msg-w64 (wrap 32 (+ msg ,data)) ,symbol)
                             `(progn (msg-w32 (wrap 32 (+ msg ,data)) (wrap 32 ,symbol))
                                     (msg-w32 (wrap 32 (+ msg ,(+ data 4))) 0)))
                         encode)
                   (setq at (+ data (* 8 (ceiling bits 64)))))
                  (t
                   ;; a fixed array that no server here fills: zero (dir_lookup's empty retry_name)
                   (let ((bytes (* 8 (ceiling (* count bits) 64))))
                     (push `(msg-put-type (wrap 32 (+ msg ,at)) ,code ,bits ,count +type-inline+) encode)
                     (push `(dotimes (i ,(floor bytes 8))
                              (msg-w64 (wrap 32 (+ msg ,data (* 8 i))) 0))
                           encode)
                     (setq at (+ data bytes)))))))
            )
          (let ((size (if var-out
                          `(wrap 32 (+ ,(+ at 8) (msg-align ,(first var-out))))
                          at))
                (least (if var-out (+ at 8) at)))
            `(if (not (let ((k (hurd-kind dest)))
                        (declare (type u32 k))
                        (or ,@(mapcar (lambda (kind) `(= k ,kind)) kinds))))
                 (hurd-fail msg rcv reply ,id ,(hurd-const :kern "MIG_BAD_ID"))
                 (if (< rcv ,least)
                     ,(hurd-const :msg "MACH_RCV_TOO_LARGE")
                     (let ((p (wrap 32 (+ msg +msg-header+)))
                           (end (wrap 32 (+ msg send)))
                           (ok 1)
                           (,port dest)
                           ,@(reverse bindings))
                       (declare (type u32 p end ok ,port) (ignorable p end ,port ,@(mapcar #'first bindings)) ,@types)
                       ,@(mapcar #'hurd-decode-form in)
                       (if (or (= ok 0) (/= p end))
                           (progn (say 0 ,(format nil "hurd: ~A: the request's items are not the routine's" name))
                                  (hurd-fail msg rcv reply ,id ,(hurd-const :kern "MIG_BAD_ARGUMENTS")))
                           (let ((code (progn ,@body)))
                             (declare (type u32 code))
                             ,(if (string= name "task_terminate")
                                  ;; the task is gone: nothing receives a reply
                                  `(progn code 0)
                                  `(if (/= code 0)
                                       (hurd-fail msg rcv reply ,id code)
                                       (progn
                                         ,@(reverse encode)
                                         (msg-reply-code msg 0)
                                         (msg-reply-header msg ,size reply ,(+ id 100) ,complex)
                                         0))))))))))))))

;; a reply that is RetCode alone: an error_t, or MIG's own refusal
(defun hurd-fail (msg rcv reply id code)
  (declare (type u32 msg rcv reply id) (type s64 code))
  (cond ((< rcv 48) (hurd-msg-const "MACH_RCV_TOO_LARGE"))
        (t (msg-reply-code msg (wrap 32 code))
           (msg-reply-header msg 48 reply (wrap 32 (+ id 100)) 0)
           0)))

(defmacro define-hurd-dispatch (function)
  (let ((msg-function (intern (format nil "~A-MSG" function)))
        (served (sort (mapcar #'first *hurd-servers*) #'< :key (lambda (n) (third (mig-routine n))))))
    `(progn
       (defun ,msg-function (msg option send rcv rcv-name)
         (declare (type u32 msg option send rcv rcv-name) (ignorable rcv))
         (the u32
              (cond
                ((/= option 3)
                 (say 0 "hurd: mach_msg that does not send and then receive (option " (hex option 8)
                      ") is not described")
                 ,(hurd-const :msg "MACH_SEND_INVALID_HEADER"))
                ((< send +msg-header+) ,(hurd-const :msg "MACH_SEND_MSG_TOO_SMALL"))
                (t
                 (let ((dest (msg-r32 (wrap 32 (+ msg 8))))
                       (reply (msg-r32 (wrap 32 (+ msg 16))))
                       (id (msg-r32 (wrap 32 (+ msg 28)))))
                   (declare (type u32 dest reply id))
                   (cond
                     ((= (hurd-kind dest) +kind-none+) ,(hurd-const :msg "MACH_SEND_INVALID_DEST"))
                     ((or (= reply 0) (/= reply rcv-name))
                      (say 0 "hurd: a message whose reply is not received by the same call is not described")
                      ,(hurd-const :msg "MACH_SEND_INVALID_HEADER"))
                     (t
                      (case id
                        ,@(mapcar (lambda (n) `(,(third (mig-routine n)) ,(hurd-server-form n))) served)
                        (t (say 0 "hurd: message id " (udec id) " is not served")
                           (hurd-fail msg rcv reply id ,(hurd-const :kern "MIG_BAD_ID")))))))))))
       (defun ,function (number a0 a1 a2 a3 a4 a5)
         (declare (type u64 number a0 a1 a2 a3 a4 a5) (ignorable a5))
         (let ((trap (wrap 32 (- 0 (wrap 32 number)))))
           (declare (type u32 trap))
           (the s64
                (case trap
                  (,(mach-trap-number "mach_msg_trap")
                   (if (> a0 #xFFFFFFFF)
                       (progn (say 0 "hurd: a message above 4 GB is not described")
                              ,(hurd-const :msg "MACH_SEND_INVALID_HEADER"))
                       (,msg-function (wrap 32 a0) (wrap 32 a1) (wrap 32 a2) (wrap 32 a3) (wrap 32 a4))))
                  (,os.mach:+trap-reply-port+ (hurd-port :reply))
                  (,os.mach:+trap-thread-self+ (hurd-port :thread))
                  (,os.mach:+trap-task-self+ (hurd-port :task))
                  (,os.mach:+trap-host-self+ (hurd-port :host))
                  (,(mach-trap-number "syscall_mach_port_deallocate")
                   (if (= (wrap 32 a0) (hurd-port :task))
                       (hurd-deallocate (wrap 32 a1))
                       ,(hurd-const :msg "MACH_SEND_INVALID_DEST")))
                  ,@(mapcar (lambda (trap)
                              `(,(first trap)
                                (say 0 ,(format nil "hurd: trap ~A (-~D) is not served" (second trap) (first trap)))
                                ,(hurd-const :kern "KERN_INVALID_ARGUMENT")))
                            (remove-if (lambda (trap) (member (first trap) '(25 26 27 28 29 73))) *mach-traps*))
                  (t (say 0 "hurd: no trap " (udec trap))
                     ,(hurd-const :kern "KERN_INVALID_ARGUMENT")))))))))
