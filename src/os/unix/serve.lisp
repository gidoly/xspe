;;;; serve.lisp - a guest's calls answered: the shared semantics, made for each system with its numbers and constants.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (define-unix-dispatch NAME SYSTEM) is (NAME number a0 a1 a2 a3 a4 a5), the call's result as the kernel forms
;;;; it: the value, or minus the system's errno. UNIX-RESULT-WORD and UNIX-RESULT-FLAG give it in the system's
;;;; convention. A server is a macro of the system, so no run tests which system it is. The arguments are the words
;;;; of the convention's registers. A call with no server, or not declared, is refused by name (ENOSYS).
;;;;
;;;; A machine gives the files (UNIX-PATH-OPEN, over lib's HOST-FS-*, src/lib/savefile.lisp): none by default. lib does not export those (a system's area may declare its
;;;; own of the same names, as src/os/orbis does), so they are named with lib::.

(in-package :os.unix)

(defconstant +unix-fds+ 64)

(declaim (type (simple-array u32 (64)) *unix-fd*))
(defparameter *unix-fd* (make-array 64 :element-type 'u32 :initial-element 0)) ; a descriptor's host handle + 1
(defparameter *unix-stopped* 0)
(defparameter *unix-status* 0)

(defun unix-reset ()
  (setq *unix-stopped* 0 *unix-status* 0)
  (dotimes (i +unix-fds+) (setf (aref *unix-fd* i) 0))
  nil)

;; PATH's LEN bytes opened with HOST-FS-OPEN's FLAGS -> a host handle, or a host-fs error. The machine decides
;; which host folder a guest's path is under; with none, EACCES (-100 here).
(declaim (notinline unix-path-open))

(defun unix-path-open (path len flags)
  (declare (type u32 path len flags) (ignore path len flags))
  (say 0 "unix: no file system is given to the guest")
  -100)

(defun unix-fd-free ()
  (let ((fd -1))
    (declare (type s32 fd))
    (loop for i from 3 below +unix-fds+
          do (when (and (< fd 0) (= (aref *unix-fd* i) 0)) (setq fd i)))
    fd))

;; the result of a failed call whose errno no cited document numbers: a library function gives -1 and stores none
(defconstant +unix-errno-none+ -4095)

(defmacro unix-neg (system name)
  "minus SYSTEM's errno NAME. A library system whose documents give no value says the name (+UNIX-ERRNO-NONE+)"
  (if (and (eq (unix-conv-fact (unix-system-fact system :conv) :boundary) :library)
           (not (unix-const-p system :errno name)))
      `(progn (say 0 ,(format nil "~(~A~): ~A has no value in the cited documents, errno is not set" system name))
              +unix-errno-none+)
      (- (unix-const system :errno name))))

(defmacro unix-host-error (system e)
  "a host-fs error (src/lib/savefile.lisp) as SYSTEM's"
  `(case ,e
     (-1 (unix-neg ,system "ENOENT"))
     (-2 (unix-neg ,system "EEXIST"))
     (-3 (unix-neg ,system "EISDIR"))
     (-4 (unix-neg ,system "EBADF"))
     (-6 (unix-neg ,system "EMFILE"))
     (-7 (unix-neg ,system "EINVAL"))
     (-8 (unix-neg ,system "ENOTDIR"))
     (-9 (unix-neg ,system "ENOTEMPTY"))
     (-100 (unix-neg ,system "EACCES"))
     (t (unix-neg ,system "EIO"))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *unix-servers* nil "((\"name\" . macro) ...)")
  (defun unix-word-bits (system)
    (abi (unix-conv-fact (unix-system-fact system :conv) :abi) :word-bits)))

(defmacro defunix-serve (name (system &rest args) &body body)
  "the server of the shared call NAME: a macro of the system SYSTEM and of the argument words"
  (let ((macro (intern (format nil "UNIX-SERVE-~:@(~A~)" name) :os.unix)))
    `(progn
       (defmacro ,macro (,system ,@args) ,@body)
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setq *unix-servers* (cons '(,name . ,macro)
                                    (remove ,name *unix-servers* :key #'car :test #'string=))))
       ',macro)))

(defunix-serve "_exit" (system status)
  `(progn (setq *unix-stopped* 1 *unix-status* (wrap 32 ,status)) 0))

(defunix-serve "getpid" (system) 1)

(defunix-serve "write" (system fd buf count)
  `(let ((fd (wrap 32 ,fd)) (buf (wrap 32 ,buf)) (n (wrap 32 ,count)))
     (declare (type u32 fd buf n))
     (cond ((or (= fd 1) (= fd 2)) (host-write-bytes buf n) n)
           ((and (< fd +unix-fds+) (/= (aref *unix-fd* fd) 0))
            (let ((r (lib::host-fs-write (wrap 32 (- (aref *unix-fd* fd) 1)) buf n)))
              (if (< r 0) (unix-host-error ,system r) r)))
           (t (unix-neg ,system "EBADF")))))

(defunix-serve "read" (system fd buf count)
  `(let ((fd (wrap 32 ,fd)) (buf (wrap 32 ,buf)) (n (wrap 32 ,count)))
     (declare (type u32 fd buf n))
     (cond ((= fd 0) (say 0 "unix: reading the console is not described") (unix-neg ,system "ENOSYS"))
           ((and (< fd +unix-fds+) (/= (aref *unix-fd* fd) 0))
            (let ((r (lib::host-fs-read (wrap 32 (- (aref *unix-fd* fd) 1)) buf n)))
              (if (< r 0) (unix-host-error ,system r) r)))
           (t (unix-neg ,system "EBADF")))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun unix-const-if (system group name)
    "UNIX-CONST, or 0 where SYSTEM's tables have no such constant: a flag that it does not have"
    (let ((numbering (string (unix-system-fact system :numbers))))
      (dolist (e *unix-constants* 0)
        (when (and (string= (string (first e)) numbering) (eq (second e) group))
          (return (or (second (assoc name (cddr e) :test #'string=)) 0)))))))

(defmacro unix-open-at (system path flags)
  "open the guest path at PATH with SYSTEM's open flags; a flag that nothing here does is refused"
  (let* ((flag (lambda (name) (unix-const system :open name)))
         (may (lambda (name) (unix-const-if system :open name)))
         ;; with no exec, no terminal and regular files only, these change nothing
         (nothing (logior (funcall may "O_CLOEXEC") (funcall may "O_NOCTTY") (funcall may "O_NONBLOCK")
                          (funcall may "O_NDELAY") (funcall may "O_LARGEFILE")))
         (known (logior nothing (funcall flag "O_ACCMODE") (funcall flag "O_CREAT") (funcall flag "O_EXCL")
                        (funcall flag "O_TRUNC") (funcall flag "O_APPEND"))))
    `(let ((path (wrap 32 ,path)) (flags (wrap 32 ,flags)) (fd (unix-fd-free)))
       (declare (type u32 path flags) (type s32 fd))
       (cond
         ((/= (logandc2 flags ,known) 0)
          (say 0 "unix: open flags " (hex (logandc2 flags ,known) 1) " are not described")
          (unix-neg ,system "EINVAL"))
         ((< fd 0) (unix-neg ,system "EMFILE"))
         (t (let ((h (unix-path-open
                      path (cstr-len path 4096)
                      ;; the host's 0 1 2 are the system's O_RDONLY, O_WRONLY, O_RDWR from O_RDONLY up
                      (logior (- (logand flags ,(funcall flag "O_ACCMODE")) ,(funcall flag "O_RDONLY"))
                              (if (/= (logand flags ,(funcall flag "O_CREAT")) 0) #o100 0)
                              (if (/= (logand flags ,(funcall flag "O_EXCL")) 0) #o200 0)
                              (if (/= (logand flags ,(funcall flag "O_TRUNC")) 0) #o1000 0)
                              (if (/= (logand flags ,(funcall flag "O_APPEND")) 0) #o2000 0)))))
              (cond ((< h 0) (unix-host-error ,system h))
                    (t (setf (aref *unix-fd* fd) (wrap 32 (+ h 1))) fd))))))))

(defunix-serve "open" (system path flags mode)
  `(unix-open-at ,system ,path ,flags))

(defunix-serve "openat" (system dirfd path flags mode)
  `(if (= (wrap 32 ,dirfd) ,(wrap 32 (unix-const system :at "AT_FDCWD"))) ; 32 bits, however the header spells it
       (unix-open-at ,system ,path ,flags)
       (progn (say 0 "unix: openat below a directory's descriptor is not described")
              (unix-neg ,system "ENOSYS"))))

(defunix-serve "close" (system fd)
  `(let ((fd (wrap 32 ,fd)))
     (declare (type u32 fd))
     (cond ((< fd 3) 0)
           ((and (< fd +unix-fds+) (/= (aref *unix-fd* fd) 0))
            (lib::host-fs-close (wrap 32 (- (aref *unix-fd* fd) 1)))
            (setf (aref *unix-fd* fd) 0)
            0)
           (t (unix-neg ,system "EBADF")))))

(defunix-serve "lseek" (system fd offset whence)
  (let ((bits (unix-word-bits system)))
    `(let ((fd (wrap 32 ,fd)) (off (sext ,bits ,offset)) (whence (wrap 32 ,whence)))
       (declare (type u32 fd whence) (type s64 off))
       (cond ((not (and (< fd +unix-fds+) (>= fd 3) (/= (aref *unix-fd* fd) 0))) (unix-neg ,system "EBADF"))
             ((> whence 2) (unix-neg ,system "EINVAL"))
             (t (let ((r (lib::host-fs-seek (wrap 32 (- (aref *unix-fd* fd) 1)) off whence)))
                  (cond ((< r 0) (unix-host-error ,system r))
                        ,@(when (= bits 32) `(((> r #x7FFFFFFF) (unix-neg ,system "EOVERFLOW"))))
                        (t r))))))))

(defmacro unix-serve (name system &rest args)
  "the shared call NAME served for SYSTEM, for a binding that is not a trap (src/os/hurd's messages)"
  `(,(cdr (or (assoc name *unix-servers* :test #'string=) (error "os.unix: ~A is not served" name)))
     ,system ,@args))

;;; ---- the dispatch ----------------------------------------------------------------------------------------------------

(defmacro unix-refuse (system number name why)
  `(progn (say 0 ,(format nil "~(~A~): call ~A (~D) ~A" system name number why))
          (unix-neg ,system "ENOSYS")))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun unix-argument-words (system)
    "how many argument words the dispatch has: the convention's registers; all six through a library, where the
     machine reads them as the ABI's C call passes them"
    (let ((conv (unix-system-fact system :conv)))
      (if (eq (unix-conv-fact conv :boundary) :library) 6 (length (unix-conv-fact conv :args))))))

;;; ---- the binding by library and symbol ------------------------------------------------------------------------------

(defmacro unix-name-p (ea name)
  "the guest's NUL-terminated name at EA is NAME; no byte past the first difference is read"
  `(and ,@(loop for c across (concatenate 'string name (string (code-char 0)))
                for i from 0
                collect `(= (mem-read 8 (wrap 32 (+ ,ea ,i))) ,(char-code c)))))

(defmacro define-unix-binder (function system)
  "(FUNCTION library symbol): the binding id of the import named at the guest addresses LIBRARY (0: any library,
   as an import that names none) and SYMBOL, the dispatch's number; -1, said by name, when it is not exported"
  (let ((bindings (cdr (unix-entry (unix-system-fact system :numbers) *unix-libraries* "library numbering"))))
    `(defun ,function (library symbol)
       (declare (type u32 library symbol))
       (the s64
            (cond
              ,@(loop for (id libraries . names) in bindings
                      collect `((and (or (= library 0) ,@(mapcar (lambda (l) `(unix-name-p library ,l)) libraries))
                                     (or ,@(mapcar (lambda (n) `(unix-name-p symbol ,n)) names)))
                                ,id))
              (t (say-on 0 ,(format nil "~(~A~): no export " system) (text symbol (cstr-len symbol 256)))
                 (if (/= library 0)
                     (say 0 " in " (text library (cstr-len library 256)))
                     (say 0 ""))
                 -1))))))

(defmacro define-unix-dispatch (function system)
  (let ((declared (unix-declared system))
        (refused (unix-system-fact system :refused))
        (words '(a0 a1 a2 a3 a4 a5))
        (clauses nil))
    (dolist (n (unix-numbers system))
      (let* ((number (first n))
             (own (second n))
             (d (assoc number declared))
             (server (and d (cdr (assoc (third d) *unix-servers* :test #'string=))))
             (why (second (assoc own refused :test #'string=))))
        (push (list number
                    (cond (server
                           (let* ((at (unix-call-words system own (third d)))
                                  (argc (+ (length at) (length (unix-pads system own)))))
                             ;; arguments on a stack are not read
                             (if (> argc (unix-argument-words system))
                                 `(unix-refuse ,system ,number ,own "takes arguments on the stack: not described")
                                 `(,server ,system ,@(mapcar (lambda (i) (nth i words)) at)))))
                          (why `(unix-refuse ,system ,number ,own ,(format nil "is refused: ~A" why)))
                          (d `(unix-refuse ,system ,number ,own "is declared but not served"))
                          (t `(unix-refuse ,system ,number ,own "is not described"))))
              clauses)))
    `(defun ,function (number a0 a1 a2 a3 a4 a5)
       (declare (type u64 number a0 a1 a2 a3 a4 a5) (ignorable a0 a1 a2 a3 a4 a5))
       (the s64
            (case number
              ,@(nreverse clauses)
              (t (say 0 ,(format nil "~(~A~): no call number " system) (udec number))
                 (unix-neg ,system "ENOSYS")))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun unix-error-rule (system)
    (unix-conv-fact (unix-system-fact system :conv) :error)))

(defmacro unix-result-word (system r)
  "the word of SYSTEM's result register for the kernel's result R"
  (let ((bits (unix-word-bits system)))
    (case (unix-error-rule system)
      (:negated `(wrap ,bits ,r))
      ;; a library function gives -1, and the errno is in errno (UNIX-RESULT-ERRNO)
      (:errno `(let ((v ,r)) (wrap ,bits (if (and (< v 0) (>= v -4095)) -1 v))))
      (t `(let ((v ,r)) (wrap ,bits (if (and (< v 0) (>= v -4095)) (- v) v)))))))

(defmacro unix-result-flag (system r)
  "1 when the convention's error flag is set for the kernel's result R; 0 where a convention has none"
  (if (member (unix-error-rule system) '(:negated :errno))
      `(progn ,r 0)
      `(let ((v ,r)) (if (and (< v 0) (>= v -4095)) 1 0))))

(defmacro unix-result-errno (system r)
  "the errno that a library function stores for the kernel's result R; 0: it stores none"
  (if (eq (unix-error-rule system) :errno)
      `(let ((v ,r)) (if (and (< v 0) (> v +unix-errno-none+)) (- v) 0))
      `(progn ,r 0)))
