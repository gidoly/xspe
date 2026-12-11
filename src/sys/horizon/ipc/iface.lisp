;;;; iface.lisp - the declarations of the IPC interfaces and commands (DEFIPC-INTERFACE, DEFIPC-COMMAND).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; The interfaces and their commands are declared in Lisp (README.md, "Declarations"): DEFIPC-INTERFACE
;;;; (ifaces.lisp, service/stubs), DEFIPC-TYPE, and DEFIPC-COMMAND where the command's body is
;;;; (src/sys/horizon/service). The macros build the table at transpile time, one entry for each interface:
;;;;
;;;;   ("nn::sm::detail::IUserInterface"
;;;;    (:services (("sm:" NAME-WORD) ...) :fallback "stub_ok" :prefix "sm"
;;;;     :commands ((ID lisp-name "Name" :stub 0|1 :unsorted 0|1 [:unserved 1] [:nosig 1] :pid :na :nb :nx
;;;;                 :ncopy :in-objs :in-size :tipc-in-size :out-size
;;;;                 :args ((lisp-name "name" :in|:out KIND . PLIST) ...)) ...)))
;;;;
;;;; An interface's number is its place in the table, from 1 (0 is the
;;;; stand-in for a service the kit does not have). DEFIPC-COMMAND lays each
;;;; command out as the SDK's service framework does (the rules of ScarletNX's
;;;; tools/swipc, [SCARLETNX]): the counts the request must send, the raw
;;;; sizes, and each argument's place.
;;;;
;;;;   (defipc-alias "time:u" "Interface")   another service name of an interface
;;;;   (defipc-fallback "name" function)     a service's answer to the commands
;;;;                                         that an interface with that :fallback
;;;;                                         does not declare
;;;;
;;;; A DEFIPC-COMMAND with a body defines the function PREFIX-LISP-NAME of one
;;;; argument, SELF (the object), that unpacks the request, runs the body and
;;;; packs the reply. The body's value is the command's result (0, or a
;;;; Result). It sees, as variables of their names (in PREFIX's package):
;;;;
;;;;   * a scalar input (an integer, a b8, a float as its bits): its value;
;;;;     a signed one sign-extended;
;;;;   * pid: the client's process id (0 when it sent none); aruid: its value;
;;;;   * bytes, a struct or an array in: the guest address of its bytes in
;;;;     the request (they are all there: the counts are checked before);
;;;;   * a buffer: NAME, its address (0 when the client sent none), and
;;;;     NAME-SIZE, its size, a FixedSize one's at most the type's
;;;;     (NAME-BYTES when another argument has the name NAME-SIZE, as
;;;;     OpenLayer's native_window_size);
;;;;   * an object in: its index + 1 (0: none), a handle in: its value;
;;;;   * a scalar output: a variable at 0 that the body sets; bytes out: the
;;;;     offset of their place in the reply's data (*RP-OUT*, OUT-PUT); a
;;;;     handle out: a handle that the body sets; an object out: an object's
;;;;     index + 1, with a reference ((obj-new (iface-of "Interface") 0) makes
;;;;     one, its number a constant).
;;;;
;;;; Objects and handles out go into the reply whatever the result, and the
;;;; reply drops a failed request's (respond); the raw outputs only with
;;;; success. A command with no body is answered by
;;;; dispatch.lisp: a @stub with success and zeros, another with the same,
;;;; counted and said once (*IPC-TODO*).

(in-package :sys.horizon.ipc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *ipc-ifaces* nil "((\"Interface\" plist) ...), in the table's order")
  (defvar *ipc-bodies* nil "((\"Interface\" command-id . function) ...): the commands with a body")
  (defvar *ipc-aliases* nil "((\"name\" \"Interface\") ...): more services an interface serves")
  (defvar *ipc-fallbacks* nil "((\"fallback\" . function) ...): the fallbacks the services define")

  (defun iface-entry (name)
    (or (find name *ipc-ifaces* :key #'first :test #'string=)
        (error "IPC: no interface ~A in the table (DEFIPC-INTERFACE)" name)))

  (defun iface-number (name)
    "the interface's number, from 1"
    (+ 1 (position name *ipc-ifaces* :key #'first :test #'string=)))

  (defun ipc-body (name id)
    (cdr (cdr (find-if (lambda (b) (and (string= (first b) name) (= (second b) id))) *ipc-bodies*))))

  (defun arg-name (arg) (first arg))
  (defun arg-out-p (arg) (eq (third arg) :out))
  (defun arg-kind (arg) (fourth arg))
  (defun arg-get (arg key) (getf (nthcdr 4 arg) key))

  (defun arg-var (arg pkg) (intern (symbol-name (arg-name arg)) pkg))
  (defun arg-size-var (arg pkg args)
    "the size of a buffer: NAME-SIZE, or NAME-BYTES when another argument has the name NAME-SIZE (OpenLayer's
native_window and native_window_size)"
    (let ((s (format nil "~A-SIZE" (symbol-name (arg-name arg)))))
      (intern (if (find s args :key (lambda (a) (symbol-name (arg-name a))) :test #'string=)
                  (format nil "~A-BYTES" (symbol-name (arg-name arg)))
                  s)
              pkg)))

  (defun raw-form (arg)
    "the read of a raw input from the request: its offset, TIPC's when that differs"
    (let ((off (arg-get arg :offset)) (toff (or (arg-get arg :tipc-offset) (arg-get arg :offset)))
          (n (arg-get arg :size)))
      (if (= off toff)
          `(raw-read ,off ,n)
          `(if (= *rq-tipc* 1) (raw-read ,toff ,n) (raw-read ,off ,n)))))

  (defun raw-address-form (arg)
    (let ((off (arg-get arg :offset)) (toff (or (arg-get arg :tipc-offset) (arg-get arg :offset))))
      (if (= off toff)
          `(+ *rq-raw* ,off)
          `(+ *rq-raw* (if (= *rq-tipc* 1) ,toff ,off)))))

  (defun list-const (key)
    (ecase key (:a 'buf-a) (:b 'buf-b) (:x 'buf-x) (:c 'buf-c)))

  (defun buffer-forms (arg)
    "(values address-form size-form) of a buffer input"
    (let* ((list (arg-get arg :list)) (i (arg-get arg :index)) (j (arg-get arg :index2))
           (fixed (arg-get arg :fixed-size)))
      (multiple-value-bind (addr size)
          (if (member list '(:auto-in :auto-out))
              (let ((map (if (eq list :auto-in) 'buf-a 'buf-b)) (ptr (if (eq list :auto-in) 'buf-x 'buf-c)))
                (values `(if (/= (rq-buf ,map ,i) 0) (rq-buf ,map ,i) (rq-buf ,ptr ,j))
                        `(if (/= (rq-buf ,map ,i) 0) (rq-buf-size ,map ,i) (rq-buf-size ,ptr ,j))))
              (values `(rq-buf ,(list-const list) ,i) `(rq-buf-size ,(list-const list) ,i)))
        (values addr (if (and fixed (/= fixed 0)) `(min ,fixed ,size) size)))))

  (defun scalar-type (arg)
    (let ((bits (* 8 (arg-get arg :size))))
      (if (and (eq (arg-kind arg) :int) (= (arg-get arg :signed) 1))
          `(signed-byte ,bits)
          `(unsigned-byte ,bits))))

  (defun in-bindings (arg pkg args)
    "((var form type) ...) of an input"
    (let ((v (arg-var arg pkg)))
      (ecase (arg-kind arg)
        ((:int :bool :float)
         (let ((bits (* 8 (arg-get arg :size))))
           (list (list v (cond ((and (eq (arg-kind arg) :int) (= (arg-get arg :signed) 1))
                                `(sext ,bits (wrap ,bits ,(raw-form arg))))
                               ((= bits 64) (raw-form arg))
                               (t `(wrap ,bits ,(raw-form arg))))
                       (scalar-type arg)))))
        (:pid (list (list v '(if (= *rq-has-pid* 1) *rq-pid* 0) '(unsigned-byte 64))))
        (:aruid (list (list v (raw-form arg) '(unsigned-byte 64))))
        (:bytes (list (list v (raw-address-form arg) '(unsigned-byte 64))))
        (:buffer (multiple-value-bind (a s) (buffer-forms arg)
                   (list (list v a '(unsigned-byte 64)) (list (arg-size-var arg pkg args) s '(unsigned-byte 64)))))
        (:object (list (list v `(ipc-in-obj ,(arg-get arg :index)) '(unsigned-byte 32))))
        (:handle (list (list v `(rq-copy-h ,(arg-get arg :index)) '(unsigned-byte 32)))))))

  (defun out-binding (arg pkg)
    "(var form type) of an output"
    (let ((v (arg-var arg pkg)))
      (ecase (arg-kind arg)
        ((:int :bool :float) (list v 0 (scalar-type arg)))
        (:bytes (list v (arg-get arg :offset) '(unsigned-byte 32)))
        ((:object :handle) (list v 0 '(unsigned-byte 32))))))

  (defun service-command-form (prefix entry body)
    "(values function form) of command ENTRY's body BODY"
    (let* ((pkg (symbol-package prefix))
           (cmd (second entry))
           (plist (nthcdr 3 entry))
           (args (getf plist :args))
           (fn (intern (format nil "~A-~A" (symbol-name prefix) (symbol-name cmd)) pkg))
           (self (intern "SELF" pkg))
           (ins (mapcan (lambda (a) (unless (arg-out-p a) (copy-list (in-bindings a pkg args)))) args))
           (outs (mapcar (lambda (a) (out-binding a pkg)) (remove-if-not #'arg-out-p args)))
           (vars (append ins outs))
           (r (gensym "R")))
      (values
       fn
       `(defun ,fn (,self)
          (declare (type (unsigned-byte 32) ,self) (ignorable ,self))
          (let (,@(mapcar (lambda (b) (list (first b) (second b))) vars))
            (declare ,@(mapcar (lambda (b) `(type ,(third b) ,(first b))) vars)
                     (ignorable ,@(mapcar #'first vars)))
            (let ((,r (progn ,@body)))
              (declare (type (unsigned-byte 32) ,r))
              ;; objects in: the body took a reference of its own if it keeps one
              ,@(mapcan (lambda (a)
                          (when (and (not (arg-out-p a)) (eq (arg-kind a) :object))
                            (let ((v (arg-var a pkg))) `((when (> ,v 0) (obj-unref (- ,v 1)))))))
                        args)
              ;; objects and handles out, whatever the result
              ,@(mapcan (lambda (a)
                          (when (arg-out-p a)
                            (let ((v (arg-var a pkg)))
                              (case (arg-kind a)
                                (:object `((out-obj ,v)))
                                (:handle `((,(if (= (arg-get a :move) 1) 'out-move-h 'out-copy-h) ,v)))))))
                        args)
              ;; the raw outputs, with success
              (when (= ,r 0)
                ,@(mapcan (lambda (a)
                            (when (and (arg-out-p a) (member (arg-kind a) '(:int :bool :float)))
                              (let ((n (arg-get a :size)))
                                `((out-put ,(arg-get a :offset) ,n (ldb (byte ,(* 8 n) 0) ,(arg-var a pkg)))))))
                          args)
                (setq *rp-size* ,(getf plist :out-size)))
              ,r)))))))

(defmacro iface-of (name)
  "the number of the interface NAME (a string), a constant: what OBJ-NEW takes
   for an object of it"
  (iface-entry name)
  (iface-number name))

(defmacro defipc-interface (name &rest plist)
  "the interface NAME: :services (\"svc:\" ...) (each also as (\"svc:\" WORD), the generated table's form),
   :fallback \"f\", and in the generated table its :commands"
  (let ((p (copy-list plist)))
    (setf (getf p :services)
          (mapcar (lambda (s)
                    (if (stringp s)
                        (list s (let ((w 0)) (dotimes (i (length s) w)
                                               (setq w (logior w (ash (char-code (char s i)) (* 8 i)))))))
                        s))
                  (getf p :services)))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (unless (find ,name *ipc-ifaces* :key #'first :test #'string=)
         (setq *ipc-ifaces* (append *ipc-ifaces* (list (list ,name ',p)))))
       nil)))

(defmacro defipc-alias (service name)
  "the service SERVICE (a string, 8 characters at most) is served by the
   interface NAME too, as ScarletNX's services.c registers a name that its
   declaration does not give"
  (iface-entry name)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (unless (find ,service *ipc-aliases* :key #'first :test #'string=)
       (setq *ipc-aliases* (append *ipc-aliases* (list (list ,service ,name)))))
     nil))

(defmacro defipc-fallback (fallback fn)
  "the function FN of one argument, the object, answers a command that an
   interface with the @fallback FALLBACK (a string) does not declare"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *ipc-fallbacks* (cons (cons ,fallback ',fn) (remove ,fallback *ipc-fallbacks* :key #'car :test #'string=)))
     nil))

;;; ---- the declarations of the Lisp files: DEFIPC-TYPE, DEFIPC-COMMAND ---------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *ipc-types* nil "((\"name\" . type) ...): the DEFIPC-TYPE forms, a type as IPC-TYPE-OF gives it")

  (defun ipc-lisp-name (in)
    "a C or SDK name as a Lisp one, as ScarletNX's tools/swipc writes it: GetServiceHandle get-service-handle"
    (let ((out nil) (n (length in)))
      (dotimes (i n)
        (let ((c (char in i)) (prev (if (> i 0) (char in (1- i)) #\Space))
              (next (if (< (1+ i) n) (char in (1+ i)) #\Space)))
          (if (char= c #\_)
              (when (and out (char/= (car out) #\-)) (push #\- out))
              (progn
                (when (and (upper-case-p c) (> i 0) (char/= (car out) #\-)
                           (or (lower-case-p prev) (digit-char-p prev) (and (upper-case-p prev) (lower-case-p next))))
                  (push #\- out))
                (push (char-downcase c) out)))))
      (coerce (nreverse out) 'string)))

  (defun ipc-type-of (spec)
    "a type of a declaration -> (KIND SIZE ALIGN SIGNED NAME): KIND :int, :bool, :float, :pid, :aruid or :bytes;
     NAME the DEFIPC-TYPE's name or nil. SPEC: u8 .. u64, i8 .. i64 (s8 .. s64), b8, bool, f32, f64, pid, aruid;
     a DEFIPC-TYPE's name (a string); (bytes N [ALIGN]); (array SPEC N)"
    (cond
      ((stringp spec)
       (let ((ty (cdr (assoc spec *ipc-types* :test #'string=))))
         (unless ty (error "IPC: no type ~A (DEFIPC-TYPE)" spec))
         (append (butlast ty) (list spec))))
      ((symbolp spec)
       (let ((s (symbol-name spec)))
         (cond ((member s '("U8" "U16" "U32" "U64") :test #'string=)
                (let ((n (/ (parse-integer s :start 1) 8))) (list :int n n 0 nil)))
               ((member s '("I8" "I16" "I32" "I64" "S8" "S16" "S32" "S64") :test #'string=)
                (let ((n (/ (parse-integer s :start 1) 8))) (list :int n n 1 nil)))
               ((member s '("B8" "BOOL") :test #'string=) (list :bool 1 1 0 nil))
               ((string= s "F32") (list :float 4 4 0 nil))
               ((string= s "F64") (list :float 8 8 0 nil))
               ((string= s "PID") (list :pid 8 8 0 nil))
               ((string= s "ARUID") (list :aruid 8 8 0 nil))
               (t (error "IPC: no type ~A" spec)))))
      ((and (consp spec) (string= (symbol-name (first spec)) "BYTES"))
       (let ((n (second spec)) (a (or (third spec) 1)))
         (unless (and (> n 0) (member a '(1 2 4 8 16)) (= (mod n a) 0)) (error "IPC: bad ~S" spec))
         (list :bytes n a 0 nil)))
      ((and (consp spec) (string= (symbol-name (first spec)) "ARRAY"))
       (let ((e (ipc-type-of (second spec))))
         (when (member (first e) '(:pid :aruid)) (error "IPC: an array holds raw data: ~S" spec))
         (list :bytes (* (second e) (third spec)) (third e) 0 nil)))
      (t (error "IPC: bad type ~S" spec))))

  (defun ipc-struct-type (fields)
    "(struct (FIELD SPEC) ...): each field at the next multiple of its alignment"
    (let ((off 0) (align 1))
      (dolist (f fields)
        (let ((ty (ipc-type-of (second f))))
          (when (member (first ty) '(:pid :aruid)) (error "IPC: pid and aruid are arguments, not fields"))
          (setq off (+ (* (ceiling off (third ty)) (third ty)) (second ty)) align (max align (third ty)))))
      (list :bytes (* (ceiling off align) align) align 0 nil)))

  (defun ipc-place (items tipc unsorted)
    "ITEMS ((arg-plist . type) ...) of one direction, raw: their offsets, stable-sorted by alignment, ascending,
     unless UNSORTED -> ((item . offset) ...) and the size. TIPC: with no slot for the pid"
    (let ((order (remove-if (lambda (it) (and tipc (eq (first (cdr it)) :pid))) items)) (off 0) (placed nil))
      (unless unsorted
        (let ((sorted nil))
          (dolist (it order)
            (let ((at (or (position-if (lambda (b) (> (third (cdr b)) (third (cdr it)))) sorted) (length sorted))))
              (setq sorted (append (subseq sorted 0 at) (list it) (nthcdr at sorted)))))
          (setq order sorted)))
      (dolist (it order)
        (let ((al (third (cdr it))))
          (setq off (* (ceiling off al) al))
          (push (cons (car it) off) placed)
          (incf off (second (cdr it)))))
      (values placed off)))

  (defun ipc-buffer-list (attr in)
    (cond ((logtest attr #x20) (if in :auto-in :auto-out))
          ((logtest attr #x04) (if in :a :b))
          (t (if in :x :c))))

  (defun ipc-command-entry (iface id name plist)
    "the table's entry of the declaration (DEFIPC-COMMAND IFACE ID NAME . PLIST), laid out as the SDK's service
     framework lays it out (iface.lisp's header)"
    (let* ((flag (lambda (k) (if (getf plist k) 1 0)))
           (unsorted (getf plist :unsorted))
           (raw-in (mapcar (lambda (a) (cons a (ipc-type-of (second a)))) (getf plist :args)))
           (raw-out (mapcar (lambda (a) (cons a (ipc-type-of (second a)))) (getf plist :outs)))
           (pid (count-if (lambda (it) (member (first (cdr it)) '(:pid :aruid))) raw-in))
           (counts (list :a 0 :b 0 :x 0 :c 0)) (nc-sized 0) (args nil))
      (when (> pid 1) (error "IPC: ~A ~A: one pid or aruid at most" iface name))
      (when (and (getf plist :nosig) (or (getf plist :args) (getf plist :outs) (getf plist :buffers)
                                         (getf plist :handles) (getf plist :objects) (getf plist :out-handles)
                                         (getf plist :out-objects) (not (getf plist :unserved))))
        (error "IPC: ~A ~A: :nosig goes with :unserved, and no arguments" iface name))
      (when (and (getf plist :stub) (or (getf plist :out-handles) (getf plist :out-objects)))
        (error "IPC: ~A ~A: a :stub answers zeros, and cannot give an object or a handle" iface name))
      (multiple-value-bind (in-off in-size) (ipc-place raw-in nil unsorted)
        (multiple-value-bind (tipc-off tipc-size) (ipc-place raw-in t unsorted)
          (multiple-value-bind (out-off out-size) (ipc-place raw-out nil unsorted)
            (flet ((sym (a) (first a))
                   (cname (a) (string-downcase (substitute #\_ #\- (symbol-name (first a))))))
              (dolist (it raw-in)
                (let* ((a (car it)) (ty (cdr it)) (off (cdr (assoc a in-off))) (toff (cdr (assoc a tipc-off))))
                  (push (append (list (sym a) (cname a) :in)
                                (ecase (first ty)
                                  ((:int :bool :float)
                                   (list (first ty) :size (second ty) :signed (fourth ty) :offset off :tipc-offset toff))
                                  (:pid (list :pid :size 8 :offset off))
                                  (:aruid (list :aruid :size 8 :offset off :tipc-offset toff))
                                  (:bytes (list :bytes :size (second ty) :align (third ty) :offset off :tipc-offset toff)))
                                (when (fifth ty) (list :type (fifth ty))))
                        args)))
              (dolist (b (getf plist :buffers))
                ;; (NAME ATTR [ELEMENT [FIXED-SIZE]])
                (let* ((attr (second b)) (in (logtest attr 1)) (list (ipc-buffer-list attr in))
                       (elem (ipc-type-of (or (third b) 'u8)))
                       (fixed (if (logtest attr #x10) (or (fourth b) (second elem)) 0))
                       (k1 (if in :a :b)) (k2 (if in :x :c)))
                  (unless (and (= (logand attr 3) (if in 1 2))
                               (= 1 (count-if (lambda (m) (logtest attr m)) '(#x04 #x08 #x20))))
                    (error "IPC: ~A ~A: buffer attribute #x~X" iface name attr))
                  (push (append (list (sym b) (cname b) :in :buffer :list list)
                                (case list
                                  ((:auto-in :auto-out)
                                   (prog1 (list :index (getf counts k1) :index2 (getf counts k2))
                                     (incf (getf counts k1)) (incf (getf counts k2))))
                                  (t (let ((k (case list (:a :a) (:b :b) (:x :x) (:c :c))))
                                       (prog1 (list :index (getf counts k)) (incf (getf counts k))))))
                                (list :attr attr :fixed-size fixed :element (second elem)))
                        args)
                  (when (and (not in) (not (logtest attr #x04)) (not (logtest attr #x10))) (incf nc-sized))))
              (loop for h in (getf plist :handles) for i from 0
                    do (unless (string= (symbol-name (second h)) "COPY")
                         (error "IPC: ~A ~A: a client sends copy handles only" iface name))
                       (push (list (sym h) (cname h) :in :handle :move 0 :index i) args))
              (loop for o in (getf plist :objects) for i from 0
                    do (push (list (sym o) (cname o) :in :object :interface (second o) :index i) args))
              (dolist (it raw-out)
                (let* ((a (car it)) (ty (cdr it)) (off (cdr (assoc a out-off))))
                  (push (append (list (sym a) (cname a) :out)
                                (ecase (first ty)
                                  ((:int :bool :float) (list (first ty) :size (second ty) :signed (fourth ty) :offset off))
                                  (:bytes (list :bytes :size (second ty) :align (third ty) :offset off)))
                                (when (fifth ty) (list :type (fifth ty))))
                        args)))
              (loop for h in (getf plist :out-handles) for i from 0
                    do (push (list (sym h) (cname h) :out :handle
                                   :move (if (string= (symbol-name (second h)) "MOVE") 1 0) :index 0)
                             args))
              (dolist (o (getf plist :out-objects))
                (push (list (sym o) (cname o) :out :object :interface (second o) :index 0) args))
              (let ((nin-h (length (getf plist :handles))) (nin-o (length (getf plist :objects)))
                    (nout-h (length (getf plist :out-handles))) (nout-o (length (getf plist :out-objects))))
                (when (or (> (getf counts :a) 8) (> (getf counts :b) 8) (> (getf counts :x) 8) (> (getf counts :c) 8)
                          (> nin-h 8) (> nin-o 8) (> nout-h 16) (> nout-o 8))
                  (error "IPC: ~A ~A: more than 8 of one kind" iface name))
                ;; the request in the message (libnx's cmifMakeRequest) and the reply (respond), in a domain too
                (let* ((nx (getf counts :x)) (nc (getf counts :c)) (na (getf counts :a)) (nb (getf counts :b))
                       (data (+ (* 2 (floor (+ 16 16 (* 4 nin-o) 16 in-size 1) 2)) (* 2 nc-sized)))
                       (req (+ 8 (if (or (> pid 0) (> nin-h 0)) (+ 4 (if (> pid 0) 8 0) (* 4 nin-h)) 0)
                               (* 8 nx) (* 12 (+ na nb)) (* 4 (ceiling data 4)) (* 8 nc)))
                       (outs (* 4 (ceiling out-size 4)))
                       (plain (+ (* 16 (ceiling (+ 8 (if (> (+ nout-h nout-o) 0) (+ 4 (* 4 (+ nout-h nout-o))) 0)) 16))
                                 16 outs))
                       (domain (+ (* 16 (ceiling (+ 8 (if (> nout-h 0) (+ 4 (* 4 nout-h)) 0)) 16)) 32 outs (* 4 nout-o))))
                  (when (> (max req plain domain) #x100)
                    (error "IPC: ~A ~A: the message holds #x100 bytes" iface name))
                  (append (list id (intern (string-upcase (ipc-lisp-name name)) *package*) name
                                :stub (funcall flag :stub) :unsorted (funcall flag :unsorted))
                          (when (getf plist :unserved) (list :unserved 1))
                          (when (getf plist :nosig) (list :nosig 1))
                          (list :pid pid :na na :nb nb :nx nx :ncopy nin-h :in-objs nin-o :in-size in-size
                                :tipc-in-size tipc-size :out-size outs :args (nreverse args)))))))))))

  (defun ipc-add-command (iface entry)
    "ENTRY into interface IFACE's commands: a new id, or the same entry again"
    (let ((e (iface-entry iface)))
      (let* ((cmds (getf (second e) :commands)) (old (find (first entry) cmds :key #'first)))
        (cond ((null old)
               ;; a copy: the interface's plist is its form's constant
               (setf (second e) (copy-list (second e))
                     (getf (second e) :commands) (append cmds (list entry))))
              ((eql (getf (nthcdr 3 entry) :unserved) 1) nil)
              ((not (equal old entry)) (error "IPC: ~A: command ~D is declared twice" iface (first entry))))))))

(defmacro defipc-type (name spec)
  "the type NAME (a string) of the declarations: a type as IPC-TYPE-OF reads it, or (struct (FIELD SPEC) ...)"
  (let ((ty (if (and (consp spec) (string= (symbol-name (first spec)) "STRUCT"))
                (ipc-struct-type (rest spec))
                (ipc-type-of spec))))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (let ((old (assoc ,name *ipc-types* :test #'string=)))
         (cond ((null old) (push (cons ,name ',ty) *ipc-types*))
               ((not (equal (cdr old) ',ty)) (error "IPC: the type ~A is declared twice" ,name))))
       nil)))

(defmacro defipc-command (iface id name &rest plist-and-body)
  "the command ID, named NAME, of the interface IFACE (strings), its prototype the keyword plist, then its body
   (none: dispatch.lisp answers it, as an @stub or an @unserved one). The plist:
     :args ((VAR TYPE) ...)          the raw inputs in their order, a pid or an aruid among them
     :buffers ((VAR ATTR [ELEMENT [FIXED-SIZE]]) ...)  the buffers, ATTR nn::sf::cmif's BufferAttribute
     :handles ((VAR copy) ...)       the copy handles in
     :objects ((VAR \"Interface\") ...)  the objects in
     :outs ((VAR TYPE) ...)          the raw outputs
     :out-handles ((VAR copy|move) ...), :out-objects ((VAR \"Interface\") ...)
     :stub t, :unsorted t, :unserved t, :nosig t (iface.lisp's header)
     :firmware \"...\", :layout \"...\", :note \"...\": where the declaration came from (dropped)
   A body is the function PREFIX-LISP-NAME, PREFIX the interface's :prefix in this file's package (the header)"
  (let ((plist nil) (body plist-and-body))
    (loop while (and body (keywordp (first body)))
          do (setq plist (append plist (list (first body) (second body))) body (cddr body)))
    (when (and body (getf plist :nosig))
      (error "IPC: ~A ~A has no known arguments (:nosig): declare its prototype first" iface name))
    (let ((entry (ipc-command-entry iface id name plist)))
      (ipc-add-command iface entry)
      (if body
          (multiple-value-bind (fn form)
              (service-command-form (let ((p (getf (second (iface-entry iface)) :prefix)))
                                      (unless p (error "IPC: ~A ~A has a body: no :prefix" iface name))
                                      (intern (string-upcase p) *package*))
                                    entry body)
            (setq *ipc-bodies* (cons (list* iface id fn)
                                     (remove-if (lambda (b) (and (string= (first b) iface) (= (second b) id)))
                                                *ipc-bodies*)))
            `(progn ,form nil))
          nil))))
