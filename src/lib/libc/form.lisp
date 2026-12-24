;;;; form.lisp - DEFLIBC: a function of the C library, declared once for every user of it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (deflibc "name" ((arg type) ...) result (:clause "7.26.x") body...) says what the function does, in the words
;;;; of ISO C ([C23]) and no more. It names no ISA, no host, no word size, byte order, character width or
;;;; representation of numbers: those are facts of what runs the body. A body is used in two ways:
;;;;
;;;;   * a BINDING (a file that defines the primitives below, loaded before the declarations) makes each one the
;;;;     function LC-NAME of the description, as an HLE kernel's guest calls (src/os/horizon/nn/libcbind.lisp);
;;;;   * with no binding, the declaration is only recorded, and a compiler reads the record: xcc builds its own
;;;;     library from it (tools/xcc/src/libc.lisp).
;;;;
;;;; Types: :obj (an object's address, its bytes unsigned chars), :str (a string's), :place (where a :str is
;;;; kept), :size (size_t), :int, :uint, :uchar, :char, :long, :ulong, :llong, :ullong, :double, :cmp (a
;;;; comparison of two :obj, as qsort's) and :void.
;;;;
;;;; Primitives, the whole of what a binding or a compiler says (indices and counts are in characters):
;;;;   (uc p i) (set-uc p i v) (vset-uc p i v)   the unsigned char at p+i; VSET-UC is not to be left out
;;;;   (to-uc c)        C converted to unsigned char
;;;;   (char-of c)      C converted to char, as the unsigned char of its representation
;;;;   (p+ p i) (p- q p) (p= a b) (null-ptr) (nullp p)
;;;;   (inside-p d s n) is d one of s+1 .. s+n-1 (the objects' order, which ISO C leaves to the implementation)
;;;;   (place-get pl) (place-set pl v)
;;;; What needs a system, only for the declarations that use it (strsys.lisp):
;;;;   (lit "text") a string literal; (static-chars name n) an array of N chars with static storage;
;;;;   (strtok-state) (set-strtok-state v) strtok's place; (allocate n) malloc's answer
;;;;
;;;; Past characters, for the declarations that need them (a compiler's words; no binding has them yet):
;;;;   (conv type x) x converted as C converts it; (size-of type) sizeof the type
;;;;   (ref type p k) (set-ref type p k v)   the K-th object of TYPE at P
;;;;   (call-cmp f a b)   the call of a :cmp;   (address-of p)   the address as a :size
;;;;   (errno) (set-errno v)   C's errno;   (release p)   free
;;;;   (static-array name type n), (static-ref name type), (static-set name type v)   static storage, zeroed
;;;;
;;;; Control: LET, LET* (each variable declared), SETQ, LOOP WHILE ... DO, WHEN, UNLESS, IF, COND, AND, OR, NOT,
;;;; (ret x) to return. Arithmetic: + - REM TRUNCATE (C's), < <= > >= = /=.
;;;;
;;;; What ISO C leaves to the implementation is a CHOICE with a name, set by a layer before the declarations are
;;;; loaded ((libc-choose name value)): see *LIBC-CHOICES*.

(in-package :libc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *libc-choices*
    (list
     ;; the int a comparison gives for two different unsigned chars: :sign (ISO's least, -1 or 1) or
     ;; :difference (x - y; only where every unsigned char fits an int)
     :compare :sign
     ;; what strtok and strtok_r leave as their place when the string is used up: :null or :end (the final 0's
     ;; address, from which the next call finds nothing)
     :tok-exhausted :null
     ;; the message texts of strerror: ((number . "text") ...), and what precedes an unknown number
     :error-texts '()
     ;; the numbers of errno's values that the library gives: ((:erange . n) ...)
     :errno '()
     ;; the greatest category number of setlocale, the categories being 0 to it
     :locale-last 0
     :unknown-error "Unknown error "
     ;; the codes of the basic execution character set, for the "C" locale's case: :ascii
     :charset :ascii))
  (defvar *libc-table* '()
    "((\"name\" args result clause body) ...), the declarations in the order they were made")
  (defparameter *libc-macros* '(compare-result tok-exhausted error-texts unknown-text lower-of tok-step errno-number
      locale-category-last)
    "the forms a choice expands, which a compiler expands as a binding's lowering does")
  (defvar *libc-stmt-macros* '(error-texts tok-step) "the macros of *LIBC-MACROS*'s kind that expand to statements")
  (defvar *libc-bound* nil "T once a binding is loaded: the declarations are functions too"))

(defmacro libc-choose (name value)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf (getf *libc-choices* ,name) ,value)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun libc-choice (name)
    (let ((v (getf *libc-choices* name :none)))
      (when (eq v :none) (error "libc: no choice ~A" name))
      v))
  (defun libc-type-name (type)
    (intern (concatenate 'string "LIBC-" (symbol-name type)) :libc))
  (defun libc-fn (name)
    (intern (concatenate 'string "LC-" (string-upcase name)) :libc)))

(defmacro cc (char)
  "the code of CHAR in the target's basic execution character set"
  (unless (eq (libc-choice :charset) :ascii) (error "libc: no codes of the charset ~A" (libc-choice :charset)))
  (char-code char))

(defmacro compare-result (x y)
  "what a comparison answers for the unsigned chars in the variables X and Y"
  (ecase (libc-choice :compare)
    (:difference `(- ,x ,y))
    (:sign `(cond ((< ,x ,y) -1) ((> ,x ,y) 1) (t 0)))))

(defmacro tok-exhausted (end)
  "strtok's place when the string whose final 0 is at END is used up"
  (ecase (libc-choice :tok-exhausted)
    (:null `(null-ptr))
    (:end end)))

(defmacro error-texts (e)
  "the layer's message of the error number in the variable E, returned if it has one"
  `(cond ,@(loop for (n . text) in (libc-choice :error-texts)
                 collect `((= ,e ,n) (ret (lit ,text))))))

(defmacro unknown-text ()
  "the layer's text before an unknown error number"
  `(lit ,(libc-choice :unknown-error)))

(defmacro errno-number (name)
  "the layer's number of the errno value NAME"
  (or (cdr (assoc name (libc-choice :errno))) (error "libc: no number for ~S" name)))

(defmacro locale-category-last ()
  (libc-choice :locale-last))

(defmacro lower-of (c)
  "the \"C\" locale's tolower of the unsigned char in the variable C"
  `(if (and (>= ,c (cc #\A)) (<= ,c (cc #\Z))) (+ ,c (- (cc #\a) (cc #\A))) ,c))

(defmacro deflibc (name args result (&key clause) &body body)
  (let ((fn (libc-fn name)) (vars (mapcar #'first args)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setq *libc-table*
               (append (remove ,name *libc-table* :key #'first :test #'string=)
                       (list (list ,name ',args ',result ',clause ',body)))))
       ,@(when *libc-bound*
           `((defun ,fn ,vars
               (declare ,@(loop for (v type) in args collect `(type ,(libc-type-name type) ,v)))
               (block libc ,@body)))))))

(defmacro ret (&optional x)
  "return X from the function declared"
  `(return-from libc ,x))
