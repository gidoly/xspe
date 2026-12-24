;;;; cform.lisp - DEFCFUN: a function of the C library that needs more than characters, declared once.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DEFLIBC (form.lisp) says what works on the objects it is given. <stdio.h>, <wchar.h>, <wctype.h> and
;;;; <uchar.h> also need structures, variable arguments, the program's streams and the system, so their
;;;; declarations are written in a typed s-expression form of C's abstract machine ([C23] 5, 6). They name no
;;;; ISA, host, word size or byte order: sizes and limits come from sizeof and the macros of <limits.h> and
;;;; <float.h>. What needs the system is the sys call of <xcc/sys.h>, which each host's resolute answers. The
;;;; compiler reads the record (tools/xcc/src/libcc.lisp).
;;;;
;;;;   (defcfun "name" ((arg type) ... :variadic) result (:clause "7.x" :static t) statement...)
;;;;   (defcvar "name" type initializer &key extern)       an object of the library
;;;;   (defcdecl name field...)                            a structure, a union or a typedef
;;;;
;;;; A name that is a Lisp symbol is the C name with its dashes as underscores; a string is the C name as it is.
;;;;
;;;; Types: :void :char :schar :uchar :short :ushort :int :uint :long :ulong :llong :ullong :float :double
;;;; :bool, a string (a typedef name), (* type), (const type), (volatile type), (array type n), (struct name),
;;;; (fnptr result type...).
;;;;
;;;; Statements: (let ((name type initializer?)...) statement...), (setf place value), (incf place by?),
;;;; (decf place by?), (if c then else?), (when c ...), (unless c ...), (cond (c ...)... (t ...)),
;;;; (while c ...), (for (initializer c step) ...), (do-while c ...), (switch e (keys ...)... (t ...)),
;;;; (break), (continue), (return x?), (progn ...), and an expression.
;;;;
;;;; Expressions: integers, floats, characters, names, (str "text"), + - * / mod < <= > >= = /= and or not
;;;; logand logior logxor lognot << >>, (? c a b), (deref p), (addr x), (aref a i), (-> p field),
;;;; (dot s field), (cast type x), (sizeof type-or-expression), (va-start ap last), (va-arg ap type),
;;;; (va-copy to from), (va-end ap), (pre++ x) (post++ x) (pre-- x) (post-- x), (call f args...), (f args...).

(in-package :libc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *cio-items* '() "(kind name spec...), in the order the declarations were made")

  (defun cio-add (item)
    (setq *cio-items* (append (remove (second item) *cio-items*
                                      :key #'second :test #'equal)
                              (list item)))))

(defmacro defcfun (name args result (&key clause static) &body body)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (cio-add '(:fun ,name ,args ,result ,clause ,static ,body))))

(defmacro defcvar (name type &optional init &key extern)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (cio-add '(:var ,name ,type ,init ,extern))))

(defmacro defcdecl (name &rest spec)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (cio-add '(:decl ,name ,@spec))))
