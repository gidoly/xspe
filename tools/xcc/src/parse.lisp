;;;; parse.lisp - xcc's C parser and type checker: its state, scopes, attributes, constants and expressions
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; parse.c step for step: recursive descent over a unit's tokens into the nodes of ast.lisp, the types
;;;; computed as the tree is built. parse.c stops at its first error by longjmp; here perr keeps the first
;;;; message and sets (PS BAD), after which every token reads as the end, accept takes none, and each loop of
;;;; the parser stops (ps-ok). pdecl.lisp has the declarations and statements, pwarn.lisp the warnings.

(in-package :xcc)

(defconstant +scopes-cap+ (cap "scopes" 1048576) "bindings of the scope stack")
(defconstant +lbuf-cap+ (cap "lbuf" 1048576) "entries of the lists being made")
(defconstant +sc-head-cap+ (* 2 +names-cap+))
(defconstant +perr-max+ 400 "parse.c's PS.err: the message with its place")
(defconstant +pmsg-max+ 300 "parse.c's perr's m: the message")
(defconstant +params-max+ 64 "parse.c's parameters of one declarator")
(defconstant +stk-cap+ (cap "pstack" 262144) "entries of the parser's stack")

(defstore ps *ps*
  ;; the unit's tokens: the first (TB0) and the count (N); the next (I)
  (tb0) (n) (i)
  ;; the first error (parse.c's PS.err): BAD 1 after it
  (bad nil (unsigned-byte 8)) (nerr) (err +perr-max+ (unsigned-byte 8)) (nmsg)
  ;; the scope stack: ordinary identifiers (TAG 0) and tags (1); HEAD: the latest binding of each 2 * name +
  ;; tag, + 1; PREV: each binding's earlier one + 1
  (nsc) (sc-name +scopes-cap+) (sc-sym +scopes-cap+) (sc-tag +scopes-cap+ (unsigned-byte 8))
  (sc-prev +scopes-cap+) (sc-head +sc-head-cap+)
  (depth) (fn-sym) (ctor) (inl nil (unsigned-byte 8)) (attr nil (unsigned-byte 8)) (align) (dalign)
  (packed nil (unsigned-byte 8)) (dtls nil (unsigned-byte 8))
  ;; __attribute__((cleanup(f))): 1 + f's token, 0 none; the specifiers' own, for each declarator
  (cleanup) (spec-cleanup)
  (pattr +params-max+ (unsigned-byte 8))
  (nlbuf) (lbuf +lbuf-cap+)
  ;; what parse.c keeps on its stack across a recursion: a struct's fields, a parameter list's types
  (nstk) (stk +stk-cap+)
  ;; the top parameter list's count and each parameter's name token (parse.c's params, nparams)
  (np) (prm +params-max+))
(defaccess ps *ps*)

(defmacro ps-ok () `(= (ps bad) 0))

;;; ---- tokens -------------------------------------------------------------------------------------------

(defvar *reclaim-ast* 0 "1 when non-emitting top-level declarations may reclaim AST nodes and lists")
(defvar *fold-casts* 0 "1 when exact constant/identity casts may fold in place (off for --tree)")
(declaim (type (unsigned-byte 32) *reclaim-ast* *fold-casts*))

(defun pp-ensure (want)
  "in streaming mode, ensure at least WANT unit-relative tokens exist in region T"
  (declare (type (unsigned-byte 32) want))
  (when (and (= (pp stream-mode) 1) (= (pp stream-eof) 0) (> want (ps n)))
    (setf (ps n) (pp-fill-to want))))

(defun tkk (i)
  "the kind of the unit's token I: the end after an error or past the last"
  (declare (type (unsigned-byte 32) i))
  (when (/= (ps bad) 0) (return-from tkk +ck-eof+))
  (when (>= i (ps n)) (pp-ensure (+ i 1)))
  (if (>= i (ps n)) +ck-eof+ (tk kind (+ (ps tb0) i))))

(defun tks (i)
  "the name (interned text) of the unit's token I"
  (declare (type (unsigned-byte 32) i))
  (when (>= i (ps n)) (pp-ensure (+ i 1)))
  (if (>= i (ps n)) 0 (tk sym (+ (ps tb0) i))))

(defmacro is-at (i text)
  "is token I the word or punctuator TEXT (not a string or a character constant)"
  (let ((v (gensym)) (k (gensym)))
    `(let* ((,v ,i) (,k (tkk ,v)))
       (declare (type (unsigned-byte 32) ,v ,k))
       (and (/= ,k +ck-eof+) (/= ,k +ck-str+) (/= ,k +ck-char+) (name-is (tks ,v) ,text)))))

(defmacro is (text) `(is-at (ps i) ,text))

(defmacro accept (text)
  `(when (is ,text) (setf (ps i) (+ (ps i) 1)) t))

(defun sc-find (name tag)
  "the latest binding of NAME (TAG 0 an ordinary identifier, 1 a tag): its symbol, 0 for none"
  (declare (type (unsigned-byte 32) name tag))
  (let ((key (+ (* 2 name) tag)))
    (declare (type (unsigned-byte 32) key))
    (if (or (>= key +sc-head-cap+) (= (ps sc-head key) 0)) 0 (ps sc-sym (- (ps sc-head key) 1)))))

(defun sc-find-here (name tag from)
  "the latest binding of NAME, at index FROM or above: its symbol, 0 for none"
  (declare (type (unsigned-byte 32) name tag from))
  (let ((key (+ (* 2 name) tag)))
    (declare (type (unsigned-byte 32) key))
    (if (or (>= key +sc-head-cap+) (= (ps sc-head key) 0) (< (- (ps sc-head key) 1) from))
        0
        (ps sc-sym (- (ps sc-head key) 1)))))

;; the unit's dialect, set before its parse: -std=gnu89, and gnu89's inline (gnu89 has it, and -fgnu89-inline)
(defvar *gnu89* 0 "1 when the unit is GNU C90")
(defvar *gnu89-inline* 0 "1 when the unit has GNU C90's inline")
(defvar *implicit* 0 "1 when a missing type is int and a call declares its function: gnu89, or -fpermissive")
(declaim (type (unsigned-byte 32) *gnu89* *gnu89-inline* *implicit*))

;; the limits of *nest* and *chain* (cgram.lisp), from the stack's bytes: a level takes under 660 bytes of the
;; parser's or a later pass's stack, a link of a chain under 400 (measured on x86-64 with gcc 16 at -O0 and -O3: 660
;; and 220 at most). In the torture tests' 64 MiB the 65537 labels of compile/limits-caselabels.c are under the limit
(defconstant +nest-most+ 70000)   ; above compile/limits-caselabels.c's 65537 labels in a row
(defconstant +chain-most+ 200000)
(defvar *nest* 0)
(defvar *chain* 0)
(defvar *nest-max* +nest-most+)
(defvar *chain-max* +chain-most+)
(declaim (type (unsigned-byte 32) *nest* *chain* *nest-max* *chain-max*))

(defun stack-limits (bytes)
  "the limits in a stack of BYTES (0 when the host cannot tell: take 1 MiB)"
  (declare (type (unsigned-byte 64) bytes))
  (let* ((stack (if (> bytes 0) bytes #x100000))
         (guard (min #x100000 (ash stack -1)))
         (room (- stack guard)))
    (declare (type (unsigned-byte 64) stack guard room))
    (setq *nest-max* (min (floor room 960) +nest-most+)
          *chain-max* (min (floor room 400) +chain-most+))))

(defun chain-link ()
  (if (>= *chain* *chain-max*)
      (perr "too many operators in one expression: xcc takes " (:udec *chain-max*))
      (setq *chain* (+ *chain* 1))))

(defmacro kw23 (i text)
  "a word that C23 made a keyword and C99 left to programs: token I, unless it is declared in scope"
  (let ((v (gensym)))
    `(let ((,v ,i))
       (declare (type (unsigned-byte 32) ,v))
       (and (= *gnu89* 0) (= (tkk ,v) +ck-id+) (name-is (tks ,v) ,text) (= (sc-find (tks ,v) 0) 0)))))

(defun unit-c23-now ()
  "the text uses C23 (cf_unit's c23)"
  (setf (un c23 (un cur)) 1 (pp c23) 1))

;;; ---- the first error ----------------------------------------------------------------------------------

(defun perr-byte (c)
  "a byte of the message: at most 299 (parse.c's m[300]), then with its place 399 (PS.err[400])"
  (declare (type (unsigned-byte 32) c))
  (when (and (< (ps nmsg) (- +pmsg-max+ 1)) (< (ps nerr) (- +perr-max+ 1)))
    (setf (ps err (ps nerr)) (logand c 255) (ps nerr) (+ (ps nerr) 1)))
  (setf (ps nmsg) (+ (ps nmsg) 1)))

(defmacro perr-lit (text) `(progn ,@(loop for c across text collect `(perr-byte ,(char-code c)))))

(defun perr-head ()
  "the place of the error: the file, the line and the column of token PS.i, or of the last one"
  (when (>= (ps i) (ps n)) (pp-ensure (+ (ps i) 1)))
  (let* ((i (if (< (ps i) (ps n)) (ps i) (if (> (ps n) 0) (- (ps n) 1) 0)))
         (ti (+ (ps tb0) i)) (f (tk file ti)) (s (tx nscr)))
    (declare (type (unsigned-byte 32) i ti f s))
    (setf (ps nerr) 0)
    (macrolet ((put (form) `(progn (setf (tx nscr) s) ,form
                                   (loop for k from s below (tx nscr)
                                         do (when (< (ps nerr) (- +perr-max+ 1))
                                              (setf (ps err (ps nerr)) (tx scr k) (ps nerr) (+ (ps nerr) 1)))))))
      (if (> (file-nlen f) 0)
          (dotimes (k (file-nlen f)) (when (< (ps nerr) (- +perr-max+ 1)) (setf (ps err (ps nerr)) (file-nbyte f k) (ps nerr) (+ (ps nerr) 1))))
          (put (scr-byte 63)))
      (put (progn (scr-byte 58) (scr-udec (tk line ti)) (scr-byte 58) (scr-udec (tk col ti)) (scr-byte 58)
                  (scr-byte 32))))
    (setf (tx nscr) s (ps nmsg) 0)))

(defun perr-name (id)
  (declare (type (unsigned-byte 32) id))
  (dotimes (k (name-len id)) (perr-byte (name-byte id k))))

(defun perr-dec (v)
  (declare (type (signed-byte 64) v))
  (let ((s (tx nscr)))
    (declare (type (unsigned-byte 32) s))
    (scr-dec v)
    (loop for k from s below (tx nscr) do (perr-byte (tx scr k)))
    (setf (tx nscr) s)))

(defun perr-udec (v)
  (declare (type (unsigned-byte 64) v))
  (let ((s (tx nscr)))
    (declare (type (unsigned-byte 32) s))
    (scr-udec v)
    (loop for k from s below (tx nscr) do (perr-byte (tx scr k)))
    (setf (tx nscr) s)))

(defun perr-tok-or-end (i)
  "token I's text, or \"end of input\" for the end"
  (declare (type (unsigned-byte 32) i))
  (when (>= i (ps n)) (pp-ensure (+ i 1)))
  (if (or (>= i (ps n)) (= (tk kind (+ (ps tb0) i)) +ck-eof+))
      (perr-lit "end of input")
      (perr-name (tks i))))

(defmacro perr (&rest parts)
  "the first error: its place, then PARTS (a literal, (:tx i) a token's text, (:tok-or-end i), (:name id),
   (:dec v), (:udec v), (:chr c), (:buf) the number's text in (CX BUF)); none after the first"
  `(when (ps-ok)
     (perr-head)
     ,@(loop for p in parts
             collect (cond ((stringp p) `(perr-lit ,p))
                           ((eq (first p) :tx) `(perr-name (tks ,(second p))))
                           ((eq (first p) :tok-or-end) `(perr-tok-or-end ,(second p)))
                           ((eq (first p) :name) `(perr-name ,(second p)))
                           ((eq (first p) :tok-bytes)
                            `(dotimes (k ,(third p)) (perr-byte (tb ,(second p) k))))
                           ((eq (first p) :name-part)
                            `(loop for k from ,(third p) below (+ ,(third p) ,(fourth p)) do (perr-byte (name-byte ,(second p) k))))
                           ((eq (first p) :dec) `(perr-dec ,(second p)))
                           ((eq (first p) :udec) `(perr-udec ,(second p)))
                           ((eq (first p) :chr) `(perr-byte ,(second p)))
                           ((eq (first p) :buf) `(dotimes (k (cx nbuf)) (perr-byte (cx buf k))))
                           (t (error "perr: ~S" p))))
     (setf (ps bad) 1)))

(defmacro expect (text)
  `(unless (accept ,text)
     (perr "expected '" ,text "' before '" (:tok-or-end (ps i)) "'")))

;;; ---- nodes and lists ------------------------------------------------------------------------------------

(defun node (kind t0)
  "a node of KIND from token T0 to the one before PS.i (parse.c's node)"
  (declare (type (unsigned-byte 32) kind t0))
  (let ((n (ca-new kind)))
    (declare (type (unsigned-byte 32) n))
    (setf (ca t0 n) t0 (ca t1 n) (if (> (ps i) 0) (- (ps i) 1) 0))
    n))

(defun lmark () (ps nlbuf))

(defun lpush (v)
  (declare (type (unsigned-byte 32) v))
  (if (>= (ps nlbuf) +lbuf-cap+)
      (xcc-full-sub +full-ast+ 3)
      (setf (ps lbuf (ps nlbuf)) v (ps nlbuf) (+ (ps nlbuf) 1))))

(defvar *lcount* 0 "the count of the last list lfinish made")
(declaim (type (unsigned-byte 32) *lcount*))

(defun lfinish (mark)
  "the list built from MARK, into the nodes' lists -> its start; its count in *lcount* (parse.c's lfinish)"
  (declare (type (unsigned-byte 32) mark))
  (let ((n (- (ps nlbuf) mark)) (st (ca nlst)))
    (declare (type (unsigned-byte 32) n st))
    (if (> (+ st n) +lst-cap+)
        (progn (xcc-full-sub +full-ast+ 2) (setf (ps nlbuf) mark *lcount* 0) 0)
        (progn (dotimes (k n) (setf (ca lst (+ st k)) (ps lbuf (+ mark k))))
               (setf (ca nlst) (+ st n) (ps nlbuf) mark *lcount* n)
               (when (> (ca nlst) (ca nlstmax)) (setf (ca nlstmax) (ca nlst)))
               st))))

(defun ast-rewind (n0 lst0 sym0)
  "reclaim parse-time expression scratch nodes and lists when no symbols were allocated"
  (declare (type (unsigned-byte 32) n0 lst0 sym0))
  (when (and (= (sy n) sym0) (ps-ok))
    (setf (ca n) n0 (ca nlst) lst0)))

;;; ---- symbols and scopes -------------------------------------------------------------------------------

(defun psym-new (name ty kind)
  (declare (type (unsigned-byte 32) name ty kind))
  (sym-new name ty kind (ps depth)))

(defun sc-bind (name sym tag)
  (declare (type (unsigned-byte 32) name sym tag))
  (let ((key (+ (* 2 name) tag)))
    (declare (type (unsigned-byte 32) key))
    (cond ((or (>= (ps nsc) +scopes-cap+) (>= key +sc-head-cap+)) (xcc-full-sub +full-syms+ 2))
          (t (setf (ps sc-name (ps nsc)) name (ps sc-sym (ps nsc)) sym (ps sc-tag (ps nsc)) tag
                   (ps sc-prev (ps nsc)) (ps sc-head key) (ps nsc) (+ (ps nsc) 1) (ps sc-head key) (ps nsc))))))

(defun sc-pop (n)
  "the scope stack back to N bindings: each one above, its name's earlier binding visible again"
  (declare (type (unsigned-byte 32) n))
  (loop while (> (ps nsc) n)
        do (setf (ps nsc) (- (ps nsc) 1))
           (setf (ps sc-head (+ (* 2 (ps sc-name (ps nsc))) (ps sc-tag (ps nsc)))) (ps sc-prev (ps nsc)))))

(defun is-typedef-name (i)
  (declare (type (unsigned-byte 32) i))
  (and (= (tkk i) +ck-id+)
       (let ((s (sc-find (tks i) 0))) (declare (type (unsigned-byte 32) s)) (and (/= s 0) (= (sy kind s) +cs-typedef+)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *tyspec-words*
    '("void" "char" "short" "int" "long" "float" "double" "signed" "__signed" "__signed__" "unsigned" "_Bool"
      "struct" "union" "enum" "const" "__const" "__const__" "volatile" "__volatile__" "__volatile" "restrict" "__restrict" "__restrict__" "typedef" "extern"
      "static" "auto" "register" "inline" "__inline" "__inline__" "__forceinline" "_Noreturn" "__attribute__"
      "__declspec" "__extension__" "_Complex" "_BitInt" "_Alignas" "_Thread_local" "__thread" "__typeof__"
      "__typeof" "__int128"))
  (defparameter *tyspec-c23* '("bool" "typeof" "typeof_unqual" "alignas" "thread_local" "constexpr"))
  (defparameter *attr-kept*
    '("always_inline" "noinline" "unused" "used" "noreturn" "_Noreturn" "format" "format_arg" "no_sanitize"
      "no_sanitize_address" "cold" "hot" "const" "pure" "nonnull" "returns_nonnull" "malloc" "alloc_size"
      "warn_unused_result" "deprecated" "warning" "nothrow" "leaf" "fallthrough" "maybe_unused" "nodiscard" "artificial"
      "flatten" "visibility" "may_alias" "sentinel" "nonstring" "unsequenced" "reproducible" "weak"
      "dllimport" "dllexport" "gnu_inline" "selectany" "uuid" "returns_twice" "no_instrument_function"
      ;; what only tells the optimiser what not to do or may do, and leaves a correct program's meaning [GCC16]
      "noipa" "noclone" "no_icf" "no_reorder" "externally_visible" "optimize" "no_stack_protector"
      "no_sanitize_undefined" "no_sanitize_thread" "no_profile_instrument_function" "nomips16" "nocf_check"
      "simd" "access" "null_terminated_string_arg" "expected_throw" "assume_aligned" "alloc_align")))

(defun gnu89-name-p (i)
  "token I is a word that GNU C90 leaves to programs: restrict, without underscores"
  (declare (type (unsigned-byte 32) i))
  (and (= *gnu89* 1) (name-is (tks i) "restrict")))

(defun starts-type (i)
  (declare (type (unsigned-byte 32) i))
  (and (= (tkk i) +ck-id+)
       (not (gnu89-name-p i))
       (macrolet ((words () `(or ,@(loop for w in *tyspec-words* collect `(name-is (tks i) ,w))
                                 ,@(loop for w in *tyspec-c23* collect `(kw23 i ,w)))))
         (or (words)
             (and (tg-win-p (ct tg))
                  (or (name-is (tks i) "__int64") (name-is (tks i) "__int32")
                      (name-is (tks i) "__int16") (name-is (tks i) "__int8")))
             (is-typedef-name i)))
       t))

(defun at-attr (i)
  "token I starts a C23 attribute: two \"[\""
  (declare (type (unsigned-byte 32) i))
  (and (is-at i "[") (is-at (+ i 1) "[")))

;;; ---- what the grammar's rules hand on (cgram.lisp) --------------------------------------------------------

(defvar *v* 0 "what the last rule made: a node or a type")
(declaim (type (unsigned-byte 32) *v*))

(defun parse-constant ()
  "a conditional expression at token PS.i -> its node"
  (cg-conditional-expression)
  *v*)

;;; ---- attributes ---------------------------------------------------------------------------------------

(defun attr-name-is-kept (id from n)
  "are the N bytes of name ID from FROM one of the attributes xcc keeps"
  (declare (type (unsigned-byte 32) id from n))
  (macrolet ((kept () `(or ,@(loop for w in *attr-kept* collect `(attr-is ,w)))))
    (macrolet ((attr-is (w) `(and (= n ,(length w))
                                  ,@(loop for c across w for k from 0 collect `(= (name-byte id (+ from ,k)) ,(char-code c))))))
      (kept))))

(defun attribute (i0 c23)
  "one attribute, its name at token I0: kept, constructor (in PS.ctor), or refused with its name; the
   arguments are skipped (parse.c's attribute)"
  (declare (type (unsigned-byte 32) i0 c23))
  (let ((i i0) (from 0) (n 0) (id 0))
    (declare (type (unsigned-byte 32) i from n id))
    ;; gnu::name
    (when (and (= c23 1) (is-at (+ i 1) ":") (is-at (+ i 2) ":")) (setq i (+ i 3)))
    (setq id (tks i) n (name-len id))
    (when (and (> n 4) (= (name-byte id 0) 95) (= (name-byte id 1) 95) (= (name-byte id (- n 1)) 95)
               (= (name-byte id (- n 2)) 95))
      (setq from 2 n (- n 4)))
    ;; parse.c's name[64]
    (when (> n 63) (setq n 63))
    (macrolet ((nis (w) `(and (= n ,(length w))
                              ,@(loop for c across w for k from 0 collect `(= (name-byte id (+ from ,k)) ,(char-code c))))))
      (when (nis "always_inline") (setf (ps inl) (logior (ps inl) +cs-inl-always+)))
      (when (nis "noinline") (setf (ps inl) (logior (ps inl) +cs-inl-never+)))
      (when (nis "gnu_inline") (setf (ps inl) (logior (ps inl) +cs-inl-gnu+)))
      (when (or (nis "unused") (nis "maybe_unused") (nis "used")) (setf (ps attr) (logior (ps attr) +cs-attr-unused+)))
      (when (nis "used") (setf (ps attr) (logior (ps attr) +cs-attr-used+)))
      (when (or (nis "noreturn") (nis "_Noreturn")) (setf (ps attr) (logior (ps attr) +cs-attr-noreturn+)))
      (when (or (nis "weak") (nis "selectany")) (setf (ps attr) (logior (ps attr) +cs-attr-weak+)))
      (cond
        ((attr-name-is-kept id from n))
        ((or (nis "stdcall") (nis "cdecl") (nis "fastcall") (nis "thiscall") (nis "ms_abi"))
         (unless (tg-win-p (ct tg))
           (perr "the attribute " (:name-part id from n) " is only kept on Windows x86-64")))
        ((nis "sysv_abi")
         (setf (ps attr) (logior (ps attr) +cs-attr-sysv+)))
        ((nis "packed")
         (if (is-at (+ i 1) "(")
             (perr "packed takes no arguments")
             (setf (ps packed) 1)))
        ((nis "aligned")
         ;; aligned(N) or aligned (default 16): a positive power-of-two byte alignment up to 65536
         (let ((al 16))
           (declare (type (unsigned-byte 32) al))
           (when (is-at (+ i 1) "(")
             (let ((save-i (ps i)) (v 0))
               (declare (type (unsigned-byte 32) save-i) (type (signed-byte 64) v))
               (setf (ps i) (+ i 2))
               (let* ((e (parse-constant)) (ok (const-int e)))
                 (declare (type (unsigned-byte 32) e ok))
                 (when (and (ps-ok) (= ok 1) (is ")") (> *cv* 0) (<= *cv* 65536) (= (logand *cv* (- *cv* 1)) 0))
                   (setq v *cv*)))
               (setf (ps i) save-i)
               (if (= v 0)
                   (perr "aligned takes a power-of-two byte alignment up to 65536, not " (:tx (+ i 2)))
                   (setq al (ldb (byte 32 0) v)))))
           (when (> al (ps align)) (setf (ps align) al))))
        ((nis "cleanup")
         ;; GNU C: F(&object) runs when the object's scope is left [GCC16]
         (if (and (is-at (+ i 1) "(") (= (tkk (+ i 2)) +ck-id+) (is-at (+ i 3) ")"))
             (setf (ps cleanup) (+ i 3))
             (perr "cleanup takes the name of a function")))
        ((nis "constructor")
         ;; constructor(N): N from 0 to 65535, earlier for a lower N, and before every constructor without one
         (let ((prio -1))
           (declare (type (signed-byte 64) prio))
           (cond ((and (is-at (+ i 1) "(") (= (tkk (+ i 2)) +ck-num+) (is-at (+ i 3) ")"))
                  (when (= (num-text-n (+ (ps tb0) i 2) 32) 1)
                    (let ((v (num-scan)))
                      (declare (type (unsigned-byte 64) v))
                      (setq prio (if (or (< (cx nend) (cx nbuf)) (> v 65535)) -1 v))))
                  (when (< prio 0)
                    (perr "constructor's priority is from 0 to 65535, not " (:tx (+ i 2)))))
                 ((is-at (+ i 1) "(")
                  (perr "constructor takes a priority, a number from 0 to 65535, or nothing")))
           (setf (ps ctor) (if (< prio 0) +cs-ctor-last+ (+ prio 1)))))
        (t (perr "the attribute " (:name-part id from n)
                 " is not one xcc keeps (it changes what the program computes or how its objects are laid out)"))))))

(defun declspec-attr (i0)
  "one __declspec(...) item at token I0"
  (declare (type (unsigned-byte 32) i0))
  (let* ((id (tks i0)) (n (name-len id)))
    (declare (type (unsigned-byte 32) id n))
    (macrolet ((dis (w) `(and (= n ,(length w))
                              ,@(loop for c across w for k from 0 collect `(= (name-byte id ,k) ,(char-code c))))))
      (cond
        ((or (dis "dllimport") (dis "dllexport") (dis "novtable") (dis "nothrow") (dis "deprecated")
             (dis "uuid") (dis "allocator") (dis "restrict") (dis "empty_bases")))
        ((dis "noreturn") (setf (ps attr) (logior (ps attr) +cs-attr-noreturn+)))
        ((dis "noinline") (setf (ps inl) (logior (ps inl) +cs-inl-never+)))
        ((dis "selectany") (setf (ps attr) (logior (ps attr) +cs-attr-weak+)))
        ((dis "thread") (setf (ps dtls) 1))
        ((dis "align")
         (let ((v 0))
           (declare (type (signed-byte 64) v))
           (when (is-at (+ i0 1) "(")
             (let ((save-i (ps i)))
               (declare (type (unsigned-byte 32) save-i))
               (setf (ps i) (+ i0 2))
               (let* ((e (parse-constant)) (ok (const-int e)))
                 (declare (type (unsigned-byte 32) e ok))
                 (when (and (ps-ok) (= ok 1) (is ")") (> *cv* 0) (<= *cv* 65536) (= (logand *cv* (- *cv* 1)) 0))
                   (setq v *cv*)))
               (setf (ps i) save-i)))
           (if (= v 0)
               (perr "__declspec(align) takes a power-of-two byte alignment up to 65536")
               (progn (when (> v (ps align)) (setf (ps align) (ldb (byte 32 0) v)))
                      (when (> v (ps dalign)) (setf (ps dalign) (ldb (byte 32 0) v)))))))
        (t (perr "the __declspec(" (:name id) ") is not one xcc keeps"))))))

;;; ---- numbers --------------------------------------------------------------------------------------------

(defun num-scan ()
  "pp.c's cf_num_value of (CX BUF): strtoull of base 0, 0b as base 2 -> the value; where its digits end in
   (CX NEND)"
  (let ((n (cx nbuf)) (from 0) (base 10) (v 0) (over 0) (k 0))
    (declare (type (unsigned-byte 32) n from base k) (type (unsigned-byte 64) v) (type (unsigned-byte 8) over))
    (cond ((and (>= n 2) (= (cx buf 0) 48) (or (= (cx buf 1) 98) (= (cx buf 1) 66))) (setq from 2 base 2))
          ((and (>= n 3) (= (cx buf 0) 48) (or (= (cx buf 1) 120) (= (cx buf 1) 88)) (c-xdigit-p (cx buf 2)))
           (setq from 2 base 16))
          ((and (>= n 1) (= (cx buf 0) 48)) (setq base 8)))
    (setq k from)
    (loop while (and (< k n) (< (digit-value (cx buf k)) base))
          do (let ((x (+ (* v base) (digit-value (cx buf k)))))
               (if (> x +u64-max+) (setq over 1) (setq v x)))
             (setq k (+ k 1)))
    ;; no digits: strtoull's end is where it began
    (setf (cx nend) (if (= k from) (if (= base 2) 2 0) k))
    (if (= over 1) +u64-max+ v)))

(defun float-end ()
  "where strtod stops in (CX BUF), a decimal or hexadecimal number of the C locale"
  (let ((n (cx nbuf)) (k 0) (digits 0))
    (declare (type (unsigned-byte 32) n k digits))
    (macrolet ((at (j) `(if (< ,j n) (cx buf ,j) 0)))
      (if (and (= (at 0) 48) (or (= (at 1) 120) (= (at 1) 88)))
          (progn
            (setq k 2)
            (loop while (c-xdigit-p (at k)) do (setq k (+ k 1) digits (+ digits 1)))
            (when (= (at k) 46)
              (setq k (+ k 1))
              (loop while (c-xdigit-p (at k)) do (setq k (+ k 1) digits (+ digits 1))))
            (if (= digits 0)
                1
                (progn
                  (when (or (= (at k) 112) (= (at k) 80))
                    (let ((j (+ k 1)))
                      (declare (type (unsigned-byte 32) j))
                      (when (or (= (at j) 43) (= (at j) 45)) (setq j (+ j 1)))
                      (when (c-digit-p (at j))
                        (loop while (c-digit-p (at j)) do (setq j (+ j 1)))
                        (setq k j))))
                  k)))
          (progn
            (loop while (c-digit-p (at k)) do (setq k (+ k 1) digits (+ digits 1)))
            (when (= (at k) 46)
              (setq k (+ k 1))
              (loop while (c-digit-p (at k)) do (setq k (+ k 1) digits (+ digits 1))))
            (if (= digits 0)
                0
                (progn
                  (when (or (= (at k) 101) (= (at k) 69))
                    (let ((j (+ k 1)))
                      (declare (type (unsigned-byte 32) j))
                      (when (or (= (at j) 43) (= (at j) 45)) (setq j (+ j 1)))
                      (when (c-digit-p (at j))
                        (loop while (c-digit-p (at j)) do (setq j (+ j 1)))
                        (setq k j))))
                  k)))))))

(defun buf-strtod (n single)
  "strtod (strtof, widened, for SINGLE 1) of the first N bytes of (CX BUF), by the host"
  (declare (type (unsigned-byte 32) n single))
  (dotimes (k n) (mem-write 8 (+ +stage+ k) (cx buf k)))
  (bits-f64 (lib::host-strtod +stage+ n single)))

(defun num-literal (t0)
  "a number's node and type (parse.c's num_literal)"
  (declare (type (unsigned-byte 32) t0))
  (let ((len (tk len (+ (ps tb0) t0))) (isf 0) (bin 0) (n 0))
    (declare (type (unsigned-byte 32) len n) (type (unsigned-byte 8) isf bin))
    (block lit
      (when (= (num-text-n (+ (ps tb0) t0) 96) 0)
        (if (>= len 96) (perr "number too long") (perr "a digit separator that is not between two digits"))
        (return-from lit 0))
      (macrolet ((b (k) `(if (< ,k (cx nbuf)) (cx buf ,k) 0)))
        (setq bin (if (and (= (b 0) 48) (or (= (b 1) 98) (= (b 1) 66))) 1 0))
        (when (= bin 1) (unit-c23-now))
        (cond ((= bin 1))
              ((not (and (= (b 0) 48) (or (= (b 1) 120) (= (b 1) 88))))
               (dotimes (k (cx nbuf)) (let ((c (cx buf k))) (when (or (= c 46) (= c 101) (= c 69)) (setq isf 1)))))
              (t (dotimes (k (cx nbuf)) (let ((c (cx buf k))) (when (or (= c 46) (= c 112) (= c 80)) (setq isf 1))))))
        (when (= isf 1)
          (let* ((e (float-end)) (c (b e)))
            (declare (type (unsigned-byte 32) e c))
            (setq n (node +ca-fnum+ t0))
            (ca-set-fv n (buf-strtod e 0))
            (setf (ca ty n) (ct-basic +ct-double+))
            (cond ((or (= c 102) (= c 70))
                   ;; rounded once, from the decimal (not through double)
                   (setf (ca ty n) (ct-basic +ct-float+))
                   (ca-set-fv n (buf-strtod e 1)))
                  ((or (= c 108) (= c 76)) (setf (ca ty n) (ct-basic +ct-ldouble+)))
                  ((< e (cx nbuf)) (perr "bad number '" (:buf) "'")))
            (return-from lit n)))
        (let* ((v (num-scan)) (u 0) (l 0) (wb 0) (dec (if (and (= (b 0) 48) (> (cx nbuf) 1)) 0 1)) (k (cx nend)))
          (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) u l wb dec k))
          (when (and (= bin 1) (/= (b 2) 48) (/= (b 2) 49)) (perr "bad number '" (:buf) "'"))
          (loop while (and (< k (cx nbuf)) (ps-ok))
                do (let ((c (cx buf k)))
                     (declare (type (unsigned-byte 32) c))
                     (cond ((or (= c 117) (= c 85)) (setq u 1))
                           ((or (= c 108) (= c 76)) (setq l (+ l 1)))
                           ((and (= wb 0) (or (and (= c 119) (= (b (+ k 1)) 98)) (and (= c 87) (= (b (+ k 1)) 66))))
                            (setq wb 1 k (+ k 1)))
                           (t (perr "bad number '" (:buf) "'"))))
                   (setq k (+ k 1)))
          (when (= wb 1)
            ;; C23: the narrowest _BitInt that holds it, unsigned with u; a signed one has 2 bits or more
            (let* ((w (integer-length v)) (bits (if (= u 1) (if (> w 0) w 1) (if (> (+ w 1) 2) (+ w 1) 2))))
              (declare (type (unsigned-byte 32) w bits))
              (when (> l 0) (perr "bad number '" (:buf) "'"))
              (when (> bits 64) (perr (:buf) ": no _BitInt of more than 64 bits"))
              (unit-c23-now)
              (setq n (node +ca-num+ t0))
              (setf (ca iv n) (if (logbitp 63 v) (- v (ash 1 64)) v) (ca ty n) (ct-bitint bits u))
              (return-from lit n)))
          (setq n (node +ca-num+ t0))
          (setf (ca iv n) (if (logbitp 63 v) (- v (ash 1 64)) v))
          (let ((row (cond ((= l 0) (if (= u 1) 1 0)) ((= l 1) (if (= u 1) 3 2)) (t (if (= u 1) 5 4)))) (done 0))
            (declare (type (unsigned-byte 32) row) (type (unsigned-byte 8) done))
            (macrolet ((try (kk)
                         `(when (= done 0)
                            (let* ((w (* 8 (ct size ,kk)))
                                   (mx (if (>= w 64) +u64-max+ (- (ash 1 w) 1))))
                              (declare (type (unsigned-byte 32) w) (type (unsigned-byte 64) mx))
                              (when (or (= ,kk +ct-int+) (= ,kk +ct-long+) (= ,kk +ct-llong+)) (setq mx (ash mx -1)))
                              (when (<= v mx) (setf (ca ty n) (ct-basic ,kk) done 1))))))
              ;; C90's decimal constant that long does not hold is unsigned long, before long long (6.1.3.2)
              (when (and (= dec 1) (= *gnu89* 1) (= u 0) (< l 2))
                (when (= l 0) (try +ct-int+))
                (try +ct-long+) (try +ct-ulong+))
              (if (= dec 1)
                  (case row
                    (0 (try +ct-int+) (try +ct-long+) (try +ct-llong+))
                    (1 (try +ct-uint+) (try +ct-ulong+) (try +ct-ullong+))
                    (2 (try +ct-long+) (try +ct-llong+))
                    (3 (try +ct-ulong+) (try +ct-ullong+))
                    (4 (try +ct-llong+))
                    (t (try +ct-ullong+)))
                  (case row
                    (0 (try +ct-int+) (try +ct-uint+) (try +ct-long+) (try +ct-ulong+) (try +ct-llong+) (try +ct-ullong+))
                    (1 (try +ct-uint+) (try +ct-ulong+) (try +ct-ullong+))
                    (2 (try +ct-long+) (try +ct-ulong+) (try +ct-llong+) (try +ct-ullong+))
                    (3 (try +ct-ulong+) (try +ct-ullong+))
                    (4 (try +ct-llong+) (try +ct-ullong+))
                    (t (try +ct-ullong+)))))
            (when (= done 0) (setf (ca ty n) (ct-basic (if (or (= u 1) (= dec 0)) +ct-ullong+ +ct-llong+)))))
          n)))))
;;; ---- constant expressions ---------------------------------------------------------------------------------

(defvar *cv* 0 "the value const-int found")
(declaim (type (signed-byte 64) *cv*))

(defun const-addr-off (n)
  "if N is an lvalue chain from ((T*)0)->m[.n...], return 1 with its byte offset in *cv*, else 0"
  (declare (type (unsigned-byte 32) n))
  (let ((k (ca kind n)))
    (declare (type (unsigned-byte 32) k))
    (cond
      ((= k +ca-arrow+)
       (let ((base (ca a n)) (f (ldb (byte 32 0) (ca iv n))))
         (declare (type (unsigned-byte 32) base f))
         (if (and (= (ca kind base) +ca-cast+) (= (const-int (ca a base)) 1) (= *cv* 0))
             (progn (setq *cv* (ct foff f)) 1)
             0)))
      ((= k +ca-member+)
       (let ((f (ldb (byte 32 0) (ca iv n))))
         (declare (type (unsigned-byte 32) f))
         (if (= (const-addr-off (ca a n)) 1)
             (progn (setq *cv* (+ *cv* (ct foff f))) 1)
             0)))
      ((= k +ca-index+)
       (if (and (= (const-addr-off (ca a n)) 1)
                (let ((base *cv*))
                  (declare (type (signed-byte 64) base))
                  (if (= (const-int (ca b n)) 1)
                      (progn (setq *cv* (+ base (* *cv* (ct size (ct-unqual (ca ty n)))))) t)
                      nil)))
           1 0))
      (t 0))))

(defun const-int (n)
  "is node N an integer constant expression: 1 with its value in *cv*, or 0 (parse.c's const_int)"
  (declare (type (unsigned-byte 32) n))
  ;; a node's answer never changes, and every node above it asks again: kept, so a long expression is linear
  (let* ((h (logand n (- +cst-cap+ 1))) (k (ca ckey h)))
    (declare (type (unsigned-byte 32) h k))
    (if (= (ash k -2) n)
        (if (= (logand k 3) 2) (progn (setq *cv* (ca cval h)) 1) 0)
        (let ((r (const-int-of n)))
          (declare (type (unsigned-byte 32) r))
          (setf (ca ckey h) (logior (ash n 2) (+ r 1)))
          (when (= r 1) (setf (ca cval h) *cv*))
          r))))

(defun const-int-of (n)
  (declare (type (unsigned-byte 32) n))
  (let* ((ty (ca ty n)) (uns (and (ct-is-int ty) (not (ct-is-signed ty))))
         (w (if (ct-is-int ty) (* 8 (ct size (ct uq ty))) 64)) (k (ca kind n)))
    (declare (type (unsigned-byte 32) ty w k))
    (macrolet ((sub (x) `(if (= (const-int ,x) 1) *cv* (return-from const-int-of 0)))
               (ok (v) `(progn (setq *cv* ,v) 1)))
      (cond
        ((or (= k +ca-num+) (= k +ca-charlit+)) (ok (ca iv n)))
        ((= k +ca-addr+) (const-addr-off (ca a n)))
        ((= k +ca-cast+) (if (ct-is-int ty) (ok (int-norm (ct-scalar ty) (sub (ca a n)))) 0))
        ((= k +ca-plus+) (const-int (ca a n)))
        ((= k +ca-neg+) (ok (int-norm (ct-scalar ty) (s64 (u64 (- 0 (sub (ca a n))))))))
        ((= k +ca-bnot+) (ok (int-norm (ct-scalar ty) (lognot (sub (ca a n))))))
        ((= k +ca-lnot+) (ok (if (= (sub (ca a n)) 0) 1 0)))
        ((= k +ca-cond+)
         (let* ((a (sub (ca a n))) (b (if (= (ca b n) 0) a (sub (ca b n)))) (c (sub (ca c n))))
           (declare (type (signed-byte 64) a b c))
           (ok (if (/= a 0) b c))))
        ((or (= k +ca-land+) (= k +ca-lor+))
         (let* ((a (sub (ca a n))) (b (sub (ca b n))))
           (declare (type (signed-byte 64) a b))
           (ok (if (= k +ca-land+) (if (and (/= a 0) (/= b 0)) 1 0) (if (or (/= a 0) (/= b 0)) 1 0)))))
        ((= k +ca-bin+)
         (let* ((op (ca iv n)) (ot (ca ty (ca a n)))
                (ouns (and (ct-is-int ot) (not (ct-is-signed (ct-usual ot (ca ty (ca b n)))))))
                (m (if (>= w 64) +u64-max+ (- (ash 1 w) 1)))
                (a (sub (ca a n))) (b (sub (ca b n)))
                (ua (logand (u64 a) m)) (ub (logand (u64 b) m)) (sh (logand b 63)) (v 0))
           (declare (type (signed-byte 64) op a b v) (type (unsigned-byte 32) ot sh) (type (unsigned-byte 64) m ua ub))
           (macrolet ((cmp (test) `(ok (if (if ouns (,test (u64 a) (u64 b)) (,test a b)) 1 0))))
             (cond
               ((= op 43) (setq v (s64 (ldb (byte 64 0) (+ ua ub)))))
               ((= op 45) (setq v (s64 (ldb (byte 64 0) (- ua ub)))))
               ((= op 42) (setq v (s64 (ldb (byte 64 0) (* ua ub)))))
               ((or (= op 47) (= op 37))
                (cond ((= b 0) (return-from const-int-of 0))
                      (uns (setq v (s64 (if (= op 47) (floor ua ub) (mod ua ub)))))
                      ((= b -1) (setq v (if (= op 47) (s64 (u64 (- 0 a))) 0)))
                      (t (setq v (if (= op 47) (truncate a b) (rem a b))))))
               ((= op 38) (setq v (logand a b)))
               ((= op 124) (setq v (logior a b)))
               ((= op 94) (setq v (logxor a b)))
               ((= op +co-shl+) (setq v (s64 (ldb (byte 64 0) (ash (u64 a) sh)))))
               ((= op +co-shr+) (setq v (if uns (s64 (ash ua (- sh))) (ash a (- sh)))))
               ((= op 60) (return-from const-int-of (cmp <)))
               ((= op 62) (return-from const-int-of (cmp >)))
               ((= op +co-le+) (return-from const-int-of (cmp <=)))
               ((= op +co-ge+) (return-from const-int-of (cmp >=)))
               ((= op +co-eq+) (return-from const-int-of (ok (if (= a b) 1 0))))
               ((= op +co-ne+) (return-from const-int-of (ok (if (/= a b) 1 0))))
               (t (return-from const-int-of 0))))
           (ok (int-norm (ct-scalar ty) v))))
        (t 0)))))

;;; ---- expressions ----------------------------------------------------------------------------------------

(defun mark-uneval (n)
  "every identifier inside an unevaluated sizeof or typeof is used (parse.c's mark_uneval)"
  (declare (type (unsigned-byte 32) n))
  (when (/= n 0)
    (let ((k (ca kind n)))
      (declare (type (unsigned-byte 32) k))
      (cond
        ((= k +ca-id+) (setf (sy used (ca iv n)) 1))
        ((= k +ca-call+)
         (mark-uneval (ca a n))
         (dotimes (j (ca c n)) (mark-uneval (ca lst (+ (ca b n) j)))))
        ((= k +ca-init+) (dotimes (j (ca b n)) (mark-uneval (ca lst (+ (ca a n) j)))))
        ((or (= k +ca-index+) (= k +ca-bin+) (= k +ca-land+) (= k +ca-lor+) (= k +ca-assign+) (= k +ca-comma+))
         (mark-uneval (ca a n)) (mark-uneval (ca b n)))
        ((= k +ca-cond+) (mark-uneval (ca a n)) (mark-uneval (ca b n)) (mark-uneval (ca c n)))
        ((or (= k +ca-member+) (= k +ca-arrow+) (= k +ca-postinc+) (= k +ca-postdec+) (= k +ca-preinc+)
             (= k +ca-predec+) (= k +ca-addr+) (= k +ca-deref+) (= k +ca-plus+) (= k +ca-neg+) (= k +ca-bnot+)
             (= k +ca-lnot+) (= k +ca-cast+) (= k +ca-compound+))
         (mark-uneval (ca a n)))))))

(defun is-lvalue (n)
  (declare (type (unsigned-byte 32) n))
  (let ((k (ca kind n)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +ca-id+) (= k +ca-index+) (= k +ca-deref+) (= k +ca-member+) (= k +ca-arrow+) (= k +ca-str+)
        (= k +ca-compound+))))

(defun rty (n)
  "the type of N as an rvalue: arrays and functions decay"
  (declare (type (unsigned-byte 32) n))
  (let ((ty (ca ty n)))
    (declare (type (unsigned-byte 32) ty))
    (cond ((= (ct kind ty) +ct-array+) (ct-ptr (ct base ty)))
          ((= (ct kind ty) +ct-func+) (ct-ptr ty))
          (t (ct-unqual ty)))))

(defun str-bytes (t0 t1)
  "the bytes of the string literal in the tokens T0 to T1 (in region T), each escape done, with no final 0,
   after the scratch's -> 1, or 0 for a prefix other than u8 or an escape not known here (parse.c's
   cf_str_bytes)"
  (declare (type (unsigned-byte 32) t0 t1))
  (loop for i from t0 to t1
        do (let* ((len (tk len i)) (s 0) (e len))
             (declare (type (unsigned-byte 32) len s e))
             (when (and (> len 2) (= (tb i 0) 117) (= (tb i 1) 56)) (setq s 2))
             (unless (and (>= len 2) (= (tb i s) 34) (= (tb i (- e 1)) 34)) (return-from str-bytes 0))
             (setq s (+ s 1) e (- e 1))
             (loop while (< s e)
                   do (let ((v (tb i s)))
                        (declare (type (unsigned-byte 32) v))
                        (setq s (+ s 1))
                        (if (/= v 92)
                            (scr-byte v)
                            (progn
                              (when (= s e) (return-from str-bytes 0))
                              (setq v (tb i s) s (+ s 1))
                              (case v
                                (110 (setq v 10)) (116 (setq v 9)) (114 (setq v 13)) (97 (setq v 7)) (98 (setq v 8))
                                (102 (setq v 12)) (118 (setq v 11)) ((101 69) (setq v 27))
                                ((92 39 34 63))
                                ((48 49 50 51 52 53 54 55)
                                 (setq v (- v 48))
                                 (let ((k 1))
                                   (declare (type (unsigned-byte 32) k))
                                   (loop while (and (< k 3) (< s e) (>= (tb i s) 48) (<= (tb i s) 55))
                                         do (setq v (+ (* v 8) (- (tb i s) 48)) s (+ s 1) k (+ k 1)))))
                                (120
                                 (when (or (= s e) (not (c-xdigit-p (tb i s)))) (return-from str-bytes 0))
                                 (setq v 0)
                                 (loop while (and (< s e) (c-xdigit-p (tb i s)))
                                       do (setq v (logand (+ (* v 16) (digit-value (tb i s))) #xFFFFFFFF) s (+ s 1))))
                                (t (return-from str-bytes 0)))
                              (scr-byte (logand v 255))))))))
  1)

(defun scr-le-unit (cp elem-bytes)
  "emit Unicode code point CP into scratch as 2-byte UTF-16LE (with surrogate pair if > #xFFFF) or 4-byte UTF-32LE"
  (declare (type (unsigned-byte 32) cp elem-bytes))
  (cond
    ((= elem-bytes 2)
     (if (> cp #xFFFF)
         (let* ((u (- cp #x10000))
                (hi (+ #xD800 (ash u -10)))
                (lo (+ #xDC00 (logand u #x3FF))))
           (declare (type (unsigned-byte 32) u hi lo))
           (scr-byte (logand hi 255)) (scr-byte (logand (ash hi -8) 255))
           (scr-byte (logand lo 255)) (scr-byte (logand (ash lo -8) 255)))
         (progn
           (scr-byte (logand cp 255)) (scr-byte (logand (ash cp -8) 255)))))
    (t
     (scr-byte (logand cp 255))
     (scr-byte (logand (ash cp -8) 255))
     (scr-byte (logand (ash cp -16) 255))
     (scr-byte (logand (ash cp -24) 255)))))

(defun wide-str-bytes (t0 t1 elem-bytes)
  "the little-endian code-unit bytes of a wide/UTF-16/UTF-32 string literal in tokens T0..T1 (region T),
   with no final NUL, after the scratch's -> 1, or 0 on an unknown escape"
  (declare (type (unsigned-byte 32) t0 t1 elem-bytes))
  (loop for i from t0 to t1
        do (let* ((len (tk len i)) (s 0) (e len))
             (declare (type (unsigned-byte 32) len s e))
             (loop while (and (< s e) (/= (tb i s) 34)) do (setq s (+ s 1)))
             (unless (and (< (+ s 1) e) (= (tb i s) 34) (= (tb i (- e 1)) 34))
               (return-from wide-str-bytes 0))
             (setq s (+ s 1) e (- e 1))
             (loop while (< s e)
                   do (let ((v (tb i s)))
                        (declare (type (unsigned-byte 32) v))
                        (setq s (+ s 1))
                        (cond
                          ((/= v 92)
                           ;; decode UTF-8 multi-byte sequence into code point
                           (cond
                             ((and (>= v #xC2) (<= v #xDF) (< s e))
                              (let ((b1 (tb i s)))
                                (declare (type (unsigned-byte 32) b1))
                                (setq v (logior (ash (logand v #x1F) 6) (logand b1 #x3F)) s (+ s 1))))
                             ((and (>= v #xE0) (<= v #xEF) (< (+ s 1) e))
                              (let ((b1 (tb i s)) (b2 (tb i (+ s 1))))
                                (declare (type (unsigned-byte 32) b1 b2))
                                (setq v (logior (ash (logand v #x0F) 12) (ash (logand b1 #x3F) 6) (logand b2 #x3F))
                                      s (+ s 2))))
                             ((and (>= v #xF0) (<= v #xF4) (< (+ s 2) e))
                              (let ((b1 (tb i s)) (b2 (tb i (+ s 1))) (b3 (tb i (+ s 2))))
                                (declare (type (unsigned-byte 32) b1 b2 b3))
                                (setq v (logior (ash (logand v #x07) 18) (ash (logand b1 #x3F) 12)
                                                (ash (logand b2 #x3F) 6) (logand b3 #x3F))
                                      s (+ s 3)))))
                           (scr-le-unit v elem-bytes))
                          (t
                           (when (= s e) (return-from wide-str-bytes 0))
                           (setq v (tb i s) s (+ s 1))
                           (case v
                             (110 (setq v 10)) (116 (setq v 9)) (114 (setq v 13)) (97 (setq v 7)) (98 (setq v 8))
                             (102 (setq v 12)) (118 (setq v 11)) ((101 69) (setq v 27))
                             ((92 39 34 63))
                             ((48 49 50 51 52 53 54 55)
                              (setq v (- v 48))
                              (let ((k 1))
                                (declare (type (unsigned-byte 32) k))
                                (loop while (and (< k 3) (< s e) (>= (tb i s) 48) (<= (tb i s) 55))
                                      do (setq v (+ (* v 8) (- (tb i s) 48)) s (+ s 1) k (+ k 1)))))
                             (120
                              (when (or (= s e) (not (c-xdigit-p (tb i s)))) (return-from wide-str-bytes 0))
                              (setq v 0)
                              (let ((mask (if (= elem-bytes 2) #xFFFF #xFFFFFFFF)))
                                (declare (type (unsigned-byte 32) mask))
                                (loop while (and (< s e) (c-xdigit-p (tb i s)))
                                      do (setq v (logand (+ (* v 16) (digit-value (tb i s))) mask) s (+ s 1)))))
                             ((117 85)
                              (let ((nd (if (= v 117) 4 8)))
                                (declare (type (unsigned-byte 32) nd))
                                (when (> (+ s nd) e) (return-from wide-str-bytes 0))
                                (setq v 0)
                                (dotimes (k nd)
                                  (unless (c-xdigit-p (tb i s)) (return-from wide-str-bytes 0))
                                  (setq v (+ (* v 16) (digit-value (tb i s))) s (+ s 1)))))
                             (t (return-from wide-str-bytes 0)))
                           (scr-le-unit v elem-bytes)))))))
  1)

(defun is-u8 (t0)
  "a u8 prefix (a character constant of type char8_t, as C23 has it)"
  (declare (type (unsigned-byte 32) t0))
  (let ((g (+ (ps tb0) t0)))
    (declare (type (unsigned-byte 32) g))
    (and (> (tk len g) 3) (= (tb g 0) 117) (= (tb g 1) 56))))

(defun char-prefix (t0)
  "prefix of char/string literal T0: 0 plain, 1 u8, 2 L, 3 u, 4 U"
  (declare (type (unsigned-byte 32) t0))
  (let* ((g (+ (ps tb0) t0)) (l (tk len g)) (c0 (if (> l 0) (tb g 0) 0)) (c1 (if (> l 1) (tb g 1) 0)))
    (declare (type (unsigned-byte 32) g l c0 c1))
    (cond ((and (> l 3) (= c0 117) (= c1 56)) 1)
          ((and (> l 2) (= c0 76) (or (= c1 39) (= c1 34))) 2)
          ((and (> l 2) (= c0 117) (or (= c1 39) (= c1 34))) 3)
          ((and (> l 2) (= c0 85) (or (= c1 39) (= c1 34))) 4)
          (t 0))))

(defun s8 (v) (declare (type (unsigned-byte 32) v)) (let ((b (logand v 255))) (if (>= b 128) (- b 256) b)))

(defun char-value (t0 wide-p)
  "a character constant's value (parse.c's char_value); WIDE-P 1 decodes UTF-8 and \\u/\\U without 8-bit sign-extension"
  (declare (type (unsigned-byte 32) t0 wide-p))
  (let* ((g (+ (ps tb0) t0)) (e (tk len g)) (s 0))
    (declare (type (unsigned-byte 32) g e s))
    (macrolet ((at (j) `(if (< ,j e) (tb g ,j) 0)))
      (loop while (and (< s e) (/= (tb g s) 39)) do (setq s (+ s 1)))
      (setq s (+ s 1))
      (if (/= (at s) 92)
          (let ((b0 (at s)))
            (declare (type (unsigned-byte 32) b0))
            (cond
              ((= wide-p 0) (s8 b0))
              ((and (>= b0 #xC2) (<= b0 #xDF) (< (+ s 1) e))
               (logior (ash (logand b0 #x1F) 6) (logand (at (+ s 1)) #x3F)))
              ((and (>= b0 #xE0) (<= b0 #xEF) (< (+ s 2) e))
               (logior (ash (logand b0 #x0F) 12) (ash (logand (at (+ s 1)) #x3F) 6)
                       (logand (at (+ s 2)) #x3F)))
              ((and (>= b0 #xF0) (<= b0 #xF4) (< (+ s 3) e))
               (logior (ash (logand b0 #x07) 18) (ash (logand (at (+ s 1)) #x3F) 12)
                       (ash (logand (at (+ s 2)) #x3F) 6) (logand (at (+ s 3)) #x3F)))
              (t b0)))
          (progn
            (setq s (+ s 1))
            (let ((c (at s)))
              (declare (type (unsigned-byte 32) c))
              (case c
                (110 10) (116 9) (114 13) (97 7) (98 8) (102 12) (118 11) ((101 69) 27)
                ((48 49 50 51 52 53 54 55)
                 (let ((v 0) (k 0))
                   (declare (type (unsigned-byte 32) v k))
                   (loop while (and (< k 3) (>= (at s) 48) (<= (at s) 55))
                         do (setq v (+ (* v 8) (- (at s) 48)) s (+ s 1) k (+ k 1)))
                   (if (= wide-p 1) v (s8 v))))
                (120
                 (let ((v 0) (mask (if (= wide-p 1) #xFFFFFFFF 255)))
                   (declare (type (unsigned-byte 32) v mask))
                   (setq s (+ s 1))
                   (loop while (c-xdigit-p (at s)) do (setq v (logand (+ (* v 16) (digit-value (at s))) mask) s (+ s 1)))
                   (if (= wide-p 1) v (s8 v))))
                ((117 85)
                 (let ((nd (if (= c 117) 4 8)) (v 0))
                   (declare (type (unsigned-byte 32) nd v))
                   (setq s (+ s 1))
                   (dotimes (k nd)
                     (when (c-xdigit-p (at s))
                       (setq v (+ (* v 16) (digit-value (at s))) s (+ s 1))))
                   (if (= wide-p 1) v (s8 v))))
                (t c))))))))

(defun mk-cast-node (e ty t0)
  "an implicit cast of E to TY"
  (declare (type (unsigned-byte 32) e ty t0))
  (when (and (= *fold-casts* 1) (= (ca kind e) +ca-num+)
             (ct-is-int (ca ty e)) (ct-is-int ty) (/= (ct kind ty) +ct-bool+))
    (let ((sc (ct-scalar ty)))
      (declare (type (unsigned-byte 32) sc))
      (when (/= sc 0)
        (let* ((v (ca iv e)) (nv (int-norm sc v))
               (ss (ct-is-signed (ca ty e))) (ds (ct-is-signed ty)))
          (declare (type (signed-byte 64) v nv))
          (when (and (= nv v) (or (eq ss ds) (>= v 0)))
            (ca-invalidate-cst e)
            (setf (ca ty e) ty (ca iv e) nv)
            (return-from mk-cast-node e))))))
  (let ((n (node +ca-cast+ t0)))
    (declare (type (unsigned-byte 32) n))
    (setf (ca a n) e (ca ty n) ty (ca t0 n) t0 (ca t1 n) (ca t1 e) (ca iv n) 1)
    n))

(defun int-node (v t0)
  "a node of the int constant V, from token T0"
  (declare (type (unsigned-byte 32) v t0))
  (let ((n (node +ca-num+ t0)))
    (declare (type (unsigned-byte 32) n))
    (setf (ca iv n) v (ca ty n) (ct-basic +ct-int+))
    n))

(defun builtin-constant-p (e t0)
  "GCC's __builtin_constant_p(E): 1 where E is an integer constant expression or a string literal, and else 0,
   which GCC allows of any expression [GCC16]. E is not evaluated."
  (declare (type (unsigned-byte 32) e t0))
  (int-node (if (or (= (const-int e) 1) (= (ca kind e) +ca-str+)) 1 0) t0))

(defun need-choice (e)
  "the first operand of __builtin_choose_expr: 1 where it is not 0"
  (declare (type (unsigned-byte 32) e))
  (cond ((= (const-int e) 1) (if (/= *cv* 0) 1 0))
        (t (perr "__builtin_choose_expr needs an integer constant") 0)))

(defun type-compatible (a0 b0)
  "1 where the types A0 and B0, their own qualifiers apart, are compatible (C23 6.2.7)"
  (declare (type (unsigned-byte 32) a0 b0))
  (let ((a (ct uq a0)) (b (ct uq b0)))
    (declare (type (unsigned-byte 32) a b))
    (let ((ka (ct kind a)) (kb (ct kind b)))
      (declare (type (unsigned-byte 32) ka kb))
      (cond
        ((= a b) 1)
        ;; an enumerated type's underlying integer type is not kept, so it cannot be answered
        ((or (and (= ka +ct-enum+) (/= kb +ct-enum+) (ct-is-int b))
             (and (= kb +ct-enum+) (/= ka +ct-enum+) (ct-is-int a)))
         (perr "__builtin_types_compatible_p of an enumerated type and an integer type is not taken") 0)
        ((/= ka kb) 0)
        ((and (= ka +ct-func+) (or (= (ct variadic a) 2) (= (ct variadic b) 2)))
         (perr "__builtin_types_compatible_p of a function type without a prototype is not taken") 0)
        ((= ka +ct-ptr+)
         (if (= (ct qual (ct base a)) (ct qual (ct base b))) (type-compatible (ct base a) (ct base b)) 0))
        ((= ka +ct-array+)
         (if (or (< (ct count a) 0) (< (ct count b) 0) (= (ct count a) (ct count b)))
             (type-compatible (ct base a) (ct base b))
             0))
        ((= ka +ct-func+)
         (let ((ok (if (and (= (ct nf a) (ct nf b)) (= (ct variadic a) (ct variadic b)))
                       (type-compatible (ct base a) (ct base b))
                       0)))
           (declare (type (unsigned-byte 32) ok))
           (dotimes (i (ct nf a))
             (when (= ok 1) (setq ok (type-compatible (ct fty (+ (ct fst a) i)) (ct fty (+ (ct fst b) i))))))
           ok))
        (t 0)))))

(defun builtin-compatible-p (a b t0)
  (declare (type (unsigned-byte 32) a b t0))
  (int-node (type-compatible a b) t0))

(defun char-literal (t0)
  "the node of the character constant at token T0"
  (declare (type (unsigned-byte 32) t0))
  (let ((n (node +ca-charlit+ t0)) (cp (char-prefix t0)))
    (declare (type (unsigned-byte 32) n cp))
    (setf (ca iv n) (char-value t0 (if (>= cp 2) 1 0)))
    (cond
      ((= cp 1)
       (unit-c23-now) (setf (ca iv n) (logand (ca iv n) 255) (ca ty n) (ct-basic +ct-uchar+)))
      ((= cp 2)
       (cond ((= (tg-size-wchar (ct tg)) 2)
              (setf (ca iv n) (logand (ca iv n) #xFFFF) (ca ty n) (ct-basic +ct-ushort+)))
             ((tg-wchar-unsigned-p (ct tg))
              (setf (ca iv n) (logand (ca iv n) #xFFFFFFFF) (ca ty n) (ct-basic +ct-uint+)))
             (t (setf (ca ty n) (ct-basic +ct-int+)))))
      ((= cp 3)
       (setf (ca iv n) (logand (ca iv n) #xFFFF) (ca ty n) (ct-basic +ct-ushort+)))
      ((= cp 4)
       (setf (ca iv n) (logand (ca iv n) #xFFFFFFFF) (ca ty n) (ct-basic +ct-uint+)))
      (t (setf (ca ty n) (ct-basic +ct-int+))))
    n))

(defun str-literal (t0 len0 cp)
  "the node of the string literal in the tokens from T0 to the one before PS.i, of at most LEN0 bytes and
   prefix CP"
  (declare (type (unsigned-byte 32) t0 cp) (type (signed-byte 64) len0))
  (let ((len len0) (n (node +ca-str+ t0)))
    (declare (type (signed-byte 64) len) (type (unsigned-byte 32) n))
    ;; the exact length where the bytes are known
    (let* ((elem (cond ((= cp 2) (ct-basic (cond ((= (tg-size-wchar (ct tg)) 2) +ct-ushort+)
                                                 ((tg-wchar-unsigned-p (ct tg)) +ct-uint+)
                                                 (t +ct-int+))))
                       ((= cp 3) (ct-basic +ct-ushort+))
                       ((= cp 4) (ct-basic +ct-uint+))
                       (t (ct-basic +ct-char+))))
           (esz (ct size elem))
           (sc (tx nscr)))
      (declare (type (unsigned-byte 32) elem esz sc))
      (if (= esz 1)
          (when (= (str-bytes (+ (ps tb0) t0) (+ (ps tb0) (ps i) -1)) 1)
            (setq len (- (tx nscr) sc)))
          (when (= (wide-str-bytes (+ (ps tb0) t0) (+ (ps tb0) (ps i) -1) esz) 1)
            (setq len (floor (- (tx nscr) sc) esz))))
      (setf (tx nscr) sc)
      (setf (ca ty n) (ct-array elem (+ len 1))))
    n))

(defun name-primary ()
  "the primary expression that a name starts at token PS.i, or the error for any other token"
  (let ((t0 (ps i)) (n 0) (s 0))
    (declare (type (unsigned-byte 32) t0 n s))
    (cond
      ((= (tkk t0) +ck-id+)
       (setf (ps i) (+ (ps i) 1))
       (setq s (sc-find (tks t0) 0))
       (cond
         ((and (= s 0) (= *gnu89* 0) (or (is-at t0 "true") (is-at t0 "false") (is-at t0 "nullptr")))
          ;; C23's constants, where no declaration or macro of theirs stands
          (unit-c23-now)
          (setq n (node +ca-num+ t0))
          (setf (ca iv n) (if (is-at t0 "true") 1 0)
                (ca ty n) (if (is-at t0 "nullptr") (ct-ptr (ct-basic +ct-void+)) (ct-basic +ct-bool+)))
          n)
         ((and (= s 0) (= *implicit* 1) (is "("))
          (setq s (implicit-function (tks t0))
                n (node +ca-id+ t0))
          (setf (ca iv n) s (ca ty n) (sy ty s))
          n)
         ((= s 0)
          (when (is "(")
            (perr "'" (:tx t0) "' is not declared (C99 has no implicit declarations; #include its header)"))
          (perr "'" (:tx t0) "' is not declared")
          0)
         ((= (sy kind s) +cs-typedef+) (perr "unexpected type name '" (:tx t0) "'") 0)
         ((= (sy kind s) +cs-enumc+)
          (setq n (node +ca-num+ t0))
          (setf (ca iv n) (sy val s) (ca ty n) (if (ct-is-int (sy ty s)) (ct-unqual (sy ty s)) (ct-basic +ct-int+)))
          n)
         (t (setq n (node +ca-id+ t0))
            (setf (ca iv n) s (ca ty n) (sy ty s))
            n)))
      (t (perr "expected an expression before '" (:tok-or-end t0) "'") 0))))

(defvar *fty* 0 "the type find-field found")
(declaim (type (unsigned-byte 32) *fty*))

(defun find-field (st name)
  "the field NAME of the struct or union ST: its index, its type in *fty*"
  (declare (type (unsigned-byte 32) st name))
  (let ((s (ct-unqual st)))
    (declare (type (unsigned-byte 32) s))
    (when (and (/= (ct kind s) +ct-struct+) (/= (ct kind s) +ct-union+)) (perr "member access on a non-struct"))
    (when (= (ct complete s) 0) (perr "member access on an incomplete type"))
    (setq *fty* 0)
    (when (ps-ok)
      (dotimes (k (ct nf s))
        (when (= (ct fname (+ (ct fst s) k)) name)
          (setq *fty* (ct fty (+ (ct fst s) k)))
          (when (/= (ct qual st) 0) (setq *fty* (ct-qualified *fty* (logand (ct qual st) (lognot +cq-restrict+)))))
          (return-from find-field (+ (ct fst s) k))))
      ;; anonymous members are not looked into
      (perr "no member named '" (:name name) "'"))
    0))

(defun generic-type (m ty)
  "the type of the call M, declared TY: GCC's atomics that give a value of the type their first argument
   points to (__atomic_load_n, exchange_n, fetch_add, add_fetch ...) give that type, unqualified"
  (declare (type (unsigned-byte 32) m ty))
  (let ((callee (ca a m)))
    (declare (type (unsigned-byte 32) callee))
    (if (or (/= (ca kind callee) +ca-id+) (= (ca c m) 0) (/= (sy kind (ca iv callee)) +cs-func+))
        ty
        (let* ((id (sy name (ca iv callee))) (n (name-len id)) (hit 0))
          (declare (type (unsigned-byte 32) id n) (type (unsigned-byte 8) hit))
          (macrolet ((from-is (from text)
                       `(and (= n (+ ,from ,(length text)))
                             ,@(loop for c across text for k from 0 collect `(= (name-byte id (+ ,from ,k)) ,(char-code c)))))
                     (starts (text) `(and (>= n ,(length text))
                                          ,@(loop for c across text for k from 0 collect `(= (name-byte id ,k) ,(char-code c))))))
            (when (starts "__atomic_")
              (macrolet ((ops () `(or ,@(loop for o in '("add" "sub" "and" "or" "xor" "nand")
                                              collect `(and (starts "__atomic_fetch_") (from-is 15 ,o))
                                              collect `(and (starts ,(format nil "__atomic_~A" o))
                                                            (from-is ,(+ 9 (length o)) "_fetch"))))))
                (when (or (ops) (from-is 9 "load_n") (from-is 9 "exchange_n")) (setq hit 1))))
            (when (starts "__sync_")
              (macrolet ((sops () `(or ,@(loop for o in '("add" "sub" "and" "or" "xor" "nand")
                                               collect `(and (starts "__sync_fetch_and_") (from-is 17 ,o))
                                               collect `(and (starts ,(format nil "__sync_~A" o))
                                                             (from-is ,(+ 7 (length o)) "_and_fetch"))))))
                (when (or (sops) (from-is 7 "val_compare_and_swap") (from-is 7 "lock_test_and_set")) (setq hit 1)))))
          (if (= hit 0)
              ty
              (let ((p (rty (ca lst (ca b m)))))
                (declare (type (unsigned-byte 32) p))
                (if (= (ct kind p) +ct-ptr+) (ct-unqual (ct base p)) ty)))))))

(defun node-index (n0 i0 t0)
  "N0 \"[\" I0 \"]\", from token T0"
  (declare (type (unsigned-byte 32) n0 i0 t0))
  (let ((n n0) (i i0) (m (node +ca-index+ t0)) (bt (rty n0)) (it (rty i0)))
    (declare (type (unsigned-byte 32) n i m bt it))
    (when (and (/= (ct kind bt) +ct-ptr+) (= (ct kind it) +ct-ptr+))
      (rotatef n i)
      (setq bt it))
    (when (/= (ct kind bt) +ct-ptr+) (perr "subscript of a non-pointer"))
    (setf (ca a m) n (ca b m) i (ca ty m) (ct base bt))
    m))

(defun call-arg (ft k a0)
  "argument K of a call of type FT: converted, onto the list being made"
  (declare (type (unsigned-byte 32) ft k a0))
  (let ((a a0))
    (declare (type (unsigned-byte 32) a))
    (if (< k (ct nf ft))
        (let ((pt (ct fty (+ (ct fst ft) k))))
          (declare (type (unsigned-byte 32) pt))
          (when (and (ct-is-arith pt) (/= (ct-unqual pt) (rty a)))
            (setq a (mk-cast-node a (ct-unqual pt) (ca t0 a)))))
        (when (ct-is-arith (rty a))
          ;; default argument promotions
          (let ((pt (if (= (ct kind (rty a)) +ct-float+) (ct-basic +ct-double+) (ct-promote (rty a)))))
            (declare (type (unsigned-byte 32) pt))
            (when (/= pt (rty a)) (setq a (mk-cast-node a pt (ca t0 a)))))))
    (lpush a)))

(defun node-call (n mk ft k t0)
  "the call of N, of type FT, with the K arguments listed from MK"
  (declare (type (unsigned-byte 32) n mk ft k t0))
  (when (and (/= (ct variadic ft) 2)   ; no prototype: the count is not checked
             (or (< k (ct nf ft)) (and (> k (ct nf ft)) (= (ct variadic ft) 0) (> (ct nf ft) 0))))
    (perr "wrong number of arguments (" (:udec k) ", expected " (:udec (ct nf ft)) ")"))
  (let ((m (node +ca-call+ t0)))
    (declare (type (unsigned-byte 32) m))
    (setf (ca a m) n (ca b m) (lfinish mk) (ca c m) *lcount*)
    (setf (ca ty m) (generic-type m (ct base ft)))
    m))

(defun bf-type (ty w)
  "the type of the value of a bit-field of W bits declared TY, qualifiers kept: the integer promotions of its W
   bits, as GCC's (an unsigned type of less than int's width is int, and so is a signed one of at most it)"
  (declare (type (unsigned-byte 32) ty w))
  (let ((u (ct-unqual ty)) (iw (* 8 (tg-size-int (ct tg)))) (to 0))
    (declare (type (unsigned-byte 32) u iw to))
    (cond ((or (not (ct-is-int u)) (= (ct kind u) +ct-bool+) (> w iw)) (return-from bf-type ty))
          ((< w iw) (setq to +ct-int+))
          (t (setq to (if (ct-is-signed u) +ct-int+ +ct-uint+))))
    (if (= (ct qual ty) 0) (ct-basic to) (ct-qualified (ct-basic to) (ct qual ty)))))

(defun node-member (n t0)
  "N \".\" or \"->\" (the token before PS.i) and the member's name at PS.i"
  (declare (type (unsigned-byte 32) n t0))
  (let ((arrow (is-at (- (ps i) 1) "->")) (st 0) (f 0) (m 0))
    (declare (type (unsigned-byte 32) st f m))
    (when (/= (tkk (ps i)) +ck-id+) (perr "expected a member name"))
    (setq st (if arrow (rty n) (ca ty n)))
    (when arrow
      (when (/= (ct kind st) +ct-ptr+) (perr "-> on a non-pointer"))
      (setq st (ct base st)))
    (setq f (find-field st (tks (ps i))))
    (setf (ps i) (+ (ps i) 1))
    (setq m (node (if arrow +ca-arrow+ +ca-member+) t0))
    (setf (ca a m) n (ca iv m) f (ca ty m) *fty*)
    (when (and (ps-ok) (/= (ct fbits f) 0))
      (setf (ca ty m) (bf-type *fty* (ct fbits f))))
    m))

(defun node-postinc (n t0)
  "N \"++\" or \"--\", the token before PS.i"
  (declare (type (unsigned-byte 32) n t0))
  (let ((inc (is-at (- (ps i) 1) "++")) (m 0))
    (declare (type (unsigned-byte 32) m))
    (unless (is-lvalue n) (if inc (perr "++ needs an lvalue") (perr "-- needs an lvalue")))
    (setq m (node (if inc +ca-postinc+ +ca-postdec+) t0))
    (setf (ca a m) n (ca ty m) (rty n))
    m))

(defvar *bop* 0 "the operator binop-prec or assign-op found")
(declaim (type (unsigned-byte 32) *bop*))

(defun binop-prec (i)
  "token I's precedence as a binary operator, its operator in *bop*; -1 for none"
  (declare (type (unsigned-byte 32) i))
  (if (/= (tkk i) +ck-punct+)
      -1
      (let ((s (tks i)))
        (declare (type (unsigned-byte 32) s))
        (macrolet ((ops (&rest rows)
                     `(cond ,@(loop for (text op p) in rows
                                    collect `((name-is s ,text) (setq *bop* ,op) ,p))
                            (t -1))))
          (ops ("||" 1 1) ("&&" 2 2) ("|" 124 3) ("^" 94 4) ("&" 38 5) ("==" +co-eq+ 6) ("!=" +co-ne+ 6)
               ("<" 60 7) (">" 62 7) ("<=" +co-le+ 7) (">=" +co-ge+ 7) ("<<" +co-shl+ 8) (">>" +co-shr+ 8)
               ("+" 43 9) ("-" 45 9) ("*" 42 10) ("/" 47 10) ("%" 37 10))))))

(defun wide-bf-p (n)
  "whether N is an unsigned bit-field of more than 32 bits and fewer than 64: GCC's arithmetic on it wraps at its
   width, which its declared type does not say"
  (declare (type (unsigned-byte 32) n))
  (let ((k (ca kind n)))
    (declare (type (unsigned-byte 32) k))
    (and (or (= k +ca-member+) (= k +ca-arrow+))
         (let ((f (ldb (byte 32 0) (ca iv n))))
           (declare (type (unsigned-byte 32) f))
           (and (> (ct fbits f) 32) (< (ct fbits f) 64) (not (ct-is-signed (ct-unqual (ct fty f)))))))))

(defun wide-bf-check (op a b)
  "refuse the arithmetic A OP B (B 0: a unary one on A) that GCC cuts to a wide bit-field's width: one whose
   operands are that field's type or narrower"
  (declare (type (unsigned-byte 32) op a b))
  (when (and (ps-ok) (or (= op 43) (= op 45) (= op 42) (= op +co-shl+) (= op 126)))
    (let ((wa (wide-bf-p a)) (wb (and (/= b 0) (wide-bf-p b))))
      (when (or (and wa (or (= b 0) wb (= op +co-shl+) (< (ct-width (ct-promote (rty b))) 64)))
                (and wb (/= op +co-shl+) (< (ct-width (ct-promote (rty a))) 64)))
        (perr "arithmetic in the width of an unsigned bit-field above 32 bits is not taken: convert the field first")))))

(defun bin-type (op a b)
  "the type of A OP B; also for a compound assignment"
  (declare (type (unsigned-byte 32) op a b))
  (let* ((ta (rty a)) (tb (rty b)) (pa (= (ct kind ta) +ct-ptr+)) (pb (= (ct kind tb) +ct-ptr+)))
    (declare (type (unsigned-byte 32) ta tb))
    (cond
      ((and (= op 43) pa (ct-is-int tb)) (return-from bin-type ta))
      ((and (= op 43) pb (ct-is-int ta)) (return-from bin-type tb))
      ((and (= op 45) pa pb) (return-from bin-type (ct-basic +ct-long+)))
      ((and (= op 45) pa (ct-is-int tb)) (return-from bin-type ta))
      ((or (= op 60) (= op 62) (= op +co-le+) (= op +co-ge+) (= op +co-eq+) (= op +co-ne+))
       (when (and (not pa) (not pb) (or (not (ct-is-arith ta)) (not (ct-is-arith tb))))
         (perr "bad operands of a comparison"))
       (return-from bin-type (ct-basic +ct-int+)))
      ((or (= op +co-shl+) (= op +co-shr+))
       (when (or (not (ct-is-int ta)) (not (ct-is-int tb))) (perr "shift needs integer operands"))
       (return-from bin-type (ct-promote ta)))
      ((or (= op 37) (= op 38) (= op 124) (= op 94))
       (when (or (not (ct-is-int ta)) (not (ct-is-int tb))) (perr "'" (:chr op) "' needs integer operands"))
       (return-from bin-type (ct-usual ta tb))))
    (when (or (not (ct-is-arith ta)) (not (ct-is-arith tb))) (perr "bad operands of a binary operator"))
    (ct-usual ta tb)))

(defun assign-op (i)
  "is token I an assignment operator: its operator in *bop*"
  (declare (type (unsigned-byte 32) i))
  (and (= (tkk i) +ck-punct+)
       (let ((s (tks i)))
         (declare (type (unsigned-byte 32) s))
         (macrolet ((ops (&rest rows)
                      `(cond ,@(loop for (text op) in rows collect `((name-is s ,text) (setq *bop* ,op) t))
                             (t nil))))
           (ops ("=" 61) ("+=" 43) ("-=" 45) ("*=" 42) ("/=" 47) ("%=" 37) ("&=" 38) ("|=" 124) ("^=" 94)
                ("<<=" +co-shl+) (">>=" +co-shr+))))))

(defun binop-or-assign (i)
  "token I's operator in *bop*, a binary one or an assignment's"
  (declare (type (unsigned-byte 32) i))
  (unless (assign-op i) (binop-prec i)))
