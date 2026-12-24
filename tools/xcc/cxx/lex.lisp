;;;; lex.lisp - preprocessing tokens of xcc's preprocessor to the C++ grammar's tokens [N4950] 5
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; There is one preprocessor: xcc's (pp.lisp), with (PP CXX) set for C++'s preprocessing tokens. This
;;;; file gives each token of the unit its grammar kind. `>>`, `>=` and `>>=` become single `>` and `=`
;;;; tokens with the joint mark, so that `>>` closes two template argument lists ([temp.names]) and the
;;;; grammar joins them elsewhere. Brackets are matched here: predicates jump over a group in one step.

(in-package :xcc.cxx)

;;; ---- the token kinds ----------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; (name spelling...): the keywords of [lex.key], the alternative tokens with their operators
  ;; ([lex.digraph]), and GNU's spellings [GCC16]
  (defparameter *words*
    '((alignas "alignas") (alignof "alignof" "__alignof__" "__alignof" "_Alignof")
      (asm "asm" "__asm__" "__asm") (auto "auto" "__auto_type") (bool "bool" "_Bool") (break "break")
      (case "case") (catch "catch") (char "char") (char8 "char8_t") (char16 "char16_t") (char32 "char32_t")
      (class "class") (concept "concept") (const "const" "__const" "__const__") (consteval "consteval")
      (constexpr "constexpr") (constinit "constinit" "__constinit") (const-cast "const_cast")
      (continue "continue") (co-await "co_await") (co-return "co_return") (co-yield "co_yield")
      (decltype "decltype" "__decltype") (default "default") (delete "delete") (do "do") (double "double")
      (dynamic-cast "dynamic_cast") (else "else") (enum "enum") (explicit "explicit") (export "export")
      (extern "extern") (false "false") (float "float") (for "for") (friend "friend") (goto "goto")
      (if "if") (inline "inline" "__inline" "__inline__") (int "int") (long "long") (mutable "mutable")
      (namespace "namespace") (new "new") (noexcept "noexcept") (nullptr "nullptr" "__null")
      (operator "operator") (private "private") (protected "protected") (public "public")
      (register "register") (reinterpret-cast "reinterpret_cast") (requires "requires") (return "return")
      (short "short") (signed "signed" "__signed" "__signed__") (sizeof "sizeof") (static "static")
      (static-assert "static_assert" "_Static_assert") (static-cast "static_cast") (struct "struct")
      (switch "switch") (template "template") (this "this") (thread-local "thread_local" "__thread")
      (throw "throw") (true "true") (try "try") (typedef "typedef") (typeid "typeid") (typename "typename")
      (union "union") (unsigned "unsigned") (using "using") (virtual "virtual") (void "void")
      (volatile "volatile" "__volatile" "__volatile__") (wchar "wchar_t") (while "while")
      ;; GNU
      (attribute "__attribute__" "__attribute") (extension "__extension__") (typeof "__typeof__" "__typeof" "typeof")
      (restrict "__restrict" "__restrict__") (int128 "__int128") (complex "__complex__" "_Complex" "__complex")
      (real "__real__" "__real") (imag "__imag__" "__imag") (label "__label__")
      (va-arg "__builtin_va_arg") (offsetof "__builtin_offsetof") (bit-cast "__builtin_bit_cast")
      (convertvector "__builtin_convertvector")
      (ampamp "&&" "and") (andeq "&=" "and_eq") (amp "&" "bitand") (pipe "|" "bitor") (tilde "~" "compl")
      (bang "!" "not") (ne "!=" "not_eq") (pipepipe "||" "or") (oreq "|=" "or_eq") (caret "^" "xor")
      (xoreq "^=" "xor_eq")
      ;; punctuators; >> >= >>= are split below
      (lbrace "{") (rbrace "}") (lbracket "[") (rbracket "]") (lparen "(") (rparen ")") (semi ";")
      (colon ":") (coloncolon "::") (ellipsis "...") (dot ".") (dotstar ".*") (arrow "->")
      (arrowstar "->*") (question "?") (plus "+") (minus "-") (star "*") (slash "/") (percent "%")
      (eq "=") (lt "<") (gt ">") (shl "<<") (eqeq "==") (le "<=") (spaceship "<=>") (inc "++") (dec "--")
      (comma ",")))
  ;; the classes: every other token is an identifier, a literal or nothing that the grammar takes.
  ;; ASSIGNOP the compound assignments; BFLOAT GNU's further floating types; TRAIT the type traits that
  ;; take types, XFORM those that give one [GCC16 "Traits"]
  (defparameter *classes* '(eof ident number charlit string assignop bfloat trait xform other))
  (defparameter *assignops* '("+=" "-=" "*=" "/=" "%=" "<<="))
  (defparameter *bfloats*
    '("__float80" "__float128" "__ibm128" "__fp16" "__bf16" "_Float16" "_Float32" "_Float64" "_Float128"
      "_Float32x" "_Float64x" "_Decimal32" "_Decimal64" "_Decimal128" "__builtin_va_list"))
  (defparameter *traits*
    '("__is_abstract" "__is_aggregate" "__is_array" "__is_assignable" "__is_base_of" "__is_bounded_array"
      "__is_class" "__is_compound" "__is_const" "__is_constructible" "__is_convertible" "__is_empty"
      "__is_enum" "__is_final" "__is_floating_point" "__is_function" "__is_fundamental" "__is_integral"
      "__is_layout_compatible" "__is_literal_type" "__is_lvalue_reference" "__is_member_function_pointer"
      "__is_member_object_pointer" "__is_member_pointer" "__is_nothrow_assignable"
      "__is_nothrow_constructible" "__is_nothrow_convertible" "__is_object" "__is_pod" "__is_pointer"
      "__is_pointer_interconvertible_base_of" "__is_polymorphic" "__is_reference" "__is_rvalue_reference"
      "__is_same" "__is_same_as" "__is_scalar" "__is_scoped_enum" "__is_standard_layout" "__is_trivial"
      "__is_trivially_assignable" "__is_trivially_constructible" "__is_trivially_copyable"
      "__is_unbounded_array" "__is_union" "__is_void" "__is_volatile" "__is_trivially_relocatable"
      "__has_nothrow_assign" "__has_nothrow_constructor" "__has_nothrow_copy" "__has_trivial_assign"
      "__has_trivial_constructor" "__has_trivial_copy" "__has_trivial_destructor"
      "__has_unique_object_representations" "__has_virtual_destructor" "__reference_constructs_from_temporary"
      "__reference_converts_from_temporary" "__array_rank" "__array_extent"
      "__is_destructible" "__is_nothrow_destructible" "__is_trivially_destructible"
      "__builtin_is_implicit_lifetime" "__builtin_is_structural" "__builtin_is_virtual_base_of"
      "__builtin_structured_binding_size" "__is_deducible" "__is_invocable" "__is_nothrow_invocable" "__builtin_type_order"))
  (defparameter *xforms*
    '("__underlying_type" "__remove_cv" "__remove_reference" "__remove_cvref" "__decay"
      "__add_lvalue_reference" "__add_rvalue_reference" "__add_pointer" "__remove_pointer" "__remove_extent"
      "__remove_all_extents" "__remove_const" "__remove_volatile" "__remove_restrict" "__make_signed"
      "__make_unsigned" "__type_pack_element" "__add_const" "__add_volatile" "__add_cv"))
  (defun kname (x) (intern (format nil "+K-~A+" (string-upcase (string x))) :xcc.cxx)))

(macrolet ((kinds ()
             (let ((i -1))
               `(progn
                  ,@(loop for c in *classes* collect `(defconstant ,(kname c) ,(incf i)))
                  ,@(loop for w in *words* collect `(defconstant ,(kname (first w)) ,(incf i)))))))
  (kinds))

;;; ---- why the front end refuses ------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *whys*
    '((tokens-full "too many tokens") (tree-full "the tree is full") (names-full "the name table is full")
      (too-deep "the source nests too deeply")
      (bad-char "a character that starts no token") (literal-end "a literal has no end")
      (delims "the brackets do not match")
      (trials "too much trial parsing")
      (modules "modules and module declarations are not supported")
      (no-type "a declaration without a type")
      (fold "the operand of a fold expression needs parentheses"))))

(macrolet ((whys ()
             (let ((i 0))
               `(progn
                  ,@(loop for w in *whys*
                          collect `(defconstant ,(intern (format nil "+WHY-~A+" (first w)) :xcc.cxx) ,(incf i)))
                  (defun why-write (why)
                    (declare (type (unsigned-byte 32) why))
                    (case why
                      ,@(loop for w in *whys* for k from 1 collect `((,k) (host-write-string ,(second w))))
                      (t (host-write-string "?"))))))))
  (whys))

(defvar *why* 0 "0, or why the source is refused")
(defvar *why-tok* 0)
(declaim (type (unsigned-byte 32) *why* *why-tok*))

(defun refuse-tok (why tok)
  (declare (type (unsigned-byte 32) why tok))
  (when (= *why* 0) (setq *why* why *why-tok* tok)))

;;; ---- the tokens ---------------------------------------------------------------------------------

(defconstant +tok-cap+ (let ((s (build-setting "xcc-cxx-tokens"))) (if s (parse-integer s) 262144)))
(defconstant +joint+ 1 "the next token is the rest of this preprocessing token")

(defmacro defarray (name size)
  `(progn (declaim (type (simple-array (unsigned-byte 32) (,(eval size))) ,name))
          (defvar ,name (make-array ,size :element-type '(unsigned-byte 32) :initial-element 0))))

(defarray *tk-kind* +tok-cap+)
(defarray *tk-pp* +tok-cap+)          ; the preprocessor's token
(defarray *tk-flags* +tok-cap+)
(defarray *tk-match* +tok-cap+)       ; of ( [ { ) ] }: the other one
(defarray *open* 4096)
(defvar *ntk* 0)
(defvar *nopen* 0)
(declaim (type (unsigned-byte 32) *ntk* *nopen*))

;; by name: 0 not looked up yet, else the kind + 1
(defconstant +word-cap+ xcc::+names-cap+)
(defarray *word* +word-cap+)

(defmacro name-is (s text)
  (let ((v (gensym "S")))
    `(let ((,v ,s))
       (declare (type (unsigned-byte 32) ,v))
       (and (= (xcc::tx xcc::nm-len ,v) ,(length text))
            ,@(loop for c across text for k from 0 collect `(= (xcc::name-byte ,v ,k) ,(char-code c)))))))

(defmacro defwords (name table)
  "a function of a name's kind: one test of its length, then of its bytes"
  (let ((by-len nil))
    (dolist (e (symbol-value table))
      (destructuring-bind (text kind) e
        (let ((g (assoc (length text) by-len)))
          (if g (push (list text kind) (cdr g)) (push (list (length text) (list text kind)) by-len)))))
    `(defun ,name (s)
       (declare (type (unsigned-byte 32) s))
       (case (xcc::tx xcc::nm-len s)
         ,@(loop for (len . words) in by-len
                 collect `((,len) (cond ,@(loop for (text kind) in words
                                                collect `((name-is s ,text) ,(symbol-value kind)))
                                        (t +k-ident+))))
         (t +k-ident+)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *word-table*
    (append (loop for (k . texts) in *words* append (loop for s in texts collect (list s (kname k))))
            (loop for s in *assignops* collect (list s (kname 'assignop)))
            (loop for s in *bfloats* collect (list s (kname 'bfloat)))
            (loop for s in *traits* collect (list s (kname 'trait)))
            (loop for s in *xforms* collect (list s (kname 'xform)))
            '((">>" +k-shr+) (">=" +k-ge+) (">>=" +k-shreq+)))))

;; split away below, never a token's kind
(defconstant +k-shr+ 1000)
(defconstant +k-ge+ 1001)
(defconstant +k-shreq+ 1002)

(defwords word-lookup *word-table*)

(defun word-kind (s)
  (declare (type (unsigned-byte 32) s))
  (if (>= s +word-cap+)
      (word-lookup s)
      (let ((v (aref *word* s)))
        (declare (type (unsigned-byte 32) v))
        (if (/= v 0)
            (- v 1)
            (let ((k (word-lookup s)))
              (declare (type (unsigned-byte 32) k))
              (setf (aref *word* s) (+ k 1))
              k)))))

(defun push-tok (kind pp flags)
  (declare (type (unsigned-byte 32) kind pp flags))
  (if (>= *ntk* +tok-cap+)
      (refuse-tok +why-tokens-full+ (- *ntk* 1))
      (let ((i *ntk*))
        (declare (type (unsigned-byte 32) i))
        (setf (aref *tk-kind* i) kind (aref *tk-pp* i) pp (aref *tk-flags* i) flags (aref *tk-match* i) 0)
        (setq *ntk* (+ i 1))
        (cond ((or (= kind +k-lparen+) (= kind +k-lbracket+) (= kind +k-lbrace+))
               (if (>= *nopen* 4096)
                   (refuse-tok +why-too-deep+ i)
                   (progn (setf (aref *open* *nopen*) i) (setq *nopen* (+ *nopen* 1)))))
              ((or (= kind +k-rparen+) (= kind +k-rbracket+) (= kind +k-rbrace+))
               (if (= *nopen* 0)
                   (refuse-tok +why-delims+ i)
                   (let* ((o (aref *open* (- *nopen* 1))) (ok (aref *tk-kind* o)))
                     (declare (type (unsigned-byte 32) o ok))
                     (setq *nopen* (- *nopen* 1))
                     (if (or (and (= kind +k-rparen+) (= ok +k-lparen+))
                             (and (= kind +k-rbracket+) (= ok +k-lbracket+))
                             (and (= kind +k-rbrace+) (= ok +k-lbrace+)))
                         (setf (aref *tk-match* o) i (aref *tk-match* i) o)
                         (refuse-tok +why-delims+ i)))))))))

(defun literal-closed (i q)
  "does the string or character token I hold its closing quote Q (before a suffix, if one)"
  (declare (type (unsigned-byte 32) i q))
  (let ((n (xcc::tk xcc::len i)) (found 0) (quotes 0))
    (declare (type (unsigned-byte 32) n found quotes))
    (dotimes (k n) (when (= (xcc::tb i k) q) (setq quotes (+ quotes 1))))
    (when (>= quotes 2) (setq found 1))
    (= found 1)))

(defun skip-file-p (f)
  "is F the unit's file of xcc's built-in C declarations, which are not C++"
  (declare (type (unsigned-byte 32) f))
  (and (= (xcc::file-nlen f) 10) (= (xcc::file-nbyte f 0) 60) (= (xcc::file-nbyte f 1) 98)
       (= (xcc::file-nbyte f 2) 117) (= (xcc::file-nbyte f 8) 115)))

(defun lex-unit (ntok)
  "the grammar's tokens of the unit that CF-PREPROCESS has just made, of NTOK tokens"
  (declare (type (unsigned-byte 32) ntok))
  (setq *ntk* 0 *nopen* 0)
  (dotimes (i +word-cap+) (setf (aref *word* i) 0))
  ;; the built-ins' own declarations come first and are C's: they are left out. Later tokens of that
  ;; file are a built-in macro's expansion, and are the program's
  (let ((base (xcc::pp xcc::tbase)) (leading 1))
    (declare (type (unsigned-byte 32) base leading))
    (loop for n from 1 below (- ntok 1)
          while (= *why* 0)
          do (let* ((i (+ base n)) (pk (xcc::tk xcc::kind i)) (s (xcc::tk xcc::sym i)))
               (declare (type (unsigned-byte 32) i pk s))
               (unless (skip-file-p (xcc::tk xcc::file i)) (setq leading 0))
               (cond ((= leading 1) nil)
                     ((= pk xcc::+ck-num+) (push-tok +k-number+ i 0))
                     ((= pk xcc::+ck-str+)
                      (push-tok +k-string+ i 0)
                      (unless (literal-closed i 34) (refuse-tok +why-literal-end+ (- *ntk* 1))))
                     ((= pk xcc::+ck-char+)
                      (push-tok +k-charlit+ i 0)
                      (unless (literal-closed i 39) (refuse-tok +why-literal-end+ (- *ntk* 1))))
                     (t (let ((k (word-kind s)))
                          (declare (type (unsigned-byte 32) k))
                          (cond ((= k +k-shr+) (push-tok +k-gt+ i +joint+) (push-tok +k-gt+ i 0))
                                ((= k +k-ge+) (push-tok +k-gt+ i +joint+) (push-tok +k-eq+ i 0))
                                ((= k +k-shreq+) (push-tok +k-gt+ i +joint+) (push-tok +k-gt+ i +joint+)
                                 (push-tok +k-eq+ i 0))
                                ((and (= pk xcc::+ck-punct+) (= k +k-ident+))
                                 (push-tok +k-other+ i 0)
                                 (refuse-tok +why-bad-char+ (- *ntk* 1)))
                                (t (push-tok k i 0))))))))
    ;; a trait's name is an identifier where no ( follows it: a library may use it as its own
    (dotimes (i *ntk*)
      (when (and (or (= (aref *tk-kind* i) +k-trait+) (= (aref *tk-kind* i) +k-xform+))
                 (/= (aref *tk-kind* (+ i 1)) +k-lparen+))
        (setf (aref *tk-kind* i) +k-ident+)))
    (when (and (= *why* 0) (/= *nopen* 0)) (refuse-tok +why-delims+ (aref *open* (- *nopen* 1))))
    (push-tok +k-eof+ (+ base (- ntok 1)) 0)))
