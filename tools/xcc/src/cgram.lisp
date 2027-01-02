;;;; cgram.lisp - the C23 and GNU grammar of xcc in EBNF, with its predicates and actions
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The grammar is that of [C23] A.2 and of the GNU extensions xcc keeps, shaped for LL(1) with named
;;;; predicates (ebnf/README.md); DEFGRAMMAR makes each rule R the function CG-R. A predicate is a macro
;;;; named Q-..., an action one named A-...; each sees the variables that :locals gives its rule. A rule
;;;; gives what it made (a node or a type) in *v*, and reads what its caller hands down from the variables
;;;; below, which it copies on entry. After the first error every token reads as the end (parse.lisp).

(in-package :xcc)

(defvar *top* 0 "1: the next declaration is at file scope")
(defvar *n0* 0 "for postfix-tail: the expression before the operators, and its first token")
(defvar *pt0* 0)
(defvar *d-base* 0 "for declarator: the type from the specifiers, whether to keep the parameters' names,
  and whether a name may stand")
(defvar *d-want* 0)
(defvar *d-named* 0)
(defvar *sfx-base* 0 "for suffixes: the type under the suffixes")
(defvar *sfx-want* 0)
(defvar *pl-ret* 0 "for parameter-list: the result's type")
(defvar *kr* 0 "1 while the declaration's function declarator has an old-style identifier list")
(defvar *kr-fn* 0 "for kr-declarations: the function's type, whose parameters they declare")
(defvar *pl-want* 0)
(defvar *init-ty* 0 "for initializer: the type it initialises")
(defvar *skind* 0 "for struct-specifier: struct or union")
(defvar *st-ty* 0 "for struct-declaration: the struct or union whose members these are")
(declaim (type (unsigned-byte 32) *v* *top* *n0* *pt0* *d-base* *d-want* *d-named* *sfx-base* *sfx-want*
               *pl-ret* *pl-want* *init-ty* *skind* *st-ty* *kr* *kr-fn*))

;;; ---- the lexer's hooks ----------------------------------------------------------------------------------

(defun cg-la (d)
  (declare (type (unsigned-byte 32) d))
  (g-kind (+ (ps i) d)))

(defun cg-advance () (setf (ps i) (+ (ps i) 1)))

(defun cg-mismatch (id)
  "a token that the grammar does not take: a single literal is named; the other places have an open
   alternative that says what was wanted"
  (declare (type (unsigned-byte 32) id))
  (when (ps-ok)
    (if (= (cg-expected-count id) 1)
        (g-expected (cg-expected-at id 0))
        (perr "syntax error before '" (:tok-or-end (ps i)) "'"))))

;;; ---- helpers of the actions and predicates --------------------------------------------------------------

(defmacro defact (name &body body)
  `(defmacro ,name () '(progn ,@body)))

(defmacro defpred (name form)
  `(defmacro ,name () '(if ,form 1 0)))

(defun at-attr-spec (i)
  "token I starts an attribute of any form"
  (declare (type (unsigned-byte 32) i))
  (let ((g (g-kind i)))
    (declare (type (unsigned-byte 32) g))
    (or (= g +g-attribute+) (= g +g-declspec+) (= g +g-wincc+) (= g +g-vectorcall+) (at-attr i))))

(defun at-asm-qual (i)
  (declare (type (unsigned-byte 32) i))
  (or (is-at i "volatile") (is-at i "__volatile__") (is-at i "__volatile") (is-at i "inline") (is-at i "goto")))

(defun asm-hint-p (i)
  "is token I an asm's template that says nothing to do: the empty one, \"yield\" or \"pause\"?"
  (declare (type (unsigned-byte 32) i))
  (and (= (tkk i) +ck-str+)
       (or (= (tk len (+ (ps tb0) i)) 2)
           (tok-is (+ (ps tb0) i) "\"yield\"") (tok-is (+ (ps tb0) i) "\"pause\""))))

(defun asm-nop-p ()
  "an asm of such a template alone, no operands and no clobbers"
  (let ((i (ps i)))
    (declare (type (unsigned-byte 32) i))
    (and (is-at i "(") (asm-hint-p (+ i 1)) (is-at (+ i 2) ")") (is-at (+ i 3) ";"))))

(defun asm-barrier-p ()
  "an asm of such a template with no operands and a list of clobbers (: : : \"memory\"): it holds the compiler's own
   reads and writes of memory at their side of it, as __atomic_signal_fence does"
  (let ((i (ps i)) (colons 0))
    (declare (type (unsigned-byte 32) i colons))
    (unless (and (is-at i "(") (asm-hint-p (+ i 1))) (return-from asm-barrier-p nil))
    (setq i (+ i 2))
    (loop while (< colons 3)
          do (cond ((is-at i ":") (setq colons (+ colons 1)))
                   ((is-at i "::") (setq colons (+ colons 2)))
                   (t (return-from asm-barrier-p nil)))
             (setq i (+ i 1)))
    (loop while (and (= colons 3) (= (tkk i) +ck-str+))
          do (setq i (+ i 1))
             (when (and (is-at i ",") (= (tkk (+ i 1)) +ck-str+)) (setq i (+ i 1))))
    (and (= colons 3) (is-at i ")") (is-at (+ i 1) ";"))))

(defun asm-cpuid-p ()
  "an asm with template \"cpuid\" followed by ':' operands"
  (let ((i (ps i)))
    (declare (type (unsigned-byte 32) i))
    (and (is-at i "(") (= (tkk (+ i 1)) +ck-str+)
         (tok-is (+ (ps tb0) i 1) "\"cpuid\"")
         (is-at (+ i 2) ":"))))

(defun asm-cpuid-reg (tok out-p)
  "parse a GCC cpuid constraint token TOK (OUT-P 1 for output, 0 for input) -> 0..3 (a..d),
   4..7 for read-write (+a..+d) when OUT-P=1, or #xFFFFFFFF"
  (declare (type (unsigned-byte 32) tok out-p))
  ;; After a comma the grammar advances without testing the next token. Fill it before reading its bytes.
  (unless (= (tkk tok) +ck-str+) (return-from asm-cpuid-reg #xFFFFFFFF))
  (let* ((g (+ (ps tb0) tok)) (len (tk len g)) (p 1) (rw 0) (reg #xFFFFFFFF))
    (declare (type (unsigned-byte 32) g len p rw reg))
    (when (or (< len 3) (/= (tb g 0) 34) (/= (tb g (- len 1)) 34)) (return-from asm-cpuid-reg #xFFFFFFFF))
    (when (= out-p 1)
      (cond ((= (tb g p) 61) nil)
            ((= (tb g p) 43) (setq rw 4))
            (t (return-from asm-cpuid-reg #xFFFFFFFF)))
      (setq p (+ p 1))
      (when (and (< p (- len 1)) (= (tb g p) 38)) (setq p (+ p 1))))
    (when (= (+ p 1) (- len 1))
      (case (tb g p)
        (97 (setq reg (+ rw 0))) (98 (setq reg (+ rw 1)))
        (99 (setq reg (+ rw 2))) (100 (setq reg (+ rw 3)))))
    reg))

(defvar *vla-expr* 0 "non-constant array bound expression of the current declarator")
(declaim (type (unsigned-byte 32) *vla-expr*))

(defun starts-declaration ()
  "is the statement here a declaration: past leading __extension__, a type, but for a typedef name and \"=\""
  (let ((k (ps i)))
    (declare (type (unsigned-byte 32) k))
    (loop while (is-at k "__extension__") do (setq k (+ k 1)))
    (and (starts-type k) (not (and (is-typedef-name k) (is-at (+ k 1) "="))))))

(defun at-static-assert ()
  (or (is "_Static_assert") (kw23 (ps i) "static_assert")))

(defun typedef-here (nlong nsigned nunsigned)
  (declare (type (unsigned-byte 32) nlong nsigned nunsigned))
  (and (= nlong 0) (= nsigned 0) (= nunsigned 0) (is-typedef-name (ps i))))

;;; ---- predicates ------------------------------------------------------------------------------------------

(defpred q-more (and (ps-ok) (/= (tkk (ps i)) +ck-eof+)))
(defpred q-paren-type (and (is "(") (starts-type (+ (ps i) 1))))
(defpred q-stmt-expr (and (is "(") (is-at (+ (ps i) 1) "{")))
(defpred q-goto-ptr (is "*"))
(defpred q-elvis (is ":"))
(defpred q-case-range (is "..."))
(defpred q-old-desig (and (= (tkk (ps i)) +ck-id+) (is-at (+ (ps i) 1) ":")))
(defpred q-starts-type (starts-type (ps i)))
(defpred q-at-lbrace (is "{"))
(defpred q-at-rbrace (is "}"))
(defpred q-not-rbrace (and (ps-ok) (not (is "}"))))
(defpred q-not-rparen (not (is ")")))
(defpred q-balanced (and (ps-ok) (progn (when (= (tkk (ps i)) +ck-eof+) (perr "an attribute that does not end"))
                                       (and (ps-ok) (not (is ")"))))))
(defpred q-not-semi (not (is ";")))
(defpred q-not-rbracket (not (is "]")))
(defpred q-at-attr-spec (and (ps-ok) (at-attr-spec (ps i))))
(defpred q-at-ident (= (tkk (ps i)) +ck-id+))
(defpred q-at-colon (is ":"))
(defpred q-at-static-assert (at-static-assert))
(defpred q-declaration (or (at-static-assert) (starts-declaration)))
(defpred q-label (and (= (tkk (ps i)) +ck-id+) (is-at (+ (ps i) 1) ":") (not (is "default"))
                      (not (starts-type (ps i)))))

;; an attribute's words: the name is a token that is no punctuator, after "(" or "," (or "[" in [[ ]])
(defpred q-gnu-item (and (ps-ok)
                         (progn (when (= (tkk (ps i)) +ck-eof+) (perr "an attribute that does not end"))
                                (and (ps-ok) (not (is ")"))))))
(defpred q-gnu-name (and (/= (tkk (ps i)) +ck-punct+)
                         (or (= (ps i) 0) (is-at (- (ps i) 1) "(") (is-at (- (ps i) 1) ","))))
(defpred q-declspec-item (and (ps-ok)
                              (progn (when (= (tkk (ps i)) +ck-eof+) (perr "a __declspec that does not end"))
                                     (and (ps-ok) (not (is ")"))))))
(defpred q-declspec-name (and (= (tkk (ps i)) +ck-id+)
                              (or (= (ps i) 0) (is-at (- (ps i) 1) "(") (is-at (- (ps i) 1) ","))))
(defpred q-c23-item (and (ps-ok)
                         (progn (when (= (tkk (ps i)) +ck-eof+) (perr "an attribute that does not end"))
                                (and (ps-ok) (not (and (= c23depth 0) (or (is "]") (is ")"))))))))
(defpred q-c23-name (and (= c23depth 0) (/= (tkk (ps i)) +ck-punct+)
                         (or (is-at (- (ps i) 1) "[") (is-at (- (ps i) 1) ","))))
(defpred q-c23-open (or (is "[") (is "(")))
(defpred q-c23-close (and (> c23depth 0) (or (is "]") (is ")"))))
(defpred q-c23-attr (at-attr (ps i)))

;; specifiers
(defpred q-ds-more
  (and (ps-ok)
       (let ((g (cg-la 0)))
         (declare (type (unsigned-byte 32) g))
         (or (= g +g-extension+) (= g +g-thread+) (= g +g-thread23+) (= g +g-constexpr23+) (= g +g-alignas+)
             (= g +g-alignas23+) (= g +g-typedef+) (= g +g-extern+) (= g +g-static+) (= g +g-auto+)
             (= g +g-register+) (= g +g-inline+) (= g +g-noreturn+) (= g +g-const+) (= g +g-volatile+)
             (= g +g-restrict+) (= g +g-long+) (= g +g-int64+) (= g +g-signed+) (= g +g-unsigned+)
             (= g +g-complex+)
             (if (and (< base 0) (= ty 0) (= bitn 0))
                 (or (= g +g-bool23+) (= g +g-bitint+) (= g +g-int128+) (= g +g-int32+) (= g +g-int16+)
                     (= g +g-int8+) (= g +g-typeof+) (= g +g-typeof23+) (= g +g-typeof-unqual23+)
                     (= g +g-void+) (= g +g-char+) (= g +g-short+) (= g +g-int+) (= g +g-float+)
                     (= g +g-double+) (= g +g-bool+) (= g +g-struct+) (= g +g-union+) (= g +g-enum+)
                     (typedef-here nlong nsigned nunsigned))
                 (and (or (= base 1) (= base 2) (= base 3)) (= g +g-int+)))))))
(defpred q-enum-base (and (is ":") (starts-type (+ (ps i) 1))))

;; declarators
(defpred q-at-qual (and (ps-ok) (let ((g (cg-la 0))) (declare (type (unsigned-byte 32) g))
                                  (or (= g +g-const+) (= g +g-volatile+) (= g +g-restrict+) (= g +g-attribute+)
                                      (= g +g-declspec+) (= g +g-wincc+) (at-attr (ps i))))))
(defpred q-at-nested (and (is "(") (nested-decl-paren-p (ps i))))
(defpred q-at-name (and (= (tkk (ps i)) +ck-id+)
                        (or (not (starts-type (ps i))) (and (is-typedef-name (ps i)) (= named 1)))))
(defpred q-at-lbracket (is "["))
(defpred q-array-qual (and (ps-ok) (or (is "static") (is "const") (is "restrict") (is "volatile")
                                       (is "__restrict"))))
(defpred q-star-bound (and (is "*") (is-at (+ (ps i) 1) "]")))
(defpred q-void-only (and (is "void") (is-at (+ (ps i) 1) ")")))
(defpred q-more-params (and (ps-ok) (= done 0)))
(defpred q-more-members (and (ps-ok) (= done 0)))
(defpred q-in-struct (and (ps-ok) (not (is "}"))))
(defpred q-more-declarators (and (ps-ok) (= done 0)))
(defpred q-definition (= isdef 1))
(defpred q-takes-init (and (= takes 1) (is "=")))
(defpred q-empty-scalar (and (is "}") (ct-is-scalar ty)))
(defpred q-at-desig (and (ps-ok) (or (is "[") (is "."))))
(defpred q-has-desig (/= desig 0))
(defpred q-colon-desig (= colon 1))
(defpred q-in-init (and (ps-ok) (not (is "}"))))
(defpred q-asm-qual (and (ps-ok) (at-asm-qual (ps i))))
(defpred q-asm-nop (asm-nop-p))
(defpred q-asm-barrier (asm-barrier-p))
(defpred q-asm-cpuid (asm-cpuid-p))
(defpred q-cpuid-op (and (ps-ok) (= (tkk (ps i)) +ck-str+)))

;;; ---- actions: expressions ----------------------------------------------------------------------------------

(defact a-lhs (setq l *v*))
(defact a-ret (setq *v* l))
(defact a-comma-op (chain-link)
  (let ((n (node +ca-comma+ t0)))
    (declare (type (unsigned-byte 32) n))
    (setf (ca a n) l (ca b n) *v* (ca ty n) (rty *v*))
    (setq l n)))
(defact a-asg-op
  (binop-or-assign (- (ps i) 1))
  (setq op *bop*)
  (unless (is-lvalue l) (perr "assignment to a non-lvalue"))
  (when (/= (logand (ct qual (ca ty l)) +cq-const+) 0) (perr "assignment to a const object")))
(defact a-asg
  (let ((r *v*) (n 0))
    (declare (type (unsigned-byte 32) r n))
    (when (/= op 61) (bin-type op l r))
    (setq n (node +ca-assign+ t0))
    (setf (ca iv n) op (ca a n) l (ca b n) r (ca ty n) (ct-unqual (ca ty l)))
    (when (= (ca kind l) +ca-id+) (setf (sy assigned (ca iv l)) 1))
    (setq l n)))
(defact a-cnd-mid (setq a *v*))
(defact a-cnd-elvis (setq a 0))
(defact a-cnd
  ;; GNU a ?: b has no middle (A 0): a's value, worked out once
  (let* ((b *v*) (n (node +ca-cond+ t0)) (ta (rty (if (= a 0) l a))) (tb (rty b)))
    (declare (type (unsigned-byte 32) b n ta tb))
    (setf (ca a n) l (ca b n) a (ca c n) b
          (ca ty n) (cond ((and (ct-is-arith ta) (ct-is-arith tb)) (ct-usual ta tb))
                          ((= (ct kind ta) +ct-ptr+) ta)
                          (t tb)))
    (setq l n)))
(defact a-opr (binop-or-assign (- (ps i) 1)) (setq op *bop*))
(defact a-bin (chain-link)
  (let ((r *v*) (n 0))
    (declare (type (unsigned-byte 32) r n))
    (case op
      ((1 2)
        (setq n (node (if (= op 1) +ca-lor+ +ca-land+) t0))
        (setf (ca ty n) (ct-basic +ct-int+)))
      (t
        (wide-bf-check op l r)
        (setq n (node +ca-bin+ t0))
        (setf (ca iv n) op (ca ty n) (bin-type op l r))))
    (setf (ca a n) l (ca b n) r)
    (setq l n)))

(defact a-cast-ty (setq ty *v*))
(defact a-cl-new (setq n (node +ca-compound+ t0)) (setq *init-ty* ty))
(defact a-cl
  (let ((a *v*))
    (declare (type (unsigned-byte 32) a))
    ;; (int[]){1, 2} or (char[]){"hi"}: as many elements as the list or string gives
    (when (and (= (ct kind (ct-unqual ty)) +ct-array+) (< (ct count (ct-unqual ty)) 0))
      (cond ((or (= (ca kind a) +ca-init+) (= (ca kind a) +ca-rawinit+))
             (setq ty (ct-array (ct base (ct-unqual ty)) (ca c a))))
            ((= (ca kind a) +ca-str+)
             (setq ty (ct-array (ct base (ct-unqual ty)) (ct count (ca ty a)))))))
    (setf (ca a n) a (ca ty n) ty (ca t1 n) (- (ps i) 1))
    (setq *n0* n *pt0* t0)))
(defact a-cast
  (let ((a *v*) (u (ct-unqual ty)))
    (declare (type (unsigned-byte 32) a u))
    (cond
      ((and (= *fold-casts* 1) (= (ca kind a) +ca-num+)
            (ct-is-int (ca ty a)) (ct-is-int u) (/= (ct-scalar u) 0))
       (ca-invalidate-cst a)
       (setf (ca iv a) (int-norm (ct-scalar u) (ca iv a)) (ca ty a) u)
       (setq *v* a))
      ((and (= *fold-casts* 1) (not (is-lvalue a)) (ct-is-scalar u) (= (ct-unqual (ca ty a)) u))
       (setq *v* a))
      (t
       (setq n (node +ca-cast+ t0))
       (setf (ca a n) a (ca ty n) u)
       (setq *v* n)))))

(defact a-unop (setq op (name-byte (tks (- (ps i) 1)) 0)))
(defact a-pre
  (let ((a *v*) (inc (= op 43)))
    (declare (type (unsigned-byte 32) a))
    (unless (is-lvalue a) (if inc (perr "++ needs an lvalue") (perr "-- needs an lvalue")))
    (setq n (node (if inc +ca-preinc+ +ca-predec+) t0))
    (setf (ca a n) a (ca ty n) (rty a))
    (setq *v* n)))
(defact a-addr
  (let ((a *v*))
    (declare (type (unsigned-byte 32) a))
    (when (and (not (is-lvalue a)) (/= (ct kind (ca ty a)) +ct-func+)) (perr "& needs an lvalue"))
    (when (= (ca kind a) +ca-id+) (setf (sy addr-taken (ca iv a)) 1))
    (setq n (node +ca-addr+ t0))
    (setf (ca a n) a (ca ty n) (ct-ptr (ca ty a)))
    (setq *v* n)))
(defact a-deref
  (let* ((a *v*) (pt (rty a)))
    (declare (type (unsigned-byte 32) a pt))
    (when (/= (ct kind pt) +ct-ptr+) (perr "* on a non-pointer"))
    (setq n (node +ca-deref+ t0))
    (setf (ca a n) a (ca ty n) (ct base pt))
    (setq *v* n)))
(defact a-un
  (let ((a *v*))
    (declare (type (unsigned-byte 32) a))
    (setq n (node (case op (43 +ca-plus+) (45 +ca-neg+) (126 +ca-bnot+) (t +ca-lnot+)) t0))
    (setf (ca a n) a)
    (if (= op 33)
        (setf (ca ty n) (ct-basic +ct-int+))
        (progn
          (when (or (not (ct-is-arith (rty a))) (and (= op 126) (not (ct-is-int (rty a)))))
            (perr "bad operand of unary " (:chr op)))
          (wide-bf-check op a 0)
          (setf (ca ty n) (ct-promote (rty a)))))
    (setq *v* n)))
(defact a-ast-mark (setq mn0 (ca n) ml0 (ca nlst) ms0 (sy n)))
(defact a-type-value (setq ty *v*))
(defact a-sizeof-expr (mark-uneval *v*) (setq ty (ca ty *v*)) (ast-rewind mn0 ml0 ms0))
(defact a-sizeof
  (when (ct-vla-p ty) (perr "sizeof of a variable length array is not taken: its size is known only when it runs"))
  (when (and (= (ct complete ty) 0) (/= (ct kind ty) +ct-array+)) (perr "sizeof of an incomplete type"))
  (setq n (node +ca-num+ t0))
  (setf (ca iv n) (ct size ty) (ca ty n) (ct-basic +ct-ulong+))
  (setq *v* n))
(defact a-alignof
  (setq n (node +ca-num+ t0))
  (setf (ca iv n) (ct align ty) (ca ty n) (ct-basic +ct-ulong+))
  (setq *v* n))
(defact a-alignof-expr
  ;; GNU's __alignof__ of an expression: its type's alignment, or a variable's own where that is more
  (let ((e *v*))
    (declare (type (unsigned-byte 32) e))
    (mark-uneval e)
    (let ((k (ca kind e)) (ety (ca ty e)) (sal 0))
      (declare (type (unsigned-byte 32) k ety sal))
      (when (or (= k +ca-member+) (= k +ca-arrow+)) (perr "__alignof__ of a member"))
      (when (= (ct kind ety) +ct-func+) (perr "__alignof__ of a function"))
      (setq sal (ct align ety))
      (when (and (= k +ca-id+) (> (sy align (ca iv e)) sal))
        (setq sal (sy align (ca iv e))))
      (ast-rewind mn0 ml0 ms0)
      (setq n (node +ca-num+ t0))
      (setf (ca iv n) sal (ca ty n) (ct-basic +ct-ulong+))
      (setq *v* n))))
(defact a-c23 (unit-c23-now))
(defact a-postfix-of (setq *n0* *v* *pt0* t0))

(defact a-num (setq *v* (num-literal (- (ps i) 1))))
(defact a-char (setq *v* (char-literal (- (ps i) 1))))
(defact a-str-piece
  ;; escapes: an upper bound; a prefix is not counted
  (let* ((at (- (ps i) 1)) (g (+ (ps tb0) at)) (l (tk len g)) (x 0) (p1 (char-prefix at)))
    (declare (type (unsigned-byte 32) at g l x p1))
    (when (and (= cp 0) (>= p1 2)) (setq cp p1))
    (loop while (and (< x l) (/= (tb g x) 34)) do (setq x (+ x 1)))
    (when (= x l) (setq x 0))
    (setq len (+ len (- l 2 x)))))
(defact a-str (setq *v* (str-literal t0 len cp)))
(defact a-constant-p
  (let ((is-c (if (or (= (const-int *v*) 1) (= (ca kind *v*) +ca-str+)) 1 0)))
    (declare (type (unsigned-byte 32) is-c))
    (ast-rewind mn0 ml0 ms0)
    (setq *v* (int-node is-c t0))))
(defact a-first-type (setq n *v*))
(defact a-compatible-p (setq *v* (builtin-compatible-p n *v* t0)))
(defact a-choice (setq n (need-choice *v*)) (ast-rewind mn0 ml0 ms0))
(defact a-choose-first (setq pick *v*))
(defact a-choose-second (when (= n 0) (setq pick *v*)) (setq *v* pick))
(defact a-stmt0
  (when (= (ps depth) 0) (perr "a statement expression outside a function"))
  (setq cp *chain*))
(defact a-stmt-expr
  (let* ((blk *v*) (nb (ca b blk)) (last (if (= nb 0) 0 (ca lst (+ (ca a blk) nb -1)))) (ty (ct-basic +ct-void+)))
    (declare (type (unsigned-byte 32) blk nb last ty))
    (when (and (/= last 0) (= (ca kind last) +ca-expr+)) (setq last (ca a last)))
    ;; its value and type are those of a last statement that is an expression
    (when (and (/= last 0) (< (ca kind last) +ca-block+) (ps-ok))
      (setq ty (rty last)))
    (setq *chain* cp)
    (setq n (node +ca-stmtexpr+ t0))
    (setf (ca a n) blk (ca ty n) ty)
    (setq *v* n)))
(defact a-labaddr
  (when (= (ps depth) 0) (perr "a label's address outside a function"))
  (let ((name (tks (- (ps i) 1))))
    (declare (type (unsigned-byte 32) name))
    (setq n (node +ca-labaddr+ t0))
    (setf (ca iv n) name (ca ty n) (ct-ptr (ct-basic +ct-void+)))
    (setf (sy attr (ps fn-sym)) (logior (sy attr (ps fn-sym)) +cs-attr-cgoto+))
    (setq *v* n)))
(defact a-goto-ptr-node
  (setq n (node +ca-goto+ t0))
  (setf (sy attr (ps fn-sym)) (logior (sy attr (ps fn-sym)) +cs-attr-cgoto+)))
(defact a-goto-ptr
  (let ((x *v*))
    (declare (type (unsigned-byte 32) x))
    (when (/= (ct kind (rty x)) +ct-ptr+) (perr "goto * of what is no pointer"))
    (setf (ca a n) x)))
(defact a-paren
  ;; keep the parentheses in the span, but a string literal's: its span is the tokens that its bytes come from
  (when (/= (ca kind *v*) +ca-str+) (setf (ca t0 *v*) t0 (ca t1 *v*) (- (ps i) 1))))
(defact a-name
  (setf (ps i) (- (ps i) 1))
  (setq *v* (name-primary)))
(defact a-bad-primary (setq *v* (name-primary)))

(defact a-index-expr (setq e *v*))
(defact a-index (chain-link) (setq n (node-index n e t0)))
(defact a-call-open
  (setq mk (lmark) ft (rty n) k 0)
  (when (= (ct kind ft) +ct-ptr+) (setq ft (ct base ft)))
  (when (/= (ct kind ft) +ct-func+) (perr "call of a non-function")))
(defact a-arg (call-arg ft k *v*) (setq k (+ k 1)))
(defact a-call (chain-link) (setq n (node-call n mk ft k t0)))
(defact a-member (chain-link) (setq n (node-member n t0)))
(defact a-postinc (chain-link) (setq n (node-postinc n t0)))
(defact a-tail-ret (setq *v* n))

;;; ---- actions: statements ------------------------------------------------------------------------------------

;; how deep the source nests: each rule that can recur counts a level here, and each link of an operator chain (a
;; tree as deep) in *chain*. Past what the stack holds, a refusal and no crash
(defact a-deeper
  (if (>= *nest* *nest-max*)
      (perr "nested too deeply: xcc takes " (:udec *nest-max*) " levels")
      (setq *nest* (+ *nest* 1))))
(defact a-shallower (when (> *nest* 0) (setq *nest* (- *nest* 1))))
(defact a-s-at (setq at0 (ps i)))
(defact a-s0 (setq *chain* 0) (setq t0 (ps i)))
(defact a-label-name
  (setq v (tks (- (ps i) 1))))
(defact a-label-node
  (setq n (node +ca-label+ t0))
  (setf (ca iv n) v))
(defact a-empty-here (setq *v* (node +ca-empty+ (ps i))))
(defact a-labelled
  (setf (ca a n) *v* (ca t1 n) (- (ps i) 1))
  (setq *v* n))
(defact a-s-empty (setq *v* (node +ca-empty+ t0)))
(defact a-s-cond (setq c *v*))
(defact a-s-then (setq a *v*))
(defact a-s-else (setq b *v*))
(defact a-if
  (setq n (node +ca-if+ t0))
  (setf (ca a n) c (ca b n) a (ca c n) b)
  (setq *v* n))
(defact a-while
  (setq n (node +ca-while+ t0))
  (setf (ca a n) c (ca b n) *v*)
  (setq *v* n))
(defact a-do
  (setq n (node +ca-do+ t0))
  (setf (ca a n) a (ca b n) c)
  (setq *v* n))
(defact a-switch
  (setq n (node +ca-switch+ t0))
  (setf (ca a n) c (ca b n) *v*)
  (setq *v* n))
(defact a-for-open
  (setq sc (ps nsc))
  (setf (ps depth) (+ (ps depth) 1)))
(defact a-for-top (setf *top* 0))
(defact a-for-decl (setq a *v*))
(defact a-for-expr0 (setq a (node +ca-expr+ (ps i))))
(defact a-for-expr (setf (ca a a) *v*))
(defact a-for-expr-end (setf (ca t1 a) (- (ps i) 1)))
(defact a-for-step (setq b *v*))
(defact a-for
  (let ((body *v*))
    (declare (type (unsigned-byte 32) body))
    (setf (ps depth) (- (ps depth) 1))
    (sc-pop sc)
    (setq n (node +ca-for+ t0))
    (setf (ca a n) a (ca b n) c (ca c n) b (ca d n) body)
    (setq *v* n)))
(defact a-ret-expr
  (let ((x *v*) (rt (ct base (sy ty (ps fn-sym)))))
    (declare (type (unsigned-byte 32) x rt))
    (when (and (ct-is-arith rt) (ct-is-arith (rty x)) (/= (rty x) (ct-unqual rt)))
      (setq x (mk-cast-node x (ct-unqual rt) (ca t0 x))))
    (setq a x)))
(defact a-return
  (setq n (node +ca-return+ t0))
  (setf (ca a n) a)
  (setq *v* n))
(defact a-break (setq *v* (node +ca-break+ t0)))
(defact a-continue (setq *v* (node +ca-continue+ t0)))
(defact a-goto-node
  (setq n (node +ca-goto+ t0))
  (setf (ca iv n) (tks (ps i)) (ps i) (+ (ps i) 1)))
(defact a-goto
  (setf (ca t1 n) (- (ps i) 1))
  (setq *v* n))
(defact a-case-value
  (setq c 0)
  (if (= (const-int *v*) 1) (setq v *cv*) (perr "a case label needs an integer constant"))
  (ast-rewind mn0 ml0 ms0))
(defact a-case-range
  ;; GNU case A ... B: the values from V, C more
  (if (= (const-int *v*) 1)
      (let ((span (ldb (byte 64 0) (- *cv* v))))
        (declare (type (unsigned-byte 64) span))
        (if (> span 4095)
            (perr "a case range of more than 4096 values (or an empty one) is not taken")
            (setq c (ldb (byte 32 0) span))))
      (perr "a case label needs an integer constant"))
  (ast-rewind mn0 ml0 ms0))
(defact a-case-node
  (setq n (node +ca-case+ t0))
  (setf (ca iv n) v (ca c n) c))
(defact a-default-node (setq n (node +ca-default+ t0)))
(defact a-adv (cg-advance))
(defact a-asm (setq *v* (node +ca-asm+ t0)))
(defact a-asm-barrier (setq *v* (node +ca-asm+ t0)) (setf (ca iv *v*) 2))
(defact a-asm-bad (perr "expected '(' after asm"))
(defact a-cpuid0 (setq cp-ok 1 cp-reg #xFFFFFFFF cp-leaf 0 cp-sub 0 cp-a 0 cp-b 0 cp-c 0 cp-d 0))
(defact a-cpuid-out-con (setq cp-reg (asm-cpuid-reg (ps i) 1)) (cg-advance))
(defact a-cpuid-in-con (setq cp-reg (asm-cpuid-reg (ps i) 0)) (cg-advance))
(defact a-cpuid-out
  (when (= (ca kind *v*) +ca-id+)
    (setf (sy addr-taken (ca iv *v*)) 1
          (sy assigned (ca iv *v*)) 1))
  (case cp-reg
    (0 (setq cp-a *v*))
    (1 (setq cp-b *v*))
    (2 (setq cp-c *v*))
    (3 (setq cp-d *v*))
    (4 (if (= cp-leaf 0) (setq cp-a *v* cp-leaf *v*) (setq cp-ok 0)))
    (6 (if (= cp-sub 0) (setq cp-c *v* cp-sub *v*) (setq cp-ok 0)))
    (t (setq cp-ok 0))))
(defact a-cpuid-in
  (case cp-reg
    (0 (if (= cp-leaf 0) (setq cp-leaf *v*) (setq cp-ok 0)))
    (2 (if (= cp-sub 0) (setq cp-sub *v*) (setq cp-ok 0)))
    (t (setq cp-ok 0))))
(defact a-cpuid
  (setq n (node +ca-asm+ t0))
  (when (= cp-ok 1)
    (let ((mk (lmark)))
      (declare (type (unsigned-byte 32) mk))
      (lpush cp-leaf) (lpush cp-sub) (lpush cp-a) (lpush cp-b) (lpush cp-c) (lpush cp-d)
      (setf (ca a n) (lfinish mk) (ca b n) 6 (ca iv n) 1)))
  (setq *v* n))
(defact a-no-semi (g-expected +g-semi+))
(defact a-bad-enumerator (perr "expected an enumerator"))
(defact a-s-declaration
  ;; the attributes before the specifiers are the declaration's: it reads them again, after its own reset
  (setq *top* 0)
  (unless (is-at (ps i) "_Static_assert") (setf (ps i) at0)))
(defact a-s-expr0 (setq n (node +ca-expr+ t0)))
(defact a-s-expr (setf (ca a n) *v*))
(defact a-s-expr-end
  (setf (ca t1 n) (- (ps i) 1))
  (setq *v* n))

(defact a-block-open
  (setq sc (ps nsc))
  (setf (ps depth) (+ (ps depth) 1)))
(defact a-block-item
  (when (= (tkk (ps i)) +ck-eof+) (perr "expected '}'")))
(defact a-block-push (lpush *v*))
(defact a-block
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (setf (ps depth) (- (ps depth) 1))
    (sc-pop sc)
    (setq n (node +ca-block+ t0))
    (setf (ca a n) (lfinish mk) (ca b n) *lcount*)
    (setq *v* n)))

;;; ---- actions: attributes ----------------------------------------------------------------------------------

(defact a-gnu-attr (attribute (ps i) 0))
(defact a-declspec-attr (declspec-attr (ps i)))
(defact a-c23-attr (attribute (ps i) 1))
(defact a-c23-deeper (setq c23depth (+ c23depth 1)) (cg-advance))
(defact a-c23-up (setq c23depth (- c23depth 1)) (cg-advance))
(defact a-vectorcall (perr "__vectorcall is not kept (different x64 calling convention)"))

;;; ---- actions: declaration specifiers ------------------------------------------------------------------------

(defact a-ds0 (setf (ps dtls) 0 (ps dalign) 0))
(defact a-ds-dtls (when (/= (ps dtls) 0) (setq tls 1 any 1) (setf (ps dtls) 0)))
(defact a-tls (setq tls 1 any 1))
(defact a-constexpr (unit-c23-now) (setq cexpr 1 q (logior q +cq-const+) any 1))
(defact a-al-type (setq v (ct align *v*)))
(defact a-al-const (setq v (need-value 2 *v*)) (ast-rewind mn0 ml0 ms0))
(defact a-alignas
  (let ((al (alignment-of v)))
    (declare (type (unsigned-byte 32) al))
    (when (> al align) (setq align al)))
  (setq any 1))
(defact a-typedef (setq stc 116 any 1))
(defact a-extern (setq stc 101 any 1))
(defact a-static (setq stc 115 any 1))
(defact a-any (setq any 1))
(defact a-register (setq reg 1 any 1))
(defact a-inline (setq inl 1 any 1))
(defact a-noreturn (setq noret 1 any 1))
(defact a-const (setq q (logior q +cq-const+) any 1))
(defact a-volatile (setq q (logior q +cq-volatile+) any 1))
(defact a-restrict (setq q (logior q +cq-restrict+) any 1))
(defact a-long (setq nlong (+ nlong 1) any 1))
(defact a-int64 (setq nlong 2 any 1))
(defact a-signed (setq nsigned 1 any 1))
(defact a-unsigned (setq nunsigned 1 any 1))
(defact a-complex (setq ncomplex 1 any 1))
(defact a-bool23 (unit-c23-now) (setq base 6 any 1))
(defact a-bit-value (setq bitn (bitint-checked (need-value 1 *v*)) any 1) (ast-rewind mn0 ml0 ms0))
(defact a-int128 (setq bitn 128 any 1))
(defact a-int32 (setq base 3 any 1))
(defact a-int16 (setq base 2 any 1))
(defact a-int8 (setq base 1 any 1))
(defact a-typeof-type (setq v *v*))
(defact a-typeof-expr (mark-uneval *v*) (setq v (ca ty *v*)) (ast-rewind mn0 ml0 ms0))
(defact a-typeof (setq ty v any 1))
(defact a-typeof-unqual (setq ty (ct-unqual v) any 1))
(defact a-void (setq base 0 any 1))
(defact a-char-kw (setq base 1 any 1))
(defact a-short (setq base 2 any 1))
(defact a-int (when (< base 0) (setq base 3)) (setq any 1))
(defact a-float (setq base 4 any 1))
(defact a-double (setq base 5 any 1))
(defact a-bool (setq base 6 any 1))
(defact a-struct (setq *skind* +ct-struct+))
(defact a-union (setq *skind* +ct-union+))
(defact a-tag-type (setq ty *v* any 1))
(defact a-typedef-name (setq ty (sy ty (sc-find (tks (- (ps i) 1)) 0)) any 1))
(defact a-ds-end
  (spec-finish nlong nsigned nunsigned ncomplex base q any bitn ty stc reg tls inl noret cexpr align))

;; static_assert
(defact a-sa0 (setq *chain* 0 t0 (- (ps i) 1)))
(defact a-sa-value (setq v (need-value 0 *v*)) (ast-rewind mn0 ml0 ms0))
(defact a-sa-msg
  (when (/= (tkk (ps i)) +ck-str+) (perr "static_assert's message is a string"))
  ;; a message of several literals, which are one (C23 5.1.1.2, phase 6): the longest is said
  (loop while (= (tkk (ps i)) +ck-str+)
        do (let ((piece (+ (ps tb0) (ps i))))
             (declare (type (unsigned-byte 32) piece))
             (when (or (= mtok 0) (> (min (tk len piece) 120) mlen))
               (setq mtok piece mlen (min (tk len piece) 120))))
           (setf (ps i) (+ (ps i) 1))))
(defact a-sa-check
  (when (= v 0)
    (setf (ps i) t0)
    (if (= mtok 0) (perr "static_assert failed") (perr "static_assert failed: " (:tok-bytes mtok mlen)))))

;;; ---- actions: struct, union, enum --------------------------------------------------------------------------

(defact a-st0 (setf (ps dalign) 0 (ps align) 0 (ps packed) 0))
(defact a-st1
  (when (> (ps align) salign) (setq salign (ps align)))
  (setq spacked (ps packed))
  (setf (ps dalign) 0 (ps align) 0 (ps packed) 0))
(defact a-st-tag
  (setq tag (tks (- (ps i) 1)))
  (setq s (sc-find tag 1))
  (when (and (/= s 0) (= (ct kind (sy ty s)) kind)) (setq ty (sy ty s))))
(defact a-st-forward
  (when (= ty 0)
    (setq ty (ct-new kind))
    (setf (ct tag ty) tag (ct complete ty) 0)
    (setq s (psym-new tag ty +cs-typedef+))
    (sc-bind tag s 1))
  (setf (ps align) save-al (ps packed) save-pk (ps attr) save-attr)
  (setq *v* ty))
(defact a-st-define
  ;; a definition: a new type unless an incomplete one of this scope
  (when (or (= ty 0) (= (ct complete ty) 1) (and (/= tag 0) (= (sc-find-here tag 1 0) 0)))
    (setq ty (ct-new kind))
    (setf (ct tag ty) tag)
    (when (/= tag 0)
      (setq s (psym-new tag ty +cs-typedef+))
      (sc-bind tag s 1)))
  (setq mk (ps nstk) *st-ty* ty))
(defact a-st-attrs (setf (ps align) 0 (ps packed) 0))
(defact a-st-layout
  (when (> (ps align) salign) (setq salign (ps align)))
  (when (/= (ps packed) 0) (setq spacked 1))
  (setf (ps align) save-al (ps packed) save-pk (ps attr) save-attr)
  (struct-layout kind ty mk (floor (- (ps nstk) mk) 5) salign spacked spack)
  (setq *v* ty))

;; the members, 5 entries each on the stack: name, type, alignas/aligned, bit-field width + 1 (0 plain), packed
(defact a-sd0 (setf (ps align) 0 (ps packed) 0 (ps attr) 0))
(defact a-sd1 (setq dty (ds ty) dal (max (ds align) (ps align)) dpk (ps packed) dattr (ps attr)))
(defact a-sd-anon
  ;; C11 6.7.2.1p13: an anonymous struct or union member (must have no tag)
  (let* ((uq (ct uq dty)) (uk (ct kind uq)))
    (declare (type (unsigned-byte 32) uq uk))
    (when (and (or (= uk +ct-struct+) (= uk +ct-union+)) (= (ct tag uq) 0))
      (spush 0) (spush dty) (spush dal) (spush 0) (spush dpk))))
(defact a-m0
  (setq name 0 fty 0 fw 0)
  (setf (ps align) dal (ps packed) dpk (ps attr) dattr))
(defact a-m-unnamed (setq fty dty))
(defact a-m-declare (setq *d-base* dty *d-want* 0 *d-named* 1))
(defact a-m-named (setq fty *v* name (ds name)))
(defact a-m-bits
  ;; a bit-field
  (let* ((x *v*) (okc (const-int x)) (w *cv*))
    (declare (type (unsigned-byte 32) x okc) (type (signed-byte 64) w))
    (when (or (= okc 0) (< w 0) (not (ct-is-int fty)) (> w (* 8 (ct size fty))) (and (= w 0) (/= name 0)))
      (perr "a bad bit-field width"))
    (setq fw (if (ps-ok) (+ w 1) 1))
    (setf (ct variadic ty0) 2))   ; has bit-fields
  (ast-rewind mn0 ml0 ms0))
(defact a-m-push
  (when (/= (ps cleanup) 0) (perr "the attribute cleanup on a member, or before a structure's body"))
  (let ((mal (max dal (ps align))))
    (declare (type (unsigned-byte 32) mal))
    (when (and (> fw 0) (> mal 0)) (perr "an alignment attribute on a bit-field is not taken"))
    (spush name) (spush fty) (spush mal) (spush fw) (spush (ps packed))))
(defact a-done (setq done 1))

(defact a-en-tag (setq tag (tks (- (ps i) 1))))
(defact a-en-fixed
  (setq fixed (ct-unqual (ds ty)))
  (when (or (not (ct-is-int fixed)) (= (ct kind fixed) +ct-enum+) (= (ct kind fixed) +ct-bool+) (ct-is-bitint fixed))
    (perr "an enumeration's underlying type is a standard integer type")))
(defact a-en-forward
  (setq s (if (/= tag 0) (sc-find tag 1) 0))
  (setq *v* (if (/= s 0) (sy ty s) (enum-new tag fixed))))
(defact a-en-define
  (setq ty (enum-new tag fixed))
  (when (/= tag 0)
    (setq s (psym-new tag ty +cs-typedef+))
    (sc-bind tag s 1)))
(defact a-en-name (setq name (tks (- (ps i) 1))))
(defact a-en-value
  (if (= (const-int *v*) 1) (setq v *cv*) (perr "an enumerator needs a constant"))
  (ast-rewind mn0 ml0 ms0))
(defact a-en-item
  (when (< v 0) (setq neg 1))
  ;; the widest value so far, a negative one as its complement: what -fshort-enums sizes the type by
  (setf (ct count ty) (max (ct count ty) (if (< v 0) (lognot v) v)))
  (when (and (/= fixed 0) (/= (int-norm (ct-scalar fixed) v) v))
    (perr "the enumerator's value " (:dec v) " does not fit its underlying type"))
  (setq s (psym-new name (if (/= fixed 0) ty (ct-basic +ct-int+)) +cs-enumc+))
  (setf (sy val s) v)
  (sc-bind name s 0)
  (setq v (s64 (u64 (+ v 1)))))
(defact a-need-rbrace (unless (is "}") (g-expected +g-rbrace+)))
(defact a-en-end
  (when (and (= *short-enums* 1) (= fixed 0)) (enum-shrink ty neg))
  (setf (ct count ty) (if (= neg 1) -1 0))
  (setq *v* ty))

;;; ---- actions: declarators -----------------------------------------------------------------------------------

(defact a-ptr
  (chain-link)
  (when (and (/= (logand (ps attr) +cs-attr-sysv+) 0) (= (ct kind base) +ct-func+))
    (setf (ct abi base) 1)
    (setf (ps attr) (logand (ps attr) (logxor #xFF +cs-attr-sysv+))))
  (setq base (ct-ptr base) q 0))
(defact a-ptr-const (setq q (logior q +cq-const+)))
(defact a-ptr-volatile (setq q (logior q +cq-volatile+)))
(defact a-ptr-restrict (setq q (logior q +cq-restrict+)))
(defact a-ptr-end (when (/= q 0) (setq base (ct-qualified base q))))
(defun nest-scan (open)
  "find where the parentheses of the run of \"(\" that starts at the token OPEN end, all in one pass"
  (declare (type (unsigned-byte 32) open))
  (let ((run 1) (depth 1) (low 0) (i (+ open 1)))
    (declare (type (unsigned-byte 32) run depth low i))
    (loop while (and (is-at i "(") (< run +nest-run-cap+)) do (setq run (+ run 1) i (+ i 1)))
    ;; LOW: the parentheses of the run still open; one closes when the depth falls below it for the first time
    (setq depth run low run)
    (loop while (and (/= low 0) (/= (tkk i) +ck-eof+))
          do (cond ((is-at i "(") (setq depth (+ depth 1)))
                   ((is-at i ")")
                    (when (= depth low)
                      (setq low (- low 1))
                      (setf (ps nrun-end low) (+ i 1)))
                    (setq depth (- depth 1))))
             (setq i (+ i 1)))
    ;; those that do not close end with the tokens
    (loop while (/= low 0) do (setq low (- low 1)) (setf (ps nrun-end low) i))
    (setf (ps nrun-at) open (ps nrun) run)))

(defun nest-end (open)
  "the token after the \")\" of the nested declarator that the \"(\" at OPEN starts. A declarator in N parentheses
   asks for each of them, so one pass keeps the ends of the whole run (A-NEST-END drops them with its first)"
  (declare (type (unsigned-byte 32) open))
  (unless (and (>= open (ps nrun-at)) (< (- open (ps nrun-at)) (ps nrun))) (nest-scan open))
  (ps nrun-end (- open (ps nrun-at))))

(defact a-nest
  ;; a nested declarator: parse the suffixes after it first
  (let ((save (ps i)))
    (declare (type (unsigned-byte 32) save))
    (setf (ps i) (nest-end (- save 1)))
    (setq *sfx-base* base *sfx-want* 0)
    (cg-suffixes)
    (setq base *v* end (ps i))
    (setf (ps i) save))
  (setq *d-base* base *d-want* want *d-named* named))
(defact a-nest-end
  ;; the kept run ends with its first parenthesis: another unit has other tokens at these places
  (when (= (ps i) (ps nrun-end 0)) (setf (ps nrun) 0))
  (when (ps-ok) (setf (ps i) end)))
(defact a-decl-name (setq name (tks (- (ps i) 1)) ntok (- (ps i) 1)))
;; a name that is a word of the grammar in another place
(defact a-decl-word
  (setq name (tks (ps i)) ntok (ps i))
  (setf (ps i) (+ (ps i) 1)))
(defact a-sfx (setq *sfx-base* base *sfx-want* want))
(defact a-named (setf (ds name) name (ds ntok) ntok))

(defact a-arr-bound
  ;; a VLA: its size is not known here, -2 ([] is -1); keep the bound expression for local 1D VLA lowering
  (if (= (const-int *v*) 1)
      (progn (setq n *cv*) (ast-rewind mn0 ml0 ms0))
      (setq n -2 *vla-expr* *v*)))
(defact a-sfx-next (setq *sfx-base* base *sfx-want* 0))
(defact a-array
  ;; a type's size is 32 bits here: a larger one would wrap
  (when (and (> n 0) (> (ct size *v*) 0) (> n (floor #xFFFFFFFF (ct size *v*))))
    (perr "an array of 4 GiB or more is not taken"))
  (setq *v* (ct-array *v* n)))
(defact a-fn (setq *pl-ret* 0 *pl-want* want))
(defact a-fn-ty (setq ty *v*) (setq *sfx-base* base *sfx-want* 0))
(defact a-fn-end
  (setf (ct base ty) *v*)
  (setq *v* ty))
(defact a-sfx-base (setq *v* base))

(defact a-pl0 (setq saved-attr (ps attr) mk (ps nstk)))
(defact a-pl-empty
  (setq ty (ct-new +ct-func+))
  ;; f(): unspecified parameters, variadic 2: the arguments go as named ones, promoted
  (setf (ct base ty) ret (ct variadic ty) 2 (ct abi ty) (if (/= (logand saved-attr +cs-attr-sysv+) 0) 1 0) (ct fst ty) (ct nfl))
  (when (= want 1) (setf (ps np) 0))
  (setq *v* ty))
(defact a-pl-void
  (setq ty (ct-new +ct-func+))
  (setf (ct base ty) ret (ct abi ty) (if (/= (logand saved-attr +cs-attr-sysv+) 0) 1 0) (ct fst ty) (ct nfl))
  (when (= want 1) (setf (ps np) 0))
  (setq *v* ty))
(defact a-variadic (setq variadic 1 done 1))
(defact a-param0 (setf (ps attr) 0))
(defact a-param-type
  (unless (starts-type (ps i)) (perr "expected a parameter type")))
(defact a-param-declare (setq *d-base* (ds ty) *d-want* 0 *d-named* 1))
(defact a-param-ty (setq pty *v* name (ds name) nt (ds ntok)))
(defact a-param
  (when (/= (ps cleanup) 0) (perr "the attribute cleanup on a parameter"))
  ;; adjust: arrays and functions become pointers
  (cond ((= (ct kind pty) +ct-array+) (setq pty (ct-qualified (ct-ptr (ct base pty)) (ct qual pty))))
        ((= (ct kind pty) +ct-func+) (setq pty (ct-ptr pty))))
  (when (= np +params-max+) (perr "too many parameters"))
  (spush pty) (spush name)
  (when (and (= want 1) (< np +params-max+))
    (setf (ps prm np) nt (ps pattr np) (ps attr)))
  (setq np (+ np 1)))
(defact a-pl-restore (setf (ps attr) saved-attr))
;; an old-style definition's identifier list: each a parameter whose type the declarations after it give (0
;; until then), and the function's type has no prototype
(defpred q-identifier-list
  (and (= (tkk (ps i)) +ck-id+) (not (starts-type (ps i)))
       (or (is-at (+ (ps i) 1) ",") (is-at (+ (ps i) 1) ")"))))
(defact a-kr-name
  (let ((id (tks (- (ps i) 1))))
    (declare (type (unsigned-byte 32) id))
    (dotimes (k np) (when (= (ps stk (+ mk (* 2 k) 1)) id) (perr "the parameter " (:name id) " is named twice")))
    (when (= np +params-max+) (perr "too many parameters"))
    (spush 0) (spush id)
    (when (and (= want 1) (< np +params-max+))
      (setf (ps prm np) (- (ps i) 1) (ps pattr np) 0))
    (setq np (+ np 1) variadic 2)
    (when (= want 1) (setq *kr* 1))))
(defact a-pl-fn
  (setq ty (ct-new +ct-func+))
  (setf (ct base ty) ret (ct variadic ty) variadic (ct abi ty) (if (/= (logand saved-attr +cs-attr-sysv+) 0) 1 0) (ct fst ty) (ct nfl))
  (dotimes (k np) (ct-field (ps stk (+ mk (* 2 k) 1)) (ps stk (+ mk (* 2 k))) 0))
  (setf (ct nf ty) np (ps nstk) mk)
  (when (= want 1) (setf (ps np) np))
  (setq *v* ty))

(defact a-tn0 (setf (ps attr) 0))
(defact a-tn (setq *d-base* (ds ty) *d-want* 0 *d-named* 0))
(defact a-tn-end (setf (ps attr) save-attr))

;;; ---- actions: initialisers ------------------------------------------------------------------------------------

(defact a-init-expr
  (let ((x *v*))
    (declare (type (unsigned-byte 32) x))
    (setq *v* (if (and (ct-is-arith ty) (/= (rty x) (ct-unqual ty)) (ct-is-arith (rty x)))
                  (mk-cast-node x (ct-unqual ty) (ca t0 x))
                  x))))
(defact a-zero
  ;; C23's empty initialiser of a scalar: zero
  (unit-c23-now)
  (let ((n (node +ca-num+ t0)))
    (declare (type (unsigned-byte 32) n))
    (setf (ca ty n) (ct-basic +ct-int+))
    (setq *v* (if (ct-is-arith ty) (mk-cast-node n (ct-unqual ty) t0) n))))
(defun try-parse-flat-rawinit (t0 ty at)
  "try to stream a flat file-scope scalar numeric array initialiser directly into (CA RAW ...) with zero
   per-element AST/list/lbuf entries; returns a +ca-rawinit+ node on success (>= 64 elements), or 0 after
   rewinding (PS I) and (CA NRAW) on any non-trivial element, excess element, or capacity limit"
  (declare (type (unsigned-byte 32) t0 ty at))
  (when (or (/= (ps depth) 0) (/= (ct kind at) +ct-array+))
    (return-from try-parse-flat-rawinit 0))
  (let* ((eb (ct-unqual (ct base at)))
         (ek (ct kind eb))
         (is-flt (if (or (= ek +ct-float+) (= ek +ct-double+)) 1 0))
         (is-int (if (and (= is-flt 0) (ct-is-int eb) (/= ek +ct-bool+) (not (ct-is-bitint eb))) 1 0))
         (esz (ct size eb))
         (lim (ct count at)))
    (declare (type (unsigned-byte 32) eb ek esz)
             (type (unsigned-byte 8) is-flt is-int)
             (type (signed-byte 64) lim))
    (when (or (and (= is-int 0) (= is-flt 0))
              (not (or (= esz 1) (= esz 2) (= esz 4) (= esz 8)))
              (and (>= lim 0) (< lim 64)))
      (return-from try-parse-flat-rawinit 0))
    (let ((saved-i (ps i))
          (saved-nraw (ca nraw))
          (cnt 0)
          (saw-c23 0)
          (ok 1))
      (declare (type (unsigned-byte 32) saved-i saved-nraw cnt)
               (type (unsigned-byte 8) saw-c23 ok))
      (block scan
        (loop
          (when (is "}")
            (setf (ps i) (+ (ps i) 1))
            (return-from scan))
          (when (and (>= lim 0) (>= cnt lim))
            (setq ok 0)
            (return-from scan))
          (when (> (+ (ca nraw) esz) +rawinit-cap+)
            (setq ok 0 *rawinit-full* 1)
            (return-from scan))
          (let ((neg 0) (tk 0) (uval 0))
            (declare (type (unsigned-byte 8) neg)
                     (type (unsigned-byte 32) tk)
                     (type (unsigned-byte 64) uval))
            (cond ((is "-") (setq neg 1) (setf (ps i) (+ (ps i) 1)))
                  ((is "+") (setf (ps i) (+ (ps i) 1))))
            (setq tk (ps i))
            (when (/= (tkk tk) +ck-num+)
              (setq ok 0)
              (return-from scan))
            (setf (ps i) (+ tk 1))
            (when (not (or (is ",") (is "}")))
              (setq ok 0)
              (return-from scan))
            (when (= (num-text-n (+ (ps tb0) tk) 96) 0)
              (setq ok 0)
              (return-from scan))
            (let ((isf 0) (bin 0))
              (declare (type (unsigned-byte 8) isf bin))
              (macrolet ((b (k) `(if (< ,k (cx nbuf)) (cx buf ,k) 0)))
                (setq bin (if (and (= (b 0) 48) (or (= (b 1) 98) (= (b 1) 66))) 1 0))
                (when (= bin 1) (setq saw-c23 1))
                (cond ((= bin 1))
                      ((not (and (= (b 0) 48) (or (= (b 1) 120) (= (b 1) 88))))
                       (dotimes (k (cx nbuf))
                         (let ((c (cx buf k)))
                           (when (or (= c 46) (= c 101) (= c 69)) (setq isf 1)))))
                      (t (dotimes (k (cx nbuf))
                           (let ((c (cx buf k)))
                             (when (or (= c 46) (= c 112) (= c 80)) (setq isf 1))))))
                (if (= is-flt 1)
                    (if (= isf 1)
                        (let* ((e (float-end)) (c (b e)) (sgl 0))
                          (declare (type (unsigned-byte 32) e c) (type (unsigned-byte 8) sgl))
                          (cond ((or (= c 102) (= c 70))
                                 (when (/= (+ e 1) (cx nbuf)) (setq ok 0) (return-from scan))
                                 (setq sgl 1))
                                ((or (= c 108) (= c 76))
                                 (when (/= (+ e 1) (cx nbuf)) (setq ok 0) (return-from scan)))
                                ((< e (cx nbuf))
                                 (setq ok 0)
                                 (return-from scan)))
                          (let ((dv (buf-strtod e sgl)))
                            (declare (type double-float dv))
                            (if (= ek +ct-float+)
                                (setq uval (logxor (f32-bits dv) (if (= neg 1) #x80000000 0)))
                                (setq uval (logxor (f64-bits dv) (if (= neg 1) #x8000000000000000 0))))))
                        (let* ((v (num-scan)) (k (cx nend)) (has-u 0)
                               (dec (if (and (= (b 0) 48) (> (cx nbuf) 1)) 0 1)))
                          (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) k)
                                   (type (unsigned-byte 8) has-u dec))
                          (when (or (and (= bin 1) (/= (b 2) 48) (/= (b 2) 49))
                                    (> v #x1FFFFFFFFFFFFF))
                            (setq ok 0)
                            (return-from scan))
                          (loop while (< k (cx nbuf))
                                do (let ((c (cx buf k)))
                                     (declare (type (unsigned-byte 32) c))
                                     (cond ((or (= c 117) (= c 85)) (setq has-u 1))
                                           ((or (= c 108) (= c 76)))
                                           (t (setq ok 0) (return-from scan))))
                                   (setq k (+ k 1)))
                          (when (and (= neg 1)
                                     (or (= has-u 1)
                                         (and (or (= dec 0) (= *gnu89* 1)) (>= v #x80000000))))
                            (setq ok 0)
                            (return-from scan))
                          (let ((dv (float v 1.0d0)) (sneg (if (and (= neg 1) (/= v 0)) 1 0)))
                            (declare (type double-float dv) (type (unsigned-byte 8) sneg))
                            (if (= ek +ct-float+)
                                (setq uval (logxor (f32-bits dv) (if (= sneg 1) #x80000000 0)))
                                (setq uval (logxor (f64-bits dv) (if (= sneg 1) #x8000000000000000 0)))))))
                    (progn
                      (when (= isf 1)
                        (setq ok 0)
                        (return-from scan))
                      (let* ((v (num-scan)) (k (cx nend)) (has-u 0) (lcnt 0)
                             (dec (if (and (= (b 0) 48) (> (cx nbuf) 1)) 0 1)))
                        (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) k)
                                 (type (unsigned-byte 8) has-u lcnt dec))
                        (when (and (= bin 1) (/= (b 2) 48) (/= (b 2) 49))
                          (setq ok 0)
                          (return-from scan))
                        (loop while (< k (cx nbuf))
                              do (let ((c (cx buf k)))
                                   (declare (type (unsigned-byte 32) c))
                                   (case c
                                     ((117 85) (setq has-u 1))
                                     ((108 76) (setq lcnt (+ lcnt 1)))
                                     (t
                                       (setq ok 0)
                                       (return-from scan))))
                                 (setq k (+ k 1)))
                        (when (and (= neg 1) (= esz 8)
                                   (or (= has-u 1)
                                       (and (or (= dec 0) (= *gnu89* 1))
                                            (>= v #x80000000) (< v #x100000000) (< lcnt 2))))
                          (setq ok 0)
                          (return-from scan))
                        (setq uval (if (= neg 1)
                                       (logand (+ (logxor v +u64-max+) 1) +u64-max+)
                                       v)))))))
            (let ((dst (ca nraw)))
              (declare (type (unsigned-byte 32) dst))
              (dotimes (j esz)
                (setf (ca raw (+ dst j)) (logand (ash uval (- (* 8 j))) 255)))
              (setf (ca nraw) (+ dst esz)))
            (setq cnt (+ cnt 1))
            (when (is ",") (setf (ps i) (+ (ps i) 1))))))
      (when (or (= ok 0) (< cnt 64))
        (setf (ps i) saved-i (ca nraw) saved-nraw)
        (return-from try-parse-flat-rawinit 0))
      (when (= saw-c23 1) (unit-c23-now))
      (let ((n (node +ca-rawinit+ t0)))
        (declare (type (unsigned-byte 32) n))
        (when (= n 0)
          (setf (ps i) saved-i (ca nraw) saved-nraw)
          (return-from try-parse-flat-rawinit 0))
        (setf (ca a n) saved-nraw
              (ca b n) (- (ca nraw) saved-nraw)
              (ca c n) cnt
              (ca iv n) esz
              (ca ty n) ty
              (ca t1 n) (- (ps i) 1))
        n))))

(defpred q-flat-rawinit (progn (setq raw-n (try-parse-flat-rawinit t0 ty at)) (/= raw-n 0)))
(defact a-flat-rawinit (setq *v* raw-n))

(defact a-list0
  ;; C23's empty initialiser of an aggregate
  (when (is "}") (unit-c23-now))
  (setq mk (lmark)))
;; pos: the place of the next element in the array or the struct ([C23] 6.7.11): after the last one, or after
;; what a designator named; end: one past the last place given
(defact a-item0 (setq *chain* 0) (setq et ty desig 0 last 0 cur at colon 0))
(defact a-desig0 (setq dn (node +ca-desig+ (ps i))))
(defact a-desig-check
  (when (/= (ct kind cur) +ct-array+)
    (perr "a [designator] in the initialiser of what is not an array")))
(defact a-desig-value (setq ix (need-value 3 *v*)) (ast-rewind mn0 ml0 ms0))
(defact a-desig-index
  (when (or (< ix 0) (and (>= (ct count cur) 0) (>= ix (ct count cur))))
    (perr "the designator [" (:dec ix) "] is outside the array"))
  (setf (ca c dn) 91 (ca iv dn) ix)
  (setq cur (ct-unqual (ct base cur))))
(defact a-desig-member
  (let ((f 0))
    (declare (type (unsigned-byte 32) f))
    (when (/= (tkk (ps i)) +ck-id+) (perr "a member's name after '.'"))
    (setq f (find-field cur (tks (ps i))))
    (setf (ps i) (+ (ps i) 1))
    (setf (ca c dn) 46 (ca iv dn) (- f (ct fst cur)))
    (setq cur (ct-unqual *fty*))))
(defact a-desig-link
  (if (/= last 0) (setf (ca a last) dn) (setq desig dn))
  (setq last dn))
(defact a-desig-colon (setq colon 1))
(defact a-desig-set (setq pos (ldb (byte 32 0) (ca iv desig)) et cur))
(defact a-element
  (cond ((= (ct kind at) +ct-array+) (setq et (ct base at)))
        ((and (or (= (ct kind at) +ct-struct+) (= (ct kind at) +ct-union+)) (> (ct nf at) 0))
         (setq et (ct fty (+ (ct fst at) (if (< pos (ct nf at)) pos 0)))))))
(defact a-item-init (setq *init-ty* et))
(defact a-item
  (setf (ca d *v*) desig)
  (lpush *v*)
  (setq pos (+ pos 1))
  (when (> pos end) (setq end pos)))
(defact a-list
  (let ((st (lfinish mk)) (cnt *lcount*) (unwrapped 0))
    (declare (type (unsigned-byte 32) st cnt unwrapped))
    ;; C23 6.7.11p15: a character/wide-character array may be initialised by a string literal in braces
    (when (and (= cnt 1) (= (ct kind at) +ct-array+))
      (let ((e (ca lst st)) (eb (ct-unqual (ct base at))))
        (declare (type (unsigned-byte 32) e eb))
        (when (and (= (ca kind e) +ca-str+) (= (ca d e) 0)
                   (ct-is-int eb) (/= (ct kind eb) +ct-bool+) (/= (ct kind eb) +ct-enum+)
                   (not (ct-is-bitint eb))
                   (= (ct size eb) (ct size (ct-unqual (ct base (ca ty e))))))
          (setf (ca nlst) st)
          (setq *v* e unwrapped 1))))
    (when (= unwrapped 0)
      (let ((n (node +ca-init+ t0)))
        (declare (type (unsigned-byte 32) n))
        (setf (ca a n) st (ca b n) cnt (ca c n) end (ca ty n) ty)
        (setq *v* n)))))

;;; ---- actions: declarations ------------------------------------------------------------------------------------

(defact a-push-top (lpush *v*))
(defact a-external (setq *top* 1 *chain* 0) (top-decl-begin))
(defact a-external-done (top-decl-end))
(defact a-d-empty (setq *v* (node +ca-empty+ t0)))
(defact a-d-reset
  (setq *chain* 0)
  (setf (ps ctor) 0 (ps inl) 0 (ps attr) 0 (ps align) 0 (ps packed) 0 (ps cleanup) 0))
(defact a-d-spec
  (setq dty (ds ty) stc (ds stc) dreg (ds reg) tls (ds tls) dinl (ds inl) noret (ds noret) cexpr (ds cexpr)
        spec-attr (ps attr) spec-align (max (ds align) (ps align)))
  (setf (ps spec-cleanup) (ps cleanup)))
(defact a-id-reset
  (setq dt0 (ps i) asm-name 0 isdef 0 takes 0 *kr* 0 *vla-expr* 0)
  (setf (ps attr) spec-attr (ps align) spec-align (ps np) 0 (ps cleanup) (ps spec-cleanup))
  (setq *d-base* dty *d-want* 1 *d-named* 1))
(defact a-id-decl (setq ty *v* name (ds name) nt (ds ntok) np (ps np)))
(defact a-asm-str
  (let ((s0 (ps i)))
    (declare (type (unsigned-byte 32) s0))
    (if (/= (tkk s0) +ck-str+)
        (perr "an asm label needs a string literal")
        (let ((scr (tx nscr)))
          (declare (type (unsigned-byte 32) scr))
          (loop while (= (tkk (ps i)) +ck-str+) do (setf (ps i) (+ (ps i) 1)))
          (if (= (str-bytes (+ (ps tb0) s0) (+ (ps tb0) (ps i) -1)) 1)
              (setq asm-name (sym-intern-scr scr (- (tx nscr) scr)))
              (perr "an asm label needs a plain string literal"))
          (setf (tx nscr) scr)))))
(defact a-asm-reg (when (= dreg 1) (perr "a register variable with an asm label is not kept")))
(defact a-declare
  (when (= name 0) (perr "a declaration without a name"))
  (when (and (/= (ps cleanup) 0) (or (= stc 116) (= (ct kind ty) +ct-func+)))
    (perr "the attribute cleanup on " (:name name) ", which is no object of a block"))
  (cond
    ((= stc 116)
     (setq s (psym-new name ty +cs-typedef+))
     (sc-bind name s 0)
     (setq dn (node +ca-typedef+ dt0))
     (setf (ca iv dn) s))
    ((= (ct kind ty) +ct-func+)
     (setq s (declare-function name asm-name ty stc tls dinl noret))
     (when (/= nt 0) (setf (sy ntok s) nt))
     (when (/= (ps ctor) 0)
       (when (or (/= (ct nf ty) 0) (= (ct variadic ty) 1))
         (perr "the constructor " (:name name) " takes arguments"))
       (setf (sy ctor s) (ps ctor)))
     (if (and (= top 1) (or (is "{") (and (= *kr* 1) (not (is ";")) (not (is ",")) (not (is "=")))))
         (progn
           ;; GNU C `extern inline __attribute__((gnu_inline))`: inline-only definition, never an external
           ;; symbol definition (so headers in multiple TUs do not collide and uncalled intrinsics are
           ;; dead-stripped)
           (when (and (= stc 101) (or (/= (logand (sy inl s) +cs-inl-gnu+) 0)
                                      (and (= *gnu89-inline* 1) (= dinl 1))))
             (setf (sy stclass s) 115))
           (setq isdef 1))
         (progn (setq dn (node +ca-decl+ dt0))
                (setf (ca iv dn) s))))
    (t
     (setq s (declare-object name asm-name ty stc tls top))
     (when (/= nt 0) (setf (sy ntok s) nt))
     (when (> (ps align) (sy align s)) (setf (sy align s) (ps align)))
     (setq dn (node +ca-decl+ dt0))
     (setf (ca iv dn) s (sy decl s) dn)
     (when (and (= (sy kind s) +cs-local+) (= (ct kind ty) +ct-array+) (= (ct count ty) -2)
                (/= (ct complete (ct base ty)) 0) (/= *vla-expr* 0))
       (setf (sy val s) *vla-expr* (sy cleanup s) #xFFFFFFFF)
       (when (/= (ps fn-sym) 0) (setf (sy cleanup (ps fn-sym)) 1))
       (setq *vla-expr* 0))
     (when (/= (ps cleanup) 0) (attach-cleanup s dt0))
     (when (and (not (is "=")) (= cexpr 1)) (perr "a constexpr object needs an initialiser"))
     (setq takes 1))))
(defact a-d-init-ty (setq *init-ty* ty))
(defact a-d-init
  (let ((in *v*))
    (declare (type (unsigned-byte 32) in))
    (setf (ca a dn) in)
    ;; a constexpr integer is a constant expression
    (when (and (= cexpr 1) (ct-is-int ty) (= (const-int in) 1))
      (setf (sy kind s) +cs-enumc+ (sy val s) (int-norm (ct-scalar ty) *cv*)))
    (cond ((and (= (ct kind ty) +ct-array+) (< (ct count ty) 0)
                (or (= (ca kind (ca a dn)) +ca-init+) (= (ca kind (ca a dn)) +ca-rawinit+)))
           (setq ty (ct-array (ct base ty) (ca c (ca a dn))))
           (setf (sy ty s) ty))
          ((and (= (ct kind ty) +ct-array+) (< (ct count ty) 0) (= (ca kind (ca a dn)) +ca-str+))
           (setq ty (ct-array (ct base ty) (ct count (ca ty (ca a dn)))))
           (setf (sy ty s) ty)))))
(defact a-d-push
  (when (/= stc 116)
    (unless (= (ct kind ty) +ct-func+) (setf (ca t1 dn) (- (ps i) 1))))
  (lpush dn))
(defact a-fn-open
  (let ((proto (definition-prototype s ty)))
    (declare (type (unsigned-byte 32) proto))
    (setq fn (node +ca-func+ t0) fsc (ps nsc) mkp (lmark) kept (ps nstk))
    (setf (sy decl s) fn (ps depth) (+ (ps depth) 1))
    (dotimes (k (ct nf ty))
      (let* ((f (+ (ct fst ty) k)) (name (ct fname f)) (ptok (if (and (< k np) (< k +params-max+)) (ps prm k) 0))
             (own (if (= (ct fty f) 0) (implicit-param name) (ct fty f)))
             (passed (passed-type own (= *kr* 1) proto k))
             (p (psym-new name passed +cs-param+)))
        (declare (type (unsigned-byte 32) f name ptok own passed p))
        (setf (ct fty f) passed)
        (when (and (< k np) (< k +params-max+)) (setf (sy ntok p) ptok (sy attr p) (ps pattr k)))
        (lpush p)
        (cond ((= (ct uq passed) (ct uq own)) (when (/= name 0) (sc-bind name p 0)))
              ;; the caller passes another type: an object of the declared type takes the parameter's value
              (t (spush (converted-param p name own ptok t0))))))
    (setf (sy ty s) (if (/= proto 0) proto ty))
    (setf (ps fn-sym) s)
    (setq *top* 0)))
(defact a-fn-done
  (let ((body *v*) (params (lfinish mkp)) (np *lcount*))
    (declare (type (unsigned-byte 32) body params np))
    (when (> (ps nstk) kept) (setq body (with-conversions body kept t0)))
    (setf (ps depth) (- (ps depth) 1))
    (sc-pop fsc)
    (setf (ca iv fn) s (ca a fn) body (ca c fn) params (ca d fn) np (ca t1 fn) (- (ps i) 1)
          (ca ty fn) (sy ty s))
    (setq isfn 1 done 1 *v* fn)))
;; the declarations between an old-style definition's ")" and its body
(defact a-kr-open (setq *kr-fn* ty))
(defpred q-kr-more (and (= *kr* 1) (ps-ok) (not (is "{")) (/= (tkk (ps i)) +ck-eof+)))
(defact a-kr-base
  (setq kbase (ds ty))
  (unless (= (ds stc) 0) (perr "an old-style parameter takes no storage class but register")))
(defact a-kr-next (setq *d-base* kbase *d-want* 0 *d-named* 1))
(defact a-kr-declared (kr-declare *kr-fn* (ds name) *v*))
(defact a-d-end
  (when (= isfn 0)
    (if (= (- (ps nlbuf) mk) 1)
        (let ((n (ps lbuf mk)))
          (declare (type (unsigned-byte 32) n))
          (setf (ps nlbuf) mk (ca t0 n) t0 (ca t1 n) (- (ps i) 1))
          (setq *v* n))
        (let ((n (node +ca-block+ t0)))
          (declare (type (unsigned-byte 32) n))
          ;; transparent: no scope
          (setf (ca a n) (lfinish mk) (ca b n) *lcount* (ca iv n) 1)
          (setq *v* n)))))

;;; ---- the grammar --------------------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *c-grammar* "
translation-unit = { ~ ? q-more ? < a-external > external-declaration < a-external-done > } ;
external-declaration = ';' | ~ declaration < a-push-top > ;

(* ---- expressions, [C23] A.2.1 ---- *)
expression = assignment-expression < a-lhs > { ',' assignment-expression < a-comma-op > } < a-ret > ;
assignment-expression = conditional-expression < a-lhs >
    [ ( '=' | '+=' ) < a-asg-op > < a-deeper > assignment-expression < a-shallower > < a-asg > ]! < a-ret > ;
conditional-expression = logical-or-expression < a-lhs >
    [ '?' < a-deeper > ( ? q-elvis ? < a-cnd-elvis > | ~ expression < a-cnd-mid > ) ':' conditional-expression
      < a-shallower > < a-cnd > ]! < a-ret > ;
(* the binary operators by precedence (C23 6.5.6 to 6.5.15), the loosest first *)
logical-or-expression = cast-expression < a-lhs >
    { @left '||' ; '&&' ; '|' ; '^' ; '&' ; '==' '!=' ; '<' '>' '<=' '>=' ; '<<' '>>' ; '+' '-' ; '*' '/' '%'
      : < a-opr > : < a-bin > } < a-ret > ;
cast-expression = < a-deeper > cast-expression-in < a-shallower > ;
cast-expression-in =
    ? q-paren-type ? '(' type-name < a-cast-ty > ')'
        ( ? q-at-lbrace ? < a-cl-new > initializer < a-cl > postfix-tail
        | ~ cast-expression < a-cast > )
  | ~ unary-expression ;
unary-expression =
    ( '++' | '--' ) < a-unop > < a-deeper > unary-expression < a-shallower > < a-pre >
  | '&' cast-expression < a-addr >
  | '*' cast-expression < a-deref >
  | ( '+' | '-' | '~' | '!' ) < a-unop > cast-expression < a-un >
  | 'sizeof' ( ? q-paren-type ? '(' type-name < a-type-value > ')'
             | ~ < a-deeper > < a-ast-mark > unary-expression < a-shallower > < a-sizeof-expr > ) < a-sizeof >
  | ( '_Alignof' | 'alignof23' < a-c23 > )
      (* GNU: an expression too *)
      ( ? q-paren-type ? '(' type-name < a-type-value > ')' < a-alignof >
      | ~ < a-deeper > < a-ast-mark > unary-expression < a-shallower > < a-alignof-expr > )
  | '__extension__' < a-deeper > unary-expression < a-shallower >
  (* GNU: a label's address *)
  | '&&' IDENT < a-labaddr >
  | ~ primary-expression < a-postfix-of > postfix-tail ;
primary-expression =
    NUMBER < a-num >
  | CHARACTER < a-char >
  | STRING < a-str-piece > { STRING < a-str-piece > }! < a-str >
  | ? q-stmt-expr ? '(' < a-stmt0 > compound-statement ')' < a-stmt-expr >
  | '(' expression ')' < a-paren >
  | IDENT < a-name >
  (* GNU's built-in forms that take a type, or choose by a constant [GCC16] *)
  | '__builtin_constant_p' '(' < a-ast-mark > assignment-expression ')' < a-constant-p >
  | '__builtin_types_compatible_p' '(' type-name < a-first-type > ',' type-name ')' < a-compatible-p >
  | '__builtin_choose_expr' '(' < a-ast-mark > conditional-expression < a-choice > ','
        assignment-expression < a-choose-first > ',' assignment-expression ')' < a-choose-second >
  | ~ ^ a-bad-primary ^ ;
postfix-tail =
    { '[' expression < a-index-expr > ']' < a-index >
    | '(' < a-call-open > [ ~ ? q-not-rparen ? assignment-expression < a-arg >
                             { ',' assignment-expression < a-arg > } ] ')' < a-call >
    | ( '.' | '->' ) < a-member >
    | ( '++' | '--' ) < a-postinc > }! < a-tail-ret > ;

(* ---- statements, [C23] A.2.3 ---- *)
statement = < a-deeper > statement-in < a-shallower > ;
statement-in = < a-s-at > attributes < a-s0 >
  ( ~ ? q-label ? IDENT < a-label-name > ':' < a-label-node >
        ( ~ ? q-at-rbrace ? < a-empty-here > | ~ statement ) < a-labelled >
  | compound-statement
  | ';' < a-s-empty >
  | 'if' '(' expression < a-s-cond > ')' statement < a-s-then > [ 'else' statement < a-s-else > ]! < a-if >
  | 'while' '(' expression < a-s-cond > ')' statement < a-while >
  | 'do' statement < a-s-then > 'while' '(' expression < a-s-cond > ')' ';' < a-do >
  | 'for' '(' < a-for-open >
        ( ~ ? q-starts-type ? < a-for-top > declaration < a-for-decl >
        | ';'
        | ~ < a-for-expr0 > expression < a-for-expr > ';' < a-for-expr-end > )
        [ ~ ? q-not-semi ? expression < a-s-cond > ] ';'
        [ ~ ? q-not-rparen ? expression < a-for-step > ] ')' statement < a-for >
  | 'return' [ ~ ? q-not-semi ? expression < a-ret-expr > ] ';' < a-return >
  | 'break' ';' < a-break >
  | 'continue' ';' < a-continue >
  | 'goto' ( ? q-goto-ptr ? '*' < a-goto-ptr-node > expression < a-goto-ptr > | ~ < a-goto-node > ) ';' < a-goto >
  | 'switch' '(' expression < a-s-cond > ')' statement < a-switch >
  | 'case' < a-ast-mark > conditional-expression < a-case-value >
        [ ? q-case-range ? '...' < a-ast-mark > conditional-expression < a-case-range > ]! ':' < a-case-node >
        ( ~ ? q-at-rbrace ? < a-empty-here > | ~ statement ) < a-labelled >
  | 'default' ':' < a-default-node > ( ~ ? q-at-rbrace ? < a-empty-here > | ~ statement ) < a-labelled >
  | 'asm' { ~ ? q-asm-qual ? < a-adv > }
        ( ? q-asm-nop ? '(' < a-adv > ')' ';' < a-s-empty >
        | ? q-asm-barrier ? '(' balanced ')' ';' < a-asm-barrier >
        | ? q-asm-cpuid ? '(' < a-adv > ':' < a-cpuid0 >
              [ ~ ? q-cpuid-op ? < a-cpuid-out-con > '(' expression ')' < a-cpuid-out >
                  { ',' < a-cpuid-out-con > '(' expression ')' < a-cpuid-out > } ]
              [ ':' [ ~ ? q-cpuid-op ? < a-cpuid-in-con > '(' expression ')' < a-cpuid-in >
                        { ',' < a-cpuid-in-con > '(' expression ')' < a-cpuid-in > } ]
                    [ ':' balanced ] ] ')' ';' < a-cpuid >
        | '(' balanced ')' ';' < a-asm >
        | ~ ^ a-asm-bad ^ )
  | ~ ? q-declaration ? < a-s-declaration > declaration
  | ~ < a-s-expr0 > expression < a-s-expr > ';' < a-s-expr-end > ) ;
compound-statement = '{' < a-block-open >
    { ~ ? q-not-rbrace ? < a-block-item > statement < a-block-push > } '}' < a-block > ;

(* ---- attributes: GNU's, Microsoft's, C23's ---- *)
attributes = { ? q-at-attr-spec ? attribute-specifier }! ;
attribute-specifier =
    '__attribute__' '(' '(' gnu-attributes ')' ')'
  | '__declspec' '(' declspec-attributes ')'
  | 'wincc'
  | '__vectorcall' < a-vectorcall >
  | ~ c23-attributes ;
gnu-attributes = { ~ ? q-gnu-item ?
    ( ~ ? q-gnu-name ? < a-gnu-attr > < a-adv > | '(' balanced ')' | ~ < a-adv > ) } ;
declspec-attributes = { ~ ? q-declspec-item ?
    ( ~ ? q-declspec-name ? < a-declspec-attr > < a-adv > | '(' balanced ')' | ~ < a-adv > ) } ;
c23-attributes = '[' '[' < a-c23 > { ~ ? q-c23-item ?
    ( ~ ? q-c23-name ? < a-c23-attr > < a-adv >
    | ~ ? q-c23-open ? < a-c23-deeper >
    | ~ ? q-c23-close ? < a-c23-up >
    | ~ < a-adv > ) } ']' ']' ;
balanced = { ~ ? q-balanced ? balanced-token } ;
balanced-token = < a-deeper > balanced-token-in < a-shallower > ;
balanced-token-in = '(' balanced ')' | ~ < a-adv > ;

(* ---- declarations, [C23] A.2.2 ---- *)
declaration =
    ? q-at-static-assert ? static-assert-declaration < a-d-empty >
  | ~ < a-d-reset > declaration-specifiers < a-d-spec >
      ( ';' < a-d-empty >
      | ~ { ~ ? q-more-declarators ? < a-id-reset > declarator < a-id-decl > attributes
              [ 'asm' '(' < a-asm-str > ')' attributes < a-asm-reg > ] < a-declare >
              [ ? q-takes-init ? '=' < a-d-init-ty > initializer < a-d-init > ]
              ( ? q-definition ? < a-kr-open > kr-declarations < a-fn-open > compound-statement < a-fn-done >
              | ~ < a-d-push > ( ',' | ';' < a-done > | ~ ^ a-no-semi ^ ) ) }
          < a-d-end > ) ;
kr-declarations =
    { ~ ? q-kr-more ? declaration-specifiers < a-kr-base > < a-kr-next > declarator < a-kr-declared >
        { ',' < a-kr-next > declarator < a-kr-declared > } ';' } ;
static-assert-declaration =
    ( '_Static_assert' | 'static-assert23' < a-c23 > ) < a-sa0 >
    '(' < a-ast-mark > conditional-expression < a-sa-value > [ ',' < a-sa-msg > ] ')' ';' < a-sa-check > ;
declaration-specifiers = < a-ds0 > attributes < a-ds-dtls >
  { ~ ? q-ds-more ?
    ( '__extension__'
    | '_Thread_local' < a-tls >
    | 'thread23' < a-c23 > < a-tls >
    | 'constexpr23' < a-constexpr >
    | ( '_Alignas' | 'alignas23' < a-c23 > ) '('
          ( ~ ? q-starts-type ? type-name < a-al-type > | ~ < a-ast-mark > conditional-expression < a-al-const > ) ')' < a-alignas >
    | 'typedef' < a-typedef >
    | 'extern' < a-extern >
    | 'static' < a-static >
    | 'auto' < a-any >
    | 'register' < a-register >
    | 'inline' < a-inline >
    | '_Noreturn' < a-noreturn >
    | 'const' < a-const >
    | 'volatile' < a-volatile >
    | 'restrict' < a-restrict >
    | 'long' < a-long >
    | 'int64' < a-int64 >
    | 'signed' < a-signed >
    | 'unsigned' < a-unsigned >
    | '_Complex' < a-complex >
    | 'bool23' < a-bool23 >
    | '_BitInt' < a-c23 > '(' < a-ast-mark > conditional-expression < a-bit-value > ')'
    | '__int128' < a-int128 >
    | 'int32' < a-int32 >
    | 'int16' < a-int16 >
    | 'int8' < a-int8 >
    | ( '__typeof__' | 'typeof23' < a-c23 > ) '('
          ( ~ ? q-starts-type ? type-name < a-typeof-type > | ~ < a-ast-mark > expression < a-typeof-expr > ) ')' < a-typeof >
    | 'typeof-unqual23' < a-c23 > '('
          ( ~ ? q-starts-type ? type-name < a-typeof-type > | ~ < a-ast-mark > expression < a-typeof-expr > ) ')'
          < a-typeof-unqual >
    | 'void' < a-void >
    | 'char' < a-char-kw >
    | 'short' < a-short >
    | 'int' < a-int >
    | 'float' < a-float >
    | 'double' < a-double >
    | '_Bool' < a-bool >
    | 'struct' < a-struct > struct-specifier < a-tag-type >
    | 'union' < a-union > struct-specifier < a-tag-type >
    | 'enum' enum-specifier < a-tag-type >
    | IDENT < a-typedef-name > )
    attributes < a-ds-dtls > }! < a-ds-end > ;
struct-specifier = < a-st0 > attributes < a-st1 > [ IDENT < a-st-tag > ]!
    ( ? q-at-lbrace ? '{' < a-st-define > < a-deeper > { ~ ? q-in-struct ? struct-declaration } < a-shallower > '}'
          < a-st-attrs > attributes < a-st-layout >
    | ~ < a-st-forward > ) ;
struct-declaration =
    ? q-at-static-assert ? static-assert-declaration
  | ~ < a-sd0 > declaration-specifiers < a-sd1 >
      ( ';' < a-sd-anon >
      | ~ { ~ ? q-more-members ? < a-m0 >
              ( ~ ? q-at-colon ? < a-m-unnamed > | ~ < a-m-declare > declarator < a-m-named > )
              [ ':' < a-ast-mark > conditional-expression < a-m-bits > ] attributes < a-m-push >
              ( ',' | ';' < a-done > | ~ ^ a-no-semi ^ ) } ) ;
enum-specifier = attributes [ IDENT < a-en-tag > ]! attributes
    [ ? q-enum-base ? ':' < a-c23 > declaration-specifiers < a-en-fixed > ]
    ( ? q-at-lbrace ? '{' < a-en-define >
          { ~ ? q-not-rbrace ? ( IDENT < a-en-name > | ~ ^ a-bad-enumerator ^ ) attributes [ '=' < a-ast-mark > conditional-expression < a-en-value > ]
              < a-en-item > ( ',' | ~ < a-need-rbrace > ) }
          '}' < a-en-end >
    | ~ < a-en-forward > ) ;

(* ---- declarators, [C23] 6.7.6 ---- *)
declarator = < a-deeper > declarator-in < a-shallower > ;
declarator-in = attributes
    { '*' < a-ptr > { ? q-at-qual ? ( 'const' < a-ptr-const > | 'volatile' < a-ptr-volatile >
                                    | 'restrict' < a-ptr-restrict > | ~ attribute-specifier ) }! < a-ptr-end > }!
    ( ? q-at-nested ? '(' < a-nest > declarator ')' < a-nest-end >
    | ~ [ ~ ? q-at-name ? ( IDENT < a-decl-name > | ~ < a-decl-word > ) attributes ] < a-sfx > suffixes < a-named > ) ;
suffixes = < a-deeper > suffixes-in < a-shallower > ;
suffixes-in =
    ? q-at-lbracket ? '[' { ~ ? q-array-qual ? < a-adv > }
        [ ~ ? q-not-rbracket ? ( ~ ? q-star-bound ? '*' | ~ < a-ast-mark > assignment-expression < a-arr-bound > ) ]
        ']' < a-sfx-next > suffixes < a-array >
  | '(' < a-fn > parameter-list < a-fn-ty > suffixes < a-fn-end >
  | ~ < a-sfx-base > ;
parameter-list = < a-pl0 >
    ( ')' < a-pl-empty >
    | ~ ? q-void-only ? 'void' ')' < a-pl-void >
    | ~ ? q-identifier-list ? { ~ ? q-more-params ? IDENT < a-kr-name > ( ',' | ~ < a-done > ) }
        < a-pl-restore > ')' < a-pl-fn >
    | ~ { ~ ? q-more-params ?
            ( '...' < a-variadic >
            | ~ < a-param0 > attributes < a-param-type > declaration-specifiers < a-param-declare >
                declarator < a-param-ty > attributes < a-param > ( ',' | ~ < a-done > ) ) }
        < a-pl-restore > ')' < a-pl-fn > ) ;
type-name = < a-deeper > type-name-in < a-shallower > ;
type-name-in = < a-tn0 > declaration-specifiers < a-tn > declarator < a-tn-end > ;
initializer = < a-deeper > initializer-in < a-shallower > ;
initializer-in =
    '{' ( ~ ? q-empty-scalar ? '}' < a-zero >
        | ~ ? q-flat-rawinit ? < a-flat-rawinit >
        | ~ < a-list0 >
            { ~ ? q-in-init ? < a-item0 >
                { ~ ? q-at-desig ? < a-desig0 >
                    ( '[' < a-desig-check > < a-ast-mark > conditional-expression < a-desig-value > ']' < a-desig-index >
                    | '.' < a-desig-member > ) < a-desig-link > }
                (* GNU's old form, name: value *)
                [ ~ ? q-old-desig ? < a-desig0 > < a-desig-member > ':' < a-desig-link > < a-desig-colon > ]
                ( ? q-has-desig ? ( ? q-colon-desig ? < a-desig-set > | ~ '=' < a-desig-set > ) | ~ < a-element > )
                < a-item-init > initializer < a-item > ( ',' | ~ < a-need-rbrace > ) }
            '}' < a-list > )
  | ~ assignment-expression < a-init-expr > ;
"))

(macrolet ((g ()
             `(ebnf:defgrammar cg
                (:prefix "cg")
                (:start translation-unit)
                (:peek cg-la)
                (:next cg-advance)
                (:fail cg-mismatch)
                (:tokens ("IDENT" +g-ident+) ("NUMBER" +g-number+) ("CHARACTER" +g-character+) ("STRING" +g-string+))
                (:literals
                 ;; the words and punctuators of clex.lisp, each by its first spelling
                 ,@(loop for (name text) in *g-words* collect `(,text ,(g-const name)))
                 ,@(loop for (name text) in (append *g-c23* *g-win*)
                         collect `(,(string-downcase (symbol-name name)) ,(g-const name))))
                (:locals
                 ("expression" (t0 (ps i)) (l 0))
                 ("assignment-expression" (t0 (ps i)) (l 0) (op 0))
                 ("conditional-expression" (t0 (ps i)) (l 0) (a 0))
                 ("logical-or-expression" (t0 (ps i)) (l 0) (op 0))
                 ("cast-expression-in" (t0 (ps i)) (ty 0) (n 0))
                 ("unary-expression" (t0 (ps i)) (ty 0) (n 0) (op 0) (mn0 0) (ml0 0) (ms0 0))
                 ("primary-expression" (t0 (ps i)) (len 0 (signed-byte 64)) (cp 0) (n 0) (pick 0) (mn0 0) (ml0 0) (ms0 0))
                 ("postfix-tail" (n *n0*) (t0 *pt0*) (e 0) (mk 0) (ft 0) (k 0))
                 ("statement-in" (at0 0) (t0 0) (n 0) (c 0) (a 0) (b 0) (sc 0) (v 0 (signed-byte 64)) (mn0 0) (ml0 0) (ms0 0)
                  (cp-ok 0) (cp-reg 0) (cp-leaf 0) (cp-sub 0) (cp-a 0) (cp-b 0) (cp-c 0) (cp-d 0))
                 ("compound-statement" (t0 (ps i)) (mk (lmark)) (sc 0))
                 ("gnu-attributes")
                 ("c23-attributes" (c23depth 0))
                 ("declaration-specifiers"
                  (nlong 0) (nsigned 0) (nunsigned 0) (ncomplex 0) (base -1 (signed-byte 32)) (q 0) (any 0)
                  (bitn 0 (signed-byte 64)) (ty 0) (stc 0) (reg 0) (tls 0) (inl 0) (noret 0) (cexpr 0) (align 0)
                  (v 0 (signed-byte 64)) (mn0 0) (ml0 0) (ms0 0))
                 ("static-assert-declaration" (t0 0) (v 0 (signed-byte 64)) (mtok 0) (mlen 0) (mn0 0) (ml0 0) (ms0 0))
                 ("struct-specifier"
                  (kind *skind*) (tag 0) (ty 0) (s 0) (spack (pp-pack-at (ps i))) (save-al (ps align))
                  (save-pk (ps packed) (unsigned-byte 8)) (save-attr (ps attr) (unsigned-byte 8))
                  (salign (ps dalign)) (spacked 0 (unsigned-byte 8)) (mk 0))
                 ("struct-declaration" (dty 0) (dal 0) (dpk 0 (unsigned-byte 8)) (dattr 0 (unsigned-byte 8))
                  (name 0) (fty 0) (fw 0) (done 0) (ty0 *st-ty*) (mn0 0) (ml0 0) (ms0 0))
                 ("enum-specifier" (tag 0) (ty 0) (s 0) (fixed 0) (v 0 (signed-byte 64)) (neg 0) (name 0) (mn0 0) (ml0 0) (ms0 0))
                 ("declarator-in" (base *d-base*) (want *d-want*) (named *d-named*) (name 0) (ntok 0) (q 0) (end 0))
                 ("suffixes-in" (base *sfx-base*) (want *sfx-want*) (n -1 (signed-byte 64)) (ty 0) (mn0 0) (ml0 0) (ms0 0))
                 ("parameter-list" (ret *pl-ret*) (want *pl-want*) (saved-attr 0) (variadic 0) (np 0) (mk 0)
                  (ty 0) (pty 0) (name 0) (nt 0) (done 0))
                 ("type-name-in" (save-attr (ps attr) (unsigned-byte 8)))
                 ("initializer-in" (t0 (ps i)) (ty *init-ty*) (mk 0) (pos 0) (end 0) (at (ct-unqual *init-ty*))
                  (et 0) (desig 0) (last 0) (cur 0) (dn 0) (ix 0 (signed-byte 64)) (colon 0) (raw-n 0) (mn0 0) (ml0 0) (ms0 0))
                 ("declaration" (top *top*) (t0 (ps i)) (mk (lmark)) (dty 0) (stc 0) (dreg 0) (tls 0) (dinl 0)
                  (noret 0) (cexpr 0) (spec-attr 0) (spec-align 0) (done 0) (isfn 0) (name 0) (asm-name 0)
                  (nt 0) (ty 0) (s 0) (dn 0) (np 0) (dt0 0) (isdef 0) (takes 0) (fn 0) (fsc 0) (mkp 0) (kept 0))
                 ("kr-declarations" (kbase 0)))
                (:text ,*c-grammar*))))
  (g))
