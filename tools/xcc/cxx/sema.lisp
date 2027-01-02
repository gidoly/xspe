;;;; sema.lisp - what the C++ grammar asks: contexts, name classification, predicates and actions
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; C++ cannot be parsed from its tokens alone. A predicate here answers from the token kinds, from the
;;;; matching bracket, and from the name table (names.lisp): never from a type. CX-MARK and CX-RESET take
;;;; back every effect of a trial: the tokens, the tree, the contexts and the names.

(in-package :xcc.cxx)

;;; ---- idiomatic parser DSL macros ----------------------------------------------------------------

(defmacro kcase (key &rest clauses)
  "a CASE on token kinds: the keys are the constants' values"
  `(case ,key
     ,@(loop for (keys . body) in clauses
             collect (cons (cond ((eq keys 't) 't)
                                 ((consp keys) (mapcar #'symbol-value keys))
                                 (t (list (symbol-value keys))))
                           body))))

(defmacro defslots (wide-const prefix &rest specs)
  "declare numbered slot constants +PREFIX-NAME+ (0..N-1) and WIDE-CONST = N"
  `(progn
     (defconstant ,wide-const ,(length specs))
     ,@(loop for spec in specs for i from 0
             for name = (if (consp spec) (first spec) spec)
             for doc = (if (consp spec) (second spec) nil)
             for sym = (intern (format nil "+~A-~A+" (string-upcase (string prefix)) (string-upcase (string name)))
                               :xcc.cxx)
             collect (if doc `(defconstant ,sym ,i ,doc) `(defconstant ,sym ,i)))))

(defmacro defflags (prefix &rest specs)
  "declare power-of-two bitmask constants +PREFIX-NAME+"
  `(progn
     ,@(loop for spec in specs for i from 0
             for name = (if (consp spec) (first spec) spec)
             for doc = (if (consp spec) (second spec) nil)
             for sym = (intern (format nil "+~A-~A+" (string-upcase (string prefix)) (string-upcase (string name)))
                               :xcc.cxx)
             collect (if doc `(defconstant ,sym ,(ash 1 i) ,doc) `(defconstant ,sym ,(ash 1 i))))))

(defmacro def-tok-class (name &rest kinds)
  "declare a token-kind membership predicate NAME(k)"
  `(defun ,name (k)
     (declare (type (unsigned-byte 32) k))
     ,(if (<= (length kinds) 4)
          `(or ,@(loop for kd in kinds collect `(= k ,kd)))
          `(kcase k (,kinds t) (t nil)))))

(defmacro def-contextual-words (fn-name &rest specs)
  "declare symbolic contextual-word IDs +CW-NAME+ and matcher FN-NAME(tok id)"
  `(progn
     ,@(loop for (name nil) in specs for i from 0
             collect `(defconstant ,(intern (format nil "+CW-~A+" (string-upcase (string name))) :xcc.cxx) ,i))
     (defun ,fn-name (i text-id)
       (declare (type (unsigned-byte 32) i text-id))
       (and (= (tk i) +k-ident+)
            (let ((s (sym-at i)))
              (declare (type (unsigned-byte 32) s))
              (case text-id
                ,@(loop for (nil text) in specs for i from 0
                        collect `((,i) (name-is s ,text)))
                (t nil)))))))

(defmacro def-flag-actions (&rest specs)
  "declare zero-arg grammar actions that set or clear a context flag"
  `(progn
     ,@(loop for (name op flag) in specs
             collect `(defun ,name () (,op ,flag)))))

(defmacro def-cur-preds (&rest specs)
  "declare lookahead predicates on (cur) / (nxt)"
  `(progn
     ,@(loop for spec in specs
             collect (destructuring-bind (name op tok &optional next-tok) spec
                       (cond (next-tok
                              `(defpred ,name (and (,op (cur) ,tok) (= (nxt) ,next-tok))))
                             ((eq op 'next=)
                              `(defpred ,name (= (nxt) ,tok)))
                             (t `(defpred ,name (,op (cur) ,tok))))))))

;;; ---- the context stack ---------------------------------------------------------------------------

(defconstant +cx-cap+ 4096 "the nested contexts: the guard of the source's nesting")
(defslots +cx-wide+ x
  flags
  (q "the qualifier of the qualified name being read")
  (lname "its last name")
  (lkind "1 an identifier, 2 a destructor, 3 an operator")
  lbits
  lmember
  (dname "the declarator's name")
  dkind
  dqual
  (tscope "the members' scope of the named type")
  (pscope "the parameters' scope of the function declarator")
  (dpushed "the scopes that a qualified declarator name opened")
  (cname "a class head's name")
  cq
  (aux "an alias's name, an operator's first token")
  (prev "the name before the last ::")
  (depth "in a namespace's context, the scope depth outside it"))

(defarray *cx* (* +cx-cap+ +cx-wide+))
(defvar *ncx* 0 "the current context")
(declaim (type (unsigned-byte 32) *ncx*))

(defmacro cxf (slot) `(aref *cx* (+ (* *ncx* +cx-wide+) ,slot)))

(defflags f
  (nogt "> closes a template argument list")
  (abstract "a declarator with no name")
  (tmpl "a template head waits for its declaration's name")
  typedef
  friend
  (seen "a type specifier has come")
  (func "the declarator declares a function")
  (named "nothing came between the name and here")
  ptr
  (member "the next name follows . or ->")
  typeonly
  (dep "the named type is dependent")
  (classhead "in a class head, where a name's < is its argument list's")
  (args "the last name had template arguments")
  (tmplkw "the last name followed the word template")
  param
  inline
  scoped)

(defun has (f) (declare (type (unsigned-byte 32) f)) (/= (logand (cxf +x-flags+) f) 0))
(defun set-f (f) (declare (type (unsigned-byte 32) f)) (setf (cxf +x-flags+) (logior (cxf +x-flags+) f)))
(defun clear-f (f)
  (declare (type (unsigned-byte 32) f))
  (setf (cxf +x-flags+) (logandc2 (cxf +x-flags+) f)))

;;; ---- the state of a parse -----------------------------------------------------------------------

(defvar *fatal* 0 "0, or the capacity that is full: every token then reads as the end")
(defvar *sticky* 0 "the refusal at the farthest token, also of a trial that was taken back")
(defvar *sticky-tok* 0)
(defvar *fail-pos* 0)
(defvar *fail-id* 0)
(defvar *dfail* 0 "a deferred body has failed: keep where")
(defvar *nop* 0)
(defvar *ndef* 0)
(defvar *npool* 0)
(defvar *ncls* 0 "the classes being defined")
(defvar *resets* 0)
(declaim (type (unsigned-byte 32) *fatal* *sticky* *sticky-tok* *fail-pos* *fail-id* *dfail* *nop* *ndef*
               *npool* *ncls* *resets*))

(defun refuse (why)
  (declare (type (unsigned-byte 32) why))
  (refuse-tok why *pos*)
  (when (or (= *sticky* 0) (>= *pos* *sticky-tok*))
    (setq *sticky* why *sticky-tok* *pos*)))

;;; ---- the lexer's hooks --------------------------------------------------------------------------

(defun tk (i)
  "the kind of token I, the end past the last"
  (declare (type (unsigned-byte 32) i))
  (if (< i *ntk*) (aref *tk-kind* i) +k-eof+))

(defun cur () (if (/= *fatal* 0) +k-eof+ (tk *pos*)))   ; a full capacity ends every loop
(defun nxt () (if (/= *fatal* 0) +k-eof+ (tk (+ *pos* 1))))
(defun match-of (i) (declare (type (unsigned-byte 32) i)) (if (< i *ntk*) (aref *tk-match* i) 0))
(defun joint (i) (declare (type (unsigned-byte 32) i)) (and (< i *ntk*) (/= (aref *tk-flags* i) 0)))
(defun sym-at (i)
  (declare (type (unsigned-byte 32) i))
  (let ((p (aref *tk-pp* i)))
    (declare (type (unsigned-byte 32) p))
    (if (>= p +tk-pp-packed+) (logand p #xFFFFF) (xcc::tk xcc::sym p))))

(def-contextual-words is-word
  (final "final")
  (override "override")
  (import "import")
  (module "module"))

(defun cx-peek (i)
  (declare (type (unsigned-byte 32) i))
  (if (/= *fatal* 0) +k-eof+ (tk (+ *pos* i))))

(defun cx-next () (when (< *pos* *ntk*) (setq *pos* (+ *pos* 1))))

(defun cx-fail (id)
  (declare (type (unsigned-byte 32) id))
  (when (and (= *dfail* 0) (or (> *pos* *fail-pos*) (and (= *pos* *fail-pos*) (> (g-expected-count id) 0))))
    (setq *fail-pos* *pos* *fail-id* id)))

;;; ---- trials --------------------------------------------------------------------------------------

;; With (:commit cx-commit) in defgrammar, *ck* is a true LIFO stack of active trial parses
;; rather than a monotonic log, shrinking its footprint from 42 MiB to 544 KiB.
(defconstant +ck-cap+ 4096)

(defmacro defcheckpoint (mark-fn reset-fn commit-fn vars)
  "generate checkpoint array and symmetric save/restore/commit functions from one state list"
  (let* ((nvars (length vars))
         (mkop-slot nvars)
         (cx-off (+ nvars 1))
         (wide (+ cx-off (symbol-value '+cx-wide+))))
    `(progn
       (defconstant +ck-wide+ ,wide)
       (defarray *ck* (* +ck-cap+ +ck-wide+))
       (defun ,mark-fn ()
         "a checkpoint of every effect -> its place on the trial stack"
         (cond ((>= *nck* +ck-cap+) (refuse +why-trials+) (setq *fatal* +why-trials+) (- +ck-cap+ 1))
               (t (let ((b (* *nck* +ck-wide+)) (m *nck*))
                    (declare (type (unsigned-byte 32) b m))
                    (setf ,@(loop for v in vars for i from 0
                                  append `((aref *ck* ,(if (= i 0) 'b `(+ b ,i))) ,v))
                          (aref *ck* (+ b ,mkop-slot)) (if (> *nmk* 0) (aref *mk-op* (- *nmk* 1)) 0))
                    (dotimes (k +cx-wide+) (setf (aref *ck* (+ b ,cx-off k)) (cxf k)))
                    (setq *nck* (+ m 1))
                    m))))
       (defun ,reset-fn (m)
         (declare (type (unsigned-byte 32) m))
         (let ((b (* m +ck-wide+)))
           (declare (type (unsigned-byte 32) b))
           (setq ,@(loop for v in vars for i from 0
                         unless (eq v '*nundo*)
                         append `(,v (aref *ck* ,(if (= i 0) 'b `(+ b ,i))))))
           (undo-to (aref *ck* (+ b ,(position '*nundo* vars))))
           (when (> *nmk* 0) (setf (aref *mk-op* (- *nmk* 1)) (aref *ck* (+ b ,mkop-slot))))
           (dotimes (k +cx-wide+) (setf (cxf k) (aref *ck* (+ b ,cx-off k))))
           (setq *nck* (+ m 1) *resets* (+ *resets* 1))
           (when (> *resets* (+ (* 16 *ntk*) 4096))
             (refuse +why-trials+)
             (setq *fatal* +why-trials+))))
       (defun ,commit-fn (m)
         "release checkpoint M and any nested checkpoints when an ordered choice settles"
         (declare (type (unsigned-byte 32) m))
         (when (< m *nck*) (setq *nck* m))
         (when (= *nck* 0) (setq *nundo* 0))))))

(defcheckpoint cx-mark cx-reset cx-commit
  (*pos* *sp* *nmk* *nnodes* *nlst* *ncv* *nundo* *nss* *ncx*
   *nscopes* *nlinks* *nop* *ndef* *ncls* *why* *npool*))

;;; ---- contexts ------------------------------------------------------------------------------------

(defun cx-push (flags)
  "a new context with FLAGS and no names"
  (declare (type (unsigned-byte 32) flags))
  (if (>= *ncx* (- +cx-cap+ 1))
      (progn (refuse +why-too-deep+) (setq *fatal* +why-too-deep+))
      (progn (setq *ncx* (+ *ncx* 1))
             (dotimes (k +cx-wide+) (setf (cxf k) 0))
             (setf (cxf +x-flags+) flags))))

(defun cx-pop () (when (> *ncx* 0) (setq *ncx* (- *ncx* 1))))
(defun cx-free () "inside brackets > is an operator again" (cx-push 0))
(defun cx-keep () (cx-push (logand (cxf +x-flags+) +f-nogt+)))
(defun cx-targs () (set-f +f-args+) (cx-push +f-nogt+))
(defun cx-targs-typeonly () (set-f +f-args+) (cx-push (logior +f-nogt+ +f-typeonly+)))
(defun cx-typeonly () (cx-push (logior (logand (cxf +x-flags+) +f-nogt+) +f-typeonly+)))

(defun ds-open ()
  "the specifiers and declarators of one declaration: a waiting template head is its own"
  (let ((tm (logand (cxf +x-flags+) +f-tmpl+)) (keep (logand (cxf +x-flags+) (logior +f-nogt+ +f-typeonly+))))
    (declare (type (unsigned-byte 32) tm keep))
    (clear-f +f-tmpl+)
    (cx-push (logior tm keep))))

(defun ds-close ()
  (let ((s (cxf +x-tscope+)) (d (logand (cxf +x-flags+) +f-dep+)))
    (declare (type (unsigned-byte 32) s d))
    (cx-pop)
    (setf (cxf +x-tscope+) s)
    (clear-f +f-dep+)
    (set-f d)))

(defun f-abstract ()
  "a type-id: no name, and a waiting template head is not for it"
  (set-f +f-abstract+)
  (when (and (has +f-tmpl+) (> *ncx* 0))
    (clear-f +f-tmpl+)
    (setq *ncx* (- *ncx* 1))
    (set-f +f-tmpl+)
    (setq *ncx* (+ *ncx* 1))))

(defun d-open ()
  (let ((f (logand (cxf +x-flags+)
                   (logior +f-tmpl+ +f-typedef+ +f-friend+ +f-seen+ +f-abstract+ +f-dep+ +f-param+ +f-nogt+)))
        (s (cxf +x-tscope+)))
    (declare (type (unsigned-byte 32) f s))
    (cx-push f)
    (setf (cxf +x-tscope+) s)))

(defun d-close ()
  (dotimes (k (cxf +x-dpushed+)) (scope-pop))
  (let ((s (cxf +x-tscope+)) (d (logand (cxf +x-flags+) +f-dep+)))
    (declare (type (unsigned-byte 32) s d))
    (cx-pop)
    (setf (cxf +x-tscope+) s)
    (set-f d)))

;;; ---- scanning ------------------------------------------------------------------------------------

(defconstant +scan-max+ 20000 "the tokens that one look ahead may pass")

(defun skip-angles (m)
  "past the > that closes the < at token M, or 0 when none does"
  (declare (type (unsigned-byte 32) m))
  (let ((j m) (depth 0) (r 0) (done 0) (steps 0))
    (declare (type (unsigned-byte 32) j depth r done steps))
    (loop while (= done 0)
          do (let ((k (tk j)))
               (declare (type (unsigned-byte 32) k))
               (cond ((= k +k-lt+)
                      (let ((p (if (> j 0) (tk (- j 1)) 0)))
                        (declare (type (unsigned-byte 32) p))
                        (when (or (= j m) (= p +k-ident+) (= p +k-template+) (= p +k-static-cast+))
                          (setq depth (+ depth 1))))
                      (setq j (+ j 1)))
                     ((= k +k-gt+)
                      (if (and (joint j) (= (tk (+ j 1)) +k-eq+))
                          (setq j (+ j 2))
                          (progn
                            (setq depth (- depth 1) j (+ j 1))
                            (when (= depth 0) (setq r j done 1)))))
                     ((or (= k +k-lparen+) (= k +k-lbracket+) (= k +k-lbrace+))
                      (setq j (+ (match-of j) 1)))
                     ((or (= k +k-rparen+) (= k +k-rbracket+) (= k +k-rbrace+) (= k +k-semi+) (= k +k-eof+))
                      (setq done 1))
                     (t (setq j (+ j 1))))
               (setq steps (+ steps 1))
               (when (> steps +scan-max+) (setq done 1))))
    r))

(defvar *qn-end* 0)
(defvar *qn-kind* 0 "0 no name, 1 an identifier, 2 operator, 3 ~, 4 a member pointer's ::*")
(defvar *qn-sym* 0)
(defvar *qn-bits* 0)
(defvar *qn-prev* 0)
(defvar *qn-dep* 0)
(defvar *qn-mem* 0)
(declaim (type (unsigned-byte 32) *qn-end* *qn-kind* *qn-sym* *qn-bits* *qn-prev* *qn-dep* *qn-mem*))

(defun skip-pack-index (j)
  "if token J starts a C++26 pack index ...[expr], return the token past ], else J"
  (declare (type (unsigned-byte 32) j))
  (if (and (= (tk j) +k-ellipsis+) (= (tk (+ j 1)) +k-lbracket+))
      (+ (match-of (+ j 1)) 1)
      j))

(defun qn-scan (i)
  "the qualified name at token I, looked up: the *QN-...* variables"
  (declare (type (unsigned-byte 32) i))
  (setq *qn-kind* 0 *qn-sym* 0 *qn-bits* 0 *qn-prev* 0 *qn-dep* 0 *qn-mem* 0)
  (let ((j i) (q 0) (done 0) (forced 0))
    (declare (type (unsigned-byte 32) j q done forced))
    (when (= (tk j) +k-coloncolon+) (setq q +global+ j (+ j 1)))
    (loop while (= done 0)
          do (let ((k (tk j)))
               (declare (type (unsigned-byte 32) k))
               (cond
                 ((= k +k-template+) (setq forced 1 j (+ j 1)))
                 ((and (= k +k-decltype+) (= (tk (+ j 1)) +k-lparen+))
                  (let ((m (skip-pack-index (+ (match-of (+ j 1)) 1))))
                    (declare (type (unsigned-byte 32) m))
                    (if (= (tk m) +k-coloncolon+)
                        (setq q +dependent+ j (+ m 1))
                        (setq done 1))))
                 ((= k +k-ident+)
                  (let* ((s (sym-at j)) (bits (lookup q s)) (mem *found-member*) (m (+ j 1)))
                    (declare (type (unsigned-byte 32) s bits mem m))
                    ;; [basic.lookup.qual]/1: before ::, variables/functions/params are ignored
                    (when (and (= (logand bits (logior +nm-ty+ +nm-ns+ +nm-tmpl+)) 0)
                               (or (= (tk m) +k-coloncolon+) (= (tk m) +k-lt+)))
                      (let ((nb (lookup-nns q s)))
                        (declare (type (unsigned-byte 32) nb))
                        (when (/= nb 0) (setq bits nb mem *found-member*))))
                    (when (and (= (tk m) +k-lt+)
                               (or (/= (logand bits (logior +nm-tmpl+ +nm-concept+)) 0) (= forced 1)
                                   (and (= bits 0) (or (= q 0) (= q +in-member+)))))
                      (let ((e (skip-angles m)))
                        (declare (type (unsigned-byte 32) e))
                        (when (and (> e 0)
                                   (or (/= bits 0) (= forced 1) (= (tk e) +k-lparen+)
                                       (= (tk e) +k-coloncolon+)))
                          (setq m e))))
                    (let ((p (skip-pack-index m)))
                      (declare (type (unsigned-byte 32) p))
                      (when (/= p m)
                        (setq m p mem 0 bits (logior bits +nm-dep+))))
                    (cond ((and (= (tk m) +k-coloncolon+) (= (tk (+ m 1)) +k-star+))
                           (setq *qn-kind* 4 done 1 j m))
                          ((= (tk m) +k-coloncolon+)
                           (setq q (if (and (/= mem 0) (= (logand bits +nm-dep+) 0)) mem +dependent+)
                                 *qn-prev* s j (+ m 1) forced 0))
                          (t (setq *qn-kind* 1 *qn-sym* s *qn-bits* bits *qn-mem* mem done 1 j m)))))
                 ((= k +k-operator+) (setq *qn-kind* 2 done 1 j (+ j 1)))
                 ((= k +k-tilde+) (setq *qn-kind* 3 done 1 j (+ j 2)))
                 (t (setq done 1)))))
    (setq *qn-end* j *qn-dep* (if (= q +dependent+) 1 0))))

(def-tok-class simple-type-p
  +k-void+ +k-bool+ +k-char+ +k-char8+ +k-char16+ +k-char32+ +k-wchar+ +k-short+ +k-int+ +k-long+
  +k-signed+ +k-unsigned+ +k-float+ +k-double+ +k-auto+ +k-int128+ +k-complex+ +k-bfloat+)

(def-tok-class cv-p +k-const+ +k-volatile+ +k-restrict+)

(def-tok-class storage-p
  +k-typedef+ +k-friend+ +k-static+ +k-thread-local+ +k-extern+ +k-mutable+ +k-register+ +k-inline+
  +k-virtual+ +k-constexpr+ +k-consteval+ +k-constinit+ +k-explicit+)

(def-tok-class class-key-p +k-class+ +k-struct+ +k-union+ +k-enum+)

(defun attr-at (i)
  (declare (type (unsigned-byte 32) i))
  (let ((k (tk i)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +k-attribute+) (= k +k-alignas+)
        (and (= k +k-lbracket+) (= (tk (+ i 1)) +k-lbracket+)))))

(defun starts-type (i)
  "can a type-id start at token I"
  (declare (type (unsigned-byte 32) i))
  (let ((k (tk i)) (j i))
    (declare (type (unsigned-byte 32) k j))
    (cond ((or (simple-type-p k) (cv-p k) (class-key-p k) (= k +k-typename+) (= k +k-decltype+)
               (= k +k-typeof+) (= k +k-xform+))
           t)
          ((or (= k +k-attribute+) (= k +k-extension+))
           (if (= (tk (+ i 1)) +k-lparen+)
               (starts-type (+ (match-of (+ i 1)) 1))
               (starts-type (+ i 1))))
          ((or (= k +k-ident+) (= k +k-coloncolon+))
           (qn-scan j)
           (and (= *qn-kind* 1)
                (/= (tk *qn-end*) +k-dot+)
                (/= (tk *qn-end*) +k-arrow+)
                (or (type-bits-p *qn-bits*)
                    (and (/= (logand *qn-bits* +nm-concept+) 0)
                         (or (= (tk *qn-end*) +k-auto+) (= (tk *qn-end*) +k-decltype+)))
                    (and (= *qn-dep* 1) (has +f-typeonly+))
                    (and (= *qn-bits* 0) (/= *qn-prev* 0) (has +f-typeonly+))
                    ;; a qualified name that no lookup finds, before a name: a type of a base
                    ;; that is not searched
                    (and (= *qn-bits* 0) (/= *qn-prev* 0) (= (tk *qn-end*) +k-ident+)))))
          (t nil))))

(defun dependent-member-decl (i)
  "a dependent name that starts a declaration at namespace or class scope: typename may be left out there
   ([temp.res.general])"
  (declare (type (unsigned-byte 32) i))
  (let ((k (tk i)))
    (declare (type (unsigned-byte 32) k))
    (and (or (= k +k-ident+) (= k +k-coloncolon+))
         (let ((s (scope-kind)))
           (declare (type (unsigned-byte 32) s))
           (or (= s +sc-namespace+) (= s +sc-class+) (= s +sc-tparam+) (= s +sc-params+)))
         (progn (qn-scan i)
                (and (= *qn-kind* 1) (= *qn-dep* 1)
                     (let ((n (tk *qn-end*)))
                       (declare (type (unsigned-byte 32) n))
                       (or (= n +k-ident+) (= n +k-operator+) (= n +k-star+) (= n +k-amp+) (= n +k-ampamp+)
                           (= n +k-const+) (= n +k-volatile+) (= n +k-restrict+) (= n +k-coloncolon+))))))))

(defun starts-spec (i)
  (declare (type (unsigned-byte 32) i))
  (or (storage-p (tk i)) (starts-type i)))

(defun class-name-sym ()
  (let ((c (class-scope)))
    (declare (type (unsigned-byte 32) c))
    (if (= c 0) 0 (aref *sc-name* c))))

(defun ctor-at (i)
  "does a declarator that needs no type start at token I: a constructor, a destructor, a conversion
   function or a deduction guide"
  (declare (type (unsigned-byte 32) i))
  (let ((k (tk i)))
    (declare (type (unsigned-byte 32) k))
    (cond
      ((= k +k-tilde+) t)
      ((= k +k-operator+) (conversion-operator-at i))
      ((and (= k +k-ident+) (= (tk (+ i 1)) +k-lparen+) (/= (class-name-sym) 0)
            (= (sym-at i) (class-name-sym)) (/= (tk (+ i 2)) +k-star+) (/= (tk (+ i 2)) +k-amp+))
       t)
      ((or (= k +k-ident+) (= k +k-coloncolon+))
       (qn-scan i)
       (case *qn-kind*
         (3 t)
         (2 (conversion-operator-at (- *qn-end* 1)))
         (1
           (and (= (tk *qn-end*) +k-lparen+)
                (or (= *qn-sym* *qn-prev*)
                    ;; a deduction guide: a class template's name, a list, ->
                    (and (type-bits-p *qn-bits*) (/= (logand *qn-bits* +nm-tmpl+) 0)
                         (= (tk (+ (match-of *qn-end*) 1)) +k-arrow+)))))
         (t nil)))
      (t nil))))

(defun conversion-operator-at (i)
  "is operator at token I a conversion function's"
  (declare (type (unsigned-byte 32) i))
  (starts-type (+ i 1)))

(defun maybe-params (i)
  "may the ( at token I open a parameter list"
  (declare (type (unsigned-byte 32) i))
  (let ((k (tk (+ i 1))))
    (declare (type (unsigned-byte 32) k))
    (or (= k +k-rparen+) (= k +k-ellipsis+) (= k +k-this+) (attr-at (+ i 1)) (starts-spec (+ i 1))
        (dependent-member-decl (+ i 1)))))

(defun semis-ahead ()
  "the ; at depth 0 from here to the closing )"
  (let ((j *pos*) (n 0) (done 0))
    (declare (type (unsigned-byte 32) j n done))
    (loop while (= done 0)
          do (let ((k (tk j)))
               (declare (type (unsigned-byte 32) k))
               (cond ((or (= k +k-lparen+) (= k +k-lbracket+) (= k +k-lbrace+)) (setq j (+ (match-of j) 1)))
                     ((or (= k +k-rparen+) (= k +k-rbrace+) (= k +k-eof+)) (setq done 1))
                     (t (when (= k +k-semi+) (setq n (+ n 1)))
                        (setq j (+ j 1))))))
    n))

(def-tok-class compound-op-p +k-assignop+ +k-andeq+ +k-oreq+ +k-xoreq+)

(defun op-len (i)
  "the tokens of the binary or assignment operator at token I, 0 for none"
  (declare (type (unsigned-byte 32) i))
  (let ((k (tk i)))
    (declare (type (unsigned-byte 32) k))
    (cond ((= k +k-gt+)
           (cond ((not (joint i)) 1)
                 ((= (tk (+ i 1)) +k-eq+) 2)
                 ((and (joint (+ i 1)) (= (tk (+ i 2)) +k-eq+)) 3)
                 (t 2)))
          (t (kcase k
               ((+k-pipepipe+ +k-ampamp+ +k-pipe+ +k-caret+ +k-amp+ +k-eqeq+ +k-ne+ +k-spaceship+ +k-lt+
                 +k-le+ +k-shl+ +k-plus+ +k-minus+ +k-star+ +k-slash+ +k-percent+ +k-dotstar+
                 +k-arrowstar+ +k-eq+ +k-assignop+ +k-andeq+ +k-oreq+ +k-xoreq+ +k-comma+)
                1)
               (t 0))))))

;;; ---- predicates ----------------------------------------------------------------------------------

(defmacro defpred (name &body body)
  `(defun ,name () (if (progn ,@body) 1 0)))

(def-cur-preds
  (more /= +k-eof+)
  (at-inline-namespace next= +k-namespace+)
  (at-linkage next= +k-string+)
  (at-ns-alias next= +k-eq+)
  (at-ident = +k-ident+)
  (at-specialization next= +k-gt+)
  (at-asm-label = +k-asm+)
  (at-catch = +k-catch+)
  (at-lparen = +k-lparen+)
  (at-rparen = +k-rparen+)
  (at-lbrace = +k-lbrace+)
  (at-enum-base = +k-colon+)
  (at-pack = +k-ellipsis+)
  (at-pack-index = +k-ellipsis+ +k-lbracket+)
  (not-rparen /= +k-rparen+)
  (not-semi /= +k-semi+)
  (at-question = +k-question+)
  (not-colon /= +k-colon+)
  (at-array = +k-lbracket+)
  (at-delete-array = +k-lbracket+ +k-rbracket+)
  (at-not-operand /= +k-lbrace+)
  (at-comma-op = +k-comma+)
  (not-rbracket /= +k-rbracket+)
  (at-literal-suffix = +k-ident+)
  (not-gt /= +k-gt+)
  (at-decltype-auto = +k-auto+ +k-rparen+)
  (at-label = +k-ident+ +k-colon+)
  (at-semi = +k-semi+)
  (at-template = +k-template+)
  (at-try = +k-try+)
  (at-label-address = +k-ampamp+ +k-ident+))

(defpred more-member (and (/= (cur) +k-rbrace+) (/= (cur) +k-eof+)))
(defpred at-explicit-instantiation
  (or (and (= (cur) +k-template+) (/= (nxt) +k-lt+))
      (and (= (cur) +k-extern+) (= (nxt) +k-template+))))
(defpred at-module
  (and (or (is-word *pos* +cw-import+) (is-word *pos* +cw-module+))
       (= (lookup 0 (sym-at *pos*)) 0)
       (let ((k (nxt)))
         (declare (type (unsigned-byte 32) k))
         (or (= k +k-ident+) (= k +k-semi+) (= k +k-string+) (= k +k-lt+) (= k +k-colon+)))))
(defpred at-alias (or (= (nxt) +k-eq+) (= (nxt) +k-lbracket+) (= (nxt) +k-attribute+)))
(defpred at-type-param
  (and (or (= (cur) +k-class+) (= (cur) +k-typename+))
       (let ((k (nxt)))
         (declare (type (unsigned-byte 32) k))
         (or (= k +k-ellipsis+) (= k +k-comma+) (= k +k-gt+) (= k +k-eq+)
             (and (= k +k-ident+)
                  (let ((n (tk (+ *pos* 2))))
                    (declare (type (unsigned-byte 32) n))
                    (or (= n +k-comma+) (= n +k-gt+) (= n +k-eq+))))))))
(defpred at-constrained-param
  (and (or (= (cur) +k-ident+) (= (cur) +k-coloncolon+))
       (progn (qn-scan *pos*)
              (and (= *qn-kind* 1) (/= (logand *qn-bits* +nm-concept+) 0)
                   (/= (tk *qn-end*) +k-auto+) (/= (tk *qn-end*) +k-decltype+)))))
(defpred at-binding
  (or (and (= (cur) +k-lbracket+) (/= (nxt) +k-lbracket+))
      (and (or (= (cur) +k-amp+) (= (cur) +k-ampamp+)) (= (nxt) +k-lbracket+) (/= (tk (+ *pos* 2)) +k-lbracket+))))
(defpred spec-ok (or (has +f-seen+) (ctor-at *pos*)))
(defun defaulted-end (i)
  "if token I is default or delete [(\"reason\"...)], return token index past it, else 0"
  (declare (type (unsigned-byte 32) i))
  (let ((k (tk i)))
    (declare (type (unsigned-byte 32) k))
    (cond ((= k +k-default+) (+ i 1))
          ((= k +k-delete+)
           (if (= (tk (+ i 1)) +k-lparen+)
               (+ (match-of (+ i 1)) 1)
               (+ i 1)))
          (t 0))))

(defpred at-fn-body
  (and (has +f-func+) (not (has +f-typedef+))
       (let ((k (cur)))
         (declare (type (unsigned-byte 32) k))
         (or (= k +k-lbrace+) (= k +k-colon+) (= k +k-try+)
             (and (= k +k-eq+)
                  (let ((e (defaulted-end (+ *pos* 1))))
                    (declare (type (unsigned-byte 32) e))
                    (and (/= e 0) (= (tk e) +k-semi+))))))))
(defpred at-initializer
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +k-eq+) (= k +k-colon+)
        ;; a parenthesized or braced initializer follows a name: I(3); and I{3}; are expressions ([stmt.ambig])
        (and (or (= k +k-lparen+) (= k +k-lbrace+))
             (or (/= (cxf +x-dname+) 0) (/= (cxf +x-dkind+) 0))))))
(defpred at-defaulted
  (let ((e (defaulted-end *pos*)))
    (declare (type (unsigned-byte 32) e))
    (and (/= e 0) (or (= (tk e) +k-semi+) (= (tk e) +k-comma+)))))
(defpred comma-more (and (= (cur) +k-comma+) (/= (nxt) +k-rbrace+)))
(defpred at-designator
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +k-dot+)
        (and (= k +k-ident+) (= (nxt) +k-colon+))
        (and (= k +k-lbracket+) (= (tk (+ (match-of *pos*) 1)) +k-eq+)))))
(defpred defer-here
  (and (or (/= (class-scope) 0) (= *lazy-bodies* 1))
       (let ((k (cur)))
         (declare (type (unsigned-byte 32) k))
         (or (= k +k-lbrace+) (= k +k-colon+) (= k +k-try+)))))

(defun try-raw-braced ()
  "when *PRUNE-AST*=1 and the just-opened { ... } is a large (>64 tokens) flat numeric literal list,
   skip directly to its closing } and tag the open mark's op with #xFFFFFFFF (0 AST/stack nodes)"
  (when (and (= *prune-ast* 1) (> *pos* 0) (> *nmk* 0))
    (let ((end (match-of (- *pos* 1))))
      (declare (type (unsigned-byte 32) end))
      (when (and (> end (+ *pos* 64)) (< end *ntk*))
        (let ((j *pos*) (ok 1) (expect-val 1))
          (declare (type (unsigned-byte 32) j ok expect-val))
          (loop while (and (< j end) (= ok 1))
                do (let ((k (tk j)))
                     (declare (type (unsigned-byte 32) k))
                     (cond
                       ((= expect-val 1)
                        (when (or (= k +k-plus+) (= k +k-minus+) (= k +k-tilde+))
                          (setq j (+ j 1) k (tk j)))
                        (if (and (< j end) (= k +k-number+))
                            (setq j (+ j 1) expect-val 0)
                            (setq ok 0)))
                       (t
                        (if (= k +k-comma+)
                            (setq j (+ j 1) expect-val 1)
                            (setq ok 0))))))
          (when (= ok 1)
            (setf (aref *mk-op* (- *nmk* 1)) #xFFFFFFFF)
            (setq *pos* end)))))))
(defpred starts-type-here (starts-type *pos*))
(defpred at-attr (attr-at *pos*))
(defpred at-class-name
  (and (or (= (cur) +k-ident+) (= (cur) +k-coloncolon+))
       (not (and (is-word *pos* +cw-final+) (or (= (nxt) +k-lbrace+) (= (nxt) +k-colon+))))))
(defpred at-final (is-word *pos* +cw-final+))
(defpred at-class-body (or (= (cur) +k-lbrace+) (= (cur) +k-colon+)))
(defpred at-access
  (and (or (= (cur) +k-public+) (= (cur) +k-private+) (= (cur) +k-protected+)) (= (nxt) +k-colon+)))

(defun memptr-at (i)
  (declare (type (unsigned-byte 32) i))
  (and (or (= (tk i) +k-ident+) (= (tk i) +k-coloncolon+))
       (progn (qn-scan i) (= *qn-kind* 4))))

(defpred at-ptr-op
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +k-star+) (= k +k-amp+) (= k +k-ampamp+) (memptr-at *pos*))))
(defpred at-ptr-qual (or (cv-p (cur)) (attr-at *pos*)))
(defpred at-memptr-part
  (and (= (cur) +k-ident+)
       (or (= (nxt) +k-coloncolon+)
           (and (= (nxt) +k-lt+)
                (let ((e (skip-angles (+ *pos* 1))))
                  (declare (type (unsigned-byte 32) e))
                  (and (> e 0) (= (tk e) +k-coloncolon+)))))))

(defun template-here ()
  "is the < here the start of the template argument list of the name before it ([temp.names])"
  (and (= (cur) +k-lt+)
       (or (has +f-tmplkw+) (has +f-classhead+)
           (/= (logand (cxf +x-lbits+) (logior +nm-tmpl+ +nm-concept+)) 0)
           (and (= (cxf +x-lbits+) 0) (/= (cxf +x-lname+) 0)
                (let ((q (cxf +x-q+)) (e (skip-angles *pos*)))
                  (declare (type (unsigned-byte 32) q e))
                  (and (> e 0)
                       (or (and (= (tk e) +k-lparen+)
                                (or (= q 0) (and (= q +in-member+) (/= (aref *memt* (cxf +x-lname+)) 0))))
                           ;; x->base<T>::m, a base that is not searched
                           (and (= q +in-member+) (= (tk e) +k-coloncolon+)))))))))

(defpred at-targs (template-here))
(defpred at-operator-targs
  (and (= (cur) +k-lt+)
       (let ((e (skip-angles *pos*)))
         (declare (type (unsigned-byte 32) e))
         (and (> e 0) (= (tk e) +k-lparen+)))))

(defpred at-nested
  (and (= (cur) +k-lparen+)
       (let ((k (nxt)) (i (+ *pos* 1)))
         (declare (type (unsigned-byte 32) k i))
         (cond ((or (= k +k-star+) (= k +k-amp+) (= k +k-ampamp+) (= k +k-lparen+) (= k +k-attribute+)) t)
               ((or (= k +k-ident+) (= k +k-coloncolon+))
                (or (memptr-at i)
                    (and (not (has +f-abstract+)) (not (starts-type i)) (not (dependent-member-decl i)))))
               (t nil)))))

(defpred at-declid
  (and (not (has +f-abstract+))
       (let ((k (cur)))
         (declare (type (unsigned-byte 32) k))
         (or (= k +k-ident+) (= k +k-coloncolon+) (= k +k-operator+) (= k +k-tilde+) (= k +k-template+)
             (= k +k-decltype+)))))

(defun params-parse ()
  "do the tokens here parse as a parameter list: a trial, taken back ([dcl.ambig.res])"
  (let ((m (cx-mark)))
    (declare (type (unsigned-byte 32) m))
    (let ((ok (g-params)))
      (declare (type (unsigned-byte 32) ok))
      (cx-reset m)
      (cx-commit m)
      (= ok 1))))

(defpred at-suffix
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (and (= k +k-lbracket+) (/= (nxt) +k-lbracket+))
        (and (= k +k-lparen+) (maybe-params *pos*) (params-parse)))))

(defpred at-fn-qual
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (cv-p k) (= k +k-amp+) (= k +k-ampamp+) (= k +k-noexcept+) (= k +k-throw+) (attr-at *pos*))))
(defpred at-virt (or (is-word *pos* +cw-final+) (is-word *pos* +cw-override+) (attr-at *pos*)))
(defpred at-conjunction (or (= (cur) +k-ampamp+) (= (cur) +k-pipepipe+)))
(defpred at-consteval (or (= (cur) +k-consteval+) (= (cur) +k-bang+)))

(defpred at-ambiguous
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (and (not (or (storage-p k) (cv-p k) (class-key-p k)))
         (starts-type *pos*))))

(defpred at-block-declaration
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (storage-p k) (cv-p k) (class-key-p k) (simple-type-p k) (= k +k-using+) (= k +k-static-assert+)
        (= k +k-namespace+) (= k +k-asm+) (= k +k-label+)
        (and (= k +k-extension+) (starts-spec (+ *pos* 1)))
        (dependent-member-decl *pos*))))

(defpred at-init-statement (> (semis-ahead) 0))
(defpred at-cond-declaration (starts-spec *pos*))
(defpred at-range-for (= (semis-ahead) 0))
(defpred at-range-init (= (semis-ahead) 1))
(defpred at-comma (and (= (cur) +k-comma+) (/= (nxt) +k-ellipsis+)))
(defpred at-operand
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (not (or (= k +k-semi+) (= k +k-rparen+) (= k +k-rbracket+) (= k +k-rbrace+) (= k +k-comma+)
             (= k +k-colon+)))))
(defpred at-assign
  (let ((k (cur)) (n (op-len *pos*)))
    (declare (type (unsigned-byte 32) k n))
    (and (or (= k +k-eq+) (compound-op-p k) (and (= k +k-gt+) (= n 3) (not (has +f-nogt+))))
         (/= (tk (+ *pos* n)) +k-ellipsis+))))
(defpred at-binop
  (let ((k (cur)) (n (op-len *pos*)))
    (declare (type (unsigned-byte 32) k n))
    (and (> n 0) (< n 3) (/= k +k-eq+) (not (compound-op-p k)) (/= k +k-comma+)
         ;; > and >> close template argument lists when +f-nogt+ is set, but >= never does
         (not (and (= k +k-gt+) (has +f-nogt+) (not (and (joint *pos*) (= (nxt) +k-eq+)))))
         (/= (tk (+ *pos* n)) +k-ellipsis+))))
(defpred at-joint-gt (and (joint (- *pos* 1)) (= (cur) +k-gt+)))
(defpred at-joint-eq (and (joint (- *pos* 1)) (= (cur) +k-eq+)))
(defpred at-new (or (= (cur) +k-new+) (and (= (cur) +k-coloncolon+) (= (nxt) +k-new+))))
(defpred at-delete (or (= (cur) +k-delete+) (and (= (cur) +k-coloncolon+) (= (nxt) +k-delete+))))
(defpred at-cast (and (= (cur) +k-lparen+) (starts-type (+ *pos* 1))))
(defpred at-paren-type (and (= (cur) +k-lparen+) (starts-type (+ *pos* 1))))
(defpred at-cast-operand
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (simple-type-p k)
        (kcase k
          ((+k-ident+ +k-number+ +k-charlit+ +k-string+ +k-lparen+ +k-bang+ +k-tilde+ +k-star+ +k-amp+ +k-plus+
            +k-minus+ +k-inc+ +k-dec+ +k-lbracket+ +k-coloncolon+ +k-sizeof+ +k-alignof+ +k-this+ +k-true+
            +k-false+ +k-nullptr+ +k-new+ +k-delete+ +k-operator+ +k-decltype+ +k-typeid+ +k-noexcept+
            +k-static-cast+ +k-dynamic-cast+ +k-reinterpret-cast+ +k-const-cast+ +k-requires+ +k-typename+
            +k-ampamp+ +k-real+ +k-imag+ +k-extension+ +k-co-await+ +k-trait+ +k-va-arg+ +k-offsetof+
            +k-bit-cast+ +k-convertvector+)
           t)
          (t nil)))))
(defpred at-postfix
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (and (= k +k-lbracket+) (/= (nxt) +k-lbracket+))
        (and (= k +k-ellipsis+) (= (nxt) +k-lbracket+))
        (= k +k-lparen+) (= k +k-dot+) (= k +k-arrow+) (= k +k-inc+) (= k +k-dec+))))

(defpred id-ok
  "a type's name is no expression but before ( or {"
  (or (not (type-bits-p (cxf +x-lbits+)))
      (= (cur) +k-lparen+) (= (cur) +k-lbrace+)))
(defpred at-type-brace (and (= (cur) +k-lbrace+) (type-bits-p (cxf +x-lbits+))))
(defpred at-fold
  (let ((n (op-len *pos*)))
    (declare (type (unsigned-byte 32) n))
    (and (> n 0) (= (tk (+ *pos* n)) +k-ellipsis+))))
(defpred at-lambda-spec
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +k-mutable+) (= k +k-constexpr+) (= k +k-consteval+) (= k +k-static+) (= k +k-noexcept+)
        (attr-at *pos*))))
(defpred at-type-requirement
  (and (= (cur) +k-typename+)
       (progn (qn-scan (+ *pos* 1)) (= (tk *qn-end*) +k-semi+))))

(defpred at-nns
  (let ((k (cur)) (i *pos*))
    (declare (type (unsigned-byte 32) k i))
    (when (= k +k-template+) (setq i (+ i 1) k (tk i)))
    (cond ((and (= k +k-decltype+) (= (tk (+ i 1)) +k-lparen+))
           (= (tk (skip-pack-index (+ (match-of (+ i 1)) 1))) +k-coloncolon+))
          ((= k +k-ident+)
           (let ((j (+ i 1)))
             (declare (type (unsigned-byte 32) j))
             (when (= (tk j) +k-lt+)
               (let ((e (skip-angles j)))
                 (declare (type (unsigned-byte 32) e))
                 (when (and (> e 0) (or (= (tk e) +k-coloncolon+)
                                        (and (= (tk e) +k-ellipsis+) (= (tk (+ e 1)) +k-lbracket+))))
                   (setq j e))))
             (setq j (skip-pack-index j))
             (and (= (tk j) +k-coloncolon+) (/= (tk (+ j 1)) +k-star+))))
          (t nil))))

(defpred at-overloadable
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +k-new+) (= k +k-delete+) (= k +k-co-await+) (= k +k-string+)
        (and (not (starts-type *pos*)) (/= k +k-ident+) (/= k +k-coloncolon+)))))
(defpred at-conversion-ptr
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +k-star+) (= k +k-amp+) (= k +k-ampamp+) (memptr-at *pos*))))
(defpred at-targ-end
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +k-comma+) (= k +k-gt+) (= k +k-ellipsis+))))
(defpred is-named (has +f-named+))
(defpred at-cond-end
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +k-rparen+) (= k +k-semi+))))
(defpred at-placeholder
  (and (/= (logand (cxf +x-lbits+) +nm-concept+) 0)
       (or (= (cur) +k-auto+) (= (cur) +k-decltype+))))

;;; ---- names ---------------------------------------------------------------------------------------

(defun prev-sym () (if (> *pos* 0) (sym-at (- *pos* 1)) 0))

(defun q-start ()
  (let ((member (has +f-member+)))
    (clear-f (logior +f-member+ +f-tmplkw+ +f-args+))
    (setf (cxf +x-q+) (if member +in-member+ 0)
          (cxf +x-lname+) 0 (cxf +x-lkind+) 0 (cxf +x-lbits+) 0 (cxf +x-lmember+) 0 (cxf +x-prev+) 0)))
(defun q-global () (setf (cxf +x-q+) +global+))
(defun q-template () (set-f +f-tmplkw+))
(defun q-member () (set-f +f-member+))
(defun q-name ()
  (let* ((s (prev-sym)) (bits (lookup (cxf +x-q+) s)))
    (declare (type (unsigned-byte 32) s bits))
    (clear-f +f-args+)
    (setf (cxf +x-lname+) s (cxf +x-lkind+) 1 (cxf +x-lbits+) bits (cxf +x-lmember+) *found-member*)))
(defun q-nns-name ()
  (let* ((s (prev-sym)) (bits (lookup-nns (cxf +x-q+) s)))
    (declare (type (unsigned-byte 32) s bits))
    (clear-f +f-args+)
    (setf (cxf +x-lname+) s (cxf +x-lkind+) 1 (cxf +x-lbits+) bits (cxf +x-lmember+) *found-member*)))
(defun q-enter ()
  (setf (cxf +x-prev+) (cxf +x-lname+)
        (cxf +x-q+) (if (and (/= (cxf +x-lmember+) 0) (= (logand (cxf +x-lbits+) +nm-dep+) 0))
                        (cxf +x-lmember+)
                        +dependent+))
  (clear-f (logior +f-tmplkw+ +f-args+)))
(defun q-decltype () (setf (cxf +x-lname+) 0 (cxf +x-lmember+) 0 (cxf +x-lbits+) +nm-dep+))
(defun q-dtor () (setf (cxf +x-lkind+) 2 (cxf +x-lname+) 0 (cxf +x-lbits+) 0))
(defun q-operator () (setf (cxf +x-lkind+) 3 (cxf +x-lname+) 0 (cxf +x-lbits+) 0))

(defun named-type ()
  (set-f +f-seen+)
  (clear-f +f-dep+)
  (when (or (/= (logand (cxf +x-lbits+) +nm-dep+) 0) (= (cxf +x-q+) +dependent+))
    (set-f +f-dep+))
  (setf (cxf +x-tscope+) (if (has +f-dep+) 0 (cxf +x-lmember+))))

(defun push-scope-chain (s depth)
  "open the scopes around S that are not open, then S -> how many"
  (declare (type (unsigned-byte 32) s depth))
  (let ((n 0) (open 0))
    (declare (type (unsigned-byte 32) n open))
    (dotimes (i *nss*) (when (= (aref *ss* i) s) (setq open 1)))
    (when (and (= open 0) (/= s 0))
      (when (< depth 16) (setq n (push-scope-chain (aref *sc-parent* s) (+ depth 1))))
      (scope-push s)
      (setq n (+ n 1)))
    n))

(defun d-name ()
  (setf (cxf +x-dname+) (cxf +x-lname+) (cxf +x-dkind+) (cxf +x-lkind+) (cxf +x-dqual+) (cxf +x-q+))
  (set-f +f-named+)
  (let ((q (cxf +x-q+)))
    (declare (type (unsigned-byte 32) q))
    (when (and (/= q 0) (/= q +dependent+) (/= q +in-member+) (= (cxf +x-dpushed+) 0))
      (setf (cxf +x-dpushed+) (push-scope-chain q 0)))))

(defun f-ptr () (set-f +f-ptr+) (clear-f +f-named+))
(defun nest-enter () (clear-f +f-ptr+))
(defun nest-leave () (when (has +f-ptr+) (clear-f +f-named+)))
(defun array-suffix () (clear-f +f-named+))

(defun scope-enter (kind name)
  (declare (type (unsigned-byte 32) kind name))
  (let ((parent (decl-scope)) (s (scope-new kind name)))
    (declare (type (unsigned-byte 32) parent s))
    (setf (aref *sc-parent* s) parent)
    (scope-push s)))

(defun params-enter ()
  (let ((func (has +f-named+)))
    (clear-f +f-named+)
    (scope-enter +sc-params+ 0)
    (when (and func (not (has +f-func+)))
      (set-f +f-func+)
      (setf (cxf +x-pscope+) (scope-top)))
    ;; the parameters' contexts are of this one
    (cx-push 0)))
(defun params-leave () (cx-pop) (scope-pop))
(defun params-keep ()
  "the names of the list just read stay in scope: the scope around it links to it"
  (let ((s (scope-top)))
    (declare (type (unsigned-byte 32) s))
    (when (= (aref *sc-kind* s) +sc-params+) (cx-pop))
    (scope-pop)
    (link-add (scope-top) s)))

(defun block-enter () (scope-enter +sc-block+ 0))
(defun block-leave () (scope-pop))
(defun body-enter ()
  (let ((p (cxf +x-pscope+)))
    (declare (type (unsigned-byte 32) p))
    (scope-enter +sc-block+ 0)
    (link-add (scope-top) p)
    (cx-push 0)))
(defun body-leave () (cx-pop) (scope-pop))

(defun declare-here (scope name bits member)
  (declare (type (unsigned-byte 32) scope name bits member))
  (when (/= name 0)
    (declare-in scope name bits member)
    (when (and (/= (logand bits +nm-tmpl+) 0) (= (aref *sc-kind* scope) +sc-class+))
      (setf (aref *memt* name) 1))))

(defun tmpl-bit () (if (has +f-tmpl+) +nm-tmpl+ 0))

(defun declare ()
  "the declarator's name, declared before its initializer ([basic.scope.pdecl])"
  (when (and (= (cxf +x-dkind+) 1) (= (cxf +x-dqual+) 0) (not (has +f-abstract+))
             ;; with no specifiers, a type's name declares nothing new: a constructor or a guide
             (not (and (not (has +f-seen+)) (/= (logand (lookup 0 (cxf +x-dname+)) +nm-ty+) 0))))
    (let ((typedef (has +f-typedef+)) (name (cxf +x-dname+)))
      (declare (type (unsigned-byte 32) name))
      (declare-here (if (has +f-param+) (scope-top) (decl-scope)) name
                    (logior (if typedef (logior +nm-ty+ (if (has +f-dep+) +nm-dep+ 0)) +nm-obj+) (tmpl-bit))
                    (if typedef (cxf +x-tscope+) 0))))
  (clear-f +f-tmpl+))

(defun declare-name () (declare-here (decl-scope) (prev-sym) +nm-obj+ 0))
(defun declare-capture () (declare-here (scope-top) (prev-sym) +nm-obj+ 0))
(defun declare-concept ()
  (declare-here (decl-scope) (prev-sym) (logior +nm-concept+ +nm-tmpl+) 0)
  (clear-f +f-tmpl+))
(defun tparam-next ()
  (let ((s (scope-top)))
    (declare (type (unsigned-byte 32) s))
    (when (= (aref *sc-kind* s) +sc-tparam+)
      (setf (aref *sc-name* s) (+ (aref *sc-name* s) 1)))))
(defun declare-tparam ()
  (declare-here (scope-top) (prev-sym) (logior +nm-ty+ +nm-dep+) (aref *sc-name* (scope-top))))
(defun declare-ttparam ()
  (declare-here (scope-top) (prev-sym) (logior +nm-ty+ +nm-tmpl+ +nm-dep+) (aref *sc-name* (scope-top))))
(defun alias-name () (setf (cxf +x-aux+) (prev-sym)))
(defun declare-alias ()
  (declare-here (decl-scope) (cxf +x-aux+)
                (logior +nm-ty+ (tmpl-bit) (if (has +f-dep+) +nm-dep+ 0)) (cxf +x-tscope+))
  (clear-f (logior +f-tmpl+ +f-dep+ +f-typeonly+)))

;;; ---- specifiers ----------------------------------------------------------------------------------

(def-flag-actions
  (f-typedef set-f +f-typedef+)
  (f-friend set-f +f-friend+)
  (f-seen set-f +f-seen+)
  (f-param set-f +f-param+)
  (f-inline set-f +f-inline+)
  (f-scoped set-f +f-scoped+)
  (f-unscoped clear-f +f-scoped+)
  (f-typename set-f +f-typeonly+)
  (alias-typeonly set-f +f-typeonly+)
  (ns-inline set-f +f-inline+)
  (tmpl-head set-f +f-tmpl+)
  (tmpl-none clear-f +f-tmpl+))
(defun f-typeonly () nil)
(defun l-spec () (leaf))

;;; ---- classes, enums, namespaces, using -------------------------------------------------------------

(defun class-head ()
  (setf (cxf +x-cname+) 0 (cxf +x-cq+) 0)
  (clear-f +f-args+)
  (set-f +f-classhead+))
(defun class-named ()
  (setf (cxf +x-cname+) (cxf +x-lname+) (cxf +x-cq+) (cxf +x-q+))
  (clear-f +f-classhead+))


(defun class-target ()
  (let ((q (cxf +x-cq+)))
    (declare (type (unsigned-byte 32) q))
    (if (or (= q 0) (= q +dependent+) (= q +in-member+)) (decl-scope) q)))

(defun class-enter ()
  (let* ((name (cxf +x-cname+)) (target (class-target)) (bits (logior +nm-ty+ (tmpl-bit)))
         (special (has +f-args+)) (s 0))
    (declare (type (unsigned-byte 32) name target bits s))
    ;; reuse a scope pre-allocated by an earlier forward declaration (class Foo;) so typedefs/aliases
    ;; declared before the definition still find the class's members
    (when (and (/= name 0) (not special) (/= (logand (lookup-in target name 0) +nm-ty+) 0)
               (/= *found-member* 0) (= (aref *sc-kind* *found-member*) +sc-class+)
               (= (aref *sc-parent* *found-member*) target))
      (setq s *found-member*))
    (when (= s 0)
      (setq s (scope-new +sc-class+ name))
      (setf (aref *sc-parent* s) target))
    ;; a class defined outside its class still finds that class's names
    (when (/= name 0)
      (if special
          ;; with no primary definition, the first specialisation's members stand for the template's
          (when (/= (logand (lookup-in target name 0) +nm-ty+) 0)
            (if (= *found-member* 0)
                (declare-here target name bits s)
                ;; a member defined outside a specialisation is looked up through the template's name
                (link-add *found-member* s)))
          (declare-here target name bits s))
      (let ((inj (if special (logior bits +nm-tmpl+) bits)))
        (declare (type (unsigned-byte 32) inj))
        (declare-here s name inj s)))
    (clear-f +f-tmpl+)
    ;; push the full enclosing scope chain of TARGET so out-of-line nested classes see grandparent types
    (let ((outer (if (= target (decl-scope)) 0 (push-scope-chain target 0))))
      (declare (type (unsigned-byte 32) outer))
      (scope-push s)
      (setq *ncls* (+ *ncls* 1))
      (cx-push 0)
      (setf (cxf +x-dpushed+) outer))))

(defun class-leave ()
  (let ((outer (cxf +x-dpushed+)))
    (declare (type (unsigned-byte 32) outer))
    (cx-pop)
    (scope-pop)
    (dotimes (k outer) (scope-pop)))
  (when (> *ncls* 0) (setq *ncls* (- *ncls* 1))))

(defun add-base-from-qid (qid mem depth)
  "if base scope MEM inherits from any of its template parameters, link the corresponding concrete arguments of QID"
  (declare (type (unsigned-byte 32) qid mem depth))
  (when (and (< depth 8) (/= mem 0) (< mem +scope-cap+))
    (let ((mask (aref *sc-tbase* mem)))
      (declare (type (unsigned-byte 32) mask))
      (when (and (/= mask 0) (/= qid 0) (= (aref *nd-kind* qid) +n-qid+) (> (aref *nd-n* qid) 0))
        (let ((last (aref *lst* (+ (aref *nd-first* qid) (- (aref *nd-n* qid) 1)))))
          (declare (type (unsigned-byte 32) last))
          (when (= (aref *nd-kind* last) +n-targs+)
            (let ((na (aref *nd-n* last)) (fa (aref *nd-first* last)))
              (declare (type (unsigned-byte 32) na fa))
              (dotimes (k (min na 31))
                (when (/= (logand mask (ash 1 k)) 0)
                  (let ((arg (aref *lst* (+ fa k))))
                    (declare (type (unsigned-byte 32) arg))
                    (when (= (aref *nd-kind* arg) +n-type-id+)
                      (let ((n (aref *nd-n* arg)) (f (aref *nd-first* arg)) (aq 0))
                        (declare (type (unsigned-byte 32) n f aq))
                        (dotimes (i n)
                          (let ((c (aref *lst* (+ f i))))
                            (declare (type (unsigned-byte 32) c))
                            (when (and (= (aref *nd-kind* c) +n-named+) (> (aref *nd-n* c) 0))
                              (setq aq (aref *lst* (aref *nd-first* c))))))
                        (when (/= aq 0)
                          (qn-scan (aref *nd-t0* aq))
                          (when (= *qn-kind* 1)
                            (let ((s (scope-top)) (am *qn-mem*))
                              (declare (type (unsigned-byte 32) s am))
                              (cond
                                ((/= (logand *qn-bits* +nm-dep+) 0)
                                 (when (and (> am 0) (<= am 31))
                                   (setf (aref *sc-tbase* s) (logior (aref *sc-tbase* s) (ash 1 (- am 1))))))
                                ((/= am 0)
                                 (link-add s am)
                                 (add-base-from-qid aq am (+ depth 1)))))))))))))))))))

(defun add-base ()
  "the class being defined searches the base's members; propagate template-parameter bases too"
  (let ((bits (cxf +x-lbits+)) (mem (cxf +x-lmember+)) (s (scope-top)))
    (declare (type (unsigned-byte 32) bits mem s))
    (cond
      ((/= (logand bits +nm-dep+) 0)
       (when (and (> mem 0) (<= mem 31))
         (setf (aref *sc-tbase* s) (logior (aref *sc-tbase* s) (ash 1 (- mem 1))))))
      (t
       (link-add s mem)
       (add-base-from-qid (top-node) mem 0)))))

(defun class-elab ()
  (let ((name (cxf +x-cname+)))
    (declare (type (unsigned-byte 32) name))
    (when (and (/= name 0) (= (cxf +x-cq+) 0) (not (has +f-args+))
               (or (has +f-tmpl+)
                   (and (= (cur) +k-semi+) (not (has +f-friend+)))
                   (= (logand (lookup-nns 0 name) +nm-ty+) 0)))
      ;; [basic.scope.pdecl]: a name first seen in an elaborated specifier inside a class or a
      ;; parameter list belongs to the namespace or block around it, unless the declaration is only that
      (let ((s (decl-scope)) (cs 0))
        (declare (type (unsigned-byte 32) s cs))
        (unless (= (cur) +k-semi+)
          (loop while (or (= (aref *sc-kind* s) +sc-class+) (= (aref *sc-kind* s) +sc-params+))
                do (setq s (aref *sc-parent* s))))
        (if (and (/= (logand (lookup-in s name 0) +nm-ty+) 0) (/= *found-member* 0))
            (setq cs *found-member*)
            (progn (setq cs (scope-new +sc-class+ name))
                   (setf (aref *sc-parent* cs) s)))
        (declare-here s name (logior +nm-ty+ (tmpl-bit)) cs)))
    (clear-f +f-tmpl+)
    (set-f +f-seen+)))

(defun enum-enter ()
  (let* ((name (cxf +x-cname+)) (target (class-target)) (s (scope-new +sc-enum+ name)))
    (declare (type (unsigned-byte 32) name target s))
    (setf (aref *sc-parent* s) target)
    (declare-here target name +nm-ty+ s)
    (scope-push s)
    (cx-push (logand (cxf +x-flags+) +f-scoped+))))
(defun enum-leave () (cx-pop) (scope-pop))
(defun enum-elab () (class-elab))

(defun declare-enumerator ()
  (let ((s (prev-sym)) (e (scope-top)))
    (declare (type (unsigned-byte 32) s e))
    (declare-here e s +nm-obj+ 0)
    (unless (has +f-scoped+) (declare-here (aref *sc-parent* e) s +nm-obj+ 0))))

(defun ns-begin ()
  "a context of the definition's own, with the depth to come back to"
  (let ((in (logand (cxf +x-flags+) +f-inline+)))
    (declare (type (unsigned-byte 32) in))
    (clear-f +f-inline+)
    (cx-push in)
    (setf (cxf +x-depth+) *nss*)))
(defun ns-step ()
  "open the namespace of the name just read, a new one or again"
  (let* ((name (prev-sym)) (top (scope-top)) (bits (lookup-in top name 0)) (s *found-member*))
    (declare (type (unsigned-byte 32) name top bits s))
    (when (or (= (logand bits +nm-ns+) 0) (= s 0))
      (setq s (scope-new +sc-namespace+ name))
      (setf (aref *sc-parent* s) top)
      (declare-here top name +nm-ns+ s))
    (when (has +f-inline+)
      (link-add top s)
      (clear-f +f-inline+))
    (scope-push s)))
(defun ns-enter ()
  (when (= *nss* (cxf +x-depth+))
    (let ((top (scope-top)) (s (scope-new +sc-namespace+ 0)))
      (declare (type (unsigned-byte 32) top s))
      (setf (aref *sc-parent* s) top)
      (link-add top s)
      (scope-push s)))
  (clear-f +f-inline+))
(defun ns-leave ()
  (let ((depth (cxf +x-depth+)))
    (declare (type (unsigned-byte 32) depth))
    (cx-pop)
    (loop while (> *nss* depth) do (scope-pop))))
(defun ns-name () (setf (cxf +x-aux+) (prev-sym)))
(defun ns-alias () (declare-here (decl-scope) (cxf +x-aux+) +nm-ns+ (cxf +x-lmember+)))
(defun using-dir () (ulink-add (scope-top) (cxf +x-lmember+)))
(defun using-enum ()
  (let ((m (cxf +x-lmember+)))
    (declare (type (unsigned-byte 32) m))
    (when (and (/= m 0) (= (logand (cxf +x-lbits+) +nm-dep+) 0))
      (link-add (scope-top) m))))
(defun using-import ()
  (let ((name (cxf +x-lname+)))
    (declare (type (unsigned-byte 32) name))
    (when (and (/= name 0) (/= name (cxf +x-prev+)))
      (let ((bits (cxf +x-lbits+)) (member (cxf +x-lmember+)))
        (declare (type (unsigned-byte 32) bits member))
        (when (= bits 0) (setq bits (if (has +f-typeonly+) (logior +nm-ty+ +nm-dep+) +nm-obj+)))
        (declare-here (decl-scope) name bits member))))
  (clear-f +f-typeonly+))

;;; ---- templates -----------------------------------------------------------------------------------

(defun tparams-enter () (scope-enter +sc-tparam+ 0) (cx-push +f-nogt+))
(defun tparams-leave () (scope-pop))

;;; ---- operators -----------------------------------------------------------------------------------

(defarray *op-tok* 4096)              ; a binary operator's first token, 0 for the mark of an expression
(defarray *op-prec* 4096)

(defun op-push (tok prec)
  (declare (type (unsigned-byte 32) tok prec))
  (if (>= *nop* 4096)
      (progn (refuse +why-too-deep+) (setq *fatal* +why-too-deep+))
      (progn (setf (aref *op-tok* *nop*) tok (aref *op-prec* *nop*) prec)
             (setq *nop* (+ *nop* 1)))))

(defun bin-prec (i)
  (declare (type (unsigned-byte 32) i))
  (let ((k (tk i)))
    (declare (type (unsigned-byte 32) k))
    (cond ((= k +k-gt+) (if (and (joint i) (= (tk (+ i 1)) +k-gt+)) 9 7))
          (t (kcase k
               (+k-pipepipe+ 1) (+k-ampamp+ 2) (+k-pipe+ 3) (+k-caret+ 4) (+k-amp+ 5)
               ((+k-eqeq+ +k-ne+) 6) ((+k-lt+ +k-le+) 7) (+k-spaceship+ 8) (+k-shl+ 9)
               ((+k-plus+ +k-minus+) 10) ((+k-star+ +k-slash+ +k-percent+) 11)
               (t 12))))))

(defun reduce-top ()
  (setq *nop* (- *nop* 1))
  (when (>= *sp* 2)
    (let* ((a (aref *stk* (- *sp* 2))) (b (aref *stk* (- *sp* 1)))
           (op-tok (aref *op-tok* *nop*))
           (folded (try-fold-binary-nodes a b op-tok)))
      (declare (type (unsigned-byte 32) a b op-tok folded))
      (cond
        ((/= folded 0)
         (setq *sp* (- *sp* 2))
         (push-node folded))
        (t
         (let ((first *nlst*))
           (declare (type (unsigned-byte 32) first))
           (if (> (+ first 2) +node-cap+)
               (refuse +why-tree-full+)
               (progn
                 (setf (aref *lst* first) a (aref *lst* (+ first 1)) b)
                 (setq *nlst* (+ first 2) *sp* (- *sp* 2))
                 (push-node (new-node +n-binary+ (aref *nd-t0* a) (aref *nd-t1* b) op-tok first 2))))))))))

(defun bin-begin () (op-push 0 0))
(defun op-start () (setf (cxf +x-aux+) *pos*))
(defun bin-op ()
  (let* ((tok (cxf +x-aux+)) (p (bin-prec tok)))
    (declare (type (unsigned-byte 32) tok p))
    (loop while (and (> *nop* 0) (>= (aref *op-prec* (- *nop* 1)) p)) do (reduce-top))
    (op-push tok p)))
(defun bin-end ()
  (loop while (and (> *nop* 0) (/= (aref *op-prec* (- *nop* 1)) 0)) do (reduce-top))
  (when (> *nop* 0) (setq *nop* (- *nop* 1))))
(defun op-next ()
  "the operator of the node is the token here"
  (when (> *nmk* 0) (setf (aref *mk-op* (- *nmk* 1)) *pos*)))

(defun fold-check ()
  "the operand of a fold is a cast-expression ([expr.prim.fold]): an operator there needs parentheses"
  (let* ((top (top-node)) (k (aref *nd-kind* top)) (t0 (aref *nd-t0* top)) (t1 (aref *nd-t1* top)))
    (declare (type (unsigned-byte 32) top k t0 t1))
    (when (and (or (= k +n-binary+) (= k +n-cond+) (= k +n-assign+) (= k +n-comma+)
                   (and (= k +n-const+) (>= (- t1 t0) 3)))
               (not (and (> t0 0) (= (tk (- t0 1)) +k-lparen+) (= (match-of (- t0 1)) t1))))
      (refuse +why-fold+))))

(defun top-prune ()
  "in syntax-only prune mode (*PRUNE-AST*=1, *LAZY-BODIES*=0), reclaim each completed top-level declaration's AST"
  (when (and (= *prune-ast* 1) (= *lazy-bodies* 0) (= *nck* 0) (= *ncls* 0) (= *ndef* 0) (> *nmk* 0))
    (setq *sp* (aref *mk-sp* (- *nmk* 1))
          *nnodes* 1
          *nlst* 0
          *ncv* 0
          *nundo* 0)))

(defun refuse-modules () (refuse +why-modules+))

;;; ---- skipping ------------------------------------------------------------------------------------

(defun skip-group ()
  "the bracket just consumed opens a group: leave its tokens, to the one that closes it"
  (when (> *pos* 0)
    (let ((e (match-of (- *pos* 1))))
      (declare (type (unsigned-byte 32) e))
      (when (>= e *pos*)
        (push-node (new-node +n-tt+ *pos* e 0 *nlst* 0))
        (setq *pos* e)))))

(defpred at-spec
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (cond ((or (storage-p k) (cv-p k) (simple-type-p k) (attr-at *pos*) (class-key-p k) (= k +k-extension+)
               (= k +k-typeof+) (= k +k-xform+) (= k +k-typename+))
           t)
          ((has +f-seen+) (and (= k +k-decltype+) (> *pos* 0) (= (tk (- *pos* 1)) +k-complex+)))
          ((= k +k-decltype+) t)
          ((or (= k +k-ident+) (= k +k-coloncolon+))
           (and (not (ctor-at *pos*))
                (or (starts-type *pos*) (dependent-member-decl *pos*))))
          (t nil))))

(defpred at-decltype-spec
  (not (and (= (cur) +k-decltype+) (= (nxt) +k-lparen+)
            (= (tk (skip-pack-index (+ (match-of (+ *pos* 1)) 1))) +k-coloncolon+))))
(defpred at-extension-declaration
  (and (= (cur) +k-extension+)
       (let ((k (nxt)))
         (declare (type (unsigned-byte 32) k))
         (or (= k +k-template+) (= k +k-using+) (= k +k-namespace+) (= k +k-extension+) (= k +k-asm+)))))
(defpred at-noptr-name (or (= (at-nested) 1) (= (at-declid) 1)))
(defpred at-unary-op
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (kcase k
      ((+k-inc+ +k-dec+ +k-star+ +k-amp+ +k-plus+ +k-minus+ +k-bang+ +k-tilde+ +k-real+ +k-imag+
        +k-co-await+)
       t)
      (t nil))))
(defpred at-nested-requirement
  (and (= (cur) +k-requires+) (/= (nxt) +k-lbrace+)
       ;; requires (params) { } is a requires-expression, requires (e) a nested requirement
       (not (and (= (nxt) +k-lparen+) (= (tk (+ (match-of (+ *pos* 1)) 1)) +k-lbrace+)))))
