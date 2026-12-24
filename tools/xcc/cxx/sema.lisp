;;;; sema.lisp - what the C++ grammar asks: contexts, name classification, predicates and actions
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; C++ cannot be parsed from its tokens alone. A predicate here answers from the token kinds, from the
;;;; matching bracket, and from the name table (names.lisp): never from a type. CX-MARK and CX-RESET take
;;;; back every effect of a trial: the tokens, the tree, the contexts and the names.

(in-package :xcc.cxx)

;;; a CASE on the token kinds: the keys are the constants' values
(defmacro kcase (key &rest clauses)
  `(case ,key
     ,@(loop for (keys . body) in clauses
             collect (cons (cond ((eq keys 't) 't)
                                 ((consp keys) (mapcar #'symbol-value keys))
                                 (t (list (symbol-value keys))))
                           body))))

;;; ---- the context stack ---------------------------------------------------------------------------

(defconstant +cx-cap+ 4096 "the nested contexts: the guard of the source's nesting")
(defconstant +cx-wide+ 17)
(defarray *cx* (* +cx-cap+ +cx-wide+))
(defvar *ncx* 0 "the current context")
(declaim (type (unsigned-byte 32) *ncx*))

(defmacro cxf (slot) `(aref *cx* (+ (* *ncx* +cx-wide+) ,slot)))
(defconstant +x-flags+ 0)
(defconstant +x-q+ 1 "the qualifier of the qualified name being read")
(defconstant +x-lname+ 2 "its last name")
(defconstant +x-lkind+ 3 "1 an identifier, 2 a destructor, 3 an operator")
(defconstant +x-lbits+ 4)
(defconstant +x-lmember+ 5)
(defconstant +x-dname+ 6 "the declarator's name")
(defconstant +x-dkind+ 7)
(defconstant +x-dqual+ 8)
(defconstant +x-tscope+ 9 "the members' scope of the named type")
(defconstant +x-pscope+ 10 "the parameters' scope of the function declarator")
(defconstant +x-dpushed+ 11 "the scopes that a qualified declarator name opened")
(defconstant +x-cname+ 12 "a class head's name")
(defconstant +x-cq+ 13)
(defconstant +x-aux+ 14 "an alias's name, an operator's first token")
(defconstant +x-prev+ 15 "the name before the last ::")
(defconstant +x-depth+ 16 "in a namespace's context, the scope depth outside it")

(defconstant +f-nogt+ 1 "> closes a template argument list")
(defconstant +f-abstract+ 2 "a declarator with no name")
(defconstant +f-tmpl+ 4 "a template head waits for its declaration's name")
(defconstant +f-typedef+ 8)
(defconstant +f-friend+ 16)
(defconstant +f-seen+ 32 "a type specifier has come")
(defconstant +f-func+ 64 "the declarator declares a function")
(defconstant +f-named+ 128 "nothing came between the name and here")
(defconstant +f-ptr+ 256)
(defconstant +f-member+ 512 "the next name follows . or ->")
(defconstant +f-typeonly+ 1024)
(defconstant +f-dep+ 2048 "the named type is dependent")
(defconstant +f-args+ 8192 "the last name had template arguments")
(defconstant +f-tmplkw+ 16384 "the last name followed the word template")
(defconstant +f-param+ 32768)
(defconstant +f-inline+ 65536)
(defconstant +f-classhead+ 4096 "in a class head, where a name's < is its argument list's")
(defconstant +f-scoped+ 131072)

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
(defvar *nck* 0)
(defvar *resets* 0)
(declaim (type (unsigned-byte 32) *fatal* *sticky* *sticky-tok* *fail-pos* *fail-id* *dfail* *nop* *ndef*
               *npool* *ncls* *nck* *resets*))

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
(defun sym-at (i) (declare (type (unsigned-byte 32) i)) (xcc::tk xcc::sym (aref *tk-pp* i)))

(defun is-word (i text-id)
  "is token I an identifier that is the contextual word TEXT-ID (0 final, 1 override, 2 import, 3 module)"
  (declare (type (unsigned-byte 32) i text-id))
  (and (= (tk i) +k-ident+)
       (let ((s (sym-at i)))
         (declare (type (unsigned-byte 32) s))
         (case text-id
           (0 (name-is s "final"))
           (1 (name-is s "override"))
           (2 (name-is s "import"))
           (t (name-is s "module"))))))

(defun cx-peek (i)
  (declare (type (unsigned-byte 32) i))
  (if (/= *fatal* 0) +k-eof+ (tk (+ *pos* i))))

(defun cx-next () (when (< *pos* *ntk*) (setq *pos* (+ *pos* 1))))

(defun cx-fail (id)
  (declare (type (unsigned-byte 32) id))
  (when (and (= *dfail* 0) (or (> *pos* *fail-pos*) (and (= *pos* *fail-pos*) (> (g-expected-count id) 0))))
    (setq *fail-pos* *pos* *fail-id* id)))

;;; ---- trials --------------------------------------------------------------------------------------

(defconstant +ck-cap+ 262144)
(defconstant +ck-wide+ 40)
(defarray *ck* (* +ck-cap+ +ck-wide+))

(defun cx-mark ()
  "a checkpoint of every effect -> its place"
  ;; one that was made past this token is of a trial that is over
  (loop while (and (> *nck* 0) (> (aref *ck* (* (- *nck* 1) +ck-wide+)) *pos*))
        do (setq *nck* (- *nck* 1)))
  (cond ((>= *nck* +ck-cap+) (refuse +why-trials+) (setq *fatal* +why-trials+) (- +ck-cap+ 1))
        (t (let ((b (* *nck* +ck-wide+)) (m *nck*))
             (declare (type (unsigned-byte 32) b m))
             (setf (aref *ck* b) *pos*
                   (aref *ck* (+ b 1)) *sp*
                   (aref *ck* (+ b 2)) *nmk*
                   (aref *ck* (+ b 3)) *nnodes*
                   (aref *ck* (+ b 4)) *nlst*
                   (aref *ck* (+ b 5)) *nundo*
                   (aref *ck* (+ b 6)) *nss*
                   (aref *ck* (+ b 7)) *ncx*
                   (aref *ck* (+ b 8)) *nscopes*
                   (aref *ck* (+ b 9)) *nlinks*
                   (aref *ck* (+ b 10)) *nop*
                   (aref *ck* (+ b 11)) *ndef*
                   (aref *ck* (+ b 12)) *ncls*
                   (aref *ck* (+ b 13)) *why*
                   (aref *ck* (+ b 14)) (if (> *nmk* 0) (aref *mk-op* (- *nmk* 1)) 0)
                   (aref *ck* (+ b 15)) *npool*)
             (dotimes (k +cx-wide+) (setf (aref *ck* (+ b 16 k)) (cxf k)))
             (setq *nck* (+ m 1))
             m))))

(defun cx-reset (m)
  (declare (type (unsigned-byte 32) m))
  (let ((b (* m +ck-wide+)))
    (declare (type (unsigned-byte 32) b))
    (setq *pos* (aref *ck* b)
          *sp* (aref *ck* (+ b 1))
          *nmk* (aref *ck* (+ b 2))
          *nnodes* (aref *ck* (+ b 3))
          *nlst* (aref *ck* (+ b 4)))
    (undo-to (aref *ck* (+ b 5)))
    (setq *nss* (aref *ck* (+ b 6))
          *ncx* (aref *ck* (+ b 7))
          *nscopes* (aref *ck* (+ b 8))
          *nlinks* (aref *ck* (+ b 9))
          *nop* (aref *ck* (+ b 10))
          *ndef* (aref *ck* (+ b 11))
          *ncls* (aref *ck* (+ b 12))
          *why* (aref *ck* (+ b 13))
          *npool* (aref *ck* (+ b 15)))
    (when (> *nmk* 0) (setf (aref *mk-op* (- *nmk* 1)) (aref *ck* (+ b 14))))
    (dotimes (k +cx-wide+) (setf (cxf k) (aref *ck* (+ b 16 k))))
    (setq *nck* (+ m 1) *resets* (+ *resets* 1))
    (when (> *resets* (+ (* 16 *ntk*) 4096))
      (refuse +why-trials+)
      (setq *fatal* +why-trials+))))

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
                      (setq depth (- depth 1) j (+ j 1))
                      (when (= depth 0) (setq r j done 1)))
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
(declaim (type (unsigned-byte 32) *qn-end* *qn-kind* *qn-sym* *qn-bits* *qn-prev* *qn-dep*))

(defun qn-scan (i)
  "the qualified name at token I, looked up: the *QN-...* variables"
  (declare (type (unsigned-byte 32) i))
  (setq *qn-kind* 0 *qn-sym* 0 *qn-bits* 0 *qn-prev* 0 *qn-dep* 0)
  (let ((j i) (q 0) (done 0) (forced 0))
    (declare (type (unsigned-byte 32) j q done forced))
    (when (= (tk j) +k-coloncolon+) (setq q +global+ j (+ j 1)))
    (loop while (= done 0)
          do (let ((k (tk j)))
               (declare (type (unsigned-byte 32) k))
               (cond
                 ((= k +k-template+) (setq forced 1 j (+ j 1)))
                 ((and (= k +k-decltype+) (= (tk (+ j 1)) +k-lparen+)
                       (= (tk (+ (match-of (+ j 1)) 1)) +k-coloncolon+))
                  (setq q +dependent+ j (+ (match-of (+ j 1)) 2)))
                 ((= k +k-ident+)
                  (let* ((s (sym-at j)) (bits (lookup q s)) (mem *found-member*) (m (+ j 1)))
                    (declare (type (unsigned-byte 32) s bits mem m))
                    (when (and (= (tk m) +k-lt+)
                               (or (/= (logand bits (logior +nm-tmpl+ +nm-concept+)) 0) (= forced 1)
                                   (and (= bits 0) (or (= q 0) (= q +in-member+)))))
                      (let ((e (skip-angles m)))
                        (declare (type (unsigned-byte 32) e))
                        (when (and (> e 0)
                                   (or (/= bits 0) (= forced 1) (= (tk e) +k-lparen+)
                                       (= (tk e) +k-coloncolon+)))
                          (setq m e))))
                    (cond ((and (= (tk m) +k-coloncolon+) (= (tk (+ m 1)) +k-star+))
                           (setq *qn-kind* 4 done 1 j m))
                          ((= (tk m) +k-coloncolon+)
                           (setq q (if (and (/= mem 0) (= (logand bits +nm-dep+) 0)) mem +dependent+)
                                 *qn-prev* s j (+ m 1) forced 0))
                          (t (setq *qn-kind* 1 *qn-sym* s *qn-bits* bits done 1 j m)))))
                 ((= k +k-operator+) (setq *qn-kind* 2 done 1 j (+ j 1)))
                 ((= k +k-tilde+) (setq *qn-kind* 3 done 1 j (+ j 2)))
                 (t (setq done 1)))))
    (setq *qn-end* j *qn-dep* (if (= q +dependent+) 1 0))))

(defun simple-type-p (k)
  (declare (type (unsigned-byte 32) k))
  (kcase k
    ((+k-void+ +k-bool+ +k-char+ +k-char8+ +k-char16+ +k-char32+ +k-wchar+ +k-short+ +k-int+ +k-long+
      +k-signed+ +k-unsigned+ +k-float+ +k-double+ +k-auto+ +k-int128+ +k-complex+ +k-bfloat+)
     t)
    (t nil)))

(defun cv-p (k)
  (declare (type (unsigned-byte 32) k))
  (or (= k +k-const+) (= k +k-volatile+) (= k +k-restrict+)))

(defun storage-p (k)
  (declare (type (unsigned-byte 32) k))
  (kcase k
    ((+k-typedef+ +k-friend+ +k-static+ +k-thread-local+ +k-extern+ +k-mutable+ +k-register+ +k-inline+
      +k-virtual+ +k-constexpr+ +k-consteval+ +k-constinit+ +k-explicit+)
     t)
    (t nil)))

(defun class-key-p (k)
  (declare (type (unsigned-byte 32) k))
  (or (= k +k-class+) (= k +k-struct+) (= k +k-union+) (= k +k-enum+)))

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
                       (or (= n +k-ident+) (= n +k-star+) (= n +k-amp+) (= n +k-ampamp+))))))))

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
       (cond ((= *qn-kind* 3) t)
             ((= *qn-kind* 2) (conversion-operator-at (- *qn-end* 1)))
             ((= *qn-kind* 1)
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

(defun compound-op-p (k)
  (declare (type (unsigned-byte 32) k))
  (or (= k +k-assignop+) (= k +k-andeq+) (= k +k-oreq+) (= k +k-xoreq+)))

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

(defpred more (/= (cur) +k-eof+))
(defpred more-member (and (/= (cur) +k-rbrace+) (/= (cur) +k-eof+)))
(defpred at-inline-namespace (= (nxt) +k-namespace+))
(defpred at-explicit-instantiation
  (or (and (= (cur) +k-template+) (/= (nxt) +k-lt+))
      (and (= (cur) +k-extern+) (= (nxt) +k-template+))))
(defpred at-linkage (= (nxt) +k-string+))
(defpred at-module
  (and (or (is-word *pos* 2) (is-word *pos* 3))
       (= (lookup 0 (sym-at *pos*)) 0)
       (let ((k (nxt)))
         (declare (type (unsigned-byte 32) k))
         (or (= k +k-ident+) (= k +k-semi+) (= k +k-string+) (= k +k-lt+) (= k +k-colon+)))))
(defpred at-ns-alias (= (nxt) +k-eq+))
(defpred at-ident (= (cur) +k-ident+))
(defpred at-alias (or (= (nxt) +k-eq+) (= (nxt) +k-lbracket+) (= (nxt) +k-attribute+)))
(defpred at-specialization (= (nxt) +k-gt+))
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
(defpred at-asm-label (= (cur) +k-asm+))
(defpred at-fn-body
  (and (has +f-func+) (not (has +f-typedef+))
       (let ((k (cur)))
         (declare (type (unsigned-byte 32) k))
         (or (= k +k-lbrace+) (= k +k-colon+) (= k +k-try+)
             (and (= k +k-eq+) (or (= (nxt) +k-default+) (= (nxt) +k-delete+))
                  (= (tk (+ *pos* 2)) +k-semi+))))))
(defpred at-initializer
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +k-eq+) (= k +k-lbrace+) (= k +k-colon+)
        ;; a parenthesized initializer follows a name: I(3); is an expression ([stmt.ambig])
        (and (= k +k-lparen+) (/= (cxf +x-dname+) 0)))))
(defpred at-defaulted
  (and (or (= (cur) +k-default+) (= (cur) +k-delete+))
       (or (= (nxt) +k-semi+) (= (nxt) +k-comma+))))
(defpred comma-more (and (= (cur) +k-comma+) (/= (nxt) +k-rbrace+)))
(defpred at-designator
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +k-dot+)
        (and (= k +k-ident+) (= (nxt) +k-colon+))
        (and (= k +k-lbracket+) (= (tk (+ (match-of *pos*) 1)) +k-eq+)))))
(defpred defer-here
  (and (/= (class-scope) 0)
       (let ((k (cur)))
         (declare (type (unsigned-byte 32) k))
         (or (= k +k-lbrace+) (= k +k-colon+) (= k +k-try+)))))
(defpred at-catch (= (cur) +k-catch+))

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

(defpred at-lparen (= (cur) +k-lparen+))
(defpred at-rparen (= (cur) +k-rparen+))
(defpred at-lbrace (= (cur) +k-lbrace+))
(defpred starts-type-here (starts-type *pos*))
(defpred at-attr (attr-at *pos*))
(defpred at-class-name
  (and (or (= (cur) +k-ident+) (= (cur) +k-coloncolon+))
       (not (and (is-word *pos* 0) (or (= (nxt) +k-lbrace+) (= (nxt) +k-colon+))))))
(defpred at-final (is-word *pos* 0))
(defpred at-class-body (or (= (cur) +k-lbrace+) (= (cur) +k-colon+)))
(defpred at-access
  (and (or (= (cur) +k-public+) (= (cur) +k-private+) (= (cur) +k-protected+)) (= (nxt) +k-colon+)))
(defpred at-enum-base (= (cur) +k-colon+))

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
(defpred at-pack (= (cur) +k-ellipsis+))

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
      (= ok 1))))

(defpred at-suffix
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (and (= k +k-lbracket+) (/= (nxt) +k-lbracket+))
        (and (= k +k-lparen+) (maybe-params *pos*) (params-parse)))))

(defpred not-rparen (/= (cur) +k-rparen+))
(defpred at-fn-qual
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (cv-p k) (= k +k-amp+) (= k +k-ampamp+) (= k +k-noexcept+) (= k +k-throw+) (attr-at *pos*))))
(defpred at-virt (or (is-word *pos* 0) (is-word *pos* 1) (attr-at *pos*)))
(defpred at-conjunction (or (= (cur) +k-ampamp+) (= (cur) +k-pipepipe+)))
(defpred at-label (and (= (cur) +k-ident+) (= (nxt) +k-colon+)))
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

(defpred not-semi (/= (cur) +k-semi+))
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
(defpred at-question (= (cur) +k-question+))
(defpred not-colon (/= (cur) +k-colon+))
(defpred at-binop
  (let ((k (cur)) (n (op-len *pos*)))
    (declare (type (unsigned-byte 32) k n))
    (and (> n 0) (< n 3) (/= k +k-eq+) (not (compound-op-p k)) (/= k +k-comma+)
         (not (and (= k +k-gt+) (has +f-nogt+)))
         (/= (tk (+ *pos* n)) +k-ellipsis+))))
(defpred at-joint-gt (and (joint (- *pos* 1)) (= (cur) +k-gt+)))
(defpred at-joint-eq (and (joint (- *pos* 1)) (= (cur) +k-eq+)))
(defpred at-new (or (= (cur) +k-new+) (and (= (cur) +k-coloncolon+) (= (nxt) +k-new+))))
(defpred at-delete (or (= (cur) +k-delete+) (and (= (cur) +k-coloncolon+) (= (nxt) +k-delete+))))
(defpred at-cast (and (= (cur) +k-lparen+) (starts-type (+ *pos* 1))))
(defpred at-paren-type (and (= (cur) +k-lparen+) (starts-type (+ *pos* 1))))
(defpred at-not-operand (/= (cur) +k-lbrace+))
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
    (or (and (= k +k-lbracket+) (/= (nxt) +k-lbracket+)) (= k +k-lparen+) (= k +k-dot+) (= k +k-arrow+)
        (= k +k-inc+) (= k +k-dec+))))
(defpred at-array (= (cur) +k-lbracket+))
(defpred at-delete-array (and (= (cur) +k-lbracket+) (= (nxt) +k-rbracket+)))

(defpred id-ok
  "a type's name is no expression but before ( or {"
  (or (not (type-bits-p (cxf +x-lbits+)))
      (= (cur) +k-lparen+) (= (cur) +k-lbrace+)))
(defpred at-type-brace (and (= (cur) +k-lbrace+) (type-bits-p (cxf +x-lbits+))))
(defpred at-fold
  (let ((n (op-len *pos*)))
    (declare (type (unsigned-byte 32) n))
    (and (> n 0) (= (tk (+ *pos* n)) +k-ellipsis+))))
(defpred at-comma-op (= (cur) +k-comma+))
(defpred not-rbracket (/= (cur) +k-rbracket+))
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
           (= (tk (+ (match-of (+ i 1)) 1)) +k-coloncolon+))
          ((= k +k-ident+)
           (let ((j (+ i 1)))
             (declare (type (unsigned-byte 32) j))
             (when (= (tk j) +k-lt+)
               (let ((e (skip-angles j)))
                 (declare (type (unsigned-byte 32) e))
                 (when (and (> e 0) (= (tk e) +k-coloncolon+)) (setq j e))))
             (and (= (tk j) +k-coloncolon+) (/= (tk (+ j 1)) +k-star+))))
          (t nil))))

(defpred at-overloadable
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +k-new+) (= k +k-delete+) (= k +k-co-await+) (= k +k-string+)
        (and (not (starts-type *pos*)) (/= k +k-ident+) (/= k +k-coloncolon+)))))
(defpred at-literal-suffix (= (cur) +k-ident+))
(defpred at-conversion-ptr
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +k-star+) (= k +k-amp+) (= k +k-ampamp+) (memptr-at *pos*))))
(defpred not-gt (/= (cur) +k-gt+))
(defpred at-targ-end
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +k-comma+) (= k +k-gt+) (= k +k-ellipsis+))))
(defpred at-decltype-auto (and (= (cur) +k-auto+) (= (nxt) +k-rparen+)))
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
  (setf (cxf +x-tscope+) (cxf +x-lmember+)))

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
(defun declare-tparam () (declare-here (scope-top) (prev-sym) (logior +nm-ty+ +nm-dep+) 0))
(defun declare-ttparam () (declare-here (scope-top) (prev-sym) (logior +nm-ty+ +nm-tmpl+ +nm-dep+) 0))
(defun alias-name () (setf (cxf +x-aux+) (prev-sym)))
(defun declare-alias ()
  (declare-here (decl-scope) (cxf +x-aux+)
                (logior +nm-ty+ (tmpl-bit) (if (has +f-dep+) +nm-dep+ 0)) (cxf +x-tscope+))
  (clear-f (logior +f-tmpl+ +f-dep+ +f-typeonly+)))

;;; ---- specifiers ----------------------------------------------------------------------------------

(defun f-typedef () (set-f +f-typedef+))
(defun f-friend () (set-f +f-friend+))
(defun f-seen () (set-f +f-seen+))
(defun f-param () (set-f +f-param+))
(defun f-inline () (set-f +f-inline+))
(defun f-scoped () (set-f +f-scoped+))
(defun f-unscoped () (clear-f +f-scoped+))
(defun f-typename () (set-f +f-typeonly+))
(defun f-typeonly () nil)
(defun alias-typeonly () "the right side of an alias names a type ([temp.res.general])" (set-f +f-typeonly+))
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
         (special (has +f-args+)) (s (scope-new +sc-class+ name)))
    (declare (type (unsigned-byte 32) name target bits s))
    (setf (aref *sc-parent* s) target)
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
    ;; (+ 0 or 1): TARGET opened around the class, for the names of the class it is defined outside of
    (let ((outer (if (= target (decl-scope)) 0 1)))
      (declare (type (unsigned-byte 32) outer))
      (when (= outer 1) (scope-push target))
      (scope-push s)
      (setq *ncls* (+ *ncls* 1))
      (cx-push 0)
      (setf (cxf +x-dpushed+) outer))))

(defun class-leave ()
  (let ((outer (cxf +x-dpushed+)))
    (declare (type (unsigned-byte 32) outer))
    (cx-pop)
    (scope-pop)
    (when (= outer 1) (scope-pop)))
  (when (> *ncls* 0) (setq *ncls* (- *ncls* 1))))

(defun add-base ()
  "the class being defined searches the base's members; a dependent base's are not known"
  (when (= (logand (cxf +x-lbits+) +nm-dep+) 0)
    (link-add (scope-top) (cxf +x-lmember+))))

(defun class-elab ()
  (let ((name (cxf +x-cname+)))
    (declare (type (unsigned-byte 32) name))
    (when (and (/= name 0) (= (cxf +x-cq+) 0) (not (has +f-args+))
               (or (has +f-tmpl+) (= (logand (lookup 0 name) +nm-ty+) 0)))
      ;; [basic.scope.pdecl]: a name first seen in an elaborated specifier inside a class or a
      ;; parameter list belongs to the namespace or block around it, unless the declaration is only that
      (let ((s (decl-scope)))
        (declare (type (unsigned-byte 32) s))
        (unless (= (cur) +k-semi+)
          (loop while (or (= (aref *sc-kind* s) +sc-class+) (= (aref *sc-kind* s) +sc-params+))
                do (setq s (aref *sc-parent* s))))
        (declare-here s name (logior +nm-ty+ (tmpl-bit)) 0)))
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
(defun ns-inline () (set-f +f-inline+))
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
(defun using-dir () (link-add (scope-top) (cxf +x-lmember+)))
(defun using-enum () (link-add (scope-top) (cxf +x-lmember+)))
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
(defun tmpl-head () (set-f +f-tmpl+))
(defun tmpl-none () (clear-f +f-tmpl+))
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
    (let ((a (aref *stk* (- *sp* 2))) (b (aref *stk* (- *sp* 1))) (first *nlst*))
      (declare (type (unsigned-byte 32) a b first))
      (if (> (+ first 2) +node-cap+)
          (refuse +why-tree-full+)
          (progn
            (setf (aref *lst* first) a (aref *lst* (+ first 1)) b)
            (setq *nlst* (+ first 2) *sp* (- *sp* 2))
            (push-node (new-node +n-binary+ (aref *nd-t0* a) (aref *nd-t1* b) (aref *op-tok* *nop*) first 2)))))))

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
  (let ((k (aref *nd-kind* (top-node))))
    (declare (type (unsigned-byte 32) k))
    (when (or (= k +n-binary+) (= k +n-cond+) (= k +n-assign+) (= k +n-comma+))
      (refuse +why-fold+))))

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

(defpred at-semi (= (cur) +k-semi+))
(defpred at-template (= (cur) +k-template+))
(defpred at-decltype-spec
  (not (and (= (cur) +k-decltype+) (= (nxt) +k-lparen+)
            (= (tk (+ (match-of (+ *pos* 1)) 1)) +k-coloncolon+))))
(defpred at-extension-declaration
  (and (= (cur) +k-extension+)
       (let ((k (nxt)))
         (declare (type (unsigned-byte 32) k))
         (or (= k +k-template+) (= k +k-using+) (= k +k-namespace+) (= k +k-extension+) (= k +k-asm+)))))
(defpred at-try (= (cur) +k-try+))
(defpred at-noptr-name (or (= (at-nested) 1) (= (at-declid) 1)))
(defpred at-unary-op
  (let ((k (cur)))
    (declare (type (unsigned-byte 32) k))
    (kcase k
      ((+k-inc+ +k-dec+ +k-star+ +k-amp+ +k-plus+ +k-minus+ +k-bang+ +k-tilde+ +k-real+ +k-imag+
        +k-co-await+)
       t)
      (t nil))))
(defpred at-label-address (and (= (cur) +k-ampamp+) (= (nxt) +k-ident+)))
(defpred at-nested-requirement
  (and (= (cur) +k-requires+) (/= (nxt) +k-lbrace+)
       ;; requires (params) { } is a requires-expression, requires (e) a nested requirement
       (not (and (= (nxt) +k-lparen+) (= (tk (+ (match-of (+ *pos* 1)) 1)) +k-lbrace+)))))
