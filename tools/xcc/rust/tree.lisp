;;;; tree.lisp - the Rust front end's tree and the grammar's predicates and actions
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The tree is a structure of arrays. A node has a kind, flags, the tokens that it covers (from T0 to
;;;; before T1), the token of its operator, and its children (N entries of *LST* from FIRST). Node 0 is no
;;;; one's. The grammar builds it with a stack of nodes and a stack of marks: an action opens a mark, and
;;;; another closes it as a node whose children are what was pushed since.

(in-package :xcc.rust)

;;; ---- the node kinds -----------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *kinds*
    '("none" "file" "ident" "lifetime" "lit" "neg-lit" "doc" "inner-doc" "tt"
      ;; paths, attributes, visibility
      "path" "seg" "gargs" "assoc-eq" "assoc-bound" "qself" "attr" "inner-attr" "attributed" "vis"
      ;; items
      "fn" "params" "param" "self-param" "variadic" "ret" "generics" "lt-param" "ty-param" "const-param"
      "default" "where" "wpred" "bounds" "bound" "use-bound" "for-lts" "struct" "field" "tfield" "enum"
      "variant" "discr" "union" "trait" "impl" "mod" "use" "use-tree" "use-glob" "use-group" "use-global"
      "extern-crate" "extern-block" "type-alias" "const" "static" "macro-rules" "mrule" "item-macro"
      ;; types
      "ty-tuple" "ty-array" "ty-ptr" "ty-ref" "ty-never" "ty-infer" "ty-fn" "ty-impl" "ty-dyn" "ty-macro"
      "fn-sugar"
      ;; statements and expressions
      "block" "let" "expr-stmt" "empty" "unsafe-block" "const-block" "async-block" "loop" "while"
      "for-loop" "if" "match" "arm" "label" "macro-expr" "struct-expr" "field-init" "base" "tuple" "array"
      "index" "call" "field-expr" "tindex" "await" "try" "closure" "cparam" "return" "break" "continue"
      "underscore" "range" "neg" "not" "deref" "addr" "bin" "assign" "and" "or" "cast" "let-expr"
      ;; patterns
      "pat-wild" "pat-rest" "pat-range-to" "pat-range" "pat-lit" "pat-bind" "pat-ref" "pat-tuple"
      "pat-slice" "pat-struct" "pat-tstruct" "pat-macro" "pat-at" "pat-path" "pat-field" "pat-or")))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun node-const (name) (intern (format nil "+N-~A+" (string-upcase name)) :xcc.rust)))

(macrolet ((kinds ()
             `(progn
                ,@(loop for name in *kinds* for i from 0 collect `(defconstant ,(node-const name) ,i))
                (defun kind-write (k)
                  "the name of the node kind K"
                  (declare (type (unsigned-byte 32) k))
                  (case k
                    ,@(loop for name in *kinds* for i from 0 collect `((,i) (host-write-string ,name)))
                    (t (host-write-string "?"))))
                ,@(loop for name in *kinds*
                        collect `(defun ,(intern (format nil "N-~A" (string-upcase name)) :xcc.rust) ()
                                   (close-node ,(node-const name)))))))
  ;; CLOSE-NODE is defined below: the N- functions call it
  (kinds))

;; the flags of a node
(defconstant +fl-mut+ 1)
(defconstant +fl-unsafe+ 2)
(defconstant +fl-const+ 4)
(defconstant +fl-async+ 8)
(defconstant +fl-safe+ 16)
(defconstant +fl-move+ 32)
(defconstant +fl-ref+ 64)
(defconstant +fl-comma+ 128 "a tuple with a trailing comma")
(defconstant +fl-haslet+ 256 "an expression that holds a let")
(defconstant +fl-global+ 512 "a path that starts with ::")
(defconstant +fl-body+ 1024 "a body, a value or a result type")
(defconstant +fl-raw+ 2048)
(defconstant +fl-extern+ 4096)
(defconstant +fl-maybe+ 8192 "a ?Trait bound")
(defconstant +fl-incl+ 16384 "an inclusive range")
(defconstant +fl-noleft+ 32768 "a range with no start")
(defconstant +fl-trait+ 65536 "a trait impl")
(defconstant +fl-tuple+ 131072 "a tuple struct or variant")
(defconstant +fl-call+ 262144 "a method call")
(defconstant +fl-semi+ 524288 "a statement with its ;")
(defconstant +fl-else+ 1048576 "let with else")
(defconstant +fl-repeat+ 2097152 "[x; n]")
(defconstant +fl-guard+ 4194304 "an arm with a guard")
(defconstant +fl-neg+ 8388608)

;;; ---- the stores ---------------------------------------------------------------------------------

(defconstant +node-cap+ (let ((s (build-setting "xcc-rust-nodes"))) (if s (parse-integer s) 262144)))
(defconstant +stk-cap+ 65536 "the nodes and the marks that are open")
(defconstant +depth-cap+ 512)

(declaim (type (simple-array (unsigned-byte 32) (#.+node-cap+))
               *nd-kind* *nd-flags* *nd-t0* *nd-t1* *nd-op* *nd-first* *nd-n* *lst*)
         (type (simple-array (unsigned-byte 32) (65536)) *stk* *mk-sp* *mk-t0* *mk-op* *mk-flags*)
         (type (simple-array (unsigned-byte 32) (4096)) *cx-flags* *cx-stmt* *cx-ictx*)
         (type (unsigned-byte 32) *nnodes* *nlst* *sp* *nmk* *ncx* *cx* *stmt-start* *stmt-end* *ictx* *in-arm*
               *depth* *pos* *failed* *fail-pos* *fail-id* *refused* *refused-tok*))
(defmacro defarray (name size)
  `(defvar ,name (make-array ,size :element-type '(unsigned-byte 32) :initial-element 0)))
(defarray *nd-kind* +node-cap+)
(defarray *nd-flags* +node-cap+)
(defarray *nd-t0* +node-cap+)
(defarray *nd-t1* +node-cap+)
(defarray *nd-op* +node-cap+)
(defarray *nd-first* +node-cap+)
(defarray *nd-n* +node-cap+)
(defarray *lst* +node-cap+)
(defarray *stk* +stk-cap+)
(defarray *mk-sp* +stk-cap+)
(defarray *mk-t0* +stk-cap+)
(defarray *mk-op* +stk-cap+)
(defarray *mk-flags* +stk-cap+)
(defarray *cx-flags* 4096)
(defarray *cx-stmt* 4096)
(defarray *cx-ictx* 4096)
(defarray *cx-arm* 4096)
(defvar *nnodes* 0)
(defvar *nlst* 0)
;; the parser adds after these: node 0 is none, and check.lisp keeps core's tree below them
(declaim (type (unsigned-byte 32) *nnodes-base* *nlst-base*))
(defvar *nnodes-base* 1)
(defvar *nlst-base* 0)
(defvar *sp* 0)
(defvar *nmk* 0)
(defvar *ncx* 0)
;; the context: restrictions, the token that starts the statement, whether the statement ended, and
;; what holds the items
(defconstant +cx-nostruct+ 1)
(defconstant +cx-letok+ 2)
(defconstant +cx-fnty+ 4 "the parameters of a function pointer type")
(defvar *cx* 0)
(defconstant +no-stmt+ #xFFFFFFFF)
(defvar *stmt-start* 0)
(defvar *stmt-end* 0)
(defvar *in-arm* 0 "the statement is a match arm's body, where a macro with braces does not end it")
(defconstant +in-free+ 0)
(defconstant +in-trait+ 1)
(defconstant +in-impl+ 2)
(defconstant +in-trait-impl+ 3)
(defconstant +in-extern+ 4)
(defvar *ictx* 0)
(defvar *depth* 0)
(defvar *pos* 0 "the parser's token")
(defvar *failed* 0)
(defvar *fail-pos* 0)
(defvar *fail-id* 0)
(defvar *refused* 0 "0, or why an action refused the source")
(defvar *refused-tok* 0)

(defun refuse-tok (why tok)
  (declare (type (unsigned-byte 32) why tok))
  (when (= *refused* 0) (setq *refused* why *refused-tok* tok)))

(defun refuse-here (why)
  (declare (type (unsigned-byte 32) why))
  (refuse-tok why *pos*))

;;; ---- the parser's tokens ------------------------------------------------------------------------

(defun g-peek (i)
  (declare (type (unsigned-byte 32) i))
  (let ((k (+ *pos* i)))
    (declare (type (unsigned-byte 32) k))
    (if (< k *ntk*) (aref *tk-kind* k) +k-eof+)))

(defun g-next () (when (< *pos* *ntk*) (setq *pos* (+ *pos* 1))))

(defun g-fail (id)
  (declare (type (unsigned-byte 32) id))
  (when (= *failed* 0)
    (setq *failed* 1 *fail-pos* *pos* *fail-id* id)))

(defun joint-p (i)
  "does token I after this one touch the token after it"
  (declare (type (unsigned-byte 32) i))
  (let ((k (+ *pos* i)))
    (declare (type (unsigned-byte 32) k))
    (and (< k *ntk*) (/= (logand (aref *tk-flags* k) 1) 0))))

(defun weak-at (i)
  (declare (type (unsigned-byte 32) i))
  (if (= (g-peek i) +k-ident+) (logand (ash (aref *tk-flags* (+ *pos* i)) -4) 15) 0))

;;; ---- building -----------------------------------------------------------------------------------

(defun new-node (kind flags t0 t1 op first n)
  (declare (type (unsigned-byte 32) kind flags t0 t1 op first n))
  (if (>= *nnodes* +node-cap+)
      (progn (refuse-here +why-tree-full+) 0)
      (let ((i *nnodes*))
        (declare (type (unsigned-byte 32) i))
        (setf (aref *nd-kind* i) kind (aref *nd-flags* i) flags (aref *nd-t0* i) t0 (aref *nd-t1* i) t1
              (aref *nd-op* i) op (aref *nd-first* i) first (aref *nd-n* i) n)
        (setq *nnodes* (+ i 1))
        i)))

(defun push-node (i)
  (declare (type (unsigned-byte 32) i))
  (if (>= *sp* +stk-cap+)
      (refuse-here +why-tree-full+)
      (progn (setf (aref *stk* *sp*) i) (setq *sp* (+ *sp* 1)))))

(defun open-mark (sp t0)
  (declare (type (unsigned-byte 32) sp t0))
  (if (>= *nmk* +stk-cap+)
      (refuse-here +why-tree-full+)
      (progn (setf (aref *mk-sp* *nmk*) sp (aref *mk-t0* *nmk*) t0 (aref *mk-op* *nmk*) 0
                   (aref *mk-flags* *nmk*) 0)
             (setq *nmk* (+ *nmk* 1)))))

(defun top-node () (if (> *sp* 0) (aref *stk* (- *sp* 1)) 0))

(defun o () "a mark at this token" (open-mark *sp* *pos*))
(defun o-prev () "a mark at the token just consumed" (open-mark *sp* (if (> *pos* 0) (- *pos* 1) 0)))
(defun o1 ()
  "a mark that takes the last node as its first child"
  (if (> *sp* 0)
      (open-mark (- *sp* 1) (aref *nd-t0* (top-node)))
      (open-mark 0 *pos*)))

(defun op () (when (> *nmk* 0) (setf (aref *mk-op* (- *nmk* 1)) *pos*)))

(defun flag (f)
  (declare (type (unsigned-byte 32) f))
  (when (> *nmk* 0)
    (setf (aref *mk-flags* (- *nmk* 1)) (logior (aref *mk-flags* (- *nmk* 1)) f))))

(defun mark-flags () (if (> *nmk* 0) (aref *mk-flags* (- *nmk* 1)) 0))

(defun has-flag (f)
  (declare (type (unsigned-byte 32) f))
  (/= (logand (mark-flags) f) 0))

(macrolet ((flags (&rest names)
             `(progn ,@(loop for n in names
                             collect `(defun ,(intern (format nil "F-~A" n) :xcc.rust) ()
                                        (flag ,(intern (format nil "+FL-~A+" n) :xcc.rust)))))))
  (flags mut unsafe const async safe move ref comma global body raw extern maybe incl noleft trait tuple
         call semi else repeat guard neg))

(defun close-raw (kind)
  "the last mark as a node of KIND, pushed -> the node"
  (declare (type (unsigned-byte 32) kind))
  (if (= *nmk* 0)
      0
      (let ((m (- *nmk* 1)) (first *nlst*) (flags 0))
        (declare (type (unsigned-byte 32) m first flags))
        (setq *nmk* m flags (aref *mk-flags* m))
        (let ((base (aref *mk-sp* m)))
          (declare (type (unsigned-byte 32) base))
          (loop for k from base below *sp*
                do (let ((c (aref *stk* k)))
                     (declare (type (unsigned-byte 32) c))
                     (when (= kind +n-and+) (setq flags (logior flags (logand (aref *nd-flags* c) +fl-haslet+))))
                     (when (< *nlst* +node-cap+) (setf (aref *lst* *nlst*) c) (setq *nlst* (+ *nlst* 1)))))
          (when (= kind +n-let-expr+) (setq flags (logior flags +fl-haslet+)))
          (setq *sp* base)
          (let ((i (new-node kind flags (aref *mk-t0* m) (if (> *pos* (aref *mk-t0* m)) *pos* (aref *mk-t0* m))
                             (aref *mk-op* m) first (- *nlst* first))))
            (declare (type (unsigned-byte 32) i))
            (push-node i)
            i)))))

(defun child (node k)
  (declare (type (unsigned-byte 32) node k))
  (if (< k (aref *nd-n* node)) (aref *lst* (+ (aref *nd-first* node) k)) 0))

(defun tok-kind (i)
  (declare (type (unsigned-byte 32) i))
  (if (< i *ntk*) (aref *tk-kind* i) +k-eof+))

(defun plain-name-p (node)
  "a path of one segment with no ::, no generics and no qualified self"
  (declare (type (unsigned-byte 32) node))
  (and (= (aref *nd-kind* node) +n-path+) (= (aref *nd-n* node) 1)
       (= (logand (aref *nd-flags* node) +fl-global+) 0)
       (= (aref *nd-n* (child node 0)) 1)))

(defun check-node (i)
  "what a node may not be, which the grammar does not say"
  (declare (type (unsigned-byte 32) i))
  (let ((kind (aref *nd-kind* i)) (flags (aref *nd-flags* i)) (t0 (aref *nd-t0* i)) (t1 (aref *nd-t1* i))
        (body 0))
    (declare (type (unsigned-byte 32) kind flags t0 t1 body))
    (setq body (logand flags +fl-body+))
    (cond
      ((or (= kind +n-or+) (= kind +n-assign+) (= kind +n-range+))
       (dotimes (k (aref *nd-n* i))
         (when (/= (logand (aref *nd-flags* (child i k)) +fl-haslet+) 0) (refuse-tok +why-let-chain+ t0))))
      ((= kind +n-let+)
       (when (/= (logand flags +fl-else+) 0)
         (let ((init 0))
           (declare (type (unsigned-byte 32) init))
           ;; the initializer is the child before the else block
           (setq init (child i (- (aref *nd-n* i) 2)))
           (when (or (= (tok-kind (- (aref *nd-t1* init) 1)) +k-rbrace+) (= (aref *nd-kind* init) +n-and+)
                     (= (aref *nd-kind* init) +n-or+))
             (refuse-tok +why-let-else+ t0)))))
      ((= kind +n-fn+)
       ;; a ; at the end says that there is no body
       (let ((bare (= (tok-kind (- t1 1)) +k-semi+)))
         (cond ((and bare (/= *ictx* +in-trait+) (/= *ictx* +in-extern+)) (refuse-tok +why-no-body+ t0))
               ((and (not bare) (= *ictx* +in-extern+)) (refuse-tok +why-extern-body+ t0)))))
      ((or (= kind +n-const+) (= kind +n-static+))
       (cond ((and (= body 0) (/= *ictx* +in-trait+) (/= *ictx* +in-extern+)) (refuse-tok +why-no-value+ t0))
             ((and (/= body 0) (= *ictx* +in-extern+)) (refuse-tok +why-extern-body+ t0))))
      ((= kind +n-type-alias+)
       (cond ((= *ictx* +in-extern+) (refuse-tok +why-extern-type+ t0))
             ((and (= body 0) (/= *ictx* +in-trait+)) (refuse-tok +why-no-alias+ t0))))
      ((= kind +n-extern-block+)
       (when (= (logand flags +fl-unsafe+) 0) (refuse-tok +why-extern-safe+ t0)))
      ((= kind +n-variadic+)
       (when (and (/= *ictx* +in-extern+) (/= (logand *cx* +cx-fnty+) +cx-fnty+)) (refuse-tok +why-variadic+ t0)))
      ((= kind +n-self-param+)
       (let ((before (tok-kind (- t0 1))))
         (declare (type (unsigned-byte 32) before))
         (when (and (/= before +k-lparen+) (/= before +k-rbrack+) (/= before +k-odoc+))
           (refuse-tok +why-self-param+ t0))
         (when (and (/= (logand flags +fl-ref+) 0) (/= body 0)) (refuse-tok +why-self-param+ t0))))
      ((= kind +n-vis+)
       (when (or (= *ictx* +in-trait+) (= *ictx* +in-trait-impl+)) (refuse-tok +why-vis+ t0)))
      ((= kind +n-item-macro+)
       (when (= (aref *nd-kind* (child i 0)) +n-vis+) (refuse-tok +why-vis+ t0)))
      ((= kind +n-base+)
       (when (= (tok-kind t1) +k-comma+) (refuse-tok +why-rest-last+ t0)))
      ((= kind +n-pat-ref+)
       (let ((c (aref *nd-kind* (child i 0))))
         (declare (type (unsigned-byte 32) c))
         (when (or (= c +n-pat-range+) (= c +n-pat-range-to+)) (refuse-tok +why-ref-range+ t0))))
      ((= kind +n-pat-at+)
       (unless (plain-name-p (child i 0)) (refuse-tok +why-binding+ t0)))
      ((= kind +n-pat-field+)
       (when (and (/= body 0) (/= (logand flags (logior +fl-ref+ +fl-mut+)) 0)) (refuse-tok +why-field-mode+ t0)))
      ((or (= kind +n-assoc-eq+) (= kind +n-assoc-bound+))
       (unless (and (= (aref *nd-kind* (child i 0)) +n-path+) (= (aref *nd-n* (child i 0)) 1))
         (refuse-tok +why-assoc+ t0)))
      (t nil))))

(defun close-node (kind)
  (declare (type (unsigned-byte 32) kind))
  (let ((i (close-raw kind)))
    (declare (type (unsigned-byte 32) i))
    (when (> i 0) (check-node i))))

(defun drop () "forget the last mark: its nodes stay" (when (> *nmk* 0) (setq *nmk* (- *nmk* 1))))

(defun w-attributed ()
  "an attributed node when the mark holds more than one node"
  (when (> *nmk* 0)
    (if (> (- *sp* (aref *mk-sp* (- *nmk* 1))) 1) (close-node +n-attributed+) (drop))))

(defun w-macro ()
  (when (> *nmk* 0)
    (if (> (- *sp* (aref *mk-sp* (- *nmk* 1))) 1) (close-node +n-ty-macro+) (drop))))

(defun w-or ()
  (when (> *nmk* 0)
    (if (or (> (- *sp* (aref *mk-sp* (- *nmk* 1))) 1)
            (= (tok-kind (aref *mk-t0* (- *nmk* 1))) +k-pipe+))
        (close-node +n-pat-or+)
        (drop))))

;;; ---- leaves -------------------------------------------------------------------------------------

(defun leaf (kind)
  "a node of the token just consumed"
  (declare (type (unsigned-byte 32) kind))
  (let ((t0 (if (> *pos* 0) (- *pos* 1) 0)))
    (declare (type (unsigned-byte 32) t0))
    (push-node (new-node kind 0 t0 *pos* 0 0 0))))

(defun check-lifetime ()
  "a lifetime or a label is no keyword, but for 'static"
  (when (> *pos* 0)
    (let ((i (- *pos* 1)))
      (declare (type (unsigned-byte 32) i))
      (let ((s (+ (aref *tk-start* i) 1)) (n (- (aref *tk-len* i) 1)))
        (declare (type (unsigned-byte 32) s n))
        (let ((k (word-kind s n)))
          (declare (type (unsigned-byte 32) k))
          (when (and (or (= k +k-reserved+) (>= k +k-as+)) (/= k +k-static+))
            (refuse-tok +why-keyword-lifetime+ i)))))))
(defun l-ident () (leaf +n-ident+))
(defun l-lifetime () (check-lifetime) (leaf +n-lifetime+))
(defun l-doc () (leaf +n-doc+))
(defun l-inner-doc () (leaf +n-inner-doc+))

(defun suffix-at (tok)
  (declare (type (unsigned-byte 32) tok))
  (logand (ash (aref *tk-flags* tok) -1) 7))

(defun l-lit ()
  "a literal of an expression or a pattern, whose suffix must be one of its kind"
  (when (> *pos* 0)
    (let ((t0 (- *pos* 1)))
      (declare (type (unsigned-byte 32) t0))
      (let ((kind (tok-kind t0)) (s (suffix-at t0)))
        (declare (type (unsigned-byte 32) kind s))
        (when (= s +suf-unstable+) (refuse-tok +why-float-type+ t0))
        (unless (or (= s +suf-none+)
                    (and (= kind +k-int+) (or (= s +suf-int+) (= s +suf-float+)))
                    (and (= kind +k-float+) (= s +suf-float+)))
          (refuse-tok +why-suffix+ t0)))))
  (leaf +n-lit+))

(defun l-index ()
  (when (and (> *pos* 0) (/= (suffix-at (- *pos* 1)) +suf-none+)) (refuse-tok +why-suffix+ (- *pos* 1)))
  (leaf +n-lit+))

(defun l-abi () (l-index))

;;; ---- token trees --------------------------------------------------------------------------------

(defconstant +tt-cap+ 4096)
(declaim (type (simple-array (unsigned-byte 32) (4096)) *tt-stk*))
(defarray *tt-stk* +tt-cap+)

(defun closer-of (kind)
  (declare (type (unsigned-byte 32) kind))
  (cond ((= kind +k-lparen+) +k-rparen+) ((= kind +k-lbrack+) +k-rbrack+) ((= kind +k-lbrace+) +k-rbrace+)
        (t +k-eof+)))

(defun frag-p (i)
  "is token I a fragment specifier"
  (declare (type (unsigned-byte 32) i))
  (and (= (tok-kind i) +k-ident+)
       (let ((s (aref *tk-start* i)) (n (aref *tk-len* i)))
         (declare (type (unsigned-byte 32) s n))
         (or (word-is s n "block") (word-is s n "expr") (word-is s n "expr_2021") (word-is s n "ident")
             (word-is s n "item") (word-is s n "lifetime") (word-is s n "literal") (word-is s n "meta")
             (word-is s n "pat") (word-is s n "pat_param") (word-is s n "path") (word-is s n "stmt")
             (word-is s n "tt") (word-is s n "ty") (word-is s n "vis")))))

(defun name-or-keyword-p (kind)
  (declare (type (unsigned-byte 32) kind))
  (or (= kind +k-ident+) (= kind +k-under+) (= kind +k-reserved+) (>= kind +k-as+)))

(defun check-frag (i)
  "a matcher's token I: $name needs :fragment"
  (declare (type (unsigned-byte 32) i))
  (when (and (= (tok-kind i) +k-dollar+) (name-or-keyword-p (tok-kind (+ i 1))))
    (unless (and (= (tok-kind (+ i 2)) +k-colon+) (frag-p (+ i 3))) (refuse-tok +why-frag+ i))))

(defun skip-trees (matcher)
  "from the token after an opening delimiter to its closing one, each tree between balanced"
  (declare (type (unsigned-byte 32) matcher))
  (let ((n 1) (done 0) (t0 *pos*))
    (declare (type (unsigned-byte 32) n done t0))
    (setf (aref *tt-stk* 0) (closer-of (tok-kind (if (> *pos* 0) (- *pos* 1) 0))))
    (loop while (= done 0)
          do (let ((k (g-peek 0)))
               (declare (type (unsigned-byte 32) k))
               (cond ((= k +k-eof+) (refuse-here +why-delims+) (setq done 1))
                     ((/= (closer-of k) +k-eof+)
                      (if (>= n +tt-cap+)
                          (progn (refuse-here +why-too-deep+) (setq done 1))
                          (progn (setf (aref *tt-stk* n) (closer-of k)) (setq n (+ n 1)) (g-next))))
                     ((or (= k +k-rparen+) (= k +k-rbrack+) (= k +k-rbrace+))
                      (cond ((/= k (aref *tt-stk* (- n 1))) (refuse-here +why-delims+) (setq done 1))
                            (t (setq n (- n 1))
                               (if (= n 0) (setq done 1) (g-next)))))
                     (t (when (= matcher 1) (check-frag *pos*))
                        (g-next)))))
    (push-node (new-node +n-tt+ 0 (if (> t0 0) (- t0 1) 0) (+ *pos* 1) 0 0 0))))

(defun tt () (skip-trees 0))
(defun tt-matcher () (skip-trees 1))

;;; ---- the context --------------------------------------------------------------------------------


(defun cx-push (flags ictx)
  (declare (type (unsigned-byte 32) flags ictx))
  (if (>= *ncx* 4096)
      (refuse-here +why-too-deep+)
      (progn (setf (aref *cx-flags* *ncx*) *cx* (aref *cx-stmt* *ncx*) *stmt-start*
                   (aref *cx-ictx* *ncx*) *ictx* (aref *cx-arm* *ncx*) *in-arm*)
             (setq *ncx* (+ *ncx* 1) *cx* flags *ictx* ictx *stmt-start* +no-stmt+ *stmt-end* 0))))

(defun cx-pop ()
  (when (> *ncx* 0)
    (setq *ncx* (- *ncx* 1))
    (setq *cx* (aref *cx-flags* *ncx*) *stmt-start* (aref *cx-stmt* *ncx*) *ictx* (aref *cx-ictx* *ncx*)
          *in-arm* (aref *cx-arm* *ncx*) *stmt-end* 0)))

(defun cx-none () (cx-push 0 *ictx*))
(defun cx-free () (cx-push 0 +in-free+))
(defun cx-cond () (cx-push (logior +cx-nostruct+ +cx-letok+) *ictx*))
(defun cx-scrut () (cx-push +cx-nostruct+ *ictx*))
(defun cx-guard () (cx-push +cx-letok+ *ictx*))
(defun cx-nolet () (cx-push (logand *cx* +cx-nostruct+) *ictx*))
(defun cx-trait () (cx-push 0 +in-trait+))
(defun cx-impl () (cx-push 0 (if (has-flag +fl-trait+) +in-trait-impl+ +in-impl+)))
(defun cx-extern () (cx-push 0 +in-extern+))
(defun cx-fnty () (cx-push +cx-fnty+ *ictx*))

(defun stmt-begin () (setq *stmt-start* *pos* *stmt-end* 0 *in-arm* 0))
(defun arm-begin () (setq *stmt-start* *pos* *stmt-end* 0 *in-arm* 1))
(defun stmt-fin () (setq *stmt-end* 0))

(defun ends ()
  "after a block-like expression: it ends its statement when it starts it and no . or ? follows"
  (when (and (> *sp* 0) (= (aref *nd-t0* (top-node)) *stmt-start*)
             (/= (g-peek 0) +k-dot+) (/= (g-peek 0) +k-ques+))
    (setq *stmt-end* 1)))

(defun ends-macro ()
  "a macro with braces is block-like"
  (when (and (= *in-arm* 0) (> *pos* 0) (= (tok-kind (- *pos* 1)) +k-rbrace+)) (ends)))

(defun enter ()
  (setq *depth* (+ *depth* 1))
  (when (> *depth* +depth-cap+) (refuse-here +why-too-deep+)))
(defun leave () (setq *depth* (- *depth* 1)))
(defun depth-ok () (if (<= *depth* +depth-cap+) 1 0))

;;; ---- refusals of constructs ---------------------------------------------------------------------

(defun refuse-const-trait () (refuse-here +why-const-trait+))
(defun refuse-const-bound () (refuse-here +why-const-bound+))
(defun refuse-restriction () (refuse-here +why-restriction+))
(defun refuse-trait-alias () (refuse-here +why-trait-alias+))
(defun refuse-const-closure () (refuse-here +why-const-closure+))
(defun refuse-super-let () (refuse-here +why-super-let+))
(defun refuse-neg () (refuse-here +why-neg-impl+))
(defun refuse-auto () (refuse-here +why-auto-trait+))
(defun refuse-default () (refuse-here +why-default-impl+))
(defun refuse-tilde () (refuse-here +why-tilde-const+))
(defun refuse-dots () (refuse-here +why-dotdotdot+))
(defun check-rest-last ()
  "the .. of a struct pattern is its last field"
  (when (/= (g-peek 0) +k-rbrace+) (refuse-here +why-rest-last+)))
(defun check-rest-attr ()
  "no attribute is on the .. of a struct pattern"
  (when (> *pos* 1)
    (let ((k (tok-kind (- *pos* 2))))
      (declare (type (unsigned-byte 32) k))
      (when (or (= k +k-rbrack+) (= k +k-odoc+)) (refuse-here +why-rest-attr+)))))
(defun check-turbo ()
  "a field takes no generic arguments"
  (when (and (> *sp* 0) (= (aref *nd-kind* (top-node)) +n-gargs+) (/= (g-peek 0) +k-lparen+))
    (refuse-here +why-field-generics+)))
(defun check-macro-path ()
  "the node before a ! is a path with no generic arguments"
  (when (> *sp* 0)
    (let ((p (top-node)))
      (declare (type (unsigned-byte 32) p))
      (dotimes (k (aref *nd-n* p))
        (when (> (aref *nd-n* (child p k)) 1) (refuse-here +why-macro-generics+))))))

;;; ---- predicates ---------------------------------------------------------------------------------

(defun b2u (b) (if b 1 0))

(defun struct-ok () (b2u (= (logand *cx* +cx-nostruct+) 0)))
(defun cont () (b2u (= *stmt-end* 0)))
(defun let-here () (b2u (and (= (g-peek 0) +k-let+) (/= (logand *cx* +cx-letok+) 0))))
(defun is-let () (b2u (= (g-peek 0) +k-let+)))
(defun at-rbrace () (b2u (= (g-peek 0) +k-rbrace+)))
(defun stmt-done () (b2u (or (= (g-peek 0) +k-rbrace+) (/= *stmt-end* 0))))
(defun ended-block () (b2u (/= *stmt-end* 0)))

(defun literal-kind-p (k)
  (declare (type (unsigned-byte 32) k))
  (or (and (>= k +k-int+) (<= k +k-cstr+)) (= k +k-true+) (= k +k-false+)))

(defun path-word-p (k)
  (declare (type (unsigned-byte 32) k))
  (or (= k +k-ident+) (= k +k-self+) (= k +k-selfty+) (= k +k-super+) (= k +k-crate+)))

(defun expr-start ()
  (let ((k (g-peek 0)))
    (declare (type (unsigned-byte 32) k))
    (b2u (or (literal-kind-p k) (path-word-p k)
             (and (= k +k-lbrace+) (= (logand *cx* +cx-nostruct+) 0))
             (= k +k-pathsep+) (= k +k-lt+) (= k +k-lparen+) (= k +k-lbrack+) (= k +k-minus+) (= k +k-bang+)
             (= k +k-star+) (= k +k-amp+) (= k +k-pipe+) (= k +k-dotdot+) (= k +k-dotdoteq+)
             (= k +k-pound+) (= k +k-lifetime+) (= k +k-return+) (= k +k-break+) (= k +k-continue+)
             (= k +k-async+) (= k +k-move+) (= k +k-unsafe+) (= k +k-const+) (= k +k-loop+)
             (= k +k-while+) (= k +k-for+) (= k +k-if+) (= k +k-match+) (= k +k-under+)))))

(defun fn-ahead ()
  "do the qualifiers from here lead to fn"
  (let ((i 0))
    (declare (type (unsigned-byte 32) i))
    (when (= (g-peek i) +k-const+) (setq i (+ i 1)))
    (when (= (g-peek i) +k-async+) (setq i (+ i 1)))
    (when (or (= (g-peek i) +k-unsafe+) (= (weak-at i) +weak-safe+)) (setq i (+ i 1)))
    (when (= (g-peek i) +k-extern+)
      (setq i (+ i 1))
      (when (= (g-peek i) +k-str+) (setq i (+ i 1))))
    (b2u (= (g-peek i) +k-fn+))))

(defun is-union () (b2u (and (= (weak-at 0) +weak-union+) (= (g-peek 1) +k-ident+))))
(defun is-auto () (b2u (and (= (weak-at 0) +weak-auto+) (= (g-peek 1) +k-trait+))))
(defun is-default ()
  (b2u (and (= (weak-at 0) +weak-default+) (/= (g-peek 1) +k-bang+) (/= (g-peek 1) +k-pathsep+))))
(defun is-macro-rules ()
  (b2u (and (= (weak-at 0) +weak-macro-rules+) (= (g-peek 1) +k-bang+) (= (g-peek 2) +k-ident+))))
(defun safe-word () (b2u (= (weak-at 0) +weak-safe+)))

(defun const-trait ()
  (b2u (and (= (g-peek 0) +k-const+)
            (or (= (g-peek 1) +k-trait+) (= (g-peek 1) +k-impl+)
                (and (= (g-peek 1) +k-unsafe+) (or (= (g-peek 2) +k-trait+) (= (g-peek 2) +k-impl+)))))))

(defun impl-restriction () (b2u (and (= (g-peek 0) +k-impl+) (= (g-peek 1) +k-lparen+)
                                     (or (= (g-peek 2) +k-self+) (= (g-peek 2) +k-crate+)
                                         (= (g-peek 2) +k-super+) (= (g-peek 2) +k-in+)))))

(defun item-start ()
  (let ((k (g-peek 0)) (n (g-peek 1)))
    (declare (type (unsigned-byte 32) k n))
    (b2u (or (/= (fn-ahead) 0)
             (= k +k-struct+) (= k +k-enum+) (= k +k-trait+) (= k +k-impl+) (= k +k-mod+) (= k +k-use+)
             (= k +k-pub+) (= k +k-extern+) (= k +k-type+)
             (and (= k +k-static+) (/= n +k-pipe+) (/= n +k-move+))
             (and (= k +k-const+) (/= n +k-lbrace+) (/= n +k-pipe+) (/= n +k-move+))
             (and (= k +k-unsafe+) (or (= n +k-trait+) (= n +k-impl+) (= n +k-mod+) (= n +k-extern+)))
             (/= (const-trait) 0) (/= (impl-restriction) 0) (/= (is-union) 0) (/= (is-auto) 0) (/= (is-macro-rules) 0)))))

(defun pub-restrict ()
  (let ((k (g-peek 1)))
    (declare (type (unsigned-byte 32) k))
    (b2u (and (= (g-peek 0) +k-lparen+)
              (or (= k +k-in+)
                  (and (or (= k +k-crate+) (= k +k-self+) (= k +k-super+)) (= (g-peek 2) +k-rparen+)))))))

(defun self-ahead ()
  (let ((i 0))
    (declare (type (unsigned-byte 32) i))
    (when (= (g-peek i) +k-amp+)
      (setq i (+ i 1))
      (when (= (g-peek i) +k-lifetime+) (setq i (+ i 1))))
    (when (= (g-peek i) +k-mut+) (setq i (+ i 1)))
    (b2u (and (= (g-peek i) +k-self+) (/= (g-peek (+ i 1)) +k-pathsep+)))))

(defun named-param ()
  (b2u (and (or (= (g-peek 0) +k-ident+) (= (g-peek 0) +k-under+)) (= (g-peek 1) +k-colon+))))

(defun impl-generics ()
  "after impl: is this < the impl's generics, and not a qualified path [RUSTREF paths]"
  (let ((a (g-peek 1)) (b (g-peek 2)))
    (declare (type (unsigned-byte 32) a b))
    (b2u (and (= (g-peek 0) +k-lt+)
              (or (= a +k-gt+) (= a +k-pound+) (= a +k-const+)
                  (and (or (= a +k-ident+) (= a +k-lifetime+))
                       (or (= b +k-gt+) (= b +k-comma+) (= b +k-colon+) (= b +k-eq+))))))))

(defun check-where ()
  "where < that looks like generics is reserved for a where clause's own"
  (when (/= (impl-generics) 0) (refuse-here +why-where-generics+)))

(defun assoc-head () (b2u (or (= (g-peek 0) +k-eq+) (= (g-peek 0) +k-colon+))))

(defun joined (second)
  "does this token touch a following token of kind SECOND"
  (declare (type (unsigned-byte 32) second))
  (and (joint-p 0) (= (g-peek 1) second)))

(defun joined3 (second third)
  (declare (type (unsigned-byte 32) second third))
  (and (joined second) (joint-p 1) (= (g-peek 2) third)))

(defun amp-assign () (b2u (and (= (g-peek 0) +k-amp+) (joined +k-eq+))))
(defun pipe-assign () (b2u (and (= (g-peek 0) +k-pipe+) (joined +k-eq+))))
(defun shl-assign () (b2u (and (= (g-peek 0) +k-lt+) (joined3 +k-lt+ +k-eq+))))
(defun shr-assign () (b2u (and (= (g-peek 0) +k-gt+) (joined3 +k-gt+ +k-eq+))))

(defun assign-next ()
  (let ((k (g-peek 0)))
    (declare (type (unsigned-byte 32) k))
    (b2u (and (= *stmt-end* 0)
              (or (= k +k-eq+) (and (>= k +k-pluseq+) (<= k +k-careteq+))
                  (/= (amp-assign) 0) (/= (pipe-assign) 0) (/= (shl-assign) 0) (/= (shr-assign) 0))))))

(defun oror () (b2u (and (= *stmt-end* 0) (= (g-peek 0) +k-pipe+) (joined +k-pipe+))))
(defun andand () (b2u (and (= *stmt-end* 0) (= (g-peek 0) +k-amp+) (joined +k-amp+))))
(defun pipe1 ()
  (b2u (and (= *stmt-end* 0) (= (g-peek 0) +k-pipe+) (not (joined +k-pipe+)) (not (joined +k-eq+)))))
(defun amp1 ()
  (b2u (and (= *stmt-end* 0) (= (g-peek 0) +k-amp+) (not (joined +k-amp+)) (not (joined +k-eq+)))))
(defun shiftop ()
  (let ((k (g-peek 0)))
    (declare (type (unsigned-byte 32) k))
    (b2u (and (= *stmt-end* 0) (or (= k +k-lt+) (= k +k-gt+)) (joined k) (not (joined3 k +k-eq+))))))
(defun cmpop ()
  (let ((k (g-peek 0)))
    (declare (type (unsigned-byte 32) k))
    (b2u (and (= *stmt-end* 0)
              (or (= k +k-eqeq+) (= k +k-ne+)
                  (and (or (= k +k-lt+) (= k +k-gt+)) (not (joined k))))))))
(defun eq-joined ()
  "is this = the second character of <= or >="
  (b2u (and (= (g-peek 0) +k-eq+) (> *pos* 0) (/= (logand (aref *tk-flags* (- *pos* 1)) 1) 0))))

(defun raw-ref ()
  (b2u (and (= (weak-at 0) +weak-raw+) (or (= (g-peek 1) +k-const+) (= (g-peek 1) +k-mut+)))))

(defun turbofish () (b2u (and (= (g-peek 0) +k-pathsep+) (= (g-peek 1) +k-lt+))))
(defun more-seg () (b2u (and (= (g-peek 0) +k-pathsep+) (path-word-p (g-peek 1)))))
(defun bang-macro ()
  (b2u (and (= (g-peek 0) +k-bang+) (> *pos* 0) (/= (tok-kind (- *pos* 1)) +k-rbrace+))))

(defun more-bound ()
  "a + with a bound after it"
  (let ((k (g-peek 1)))
    (declare (type (unsigned-byte 32) k))
    (b2u (and (= (g-peek 0) +k-plus+)
              (or (= k +k-lifetime+) (path-word-p k) (= k +k-pathsep+) (= k +k-ques+) (= k +k-tilde+)
                  (= k +k-lparen+) (= k +k-for+) (= k +k-use+) (= k +k-const+) (= k +k-lbrack+))))))

(defun type-args ()
  "a ( or a < of generic arguments after a type's segment: <= is a comparison"
  (b2u (or (= (g-peek 0) +k-lparen+)
           (and (= (g-peek 0) +k-lt+) (not (and (joint-p 0) (= (g-peek 1) +k-eq+)))))))

(defun inner-ahead ()
  (b2u (or (= (g-peek 0) +k-idoc+) (and (= (g-peek 0) +k-pound+) (= (g-peek 1) +k-bang+)))))

(defun const-closure () (b2u (and (= (g-peek 0) +k-const+) (or (= (g-peek 1) +k-pipe+) (= (g-peek 1) +k-move+)))))
(defun super-let () (b2u (and (= (g-peek 0) +k-super+) (= (g-peek 1) +k-let+))))

(defun colon-args ()
  "a :: with generic arguments after it, in a type's path"
  (b2u (and (= (g-peek 0) +k-pathsep+) (or (= (g-peek 1) +k-lt+) (= (g-peek 1) +k-lparen+)))))

(defun pat-bound-start ()
  (let ((k (g-peek 0)))
    (declare (type (unsigned-byte 32) k))
    (b2u (or (literal-kind-p k) (path-word-p k) (= k +k-minus+) (= k +k-pathsep+) (= k +k-lt+)))))
