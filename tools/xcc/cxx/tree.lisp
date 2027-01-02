;;;; tree.lisp - the C++ front end's tree, a structure of arrays, and the actions that build it
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A node has a kind, the tokens that it covers (from T0 to before T1), the token of its operator, and
;;;; its children (N entries of *LST* from FIRST). Node 0 is no one's. The grammar builds it with a stack
;;;; of nodes and a stack of marks: an action opens a mark, and another closes it as a node whose children
;;;; are what was pushed since. The shape is that of the Rust front end's tree (tools/xcc/rust/tree.lisp).

(in-package :xcc.cxx)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *kinds*
    '("none" "unit" "leaf" "empty" "attr" "tt"
      ;; declarations
      "simple" "function" "deferred" "body" "ctor-init" "mem-init" "init" "bitfield" "binding" "asm"
      "static-assert" "linkage" "namespace" "ns-alias" "using-directive" "using-enum" "using" "alias"
      "template" "specialization" "instantiation" "concept" "tparam" "access" "friend" "opaque"
      ;; specifiers and types
      "spec" "named" "explicit" "class" "elab" "base" "enum" "enumerator" "decltype" "typeof" "xform"
      "typename" "type-constraint" "type-id" "targs" "qid" "name" "dtor-name" "operator-name" "conversion"
      ;; declarators
      "declarator" "ptr" "lref" "rref" "memptr" "paren" "pack" "array" "params" "param" "variadic" "quals"
      "noexcept" "trailing" "virt" "requires-clause"
      ;; statements
      "compound" "label" "case" "default" "expr-stmt" "decl-stmt" "if" "switch" "while" "do" "for"
      "range-for" "break" "continue" "return" "co-return" "goto" "try" "handler" "cond-decl"
      ;; expressions
      "string-list" "paren-expr" "stmt-expr" "fold" "lambda" "captures" "capture" "requires-expr" "req"
      "cast-named" "typeid" "conv" "trait" "builtin" "label-addr" "unary" "postfix" "cast" "compound-literal"
      "sizeof" "alignof" "noexcept-expr" "new" "delete" "call" "index" "member" "binary" "cond" "assign"
      "comma" "throw" "co-yield" "braced" "designated" "expand" "fold-right" "pack-index" "delete-msg" "const"))
  (defun node-const (name) (intern (format nil "+N-~A+" (string-upcase name)) :xcc.cxx)))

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
                        collect `(defun ,(intern (format nil "N-~A" (string-upcase name)) :xcc.cxx) ()
                                   (close-node ,(node-const name)))))))
  (kinds))

;;; ---- the stores ---------------------------------------------------------------------------------

(defconstant +node-cap+ (let ((s (build-setting "xcc-cxx-nodes"))) (if s (parse-integer s) 262144)))
(defconstant +stk-cap+ 32768 "the nodes and the marks that are open")
(defconstant +cv-cap+ 65536 "pre-folded integer constants from expression-parse pruning")

(defarray8 *nd-kind* +node-cap+)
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
(defarray64 *cv-val* +cv-cap+)
(defvar *nnodes* 0)
(defvar *nlst* 0)
(defvar *sp* 0)
(defvar *nmk* 0)
(defvar *ncv* 0)
(defvar *pos* 0 "the parser's token")
(defvar *prune-ast* 0 "1: prune attrs, redundant parens, flat literal lists and pure integer const exprs during parse")
(defvar *lazy-bodies* 0 "1: defer function body AST construction until demanded by checker")
(declaim (type (unsigned-byte 32) *nnodes* *nlst* *sp* *nmk* *ncv* *pos* *prune-ast* *lazy-bodies*))

;;; ---- building -----------------------------------------------------------------------------------

(defun new-node (kind t0 t1 op first n)
  (declare (type (unsigned-byte 32) kind t0 t1 op first n))
  (if (>= *nnodes* +node-cap+)
      (progn (refuse-tok +why-tree-full+ *pos*) 0)
      (let ((i *nnodes*))
        (declare (type (unsigned-byte 32) i))
        (setf (aref *nd-kind* i) kind (aref *nd-t0* i) t0 (aref *nd-t1* i) t1
              (aref *nd-op* i) op (aref *nd-first* i) first (aref *nd-n* i) n)
        (setq *nnodes* (+ i 1))
        i)))

(defun push-node (i)
  (declare (type (unsigned-byte 32) i))
  (if (>= *sp* +stk-cap+)
      (refuse-tok +why-tree-full+ *pos*)
      (progn (setf (aref *stk* *sp*) i) (setq *sp* (+ *sp* 1)))))

(defun open-mark (sp t0)
  (declare (type (unsigned-byte 32) sp t0))
  (if (>= *nmk* +stk-cap+)
      (refuse-tok +why-tree-full+ *pos*)
      (progn (setf (aref *mk-sp* *nmk*) sp (aref *mk-t0* *nmk*) t0 (aref *mk-op* *nmk*) 0)
             (setq *nmk* (+ *nmk* 1)))))

(defun top-node () (if (> *sp* 0) (aref *stk* (- *sp* 1)) 0))

(defun o () "a mark at this token" (open-mark *sp* *pos*))
(defun o-prev () "a mark at the token just consumed" (open-mark *sp* (if (> *pos* 0) (- *pos* 1) 0)))
(defun o1 ()
  "a mark that takes the last node as its first child"
  (if (> *sp* 0)
      (open-mark (- *sp* 1) (aref *nd-t0* (top-node)))
      (open-mark 0 *pos*)))

(defun op () "the operator is the token just consumed"
  (when (> *nmk* 0) (setf (aref *mk-op* (- *nmk* 1)) (if (> *pos* 0) (- *pos* 1) 0))))

;;; ---- preliminary expression-parse pruning & constant folding ------------------------------------

(defvar *fold-val* 0)
(defvar *fold-ak* 0 "0=bool, 10=int, 11=uint, 12=long, 13=ulong, 14=llong, 15=ullong")
(defvar *fold-long-bits* 64 "bit width of target long (64 LP64, 32 LLP64/ILP32)")
(declaim (type (unsigned-byte 64) *fold-val*) (type (unsigned-byte 32) *fold-ak* *fold-long-bits*))

(defun fold-digit (c)
  (declare (type (unsigned-byte 32) c))
  (cond ((and (>= c 48) (<= c 57)) (- c 48))
        ((and (>= c 97) (<= c 102)) (- c 87))
        ((and (>= c 65) (<= c 70)) (- c 55))
        (t 99)))

(defun fold-read-const (node)
  "if NODE is a pure integer literal leaf or +N-CONST+, set *FOLD-VAL* & *FOLD-AK* and return 1, else 0"
  (declare (type (unsigned-byte 32) node))
  (let ((k (aref *nd-kind* node)))
    (declare (type (unsigned-byte 32) k))
    (cond
      ((= k +n-const+)
       (setq *fold-val* (aref *cv-val* (aref *nd-first* node))
             *fold-ak* (aref *nd-op* node))
       1)
      ((= k +n-leaf+)
       (let* ((ti (aref *nd-t0* node))
              (tk (if (< ti *ntk*) (aref *tk-kind* ti) +k-eof+)))
         (declare (type (unsigned-byte 32) ti tk))
         (cond
           ((= tk +k-true+) (setq *fold-val* 1 *fold-ak* 0) 1)
           ((= tk +k-false+) (setq *fold-val* 0 *fold-ak* 0) 1)
           ((= tk +k-number+)
            (let ((pp (aref *tk-pp* ti)))
              (declare (type (unsigned-byte 32) pp))
              (when (>= pp +tk-pp-packed+) (return-from fold-read-const 0))
              (let ((len (xcc::tk xcc::len pp))
                    (i 0) (base 10) (v 0) (ndig 0) (u 0) (l 0))
                (declare (type (unsigned-byte 32) len i base ndig u l)
                         (type (unsigned-byte 64) v))
              (when (= len 0) (return-from fold-read-const 0))
              (when (and (>= len 2) (= (xcc::tb pp 0) 48))
                (let ((c1 (xcc::tb pp 1)))
                  (declare (type (unsigned-byte 32) c1))
                  (case c1
                    ((120 88) (setq base 16 i 2))
                    ((98 66) (setq base 2 i 2))
                    (t (setq base 8)))))
              (loop while (< i len)
                    do (let* ((c (xcc::tb pp i)) (d (fold-digit c)))
                         (declare (type (unsigned-byte 32) c d))
                         (cond ((= c 39) (setq i (+ i 1)))
                               ((< d base)
                                (when (> v (floor (- #xFFFFFFFFFFFFFFFF d) base))
                                  (return-from fold-read-const 0))
                                (setq v (wrap 64 (+ (* v base) d)) i (+ i 1) ndig (+ ndig 1)))
                               (t (return)))))
              (when (= ndig 0) (return-from fold-read-const 0))
              (loop while (< i len)
                    do (let ((c (xcc::tb pp i)))
                         (declare (type (unsigned-byte 32) c))
                         (cond ((and (or (= c 117) (= c 85)) (= u 0)) (setq u 1 i (+ i 1)))
                               ((and (or (= c 108) (= c 76)) (= l 0))
                                (if (and (< (+ i 1) len) (= (xcc::tb pp (+ i 1)) c))
                                    (setq l 2 i (+ i 2))
                                    (setq l 1 i (+ i 1))))
                               (t (return-from fold-read-const 0)))))
              (when (and (/= *fold-long-bits* 64) (or (= l 1) (> v #x7FFFFFFF)))
                (return-from fold-read-const 0))
              (let ((ak (cond ((and (= l 0) (= u 0) (<= v #x7FFFFFFF)) 10)
                              ((and (= l 0) (or (= u 1) (/= base 10)) (<= v #xFFFFFFFF)) 11)
                              ((and (< l 2) (= u 0) (<= v #x7FFFFFFFFFFFFFFF)) 12)
                              ((and (< l 2) (or (= u 1) (/= base 10))) 13)
                              ((and (= u 0) (<= v #x7FFFFFFFFFFFFFFF)) 14)
                              ((or (= u 1) (/= base 10)) 15)
                              (t 99))))
                (declare (type (unsigned-byte 32) ak))
                (if (= ak 99) 0 (progn (setq *fold-val* v *fold-ak* ak) 1))))))
           (t 0))))
      (t 0))))

(defun fold-signed-p (ak)
  (declare (type (unsigned-byte 32) ak))
  (or (= ak 10) (= ak 12) (= ak 14)))

(defun fold-bits (ak)
  (declare (type (unsigned-byte 32) ak))
  (case ak
    ((10 11) 32)
    (t 64)))

(defun fold-mask (v ak)
  (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) ak))
  (case ak
    (0 (if (/= v 0) 1 0))
    (10
      (let ((m (logand v #xFFFFFFFF)))
        (declare (type (unsigned-byte 64) m))
        (if (/= (logand m #x80000000) 0) (logior m #xFFFFFFFF00000000) m)))
    (11 (logand v #xFFFFFFFF))
    (t v)))

(defun fold-common-ak (a b)
  "usual arithmetic conversion for int/uint/long/ulong/llong/ullong/bool"
  (declare (type (unsigned-byte 32) a b))
  (when (= a 0) (setq a 10))
  (when (= b 0) (setq b 10))
  (cond ((= a b) a)
        ((or (= a 15) (= b 15)) 15)
        ((and (= *fold-long-bits* 64)
              (or (and (= a 14) (= b 13)) (and (= a 13) (= b 14))))
         15)
        ((or (= a 14) (= b 14)) 14)
        ((or (= a 13) (= b 13)) 13)
        ((or (= a 12) (= b 12)) 12)
        (t 11)))

(defun make-const-node (t0 t1 val ak)
  "allocate a +N-CONST+ node (0 children, 0 *lst* entries), or 0 if *cv-val* full"
  (declare (type (unsigned-byte 32) t0 t1 ak) (type (unsigned-byte 64) val))
  (if (>= *ncv* +cv-cap+)
      0
      (let ((ci *ncv*))
        (declare (type (unsigned-byte 32) ci))
        (setf (aref *cv-val* ci) val)
        (setq *ncv* (+ ci 1))
        (new-node +n-const+ t0 t1 ak ci 0))))

(defun reclaim-top-node (node)
  "reclaim NODE if it is the topmost allocated node (and its *cv-val* slot if +N-CONST+)"
  (declare (type (unsigned-byte 32) node))
  (when (and (> *nnodes* 1) (= node (- *nnodes* 1)))
    (when (and (= (aref *nd-kind* node) +n-const+) (> *ncv* 0) (= (aref *nd-first* node) (- *ncv* 1)))
      (setq *ncv* (- *ncv* 1)))
    (setq *nnodes* node)))

(defun try-fold-unary-node (op-tok a t0 t1)
  "attempt to fold unary OP-TOK on A into a +N-CONST+ node -> node id or 0"
  (declare (type (unsigned-byte 32) op-tok a t0 t1))
  (when (or (= *prune-ast* 0) (= (fold-read-const a) 0))
    (return-from try-fold-unary-node 0))
  (let* ((op (if (< op-tok *ntk*) (aref *tk-kind* op-tok) 0))
         (v *fold-val*) (ak *fold-ak*) (pak (if (= ak 0) 10 ak))
         (res 0) (rak pak) (ok 0))
    (declare (type (unsigned-byte 32) op ak pak rak ok) (type (unsigned-byte 64) v res))
    (cond
      ((= op +k-plus+) (setq res v ok 1))
      ((= op +k-bang+) (setq res (if (= v 0) 1 0) rak 0 ok 1))
      ((= op +k-tilde+) (setq res (fold-mask (logxor v #xFFFFFFFFFFFFFFFF) pak) ok 1))
      ((= op +k-minus+)
       (let ((min-s (if (= pak 10) #xFFFFFFFF80000000 #x8000000000000000)))
         (declare (type (unsigned-byte 64) min-s))
         (unless (and (fold-signed-p pak) (= v min-s))
           (setq res (fold-mask (wrap 64 (- 0 v)) pak) ok 1)))))
    (if (or (= ok 0) (>= *ncv* +cv-cap+))
        0
        (progn
          (reclaim-top-node a)
          (make-const-node t0 t1 res rak)))))

(defun try-fold-binary-nodes (a b op-tok)
  "attempt to fold binary A OP B into a +N-CONST+ node, reclaiming A and B -> node id or 0"
  (declare (type (unsigned-byte 32) a b op-tok))
  (when (= *prune-ast* 0) (return-from try-fold-binary-nodes 0))
  (when (= (fold-read-const a) 0) (return-from try-fold-binary-nodes 0))
  (let ((lv *fold-val*) (lak *fold-ak*))
    (declare (type (unsigned-byte 64) lv) (type (unsigned-byte 32) lak))
    (when (= (fold-read-const b) 0) (return-from try-fold-binary-nodes 0))
    (let* ((rv *fold-val*) (rak *fold-ak*)
           (t0 (aref *nd-t0* a)) (t1 (aref *nd-t1* b))
           (raw-op (if (< op-tok *ntk*) (aref *tk-kind* op-tok) 0))
           (op (if (and (= raw-op +k-gt+) (< (+ op-tok 1) *ntk*) (/= (aref *tk-flags* op-tok) 0))
                   (let ((n1 (aref *tk-kind* (+ op-tok 1))))
                     (declare (type (unsigned-byte 32) n1))
                     (cond ((= n1 +k-eq+) +k-ge+)
                           ((= n1 +k-gt+) +k-shr+)
                           (t raw-op)))
                   raw-op))
           (ck (fold-common-ak lak rak))
           (sg (fold-signed-p ck))
           (res 0) (out-ak ck) (ok 0))
      (declare (type (unsigned-byte 64) rv res)
               (type (unsigned-byte 32) rak t0 t1 raw-op op ck out-ak ok))
      (cond
        ((= op +k-pipepipe+) (setq res (if (or (/= lv 0) (/= rv 0)) 1 0) out-ak 0 ok 1))
        ((= op +k-ampamp+) (setq res (if (and (/= lv 0) (/= rv 0)) 1 0) out-ak 0 ok 1))
        ((or (= op +k-shl+) (= op +k-shr+))
         (let* ((pk (if (= lak 0) 10 lak)) (bits (fold-bits pk)))
           (declare (type (unsigned-byte 32) pk bits))
           (when (and (< rv bits) (not (and (fold-signed-p rak) (/= (ash rv -63) 0))))
             (cond ((= op +k-shl+)
                    (when (or (not (fold-signed-p pk))
                              (and (= (ash lv -63) 0) (<= lv (ash (- (ash 1 (- bits 1)) 1) (- rv)))))
                      (setq res (fold-mask (wrap 64 (ash lv rv)) pk) out-ak pk ok 1)))
                   ((= op +k-shr+)
                    (setq res (if (and (fold-signed-p pk) (/= (ash lv -63) 0))
                                  (fold-mask (wrap 64 (lognot (ash (logxor lv #xFFFFFFFFFFFFFFFF) (- rv)))) pk)
                                  (fold-mask (ash lv (- rv)) pk))
                          out-ak pk ok 1))))))
        (t
         (let ((clv (fold-mask lv ck)) (crv (fold-mask rv ck)))
           (declare (type (unsigned-byte 64) clv crv))
           (cond
             ((= op +k-amp+) (setq res (fold-mask (logand clv crv) ck) ok 1))
             ((= op +k-pipe+) (setq res (fold-mask (logior clv crv) ck) ok 1))
             ((= op +k-caret+) (setq res (fold-mask (logxor clv crv) ck) ok 1))
             ((or (= op +k-plus+) (= op +k-minus+) (= op +k-star+))
              (cond
                ((not sg)
                 (setq res (fold-mask (cond ((= op +k-plus+) (wrap 64 (+ clv crv)))
                                            ((= op +k-minus+) (wrap 64 (- clv crv)))
                                            (t (wrap 64 (* clv crv))))
                                      ck)
                       ok 1))
                ;; safe signed folding: only when result cannot overflow 32/64-bit signed bounds
                (t
                 (let ((ml (if (/= (ash clv -63) 0) (wrap 64 (- 0 clv)) clv))
                       (mr (if (/= (ash crv -63) 0) (wrap 64 (- 0 crv)) crv))
                       (lim (if (= ck 10) #x3FFFFFFF #x3FFFFFFFFFFFFFFF)))
                   (declare (type (unsigned-byte 64) ml mr lim))
                   (cond
                     ((and (= op +k-plus+) (< ml lim) (< mr lim))
                      (setq res (fold-mask (wrap 64 (+ clv crv)) ck) ok 1))
                     ((and (= op +k-minus+) (< ml lim) (< mr lim))
                      (setq res (fold-mask (wrap 64 (- clv crv)) ck) ok 1))
                     ((and (= op +k-star+) (or (= mr 0) (< ml (floor lim mr))))
                      (setq res (fold-mask (wrap 64 (* clv crv)) ck) ok 1)))))))
             ((or (= op +k-slash+) (= op +k-percent+))
              (when (and (/= crv 0) (not sg))
                (setq res (fold-mask (if (= op +k-slash+) (floor clv crv) (mod clv crv)) ck) ok 1)))
             ((or (= op +k-eqeq+) (= op +k-ne+) (= op +k-lt+) (= op +k-le+) (= op +k-gt+) (= op +k-ge+))
              (let ((bx (if sg (logxor clv #x8000000000000000) clv))
                    (by (if sg (logxor crv #x8000000000000000) crv)))
                (declare (type (unsigned-byte 64) bx by))
                (setq res (if (cond ((= op +k-eqeq+) (= bx by))
                                    ((= op +k-ne+) (/= bx by))
                                    ((= op +k-lt+) (< bx by))
                                    ((= op +k-le+) (<= bx by))
                                    ((= op +k-gt+) (> bx by))
                                    (t (>= bx by)))
                              1 0)
                      out-ak 0 ok 1)))))))
      (if (or (= ok 0) (>= *ncv* +cv-cap+))
          0
          (progn
            (reclaim-top-node b)
            (reclaim-top-node a)
            (make-const-node t0 t1 res out-ak))))))

(defun close-node (kind)
  "the node of the last mark: its children are what was pushed since (with preliminary AST pruning when *PRUNE-AST*=1)"
  (declare (type (unsigned-byte 32) kind))
  (when (> *nmk* 0)
    (setq *nmk* (- *nmk* 1))
    (let* ((sp (aref *mk-sp* *nmk*)) (n (- *sp* sp)) (t0 (aref *mk-t0* *nmk*)) (op (aref *mk-op* *nmk*)))
      (declare (type (unsigned-byte 32) sp n t0 op))
      (when (= *prune-ast* 1)
        ;; 1. Prune attribute & delete-message subtrees completely (reclaiming their inner +n-tt+ / leaves)
        (when (or (= kind +n-attr+) (= kind +n-delete-msg+))
          (loop while (> *sp* sp)
                do (setq *sp* (- *sp* 1))
                   (reclaim-top-node (aref *stk* *sp*)))
          (return-from close-node nil))
        ;; 2. Elide redundant parenthesized expressions except around qid/member (decltype((x)) / sizeof(T))
        (when (and (= kind +n-paren-expr+) (= n 1))
          (let* ((c (aref *stk* sp)) (ck (aref *nd-kind* c)))
            (declare (type (unsigned-byte 32) c ck))
            (when (and (/= ck +n-qid+) (/= ck +n-member+))
              (return-from close-node nil))))
        ;; 3. Fold pure integer unary expressions at parse time
        (when (and (= kind +n-unary+) (= n 1))
          (let ((fn (try-fold-unary-node op (aref *stk* sp) t0 *pos*)))
            (declare (type (unsigned-byte 32) fn))
            (when (/= fn 0)
              (setq *sp* sp)
              (push-node fn)
              (return-from close-node nil))))
        ;; 4. Fold pure constant ternary expressions at parse time
        (when (and (= kind +n-cond+) (= n 3))
          (let ((c (aref *stk* sp)) (x (aref *stk* (+ sp 1))) (y (aref *stk* (+ sp 2))))
            (declare (type (unsigned-byte 32) c x y))
            (when (/= (fold-read-const c) 0)
              (let ((cv *fold-val*))
                (declare (type (unsigned-byte 64) cv))
                (when (/= (fold-read-const x) 0)
                  (let ((xv *fold-val*) (xak *fold-ak*))
                    (declare (type (unsigned-byte 64) xv) (type (unsigned-byte 32) xak))
                    (when (/= (fold-read-const y) 0)
                      (let ((yv *fold-val*) (yak *fold-ak*))
                        (declare (type (unsigned-byte 64) yv) (type (unsigned-byte 32) yak))
                        (when (and (= xak yak) (< *ncv* +cv-cap+))
                          (reclaim-top-node y)
                          (reclaim-top-node x)
                          (reclaim-top-node c)
                          (let ((fn (make-const-node t0 *pos* (if (/= cv 0) xv yv) xak)))
                            (declare (type (unsigned-byte 32) fn))
                            (when (/= fn 0)
                              (setq *sp* sp)
                              (push-node fn)
                              (return-from close-node nil)))))))))))))
      (let ((first *nlst*))
        (declare (type (unsigned-byte 32) first))
        (if (> (+ first n) +node-cap+)
            (refuse-tok +why-tree-full+ *pos*)
            (progn
              (dotimes (k n) (setf (aref *lst* (+ first k)) (aref *stk* (+ sp k))))
              (setq *nlst* (+ first n) *sp* sp)
              (push-node (new-node kind t0 *pos* op first n))))))))

(defun drop () "forget the last mark, its children stay" (when (> *nmk* 0) (setq *nmk* (- *nmk* 1))))

(defun leaf ()
  "a leaf of the token just consumed"
  (when (> *pos* 0)
    (push-node (new-node +n-leaf+ (- *pos* 1) *pos* (- *pos* 1) *nlst* 0))))

(defun child (i k)
  (declare (type (unsigned-byte 32) i k))
  (aref *lst* (+ (aref *nd-first* i) k)))
