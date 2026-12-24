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
      "comma" "throw" "co-yield" "braced" "designated" "expand" "fold-right"))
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
(defconstant +stk-cap+ 131072 "the nodes and the marks that are open")

(defarray *nd-kind* +node-cap+)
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
(defvar *nnodes* 0)
(defvar *nlst* 0)
(defvar *sp* 0)
(defvar *nmk* 0)
(defvar *pos* 0 "the parser's token")
(declaim (type (unsigned-byte 32) *nnodes* *nlst* *sp* *nmk* *pos*))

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

(defun close-node (kind)
  "the node of the last mark: its children are what was pushed since"
  (declare (type (unsigned-byte 32) kind))
  (when (> *nmk* 0)
    (setq *nmk* (- *nmk* 1))
    (let* ((sp (aref *mk-sp* *nmk*)) (n (- *sp* sp)) (first *nlst*))
      (declare (type (unsigned-byte 32) sp n first))
      (if (> (+ first n) +node-cap+)
          (refuse-tok +why-tree-full+ *pos*)
          (progn
            (dotimes (k n) (setf (aref *lst* (+ first k)) (aref *stk* (+ sp k))))
            (setq *nlst* (+ first n) *sp* sp)
            (push-node (new-node kind (aref *mk-t0* *nmk*) *pos* (aref *mk-op* *nmk*) first n)))))))

(defun drop () "forget the last mark, its children stay" (when (> *nmk* 0) (setq *nmk* (- *nmk* 1))))

(defun leaf ()
  "a leaf of the token just consumed"
  (when (> *pos* 0)
    (push-node (new-node +n-leaf+ (- *pos* 1) *pos* (- *pos* 1) *nlst* 0))))

(defun child (i k)
  (declare (type (unsigned-byte 32) i k))
  (aref *lst* (+ (aref *nd-first* i) k)))
