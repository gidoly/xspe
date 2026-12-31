;;;; sxgcd.lisp - core's codecs (DEFCODEC-FN) built as grv nodes: SX's codec sink where the GPU host is not Vulkan.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; sx.lisp's DEFINE-SX-CODECS writes each codec function of core (lib/texfmt/bc.lisp, lib/texfmt/astc.lisp, lib/texfmt/etc.lisp) as a SPIR-V
;;;; function; DEFINE-SXG-CODECS, here, writes each as a builder: (defun SXG-CD-<NAME> (args) ...) makes the
;;;; function's nodes in the graph being built (sxgrv.lisp) and gives its value's node. The body is the same
;;;; one, normalized by sxcd.lisp (SX-CD-ALPHA); what SPIR-V has and grv has not is made of grv's own:
;;;;
;;;;   a variable set (setq)   a Lisp local of the builder holding the variable's node; an if whose arms
;;;;                           set variables is a γ whose outputs they are (SXG-IF-), a loop a θ inside a γ
;;;;                           (while c: if c, do ... while c) whose values they are (SXG-LOOP-). An if of
;;;;                           arms that only compute (no memory, no calls, no variable set) is a select.
;;;;   an early exit           (return-from f v) and (return): flags (SXG-CD-EXITS, at build time): the
;;;;                           statements after one are in a γ on the flag, a loop's test reads it
;;;;   a table (DEFCODEC-TABLE) memory of binding 2: a table no codec writes in the constant pool (its words
;;;;                           at the parameter block's word POOL; *SXG-CD-POOL-DATA*, one u32 an element),
;;;;                           a table one writes in the invocation's frame of scratch (+SXG-CD-FRAME+ words,
;;;;                           a thread's 16 lanes' word k side by side: lane l's at frame + 64 k + 4 l),
;;;;                           zeroed at the start as SPIR-V's Private variables are
;;;;   a call                  the callee's builder (its nodes made at the call: inlined)
;;;; As in sx.lisp: (floor a b) and (mod a b) unsigned, a comparison or min or max signed when an operand's
;;;; kind is (0), ash by a variable a select of the two shifts, ldb's width a literal; core's ctz, popcnt,
;;;; integer-length (bits.lisp) on grv's popcnt and clz.
;;;;
;;;;   (sxg-codec-begin pool scratch tidx words)
;;;;                                         the pool's and the scratch's byte offsets, the invocation's
;;;;                                         index (16 lanes a thread), the frame's words
;;;;   (sxg-codec-frame fn)                  the words of FN's frame: to the end of the last table it reaches
;;;;                                         (a thread's scratch is 64 bytes a word)
;;;;   (sxg-codec-zero fn)                   FN's tables of the frame zeroed
;;;;   (sxg-codec-call fn args...)           FN's value
;;;;   (sxg-codec-aref table idx)            element IDX (a node) of TABLE

(in-package :present)

(defconstant +sxg-cd-binding+ 2 "the binding of the codecs' tables: the pool and the scratch")
(defconstant +sxg-cd-local-max+ 80 "max mutable codec frame (words) promoted to per-invocation local alloca (0 global scratch)")

(declaim (type u32 *sxg-cd-pool* *sxg-cd-frame* *sxg-cd-priv-binding* *sxg-cd-priv-shift* *sxg-cd-local* *sxg-cd-local-allow* *sxg-cd-lds*))
(defparameter *sxg-cd-pool* 0 "the node of the pool's byte offset")
(defparameter *sxg-cd-frame* 0 "the node of this lane's frame: its word 0's byte offset")
(defparameter *sxg-cd-priv-binding* 2 "binding for mutable scratch tables (2 = SSBO, 3 = per-invocation Private)")
(defparameter *sxg-cd-priv-shift* 6 "log2 byte stride per scratch word (6 = 16-lane SSBO, 2 = per-invocation Private)")
(defparameter *sxg-cd-local* 0 "1 when mutable codec tables use per-invocation local-load/local-store (alloca, 0 global scratch)")
(defparameter *sxg-cd-local-allow* 0 "1 when the target GRV backend lowers local-load/local-store to per-invocation local storage")
(defparameter *sxg-cd-lds* 0 "1 when mutable codec tables use 64-lane SoA workgroup-shared LDS (lds[word * 64 + lane])")

(defun sxg-cd-local-frame-p (words)
  "1 when a codec frame of WORDS (1..+SXG-CD-LOCAL-MAX+) should use per-invocation local-load/local-store"
  (declare (type u32 words))
  (if (and (= *sxg-cd-local-allow* 1) (> words 0) (<= words +sxg-cd-local-max+)) 1 0))

(defun sxg-cd-scratch-words (words &optional (local-allow *sxg-cd-local-allow*))
  "global scratch words per lane needed for a codec frame of WORDS (0 when promoted to per-invocation local alloca)"
  (declare (type u32 words local-allow))
  (if (and (= local-allow 1) (> words 0) (<= words +sxg-cd-local-max+)) 0 words))

(defun sxg-cd-mut-shift ()
  (cond ((= *sxg-cd-lds* 1) 8)
        ((or (= *sxg-cd-priv-shift* 2) (= *sxg-cd-local* 1)) 2)
        (t *sxg-cd-priv-shift*)))

(defun sxg-cd-binding (mut)
  (declare (type u32 mut))
  (if (= mut 1) *sxg-cd-priv-binding* +sxg-cd-binding+))

(defun sxg-cd-load (mut addr)
  (declare (type u32 mut addr))
  (cond ((and (= mut 1) (= *sxg-cd-lds* 1)) (sxg-lds-load addr))
        ((and (= mut 1) (= *sxg-cd-local* 1)) (sxg-local-load addr))
        (t (sxg-load (sxg-cd-binding mut) addr))))

(defun sxg-cd-store (mut addr v)
  (declare (type u32 mut addr v))
  (cond ((and (= mut 1) (= *sxg-cd-lds* 1)) (sxg-lds-store addr v))
        ((and (= mut 1) (= *sxg-cd-local* 1)) (sxg-local-store addr v))
        (t (sxg-store (sxg-cd-binding mut) addr v))))

(defun sxg-codec-set-lds (lane)
  "Route mutable codec tables to 64-lane SoA workgroup LDS at slot LANE (byte offset LANE << 2, 256B word stride)."
  (declare (type u32 lane))
  (setq *sxg-cd-lds* 1
        *sxg-cd-local* 0
        *sxg-cd-frame* (sxg-node "shl" lane (sxg-const 2)))
  nil)

(defun sxg-cd-taddr (mut off)
  "the byte offset of word OFF of the frame (MUT 1) or the pool"
  (declare (type u32 mut off))
  (if (= mut 1)
      (sxg-node "add" *sxg-cd-frame* (sxg-const (ash off (sxg-cd-mut-shift))))
      (sxg-node "add" *sxg-cd-pool* (sxg-const (* off 4)))))

(defun sxg-cd-addr (base mut idx)
  "element IDX of the table at BASE (of the frame: MUT 1)"
  (declare (type u32 base mut idx))
  (sxg-node "add" base (sxg-node "shl" idx (sxg-const (if (= mut 1) (sxg-cd-mut-shift) 2)))))

(defun sxg-cd-ash (x k signed)
  "X shifted by the signed K: left where K >= 0, right (arithmetic when SIGNED 1) by -K"
  (declare (type u32 x k signed))
  (sxg-node "select" (sxg-node "slt" k (sxg-const 0))
            (if (= signed 1)
                (sxg-node "asr" x (sxg-node "sub" (sxg-const 0) k))
                (sxg-node "shr" x (sxg-node "sub" (sxg-const 0) k)))
            (sxg-node "shl" x k)))

(defun sxg-cd-bsel (c a b)
  "the bool A where the bool C holds, else B"
  (declare (type u32 c a b))
  (sxg-node "bor" (sxg-node "band" c a) (sxg-node "band" (sxg-node "bnot" c) b)))

(defun sxg-cd-zero (off n)
  "words OFF .. OFF + N - 1 (N > 0) of the frame := 0, in a loop (skipped for OpConstantNull Private arrays)"
  (declare (type u32 off n))
  (when (= *sxg-cd-priv-shift* 2) (return-from sxg-cd-zero nil))
  (setf (aref *sxg-vals* 0) (sxg-const 0) (aref *sxg-vtys* 0) isel::+grv-u32+)
  (let* ((lp (sxg-loop-begin 1)) (i (aref *sxg-vals* 0)) (i2 (sxg-node "add" i (sxg-const 1))))
    (declare (type u32 lp i i2))
    (sxg-cd-store 1 (sxg-cd-addr *sxg-cd-frame* 1 (sxg-node "add" i (sxg-const off))) (sxg-const 0))
    (setf (aref *sxg-vals* 0) i2 (aref *sxg-vtys* 0) isel::+grv-u32+)
    (sxg-loop-end lp 1 (sxg-node "ult" i2 (sxg-const n))))
  nil)

;;; ---- build time

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *sxg-cd-tables* nil "((sym mut off ek) ...): DEFINE-SXG-CODECS's tables, for SXG-CODEC-AREF")
  (defun sxg-cd-has (f pred)
    "1 when PRED holds of a cons of F"
    (and (consp f) (or (funcall pred f) (some (lambda (x) (sxg-cd-has x pred)) (if (consp (car f)) f (cdr f))))))

  (defun sxg-cd-rf-p (f) (sxg-cd-has f (lambda (x) (eq (car x) 'return-from))))

  (defun sxg-cd-brk-p (f)
    "F has a (return) of the loop around it (not of a loop in it)"
    (and (consp f) (not (eq (car f) 'loop-while))
         (or (eq (car f) 'return) (some #'sxg-cd-brk-p (if (consp (car f)) f (cdr f))))))

  (defun sxg-cd-sets (f)
    "the variables F sets"
    (let ((out nil))
      (labels ((walk (x) (when (consp x)
                           (when (eq (car x) 'setq) (pushnew (second x) out))
                           (mapc #'walk (if (consp (car x)) x (cdr x))))))
        (walk f))
      out))

  (defun sxg-cd-pure-p (f fn-syms)
    "F only computes: no memory, no call, no variable set, no loop"
    (not (sxg-cd-has f (lambda (x) (or (member (car x) '(setq aset aref loop-while return return-from))
                                       (member (car x) fn-syms))))))

  ;; early exits made flags: RF (returned) and RV (the value), BRK (the loop around ended)

  (defun sxg-cd-guard (flags body)
    "BODY where none of FLAGS is set"
    (if (null flags)
        body
        `(if ,(reduce (lambda (acc fl) `(if ,acc (not ,fl) nil)) (cdr flags) :initial-value `(not ,(car flags)))
             ,body nil)))

  (defun sxg-cd-assign (v e)
    "the statement setting V to E's value, pushed into E's tails"
    (if (and (consp e) (or (sxg-cd-rf-p e) (sxg-cd-has e (lambda (x) (eq (car x) 'return)))))
        (case (car e)
          ((progn) `(progn ,@(butlast (cdr e)) ,(sxg-cd-assign v (car (last e)))))
          ((if) `(if ,(second e) ,(sxg-cd-assign v (third e)) ,(sxg-cd-assign v (fourth e))))
          ((let) `(let ,(second e) ,(sxg-cd-assign v (third e))))
          ((return-from return loop-while) e)
          (t (error "sxgcd: an early exit inside the expression ~S" e)))
        `(setq ,v ,e)))

  (defun sxg-cd-st (f rf rv brk)
    "statement F with its early exits made flags RF RV BRK"
    (if (not (consp f))
        f
        (case (car f)
          ((progn)
           (let ((xs (cdr f)))
             (if (null xs)
                 nil
                 (let* ((x (car xs)) (tx (sxg-cd-st x rf rv brk)) (rest (cdr xs)))
                   (if (null rest)
                       tx
                       (let ((flags (append (and rf (sxg-cd-rf-p x) (list rf)) (and brk (sxg-cd-brk-p x) (list brk)))))
                         `(progn ,tx ,(sxg-cd-guard flags (sxg-cd-st `(progn ,@rest) rf rv brk)))))))))
          ((if) `(if ,(second f) ,(sxg-cd-st (third f) rf rv brk) ,(sxg-cd-st (fourth f) rf rv brk)))
          ((let)
           (when (some (lambda (b) (sxg-cd-rf-p (second b))) (second f))
             (error "sxgcd: an early exit in a let's value ~S" f))
           `(let ,(second f) ,(sxg-cd-st (third f) rf rv brk)))
          ((loop-while)
           (let* ((b (and (sxg-cd-brk-p (third f)) (gensym "BRK")))
                  (flags (append (and rf (sxg-cd-rf-p (third f)) (list rf)) (and b (list b))))
                  (lp `(loop-while ,(if flags (sxg-cd-guard flags (second f)) (second f))
                                   ,(sxg-cd-st (third f) rf rv b))))
             (if b `(let ((,b nil 2)) ,lp) lp)))
          ((setq) (if (sxg-cd-rf-p (third f)) (sxg-cd-st (sxg-cd-assign (second f) (third f)) rf rv brk) f))
          ((return-from) (if rv `(progn (setq ,rv ,(third f)) (setq ,rf t)) `(setq ,rf t)))
          ((return) (unless brk (error "sxgcd: a return out of no loop")) `(setq ,brk t))
          (t (when (or (sxg-cd-rf-p f) (sxg-cd-brk-p f)) (error "sxgcd: an early exit in ~S" f)) f))))

  (defun sxg-cd-exits (body rk)
    "a function's BODY (its value of kind RK, or :void) with no early exit"
    (if (not (or (sxg-cd-rf-p body) (sxg-cd-brk-p body)))
        body
        (let ((rf (gensym "RF")) (rv (and (not (eq rk :void)) (gensym "RV"))))
          (if rv
              `(let ((,rf nil 2)) (let ((,rv ,(if (eql rk 2) nil 0) ,rk))
                                    (progn ,(sxg-cd-st (sxg-cd-assign rv body) rf rv nil) ,rv)))
              `(let ((,rf nil 2)) ,(sxg-cd-st body rf nil nil))))))

  ;; the builder's code

  (defun sxg-cd-ty (k) (if (eql k 2) 'isel::+grv-bool+ 'isel::+grv-u32+))

  (defun sxg-cd-carry (vars kenv at)
    "the forms staging VARS (from slot AT) with their types"
    (loop for v in vars for i from at
          collect `(setf (aref *sxg-vals* ,i) ,v (aref *sxg-vtys* ,i) ,(sxg-cd-ty (cdr (assoc v kenv))))))

  (defun sxg-cd-take (vars at)
    (loop for v in vars for i from at collect `(setq ,v (aref *sxg-vals* ,i))))

  (defun sxg-cd-emit (f kenv vn cx)
    "the builder's form of the normalized F (its node when VN, else 0); CX: (consts tables fns table-kinds
     fn-ret-kinds), TABLES ((sym mut off ek) ...), FNS ((name builder rk pks pmuts) ...)"
    (destructuring-bind (consts tables fns table-kinds fn-ret-kinds) cx
      (labels ((kind (x) (sx-cd-infer x kenv table-kinds fn-ret-kinds consts))
               (e (x) (sxg-cd-emit x kenv t cx))
               (signed-p (xs) (some (lambda (x) (eql (kind x) 0)) xs))
               (mut-of (arr) (cond ((assoc arr tables) (second (assoc arr tables)))
                                   ((assoc arr kenv) (let ((k (cdr (assoc arr kenv)))) (if (consp k) (fourth k) 1)))
                                   (t (error "sxgcd: no table ~S" arr))))
               (chain (op xs) (reduce (lambda (acc x) `(sxg-node ,op ,acc ,(e x))) (cdr xs) :initial-value (e (car xs)))))
        (cond
          ((integerp f) (if vn `(sxg-const ,(ldb (byte 32 0) f)) 0))
          ((eq f t) (if vn '(sxg-bconst 1) 0))
          ((null f) (if vn '(sxg-bconst 0) 0))
          ((symbolp f)
           (cond ((assoc f kenv) f)
                 ((assoc f consts) `(sxg-const ,(ldb (byte 32 0) (second (assoc f consts)))))
                 ((assoc f tables) `(sxg-cd-taddr ,(second (assoc f tables)) ,(third (assoc f tables))))
                 (t (error "sxgcd: no variable ~S" f))))
          (t
           (let ((h (car f)) (a (cdr f)))
             (case h
               ((the) (sxg-cd-emit (second a) kenv vn cx))
               ((wrap) (if (>= (first a) 32) (e (second a))
                           `(sxg-node "and" ,(e (second a)) (sxg-const ,(- (ash 1 (first a)) 1)))))
               ((sext) (let ((s (- 32 (first a))))
                         `(sxg-node "asr" (sxg-node "shl" ,(e (second a)) (sxg-const ,s)) (sxg-const ,s))))
               ((ldb)
                (let* ((w (second (first a))) (pos (third (first a)))
                       (sh (if (eql pos 0) (e (second a)) `(sxg-node "shr" ,(e (second a)) ,(e pos)))))
                  (unless (integerp w) (error "sxgcd: ldb of a width not literal ~S" f))
                  (if (< w 32) `(sxg-node "and" ,sh (sxg-const ,(- (ash 1 w) 1))) sh)))
               ;; core's bits.lisp: popcnt, ctz, integer-length
               ((popcnt) `(sxg-node "popcnt" ,(e `(ldb (byte ,(first a) 0) ,(second a)))))
               ((integer-length) `(sxg-node "sub" (sxg-const 32) (sxg-node "clz" ,(e (first a)))))
               ((ctz)
                (let ((v (gensym "V")) (lo (gensym "LO")))
                  `(let* ((,v ,(e `(ldb (byte ,(first a) 0) ,(second a))))
                          (,lo (sxg-node "and" ,v (sxg-node "sub" (sxg-const 0) ,v))))
                     (declare (type u32 ,v ,lo))
                     (sxg-node "select" (sxg-node "eq" ,v (sxg-const 0)) (sxg-const ,(first a))
                               (sxg-node "sub" (sxg-const 31) (sxg-node "clz" ,lo))))))
               ((let)
                ;; the bindings' names are distinct (SX-CD-ALPHA): one after another is LET's meaning
                (let* ((b (first (first a))) (g (first b)) (dk (third b))
                       (k (if (eq dk :infer) (kind (second b)) dk))
                       (rk (if (member k '(0 2 5)) k 5)))
                  `(let ((,g ,(e (second b))))
                     (declare (type u32 ,g))
                     ,(sxg-cd-emit (if (rest (first a)) `(let ,(rest (first a)) ,(second a)) (second a))
                                   (acons g rk kenv) vn cx))))
               ((progn)
                (if (null a)
                    0
                    `(progn ,@(loop for x on a collect (sxg-cd-emit (car x) kenv (and vn (null (cdr x))) cx)))))
               ((setq) `(setq ,(first a) ,(e (second a))))
               ((aref)
                `(sxg-cd-load ,(mut-of (first a)) (sxg-cd-addr ,(e (first a)) ,(mut-of (first a)) ,(e (second a)))))
               ((aset)
                `(progn (sxg-cd-store ,(mut-of (first a)) (sxg-cd-addr ,(e (first a)) ,(mut-of (first a)) ,(e (second a)))
                                      ,(e (third a)))
                        0))
               ((if)
                ;; NIL an arm of a bool's if (and, or): false
                (let* ((k1 (if (and (null (second a)) (eql (kind (third a)) 2)) 2 (kind (second a))))
                       (k2 (if (and (null (third a)) (eql k1 2)) 2 (kind (third a))))
                       (val (and vn (not (member k1 '(:void :term))) (not (member k2 '(:void :term)))))
                       (rk (if (and (eql k1 2) (eql k2 2)) 2 5))
                       (fn-syms (mapcar #'first fns)))
                  (when (member (kind (first a)) '(:void :term))
                    (error "sxgcd: an if on no value ~S" f))
                  (if (and val (sxg-cd-pure-p (second a) fn-syms) (sxg-cd-pure-p (third a) fn-syms))
                      (if (eql rk 2)
                          `(sxg-cd-bsel ,(e (first a)) ,(e (second a)) ,(e (third a)))
                          `(sxg-node "select" ,(e (first a)) ,(e (second a)) ,(e (third a))))
                      (let* ((vars (remove-if-not (lambda (v) (let ((k (cdr (assoc v kenv)))) (and k (not (consp k)))))
                                                  (union (sxg-cd-sets (second a)) (sxg-cd-sets (third a)))))
                             (n (+ (length vars) (if val 1 0)))
                             (saved (mapcar (lambda (v) (declare (ignore v)) (gensym "S")) vars))
                             (tok (gensym "TOK")) (r (gensym "R"))
                             (kenv2 (if val (acons r rk kenv) kenv)))
                        `(let ((,tok (sxg-if-begin ,(e (first a)))) ,@(mapcar #'list saved vars) (,r 0))
                           (declare (type u32 ,tok ,r ,@saved) (ignorable ,@saved))
                           ,(if val `(setq ,r ,(sxg-cd-emit (second a) kenv t cx)) (sxg-cd-emit (second a) kenv nil cx))
                           ,@(sxg-cd-carry (if val (append vars (list r)) vars) kenv2 0)
                           (sxg-if-else ,tok ,n)
                           ,@(mapcar (lambda (v s) `(setq ,v ,s)) vars saved)
                           ,(if val `(setq ,r ,(sxg-cd-emit (third a) kenv t cx)) (sxg-cd-emit (third a) kenv nil cx))
                           ,@(sxg-cd-carry (if val (append vars (list r)) vars) kenv2 0)
                           (sxg-if-end ,tok ,n)
                           ,@(sxg-cd-take (if val (append vars (list r)) vars) 0)
                           ,(if val r 0))))))
               ((loop-while)
                (let* ((vars (remove-if-not (lambda (v) (let ((k (cdr (assoc v kenv)))) (and k (not (consp k)))))
                                            (union (sxg-cd-sets (first a)) (sxg-cd-sets (second a)))))
                       (n (length vars))
                       (saved (mapcar (lambda (v) (declare (ignore v)) (gensym "S")) vars))
                       (tok (gensym "TOK")) (lp (gensym "LP")) (p (gensym "P")))
                  `(let ((,tok (sxg-if-begin ,(e (first a)))) ,@(mapcar #'list saved vars))
                     (declare (type u32 ,tok ,@saved) (ignorable ,@saved))
                     ,@(sxg-cd-carry vars kenv 0)
                     (let ((,lp (sxg-loop-begin ,n)))
                       (declare (type u32 ,lp))
                       ,@(sxg-cd-take vars 0)
                       ,(sxg-cd-emit (second a) kenv nil cx)
                       (let ((,p ,(e (first a))))
                         (declare (type u32 ,p))
                         ,@(sxg-cd-carry vars kenv 0)
                         (sxg-loop-end ,lp ,n ,p)))
                     ,@(sxg-cd-take vars 0)
                     ,@(sxg-cd-carry vars kenv 0)
                     (sxg-if-else ,tok ,n)
                     ,@(mapcar (lambda (v s) `(setq ,v ,s)) vars saved)
                     ,@(sxg-cd-carry vars kenv 0)
                     (sxg-if-end ,tok ,n)
                     ,@(sxg-cd-take vars 0)
                     0)))
               ((not) `(sxg-node "bnot" ,(e (first a))))
               ((lognot) `(sxg-node "not" ,(e (first a))))
               ((-) (if (null (cdr a)) `(sxg-node "sub" (sxg-const 0) ,(e (first a))) (chain "sub" a)))
               ((+) (chain "add" a))
               ((*) (chain "mul" a))
               ((logand) (chain "and" a))
               ((logior) (chain "or" a))
               ((logxor) (chain "xor" a))
               ((ash)
                (let ((k (second a)) (sg (if (eql (kind (first a)) 0) 1 0)))
                  (cond ((not (integerp k)) `(sxg-cd-ash ,(e (first a)) ,(e k) ,sg))
                        ((= k 0) (e (first a)))
                        ((> k 0) `(sxg-node "shl" ,(e (first a)) (sxg-const ,k)))
                        (t `(sxg-node ,(if (= sg 1) "asr" "shr") ,(e (first a)) (sxg-const ,(- k)))))))
               ((floor) `(sxg-node "udiv" ,(e (first a)) ,(e (second a))))
               ((mod) `(sxg-node "urem" ,(e (first a)) ,(e (second a))))
               ((min max)
                (let ((x (gensym "X")) (y (gensym "Y")) (lt (if (signed-p a) "slt" "ult")))
                  `(let ((,x ,(e (first a))) (,y ,(e (second a))))
                     (declare (type u32 ,x ,y))
                     (sxg-node "select" ,(if (eq h 'min) `(sxg-node ,lt ,x ,y) `(sxg-node ,lt ,y ,x)) ,x ,y))))
               ((< <= > >=)
                (let ((sg (signed-p a)) (x (e (first a))) (y (e (second a))))
                  (ecase h
                    ((<) `(sxg-node ,(if sg "slt" "ult") ,x ,y))
                    ((<=) `(sxg-node ,(if sg "sle" "ule") ,x ,y))
                    ((>) `(sxg-node ,(if sg "slt" "ult") ,y ,x))
                    ((>=) `(sxg-node ,(if sg "sle" "ule") ,y ,x)))))
               ((=) `(sxg-node "eq" ,(e (first a)) ,(e (second a))))
               ((/=) `(sxg-node "ne" ,(e (first a)) ,(e (second a))))
               ((eq) (if (eql (kind (first a)) 2)
                         `(sxg-node "bnot" (sxg-node "bxor" ,(e (first a)) ,(e (second a))))
                         `(sxg-node "eq" ,(e (first a)) ,(e (second a)))))
               (t
                (let ((fn (assoc h fns)))
                  (unless fn (error "sxgcd: no codec function ~S" h))
                  `(,(second fn) ,@(mapcar #'e a))))))))))))

(defmacro define-sxg-codecs ()
  "every codec function of core as a grv builder SXG-CD-<NAME>, the pool's data, the frame's size, and
   SXG-CD-ZERO-<NAME> for each (its frame's tables zeroed)"
  (let* ((consts *codec-consts*) (tables (reverse *codec-tables*)) (fns (reverse *codec-fns*))
         (fn-syms (mapcar #'first fns))
         (written nil) (tinfo nil) (pool nil) (npool 0) (nframe 0) (table-kinds nil) (fninfo nil) (fn-ret-kinds nil)
         (defs nil))
    ;; the tables a codec writes: the frame's; the others the pool's
    (dolist (fn fns)
      (labels ((walk (x) (when (consp x)
                           (when (eq (car x) 'setf)
                             (loop for place in (cdr x) by #'cddr
                                   when (and (consp place) (eq (car place) 'aref))
                                     do (pushnew (second place) written)))
                           ;; a body is a list of forms, a let's bindings a list of lists
                           (mapc #'walk (if (consp (car x)) x (cdr x))))))
        (walk (fourth fn))))
    (let ((group-offs nil))
      (dolist (tb tables)
        (destructuring-bind (name et len init &optional nozero group) tb
          (let ((ek (sx-cd-kind-of-type et)) (mut (if (member name written) 1 0)))
            (push (cons name (list ek len)) table-kinds)
            (when (and (= mut 1) (not (eql init 0)))
              (error "sxgcd: the table ~S is written and not zeroed at first" name))
            (if (= mut 1)
                (let* ((cell (or (assoc group group-offs)
                                 (let ((c (cons group 0))) (push c group-offs) c)))
                       (off (cdr cell)))
                  (push (list name 1 off ek nozero) tinfo)
                  (setf (cdr cell) (+ off len))
                  (when (> (cdr cell) nframe) (setq nframe (cdr cell))))
                (progn
                  (push (list name 0 npool ek nil) tinfo)
                  (dotimes (i len)
                    (push (ldb (byte 32 0) (if (integerp init) init (nth i init))) pool))
                  (incf npool len)))))))
    ;; the functions' kinds, as DEFINE-SX-CODECS
    (dolist (fn fns)
      (destructuring-bind (name params decls body) fn
        (let* ((pdecl (sx-cd-parse-decls decls))
               (pks (mapcar (lambda (p) (or (cdr (assoc p pdecl)) 5)) params))
               (norm (sx-cd-alpha (sx-cd-seq body) nil consts))
               (k (sx-cd-infer norm (mapcar #'cons params pks) table-kinds fn-ret-kinds consts))
               (rk (cond ((member k '(:void :term)) :void) ((eql k 0) 0) ((eql k 2) 2) (t 5))))
          (push (cons name rk) fn-ret-kinds)
          (push (list name (intern (format nil "SXG-CD-~A" (symbol-name name)) :present) rk pks) fninfo))))
    ;; an array parameter's storage: its call sites' tables (one kind for all of them)
    (let ((pmut nil) (again t))
      (loop while again
            do (setq again nil)
               (dolist (fn fns)
                 (labels ((walk (x)
                            (when (consp x)
                              (let ((callee (assoc (car x) fninfo)))
                                (when callee
                                  (loop for arg in (cdr x) for i from 0
                                        for pk = (nth i (fourth callee))
                                        when (consp pk)
                                          do (let ((m (cond ((assoc arg tinfo) (second (assoc arg tinfo)))
                                                            ((assoc (cons (first fn) (position arg (second fn))) pmut
                                                                    :test #'equal)
                                                             (cdr (assoc (cons (first fn) (position arg (second fn)))
                                                                         pmut :test #'equal)))))
                                                   (key (cons (car x) i)))
                                               (when m
                                                 (let ((old (assoc key pmut :test #'equal)))
                                                   (cond ((null old) (push (cons key m) pmut) (setq again t))
                                                         ((/= (cdr old) m)
                                                          (error "sxgcd: ~S's table argument ~D is of the pool and of the frame"
                                                                 (car x) i)))))))))
                              (mapc #'walk (if (consp (car x)) x (cdr x))))))
                   (walk (fourth fn)))))
      (setq *sxg-cd-tables* tinfo)
      ;; the builders
      (let ((cx (list consts tinfo fninfo table-kinds fn-ret-kinds)))
        (dolist (fn fns)
          (destructuring-bind (name params decls body) fn
            (declare (ignore decls))
            (let* ((info (assoc name fninfo)) (rk (third info)) (pks (fourth info))
                   (gs (mapcar (lambda (p) (gensym (symbol-name p))) params))
                   (kenv (loop for g in gs for pk in pks for i from 0
                               collect (cons g (if (consp pk)
                                                   (list :arr (second pk) (third pk)
                                                         (or (cdr (assoc (cons name i) pmut :test #'equal)) 1))
                                                   pk))))
                   (norm (sxg-cd-exits (sx-cd-alpha (sx-cd-seq body) (mapcar #'cons params gs) consts) rk)))
              (push `(defun ,(second info) ,gs
                       (declare (type u32 ,@gs) (ignorable ,@gs))
                       ,(sxg-cd-emit norm kenv (not (eq rk :void)) cx))
                    defs)
              ;; the frame's tables it reaches, zeroed
              (let ((reach nil) (seen nil))
                (labels ((visit (fname)
                           (unless (member fname seen)
                             (push fname seen)
                             (multiple-value-bind (ts fs) (sx-cd-refs (fourth (assoc fname fns)) fn-syms (mapcar #'first tables))
                               (dolist (tb ts) (when (= (second (assoc tb tinfo)) 1) (pushnew tb reach)))
                               (mapc #'visit fs)))))
                  (visit name))
                (push `(defun ,(intern (format nil "SXG-CD-ZERO-~A" (symbol-name name)) :present) ()
                         ,@(loop for tb in reach for ti = (assoc tb tinfo)
                                 unless (fifth ti)
                                   collect `(sxg-cd-zero ,(third ti) ,(third (assoc tb table-kinds))))
                         nil)
                      defs)
                ;; its frame's words: to the end of the last table it reaches
                (push `(defun ,(intern (format nil "SXG-CD-FRAME-~A" (symbol-name name)) :present) ()
                         ,(or (loop for tb in reach for ti = (assoc tb tinfo)
                                    maximize (+ (third ti) (third (assoc tb table-kinds))))
                              0))
                      defs))))))
      `(progn
         (defconstant +sxg-cd-frame+ ,nframe "the words of an invocation's frame: the tables the codecs write")
         (defconstant +sxg-cd-pool-words+ ,npool "the pool's words: the tables no codec writes")
         (declaim (type (simple-array u32 (,(max 1 npool))) *sxg-cd-pool-data*))
         (defparameter *sxg-cd-pool-data*
           (let ((a (make-array ,(max 1 npool) :element-type 'u32))
                 (i 0))
             (declare (type u32 i))
             (dolist (v ',(or (reverse pool) '(0)) a)
               (setf (aref a i) v)
               (incf i))))
         (defun sxg-codec-begin (pool scratch tidx words)
           "the codecs' tables: the pool at byte POOL, this invocation's frame of WORDS (SXG-CODEC-FRAME) in
            per-invocation local alloca (when *SXG-CD-LOCAL-ALLOW* = 1, WORDS <= +SXG-CD-LOCAL-MAX+, and *SXG-CD-PRIV-SHIFT* /= 2),
            Private zero-based arrays (when *SXG-CD-PRIV-SHIFT* = 2), or SCRATCH by its index TIDX"
           (declare (type u32 pool scratch tidx words))
           (let ((loc (if (and (/= *sxg-cd-priv-shift* 2) (= (sxg-cd-local-frame-p words) 1)) 1 0)))
             (declare (type u32 loc))
             (setq *sxg-cd-lds* 0
                   *sxg-cd-local* loc
                   *sxg-cd-pool* (if (= *sxg-cd-priv-shift* 2) (sxg-const 0) pool)
                   *sxg-cd-frame* (if (or (= *sxg-cd-priv-shift* 2) (= loc 1))
                                      (sxg-const 0)
                                      (sxg-node "add" scratch
                                                (sxg-node "add" (sxg-node "mul" (sxg-node "shr" tidx (sxg-const 4))
                                                                          (sxg-const (* words 64)))
                                                          (sxg-node "shl" (sxg-node "and" tidx (sxg-const 15)) (sxg-const 2)))))))
           nil)
         ,@(nreverse defs)))))

(defmacro sxg-codec-call (fn &rest args)
  "codec function FN's value on the nodes ARGS"
  `(,(intern (format nil "SXG-CD-~A" (symbol-name fn)) :present) ,@args))

(defmacro sxg-codec-zero (fn)
  "the frame's tables FN reaches := 0"
  `(,(intern (format nil "SXG-CD-ZERO-~A" (symbol-name fn)) :present)))

(defmacro sxg-codec-aref (table idx)
  "element IDX (a node) of codec table TABLE"
  (let ((ti (or (assoc table *sxg-cd-tables*) (error "sxgcd: no codec table ~S" table))))
    `(sxg-cd-load ,(second ti) (sxg-cd-addr (sxg-cd-taddr ,(second ti) ,(third ti)) ,(second ti) ,idx))))

(defmacro sxg-codec-frame (fn)
  "the words of FN's frame"
  `(,(intern (format nil "SXG-CD-FRAME-~A" (symbol-name fn)) :present)))
