;;;; sm89cuda.lisp - SM89 -> CUDA/PTX: BURS + SAT-proved instruction selection and PTX emission.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isel/cudaspv.lisp and src/isel/spvcuda.lisp:
;;;; Reads SM89 scalar operations derived from DEFSM89 (src/isel/sm89.lisp)
;;;; and matches them onto the CUDA/PTX scalar host (:cuda-scalar) via BURS
;;;; COVER + bounded SAT-directed tile composition search, proving every
;;;; mapping with CDCL SAT (PROVE-SAME). SM89->CUDA-TRANSLATE emits a PTX
;;;; module using CUDA-EMIT-PLAN.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(sm89cuda-ops sm89cuda-match-int sm89cuda-tilings
            sm89cuda-prove-all sm89->cuda-translate print-sm89cuda-tilings)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun sm89cuda-ops ()
    "Return (op rkind okinds) specs for every SM89 scalar tile derived from DEFSM89."
    (mapcar (lambda (tl) (list (getf tl :op) (getf tl :rkind) (getf tl :okinds)))
            (sm89-scalar-tiles)))

  (defun sm89cuda-eval-plan-expr (plan tiles)
    "Instantiate a :cuda-scalar PLAN into a core-vocabulary expression using TILES."
    (if (eq (car plan) :leaf)
        (second plan)
        (let* ((op (second plan))
               (rkind (third plan))
               (okinds (fourth plan))
               (tl (find-if (lambda (x)
                              (and (equal (getf x :op) op)
                                   (eq (getf x :rkind) rkind)
                                   (equal (getf x :okinds) okinds)))
                            tiles)))
          (unless tl
            (error "SM89CUDA-EVAL-PLAN-EXPR: no CUDA tile for ~S ~S ~S" op rkind okinds))
          (let* ((args (mapcar (lambda (sub) (sm89cuda-eval-plan-expr sub tiles)) (cddddr plan)))
                 (subst (mapcar #'cons (getf tl :params) args)))
            (sublis subst (tile-defined-body tl))))))

  (defun sm89cuda-prove-eq (a b rkind fields)
    "Prove (wrap W A) = (wrap W B) via CDCL SAT (PROVE-SAME)."
    (let ((w (ecase rkind (:u32 32) (:bool 1))))
      (prove-same `(wrap ,w ,a) `(wrap ,w ,b) :fields fields)))

  (defun sm89cuda-core-alternatives (expr kind)
    "Target-independent core-vocabulary equivalences for matching SM89 forms onto CUDA/PTX."
    (declare (ignore kind))
    (cond
      ;; Wrap(32, (+ a (+ (logxor b #xFFFFFFFF) 1))) <-> (wrap 32 (- a b))
      ((and (consp expr) (eq (car expr) 'wrap) (eql (second expr) 32)
            (consp (third expr)) (eq (car (third expr)) '+)
            (= (length (third expr)) 3)
            (consp (third (third expr))) (eq (car (third (third expr))) '+)
            (= (length (third (third expr))) 3)
            (eql (third (third (third expr))) 1)
            (consp (second (third (third expr))))
            (eq (car (second (third (third expr)))) 'logxor)
            (eql (third (second (third (third expr)))) #xFFFFFFFF))
       (list `(wrap 32 (- ,(second (third expr)) ,(second (second (third (third expr))))))))
      ;; Wrap(32, (+ (logxor b #xFFFFFFFF) 1)) <-> (wrap 32 (- (sext 32 b)))
      ((and (consp expr) (eq (car expr) 'wrap) (eql (second expr) 32)
            (consp (third expr)) (eq (car (third expr)) '+)
            (= (length (third expr)) 3)
            (eql (third (third expr)) 1)
            (consp (second (third expr))) (eq (car (second (third expr))) 'logxor)
            (eql (third (second (third expr))) #xFFFFFFFF))
       (list `(wrap 32 (- (sext 32 ,(second (second (third expr))))))))
      ;; (min a b) / (max a b) <-> (if (< ...) ...)
      ((and (consp expr) (eq (car expr) 'min) (= (length expr) 3))
       (list `(if (< ,(third expr) ,(second expr)) ,(third expr) ,(second expr))))
      ((and (consp expr) (eq (car expr) 'max) (= (length expr) 3))
       (list `(if (< ,(second expr) ,(third expr)) ,(third expr) ,(second expr))))
      ((and (consp expr) (eq (car expr) 'wrap) (eql (second expr) 32)
            (consp (third expr)) (member (car (third expr)) '(min max))
            (= (length (third expr)) 3)
            (consp (second (third expr))) (eq (car (second (third expr))) 'sext)
            (consp (third (third expr))) (eq (car (third (third expr))) 'sext))
       (let ((s1 (second (third expr))) (s2 (third (third expr)))
             (a (second (second (third expr)))) (b (second (third (third expr)))))
         (if (eq (car (third expr)) 'min)
             (list `(if (< ,s2 ,s1) ,b ,a))
             (list `(if (< ,s1 ,s2) ,b ,a)))))
      (t nil)))

  (defun sm89cuda-samples (params okinds)
    "Generate 6 concrete value tuples for PARAMS of OKINDS."
    (let ((pool32 '(0 1 2 7 15 31 32 33 #x7FFFFFFF #x80000000 #xFFFFFFFE #xFFFFFFFF #x12345678))
          (out nil))
      (dotimes (i 6 (nreverse out))
        (push (loop for k in okinds for j from 0
                    collect (if (eq k :bool)
                                (logand (+ i j) 1)
                                (nth (mod (+ i (* j 5)) (length pool32)) pool32)))
              out))))

  (defun sm89cuda-plan-guard (plan tiles)
    "Return an OR-conjunction of all tile undefinedness guards in PLAN instantiated
     with their child expressions (nil if all tiles are total)."
    (labels ((guards (pl)
               (if (eq (car pl) :leaf)
                   nil
                   (let* ((op (second pl))
                          (rkind (third pl))
                          (okinds (fourth pl))
                          (tl (find-if (lambda (x)
                                         (and (equal (getf x :op) op)
                                              (eq (getf x :rkind) rkind)
                                              (equal (getf x :okinds) okinds)))
                                       tiles))
                          (g (and tl (nth-value 1 (tile-defined-body tl))))
                          (sub-gs (mapcan #'guards (cddddr pl))))
                     (if g
                         (let* ((args (mapcar (lambda (s) (sm89cuda-eval-plan-expr s tiles)) (cddddr pl)))
                                (subst (mapcar #'cons (getf tl :params) args)))
                           (cons (sublis subst g) sub-gs))
                         sub-gs)))))
      (let ((all (guards plan)))
        (and all (if (cdr all) (cons 'or all) (car all))))))

  (defun sm89cuda-eval-agrees-p (a b guard rkind params samples)
    (let ((w (ecase rkind (:u32 32) (:bool 1))))
      (every (lambda (vals)
               (let ((env (mapcar #'cons params vals)))
                 (and (or (null guard) (not (eval (sublis env guard))))
                      (= (ldb (byte w 0) (eval (sublis env a)))
                         (ldb (byte w 0) (eval (sublis env b)))))))
             samples)))

  (defun sm89cuda-tile-guard-holds-p (tl arg-exprs fields)
    "Verify TL's undefinedness guard cannot fire when fed ARG-EXPRS."
    (let ((t-guard (nth-value 1 (tile-defined-body tl))))
      (or (null t-guard)
          (let* ((g-sub (sublis (mapcar #'cons (getf tl :params) arg-exprs) t-guard))
                 (res (prove-same `(b2i ,g-sub) 0 :fields fields)))
            (eq (car res) :proved)))))

  (defun sm89cuda-sat-find-plan (def-body rkind params okinds cuda-tiles)
    "Find the cheapest SAT-proved CUDA/PTX 1-tile or composed plan equal to DEF-BODY."
    (let* ((fields (mapcar (lambda (p k) (cons p (ecase k (:u32 32) (:bool 1)))) params okinds))
           (samples (sm89cuda-samples params okinds))
           (best-cost nil)
           (best-plan nil))
      (labels ((pcost (pl)
                 (if (eq (car pl) :leaf)
                     0
                     (+ (cuda-scalar-tile-cost (second pl) (third pl))
                        (reduce #'+ (mapcar #'pcost (cddddr pl)) :initial-value 0))))
               (try-cand (cand-plan guard-check-fn)
                 (let ((cand-cost (pcost cand-plan)))
                   (when (or (null best-cost) (< cand-cost best-cost))
                     (let ((cand-expr (sm89cuda-eval-plan-expr cand-plan cuda-tiles))
                           (cand-guard (sm89cuda-plan-guard cand-plan cuda-tiles)))
                       (when (sm89cuda-eval-agrees-p def-body cand-expr cand-guard rkind params samples)
                         (when (funcall guard-check-fn)
                           (let ((res (sm89cuda-prove-eq def-body cand-expr rkind fields)))
                             (when (eq (car res) :proved)
                               (setq best-cost cand-cost best-plan cand-plan))))))))))
        ;; Pass 1: single CUDA tile (all compatible operand permutations)
        (dolist (tl cuda-tiles)
          (when (and (eq (getf tl :rkind) rkind)
                     (= (length (getf tl :params)) (length params)))
            (let ((t-okinds (getf tl :okinds)))
              (let ((perms (cond
                             ((equal t-okinds okinds)
                              (if (= (length params) 2)
                                  (list params (list (second params) (first params)))
                                  (list params)))
                             ((= (length params) 3)
                              (loop for idx in '((0 1 2) (0 2 1) (1 0 2) (1 2 0) (2 0 1) (2 1 0))
                                    when (equal (mapcar (lambda (i) (nth i okinds)) idx) t-okinds)
                                      collect (mapcar (lambda (i) (nth i params)) idx)))
                             (t nil))))
                (dolist (pargs perms)
                  (let ((plan (list* :op (getf tl :op) rkind t-okinds
                                     (mapcar (lambda (p) (list :leaf p)) pargs))))
                    (try-cand plan (lambda () (sm89cuda-tile-guard-holds-p tl pargs fields)))))))))
        (when best-plan
          (return-from sm89cuda-sat-find-plan (values best-cost best-plan)))

        ;; Pass 2: composed PTX plans (e.g. iadd3 -> add(add), sgxt -> bfe(a, 0, min.u(b, 32)),
        ;; flo.sh -> selp(#xFFFFFFFF, clz(b), setp.eq(b, 0)))
        (cond
          ;; 3-arg (:u32 :u32 :u32) -> binary(binary(p0, p1), p2)
          ((equal okinds '(:u32 :u32 :u32))
           (dolist (outer cuda-tiles)
             (when (and (eq (getf outer :rkind) rkind)
                        (equal (getf outer :okinds) '(:u32 :u32)))
               (dolist (inner cuda-tiles)
                 (when (and (eq (getf inner :rkind) :u32)
                            (equal (getf inner :okinds) '(:u32 :u32)))
                   (let* ((in-pl (list :op (getf inner :op) :u32 '(:u32 :u32)
                                       (list :leaf (first params)) (list :leaf (second params))))
                          (plan (list :op (getf outer :op) rkind '(:u32 :u32)
                                      in-pl (list :leaf (third params))))
                          (in-expr (sm89cuda-eval-plan-expr in-pl cuda-tiles)))
                     (try-cand plan
                               (lambda ()
                                 (and (sm89cuda-tile-guard-holds-p inner (list (first params) (second params)) fields)
                                      (sm89cuda-tile-guard-holds-p outer (list in-expr (third params)) fields))))))))))
          ;; 2-arg (:u32 :u32) -> ternary(p0, 0, binary(p1, 32)) (bit-field extract with clamped width)
          ((equal okinds '(:u32 :u32))
           (dolist (outer cuda-tiles)
             (when (and (eq (getf outer :rkind) rkind)
                        (equal (getf outer :okinds) '(:u32 :u32 :u32)))
               (dolist (inner cuda-tiles)
                 (when (and (eq (getf inner :rkind) :u32)
                            (equal (getf inner :okinds) '(:u32 :u32)))
                   (let* ((in-pl (list :op (getf inner :op) :u32 '(:u32 :u32)
                                       (list :leaf (second params)) (list :leaf 32)))
                          (plan (list :op (getf outer :op) rkind '(:u32 :u32 :u32)
                                      (list :leaf (first params)) (list :leaf 0) in-pl))
                          (in-expr (sm89cuda-eval-plan-expr in-pl cuda-tiles)))
                     (try-cand plan
                               (lambda ()
                                 (and (sm89cuda-tile-guard-holds-p inner (list (second params) 32) fields)
                                      (sm89cuda-tile-guard-holds-p outer (list (first params) 0 in-expr) fields))))))))))
          ;; 1-arg (:u32) -> selp(const, unary(p0), pred_cmp(p0, 0)) (e.g. flo.sh zero-clamp)
          ((equal okinds '(:u32))
           (let ((selp (find "selp" cuda-tiles :key (lambda (x) (getf x :op)) :test #'equal))
                 (p0 (first params)))
             (when selp
               (dolist (un cuda-tiles)
                 (when (and (eq (getf un :rkind) rkind) (equal (getf un :okinds) '(:u32)))
                   (dolist (cmp cuda-tiles)
                     (when (and (eq (getf cmp :rkind) :bool) (equal (getf cmp :okinds) '(:u32 :u32)))
                       (let* ((u-pl (list :op (getf un :op) rkind '(:u32) (list :leaf p0)))
                              (c-pl (list :op (getf cmp :op) :bool '(:u32 :u32)
                                          (list :leaf p0) (list :leaf 0)))
                              (plan (list :op (getf selp :op) rkind '(:u32 :u32 :bool)
                                          (list :leaf #xFFFFFFFF) u-pl c-pl))
                              (u-expr (sm89cuda-eval-plan-expr u-pl cuda-tiles))
                              (c-expr (sm89cuda-eval-plan-expr c-pl cuda-tiles)))
                         (try-cand plan
                                   (lambda ()
                                     (and (sm89cuda-tile-guard-holds-p un (list p0) fields)
                                          (sm89cuda-tile-guard-holds-p cmp (list p0 0) fields)
                                          (sm89cuda-tile-guard-holds-p selp (list #xFFFFFFFF u-expr c-expr) fields))))))))))))))
      (values best-cost best-plan)))

  (defvar *sm89cuda-match-cache* (make-hash-table :test 'equal))

  (defun sm89cuda-match-int (op)
    "Match an SM89 scalar tile OP onto CUDA/PTX via BURS COVER and SAT-directed search.
     Returns (values cost plan proof-status)."
    (let ((hit (gethash op *sm89cuda-match-cache*)))
      (when hit (return-from sm89cuda-match-int (values (first hit) (second hit) (third hit)))))
    (let* ((tl (or (find op (sm89-scalar-tiles) :key (lambda (x) (getf x :op)) :test #'equal)
                   (error "SM89CUDA-MATCH-INT: unknown SM89 scalar op ~S" op)))
           (rkind (getf tl :rkind))
           (params (getf tl :params))
           (okinds (getf tl :okinds))
           (def-body (getf tl :body))
           (cuda-tiles (cuda-scalar-int-tiles))
           (fields (mapcar (lambda (p k) (cons p (ecase k (:u32 32) (:bool 1)))) params okinds)))
      ;; 1. Try BURS cover against :cuda-scalar
      (multiple-value-bind (cost plan)
          (with-isel-host ((isel-host :cuda-scalar))
            (let ((*alternatives* #'sm89cuda-core-alternatives))
              (cover (explicit-conditions def-body) rkind params (make-hash-table :test 'equal))))
        (when plan
          (let* ((pexpr (sm89cuda-eval-plan-expr plan cuda-tiles))
                 (res (sm89cuda-prove-eq def-body pexpr rkind fields)))
            (when (eq (car res) :proved)
              (setf (gethash op *sm89cuda-match-cache*) (list cost plan :proved))
              (return-from sm89cuda-match-int (values cost plan :proved))))))
      ;; 2. SAT-directed 1-tile / composed plan search
      (multiple-value-bind (scost splan)
          (sm89cuda-sat-find-plan def-body rkind params okinds cuda-tiles)
        (if splan
            (progn
              (setf (gethash op *sm89cuda-match-cache*) (list scost splan :proved))
              (values scost splan :proved))
            (values nil nil :unmatched)))))

  (defun sm89cuda-tilings ()
    "Cover every SM89 scalar op onto CUDA/PTX."
    (mapcar (lambda (spec)
              (destructuring-bind (op rkind okinds) spec
                (multiple-value-bind (cost plan status) (sm89cuda-match-int op)
                  (list op :int rkind okinds cost plan status))))
            (sm89cuda-ops)))

  (defun sm89cuda-prove-all ()
    "Return (values proved total results) for all SM89 -> CUDA/PTX ops."
    (let* ((results (sm89cuda-tilings))
           (proved (count :proved results :key #'seventh)))
      (values proved (length results) results)))

  (defun sm89->cuda-translate (kernel-name ops)
    "Translate a list of SM89 scalar SSA operations OPS into a PTX module string.
     Each entry in OPS is (dst-reg sm89-op (arg-reg ...))."
    (let ((m (isa.cuda:make-cuda-module))
          (env nil))
      (isa.cuda:cuda-emit-header m 8 0 80)
      (isa.cuda::cuda-put-str m (format nil ".visible .entry ~A () {~%" kernel-name))
      (isa.cuda:cuda-emit-reg m ".b32" "r" 64)
      (isa.cuda:cuda-emit-reg m ".pred" "p" 16)
      (dolist (entry ops)
        (destructuring-bind (dst op args) entry
          (let ((plan (nth-value 1 (sm89cuda-match-int op))))
            (unless plan
              (error "SM89->CUDA-TRANSLATE: no CUDA plan for SM89 op ~S" op))
            (let* ((tl (find op (sm89-scalar-tiles) :key (lambda (x) (getf x :op)) :test #'equal))
                   (params (getf tl :params))
                   (leaf-map (mapcar (lambda (p a)
                                       (cons p (or (cdr (assoc a env :test #'equal)) a)))
                                     params args))
                   (out-reg (cuda-emit-plan m plan leaf-map)))
              (push (cons dst out-reg) env)))))
      (isa.cuda:cuda-emit-entry-end m)
      (isa.cuda:cuda-module-text m)))

  (defun print-sm89cuda-tilings ()
    (let ((tilings (sm89cuda-tilings)) (*print-pretty* nil))
      (dolist (x tilings)
        (destructuring-bind (op kind rkind okinds cost plan status) x
          (declare (ignore kind rkind okinds))
          (format t "~S -> ~S (cost ~S, ~A)~%" op (and plan (plan-ssa plan)) cost status)))
      (format t "sm89->cuda: ~D/~D int/pred proved by SAT~%"
              (count :proved tilings :key #'seventh) (length tilings)))))
