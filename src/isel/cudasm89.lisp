;;;; cudasm89.lisp - CUDA/PTX -> SM89: BURS + SAT-proved instruction selection and 128-bit emission.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isel/spvcuda.lisp:
;;;; Reads DEFCUDA scalar integer/predicate semantics from src/isa/cuda/ and
;;;; matches them onto the SM89 scalar host (:sm89, priced by sm89-sass) via
;;;; BURS COVER + bounded SAT-directed tile composition search, verifying every
;;;; mapping with CDCL SAT (PROVE-SAME). CUDA->SM89-TRANSLATE emits 128-bit SM89
;;;; instruction words via ISA.SM89:SM89-ENCODE-WORD with scheduling control
;;;; codes (bits 105-125) computed from DocumentSASS SM89-SASS latencies.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(cudasm89-int-ops cudasm89-match-int cudasm89-tilings
            cudasm89-prove-all cuda->sm89-translate print-cudasm89-tilings)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *cudasm89-int-specs*
    '(("add"          :u32  (:u32 :u32))
      ("sub"          :u32  (:u32 :u32))
      ("mul.lo"       :u32  (:u32 :u32))
      ("mul.hi.u"     :u32  (:u32 :u32))
      ("mul.hi.s"     :u32  (:u32 :u32))
      ("mad.lo"       :u32  (:u32 :u32 :u32))
      ("neg"          :u32  (:u32))
      ("abs"          :u32  (:u32))
      ("div.u"        :u32  (:u32 :u32))
      ("div.s"        :u32  (:u32 :u32))
      ("rem.u"        :u32  (:u32 :u32))
      ("rem.s"        :u32  (:u32 :u32))
      ("min.u"        :u32  (:u32 :u32))
      ("max.u"        :u32  (:u32 :u32))
      ("min.s"        :u32  (:u32 :u32))
      ("max.s"        :u32  (:u32 :u32))
      ("and"          :u32  (:u32 :u32))
      ("or"           :u32  (:u32 :u32))
      ("xor"          :u32  (:u32 :u32))
      ("not"          :u32  (:u32))
      ("shl"          :u32  (:u32 :u32))
      ("shr.u"        :u32  (:u32 :u32))
      ("shr.s"        :u32  (:u32 :u32))
      ("bfi"          :u32  (:u32 :u32 :u32 :u32))
      ("bfe.u"        :u32  (:u32 :u32 :u32))
      ("bfe.s"        :u32  (:u32 :u32 :u32))
      ("brev"         :u32  (:u32))
      ("popc"         :u32  (:u32))
      ("clz"          :u32  (:u32))
      ("bfind.u"      :u32  (:u32))
      ("bfind.s"      :u32  (:u32))
      ("setp.eq"      :bool (:u32 :u32))
      ("setp.ne"      :bool (:u32 :u32))
      ("setp.lt.u"    :bool (:u32 :u32))
      ("setp.le.u"    :bool (:u32 :u32))
      ("setp.gt.u"    :bool (:u32 :u32))
      ("setp.ge.u"    :bool (:u32 :u32))
      ("setp.lt.s"    :bool (:u32 :u32))
      ("setp.le.s"    :bool (:u32 :u32))
      ("setp.gt.s"    :bool (:u32 :u32))
      ("setp.ge.s"    :bool (:u32 :u32))
      ("and.pred"     :bool (:bool :bool))
      ("or.pred"      :bool (:bool :bool))
      ("xor.pred"     :bool (:bool :bool))
      ("not.pred"     :bool (:bool))
      ("setp.eq.pred" :bool (:bool :bool))
      ("setp.ne.pred" :bool (:bool :bool))
      ("selp"         :u32  (:u32 :u32 :bool))))

  (defun cudasm89-int-ops () *cudasm89-int-specs*)

  (defun cudasm89-strip-undef (body)
    "If BODY is (if GUARD (undefined[-behavior] ...) DEFINED), return (values DEFINED (not GUARD))."
    (if (and (consp body) (eq (car body) 'if) (= (length body) 4)
             (consp (third body))
             (member (car (third body)) '(undefined undefined-behavior)))
        (values (fourth body) `(not ,(second body)))
        (values body nil)))

  (defun cudasm89-kind-width (k)
    (ecase k (:u32 32) (:bool 1)))

  (defun cudasm89-eval-plan-expr (plan tiles)
    "Instantiate PLAN into a core-vocabulary expression using TILES."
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
            (error "CUDASM89-EVAL-PLAN-EXPR: no tile for ~S ~S ~S" op rkind okinds))
          (let* ((args (mapcar (lambda (sub) (cudasm89-eval-plan-expr sub tiles)) (cddddr plan)))
                 (subst (mapcar #'cons (getf tl :params) args)))
            (sublis subst (tile-defined-body tl))))))

  (defun cudasm89-prove-eq (a b rkind fields assume)
    "Prove (wrap W A) = (wrap W B) under ASSUME via CDCL SAT (PROVE-SAME)."
    (let ((w (cudasm89-kind-width rkind)))
      (prove-same `(wrap ,w ,a) `(wrap ,w ,b) :fields fields :assume assume)))

  (defun cudasm89-sample-tuples (params okinds assume)
    "Generate up to 6 concrete value tuples for PARAMS satisfying ASSUME."
    (let* ((pool32 '(0 1 2 7 15 16 31 32 33 #x7FFFFFFF #x80000000 #xFFFFFFFE #xFFFFFFFF #x12345678))
           (seed 135792468)
           (out nil))
      (flet ((pick (k i)
               (if (eq k :bool)
                   (logand i 1)
                   (if (< i (length pool32))
                       (nth i pool32)
                       (progn
                         (setq seed (ldb (byte 32 0) (+ (* seed 1664525) 1013904223)))
                         seed)))))
        (dotimes (attempt 120 (nreverse out))
          (when (>= (length out) 6) (return (nreverse out)))
          (let* ((vals (loop for k in okinds for j from 0
                             collect (if (and (= (length okinds) 4) (= attempt 0))
                                         (nth j '(5 #xF0F0F0F0 4 8))
                                         (if (and (= (length okinds) 3) (eq (nth 2 okinds) :u32) (< attempt 6))
                                             (nth j (list #xABCDEF01 (nth (mod attempt 5) '(0 4 8 16 28))
                                                          (nth (mod attempt 4) '(0 1 4 8))))
                                             (pick k (+ attempt (* j 7)))))))
                 (env (mapcar #'cons params vals)))
            (when (or (null assume) (eval (sublis env assume)))
              (push vals out)))))))

  (defun cudasm89-expr-agrees-p (a b rkind params samples)
    "Quick concrete check on SAMPLES before invoking SAT."
    (let ((w (cudasm89-kind-width rkind)))
      (every (lambda (vals)
               (let ((env (mapcar #'cons params vals)))
                 (= (ldb (byte w 0) (eval (sublis env a)))
                    (ldb (byte w 0) (eval (sublis env b))))))
             samples)))

  (defun cudasm89-core-alternatives (expr kind)
    "Target-independent core-vocabulary equivalences for BURS cover."
    (declare (ignore kind))
    (cond
      ;; Two's complement difference/negation <-> XOR-NOT + 1
      ((and (consp expr) (eq (car expr) 'wrap) (eql (second expr) 32)
            (consp (third expr)) (eq (car (third expr)) '-))
       (let ((sub (third expr)))
         (cond ((= (length sub) 3)
                (list `(wrap 32 (+ ,(second sub) (+ (logxor ,(third sub) #xFFFFFFFF) 1)))))
               ((= (length sub) 2)
                (let ((x (second sub)))
                  (if (and (consp x) (eq (car x) 'sext) (eql (second x) 32))
                      (list `(wrap 32 (+ (logxor ,(third x) #xFFFFFFFF) 1)))
                      (list `(wrap 32 (+ (logxor ,x #xFFFFFFFF) 1))))))
               (t nil))))
      ;; DPB (bit field insert) -> mask-clear-and-insert in core vocabulary
      ((and (consp expr) (eq (car expr) 'dpb) (= (length expr) 4)
            (consp (third expr)) (eq (car (third expr)) 'byte))
       (let* ((f (second expr)) (c (second (third expr))) (b (third (third expr))) (a (fourth expr))
              (m0 `(wrap (min ,c 32) #xFFFFFFFF))
              (m `(if (>= ,b 32) 0 (wrap 32 (ash ,m0 ,b))))
              (v `(if (>= ,b 32) 0 (wrap 32 (ash (wrap (min ,c 32) ,f) ,b)))))
         (list `(logior (logand ,a (wrap 32 (lognot ,m))) ,v))))
      ;; Clamping 32-bit left shift equivalence (ash x cnt wrapped to 32)
      ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
            (consp (second expr)) (eq (car (second expr)) '>=) (eql (third (second expr)) 32)
            (eql (third expr) 0)
            (consp (fourth expr)) (eq (car (fourth expr)) 'wrap) (eql (second (fourth expr)) 32)
            (consp (third (fourth expr))) (eq (car (third (fourth expr))) 'ash))
       (let ((x (second (third (fourth expr)))) (cnt (second (second expr))))
         (list `(if (= (min ,cnt 32) 64) 0 (wrap 32 (ash (logior 0 ,x) (min ,cnt 32)))))))
      (t nil)))

  (defun cudasm89-sat-find-plan (def-body rkind params okinds assume tiles)
    "Use concrete pre-filtering + CDCL SAT (PROVE-SAME) to find the cheapest
     1-tile or 2-tile SM89 plan equivalent to DEF-BODY under ASSUME."
    (let* ((fields (mapcar (lambda (p k) (cons p (cudasm89-kind-width k))) params okinds))
           (samples (cudasm89-sample-tuples params okinds assume))
           (best-cost nil)
           (best-plan nil))
      (when (null samples) (return-from cudasm89-sat-find-plan (values nil nil)))
      ;; Pass 1: single-tile matches (including operand permutations)
      (dolist (tl tiles)
        (when (and (eq (getf tl :rkind) rkind)
                   (= (length (getf tl :params)) (length params)))
          (let ((t-okinds (getf tl :okinds))
                (t-cost (sm89-scalar-tile-cost (getf tl :op) rkind)))
            (when (or (null best-cost) (< t-cost best-cost))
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
                  (let* ((cand-plan (list* :op (getf tl :op) rkind t-okinds
                                           (mapcar (lambda (p) (list :leaf p)) pargs)))
                         (cand-expr (cudasm89-eval-plan-expr cand-plan tiles)))
                    (when (cudasm89-expr-agrees-p def-body cand-expr rkind params samples)
                      (let ((res (cudasm89-prove-eq def-body cand-expr rkind fields assume)))
                        (when (eq (car res) :proved)
                          (setq best-cost t-cost best-plan cand-plan)
                          (return)))))))))))
      (when best-plan
        (return-from cudasm89-sat-find-plan (values best-cost best-plan)))
      ;; Pass 2: 2-tile compositions (outer(inner(...), ...)) for ops like clz, bfe.u, bfe.s
      (dolist (outer tiles)
        (when (and (eq (getf outer :rkind) rkind)
                   (<= 1 (length (getf outer :params)) 2))
          (let* ((o-okinds (getf outer :okinds))
                 (o-cost (sm89-scalar-tile-cost (getf outer :op) rkind)))
            (dolist (inner tiles)
              (let ((i-rkind (getf inner :rkind))
                    (i-okinds (getf inner :okinds))
                    (t-cost (+ o-cost (sm89-scalar-tile-cost (getf inner :op) (getf inner :rkind)))))
                (when (and (or (null best-cost) (< t-cost best-cost))
                           (member (length (getf inner :params)) '(1 2)))
                  (labels ((try-cand (cand-plan)
                             (let ((cand-expr (cudasm89-eval-plan-expr cand-plan tiles)))
                               (when (cudasm89-expr-agrees-p def-body cand-expr rkind params samples)
                                 (let ((res (cudasm89-prove-eq def-body cand-expr rkind fields assume)))
                                   (when (eq (car res) :proved)
                                     (setq best-cost t-cost best-plan cand-plan)))))))
                    (cond
                      ;; 1-arg guest op: outer(inner(p0)) or binary outer(inner(p0), const)
                      ((and (= (length params) 1) (= (length (getf inner :params)) 1)
                            (equal i-okinds okinds))
                       (let ((in-plan (list :op (getf inner :op) i-rkind i-okinds
                                            (list :leaf (first params)))))
                         (cond
                           ((and (= (length o-okinds) 1) (eq (first o-okinds) i-rkind))
                            (try-cand (list :op (getf outer :op) rkind o-okinds in-plan)))
                           ((and (= (length o-okinds) 2) (eq (first o-okinds) i-rkind)
                                 (eq (second o-okinds) :u32))
                            (dolist (k '(0 1 31 32 #xFFFFFFFF))
                              (try-cand (list :op (getf outer :op) rkind o-okinds in-plan (list :leaf k))))))))
                      ;; 3-arg guest op: binary outer(binary inner(p_i, p_j), p_k)
                      ((and (= (length params) 3) (= (length o-okinds) 2) (= (length i-okinds) 2)
                            (eq (first o-okinds) i-rkind))
                       (dolist (perm '((0 1 2) (0 2 1) (1 2 0) (2 0 1) (2 1 0) (1 0 2)))
                         (let ((pk0 (nth (first perm) okinds))
                               (pk1 (nth (second perm) okinds))
                               (pk2 (nth (third perm) okinds)))
                           (when (and (eq pk0 (first i-okinds))
                                      (eq pk1 (second i-okinds))
                                      (eq pk2 (second o-okinds)))
                             (let* ((in-plan (list :op (getf inner :op) i-rkind i-okinds
                                                   (list :leaf (nth (first perm) params))
                                                   (list :leaf (nth (second perm) params))))
                                    (cand (list :op (getf outer :op) rkind o-okinds
                                                in-plan (list :leaf (nth (third perm) params)))))
                               (try-cand cand))))))))))))))
      (values best-cost best-plan)))

  (defvar *cudasm89-match-cache* (make-hash-table :test 'equal))

  (defun cudasm89-match-int (op rkind okinds)
    "Match CUDA/PTX scalar integer/predicate operation OP to SM89 via BURS cover
     and SAT-directed search with CDCL SAT proof (PROVE-SAME).
     Returns (values cost plan proof-status)."
    (let* ((key (list op rkind okinds))
           (hit (gethash key *cudasm89-match-cache*)))
      (when hit (return-from cudasm89-match-int (values (first hit) (second hit) (third hit)))))
    (let* ((rtype (cuda-lane-type rkind 1))
           (cuda-ops (mapcar (lambda (k) (cuda-lane-type k 1)) okinds))
           (lam (canon (let-inline (isa.cuda:cuda-sem-lambda op rtype :ops cuda-ops))))
           (params (second lam))
           (body (car (last (cddr lam))))
           (tiles (sm89-scalar-tiles))
           (fields (mapcar (lambda (p k) (cons p (cudasm89-kind-width k))) params okinds)))
      (multiple-value-bind (def-body assume) (cudasm89-strip-undef body)
        ;; 1. Try BURS cover with pure core-vocabulary alternatives
        (multiple-value-bind (cost plan)
            (with-isel-host ((isel-host :sm89))
              (let ((*alternatives* #'cudasm89-core-alternatives))
                (cover (explicit-conditions def-body) rkind params (make-hash-table :test 'equal))))
          (when plan
            (let* ((pexpr (cudasm89-eval-plan-expr plan tiles))
                   (res (cudasm89-prove-eq def-body pexpr rkind fields assume)))
              (when (eq (car res) :proved)
                (setf (gethash (list op rkind okinds) *cudasm89-match-cache*) (list cost plan :proved))
                (return-from cudasm89-match-int (values cost plan :proved))))))
        ;; 2. SAT-directed 1-tile and 2-tile composition search
        (multiple-value-bind (scost splan)
            (cudasm89-sat-find-plan def-body rkind params okinds assume tiles)
          (if splan
              (progn
                (setf (gethash (list op rkind okinds) *cudasm89-match-cache*) (list scost splan :proved))
                (values scost splan :proved))
              (values nil nil :unmatched))))))

  (defun cudasm89-tilings ()
    "Cover every CUDA scalar op in *CUDASM89-INT-SPECS* onto SM89."
    (mapcar (lambda (spec)
              (destructuring-bind (op rkind okinds) spec
                (multiple-value-bind (cost plan status) (cudasm89-match-int op rkind okinds)
                  (list op :int rkind okinds cost plan status))))
            *cudasm89-int-specs*))

  (defun cudasm89-prove-all ()
    "Return (values proved total results) for all CUDA -> SM89 integer/predicate ops."
    (let* ((results (cudasm89-tilings))
           (proved (count :proved results :key #'seventh)))
      (values proved (length results) results)))

  (defun print-cudasm89-tilings ()
    (let ((tilings (cudasm89-tilings)) (*print-pretty* nil))
      (dolist (x tilings)
        (destructuring-bind (op kind rkind okinds cost plan status) x
          (declare (ignore kind rkind okinds))
          (format t "~A -> ~S (cost ~S, ~A)~%" op (and plan (plan-ssa plan)) cost status)))
      (format t "cuda->sm89: ~D/~D int/pred proved by SAT~%"
              (count :proved tilings :key #'seventh) (length tilings))))

  ;; ---- SM89 128-bit word emission + bits 105-125 scheduling ----

  (defstruct (sm89-sched (:constructor make-sm89-sched ()))
    (cycle 0 :type fixnum)
    (next-bar 0 :type fixnum)
    ;; Alist of ((:reg r) . (emit-cycle op-name . wr-bar)) or ((:pred p) . (emit-cycle op-name . wr-bar))
    (producers nil))

  (defun sm89-sched-wait (sched deps consumer-op)
    "Compute (values stall wait-mask) needed before CONSUMER-OP reads DEPS using DocumentSASS pairwise latencies."
    (let ((cur (sm89-sched-cycle sched))
          (max-ready (sm89-sched-cycle sched))
          (mask 0))
      (dolist (d deps)
        (let ((hit (assoc d (sm89-sched-producers sched) :test #'equal)))
          (when hit
            (let* ((info (cdr hit))
                   (emit-c (first info))
                   (prod-op (second info))
                   (bar (cddr info))
                   (tbl (if (eq (car d) :pred) :true-pred :true-gpr))
                   (lat (or (isa.sm89:sm89-pair-latency prod-op consumer-op :table tbl :model 'isa.sm89::sm89-sass)
                            (isa.sm89:sm89-pair-latency prod-op :all-ops :table tbl :model 'isa.sm89::sm89-sass)
                            6))
                   (ready (+ emit-c lat)))
              (when (< cur ready)
                (setq max-ready (max max-ready ready)))
              (when (< bar 6)
                (setq mask (logior mask (ash 1 bar))))))))
      (let ((stall (max 1 (min 15 (- max-ready cur)))))
        (incf (sm89-sched-cycle sched) stall)
        (values stall mask))))

  (defun sm89-sched-record (sched dest-key op-name)
    "Record producer cycle, op, and scoreboard barrier for DEST-KEY after emitting OP-NAME."
    (let* ((pipe (isa.sm89:sm89-op-pipe op-name 'isa.sm89::sm89-sass))
           (cls (isa.sm89:sm89-op-class op-name 'isa.sm89::sm89-sass))
           (var-pipe (or (eq cls :mio-fast-ops) (member pipe '(:mio-pipe :mio :lsu :tex))))
           (wr-bar (if var-pipe
                       (prog1 (sm89-sched-next-bar sched)
                         (setf (sm89-sched-next-bar sched) (mod (1+ (sm89-sched-next-bar sched)) 6)))
                       7))
           (entry (list* (sm89-sched-cycle sched) op-name wr-bar))
           (cell (assoc dest-key (sm89-sched-producers sched) :test #'equal)))
      (if cell
          (setf (cdr cell) entry)
          (push (cons dest-key entry) (sm89-sched-producers sched)))
      wr-bar))

  (defun sm89-emit-constant (mod sched val)
    "Emit 32-bit constant VAL into a GPR (or return RZ=255 when VAL = 0)."
    (let ((u (ldb (byte 32 0) val)))
      (if (= u 0)
          255
          (let ((rd (isa.sm89:sm89-alloc-reg mod)))
            (multiple-value-bind (stall wait) (sm89-sched-wait sched nil 'isa.sm89::mov-ir)
              (let* ((wr-bar (sm89-sched-record sched (list :reg rd) 'isa.sm89::mov-ir))
                     (raw (isa.sm89:sm89-encode-word 'isa.sm89::mov-ir
                                                      :rd rd :imm u :lanes 15 :pred 7 :pred-not 0))
                     (word (isa.sm89:sm89-set-ctrl raw stall 0 wr-bar 7 wait 0)))
                (isa.sm89:sm89-push-word-ctrl mod word stall 0 wr-bar 7 wait 0)))
            rd))))

  (defun sm89-emit-plan-node (mod sched plan leaf-map memo)
    "Recursively emit SM89 128-bit instructions for matcher PLAN into MOD.
     Returns destination register number (0..255 for :u32, 0..7 for :bool)."
    (when (gethash plan memo)
      (return-from sm89-emit-plan-node (gethash plan memo)))
    (if (eq (car plan) :leaf)
        (let ((v (second plan)))
          (cond
            ((integerp v) (sm89-emit-constant mod sched v))
            ((cdr (assoc v leaf-map :test #'equal)))
            (t (error "SM89-EMIT-PLAN-NODE: unbound leaf ~S" v))))
        (let* ((op-spec (second plan))
               (rkind (third plan))
               (children (cddddr plan))
               (insn-name (if (consp op-spec) (car op-spec) op-spec))
               (fixed (if (consp op-spec) (cdr op-spec) nil))
               (arg-regs (mapcar (lambda (sub) (sm89-emit-plan-node mod sched sub leaf-map memo))
                                 children))
               (is-pred (eq rkind :bool))
               (dst (if is-pred (isa.sm89:sm89-alloc-pred mod) (isa.sm89:sm89-alloc-reg mod)))
               (insn-fields (mapcar #'car
                                    (core::insn-fields
                                     (find insn-name (core::isa-insns (core:find-isa 'isa.sm89::sm89))
                                           :key #'core::insn-name))))
               (fields (loop for p in *sm89-neutral-fields*
                             when (member (car p) insn-fields)
                               collect (cons (car p) (cdr p))))
               (deps nil))
          ;; Apply fixed control/mode fields from tile :op
          (dolist (p fixed)
            (let ((cell (assoc (car p) fields)))
              (if cell (setf (cdr cell) (cdr p)) (push p fields))))
          ;; Bind destination register / predicate
          (if is-pred
              (let ((c (assoc 'isa.sm89::pred-d fields)))
                (if c (setf (cdr c) dst) (push (cons 'isa.sm89::pred-d dst) fields)))
              (let ((c (assoc 'isa.sm89::rd fields)))
                (if c (setf (cdr c) dst) (push (cons 'isa.sm89::rd dst) fields))))
          ;; Bind source registers / predicates according to SM89 operand layout
          (flet ((set-f (sym val)
                   (let ((c (assoc sym fields)))
                     (if c (setf (cdr c) val) (push (cons sym val) fields)))))
            (cond
              ((eq insn-name 'isa.sm89::cs2r) nil)
              ((eq insn-name 'isa.sm89::plop3)
               (set-f 'isa.sm89::pred-a (first arg-regs))
               (push (list :pred (first arg-regs)) deps)
               (when (second arg-regs)
                 (set-f 'isa.sm89::pred-b (second arg-regs))
                 (push (list :pred (second arg-regs)) deps)))
              ((eq insn-name 'isa.sm89::sel-rr)
               (set-f 'isa.sm89::ra (first arg-regs))
               (set-f 'isa.sm89::rb (second arg-regs))
               (set-f 'isa.sm89::pred-s (third arg-regs))
               (push (list :reg (first arg-regs)) deps)
               (push (list :reg (second arg-regs)) deps)
               (push (list :pred (third arg-regs)) deps))
              ((and (eq insn-name 'isa.sm89::shf-rr)
                    (eql (cdr (assoc 'isa.sm89::ra fixed)) 255))
               ;; Right shift reads input value from RC and count from RB when RA = RZ
               (set-f 'isa.sm89::rc (first arg-regs))
               (set-f 'isa.sm89::rb (second arg-regs))
               (push (list :reg (first arg-regs)) deps)
               (push (list :reg (second arg-regs)) deps))
              ((member insn-name '(isa.sm89::iabs-rr isa.sm89::brev-rr isa.sm89::popc-rr
                                   isa.sm89::flo-rr isa.sm89::mov-rr))
               (set-f 'isa.sm89::rb (first arg-regs))
               (push (list :reg (first arg-regs)) deps))
              ((and (eq insn-name 'isa.sm89::iadd3-rr)
                    (eql (cdr (assoc 'isa.sm89::ra fixed)) 255))
               (set-f 'isa.sm89::rb (first arg-regs))
               (push (list :reg (first arg-regs)) deps))
              (t
               (when (first arg-regs)
                 (set-f 'isa.sm89::ra (first arg-regs))
                 (push (list :reg (first arg-regs)) deps))
               (when (second arg-regs)
                 (set-f 'isa.sm89::rb (second arg-regs))
                 (push (list :reg (second arg-regs)) deps))
               (when (third arg-regs)
                 (set-f 'isa.sm89::rc (third arg-regs))
                 (push (list :reg (third arg-regs)) deps)))))
          (multiple-value-bind (stall wait) (sm89-sched-wait sched deps insn-name)
            (let* ((wr-bar (sm89-sched-record sched
                                              (if is-pred (list :pred dst) (list :reg dst))
                                              insn-name))
                   (kw-args (loop for (k . v) in fields
                                  append (list (intern (symbol-name k) :keyword) v)))
                   (raw (apply #'isa.sm89:sm89-encode-word insn-name kw-args))
                   (word (isa.sm89:sm89-set-ctrl raw stall 0 wr-bar 7 wait 0)))
              (isa.sm89:sm89-push-word-ctrl mod word stall 0 wr-bar 7 wait 0)
              (setf (gethash plan memo) dst)
              dst)))))

  (defun cuda->sm89-translate (ops &key init-regs init-preds)
    "Translate a sequence of CUDA scalar SSA operations OPS into an SM89-MODULE
     with 128-bit encoded instructions and bits 105-125 scheduling control codes.
     OPS entries are (dst cuda-op rkind okinds args).
     INIT-REGS / INIT-PREDS map input names to pre-allocated GPR/predicate numbers.
     Returns (values sm89-module env)."
    (let ((mod (isa.sm89:make-sm89-module))
          (sched (make-sm89-sched))
          (env (append (loop for (nm . r) in init-regs collect (cons nm r))
                       (loop for (nm . p) in init-preds collect (cons nm p)))))
      (when init-regs
        (let ((max-r (reduce #'max (mapcar #'cdr init-regs))))
          (dotimes (i (1+ max-r)) (declare (ignore i)) (isa.sm89:sm89-alloc-reg mod))))
      (when init-preds
        (let ((max-p (reduce #'max (mapcar #'cdr init-preds))))
          (dotimes (i (1+ max-p)) (declare (ignore i)) (isa.sm89:sm89-alloc-pred mod))))
      (dolist (entry ops)
        (destructuring-bind (dst op rkind okinds args) entry
          (let ((plan (nth-value 1 (cudasm89-match-int op rkind okinds))))
            (unless plan
              (error "CUDA->SM89-TRANSLATE: no SM89 plan for CUDA op ~S" op))
            (let* ((rtype (cuda-lane-type rkind 1))
                   (cuda-ops (mapcar (lambda (k) (cuda-lane-type k 1)) okinds))
                   (lam (isa.cuda:cuda-sem-lambda op rtype :ops cuda-ops))
                   (params (second lam))
                   (leaf-map (mapcar (lambda (p a k)
                                       (cons p
                                             (or (cdr (assoc a env :test #'equal))
                                                 (if (integerp a)
                                                     (if (eq k :bool)
                                                         (if (= a 1) 7 (error "SM89 constant 0 predicate leaf not supported directly"))
                                                         (sm89-emit-constant mod sched a))
                                                     (let ((r (if (eq k :bool)
                                                                  (isa.sm89:sm89-alloc-pred mod)
                                                                  (isa.sm89:sm89-alloc-reg mod))))
                                                       (push (cons a r) env)
                                                       r)))))
                                     params args okinds))
                   (memo (make-hash-table :test 'eq))
                   (out-reg (sm89-emit-plan-node mod sched plan leaf-map memo)))
              (push (cons dst out-reg) env)))))
      (values mod env))))
