;;;; cudasm89.lisp - CUDA/PTX -> SM89: BURS + SAT-proved instruction selection and 128-bit emission.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Reads DEFCUDA scalar integer/predicate tiles from CUDA-SCALAR-INT-TILES
;;;; and derives verified mappings onto the :sm89 host via SM89-MATCH-SCALAR
;;;; (BURS COVER + generic shape-blind CEGIS + CDCL SAT PROVE-SAME).
;;;; CUDA->SM89-TRANSLATE emits 128-bit SM89 words with DocumentSASS bits 105-125
;;;; scheduling control codes.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(cudasm89-int-ops cudasm89-float-ops cudasm89-match-int cudasm89-match-float
            cudasm89-tilings cudasm89-float-tilings cudasm89-prove-all cudasm89-prove-float
            cuda->sm89-translate print-cudasm89-tilings)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun cudasm89-int-ops ()
    "Return (op rkind okinds) specs derived from CUDA-SCALAR-INT-TILES."
    (mapcar (lambda (tl) (list (getf tl :op) (getf tl :rkind) (getf tl :okinds)))
            (cuda-scalar-int-tiles)))

  (defvar *cudasm89-match-cache* (make-hash-table :test 'equal))

  (defun cudasm89-divrem-p (expr)
    "True when EXPR contains an integer division/remainder op absent from SM89."
    (and (consp expr)
         (or (member (car expr) '(floor mod truncate rem))
             (some #'cudasm89-divrem-p (cdr expr)))))

  (defun cudasm89-match-int (op rkind okinds)
    "Match CUDA/PTX scalar integer/predicate op onto :sm89; returns (values cost plan status)."
    (let* ((key (list op rkind okinds))
           (hit (gethash key *cudasm89-match-cache*)))
      (when hit (return-from cudasm89-match-int (values (first hit) (second hit) (third hit))))
      (let* ((rtype (cuda-lane-type rkind 1))
             (cuda-ops (mapcar (lambda (k) (cuda-lane-type k 1)) okinds))
             (lam (canon (let-inline (isa.cuda:cuda-sem-lambda op rtype :ops cuda-ops))))
             (params (second lam))
             (body (car (last (cddr lam)))))
        (multiple-value-bind (def-body assume) (sm89-strip-undef body)
          (multiple-value-bind (cost plan status)
              (sm89-match-scalar def-body rkind params okinds assume (isel-host :sm89)
                                 :skip-cegis (cudasm89-divrem-p def-body))
            (setf (gethash key *cudasm89-match-cache*) (list cost plan status))
            (values cost plan status))))))

  (defparameter *cudasm89-float-specs*
    '(("add.f"          :f32  (:f32 :f32))
      ("sub.f"          :f32  (:f32 :f32))
      ("mul.f"          :f32  (:f32 :f32))
      ("neg.f"          :f32  (:f32))
      ("abs.f"          :f32  (:f32))
      ("fma.rn.f"       :f32  (:f32 :f32 :f32))
      ("min.f"          :f32  (:f32 :f32))
      ("max.f"          :f32  (:f32 :f32))
      ("min.nan.f"      :f32  (:f32 :f32))
      ("max.nan.f"      :f32  (:f32 :f32))
      ("sqrt.approx.f"  :f32  (:f32))
      ("rsqrt.approx.f" :f32  (:f32))
      ("rcp.approx.f"   :f32  (:f32))
      ("ex2.approx.f"   :f32  (:f32))
      ("lg2.approx.f"   :f32  (:f32))
      ("sin.approx.f"   :f32  (:f32))
      ("cos.approx.f"   :f32  (:f32))
      ("cvt.rni.f"      :f32  (:f32))
      ("cvt.rmi.f"      :f32  (:f32))
      ("cvt.rpi.f"      :f32  (:f32))
      ("cvt.rzi.f"      :f32  (:f32))
      ("setp.eq.f"      :bool (:f32 :f32))
      ("setp.ne.f"      :bool (:f32 :f32))
      ("setp.lt.f"      :bool (:f32 :f32))
      ("setp.le.f"      :bool (:f32 :f32))
      ("setp.gt.f"      :bool (:f32 :f32))
      ("setp.ge.f"      :bool (:f32 :f32))
      ("setp.equ.f"     :bool (:f32 :f32))
      ("setp.neu.f"     :bool (:f32 :f32))
      ("setp.ltu.f"     :bool (:f32 :f32))
      ("setp.leu.f"     :bool (:f32 :f32))
      ("setp.gtu.f"     :bool (:f32 :f32))
      ("setp.geu.f"     :bool (:f32 :f32))
      ("setp.num.f"     :bool (:f32 :f32))
      ("setp.nan.f"     :bool (:f32 :f32))
      ("cvt.rzi.u.f"    :u32  (:f32))
      ("cvt.rzi.s.f"    :u32  (:f32))
      ("cvt.rn.f.u"     :f32  (:u32))
      ("cvt.rn.f.s"     :f32  (:u32))
      ("selp"           :f32  (:f32 :f32 :bool)))
    "CUDA/PTX FP32 scalar ops lowered onto SM89 FPU/MUFU/FSETP/FSEL/F2I/I2F/FRND instructions.")

  (defun cudasm89-float-ops ()
    "Return (op rkind okinds) specs for CUDA/PTX FP32 scalar operations."
    *cudasm89-float-specs*)

  (defvar *cudasm89-float-cache* (make-hash-table :test 'equal))

  (defun cudasm89-match-float (op rkind okinds)
    "Match CUDA/PTX FP32/predicate/conversion op onto :sm89-float; returns (values cost plan status)."
    (let* ((key (list op rkind okinds))
           (hit (gethash key *cudasm89-float-cache*)))
      (when hit (return-from cudasm89-match-float (values (first hit) (second hit) (third hit))))
      (let* ((fenv '(:denorm :preserve :nan :preserve))
             (rtype (cuda-lane-type rkind 1))
             (cuda-ops (mapcar (lambda (k) (cuda-lane-type k 1)) okinds)))
        (multiple-value-bind (params body)
            (if (string= op "selp")
                (let ((lam (canon (let-inline (isa.cuda:cuda-sem-lambda op rtype :ops cuda-ops)))))
                  (values (second lam) (third lam)))
                (cuda-float-body op rtype cuda-ops fenv 1))
          (if (not params)
              (values nil nil :unmatched)
              (let ((norm (sm89-float-normalize body)))
                (multiple-value-bind (cost plan status) (sm89-match-float norm rkind params)
                  (setf (gethash key *cudasm89-float-cache*) (list cost plan status))
                  (values cost plan status))))))))

  (defun cudasm89-float-tilings ()
    "Compute SM89 tilings for every op in *CUDASM89-FLOAT-SPECS*."
    (mapcar (lambda (spec)
              (destructuring-bind (op rkind okinds) spec
                (multiple-value-bind (cost plan status) (cudasm89-match-float op rkind okinds)
                  (list op rkind okinds cost plan status))))
            (cudasm89-float-ops)))

  ;; UNVERIFIED: FP32 cudasm89 tiles are matched against sm89-float-normalize (oracle-verified via
  ;; sm89-lane-step vs cuda-eval) rather than bit-vector SAT-proved or executed on silicon.
  (defun cudasm89-prove-float ()
    "Return (values matched total results) for all CUDA FP32 scalar -> SM89 tilings."
    (let* ((results (cudasm89-float-tilings))
           (matched (count :matched results :key #'sixth)))
      (values matched (length results) results)))

  (defun cudasm89-tilings ()
    "Cover every CUDA scalar int/pred tile onto SM89."
    (mapcar (lambda (spec)
              (destructuring-bind (op rkind okinds) spec
                (multiple-value-bind (cost plan status) (cudasm89-match-int op rkind okinds)
                  (list op :int rkind okinds cost plan status))))
            (cudasm89-int-ops)))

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
    (producers nil))

  (defun sm89-sched-wait (sched deps consumer-op)
    "Compute (values stall wait-mask) needed before CONSUMER-OP reads DEPS."
    (let ((cur (sm89-sched-cycle sched))
          (max-ready (sm89-sched-cycle sched))
          (mask 0))
      (dolist (d deps)
        (let ((hit (assoc d (sm89-sched-producers sched) :test #'equal)))
          (when hit
            (destructuring-bind (emit-c prod-op . bar) (cdr hit)
              (let* ((tbl (if (eq (car d) :pred) :true-pred :true-gpr))
                     (lat (or (isa.sm89:sm89-pair-latency prod-op consumer-op :table tbl :model 'isa.sm89::sm89-sass)
                              (isa.sm89:sm89-pair-latency prod-op :all-ops :table tbl :model 'isa.sm89::sm89-sass)
                              6)))
                (when (< cur (+ emit-c lat))
                  (setq max-ready (max max-ready (+ emit-c lat))))
                (when (< bar 6)
                  (setq mask (logior mask (ash 1 bar)))))))))
      (let ((stall (max 1 (min 15 (- max-ready cur)))))
        (incf (sm89-sched-cycle sched) stall)
        (values stall mask))))

  (defun sm89-sched-record (sched dest-key op-name)
    "Record producer cycle, op, and scoreboard barrier for DEST-KEY."
    (let* ((pipe (isa.sm89:sm89-op-pipe op-name 'isa.sm89::sm89-sass))
           (cls (isa.sm89:sm89-op-class op-name 'isa.sm89::sm89-sass))
           (var-pipe (or (eq cls :mio-fast-ops) (member pipe '(:mio-pipe :mio :lsu :tex))))
           (wr-bar (if var-pipe
                       (prog1 (sm89-sched-next-bar sched)
                         (setf (sm89-sched-next-bar sched) (mod (1+ (sm89-sched-next-bar sched)) 6)))
                       7))
           (entry (list* (sm89-sched-cycle sched) op-name wr-bar))
           (cell (assoc dest-key (sm89-sched-producers sched) :test #'equal)))
      (if cell (setf (cdr cell) entry) (push (cons dest-key entry) (sm89-sched-producers sched)))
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
    "Recursively emit SM89 128-bit instructions for matcher PLAN into MOD."
    (when (gethash plan memo)
      (return-from sm89-emit-plan-node (gethash plan memo)))
    (if (eq (car plan) :leaf)
        (let ((v (second plan)))
          (cond ((integerp v) (sm89-emit-constant mod sched v))
                ((cdr (assoc v leaf-map :test #'equal)))
                (t (error "SM89-EMIT-PLAN-NODE: unbound leaf ~S" v))))
        (let* ((op-spec (second plan))
               (is-pred (eq (third plan) :bool))
               (arg-regs (mapcar (lambda (sub) (sm89-emit-plan-node mod sched sub leaf-map memo))
                                 (cddddr plan)))
               (insn-name (if (consp op-spec) (car op-spec) op-spec))
               (fixed (if (consp op-spec) (cdr op-spec) nil))
               (dst (if is-pred (isa.sm89:sm89-alloc-pred mod) (isa.sm89:sm89-alloc-reg mod)))
               (insn-fields (mapcar #'car
                                    (core::insn-fields
                                     (find insn-name (core::isa-insns (core:find-isa 'isa.sm89::sm89))
                                           :key #'core::insn-name))))
               (neutral-pool (if (member insn-name '(isa.sm89::fadd-rr isa.sm89::fmul-rr isa.sm89::ffma-rr
                                                     isa.sm89::fmnmx-rr isa.sm89::fsel-rr isa.sm89::mufu-rr
                                                     isa.sm89::frnd-rr isa.sm89::fsetp-rr isa.sm89::f2i-rr
                                                     isa.sm89::i2f-rr))
                                 (append *sm89-neutral-fields* *sm89-float-neutral-fields*)
                                 *sm89-neutral-fields*))
               (fields (loop for p in neutral-pool
                             when (member (car p) insn-fields) collect (cons (car p) (cdr p))))
               (deps nil))
          (flet ((set-f (sym val)
                   (let ((c (assoc (symbol-name sym) fields :key #'symbol-name :test #'string=)))
                     (if c (setf (cdr c) val) (push (cons sym val) fields))))
                 (bind-arg (sym val kind)
                   (let ((c (assoc (symbol-name sym) fields :key #'symbol-name :test #'string=)))
                     (if c (setf (cdr c) val) (push (cons sym val) fields)))
                   (push (list kind val) deps)))
            (dolist (p fixed) (set-f (car p) (cdr p)))
            (set-f (if is-pred 'isa.sm89::pred-d 'isa.sm89::rd) dst)
            (cond
              ((eq insn-name 'isa.sm89::cs2r) nil)
              ((eq insn-name 'isa.sm89::plop3)
               (bind-arg 'isa.sm89::pred-a (first arg-regs) :pred)
               (when (second arg-regs) (bind-arg 'isa.sm89::pred-b (second arg-regs) :pred)))
              ((eq insn-name 'isa.sm89::sel-rr)
               (bind-arg 'isa.sm89::ra (first arg-regs) :reg)
               (bind-arg 'isa.sm89::rb (second arg-regs) :reg)
               (bind-arg 'isa.sm89::pred-s (third arg-regs) :pred))
              ((eq insn-name 'isa.sm89::fsel-rr)
               (bind-arg 'isa.sm89::ra (first arg-regs) :reg)
               (when (third arg-regs)
                 (bind-arg 'isa.sm89::rb (second arg-regs) :reg)
                 (bind-arg 'isa.sm89::f87w3 (third arg-regs) :pred)))
              ((and (eq insn-name 'isa.sm89::shf-rr) (eql (cdr (assoc 'isa.sm89::ra fixed)) 255))
               (bind-arg 'isa.sm89::rc (first arg-regs) :reg)
               (bind-arg 'isa.sm89::rb (second arg-regs) :reg))
              ((or (member insn-name '(isa.sm89::iabs-rr isa.sm89::brev-rr isa.sm89::popc-rr
                                       isa.sm89::flo-rr isa.sm89::mov-rr
                                       isa.sm89::mufu-rr isa.sm89::frnd-rr
                                       isa.sm89::f2i-rr isa.sm89::i2f-rr))
                   (and (eq insn-name 'isa.sm89::iadd3-rr) (eql (cdr (assoc 'isa.sm89::ra fixed)) 255)))
               (bind-arg 'isa.sm89::rb (first arg-regs) :reg))
              (t
               (loop for sym in '(isa.sm89::ra isa.sm89::rb isa.sm89::rc)
                     for reg in arg-regs do (bind-arg sym reg :reg)))))
          (multiple-value-bind (stall wait) (sm89-sched-wait sched deps insn-name)
            (let* ((wr-bar (sm89-sched-record sched (if is-pred (list :pred dst) (list :reg dst)) insn-name))
                   (kw-args (loop for (k . v) in fields append (list (intern (symbol-name k) :keyword) v)))
                   (word (isa.sm89:sm89-set-ctrl (apply #'isa.sm89:sm89-encode-word insn-name kw-args)
                                                 stall 0 wr-bar 7 wait 0)))
              (isa.sm89:sm89-push-word-ctrl mod word stall 0 wr-bar 7 wait 0)
              (setf (gethash plan memo) dst)
              dst)))))

  (defun cuda->sm89-translate (ops &key init-regs init-preds)
    "Translate a sequence of CUDA scalar SSA ops into an SM89-MODULE with bits 105-125 control codes."
    (let ((mod (isa.sm89:make-sm89-module))
          (sched (make-sm89-sched))
          (env (append (loop for (nm . r) in init-regs collect (cons nm r))
                       (loop for (nm . p) in init-preds collect (cons nm p)))))
      (when init-regs
        (dotimes (i (1+ (reduce #'max (mapcar #'cdr init-regs))))
          (declare (ignore i)) (isa.sm89:sm89-alloc-reg mod)))
      (when init-preds
        (dotimes (i (1+ (reduce #'max (mapcar #'cdr init-preds))))
          (declare (ignore i)) (isa.sm89:sm89-alloc-pred mod)))
      (dolist (entry ops)
        (destructuring-bind (dst op rkind okinds args) entry
          (let* ((float-p (or (eq rkind :f32) (member :f32 okinds)))
                 (plan (nth-value 1 (if float-p
                                        (cudasm89-match-float op rkind okinds)
                                        (cudasm89-match-int op rkind okinds)))))
            (unless plan
              (error "CUDA->SM89-TRANSLATE: no SM89 plan for CUDA op ~S" op))
            (let* ((fenv (and float-p (not (string= op "selp")) '(:denorm :preserve :nan :preserve)))
                   (lam (if fenv
                            (isa.cuda:cuda-sem-lambda op (cuda-lane-type rkind 1)
                                                      :ops (mapcar (lambda (k) (cuda-lane-type k 1)) okinds)
                                                      :fenv fenv)
                            (isa.cuda:cuda-sem-lambda op (cuda-lane-type rkind 1)
                                                      :ops (mapcar (lambda (k) (cuda-lane-type k 1)) okinds))))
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
                                     (second lam) args okinds)))
              (push (cons dst (sm89-emit-plan-node mod sched plan leaf-map (make-hash-table :test 'eq))) env)))))
      (values mod env))))
