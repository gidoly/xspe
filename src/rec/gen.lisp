;;;; gen.lisp - emitters made from isel plans, at build time: the host-neutral part.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Nobody writes a guest -> x86-64 (or IA-32) translation here. The isel (a pair's
;;;; front-end, src/isel/<guest>x86.lisp) finds, for each guest
;;;; instruction it can cover, variants: each the cheapest plans of x86-64
;;;; forms for what the instruction writes (a GPR, a state slot, guest
;;;; memory), checked against the guest semantics, and the field tests
;;;; (guards) under which they hold. GEN-EMITTER turns the variants into a
;;;; run-time function (a guest's pair glue, src/rec/<guest>x86.lisp,
;;;; defines one per instruction)
;;;;
;;;;   (rec-native/NAME insn emit) -> t, or nil when a guard fails
;;;;
;;;; which, with EMIT, writes the plan's forms for the decoded instruction
;;;; (emit.lisp places the guest registers), and without it counts the guest
;;;; registers the instruction would use (to choose the hot ones). A plan is
;;;; a tree: (:op form kind operand-kinds child...) or (:leaf x); its children
;;;; are the form's operands in the order of the tile's parameters, and the
;;;; form's operand list says which encoding role (reg, rm, vvvv, imm) each
;;;; one has. The generated code is post-order, the operands computed in that
;;;; order, or the heaviest first for a variant that does not fit so
;;;; (WRITES-ORDER):
;;;;
;;;;   leaf, register      (rec-gpr-in ra)          its alias, or loaded
;;;;   leaf, 64-bit const  (rec-const-in value)     MOV r64, imm64
;;;;   leaf, immediate     the value, as the form's imm
;;;;   leaf, state slot    (rec-state-in off width) loaded from the state
;;;;   leaf, float reg     (rec-state-in (rec-fpr-off f) 64): its bits, from
;;;;                       the state
;;;;   form                (rec-dest want rwin o1 o2), then x86-emit
;;;;                       (255: no register)
;;;;   128-bit operand     an XMM register (vec.lisp): a guest register
;;;;                       (rec-vec-in g), a state slot (rec-vstate-in off),
;;;;                       a static value from the block's constant pool
;;;;                       (rec-vconst-in hi lo); the form's result
;;;;                       (rec-vdest ...)
;;;;   float on GPRs       (:xmm form): each float operand VMOVQ (VMOVD) into
;;;;                       an XMM temporary, the form, its result VMOVQ (VMOVD)
;;;;                       back into a general register (XMM-NODE)
;;;;   float flags         (:fpflags form): the same, MXCSR's flags cleared
;;;;                       before the form and MXCSR read after it
;;;;                       through the scratch word, the spill area's last
;;;;                       slot (REC-SCRATCH-OFF-FORM)
;;;;   declared space      (:smem form): the r/m is the guest's space at the
;;;;                       address (rec-x86-space, the guest's
;;;;                       define-rec-space); after a store's instruction is
;;;;                       committed the space's write hook hears of it
;;;;                       (rec-space-store-check). (:smem form :disp): the
;;;;                       wide space at a register plus a 32-bit
;;;;                       displacement, the instruction's offset (:abs no
;;;;                       register, :index one scaled: space.lisp)
;;;;   static choice       (if test ...): decided when the instruction is
;;;;                       translated (its fields, its address PC)
;;;;
;;;; Every write's plan runs first (stores last: a load sees memory as the
;;;; instruction found it), then each root register becomes its target
;;;; (rec-gpr-out, rec-state-out), so no write clobbers what another reads.
;;;; A write whose plan is, under a static test, the target's own value is
;;;; left out then (mtspr writes one SPR of several).
;;;; An instruction with no plan, or whose guards fail, is not native: the
;;;; translator calls the interpreter for it (rec-emit-fallback).
;;;;
;;;; GEN-PLAN, which writes a plan's forms, and the questions only the host's forms answer (TILE-OF, a form's
;;;; result in an operand, the pool's operands, HOST-TILE-TRAPS-P) are the host's layer's: genx86.lisp for
;;;; x86-64 and IA-32 (the table above is theirs), gena64.lisp for A64.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defmacro define-rec-gen-defaults (&key tied)
    "default build-time host hooks for a host without pool operands, EVEX bounces, fixed-register
     constraints, or trapping integer forms; with TIED nil, no form overwrites an operand either."
    `(progn
       (defun host-tile-traps-p (op) (declare (ignore op)) nil)
       (defun pool-operands (plan) plan)
       (defun writes-pool-operands (writes) writes)
       (defun non-evex-vec-bounce-count (plan) (declare (ignore plan)) 0)
       (defun fixed-temps (op) (declare (ignore op)) nil)
       (defun implicit-result-p (op) (declare (ignore op)) nil)
       (defun spill-key-price (kind reads)
         (declare (ignore kind))
         (+ 1 (max 0 (1- reads))))
       ,@(unless tied
           '((defun result-in-operand-p (plan) (declare (ignore plan)) nil)
             (defun tied-operand (plan) (declare (ignore plan)) nil)))))

  (defun tile-unwrap-expr (expr word)
    "peel outermost (core:wrap W ...) layers from EXPR -> (values inner width)"
    (let ((w word) (e expr))
      (loop while (and (consp e) (eq (car e) 'core:wrap) (= (length e) 3) (integerp (second e)))
            do (setq w (min w (second e)) e (third e)))
      (values e w)))

  (defun tile-param-match-p (expr param width)
    "does EXPR refer to PARAM (possibly wrapped to WIDTH or sign-extended)?"
    (or (equal expr param)
        (and (consp expr) (= (length expr) 3)
             (or (and (eq (car expr) 'core:wrap) (integerp (second expr)) (>= (second expr) width)
                      (tile-param-match-p (third expr) param width))
                 (and (eq (car expr) 'core:sext) (integerp (second expr))
                      (equal (third expr) param))))))

  (defun gen-tied-scalar-info (tile tidx word)
    "declarative host-neutral analysis of a 2-operand tied :i64 tile TILE (tied operand index TIDX, host
     word width WORD): returns a plist describing whether the tile admits non-destructive 3-address
     address-arithmetic lowering (such as x86/i386/m68k LEA) or imm==0 identity/zero-extension elision:
       (:kind :add-imm :width W :sign +1/-1 :imm-w N :sext-p B :other-idx I)
       (:kind :add-reg :width W :other-idx I)
       (:kind :imm0 :imm-w N :id-w (:noop or W) :other-idx I)
     or nil when none applies"
    (let* ((params (and tile (getf tile :params)))
           (okinds (and tile (getf tile :okinds)))
           (other-idx (and tidx (= (length params) 2) (- 1 tidx))))
      (when (and other-idx (not (getf tile :mem)) (eq (getf tile :rkind) :i64)
                 (eq (nth tidx okinds) :i64))
        (let* ((p0 (nth tidx params))
               (p1 (nth other-idx params))
               (k1 (nth other-idx okinds))
               (body (isel::simp (getf tile :body))))
          (cond
            ((and (consp k1) (eq (car k1) :imm) (integerp (second k1)) (> (second k1) 0))
             (let ((imm-w (second k1))
                   (sext-p (eq (third k1) :sext)))
               (multiple-value-bind (inner w) (tile-unwrap-expr body word)
                 (cond
                   ((and (consp inner) (= (length inner) 3) (eq (car inner) '+)
                         (or (< imm-w word) sext-p)
                         (or (and (tile-param-match-p (second inner) p0 w)
                                  (tile-param-match-p (third inner) p1 w))
                             (and (tile-param-match-p (third inner) p0 w)
                                  (tile-param-match-p (second inner) p1 w))))
                    (list :kind :add-imm :width w :sign 1 :imm-w imm-w :sext-p sext-p :other-idx other-idx))
                   ((and (consp inner) (= (length inner) 3) (eq (car inner) '-)
                         (or (< imm-w word) sext-p)
                         (tile-param-match-p (second inner) p0 w)
                         (tile-param-match-p (third inner) p1 w))
                    (list :kind :add-imm :width w :sign -1 :imm-w imm-w :sext-p sext-p :other-idx other-idx))
                   (t
                    (let ((s (isel::simp (subst 0 p1 body))))
                      (cond ((or (equal s p0) (equal s `(core:wrap ,word ,p0)))
                             (list :kind :imm0 :imm-w imm-w :id-w :noop :other-idx other-idx))
                            ((and (consp s) (eq (car s) 'core:wrap) (= (length s) 3)
                                  (integerp (second s)) (< (second s) word) (equal (third s) p0))
                             (list :kind :imm0 :imm-w imm-w :id-w (second s) :other-idx other-idx)))))))))
            ((eq k1 :i64)
             (multiple-value-bind (inner w) (tile-unwrap-expr body word)
               (when (and (consp inner) (= (length inner) 3) (eq (car inner) '+)
                          (or (and (tile-param-match-p (second inner) p0 w)
                                   (tile-param-match-p (third inner) p1 w))
                              (and (tile-param-match-p (third inner) p0 w)
                                   (tile-param-match-p (second inner) p1 w))))
                 (list :kind :add-reg :width w :other-idx other-idx)))))))))

  (defun gen-tied-scalar-op (info r rwin o1 imm-expr emit-fallback new-var emit word)
    "emit a 2-operand tied :i64 tile using INFO (GEN-TIED-SCALAR-INFO) into destination R (chosen by
     REC-DEST-REG without copying RWIN yet): uses host hooks REC-EMIT-ADD-IMM3 / REC-EMIT-ADD-REG3 /
     REC-EMIT-MOV-ZEXT when applicable, falling back to (REC-MOV R RWIN) + EMIT-FALLBACK"
    (ecase (getf info :kind)
      (:add-imm
       (let* ((w (getf info :width))
              (sign (getf info :sign))
              (imm-w (getf info :imm-w))
              (sext-p (getf info :sext-p))
              (iv (funcall new-var 'u64))
              (dv (funcall new-var '(signed-byte 64)))
              (d-expr (if (< w word)
                          (if (= sign 1)
                              `(sext ,w (wrap ,w ,iv))
                              `(sext ,w (wrap ,w (- 0 ,iv))))
                          (let ((val (if sext-p
                                         `(sext ,imm-w (wrap ,imm-w ,iv))
                                         `(the (signed-byte 64) (wrap ,imm-w ,iv)))))
                            (if (= sign 1) val `(- 0 ,val))))))
         (funcall emit
                  `(progn
                     (setq ,iv (wrap 64 ,imm-expr))
                     (setq ,dv ,d-expr)
                     (cond ((= ,dv 0)
                            ,(if (< w word)
                                 `(unless (rec-emit-mov-zext ,r ,rwin ,w)
                                    (rec-mov ,r ,rwin)
                                    ,(funcall emit-fallback iv))
                                 `(rec-mov ,r ,rwin)))
                           ((and (/= ,r ,rwin) (rec-emit-add-imm3 ,r ,rwin ,dv ,w)) nil)
                           (t (rec-mov ,r ,rwin)
                              ,(funcall emit-fallback iv)))))))
      (:imm0
       (let ((imm-w (getf info :imm-w))
             (id-w (getf info :id-w))
             (iv (funcall new-var 'u64)))
         (funcall emit
                  `(progn
                     (setq ,iv (wrap 64 ,imm-expr))
                     (if (= (ldb (byte ,imm-w 0) ,iv) 0)
                         ,(if (eq id-w :noop)
                              `(rec-mov ,r ,rwin)
                              `(unless (rec-emit-mov-zext ,r ,rwin ,id-w)
                                 (rec-mov ,r ,rwin)
                                 ,(funcall emit-fallback iv)))
                         (progn
                           (rec-mov ,r ,rwin)
                           ,(funcall emit-fallback iv)))))))
      (:add-reg
       (let ((w (getf info :width)))
         (funcall emit
                  `(unless (and (/= ,r ,rwin) (rec-emit-add-reg3 ,r ,rwin ,o1 ,w))
                     (rec-mov ,r ,rwin)
                     ,(funcall emit-fallback nil)))))))

  (defun imm0-identity-i64-width (op)
    "compatibility wrapper for tests: immediate width when OP is an imm==0 identity or narrow zext identity"
    (let* ((tile (and (symbolp op) (fboundp 'tile-lookup) (tile-lookup op)))
           (word (or (host-layer (rec-host-key) :word-bits) 64))
           (info (and tile (gen-tied-scalar-info tile 0 word))))
      (case (getf info :kind)
        ((:add-imm :imm0) (getf info :imm-w)))))

  (defun rec-gen-scalar-op (mem-fn space-fn emit-form-fn tied-index-fn
                            p kind want new-var emit operands node const-slot)
    "shared :op emitter callback for scalar-only GEN-PLAN-CORE hosts (RV64, PPC64, DEFINSN hosts):
     handles :mem, :smem, single-tile emission with optional TIED-INDEX-FN, and host-neutral 3-address
     address-arithmetic / imm==0 lowering via GEN-TIED-SCALAR-OP"
    (declare (ignore kind node const-slot))
    (labels ((free-operands (args okinds keep)
               (loop for a in args for k in okinds
                     when (eq k :i64) do (funcall emit `(rec-temp-free ,a ,keep))))
             (mem-node (space-p)
               (destructuring-bind ((m what w) rkind okinds &rest children) (cdr p)
                 (declare (ignore m rkind children))
                 (let ((args (funcall operands p))
                       (fn (if space-p space-fn mem-fn)))
                   (if (eq what :load)
                       (let ((r (funcall new-var 'u8)))
                         (funcall emit `(setq ,r (rec-dest ,want 255 255 255)))
                         (funcall emit `(,fn 1 ,w ,r ,(first args)))
                         (free-operands args okinds r)
                         r)
                       (progn
                         (when (and (not space-p) *rec-gen-store-watch* *rec-gen-store-slow*)
                           (let ((ck (funcall new-var 'u8)) (cl (funcall new-var 'u8)))
                             (funcall emit `(setq ,ck (rec-temp) ,cl (rec-temp)))
                             (funcall emit `(setq ,*rec-gen-store-slow*
                                                  ,(rec-gen-store-watch-form (second args) ck cl)))
                             (funcall emit `(rec-temp-free ,cl 255))
                             (funcall emit `(rec-temp-free ,ck 255))))
                         (funcall emit `(,fn 0 ,w ,(first args) ,(second args)))
                         (when space-p
                           (funcall emit `(rec-space-stored ,(second args) ,(floor w 8))))
                         (free-operands args okinds 255)
                         nil)))))
             (form-node ()
               (let* ((op (second p))
                      (tile (or (tile-of op) (error "gen: no scalar tile for ~S" op)))
                      (rkind (third p))
                      (okinds (fourth p))
                      (args (funcall operands p)))
                 (if (eq rkind :effect)
                     (progn
                       (funcall emit (funcall emit-form-fn tile nil args))
                       (free-operands args okinds 255)
                       nil)
                     (let* ((tidx (and tied-index-fn (funcall tied-index-fn tile)))
                            (rwin (if tidx (nth tidx args) 255))
                            (others (loop for a in args for k in okinds for idx from 0
                                          when (and (eq k :i64) (not (eql idx tidx))) collect a))
                            (word (or (host-layer (rec-host-key) :word-bits) 64))
                            (tinfo (and tidx (gen-tied-scalar-info tile tidx word)))
                            (r (funcall new-var 'u8)))
                       (cond
                         (tinfo
                          (let ((other-arg (nth (getf tinfo :other-idx) args)))
                            (funcall emit `(setq ,r (rec-dest-reg ,want ,rwin
                                                                  ,(or (first others) 255)
                                                                  ,(or (second others) 255))))
                            (gen-tied-scalar-op tinfo r rwin (or (first others) 255) other-arg
                                                (lambda (iv)
                                                  (declare (ignore iv))
                                                  (funcall emit-form-fn tile r args t))
                                                new-var emit word)))
                         (t
                          (funcall emit
                                   (if (and (null tidx) (consp op) (eq (car op) :cc) (= (length okinds) 2))
                                       `(setq ,r (rec-scalar-cc-dest ,want
                                                                     ,(or (first others) 255)
                                                                     ,(or (second others) 255)))
                                       `(setq ,r (rec-dest ,want ,rwin
                                                           ,(or (first others) 255)
                                                           ,(or (second others) 255)))))
                          (funcall emit (if tidx
                                            (funcall emit-form-fn tile r args t)
                                            (funcall emit-form-fn tile r args)))))
                       (free-operands args okinds r)
                       r)))))
      (cond
        ((and (consp (second p)) (eq (car (second p)) :mem)) (mem-node nil))
        ((and (consp (second p)) (eq (car (second p)) :smem)) (mem-node t))
        ((tile-of (second p)) (form-node))
        (t (error "gen: no scalar emitter for plan node ~S" (second p))))))



  (defvar *rec-gen-drop-use* nil
    "closure (p kind) bound by GEN-PLAN-CORE to release a shared subplan's use without emitting code")
  (defvar *rec-gen-shared-p* nil
    "closure (p kind) bound by GEN-PLAN-CORE returning true when P is shared in the current variant")
  (defvar *rec-gen-flag-vals* nil
    "list of (flag-plan val-plan var consumed) entries bound by GEN-VARIANT-1 for flag/value reuse")
  (defvar *rec-gen-shared-cc-fn* nil
    "optional host hook (p shared-p-fn) -> (values inner-idx other-idx) for shared-producer :cc CSE")
  (defvar *rec-gen-flag-vals-fn* nil
    "optional host hook (order share max-pairs) -> flag/value reuse pair list")

  (defun gen-steps (steps params args okinds want new-var emit call constraints widen
                    &key skip-first keep-mid)
    "the forms (through EMIT) of a tile that runs STEPS (isel's X86-TILE-STEPS: a flag pair, a form with
     fixed registers, an 8-bit result) on ARGS (its PARAMS' values, of OKINDS) -> the variable holding
     its result (or (values res mid) when KEEP-MID is true); WANT the preferred result register.
     SKIP-FIRST skips step 0 when an immediately preceding tile already set the same flags.
     The one allocator of such tiles, by each form's
     constraints (CONSTRAINTS of a form: isel's X86-CONSTRAINTS), whatever the form is:
       - a tied destination is a copy of its input made just before the form (REC-DEST-AVOIDING), or,
         when the form selects by the flags a form of only flags sets just before it (:select, CMOVcc
         after CMP), before that one, in a register neither reads; a destination only written is, after a
         form of only flags, one of the registers that form read (REC-CC-DEST: SETcc after CMP), else
         chosen as REC-DEST chooses; a result in a register the encoding does not name (:from) is
         moved out of it after the form;
       - a fixed register the form writes is kept on the stack around it (REC-SAVE-IF) unless what
         it holds dies there; an operand in a register written before the form reads it is copied
         out first (REC-COPY-AVOIDING); a register's value comes from its operand (REC-MOV), or is
         found in the register of an operand it may trade with (REC-PLACE-SWAP), or is set up by its
         form (CQO); no result is one of the fixed registers;
       - an 8-bit result is widened by WIDEN (MOVZX r32, r/m8), through register 0 when its register
         has no byte form (IA-32's ESI and EDI).
     NEW-VAR makes a variable of a type, CALL the form emitting a form on its operands' values (in its
     operand order)"
    (let* ((run-steps (if skip-first (cdr steps) steps))
           (res (funcall new-var 'u8)) (mid nil) (prev nil) (early nil)
           (regs (loop for a in args for k in okinds when (and a (eq k :i64)) collect a))
           (mask (reduce #'logior
                         (loop for s in run-steps
                               for c = (funcall constraints (getf s :form))
                               append (mapcar (lambda (x) (ash 1 x))
                                              (append (mapcar #'car (getf s :ins)) (getf c :outs) (mapcar #'car (getf s :setup)))))
                         :initial-value 0)))
      (labels ((src (s)
                 (cond ((eq s :mid) mid)
                       ((eq s :out) res)
                       ((and (consp s) (eq (car s) :param))
                        (let ((i (position (second s) params)))
                          (unless i (error "the tile has no parameter ~S" (second s)))
                          (nth i args)))
                       (t (error "no source ~S" s))))
               (reg-src-p (s)
                 (or (member s '(:mid :out))
                     (eq (nth (position (second s) params) okinds) :i64)))
               (step-input (s)
                 ;; the register its tied destination's input is in, nil when none
                 (let* ((c (funcall constraints (getf s :form))) (dest (getf c :dest)))
                   (and dest (getf c :tied)
                        (let ((b (assoc dest (getf s :bind)))) (and b (consp (cdr b)) (src (cdr b)))))))
               (step-reads (s)
                 ;; the registers its form reads but its destination's input
                 (let ((dest (getf (funcall constraints (getf s :form)) :dest)))
                   (append (loop for o in (x86f-operands (getf s :form))
                                 for b = (assoc (first o) (getf s :bind))
                                 when (and b (not (eq (first o) dest)) (not (member (cdr b) '(:out :mid)))
                                           (reg-src-p (cdr b)))
                                   collect (src (cdr b)))
                           (mapcar (lambda (i) (src (cdr i))) (getf s :ins)))))
               (pad (l n)
                 (when (> (length l) n) (error "a step reads more than ~D registers: ~S" n l))
                 (append l (make-list (- n (length l)) :initial-element 255))))
        (when (> (length regs) 4) (error "a tile of more than four register operands: ~S" params))
        (loop for (s next) on run-steps
          do
          (let* ((f (getf s :form)) (c (funcall constraints f)) (ops (x86f-operands f))
                 (bind (getf s :bind)) (to (getf s :to)) (from (getf s :from))
                 (ins (getf s :ins)) (setup (getf s :setup)) (swap (getf s :swap))
                 (w (if (eq to :out) want 255))
                 (dest (getf c :dest))
                 (pre (shiftf early nil))
                 (target (cond (pre (when (eq to :mid) (setq mid pre)) pre)
                               (t (case to (:out res) (:mid (setq mid (funcall new-var 'u8))) (t nil)))))
                 (input (step-input s))
                 (reads (step-reads s))
                 (fixed (sort (remove-duplicates (append (mapcar #'car ins) (getf c :outs) (mapcar #'car setup))) #'<))
                 (clobber (reduce #'logior (mapcar (lambda (x) (ash 1 x))
                                                   (append (loop for i in ins unless (assoc (car i) swap) collect (car i))
                                                           (mapcar #'car setup)))
                                  :initial-value 0))
                 (saved nil) (copies nil) (named nil))
            ;; a form that writes only flags, by which the next one selects (CMOVcc): the next one's tied
            ;; destination is copied in before this form (a register neither form reads but as that input)
            (when (and (null target) next (getf c :flags-out))
              (let ((ninput (step-input next))
                    (nreads (append (step-reads next) reads)))
                (when (and ninput (getf (funcall constraints (getf next :form)) :select)
                           (member (getf next :to) '(:out :mid)) (null (getf next :ins)) (null (getf next :setup))
                           (<= (length nreads) 3))
                  (setq early (if (eq (getf next :to) :out) res (funcall new-var 'u8)))
                  (funcall emit `(setq ,early (rec-dest-avoiding ,(if (eq (getf next :to) :out) want 255) ,ninput
                                                                 ,@(pad nreads 3) ,mask))))))
            ;; the destination, chosen before the form
            (cond ((or (null target) from pre))
                  (input (funcall emit `(setq ,target (rec-dest-avoiding ,w ,input ,@(pad reads 3) ,mask))))
                  ((and dest prev) (funcall emit `(setq ,target (rec-cc-dest ,w ,@(pad (subseq prev 0 (min 2 (length prev))) 2)))))
                  (dest (funcall emit `(setq ,target (rec-dest-avoiding ,w 255 ,@(pad reads 3) ,mask)))))
            ;; the fixed registers it writes, kept around it
            (dolist (x fixed)
              (let ((sv (funcall new-var 'u8))
                    (written (if (or (member x (getf c :outs)) (assoc x setup))
                                 1
                                 `(if (= ,(src (cdr (assoc x ins))) ,x) 0 1))))
                (funcall emit `(setq ,sv (rec-save-if ,x ,written ,@(pad regs 4))))
                (push (cons x sv) saved)))
            ;; an operand in a register written before the form reads it: out of it first
            (when (/= clobber 0)
              (dolist (o ops)
                (let ((b (assoc (first o) bind)))
                  (when (and b (not (eq (first o) dest)) (consp (cdr b)) (reg-src-p (cdr b)))
                    (let ((d (funcall new-var 'u8)) (v (src (cdr b))))
                      (funcall emit `(setq ,d (rec-copy-avoiding ,v ,clobber ,mask)))
                      (push (cons (first o) d) named)
                      (push (cons d v) copies))))))
            ;; the fixed registers' values
            (dolist (i ins)
              (let ((e (cdr (assoc (car i) swap))))
                (if e
                    (let ((ev (funcall new-var 'u8)))
                      (funcall emit `(setq ,ev (rec-place-swap ,(car i) ,(src (cdr i))
                                                               ,(or (cdr (assoc e named)) (src (cdr (assoc e bind)))))))
                      (push (cons e ev) named))
                    (funcall emit `(rec-mov ,(car i) ,(src (cdr i)))))))
            (dolist (u setup)
              (funcall emit (funcall call (cdr u) (mapcar (constantly (car u)) (x86f-operands (cdr u))))))
            ;; the form
            (flet ((vals (dr)
                     (mapcar (lambda (o)
                               (let ((b (assoc (first o) bind)))
                                 (cond ((or (eq (first o) dest) (member (cdr b) '(:out :mid))) dr)
                                       ((assoc (first o) named) (cdr (assoc (first o) named)))
                                       (b (src (cdr b)))
                                       (t 0))))
                             ops)))
              (if (and target (getf c :byte))
                  (funcall emit `(if (rec-byte-reg-p ,target)
                                     (progn ,(funcall call f (vals target)) ,(funcall call widen (list target target)))
                                     (progn (rec-save-reg 0) ,(funcall call f (vals 0)) ,(funcall call widen (list target 0))
                                            (rec-restore-reg 0))))
                  (funcall emit (funcall call f (vals (or target 0))))))
            (when from
              (if (consp from)
                  (let ((lo (first from)) (hi (second from)) (comb (getf s :combine)))
                    (funcall emit (funcall call (first comb) (list hi 32)))
                    (funcall emit (funcall call (second comb) (list lo hi)))
                    (funcall emit `(setq ,target (rec-dest-avoiding ,w 255 255 255 255 ,mask)))
                    (funcall emit `(rec-mov ,target ,lo)))
                  (progn
                    (funcall emit `(setq ,target (rec-dest-avoiding ,w 255 255 255 255 ,mask)))
                    (funcall emit `(rec-mov ,target ,from)))))
            (loop for (d . v) in copies do (funcall emit `(unless (= ,d ,v) (rec-temp-free ,d ,target))))
            (loop for (x . sv) in saved do (funcall emit `(rec-restore-if ,x ,sv)))
            (setq prev (and (null target) (remove-if-not #'symbolp reads)))))
        (when (and keep-mid mid) (funcall emit `(rec-pin ,mid)))
        (when (and mid (not keep-mid)) (funcall emit `(rec-temp-free ,mid ,res)))
        (loop for a in args for k in okinds
              when (and a (eq k :i64)) do (funcall emit `(rec-temp-free ,a ,res)))
        (if keep-mid (values res mid) res))))

  (defun shared-cc-info (p &optional shared-p-fn)
    "dispatch to the host's *REC-GEN-SHARED-CC-FN* hook when registered"
    (when *rec-gen-shared-cc-fn*
      (funcall *rec-gen-shared-cc-fn* p shared-p-fn)))

  (defun variant-flag-val-pairs (order share max-pairs)
    "dispatch to the host's *REC-GEN-FLAG-VALS-FN* hook when registered"
    (when (and *rec-gen-flag-vals-fn* (> max-pairs 0) (not (and share (getf (cdr share) :spill))))
      (funcall *rec-gen-flag-vals-fn* order share max-pairs)))

  (defun flag-val-headroom (writes order share)
    "number of extra :i64 scratch registers available for cross-write flag/value reuse in ORDER"
    (if (or (null *rec-gen-flag-vals-fn*) (and share (getf (cdr share) :spill)))
        0
        (let* ((main (remove-if #'then-write-p (remove-if (lambda (w) (member (caar w) '(:call :call-arg))) writes)))
               (has-gpr-write (and (> (length main) 1) (some (lambda (w) (eq (caar w) :gpr)) main)))
               (est-staged (if has-gpr-write
                               (count-if (lambda (w)
                                           (let ((plan (cdr w)))
                                             (and (not (then-write-p w)) (eq (plan-kind (car w) plan) :i64)
                                                  (consp plan) (eq (car plan) :leaf)
                                                  (consp (second plan)) (eq (car (second plan)) :reg))))
                                         order)
                               0))
               (base (+ (store-watch-temps writes (if share (getf (cdr share) :temps) (writes-temps writes)))
                        (if (find :field writes :key #'caar) 1 0)
                        est-staged)))
          (max 0 (- (rec-gen-nscratch) base)))))

  (defun mem-leaf-p (p)
    "a value of the pool a form reads from memory (POOL-OPERANDS)"
    (and (eq (car p) :leaf) (consp (second p)) (eq (car (second p)) :pool)))

  (defun kind-class (kind)
    "the class of scratch registers a value of KIND lives in: a :v256 value (isel's VEC-WIDE-PLAN) in a :v128
     one's, all of whose bits it takes; every other kind's own"
    (if (eq kind :v256) :v128 kind))

  (defun kind-slots (kind)
    "the 16-byte slots of the spill area a value of KIND takes"
    (if (eq kind :v256) 2 1))

  (defun spill-out-form (slot kind r)
    "the form that keeps register R, a value of KIND, in the spill area from SLOT on"
    (if (eq kind :v256) `(rec-wide-spill-out ,slot ,r) `(rec-spill-out ,slot ,(if (eq kind :v128) 1 0) ,r)))

  (defun spill-in-form (slot kind)
    "the form whose value is a temporary loaded with the value of KIND the spill area has from SLOT on"
    (if (eq kind :v256) `(rec-wide-spill-in ,slot) `(rec-spill-in ,slot ,(if (eq kind :v128) 1 0))))

  (defun wide-constant (x)
    "the 128-bit value both halves of the static :v256 leaf X hold (tile.lisp, LANE-PLAN-V128: (dpb V (byte 128
     128) V)), else nil"
    (and (consp x) (eq (car x) 'dpb) (equal (third x) '(byte 128 128)) (equal (second x) (fourth x)) (second x)))

  (defun pool-leaf-p (p kind)
    "a static leaf of a vector's kind: a value of the block's constant pool, loaded
     into a register or read where it lies (MEM-LEAF-P)"
    (and (eq (car p) :leaf) (eq (kind-class kind) :v128)
         (or (mem-leaf-p p) (not (and (consp (second p)) (keywordp (car (second p))))))))

  (defun pool-leaf-value (p)
    (if (mem-leaf-p p) (second (second p)) (second p)))

  (defun plan-status-words (p)
    "the control words that the plan's node P, a float flag tile, loads from the block's pool, one load each"
    (when (and (eq (car p) :op) (consp (second p)) (eq (car (second p)) :fpflags))
      (let ((tl (tile-of (second p))))
        (loop for key in '(:status-reset :status-after)
              when (and tl (getf tl key)) collect (list :fpflags-reset (getf tl key))))))

  (defun status-read-forms (tile r)
    "the emitter's forms that read the float flag tile TILE's status word into register R and, where the tile ran in a mode
     of its own (:status-after), put the control word back at once"
    `((rec-fp-status-read ,r (rec-state-off rec-scratch))
      ,@(and (getf tile :status-after)
             `((rec-fp-status-clear ,r (rec-state-off rec-scratch) ,(getf tile :status-after))))))




  (defvar *operand-order* nil
    "the order the emitter computes a form's operands in: nil, the tile's; :i64 or :v128, the one
     that needs the most scratch registers of that class less the one it holds after first, the
     tile's order between equals (Sethi and Ullman's order for trees), so the operands computed
     first hold their results the shortest time. WRITES-ORDER says which a variant takes")

  (defparameter *operand-orders* '(nil :i64 :v128)
    "the operand orders a variant's plans are tried in (*OPERAND-ORDER*), the
     tile's first: a variant that fits so is emitted as before")

  (defun weight-order (needs)
    "the indices of NEEDS ((n held) ...), heaviest first: N less HELD, largest first, stable"
    (mapcar #'car (stable-sort (loop for (n h) in needs for i from 0 collect (cons i (- n h))) #'> :key #'cdr)))

  (defun operand-order (p)
    "the indices of form P's operands in the order *OPERAND-ORDER* computes them"
    (if *operand-order*
        (if *operand-order-memo*
            (multiple-value-bind (hit found) (gethash p *operand-order-memo*)
              (if found hit
                  (setf (gethash p *operand-order-memo*)
                        (weight-order (loop for c in (cddddr p) for k in (fourth p)
                                            collect (multiple-value-list (plan-temps c k *operand-order*)))))))
            (weight-order (loop for c in (cddddr p) for k in (fourth p)
                                collect (multiple-value-list (plan-temps c k *operand-order*)))))
        (loop for i below (length (cddddr p)) collect i)))

  (defmacro with-operand-order ((order) &body body)
    "BODY with the operands computed in ORDER (*OPERAND-ORDER*), and isel's walks of the plans in it"
    `(let* ((*operand-order* ,order) (isel::*walk-order* (and *operand-order* #'operand-order)))
       ,@body))



  (defvar *plan-temps-memo* nil
    "per-class eq hash table list (i64 v128 k64) memoizing PLAN-TEMPS within a single *OPERAND-ORDER*")

  (defvar *operand-order-memo* nil
    "eq hash table memoizing OPERAND-ORDER within a single *OPERAND-ORDER*")

  (defun make-plan-temps-memo ()
    (list (make-hash-table :test 'eq) (make-hash-table :test 'eq) (make-hash-table :test 'eq)))

  (defun gen-join-parts (file)
    "-> (values low high gpr-p) when FILE is a :join view of two files of *PROVE-ISA*, else nil;
     GPR-P is true when LOW is the guest's :gpr file (e.g. R5900 gprq = gpr + gprhi)"
    (let ((j (and isel::*prove-isa* (symbolp file)
                  (find file (isel::join-views isel::*prove-isa*) :key #'first :test #'core::same-name-p))))
      (when j
        (values (second j) (third j)
                (eq (core::rf-role (core::regs-file isel::*prove-isa* (second j))) :gpr)))))

  (defun gen-join (file)
    "the file of the high part when FILE is a :join view of the guest (*PROVE-ISA*) whose low part is its GPR
     file (DEFREGS: the R5900's gprq, gpr below gprhi), its register n read and written as GPR n and that
     file's register n (vec.lisp, REC-VJOIN-IN and -OUT); nil for another file"
    (multiple-value-bind (lo hi gpr-p) (gen-join-parts file)
      (declare (ignore lo))
      (and gpr-p hi)))

  (defun plan-gprs (plan &optional (kind :i64) (class :i64))
    "the register fields a plan (a value of KIND) reads into CLASS (:i64 or :v128) registers"
    (let ((memo (make-hash-table :test 'eq)))
      (labels ((walk (p k)
                 (cond ((or (null p) (eq (car p) :call)) nil)
                       ((eq (car p) :leaf)
                        (let ((x (second p)))
                          (cond ((and (eq k class) (consp x) (eq (car x) :reg)) (list (second x)))
                                ;; a :join view's register whose low part is a GPR (GEN-JOIN): that GPR
                                ((and (eq class :i64) (consp x) (eq (car x) :rf) (cddr x) (gen-join (second x)))
                                 (list (third x))))))
                       (t (let ((hit (assoc k (gethash p memo))))
                            (if hit
                                (cdr hit)
                                (let ((v (if (eq (car p) :static)
                                             (remove-duplicates (append (walk (third p) k) (walk (fourth p) k)))
                                             (remove-duplicates
                                              (loop for c in (cddddr p) for ck in (fourth p) append (walk c ck))))))
                                  (push (cons k v) (gethash p memo))
                                  v)))))))
        (walk plan kind))))

  (defun word0-slot-leaf-p (x)
    "is X a narrow state slot held in VMX/SPU word 0 (bits 96..127): (ash (:slot S) 96)?"
    (and (consp x) (eq (car x) 'ash) (eql (third x) 96)
         (consp (second x)) (eq (car (second x)) :slot) (symbolp (second (second x)))))

  (defun word0-slot-write-p (target plan)
    "does writing PLAN to TARGET store a vector register's word 0 (:word) into a narrow state slot?"
    (and (consp target) (eq (car target) :slot) (symbolp (second target)) (integerp (third target))
         (<= (third target) 32)
         (consp plan) (eq (car plan) :op) (eq (second plan) :word) (consp (fifth plan))))

  (defun write-effective (w)
    "when W is a word-0 narrow slot write on a vector host, unwrap (:op :word ...) to its inner :v128 plan;
     otherwise return W unchanged. Returns (values effective-write kind)"
    (let ((target (car w)) (plan (cdr w)))
      (if (and (> +rec-nvscratch+ 0) (word0-slot-write-p target plan))
          (values (cons target (fifth plan)) :v128)
          (values w (plan-kind target plan)))))

  (defun plan-slots (plan &optional (kind :i64) (v128-p t))
    "the state slot names a plan (a value of KIND) reads at :v128 (V128-P true) or non-:v128 (V128-P nil)"
    (let ((memo (make-hash-table :test 'eq)))
      (labels ((walk (p k)
                 (cond ((or (null p) (eq (car p) :call)) nil)
                       ((eq (car p) :leaf)
                        (let ((x (second p)))
                          (cond ((and v128-p (eq k :v128) (word0-slot-leaf-p x))
                                 (list (second (second x))))
                                ((and (if v128-p (eq k :v128) (not (eq k :v128)))
                                      (consp x) (eq (car x) :slot) (symbolp (second x)))
                                 (list (second x))))))
                       (t (let ((hit (assoc k (gethash p memo))))
                            (if hit
                                (cdr hit)
                                (let ((v (if (eq (car p) :static)
                                             (remove-duplicates (append (walk (third p) k) (walk (fourth p) k)))
                                             (remove-duplicates
                                              (loop for c in (cddddr p) for ck in (fourth p) append (walk c ck))))))
                                  (push (cons k v) (gethash p memo))
                                  v)))))))
        (walk plan kind))))

  (defun plan-word0-slots (plan &optional (kind :i64))
    "the narrow state slot names a plan reads as word-0 vector leaves (ash (:slot S) 96)"
    (let ((memo (make-hash-table :test 'eq)))
      (labels ((walk (p k)
                 (cond ((or (null p) (eq (car p) :call)) nil)
                       ((eq (car p) :leaf)
                        (when (and (eq k :v128) (word0-slot-leaf-p (second p)))
                          (list (second (second (second p))))))
                       (t (let ((hit (assoc k (gethash p memo))))
                            (if hit
                                (cdr hit)
                                (let ((v (if (eq (car p) :static)
                                             (remove-duplicates (append (walk (third p) k) (walk (fourth p) k)))
                                             (remove-duplicates
                                              (loop for c in (cddddr p) for ck in (fourth p) append (walk c ck))))))
                                  (push (cons k v) (gethash p memo))
                                  v)))))))
        (walk plan kind))))

  (defun plan-vconst-leaves (plan &optional (kind :i64) (seen (make-hash-table :test 'eq)))
    "non-memory 128-bit constant leaf expressions in PLAN (walking each shared DAG node once)"
    (let ((out nil))
      (labels ((walk (p k)
                 (cond ((or (null p) (eq (car p) :call)) nil)
                       ((eq (car p) :leaf)
                        (when (and (eq k :v128) (pool-leaf-p p :v128) (not (mem-leaf-p p))
                                   (not (word0-slot-leaf-p (second p))))
                          (push (second p) out)))
                       ((member k (gethash p seen)) nil)
                       (t (push k (gethash p seen))
                          (if (eq (car p) :static)
                              (progn (walk (third p) k) (walk (fourth p) k))
                              (loop for c in (cddddr p) for ck in (fourth p) do (walk c ck)))))))
        (walk plan kind)
        (nreverse out))))

  (defun plan-vconst-counts (leaves)
    "group constant leaf expressions LEAVES into ((expr . count) ...) in first-seen order,
     normalising integer constants to 128 bits and clamping each count to 255"
    (let ((out nil))
      (dolist (x leaves)
        (let* ((k (if (integerp x) (wrap 128 x) x))
               (e (assoc k out :test #'equal)))
          (if e
              (when (< (cdr e) 255) (incf (cdr e)))
              (push (cons k 1) out))))
      (nreverse out)))

  (defun v128-state-slot-base (slot)
    "if SLOT (or a limb NAME-0 / NAME-1 of one) refers to a 128-bit state slot of *PROVE-ISA*,
     return that 128-bit slot's symbol, else nil"
    (when (and isel::*prove-isa* (symbolp slot))
      (let* ((slots (isel::guest-slots isel::*prove-isa*))
             (name (symbol-name slot))
             (direct (assoc name slots :key #'symbol-name :test #'string=)))
        (cond ((and direct (= (cdr direct) 128)) (car direct))
              (t (let ((dash (position #\- name :from-end t)))
                   (when (and dash (> dash 0) (< (1+ dash) (length name))
                              (every #'digit-char-p (subseq name (1+ dash))))
                     (let ((base (assoc (subseq name 0 dash) slots :key #'symbol-name :test #'string=)))
                       (when (and base (= (cdr base) 128)) (car base))))))))))

  (defun float-form-p (plan)
    "is form PLAN a scalar float form on general registers (XMM-NODE: genx86.lisp)?"
    (and (consp (second plan)) (member (car (second plan)) '(:xmm :fpflags)) t))

  (defun form-vec-temps (plan)
    "the vector scratch registers form PLAN, whose own result is in none, holds while it runs: an XMM register
     per float operand of a scalar float form on general registers, one when it has none; else the copies its
     operands need"
    (if (float-form-p plan)
        (+ (max 1 (count-if #'identity (getf (tile-of (second plan)) :widths)))
           (non-evex-vec-bounce-count plan))
        (non-evex-vec-bounce-count plan)))

  (defun smem-extra-temps (plan class)
    "extra :i64 scratch register held while a (:smem ...) form runs on x86-64 when
     the build narrows *PROVE-ISA*'s wide space (:guest-space-bits < DEFMEM :space),
     for rec-x86-space's address masking temporary"
    (if (and (eq class :i64)
             (consp (second plan)) (eq (car (second plan)) :smem)
             (eq (rec-host-key) :x86-64)
             (let ((m (and isel::*prove-isa* (core::find-mem isel::*prove-isa* nil))))
               (and m (null (getf m :slot)) (rec-wide-space-mask-bits (getf m :space)))))
        1 0))

  (defun plan-temps-1 (plan kind class memo)
    "-> the most scratch registers of CLASS PLAN (a value of KIND) holds at once,
     and how many its result holds (0 or 1), memoized in MEMO"
    (cond ((or (null plan) (eq (car plan) :call)) (values 0 0))
          ((eq (car plan) :leaf) (if (and (eq (kind-class kind) class) (not (mem-leaf-p plan))) (values 1 1) (values 0 0)))
          (t (let* ((mine (eq (kind-class kind) class)) (tab (case class
                                                               (:i64 (first memo))
                                                               (:v128 (second memo))
                                                               (t (third memo))))
                    (hit (assoc kind (gethash plan tab))))
               (if hit
                   (values (cadr hit) (cddr hit))
                   (multiple-value-bind (r1 r2)
                       (if (eq (car plan) :static)
                           (let ((a (plan-temps-1 (third plan) kind class memo))
                                 (b (plan-temps-1 (fourth plan) kind class memo)))
                             (values (max a b) (if mine 1 0)))
                           (let* ((need 0) (held 0)
                                  (needs (loop for c in (cddddr plan) for k in (fourth plan)
                                               collect (multiple-value-list (plan-temps-1 c k class memo))))
                                  ;; ordered by this class's counts when that is the order's, without counting again
                                  (order (cond ((null *operand-order*) (loop for i below (length needs) collect i))
                                               ((eq *operand-order* class) (weight-order needs))
                                               (t (operand-order plan)))))
                             (dolist (i order)
                               (destructuring-bind (n h) (nth i needs)
                                 (setq need (max need (+ held n)) held (+ held h))))
                             ;; a scalar float form on general registers (XMM-NODE): an XMM register per float
                             ;; operand (one when it has none), whose general registers are free after them; the
                             ;; result in one of those, or beside an operand that is no float
                             (if (float-form-p plan)
                                 (if (eq class :v128)
                                     (values (max need (+ held (form-vec-temps plan))) 0)
                                     (values (max need held
                                                  (+ 1 (loop for (n h) in needs
                                                             for w in (getf (tile-of (second plan)) :widths)
                                                             unless w sum h)))
                                             (if mine 1 0)))
                                 (let ((vbounce (if (eq class :v128) (non-evex-vec-bounce-count plan) 0))
                                       (smem-extra (smem-extra-temps plan class)))
                                   (cond ((not mine) (values (max need (+ held vbounce smem-extra)) 0))
                                         ;; a form with fixed registers (MUL's RAX and RDX, a shift's CL): its
                                         ;; result passes over them, an operand may be copied out (FIXED-TEMPS)
                                         ((fixed-temps (second plan)) (values (max need (+ held (fixed-temps (second plan)) smem-extra)) 1))
                                         ;; the form's scratch destination and the flag's register
                                         ((and (consp (second plan)) (member (car (second plan)) '(:cfout1 :ofout1)))
                                          (values (max need (+ held 2)) 1))
                                         ;; the result in an operand's register: SETcc's after
                                         ;; the compare read them (REC-CC-DEST), a two-address
                                         ;; form's in its destination operand's (REC-DEST). Each
                                         ;; operand counts one register, an alias too, so when
                                         ;; the operands are aliases the new temporary is one of
                                         ;; those counted
                                         ((or (and (consp (second plan)) (eq (car (second plan)) :cc) (= (length (fourth plan)) 2))
                                              (result-in-operand-p plan))
                                          (values (max need (+ held smem-extra) (1+ smem-extra)) 1))
                                         (t (values (max need (+ held 1 vbounce smem-extra)) 1)))))))
                     (push (cons kind (cons r1 r2)) (gethash plan tab))
                     (values r1 r2)))))))


  (defun plan-temps (plan kind &optional (class :i64))
    "-> the most scratch registers of CLASS (:i64 the general ones, :v128
     the XMM ones) PLAN (a value of KIND) holds at once, and how many its
     result holds (0 or 1). A form's operands are computed in the order
     *OPERAND-ORDER* gives, each holding its register until the form reads
     it (then rec-temp-free, rec-vtemp-free); the result is taken after them"
    (if *plan-temps-memo*
        (plan-temps-1 plan kind class *plan-temps-memo*)
        (let ((*plan-temps-memo* (make-plan-temps-memo)))
          (plan-temps-1 plan kind class *plan-temps-memo*))))


  (defun then-write-p (w) (member (caar w) '(:gpr-then :gpr-seq :word-then)))

  (defun then-fresh-p (w writes)
    "does W, a write committed after the others, read a register that another of WRITES both reads and writes?
     Its plan wants the new value (a VR4300 register's high half, the sign of its new low half) and the other's
     the old one: the same leaf in both, so W shares nothing with them"
    (and (then-write-p w)
         (let ((seen (make-hash-table :test 'eq)))
           (labels ((reads-p (tree place)
                      (and (consp tree)
                           (or (equal tree place)
                               (unless (gethash tree seen)
                                 (setf (gethash tree seen) t)
                                 (loop for x = tree then (cdr x) while (consp x) thereis (reads-p (car x) place)))))))
             (loop for (target) in writes
                   for place = (case (car target) (:gpr (list :reg (second target))) (:word target))
                   thereis (and place
                                (progn (clrhash seen) (reads-p (cdr w) place))
                                (progn (clrhash seen)
                                       (loop for v in writes
                                             thereis (and (not (then-write-p v)) (reads-p (cdr v) place))))))))
         t))

  (defun table-op-p (p &optional kind)
    (declare (ignore kind))
    (and (consp p) (eq (car p) :op) (consp (second p)) (eq (car (second p)) :table)))

  (defun plan-kind (target plan)
    "the kind of the value PLAN computes for TARGET: :effect for a store,
     :call for a defcall, :i64 for a (:call-arg ...), (:gpr-then n), (:gpr-seq n) or (:goal ...),
     the plan's own for a form, else by the target's width in the guest
     (isel's *prove-isa*, which GEN-EMITTER and FITS-ON bind): asked with no guest bound it is refused, for a
     128-bit place would be counted among the general registers"
    (cond ((eq (car target) :store) :effect)
          ((eq (car target) :call) :call)
          ((eq (car target) :call-arg) :i64)
          ((eq (car target) :vout) :v128)
          ((member (car target) '(:gpr-then :gpr-seq :word :word-then :goal)) :i64)
          ((and plan (eq (car plan) :op)) (third plan))
          ((and plan (eq (car plan) :static)) (plan-kind target (third plan)))
          (isel::*prove-isa* (isel::write-kind target))
          (t (error "the kind of the value for ~S: no guest ISA is bound (isel::*prove-isa*)" target))))

  (defun register-test-p (w)
    "is W, of a variant's writes, the test of one register, isel's (:trap R)?"
    (and (eq (caar w) :trap) (cdar w) t))

  (defun writes-tests-first (writes)
    "WRITES with the tests of single registers (REGISTER-TEST-P) before the others: one register holds what they find"
    (if (some #'register-test-p writes)
        (append (remove-if-not #'register-test-p writes) (remove-if #'register-test-p writes))
        writes))

  (defvar *rec-gen-vknown* nil
    "true while the emitters written are of a guest with tests of single registers (vec.lisp, REC-VKNOWN-P)")
  (defvar *rec-gen-raises* nil
    "true while they are of an instruction that writes the exceptions' register (core:lanes-known-behind)")

  (defun writes-keep-known-p (writes)
    "do WRITES, a variant's, leave what the block knows of its vector registers' lanes true but for those it writes whole?"
    (let ((slot (and isel::*prove-isa* (core:known-lanes-bit isel::*prove-isa*))))
      (every (lambda (w)
               (let ((target (car w)))
                 (case (car target)
                   (:gpr (eq (plan-kind target (cdr w)) :v128))
                   ((:slot :field) (not (core::same-name-p (second target) slot)))
                   ((:trap :store :keep :branch :goal) t)
                   (t nil))))
             writes)))

  (defun writes-temps (writes &optional (class :i64))
    "the most scratch registers of CLASS a variant's WRITES hold at once:
     each plan's result is held until the commits; a (:gpr-then ...)
     write's plan runs after them, and a (:word-then ...) write's result
     is free again once it is committed. Around a (:call ...), argument
     temps are freed at the call and a returned scalar holds 1 temp into
     post-call writes."
    (let* ((calls (remove-if-not (lambda (w) (eq (caar w) :call)) writes))
           (has-ret (some (lambda (w) (and (consp (cdr w)) (eq (cadr w) :call) (fourth (cdr w)))) calls))
           (has-cas (some (lambda (w) (core::atomic-mem-call-tag-p (second (car w)))) calls))
           (args (and calls (remove-if-not (lambda (w) (eq (caar w) :call-arg)) writes)))
           (rest (if calls (remove-if (lambda (w) (member (caar w) '(:call :call-arg))) writes) writes))
           (need 0) (held 0) (tested nil)
           (then (remove-if-not #'then-write-p rest))
           (main (writes-tests-first (remove-if #'then-write-p rest))))
      (when args
        (dolist (w args)
          (multiple-value-bind (n h) (plan-temps (cdr w) (plan-kind (car w) (cdr w)) class)
            (setq need (max need (+ held n)) held (+ held h))))
        (when (and has-cas (eq class :i64))
          (setq need (max need 6))
          (dolist (c calls)
            (let ((cp (cdr c)))
              (when (and (consp cp) (eq (second cp) :rmw-mem) (member (fifth cp) '(:smax :smin :umax :umin)))
                (multiple-value-bind (lp op-p np) (gen-rmw-cas-loop-plans (fifth cp) (fourth cp))
                  (setq need (max need (plan-temps lp :i64 :i64) (plan-temps op-p :i64 :i64) (plan-temps np :i64 :i64))))))))
        (setq held (if (and has-ret (eq class :i64)) 1 0)
              need (max need held)))
      (when (and calls (not args) has-ret (eq class :i64))
        (setq held 1 need (max need 1)))
      (dolist (w (append (remove :store main :key #'caar)
                         (remove-if-not (lambda (w) (eq (caar w) :store)) main)))
        (multiple-value-bind (ew kind) (write-effective w)
          (multiple-value-bind (n h) (plan-temps (cdr ew) kind class)
            (setq need (max need (+ held n)))
            ;; the tests of single registers go into one
            (unless (and (register-test-p w) (shiftf tested t)) (setq held (+ held h))))))
      ;; the others' results stay taken (a temporary is dead at the
      ;; instruction's end only)
      (dolist (w then need)
        (multiple-value-bind (n h) (plan-temps (cdr w) :i64 class)
          (setq need (max need (+ held n)))
          (unless (member (caar w) '(:word-then :gpr-seq)) (setq held (+ held h)))))))

  (defun plan-count (plan test)
    "how many nodes and leaves of PLAN satisfy TEST (a function of the node
     and the kind it is a value of)"
    (let ((memo (make-hash-table :test 'eq)))
      (labels ((walk (p kind)
                 (if (null p)
                     0
                     (let ((hit (assoc kind (gethash p memo))))
                       (if hit
                           (cdr hit)
                           (let ((v (cond ((member (car p) '(:leaf :call)) (if (funcall test p kind) 1 0))
                                          ((eq (car p) :static) (max (walk (third p) kind) (walk (fourth p) kind)))
                                          (t (+ (if (funcall test p kind) 1 0)
                                                (loop for c in (cddddr p) for k in (fourth p) sum (walk c k)))))))
                             (push (cons kind v) (gethash p memo))
                             v))))))
        (walk plan nil))))

  (defun space-store-p (p kind)
    (declare (ignore kind))
    (and (eq (car p) :op) (consp (second p)) (eq (car (second p)) :smem) (eq (third p) :effect)))

  (defun target-leaf (target)
    "the leaf that reads TARGET's own value"
    (case (car target)
      ((:gpr :gpr-then :gpr-seq) (list :reg (second target)))
      ((:word :word-then) (list :word (second target)))
      (:slot (list :slot (second target)))
      (:fpr (list :fpr (second target)))
      (:rf (list :rf (second target) (third target)))
      (t nil)))

  (defun writes-slot-reads (writes)
    "the state slots WRITES' plans read ((:slot name) anywhere in them), each once; a shared piece is walked once"
    (let ((out nil) (seen (make-hash-table :test 'eq)))
      (labels ((walk (x)
                 (cond ((or (atom x) (gethash x seen)))
                       ((and (eq (car x) :slot) (consp (cdr x)) (symbolp (second x)) (null (cddr x)))
                        (pushnew (second x) out))
                       (t (setf (gethash x seen) t) (walk (car x)) (walk (cdr x))))))
        (dolist (w writes) (walk (cdr w))))
      (nreverse out)))

  (defun static-const-eval (expr)
    "evaluate pure constant integer expression EXPR -> (values int t), or (values nil nil) if non-constant"
    (labels ((ev (e)
               (cond
                 ((integerp e) (values e t))
                 ((and (symbolp e) (not (keywordp e)) (not (member e '(nil t)))
                       (constantp e) (integerp (symbol-value e)))
                  (values (symbol-value e) t))
                 ((atom e) (values nil nil))
                 (t (let ((op (car e)) (args (cdr e)))
                      (case op
                        (wrap (when (= (length args) 2)
                                (multiple-value-bind (w ok1) (ev (first args))
                                  (multiple-value-bind (v ok2) (ev (second args))
                                    (when (and ok1 ok2 (>= w 0))
                                      (values (ldb (byte w 0) v) t))))))
                        (sext (when (= (length args) 2)
                                (multiple-value-bind (w ok1) (ev (first args))
                                  (multiple-value-bind (v ok2) (ev (second args))
                                    (when (and ok1 ok2 (> w 0))
                                      (let ((u (ldb (byte w 0) v)))
                                        (values (if (logbitp (1- w) u) (- u (ash 1 w)) u) t)))))))
                        (lognot (when (= (length args) 1)
                                  (multiple-value-bind (v ok) (ev (first args))
                                    (when ok (values (lognot v) t)))))
                        (logand (let ((acc -1))
                                  (dolist (a args (values acc t))
                                    (multiple-value-bind (v ok) (ev a)
                                      (unless ok (return (values nil nil)))
                                      (setq acc (logand acc v))))))
                        (logior (let ((acc 0))
                                  (dolist (a args (values acc t))
                                    (multiple-value-bind (v ok) (ev a)
                                      (unless ok (return (values nil nil)))
                                      (setq acc (logior acc v))))))
                        (logxor (let ((acc 0))
                                  (dolist (a args (values acc t))
                                    (multiple-value-bind (v ok) (ev a)
                                      (unless ok (return (values nil nil)))
                                      (setq acc (logxor acc v))))))
                        (ash (when (= (length args) 2)
                               (multiple-value-bind (v ok1) (ev (first args))
                                 (multiple-value-bind (s ok2) (ev (second args))
                                   (when (and ok1 ok2 (<= -128 s 128))
                                     (values (ash v s) t))))))
                        (+ (let ((acc 0))
                             (dolist (a args (values acc t))
                               (multiple-value-bind (v ok) (ev a)
                                 (unless ok (return (values nil nil)))
                                 (setq acc (+ acc v))))))
                        (- (cond ((= (length args) 1)
                                  (multiple-value-bind (v ok) (ev (first args))
                                    (when ok (values (- v) t))))
                                 ((>= (length args) 2)
                                  (multiple-value-bind (acc ok0) (ev (first args))
                                    (when ok0
                                      (dolist (a (rest args) (values acc t))
                                        (multiple-value-bind (v ok) (ev a)
                                          (unless ok (return (values nil nil)))
                                          (setq acc (- acc v)))))))))
                        (* (let ((acc 1))
                             (dolist (a args (values acc t))
                               (multiple-value-bind (v ok) (ev a)
                                 (unless ok (return (values nil nil)))
                                 (setq acc (* acc v))))))
                        (1- (when (= (length args) 1)
                              (multiple-value-bind (v ok) (ev (first args))
                                (when ok (values (1- v) t)))))
                        (1+ (when (= (length args) 1)
                              (multiple-value-bind (v ok) (ev (first args))
                                (when ok (values (1+ v) t)))))
                        (bit-at (when (= (length args) 2)
                                  (multiple-value-bind (v ok1) (ev (first args))
                                    (multiple-value-bind (b ok2) (ev (second args))
                                      (when (and ok1 ok2 (>= b 0))
                                        (values (if (logbitp b v) 1 0) t))))))
                        (bit-field (when (= (length args) 3)
                                     (multiple-value-bind (v ok1) (ev (first args))
                                       (multiple-value-bind (p ok2) (ev (second args))
                                         (multiple-value-bind (w ok3) (ev (third args))
                                           (when (and ok1 ok2 ok3 (>= p 0) (>= w 0))
                                             (values (ldb (byte w p) v) t)))))))
                        (t (values nil nil))))))))
      (ev expr)))

  (defun safe-tile-of (op)
    "host tile plist for OP, or nil for compound/non-tile ops"
    (cond ((or (null op) (eq op :when)) nil)
          ((and (consp op) (member (car op) '(:mem :smem :xmm :fpflags :call))) nil)
          ((fboundp 'tile-lookup) (tile-lookup op))
          (t (ignore-errors (tile-of op)))))

  (defun tile-subst-body (form okinds children &optional extra-alist)
    "substitute constant integers and static leaf expressions (plus EXTRA-ALIST ((idx . expr) ...))
     into FORM's tile body -> (values simp-body static-env)"
    (let ((tile (safe-tile-of form)))
      (when tile
        (let ((alist nil) (static-env nil))
          (loop for x in (getf tile :params) for k in okinds for c in children for idx from 0
                for ov = (assoc idx extra-alist)
                do (cond (ov (push (cons x (cdr ov)) alist))
                         ((static-leaf-expr-p c)
                          (multiple-value-bind (n ok) (static-const-eval (second c))
                            (cond
                              ((and ok (eq k :i64))
                               (push (cons x (ldb (byte 64 0) n)) alist))
                              ((and ok (consp k) (eq (car k) :imm)
                                    (let ((w (second k)) (ext (third k)))
                                      (if (eq ext :zext)
                                          (and (<= 0 n) (< n (ash 1 w)))
                                          (and (<= (- (ash 1 (1- w))) n) (< n (ash 1 (1- w)))))))
                               (push (cons x n) alist))
                              (t
                               (let ((s (gensym "ST")))
                                 (push (cons x s) alist)
                                 (push (cons s (second c)) static-env))))))
                         (t (push (cons x (gensym "A")) alist))))
          (values (isel::simp (sublis alist (getf tile :body))) static-env)))))

  (defun static-expr-resolve (e static-env)
    "if E is a constant integer, static-env placeholder, or WRAP/SEXT/LOGAND-mask thereof, return (values val is-int); else (values nil nil)"
    (cond ((integerp e) (values e t))
          ((and (symbolp e) (assoc e static-env))
           (values (cdr (assoc e static-env)) nil))
          ((and (consp e) (eq (car e) 'wrap) (= (length e) 3) (integerp (second e)))
           (multiple-value-bind (v is-int) (static-expr-resolve (third e) static-env)
             (when (or v is-int)
               (if is-int
                   (values (ldb (byte (second e) 0) v) t)
                   (values `(wrap ,(second e) ,v) nil)))))
          ((and (consp e) (eq (car e) 'sext) (= (length e) 3) (integerp (second e)) (> (second e) 0))
           (multiple-value-bind (v is-int) (static-expr-resolve (third e) static-env)
             (when (or v is-int)
               (if is-int
                   (let* ((w (second e)) (u (ldb (byte w 0) v)))
                     (values (if (logbitp (1- w) u) (- u (ash 1 w)) u) t))
                   (values `(sext ,(second e) ,v) nil)))))
          ((and (consp e) (eq (car e) 'logand) (= (length e) 3))
           (cond
             ((integerp (third e))
              (multiple-value-bind (v is-int) (static-expr-resolve (second e) static-env)
                (when (or v is-int)
                  (if is-int
                      (values (logand v (third e)) t)
                      (values `(logand ,v ,(third e)) nil)))))
             ((integerp (second e))
              (multiple-value-bind (v is-int) (static-expr-resolve (third e) static-env)
                (when (or v is-int)
                  (if is-int
                      (values (logand (second e) v) t)
                      (values `(logand ,v ,(second e)) nil)))))
             (t (values nil nil))))
          (t (values nil nil))))

  (defun simplify-lognot32-form (kf)
    "simplify 32-bit bitwise-NOT of static mask form KF: (wrap 32 (lognot X)) -> (wrap 32 X)"
    (let ((x kf))
      (loop while (and (consp x) (eq (car x) 'wrap) (= (length x) 3) (integerp (second x)) (>= (second x) 32))
            do (setq x (third x)))
      (if (and (consp x) (eq (car x) 'lognot) (= (length x) 2))
          (multiple-value-bind (n ok) (static-const-eval (second x))
            (if ok (ldb (byte 32 0) n) `(wrap 32 ,(second x))))
          `(wrap 32 (lognot ,kf)))))

  (defun combine-mask-forms (a b)
    "combine two compile-time 32-bit bitmask forms A and B by bitwise OR"
    (cond ((eql a 0) b)
          ((eql b 0) a)
          ((or (eql a #xFFFFFFFF) (eql b #xFFFFFFFF)) #xFFFFFFFF)
          ((and (integerp a) (integerp b)) (logand (logior a b) #xFFFFFFFF))
          ((equal a b) a)
          (t `(wrap 32 (logior ,a ,b)))))

  (defun expr-var-read-mask (expr var &optional static-env)
    "conservative 32-bit bitmask (integer or static u32 form) of bits of VAR that canonical EXPR may depend on"
    (labels ((strip-wrap32 (e)
               (if (and (consp e) (eq (car e) 'wrap) (= (length e) 3) (integerp (second e)) (>= (second e) 32))
                   (strip-wrap32 (third e))
                   e))
             (var-shift (e)
               "if E is VAR or (ash VAR -k) (up to >=32-bit wrap), return shift k >= 0; else nil"
               (let ((u (strip-wrap32 e)))
                 (cond ((eq u var) 0)
                       ((and (consp u) (eq (car u) 'ash) (= (length u) 3) (integerp (third u)) (<= (third u) 0))
                        (let ((s (var-shift (second u)))) (and s (+ s (- (third u))))))
                       (t nil))))
             (walk (e)
               (cond ((eq e var) #xFFFFFFFF)
                     ((atom e) 0)
                     ((eq (car e) 'quote) 0)
                     ((and (eq (car e) 'bit-at) (= (length e) 3))
                      (let ((sh (var-shift (second e))))
                        (if sh
                            (multiple-value-bind (pv is-int) (static-expr-resolve (third e) static-env)
                              (cond (is-int
                                     (let ((b (+ sh pv))) (if (<= 0 b 31) (ash 1 b) 0)))
                                    (pv
                                     (let ((bform (if (= sh 0) `(wrap 32 ,pv) `(wrap 32 (+ ,sh ,pv)))))
                                       `(let ((b ,bform))
                                          (declare (type u32 b))
                                          (if (< b 32) (wrap 32 (ash (the u32 1) b)) 0))))
                                    (t #xFFFFFFFF)))
                            (walk (second e)))))
                     ((and (eq (car e) 'bit-field) (= (length e) 4) (integerp (third e)) (integerp (fourth e)))
                      (let ((sh (var-shift (second e))))
                        (if sh
                            (let ((pos (+ sh (third e))) (w (fourth e)))
                              (if (and (<= 0 pos 31) (> w 0))
                                  (logand #xFFFFFFFF (ash (1- (ash 1 (min w 32))) pos))
                                  0))
                            (walk (second e)))))
                     ((and (eq (car e) 'ldb) (= (length e) 3)
                           (consp (second e)) (eq (caadr e) 'byte)
                           (integerp (second (second e))) (integerp (third (second e))))
                      (let ((sh (var-shift (third e))) (w (second (second e))) (pos0 (third (second e))))
                        (if sh
                            (let ((pos (+ sh pos0)))
                              (if (and (<= 0 pos 31) (> w 0))
                                  (logand #xFFFFFFFF (ash (1- (ash 1 (min w 32))) pos))
                                  0))
                            (walk (third e)))))
                     ((and (eq (car e) 'logand) (= (length e) 3))
                      (let* ((a (second e)) (b (third e))
                             (sa (var-shift a)) (sb (var-shift b)))
                        (multiple-value-bind (bv b-int) (and sa (static-expr-resolve b static-env))
                          (if (and sa (or b-int bv))
                              (cond
                                (b-int (logand #xFFFFFFFF (ash (logand bv #xFFFFFFFF) sa)))
                                ((= sa 0) `(wrap 32 ,bv))
                                (t `(wrap 32 (ash (wrap 32 ,bv) ,sa))))
                              (multiple-value-bind (av a-int) (and sb (static-expr-resolve a static-env))
                                (if (and sb (or a-int av))
                                    (cond
                                      (a-int (logand #xFFFFFFFF (ash (logand av #xFFFFFFFF) sb)))
                                      ((= sb 0) `(wrap 32 ,av))
                                      (t `(wrap 32 (ash (wrap 32 ,av) ,sb))))
                                    (combine-mask-forms (walk a) (walk b))))))))
                     ((member (car e) '(wrap sext))
                      (if (and (= (length e) 3) (integerp (second e)))
                          (let ((sh (var-shift (third e))) (w (second e)))
                            (if (and sh (<= 0 w 32) (eq (car e) 'wrap))
                                (logand #xFFFFFFFF (ash (1- (ash 1 w)) sh))
                                (walk (third e))))
                          (reduce #'combine-mask-forms (cdr e) :key #'walk :initial-value 0)))
                     ((member (car e) '(if b2i = /= - + logior logxor lognot))
                      (reduce #'combine-mask-forms (cdr e) :key #'walk :initial-value 0))
                     (t (if (isel::mentions-p e (list var)) #xFFFFFFFF 0)))))
      (walk expr)))

  (defun plan-slot-shift (p slot)
    "if scalar plan P computes SLOT >> k (k >= 0) with no other dependence, return k; else nil"
    (cond ((and (consp p) (eq (car p) :leaf) (consp (second p)) (eq (car (second p)) :slot) (eq (second (second p)) slot))
           0)
          ((and (consp p) (eq (car p) :op) (eq (third p) :i64))
           (let* ((okinds (fourth p)) (children (cddddr p))
                  (var (gensym "S")) (hit nil) (sh0 nil) (multi nil))
             (loop for c in children for k in okinds for idx from 0
                   when (eq k :i64)
                     do (let ((s (plan-slot-shift c slot)))
                          (when s
                            (if hit (setq multi t) (setq hit idx sh0 s)))))
             (when (and hit (not multi))
               (let ((body (tile-subst-body (second p) okinds children (list (cons hit var)))))
                 (when body
                   (multiple-value-bind (u w) (tile-unwrap-expr body 64)
                     (when (>= w 32)
                       (cond ((eq u var) sh0)
                             ((and (consp u) (eq (car u) 'ash) (= (length u) 3) (integerp (third u)) (<= (third u) 0))
                              (multiple-value-bind (u2 w2) (tile-unwrap-expr (second u) 64)
                                (when (and (eq u2 var) (>= w2 32))
                                  (+ sh0 (- (third u))))))
                             (t nil)))))))))
          (t nil)))

  (defun plan-slot-read-mask (plan slot)
    "compile-time bitmask form (integer or static u32 form) of bits of SLOT read by PLAN"
    (let ((memo (make-hash-table :test 'eq))
          (shift-memo (make-hash-table :test 'eq)))
      (labels ((get-shift (p)
                 (multiple-value-bind (v hit) (gethash p shift-memo)
                   (if hit v (setf (gethash p shift-memo) (plan-slot-shift p slot)))))
               (walk (p)
                 (cond ((or (null p) (atom p)) 0)
                       (t (multiple-value-bind (v hit) (gethash p memo)
                            (when hit (return-from walk v)))
                          (let ((res
                                  (case (car p)
                                    (:leaf
                                     (if (and (consp (second p)) (eq (car (second p)) :slot) (eq (second (second p)) slot))
                                         #xFFFFFFFF 0))
                                    (:static
                                     (let ((a (walk (third p))) (b (walk (fourth p))))
                                       (if (equal a b) a `(if ,(second p) ,a ,b))))
                                    (:op
                                     (let* ((okinds (fourth p)) (children (cddddr p))
                                            (var (gensym "S")) (extra nil) (rest-kids nil))
                                       (loop for c in children for k in okinds for idx from 0
                                             for sh = (and (eq k :i64) (get-shift c))
                                             do (if sh
                                                    (push (cons idx (if (= sh 0) var `(ash ,var ,(- sh)))) extra)
                                                    (push c rest-kids)))
                                       (let ((m (if extra
                                                    (multiple-value-bind (body senv)
                                                        (tile-subst-body (second p) okinds children extra)
                                                      (if body (expr-var-read-mask body var senv) #xFFFFFFFF))
                                                    0)))
                                         (dolist (c rest-kids m)
                                           (setq m (combine-mask-forms m (walk c)))))))
                                    (t 0))))
                            (setf (gethash p memo) res))))))
        (walk plan))))

  (defun writes-slot-read-mask (writes slot)
    "compile-time bitmask form (integer or static IF/LOGIOR over fields) of bits of SLOT read by WRITES"
    (let ((acc 0))
      (dolist (w writes acc)
        (setq acc (combine-mask-forms acc (plan-slot-read-mask (cdr w) slot))))))

  (defun plan-same (plan target)
    "a static test under which PLAN's value is TARGET's own (t: always), or nil"
    (cond ((null plan) nil)
          ((and (eq (car plan) :leaf) (target-leaf target) (equal (second plan) (target-leaf target))) t)
          ((eq (car plan) :static)
           (let ((a (plan-same (third plan) target)) (b (plan-same (fourth plan) target)) (c (second plan)))
             (cond ((and (eq a t) (eq b t)) t)
                   ((and (null a) (null b)) nil)
                   ((null a) (if (eq b t) `(not ,c) `(and (not ,c) ,b)))
                   ((null b) (if (eq a t) c `(and ,c ,a)))
                   (t `(if ,c ,a ,b)))))
          (t nil)))

  (defun static-leaf-expr-p (p)
    "is P a (:leaf expr) whose EXPR is a compile-time/decode-time static expression (not a guest register,
     slot, register file, pool constant, or call result)?"
    (and (consp p) (eq (car p) :leaf)
         (not (and (consp (second p)) (keywordp (car (second p)))))))

  (defun plan-select-targets (p)
    "when plan P (containing no :static nodes) always evaluates to one or two statically known expressions
     (a static leaf, or a :cc/:fcc conditional select whose selected operands are static), return a list of
     those 1 or 2 expressions; else nil"
    (cond ((static-leaf-expr-p p) (list (second p)))
          ((and (consp p) (eq (car p) :op) (consp (second p)) (member (car (second p)) '(:cc :fcc))
                (>= (length (cddddr p)) 3))
           (let* ((okinds (fourth p)) (ops (cddddr p)) (n (length ops)))
             (when (and (= n (length okinds))
                        (eq (nth (- n 2) okinds) :i64)
                        (eq (nth (1- n) okinds) :i64))
               (let ((a (plan-select-targets (nth (- n 2) ops)))
                     (b (plan-select-targets (nth (1- n) ops))))
                 (when (and a b)
                   (let ((both (remove-duplicates (append a b) :test #'equal)))
                     (when (<= (length both) 2) both)))))))
          (t nil)))

  (defun plan-static-targets (p)
    "collect any statically known target expression(s) from an NPC write plan P (including
     single-static-arm :cc/:fcc selects and :i32/:i64 arms)"
    (cond ((static-leaf-expr-p p) (list (second p)))
          ((and (consp p) (eq (car p) :op) (consp (second p)) (member (car (second p)) '(:cc :fcc))
                (>= (length (cddddr p)) 3))
           (let* ((okinds (fourth p)) (ops (cddddr p)) (n (length ops)))
             (when (and (= n (length okinds))
                        (member (nth (- n 2) okinds) '(:i32 :i64))
                        (member (nth (1- n) okinds) '(:i32 :i64)))
               (remove-duplicates
                (append (plan-static-targets (nth (- n 2) ops))
                        (plan-static-targets (nth (1- n) ops)))
                :test #'equal))))
          (t nil)))

  (defun plan-self-loop-form (p)
    "count-pass form setting +REC-FEAT-SELF-LOOP+ when an NPC write plan P has a statically known
     target equal to *REC-BLK-START-PC*, or nil when P's target is dynamic"
    (cond ((null p) nil)
          ((eq (car p) :static)
           (let ((a (plan-self-loop-form (third p))) (b (plan-self-loop-form (fourth p))))
             (when (or a b) `(if ,(second p) ,a ,b))))
          (t (let ((ts (plan-static-targets p)))
               (when ts
                 `(when (or ,@(mapcar (lambda (x) `(= (wrap 64 ,x) *rec-blk-start-pc*)) ts))
                    (rec-note-feat +rec-feat-self-loop+)))))))

  (defun plan-has-load-p (plan)
    "does PLAN contain a guest memory load (:mem/:smem non-:effect op or host load tile)?"
    (let ((seen (make-hash-table :test 'eq)))
      (labels ((has-read-p (x)
                 (cond ((atom x) (eq x 'mem-read))
                       (t (or (has-read-p (car x)) (has-read-p (cdr x))))))
               (walk (p)
                 (cond ((or (null p) (not (consp p)) (gethash p seen)) nil)
                       (t (setf (gethash p seen) t)
                          (cond ((eq (car p) :leaf) nil)
                                ((eq (car p) :call) nil)
                                ((eq (car p) :static) (or (walk (third p)) (walk (fourth p))))
                                ((and (eq (car p) :op) (not (eq (third p) :effect))
                                      (or (and (consp (second p))
                                               (member (car (second p)) '(:mem :smem)))
                                          (and (fboundp 'tile-of)
                                               (let ((tl (tile-of (second p))))
                                                 (and tl (has-read-p (getf tl :body)))))))
                                 t)
                                (t (some #'walk (cddddr p))))))))
        (walk plan))))

  (defun variant-touches-memory-p (v)
    "may the code of variant V read or write guest memory? All that is not known to stay in registers, state and pool may"
    (some (lambda (w)
            (or (not (member (caar w) '(:gpr :gpr-then :gpr-seq :rf :reg :slot :field :keep :trap)))
                (plan-has-load-p (cdr w))
                (> (plan-count (cdr w) (lambda (p kind)
                                         (declare (ignore kind))
                                         (and (eq (car p) :op)
                                              (or (eq (third p) :effect)
                                                  (and (consp (second p)) (member (car (second p)) '(:mem :smem)))))))
                   0)))
          (third v)))

  (defun plan-has-cond-p (plan)
    "does PLAN compute a conditional choice (:cc, :fcc, or :static)?"
    (let ((seen (make-hash-table :test 'eq)))
      (labels ((walk (p)
                 (cond ((or (null p) (not (consp p)) (gethash p seen)) nil)
                       (t (setf (gethash p seen) t)
                          (cond ((eq (car p) :leaf) nil)
                                ((eq (car p) :call) nil)
                                ((eq (car p) :static) t)
                                ((and (eq (car p) :op) (consp (second p))
                                      (member (car (second p)) '(:cc :fcc)))
                                 t)
                                (t (some #'walk (cddddr p))))))))
        (walk plan))))

  (defun expr-uses-pc-p (x)
    "does build-time leaf expression X reference isel::pc or *REC-INSN-PC*?"
    (cond ((or (eq x 'isel::pc) (eq x '*rec-insn-pc*)) t)
          ((consp x) (or (expr-uses-pc-p (car x)) (expr-uses-pc-p (cdr x))))
          (t nil)))

  (defun plan-uses-pc-p (plan)
    "does PLAN contain a static leaf referencing isel::pc or *REC-INSN-PC*?"
    (let ((seen (make-hash-table :test 'eq)))
      (labels ((walk (p)
                 (cond ((or (null p) (not (consp p)) (gethash p seen)) nil)
                       (t (setf (gethash p seen) t)
                          (cond ((eq (car p) :leaf) (expr-uses-pc-p (second p)))
                                ((eq (car p) :call) nil)
                                ((eq (car p) :static) (or (walk (third p)) (walk (fourth p))))
                                (t (some #'walk (cddddr p))))))))
        (walk plan))))

  (defun flag-slot-p (slot)
    "is SLOT declared as a :flags register file on *PROVE-ISA*?"
    (when (and isel::*prove-isa* (symbolp slot))
      (let* ((st (core:isa-state (core:find-isa isel::*prove-isa*)))
             (rfs (and st (core:find-regs st nil)))
             (sn (symbol-name slot)))
        (some (lambda (rf)
                (and (eq (core::rf-role rf) :flags)
                     (or (and (core::rf-name rf) (string= (symbol-name (core::rf-name rf)) sn))
                         (and (core::rf-slot rf) (string= (symbol-name (core::rf-slot rf)) sn)))))
              rfs))))

  (defun pc-slot-name-p (sym)
    (and (symbolp sym) (member (symbol-name sym) '("NPC" "NNPC" "PC") :test #'string=)))

  (defvar *rec-gen-cur-insn* nil
    "current DEFINSN being lowered by GEN-EMITTER, for host-independent raw NPC write inspection")

  (defun raw-static-expr-p (expr fnames pc-form)
    "T when EXPR depends only on integer literals, FNAMES, PC-FORM, and pure arithmetic."
    (cond
      ((integerp expr) t)
      ((equal expr pc-form) t)
      ((symbolp expr) (and (member expr fnames :test #'eq) t))
      ((consp expr)
       (and (symbolp (car expr))
            (member (symbol-name (car expr))
                    '("+" "-" "*" "ASH" "LOGAND" "LOGIOR" "LOGXOR" "LOGNOT"
                      "SEXT" "ZEXT" "WRAP" "LDB" "BYTE" "BIT-FIELD" "BIT-AT")
                    :test #'string=)
            (every (lambda (a) (raw-static-expr-p a fnames pc-form)) (cdr expr))))
      (t nil)))

  (defun raw-subst-pc (expr pc-form)
    (cond ((equal expr pc-form) 'isel::pc)
          ((consp expr) (cons (raw-subst-pc (car expr) pc-form) (raw-subst-pc (cdr expr) pc-form)))
          (t expr)))

  (defun raw-npc-info (insn)
    "Inspect pre-lowered DEFINSN writes for NPC/NNPC (recursing into nested IFs) -> (values cond-p static-targets).
     Host-independent fallback for hosts without 3+-operand :cc select tiles."
    (when (and insn isel::*prove-isa*)
      (let* ((ctrl (core:find-control isel::*prove-isa* nil))
             (pc-form (getf ctrl :pc))
             (npc-form (getf ctrl :npc))
             (nnpc-form (getf ctrl :nnpc))
             (fnames (mapcar #'first (insn-fields insn)))
             (isel::*pure-fns* (isel::guest-readers isel::*prove-isa*))
             (isel::*field-widths* (isel::guest-field-widths isel::*prove-isa* insn))
             (isel::*static-split-depth* 16)
             (raw (ignore-errors (isel::guest-writes insn nil)))
             (npc (or (and npc-form (find (list :place npc-form) raw :key #'car :test #'equal))
                      (and nnpc-form (find (list :place nnpc-form) raw :key #'car :test #'equal)))))
        (when npc
          (let ((cond-p nil) (ts nil))
            (labels ((walk (e)
                       (cond
                         ((and (consp e) (eq (car e) 'if) (= (length e) 4))
                          (setq cond-p t)
                          (walk (third e))
                          (walk (fourth e)))
                         ((raw-static-expr-p e fnames pc-form)
                          (pushnew (raw-subst-pc e pc-form) ts :test #'equal)))))
              (walk (cdr npc)))
            (values cond-p (nreverse ts)))))))

  (defun writes-block-feats (writes)
    "build-time semantic feature bitmask derived from normalized DEFINSN WRITES (zero guest ISA names)"
    (let ((bits 0))
      (dolist (w writes bits)
        (let ((target (car w)) (plan (cdr w)))
          (when (plan-has-load-p plan)
            (setq bits (logior bits +rec-feat-load+)))
          (case (car target)
            ((:store :sstore) (setq bits (logior bits +rec-feat-store+)))
            (:call (when (core::atomic-mem-call-tag-p (second target))
                     (setq bits (logior bits +rec-feat-load+ +rec-feat-store+))))
            (:field (setq bits (logior bits +rec-feat-flag-write+)))
            (:goal  (when (pc-slot-name-p (second target))
                      (setq bits (logior bits +rec-feat-cond-br+))))
            (:slot
             (cond ((pc-slot-name-p (second target))
                    (when (or (plan-has-cond-p plan)
                              (= (length (plan-select-targets plan)) 2)
                              (nth-value 0 (raw-npc-info *rec-gen-cur-insn*)))
                      (setq bits (logior bits +rec-feat-cond-br+))))
                   ((or (flag-slot-p (second target)) (member (second target) *rec-note-slots*))
                    (setq bits (logior bits +rec-feat-flag-write+)))))
            (:gpr
             (when (and (eq (plan-kind target plan) :i64)
                        (null (plan-gprs plan :i64 :i64))
                        (not (plan-has-load-p plan))
                        (plan-uses-pc-p plan))
               (setq bits (logior bits +rec-feat-pc-const+)))))))))

  (defun plan-npc-note-form (p)
    "emit-time form recording statically known exit target(s) for an NPC write plan P (splitting :static
     choices), or nil when P's target is dynamic"
    (cond ((null p) nil)
          ((eq (car p) :static)
           (let ((a (plan-npc-note-form (third p))) (b (plan-npc-note-form (fourth p))))
             (when (or a b) `(if ,(second p) ,a ,b))))
          (t (let ((ts (plan-select-targets p)))
               (case (length ts)
                 (1 `(rec-note-exit-1 (wrap 64 ,(first ts))))
                 (2 `(rec-note-exit-2 (wrap 64 ,(first ts)) (wrap 64 ,(second ts))))
                 (t nil))))))

  (defconstant +rec-ret-pc-max-step+ 16
    "maximum byte step k in (+ pc k) for a DEFINSN call return address")

  (defun isa-family-name (isa)
    "Derive the ISA family name from ISA's package (e.g. ISA.PPC -> \"PPC\", ISA.MIPS -> \"MIPS\")."
    (let* ((pkg (and (symbolp isa) (symbol-package isa)))
           (pname (and pkg (package-name pkg)))
           (dot (and pname (position #\. pname :from-end t))))
      (and dot (< (1+ dot) (length pname)) (subseq pname (1+ dot)))))

  (defun isa-abi-link-info (isa)
    "Derive (values link-gpr-num link-slot-name) from DEFABI :link for ISA (zero guest ISA names)."
    (let ((isa-name (symbol-name isa))
          (fam-name (isa-family-name isa)))
      (flet ((find-for (target)
               (when target
                 (dolist (entry core::*abis* nil)
                   (let* ((abi-name (car entry))
                          (pl (cdr entry))
                          (a-isa (getf pl :isa))
                          (link (getf pl :link)))
                     (when (and a-isa (string-equal (symbol-name a-isa) target)
                                link (not (eq link :stack)))
                       (cond
                         ((stringp link)
                          (let ((n (ignore-errors (core:abi-reg-number abi-name link))))
                            (when (integerp n) (return (cons n nil)))))
                         ((keywordp link)
                          (return (cons nil (symbol-name link)))))))))))
        (let ((hit (or (find-for isa-name) (find-for fam-name))))
          (if hit (values (car hit) (cdr hit)) (values nil nil))))))

  (defun raw-strip-wrap-align (expr)
    "Strip outer WRAP / LOGAND-alignment wrappers from a DEFINSN expression."
    (loop
      (cond
        ((and (consp expr) (symbolp (car expr))
              (string= (symbol-name (car expr)) "WRAP") (= (length expr) 3))
         (setq expr (third expr)))
        ((and (consp expr) (symbolp (car expr))
              (string= (symbol-name (car expr)) "LOGAND") (= (length expr) 3)
              (integerp (third expr)))
         (setq expr (second expr)))
        (t (return expr)))))

  (defun raw-ret-pc-step (expr pc-form)
    "If EXPR is (+ PC-FORM k) for a small positive constant k (1..+REC-RET-PC-MAX-STEP+), return k; else nil."
    (let ((e (raw-strip-wrap-align expr)))
      (when (and (consp e) (symbolp (car e)) (string= (symbol-name (car e)) "+") (= (length e) 3))
        (cond
          ((and (equal (second e) pc-form) (integerp (third e))
                (<= 1 (third e) +rec-ret-pc-max-step+))
           (third e))
          ((and (equal (third e) pc-form) (integerp (second e))
                (<= 1 (second e) +rec-ret-pc-max-step+))
           (second e))
          (t nil)))))

  (defun raw-slot-name-matches-p (expr link-slot)
    "T when EXPR references a state slot or RF named LINK-SLOT (case-insensitive)."
    (and link-slot
         (consp expr)
         (or (and (eq (car expr) :rf) (symbolp (second expr))
                  (string-equal (symbol-name (second expr)) link-slot))
             (and (symbolp (car expr))
                  (let* ((sn (symbol-name (car expr)))
                         (dash (position #\- sn :from-end t)))
                    (and dash (string-equal (subseq sn (1+ dash)) link-slot)))))))

  (defun raw-expr-reads-link-cond (expr link-gpr link-slot)
    "Inspect dynamic NPC RHS EXPR for reading the ABI link register: returns :always, a field guard form, or nil."
    (let ((e (raw-strip-wrap-align expr)))
      (cond
        ((and (consp e) (eq (car e) 'if) (= (length e) 4) (eql (third e) 0))
         (raw-expr-reads-link-cond (fourth e) link-gpr link-slot))
        ((and link-gpr (consp e) (eq (car e) :reg))
         (let ((r (second e)))
           (cond ((eql r link-gpr) :always)
                 ((symbolp r) `(= ,r ,link-gpr))
                 (t nil))))
        ((raw-slot-name-matches-p e link-slot) :always)
        (t nil))))

  (defun insn-exit-kind-forms (insn npc-plan &optional delay-p)
    "Derive emit-time (rec-note-exit-call ...) / (rec-note-exit-kind ...) forms purely from DEFINSN + DEFABI."
    (when (and insn isel::*prove-isa*)
      (let* ((ctrl (core:find-control isel::*prove-isa* nil))
             (pc-form (getf ctrl :pc))
             (npc-form (getf ctrl :npc))
             (nnpc-form (getf ctrl :nnpc))
             (isel::*pure-fns* (isel::guest-readers isel::*prove-isa*))
             (isel::*field-widths* (isel::guest-field-widths isel::*prove-isa* insn))
             (isel::*static-split-depth* +rec-ret-pc-max-step+)
             (raw (ignore-errors (isel::guest-writes insn nil)))
             (npc-raw (or (and delay-p nnpc-form (find (list :place nnpc-form) raw :key #'car :test #'equal))
                          (and npc-form (find (list :place npc-form) raw :key #'car :test #'equal))
                          (and nnpc-form (find (list :place nnpc-form) raw :key #'car :test #'equal))))
             (note-call (if delay-p 'rec-note-delay-exit-call 'rec-note-exit-call))
             (note-kind (if delay-p 'rec-note-delay-exit-kind 'rec-note-exit-kind))
             (call-cond nil)
             (forms nil))
        (when (and raw npc-raw)
          (multiple-value-bind (link-gpr link-slot) (isa-abi-link-info isel::*prove-isa*)
            ;; 1. Detect :call (writes (+ pc k) to DEFABI :link register)
            (when (or link-gpr link-slot)
              (dolist (w raw)
                (let* ((lhs (car w)) (rhs (cdr w))
                       (dst-cond
                         (cond
                           ((and link-gpr (consp lhs) (eq (car lhs) :reg) (eql (second lhs) link-gpr)) :always)
                           ((and link-gpr (consp lhs) (eq (car lhs) :reg) (symbolp (second lhs))) `(= ,(second lhs) ,link-gpr))
                           ((and link-slot (consp lhs) (eq (car lhs) :place)
                                 (raw-slot-name-matches-p (second lhs) link-slot)) :always)
                           (t nil))))
                  (when dst-cond
                    (let ((k (raw-ret-pc-step rhs pc-form)))
                      (when k
                        (setq call-cond dst-cond)
                        (let ((call-form `(,note-call (wrap 64 (+ isel::pc ,k)))))
                          (push (if (eq dst-cond :always) call-form `(when ,dst-cond ,call-form)) forms)
                          (return))))))))
            ;; 2. Detect :return vs :indirect-branch on dynamic NPC/NNPC writes (never :return on a :call like BLR X30)
            (when (null (plan-npc-note-form npc-plan))
              (let ((ret-cond (if (eq call-cond :always)
                                  nil
                                  (raw-expr-reads-link-cond (cdr npc-raw) link-gpr link-slot))))
                (cond
                  ((and (eq ret-cond :always) (null call-cond))
                   (push `(,note-kind +rec-exit-return+) forms))
                  ((and (eq ret-cond :always) call-cond)
                   (push `(if ,call-cond
                              (,note-kind +rec-exit-indirect+)
                              (,note-kind +rec-exit-return+))
                         forms))
                  ((and ret-cond call-cond)
                   (push `(if (and (not ,call-cond) ,ret-cond)
                              (,note-kind +rec-exit-return+)
                              (,note-kind +rec-exit-indirect+))
                         forms))
                  (ret-cond
                   (push `(if ,ret-cond
                              (,note-kind +rec-exit-return+)
                              (,note-kind +rec-exit-indirect+))
                         forms))
                  (t
                   (push `(,note-kind +rec-exit-indirect+) forms)))))))
        (nreverse forms))))

  (defvar *shared-temps-trace* nil
    "nil, or a cons whose car SHARED-TEMPS pushes, for each node it walks, the most registers held while
     the node is computed: the live counts whose largest is the peak (spillsat.lisp reads them)")
  (defvar *shared-temps-ids* nil
    "optional precomputed PLAN-ID-TABLE for SHARED-TEMPS across repeated traces of one write list")

  (defun plan-kkey (kind id)
    "compact integer key for (KIND . PLAN-ID) to avoid consing and EQUAL hashing"
    (logior (ash id 2) (case (kind-class kind) (:i64 0) (:v128 1) (:k64 2) (t 3))))

  (defun make-kind-of (kinds)
    "O(1) target -> kind lookup function backed by an EQUAL hash table"
    (let ((h (make-hash-table :test 'equal)))
      (dolist (e kinds) (unless (nth-value 1 (gethash (car e) h)) (setf (gethash (car e) h) (cdr e))))
      (lambda (target) (gethash target h))))

  (defun shared-temps (writes kinds uses class)
    "the most scratch registers of CLASS the emitter holds at once for
     WRITES' plans when each subplan of USES ((key . occurrences) ...) that
     occurs twice is computed once: its register is held from its first
     occurrence to its last one's reader, to the instruction's end when it
     is a write's result. A form's operands hold theirs until it has its
     result (a new register: the copy of a held operand, at worst), a carry
     or flag node one more beside it, and every write's result until the
     commits"
    (let* ((live 0) (peak 0) (frames nil) (most 0)
           (ids (or *shared-temps-ids* (isel::plan-id-table (mapcar #'cdr writes))))
           (isel::*walk-shared-ids* ids)
           (kind-of (make-kind-of kinds))
           (left (make-hash-table :test 'eql))
           (shared (make-hash-table :test 'eql))
           (kept (make-hash-table :test 'eql)))
      (flet ((kkey (k p) (plan-kkey k (gethash p ids))))
        (dolist (e uses)
          (let ((kk (kkey (caar e) (cdar e))))
            (setf (gethash kk left) (cdr e))
            (when (> (cdr e) 1) (setf (gethash kk shared) t))))
        (dolist (w writes)
          (setf (gethash (kkey (funcall kind-of (car w)) (cdr w)) kept) t))
        (labels ((take (n) (incf live n) (setq peak (max peak live) most (max most live)))
                 (last-p (kk)
                   "count an occurrence of KK -> is it the last (its reader frees the register)?"
                   (let ((rem (1- (gethash kk left 0))))
                     (setf (gethash kk left) rem)
                     (when (> isel::*walk-static* 0)
                       (setf (gethash kk kept) t))
                     (let ((outer (and (= rem 0) (not (gethash kk kept))
                                       ;; an enclosing form still needs KK from an earlier operand:
                                       ;; defer freeing KK until that outermost enclosing form finishes
                                       (find-if (lambda (f) (member kk (first f) :test #'eql)) frames :from-end t))))
                       (when outer (incf (second outer)))
                       (prog1 (and (= rem 0) (not (gethash kk kept)) (null outer))
                         (when frames (push kk (first (first frames)))))))))
          (isel::walk-shared
           writes kind-of
           (lambda (p kind first args)
             ;; -> the registers of CLASS this value's reader frees after it
             (let* ((kk (kkey kind p))
                    ;; the form has run: nothing holds its operands for it any more
                    (popped (and first (not (eq first :static)) (not (eq (car p) :leaf)) (pop frames)))
                    (deferred (if popped (second popped) 0)))
               (setq most live)
               (prog1
                (cond ((eq first :static)
                       ;; its register is a branch's: freed by its reader only if either's would be
                       (if (eq (kind-class kind) class) (min (or (first args) 1) (or (second args) 1)) 0))
                      ((not (eq (kind-class kind) class))
                       (unless (or (eq (car p) :leaf) (null first))
                         (let ((extra (+ (if (eq class :v128) (form-vec-temps p) 0)
                                         (smem-extra-temps p class))))
                           (take extra)
                           (decf live (+ extra (reduce #'+ (remove nil args))))))
                       0)
                      ((mem-leaf-p p) 0)
                      ;; a pool value is loaded where it is read, never held for a later reader
                      ((and (null first) (gethash kk shared)) (if (last-p kk) 1 0))
                      ((eq (car p) :leaf)
                       (take 1)
                       (if (gethash kk shared) (if (last-p kk) 1 0) 1))
                      (t
                       (let ((extra (+ (if (and (eq class :i64) (consp (second p))
                                                (member (car (second p)) '(:cfout :ofout :cfout1 :ofout1 :cf)))
                                           1 0)
                                       (if (eq class :v128) (non-evex-vec-bounce-count p) 0)
                                       (smem-extra-temps p class))))
                         (take (1+ extra))
                         (decf live (+ extra (reduce #'+ (remove nil args))))
                         (if (gethash kk shared) (if (last-p kk) 1 0) 1))))
                (when (> deferred 0) (decf live deferred))
                (when *shared-temps-trace* (push most (car *shared-temps-trace*))))))
           nil
           ;; a form's operands are read when it runs: what they gave it is held till then
           (lambda (p kind) (declare (ignore p kind)) (push (list nil 0) frames)))
          peak))))

  (defun count-bump (counts key)
    "COUNTS ((key . n) ...) with KEY's one more, COUNTS itself unchanged"
    (let ((e (assoc key counts :test #'equal)))
      (if e (acons key (1+ (cdr e)) (remove e counts :test #'eq)) (acons key 1 counts))))

  (defun count-max (a b)
    "the counts of A and B, each key's the larger: two exclusive branches"
    (let ((out (copy-list a)))
      (dolist (e b out)
        (let ((o (assoc (car e) out :test #'equal)))
          (cond ((null o) (push e out))
                ((> (cdr e) (cdr o)) (setq out (acons (car e) (cdr e) (remove o out :test #'eq)))))))))

  (defun count-sum (a b)
    "the counts of A and B, each key's added: one after the other"
    (let ((out (copy-list a)))
      (dolist (e b out)
        (let ((o (assoc (car e) out :test #'equal)))
          (setq out (acons (car e) (+ (cdr e) (if o (cdr o) 0)) (if o (remove o out :test #'eq) out)))))))

  (defun guest-read-p (p)
    "is plan node P a read of guest memory or of a declared space (a load, not a store)?"
    (and (eq (car p) :op) (consp (second p)) (member (car (second p)) '(:mem :smem)) (not (eq (third p) :effect))))

  (defun trees-reread-p (writes)
    "do WRITES' plans as trees compute one read of guest memory twice on a
     path through their static choices? As trees a repeated subplan is
     computed again, and another thread may store between the two reads:
     the instruction would see two values where the guest's reads one"
    (let ((ids (isel::plan-id-table (mapcar #'cdr writes)))
          (memo (make-hash-table :test 'eq)))
      (labels ((reads (p)
                 (cond ((or (null p) (member (car p) '(:leaf :call))) nil)
                       ((gethash p memo))
                       (t (setf (gethash p memo)
                                (if (eq (car p) :static)
                                    (count-max (reads (third p)) (reads (fourth p)))
                                    (let ((sum nil))
                                      (dolist (c (cddddr p)) (setq sum (count-sum sum (reads c))))
                                      (if (guest-read-p p) (count-bump sum (gethash p ids)) sum))))))))
        (let ((all nil))
          (dolist (w writes) (setq all (count-sum all (reads (cdr w)))))
          (some (lambda (e) (> (cdr e) 1)) all)))))

  (defun path-uses (writes kind-of)
    "((key . n) ...), KEY (kind . subplan): the most times each subplan of
     WRITES' plans occurs on one path through their static choices, met as
     WALK-SHARED meets them (a repeat's operands not again). The emitter
     writes one branch of a choice, so a subplan in each of two exclusive
     branches occurs once: shared, it would hold its register for a reader
     that is never written"
    (let ((ids (or *shared-temps-ids* (isel::plan-id-table (mapcar #'cdr writes))))
          (reps (make-hash-table :test 'eql))
          (korder nil)
          (seen (make-hash-table :test 'eql))
          (counts (make-hash-table :test 'eql)))
      (labels ((copy-ht (h)
                 (let ((out (make-hash-table :test 'eql)))
                   (maphash (lambda (k v) (setf (gethash k out) v)) h)
                   out))
               (bump (kk) (incf (gethash kk counts 0)))
               (walk (p kind undo)
                 (cond ((or (null p) (eq (car p) :call)) undo)
                       ((eq (car p) :static)
                        (let* ((saved (copy-ht counts))
                               (ua (walk (third p) kind nil))
                               (ca counts))
                          (dolist (k ua) (remhash k seen))
                          (setq counts saved)
                          (let ((ub (walk (fourth p) kind nil)))
                            (dolist (k ub) (remhash k seen))
                            (maphash (lambda (k v)
                                       (let ((o (gethash k counts 0)))
                                         (when (> v o) (setf (gethash k counts) v))))
                                     ca)
                            undo)))
                       ((not (member (kind-class kind) '(:i64 :v128 :k64)))
                        (if (eq (car p) :leaf) undo (walk-ops p undo)))
                       (t
                        (let ((kk (plan-kkey kind (gethash p ids))))
                          (unless (gethash kk reps)
                            (setf (gethash kk reps) (cons kind p))
                            (push kk korder))
                          (if (gethash kk seen)
                              (progn (unless (pool-leaf-p p kind) (bump kk)) undo)
                              (let ((u2 (if (eq (car p) :leaf) undo (walk-ops p undo))))
                                (unless (gethash kk seen)
                                  (setf (gethash kk seen) t)
                                  (push kk u2))
                                (unless (pool-leaf-p p kind) (bump kk))
                                u2))))))
               (walk-ops (p undo)
                 (dolist (o (isel::ordered-operands p) undo)
                   (setq undo (walk (second o) (third o) undo)))))
        (dolist (w (isel::write-order writes))
          (unless (then-fresh-p w writes)
            (walk (cdr w) (funcall kind-of (car w)) nil)))
        (let ((out nil))
          (dolist (kk korder out)
            (let ((n (gethash kk counts 0)))
              (when (> n 0) (push (cons (gethash kk reps) n) out))))))))

  (defvar *variant-share-base-memo* nil "Optional EQ hash table (writes -> (pwrites kinds uses nvalues loads) or NIL) memoizing operand-order-invariant VARIANT-SHARE-NEED analysis.")

  (defun variant-share-base (writes)
    "Operand-order-invariant base analysis for VARIANT-SHARE-NEED: -> (pwrites kinds uses nvalues loads) or nil when a guard fails. Memoized by EQ on WRITES in *VARIANT-SHARE-BASE-MEMO* when non-nil."
    (when *variant-share-base-memo*
      (multiple-value-bind (hit found) (gethash writes *variant-share-base-memo*)
        (when found (return-from variant-share-base hit))))
    (let* ((raw-pwrites (writes-pool-operands writes))
           (pwrites (mapcar (lambda (w) (nth-value 0 (write-effective w))) raw-pwrites))
           (kinds (mapcar (lambda (w)
                            (multiple-value-bind (ew kind) (write-effective w)
                              (cons (car ew) kind)))
                          raw-pwrites))
           (uses (path-uses pwrites (lambda (target) (cdr (assoc target kinds :test #'equal))))))
      (let ((result
              (and (some (lambda (e) (> (cdr e) 1)) uses)
                   (notany (lambda (w) (eq (car (car w)) :call)) pwrites)
                   ;; a write left out under a static test (PLAN-SAME): what it computes is not always there
                   (notany (lambda (w ew)
                             (and (eq w ew) (not (eq (car (car w)) :store))
                                  (let ((same (plan-same (cdr w) (car w)))) (and same (not (eq same t))))))
                           raw-pwrites pwrites)
                   (notany (lambda (w) (> (plan-count (cdr w) (lambda (p kind)
                                                                (declare (ignore kind))
                                                                (and (eq (car p) :op) (implicit-result-p (second p)))))
                                          0))
                           pwrites)
                   (let ((values nil) (loads 0))
                     ;; the pool's values it reads: a read each time a form that is emitted has one
                     (isel::walk-shared pwrites (lambda (target) (cdr (assoc target kinds :test #'equal)))
                                        (lambda (p kind first args)
                                          (declare (ignore first args))
                                          (when (pool-leaf-p p kind)
                                            (incf loads)
                                            (pushnew (pool-leaf-value p) values :test #'equal))
                                          (dolist (v (plan-status-words p))
                                            (incf loads)
                                            (pushnew v values :test #'equal))
                                          nil))
                     (list pwrites kinds uses (length values) loads)))))
        (when *variant-share-base-memo*
          (setf (gethash writes *variant-share-base-memo*) result))
        result)))

  (defun variant-share-need (writes)
    "the subplans WRITES' plans repeat, for GEN-PLAN to compute each once
     ((:share :uses ((key . occurrences) ...) :defs nil :temps n :vtemps n
     :values n :loads n), KEY (kind . subplan); the scratch registers the
     shared plans hold at once (SHARED-TEMPS) and the pool values and reads
     of them), or nil: nothing repeats, or a plan has a result in an implicit register
     (GEN-STEPS takes its operands' registers), or a write is left out
     under a static test"
    (let ((base (variant-share-base writes)))
      (when base
        (destructuring-bind (pwrites kinds uses nvalues loads) base
          (list :share :uses uses :defs nil :temps (shared-temps pwrites kinds uses :i64) :vtemps (shared-temps pwrites kinds uses :v128)
                      :values nvalues :loads loads)))))

  (defvar *rec-gen-store-watch* nil
    "when non-nil, (base shift lines-sym &optional bytes): every :mem store emits a code-watch check before writing")
  (defvar *rec-gen-store-slow* nil
    "patch-pos variable bound during GEN-VARIANT-1 for a :mem store's code-watch jump")

  (defvar *rec-gen-step* nil
    "the form on INSN, the instruction's word, that gives the entry of its guest's own interpreter for it (the guest's
     definer binds it: DEFINE-REC-EMITTERS, :step), which a failed check calls; nil: the guest names none")

  (defun gen-step ()
    "the step a checked way's fallback calls. A machine has more than one CPU, so a guest that names none is an error
     here and never the first CPU's"
    (or *rec-gen-step*
        (error "~:[an emitter~;~:*~A~] has a checked way (a seed or a trap condition) and its guest names no step of its ~
                interpreter for a failed check (*REC-GEN-STEP*; DEFINE-REC-EMITTERS, :step)"
               (and *rec-gen-cur-insn* (insn-name *rec-gen-cur-insn*)))))

  (defun rec-gen-store-watch-form (addr ck cl)
    "Emit form checking *REC-GEN-STORE-WATCH* for guest physical address ADDR using scratch temps CK and CL."
    (destructuring-bind (base shift lines &optional bytes) *rec-gen-store-watch*
      (if bytes
          `(rec-emit-code-line-check-range ,addr ,base ,bytes ,shift (host-rec-lines-at ,lines) ,ck ,cl)
          `(rec-emit-code-line-check ,addr ,base ,shift (host-rec-lines-at ,lines) ,ck ,cl))))

  (defun store-watch-temps (writes base)
    "Peak general scratch registers for WRITES when *REC-GEN-STORE-WATCH* adds 2 temps around a :mem store:
     because EARLY tests and frees (:trap) before (:store), the 2 check temps overlap only non-trap writes."
    (if (and *rec-gen-store-watch* (find :store writes :key #'caar))
        (max base (+ (writes-temps (remove :trap writes :key #'caar)) 2))
        base))

  (defvar *rec-gen-held-temps* 0
    "scratch registers reserved by glue across the plan being checked/emitted (e.g. load/store value plans)")

  (defun rec-gen-nscratch ()
    "effective general scratch register cap for plan fitting and emission"
    (max 0 (- +rec-nscratch+ *rec-gen-held-temps*)))

  (defun variant-share (writes)
    "VARIANT-SHARE-NEED of WRITES when the plans so shared fit the scratch
     registers and an instruction's share of the pool, else retry sharing only
     non-leaf subplans when pinning repeated leaves overflows scratch, else nil"
    (let ((share (variant-share-need writes)))
      (flet ((fits (s)
               (and s
                    (<= (store-watch-temps writes (getf (cdr s) :temps)) (rec-gen-nscratch))
                    (<= (getf (cdr s) :vtemps) +rec-nvscratch+)
                    (<= (getf (cdr s) :values) +rec-pool-insn+)
                    (<= (getf (cdr s) :loads) +rec-pool-insn-loads+))))
        (cond ((fits share) share)
              (share
               (let ((base (variant-share-base writes)))
                 (when base
                   (destructuring-bind (pwrites kinds uses nvalues loads) base
                     (let* ((op-uses (remove-if (lambda (e) (eq (car (cdar e)) :leaf)) uses))
                            (s2 (and (some (lambda (e) (> (cdr e) 1)) op-uses)
                                     (list :share :uses op-uses :defs nil
                                           :temps (shared-temps pwrites kinds op-uses :i64)
                                           :vtemps (shared-temps pwrites kinds op-uses :v128)
                                           :values nvalues :loads loads))))
                       (when (fits s2) s2))))))))))

  (defun writes-op-count (writes &optional once)
    "the host operations of WRITES' plans on the longest path through their static choices: as trees, or with
     ONCE each repeated subplan counted where it is first computed alone. A choice met again on another path
     counts there what it did on the first: walked anew for each path to it, nested choices double the work"
    (let ((ids (isel::plan-id-table (mapcar #'cdr writes))) (memo (make-hash-table :test 'eql))
          (seen (make-hash-table :test 'eql)) (trail nil))
      (labels ((undo (mark) (loop until (eq trail mark) do (remhash (pop trail) seen)))
               (size (p)
                 (cond ((or (null p) (member (car p) '(:leaf :call))) 0)
                       (once (let ((id (gethash p ids)))
                               (cond ((gethash id seen) 0)
                                     ((eq (car p) :static)
                                      (let ((n (or (gethash id memo)
                                                   (let* ((mark trail) (a (size (third p))) (b (progn (undo mark) (size (fourth p)))))
                                                     (undo mark)
                                                     (setf (gethash id memo) (max a b))))))
                                        (setf (gethash id seen) t)
                                        (push id trail)
                                        n))
                                     (t (setf (gethash id seen) t)
                                        (push id trail)
                                        (1+ (loop for c in (cddddr p) sum (size c)))))))
                       ((gethash (gethash p ids) memo))
                       (t (setf (gethash (gethash p ids) memo)
                                (if (eq (car p) :static)
                                    (max (size (third p)) (size (fourth p)))
                                    (1+ (loop for c in (cddddr p) sum (size c)))))))))
        (loop for w in writes sum (size (cdr w))))))

  ;; ---- the spill (vec.lisp's spill area) ----------------------------------------------------------

  (defun rec-spill-slot (state)
    "the slot of guest state STATE that is its spill area: REC-SPILL, in STATE's package"
    (intern "REC-SPILL" (symbol-package state)))

  (defun rec-spill-slots (state)
    "how many 16-byte slots of STATE's spill area (its REC-SPILL, an array of 128-bit values) a variant
     may spill to; 0 when it has none. The last slot is kept for the recompiler's scratch word
     (REC-SCRATCH-OFF-FORM)"
    (let ((spec (find (symbol-name (rec-spill-slot state)) (core::struct-slot-specs state)
                      :key (lambda (sp) (symbol-name (first sp))) :test #'string=)))
      (cond ((null spec) 0)
            ((let ((ty (second spec)))
               (and (consp ty) (eq (car ty) 'simple-array) (equal (second ty) '(unsigned-byte 128))
                    (consp (third ty)) (= (length (third ty)) 1) (integerp (first (third ty)))))
             (let ((n (first (third (second spec)))))
               (if (> n 0) (1- n) n)))
            (t (error "~S's ~S has the type ~S: a spill area is a (simple-array (unsigned-byte 128) (n))"
                      state (first spec) (second spec))))))

  (defun rec-scratch-off-form (state)
    "the offset in STATE of the recompiler's scratch word (MXCSR stored and loaded back through it after a
     float flag tile, genx86.lisp): the last slot of STATE's spill area, which REC-SPILL-SLOTS leaves to
     no variant. Every guest with a spill area has one in the same place; no guest's state names a slot
     for it"
    (cond ((plusp (rec-spill-slots state))
           `(+ (slot-offset ,state ,(rec-spill-slot state)) ,(* 16 (rec-spill-slots state))))
          (t (error "~S has no scratch word for a float flag tile's status: it has no spill area (REC-SPILL)"
                    state))))

  (defvar *rec-gen-spill-slots* nil
    "the spill slots of the guest whose emitters are generated (REC-SPILL-SLOTS of its state, which
     REC-GUEST-EMITTERS binds), or nil: REC-GEN-SPILL-SLOTS's")

  (defvar *rec-gen-vec-files* nil
    "the 128-bit register files of the guest whose emitters are generated that its blocks may hold in vector
     aliases (its map's :vec-files, which REC-GUEST-EMITTERS binds): an element of one, at a static index, is a
     128-bit state slot of vec.lisp's (REC-VSLOT-IN, REC-VSLOT-OUT), counted as one; read or written other than
     whole (a lane, a float) it is kept in the state for the block (REC-VSLOT-BAN)")

  (defun vec-file-off (x)
    "the offset's form of the file element X, (:rf file index)"
    `(rec-file-off ,(second x) ,(third x)))

  (defun gen-vec-file-p (file)
    "is FILE one of *REC-GEN-VEC-FILES*?"
    (and (symbolp file) (member (symbol-name file) *rec-gen-vec-files* :key #'symbol-name :test #'string=)))

  (defun plan-vec-file-elems (plan &optional (kind :i64) (v128-p t))
    "the elements (:rf file index) of *REC-GEN-VEC-FILES* a plan (a value of KIND) reads at :v128 (V128-P true)
     or otherwise (V128-P nil), as PLAN-SLOTS the slots"
    (let ((memo (make-hash-table :test 'eq)))
      (labels ((walk (p k)
                 (cond ((or (null p) (eq (car p) :call)) nil)
                       ((eq (car p) :leaf)
                        (let ((x (second p)))
                          (when (and (if v128-p (eq k :v128) (not (eq k :v128)))
                                     (consp x) (eq (car x) :rf) (cddr x) (gen-vec-file-p (second x)))
                            (list x))))
                       (t (let ((hit (assoc k (gethash p memo))))
                            (if hit
                                (cdr hit)
                                (let ((v (if (eq (car p) :static)
                                             (remove-duplicates (append (walk (third p) k) (walk (fourth p) k))
                                                                :test #'equal)
                                             (remove-duplicates
                                              (loop for c in (cddddr p) for ck in (fourth p) append (walk c ck))
                                              :test #'equal))))
                                  (push (cons k v) (gethash p memo))
                                  v)))))))
        (walk plan kind))))

  (defun rec-gen-spill-slots ()
    "the spill slots a variant may take: the generated guest's (*REC-GEN-SPILL-SLOTS*), else, for a glue
     that asks before its emitters are generated, the fewest of the build's guests' (0 when one has no
     spill area)"
    (or *rec-gen-spill-slots*
        (if *rec-guest-states*
            (reduce #'min (mapcar (lambda (e) (rec-spill-slots (cdr e))) *rec-guest-states*))
            0)))

  (defun spill-pool-reads (writes kinds)
    "((value . reads) ...): each static 128-bit value WRITES' plans read and how many times, every
     subplan computed once (WALK-SHARED), in the order they are first read"
    (let ((out nil))
      (isel::walk-shared
       writes (lambda (target) (cdr (assoc target kinds :test #'equal)))
       (lambda (p kind first args)
         (declare (ignore first args))
         (dolist (v (cond ((mem-leaf-p p) (list (second (second p))))
                          ((and (eq (car p) :leaf) (pool-leaf-p p kind)) (list (pool-leaf-value p)))
                          (t (plan-status-words p))))
           (let ((e (assoc v out :test #'equal)))
             (if e (incf (cdr e)) (push (cons v 1) out))))
         nil)
       nil nil)
      (reverse out)))

  (defun spill-key-p (key roots)
    "is the value KEY (kind . subplan) one the spill keeps in the spill area when it is read again: a
     general or XMM register's, not a leaf's (read again where it lives), nor a write's result (held for
     the commits)?"
    (and (member (kind-class (car key)) '(:i64 :v128)) (not (eq (car (cdr key)) :leaf))
         (not (member key roots :test #'equal))))

  (defun spill-operand-p (child kind roots first)
    "under the spill's second level, is form operand CHILD, a value of KIND (FIRST nil when it is a
     subplan read again), one stored as soon as it is computed and loaded back for its form, when it is
     not the form's last operand computed? A general or XMM register's value, computed here: not a leaf,
     a pool operand, a value read again (loaded where it is read) or a write's result (held)"
    (and (member (kind-class kind) '(:i64 :v128)) first (not (eq first :static))
         (not (member (car child) '(:leaf :call :static)))
         (not (member (cons kind child) roots :test #'equal))))

  (defun spill-temps (writes kinds roots class level)
    "-> the most scratch registers of CLASS the emitter holds at once for WRITES' plans under the spill
     at LEVEL, and the most spill slots its operands (level 2) take at once. Level 1: every subplan they
     read again (SPILL-KEY-P) is computed once, stored by its first reader and loaded into a register of
     its own for each other; every other value as SHARED-TEMPS holds it. Level 2 also stores each form's
     operands but its last one computed as soon as each is computed (SPILL-OPERAND-P), outside the static
     choices, and loads them back for the form"
    (let* ((ids (isel::plan-id-table (mapcar #'cdr writes)))
           (rootk (make-hash-table :test 'equal))
           (live 0) (peak 0) (depth 0) (deepest 0)
           (frames nil))            ; per form being computed: (static-level operands done spilled slots)
      (flet ((kkey (k p) (cons k (gethash p ids))))
        (dolist (r roots) (setf (gethash (kkey (car r) (cdr r)) rootk) t))
        (labels ((take (n) (incf live n) (setq peak (max peak live)))
                 (computed (p kind first r)
                   "operand P of the form on top, its value computed (R registers of CLASS): stored now,
                    under the second level, when another operand of the form comes after it"
                   (let ((f (first frames)))
                     (when (and f (= (first f) isel::*walk-static*))
                       (incf (third f))
                       (when (and (= level 2) (= isel::*walk-static* 0) (< (third f) (second f))
                                  (spill-operand-p p kind roots first))
                         (incf (fifth f) (kind-slots kind))
                         (setq depth (+ depth (kind-slots kind)) deepest (max deepest depth))
                         (when (eq (kind-class kind) class)
                           (decf live r)
                           (incf (fourth f) r))))))
                 (value (p kind first args)
                   (let ((kk (kkey kind p)))
                     (cond ((eq first :static)
                            (let ((a (or (first args) 0))
                                  (b (or (second args) 0))
                                  (out (if (eq (kind-class kind) class) (min (or (first args) 1) (or (second args) 1)) 0)))
                              (decf live (- (+ a b) out))
                              out))
                           ((not (eq (kind-class kind) class))
                            (unless (or (member (car p) '(:leaf :call)) (null first))
                              (let ((extra (+ (if (eq class :v128) (form-vec-temps p) 0)
                                              (smem-extra-temps p class))))
                                (take extra)
                                (decf live (+ extra (reduce #'+ (remove nil args))))))
                            0)
                           ((mem-leaf-p p) 0)
                           ;; read again: a write's result is still in its register; a leaf is read again
                           ;; where it lives, a subplan from the spill area, each into a register of its own
                           ((null first) (if (and (gethash kk rootk) (not (eq (car p) :leaf))) 0 (progn (take 1) 1)))
                           ((eq (car p) :leaf) (take 1) (if (gethash kk rootk) 0 1))
                           (t (let ((extra (+ (if (and (eq class :i64) (consp (second p))
                                                       (member (car (second p)) '(:cfout :ofout :cfout1 :ofout1 :cf)))
                                                  1 0)
                                              (if (eq class :v128) (non-evex-vec-bounce-count p) 0)
                                              (smem-extra-temps p class))))
                                (take (1+ extra))
                                (decf live (+ extra (reduce #'+ (remove nil args))))
                                (if (gethash kk rootk) 0 1)))))))
          (isel::walk-shared
           writes (lambda (target) (cdr (assoc target kinds :test #'equal)))
           (lambda (p kind first args)
             ;; a form's own frame: its stored operands loaded back before it runs
             (when (and first (not (eq first :static)) (not (member (car p) '(:leaf :call))))
               (let ((f (pop frames)))
                 (take (fourth f))
                 (decf depth (fifth f))))
             (let ((r (value p kind first args)))
               (computed p kind first r)
               r))
           nil
           (lambda (p kind)
             (declare (ignore kind))
             (push (list isel::*walk-static* (length (cddddr p)) 0 0 0) frames)))
          (values peak deepest)))))

  (defun spill-order (writes kinds uses roots)
    "WRITES' repeated subplans the spill may keep in the spill area (SPILL-KEY-P), (kind . subplan), in the
     order they are first computed"
    (let* ((ids (or *shared-temps-ids* (isel::plan-id-table (mapcar #'cdr writes))))
           (isel::*walk-shared-ids* ids)
           (use-by-kk (make-hash-table :test 'eql))
           (root-kks (make-hash-table :test 'eql))
           (seen-kk (make-hash-table :test 'eql))
           (order nil))
      (dolist (e uses)
        (let ((id (gethash (cdar e) ids)))
          (when id (setf (gethash (plan-kkey (caar e) id) use-by-kk) e))))
      (dolist (r roots)
        (let ((id (gethash (cdr r) ids)))
          (when id (setf (gethash (plan-kkey (car r) id) root-kks) t))))
      (isel::walk-shared writes (make-kind-of kinds)
                         (lambda (p kind first args)
                           (declare (ignore args))
                           (when (and first (not (eq first :static))
                                      (member (kind-class kind) '(:i64 :v128)) (not (eq (car p) :leaf)))
                             (let* ((kk (plan-kkey kind (gethash p ids)))
                                    (e (gethash kk use-by-kk)))
                               (when (and e (> (cdr e) 1) (not (gethash kk root-kks)) (not (gethash kk seen-kk)))
                                 (setf (gethash kk seen-kk) t)
                                 (push (car e) order))))
                           nil)
                         nil nil)
      (nreverse order)))

  (defun spill-needs (writes kinds uses keys)
    "(general XMM): the scratch registers WRITES' shared plans hold at once with KEYS kept in the spill
     area, each read again as a value of its own (SHARED-TEMPS)"
    (let* ((ids (or *shared-temps-ids* (isel::plan-id-table (mapcar #'cdr writes))))
           (*shared-temps-ids* ids)
           (isel::*walk-shared-ids* ids)
           (u (if (null keys) uses
                  (let ((ks (make-hash-table :test 'eql)))
                    (dolist (k keys) (setf (gethash (plan-kkey (car k) (gethash (cdr k) ids)) ks) t))
                    (mapcar (lambda (e)
                              (if (gethash (plan-kkey (caar e) (gethash (cdar e) ids)) ks) (cons (car e) 1) e))
                            uses)))))
      (list (shared-temps writes kinds u :i64) (shared-temps writes kinds u :v128))))

  (defun spill-select (writes kinds uses roots &optional (ncap (rec-gen-nscratch)) (vcap +rec-nvscratch+) order all)
    "-> the fewest of WRITES' repeated subplans (SPILL-ORDER), the ones computed first first, that kept in
     the spill area let the rest of their shared plans fit the scratch registers (NCAP general, VCAP
     XMM), and what the plans then hold, general and XMM (SPILL-NEEDS), and t; nil, what they hold with
     all of them kept there, and nil when even that does not fit"
    (let* ((ids (or *shared-temps-ids* (isel::plan-id-table (mapcar #'cdr writes))))
           (*shared-temps-ids* ids)
           (isel::*walk-shared-ids* ids)
           (order (or order (spill-order writes kinds uses roots))))
      (labels ((needs (k) (spill-needs writes kinds uses (subseq order 0 k)))
               (fits (n) (and (<= (first n) ncap) (<= (second n) vcap))))
        (let ((all (or all (needs (length order)))))
          (if (not (fits all))
              (values nil (first all) (second all) nil)
              ;; the fewest that fit, one more at a time: a key loaded again at each read can need more registers than
              ;; one held, so where K fit K+1 need not, and halving the range would miss them
              (loop for k from 0 below (length order)
                    for n = (needs k)
                    when (fits n) return (values (subseq order 0 k) (first n) (second n) t)
                    finally (return (values order (first all) (second all) t))))))))

  (defun spill-applies-p (writes)
    "may WRITES' plans take the spill: the guest's state has a spill area, the host supports spill
     loads and stores (:x86-64, :ppc, :a64), no write is a call's (or a trap paired with a memory
     store), and no plan has a result in an implicit register or a division?"
    (and (> (rec-gen-spill-slots) 0) (member (rec-host-key) '(:x86-64 :ppc :a64))
         (notany (lambda (w) (member (caar w) '(:call :call-arg))) writes)
         (not (and (find :trap writes :key #'caar) (find :store writes :key #'caar)))
         (notany (lambda (w) (> (plan-count (cdr w) (lambda (p kind)
                                                      (declare (ignore kind))
                                                      (and (eq (car p) :op) (implicit-result-p (second p)))))
                                0))
                 writes)))

  (defun spill-kinds (writes)
    "((target . kind) ...) of WRITES"
    (mapcar (lambda (w) (cons (car w) (plan-kind (car w) (cdr w)))) writes))

  (defun spill-uses (writes kinds)
    "PATH-USES of WRITES, their KINDS"
    (path-uses writes (lambda (target) (cdr (assoc target kinds :test #'equal)))))

  (defun spill-roots (writes kinds)
    "the values of WRITES' results, (kind . plan)"
    (mapcar (lambda (w) (cons (cdr (assoc (car w) kinds :test #'equal)) (cdr w))) writes))

  (defun spill-trace-u (writes kinds u class)
    (let ((*shared-temps-trace* (list nil)))
      (shared-temps writes kinds u class)
      (coerce (reverse (car *shared-temps-trace*)) 'vector)))

  (defun spill-trace (writes kinds uses keys class)
    "the counts of CLASS registers WRITES' plans hold at each node, KEYS kept in the spill area: a vector"
    (spill-trace-u writes kinds
                   (mapcar (lambda (e) (if (member (car e) keys :test #'equal) (cons (car e) 1) e)) uses)
                   class))

  (defun spill-value-name (i) (intern (format nil "K~D" i) :keyword))

  (defun spill-key-file (key) (if (eq (kind-class (car key)) :v128) :v128 :i64))

  (defun spill-reduce-sparse (order names b spans spikes class &optional cap)
    "Single-pass sparse equivalent of SPILL-REDUCE-CLASS from SPANS/SPIKES.
     When CAP is non-nil, skips trivially satisfied steps (b + pos <= cap) and returns
     (values nil t) immediately if any step is unsatisfiable (b - neg > cap)."
    (let* ((len (length b))
           (nkeys (length order))
           (files (coerce (mapcar #'spill-key-file order) 'vector))
           (names-v (coerce names 'vector))
           (span-at (make-array (1+ len) :initial-element nil))
           (spike-at (make-array len :initial-element nil)))
      (dotimes (idx nkeys)
        (when (eq (svref files idx) class)
          (dolist (ev (svref spans idx))
            (let ((s (car ev)))
              (when (< s len) (push (cons idx (cdr ev)) (svref span-at s)))))
          (dolist (ev (svref spikes idx))
            (let ((s (car ev)))
              (when (< s len) (push (cons idx (cdr ev)) (svref spike-at s)))))))
      (let ((cur (make-array nkeys :initial-element 0))
            (active-ht (make-hash-table :test 'eql))
            (cur-pos 0) (cur-neg 0)
            (by-terms (make-hash-table :test 'equal))
            (torder nil) (dirty t) (cur-entry nil))
        (flet ((record-state (bi overrides)
                 (let ((ts nil) (iw nil) (pos 0) (neg 0) (mask 0) (cnt 0) (pos-only t) (all-one t)
                       (idxs nil))
                   (maphash (lambda (k v) (declare (ignore v)) (push k idxs)) active-ht)
                   (dolist (ov overrides)
                     (unless (gethash (car ov) active-ht) (push (car ov) idxs)))
                   (setq idxs (sort idxs #'<))
                   (dolist (idx idxs)
                     (let* ((ov (assoc idx overrides :test #'eql))
                            (w (if ov (cdr ov) (svref cur idx))))
                       (unless (= w 0)
                         (push (list* (svref names-v idx) (svref files idx) w) ts)
                         (push (cons idx w) iw)
                         (setq mask (logior mask (ash 1 idx)) cnt (1+ cnt))
                         (if (> w 0)
                             (progn (incf pos w) (when (/= w 1) (setq all-one nil)))
                             (progn (incf neg (- w)) (setq pos-only nil all-one nil))))))
                   (setq ts (nreverse ts) iw (nreverse iw))
                   (let ((old (gethash ts by-terms)))
                     (cond ((null old)
                            (let ((entry (vector bi ts iw mask cnt pos-only all-one pos neg)))
                              (setf (gethash ts by-terms) entry)
                              (push entry torder)
                              entry))
                           (t
                            (when (> bi (svref old 0)) (setf (svref old 0) bi))
                            old))))))
          (dotimes (i len)
            (let ((sevs (svref span-at i)))
              (when sevs
                (dolist (ev (nreverse sevs))
                  (let* ((idx (car ev)) (old (svref cur idx)) (nv (cdr ev)))
                    (when (> old 0) (decf cur-pos old))
                    (when (< old 0) (incf cur-neg old))
                    (when (> nv 0) (incf cur-pos nv))
                    (when (< nv 0) (decf cur-neg nv))
                    (setf (svref cur idx) nv)
                    (if (= nv 0) (remhash idx active-ht) (setf (gethash idx active-ht) nv))))
                (setq dirty t cur-entry nil)))
            (let* ((bi (svref b i))
                   (spks (svref spike-at i))
                   (ep cur-pos) (en cur-neg))
              (when spks
                (dolist (ov spks)
                  (let ((old (svref cur (car ov))) (nv (cdr ov)))
                    (when (> old 0) (decf ep old))
                    (when (< old 0) (incf en old))
                    (when (> nv 0) (incf ep nv))
                    (when (< nv 0) (decf en nv)))))
              (when (and cap (> (- bi en) cap))
                (return-from spill-reduce-sparse (values nil t)))
              (unless (and cap (<= (+ bi ep) cap))
                (cond (spks (record-state bi spks))
                      (dirty (setq cur-entry (record-state bi nil) dirty nil))
                      ((> bi (svref cur-entry 0)) (setf (svref cur-entry 0) bi)))))))
        ;; drop all-positive constraints dominated by another all-positive constraint with superset terms and >= max-b
        (let ((raw (nreverse torder)) (out nil))
          (values
           (dolist (pt raw (nreverse out))
             (let ((bi-a (svref pt 0)) (iw-a (svref pt 2)) (mask-a (svref pt 3))
                   (cnt-a (svref pt 4)) (pos-a (svref pt 5)) (one-a (svref pt 6)))
               (unless (and pos-a
                            (dolist (other raw nil)
                              (when (and (not (eq pt other)) (svref other 5)
                                         (>= (svref other 0) bi-a)
                                         (>= (svref other 4) cnt-a)
                                         (= (logand mask-a (svref other 3)) mask-a)
                                         (or one-a
                                             (let ((lb (svref other 2)))
                                               (loop for e in iw-a
                                                     for idx = (car e) for w = (cdr e)
                                                     do (loop while (and lb (< (caar lb) idx)) do (pop lb))
                                                     always (and lb (= (caar lb) idx) (>= (cdar lb) w))))))
                                (return t))))
                 (push (list bi-a (svref pt 1) (svref pt 7) (svref pt 8)) out))))
           nil)))))

  (defun spill-problem (writes kinds uses roots &key ncap vcap (want-delta (null ncap)))
    "-> (:order keys :names names :base ((class . counts) ...) :delta ((class . (counts-of-each-key ...)) ...)
      :reduced ((class . ((max-b terms pos neg) ...)) ...) :joint flag), or nil when unsatisfiable under
      NCAP/VCAP. The counts add each held key's own difference. :JOINT, t: a :static choice between two keys
      frees a register only with both held, which no such sum has, so some counts may be one too many.
     Computes the baseline trace and every key's delta in a single O(T) walk-shared pass per class."
    (let* ((ids (or *shared-temps-ids* (isel::plan-id-table (mapcar #'cdr writes))))
           (*shared-temps-ids* ids)
           (isel::*walk-shared-ids* ids)
           (kind-of (make-kind-of kinds))
           (order (spill-order writes kinds uses roots))
           (names (loop for i below (length order) collect (spill-value-name i)))
           (nkeys (length order))
           (order-kks (let ((h (make-hash-table :test 'eql)))
                        (dolist (k order h) (setf (gethash (plan-kkey (car k) (gethash (cdr k) ids)) h) t))))
           (use-by-kk (let ((h (make-hash-table :test 'eql)))
                        (dolist (e uses h) (setf (gethash (plan-kkey (caar e) (gethash (cdar e) ids)) h) (cdr e)))))
           (base nil) (delta nil) (reduced nil) (joint nil))
      (dolist (class '(:i64 :v128)
                     (list :order order :names names :base (nreverse base)
                           :delta (nreverse delta) :reduced (nreverse reduced) :joint joint))
        (let* ((cap (if (eq class :i64) ncap vcap))
               (key-idx (make-hash-table :test 'eql))
               (left (make-hash-table :test 'eql))
               (kept (make-hash-table :test 'eql))
               (base-left (make-hash-table :test 'eql))
               (base-shared (make-hash-table :test 'eql))
               (base-kept (make-hash-table :test 'eql)))
          (dolist (e uses)
            (let ((kk (plan-kkey (caar e) (gethash (cdar e) ids)))
                  (n (cdr e)))
              (if (gethash kk order-kks)
                  (setf (gethash kk base-left) 1)
                  (progn
                    (setf (gethash kk base-left) n)
                    (when (> n 1) (setf (gethash kk base-shared) t))))))
          (loop for k in order for idx from 0
                when (eq (spill-key-file k) class)
                  do (let ((kk (plan-kkey (car k) (gethash (cdr k) ids))))
                       (setf (gethash kk key-idx) idx
                             (gethash kk left) (gethash kk use-by-kk 1))))
          (dolist (w writes)
            (let ((kk (plan-kkey (funcall kind-of (car w)) (gethash (cdr w) ids))))
              (setf (gethash kk kept) t (gethash kk base-kept) t)))
          (let* ((live 0) (most 0) (frames nil) (step 0)
                 (b-rev nil)
                 (dlive (make-array nkeys :initial-element 0))
                 (spans (make-array nkeys :initial-element nil))
                 (spikes (make-array nkeys :initial-element nil)))
            (labels ((take (n) (incf live n) (setq most (max most live)))
                     (record-span (kidx at nv)
                       (let ((prev (svref spans kidx)))
                         (if (and prev (= (caar prev) at))
                             (setf (cdr (car prev)) nv)
                             (push (cons at nv) (svref spans kidx)))))
                     (last-p-in (kk lht kht &optional delta-idx)
                       (let ((rem (1- (gethash kk lht 0))))
                         (setf (gethash kk lht) rem)
                         (when (> isel::*walk-static* 0)
                           (setf (gethash kk kht) t))
                         (let ((outer (and (= rem 0) (not (gethash kk kht))
                                           ;; an enclosing form still needs KK from an earlier operand:
                                           ;; defer freeing KK until that outermost enclosing form finishes
                                           (find-if (lambda (f) (member kk (first f) :test #'eql)) frames :from-end t))))
                           (when outer
                             (if delta-idx
                                 (push delta-idx (third outer))
                                 (incf (second outer))))
                           (prog1 (and (= rem 0) (not (gethash kk kht)) (null outer))
                             (when frames (push kk (first (first frames))))))))
                     (merge-drets (args)
                       (let ((acc nil))
                         (dolist (a args acc)
                           (when (consp a)
                             (dolist (dr (cdr a))
                               (let ((hit (assoc (car dr) acc :test #'eql)))
                                 (if hit (incf (cdr hit) (cdr dr)) (push (cons (car dr) (cdr dr)) acc)))))))))
              (isel::walk-shared
               writes kind-of
               (lambda (p kind first args)
                 (let* ((kk (plan-kkey kind (gethash p ids)))
                        (cur-step step)
                        (popped (and first (not (eq first :static)) (not (eq (car p) :leaf)) (pop frames)))
                        (deferred-base (if popped (second popped) 0))
                        (deferred-deltas (and popped (third popped))))
                   (setq most live)
                   (let ((ret-uall 0) (drets nil))
                     (cond
                       ((eq first :static)
                        (if (eq kind class)
                            (let* ((a1 (first args)) (a2 (second args))
                                   (u1 (if (consp a1) (car a1) 1))
                                   (u2 (if (consp a2) (car a2) 1))
                                   (d1 (and (consp a1) (cdr a1)))
                                   (d2 (and (consp a2) (cdr a2))))
                              (setq ret-uall (min u1 u2))
                              (let ((seen-idx nil))
                                (dolist (e d1) (pushnew (car e) seen-idx :test #'eql))
                                (dolist (e d2) (pushnew (car e) seen-idx :test #'eql))
                                (when (rest seen-idx) (setq joint t))
                                (dolist (idx seen-idx)
                                  (let* ((k1 (+ u1 (or (cdr (assoc idx d1 :test #'eql)) 0)))
                                         (k2 (+ u2 (or (cdr (assoc idx d2 :test #'eql)) 0)))
                                         (dk (- (min k1 k2) ret-uall)))
                                    (unless (= dk 0) (push (cons idx dk) drets))))))
                            (setq ret-uall 0)))
                       ((not (eq kind class))
                        (unless (or (eq (car p) :leaf) (null first))
                          (let ((extra (+ (if (eq class :v128) (form-vec-temps p) 0)
                                          (smem-extra-temps p class)))
                                (sum-u 0) (md (merge-drets args)))
                            (dolist (a args) (when (consp a) (incf sum-u (car a))))
                            (take extra)
                            (decf live (+ extra sum-u))
                            (dolist (e md)
                              (let* ((idx (car e)) (old (svref dlive idx)) (nv (- old (cdr e))))
                                (unless (= nv old)
                                  (setf (svref dlive idx) nv)
                                  (record-span idx (1+ cur-step) nv))))))
                        (setq ret-uall 0))
                       ((mem-leaf-p p)
                        (setq ret-uall 0))
                       ((and (null first) (gethash kk base-shared))
                        (setq ret-uall (if (last-p-in kk base-left base-kept) 1 0)))
                       ((eq (car p) :leaf)
                        (let ((idx (gethash kk key-idx)))
                          (take 1)
                          (setq ret-uall (if (gethash kk base-shared) (if (last-p-in kk base-left base-kept) 1 0) 1))
                          (when idx
                            (if (null first)
                                (let* ((old (svref dlive idx)) (nv (1- old)))
                                  (push (cons cur-step (1- old)) (svref spikes idx))
                                  (setf (svref dlive idx) nv)
                                  (record-span idx (1+ cur-step) nv)
                                  (let ((rk (if (last-p-in kk left kept idx) 1 0)))
                                    (unless (= rk 1) (push (cons idx (1- rk)) drets))))
                                (let ((rk (if (last-p-in kk left kept idx) 1 0)))
                                  (unless (= rk 1) (push (cons idx (1- rk)) drets)))))))
                       (t
                        (let* ((idx (gethash kk key-idx))
                               (extra (+ (if (and (eq class :i64) (consp (second p))
                                                  (member (car (second p)) '(:cfout :ofout :cfout1 :ofout1 :cf)))
                                             1 0)
                                         (if (eq class :v128) (non-evex-vec-bounce-count p) 0)
                                         (smem-extra-temps p class)))
                               (sum-u 0) (md (merge-drets args)))
                          (dolist (a args) (when (consp a) (incf sum-u (car a))))
                          (take (1+ extra))
                          (decf live (+ extra sum-u))
                          (setq ret-uall (if (gethash kk base-shared) (if (last-p-in kk base-left base-kept) 1 0) 1))
                          (let ((next-deltas nil))
                            (dolist (e md) (push (cons (car e) (- (cdr e))) next-deltas))
                            (when idx
                              (if (null first)
                                  (progn
                                    (push (cons cur-step (- (svref dlive idx) (1+ extra))) (svref spikes idx))
                                    (let ((hit (assoc idx next-deltas :test #'eql)))
                                      (if hit (decf (cdr hit) 1) (push (cons idx -1) next-deltas)))
                                    (let ((rk (if (last-p-in kk left kept idx) 1 0)))
                                      (unless (= rk 1) (push (cons idx (1- rk)) drets))))
                                  (let ((rk (if (last-p-in kk left kept idx) 1 0)))
                                    (unless (= rk 1) (push (cons idx (1- rk)) drets)))))
                            (dolist (nd next-deltas)
                              (let* ((kidx (car nd)) (old (svref dlive kidx)) (nv (+ old (cdr nd))))
                                (unless (= nv old)
                                  (setf (svref dlive kidx) nv)
                                  (record-span kidx (1+ cur-step) nv))))))))
                     (push most b-rev)
                     (when (> deferred-base 0) (decf live deferred-base))
                     (dolist (kidx deferred-deltas)
                       (let ((nv (1- (svref dlive kidx))))
                         (setf (svref dlive kidx) nv)
                         (record-span kidx (1+ cur-step) nv)))
                     (incf step)
                     (cons ret-uall drets))))
               nil
               (lambda (p kind) (declare (ignore p kind)) (push (list nil 0 nil) frames))))
            (let* ((b (coerce (nreverse b-rev) 'vector))
                   (len (length b)))
              (dotimes (i nkeys) (setf (svref spans i) (nreverse (svref spans i))))
              (multiple-value-bind (red unsat) (spill-reduce-sparse order names b spans spikes class cap)
                (when unsat (return-from spill-problem nil))
                (push (cons class b) base)
                (when want-delta
                  (let* ((zero (make-array len :initial-element 0))
                         (ds (make-list nkeys :initial-element zero))
                         (tail ds) (idx 0))
                    (dolist (k order)
                      (when (eq (spill-key-file k) class)
                        (let ((d (make-array len :initial-element 0)) (cur 0) (pos 0))
                          (dolist (ev (svref spans idx))
                            (let ((s (min len (car ev))))
                              (when (/= cur 0) (loop for i from pos below s do (setf (svref d i) cur)))
                              (setq pos s cur (cdr ev))))
                          (when (/= cur 0) (loop for i from pos below len do (setf (svref d i) cur)))
                          (dolist (ev (svref spikes idx)) (setf (svref d (car ev)) (cdr ev)))
                          (setf (car tail) d)))
                      (setq tail (cdr tail) idx (1+ idx)))
                    (push (cons class ds) delta)))
                (push (cons class red) reduced))))))))

  (defun spill-solve-points (order names points ncap vcap ordered prices)
    "solve one set of active POINTS on ORDER/NAMES via SOLVE-PLACEMENT-SAT"
    (when (null points) (return-from spill-solve-points (values nil t)))
    ;; restrict to keys referenced by active points (folding skipped prefix prices when ORDERED)
    (let ((used (make-hash-table :test 'eq))
          (ak nil) (an nil) (ap nil) (aidx nil) (acc 0))
      (dolist (pt points)
        (dolist (e (getf pt :terms)) (setf (gethash (car e) used) t)))
      (loop for k in order for nm in names for i from 0
            for p = (if prices (nth i prices) 1)
            do (if (gethash nm used)
                   (progn (push k ak) (push nm an) (push (if ordered (+ acc p) p) ap) (push i aidx)
                          (setq acc 0))
                   (when ordered (incf acc p))))
      (setq ak (nreverse ak) an (nreverse an) ap (nreverse ap) aidx (nreverse aidx))
      (let* ((regs (lambda (n) (loop for i below (max 1 n) collect (spill-value-name i))))
             (model (isel:make-host-file-model
                     :name :spill
                     :files (list (isel:make-regfile-spec :name :i64 :width 64 :regs (funcall regs ncap) :roles '((:i64 . 0)))
                                  (isel:make-regfile-spec :name :v128 :width 128 :regs (funcall regs vcap) :roles '((:v128 . 0))))
                     :spill-cost 1))
             (profiles (loop for k in ak for nm in an for p in ap
                             collect (isel:make-guest-reg-profile :name nm :width (if (eq (spill-key-file k) :v128) 128 64)
                                                                  :uses (list (cons (spill-key-file k) p)))))
             (r (isel:solve-placement-sat model profiles :points (nreverse points) :order (and ordered an))))
        (if r
            (if ordered
                (let ((last nil))
                  (loop for nm in an for idx in aidx
                        when (eq (getf (find nm (getf r :assignments) :key (lambda (a) (getf a :name))) :file) :spill)
                          do (setq last idx))
                  (values (if last (subseq order 0 (1+ last)) nil) t))
                (values (loop for k in ak for nm in an
                              when (eq (getf (find nm (getf r :assignments) :key (lambda (a) (getf a :name))) :file) :spill)
                                collect k)
                        t))
            (values nil nil)))))

  (defun spill-solve (problem ncap vcap &key (ordered t) prices)
    "-> PROBLEM's keys SOLVE-PLACEMENT-SAT keeps in the spill area with NCAP general and VCAP XMM scratch
     registers, and t; nil and nil when none fits. ORDERED: SPILL-SELECT's order as ordering constraints (a
     key is kept there only when the one computed before it is). PRICES, one for each key in that order: the
     cost of keeping it there; else each costs 1. Of two sets of one price, the solver's answer is the same
     each time (satcore's steps are deterministic)"
    (let* ((order (getf problem :order))
           (names (getf problem :names))
           (class-pts nil))
      (dolist (class '(:i64 :v128))
        (let ((cap (if (eq class :i64) ncap vcap))
              (pts nil))
          (dolist (entry (cdr (assoc class (getf problem :reduced))))
            (let* ((c (- cap (first entry)))
                   (ts (second entry))
                   (pos (third entry))
                   (neg (fourth entry)))
              (cond ((<= pos c) nil)
                    ((< (+ c neg) 0) (return-from spill-solve (values nil nil)))
                    (t (push (list :cap c :terms ts) pts)))))
          (push (cons class pts) class-pts)))
      (if ordered
          (let ((all-pts (append (cdr (assoc :v128 class-pts)) (cdr (assoc :i64 class-pts)))))
            (spill-solve-points order names all-pts ncap vcap t prices))
          ;; unordered: :i64 and :v128 constraints share no keys, so solve each class independently
          ;; (keeping each class's own price GCD intact and avoiding cross-class adder coupling)
          (multiple-value-bind (ki oki)
              (spill-solve-points order names (cdr (assoc :i64 class-pts)) ncap vcap nil prices)
            (if (not oki)
                (values nil nil)
                (multiple-value-bind (kv okv)
                    (spill-solve-points order names (cdr (assoc :v128 class-pts)) ncap vcap nil prices)
                  (if (not okv)
                      (values nil nil)
                      (let ((chosen (append ki kv)))
                        (values (loop for k in order when (member k chosen :test #'eq) collect k) t)))))))))

  ;; ---- tied copies: a placement cost --------------------------------------------------------------
  ;;
  ;; A form that writes its result over one of its operands (the host's tie: A64's :tied tiles, MLA, BSL,
  ;; FMLA, INS; an x86 form whose destination is also an input, ADD r, r/m or a legacy SSE form) destroys
  ;; that operand's value. When the value lives on after the form, the emitter first copies it
  ;; (REC-DEST, REC-VDEST: the tied input RWIN copied into the result's register). Whether that happens
  ;; is not the tile's: it is where the value lives. A value held in a register past the form costs the
  ;; copy; a value read from memory (a key kept in the spill area, a guest register not in an alias) is
  ;; loaded into a register of its own, which the form may write. So the copy is a price of the value's
  ;; home, and the placement (SPILL-SOLVE) has it, from the host's tie facts (TIED-OPERAND) and its cost
  ;; model (COPY-UNITS), on every host.

  (defvar *tied-operand-memo* (make-hash-table :test 'equal) "a form's operation -> TIED-OPERAND of it")

  (defun plan-tied-operand (p)
    "TIED-OPERAND of form P, once for each operation"
    (multiple-value-bind (v hit) (gethash (second p) *tied-operand-memo*)
      (if hit v (setf (gethash (second p) *tied-operand-memo*) (tied-operand p)))))

  (defun plan-tied-reads (writes kinds)
    "each read of a register value (general or vector) by a form of WRITES' plans, in the order the forms
     are computed: ((key . tied) ...), KEY the value (kind . subplan), TIED true when the form writes its
     result over that operand (TIED-OPERAND) and is not a write's result. A write's result goes to its
     target: into the target's alias, where the copy is made (REC-DEST's WANT), or else from a temporary,
     which the commit moves into an alias; so a copy there is not one that a home in memory saves, and it is
     not counted. A value under a static choice is read in each branch"
    (let* ((out nil) (roots (mapcar #'cdr writes))
           (isel::*walk-shared-ids* (or *shared-temps-ids* isel::*walk-shared-ids*
                                        (isel::plan-id-table (mapcar #'cdr writes)))))
      (isel::walk-shared
       writes (make-kind-of kinds)
       (lambda (p kind first args)
         (declare (ignore kind args))
         (when (and first (not (eq first :static)) (eq (car p) :op))
           (let ((ti (and (not (member p roots :test #'eq)) (plan-tied-operand p))))
             (loop for c in (cddddr p) for k in (fourth p) for i from 0
                   when (member k '(:i64 :v128))
                     do (push (cons (cons k c) (eql i ti)) out))))
         nil)
       nil nil)
      (nreverse out)))

  (defun spill-tied-copies (writes kinds keys)
    "for each of KEYS, the copies its tied reads cost when it is held in a register: each read by a form that
     writes over it, but its last read (its register is free then, and the form takes it)"
    (let* ((ids (or *shared-temps-ids* (isel::plan-id-table (mapcar #'cdr writes))))
           (*shared-temps-ids* ids)
           (isel::*walk-shared-ids* ids)
           (reads (plan-tied-reads writes kinds))
           (tot (make-hash-table :test 'eql))
           (last-tied (make-hash-table :test 'eql)))
      (dolist (r reads)
        (let* ((id (gethash (cdar r) ids))
               (kk (and id (plan-kkey (caar r) id))))
          (when kk
            (when (cdr r) (incf (gethash kk tot 0)))
            (setf (gethash kk last-tied) (and (cdr r) t)))))
      (mapcar (lambda (k)
                (let* ((id (gethash (cdr k) ids))
                       (kk (and id (plan-kkey (car k) id))))
                  (if kk (- (gethash kk tot 0) (if (gethash kk last-tied) 1 0)) 0)))
              keys)))

  (defun spill-key-cost (key uses copies &optional count)
    "the price of KEY kept in the spill area over its price held in a register: its store and loads
     (SPILL-KEY-PRICE) less the COPIES of it that tied forms take in a register (COPY-UNITS each), which the
     spill area does not need (each read loads a register of its own); at least 1"
    (max 1 (- (spill-key-price (car key) (or count (cdr (assoc key uses :test #'equal))))
              (* copies (copy-units (car key))))))

  (defun spill-choose (writes kinds uses roots &optional (ncap (rec-gen-nscratch)) (vcap +rec-nvscratch+) problem prices none all)
    "the repeated subplans of WRITES (SPILL-ORDER) kept in the spill area so that the rest fit NCAP general and
     VCAP XMM scratch registers, at the least price (SPILL-KEY-COST: a store and a load for each read again,
     less the tied copies a register would cost), any set of them: the exact placement (SPILL-SOLVE) -> the
     keys, the needs (general XMM), and t; else
     SPILL-SELECT's answer (no problem, as when the nodes walked differ with the keys held; no set fits; or
     the counts do not confirm the solver's set; or SPILL-SELECT's costs less, where the problem's counts
     are too high, :JOINT). With none kept there fitting, no problem is built"
    (let* ((ids (or *shared-temps-ids* (isel::plan-id-table (mapcar #'cdr writes))))
           (*shared-temps-ids* ids)
           (isel::*walk-shared-ids* ids)
           (order (if problem (getf problem :order) (spill-order writes kinds uses roots)))
           (none (or none (spill-needs writes kinds uses nil)))
           (fits (lambda (n) (and (<= (first n) ncap) (<= (second n) vcap)))))
      (if (funcall fits none)
          (values nil (first none) (second none) t)
          (let* ((problem (or problem (spill-problem writes kinds uses roots :ncap ncap :vcap vcap)))
                 (prices (and problem
                              (or prices
                                  (let ((use-by-kk (make-hash-table :test 'eql)))
                                    (dolist (e uses)
                                      (setf (gethash (plan-kkey (caar e) (gethash (cdar e) ids)) use-by-kk) (cdr e)))
                                    (mapcar (lambda (k c)
                                              (spill-key-cost k uses c
                                                              (gethash (plan-kkey (car k) (gethash (cdr k) ids)) use-by-kk)))
                                            order (spill-tied-copies writes kinds order)))))))
            (multiple-value-bind (keys ok) (if problem
                                               (spill-solve problem ncap vcap :ordered nil :prices prices)
                                               (values nil nil))
              (let ((n (and ok (spill-needs writes kinds uses keys))))
                (if (and n (funcall fits n))
                    (if (getf problem :joint)
                        (multiple-value-bind (skeys temps vtemps fit) (spill-select writes kinds uses roots ncap vcap order all)
                          (flet ((price (ks) (loop for k in order for p in prices when (member k ks :test #'eq) sum p)))
                            (if (and fit (< (price skeys) (price keys)))
                                (values skeys temps vtemps t)
                                (values keys (first n) (second n) t))))
                        (values keys (first n) (second n) t))
                    (spill-select writes kinds uses roots ncap vcap order all))))))))

  (defun variant-spill-prep (writes)
    "shared invariant analysis for VARIANT-SPILL-NEED across spill levels 0, 1, and 2"
    (let* ((writes (writes-pool-operands writes))
           (kinds (spill-kinds writes))
           (uses (spill-uses writes kinds))
           (roots (spill-roots writes kinds))
           (reads (spill-pool-reads writes kinds))
           (total-reads (loop for (nil . n) in reads sum n))
           ;; Copy repeated pool constants into the spill area only when direct pool reads would
           ;; overflow an instruction's pool-fixup share; otherwise read [rip+pool] directly and
           ;; save the runtime copy prologue (rec-spill-const) and spill slots.
           (consts (when (> total-reads +rec-pool-insn-loads+)
                     (loop for (v . n) in reads
                           when (and (> n 1) (not (wide-constant v))
                                     (not (and (consp v) (eq (car v) :fpflags-reset))))
                             collect v)))
           (loads (loop for (v . n) in reads sum (if (member v consts :test #'equal) 1 n)))
           (shared (loop for e in uses when (and (> (cdr e) 1) (spill-key-p (car e) roots)) sum (kind-slots (caar e))))
           (opbase (+ (length consts) shared))
           (ktemps (shared-temps writes kinds uses :k64)))
      (values writes kinds uses roots reads consts loads shared opbase ktemps)))

  (defun variant-spill-need-1 (level writes kinds uses roots reads consts loads shared opbase ktemps)
    (when (= level 0)
      ;; the shared plans as VARIANT-SHARE-NEED holds them, every repeated subplan in its register,
      ;; only the pool's values copied: what keeps them from fitting is the pool's reads alone
      (return-from variant-spill-need-1
        (let ((sh (and consts (variant-share-need writes))))
          (and sh
               (list :share :uses (getf (cdr sh) :uses) :defs nil :spill 0 :roots roots :consts consts
                     :next (length consts) :opbase (length consts) :opnext (length consts)
                     :temps (getf (cdr sh) :temps) :vtemps (max (getf (cdr sh) :vtemps) (if consts 1 0))
                     :ktemps ktemps
                     :values (length reads) :loads loads :slots (length consts))))))
    (when (= level 1)
      ;; only as many repeated subplans as the registers need kept in the spill area, the others
      ;; held in their registers as the shared plans hold them
      (return-from variant-spill-need-1
        (multiple-value-bind (keys temps vtemps fit) (spill-choose writes kinds uses roots)
          (let ((n (+ (length consts) (loop for k in keys sum (kind-slots (car k))))))
            (list :share :uses uses :defs nil :spill 1 :spill-keys keys :roots roots :consts consts
                  :next (length consts) :opbase n :opnext n
                  :temps temps :vtemps (max vtemps (if consts 1 0))
                  :ktemps ktemps
                  :values (length reads) :loads loads
                  ;; none of them is enough: its needs are those with all of them kept there
                  :slots (if fit n (+ (length consts) shared)))))))
    (multiple-value-bind (temps deep) (spill-temps writes kinds roots :i64 level)
      (multiple-value-bind (vtemps vdeep) (spill-temps writes kinds roots :v128 level)
        (declare (ignore vdeep))
        (list :share :uses uses :defs nil :spill level :roots roots :consts consts :next (length consts)
              :opbase opbase :opnext opbase
              :temps (+ temps (if (find :field writes :key #'caar) 1 0))
              ;; a copy of a pool value goes through an XMM register before any plan holds one
              :vtemps (max vtemps (if consts 1 0))
              :ktemps ktemps
              :values (length reads) :loads loads :slots (+ opbase deep)))))

  (defun variant-spill-need (writes &optional (level 1))
    "what WRITES' plans need kept in the guest state's spill area (vec.lisp) under the spill at LEVEL:
     every static 128-bit value they read twice or more copied there first, so the pool is read once for
     each value; at level 0 that alone, their shared plans in registers as VARIANT-SHARE-NEED holds them;
     at level 1 also the fewest subplans they read again (SPILL-CHOOSE) that let the rest fit, each stored
     by its first reader and loaded back for the others; at level 2 (SPILL-TEMPS) every subplan read again
     so, and also each form's operands but the last, stored as computed and loaded back for it. (:share :uses :defs nil :spill LEVEL :roots :consts :next :opbase :opnext :temps
     :vtemps :ktemps :values :loads :slots), as VARIANT-SHARE-NEED's with what the spill adds; nil when the
     guest's state has no spill area, the host does not support spill loads and stores, a write is a call's or a trap's, or a plan has a
     result in an implicit register or a division (they take their operands' registers, as in
     VARIANT-SHARE-NEED)"
    (when (spill-applies-p writes)
      (multiple-value-bind (pwrites kinds uses roots reads consts loads shared opbase ktemps)
          (variant-spill-prep writes)
        (variant-spill-need-1 level pwrites kinds uses roots reads consts loads shared opbase ktemps))))

  (defun spill-fits-p (sp)
    "do the needs of spill SP fit the scratch registers, an instruction's share of the pool and the
     spill area?"
    (and sp
         (<= (getf (cdr sp) :temps) (rec-gen-nscratch)) (<= (getf (cdr sp) :vtemps) +rec-nvscratch+)
         (<= (getf (cdr sp) :ktemps) 7)
         (<= (getf (cdr sp) :values) +rec-pool-insn+) (<= (getf (cdr sp) :loads) +rec-pool-insn-loads+)
         (<= (getf (cdr sp) :slots) (rec-gen-spill-slots))))

  (defun uses-leaves-again (uses)
    "USES with each leaf of a general or XMM register read once: every reader loads it again where it lives"
    (mapcar (lambda (e) (if (and (eq (cadar e) :leaf) (member (kind-class (caar e)) '(:i64 :v128))) (cons (car e) 1) e)) uses))

  (defun variant-spill (writes)
    "the first level of the spill whose needs fit (SPILL-FITS-P): 0, the shared plans in their
     registers with the pool's values copied; 1, as few of the subplans read again as fit kept in the
     spill area too, with the leaves held for their next reader, else each loaded again where it is read
     (USES-LEAVES-AGAIN); 2, all of them and a form's operands too; else nil. Each level moves more to
     memory, and memory costs cycles: the least that fits is taken"
    (when (spill-applies-p writes)
      (multiple-value-bind (pwrites kinds uses roots reads consts loads shared opbase ktemps)
          (variant-spill-prep writes)
        (loop for (level us) in `((0 ,uses) (1 ,uses) (1 ,(uses-leaves-again uses)) (2 ,uses))
              for sp = (variant-spill-need-1 level pwrites kinds us roots reads consts loads shared opbase ktemps)
              when (spill-fits-p sp) return sp))))

  (defun spill-op-count (once spill)
    "about how many host operations SPILL (VARIANT-SPILL's of writes that are ONCE operations with each value
     computed once) writes: those, a store for each value kept in the spill area and a load for each time it is
     read again; at level 2 a store and a load for an operand of each form"
    (+ once
       (case (getf (cdr spill) :spill)
         (1 (loop for k in (getf (cdr spill) :spill-keys)
                  sum (or (cdr (assoc k (getf (cdr spill) :uses) :test #'equal)) 2)))
         (2 (* 2 once))
         (t 0))))

  (defun tree-has-room-p (tree-count)
    "is TREE-COUNT host operations, about four bytes each, within the code that one instruction may take?"
    (<= (* 4 tree-count) +rec-insn-max-bytes+))

  (defun trees-or-spill (writes &optional (tree-count (writes-op-count writes)) (once (writes-op-count writes t)))
    "-> how WRITES' plans are emitted, in the operand order bound, where their repeated subplans computed once do
     not fit the registers, and its host operations: nil, as trees (WRITES-OP-COUNT), or VARIANT-SPILL's
     (SPILL-OP-COUNT), the fewer of those that fit; :none when neither does. A tree computes a repeated subplan
     again at each reader, and where the readers repeat too it multiplies: the PPU's fcmpu is 38 operations
     shared, 897 as trees. Trees longer than an instruction's code may be do not fit either: a plan of the
     R5900's FPU on PowerPC came to 1.2 million operations. The two counts are TREE-COUNT and ONCE, the same in every order"
    (let* ((trees (and (tree-has-room-p tree-count) (writes-trees-fit-p writes) tree-count))
           (spill (and (or (null trees) (> trees once)) (variant-spill writes)))
           (spilled (and spill (spill-op-count once spill))))
      (cond ((and trees (or (null spilled) (<= trees spilled))) (values nil trees))
            (spill (values spill spilled))
            (t :none))))

  (defun needs-bounds ()
    "what the map, the pool and the state give a variant, in the order of a need list (VARIANT-NEEDS)"
    (list (rec-gen-nscratch) +rec-nvscratch+ +rec-pool-insn+ +rec-pool-insn-loads+ (rec-gen-spill-slots)))

  (defun needs-over (needs)
    "how far need list NEEDS is past what the map, the pool and the state give, in thousandths: the sum,
     over each bound it passes, of the need over the bound; 0 when it fits"
    (loop for need in needs
          for have in (needs-bounds)
          when (> need have) sum (floor (* 1000 need) (max have 1))))

  (defun needs-before (a b)
    "is need list A nearer to fitting than B (NEEDS-OVER), then with fewer XMM scratch registers, then
     fewer general ones? Trees that hold fewer XMM but read the pool thousands of times, their subplans
     computed again at each reader, are not what keeps a variant interpreted when its shared plans are near"
    (let ((oa (needs-over a)) (ob (needs-over b)))
      (or (< oa ob)
          (and (= oa ob)
               (or (< (second a) (second b)) (and (= (second a) (second b)) (< (first a) (first b))))))))

  (defun variant-needs (variant)
    "what the variant's plans need, as the emitter would write them in the
     operand and write orders nearest to fitting (NEEDS-BEFORE):
     (general-scratch xmm-scratch pool-values pool-reads spill-slots)"
    (first (sort (loop for ws in (write-orders (third variant))
                       append (mapcar (lambda (o)
                                        (with-operand-order (o)
                                          (let ((*plan-temps-memo* (make-plan-temps-memo))
                                                (*operand-order-memo* (make-hash-table :test 'eq)))
                                            (variant-needs-1 (list* (first variant) (second variant) ws (cdddr variant))))))
                                      *operand-orders*))
                 #'needs-before)))

  (defun plan-pool-reads (plan)
    "how many literal-pool loads PLAN emits as a tree: its pool leaves and its flag tiles' control words"
    (+ (plan-count plan (lambda (p kind) (or (pool-leaf-p p kind) (plan-status-words p))))
       (plan-count plan (lambda (p kind) (declare (ignore kind)) (rest (plan-status-words p))))))

  (defun gen-vlow-bounce (bounce args okinds new-var emit)
    "when BOUNCE is true, emit (setq ca (rec-vlow a)) for each :v128 arg and return the bounced arg list"
    (if bounce
        (loop for a in args for k in okinds
              collect (if (and a (eq k :v128))
                          (let ((ca (funcall new-var 'u8)))
                            (funcall emit `(setq ,ca (rec-vlow ,a)))
                            ca)
                          a))
        args))

  (defun variant-needs-1 (variant)
    "VARIANT-NEEDS in the operand order bound: of the shared plans', the
     spill's (VARIANT-SPILL-NEED) and the trees', the nearest to fitting
     (NEEDS-BEFORE), in that order between equals; not the trees' when they
     read guest memory twice and another is there. As WRITES-FIT-P takes
     them, the trees' every read of the pool may be a value of its own"
    (let* ((writes (writes-pool-operands (third variant)))
           (reads (loop for w in writes sum (plan-pool-reads (cdr w))))
           (tree (list (writes-temps writes) (writes-temps writes :v128) reads reads 0))
           (share (variant-share-need (third variant)))
           (shared (and share (list (getf (cdr share) :temps) (getf (cdr share) :vtemps)
                                    (getf (cdr share) :values) (getf (cdr share) :loads) 0)))
           (spill (let ((levels (remove nil (list (variant-spill-need (third variant) 0)
                                                  (variant-spill-need (third variant) 1)
                                                  (variant-spill-need (third variant) 2)))))
                    (first (stable-sort (mapcar (lambda (sp) (list (getf (cdr sp) :temps) (getf (cdr sp) :vtemps)
                                                                   (getf (cdr sp) :values) (getf (cdr sp) :loads)
                                                                   (getf (cdr sp) :slots)))
                                                levels)
                                        #'needs-before))))
           (others (remove nil (list shared spill))))
      (first (stable-sort (if (and others (trees-reread-p writes)) others (append others (list tree)))
                          #'needs-before))))

  (defun rec-unfit-needs (insn variants)
    "what VARIANTS of INSN, none of which fits, need past what the map, the pool and the state give, as text:
     the needs of the one nearest to fitting (VARIANT-NEEDS)"
    (let* ((isel::*prove-isa* (insn-isa insn))
           (best (first (sort (mapcar #'variant-needs variants) #'needs-before)))
           (tree (loop for v in variants minimize (writes-op-count (third v))))
           (over (loop for need in best
                       for have in (needs-bounds)
                       for what in '("the map's ~D general scratch registers (needs ~D)"
                                     "the map's ~D scratch XMM (needs ~D)"
                                     "an instruction's ~D pool values (needs ~D)"
                                     "an instruction's ~D pool reads (needs ~D)"
                                     "the state's ~D spill slots (needs ~D)")
                       when (> need have) collect (format nil what have need))))
      (format nil "~{~A~^ and ~}"
              (or over (list (if (tree-has-room-p tree)
                                 "the map but as trees, which would read guest memory twice"
                                 (format nil "the map but as trees, of ~D host operations where ~D have room"
                                         tree (floor +rec-insn-max-bytes+ 4))))))))

  (defun rec-unfit-line (insn variants)
    "nil when a variant of INSN fits the map (or isel covers none); else the
     line that says the instruction stays interpreted, with what its variant
     nearest to fitting needs beside what the map and the pool give"
    (and variants (notany (fits-on (insn-isa insn)) variants)
         (format nil "rec ~(~A~) ~(~A~): covered by isel, no variant fits ~A: interpreted"
                 (insn-isa insn) (insn-name insn) (rec-unfit-needs insn variants))))

  (defun rec-left-out-line (insn variants)
    "nil when every variant of INSN fits the map, or none (REC-UNFIT-LINE says that); else the line that says how
     many of them its emitter leaves out: where only such a one's guards hold, the instruction is interpreted"
    (let ((out (remove-if (fits-on (insn-isa insn)) variants)))
      (and out (< (length out) (length variants))
           (format nil "rec ~(~A~) ~(~A~): covered by isel, ~D of ~D variants left out, not within ~A: interpreted there"
                   (insn-isa insn) (insn-name insn) (length out) (length variants) (rec-unfit-needs insn out)))))

  (defvar *rec-fit-tally* nil
    "(planned unfit less), what REC-SAY-UNFIT counts of the guest whose emitters are generated: its instructions with
     proved variants, those of them with none that fits, and those with one left out")

  (defun rec-say-unfit (insn variants &optional (say (lambda (line) (format t "~A~%" line))))
    "SAY (print) REC-UNFIT-LINE or REC-LEFT-OUT-LINE where the emitters are generated -> does a variant fit?"
    (let ((none (rec-unfit-line insn variants)) (less (rec-left-out-line insn variants)))
      (when (or none less) (funcall say (or none less)))
      (when (and variants *rec-fit-tally*)
        (setq *rec-fit-tally* (mapcar #'+ *rec-fit-tally* (list 1 (if none 1 0) (if less 1 0)))))
      (and variants (null none))))

  (defun rec-fit-summary (isa)
    "the line that sums *REC-FIT-TALLY* up for ISA; nil when every proved variant has its place"
    (destructuring-bind (planned unfit less) *rec-fit-tally*
      (and (< 0 (+ unfit less))
           (format nil "rec ~(~A~): of ~D instructions with proved plans ~D have none that fits, ~D have variants left out"
                   isa planned unfit less))))

  (defun variant-ops (writes)
    "the host operations the emitter of WRITES' plans writes, in order (in
     WRITES-ORDER's orders): a repeated subplan's once where VARIANT-SHARE
     shares (what a test of the emitted code expects)"
    (multiple-value-bind (order ordered fits plan) (writes-order writes)
      (declare (ignore fits))
      (with-operand-order (order) (variant-ops-1 ordered plan))))

  (defun variant-ops-1 (writes &optional (plan :compute))
    "VARIANT-OPS in the operand order bound, with :WHEN emitted between its
     condition and its conditional effect (matching GEN-PLAN's REC-COND-SKIP)"
    (let* ((plan (if (eq plan :compute) (writes-plan writes) plan))
           (pw (writes-pool-operands writes))
           (share (if (member plan '(nil :none)) nil (share-ensure-index plan pw)))
           (ordered-pw (isel::write-order pw))
           (fv-pairs (variant-flag-val-pairs ordered-pw share (flag-val-headroom pw ordered-pw share)))
           (skip-vals (mapcar #'second fv-pairs)))
      (if (member plan '(nil :none))
          (labels ((ops (p)
                     (cond ((null p) nil)
                           ((member (car p) '(:leaf :call)) nil)
                           ((eq (car p) :static) (append (ops (third p)) (ops (fourth p))))
                           ((and (eq (car p) :op) (eq (second p) :when))
                            (append (ops (fifth p)) (list :when) (ops (sixth p))))
                           ((member p skip-vals :test #'eq) nil)
                           ((shared-cc-info p)
                            (multiple-value-bind (inner-idx other-idx) (shared-cc-info p)
                              (declare (ignore other-idx))
                              (append (ops (nth inner-idx (cddddr p))) (list (third (second p))))))
                           (t (append (mapcan (lambda (o) (ops (second o))) (isel::ordered-operands p))
                                      (list (second p)))))))
            (mapcan (lambda (w) (ops (cdr w))) ordered-pw))
          (let* ((kinds (mapcar (lambda (w) (cons (car w) (plan-kind (car w) (cdr w)))) pw))
                 (s-ids (getf (cdr share) :ids))
                 (s-uses (getf (cdr share) :uses-ht))
                 (shared-p-fn (lambda (q k)
                                (let* ((pid (and s-ids (gethash q s-ids)))
                                       (kk (and pid (plan-kkey k pid)))
                                       (uses (and kk (gethash kk s-uses))))
                                  (and uses (> uses 1) t))))
                 (out nil))
            (isel::walk-shared
              pw (lambda (target) (cdr (assoc target kinds :test #'equal)))
              (lambda (p kind first args)
                (declare (ignore kind))
                (cond ((and first (eq (car p) :op) (eq (second p) :when))
                       (let ((after-cond (first args)))
                         (if (eq out after-cond)
                             (push :when out)
                             (let ((tail out))
                               (loop while (and tail (not (eq (cdr tail) after-cond)))
                                     do (setq tail (cdr tail)))
                               (if tail
                                   (setf (cdr tail) (cons :when after-cond))
                                   (push :when out))))))
                      ((and first (not (eq first :static)) (not (member (car p) '(:leaf :call)))
                            (not (member p skip-vals :test #'eq)))
                       (push (if (shared-cc-info p shared-p-fn) (third (second p)) (second p)) out)))
                out))
            (nreverse out)))))

  (defun rename-vars (alist tree)
    "TREE with every symbol key in ALIST ((old . new) ...) replaced, iterating over list tails"
    (cond ((symbolp tree) (let ((p (assoc tree alist :test #'eq))) (if p (cdr p) tree)))
          ((atom tree) tree)
          (t (let ((head nil) (tail nil) (cur tree))
               (loop while (consp cur)
                     do (let ((cell (list (rename-vars alist (car cur)))))
                          (if tail (rplacd tail cell) (setq head cell))
                          (setq tail cell))
                        (setq cur (cdr cur)))
               (when cur
                 (let ((rest (rename-vars alist cur)))
                   (if tail (rplacd tail rest) (setq head rest))))
               head))))

  (defun share-ensure-index (share writes)
    "Lazily attach EQ-keyed integer ID tables onto SHARE so GEN-PLAN-CORE avoids O(2^d) EQUAL on DAG subplans."
    (when (and share (not (getf (cdr share) :uses-ht)))
      (let* ((plans (append (mapcar #'cdr writes)
                            (mapcar #'cdar (getf (cdr share) :uses))
                            (mapcar #'cdr (getf (cdr share) :spill-keys))
                            (mapcar #'cdr (getf (cdr share) :roots))))
             (ids (or (getf (cdr share) :ids) (isel::plan-id-table plans)))
             (uses-ht (make-hash-table :test 'eql))
             (spill-ht (make-hash-table :test 'eql))
             (roots-ht (make-hash-table :test 'eql))
             (defs-ht (make-hash-table :test 'eql)))
        (dolist (e (getf (cdr share) :uses))
          (let ((id (gethash (cdar e) ids)))
            (when id (setf (gethash (plan-kkey (caar e) id) uses-ht) (cdr e)))))
        (dolist (k (getf (cdr share) :spill-keys))
          (let ((id (gethash (cdr k) ids)))
            (when id (setf (gethash (plan-kkey (car k) id) spill-ht) t))))
        (dolist (r (getf (cdr share) :roots))
          (let ((id (gethash (cdr r) ids)))
            (when id (setf (gethash (plan-kkey (car r) id) roots-ht) t))))
        (setf (getf (cdr share) :ids) ids
              (getf (cdr share) :uses-ht) uses-ht
              (getf (cdr share) :spill-ht) spill-ht
              (getf (cdr share) :roots-ht) roots-ht
              (getf (cdr share) :defs-ht) defs-ht)
        ;; the pool values' copies are the first definitions, made before any plan (no path), numbered as their slots
        (when (getf (cdr share) :spill)
          (dolist (x (getf (cdr share) :consts)) (declare (ignorable x)) (share-hold share nil)))))
    share)

  ;; What holds a value for its later readers (a pin, a store to its spill slot, a pool value's copy) is written where
  ;; the value is defined, before the readers are known, and only the static choices taken when the instruction is
  ;; translated say which of them come. So each such form ends in its definition's number (:held n), each read notes
  ;; the choices that lead from the definition to it (SHARE-READ), and SHARE-SETTLE puts the form under them.

  (defun share-reader-tests (path from)
    "the tests of the static choices that lead from the definition's place FROM to PATH, a tail of which it is (a
     run-time condition and a write left out under a test add none: the reader may come), :never where one is
     decided the other way on FROM already"
    (let ((tests nil))
      (loop for x on path
            until (eq x from)
            do (destructuring-bind (p branch) (car x)
                 (when (and (eq (car p) :static) (member branch '(1 2)))
                   (let ((known (find-if (lambda (e) (and (eq (car (first e)) :static) (equal (second (first e)) (second p))))
                                         from)))
                     (cond ((null known) (pushnew (if (= branch 1) (second p) `(not ,(second p))) tests :test #'equal))
                           ((/= (second known) branch) (return-from share-reader-tests :never)))))))
      tests))

  (defun share-hold (share path)
    "the number of a new definition at PATH, for the form that holds its value and for SHARE-READ"
    (let ((n (getf (cdr share) :held 0)))
      (setf (getf (cdr share) :held) (1+ n))
      (push (list n path) (getf (cdr share) :readers))
      n))

  (defun share-read (share n path)
    "definition N is read again at PATH"
    (let* ((e (assoc n (getf (cdr share) :readers))) (tests (share-reader-tests path (second e))) (readers (cdr e)))
      (unless (or (eq tests :never) (member tests (cdr readers) :test #'equal))
        (push tests (cdr readers)))))

  (defun share-settle (share forms)
    "FORMS, a variant's, each form that holds a value (:held n) under the tests of the readers it has: left out where
     it has none, as it is where one always comes"
    (labels ((settle (fs)
               (loop for f in fs
                     for held = (and (consp f) (member (car f) '(rec-pin rec-vpin rec-kpin rec-spill-out rec-wide-spill-out progn))
                                     (member :held f))
                     append (cond (held
                                   (let ((readers (cddr (assoc (second held) (getf (cdr share) :readers))))
                                         (form (subseq f 0 (- (length f) 2))))
                                     (cond ((null readers) nil)
                                           ((member nil readers) (list form))
                                           (t `((when (or ,@(mapcar (lambda (ts) (if (cdr ts) `(and ,@ts) (car ts))) readers))
                                                  ,form))))))
                                  ((and (consp f) (member (car f) '(if unless)))
                                   (list (list* (first f) (second f) (settle (cddr f)))))
                                  ((and (consp f) (eq (car f) 'progn)) (list (cons 'progn (settle (cdr f)))))
                                  (t (list f))))))
      (settle forms)))

  (defun gen-plan-core (plan kind want share path emit-op
                        &key share-want-p (share-kinds '(:i64 :v128 :k64)) post-root)
    "host-neutral plan emitter shared by genx86, gena64, and genrv64 -> (values forms root vars).
     Manages temporary variables, shared-subplan CSE/pinning/unpinning, level-1/level-2 spilling,
     :leaf (scalar, :space, :v128, :f32/:f64), :static choices, :when conditional effects, and
     root pin retention. EMIT-OP is called as (emit-op p kind want new-var emit operands node const-slot)
     for each host-specific :op node."
    (when share (share-ensure-index share (list (cons nil plan))))
    (let* ((forms nil) (vars nil) (n 0)
           (frames nil)
           (spill (and share (getf (cdr share) :spill)))
           (s-ids (and share (getf (cdr share) :ids)))
           (s-uses (and share (getf (cdr share) :uses-ht)))
           (s-spill (and share (getf (cdr share) :spill-ht)))
           (s-roots (and share (getf (cdr share) :roots-ht)))
           (s-defs (and share (getf (cdr share) :defs-ht)))
           (last-repeat nil))
      (labels ((emit (form) (push form forms))
               (const-slot (x)
                 (let ((slot (and spill (position x (getf (cdr share) :consts) :test #'equal))))
                   ;; its copy is the definition of its slot's number (GEN-VARIANT-1)
                   (when slot (share-read share slot path))
                   slot))
               (new-var (type)
                 (let ((v (intern (format nil "V~D" (incf n)) :rec)))
                   (push (cons v type) vars)
                   v))
               (operands (p &optional fn)
                 (let* ((fn (or fn (lambda (c k) (node c k 255))))
                        (out (make-list (length (cddddr p))))
                        (order (isel::ordered-operands p))
                        (static (some (lambda (e) (member (second e) '(1 2))) path))
                        (stored nil))
                   (loop for (i c k) in order for at from 1
                         do (setq last-repeat nil)
                            (let ((v (funcall fn c k)))
                              (setf (nth i out) v)
                              (when (and (eql spill 2) (not static) v (< at (length order))
                                         (spill-operand-p c k (getf (cdr share) :roots) (not last-repeat)))
                                (let ((slot (getf (cdr share) :opnext)))
                                  (setf (getf (cdr share) :opnext) (+ slot (kind-slots k)))
                                  (push (spill-out-form slot k v) forms)
                                  (push (if (eq (kind-class k) :v128) `(rec-vtemp-free ,v 255) `(rec-temp-free ,v 255)) forms)
                                  (push (list i slot k) stored)))))
                   (dolist (e (reverse stored))
                     (destructuring-bind (i slot k) e
                       (let ((w (new-var 'u8)))
                         (push `(setq ,w ,(spill-in-form slot k)) forms)
                         (setf (nth i out) w))))
                   (dolist (e stored) (decf (getf (cdr share) :opnext) (kind-slots (third e))))
                   out))
               (leaf (x kind &optional (want 255))
                 (cond
                   ((eq kind :space)
                    (let ((v (new-var 'u64)))
                      (push `(setq ,v ,(if (integerp x) x 0)) forms)
                      v))
                   ((eq kind :v256)
                    (let ((v (new-var 'u8)) (c (new-var '(unsigned-byte 128))))
                      (push `(setq ,c (wrap 128 ,(or (wide-constant x) (error "no emitter for the 256-bit leaf ~S" x)))) forms)
                      (push `(setq ,v (rec-wide-const-in (ldb (byte 64 64) ,c) (ldb (byte 64 0) ,c))) forms)
                      v))
                   ((and (eq kind :v128) (> +rec-nvscratch+ 0))
                    (let ((v (new-var 'u8)))
                      (cond ((and (consp x) (eq (car x) :vreg))
                             (push `(setq ,v ,(second x)) forms))
                            ((and (consp x) (eq (car x) :reg))
                             (push `(setq ,v (rec-vec-in ,(second x))) forms))
                            ((and (consp x) (eq (car x) :slot))
                             (push `(setq ,v (rec-vslot-in (rec-state-off ,(second x)))) forms))
                            ((word0-slot-leaf-p x)
                             (let ((s (second (second x))))
                               (push `(setq ,v (rec-vslot-word0-in (rec-state-off ,s) (rec-state-width ,s))) forms)))
                            ((and (consp x) (eq (car x) :rf) (cddr x) (gen-join-parts (second x)))
                             (multiple-value-bind (lo hi gpr-p) (gen-join-parts (second x))
                               (push (if gpr-p
                                         `(setq ,v (rec-vjoin-in ,(third x) (rec-file-off ,hi ,(third x))))
                                         `(setq ,v (rec-vjoin-pair-in (rec-file-off ,lo ,(third x))
                                                                      (rec-file-off ,hi ,(third x)))))
                                     forms)))
                            ((and (consp x) (eq (car x) :rf) (cddr x) (gen-vec-file-p (second x)))
                             (push `(setq ,v (rec-vslot-in (rec-file-off ,(second x) ,(third x)))) forms))
                            ((and (consp x) (eq (car x) :rf) (cddr x))
                             (push `(setq ,v (rec-vstate-in (rec-file-off ,(second x) ,(third x)))) forms))
                            ((and (consp x) (keywordp (car x)))
                             (error "no emitter for the 128-bit leaf ~S" x))
                            ((const-slot x) (push `(setq ,v (rec-vstate-in (rec-spill-off ,(const-slot x)))) forms))
                            (t (let ((c (new-var '(unsigned-byte 128))))
                                 (push `(setq ,c (wrap 128 ,x)) forms)
                                 (push `(setq ,v (rec-vconst-in (ldb (byte 64 64) ,c) (ldb (byte 64 0) ,c) ,want))
                                       forms))))
                      v))
                   ((member kind '(:f32 :f64))
                    (let ((v (new-var 'u8)) (fw (if (eq kind :f32) 32 64))
                          (fbytes (if (eq kind :f32) 4 8)))
                      (cond ((and (consp x) (eq (car x) :fpr))
                             (push `(setq ,v (rec-fstate-in (+ (rec-fpr-off ,(second x))
                                                               ,(rec-low-part-off 8 fbytes)) ,fw)) forms))
                            ((and (consp x) (eq (car x) :slot))
                             (push `(setq ,v (rec-fstate-in (+ (rec-state-off ,(second x))
                                                               (rec-low-part-bits (rec-state-width ,(second x)) ,fw)) ,fw)) forms))
                            ((and (consp x) (eq (car x) :rf) (cddr x))
                             (push `(setq ,v (rec-fstate-in (+ (rec-file-off ,(second x) ,(third x))
                                                               (rec-low-part-bits (rec-file-width ,(second x)) ,fw)) ,fw)) forms))
                            ((and (consp x) (keywordp (car x)))
                             (error "no emitter for ~S leaf ~S" kind x))
                            (t (push `(setq ,v (rec-fconst-in ,fw (wrap ,fw ,x))) forms)))
                      v))
                   (t
                    (multiple-value-bind (expr type) (rec-scalar-leaf x kind want)
                      (let ((v (new-var type)))
                        (push `(setq ,v ,expr) forms)
                        v)))))
               (branch (p kind want)
                 (let ((saved forms))
                   (setq forms nil)
                   (let* ((r (and p (node p kind want))) (mine (nreverse forms)))
                     (setq forms saved)
                     (values mine r))))
               (node (p kind want)
                 (let* ((pid (and s-ids (gethash p s-ids)))
                        (kk (and pid (plan-kkey kind pid)))
                        (uses (and kk (member (kind-class kind) share-kinds) (not (eq (car p) :static))
                                   (not (pool-leaf-p p kind))
                                   (gethash kk s-uses)))
                        ;; under the spill a leaf is read again where it lives, held by no register
                        (shared (and uses (> uses 1) (not (and (eql spill 2) (eq (car p) :leaf)))))
                        (spilled (and shared
                                      (case spill
                                        (1 (gethash kk s-spill))
                                        (2 (and (member (kind-class kind) '(:i64 :v128))
                                                (not (eq (car p) :leaf))
                                                (not (gethash kk s-roots)))))))
                        (kdefs (and shared (gethash kk s-defs)))
                        (def (and kdefs
                                  (find-if (lambda (d)
                                             (or (null (second d)) (loop for x on path thereis (eq x (second d)))))
                                           kdefs))))
                   (when def (share-read share (fifth def) path))
                   (cond ((and spilled def)
                          (let ((v (new-var 'u8)))
                            (push `(setq ,v ,(spill-in-form (third def) kind)) forms)
                            (setq last-repeat t)
                            v))
                         (spilled
                          (let* ((frame (list nil nil))
                                 (r (progn (push frame frames)
                                           (prog1 (node-1 p kind want) (pop frames)))))
                            (dolist (du (nreverse (second frame)))
                              (let ((dk (car du)) (dr (cdr du)))
                                (push `(,(ecase (kind-class dk) (:v128 'rec-vunpin) (:k64 'rec-kunpin) (:i64 'rec-unpin)) ,dr) forms)
                                (push `(,(ecase (kind-class dk) (:v128 'rec-vtemp-free) (:k64 'rec-ktemp-free) (:i64 'rec-temp-free))
                                        ,dr ,(if (and r (eq (kind-class dk) (kind-class kind))) r 255))
                                      forms)))
                            ;; computed where no definition reaches (one made in a static choice's other
                            ;; branch, or in a branch before this place): this is the one of the readers after
                            ;; it, as WALK-SHARED counts them, in the slot the value has already
                            (let* ((old (first (gethash kk s-defs)))
                                   (slot (if old (third old) (getf (cdr share) :next)))
                                   (entry (list (cons kind p) path slot :spill (share-hold share path))))
                              (unless old (setf (getf (cdr share) :next) (+ slot (kind-slots kind))))
                              (push `(,@(spill-out-form slot kind r) :held ,(fifth entry)) forms)
                              (push entry (gethash kk s-defs))
                              (push entry (getf (cdr share) :defs)))
                            (setq last-repeat nil)
                            r))
                         (def
                          (when (not (equal (second def) path)) (setf (fourth def) nil))
                          (when (fourth def)
                            (decf (fourth def))
                            (when (= (fourth def) 0)
                              (let ((outer (find-if (lambda (f) (member kk (first f) :test #'eql)) frames :from-end t)))
                                (if outer
                                    (progn
                                      (setf (fourth def) nil)
                                      (push (cons kind (third def)) (second outer)))
                                    (push `(,(ecase (kind-class kind) (:v128 'rec-vunpin) (:k64 'rec-kunpin) (:i64 'rec-unpin))
                                            ,(third def))
                                          forms)))))
                          (when (and shared frames) (push kk (first (first frames))))
                          (setq last-repeat t)
                          (third def))
                         (t
                          (let* ((frame (list nil nil))
                                 (r (progn (push frame frames)
                                           (prog1 (node-1 p kind (if (and shared (not share-want-p)) 255 want))
                                             (pop frames)))))
                            (dolist (du (nreverse (second frame)))
                              (let ((dk (car du)) (dr (cdr du)))
                                (push `(,(ecase (kind-class dk) (:v128 'rec-vunpin) (:k64 'rec-kunpin) (:i64 'rec-unpin)) ,dr) forms)
                                (push `(,(ecase (kind-class dk) (:v128 'rec-vtemp-free) (:k64 'rec-ktemp-free) (:i64 'rec-temp-free))
                                        ,dr ,(if (and r (eq (kind-class dk) (kind-class kind))) r 255))
                                      forms)))
                            (when (and shared frames) (push kk (first (first frames))))
                            ;; a definition of its own here too, where none reaches (above)
                            (when shared
                              (let ((entry (list (cons kind p) path r (1- uses) (share-hold share path))))
                                (push `(,(ecase (kind-class kind) (:v128 'rec-vpin) (:k64 'rec-kpin) (:i64 'rec-pin)) ,r
                                        :held ,(fifth entry))
                                      forms)
                                (push entry (gethash kk s-defs))
                                (push entry (getf (cdr share) :defs))))
                            (setq last-repeat nil)
                            r)))))
               (drop-use (p kind)
                 (let* ((pid (and s-ids (gethash p s-ids)))
                        (kk (and pid (plan-kkey kind pid)))
                        (uses (and kk (member (kind-class kind) share-kinds) (not (eq (car p) :static))
                                   (not (pool-leaf-p p kind))
                                   (gethash kk s-uses)))
                        (shared (and uses (> uses 1) (not (and (eql spill 2) (eq (car p) :leaf)))))
                        (spilled (and shared
                                      (case spill
                                        (1 (gethash kk s-spill))
                                        (2 (and (member (kind-class kind) '(:i64 :v128))
                                                (not (eq (car p) :leaf))
                                                (not (gethash kk s-roots)))))))
                        (kdefs (and shared (not spilled) (gethash kk s-defs)))
                        (def (and kdefs
                                  (find-if (lambda (d)
                                             (or (null (second d)) (loop for x on path thereis (eq x (second d)))))
                                           kdefs))))
                   (when def
                     (when (not (equal (second def) path)) (setf (fourth def) nil))
                     (when (fourth def)
                       (decf (fourth def))
                       (when (= (fourth def) 0)
                         (let ((outer (find-if (lambda (f) (member kk (first f) :test #'eql)) frames :from-end t)))
                           (if outer
                               (progn
                                 (setf (fourth def) nil)
                                 (push (cons kind (third def)) (second outer)))
                               (progn
                                 (push `(,(ecase (kind-class kind) (:v128 'rec-vunpin) (:k64 'rec-kunpin) (:i64 'rec-unpin))
                                         ,(third def))
                                       forms)
                                 (push `(,(ecase (kind-class kind) (:v128 'rec-vtemp-free) (:k64 'rec-ktemp-free) (:i64 'rec-temp-free))
                                         ,(third def) 255)
                                       forms)))))))))
               (shared-p (p kind)
                 (let* ((pid (and s-ids (gethash p s-ids)))
                        (kk (and pid (plan-kkey kind pid)))
                        (uses (and kk (member (kind-class kind) share-kinds) (not (eq (car p) :static))
                                   (not (pool-leaf-p p kind))
                                   (gethash kk s-uses))))
                   (and uses (> uses 1) t)))
               (node-1 (p kind want)
                 (cond
                   ((eq (car p) :leaf) (leaf (second p) kind want))
                   ((eq (car p) :static)
                    (let ((r (and (not (eq kind :effect)) (new-var 'u8))) (outer path))
                      (multiple-value-bind (fa ra) (progn (setq path (cons (list p 1) outer)) (branch (third p) kind want))
                        (multiple-value-bind (fb rb) (progn (setq path (cons (list p 2) outer)) (branch (fourth p) kind want))
                          (setq path outer)
                          (push `(if ,(second p)
                                     (progn ,@fa ,@(and r ra `((setq ,r ,ra))))
                                     (progn ,@fb ,@(and r rb `((setq ,r ,rb)))))
                                forms)))
                      r))
                   ((eq (second p) :when)
                    (let ((cr (node (fifth p) :i64 255))
                          (skip (new-var 'u32))
                          (outer path))
                      (push `(setq ,skip (rec-cond-skip ,cr)) forms)
                      (push `(rec-temp-free ,cr 255) forms)
                      (setq path (cons (list p 1) outer))
                      (node (sixth p) :effect 255)
                      (setq path outer)
                      (push `(rec-patch-rel32 ,skip) forms)
                      nil))
                   (t (let ((*rec-gen-drop-use* #'drop-use)
                            (*rec-gen-shared-p* #'shared-p))
                        (funcall emit-op p kind want #'new-var #'emit #'operands #'node #'const-slot))))))
        (let ((root (node plan kind want)))
          ;; a shared value that is this write's result: pinned to the commits
          (when (and share root)
            (dolist (d (getf (cdr share) :defs))
              (when (eq (third d) root)
                (setf (fourth d) nil)
                (share-read share (fifth d) (second d))
                (when (and forms (member (car (first forms)) '(rec-unpin rec-vunpin rec-kunpin)) (eq (second (first forms)) root))
                  (pop forms)))))
          (when post-root
            (setq root (funcall post-root root kind want #'new-var #'emit)))
          (values (nreverse forms) root (nreverse vars))))))

  (defun gen-variant (writes &optional cold-exact-p conservative-p early-trap)
    "-> the forms that emit the variant's WRITES ((target . plan) ...), the
     forms that count its registers, and its variables, its operands in
     WRITES-ORDER's order. A (:gpr-then n) write (a VR4300's high half from
     its new low half: src/isel/mipsi386.lisp) is planned and committed
     after the others' commits"
    (multiple-value-bind (order ordered fits plan) (writes-order writes)
      (declare (ignore fits))
      (with-operand-order (order) (gen-variant-1 ordered plan cold-exact-p conservative-p early-trap))))

  (defun call-after-trap-p (writes)
    "do WRITES hold a declared call (an atomic access has a keyword for its name) and trap conditions that read nothing
     it leaves (its result, a slot or a register file it writes)?"
    (let* ((call (find-if (lambda (w) (and (eq (caar w) :call) (not (keywordp (second (car w)))))) writes))
           (trap (find :trap writes :key #'caar))
           (info (and call (core:find-call (second (car call)) t)))
           (files (and info (core:call-writes-regs info)))
           (gpr (and files (find :gpr (core:find-regs (core:call-state-type info) nil) :key #'core::rf-role)))
           (gpr-p (and gpr (member (core::rf-name gpr) files :test #'core::same-name-p)))
           (names (and info (append (core:call-writes-slots info) files))))
      (labels ((reads-it (x)
                 (cond ((eq x :call-result) t)
                       ;; a plan names the general registers by :reg, the other files by their name
                       ((eq x :reg) gpr-p)
                       ((symbolp x) (and x (member x names :test #'core::same-name-p)))
                       ((consp x) (or (reads-it (car x)) (reads-it (cdr x)))))))
        (and call trap (not (reads-it (cdr trap)))))))

  (defun plan-far-access-p (p)
    "is the plan node P an access of memory that is not the guest's state: where the trap conditions hold its address
     may be any, and the host's memory ends"
    (and (consp (second p))
         (case (car (second p))
           (:mem t)
           (:smem (let ((m (and isel::*prove-isa* (core::find-mem isel::*prove-isa* nil)))) (null (getf m :slot)))))))

  (defvar *rmw-cas-loop-plans* (make-hash-table :test 'equal)
    "memoized (load-plan op-plan ne-plan) triples for host-neutral RMW CAS loops")

  (defun plan-subst-regs (p leaf)
    "host plan P, each leaf (:reg k) in it LEAF's of k"
    (cond ((and (consp p) (eq (car p) :leaf) (consp (second p)) (eq (car (second p)) :reg))
           (list :leaf (funcall leaf (second (second p)))))
          ((consp p) (cons (plan-subst-regs (car p) leaf) (plan-subst-regs (cdr p) leaf)))
          (t p)))

  (defun gen-rmw-cas-loop-plans (op width)
    "cover host-neutral (load-plan op-plan ne-plan) for CAS-loop RMW OP (:smax/:smin/:umax/:umin) at WIDTH"
    (let* ((key (list (rec-host-key) isel::*prove-isa* op width))
           (hit (gethash key *rmw-cas-loop-plans*)))
      (when hit (return-from gen-rmw-cas-loop-plans (values (first hit) (second hit) (third hit))))
      (let* ((host (rec-isel-host))
             (m (and isel::*prove-isa* (core::find-mem isel::*prove-isa* nil)))
             (wide-p (and m (getf m :space)))
             (load-raw (isel::host-memory-model
                        (if wide-p
                            (list 'core::wmem-read width '(:reg 0))
                            (list 'core::mem-read width '(:reg 0) :le))
                        host isel::*prove-isa*))
             (op-raw (ecase op
                       (:smax `(if (> (sext ,width (:reg 1)) (sext ,width (:reg 2))) (:reg 1) (:reg 2)))
                       (:smin `(if (< (sext ,width (:reg 1)) (sext ,width (:reg 2))) (:reg 1) (:reg 2)))
                       (:umax `(if (> (wrap ,width (:reg 1)) (wrap ,width (:reg 2))) (:reg 1) (:reg 2)))
                       (:umin `(if (< (wrap ,width (:reg 1)) (wrap ,width (:reg 2))) (:reg 1) (:reg 2)))))
             (ne-raw '(b2i (/= (:reg 1) (:reg 4)))))
        (isel::with-isel-host (host)
          (let ((isel::*uwidth-leaf* (lambda (x) (declare (ignore x)) 64)))
            (flet ((cov (e)
                     (multiple-value-bind (c p) (isel::cover-whole (isel::simp `(wrap 64 ,e)) :i64 nil (make-hash-table :test 'equal))
                       (unless (and c p) (error "gen-rmw-cas-loop-plans: host ~S could not cover ~S" (rec-host-key) e))
                       (plan-subst-regs p (lambda (k) (list :spill-u64 k))))))
              (let ((res (list (cov load-raw) (cov op-raw) (cov ne-raw))))
                (setf (gethash key *rmw-cas-loop-plans*) res)
                (values (first res) (second res) (third res)))))))))

  (defun gen-rmw-cas-loop-form (op wc width cond-r addr-r val-r)
    "emit host-neutral CAS-loop form for :smax/:smin/:umax/:umin using guest spill slots 0..4"
    (multiple-value-bind (lp op-p np) (gen-rmw-cas-loop-plans op width)
      (multiple-value-bind (lf lr lv) (gen-plan lp :i64 255)
        (multiple-value-bind (of or-r ov) (gen-plan op-p :i64 255)
          (multiple-value-bind (nf nr nv) (gen-plan np :i64 255)
            (flet ((wrap-let (vs &rest body)
                     `(let ,(mapcar (lambda (v) (list (car v) 0)) vs)
                        ,@(when vs `((declare ,@(mapcar (lambda (v) `(type ,(cdr v) ,(car v))) vs))))
                        ,@body)))
              (let ((loop-body
                      `(progn
                         ,(apply #'wrap-let lv `(,@lf (rec-spill-gpr-store ,lr (+ base 8)) (rec-temp-free ,lr +no-reg+)))
                         (setq loop-pos *rec-pos*)
                         (setq tmp (rec-spill-gpr-in 1))
                         (rec-spill-gpr-store tmp (+ base 32))
                         (rec-temp-free tmp +no-reg+)
                         ,(apply #'wrap-let ov `(,@of (rec-spill-gpr-store ,or-r (+ base 24)) (rec-temp-free ,or-r +no-reg+)))
                         (rec-emit-atomic-step #x24 ,wc 1 0 3)
                         ,(apply #'wrap-let nv `(,@nf (setq done (rec-cond-skip ,nr)) (rec-temp-free ,nr +no-reg+)
                                                 (rec-emit-jmp loop-pos) (rec-patch-rel32 done))))))
                `(let ((base *rec-spill-base*) (loop-pos 0) (done 0) (tmp 0))
                   (declare (type u32 base loop-pos done) (type u8 tmp))
                   (rec-spill-gpr-store ,addr-r base)
                   (rec-spill-gpr-store ,val-r (+ base 16))
                   (rec-temp-free ,val-r ,cond-r)
                   (rec-temp-free ,addr-r ,cond-r)
                   (setq *rec-blk-inline-flush* 1)
                   (rec-flush-dirty)
                   ,(if (eql cond-r 255)
                        `(progn
                           ,loop-body
                           (let ((res (rec-temp)))
                             (declare (type u8 res))
                             (rec-spill-gpr-load res (+ base 8))
                             (rec-load-hot)
                             (setq *rec-call-result* res)))
                        `(let ((res (rec-temp)))
                           (declare (type u8 res))
                           (rec-mov-imm res 0)
                           (let ((skip (rec-cond-skip ,cond-r)))
                             (declare (type u32 skip))
                             (rec-temp-free ,cond-r +no-reg+)
                             ,loop-body
                             (rec-spill-gpr-load res (+ base 8))
                             (rec-load-hot)
                             (rec-patch-rel32 skip))
                           (setq *rec-call-result* res)))))))))))

  (defun plan-fits-p (plan width)
    "does scalar PLAN leave a value of a slot of WIDTH bits, less than a whole number of bytes, with nothing above it?"
    (and (integerp width) (< 0 width 16) (/= width 8)
         (= (ash (plan-nonzero-mask plan) (- width)) 0)))

  (defun fits-store-write (writes)
    "the slot write of WRITES that REC-STATE-OUT-FITS commits, when the next instruction may take it from its register:
     no other write jumps over code (a trap, a call, a write under a condition, a store), else nil"
    (and (every (lambda (w) (and (member (caar w) '(:gpr :slot)) (not (then-write-p w)))) writes)
         (find-if (lambda (w) (and (eq (caar w) :slot) (eq (plan-kind (car w) (cdr w)) :i64) (plan-fits-p (cdr w) (third (car w)))))
                  writes)))

  (defun expr-nonzero-mask (expr widths)
    "conservative 64-bit mask of bits that canonical EXPR may set to 1, given child masks WIDTHS ((sym . mask) ...)"
    (let ((all #xFFFFFFFFFFFFFFFF))
      (labels ((walk (e)
                 (cond ((integerp e) (logand e all))
                       ((symbolp e) (or (cdr (assoc e widths)) all))
                       ((atom e) all)
                       ((member (car e) '(b2i bit-at)) 1)
                       ((and (eq (car e) 'bit-field) (= (length e) 4) (integerp (fourth e)))
                        (let ((w (fourth e))) (if (< w 64) (1- (ash 1 (max 0 w))) all)))
                       ((and (eq (car e) 'ldb) (= (length e) 3)
                             (consp (second e)) (eq (caadr e) 'byte) (integerp (second (second e))))
                        (let ((w (second (second e)))) (if (< w 64) (1- (ash 1 (max 0 w))) all)))
                       ((and (eq (car e) 'wrap) (= (length e) 3) (integerp (second e)))
                        (let ((w (second e)))
                          (logand (walk (third e)) (if (< w 64) (1- (ash 1 (max 0 w))) all))))
                       ((and (eq (car e) 'logand) (= (length e) 3))
                        (logand (walk (second e)) (walk (third e))))
                       ((and (member (car e) '(logior logxor)) (= (length e) 3))
                        (logior (walk (second e)) (walk (third e))))
                       ((and (eq (car e) 'ash) (= (length e) 3) (integerp (third e)))
                        (let ((k (third e)) (m (walk (second e))))
                          (if (>= k 0) (logand all (ash m k)) (ash m k))))
                       ((and (eq (car e) 'if) (= (length e) 4))
                        (logior (walk (third e)) (walk (fourth e))))
                       (t (let* ((isel::*uwidth-leaf*
                                   (lambda (x)
                                     (let ((m (and (symbolp x) (cdr (assoc x widths)))))
                                       (and m (integer-length m)))))
                                 (uw (isel::uwidth e)))
                            (if (and (integerp uw) (<= 0 uw 63)) (1- (ash 1 uw)) all))))))
        (walk expr))))

  (defun plan-nonzero-mask (p)
    "conservative 64-bit mask of bits scalar plan P may set to 1, derived from tile bodies"
    (let ((all #xFFFFFFFFFFFFFFFF))
      (case (car p)
        (:leaf (multiple-value-bind (n ok) (if (static-leaf-expr-p p) (static-const-eval (second p)) (values nil nil))
                 (if ok
                     (logand n all)
                     (let ((uw (isel::uwidth (second p))))
                       (if (and (integerp uw) (<= 0 uw 63)) (1- (ash 1 uw)) all)))))
        (:static (logior (plan-nonzero-mask (third p)) (plan-nonzero-mask (fourth p))))
        (:op
         (if (and (consp (second p)) (member (car (second p)) '(:cfout1 :ofout1 :cfout :ofout)))
             1
             (let ((tile (and (eq (third p) :i64) (safe-tile-of (second p)))) (values nil) (masks nil))
               (if (null tile)
                   all
                   (progn
                     (loop for x in (getf tile :params) for k in (fourth p) for c in (cddddr p)
                           do (multiple-value-bind (n ok) (if (static-leaf-expr-p c) (static-const-eval (second c)) (values nil nil))
                                (cond
                                  ((and ok (eq k :i64))
                                   (push (cons x (ldb (byte 64 0) n)) values))
                                  ((and ok (consp k) (eq (car k) :imm)
                                        (let ((w (second k)) (ext (third k)))
                                          (if (eq ext :zext)
                                              (and (<= 0 n) (< n (ash 1 w)))
                                              (and (<= (- (ash 1 (1- w))) n) (< n (ash 1 (1- w)))))))
                                   (push (cons x n) values))
                                  (t
                                   (push (cons x (if (eq k :i64) (plan-nonzero-mask c) all)) masks)))))
                     (expr-nonzero-mask (isel::simp (sublis values (getf tile :body))) masks))))))
        (t all))))

  (defun and-mask-tile (p slot-width)
    "if scalar plan P clears a subset of low-32 bits of one :i64 child PREV without zeroing bits 32..SLOT-WIDTH-1,
     return (values prev clear-mask-form is-const); else nil. Derived from host tile bodies (AND/BTR)."
    (when (and (consp p) (eq (car p) :op) (eq (third p) :i64))
      (let* ((okinds (fourth p)) (children (cddddr p))
             (non-static-i64 (loop for k in okinds for c in children for i from 0
                                   when (and (eq k :i64) (not (static-leaf-expr-p c))) collect i)))
        (when (= (length non-static-i64) 1)
          (let* ((vi (first non-static-i64))
                 (var (gensym "AV")))
            (multiple-value-bind (body senv) (tile-subst-body (second p) okinds children (list (cons vi var)))
              (when body
                (multiple-value-bind (u tw) (tile-unwrap-expr body 64)
                  (when (>= tw slot-width)
                    (cond
                      ;; (logand var mask) or (logand mask var)
                      ((and (consp u) (eq (car u) 'logand) (= (length u) 3))
                       (let* ((a (second u)) (b (third u))
                              (mexpr (cond ((eq (nth-value 0 (tile-unwrap-expr a tw)) var) b)
                                           ((eq (nth-value 0 (tile-unwrap-expr b tw)) var) a))))
                         (when mexpr
                           (multiple-value-bind (mv is-int) (static-expr-resolve mexpr senv)
                             (cond
                               (is-int
                                (let* ((full (1- (ash 1 slot-width)))
                                       (clr (logand (lognot mv) full)))
                                  (when (and (/= clr 0) (= (ash clr -32) 0))
                                    (values (nth vi children) clr t))))
                               ((and mv (<= slot-width 32))
                                (values (nth vi children) (simplify-lognot32-form mv) nil)))))))
                      ;; (dpb 0 (byte 1 pos) var)  [e.g. x86 BTR]
                      ((and (consp u) (eq (car u) 'dpb) (= (length u) 4) (eql (second u) 0)
                            (consp (third u)) (eq (car (third u)) 'byte) (eql (second (third u)) 1)
                            (eq (nth-value 0 (tile-unwrap-expr (fourth u) tw)) var))
                       (multiple-value-bind (pv is-int) (static-expr-resolve (third (third u)) senv)
                         (cond
                           ((and is-int (<= 0 pv 31))
                            (values (nth vi children) (ash 1 pv) t))
                           ((and pv (<= slot-width 32))
                            (values (nth vi children)
                                    `(let ((b (wrap 32 ,pv)))
                                       (declare (type u32 b))
                                       (if (< b 32) (wrap 32 (ash (the u32 1) b)) 0))
                                    nil)))))))))))))))

  (defun shift-left-tile (p)
    "if scalar plan P is a logical left-shift by a constant or static immediate, return (values inner sh-form is-int); else nil"
    (when (and (consp p) (eq (car p) :op) (eq (third p) :i64))
      (let* ((okinds (fourth p)) (children (cddddr p))
             (non-static-i64 (loop for k in okinds for c in children for i from 0
                                   when (and (eq k :i64) (not (static-leaf-expr-p c))) collect i)))
        (when (= (length non-static-i64) 1)
          (let* ((vi (first non-static-i64))
                 (var (gensym "SV")))
            (multiple-value-bind (body senv) (tile-subst-body (second p) okinds children (list (cons vi var)))
              (when body
                (multiple-value-bind (u tw) (tile-unwrap-expr body 64)
                  (when (and (>= tw 32) (consp u) (eq (car u) 'ash) (= (length u) 3)
                             (eq (nth-value 0 (tile-unwrap-expr (second u) tw)) var))
                    (multiple-value-bind (sv is-int) (static-expr-resolve (third u) senv)
                      (cond ((and is-int (<= 0 sv 31)) (values (nth vi children) sv t))
                            (sv (values (nth vi children) sv nil)))))))))))))

  (defun rmw-term-fits-mask-p (term clear-mask is-const)
    "does scalar plan TERM only set bits inside CLEAR-MASK (integer if IS-CONST, else static u32 form)?"
    (cond
      ((null term) t)
      (is-const
       (let ((tm (plan-nonzero-mask term)))
         (= (logand tm (lognot clear-mask)) 0)))
      (t
       (labels ((strip-wrap32 (e)
                  (if (and (consp e) (eq (car e) 'wrap) (= (length e) 3) (integerp (second e)) (>= (second e) 32))
                      (strip-wrap32 (third e))
                      e))
                (strip-sh (e)
                  (cond ((and (consp e) (member (car e) '(wrap sext)) (= (length e) 3) (integerp (second e)) (>= (second e) 5))
                         (strip-sh (third e)))
                        ((and (consp e) (eq (car e) 'logand) (= (length e) 3) (member (third e) '(31 63)))
                         (strip-sh (second e)))
                        ((and (consp e) (eq (car e) 'logand) (= (length e) 3) (member (second e) '(31 63)))
                         (strip-sh (third e)))
                        (t e))))
         (let ((cm (strip-wrap32 clear-mask)))
           (or
            ;; Term is (SAL inner sh) and clear-mask is (ash m0 sh) with nonzero(inner) subset of m0
            (multiple-value-bind (inner sh sh-int) (shift-left-tile term)
              (when (and inner (not sh-int)
                         (consp cm) (eq (car cm) 'ash) (= (length cm) 3)
                         (equal (strip-sh (third cm)) (strip-sh sh)))
                (multiple-value-bind (m0 ok) (static-const-eval (second cm))
                  (and ok (= (logand (plan-nonzero-mask inner) (lognot m0)) 0)))))
            ;; Term is (AND x static-mask) with static-mask matching clear-mask
            (when (and (consp term) (eq (car term) :op) (eq (third term) :i64))
              (let* ((okinds (fourth term)) (children (cddddr term))
                     (non-static (loop for k in okinds for c in children for i from 0
                                       when (and (eq k :i64) (not (static-leaf-expr-p c))) collect i)))
                (when (= (length non-static) 1)
                  (let ((var (gensym "MV")))
                    (multiple-value-bind (body senv)
                        (tile-subst-body (second term) okinds children (list (cons (first non-static) var)))
                      (when body
                        (multiple-value-bind (u tw) (tile-unwrap-expr body 64)
                          (when (and (>= tw 32) (consp u) (eq (car u) 'logand) (= (length u) 3))
                            (let ((m (cond ((eq (nth-value 0 (tile-unwrap-expr (second u) tw)) var) (third u))
                                           ((eq (nth-value 0 (tile-unwrap-expr (third u) tw)) var) (second u)))))
                              (when m
                                (multiple-value-bind (mv m-int) (static-expr-resolve m senv)
                                  (and (not m-int) mv (equal (strip-wrap32 mv) cm)))))))))))))))))))

  (defun or-tile-children (p)
    "if scalar plan P is a 2-operand bitwise-OR host tile, return (values left right); else nil"
    (when (and (consp p) (eq (car p) :op) (eq (third p) :i64))
      (let* ((okinds (fourth p)) (children (cddddr p))
             (i64-idxs (loop for k in okinds for i from 0 when (eq k :i64) collect i)))
        (when (= (length i64-idxs) 2)
          (let* ((a (gensym "OA")) (b (gensym "OB"))
                 (i0 (first i64-idxs)) (i1 (second i64-idxs))
                 (body (tile-subst-body (second p) okinds children (list (cons i0 a) (cons i1 b)))))
            (when body
              (multiple-value-bind (u w) (tile-unwrap-expr body 64)
                (when (and (>= w 32) (consp u) (eq (car u) 'logior) (= (length u) 3))
                  (multiple-value-bind (x wx) (tile-unwrap-expr (second u) 64)
                    (multiple-value-bind (y wy) (tile-unwrap-expr (third u) 64)
                      (when (and (>= wx 32) (>= wy 32)
                                 (or (and (eq x a) (eq y b)) (and (eq x b) (eq y a))))
                        (values (nth i0 children) (nth i1 children)))))))))))))

  (defun plan-rmw-leaf-steps (plan slot width)
    "if scalar PLAN for (:slot SLOT WIDTH) (1 <= WIDTH <= 64) is a bitwise RMW chain over (:leaf (:slot SLOT))
     modifying pairwise-disjoint subsets of bits 0..31, return ((mask-form . term-or-nil) ...); else nil"
    (when (and (integerp width) (> width 0) (<= width 64))
      (labels ((unwind (p)
                 (cond
                   ((and (consp p) (eq (car p) :leaf) (consp (second p))
                         (eq (car (second p)) :slot) (eq (second (second p)) slot))
                    (values t nil))
                   (t
                    ;; Case A: OR(AND(prev, ~M), T) or OR(T, AND(prev, ~M))
                    (multiple-value-bind (l r) (or-tile-children p)
                      (when l
                        (dolist (pair (list (cons l r) (cons r l)))
                          (multiple-value-bind (prev cm is-const) (and-mask-tile (car pair) width)
                            (when (and prev (rmw-term-fits-mask-p (cdr pair) cm is-const))
                              (multiple-value-bind (ok steps) (unwind prev)
                                (when ok
                                  (return-from unwind (values t (append steps (list (cons cm (cdr pair)))))))))))))
                    ;; Case B: AND/BTR(prev, ~M) alone (clears bits to 0)
                    (multiple-value-bind (prev cm is-const) (and-mask-tile p width)
                      (when prev
                        (multiple-value-bind (ok steps) (unwind prev)
                          (when ok
                            (return-from unwind (values t (append steps (list (cons cm nil)))))))))
                    (values nil nil)))))
        (multiple-value-bind (ok steps) (unwind plan)
          (when (and ok steps)
            (cond
              ((= (length steps) 1)
               ;; Single step: may have constant or static-expression mask
               (let* ((st (first steps)) (cm (car st)) (tm (cdr st)))
                 ;; Reject if term references intermediate chain (trivial for 1 step; may read (:slot slot) cleanly)
                 (declare (ignore tm))
                 (if (integerp cm) (list st) steps)))
              (t
               ;; Multiple steps: require all masks constant integers, pairwise disjoint, and no later step
               ;; reads a bit of SLOT modified by an earlier step
               (let ((seen 0))
                 (dolist (st steps steps)
                   (let ((cm (car st)) (tm (cdr st)))
                     (unless (and (integerp cm) (/= cm 0) (= (logand cm seen) 0))
                       (return-from plan-rmw-leaf-steps nil))
                     (when tm
                       (let ((rm (plan-slot-read-mask tm slot)))
                         (unless (and (integerp rm) (= (logand rm seen) 0))
                           (return-from plan-rmw-leaf-steps nil))))
                     (setq seen (logior seen cm))))))))))))

  (defun plan-rmw-tree-p (plan slot width)
    "does PLAN (directly or inside :STATIC arms) consist solely of RMW chains over (:leaf (:slot SLOT))?"
    (cond ((and (consp plan) (eq (car plan) :static))
           (and (plan-rmw-tree-p (third plan) slot width)
                (plan-rmw-tree-p (fourth plan) slot width)))
          (t (and (plan-rmw-leaf-steps plan slot width) t))))

  (defun plan-rmw-write-mask (plan slot width)
    "compile-time 32-bit bitmask form of bits written by RMW tree PLAN on (:slot SLOT WIDTH)"
    (cond ((and (consp plan) (eq (car plan) :static))
           (let ((a (plan-rmw-write-mask (third plan) slot width))
                 (b (plan-rmw-write-mask (fourth plan) slot width)))
             (if (equal a b) a `(if ,(second plan) ,a ,b))))
          (t
           (let ((steps (plan-rmw-leaf-steps plan slot width)) (acc 0))
             (dolist (st steps acc)
               (setq acc (combine-mask-forms acc (car st))))))))

  (defun plan-rmw-read-mask (plan slot width)
    "compile-time 32-bit bitmask form of bits of SLOT semantically read by RMW tree PLAN (excluding pass-through base)"
    (cond ((and (consp plan) (eq (car plan) :static))
           (let ((a (plan-rmw-read-mask (third plan) slot width))
                 (b (plan-rmw-read-mask (fourth plan) slot width)))
             (if (equal a b) a `(if ,(second plan) ,a ,b))))
          (t
           (let ((steps (plan-rmw-leaf-steps plan slot width)) (acc 0))
             (dolist (st steps acc)
               (when (cdr st)
                 (setq acc (combine-mask-forms acc (plan-slot-read-mask (cdr st) slot)))))))))

  (defvar *rec-note-slot-masks* nil
    "optional alist ((slot . tracked-u32-mask) ...) bound alongside *REC-NOTE-SLOTS* by DEFINE-REC-EMITTERS")

  (defun plan-root-shared-p (plan share)
    "is PLAN itself a shared node (used by another write or twice in the variant)?"
    (when share
      (let* ((ids (getf (cdr share) :ids))
             (uses (getf (cdr share) :uses-ht))
             (pid (and ids (gethash plan ids)))
             (kk (and pid (plan-kkey :i64 pid))))
        (and kk (> (or (gethash kk uses) 0) 1)))))

  (defun rmw-flag-write-p (w)
    "is write W ((:slot s width) . plan) a tracked slot with an RMW chain eligible for dead-field elision?"
    (let ((target (car w)) (plan (cdr w)))
      (and (not (rec-i386-p)) (fboundp 'rec-emit-or64) (fboundp 'rec-emit-mask-u32)
           (eq (car target) :slot)
           (member (second target) *rec-note-slots*)
           (eq (plan-kind target plan) :i64)
           (not (plan-same plan target))
           (plan-rmw-tree-p plan (second target) (third target))
           (let ((wm (plan-rmw-write-mask plan (second target) (third target)))
                 (tm (or (cdr (assoc (second target) *rec-note-slot-masks*)) #xFFFFFFFF)))
             (or (not (integerp wm)) (/= (logand wm tm) 0))))))

  (defun insn-can-exit-on-trap-p (insn)
    "may INSN raise a guest exception or write NPC in its canonical semantics?"
    (if (null insn)
        t
        (let* ((isa (insn-isa insn))
               (exc (core:find-exceptions isa nil))
               (exc-head (and exc (consp (core::exct-place exc)) (car (core::exct-place exc))))
               (ctrl (core:find-control isa nil))
               (npc-head (and ctrl (consp (getf ctrl :npc)) (car (getf ctrl :npc)))))
          (labels ((walk (x)
                     (cond ((or (atom x) (eq (car x) 'quote)) nil)
                           ((and (symbolp (car x))
                                 (or (string= (symbol-name (car x)) "RAISE")
                                     (and exc-head (eq (car x) exc-head))
                                     (and npc-head (eq (car x) npc-head))))
                            t)
                           (t (or (walk (car x)) (walk (cdr x)))))))
            (walk (isel::insn-canon insn))))))

  (defun canon-slot-read-mask (insn slot)
    "conservative 32-bit bitmask of bits of SLOT semantically read by INSN's canonical body (excluding DPB pass-through)"
    (if (null insn)
        #xFFFFFFFF
        (let ((isa (insn-isa insn)))
          (labels ((slot-ref-p (x env)
                     (or (and (consp x) (eq (car x) :rf) (null (cddr x)) (core::same-name-p (second x) slot))
                         (and (symbolp x) (eq (cdr (assoc x env)) :slot))))
                   (walk (e env)
                     (cond
                       ((atom e) (if (slot-ref-p e env) #xFFFFFFFF 0))
                       ((eq (car e) 'quote) 0)
                       ((slot-ref-p e env) #xFFFFFFFF)
                       ((and (eq (car e) :flag) (core::same-name-p (second e) slot))
                        (multiple-value-bind (w pos) (core:field-position isa e)
                          (if (and (integerp w) (integerp pos) (<= 0 pos 31) (> w 0))
                              (logand #xFFFFFFFF (ash (1- (ash 1 (min w 32))) pos))
                              #xFFFFFFFF)))
                       ((and (eq (car e) 'setf) (consp (cdr e)))
                        (let ((acc 0))
                          (loop for (p v) on (cdr e) by #'cddr do
                            (if (and (consp p) (eq (car p) :rf) (null (cddr p)) (core::same-name-p (second p) slot))
                                ;; Strip outer (dpb val (byte w pos) base) chains targeting this slot
                                (let ((cur v))
                                  (loop while (and (consp cur) (eq (car cur) 'dpb) (= (length cur) 4)) do
                                    (setq acc (logior acc (walk (second cur) env) (walk (third cur) env)))
                                    (setq cur (fourth cur)))
                                  (unless (slot-ref-p cur env)
                                    (setq acc (logior acc (walk cur env)))))
                                (progn
                                  (when (consp p)
                                    (dolist (arg (cond ((eq (car p) :rf) (cddr p))
                                                       ((eq (car p) :flag) (cdddr p))
                                                       (t (cdr p))))
                                      (setq acc (logior acc (walk arg env)))))
                                  (setq acc (logior acc (walk v env))))))
                          acc))
                       ((and (member (car e) '(let let*)) (listp (second e)))
                        (let ((acc 0) (nenv env))
                          (dolist (b (second e))
                            (let ((var (if (consp b) (first b) b))
                                  (init (and (consp b) (second b))))
                              (if (slot-ref-p init (if (eq (car e) 'let*) nenv env))
                                  (push (cons var :slot) nenv)
                                  (progn
                                    (when init (setq acc (logior acc (walk init (if (eq (car e) 'let*) nenv env)))))
                                    (push (cons var :other) nenv)))))
                          (dolist (f (cddr e) acc)
                            (setq acc (logior acc (walk f nenv))))))
                       ((and (eq (car e) 'bit-at) (= (length e) 3) (slot-ref-p (second e) env))
                        (multiple-value-bind (b ok) (static-const-eval (third e))
                          (if (and ok (<= 0 b 31)) (ash 1 b) #xFFFFFFFF)))
                       ((and (eq (car e) 'bit-field) (= (length e) 4) (slot-ref-p (second e) env))
                        (multiple-value-bind (pos ok1) (static-const-eval (third e))
                          (multiple-value-bind (w ok2) (static-const-eval (fourth e))
                            (if (and ok1 ok2 (<= 0 pos 31) (> w 0))
                                (logand #xFFFFFFFF (ash (1- (ash 1 (min w 32))) pos))
                                #xFFFFFFFF))))
                       ((and (eq (car e) 'logand) (= (length e) 3))
                        (cond ((slot-ref-p (second e) env)
                               (multiple-value-bind (m ok) (static-const-eval (third e))
                                 (if ok (logand m #xFFFFFFFF) #xFFFFFFFF)))
                              ((slot-ref-p (third e) env)
                               (multiple-value-bind (m ok) (static-const-eval (second e))
                                 (if ok (logand m #xFFFFFFFF) #xFFFFFFFF)))
                              (t (logior (walk (second e) env) (walk (third e) env)))))
                       ((member (car e) '(when unless cond case ecase))
                        (walk (cl-control-desugar-1 e) env))
                       (t (let ((acc 0))
                            (dolist (x (cdr e) acc) (setq acc (logior acc (walk x env)))))))))
            (walk (cons 'progn (isel::insn-canon insn)) nil)))))

  (defun canon-slot-must-write-mask (insn slot)
    "32-bit bitmask of bits of SLOT unconditionally overwritten on every path of INSN's canonical body"
    (if (null insn)
        0
        (let ((isa (insn-isa insn)))
          (labels ((dpb-mask (v)
                     (let ((acc 0) (cur v))
                       (loop while (and (consp cur) (eq (car cur) 'dpb) (= (length cur) 4)
                                        (consp (third cur)) (eq (car (third cur)) 'byte))
                             do (multiple-value-bind (w ok1) (static-const-eval (second (third cur)))
                                  (multiple-value-bind (p ok2) (static-const-eval (third (third cur)))
                                    (when (and ok1 ok2 (<= 0 p 31) (> w 0))
                                      (setq acc (logior acc (logand #xFFFFFFFF (ash (1- (ash 1 (min w 32))) p)))))))
                                (setq cur (fourth cur)))
                       acc))
                   (walk (e)
                     (cond
                       ((or (atom e) (eq (car e) 'quote)) 0)
                       ((eq (car e) 'progn)
                        (reduce #'logior (cdr e) :key #'walk :initial-value 0))
                       ((member (car e) '(let let*))
                        (logior (reduce #'logior (mapcar (lambda (b) (if (consp b) (walk (second b)) 0)) (second e))
                                        :initial-value 0)
                                (reduce #'logior (cddr e) :key #'walk :initial-value 0)))
                       ((member (car e) '(when unless cond case ecase))
                        (walk (cl-control-desugar-1 e)))
                       ((eq (car e) 'if)
                        (logior (walk (second e))
                                (if (= (length e) 4) (logand (walk (third e)) (walk (fourth e))) 0)))
                       ((eq (car e) 'setf)
                        (let ((acc 0))
                          (loop for (p v) on (cdr e) by #'cddr do
                            (setq acc (logior acc (walk v)))
                            (cond
                              ((and (consp p) (eq (car p) :rf) (null (cddr p)) (core::same-name-p (second p) slot))
                               (setq acc (logior acc (dpb-mask v))))
                              ((and (consp p) (eq (car p) :flag) (core::same-name-p (second p) slot))
                               (multiple-value-bind (w pos) (core:field-position isa p)
                                 (when (and (integerp w) (integerp pos) (<= 0 pos 31) (> w 0))
                                   (setq acc (logior acc (logand #xFFFFFFFF (ash (1- (ash 1 (min w 32))) pos)))))))))
                          acc))
                       (t 0))))
            (walk (cons 'progn (isel::insn-canon insn)))))))

  (defun plan-disjoint-or-terms (plan width)
    "if scalar PLAN for a WIDTH-bit slot (1 <= WIDTH <= 32) is a bitwise-OR tree of >=2 pairwise-disjoint
     sub-terms fitting in WIDTH bits, return ((mask . subplan) ...); else nil"
    (when (and (integerp width) (> width 0) (<= width 32))
      (let ((full (1- (ash 1 width))) (terms nil))
        (labels ((flatten (p)
                   (multiple-value-bind (l r) (or-tile-children p)
                     (if l
                         (progn (flatten l) (flatten r))
                         (push p terms)))))
          (flatten plan)
          (setq terms (nreverse terms))
          (when (>= (length terms) 2)
            (let ((seen 0) (out nil))
              (dolist (tm terms (nreverse out))
                (let ((m (plan-nonzero-mask tm)))
                  (when (or (= m 0) (/= (logand m (lognot full)) 0) (/= (logand m seen) 0))
                    (return-from plan-disjoint-or-terms nil))
                  (setq seen (logior seen m))
                  (push (cons m tm) out)))))))))

  (defun decomposable-flag-plan-p (plan width)
    "does PLAN (directly or inside :STATIC arms) contain a disjoint OR-tree eligible for per-bit elision?"
    (cond ((and (consp plan) (eq (car plan) :static))
           (or (decomposable-flag-plan-p (third plan) width)
               (decomposable-flag-plan-p (fourth plan) width)))
          (t (and (plan-disjoint-or-terms plan width) t))))

  (defun decomposable-flag-write-p (w)
    "is write W ((:slot s width) . plan) a tracked flag slot with a disjoint OR-tree plan eligible for per-bit elision?"
    (let ((target (car w)) (plan (cdr w)))
      (and (not (rec-i386-p)) (fboundp 'rec-emit-or64)
           (eq (car target) :slot)
           (member (second target) *rec-note-slots*)
           (eq (plan-kind target plan) :i64)
           (plan-fits-p plan (third target))
           (not (plan-same plan target))
           (decomposable-flag-plan-p plan (third target)))))

  (defun plan-term-heat-cost (plan skip-ht &optional (or-bonus 0))
    "estimate marginal cost of subplan PLAN (replacing nodes in SKIP-HT with a zero-cost leaf) for heatmap accounting"
    (let* ((host (rec-isel-host))
           (pc (and host (getf host :plan-cost)))
           (pruned (labels ((walk (p)
                              (cond ((or (null p) (atom p)) p)
                                    ((and skip-ht (gethash p skip-ht)) '(:leaf (:reg 0)))
                                    ((eq (car p) :op) (list* :op (second p) (third p) (fourth p) (mapcar #'walk (cddddr p))))
                                    ((eq (car p) :static) (list :static (second p) (walk (third p)) (walk (fourth p))))
                                    (t p))))
                     (walk plan)))
           (c (cond (pc (ignore-errors (funcall pc pruned :i64)))
                    (t (ignore-errors (isel::writes-tree-cost (list (cons '(:slot tmp 4) pruned)) #'plan-kind))))))
      (if (and (integerp c) (> c 0)) (+ c or-bonus) 0)))

  (defun fits-store-last (commit writes)
    "COMMIT, the forms of WRITES' commits, with that of FITS-STORE-WRITE last, so that no other comes between it and the
     next instruction"
    (if (fits-store-write writes)
        (flet ((it-p (x) (find 'rec-state-out-fits (flatten-symbols x))))
          (append (remove-if #'it-p commit) (remove-if-not #'it-p commit)))
        commit))

  (defun plan-contains-p (root target)
    "does plan tree ROOT contain subnode TARGET (by EQ)?"
    (cond ((eq root target) t)
          ((atom root) nil)
          ((eq (car root) :op) (some (lambda (c) (plan-contains-p c target)) (cddddr root)))
          ((eq (car root) :static) (or (plan-contains-p (third root) target) (plan-contains-p (fourth root) target)))
          (t nil)))

  (defun write-in-flag-vals-p (w flag-vals)
    "does write W contain a producer or consumer node of any entry in FLAG-VALS?"
    (and flag-vals
         (some (lambda (fv)
                 (or (plan-contains-p (cdr w) (first fv))
                     (plan-contains-p (cdr w) (second fv))))
               flag-vals)))

  (defun rmw-defines-shared-op-p (w order share)
    "does write W contain a shared node (:op or :leaf) in SHARE that is also used by a later write in ORDER?"
    (when share
      (let ((later (cdr (member w order :test #'eq)))
            (ids (getf (cdr share) :ids))
            (uses (getf (cdr share) :uses-ht)))
        (when (and later ids uses)
          (let ((seen (make-hash-table :test 'eql)))
            (labels ((mark (p)
                       (when (consp p)
                         (when (member (car p) '(:op :leaf))
                           (let ((pid (gethash p ids)))
                             (when (and pid (some (lambda (k) (> (or (gethash (plan-kkey k pid) uses) 0) 1))
                                                  '(:i64 :v128 :f64 :f32 :k64)))
                               (setf (gethash pid seen) t))))
                         (cond ((eq (car p) :op) (dolist (c (cddddr p)) (mark c)))
                               ((eq (car p) :static) (mark (third p)) (mark (fourth p))))))
                     (hit (p)
                       (when (consp p)
                         (let ((pid (gethash p ids)))
                           (when (and pid (gethash pid seen)) (return-from hit t)))
                         (cond ((eq (car p) :op) (some #'hit (cddddr p)))
                               ((eq (car p) :static) (or (hit (third p)) (hit (fourth p))))))))
              (mark (cdr w))
              (some (lambda (lw) (hit (cdr lw))) later)))))))

  (defun gen-variant-1 (writes &optional (plan :compute) cold-exact-p conservative-p early-trap (allow-fv-split t))
    "GEN-VARIANT in the operand order bound"
    (let* ((writes (writes-pool-operands writes))
           (calls (remove-if-not (lambda (w) (eq (caar w) :call)) writes))
           (arg-writes (and calls
                            (sort (copy-list (remove-if-not (lambda (w) (eq (caar w) :call-arg)) writes))
                                  #'< :key (lambda (w) (third (car w))))))
           (rest-writes (if calls
                            (remove-if (lambda (w) (member (caar w) '(:call :call-arg))) writes)
                            writes))
           (main (remove-if #'then-write-p rest-writes))
           (single (and (not calls) (= (count :gpr main :key #'caar) 1) (null (remove :gpr main :key #'caar))
                        (member (plan-kind (car (first main)) (cdr (first main))) '(:i64 :v128))))
           (main-non-store (remove :store main :key #'caar))
           (stores (loop for w in writes sum (plan-count (cdr w) #'space-store-p)))
           (orig-order (writes-tests-first
                        (append main-non-store
                                (remove-if-not (lambda (w) (eq (caar w) :store)) main)
                                (remove-if-not #'then-write-p rest-writes))))
           (orig-plan (if (eq plan :compute) (writes-plan writes) plan))
           (orig-share (if (eq orig-plan :none) nil (share-ensure-index orig-plan writes)))
           (orig-spilled-p (and (consp orig-share) (getf (cdr orig-share) :spill)))
           ;; Detect flag/value reuse pairs on original write order first so RMW flag producers (e.g. XER.CA in
           ;; ADDIC/ADDC/SUBFC) retain single-op flag/value fusion when live while still allowing dead-flag elision!
           (orig-fv (variant-flag-val-pairs orig-order orig-share (flag-val-headroom writes orig-order orig-share)))
           (defer-flag-p (lambda (w)
                           (and (not calls)
                                (or (decomposable-flag-write-p w)
                                    (and (rmw-flag-write-p w) (rmw-defines-shared-op-p w orig-order orig-share)))
                                (not (write-in-flag-vals-p w orig-fv)))))
           (cand-order (writes-tests-first
                        (append (remove-if defer-flag-p main-non-store)
                                (remove-if-not defer-flag-p main-non-store)
                                (remove-if-not (lambda (w) (eq (caar w) :store)) main)
                                (remove-if-not #'then-write-p rest-writes))))
           (cand-reordered-p (not (equal cand-order orig-order)))
           (cand-plan (and cand-reordered-p (writes-plan cand-order)))
           (cand-spilled-p (and (consp cand-plan) (getf (cdr cand-plan) :spill)))
           (reordered-p (and cand-reordered-p
                             (not (eq cand-plan :none))
                             (or (not cand-spilled-p) orig-spilled-p (eq orig-plan :none))))
           (order (if reordered-p cand-order orig-order))
           (share (if reordered-p
                      (share-ensure-index cand-plan cand-order)
                      orig-share))
           ;; a trap condition (isel's (:trap) write): its value's register once its plan ran,
           ;; its register class (:i64 or :v128), and where its test's jump to the cold/interpreter way is
           (trap (and (find :trap writes :key #'caar) t)) (trap-root nil) (trap-kind :i64) (trap-tested nil)
           ;; what the tests of single registers (isel's (:trap R) writes) that were written here have found, or'ed
           (tests-root (and (find-if #'register-test-p writes) (gensym "TESTS")))
           (trap-check (lambda ()
                         (cond ((not (eq trap-kind :v128)) `(rec-trap-check ,trap-root))
                               (tests-root `(rec-vtrap-check (rec-vtrap-or ,tests-root ,trap-root)))
                               (t `(rec-vtrap-check ,trap-root)))))
           (slow (and trap (gensym "SLOW")))
           (slow2 (and trap *rec-gen-store-watch* (find :store writes :key #'caar) (gensym "SLOW2")))
           (use-cold (and trap (gensym "TCOLD")))
           ;; the queue's kind: the cold end's first case, those behind a next case, or the interpreter
           (cold-kind (cond ((null cold-exact-p) 0) ((integerp cold-exact-p) (+ 1 (* 8 cold-exact-p))) (t 1)))
           (pre-dirty (and trap (gensym "PD")))
           (pre-vdirty (and trap (gensym "PVD")))
           (pre-fp (and trap (gensym "PFP")))
           ;; a host form that traps itself where the instruction's conditions hold (x86's DIV: isel's
           ;; :traps tiles) runs only once they are tested: the trap condition's plan first, and its test
           ;; (EARLY). They come before the call too where they read nothing that it leaves (CALL-TRAP): an
           ;; instruction that traps does not make it
           (call-trap (call-after-trap-p writes))
           (early (and trap
                       (or early-trap call-trap
                           (some (lambda (w)
                                   (> (plan-count (cdr w) (lambda (p kind)
                                                            (declare (ignore kind))
                                                            (and (eq (car p) :op)
                                                                 (or (host-tile-traps-p (second p))
                                                                     (plan-far-access-p p)))))
                                      0))
                                 writes))))
           (has-gpr-write (and (> (length main) 1) (some (lambda (w) (eq (caar w) :gpr)) main)))
           (flag-vals (variant-flag-val-pairs order share (flag-val-headroom writes order share)))
           (fv-split-w (and allow-fv-split (not trap) (not calls) flag-vals
                            (not (and share (getf (cdr share) :spill)))
                            (find-if (lambda (w)
                                       (and (rmw-flag-write-p w)
                                            (not (then-write-p w))
                                            (not (plan-root-shared-p (cdr w) share))
                                            (some (lambda (fv) (plan-contains-p (cdr w) (first fv))) flag-vals)))
                                     main-non-store)))
           (decomposed-temps 0)
           (staged 0)
           (emit nil) (commit nil) (vars nil))
      ;; the hook of a space held in the state (DEFMEM :slot) hears of one store an instruction; the wide
      ;; space's (DEFMEM :space with no :slot: A64's STP and ST1-ST4) does nothing, so any number is taken
      (when (and (> stores 1)
                 (let ((m (and isel::*prove-isa* (core::find-mem isel::*prove-isa* nil))))
                   (not (and m (getf m :space) (null (getf m :slot))))))
        (error "a variant stores ~D times into a declared space with a write hook (~S's): one hook call an ~
                instruction" stores isel::*prove-isa*))
      (when (> (length calls) 1)
        (error "a variant makes ~D calls: at most one defcall per instruction" (length calls)))
      (labels ((emit-write (w &key no-commit)
                 (let* ((target (car w)) (raw-plan (cdr w))
                        (w0-p (and (not no-commit) (> +rec-nvscratch+ 0) (word0-slot-write-p target raw-plan)))
                        (plan (if w0-p (fifth raw-plan) raw-plan))
                        (kind (if w0-p :v128 (plan-kind target raw-plan)))
                        (effect (eq kind :effect))
                        (share (and (not (then-fresh-p w order)) share))
                        ;; a register's test is left out where the block knows its lanes
                        (test (register-test-p w))
                        (same (if test `(rec-vknown-p ,(second target)) (and (not effect) (not w0-p) (plan-same plan target))))
                        (rmw-p (and (not test) (not no-commit) (not calls) (not (then-write-p w))
                                    (not (write-in-flag-vals-p w flag-vals))
                                    (not (plan-root-shared-p plan share))
                                    (not (and cand-reordered-p (not reordered-p)
                                              (rmw-defines-shared-op-p w order share)))
                                    (rmw-flag-write-p w)))
                        (decomp-p (and (not rmw-p) (not test) (not no-commit) (not trap) (not calls) (not (then-write-p w))
                                       (not (write-in-flag-vals-p w flag-vals))
                                       (not (and share (getf (cdr share) :spill)))
                                       (not (plan-root-shared-p plan share))
                                       (decomposable-flag-write-p w))))
                   (when rmw-p
                     (let* ((slot (second target)) (width (third target))
                            (off-form `(rec-state-off ,slot))
                            (acc (gensym "RA"))
                            (lmv (gensym "LM"))
                            (out-fn (if (and (<= width 32) (plan-fits-p plan width)) 'rec-state-out-fits 'rec-state-out))
                            (spilled-p (and share (getf (cdr share) :spill)))
                            (base-temps (store-watch-temps (if reordered-p order writes)
                                                           (if share (getf (cdr share) :temps) (writes-temps (if reordered-p order writes)))))
                            (live-defs (and share
                                            (remove-if-not (lambda (d)
                                                             (and (eq (caar d) :i64)
                                                                  (not (eql (fourth d) 0))
                                                                  (not (eq (fourth d) :spill))))
                                                           (getf (cdr share) :defs))))
                            (prior-i64 (loop for pw in order until (eq pw w)
                                             count (and (not (member (caar pw) '(:store :sstore :call :call-arg)))
                                                        (not (then-write-p pw))
                                                        (not (register-test-p pw))
                                                        (eq (plan-kind (car pw) (cdr pw)) :i64)
                                                        (not (find (cdr pw) live-defs :key #'cdar :test #'eq)))))
                            (held-i64 (length live-defs))
                            (live-in (+ prior-i64 held-i64)))
                       (push (cons acc 'u8) vars)
                       (push (cons lmv 'u32) vars)
                       (labels ((strip-wrap32 (e)
                                  (if (and (consp e) (eq (car e) 'wrap) (= (length e) 3) (integerp (second e)) (>= (second e) 32))
                                      (strip-wrap32 (third e))
                                      e))
                                (always-in-p (root p)
                                  "does ROOT's code compute P whatever its static choices take?"
                                  (and (consp root)
                                       (or (eq root p)
                                           (and (eq (car root) :op) (some (lambda (c) (always-in-p c p)) (cddddr root))))))
                                (step-temps (p &optional own)
                                  "extra :i64 scratch regs needed to evaluate P given LIVE-DEFS already pinned in regs: one that
                                   no write before W has computed is worked out here (OWN: P is that one), beside its own"
                                  (cond
                                    ((null p) 0)
                                    ((null live-defs) (plan-temps p :i64))
                                    ((and (not own) (find p live-defs :key #'cdar :test #'eq))
                                     (if (loop for pw in order until (eq pw w) thereis (always-in-p (cdr pw) p))
                                         0
                                         (max 0 (1- (step-temps p t)))))
                                    ((eq (car p) :leaf) 1)
                                    ((eq (car p) :static) (max (step-temps (third p)) (step-temps (fourth p))))
                                    ((and (eq (car p) :op) (eq (third p) :i64))
                                     (let* ((cs (sort (loop for c in (cddddr p) for k in (fourth p)
                                                            when (eq k :i64) collect (step-temps c))
                                                      #'>))
                                            (su (loop for c in cs for i from 0 maximize (+ c i) into m finally (return (or m 0))))
                                            (extra (cond ((fixed-temps (second p)) (fixed-temps (second p)))
                                                         ((and (consp (second p)) (member (car (second p)) '(:cfout1 :ofout1))) 2)
                                                         (t 1))))
                                       (max su extra)))
                                    (t (plan-temps p :i64))))
                                (gen-sub (p spath)
                                  (multiple-value-bind (tf tr tv) (gen-plan p :i64 255 share spath)
                                    (let ((alist (mapcar (lambda (v) (cons (car v) (gensym (symbol-name (car v))))) tv)))
                                      (setq tf (rename-vars alist tf) tr (rename-vars alist tr)
                                            vars (append vars (mapcar (lambda (v) (cons (cdr (assoc (car v) alist)) (cdr v))) tv)))
                                      (when share
                                        (dolist (d (getf (cdr share) :defs))
                                          (let ((new (cdr (assoc (third d) alist)))) (when new (setf (third d) new)))))
                                      (values tf tr))))
                                (shifted-or-subterms (cm term)
                                  "if WIDTH <= 32 and TERM is (SAL inner sh) where inner has >=2 disjoint OR terms covering
                                   EXACTLY CM (no constant-0 cleared bits outside subterms), return (values sh sh-int subterms)"
                                  (when (and (<= width 32) term (fboundp 'rec-emit-shl64-imm))
                                    (multiple-value-bind (inner sh sh-int) (shift-left-tile term)
                                      (when inner
                                        (let ((ots (plan-disjoint-or-terms inner 32)))
                                          (when (and ots (>= (length ots) 2))
                                            (let* ((or-m (reduce #'logior ots :key #'car :initial-value 0))
                                                   (cm0 (strip-wrap32 cm))
                                                   (ok (cond
                                                         ((and sh-int (integerp cm))
                                                          (= (logand #xFFFFFFFF (ash or-m sh)) cm))
                                                         ((and (not sh-int) (consp cm0) (eq (car cm0) 'ash) (= (length cm0) 3))
                                                          (multiple-value-bind (m0 ok0) (static-const-eval (second cm0))
                                                            (and ok0 (= or-m m0) (rmw-term-fits-mask-p term cm nil))))
                                                         (t nil))))
                                              (when ok
                                                (values sh sh-int
                                                        (loop for (m0 . tp) in ots
                                                              collect (cons (if sh-int
                                                                                (logand #xFFFFFFFF (ash m0 sh))
                                                                                `(wrap 32 (ash ,m0 (wrap 8 ,sh))))
                                                                            tp)))))))))))
                                (emit-rmw-leaf (leaf-plan steps cur-path)
                                  (let* ((all-m (reduce #'combine-mask-forms steps :key #'car :initial-value 0))
                                         (case1-subs (and (not spilled-p) (= (length steps) 1) (<= width 32)
                                                          (multiple-value-list
                                                           (shifted-or-subterms (car (first steps)) (cdr (first steps))))))
                                         (case1-peak (and (third case1-subs)
                                                          (+ live-in
                                                             (max 2 (+ 1 (reduce #'max (third case1-subs)
                                                                                 :key (lambda (st) (step-temps (cdr st)))
                                                                                 :initial-value 0))))))
                                         (case1-ok (and case1-peak (<= case1-peak (rec-gen-nscratch))))
                                         (case3-peak (and (not spilled-p) (> (length steps) 1) (<= width 32)
                                                          (+ live-in 1
                                                             (reduce #'max steps
                                                                     :key (lambda (st) (if (cdr st) (step-temps (cdr st)) 0))
                                                                     :initial-value 0))))
                                         (case3-ok (and case3-peak (<= case3-peak (rec-gen-nscratch)))))
                                  (cond
                                    ;; Single-step shifted OR (e.g. CMPI/ADD.: LT/GT/EQ + XER.SO) on <=32-bit slot
                                    (case1-ok
                                     (setq decomposed-temps (max decomposed-temps (max 0 (- case1-peak base-temps))))
                                     (let* ((sh (first case1-subs)) (sh-int (second case1-subs)) (subterms (third case1-subs))
                                            (sv (gensym "SV")) (nd (gensym "OR"))
                                            (shv (and (not sh-int) (gensym "SH")))
                                            (all-sub (reduce #'combine-mask-forms subterms :key #'car :initial-value 0))
                                            (fpath (cons (list (list :static `(not (rec-field-dead-p ,off-form ,all-m))) 1) cur-path))
                                            (sub-forms nil))
                                         (push (cons sv 'u8) vars)
                                         (push (cons nd 'u8) vars)
                                         (when shv (push (cons shv 'u8) vars))
                                         (multiple-value-bind (full-tf full-tr) (gen-sub leaf-plan fpath)
                                           (dolist (st subterms)
                                             (let* ((sm (car st)) (tp (cdr st))
                                                    (tpath (cons (list (list :static `(not (rec-field-dead-p ,off-form ,sm))) 1) cur-path)))
                                               (multiple-value-bind (tf tr) (gen-sub tp tpath)
                                                 (push `(if (rec-field-dead-p ,off-form ,sm)
                                                            (setq *rec-field-dead* (+ *rec-field-dead* 1))
                                                            (progn
                                                              ,@tf
                                                              (if (= ,sv +no-reg+)
                                                                  (setq ,sv ,tr)
                                                                  (progn
                                                                    (setq ,nd (rec-dest-reg 255 ,sv ,tr 255))
                                                                    (rec-emit-or64 ,nd ,sv ,tr)
                                                                    (rec-temp-free ,sv ,nd)
                                                                    (rec-temp-free ,tr ,nd)
                                                                    (setq ,sv ,nd)))))
                                                       sub-forms))))
                                           (list
                                            `(progn
                                               (setq ,lmv 0)
                                               ,@(loop for (sm . nil) in subterms
                                                       collect `(unless (rec-field-dead-p ,off-form ,sm)
                                                                  (setq ,lmv (logior ,lmv ,sm))))
                                               (if (= ,lmv 0)
                                                   (setq *rec-field-dead* (+ *rec-field-dead* 1))
                                                   (if (= ,lmv ,all-sub)
                                                       (progn
                                                         ,@full-tf
                                                         (setq ,acc ,full-tr))
                                                       (progn
                                                         (setq ,sv +no-reg+)
                                                         ,@(nreverse sub-forms)
                                                         (setq ,acc (rec-state-in ,off-form ,width))
                                                         (rec-emit-mask-u32 ,acc ,acc (wrap 32 (lognot ,lmv)))
                                                         (unless (= ,sv +no-reg+)
                                                           ,@(if sh-int
                                                                 (when (> sh 0) `((rec-emit-shl64-imm ,sv ,sv ,sh)))
                                                                 `((setq ,shv (wrap 8 ,sh))
                                                                   (when (> ,shv 0) (rec-emit-shl64-imm ,sv ,sv ,shv))))
                                                           (rec-emit-or64 ,acc ,acc ,sv)
                                                           (rec-temp-free ,sv ,acc))))))))))
                                    ;; Multi-step RMW on <=32-bit slot (e.g. FPSCR FR/FI/FPRF/FEX/VX):
                                    ;; original fused plan when all live; combined mask-clear + live terms when partial!
                                    (case3-ok
                                     (setq decomposed-temps (max decomposed-temps (max 0 (- case3-peak base-temps))))
                                     (let* ((fpath (cons (list (list :static `(not (rec-field-dead-p ,off-form ,all-m))) 1) cur-path))
                                            (step-forms nil))
                                       (multiple-value-bind (full-tf full-tr) (gen-sub leaf-plan fpath)
                                         (dolist (st steps)
                                           (let* ((sm (car st)) (tp (cdr st))
                                                  (tpath (cons (list (list :static `(not (rec-field-dead-p ,off-form ,sm))) 1) cur-path)))
                                             (if tp
                                                 (multiple-value-bind (tf tr) (gen-sub tp tpath)
                                                   (push `(if (rec-field-dead-p ,off-form ,sm)
                                                              (setq *rec-field-dead* (+ *rec-field-dead* 1))
                                                              (progn
                                                                ,@tf
                                                                (rec-emit-or64 ,acc ,acc ,tr)
                                                                (rec-temp-free ,tr ,acc)))
                                                         step-forms))
                                                 (push `(when (rec-field-dead-p ,off-form ,sm)
                                                          (setq *rec-field-dead* (+ *rec-field-dead* 1)))
                                                       step-forms))))
                                         (list
                                          `(progn
                                             (setq ,lmv 0)
                                             ,@(loop for (sm . nil) in steps
                                                     collect `(unless (rec-field-dead-p ,off-form ,sm)
                                                                (setq ,lmv (logior ,lmv ,sm))))
                                             (if (= ,lmv 0)
                                                 (setq *rec-field-dead* (+ *rec-field-dead* 1))
                                                 (if (= ,lmv ,all-m)
                                                     (progn
                                                       ,@full-tf
                                                       (setq ,acc ,full-tr))
                                                     (progn
                                                       (setq ,acc (rec-state-in ,off-form ,width))
                                                       (rec-emit-mask-u32 ,acc ,acc (wrap 32 (lognot ,lmv)))
                                                       ,@(nreverse step-forms)))))))))
                                    ;; Single-step RMW or :spill / scratch-tight fallback (0 extra temps, all-or-nothing)
                                    (t
                                     (let ((tpath (cons (list (list :static `(not (rec-field-dead-p ,off-form ,all-m))) 1) cur-path)))
                                       (multiple-value-bind (tf tr) (gen-sub leaf-plan tpath)
                                         (list `(if (rec-field-dead-p ,off-form ,all-m)
                                                    (setq *rec-field-dead* (+ *rec-field-dead* 1))
                                                    (progn ,@tf (setq ,acc ,tr))))))))))
                                (emit-rmw-tree (p cur-path)
                                  (if (and (consp p) (eq (car p) :static))
                                      (let ((fa (emit-rmw-tree (third p) (cons (list p 1) cur-path)))
                                            (fb (emit-rmw-tree (fourth p) (cons (list p 2) cur-path))))
                                        (list `(if ,(second p) (progn ,@fa) (progn ,@fb))))
                                      (emit-rmw-leaf p (plan-rmw-leaf-steps p slot width) cur-path))))
                         (let ((body-forms (emit-rmw-tree plan nil)))
                           (push `(progn (setq ,acc +no-reg+) ,@body-forms) emit)
                           (push `(unless (= ,acc +no-reg+)
                                    (,out-fn ,off-form ,width ,acc)
                                    (rec-temp-free ,acc 255))
                                 commit)
                           (return-from emit-write acc)))))
                   (when decomp-p
                     (setq decomposed-temps (max decomposed-temps 1))
                     (let* ((slot (second target)) (width (third target))
                            (slot-mask (1- (ash 1 width)))
                            (off-form `(rec-state-off ,slot))
                            (acc (gensym "FA"))
                            (s-ids (and share (getf (cdr share) :ids)))
                            (s-uses (and share (getf (cdr share) :uses-ht)))
                            (s-defs (and share (getf (cdr share) :defs-ht))))
                       (push (cons acc 'u8) vars)
                       (labels ((emit-or-leaf (leaf-plan or-terms cur-path)
                                  (let* ((term-users (make-hash-table :test 'eql))
                                         (node-by-id (make-hash-table :test 'eql))
                                         (hoist-nodes nil) (hoist-need 0) (hoist-ok t) (hoist-path nil)
                                         (hoist-forms nil) (skip-ht (make-hash-table :test 'eq))
                                         (or-bonus (if (rec-heat-p)
                                                       (plan-term-heat-cost
                                                        (list* :op (second leaf-plan) :i64 (fourth leaf-plan)
                                                               (loop for k in (fourth leaf-plan) for c in (cddddr leaf-plan)
                                                                     collect (if (eq k :i64) '(:leaf (:reg 0)) c)))
                                                        nil)
                                                       0))
                                         (tforms nil))
                                    (when s-ids
                                      (maphash (lambda (kk ds)
                                                 (declare (ignore kk))
                                                 (dolist (d ds)
                                                   (when (or (null (second d))
                                                             (loop for x on cur-path thereis (eq x (second d))))
                                                     (setf (gethash (cdar d) skip-ht) t))))
                                               s-defs)
                                      (dolist (tm or-terms)
                                        (let ((seen-tm (make-hash-table :test 'eq)))
                                          (labels ((scan (p)
                                                     (when (and (consp p) (not (gethash p seen-tm)))
                                                       (setf (gethash p seen-tm) t)
                                                       (when (eq (car p) :op)
                                                         (let* ((pid (gethash p s-ids))
                                                                (kk (and pid (plan-kkey :i64 pid)))
                                                                (uses (and kk (gethash kk s-uses))))
                                                           (when (and uses (> uses 1)
                                                                      (not (some (lambda (d)
                                                                                   (or (null (second d))
                                                                                       (loop for x on cur-path thereis (eq x (second d)))))
                                                                                 (gethash kk s-defs))))
                                                             (setf (gethash pid node-by-id) p)
                                                             (setf (gethash pid term-users)
                                                                   (logior (gethash pid term-users 0) (car tm)))))
                                                         (dolist (c (cddddr p)) (scan c)))
                                                       (when (eq (car p) :static)
                                                         (scan (third p)) (scan (fourth p))))))
                                            (scan (cdr tm)))))
                                      (maphash (lambda (pid need)
                                                 (when (> (logcount need) 1)
                                                   (cond ((= hoist-need 0)
                                                          (setq hoist-need need)
                                                          (push (gethash pid node-by-id) hoist-nodes))
                                                         ((= hoist-need need)
                                                          (push (gethash pid node-by-id) hoist-nodes))
                                                         (t (setq hoist-ok nil)))))
                                               term-users)
                                    (let ((hc 0))
                                      (when (and hoist-ok hoist-nodes)
                                        (setq hoist-path
                                              (cons (list (list :static `(not (rec-field-dead-p ,off-form ,hoist-need))) 1) cur-path))
                                        (setq hoist-nodes (sort hoist-nodes #'< :key (lambda (p) (plan-count p (lambda (x k) (declare (ignore x k)) t)))))
                                        (dolist (hn hoist-nodes)
                                          (when (rec-heat-p) (incf hc (plan-term-heat-cost hn skip-ht)))
                                          (setf (gethash hn skip-ht) t)
                                          (multiple-value-bind (hf hr hv) (gen-plan hn :i64 255 share hoist-path)
                                            (let ((alist (mapcar (lambda (v) (cons (car v) (gensym (symbol-name (car v))))) hv)))
                                              (setq hf (rename-vars alist hf) hr (rename-vars alist hr)
                                                    vars (append vars (mapcar (lambda (v) (cons (cdr (assoc (car v) alist)) (cdr v))) hv)))
                                              (dolist (d (getf (cdr share) :defs))
                                                (let ((new (cdr (assoc (third d) alist)))) (when new (setf (third d) new))))
                                              (setq hoist-forms (append hoist-forms hf))))))
                                      (when hoist-forms
                                        (push `(if (rec-field-dead-p ,off-form ,hoist-need)
                                                   ,(if (and (rec-heat-p) (> hc 0))
                                                        `(when (> *rec-heat-price* ,hc) (setq *rec-heat-price* (- *rec-heat-price* ,hc)))
                                                        nil)
                                                   (progn ,@hoist-forms))
                                              tforms))))
                                    (loop for tm in or-terms for tidx from 0 do
                                      (let* ((m (car tm)) (tp (cdr tm))
                                             (tpath (let ((self (list (list :static `(not (rec-field-dead-p ,off-form ,m))) 1)))
                                                      (if (and hoist-path (/= (logand m hoist-need) 0))
                                                          (cons self hoist-path)
                                                          (cons self cur-path))))
                                             (tc (if (rec-heat-p) (plan-term-heat-cost tp skip-ht (if (> tidx 0) or-bonus 0)) 0)))
                                        (multiple-value-bind (tf tr tv) (gen-plan tp :i64 255 share tpath)
                                          (let ((alist (mapcar (lambda (v) (cons (car v) (gensym (symbol-name (car v))))) tv)))
                                            (setq tf (rename-vars alist tf) tr (rename-vars alist tr)
                                                  vars (append vars (mapcar (lambda (v) (cons (cdr (assoc (car v) alist)) (cdr v))) tv)))
                                            (when share
                                              (dolist (d (getf (cdr share) :defs))
                                                (let ((new (cdr (assoc (third d) alist)))) (when new (setf (third d) new)))))
                                            (let ((nd (gensym "OR")))
                                              (push (cons nd 'u8) vars)
                                              (push `(if (rec-field-dead-p ,off-form ,m)
                                                         (progn
                                                           (setq *rec-field-dead* (+ *rec-field-dead* 1))
                                                           ,@(when (and (rec-heat-p) (> tc 0))
                                                               `((when (> *rec-heat-price* ,tc)
                                                                   (setq *rec-heat-price* (- *rec-heat-price* ,tc))))))
                                                         (progn
                                                           ,@tf
                                                           (if (= ,acc +no-reg+)
                                                               (setq ,acc ,tr)
                                                               (progn
                                                                 (setq ,nd (rec-dest-reg 255 ,acc ,tr 255))
                                                                 (rec-emit-or64 ,nd ,acc ,tr)
                                                                 (rec-temp-free ,acc ,nd)
                                                                 (rec-temp-free ,tr ,nd)
                                                                 (setq ,acc ,nd)))))
                                                    tforms))))))
                                    (nreverse tforms)))
                                (emit-flag-tree (p cur-path)
                                  (cond
                                    ((and (consp p) (eq (car p) :static))
                                     (let ((fa (emit-flag-tree (third p) (cons (list p 1) cur-path)))
                                           (fb (emit-flag-tree (fourth p) (cons (list p 2) cur-path))))
                                       (list `(if ,(second p) (progn ,@fa) (progn ,@fb)))))
                                    ((plan-disjoint-or-terms p width)
                                     (emit-or-leaf p (plan-disjoint-or-terms p width) cur-path))
                                    (t
                                     (multiple-value-bind (tf tr tv) (gen-plan p :i64 255 share cur-path)
                                       (let ((alist (mapcar (lambda (v) (cons (car v) (gensym (symbol-name (car v))))) tv)))
                                         (setq tf (rename-vars alist tf) tr (rename-vars alist tr)
                                               vars (append vars (mapcar (lambda (v) (cons (cdr (assoc (car v) alist)) (cdr v))) tv)))
                                         (when share
                                           (dolist (d (getf (cdr share) :defs))
                                             (let ((new (cdr (assoc (third d) alist)))) (when new (setf (third d) new)))))
                                         (append tf `((setq ,acc ,tr)))))))))
                         (let ((body-forms (emit-flag-tree plan nil)))
                           (push `(progn
                                    (setq ,acc +no-reg+)
                                    ,@body-forms
                                    (when (and (= ,acc +no-reg+) (not (rec-field-dead-p ,off-form ,slot-mask)))
                                      (setq ,acc (rec-const-in 0))))
                                 emit)
                           (push `(if (= ,acc +no-reg+)
                                      (setq *rec-field-dead* (+ *rec-field-dead* 1))
                                      (progn
                                        (rec-state-out-fits ,off-form ,width ,acc)
                                        (rec-temp-free ,acc 255)))
                                 commit)
                           (return-from emit-write acc)))))
                   (unless (eq same t)
                     (multiple-value-bind (forms root vs)
                         (gen-plan plan kind
                                   (cond (single
                                          (if (eq kind :v128) `(rec-vec-want ,(second target)) `(rec-gpr-want ,(second target))))
                                         ((and (not trap) (not calls) (not no-commit) (not same)
                                               (eq kind :v128) (eq (car target) :slot)
                                               (not (member (second target)
                                                            (writes-slot-reads (remove w order :test #'eq))
                                                            :test #'eq)))
                                          `(rec-vslot-want (rec-state-off ,(second target))))
                                         (t 255))
                                   share
                                   ;; a write left out under a static test: what it computes is not there for the others
                                   (and same (list (list plan :same))))
                       ;; one plan's variables apart from another's
                       (let ((alist (mapcar (lambda (v) (cons (car v) (gensym (symbol-name (car v))))) vs)))
                         (setq forms (rename-vars alist forms) root (rename-vars alist root)
                               vars (append vars (mapcar (lambda (v) (cons (cdr (assoc (car v) alist)) (cdr v))) vs)))
                         ;; the shared registers this plan made, under their new names for the plans after it
                         (when share
                           (dolist (d (getf (cdr share) :defs))
                             (let ((new (cdr (assoc (third d) alist)))) (when new (setf (third d) new)))))
                         (dolist (fv flag-vals)
                           (let ((new (and (third fv) (cdr (assoc (third fv) alist)))))
                             (when new (setf (third fv) new)))))
                         ;; A multi-target instruction with a :gpr commit may overwrite a hot GPR alias
                         ;; before a later commit reads it: stage (:leaf (:reg ...)) roots into fresh temps
                         (when (and has-gpr-write (not no-commit) (not (then-write-p w)) (eq kind :i64)
                                    (consp plan) (eq (car plan) :leaf) (consp (second plan)) (eq (car (second plan)) :reg))
                           (let ((sv (gensym "S")))
                             (push (cons sv 'u8) vars)
                             (setq forms (append forms `((setq ,sv (rec-temp)) (rec-mov ,sv ,root)))
                                   root sv
                                   staged (1+ staged))))
                         (when test
                           (setq forms (append forms `((setq ,tests-root (rec-vtrap-or ,tests-root ,root))
                                                       (rec-vknown-set ,(second target))))))
                         (let ((out (unless (or no-commit test)
                                    (if (eq kind :v128)
                                        (case (car target)
                                          (:gpr `((rec-vec-out ,(second target) ,root)
                                                  ,@(and *rec-gen-vknown* `((rec-vknown-clear ,(second target))))))
                                          (:slot (if w0-p
                                                     `((rec-vslot-word0-out (rec-state-off ,(second target)) ,(third target) ,root))
                                                     `((rec-vslot-out (rec-state-off ,(second target)) ,root))))
                                          (:rf (multiple-value-bind (lo hi gpr-p) (gen-join-parts (second target))
                                                 (cond
                                                   ((gen-vec-file-p (second target))
                                                    `((rec-vslot-out (rec-file-off ,(second target) ,(third target)) ,root)))
                                                   (gpr-p
                                                    `((rec-vjoin-out ,(third target) (rec-file-off ,hi ,(third target)) ,root)))
                                                   (lo
                                                    `((rec-vjoin-pair-out (rec-file-off ,lo ,(third target))
                                                                          (rec-file-off ,hi ,(third target)) ,root)))
                                                   (t
                                                    `((rec-vstate-out (rec-file-off ,(second target) ,(third target)) ,root))))))
                                          (:vout `((setq ,(second target) ,root)))
                                          (:trap (setq trap-root root trap-kind :v128) nil)
                                          (t (error "no emitter for the 128-bit target ~S" target)))
                                        (case (car target)
                                          ((:gpr :gpr-then :gpr-seq) `((rec-gpr-out ,(second target) ,root)))
                                          ;; a 32-bit word of a guest register wider than the host's (spui386.lisp)
                                          ((:word :word-then) `((rec-word-out ,(second target) ,root)))
                                          (:slot (let* ((sname (symbol-name (second target)))
                                                        (is-npc (and (not trap) (string= sname "NPC")))
                                                        (is-nnpc (and (not trap) (string= sname "NNPC")))
                                                        (has-nnpc (and is-npc
                                                                       (some (lambda (ww)
                                                                               (and (consp (car ww)) (eq (caar ww) :slot)
                                                                                    (string= (symbol-name (second (car ww))) "NNPC")))
                                                                             order)))
                                                        (note (and is-npc (plan-npc-note-form plan)))
                                                        (ekinds (cond
                                                                  (is-nnpc (insn-exit-kind-forms *rec-gen-cur-insn* plan t))
                                                                  ((and is-npc (not has-nnpc))
                                                                   (insn-exit-kind-forms *rec-gen-cur-insn* plan nil))
                                                                  (t nil))))
                                                   `(,(if note
                                                          `(rec-state-out (rec-state-off ,(second target)) ,(third target) ,root)
                                                          `(,(if (plan-fits-p plan (third target)) 'rec-state-out-fits 'rec-state-out)
                                                            (rec-state-off ,(second target)) ,(third target) ,root))
                                                     ,@(when note (list note))
                                                     ,@ekinds)))
                                          (:field `((rec-state-field-out (rec-state-off ,(second target)) ,(third target)
                                                                         ,(fourth target) ,root ,(if (cc-root-p plan) 1 0))))
                                          (:fpr `((rec-state-out (rec-fpr-off ,(second target)) 64 ,root)))
                                          (:rf `((rec-state-out (rec-file-off ,(second target) ,(third target))
                                                                (rec-file-width ,(second target)) ,root)))
                                          (:keep `((rec-keep ,(second target) ,root)))
                                          ;; a branch's goal in the state (guest.lisp, REC-PLANS-CONTROL-IN-STATE):
                                          ;; its slot the target, a static value of the fields and pc, where the
                                          ;; condition is 1
                                          (:goal (let ((skip (gensym "SKIP")))
                                                   `((let ((,skip (rec-cond-skip ,root)))
                                                       (declare (type u32 ,skip))
                                                       (rec-store-state-imm (rec-state-off ,(second target)) ,(third target)
                                                                            (wrap ,(third target) ,(fourth target)))
                                                       (rec-patch-rel32 ,skip)))))
                                          (:store nil)
                                          ;; no place: its value is tested (below)
                                          (:trap (setq trap-root root) nil)
                                          (t (error "no emitter for the target ~S" target)))))))
                         (if (and (not no-commit) (then-write-p w))
                             ;; after every other commit: its plan reads them
                             (let ((out (if (member (car target) '(:word-then :gpr-seq))
                                            ;; its result is dead once committed: the next word's plan may take it
                                            (append out `((rec-temp-free ,root 255)))
                                            out)))
                               (push (if same `(unless ,same ,@forms ,@out) `(progn ,@forms ,@out)) commit))
                             (let* ((slot-mask (and (eq kind :i64) (not w0-p)
                                                    (member (second target) *rec-note-slots*)
                                                    (case (car target)
                                                      (:field (ash (- (ash 1 (fourth target)) 1) (third target)))
                                                      (:slot (and (> (third target) 0) (<= (third target) 32)
                                                                  (- (ash 1 (third target)) 1))))))
                                    (dead (and slot-mask (null share) (null flag-vals)
                                               `(rec-field-dead-p (rec-state-off ,(second target)) ,slot-mask)))
                                    ;; a field or tracked slot whose commit is left out (emit.lisp) is not computed
                                    ;; either, when no other write reads what its plan computes (the variant shares
                                    ;; nothing and pairs no flag value)
                                    (skip (cond ((and same dead) `(or ,same ,dead)) (same same) (t dead))))
                               (push (if skip `(unless ,skip ,@forms) `(progn ,@forms)) emit)
                               (when out
                                 (push (cond ((and dead (eq (car target) :slot))
                                              (let ((body `(if ,dead
                                                               (setq *rec-field-dead* (+ *rec-field-dead* 1))
                                                               (progn ,@out))))
                                                (if same `(unless ,same ,body) body)))
                                             (same `(unless ,same ,@out))
                                             (t `(progn ,@out)))
                                       commit)))))
                       root))))
               (emit-trap-first ()
                 "the trap conditions' value and its test, before what may not run where they hold"
                 (when tests-root (error "~S: tests of single registers beside what may not run before its own" writes))
                 (emit-write (find :trap order :key #'caar))
                 (push `(setq ,slow ,(if (eq trap-kind :v128) `(rec-vtrap-check ,trap-root) `(rec-trap-check ,trap-root))) emit)
                 (push (if (eq trap-kind :v128) `(rec-vtemp-free ,trap-root 255) `(rec-temp-free ,trap-root 255)) emit)
                 (setq trap-tested t)))
        (when call-trap (emit-trap-first))
        (when calls
          (let* ((call-plan (cdr (first calls)))
                 (fn (second call-plan)))
            (if (core::atomic-mem-call-tag-p fn)
                (let* ((width (fourth call-plan))
                       (wc (- (integer-length width) 4))
                       (op (if (eq fn :rmw-mem) (fifth call-plan) :cas))
                       (cas-loop-p (member op '(:smax :smin :umax :umin)))
                       (need-slots (if cas-loop-p 3 2))
                       (uncond-p (and arg-writes (equal (cdr (first arg-writes)) '(:leaf 1))))
                       (emit-args (if uncond-p (cdr arg-writes) arg-writes))
                       (arg-roots (mapcar (lambda (w) (emit-write w :no-commit t)) emit-args))
                       (cond-r (if uncond-p 255 (first arg-roots)))
                       (rest-roots (if uncond-p arg-roots (cdr arg-roots))))
                  (when trap (error "gen-variant: (:call ~S) cannot coexist with (:trap)" fn))
                  (when (< (rec-gen-spill-slots) need-slots)
                    (error "gen-variant: (:call ~S) requires guest REC-SPILL (>= ~D slots)" fn need-slots))
                  (cond (cas-loop-p
                         (push (gen-rmw-cas-loop-form op wc width cond-r (first rest-roots) (second rest-roots)) emit))
                        ((eq op :cas)
                         (push `(rec-emit-atomic-mem #x24 ,wc ,cond-r ,(first rest-roots)
                                                     ,(second rest-roots) ,(third rest-roots))
                               emit))
                        (t
                         (let ((code (ecase op (:add #x25) (:and #x26) (:or #x27) (:xor #x28) (:swap #x29))))
                           (push `(rec-emit-atomic-mem ,code ,wc ,cond-r ,(first rest-roots) 255 ,(second rest-roots))
                                 emit)))))
                (let* ((arg-roots (mapcar (lambda (w) (emit-write w :no-commit t)) arg-writes))
                       (rbits (fourth call-plan))
                       (cinfo (core:find-call fn t))
                       (em (core:call-exit-mask cinfo))
                       (nargs (length arg-roots))
                       (padded (loop for i below 5 collect (or (nth i arg-roots) 255))))
                  (push `(rec-emit-call (entry-address ,fn) ,(if rbits 1 0)
                                        ,(if em `(rec-state-off ,(first em)) 0)
                                        ,(if em (second em) 0)
                                        ,nargs ,@padded ,(if (core:call-place cinfo) (+ (core:call-place cinfo) 1) 0))
                        emit)))))
        ;; the spill's copies of the pool's values, before any plan holds a register (vec.lisp)
        (when (and share (getf (cdr share) :spill))
          (loop for x in (getf (cdr share) :consts) for slot from 0
                do (let ((c (gensym "C")))
                     (push (cons c '(unsigned-byte 128)) vars)
                     (push `(progn (setq ,c (wrap 128 ,x))
                                   (rec-spill-const ,slot (ldb (byte 64 64) ,c) (ldb (byte 64 0) ,c))
                                   :held ,slot)
                           emit))))
        (let ((*rec-gen-store-slow* slow2)
              (*rec-gen-flag-vals* flag-vals))
          (when (and early (not trap-tested)) (emit-trap-first))
          (dolist (w (if early (remove :trap order :key #'caar) order))
            ;; the trap conditions are tested once every value is computed, before the first store; first,
            ;; where a host form would trap itself (EARLY), and their register is free again then
            (when (and trap (eq (caar w) :store) (not trap-tested))
              (push `(setq ,slow ,(funcall trap-check)) emit)
              (setq trap-tested t))
            (emit-write w))))
      (let* ((gpr-reads (remove-duplicates
                         (append (loop for w in writes
                                       when (and (member (caar w) '(:gpr-then :gpr-seq)) (eq (plan-kind (car w) (cdr w)) :i64))
                                         collect (second (car w))
                                       when (and (eq (caar w) :gpr) (eq (plan-kind (car w) (cdr w)) :i64)
                                                 (plan-same (cdr w) (car w)))
                                         collect (second (car w))
                                       when (and (eq (caar w) :rf) (gen-join (second (car w)))) collect (third (car w)))
                                 (mapcan (lambda (w) (plan-gprs (cdr w) (plan-kind (car w) (cdr w)) :i64)) writes))
                         :test #'equal))
             (gpr-writes (remove-duplicates
                          (loop for w in writes
                                when (and (eq (caar w) :gpr) (eq (plan-kind (car w) (cdr w)) :i64)
                                          (not (plan-same (cdr w) (car w))))
                                  collect (second (car w)))
                          :test #'equal))
             (gprs (remove-duplicates (append gpr-writes gpr-reads) :test #'equal))
             (vreads (remove-duplicates
                      (mapcan (lambda (w) (plan-gprs (cdr w) (plan-kind (car w) (cdr w)) :v128)) writes)))
             (vwrites (remove-duplicates
                       (loop for w in writes
                             when (and (eq (caar w) :gpr) (eq (plan-kind (car w) (cdr w)) :v128))
                               collect (second (car w)))))
             (vgprs (remove-duplicates (append vwrites vreads)))
             (w0-reads (remove-duplicates
                        (mapcan (lambda (w) (plan-word0-slots (cdr w) (plan-kind (car w) (cdr w)))) writes)))
             (w0-writes (remove-duplicates
                         (loop for w in writes
                               when (and (> +rec-nvscratch+ 0) (word0-slot-write-p (car w) (cdr w)))
                                 collect (second (car w)))))
             (w0-all (remove-duplicates (append w0-writes w0-reads)))
             (vconsts (and (> +rec-nvscratch+ 0)
                           (let ((seen (make-hash-table :test 'eq)))
                             (plan-vconst-counts
                              (mapcan (lambda (w) (plan-vconst-leaves (cdr w) (plan-kind (car w) (cdr w)) seen))
                                      writes)))))
             ;; the 128-bit state slots its plans read and write whole, as their offsets' forms: the slots by name,
             ;; and the elements of the files the guest's blocks may alias (*REC-GEN-VEC-FILES*)
             (vslot-reads (remove-duplicates
                           (append (mapcar (lambda (s) `(rec-state-off ,s))
                                           (set-difference
                                            (mapcan (lambda (w) (plan-slots (cdr w) (plan-kind (car w) (cdr w)) t)) writes)
                                            w0-all))
                                   (mapcar #'vec-file-off
                                           (mapcan (lambda (w) (plan-vec-file-elems (cdr w) (plan-kind (car w) (cdr w)) t))
                                                   writes)))
                           :test #'equal))
             (vslot-writes (remove-duplicates
                            (loop for w in writes
                                  when (and (eq (caar w) :slot) (eq (plan-kind (car w) (cdr w)) :v128))
                                    collect `(rec-state-off ,(second (car w)))
                                  when (and (eq (caar w) :rf) (gen-vec-file-p (second (car w)))
                                            (eq (plan-kind (car w) (cdr w)) :v128))
                                    collect (vec-file-off (car w)))
                            :test #'equal))
             (vslot-cond-writes (remove-duplicates
                                 (loop for w in writes
                                       when (and (eq (caar w) :slot) (eq (plan-kind (car w) (cdr w)) :v128)
                                                 (plan-same (cdr w) (car w)))
                                         collect `(rec-state-off ,(second (car w)))
                                       when (and (eq (caar w) :rf) (gen-vec-file-p (second (car w)))
                                                 (eq (plan-kind (car w) (cdr w)) :v128) (plan-same (cdr w) (car w)))
                                         collect (vec-file-off (car w)))
                                 :test #'equal))
             (vslots (remove-duplicates (append vslot-writes vslot-reads) :test #'equal))
             (vslot-bans (remove-duplicates
                          (append
                           (mapcar (lambda (s) `(rec-state-off ,s))
                                   (remove nil
                                           (mapcar #'v128-state-slot-base
                                                   (append
                                                    (mapcan (lambda (w) (plan-slots (cdr w) (plan-kind (car w) (cdr w)) nil)) writes)
                                                    (loop for w in writes
                                                          when (or (and (eq (caar w) :slot) (not (eq (plan-kind (car w) (cdr w)) :v128))
                                                                        (not (word0-slot-write-p (car w) (cdr w))))
                                                                   (eq (caar w) :field))
                                                            collect (second (car w)))))))
                           ;; narrow state slots accessed as non-vector scalar (e.g. cfc2/ctc2 on rspvco/vcc/vce)
                           (mapcar (lambda (s) `(rec-state-off ,s))
                                   (remove-if-not
                                    (lambda (s)
                                      (and isel::*prove-isa* (symbolp s)
                                           (let ((d (assoc (symbol-name s) (isel::guest-slots isel::*prove-isa*)
                                                           :key #'symbol-name :test #'string=)))
                                             (and d (<= (cdr d) 16)))))
                                    (append
                                     (mapcan (lambda (w) (plan-slots (cdr w) (plan-kind (car w) (cdr w)) nil)) writes)
                                     (loop for w in writes
                                           when (and (eq (caar w) :slot) (not (eq (plan-kind (car w) (cdr w)) :v128))
                                                     (not (word0-slot-write-p (car w) (cdr w))))
                                             collect (second (car w))))))
                           ;; an aliased file's element read or written other than whole stays in the state
                           (mapcar #'vec-file-off
                                   (append
                                    (mapcan (lambda (w) (plan-vec-file-elems (cdr w) (plan-kind (car w) (cdr w)) nil)) writes)
                                    (loop for w in writes
                                          when (and (eq (caar w) :rf) (gen-vec-file-p (second (car w)))
                                                    (not (eq (plan-kind (car w) (cdr w)) :v128)))
                                            collect (car w)))))
                          :test #'equal)))
        ;; a variant with no store: the test after its last plan
        (when (and trap (not trap-tested))
          (push `(setq ,slow ,(funcall trap-check)) emit))
        (when trap
          (setq vars (append vars (list (cons slow 'u32) (cons use-cold 'u8)
                                        (cons pre-dirty 'u64) (cons pre-vdirty 'u32) (cons pre-fp 'u32))
                             (and tests-root (list (cons tests-root 'u8)))
                             (and slow2 (list (cons slow2 'u32))))))
        (let ((live-emit
                (append (and trap
                             `((setq ,use-cold (if (and (= *rec-tcold-on* 1) (= *rec-aot* 0)
                                                        (<= (+ *rec-tcold-n* +rec-insn-tcolds+) +rec-tcold-max+))
                                                   1 0))
                               ,@(and slow2 `((setq ,slow2 0)))
                               ,@(and tests-root `((setq ,tests-root +no-reg+)))
                               (when (= ,use-cold 0) (rec-trap-begin))
                               (setq ,pre-dirty *rec-dirty* ,pre-vdirty *rec-vdirty* ,pre-fp *rec-fp-cur-word*)))
                        (if share (share-settle share (nreverse emit)) (nreverse emit))
                        (let ((commit (fits-store-last (nreverse commit) writes)))
                          (if share (share-settle share commit) commit))
                        ;; whether its tests held or a case behind it ran, what it read and wrote is known now
                        (and *rec-gen-vknown* *rec-gen-raises*
                             (mapcar (lambda (r) `(rec-vknown-set ,(second r))) (core:lanes-known-behind writes isel::*prove-isa*)))
                        (and calls '((rec-call-result-free)))
                        ;; the space's write hook, once the instruction's writes are in the state
                        (and (> stores 0) '((rec-space-store-check)))
                        ;; cold trap stub (deferred past exit, before pool) or inline fallback when full/AOT
                        (and trap
                             `((if (= ,use-cold 1)
                                   (rec-trap-queue ,slow insn ,(gen-step) ,pre-dirty ,pre-vdirty ,pre-fp ,cold-kind)
                                   (rec-trap-join ,slow insn ,(gen-step)))
                               ,@(and slow2
                                      `((when (/= ,slow2 0)
                                          (if (= ,use-cold 1)
                                              (rec-trap-queue ,slow2 insn ,(gen-step) ,pre-dirty ,pre-vdirty ,pre-fp ,cold-kind)
                                              (progn (rec-trap-begin) (rec-trap-join ,slow2 insn ,(gen-step)))))))))))
              (out-vars vars))
          (when fv-split-w
            (let* ((sw-slot (second (car fv-split-w)))
                   (sw-mask (plan-rmw-write-mask (cdr fv-split-w) sw-slot (third (car fv-split-w)))))
              (multiple-value-bind (dead-emit dead-notes dead-vars)
                  (gen-variant-1 (remove fv-split-w writes :test #'eq) :compute cold-exact-p conservative-p early-trap nil)
                (declare (ignore dead-notes))
                (setq live-emit `((if (rec-field-dead-p (rec-state-off ,sw-slot) ,sw-mask)
                                      (progn (setq *rec-field-dead* (+ *rec-field-dead* 1)) ,@dead-emit)
                                      (progn ,@live-emit)))
                      out-vars (append out-vars dead-vars)))))
        (values live-emit
                `(,@(and trap '((setq *rec-two-ways* 1)))
                  ,@(and (some (lambda (w) (> (plan-count (cdr w) (lambda (p kind) (declare (ignore p)) (eq kind :v256))) 0)) writes)
                         '((setq *rec-wide* 1)))
                  ,@(let ((bf (writes-block-feats writes)))
                      (when (/= bf 0) `((rec-note-feat ,bf))))
                  ,@(loop for w in writes
                          for tgt = (car w)
                          for form = (cond ((and (eq (car tgt) :slot) (pc-slot-name-p (second tgt)))
                                            (or (plan-self-loop-form (cdr w))
                                                (let ((rts (nth-value 1 (raw-npc-info *rec-gen-cur-insn*))))
                                                  (when rts
                                                    `(when (or ,@(mapcar (lambda (x) `(= (wrap 64 ,x) *rec-blk-start-pc*)) rts))
                                                       (rec-note-feat +rec-feat-self-loop+))))))
                                           ((and (eq (car tgt) :goal) (pc-slot-name-p (second tgt)))
                                            `(when (= (wrap 64 ,(fourth tgt)) *rec-blk-start-pc*)
                                               (rec-note-feat +rec-feat-self-loop+))))
                          when form collect form)
                  ,@(loop for w in writes
                          when (and (eq (caar w) :slot) (string= (symbol-name (second (car w))) "NPC"))
                            collect (let ((same (plan-same (cdr w) (car w))))
                                      (cond ((eq same t) nil)
                                            (same `(unless ,same (setq *rec-writes-npc* 1)))
                                            (t '(setq *rec-writes-npc* 1)))))
                  ,@(loop for w in writes
                          for note = (and (not trap) (eq (caar w) :slot)
                                          (string= (symbol-name (second (car w))) "NPC")
                                          (plan-npc-note-form (cdr w)))
                          when note collect note)
                  ;; the fields or whole tracked slots it writes of a slot its guest's glue follows through a block,
                  ;; and whether it reads that slot (*REC-NOTE-SLOTS*; emit.lisp, REC-NOTE-FIELD-WRITE)
                  ,@(let ((trap-safe (and trap (not calls) (not (insn-can-exit-on-trap-p *rec-gen-cur-insn*)))))
                      (loop for w in writes
                            for tgt = (car w)
                            for s = (second tgt)
                            for raw = (and (member s *rec-note-slots*)
                                           (case (car tgt)
                                             (:field (ash (- (ash 1 (fourth tgt)) 1) (third tgt)))
                                             (:slot
                                              (let ((wd (third tgt)))
                                                (cond ((plan-rmw-tree-p (cdr w) s wd)
                                                       (plan-rmw-write-mask (cdr w) s wd))
                                                      ((and (> wd 0) (<= wd 32))
                                                       (1- (ash 1 wd)))
                                                      ((> wd 32) #xFFFFFFFF))))))
                            for m = (when raw
                                      (if trap-safe
                                          (let ((mw (canon-slot-must-write-mask *rec-gen-cur-insn* s)))
                                            (cond ((= mw 0) nil)
                                                  ((integerp raw) (let ((v (logand raw mw))) (and (/= v 0) v)))
                                                  (t `(wrap 32 (logand ,raw ,mw)))))
                                          raw))
                            when m
                              collect (let ((same (plan-same (cdr w) tgt))
                                            (note `(rec-note-field-write (rec-state-off ,s) ,m)))
                                        (cond ((eq same t) nil)
                                              (same `(unless ,same ,note))
                                              (t note)))))
                  ,@(if (or calls (and trap (insn-can-exit-on-trap-p *rec-gen-cur-insn*)))
                        ;; a defcall or potentially-raising trapped variant may leave the block to the interpreter
                        (mapcar (lambda (s) `(rec-note-slot-read (rec-state-off ,s))) *rec-note-slots*)
                        (loop for s in *rec-note-slots*
                              for plan-rm = (let ((acc 0))
                                              (dolist (w writes acc)
                                                (let ((rm (if (and (eq (caar w) :slot) (eq (second (car w)) s)
                                                                   (plan-rmw-tree-p (cdr w) s (third (car w))))
                                                              (plan-rmw-read-mask (cdr w) s (third (car w)))
                                                              (plan-slot-read-mask (cdr w) s))))
                                                  (setq acc (combine-mask-forms acc rm)))))
                              for rm = (if trap
                                           (combine-mask-forms plan-rm (canon-slot-read-mask *rec-gen-cur-insn* s))
                                           plan-rm)
                              unless (eql rm 0)
                                collect (if (eql rm #xFFFFFFFF)
                                            `(rec-note-slot-read (rec-state-off ,s))
                                            `(rec-note-slot-read-mask (rec-state-off ,s) ,rm))))
                  (rec-need-temps ,(+ (store-watch-temps (if reordered-p order writes)
                                                         (if share (getf (cdr share) :temps) (writes-temps (if reordered-p order writes))))
                                      ;; a field's commit copies an alias to a temporary
                                      (if (find :field writes :key #'caar) 1 0)
                                      decomposed-temps
                                      (length flag-vals)
                                      staged))
                  (rec-need-vtemps ,(+ (if share (getf (cdr share) :vtemps) (writes-temps writes :v128))
                                       (if (some (lambda (w) (> (plan-count (cdr w) #'table-op-p) 0)) writes) 2 0)))
                  ,@(mapcar (lambda (g) `(rec-gpr-count ,g)) gprs)
                  ,@(if (or (and trap cold-exact-p) calls conservative-p)
                        (mapcar (lambda (g) `(rec-gpr-read ,g)) gprs)
                        (append (mapcar (lambda (g) `(rec-gpr-read ,g)) gpr-reads)
                                (mapcar (lambda (g) `(rec-gpr-write ,g))
                                        (set-difference gpr-writes gpr-reads :test #'equal))))
                  ,@(mapcar (lambda (g) `(rec-vcount ,g)) vgprs)
                  ,@(if (or (and trap cold-exact-p) calls conservative-p)
                        (mapcar (lambda (g) `(rec-vread ,g)) vgprs)
                        (append (mapcar (lambda (g) `(rec-vread ,g)) vreads)
                                (mapcar (lambda (g) `(rec-vwrite ,g)) vwrites)))
                  ,@(mapcar (lambda (o) `(rec-vslot-count ,o)) vslots)
                  ,@(if (or (and trap cold-exact-p) calls)
                        (mapcar (lambda (o) `(rec-vslot-read ,o)) vslots)
                        (append (mapcar (lambda (o) `(rec-vslot-read ,o))
                                        (remove-duplicates (append vslot-reads vslot-cond-writes) :test #'equal))
                                (mapcar (lambda (o) `(rec-vslot-write ,o))
                                        (set-difference vslot-writes vslot-cond-writes :test #'equal))))
                  ,@(mapcar (lambda (s) `(rec-vslot-word0-count (rec-state-off ,s) (rec-state-width ,s))) w0-all)
                  ,@(mapcar (lambda (entry)
                              (let ((x (car entry)) (n (cdr entry)))
                                (if (integerp x)
                                    `(rec-vconst-count ,(ldb (byte 64 64) x) ,(ldb (byte 64 0) x) ,n)
                                    `(let ((c (wrap 128 ,x)))
                                       (declare (type (unsigned-byte 128) c))
                                       (rec-vconst-count (ldb (byte 64 64) c) (ldb (byte 64 0) c) ,n)))))
                            vconsts)
                  ,@(if (or (and trap cold-exact-p) calls)
                        (mapcar (lambda (s) `(rec-vslot-word0-read (rec-state-off ,s) (rec-state-width ,s))) w0-all)
                        (append (mapcar (lambda (s) `(rec-vslot-word0-read (rec-state-off ,s) (rec-state-width ,s))) w0-reads)
                                (mapcar (lambda (s) `(rec-vslot-word0-write (rec-state-off ,s) (rec-state-width ,s)))
                                        (set-difference w0-writes w0-reads))))
                  ,@(mapcar (lambda (o) `(rec-vslot-ban ,o)) vslot-bans))
                out-vars)))))

  (defun cc-root-p (plan)
    "is PLAN's result a SETcc's (0 or 1)?"
    (and (consp plan) (eq (car plan) :op) (consp (second plan)) (eq (car (second plan)) :cc)
         (= (length (fourth plan)) 2)))

  (defun variant-vec-p (variant)
    "does the variant use XMM or opmask registers or a declared space (vec.lisp's state)? A float value is in an XMM
     register too, a constant on its way to a general one (A64's FMOV) among them"
    (let ((writes (writes-pool-operands (third variant))))
      (or (> (writes-temps writes :v128) 0)
          (> (writes-temps writes :k64) 0)
          (some (lambda (w) (> (plan-count (cdr w) (lambda (p kind) (declare (ignore p)) (member kind '(:f32 :f64)))) 0)) writes)
          (some (lambda (w) (> (plan-count (cdr w) #'pool-leaf-p) 0)) writes)
          (some (lambda (w) (> (plan-count (cdr w) #'space-store-p) 0)) writes)
          (some (lambda (w) (> (plan-count (cdr w) #'table-op-p) 0)) writes))))

  (defun write-orders (writes)
    "WRITES as given, then with the writes other than the stores and the
     (:gpr-then n) ones in the reverse order: each write's plan runs before
     any commit, so their order changes what is held at once, not what they
     compute. Variants with (:call ...) keep their pre/call/post order; the
     tests of single registers are first in each, as they are emitted."
    (if (find :call writes :key #'caar)
        (list writes)
        (flet ((last-p (w) (or (member (caar w) '(:store :sstore)) (then-write-p w))))
          (let ((given (writes-tests-first writes))
                (rev (writes-tests-first (append (reverse (remove-if #'last-p writes)) (remove-if-not #'last-p writes)))))
            (if (equal rev given) (list given) (list given rev))))))

  (defvar *writes-pool-memo* nil
    "Optional EQ hash table (writes -> writes-pool-operands) memoizing WRITES-POOL-OPERANDS within REC-GUEST-EMITTERS.")

  (defvar *writes-order-memo* nil
    "Optional EQ hash table (writes -> (order ws fits)) memoizing WRITES-ORDER within REC-GUEST-EMITTERS.")

  (defun writes-order-1 (writes)
    (let ((orders (write-orders writes))
          (omemos (mapcar (lambda (o) (cons o (cons (make-plan-temps-memo) (make-hash-table :test 'eq))))
                          *operand-orders*)))
      (let ((best nil) (counts nil))
        (dolist (share '(t nil))
          (unless share (setq counts (list (writes-op-count writes) (writes-op-count writes t))))
          (dolist (ws orders)
            (dolist (om omemos)
              (with-operand-order ((car om))
                (let ((*plan-temps-memo* (cadr om))
                      (*operand-order-memo* (cddr om)))
                  (if share
                      (let ((sh (variant-share ws)))
                        (when sh (return-from writes-order-1 (values (car om) ws t sh))))
                      (multiple-value-bind (plan n)
                          ;; no order writes fewer than each value once
                          (and (or (null best) (> (first best) (second counts))) (apply #'trees-or-spill ws counts))
                        (when (and n (or (null best) (< n (first best))))
                          (setq best (list n (car om) ws plan))))))))))
        (if best
            (values (second best) (third best) t (fourth best))
            (values nil writes nil :none)))))

  (defun unused-share (plan)
    "PLAN, how WRITES' plans are emitted (WRITES-PLAN), for one emission: that writes what it has defined into a share
     (:defs, :next, the tables of SHARE-ENSURE-INDEX), and two instructions with equal plans have one list of WRITES"
    (if (consp plan) (copy-list plan) plan))

  (defun writes-order (writes)
    "-> an operand order of *OPERAND-ORDERS*, WRITES in an order of WRITE-ORDERS, t, and how their plans are
     emitted so (WRITES-PLAN); nil, WRITES, nil and :none when they fit in no order. The first orders in which
     their repeated subplans fit the registers, else those of the fewest host operations, as trees or with the
     spill area (TREES-OR-SPILL)"
    (when *writes-order-memo*
      (multiple-value-bind (hit found) (gethash writes *writes-order-memo*)
        (when found (return-from writes-order (values (first hit) (second hit) (third hit) (unused-share (fourth hit)))))))
    (multiple-value-bind (o ws fits plan) (writes-order-1 writes)
      (when *writes-order-memo*
        (setf (gethash writes *writes-order-memo*) (list o ws fits plan)))
      (values o ws fits (unused-share plan))))

  (defun plans-static-tests (writes)
    "the tests of WRITES' plans' static choices ((:static test then else), a test of the instruction's
     fields), each once (EQUAL), in the order the plans meet them"
    (let ((tests nil) (seen (make-hash-table :test 'eq)))
      (labels ((walk (p)
                 (when (and (consp p) (not (gethash p seen)))
                   (setf (gethash p seen) t)
                   (case (car p)
                     ((:leaf :call) nil)
                     (:static (pushnew (second p) tests :test #'equal) (walk (third p)) (walk (fourth p)))
                     (t (mapc #'walk (cddddr p)))))))
        (dolist (w writes) (walk (cdr w))))
      (nreverse tests)))

  (defun plan-static-taken (plan test truth)
    "PLAN with each static choice on TEST its branch for TRUTH (nil: the plan has none there); a part
     with no such choice is PLAN's own, a part met again is taken once. A part with no plan (NONE inside,
     nil at the top) leaves no plan in the form that reads it, and no branch in a choice"
    (let ((memo (make-hash-table :test 'eq)) (none (list :none)))
      (labels ((take (p)
                 (if (or (atom p) (member (car p) '(:leaf :call)))
                     p
                     (multiple-value-bind (hit found) (gethash p memo)
                       (if found
                           hit
                           (setf (gethash p memo)
                                 (if (eq (car p) :static)
                                     (if (equal (second p) test)
                                         (take (if truth (third p) (fourth p)))
                                         (let ((a (take (third p))) (b (take (fourth p))))
                                           (cond ((and (eq a (third p)) (eq b (fourth p))) p)
                                                 ((and (member a (list nil none)) (member b (list nil none))) none)
                                                 (t (list :static (second p) (if (eq a none) nil a) (if (eq b none) nil b))))))
                                     (let ((ops (mapcar #'take (cddddr p))))
                                       (cond ((some (lambda (o) (or (null o) (eq o none))) ops) none)
                                             ((every #'eq ops (cddddr p)) p)
                                             (t (list* (first p) (second p) (third p) (fourth p) ops)))))))))))
        (let ((r (take plan))) (if (eq r none) nil r)))))

  (defparameter *variant-guards-most* 32
    "a variant of more guards than this has them worked out (GUARDS-WORKED-OUT); fewer are short as they are")

  (defun guard-cases (guards fields)
    "-> the cases that GUARDS tell apart by the instruction's FIELDS ((name pos width) ...) they read, each
     ((name . value) ...): every value of a field, but one that is only compared for equality with constants has
     those and one more for all the others, (name value . constants). Or :unknown: a guard reads what is no field
     and no constant, or the cases are more than 256"
    (let ((seen (make-hash-table :test 'eq)) (all nil) (equals nil))
      (labels ((note (x)
                 (cond ((consp x)
                        (unless (or (eq (car x) 'quote) (gethash x seen))
                          (setf (gethash x seen) t)
                          (if (and (member (car x) '(= /=)) (= (length x) 3) (assoc (second x) fields) (integerp (third x)))
                              (let ((e (or (assoc (second x) equals) (first (push (list (second x)) equals)))))
                                (pushnew (third x) (cdr e)))
                              (mapc #'note (cdr x)))))
                       ((or (not (symbolp x)) (member x '(t nil)) (keywordp x)) nil)
                       ((assoc x fields) (pushnew x all))
                       ((not (constantp x)) (return-from guard-cases :unknown)))))
        (mapc #'note guards)
        (let ((cases (list nil)) (n 1))
          (flet ((cross (name values)
                   (when (> (setq n (* n (length values))) 256) (return-from guard-cases :unknown))
                   (setq cases (loop for v in values append (mapcar (lambda (c) (cons (cons name v) c)) cases)))))
            (dolist (name all) (cross name (loop for v from 0 below (ash 1 (min 9 (third (assoc name fields)))) collect v)))
            (dolist (e equals cases)
              (unless (member (car e) all)
                (let ((other (loop for v from 0 below (ash 1 (third (assoc (car e) fields))) unless (member v (cdr e)) return v)))
                  (cross (car e) (append (cdr e) (and other (list (cons other (cdr e))))))))))))))

  (defun guard-holds-p (guard case memo)
    "does GUARD hold in CASE (GUARD-CASES)? MEMO, an EQ table of the case's, keeps the values of the forms that
     guards share. :unknown for a form whose value is not worked out here"
    (labels ((value (x)
               (cond ((or (integerp x) (null x) (eq x t)) x)
                     ((symbolp x) (let ((c (assoc x case))) (cond ((null c) (symbol-value x)) ((consp (cdr c)) (cadr c)) (t (cdr c)))))
                     ((atom x) (return-from guard-holds-p :unknown))
                     (t (multiple-value-bind (v found) (gethash x memo)
                          (if found v (setf (gethash x memo) (form x)))))))
             (form (x)
               (case (car x)
                 (and (every #'value (cdr x)))
                 (or (some #'value (cdr x)))
                 (not (not (value (second x))))
                 (if (if (value (second x)) (value (third x)) (value (fourth x))))
                 (wrap (ldb (byte (value (second x)) 0) (value (third x))))
                 (bit-field (ldb (byte (value (fourth x)) (value (third x))) (value (second x))))
                 (bit-at (ldb (byte 1 (value (third x))) (value (second x))))
                 (lane-le (let ((w (value (second x)))) (ldb (byte w (* w (value (fourth x)))) (value (third x)))))
                 ((= /= < > <= >= + - * ash logand logior logxor logandc2 lognot) (apply (car x) (mapcar #'value (cdr x))))
                 (t (return-from guard-holds-p :unknown)))))
      (and (value guard) t)))

  (defun guards-worked-out (guards fields)
    "GUARDS, more than *VARIANT-GUARDS-MOST*, as one (not (and ...)) for each case of FIELDS in which one of them
     fails; as they are when they are fewer, or a case is not worked out. The search gives a choice with no plan a
     guard for each path to it, so nested choices multiply them: the VU's ERSQRT, whose choices for VF00 depend on
     two bits, had 38,444, five million conses in its emitter and as many again for each variant of a split"
    (let* ((others (remove-if-not (lambda (g) (or (isel::contract-guard-p g) (isel::seed-guard-p g))) guards))
           (tests (remove-if (lambda (g) (member g others)) guards))
           (cases (if (> (length tests) *variant-guards-most*) (guard-cases tests fields) :unknown)))
      (if (eq cases :unknown)
          guards
          (append others
                  (loop for case in cases
                        for memo = (make-hash-table :test 'eq)
                        for failed = (loop for g in tests
                                           for h = (guard-holds-p g case memo)
                                           when (eq h :unknown) do (return-from guards-worked-out guards)
                                           unless h return t)
                        when failed
                          collect `(not (and ,@(loop for (name . v) in case
                                                     append (if (consp v)
                                                                (mapcar (lambda (c) `(/= ,name ,c)) (cdr v))
                                                                `((= ,name ,v)))))))))))

  (defparameter *variant-split-depth* 4
    "the most static tests VARIANTS-STATIC-SPLIT takes a variant apart on (2^n variants at most)")

  (defun variants-static-split (variants)
    "VARIANTS, each with static choices taken apart: for a test of its plans' static choices, a variant
     under the test with each choice's then branch and one under its negation with the else branches
     (a branch with no plan: no variant), to *VARIANT-SPLIT-DEPTH* tests. The fields are known when the
     instruction is translated, so the emitter of each holds the plans its fields take alone: what one
     instruction's plans share is then shared (VARIANT-SHARE), where the choices kept it apart"
    (labels ((split (v depth)
               (let ((test (and (< depth *variant-split-depth*) (first (plans-static-tests (third v))))))
                 (if (null test)
                     (list v)
                     (loop for truth in '(t nil)
                           append (let ((writes (mapcar (lambda (w) (cons (car w) (plan-static-taken (cdr w) test truth)))
                                                        (third v))))
                                    (and (every #'cdr writes)
                                         (split (list* (first v) (append (second v) (list (if truth test `(not ,test))))
                                                       writes (cdddr v))
                                                (1+ depth)))))))))
      (loop for v in variants append (split v 0))))

  (defun variants-fitted (variants fits-p)
    "VARIANTS with each that does not fit (FITS-P) taken apart on its static choices (VARIANTS-STATIC-SPLIT), whose
     parts may. Each is judged alone: that another variant fits says nothing for the operands that need this one (the
     VU's FMACs with their flags, 407 spill slots whole and 51 a part, beside a form without flags that fits)"
    (loop for v in variants append (if (funcall fits-p v) (list v) (variants-static-split (list v)))))

  (defun variant-spills-p (variant)
    "do the variant's plans fit through the spill area alone (WRITES-ORDER's :spill)?"
    (multiple-value-bind (order writes fits plan) (writes-order (third variant))
      (declare (ignore order writes))
      (and fits (consp plan) (getf (cdr plan) :spill) t)))

  (defun variants-split-spilled (variants)
    "VARIANTS, one whose plans need the spill area (VARIANT-SPILLS-P) taken apart on its static choices
     (VARIANTS-STATIC-SPLIT) where each part then fits without it. To fit is not to be cheap: a value that several
     choices read is computed in each of them, and a part has it once (the VU's ADD: 8.7 KiB whole, 1.7 a part)"
    (loop for v in variants
          append (let ((parts (and (variant-spills-p v) (variants-static-split (list v)))))
                   (if (and parts (every #'variant-fits-p parts) (notany #'variant-spills-p parts)) parts (list v)))))

  (defun variant-fits-p (variant)
    "do the variant's plans fit in some order (WRITES-ORDER)?"
    (multiple-value-bind (order writes fits) (writes-order (third variant))
      (declare (ignore order writes))
      fits))

  (defun fits-on (isa &optional (held *rec-gen-held-temps*))
    "VARIANT-FITS-P for a variant of guest ISA's with HELD glue-reserved scratch registers (those bound now, when absent):
     the widths of its places are the guest's (PLAN-KIND)"
    (lambda (variant)
      (let ((isel::*prove-isa* isa) (*rec-gen-held-temps* held))
        (variant-fits-p variant))))

  (defun writes-trees-fit-p (writes)
    "do WRITES' plans, in the operand order bound, fit as trees in the
     scratch registers, general and XMM (a field's commit takes one more
     general one), and the static 128-bit values they load in an
     instruction's share of the pool, reading no guest memory twice?"
    (let ((writes (writes-pool-operands writes)))
      (and (<= (+ (store-watch-temps writes (writes-temps writes)) (if (find :field writes :key #'caar) 1 0)) (rec-gen-nscratch))
           (<= (writes-temps writes :v128) +rec-nvscratch+)
           (<= (writes-temps writes :k64) 7)
           ;; as trees every read may be of a value of its own
           (<= (loop for w in writes sum (plan-pool-reads (cdr w))) +rec-pool-insn+)
           (not (trees-reread-p writes)))))

  (defun writes-plan (writes)
    "how the emitter writes WRITES' plans in the operand order bound: VARIANT-SHARE's when their repeated
     subplans computed once fit the registers, else TREES-OR-SPILL's: nil (as trees), the spill (vec.lisp's
     spill area) or :none when nothing fits"
    (or (variant-share writes) (values (trees-or-spill writes))))

  (defun writes-fit-p (writes)
    "do WRITES' plans, in the operand order bound, fit the scratch registers
     and an instruction's share of the pool as trees, with their repeated
     subplans computed once, or with what they hold past those in the
     state's spill area (WRITES-PLAN)?"
    (not (eq (writes-plan writes) :none)))

  (defun gen-value-emitter (fn plan)
    "(FN emit) for PLAN, a 64-bit value of the guest's state (no fields):
     with EMIT its forms, -> the register holding it; without, the scratch
     registers it takes -> that count"
    (multiple-value-bind (forms root vars) (gen-plan plan :i64 255)
      `(defun ,fn (emit)
         (if emit
             (let ,(mapcar (lambda (v) `(,(car v) 0)) vars)
               (declare ,@(mapcar (lambda (v) `(type ,(cdr v) ,(car v))) vars)
                        (ignorable ,@(mapcar #'car vars)))
               ,@forms
               ,root)
             ,(plan-temps plan :i64)))))

  (defun gen-moved-number-emitter (fn isa form miss held)
    "-> (values (FN reg) temps vtemps cost) for a path written by hand of an instruction that moves a number into
     another format: the number X that the general register REG holds becomes FORM, a value in ISA's own words. Of the
     plan for every number and the host's own conversion, which leaves the rare ones to the guarded instruction's miss
     (core/fcopy.lisp) by a test and a jump that cost MISS, the cheaper that fits beside the HELD scratch registers of the
     path. One that reads the host's float mode reads the reset one: the caller has the chain's (REC-FP-RESTORE-CHAIN)
     before its first miss"
    (let* ((host (rec-isel-host)) (room (- (length (regmap-numbers :scratch)) held))
           (exact (isel::guest-form-plans isa host (list (subst '(:reg 0) 'x form))))
           (writes (isel::with-isel-host (host)
                     (second (first (core:fp-copy-items `((nil (((:reg 0) . ,(third (first exact))))))
                                                        #'isel::host-exact-fmt-inst #'isel::simp)))))
           (ways (loop for (plans . extra) in `((,(isel::guest-form-plans isa host (mapcar #'cdr writes)) . ,miss) (,exact . 0))
                       when (and plans (every #'first plans))
                         collect (list (reduce #'+ plans :key #'first :initial-value extra)
                                       (reduce #'max plans :key (lambda (p) (plan-temps (second p) :i64)))
                                       (mapcar (lambda (p) (plan-subst-regs (second p) (constantly '(:held reg)))) plans))))
           (way (first (stable-sort (remove-if (lambda (w) (> (second w) room)) ways) #'< :key #'first))))
      (unless way
        (error "~S: no plan on ~S for ~S in ~D scratch registers~:[~; (the plans take~:*~{ ~D~})~]"
               fn (rec-host-key) form room (mapcar #'second ways)))
      (destructuring-bind (cost temps (number &optional test)) way
        (let ((mode (variant-reads-host-mode-p (loop for p in (list number test) when p collect (cons '(:reg 0) p)))))
          (flet ((value (plan use)
                   (multiple-value-bind (forms root vars) (gen-plan plan :i64 255)
                     `(let ,(mapcar (lambda (v) `(,(car v) 0)) vars)
                        (declare ,@(mapcar (lambda (v) `(type ,(cdr v) ,(car v))) vars) (ignorable ,@(mapcar #'car vars)))
                        ,@forms ,@(funcall use root)))))
            (values `(defun ,fn (reg)
                       (declare (type u8 reg))
                       (rec-pin reg)
                       ,@(when mode '((rec-fp-ensure +rec-fp-reset+)))
                       ,@(when test
                           (list (value test (lambda (r) `((rec-guard-miss (rec-trap-check ,r)) (rec-temp-free ,r +no-reg+))))))
                       ,(value number (lambda (r) `((rec-unpin reg) (rec-mov reg ,r) (rec-temp-free ,r reg))))
                       ,@(when mode '((rec-fp-restore-chain)))
                       nil)
                    temps
                    (reduce #'max (third way) :key (lambda (p) (plan-temps p :i64 :v128)))
                    cost))))))

  (defun ftz-body-has-sym-p (x syms)
    "T when tree X contains any symbol whose name matches one in SYMS."
    (cond ((symbolp x) (and (member (symbol-name x) syms :test #'string-equal) t))
          ((consp x) (or (ftz-body-has-sym-p (car x) syms)
                         (ftz-body-has-sym-p (cdr x) syms)))
          (t nil)))

  (defun ftz-pure-move-body-p (x params &optional okinds)
    "T when tile body X is a pure register/lane copy, width unwrap, or constant/imm-indexed
     lane shuffle/broadcast of PARAMS (no general arithmetic, bitwise ops, or branches)."
    (let ((imm-params nil) (data-params nil))
      (if (and okinds (= (length okinds) (length params)))
          (loop for p in params for k in okinds
                do (if (or (eq k :imm) (and (consp k) (eq (car k) :imm)))
                       (push p imm-params)
                       (push p data-params)))
          (setq data-params params))
      (labels ((idx-expr-p (e)
                 (cond ((integerp e) t)
                       ((keywordp e) t)
                       ((symbolp e) (and (member e imm-params) t))
                       ((and (consp e) (symbolp (car e))
                             (member (symbol-name (car e))
                                     '("WRAP" "BIT-FIELD" "LDB" "BYTE" "BIT-AT" "+" "-" "*"
                                       "=" "/=" "<" "<=" ">" ">=")
                                     :test #'string-equal))
                        (every #'idx-expr-p (cdr e)))
                       (t nil)))
               (lane-shift-p (e)
                 (cond ((integerp e) (zerop (mod e 16)))
                       ((and (consp e) (symbolp (car e))
                             (string-equal (symbol-name (car e)) "-")
                             (= (length e) 2))
                        (lane-shift-p (second e)))
                       ((and (consp e) (symbolp (car e))
                             (string-equal (symbol-name (car e)) "*")
                             (= (length e) 3))
                        (let ((a (second e)) (b (third e)))
                          (or (and (integerp a) (/= a 0) (zerop (mod a 16)) (idx-expr-p b))
                              (and (integerp b) (/= b 0) (zerop (mod b 16)) (idx-expr-p a)))))
                       (t nil)))
               (move-p (e)
                 (cond ((symbolp e) (and (member e data-params) t))
                       ((and (consp e) (symbolp (car e)))
                        (let ((nm (symbol-name (car e))))
                          (cond
                            ((member nm '("WRAP" "VMAP" "PACK-LANES") :test #'string-equal)
                             (every (lambda (a) (or (integerp a) (keywordp a) (move-p a))) (cdr e)))
                            ((and (string-equal nm "LDB") (= (length e) 3))
                             (let ((spec (second e)) (a (third e)))
                               (and (consp spec) (symbolp (car spec))
                                    (string-equal (symbol-name (car spec)) "BYTE")
                                    (= (length spec) 3)
                                    (integerp (second spec)) (integerp (third spec))
                                    (>= (second spec) 16)
                                    (zerop (mod (second spec) 16)) (zerop (mod (third spec) 16))
                                    (move-p a))))
                            ((and (string-equal nm "BIT-FIELD") (= (length e) 4))
                             (let ((a (second e)) (pos (third e)) (w (fourth e)))
                               (and (integerp pos) (integerp w) (>= w 16)
                                    (zerop (mod pos 16)) (zerop (mod w 16))
                                    (move-p a))))
                            ((and (string-equal nm "DPB") (= (length e) 4))
                             (let ((val (second e)) (spec (third e)) (base (fourth e)))
                               (and (consp spec) (symbolp (car spec))
                                    (string-equal (symbol-name (car spec)) "BYTE")
                                    (= (length spec) 3)
                                    (integerp (second spec)) (integerp (third spec))
                                    (>= (second spec) 16)
                                    (zerop (mod (second spec) 16)) (zerop (mod (third spec) 16))
                                    (or (eql val 0) (move-p val))
                                    (or (eql base 0) (move-p base)))))
                            ((and (string-equal nm "ASH") (= (length e) 3))
                             (and (move-p (second e)) (lane-shift-p (third e))))
                            ((and (string-equal nm "IF") (= (length e) 4))
                             (and (idx-expr-p (second e))
                                  (or (eql (third e) 0) (move-p (third e)))
                                  (or (eql (fourth e) 0) (move-p (fourth e)))))
                            ((and (string-equal nm "LOGAND") (= (length e) 3))
                             (or (and (member (third e) '(#xFFFF #xFFFFFFFF #xFFFFFFFFFFFFFFFF))
                                      (move-p (second e)))
                                 (and (member (second e) '(#xFFFF #xFFFFFFFF #xFFFFFFFFFFFFFFFF))
                                      (move-p (third e)))))
                            (t nil))))
                       (t nil))))
        (and (move-p x)
             (some (lambda (p) (ftz-body-has-sym-p x (list (symbol-name p)))) data-params)))))

  (defun ftz-int-comb-body-p (x params)
    "T when tile body X is a pure integer boolean/compare/mux/bit combinator over PARAMS and constants
     (no FP ops, no memory, no side effects)."
    (labels ((walk (e ps)
               (cond ((integerp e) t)
                     ((keywordp e) t)
                     ((symbolp e) (and (member e ps) t))
                     ((and (consp e) (symbolp (car e))
                           (string-equal (symbol-name (car e)) "VMAP")
                           (>= (length e) 4)
                           (integerp (second e))
                           (consp (third e)) (eq (car (third e)) 'lambda)
                           (= (length (third e)) 3)
                           (listp (second (third e))))
                      (and (walk (third (third e)) (append (second (third e)) ps))
                           (every (lambda (a) (walk a ps)) (cdddr e))))
                     ((and (consp e) (symbolp (car e))
                           (member (symbol-name (car e))
                                   '("WRAP" "SEXT" "LDB" "DPB" "BYTE" "B2I" "IF"
                                     "BIT-AT" "BIT-FIELD" "ASH" "+" "-"
                                     "=" "/=" "<" "<=" ">" ">="
                                     "LOGAND" "LOGIOR" "LOGXOR" "LOGNOT" "NOT" "AND" "OR")
                                   :test #'string-equal))
                      (every (lambda (a) (walk a ps)) (cdr e)))
                     (t nil))))
      (let ((core x))
        (loop while (and (consp core) (symbolp (car core))
                         (string-equal (symbol-name (car core)) "WRAP")
                         (= (length core) 3))
              do (setq core (third core)))
        (and (consp core) (symbolp (car core))
             (member (symbol-name (car core))
                     '("LOGAND" "LOGIOR" "LOGXOR" "LOGNOT" "SEXT" "VMAP" "B2I" "IF" "DPB"
                       "BIT-AT" "BIT-FIELD" "ASH" "+" "-")
                     :test #'string-equal)
             (walk x params)))))

  (defun ftz-cmp-bool-result-p (x params)
    "T iff comparison tile body X returns only boolean/mask/integer-constant values (never a raw float
     parameter, which distinguishes true FP compares like CMPPS/CMPSS/UCOMISS+SETcc from MAXPS/MINPS/FCSEL)."
    (labels ((ok (e ps)
               (cond
                 ((integerp e) t)
                 ((symbolp e) (not (member e ps)))
                 ((not (consp e)) nil)
                 ((symbolp (car e))
                  (let ((nm (symbol-name (car e))))
                    (cond
                      ((member nm '("FEQ" "FLT" "FLE" "FUNORD" "IEEE-CMP" "B2I")
                               :test #'string-equal)
                       t)
                      ((member nm '("BIT-AT" "BIT-FIELD") :test #'string-equal)
                       (ok (second e) ps))
                      ((string-equal nm "LDB")
                       (ok (third e) ps))
                      ((member nm '("WRAP" "SEXT") :test #'string-equal)
                       (ok (third e) ps))
                      ((string-equal nm "VMAP")
                       (and (>= (length e) 3) (consp (third e)) (eq (car (third e)) 'lambda)
                            (ok (third (third e)) (append (second (third e)) ps))))
                      ((string-equal nm "IF")
                       (and (ok (third e) ps) (ok (fourth e) ps)))
                      ((member nm '("LOGAND" "LOGIOR" "LOGXOR" "NOT" "-" "+" "ASH") :test #'string-equal)
                       (every (lambda (a) (ok a ps)) (cdr e)))
                      (t nil))))
                 (t nil))))
      (ok x params)))

  (defun ftz-tile-equivariant-kind (op)
    "Classify host tile OP for hardware FTZ+DAZ equivariance:
     :cmp when its DEFINSN body is a hardware FP compare (FEQ/FLT/FLE/FUNORD/IEEE-CMP) returning a boolean/mask;
     :fp when its DEFINSN body is a direct hardware FP arithmetic/convert/round op honoring MXCSR.FTZ|DAZ / FPCR.FZ;
     :move when its body is a pure register/lane copy;
     :comb when its body is a pure integer boolean/compare/mux combinator (used only over :cmp/:const or |x| > Inf);
     NIL otherwise (bitwise float payloads, minmax, rem, f16, repair, (:fpflags ...), or synthetic ops)."
    (when (or (stringp op)
              (and (symbolp op) (not (keywordp op)))
              (and (consp op) (member (car op) '(:cc :fcc :xmm))))
      (let* ((tile (and (fboundp 'tile-lookup) (tile-lookup op)))
             (body (and tile (getf tile :body)))
             (params (and tile (getf tile :params)))
             (okinds (and tile (getf tile :okinds))))
        (when body
          (cond
            ((ftz-body-has-sym-p body '("FMIN" "FMAX" "FMINNUM" "FMAXNUM" "IEEE-MINMAX"
                                        "FREM" "IEEE-REM" "FROUND-PARTS" "IEEE-ROUND" "F16"))
             nil)
            ((ftz-body-has-sym-p body '("FEQ" "FLT" "FLE" "FUNORD" "IEEE-CMP"))
             (when (and (not (ftz-body-has-sym-p body '("FADD" "FSUB" "FMUL" "FDIV" "FSQRT" "FFMA"
                                                        "FCVT" "FCVT-TO-INT" "INT-TO-F" "FROUND-INT"
                                                        "IEEE-ADD" "IEEE-SUB" "IEEE-MUL" "IEEE-DIV" "IEEE-SQRT"
                                                        "IEEE-FMA" "IEEE-CVT" "IEEE-TO-INT" "IEEE-FROM-INT" "IEEE-ROUND-INT")))
                        (ftz-cmp-bool-result-p body params))
               :cmp))
            ((ftz-body-has-sym-p body '("FCVT-TO-INT" "IEEE-TO-INT"))
             (unless (ftz-body-has-sym-p body '("FADD" "FSUB" "FMUL" "FDIV" "FSQRT" "FFMA"
                                                "FCVT" "INT-TO-F" "FROUND-INT"
                                                "IEEE-ADD" "IEEE-SUB" "IEEE-MUL" "IEEE-DIV" "IEEE-SQRT"
                                                "IEEE-FMA" "IEEE-CVT" "IEEE-FROM-INT" "IEEE-ROUND-INT"))
               :fp2i))
            ((ftz-body-has-sym-p body '("FADD" "FSUB" "FMUL" "FDIV" "FSQRT" "FFMA"
                                        "FCVT" "INT-TO-F" "FROUND-INT"
                                        "IEEE-ADD" "IEEE-SUB" "IEEE-MUL" "IEEE-DIV" "IEEE-SQRT"
                                        "IEEE-FMA" "IEEE-CVT" "IEEE-FROM-INT" "IEEE-ROUND-INT"))
             :fp)
            ((ftz-pure-move-body-p body params okinds)
             :move)
            ((ftz-int-comb-body-p body params)
             :comb)
            (t nil))))))

  (defun ftz-unwrap-move-body-ok-p (body)
    "T iff :move tile BODY is a pure low-end copy/width-unwrap (never DPB, ASH, BIT-FIELD, IF, LOGAND, or LDB with pos != 0)."
    (labels ((walk (e)
               (cond ((atom e) t)
                     ((symbolp (car e))
                      (let ((nm (symbol-name (car e))))
                        (cond
                          ((member nm '("DPB" "ASH" "BIT-FIELD" "IF" "LOGAND") :test #'string-equal) nil)
                          ((string-equal nm "LDB")
                           (let ((spec (second e)))
                             (and (consp spec) (symbolp (car spec))
                                  (string-equal (symbol-name (car spec)) "BYTE")
                                  (= (length spec) 3)
                                  (eql (third spec) 0)
                                  (walk (third e)))))
                          (t (every #'walk (cdr e))))))
                     (t (every #'walk e)))))
      (and body (walk body))))

  (defun ftz-unwrap-move (p)
    "Strip single-operand pure low-end copy/unwrap :move wrapper ops from plan node P."
    (loop while (and (consp p) (eq (car p) :op)
                     (= (length (cddddr p)) 1)
                     (eq (ftz-tile-equivariant-kind (second p)) :move)
                     (let ((tl (and (fboundp 'tile-lookup) (tile-lookup (second p)))))
                       (ftz-unwrap-move-body-ok-p (and tl (getf tl :body)))))
          do (setq p (fifth p)))
    p)

  (defun ftz-vsplat-int (p)
    "If plan node P (unwrapping pure moves) is a constant (:LEAF (CORE:VSPLAT w int)),
     return (values w val); else (values nil nil)."
    (let ((u (ftz-unwrap-move p)))
      (if (and (consp u) (eq (car u) :leaf)
               (consp (second u)) (symbolp (car (second u)))
               (string-equal (symbol-name (car (second u))) "VSPLAT")
               (= (length (second u)) 3)
               (integerp (second (second u)))
               (> (second (second u)) 0)
               (zerop (mod 128 (second (second u))))
               (integerp (third (second u))))
          (values (second (second u)) (third (second u)))
          (values nil nil))))

  (defun ftz-const-int (p)
    "Return integer constant value of plan node P (unwrapping pure moves), or NIL."
    (let ((u (ftz-unwrap-move p)))
      (cond ((integerp u) u)
            ((and (consp u) (member (car u) '(:leaf :const :imm)) (integerp (second u)))
             (second u))
            (t (multiple-value-bind (sw sv) (ftz-vsplat-int u)
                 (when sw
                   (let ((mask (- (ash 1 sw) 1))
                         (acc 0))
                     (loop for pos from 0 below 128 by sw
                           do (setq acc (logior acc (ash (logand sv mask) pos))))
                     acc)))))))

  (defun ftz-lane-const-int (p lane-w)
    "If plan node P is a uniform LANE-W-bit vector constant (either (:LEAF (CORE:VSPLAT LANE-W v))
     or a 128-bit integer whose 128/LANE-W lanes all equal v), return v (masked to LANE-W bits); else NIL."
    (multiple-value-bind (sw sv) (ftz-vsplat-int p)
      (if (eql sw lane-w)
          (logand sv (- (ash 1 lane-w) 1))
          (let ((c (ftz-const-int p)))
            (when (and (integerp c) (integerp lane-w) (> lane-w 0) (zerop (mod 128 lane-w)))
              (let* ((mask (- (ash 1 lane-w) 1))
                     (v (logand c mask))
                     (splat 0))
                (loop for pos from 0 below 128 by lane-w
                      do (setq splat (logior splat (ash v pos))))
                (when (= c splat) v)))))))

  (defun ftz-strip-wrap-only (e)
    "Strip only (wrap w ...) wrappers from expression E (never SEXT).
     Returns (values inner min-width), where MIN-WIDTH is the minimum integer width stripped (or NIL if none)."
    (let ((min-w nil))
      (loop while (and (consp e) (symbolp (car e))
                       (string-equal (symbol-name (car e)) "WRAP")
                       (= (length e) 3))
            do (let ((w (second e)))
                 (when (integerp w)
                   (setq min-w (if min-w (min min-w w) w))))
               (setq e (third e)))
      (values e min-w)))

  (defun ftz-strip-wrap-sext (e)
    "Strip (wrap w ...) and (sext w ...) wrappers from expression E.
     Returns (values inner min-width), where MIN-WIDTH is the minimum integer width stripped (or NIL if none)."
    (let ((min-w nil))
      (loop while (and (consp e) (symbolp (car e))
                       (member (symbol-name (car e)) '("WRAP" "SEXT") :test #'string-equal)
                       (= (length e) 3))
            do (let ((w (second e)))
                 (when (integerp w)
                   (setq min-w (if min-w (min min-w w) w))))
               (setq e (third e)))
      (values e min-w)))

  (defun ftz-eval-self-cmp (expr env unord-p)
    "Evaluate a :cmp tile body EXPR on a self-comparison (Y vs Y) with static parameter bindings ENV,
     where UNORD-P is T for NaN (funord=1, feq=0, flt=0, fle=0) and NIL for non-NaN (funord=0, feq=1, flt=0, fle=1).
     Returns an integer/boolean value or :UNKNOWN if evaluation cannot be decided."
    (labels ((ev (e)
               (cond
                 ((integerp e) e)
                 ((eq e t) t)
                 ((null e) nil)
                 ((symbolp e)
                  (let ((hit (assoc e env)))
                    (if hit (cdr hit) :unknown)))
                 ((not (consp e)) :unknown)
                 (t
                  (let ((nm (and (symbolp (car e)) (symbol-name (car e)))))
                    (cond
                      ((null nm) :unknown)
                      ((string-equal nm "FUNORD") (if unord-p 1 0))
                      ((string-equal nm "FEQ") (if unord-p 0 1))
                      ((string-equal nm "FLT") 0)
                      ((string-equal nm "FLE") (if unord-p 0 1))
                      ((string-equal nm "FNAN-P") (if unord-p t nil))
                      ((string-equal nm "IEEE-CMP")
                       (let ((op (second e)))
                         (cond ((and (symbolp op) (string-equal (symbol-name op) "FUNORD")) (if unord-p 1 0))
                               ((and (symbolp op) (string-equal (symbol-name op) "FEQ")) (if unord-p 0 1))
                               ((and (symbolp op) (string-equal (symbol-name op) "FLT")) 0)
                               ((and (symbolp op) (string-equal (symbol-name op) "FLE")) (if unord-p 0 1))
                               (t :unknown))))
                      ((string-equal nm "VMAP")
                       (if (and (>= (length e) 3) (consp (third e)) (eq (car (third e)) 'lambda))
                           (ev (third (third e)))
                           :unknown))
                      ((string-equal nm "IF")
                       (let ((c (ev (second e))))
                         (cond
                           ((eq c :unknown) :unknown)
                           (c (ev (third e)))
                           (t (ev (fourth e))))))
                      ((string-equal nm "NOT")
                       (let ((a (ev (second e)))) (if (eq a :unknown) :unknown (not a))))
                      ((string-equal nm "AND")
                       (let ((res t))
                         (dolist (x (cdr e) res)
                           (let ((v (ev x)))
                             (when (eq v :unknown) (return :unknown))
                             (unless v (return nil))
                             (setq res v)))))
                      ((string-equal nm "OR")
                       (dolist (x (cdr e) nil)
                         (let ((v (ev x)))
                           (when (eq v :unknown) (return :unknown))
                           (when v (return v)))))
                      ((string-equal nm "B2I")
                       (let ((a (ev (second e)))) (cond
                                                    ((eq a :unknown) :unknown)
                                                    (a 1)
                                                    (t 0))))
                      ((string-equal nm "WRAP")
                       (let ((w (ev (second e))) (v (ev (third e))))
                         (if (and (integerp w) (integerp v)) (ldb (byte w 0) v) :unknown)))
                      ((string-equal nm "SEXT")
                       (let ((w (ev (second e))) (v (ev (third e))))
                         (if (and (integerp w) (integerp v))
                             (let ((u (ldb (byte w 0) v)))
                               (if (logbitp (1- w) u) (- u (ash 1 w)) u))
                             :unknown)))
                      ((string-equal nm "BIT-AT")
                       (let ((v (ev (second e))) (i (ev (third e))))
                         (if (and (integerp v) (integerp i) (>= i 0)) (if (logbitp i v) 1 0) :unknown)))
                      ((string-equal nm "BIT-FIELD")
                       (let ((v (ev (second e))) (p (ev (third e))) (w (ev (fourth e))))
                         (if (and (integerp v) (integerp p) (integerp w)) (ldb (byte w p) v) :unknown)))
                      ((string-equal nm "LDB")
                       (let ((spec (second e)) (v (ev (third e))))
                         (if (and (consp spec) (symbolp (car spec)) (string-equal (symbol-name (car spec)) "BYTE")
                                  (integerp (ev (second spec))) (integerp (ev (third spec))) (integerp v))
                             (ldb (byte (ev (second spec)) (ev (third spec))) v)
                             :unknown)))
                      ((member nm '("=" "/=" "<" "<=" ">" ">=") :test #'string-equal)
                       (let ((a (ev (second e))) (b (ev (third e))))
                         (if (and (integerp a) (integerp b))
                             (cond ((string-equal nm "=") (= a b))
                                   ((string-equal nm "/=") (/= a b))
                                   ((string-equal nm "<") (< a b))
                                   ((string-equal nm "<=") (<= a b))
                                   ((string-equal nm ">") (> a b))
                                   (t (>= a b)))
                             :unknown)))
                      ((member nm '("+" "-" "*" "LOGAND" "LOGIOR" "LOGXOR" "ASH") :test #'string-equal)
                       (let ((vs (mapcar #'ev (cdr e))))
                         (if (every #'integerp vs)
                             (cond ((string-equal nm "+") (apply #'+ vs))
                                   ((string-equal nm "-") (apply #'- vs))
                                   ((string-equal nm "*") (apply #'* vs))
                                   ((string-equal nm "LOGAND") (apply #'logand vs))
                                   ((string-equal nm "LOGIOR") (apply #'logior vs))
                                   ((string-equal nm "LOGXOR") (apply #'logxor vs))
                                   (t (ash (first vs) (second vs))))
                             :unknown)))
                      (t :unknown)))))))
      (ev expr)))

  (defun ftz-unord-self-check-target (p)
    "If plan node P is a :cmp unordered-NaN self-check (e.g. CMPPS Y Y 3, UCOMISS+SETP Y Y, (:fcc :f32 :un) Y Y),
     return the unwrapped target node Y; else NIL."
    (let ((u (ftz-unwrap-move p)))
      (when (and (consp u) (eq (car u) :op) (eq (ftz-tile-equivariant-kind (second u)) :cmp))
        (let* ((tile (and (fboundp 'tile-lookup) (tile-lookup (second u))))
               (params (getf tile :params))
               (body (getf tile :body))
               (args (cddddr u))
               (non-const nil)
               (env nil))
          (when (and body (= (length params) (length args)))
            (loop for par in params for arg in args
                  for cv = (ftz-const-int arg)
                  do (if cv
                         (push (cons par cv) env)
                         (push (ftz-unwrap-move arg) non-const)))
            (when (and (= (length non-const) 2)
                       (equal (first non-const) (second non-const)))
              (let ((v-nan (ftz-eval-self-cmp body env t))
                    (v-ord (ftz-eval-self-cmp body env nil)))
                (when (and (integerp v-nan) (/= v-nan 0)
                           (integerp v-ord) (= v-ord 0))
                  (first non-const)))))))))

  (defun ftz-scalar-fp-fmt-p (p fmt)
    "T iff plan node P is a scalar (non-VMAP, non-int-convert) :fp op whose output format matches FMT
     (:f32 or :f64) and matching scalar result width, including FCVT (to-fmt in second arg)."
    (when (and (consp p) (eq (car p) :op) (eq (ftz-tile-equivariant-kind (second p)) :fp)
               (member fmt '(:f32 :f64)))
      (let* ((tl (and (fboundp 'tile-lookup) (tile-lookup (second p))))
             (bd (and tl (getf tl :body)))
             (rk (and tl (getf tl :rkind)))
             (rw (and tl (getf tl :rwidth)))
             (want-w (if (eq fmt :f32) 32 64)))
        (when (and bd
                   (or (eq rk fmt)
                       (and (eq rk :i64) (eql rw want-w)))
                   (not (ftz-body-has-sym-p bd '("VMAP" "PACK-LANES" "FCVT-TO-INT" "IEEE-TO-INT"))))
          (let ((seen-match nil) (seen-mismatch nil))
            (labels ((walk (e)
                       (when (consp e)
                         (let ((hd (car e)))
                           (when (and (symbolp hd)
                                      (member (symbol-name hd)
                                              '("FADD" "FSUB" "FMUL" "FDIV" "FSQRT" "FFMA"
                                                "FCVT" "INT-TO-F" "FROUND-INT"
                                                "IEEE-ADD" "IEEE-SUB" "IEEE-MUL" "IEEE-DIV" "IEEE-SQRT"
                                                "IEEE-FMA" "IEEE-CVT" "IEEE-FROM-INT" "IEEE-ROUND-INT")
                                              :test #'string-equal)
                                      (consp (cdr e)))
                             (if (eq (second e) fmt)
                                 (setq seen-match t)
                                 (setq seen-mismatch t))))
                         (dolist (c (cdr e)) (walk c)))))
              (walk bd))
            (and seen-match (not seen-mismatch)))))))

  (defun ftz-nan-mag-cmp-info (bd params args)
    "If stripped comparison expression BD over PARAMS/ARGS is a NaN-only magnitude test (|x| > Inf or
     its negation |x| <= Inf) for :f32, :f64, or VMAP 32/64 (:v4f32/:v2f64), return (values sense target fmt)
     where SENSE is :nan or :not-nan, TARGET is the argument X inside (logand X mask), and FMT is
     :f32, :f64, :v4f32, or :v2f64; else (values nil nil nil)."
    (labels ((width-ok-p (min-w fmt)
               (or (null min-w) (>= min-w (if (eq fmt :f32) 32 64))))
             (min-opt-w (a b)
               (cond ((null a) b) ((null b) a) (t (min a b))))
             (abs-mask-target (arg)
               (let ((u (ftz-unwrap-move arg)))
                 (when (and (consp u) (eq (car u) :op) (eq (ftz-tile-equivariant-kind (second u)) :comb))
                   (let* ((tl (and (fboundp 'tile-lookup) (tile-lookup (second u))))
                          (cparams (getf tl :params))
                          (cargs (cddddr u)))
                     (multiple-value-bind (cbd out-w) (ftz-strip-wrap-sext (getf tl :body))
                       (when (and (consp cbd) (symbolp (car cbd))
                                  (string-equal (symbol-name (car cbd)) "LOGAND")
                                  (= (length cbd) 3)
                                  (= (length cparams) 2)
                                  (= (length cargs) 2))
                         (multiple-value-bind (s1 w1) (ftz-strip-wrap-sext (second cbd))
                           (multiple-value-bind (s2 w2) (ftz-strip-wrap-sext (third cbd))
                             (let ((p1 (and (symbolp s1) (position s1 cparams)))
                                   (p2 (and (symbolp s2) (position s2 cparams))))
                               (when (and p1 p2 (/= p1 p2))
                                 (let* ((a1 (nth p1 cargs))
                                        (a2 (nth p2 cargs))
                                        (c1 (ftz-const-int a1))
                                        (c2 (ftz-const-int a2))
                                        (mw (min-opt-w out-w (min-opt-w w1 w2))))
                                   (cond
                                     ((and (eql c1 #x7FFFFFFF) (width-ok-p mw :f32)) (values :f32 a2))
                                     ((and (eql c2 #x7FFFFFFF) (width-ok-p mw :f32)) (values :f32 a1))
                                     ((and (eql c1 #x7FFFFFFFFFFFFFFF) (width-ok-p mw :f64)) (values :f64 a2))
                                     ((and (eql c2 #x7FFFFFFFFFFFFFFF) (width-ok-p mw :f64)) (values :f64 a1))
                                     (t (values nil nil))))))))))))))
             (vec-abs-mask-target (arg lw)
               (let ((u (ftz-unwrap-move arg))
                     (want-mask (if (= lw 32) #x7FFFFFFF #x7FFFFFFFFFFFFFFF)))
                 (when (and (consp u) (eq (car u) :op) (eq (ftz-tile-equivariant-kind (second u)) :comb))
                   (let* ((tl (and (fboundp 'tile-lookup) (tile-lookup (second u))))
                          (cparams (getf tl :params))
                          (cargs (cddddr u)))
                     (when (and (= (length cparams) 2) (= (length cargs) 2))
                       (multiple-value-bind (cbd out-w) (ftz-strip-wrap-sext (getf tl :body))
                         (when (or (null out-w) (>= out-w 128))
                           (cond
                             ((and (consp cbd) (symbolp (car cbd))
                                   (string-equal (symbol-name (car cbd)) "LOGAND")
                                   (= (length cbd) 3))
                              (multiple-value-bind (s1 w1) (ftz-strip-wrap-sext (second cbd))
                                (multiple-value-bind (s2 w2) (ftz-strip-wrap-sext (third cbd))
                                  (let ((p1 (and (symbolp s1) (position s1 cparams)))
                                        (p2 (and (symbolp s2) (position s2 cparams)))
                                        (mw (min-opt-w w1 w2)))
                                    (when (and p1 p2 (/= p1 p2) (or (null mw) (>= mw 128)))
                                      (let* ((a1 (nth p1 cargs))
                                             (a2 (nth p2 cargs))
                                             (c1 (ftz-lane-const-int a1 lw))
                                             (c2 (ftz-lane-const-int a2 lw)))
                                        (cond ((eql c1 want-mask) a2)
                                              ((eql c2 want-mask) a1)
                                              (t nil))))))))
                             ((and (consp cbd) (symbolp (car cbd))
                                   (string-equal (symbol-name (car cbd)) "VMAP")
                                   (= (length cbd) 5)
                                   (eql (second cbd) lw)
                                   (consp (third cbd)) (eq (car (third cbd)) 'lambda)
                                   (= (length (third cbd)) 3)
                                   (listp (second (third cbd)))
                                   (= (length (second (third cbd))) 2))
                              (let* ((lps (second (third cbd)))
                                     (lp0 (first lps))
                                     (lp1 (second lps)))
                                (multiple-value-bind (lb lbw) (ftz-strip-wrap-sext (third (third cbd)))
                                  (when (and (not (eq lp0 lp1))
                                             (or (null lbw) (>= lbw lw))
                                             (consp lb) (symbolp (car lb))
                                             (string-equal (symbol-name (car lb)) "LOGAND")
                                             (= (length lb) 3))
                                    (multiple-value-bind (ls1 lw1) (ftz-strip-wrap-sext (second lb))
                                      (multiple-value-bind (ls2 lw2) (ftz-strip-wrap-sext (third lb))
                                        (let ((lmw (min-opt-w lw1 lw2)))
                                          (when (and (or (null lmw) (>= lmw lw))
                                                     (or (and (eq ls1 lp0) (eq ls2 lp1))
                                                         (and (eq ls1 lp1) (eq ls2 lp0))))
                                            (multiple-value-bind (s1 w1) (ftz-strip-wrap-sext (fourth cbd))
                                              (multiple-value-bind (s2 w2) (ftz-strip-wrap-sext (fifth cbd))
                                                (let ((p1 (and (symbolp s1) (position s1 cparams)))
                                                      (p2 (and (symbolp s2) (position s2 cparams)))
                                                      (mw (min-opt-w w1 w2)))
                                                  (when (and p1 p2 (/= p1 p2) (or (null mw) (>= mw 128)))
                                                    (let* ((a1 (nth p1 cargs))
                                                           (a2 (nth p2 cargs))
                                                           (c1 (ftz-lane-const-int a1 lw))
                                                           (c2 (ftz-lane-const-int a2 lw)))
                                                      (cond ((eql c1 want-mask) a2)
                                                            ((eql c2 want-mask) a1)
                                                            (t nil)))))))))))))))
                             (t nil)))))))))
             (resolve-arg (expr)
               (multiple-value-bind (s w) (ftz-strip-wrap-sext expr)
                 (cond ((integerp s) (values s w))
                       ((symbolp s)
                        (let ((pos (position s params)))
                          (if pos (values (nth pos args) w) (values nil nil))))
                       (t (values nil nil)))))
             (flip-sense (s)
               (case s
                 (:nan :not-nan)
                 (:not-nan :nan)
                 (t nil))))
      (cond
        ((and (consp bd) (symbolp (car bd))
              (member (symbol-name (car bd)) '(">" "<" ">=" "<=") :test #'string-equal)
              (= (length bd) 3))
         (let ((nm (symbol-name (car bd))))
           (multiple-value-bind (a wa) (resolve-arg (second bd))
             (multiple-value-bind (b wb) (resolve-arg (third bd))
               (if (and a b)
                   (multiple-value-bind (fa ta) (abs-mask-target a)
                     (multiple-value-bind (fb tb) (abs-mask-target b)
                       (let ((ca (ftz-const-int a)) (cb (ftz-const-int b))
                             (mw (min-opt-w wa wb)))
                         (cond
                           ((and (string-equal nm ">")
                                 (or (and (eq fa :f32) (eql cb #x7F800000) (width-ok-p mw :f32))
                                     (and (eq fa :f64) (eql cb #x7FF0000000000000) (width-ok-p mw :f64))))
                            (values :nan ta fa))
                           ((and (string-equal nm ">=")
                                 (or (and (eq fa :f32) (eql cb #x7F800001) (width-ok-p mw :f32))
                                     (and (eq fa :f64) (eql cb #x7FF0000000000001) (width-ok-p mw :f64))))
                            (values :nan ta fa))
                           ((and (string-equal nm "<")
                                 (or (and (eq fb :f32) (eql ca #x7F800000) (width-ok-p mw :f32))
                                     (and (eq fb :f64) (eql ca #x7FF0000000000000) (width-ok-p mw :f64))))
                            (values :nan tb fb))
                           ((and (string-equal nm "<=")
                                 (or (and (eq fb :f32) (eql ca #x7F800001) (width-ok-p mw :f32))
                                     (and (eq fb :f64) (eql ca #x7FF0000000000001) (width-ok-p mw :f64))))
                            (values :nan tb fb))
                           ((and (string-equal nm "<=")
                                 (or (and (eq fa :f32) (eql cb #x7F800000) (width-ok-p mw :f32))
                                     (and (eq fa :f64) (eql cb #x7FF0000000000000) (width-ok-p mw :f64))))
                            (values :not-nan ta fa))
                           ((and (string-equal nm "<")
                                 (or (and (eq fa :f32) (eql cb #x7F800001) (width-ok-p mw :f32))
                                     (and (eq fa :f64) (eql cb #x7FF0000000000001) (width-ok-p mw :f64))))
                            (values :not-nan ta fa))
                           ((and (string-equal nm ">=")
                                 (or (and (eq fb :f32) (eql ca #x7F800000) (width-ok-p mw :f32))
                                     (and (eq fb :f64) (eql ca #x7FF0000000000000) (width-ok-p mw :f64))))
                            (values :not-nan tb fb))
                           ((and (string-equal nm ">")
                                 (or (and (eq fb :f32) (eql ca #x7F800001) (width-ok-p mw :f32))
                                     (and (eq fb :f64) (eql ca #x7FF0000000000001) (width-ok-p mw :f64))))
                            (values :not-nan tb fb))
                           (t (values nil nil nil))))))
                   (values nil nil nil))))))
        ((and (consp bd) (symbolp (car bd))
              (string-equal (symbol-name (car bd)) "VMAP")
              (= (length bd) 5)
              (member (second bd) '(32 64))
              (consp (third bd)) (eq (car (third bd)) 'lambda)
              (= (length (third bd)) 3)
              (listp (second (third bd)))
              (= (length (second (third bd))) 2))
         (let* ((lw (second bd))
                (vfmt (if (= lw 32) :v4f32 :v2f64))
                (inf-c (if (= lw 32) #x7F800000 #x7FF0000000000000))
                (inf1-c (if (= lw 32) #x7F800001 #x7FF0000000000001))
                (lps (second (third bd)))
                (lp0 (first lps))
                (lp1 (second lps))
                (inv nil))
           (multiple-value-bind (v0 vw0) (resolve-arg (fourth bd))
             (multiple-value-bind (v1 vw1) (resolve-arg (fifth bd))
               (let ((vmw (min-opt-w vw0 vw1)))
                 (if (and v0 v1 (not (eq lp0 lp1)) (or (null vmw) (>= vmw 128)))
                     (multiple-value-bind (lb lbw) (ftz-strip-wrap-sext (third (third bd)))
                       (when (and (consp lb) (symbolp (car lb))
                                  (string-equal (symbol-name (car lb)) "B2I") (= (length lb) 2))
                         (multiple-value-bind (ib ibw) (ftz-strip-wrap-sext (second lb))
                           (setq lb ib lbw (min-opt-w lbw ibw))))
                       (let ((cmp lb) (arms-ok t))
                         (when (and (consp lb) (symbolp (car lb))
                                    (string-equal (symbol-name (car lb)) "IF") (= (length lb) 4))
                           (let ((tv (ftz-strip-wrap-sext (third lb)))
                                 (fv (ftz-strip-wrap-sext (fourth lb))))
                             (cond ((and (integerp tv) (/= tv 0) (eql fv 0))
                                    (setq cmp (ftz-strip-wrap-sext (second lb))))
                                   ((and (eql tv 0) (integerp fv) (/= fv 0))
                                    (setq cmp (ftz-strip-wrap-sext (second lb)) inv t))
                                   (t (setq arms-ok nil)))))
                         (if (and arms-ok (or (null lbw) (>= lbw lw))
                                  (consp cmp) (symbolp (car cmp))
                                  (member (symbol-name (car cmp)) '(">" "<" ">=" "<=") :test #'string-equal)
                                  (= (length cmp) 3))
                             (let ((nm (symbol-name (car cmp))))
                               (multiple-value-bind (s1 w1) (ftz-strip-wrap-sext (second cmp))
                                 (multiple-value-bind (s2 w2) (ftz-strip-wrap-sext (third cmp))
                                   (let* ((a (cond ((eq s1 lp0) v0) ((eq s1 lp1) v1) ((integerp s1) s1) (t nil)))
                                          (b (cond ((eq s2 lp0) v0) ((eq s2 lp1) v1) ((integerp s2) s2) (t nil)))
                                          (mw (min-opt-w w1 w2)))
                                     (if (and a b (or (null mw) (>= mw lw)))
                                         (let* ((ta (and (not (integerp a)) (vec-abs-mask-target a lw)))
                                                (tb (and (not (integerp b)) (vec-abs-mask-target b lw)))
                                                (ca (if (integerp a) a (ftz-lane-const-int a lw)))
                                                (cb (if (integerp b) b (ftz-lane-const-int b lw))))
                                           (multiple-value-bind (sense target)
                                               (cond
                                                 ((and (string-equal nm ">") ta (eql cb inf-c)) (values :nan ta))
                                                 ((and (string-equal nm ">=") ta (eql cb inf1-c)) (values :nan ta))
                                                 ((and (string-equal nm "<") tb (eql ca inf-c)) (values :nan tb))
                                                 ((and (string-equal nm "<=") tb (eql ca inf1-c)) (values :nan tb))
                                                 ((and (string-equal nm "<=") ta (eql cb inf-c)) (values :not-nan ta))
                                                 ((and (string-equal nm "<") ta (eql cb inf1-c)) (values :not-nan ta))
                                                 ((and (string-equal nm ">=") tb (eql ca inf-c)) (values :not-nan tb))
                                                 ((and (string-equal nm ">") tb (eql ca inf1-c)) (values :not-nan tb))
                                                 (t (values nil nil)))
                                             (if sense
                                                 (values (if inv (flip-sense sense) sense) target vfmt)
                                                 (values nil nil nil))))
                                         (values nil nil nil))))))
                             (values nil nil nil))))
                     (values nil nil nil)))))))
        (t (values nil nil nil)))))

  (defun ftz-nan-mag-test-target (p)
    "If :comb plan node P is a NaN-only magnitude test evaluating to non-zero iff X is NaN
     (e.g. (|x| > Inf) or (IF (|x| > Inf) nz 0)), return (values (ftz-unwrap-move X) fmt); else (values nil nil)."
    (let ((u (ftz-unwrap-move p)))
      (if (and (consp u) (eq (car u) :op) (eq (ftz-tile-equivariant-kind (second u)) :comb))
          (let* ((tl (and (fboundp 'tile-lookup) (tile-lookup (second u))))
                 (params (getf tl :params))
                 (args (cddddr u))
                 (bd (ftz-strip-wrap-sext (getf tl :body))))
            (if (and bd (= (length params) (length args)))
                (progn
                  (when (and (consp bd) (symbolp (car bd))
                             (string-equal (symbol-name (car bd)) "B2I") (= (length bd) 2))
                    (setq bd (ftz-strip-wrap-sext (second bd))))
                  (cond
                    ((and (consp bd) (symbolp (car bd))
                          (string-equal (symbol-name (car bd)) "IF") (= (length bd) 4))
                     (multiple-value-bind (sense target fmt)
                         (ftz-nan-mag-cmp-info (ftz-strip-wrap-sext (second bd)) params args)
                       (flet ((arm-const (expr)
                                (let ((s (ftz-strip-wrap-sext expr)))
                                  (cond ((integerp s) s)
                                        ((symbolp s)
                                         (let ((pos (position s params)))
                                           (and pos (ftz-const-int (nth pos args)))))
                                        (t nil)))))
                         (let ((tv (arm-const (third bd)))
                               (fv (arm-const (fourth bd))))
                           (cond
                             ((and (eq sense :nan) (integerp tv) (/= tv 0) (eql fv 0))
                              (values (ftz-unwrap-move target) fmt))
                             ((and (eq sense :not-nan) (eql tv 0) (integerp fv) (/= fv 0))
                              (values (ftz-unwrap-move target) fmt))
                             (t (values nil nil)))))))
                    (t
                     (multiple-value-bind (sense target fmt) (ftz-nan-mag-cmp-info bd params args)
                       (if (eq sense :nan)
                           (values (ftz-unwrap-move target) fmt)
                           (values nil nil))))))
                (values nil nil)))
          (values nil nil))))

  (defun ftz-sign-flip-info (p)
    "If :comb plan node P is a pure IEEE-754 sign-bit flip (LOGXOR or VMAP LOGXOR with a scalar/vector
     sign-bit mask or VSPLAT sign mask, distinct params, and unstripped width >= format width,
     stripping WRAP only, never SEXT),
     return (values arg fmt) where FMT is :f32, :f64, :v2f32, :v4f32, or :v2f64; else (values nil nil)."
    (labels ((min-opt-w (a b) (cond ((null a) b) ((null b) a) (t (min a b))))
             (vsplat-mask-fmt (node mw lane-w)
               (let ((u (ftz-unwrap-move node)))
                 (when (and (consp u) (eq (car u) :leaf) (consp (second u))
                            (symbolp (car (second u)))
                            (string-equal (symbol-name (car (second u))) "VSPLAT")
                            (= (length (second u)) 3))
                   (let ((sw (second (second u)))
                         (sv (third (second u))))
                     (cond
                       ((and (eql sw 32) (eql sv #x80000000)
                             (or (null lane-w) (eql lane-w 32))
                             (or (null mw) (>= mw 128)))
                        :v4f32)
                       ((and (eql sw 64) (eql sv #x8000000000000000)
                             (or (null lane-w) (eql lane-w 64))
                             (or (null mw) (>= mw 128)))
                        :v2f64)
                       (t nil))))))
             (mask-fmt (node mw lane-w)
               (or (vsplat-mask-fmt node mw lane-w)
                   (let ((c (ftz-const-int node)))
                     (cond
                       ((and (null lane-w) (eql c #x80000000) (or (null mw) (>= mw 32))) :f32)
                       ((and (null lane-w) (eql c #x8000000000000000) (or (null mw) (>= mw 64))) :f64)
                       ((and (or (null lane-w) (eql lane-w 32))
                             (eql c #x8000000080000000) (or (null mw) (>= mw 64))) :v2f32)
                       ((and (or (null lane-w) (eql lane-w 32))
                             (eql c #x80000000800000008000000080000000) (or (null mw) (>= mw 128))) :v4f32)
                       ((and (or (null lane-w) (eql lane-w 64))
                             (eql c #x80000000000000008000000000000000) (or (null mw) (>= mw 128))) :v2f64)
                       (t nil)))))
             (vmap-xor-args (cbd params)
               (when (and (consp cbd) (symbolp (car cbd))
                          (string-equal (symbol-name (car cbd)) "VMAP")
                          (= (length cbd) 5)
                          (member (second cbd) '(32 64))
                          (consp (third cbd)) (eq (car (third cbd)) 'lambda)
                          (= (length (third cbd)) 3)
                          (listp (second (third cbd)))
                          (= (length (second (third cbd))) 2))
                 (let* ((lw (second cbd))
                        (lps (second (third cbd)))
                        (lp0 (first lps))
                        (lp1 (second lps)))
                   (multiple-value-bind (lb lbw) (ftz-strip-wrap-only (third (third cbd)))
                     (when (and (not (eq lp0 lp1))
                                (or (null lbw) (>= lbw lw))
                                (consp lb) (symbolp (car lb))
                                (string-equal (symbol-name (car lb)) "LOGXOR")
                                (= (length lb) 3)
                                (or (and (eq (second lb) lp0) (eq (third lb) lp1))
                                    (and (eq (second lb) lp1) (eq (third lb) lp0))))
                       (multiple-value-bind (s1 w1) (ftz-strip-wrap-only (fourth cbd))
                         (multiple-value-bind (s2 w2) (ftz-strip-wrap-only (fifth cbd))
                           (let ((p1 (and (symbolp s1) (position s1 params)))
                                 (p2 (and (symbolp s2) (position s2 params))))
                             (when (and p1 p2 (/= p1 p2))
                               (values p1 p2 (min-opt-w w1 w2) lw)))))))))))
      (if (and (consp p) (eq (car p) :op) (eq (ftz-tile-equivariant-kind (second p)) :comb))
          (let* ((tl (and (fboundp 'tile-lookup) (tile-lookup (second p))))
                 (params (getf tl :params))
                 (args (cddddr p)))
            (if (and tl (= (length params) 2) (= (length args) 2))
                (multiple-value-bind (cbd out-w) (ftz-strip-wrap-only (getf tl :body))
                  (cond
                    ((and (consp cbd) (symbolp (car cbd))
                          (string-equal (symbol-name (car cbd)) "LOGXOR")
                          (= (length cbd) 3))
                     (multiple-value-bind (s1 w1) (ftz-strip-wrap-only (second cbd))
                       (multiple-value-bind (s2 w2) (ftz-strip-wrap-only (third cbd))
                         (let ((p1 (and (symbolp s1) (position s1 params)))
                               (p2 (and (symbolp s2) (position s2 params))))
                           (if (and p1 p2 (/= p1 p2))
                               (let* ((a1 (nth p1 args))
                                      (a2 (nth p2 args))
                                      (mw (min-opt-w out-w (min-opt-w w1 w2)))
                                      (f1 (mask-fmt a1 mw nil))
                                      (f2 (mask-fmt a2 mw nil)))
                                 (cond (f1 (values a2 f1))
                                       (f2 (values a1 f2))
                                       (t (values nil nil))))
                               (values nil nil))))))
                    (t
                     (multiple-value-bind (p1 p2 vw lw) (vmap-xor-args cbd params)
                       (if p1
                           (let* ((a1 (nth p1 args))
                                  (a2 (nth p2 args))
                                  (mw (min-opt-w out-w vw))
                                  (f1 (mask-fmt a1 mw lw))
                                  (f2 (mask-fmt a2 mw lw)))
                             (cond (f1 (values a2 f1))
                                   (f2 (values a1 f2))
                                   (t (values nil nil))))
                           (values nil nil))))))
                (values nil nil)))
          (values nil nil))))

  (defun ftz-op-accepts-sflip-p (op sfmt)
    "T iff hardware FP/FP2I/CMP tile OP consumes floating-point operand(s) matching sign-flip format SFMT."
    (let* ((tl (and (fboundp 'tile-lookup) (tile-lookup op)))
           (bd (and tl (getf tl :body)))
           (is-vec (member sfmt '(:v2f32 :v4f32 :v2f64)))
           (want-fmt (cond ((member sfmt '(:f32 :v2f32 :v4f32)) :f32)
                           ((member sfmt '(:f64 :v2f64)) :f64)
                           (t nil))))
      (when (and bd want-fmt
                 (if is-vec
                     (ftz-body-has-sym-p bd '("VMAP" "PACK-LANES"))
                     (not (ftz-body-has-sym-p bd '("VMAP" "PACK-LANES")))))
        (let ((seen-match nil) (seen-mismatch nil))
          (labels ((walk (e)
                     (when (consp e)
                       (let ((hd (car e)))
                         (when (and (symbolp hd) (consp (cdr e)))
                           (let ((nm (symbol-name hd)))
                             (cond
                               ((and (member nm '("FCVT" "IEEE-CVT") :test #'string-equal)
                                     (>= (length e) 3))
                                (if (eq (third e) want-fmt)
                                    (setq seen-match t)
                                    (setq seen-mismatch t)))
                               ((member nm '("FADD" "FSUB" "FMUL" "FDIV" "FSQRT" "FFMA"
                                             "FCVT-TO-INT" "FROUND-INT" "FEQ" "FLT" "FLE" "FUNORD"
                                             "IEEE-ADD" "IEEE-SUB" "IEEE-MUL" "IEEE-DIV" "IEEE-SQRT"
                                             "IEEE-FMA" "IEEE-TO-INT" "IEEE-ROUND-INT" "IEEE-CMP")
                                        :test #'string-equal)
                                (if (eq (second e) want-fmt)
                                    (setq seen-match t)
                                    (setq seen-mismatch t)))))))
                       (dolist (c (cdr e)) (walk c)))))
            (walk bd))
          (and seen-match (not seen-mismatch))))))

  (defun ftz-const-lane-shift-arg (p)
    "If 2-arg :op plan node P is a byte-shift (ASH src (- (* (IF (> imm 15) 16 imm) 8))) whose
     constant immediate IMM is a 32-bit/64-bit lane boundary (0, 4, 8, 12, or 16 bytes),
     return (values SRC ALIGN) where ALIGN is :f32 for 4/12-byte shifts and :any for 0/8/16-byte shifts;
     else (values nil nil)."
    (if (and (consp p) (eq (car p) :op))
        (let* ((tl (and (fboundp 'tile-lookup) (tile-lookup (second p))))
               (params (and tl (getf tl :params)))
               (args (cddddr p)))
          (if (and tl (= (length params) 2) (= (length args) 2))
              (multiple-value-bind (bd out-w) (ftz-strip-wrap-only (getf tl :body))
                (if (and (or (null out-w) (>= out-w 64))
                         (consp bd) (symbolp (car bd))
                         (string-equal (symbol-name (car bd)) "ASH")
                         (= (length bd) 3))
                    (let ((src-pos (and (symbolp (second bd)) (position (second bd) params)))
                          (amt (third bd)))
                      (if (and src-pos (consp amt) (symbolp (car amt))
                               (string-equal (symbol-name (car amt)) "-")
                               (= (length amt) 2))
                          (let ((mul (second amt)))
                            (if (and (consp mul) (symbolp (car mul))
                                     (string-equal (symbol-name (car mul)) "*")
                                     (= (length mul) 3)
                                     (eql (third mul) 8))
                                (let* ((cnt (second mul))
                                       (imm-sym
                                         (cond ((symbolp cnt) cnt)
                                               ((and (consp cnt) (symbolp (car cnt))
                                                     (string-equal (symbol-name (car cnt)) "IF")
                                                     (= (length cnt) 4)
                                                     (eql (third cnt) 16)
                                                     (symbolp (fourth cnt)))
                                                (let ((c (ftz-strip-wrap-only (second cnt))))
                                                  (when (and (consp c) (symbolp (car c))
                                                             (string-equal (symbol-name (car c)) ">")
                                                             (= (length c) 3)
                                                             (eq (ftz-strip-wrap-only (second c)) (fourth cnt))
                                                             (eql (third c) 15))
                                                    (fourth cnt))))
                                               (t nil)))
                                       (imm-pos (and imm-sym (position imm-sym params))))
                                  (if (and imm-pos (/= imm-pos src-pos))
                                      (let ((n (ftz-const-int (nth imm-pos args))))
                                        (if (and (integerp n) (<= 0 n 16) (zerop (mod (* n 8) 32)))
                                            (values (nth src-pos args)
                                                    (if (zerop (mod n 8)) :any :f32))
                                            (values nil nil)))
                                      (values nil nil)))
                                (values nil nil)))
                          (values nil nil)))
                    (values nil nil)))
              (values nil nil)))
        (values nil nil)))

  (defun ftz-vec-fp-fmt-p (p sfmt)
    "T iff plan node P is a vector (VMAP/PACK-LANES, non-int-convert) :fp op whose lane format
     matches SFMT (:v2f32/:v4f32 -> :f32, :v2f64 -> :f64)."
    (let ((fmt (cond ((member sfmt '(:v2f32 :v4f32)) :f32)
                     ((eq sfmt :v2f64) :f64)
                     (t nil))))
      (when (and fmt (consp p) (eq (car p) :op) (eq (ftz-tile-equivariant-kind (second p)) :fp))
        (let* ((tl (and (fboundp 'tile-lookup) (tile-lookup (second p))))
               (bd (and tl (getf tl :body))))
          (when (and bd (ftz-body-has-sym-p bd '("VMAP" "PACK-LANES"))
                     (not (ftz-body-has-sym-p bd '("FCVT-TO-INT" "IEEE-TO-INT"))))
            (let ((seen-match nil) (seen-mismatch nil))
              (labels ((walk (e)
                         (when (consp e)
                           (let ((hd (car e)))
                             (when (and (symbolp hd)
                                        (member (symbol-name hd)
                                                '("FADD" "FSUB" "FMUL" "FDIV" "FSQRT" "FFMA"
                                                  "FCVT" "INT-TO-F" "FROUND-INT"
                                                  "IEEE-ADD" "IEEE-SUB" "IEEE-MUL" "IEEE-DIV" "IEEE-SQRT"
                                                  "IEEE-FMA" "IEEE-CVT" "IEEE-FROM-INT" "IEEE-ROUND-INT")
                                                :test #'string-equal)
                                        (consp (cdr e)))
                               (if (eq (second e) fmt)
                                   (setq seen-match t)
                                   (setq seen-mismatch t))))
                           (dolist (c (cdr e)) (walk c)))))
                (walk bd))
              (and seen-match (not seen-mismatch))))))))

  (defun ftz-fp-sign-bit-test-p (p ok-fp-arg-fn &optional ok-branch-fn)
    "T iff :comb plan node P tests only the IEEE-754 sign bit of a float operand (bit 31 of :f32
     or bit 63 of :f64: e.g. unsigned 32-bit x > #x7FFFFFFF, 64-bit x > #x7FFFFFFFFFFFFFFF,
     bit-at 31/63, ash -31/-63, or fused IF over that predicate with branch operands satisfying OK-BRANCH-FN)."
    (labels ((width-ok-p (mw req) (or (null mw) (>= mw req)))
             (resolve-wrap (e params args)
               (multiple-value-bind (s w) (ftz-strip-wrap-only e)
                 (cond ((integerp s) (values s w))
                       ((symbolp s)
                        (let ((pos (position s params)))
                          (if pos (values (nth pos args) w) (values nil nil))))
                       (t (values nil nil)))))
             (resolve (e params args)
               (multiple-value-bind (s w) (ftz-strip-wrap-sext e)
                 (cond ((integerp s) (values s w))
                       ((symbolp s)
                        (let ((pos (position s params)))
                          (if pos (values (nth pos args) w) (values nil nil))))
                       (t (values nil nil)))))
             (sign-cmp-target (expr params args)
               (let ((e (ftz-strip-wrap-sext expr)))
                 (if (and (consp e) (symbolp (car e)) (= (length e) 3))
                     (let ((nm (symbol-name (car e))))
                       (cond
                         ((member nm '(">" "<=" ">=" "<") :test #'string-equal)
                          (multiple-value-bind (res rfmt)
                              (multiple-value-bind (a wa) (resolve-wrap (second e) params args)
                                (multiple-value-bind (b wb) (resolve-wrap (third e) params args)
                                  (if (and a b)
                                      (let ((ca (ftz-const-int a))
                                            (cb (ftz-const-int b)))
                                        (cond
                                          ((and (member nm '(">" "<=") :test #'string-equal)
                                                (eql cb #x7FFFFFFF) (eql wa 32))
                                           (values a :f32))
                                          ((and (member nm '(">" "<=") :test #'string-equal)
                                                (eql cb #x7FFFFFFFFFFFFFFF) (or (null wa) (eql wa 64)))
                                           (values a :f64))
                                          ((and (member nm '("<" ">=") :test #'string-equal)
                                                (eql ca #x7FFFFFFF) (eql wb 32))
                                           (values b :f32))
                                          ((and (member nm '("<" ">=") :test #'string-equal)
                                                (eql ca #x7FFFFFFFFFFFFFFF) (or (null wb) (eql wb 64)))
                                           (values b :f64))
                                          ((and (member nm '(">=" "<") :test #'string-equal)
                                                (eql cb #x80000000) (eql wa 32))
                                           (values a :f32))
                                          ((and (member nm '(">=" "<") :test #'string-equal)
                                                (eql cb #x8000000000000000) (or (null wa) (eql wa 64)))
                                           (values a :f64))
                                          ((and (member nm '("<=" ">") :test #'string-equal)
                                                (eql ca #x80000000) (eql wb 32))
                                           (values b :f32))
                                          ((and (member nm '("<=" ">") :test #'string-equal)
                                                (eql ca #x8000000000000000) (or (null wb) (eql wb 64)))
                                           (values b :f64))
                                          (t (values nil nil))))
                                      (values nil nil))))
                            (if res
                                (values res rfmt)
                                (multiple-value-bind (a wa) (resolve (second e) params args)
                                  (multiple-value-bind (b wb) (resolve (third e) params args)
                                    (declare (ignore wb))
                                    (if (and a b
                                             (member nm '("<" ">=") :test #'string-equal)
                                             (eql (ftz-const-int b) 0)
                                             (consp (second e)) (symbolp (car (second e)))
                                             (string-equal (symbol-name (car (second e))) "SEXT")
                                             (= (length (second e)) 3)
                                             (member (second (second e)) '(32 64))
                                             (eql wa (second (second e))))
                                        (values a (if (= wa 32) :f32 :f64))
                                        (values nil nil)))))))
                         ((and (string-equal nm "BIT-AT") (member (third e) '(31 63)))
                          (multiple-value-bind (a wa) (resolve (second e) params args)
                            (if (and a (width-ok-p wa (1+ (third e))))
                                (values a (if (= (third e) 31) :f32 :f64))
                                (values nil nil))))
                         ((and (string-equal nm "ASH") (member (third e) '(-31 -63)))
                          (multiple-value-bind (a wa) (resolve (second e) params args)
                            (if (and a (eql wa (- 1 (third e))))
                                (values a (if (= (third e) -31) :f32 :f64))
                                (values nil nil))))
                         (t (values nil nil))))
                     (values nil nil)))))
      (when (and (consp p) (eq (car p) :op) (eq (ftz-tile-equivariant-kind (second p)) :comb))
        (let* ((tl (and (fboundp 'tile-lookup) (tile-lookup (second p))))
               (params (getf tl :params))
               (args (cddddr p))
               (bd (ftz-strip-wrap-sext (getf tl :body))))
          (when (and bd (= (length params) (length args)))
            (when (and (consp bd) (symbolp (car bd)) (string-equal (symbol-name (car bd)) "B2I") (= (length bd) 2))
              (setq bd (ftz-strip-wrap-sext (second bd))))
            (if (and (consp bd) (symbolp (car bd))
                     (string-equal (symbol-name (car bd)) "IF") (= (length bd) 4))
                (multiple-value-bind (target fmt) (sign-cmp-target (second bd) params args)
                  (labels ((branch-ok-p (e)
                             (cond ((integerp e) t)
                                   ((keywordp e) t)
                                   ((symbolp e)
                                    (let ((pos (position e params)))
                                      (if pos
                                          (and ok-branch-fn (funcall ok-branch-fn (nth pos args)))
                                          t)))
                                   ((consp e) (every #'branch-ok-p (cdr e)))
                                   (t nil))))
                    (and target (funcall ok-fp-arg-fn target fmt)
                         (branch-ok-p (third bd))
                         (branch-ok-p (fourth bd)))))
                (multiple-value-bind (target fmt) (sign-cmp-target bd params args)
                  (and target (funcall ok-fp-arg-fn target fmt)))))))))

  (defun ftz-rna-round-info (p)
    "If plan node P is the exact non-NaN scalar FP-ROUND-AWAY-FORM (:rna) over :f32 or :f64:
       (logior (logand a sign)
               (if (< y one) (if (< y half) 0 one) (if (< dlo dhi) t0 c0)))
     where y = (logand a mag), t0 = (fround-int fmt :rtz y), c0 = (fround-int fmt :rup y),
     dlo = (- y t0), dhi = (- c0 y), return (values (ftz-unwrap-move a) fmt); else (values nil nil)."
    (labels ((min-opt-w (a b) (cond ((null a) b) ((null b) a) (t (min a b))))
             (width-ok-p (mw req) (or (null mw) (>= mw req)))
             (comb-binop-args (node want-op req-w)
               (let ((u (ftz-unwrap-move node)))
                 (when (and (consp u) (eq (car u) :op) (eq (ftz-tile-equivariant-kind (second u)) :comb))
                   (let* ((tl (and (fboundp 'tile-lookup) (tile-lookup (second u))))
                          (params (and tl (getf tl :params)))
                          (args (cddddr u)))
                     (when (and tl (= (length params) 2) (= (length args) 2))
                       (multiple-value-bind (cbd out-w) (ftz-strip-wrap-only (getf tl :body))
                         (when (and (width-ok-p out-w req-w)
                                    (consp cbd) (symbolp (car cbd))
                                    (string-equal (symbol-name (car cbd)) want-op)
                                    (= (length cbd) 3))
                           (multiple-value-bind (s1 w1) (ftz-strip-wrap-only (second cbd))
                             (multiple-value-bind (s2 w2) (ftz-strip-wrap-only (third cbd))
                               (let ((p1 (and (symbolp s1) (position s1 params)))
                                     (p2 (and (symbolp s2) (position s2 params))))
                                 (when (and p1 p2 (/= p1 p2)
                                            (width-ok-p (min-opt-w w1 w2) req-w))
                                   (values (nth p1 args) (nth p2 args)))))))))))))
             (resolve-wrap (expr params args)
               (multiple-value-bind (s w) (ftz-strip-wrap-only expr)
                 (cond ((integerp s) (values s w))
                       ((symbolp s)
                        (let ((pos (position s params)))
                          (if pos (values (nth pos args) w) (values nil nil))))
                       (t (values nil nil)))))
             (if-ucmp-lt (node req-w)
               ;; Canonicalize unsigned comparison IF to (values lhs rhs lt-arm ge-arm)
               (let ((u (ftz-unwrap-move node)))
                 (when (and (consp u) (eq (car u) :op) (eq (ftz-tile-equivariant-kind (second u)) :comb))
                   (let* ((tl (and (fboundp 'tile-lookup) (tile-lookup (second u))))
                          (params (and tl (getf tl :params)))
                          (args (cddddr u)))
                     (when (and tl (= (length params) (length args)))
                       (multiple-value-bind (bd out-w) (ftz-strip-wrap-only (getf tl :body))
                         (when (and (width-ok-p out-w req-w)
                                    (consp bd) (symbolp (car bd))
                                    (string-equal (symbol-name (car bd)) "IF")
                                    (= (length bd) 4))
                           (multiple-value-bind (tst tw) (ftz-strip-wrap-only (second bd))
                             (declare (ignore tw))
                             (when (and (consp tst) (symbolp (car tst)) (= (length tst) 3))
                               (let ((nm (symbol-name (car tst))))
                                 (when (member nm '("<" ">=" ">" "<=") :test #'string-equal)
                                   (multiple-value-bind (a wa) (resolve-wrap (second tst) params args)
                                     (multiple-value-bind (b wb) (resolve-wrap (third tst) params args)
                                       (multiple-value-bind (tv tvw) (resolve-wrap (third bd) params args)
                                         (multiple-value-bind (fv fvw) (resolve-wrap (fourth bd) params args)
                                           (when (and a b tv fv
                                                      (width-ok-p (min-opt-w wa wb) req-w)
                                                      (width-ok-p (min-opt-w tvw fvw) req-w))
                                             (cond
                                               ((string-equal nm "<")  (values a b tv fv))
                                               ((string-equal nm ">=") (values a b fv tv))
                                               ((string-equal nm ">")  (values b a tv fv))
                                               ((string-equal nm "<=") (values b a fv tv)))))))))))))))))))
             (eval-rm (expr params args)
               (cond
                 ((keywordp expr) expr)
                 ((integerp expr) expr)
                 ((symbolp expr)
                  (let ((pos (position expr params)))
                    (and pos (ftz-const-int (nth pos args)))))
                 ((and (consp expr) (symbolp (car expr)))
                  (let ((nm (symbol-name (car expr)))
                        (vs (mapcar (lambda (x) (eval-rm x params args)) (cdr expr))))
                    (when (every #'integerp vs)
                      (cond ((string-equal nm "BIT-FIELD") (ldb (byte (third vs) (second vs)) (first vs)))
                            ((string-equal nm "BIT-AT") (ldb (byte 1 (second vs)) (first vs)))
                            ((string-equal nm "*") (apply #'* vs))
                            ((string-equal nm "+") (apply #'+ vs))
                            ((string-equal nm "LOGAND") (apply #'logand vs))
                            ((string-equal nm "ASH") (ash (first vs) (second vs)))
                            (t nil)))))
                 (t nil)))
             (rm-matches-p (v want-kw want-code)
               (or (eq v want-kw) (eql v want-code)))
             (abs-of-p (node a-u mag req-w)
               (multiple-value-bind (x y) (comb-binop-args node "LOGAND" req-w)
                 (and x y
                      (or (and (eql (ftz-const-int x) mag) (equal (ftz-unwrap-move y) a-u))
                          (and (eql (ftz-const-int y) mag) (equal (ftz-unwrap-move x) a-u))))))
             (fround-of-abs-p (node fmt want-kw want-code a-u mag req-w)
               (let ((u (ftz-unwrap-move node)))
                 (when (and (consp u) (eq (car u) :op) (eq (ftz-tile-equivariant-kind (second u)) :fp))
                   (let* ((tl (and (fboundp 'tile-lookup) (tile-lookup (second u))))
                          (params (and tl (getf tl :params)))
                          (args (cddddr u))
                          (bd (and tl (getf tl :body))))
                     (when (and bd (= (length params) (length args))
                                (not (ftz-body-has-sym-p bd '("VMAP" "PACK-LANES"))))
                       (let ((found nil) (bad nil))
                         (labels ((walk (e)
                                    (when (consp e)
                                      (when (symbolp (car e))
                                        (let ((nm (symbol-name (car e))))
                                          (cond
                                            ((and (member nm '("FROUND-INT" "IEEE-ROUND-INT") :test #'string-equal)
                                                  (= (length e) 4))
                                             (let ((rmv (eval-rm (third e) params args)))
                                               (multiple-value-bind (arg aw) (resolve-wrap (fourth e) params args)
                                                 (if (and (eq (second e) fmt)
                                                          (rm-matches-p rmv want-kw want-code)
                                                          arg (width-ok-p aw req-w)
                                                          (abs-of-p arg a-u mag req-w))
                                                     (setq found t)
                                                     (setq bad t)))))
                                            ((member nm '("FADD" "FSUB" "FMUL" "FDIV" "FSQRT" "FFMA"
                                                          "FCVT" "FCVT-TO-INT" "INT-TO-F"
                                                          "IEEE-ADD" "IEEE-SUB" "IEEE-MUL" "IEEE-DIV"
                                                          "IEEE-SQRT" "IEEE-FMA" "IEEE-CVT" "IEEE-TO-INT" "IEEE-FROM-INT")
                                                     :test #'string-equal)
                                             (setq bad t)))))
                                      (dolist (c (cdr e)) (walk c)))))
                           (walk bd))
                         (and found (not bad))))))))
             (check-body (sign-node mag-node)
               (multiple-value-bind (s1 s2) (comb-binop-args sign-node "LOGAND" 32)
                 (when (and s1 s2)
                   (let* ((c1 (ftz-const-int s1))
                          (c2 (ftz-const-int s2))
                          (fmt (cond ((or (eql c1 #x80000000) (eql c2 #x80000000)) :f32)
                                     ((or (eql c1 #x8000000000000000) (eql c2 #x8000000000000000)) :f64)
                                     (t nil)))
                          (a (cond ((or (eql c1 #x80000000) (eql c1 #x8000000000000000)) s2)
                                   ((or (eql c2 #x80000000) (eql c2 #x8000000000000000)) s1)
                                   (t nil))))
                     (when (and fmt a)
                       (let* ((req-w (if (eq fmt :f32) 32 64))
                              (mag (if (eq fmt :f32) #x7FFFFFFF #x7FFFFFFFFFFFFFFF))
                              (half (if (eq fmt :f32) #x3F000000 #x3FE0000000000000))
                              (one (if (eq fmt :f32) #x3F800000 #x3FF0000000000000))
                              (a-u (ftz-unwrap-move a)))
                         ;; Re-check sign LOGAND at exact format width (needed for :f64)
                         (when (nth-value 0 (comb-binop-args sign-node "LOGAND" req-w))
                           (multiple-value-bind (o-lhs o-rhs lt-one ge-one) (if-ucmp-lt mag-node req-w)
                             (when (and o-lhs (abs-of-p o-lhs a-u mag req-w) (eql (ftz-const-int o-rhs) one))
                               (multiple-value-bind (h-lhs h-rhs lt-half ge-half) (if-ucmp-lt lt-one req-w)
                                 (when (and h-lhs (abs-of-p h-lhs a-u mag req-w)
                                            (eql (ftz-const-int h-rhs) half)
                                            (eql (ftz-const-int lt-half) 0)
                                            (eql (ftz-const-int ge-half) one))
                                   (multiple-value-bind (d-lhs d-rhs lt-d ge-d) (if-ucmp-lt ge-one req-w)
                                     (when d-lhs
                                       (multiple-value-bind (dlo-y dlo-t) (comb-binop-args d-lhs "-" req-w)
                                         (multiple-value-bind (dhi-c dhi-y) (comb-binop-args d-rhs "-" req-w)
                                           (when (and dlo-y dhi-c
                                                      (abs-of-p dlo-y a-u mag req-w)
                                                      (abs-of-p dhi-y a-u mag req-w)
                                                      (equal (ftz-unwrap-move lt-d) (ftz-unwrap-move dlo-t))
                                                      (equal (ftz-unwrap-move ge-d) (ftz-unwrap-move dhi-c))
                                                      (fround-of-abs-p dlo-t fmt :rtz 2 a-u mag req-w)
                                                      (fround-of-abs-p dhi-c fmt :rup 3 a-u mag req-w))
                                             (values a-u fmt))))))))))))))))))
      (multiple-value-bind (o1 o2) (comb-binop-args p "LOGIOR" 32)
        (if (and o1 o2)
            (multiple-value-bind (a1 f1) (check-body o1 o2)
              (if a1
                  (if (or (eq f1 :f32) (nth-value 0 (comb-binop-args p "LOGIOR" 64)))
                      (values a1 f1)
                      (values nil nil))
                  (multiple-value-bind (a2 f2) (check-body o2 o1)
                    (if (and a2 (or (eq f2 :f32) (nth-value 0 (comb-binop-args p "LOGIOR" 64))))
                        (values a2 f2)
                        (values nil nil)))))
            (values nil nil)))))

  (defun ftz-nan-trap-covers-p (trap-plan target-plan)
    "T iff TRAP-PLAN is an unordered-NaN self-check or scalar NaN magnitude test covering every reachable arm of TARGET-PLAN."
    (let ((tu (ftz-unwrap-move trap-plan))
          (gu (ftz-unwrap-move target-plan)))
      (cond
        ((and (null gu) (eql (ftz-const-int tu) 0)) t)
        ((and (consp tu) (eq (car tu) :static) (consp gu) (eq (car gu) :static)
              (equal (second tu) (second gu)))
         (and (ftz-nan-trap-covers-p (third tu) (third gu))
              (ftz-nan-trap-covers-p (fourth tu) (fourth gu))))
        ((and (consp tu) (eq (car tu) :static))
         (and (ftz-nan-trap-covers-p (third tu) gu)
              (ftz-nan-trap-covers-p (fourth tu) gu)))
        (t
         (let ((checked (ftz-unord-self-check-target tu)))
           (if checked
               (or (equal checked gu)
                   (multiple-value-bind (sarg sfmt) (ftz-sign-flip-info gu)
                     (let ((su (and sarg (ftz-unwrap-move sarg))))
                       (and su (member sfmt '(:v2f32 :v4f32 :v2f64))
                            (equal checked su)
                            (ftz-vec-fp-fmt-p su sfmt)))))
               (multiple-value-bind (mtarget mfmt) (ftz-nan-mag-test-target tu)
                 (and mtarget
                      (or (and (equal mtarget gu) (ftz-scalar-fp-fmt-p gu mfmt))
                          (multiple-value-bind (sarg sfmt) (ftz-sign-flip-info gu)
                            (let ((su (and sarg (ftz-unwrap-move sarg))))
                              (and su (eq sfmt mfmt)
                                   (equal mtarget su)
                                   (ftz-scalar-fp-fmt-p su mfmt))))
                          (multiple-value-bind (rarg rfmt) (ftz-rna-round-info gu)
                            (and rarg (eq rfmt mfmt)
                                 (equal mtarget rarg))))))))))))

  (defun ftz-nan-mag-test-p (p ok-fp-arg-fn &optional ok-branch-fn)
    "T iff :comb plan node P is a NaN-only magnitude test (|x| > Inf) or fused (IF (|x| > Inf) a b)
     for :f32 or :f64, with X satisfying OK-FP-ARG-FN and IF branch operands satisfying OK-BRANCH-FN."
    (when (and (consp p) (eq (car p) :op) (eq (ftz-tile-equivariant-kind (second p)) :comb))
      (let* ((tl (and (fboundp 'tile-lookup) (tile-lookup (second p))))
             (params (getf tl :params))
             (args (cddddr p))
             (bd (ftz-strip-wrap-sext (getf tl :body))))
        (when (and bd (= (length params) (length args)))
          (when (and (consp bd) (symbolp (car bd)) (string-equal (symbol-name (car bd)) "B2I") (= (length bd) 2))
            (setq bd (ftz-strip-wrap-sext (second bd))))
          (if (and (consp bd) (symbolp (car bd))
                   (string-equal (symbol-name (car bd)) "IF") (= (length bd) 4))
              (multiple-value-bind (sense target fmt)
                  (ftz-nan-mag-cmp-info (ftz-strip-wrap-sext (second bd)) params args)
                (declare (ignore fmt))
                (labels ((branch-ok-p (e)
                           (cond ((integerp e) t)
                                 ((keywordp e) t)
                                 ((symbolp e)
                                  (let ((pos (position e params)))
                                    (if pos
                                        (and ok-branch-fn (funcall ok-branch-fn (nth pos args)))
                                        t)))
                                 ((consp e) (every #'branch-ok-p (cdr e)))
                                 (t nil))))
                  (and sense (funcall ok-fp-arg-fn target)
                       (branch-ok-p (third bd))
                       (branch-ok-p (fourth bd)))))
              (multiple-value-bind (sense target fmt) (ftz-nan-mag-cmp-info bd params args)
                (declare (ignore fmt))
                (and sense (funcall ok-fp-arg-fn target))))))))

  (defun ftz-narrow-int-slot-p (slot-form &optional isa)
    "T iff SLOT-FORM is a (:SLOT name ...) leaf whose state slot width on ISA is < 32 bits
     (e.g. 4-bit NZCV flags), never an FP/vector register."
    (when (and (consp slot-form) (eq (car slot-form) :slot) (symbolp (second slot-form)))
      (let ((w (and (integerp (third slot-form)) (third slot-form))))
        (if w
            (< w 32)
            (let* ((use-isa (or isa (and (boundp 'isel::*prove-isa*) isel::*prove-isa*)))
                   (isa-obj (and use-isa (core:find-isa use-isa)))
                   (st (and isa-obj (core:isa-state isa-obj)))
                   (sym (second slot-form)))
              (when st
                (or (let ((rf (find-if (lambda (r)
                                         (or (and (core::rf-name r) (core::same-name-p (core::rf-name r) sym))
                                             (and (core::rf-slot r) (core::same-name-p (core::rf-slot r) sym))))
                                       (core:find-regs st nil))))
                      (and rf
                           (not (member (core::rf-role rf) '(:fp :vec :vreg)))
                           (integerp (core::rf-width rf))
                           (< (core::rf-width rf) 32)))
                    (let ((sp (and #+ctil (get st '%struct-slots)
                                   #-ctil (find-class st nil)
                                   (find-if (lambda (s) (core::same-name-p (first s) sym))
                                            (core::struct-slot-specs st)))))
                      (when sp
                        (let ((bits (core::int-type-bits (second sp))))
                          (and (integerp bits) (< bits 32))))))))))))

  (defun ftz-plan-equivariant-p (writes &optional isa)
    "Verify WRITES is FTZ+DAZ-equivariant and return (values ok-p nan-traps-p pure-cmp-p):
     - OK-P: every non-trap write is composed solely of leaves, constants, pure moves, :STATIC choices,
       proved hardware :fp ops, :cmp FP compares, NaN-only magnitude tests (|x| > Inf), and integer
       boolean/mux combinators (:comb) strictly over :cmp/:int results and integer constants; and every (:trap)
       write (if any) is an unordered-NaN self-check covering the :fp result writes.
     - NAN-TRAPS-P: T when WRITES contains (:trap) unordered-NaN self-check(s) covering every :fp write.
     - PURE-CMP-P: T when WRITES has no :fp writes and no (:trap) writes, only pure :cmp results."
    (let ((fp-n 0) (cmp-n 0) (fp-writes nil) (trap-writes nil) (val-writes nil))
      (dolist (w writes)
        (if (and (consp (car w)) (eq (caar w) :trap))
            (push w trap-writes)
            (push w val-writes)))
      (labels ((fp-arg-p (p)
                 (let ((k (node-kind p)))
                   (and (member k '(:leaf :const :move :fp)) t)))
               (fp-op-arg-p (op p)
                 (let ((k (node-kind p)))
                   (or (member k '(:leaf :const :move :fp))
                       (and (consp k) (eq (car k) :sflip)
                            (ftz-op-accepts-sflip-p op (cdr k)))
                       (and (consp k) (eq (car k) :lane32)
                            (or (ftz-op-accepts-sflip-p op :f32)
                                (ftz-op-accepts-sflip-p op :v4f32))))))
               (fp-sign-arg-p (p fmt)
                 (let ((k (node-kind p)))
                   (cond
                     ((eq k :fp) (ftz-scalar-fp-fmt-p (ftz-unwrap-move p) fmt))
                     ((and (consp k) (eq (car k) :sflip)) (eq (cdr k) fmt))
                     ((and (consp k) (eq (car k) :lane32)) (eq fmt :f32))
                     ((member k '(:leaf :const :move)) t)
                     (t nil))))
               (cmp-arg-p (p)
                 (let ((k (node-kind p)))
                   (and (member k '(:cmp :int :const)) t)))
               (node-kind (p)
                 (cond
                   ((integerp p) :const)
                   ((atom p) :leaf)
                   ((member (car p) '(:const :imm)) :const)
                   ((eq (car p) :field) :int)
                   ((eq (car p) :slot)
                    (if (ftz-narrow-int-slot-p p isa) :int :leaf))
                   ((eq (car p) :leaf)
                    (cond ((integerp (second p)) :const)
                          ((nth-value 0 (ftz-vsplat-int p)) :const)
                          ((and (symbolp (second p)) (not (keywordp (second p)))) :int)
                          ((and (consp (second p)) (eq (car (second p)) :field)) :int)
                          ((and (consp (second p)) (eq (car (second p)) :slot)
                                (ftz-narrow-int-slot-p (second p) isa)) :int)
                          (t :leaf)))
                   ((eq (car p) :static)
                    (let ((k1 (node-kind (third p)))
                          (k2 (node-kind (fourth p))))
                      (when (and k1 k2)
                        (cond ((or (and (consp k1) (member (car k1) '(:sflip :lane32)))
                                   (and (consp k2) (member (car k2) '(:sflip :lane32))))
                               (when (equal k1 k2) k1))
                              ((or (eq k1 :fp) (eq k2 :fp)) :fp)
                              ((or (eq k1 :cmp) (eq k2 :cmp)) :cmp)
                              ((or (eq k1 :leaf) (eq k2 :leaf) (eq k1 :move) (eq k2 :move)) :leaf)
                              ((or (eq k1 :int) (eq k2 :int)) :int)
                              (t :const)))))
                   ((eq (car p) :op)
                    (let ((k (ftz-tile-equivariant-kind (second p)))
                          (args (cddddr p)))
                      (case k
                        (:fp
                         (when (every (lambda (a) (fp-op-arg-p (second p) a)) args)
                           (setq fp-n (1+ fp-n))
                           :fp))
                        (:fp2i
                         (when (every (lambda (a) (fp-op-arg-p (second p) a)) args)
                           (setq cmp-n (1+ cmp-n))
                           :cmp))
                        (:cmp
                         (when (every (lambda (a) (fp-op-arg-p (second p) a)) args)
                           (setq cmp-n (1+ cmp-n))
                           :cmp))
                        (:move
                         (let ((aks (mapcar #'node-kind args)))
                           (when (every #'identity aks)
                             (let ((tags (remove-if-not (lambda (x) (and (consp x) (member (car x) '(:sflip :lane32)))) aks)))
                               (cond ((member :fp aks)
                                      (when (null tags) :fp))
                                     ((and (member :cmp aks)
                                           (every (lambda (x) (member x '(:cmp :int :const))) aks))
                                      :cmp)
                                     (tags
                                      (when (every (lambda (x) (or (member x '(:leaf :const :move))
                                                                   (equal x (first tags))))
                                                   aks)
                                        (first tags)))
                                     ((and (member :int aks)
                                           (every (lambda (x) (member x '(:int :const))) aks))
                                      :int)
                                     ((every (lambda (x) (eq x :const)) aks) :const)
                                     (t :move))))))
                        (:comb
                         (multiple-value-bind (sarg sfmt) (ftz-sign-flip-info p)
                           (cond
                             (sarg
                              (let ((ak (node-kind sarg)))
                                (cond ((eq ak :fp)
                                       (let ((su (ftz-unwrap-move sarg)))
                                         (when (if (member sfmt '(:f32 :f64))
                                                   (ftz-scalar-fp-fmt-p su sfmt)
                                                   (ftz-vec-fp-fmt-p su sfmt))
                                           :fp)))
                                      ((and (consp ak) (eq (car ak) :sflip))
                                       (when (eq (cdr ak) sfmt) ak))
                                      ((member ak '(:leaf :const :move))
                                       (cons :sflip sfmt))
                                      ((eq ak :cmp)
                                       (setq cmp-n (1+ cmp-n))
                                       :cmp)
                                      ((eq ak :int) :int)
                                      (t nil))))
                             ((or (ftz-nan-mag-test-p p #'fp-arg-p #'cmp-arg-p)
                                  (ftz-fp-sign-bit-test-p p #'fp-sign-arg-p #'cmp-arg-p))
                              (setq cmp-n (1+ cmp-n))
                              :cmp)
                             ((multiple-value-bind (rna-arg rna-fmt) (ftz-rna-round-info p)
                                (declare (ignore rna-fmt))
                                (and rna-arg (member (node-kind rna-arg) '(:leaf :const :move))))
                              (setq fp-n (1+ fp-n))
                              :fp)
                             (t
                              (let ((aks (mapcar #'node-kind args)))
                                (when (every (lambda (x) (member x '(:cmp :int :const))) aks)
                                  (cond ((member :cmp aks)
                                         (setq cmp-n (1+ cmp-n))
                                         :cmp)
                                        ((member :int aks)
                                         :int)
                                        (t nil))))))))
                        (t
                         (multiple-value-bind (sh-src align) (ftz-const-lane-shift-arg p)
                           (when sh-src
                             (let ((ak (node-kind sh-src)))
                               (cond ((eq ak :fp)
                                      (when (or (eq align :any)
                                                (ftz-vec-fp-fmt-p (ftz-unwrap-move sh-src) :v4f32))
                                        :fp))
                                     ((and (consp ak) (eq (car ak) :sflip))
                                      (when (or (eq align :any)
                                                (member (cdr ak) '(:f32 :v2f32 :v4f32)))
                                        ak))
                                     ((and (consp ak) (eq (car ak) :lane32)) ak)
                                     ((member ak '(:leaf :const :move))
                                      (if (eq align :any) :move '(:lane32)))
                                     (t nil)))))))))
                   (t nil))))
        (if (and (consp val-writes)
                 (every (lambda (w)
                          (let ((k (node-kind (cdr w))))
                            (when (eq k :fp) (push w fp-writes))
                            k))
                        val-writes)
                 (or (> fp-n 0) (> cmp-n 0)))
            (cond
              ((null trap-writes) (values t nil (and (= fp-n 0) (> cmp-n 0))))
              ((and (consp fp-writes)
                    (every (lambda (tw)
                             (some (lambda (fw) (ftz-nan-trap-covers-p (cdr tw) (cdr fw))) fp-writes))
                           trap-writes)
                    (every (lambda (fw)
                             (some (lambda (tw) (ftz-nan-trap-covers-p (cdr tw) (cdr fw))) trap-writes))
                           fp-writes))
                (values t t nil))
              (t (values nil nil nil)))
            (values nil nil nil)))))

  (defun seeded-dyn-ftz-info (isa groups writes)
    "When GROUPS is a single (slot . dword) seed group whose mask includes ISA's DEFFLOAT-MODE
     single-bit FTZ+DAZ flag (expected 0), WRITES does not write the FP exception status slot,
     every plan op in WRITES is proved FTZ+DAZ-equivariant, and the host ISA supports hardware
     FTZ+DAZ (exact tininess match or core::ftz-tininess weakening), return (values fz-bit host-ftz-word dn-bit),
     where DN-BIT is ISA's DEFFLOAT-MODE :dn control bit mask when WRITES either traps on every NaN result
     (nan-traps-p) or is a pure flag-only FP compare (pure-cmp-p) and DN-BIT is present in GROUPS' mask;
     else (values 0 0 0)."
    (when (and isa (= (length groups) 1)
               (fboundp 'rec-host-fp-mode-entry-bytes)
               (> (rec-host-fp-mode-entry-bytes) 0))
      (multiple-value-bind (eq-p nan-traps-p pure-cmp-p) (ftz-plan-equivariant-p writes isa)
        (when eq-p
          (multiple-value-bind (fz-slot fz-pos guest-tiny exc-slot) (core:float-mode-ftz-daz-field isa)
            (when (and fz-slot (integerp fz-pos))
              (destructuring-bind ((slot . dword) mask expect) (first groups)
                (let ((fz-bit (ash 1 (mod fz-pos 32))))
                  (when (and (core::same-name-p slot fz-slot)
                             (= dword (floor fz-pos 32))
                             (/= (logand mask fz-bit) 0)
                             (= (logand expect fz-bit) 0)
                             (or (null exc-slot)
                                 (not (some (lambda (w)
                                              (and (member (caar w) '(:slot :field))
                                                   (core::same-name-p (cadar w) exc-slot)))
                                            writes))))
                    (let ((hisa (cond ((fboundp 'rec-host-isa-sym) (rec-host-isa-sym))
                                      (t (host-layer (rec-host-key) :isel-host)))))
                      (when hisa
                        (multiple-value-bind (ftz-word host-tiny)
                            (core:float-mode-host-ftz-word hisa (rec-host-fp-reset-word))
                          (when (and (/= ftz-word 0)
                                     (or (and guest-tiny (eq guest-tiny host-tiny))
                                         (and (core::weakening-counts-p 'core::ftz-tininess)
                                              (progn (core:note-weakening 'core::ftz-tininess) t))))
                            (let ((dn-bit 0))
                              (when (or nan-traps-p pure-cmp-p)
                                (multiple-value-bind (dn-slot dn-pos) (core:float-mode-dn-bit isa)
                                  (when (and dn-slot (integerp dn-pos)
                                             (core::same-name-p slot dn-slot)
                                             (= dword (floor dn-pos 32)))
                                    (let ((db (ash 1 (mod dn-pos 32))))
                                      (when (/= (logand mask db) 0)
                                        (setq dn-bit db))))))
                              (return-from seeded-dyn-ftz-info (values fz-bit ftz-word dn-bit)))))))))))))))
    (values 0 0 0))

  (defun seeded-emit (seeds emit &key isa writes mode-pre)
    "EMIT, a seeded variant's forms, behind the test of its seeds (emit.lisp,
     REC-SEED-CHECK and REC-SEED-JOIN): each (slot, dword) group tested as
     ((dword & mask) == expect), sharing one interpreter fallback. MODE-PRE (the
     plan's host float-mode prefix) is emitted behind the seed test directly
     before EMIT (or replaced by REC-FP-ENSURE-DYN-FTZ when dynamic FTZ+DAZ is
     active), so inline fallbacks and seed checks run in the chain's mode."
    (let ((sds (mapcar #'cdr seeds)) (groups nil))
      (dolist (sd sds)
        (destructuring-bind (slot pos width value) sd
          (unless (<= (+ (mod pos 32) width) 32)
            (error "the seed ~S: its bits ~D to ~D cross a dword, which one check does not read"
                   sd pos (+ pos width -1)))
          (let* ((dword (floor pos 32))
                 (bit (mod pos 32))
                 (m (ash (- (ash 1 width) 1) bit))
                 (e (ash value bit))
                 (key (cons slot dword))
                 (g (assoc key groups :test #'equal)))
            (if g
                (setf (second g) (logior (second g) m)
                      (third g) (logior (third g) e))
                (push (list key m e) groups)))))
      (setq groups (nreverse groups))
      (if (= (length groups) 1)
          (destructuring-bind ((slot . dword) mask expect) (first groups)
            (let* ((off-v (gensym "SOFF"))
                   (slow (gensym "SLOW"))
                   (tcold (gensym "TCOLD"))
                   (need-chk (gensym "NCHK"))
                   (pd (gensym "PD"))
                   (pvd (gensym "PVD"))
                   (pfp (gensym "PFP")))
              (multiple-value-bind (fz-bit ftz-word dn-bit) (seeded-dyn-ftz-info isa groups writes)
                (if (= fz-bit 0)
                    `((let ((,off-v (+ (rec-state-off ,slot) ,(* 4 dword)))
                            (,need-chk 1) (,tcold 0) (,pd 0) (,pvd 0) (,pfp 0) (,slow 0))
                        (declare (type u32 ,off-v ,pvd ,pfp ,slow) (type u8 ,need-chk ,tcold) (type u64 ,pd))
                        (when (or (rec-entry-guard-ok-p ,off-v ,mask ,expect)
                                  (and (= *rec-tcold-on* 1) (= *rec-aot* 0) (= *rec-slot-exit* 0)
                                       (rec-seed-ok-p ,off-v ,mask ,expect)))
                          (setq ,need-chk 0))
                        (when (/= ,need-chk 0)
                          (setq ,tcold (if (and (= *rec-tcold-on* 1) (= *rec-aot* 0) (= *rec-slot-exit* 0)
                                                (<= (+ *rec-tcold-n* +rec-insn-tcolds+) +rec-tcold-max+))
                                           1 0))
                          (if (= ,tcold 0)
                              (progn
                                (setq *rec-blk-inline-flush* 1)
                                (rec-seed-clear)
                                (rec-flush-dirty)
                                (rec-fp-restore-chain))
                              (rec-vslot-flush-range ,off-v 4))
                          (setq ,pd *rec-dirty* ,pvd *rec-vdirty* ,pfp *rec-fp-cur-word*
                                ,slow (rec-seed-check ,off-v ,mask ,expect)))
                        ,@mode-pre
                        ,@emit
                        (when (/= ,need-chk 0)
                          (if (= ,tcold 1)
                              (progn
                                (rec-trap-queue ,slow insn ,(gen-step) ,pd ,pvd ,pfp 0)
                                (when (and (= *rec-pred-uncond* 1) (= *rec-blk-region* 0))
                                  (rec-note-seed-ok ,off-v ,mask ,expect (- *rec-tcold-n* 1))))
                              (rec-seed-join ,slow insn ,(gen-step))))))
                    (let ((non-fz (logand mask (lognot (logior fz-bit dn-bit))))
                          (non-fz-expect (logand expect (lognot (logior fz-bit dn-bit))))
                          (dyn-on (gensym "DYN"))
                          (eff-mask (gensym "EMSK"))
                          (eff-expect (gensym "EEXP")))
                      `((let* ((,off-v (+ (rec-state-off ,slot) ,(* 4 dword)))
                               (,dyn-on (if (and (= *rec-aot* 0) (= *rec-fp-chain-word* +rec-fp-reset+)) 1 0))
                               (,eff-mask (if (/= ,dyn-on 0) ,non-fz ,mask))
                               (,eff-expect (if (/= ,dyn-on 0) ,non-fz-expect ,expect))
                               (,need-chk (if (= ,eff-mask 0) 0 1))
                               (,tcold 0) (,pd 0) (,pvd 0) (,pfp 0) (,slow 0))
                          (declare (type u32 ,off-v ,eff-mask ,eff-expect ,pvd ,pfp ,slow)
                                   (type u8 ,dyn-on ,need-chk ,tcold) (type u64 ,pd))
                          (when (/= ,need-chk 0)
                            (setq ,tcold (if (and (= *rec-tcold-on* 1) (= *rec-aot* 0) (= *rec-slot-exit* 0)
                                                  (<= (+ *rec-tcold-n* +rec-insn-tcolds+) +rec-tcold-max+))
                                             1 0))
                            (if (= ,tcold 0)
                                (progn
                                  (setq *rec-blk-inline-flush* 1)
                                  (rec-seed-clear)
                                  (rec-flush-dirty)
                                  (rec-fp-restore-chain))
                                (rec-vslot-flush-range ,off-v 4))
                            (setq ,pd *rec-dirty* ,pvd *rec-vdirty* ,pfp *rec-fp-cur-word*
                                  ,slow (rec-seed-check ,off-v ,eff-mask ,eff-expect)))
                          (if (/= ,dyn-on 0)
                              (rec-fp-ensure-dyn-ftz ,off-v ,fz-bit ,ftz-word)
                              ,(if mode-pre `(progn ,@mode-pre) nil))
                          ,@emit
                          (when (/= ,need-chk 0)
                            (if (= ,tcold 1)
                                (rec-trap-queue ,slow insn ,(gen-step) ,pd ,pvd ,pfp 0)
                                (rec-seed-join ,slow insn ,(gen-step)))))))))))
          (let ((slows (loop repeat (length groups) collect (gensym "SLOW"))) (offs (loop repeat (length groups) collect (gensym "SOFF")))
                (needs (loop repeat (length groups) collect (gensym "NCHK")))
                (done (gensym "DONE")) (tcold (gensym "TCOLD")) (any (gensym "ANY")) (pd (gensym "PD")) (pvd (gensym "PVD")) (pfp (gensym "PFP")))
            (when (> (length groups) (- +rec-insn-tcolds+ 2))
              (error "~D slots of seeds in one variant: +REC-INSN-TCOLDS+ has room for ~D" (length groups) (- +rec-insn-tcolds+ 2)))
            `((let* (,@(loop for off in offs for ((slot . dword)) in groups collect `(,off (+ (rec-state-off ,slot) ,(* 4 dword))))
                     ,@(loop for s in slows collect `(,s 0))
                     (,tcold (if (and (= *rec-tcold-on* 1) (= *rec-aot* 0) (= *rec-slot-exit* 0)) 1 0))
                     ,@(loop for need in needs for off in offs for (nil mask expect) in groups
                             collect `(,need (if (or (rec-entry-guard-ok-p ,off ,mask ,expect)
                                                     (and (= ,tcold 1) (rec-seed-ok-p ,off ,mask ,expect)))
                                                 0 1)))
                     (,any (logior ,@needs)) (,pd 0) (,pvd 0) (,pfp 0))
                (declare (type u32 ,@offs ,@slows ,pvd ,pfp) (type u8 ,tcold ,any ,@needs) (type u64 ,pd))
                (when (> (+ *rec-tcold-n* +rec-insn-tcolds+) +rec-tcold-max+) (setq ,tcold 0))
                (when (/= ,any 0)
                  (if (= ,tcold 0)
                      (progn
                        (setq *rec-blk-inline-flush* 1
                              ,@(loop for need in needs for off in offs for (nil mask expect) in groups
                                      append (list need `(if (rec-entry-guard-ok-p ,off ,mask ,expect) 0 1))))
                        (rec-seed-clear)
                        (rec-flush-dirty)
                        (rec-fp-restore-chain))
                      (progn ,@(loop for need in needs for off in offs collect `(when (/= ,need 0) (rec-vslot-flush-range ,off 4)))))
                  (setq ,pd *rec-dirty* ,pvd *rec-vdirty* ,pfp *rec-fp-cur-word*)
                  ,@(loop for s in slows for need in needs for off in offs for (nil mask expect) in groups
                          collect `(when (/= ,need 0) (setq ,s (rec-seed-check ,off ,mask ,expect)))))
                ,@mode-pre
                ,@emit
                (when (/= ,any 0)
                  (if (= ,tcold 1)
                      (progn
                        ,@(loop for s in slows for need in needs for off in offs for (nil mask expect) in groups
                                collect `(when (/= ,need 0)
                                           (rec-trap-queue ,s insn ,(gen-step) ,pd ,pvd ,pfp 0)
                                           (when (and (= *rec-pred-uncond* 1) (= *rec-blk-region* 0))
                                             (rec-note-seed-ok ,off ,mask ,expect (- *rec-tcold-n* 1))))))
                      (progn
                        (setq *rec-aot-in-frame-store* 1)
                        (rec-flush-dirty)
                        (setq *rec-aot-in-frame-store* 0)
                        (rec-fp-restore-chain)
                        (let ((,done (rec-emit-skip)))
                          (declare (type u32 ,done))
                          ,@(loop for s in slows collect `(rec-patch-rel32 ,s))
                          (setq *rec-fp-cur-word* *rec-fp-chain-word*)
                          (when (= *rec-slot-exit* 1) (setq *rec-no-sync* 1))
                          (rec-emit-fallback *rec-insn-pc* *rec-insn-index* insn ,(gen-step))
                          (when (= *rec-slot-exit* 1)
                            (when (= *rec-chain* 1)
                              (rec-emit-chain-add-native *rec-native-before*))
                            (rec-exit-with (+ *rec-insn-index* 1)))
                          (rec-fp-restore-chain)
                          (rec-patch-rel32 ,done)))))))))))

  (defun plan-sets-only-p (plan target)
    "does PLAN's value have every bit set that the slot TARGET has set already (core's SETS-BITS-ONLY-P)?"
    (let ((x (catch 'isel::unprovable (isel::host-plan-expr plan (rec-isel-host)))) (w (third target)))
      (and (consp x) (not (eq (car x) :unsupported)) (core::sets-bits-only-p x (target-leaf target) (if (integerp w) w 64)))))

  (defun variant-cases-left (v fit)
    "-> (values CASES OPEN): the variants of FIT that the block's cold end may write for what V leaves (VARIANT-COLD-CASES)
     and for what each of those leaves in turn. OPEN: some of it is for the interpreter's step alone, what a seed's test
     leaves, and a trap with no case behind it that takes it all"
    (let* ((next (variant-cold-cases v fit)) (cases nil)
           (open (or (some #'isel::seed-guard-p (second v))
                     (and (variant-traps-p v)
                          (notany (lambda (u) (subsetp (variant-cond-guards u) (variant-cond-guards v) :test #'equal)) next)))))
      (dolist (u next (values (remove-duplicates cases) open))
        (multiple-value-bind (more left) (variant-cases-left u fit)
          (setq cases (append cases (list u) more) open (or open left))))))

  (defun variants-seed-forgets (v fit)
    "the forms that forget the seeds (REC-SEED-FORGET) in what V, a variant of FIT, and the cases that it leaves
     (VARIANT-CASES-LEFT) write of the state's slots: nothing where a slot keeps its value (PLAN-SAME) in all that run. Of
     a slot that the interpreter's step may write, the sticky flags are only set where a case keeps them or sets more
     (core's STICKY-FLAGS-MASK), and the rest is unknown"
    (multiple-value-bind (cases open) (variant-cases-left v fit)
      (let ((forms nil) (seeds (loop for g in (second v) when (isel::seed-guard-p g) collect (second g))))
        (flet ((forget (slot bits only)
                 (loop for dword from 0 while (/= (ash bits (* -32 dword)) 0)
                       for m = (ldb (byte 32 (* 32 dword)) bits)
                       when (/= m 0) do (pushnew `(rec-seed-forget (+ (rec-state-off ,slot) ,(* 4 dword)) ,m ,only) forms :test #'equal))))
          (loop for (target . plan) in (loop for u in (cons v cases) append (third u))
                for (kind slot a b) = target
                when (member kind '(:slot :field))
                  do (let* ((bits (if (eq kind :field) (ash (1- (ash 1 b)) a) (1- (ash 1 (if (integerp a) (max a 32) 64)))))
                            (kept (eq (plan-same plan target) t))
                            (sets (cond ((not (or kept (and (eq kind :slot) (member slot seeds :test #'core::same-name-p) (plan-sets-only-p plan target)))) 0)
                                        (open (core::sticky-flags-mask isel::*prove-isa* slot))
                                        (t bits))))
                       (when (or open (not kept))
                         (forget slot (logand bits sets) 1)
                         (forget slot (logandc2 bits sets) 0))))
          (nreverse forms)))))

  (defun host-mode-guard-p (g)
    "is G a (host-mode SPEC) guard?"
    (and (consp g) (symbolp (car g)) (string= (symbol-name (car g)) "HOST-MODE")))

  (defun variant-host-mode-spec (guards)
    "the SPEC of the (host-mode SPEC) guard in GUARDS, or nil when none (reset mode)"
    (let ((g (find-if #'host-mode-guard-p guards)))
      (and g (second g))))

  (defun rec-isel-host ()
    "the table isel has of the host this recompiler writes for; nil where it has none"
    (let ((key (host-layer (rec-host-key) :isel-host)))
      (and key (isel::isel-host key))))

  (defun rec-host-mode-word (spec)
    "the u32 host FP control word for mode SPEC, :any for any mode, or nil when unsupported on this host"
    (cond ((null spec) nil)
          ((eq spec :any) :any)
          ((eq spec :reset) (rec-host-fp-reset-word))
          ((integerp spec) (wrap 32 spec))
          (t (isel::host-mode-word spec (rec-isel-host)))))

  (defun variant-reads-host-mode-p (writes)
    "does a variant with no host-mode guard depend on the host's FP control register?"
    (let ((host (rec-isel-host)))
      (if (getf host :mode-op-p)
          (isel::writes-read-host-mode-p writes host)
          ;; a host whose table does not say which forms do: any that touches float or vector registers
          (variant-vec-p (list 0 nil writes nil)))))

  (defun variant-traps-p (v)
    "does variant V have a (:trap) write?"
    (and (find :trap (third v) :key #'caar) t))

  (defun gen-variant-mode-guards (variant)
    "runtime mode gate list for VARIANT's cond clause (empty when reset/:any, (nil) when unsupported)"
    (let ((spec (variant-host-mode-spec (second variant))))
      (cond ((null spec) nil)
            ((eq spec :any) nil)
            (t (let ((w (rec-host-mode-word spec)))
                 (cond ((null w) '(nil))
                       ((= w (rec-host-fp-reset-word)) nil)
                       (t `((= *rec-aot* 0) (= *rec-fp-chain-word* ,w)))))))))

  (defun gen-variant-mode-prefix (variant)
    "mode-switch form(s) to emit before VARIANT's body"
    (let ((spec (variant-host-mode-spec (second variant))))
      (cond ((eq spec :any) nil)
            ((null spec)
             (when (variant-reads-host-mode-p (third variant))
               '((rec-fp-ensure +rec-fp-reset+))))
            (t (let ((w (rec-host-mode-word spec)))
                 (cond ((null w) nil)
                       ((= w (rec-host-fp-reset-word)) '((rec-fp-ensure +rec-fp-reset+)))
                       (t `((rec-fp-ensure ,w)))))))))

  (defun gen-guard (g)
    "a variant's guard G as the translator tests it: a field test as it is;
     a contract (isel's (dead-fields SLOT MASK): the bits MASK of SLOT a
     later instruction of the block writes before anything reads them) as
     REC-FIELD-DEAD-P of the instruction's dead fields (*REC-DEAD-FIELDS*);
     (weakened NAME SLOT MASK) as the guest's own test of that weakening's
     condition (*REC-WEAKENING-TESTS*), and the build is noted to take it"
    (cond ((not (isel::contract-guard-p g)) g)
          ((eq (car g) 'isel::weakened)
           (let ((test (assoc (second g) *rec-weakening-tests* :test #'core::same-name-p)))
             (unless test
               (error "a variant's contract ~S: no recompiler of this machine tests the condition of the weakening ~(~A~) (*REC-WEAKENING-TESTS*)"
                      g (second g)))
             (core::note-weakening (second g))
             (cdr test)))
          (t (destructuring-bind (slot mask) (cdr g)
               (unless (member slot *rec-note-slots*)
                 (error "a variant's contract ~S names the slot ~S, which the glue does not follow (*REC-NOTE-SLOTS* ~S)"
                        g slot *rec-note-slots*))
               `(rec-field-dead-p (rec-state-off ,slot) ,mask)))))
  (defvar *rec-gen-word-type* 'u32
    "the type of the instruction word of the guest GEN-EMITTER writes for (REC-WORD-TYPE)")

  (defvar *rec-gen-field-readers* nil
    "optional alist ((field-name reader-fn) ...) from DEFCONTROL :decoded for struct-decoded variable-length guests")

  (defun rec-gen-field-expr (f)
    "runtime expression extracting decoded field F=(name pos width) from INSN"
    (let ((e (assoc (first f) *rec-gen-field-readers* :test #'core::same-name-p)))
      (if e `(,(second e) insn) `(ldb (byte ,(third f) ,(second f)) insn))))

  (defun gen-variant-feature-mask (variant)
    "the runtime CPU features that VARIANT's code needs, a mask of the host's (HOST-VARIANT-FEATURE-MASK): 0 none, and
     on a host whose emitter knows of none"
    (if (fboundp 'host-variant-feature-mask) (host-variant-feature-mask variant) 0))

  (defun gen-variant-feature-guards (variant)
    "optional runtime feature gate list for VARIANT's cond clause (empty when baseline-only)"
    (let ((m (gen-variant-feature-mask variant)))
      (when (/= m 0)
        `((rec-host-features-allow-p ,m)))))

  (defun variant-cond-guards (v)
    "all guards of variant V but its seeds' own tests, which its code makes, and those of the block's mode (MODE-CLAUSES)"
    (append (gen-variant-feature-guards v)
            (gen-variant-mode-guards v)
            (mapcar #'gen-guard
                    (remove-if (lambda (g) (or (isel::seed-guard-p g) (host-mode-guard-p g))) (second v)))))

  (defun gen-native-test (fn insn variants)
    "(FN insn) for INSN's VARIANTS: true when the guards of one that fits
     hold, the test by which (P-NATIVE insn emit) picks a variant
     (GEN-EMITTER), with nothing emitted and no register counted"
    (let ((fields (insn-fields insn)) (isel::*prove-isa* (insn-isa insn)))
      `(defun ,fn (insn)
         (declare (type ,*rec-gen-word-type* insn) (ignorable insn))
         (let ((isel::pc *rec-insn-pc*) ,@*rec-statics*
               ,@(mapcar (lambda (f) `(,(first f) ,(rec-gen-field-expr f))) fields))
           (declare (type u64 isel::pc ,@(mapcar #'first *rec-statics*))
                    (ignorable isel::pc ,@(mapcar #'first *rec-statics*) ,@(mapcar #'first fields)))
           (cond
             ,@(let ((first (variants-emitted-first (remove-if-not #'variant-fits-p variants))))
                 (mode-clauses (insn-isa insn) first (mapcar (lambda (v) `((and ,@(variant-cond-guards v)) t)) first)))
             (t nil))))))

  (defun variant-next-case-p (v fit)
    "how many of the same guards V, a trapped variant of FIT, stands behind: the next case, for what the last of them
     leaves. nil for the first, and for one that leaves nothing"
    (and (variant-traps-p v)
         (let ((n (count-if (lambda (e) (and (variant-traps-p e) (equal (second e) (second v)))) (ldiff fit (member v fit)))))
           (and (> n 0) n))))

  (defun variants-emitted-first (fit)
    "those of FIT that the emitter chooses among, by VARIANT-COND-GUARDS: a next case stands behind one of the same guards"
    (remove-if (lambda (v) (variant-next-case-p v fit)) fit))

  (defun variant-cold-cases (v fit)
    "the variants of FIT, an instruction's in their order, of which the block's cold end emits the first whose
     VARIANT-COND-GUARDS hold for what V, a trapped one, leaves: the next case under V's guards alone, else those behind V
     that leave nothing, as far as one whose guards are among V's; nil: the interpreter"
    (and (variant-traps-p v)
         (let* ((behind (remove-if-not (lambda (u) (variants-in-one-mode-p isel::*prove-isa* v u)) (cdr (member v fit))))
                (next (find-if (lambda (u) (and (variant-traps-p u) (equal (second u) (second v)))) behind))
                (free (remove-if #'variant-traps-p behind))
                (sure (member-if (lambda (u) (subsetp (variant-cond-guards u) (variant-cond-guards v) :test #'equal)) free)))
           (if next (list next) (append (ldiff free sure) (and sure (list (first sure))))))))

  (defun variant-cold-count (v)
    "the forms that count the guest registers of V in a block's cold end: its scratch registers are that end's own"
    (multiple-value-bind (emit count vars) (gen-variant (third v) nil t)
      (declare (ignore emit vars))
      (remove-if (lambda (f) (and (consp f) (member (car f) '(rec-need-temps rec-need-vtemps)))) count)))

  (defun variant-cold-counts (v fit)
    "the forms that count the guest registers of the cases of FIT that the block's cold end may emit for V: those for what V
     leaves (VARIANT-COLD-CASES), and those for what the next case leaves"
    (let* ((cases (variant-cold-cases v fit)) (counts (mapcar #'variant-cold-count cases)))
      (append (if (rest cases)
                  `((cond ,@(mapcar (lambda (u c) `((and ,@(variant-cond-guards u)) ,@c)) cases counts)))
                  (first counts))
              (and cases (null (rest cases)) (variant-next-case-p (first cases) fit)
                   (variant-cold-counts (first cases) fit)))))

  (defun variants-have-cold-exact-p (insn variants)
    "true when VARIANTS has a fitting trapped variant followed by one that the cold end emits (VARIANT-COLD-CASES)"
    (let* ((isel::*prove-isa* (insn-isa insn))
           (fit (remove-if-not #'variant-fits-p variants)))
      (some (lambda (v) (variant-cold-cases v fit)) fit)))

  (unless (fboundp 'isa-zero-gpr)
    (defun isa-zero-gpr (isa)
      "fallback when gen.lisp is loaded standalone without src/rec/known.lisp"
      (let* ((st (and isa (core:isa-state (core:find-isa isa))))
             (gpr (and st (find :gpr (core:find-regs st nil) :key #'core::rf-role)))
             (z (and gpr (or (core::rf-zero gpr) (core::rf-zero-reads gpr)))))
        (if (integerp z) z #xFFFF))))

  (unless (fboundp 'isa-gpr-width)
    (defun isa-gpr-width (isa)
      "fallback when gen.lisp is loaded standalone without src/rec/known.lisp"
      (let* ((st (and isa (core:isa-state (core:find-isa isa))))
             (gpr (and st (find :gpr (core:find-regs st nil) :key #'core::rf-role)))
             (w (and gpr (or (and (fboundp 'core::rf-static-bits) (core::rf-static-bits isa gpr))
                             (core::rf-width gpr)))))
        (when (integerp w) w))))

  (defun variant-non-leaf-gpr-write-p (writes)
    "true when WRITES is a single non-leaf, non-NOP (:gpr ... :i64) write (candidate for known-values fold)"
    (and (= (length writes) 1)
         (let* ((w (first writes)) (tgt (car w)) (plan (cdr w)))
           (and (consp tgt) (eq (car tgt) :gpr)
                (eq (plan-kind tgt plan) :i64)
                (not (static-leaf-expr-p plan))
                (not (plan-same plan tgt))))))

  (defun variant-const-producer (writes gw)
    "if WRITES is a pure single-GPR static-constant :i64 write (e.g. ADRP/ADR/MOVZ/AUIPC/LUI/LIS)
     with no trap, call, store, flag, or NPC write and guest width <= host word bits, return (values rd const-expr)"
    (let ((hbits (host-layer (rec-host-key) :word-bits)))
      (when (and gw (integerp hbits) (<= gw hbits)
                 (= (length writes) 1)
                 (let* ((w (first writes)) (tgt (car w)) (plan (cdr w)))
                   (and (consp tgt) (eq (car tgt) :gpr)
                        (eq (plan-kind tgt plan) :i64)
                        (not (plan-same plan tgt))
                        (static-leaf-expr-p plan))))
        (let ((w (first writes)))
          (values (second (car w)) (second (cdr w)))))))

  (defun gen-emitter (fn insn variants)
    "(FN insn emit) for INSN's VARIANTS ((cost guards writes assume) ...):
     the first whose guards hold emits (EMIT) or counts its registers -> t;
     none -> nil. A variant under a contract counts itself when it emits
     (*REC-CONTRACT-NATIVES*)"
    (let* ((fields (insn-fields insn)) (isel::*prove-isa* (insn-isa insn))
           (*rec-gen-cur-insn* insn)
           (zero-gpr (isa-zero-gpr (insn-isa insn)))
           (isa-gw (isa-gpr-width (insn-isa insn)))
           ;; the barriers an access with an order of its own asks for (core's order.lisp)
           (ordered (mapcar (lambda (m) (and (/= m 0) `((rec-emit-order ,m)))) (multiple-value-list (insn-ordering insn))))
           (fit (remove-if-not #'variant-fits-p variants)))
      `(defun ,fn (insn emit)
         (declare (type ,*rec-gen-word-type* insn) (ignorable insn))
         (let ((isel::pc *rec-insn-pc*) ,@*rec-statics*
               ,@(mapcar (lambda (f) `(,(first f) ,(rec-gen-field-expr f))) fields))
           (declare (type u64 isel::pc ,@(mapcar #'first *rec-statics*))
                    (ignorable isel::pc ,@(mapcar #'first *rec-statics*) ,@(mapcar #'first fields)))
           (cond
             ,@(mode-clauses (insn-isa insn) (variants-emitted-first fit) (loop for v in (variants-emitted-first fit)
                     for fallback = (variant-cold-cases v fit)
                     collect (multiple-value-bind (emit count vars) (gen-variant (third v) (and fallback t))
                               (let* ((seeds (core:fp-prune-unused-seeds
                                              (insn-isa insn) insn
                                              (variant-seed-tests (insn-isa insn) v)
                                              (second v) (third v)))
                                      (contract (some #'isel::contract-guard-p (second v)))
                                      (mode-pre (gen-variant-mode-prefix v))
                                      ;; the registers of the cases that the cold end will emit
                                      (fb-count (variant-cold-counts v fit))
                                      (pure-v (and (null (first ordered)) (null (second ordered))
                                                   (null seeds) (not (variant-traps-p v))
                                                   (not (variant-vec-p v))))
                                      (prod (when pure-v
                                              (multiple-value-list (variant-const-producer (third v) isa-gw))))
                                      (prod-rd (first prod))
                                      (prod-expr (second prod))
                                      ;; General DEFINSN-derived per-block constant fold (src/rec/known.lisp):
                                      ;; folds any pure single-GPR variant when all read GPRs are known constants
                                      ;; (never fold instructions that touch memory in any variant, e.g. post-index loads to XZR)
                                      (fold (when (and pure-v (not prod-rd)
                                                       (not (some #'variant-touches-memory-p fit))
                                                       (fboundp 'rec-known-insn-expr)
                                                       (variant-non-leaf-gpr-write-p (third v)))
                                              (multiple-value-list
                                               (rec-known-insn-expr insn :assume (fourth v) :pc-var 'isel::pc :check-host t))))
                                      (fold-rd (first fold))
                                      (fold-regs (second fold))
                                      (fold-expr (third fold))
                                      (fold-gw (fourth fold))
                                      (fold-wz (fifth fold))
                                      (body (if seeds
                                                (seeded-emit seeds emit
                                                             :isa (insn-isa insn)
                                                             :writes (third v)
                                                             :mode-pre mode-pre)
                                                (append mode-pre emit)))
                                      (has-call (some (lambda (w) (eq (caar w) :call)) (third v)))
                                      (keep-const (and pure-v (not has-call)))
                                      (post-const (append (cond (prod-rd
                                                                 `((rec-note-const-gpr ,prod-rd (wrap ,(or isa-gw 64) ,prod-expr) ,zero-gpr)))
                                                                (keep-const
                                                                 (if (fits-store-write (third v))
                                                                     '((unless (rec-const-sure-p) (rec-clear-store-fwd)))
                                                                     '((rec-clear-store-fwd))))
                                                                ((fits-store-write (third v))
                                                                 '((rec-clear-const-gpr-only)))
                                                                (t
                                                                 '((rec-clear-const-gpr))))
                                                          (variants-seed-forgets v fit))))
                                 `((and ,@(variant-cond-guards v))
                                   (if emit
                                       (let ,(mapcar (lambda (v) `(,(car v) 0)) vars)
                                         (declare ,@(mapcar (lambda (v) `(type ,(cdr v) ,(car v))) vars)
                                                  (ignorable ,@(mapcar #'car vars)))
                                         (rec-begin-insn)
                                         ,@(unless (variant-touches-memory-p v) '((rec-fm-quiet)))
                                         ,@(first ordered)
                                         ,@(and contract '((setq *rec-contract-natives* (+ *rec-contract-natives* 1))))
                                         ,@(and (rec-heat-p) (integerp (first v))
                                                `((setq *rec-heat-price* ,(+ 1 (min #xFFFFFFFE (max 0 (first v)))))))
                                         ,@(and (variant-vec-p v) '((rec-vec-begin)))
                                         ,@(and *rec-gen-vknown* '((rec-vknown-begin)))
                                         ,@(if fold-rd
                                               `((if (and (= *rec-aot* 0) (rec-const-sure-p)
                                                          ,@(when fold-wz `((/= ,fold-rd ,fold-wz)))
                                                          ,@(mapcar (lambda (rz)
                                                                      (if (cdr rz)
                                                                          `(or (= ,(car rz) ,(cdr rz))
                                                                               (rec-const-gpr-p ,(car rz)))
                                                                          `(rec-const-gpr-p ,(car rz))))
                                                                    fold-regs))
                                                     (let ((folded (wrap ,fold-gw ,fold-expr)))
                                                       (declare (type u64 folded))
                                                       (if (and (rec-const-gpr-p ,fold-rd)
                                                                (= (rec-const-gpr-val ,fold-rd) folded))
                                                           (setq *rec-const-folds* (+ *rec-const-folds* 1))
                                                           (let* ((want (rec-gpr-want ,fold-rd))
                                                                  (r (rec-const-in-want folded want)))
                                                             (declare (type u8 want r))
                                                             (rec-gpr-out ,fold-rd r)
                                                             (rec-temp-free r 255)
                                                             (when (/= want +no-reg+) (rec-clear-store-fwd))
                                                             (setq *rec-const-folds* (+ *rec-const-folds* 1))
                                                             (rec-note-const-gpr ,fold-rd folded ,zero-gpr))))
                                                     (progn ,@body ,@post-const)))
                                               (append body post-const))
                                         ,@(and *rec-gen-vknown*
                                                (every (lambda (u) (writes-keep-known-p (third u)))
                                                       (cons v (remove-if #'variant-traps-p fallback)))
                                                '((rec-vknown-end)))
                                         ,@(second ordered))
                                       (progn ,@count ,@fb-count))
                                   t)))))
             (t nil))))))

  (defun gen-cold-emitter (fn insn variants)
    "(FN insn past) for INSN's variants emitted in the block's cold end (VARIANT-COLD-CASES) -> t, or nil. A next case
     tests no seed, the variant that left for it did: so it is for that one's leaves alone, not for those of one that the
     emitter chooses before it. What it leaves itself is queued for the cases behind it, written with PAST one more: how
     many next cases have left already. PAST 0: from the emitter's code"
    (let* ((fields (insn-fields insn)) (isel::*prove-isa* (insn-isa insn))
           (*rec-gen-cur-insn* insn)
           (ordered (mapcar (lambda (m) (and (/= m 0) `((rec-emit-order ,m)))) (multiple-value-list (insn-ordering insn))))
           (fit (remove-if-not #'variant-fits-p variants))
           (cold (loop for v in fit
                       for before = (and (variant-next-case-p v fit)
                                         (loop for e in (variants-emitted-first fit)
                                               until (equal (second e) (second v))
                                               when (variants-in-one-mode-p (insn-isa insn) e v) collect (variant-cond-guards e)))
                       unless (or (and (variant-traps-p v) (not (variant-next-case-p v fit)))
                                  (some (lambda (g) (subsetp g (variant-cond-guards v) :test #'equal)) before))
                         collect (cons v (append (list (if (variant-traps-p v) `(= past ,(1- (variant-next-case-p v fit))) '(= *rec-cold-exact* 1)))
                                                 (mapcar (lambda (g) `(not (and ,@g))) before))))))
      `(defun ,fn (insn past)
         (declare (type ,*rec-gen-word-type* insn) (type u8 past) (ignorable insn past))
         (let ((isel::pc *rec-insn-pc*) ,@*rec-statics*
               ,@(mapcar (lambda (f) `(,(first f) ,(rec-gen-field-expr f))) fields))
           (declare (type u64 isel::pc ,@(mapcar #'first *rec-statics*))
                    (ignorable isel::pc ,@(mapcar #'first *rec-statics*) ,@(mapcar #'first fields)))
           (cond
             ,@(mode-clauses (insn-isa insn) (mapcar #'car cold) (loop for (v . others) in cold
                     for behind = (and (variant-cold-cases v fit) t)
                     collect (multiple-value-bind (emit count vars) (gen-variant (third v) (and behind (variant-next-case-p v fit)))
                               (let* ((t-form (find 'rec-need-temps count :key (lambda (x) (and (consp x) (car x)))))
                                      (vt-form (find 'rec-need-vtemps count :key (lambda (x) (and (consp x) (car x)))))
                                      (t-need (and t-form (second t-form)))
                                      (vt-need (and vt-form (second vt-form)))
                                      (fit-guards (append (when (and (integerp t-need) (> t-need 0))
                                                            `((rec-temps-fit-p ,t-need)))
                                                          (when (and (integerp vt-need) (> vt-need 0))
                                                            `((rec-vtemps-fit-p ,vt-need)))))
                                      (seeds (and (not (variant-traps-p v))
                                                  (core:fp-prune-unused-seeds
                                                   (insn-isa insn) insn
                                                   (variant-seed-tests (insn-isa insn) v)
                                                   (second v) (third v))))
                                      (mode-pre (gen-variant-mode-prefix v))
                                      (body (if seeds
                                                (seeded-emit seeds emit
                                                             :isa (insn-isa insn)
                                                             :writes (third v)
                                                             :mode-pre mode-pre)
                                                (append mode-pre emit))))
                                 `((and ,@fit-guards ,@others ,@(variant-cond-guards v))
                                   (let ,(mapcar (lambda (v) `(,(car v) 0)) vars)
                                     (declare ,@(mapcar (lambda (v) `(type ,(cdr v) ,(car v))) vars)
                                              (ignorable ,@(mapcar #'car vars)))
                                     (rec-begin-insn)
                                     ,@(first ordered)
                                     ,@(and (variant-vec-p v) '((rec-vec-begin)))
                                     ,@(and behind '((setq *rec-tcold-on* 1)))
                                     ,@body
                                     ,@(and behind '((setq *rec-tcold-on* 0)))
                                     ,@(second ordered))
                                   t)))))
             (t nil)))))))

;;; ---- an emitter that runs out of scratch registers -----------------------------------------------------------
;;; An emitter takes at most what the count above says (tests/rec/needs.lisp checks each guest's), so one that asks for a
;;; register while every one is held means that a count fell short. A register still held must not be given out, and
;;; the run need not end: (with-rec-undo SAY FORM) runs FORM, an emitter's call (true: its code is written), and where
;;; REC-SCRATCH-EXHAUSTED noted such a request puts back what an emitter changes of its block's state, says the
;;; instruction once by name (SAY, DEFINE-REC-REFUSED's), counts it and is false: the glue then interprets it as one
;;; with no plan. The dispatch of a guest's emitters is so made (guest.lisp's P-NATIVE, mips.lisp's,
;;; a32.lisp's), and what writes more around it (P-GUARDED-NATIVE, the condition before the instruction) has one of its
;;; own, which takes the whole back: the inner one only says that it failed. In an ahead-of-time function's frame the
;;; request stops the run, a build's, as in a glue's own code: a load there may already have taken back the store
;;; before the instruction (emitx86.lisp, REC-X86-CTX-ACCESS).

(defmacro define-rec-undo (&rest vars)
  "*REC-UNDO*'s state: (rec-undo-save) keeps VARS ((name type) ...), (rec-undo-load) puts them back; one that a host
   layer of this build does not have is left out"
  (let ((vs (loop for (v type) in vars
                  when (boundp v)
                    collect (list v type (intern (format nil "*REC-UNDO-~A" (subseq (symbol-name v) 5)) :rec)))))
    `(progn
       (declaim ,@(mapcar (lambda (v) `(type ,(second v) ,(third v))) vs))
       (define-tls ,@(mapcar #'third vs))
       ,@(mapcar (lambda (v) `(defparameter ,(third v) 0)) vs)
       (defun rec-undo-save ()
         (setq *rec-undo* 1 *rec-overrun* 0 ,@(loop for v in vs append (list (third v) (first v))))
         nil)
       (defun rec-undo-load ()
         (setq *rec-undo* 0 ,@(loop for v in vs append (list (first v) (third v))))
         ;; an aborted emitter may have overwritten *rec-const-val* entries before overrun
         (rec-clear-const-gpr)
         ;; and noted a seed whose test went with its code; the instruction is interpreted, which forgets them all
         (setq *rec-seed-ok-n* 0)
         ;; its temporaries are free, as before the instruction
         (rec-begin-insn)
         nil))))

(define-rec-undo
  ;; the code, its aliases not stored yet, its pool, the cold stubs, FP mode state, an object's relocations
  (*rec-pos* u32) (*rec-dirty* u64) (*rec-vdirty* u32) (*rec-npool* u32) (*rec-nfix* u32) (*rec-scold-n* u32)
  (*rec-tcold-n* u32) (*rec-fp-cur-word* u32)
  (*rec-aot-nrel* u32)
  ;; the addresses of this run that the code holds (kept.lisp): one that was taken back is in no code
  (*rec-blk-host-addr* u32) (*rec-blk-place-n* u32)
  (*rec-store-pending* u8)
  ;; which instruction the known lanes are good for: not for the one behind this, which the glue interprets
  (*rec-vknown-at* u32)
  ;; what the block's end reads of a branch
  (*rec-npc-set* u8) (*rec-writes-npc* u8) (*rec-no-sync* u8) (*rec-two-ways* u8)
  (*rec-exit-ntargets* u8) (*rec-exit-target0* u64) (*rec-exit-target1* u64)
  (*rec-fused-mode* u8) (*rec-fused-cond-reg* u8)
  ;; the counts of what was written and Pass-2 constant-GPR fold TLS state
  (*rec-field-commits* u64) (*rec-field-dead* u64) (*rec-contract-natives* u64)
  (*rec-const-folds* u64) (*rec-fused-branches* u64) (*rec-fused-flag-elided* u64))

(defmacro define-rec-refused (name isa)
  "(NAME ix): say, once an instruction, that the emitter of ISA's instruction IX (its decoder's index) was taken
   back (WITH-REC-UNDO)"
  (let* ((insns (isa-insn-list isa)) (said (intern (format nil "*~A-SAID*" (symbol-name name)) :rec))
         (n (max 1 (length insns)))) ; a machine's CPU may have none of a set (T32), and C has no empty array
    `(progn
       (declaim (type (simple-array u8 (,n)) ,said))
       (defparameter ,said (make-array ,n :element-type '(unsigned-byte 8) :initial-element 0))
       (defun ,name (ix)
         (declare (type u32 ix))
         (when (= (aref ,said ix) 0)
           (setf (aref ,said ix) 1)
           (host-write-string ,(format nil "rec: ~(~A~) " isa))
           (host-write-string
            (case ix
              ,@(loop for i in insns collect `(,(insn-index i) ,(string-downcase (symbol-name (insn-name i)))))
              (t "?")))
           (host-write-string " at ") (host-write-hex *rec-insn-pc* 16)
           (rec-say-overrun *rec-overrun*)
           (host-write-string ": interpreted")
           (host-newline))
         nil))))

(defmacro with-rec-undo (say form)
  "FORM, an emitter's call, taken back where it ran out of scratch registers (the section's header), and then SAY
   ((REFUSED ix), DEFINE-REC-REFUSED's) -> did it write the instruction?"
  `(let ((outer *rec-undo*) (written nil))
     (declare (type u8 outer))
     (when (and (= outer 0) (= *rec-aot-frame* 0)) (rec-undo-save))
     (setq written ,form)
     (cond ((= outer 1) (and written (= *rec-overrun* 0)))
           ((= *rec-overrun* 0) (setq *rec-undo* 0) written)
           (t (rec-undo-load)
              (setq *rec-overruns* (wrap 64 (+ *rec-overruns* 1)))
              ,say
              (setq *rec-overrun* 0)
              nil))))

;;; ---- declarative unit device registers (core/devreg.lisp + core/unit.lisp) ----------------------------------
;;; Turns CORE:UNIT-REGISTER-WRITES (derived from DEFDEVREG :read, :write, :fields, :access and DEFUNIT :idle)
;;; into standard isel-covered, SAT-proved variants emitted through GEN-VARIANT on any host (SPU, PPC64,
;;; x86-64, A64). (:leave-when cond) uses gen.lisp's existing (:trap) side exit.

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun unit-reg-slot-sym (index width)
    "canonical state-slot symbol for unit register slot INDEX of WIDTH bits"
    (let ((sym (intern (format nil "UNIT-REG-~D" index) :rec)))
      (setf (get sym :unit-reg-index) index
            (get sym :unit-reg-width) width)
      sym))

  (defun devreg-slots-in (expr &optional width)
    "alist ((slot-sym . width) ...) for all (:slot S) leaves in EXPR"
    (let ((out nil))
      (labels ((walk (x)
                 (cond ((atom x) nil)
                       ((and (eq (car x) :slot) (symbolp (second x)) (null (cddr x)))
                        (pushnew (cons (second x) (or (get (second x) :unit-reg-width) width 32)) out :key #'car))
                       (t (walk (car x)) (walk (cdr x))))))
        (walk expr)
        out)))

  (defun devreg-simplify-leave (cond-expr width)
    "convert boolean condition COND-EXPR into an integer expression that is /= 0 iff COND-EXPR holds"
    (let ((e (isel::simp cond-expr)))
      (cond ((and (consp e) (eq (car e) '/=) (= (length e) 3) (eql (third e) 0))
             `(wrap ,width ,(second e)))
            ((and (consp e) (eq (car e) 'logbitp) (= (length e) 3) (integerp (second e)))
             `(wrap ,width (logand ,(third e) ,(ash 1 (second e)))))
            (t `(wrap ,width (if ,e 1 0))))))

  (defun plan-devreg-writes (writes host &key (width 32) (reg-var 'v) val-target (prove t) slot-widths-by-index)
    "cover and SAT-prove unit-register state-writes WRITES on isel HOST -> standard variant (cost nil plan-writes nil),
     or nil when any write cannot be covered or fails SAT proof"
    (let* ((host-tbl (if (keywordp host) (isel::isel-host host) host))
           (tiles (funcall (isel::host-entry host-tbl :tiles)))
           (operand (isel::host-entry host-tbl :operand))
           (slot-widths nil)
           (plan-writes nil)
           (total-cost 0))
      (labels ((slot-width-of (idx)
                 (or (cdr (assoc idx slot-widths-by-index)) width))
               (rewrite (x)
                 (cond ((atom x) x)
                       ((and (eq (car x) :unit-reg) (= (length x) 2) (integerp (second x)))
                        (let* ((sw (slot-width-of (second x)))
                               (s (unit-reg-slot-sym (second x) sw)))
                          (pushnew (cons s sw) slot-widths :key #'car)
                          (list :slot s)))
                       ((and (eq (car x) :reg) (= (length x) 2))
                        (list :reg reg-var))
                       (t (cons (rewrite (car x)) (rewrite (cdr x)))))))
        (isel::with-isel-host (host-tbl)
          (let ((isel::*uwidth-leaf*
                  (lambda (x)
                    (cond ((and (consp x) (eq (car x) :slot)) (or (get (second x) :unit-reg-width) width))
                          ((and (consp x) (eq (car x) :reg)) width)
                          (t nil))))
                (memo (make-hash-table :test 'equal)))
            (dolist (pair writes)
              (let ((k (car pair)) (raw-v (cdr pair)))
                (cond
                  ((and (eq k :value) (null val-target)) nil)
                  ((eq k :leave-when)
                   (let* ((cond-r (isel::simp (rewrite raw-v)))
                          (expr (isel::simp (devreg-simplify-leave cond-r width))))
                     (multiple-value-bind (c p) (isel::cover expr :i64 nil memo)
                       (unless c (return-from plan-devreg-writes nil))
                       (when prove
                         (let* ((pe (isel::simp (isel::plan-expr p tiles operand)))
                                (pr (isel::prove-same `(if ,cond-r 1 0) `(if (/= ,pe 0) 1 0)
                                                      :reg-width width :slots slot-widths)))
                           (unless (eq (car pr) :proved)
                             (return-from plan-devreg-writes nil))))
                       (incf total-cost c)
                       (push (cons '(:trap) p) plan-writes))))
                  (t
                   (let* ((tgt-w (cond ((eq k :value) width)
                                       ((and (consp k) (eq (car k) :unit-reg)) (slot-width-of (second k)))
                                       (t (return-from plan-devreg-writes nil))))
                          (tgt (cond ((eq k :value) (list :gpr val-target))
                                     ((and (consp k) (eq (car k) :unit-reg))
                                      (let ((s (unit-reg-slot-sym (second k) tgt-w)))
                                        (pushnew (cons s tgt-w) slot-widths :key #'car)
                                        (list :slot s tgt-w)))
                                     (t (return-from plan-devreg-writes nil))))
                          (rhs (isel::simp `(wrap ,tgt-w ,(rewrite raw-v)))))
                     (multiple-value-bind (c p) (isel::cover rhs :i64 nil memo)
                       (unless c (return-from plan-devreg-writes nil))
                       (when prove
                         (let* ((pe (isel::simp (isel::plan-expr p tiles operand)))
                                (pr (isel::prove-same rhs pe :reg-width width :slots slot-widths)))
                           (unless (eq (car pr) :proved)
                             (return-from plan-devreg-writes nil))))
                       (incf total-cost c)
                       (push (cons tgt p) plan-writes)))))))))
        (list total-cost nil (nreverse plan-writes) nil))))

  (defun devreg-subform (tag x)
    "first subform (TAG ...) in X"
    (cond ((atom x) nil)
          ((eq (car x) tag) x)
          (t (or (devreg-subform tag (car x)) (devreg-subform tag (cdr x)))))))

(defmacro define-unit-registers (prefix isa reg-writes host &key plain-var (prove t) step)
  "generate emitters (PREFIX/NAME insn emit) for ISA's instructions that call REG-WRITES' :read-fn or :write-fn,
   lowering every register access via PLAN-DEVREG-WRITES + GEN-VARIANT on HOST with (:leave-when) as (:trap).
   STEP, a form on INSN: the entry of the unit's own interpreter, which a (:leave-when) that holds calls (GEN-STEP)"
  (let* ((rw (eval reg-writes))
         (*rec-gen-step* step)
         (read-fn (getf rw :read-fn))
         (write-fn (getf rw :write-fn))
         (slots (getf rw :slots))
         (slot-width-map (loop for s in slots
                               for sn = (first s)
                               for sw = (third s)
                               do (unless (and (integerp sn) (integerp sw) (plusp sw))
                                    (error "define-unit-registers: invalid slot ~S" s))
                               collect (cons sn sw)))
         (default-width (or (cdar slot-width-map) 32))
         (zero-gpr (isa-zero-gpr isa))
         (isel::*prove-isa* isa)
         (defs nil)
         (names nil))
    (flet ((emit-body (variant)
             (multiple-value-bind (emit count vars) (gen-variant (third variant) nil nil t)
               (list emit count vars))))
      (dolist (insn (isa-insn-list isa))
        (let ((writes (isel::guest-writes insn (isel::guest-assumptions insn)))
              (field-names (mapcar #'first (insn-fields insn))))
          (dolist (dir (list (cons :read read-fn) (cons :write write-fn)))
            (let* ((read-p (eq (car dir) :read))
                   (fn-sym (cdr dir))
                   (eff-entry (and fn-sym (assoc (list :effect fn-sym) writes :test #'equal)))
                   (call (cdr eff-entry)))
              (when call
                (let* ((to (and read-p (find-if (lambda (w) (and (consp (car w)) (eq (caar w) :reg))) writes)))
                       (extra (remove-if (lambda (w) (or (eq w eff-entry) (and read-p (eq w to)))) writes))
                       (g-expr (if read-p (and to (second (car to))) (second (devreg-subform :reg (third call))))))
                  (when (and (null extra)
                             (or (not read-p) to)
                             (symbolp g-expr)
                             (member g-expr field-names))
                    (let* ((g-sym g-expr)
                           (fn (intern (format nil "~A/~A" (symbol-name prefix) (symbol-name (insn-name insn))) :rec))
                           (entries (getf rw (if read-p :reads :writes)))
                           (emit-cases nil) (count-cases nil))
                      (dolist (ent entries)
                        (let* ((n (car ent)) (wlist (cdr ent))
                               (w-n (or (cdr (assoc n slot-width-map)) default-width))
                               (v-full (plan-devreg-writes wlist host :width w-n :reg-var g-sym :val-target (and read-p g-sym)
                                                           :prove prove :slot-widths-by-index slot-width-map))
                               (v-z (when (and read-p zero-gpr)
                                      (plan-devreg-writes wlist host :width w-n :reg-var g-sym :val-target nil
                                                          :prove prove :slot-widths-by-index slot-width-map))))
                          (when (and v-full (variant-fits-p v-full) (or (null v-z) (variant-fits-p v-z)))
                            (let ((b-full (emit-body v-full))
                                  (b-z (when v-z (emit-body v-z))))
                              (flet ((wrap-let (b)
                                       (destructuring-bind (em ct vs) b
                                         (declare (ignore ct))
                                         `(let ,(mapcar (lambda (v) `(,(car v) 0)) vs)
                                            (declare ,@(mapcar (lambda (v) `(type ,(cdr v) ,(car v))) vs)
                                                     (ignorable ,@(mapcar #'car vs)))
                                            (rec-begin-insn)
                                            ,@em))))
                                (push `(,n ,(if (and read-p zero-gpr)
                                                `(if (= ,g-sym ,zero-gpr) ,(wrap-let b-z) ,(wrap-let b-full))
                                                (wrap-let b-full))
                                           t)
                                      emit-cases)
                                (push `(,n ,@(second b-full) t) count-cases))))))
                      (when emit-cases
                        (push (insn-name insn) names)
                        (push `(defun ,fn (insn emit)
                                 (declare (type ,*rec-gen-word-type* insn))
                                 (let ,(loop for f in (insn-fields insn) collect `(,(first f) ,(rec-gen-field-expr f)))
                                   (declare (ignorable ,@(mapcar #'first (insn-fields insn))))
                                   (let ((n ,(second call)))
                                     (declare (type u32 n))
                                     (if emit
                                         (case n ,@(nreverse emit-cases) (t nil))
                                         (case n ,@(nreverse count-cases) (t nil))))))
                              defs))))))))))
    `(progn
       ,@(when plain-var
           `((eval-when (:compile-toplevel :load-toplevel :execute)
               (dolist (nm ',(nreverse names)) (pushnew nm ,plain-var)))))
       ,@(nreverse defs)))))

;;; ---- constant-table reads (:table) and host-neutral lane-rotation factoring --------------------------------
;;; Constant tables live in the host's table pool (*REC-GEN-TABLES*, packed by REC-TABLE-BYTES), and a table
;;; read is a general plan op (:op (:table tid bits) :i64 (:i64) idx-plan). Any instruction whose control fields
;;; only rotate 128-bit input or read-modify-write registers is factored once from its DEFINSN body without
;;; naming any guest fields, covered on HOST, SAT-proved, and emitted through GEN-VARIANT + REC-VROTL-BYTES.

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *rec-gen-tables* nil "packed byte lists of constant tables registered by GEN-REGISTER-TABLE")

  (defun rec-table-bytes (numbers bits &optional (pad-to 16))
    "big-endian byte list of NUMBERS (each BITS wide: 8, 16, or 32), padded to PAD-TO bytes"
    (unless (member bits '(8 16 32)) (error "rec-table-bytes: unsupported width ~S" bits))
    (let* ((bpe (floor bits 8))
           (bytes (loop for v in numbers
                        append (loop for k downfrom (1- bpe) to 0 collect (ldb (byte 8 (* 8 k)) v))))
           (pad (mod (- pad-to (mod (length bytes) pad-to)) pad-to)))
      (if (= pad 0) bytes (append bytes (make-list pad :initial-element 0)))))

  (defun gen-register-table (sym bits)
    "register constant global vector SYM of BITS-bit elements in *REC-GEN-TABLES* -> its 0-based table index"
    (let* ((bytes (rec-table-bytes (coerce (symbol-value sym) 'list) bits))
           (pos (position bytes *rec-gen-tables* :test #'equal)))
      (or pos (progn (setq *rec-gen-tables* (append *rec-gen-tables* (list bytes)))
                     (1- (length *rec-gen-tables*))))))

  (defun gen-table-pool-layout (tables)
    "-> (values offsets total-bytes flat-bytes) for constant byte-table list TABLES"
    (let ((at 0) (offs (list 0)))
      (dolist (tb tables) (incf at (length tb)) (push at offs))
      (values (nreverse offs) at (loop for tb in tables append tb))))

  (defun gen-rf-width (isa fname)
    (let ((f (find-if (lambda (r) (core::same-name-p (core::rf-name r) fname)) (core::find-regs isa nil))))
      (and f (core::static-value (core::rf-width f) nil))))

  (defun gen-expr-refs (x)
    "collect all (:rf ...) forms appearing in X"
    (let ((out nil))
      (labels ((walk (e)
                 (cond ((atom e) nil)
                       ((eq (car e) :rf) (pushnew e out :test #'equal))
                       (t (walk (car e)) (walk (cdr e))))))
        (walk x)
        (nreverse out))))

  (defun gen-abstract-arefs (x &optional table-alist)
    "replace every (aref SYM IDX) in X with (:reg tblK), returning (values expr table-alist)"
    (let ((alist table-alist))
      (labels ((walk (e)
                 (cond ((atom e) e)
                       ((and (eq (car e) 'aref) (= (length e) 3) (symbolp (second e)))
                        (let* ((sym (second e))
                               (idx (isel::simp (walk (third e))))
                               (key (cons sym idx))
                               (hit (assoc key alist :test #'equal)))
                          (if hit (cdr hit)
                              (let* ((bits (second (array-element-type (symbol-value sym))))
                                     (r `(wrap ,bits (:reg ,(intern (format nil "TBL~D" (length alist)) :rec)))))
                                (push (cons key r) alist)
                                r))))
                       (t (cons (walk (car e)) (walk (cdr e)))))))
        (values (walk x) alist))))

  (defun gen-writes-concrete (insn field-vals)
    "evaluate INSN's canonical guest-writes with FIELD-VALS ((field . int) ...) substituted and simplified"
    (let* ((isel::*canon-expand-calls* t)
           (raw (isel::latest-writes (isel::guest-writes insn field-vals))))
      (loop for (tgt . rhs) in raw
            collect (cons (sublis field-vals tgt) (isel::simp (sublis field-vals rhs))))))

  (defun gen-rf-to-regs (expr rf-map)
    "substitute (:rf ...) forms according to RF-MAP (((:rf ...) . (:reg sym)) ...) for SAT proving"
    (sublis rf-map expr :test #'equal))

  (defun gen-collect-subforms (pred x)
    "collect unique subforms of X satisfying PRED"
    (let ((out nil))
      (labels ((walk (e)
                 (when (consp e)
                   (when (funcall pred e) (pushnew e out :test #'equal))
                   (walk (car e)) (walk (cdr e)))))
        (walk x)
        (nreverse out))))

  (defun gen-prove-writes-equiv (isa w-a w-b rf-map &optional equiv-cache)
    "SAT-prove two concrete write lists W-A and W-B equivalent (abstracting identical (aref SYM IDX) reads
     and SAT-proved equivalent lane-extracts / identical vsplats by congruence)"
    (let ((isel::*prove-isa* isa))
      (labels ((proved-same-p (x y)
                 (or (equal x y)
                     (let ((k (cons x y)))
                       (if (and equiv-cache (nth-value 1 (gethash k equiv-cache)))
                           (gethash k equiv-cache)
                           (let ((ok (eq :proved (car (isel::prove-same x y :reg-width 128 :isa isa)))))
                             (when equiv-cache (setf (gethash k equiv-cache) ok))
                             ok)))))
               (lane-extract-p (e)
                 (and (consp e)
                      (or (and (eq (car e) 'bit-field) (= (length e) 4)
                               (integerp (third e)) (integerp (fourth e))
                               (consp (second e)) (eq (car (second e)) :reg))
                          (and (eq (car e) 'ash) (= (length e) 3)
                               (integerp (third e)) (< (third e) 0)
                               (consp (second e))
                               (or (eq (car (second e)) :reg)
                                   (and (eq (car (second e)) 'rotl) (= (length (second e)) 4)
                                        (consp (third (second e))) (eq (car (third (second e))) :reg))))))))
        (and (= (length w-a) (length w-b))
             (every (lambda (pa)
                      (let ((pb (assoc (car pa) w-b :test #'equal)))
                        (and pb
                             (or (core::alpha-equal (cdr pa) (cdr pb))
                                 (let ((ra (gen-rf-to-regs (cdr pa) rf-map))
                                       (rb (gen-rf-to-regs (cdr pb) rf-map)))
                                   ;; 1. Congruence: replace SAT-proved equivalent lane extracts with a shared fresh reg
                                   (let ((la (gen-collect-subforms #'lane-extract-p ra))
                                         (lb (gen-collect-subforms #'lane-extract-p rb))
                                         (li 0))
                                     (dolist (xb lb)
                                       (let ((xa (find-if (lambda (x) (proved-same-p x xb)) la)))
                                         (when xa
                                           (let* ((w (if (eq (car xa) 'bit-field) (fourth xa) (+ 128 (third xa))))
                                                  (fresh (if (and (integerp w) (plusp w) (< w 128))
                                                             `(wrap ,w (:reg ,(intern (format nil "LANE~D" li) :rec)))
                                                             `(:reg ,(intern (format nil "LANE~D" li) :rec)))))
                                             (when (proved-same-p xa `(wrap ,w ,xa))
                                               (incf li)
                                               (setq ra (subst fresh xa ra :test #'equal)
                                                     rb (subst fresh xb rb :test #'equal))))))))
                                   (or (core::alpha-equal ra rb)
                                       ;; 2. Abstract identical (aref SYM IDX) reads
                                       (multiple-value-bind (ea aa) (gen-abstract-arefs ra)
                                         (multiple-value-bind (eb ab) (gen-abstract-arefs rb aa)
                                           (let ((eb2 eb))
                                             (dolist (kb (set-difference ab aa :test #'equal))
                                               (let ((match (find-if (lambda (ka)
                                                                       (and (eq (caar ka) (caar kb))
                                                                            (proved-same-p (cdar ka) (cdar kb))))
                                                                     aa)))
                                                 (unless match (return-from gen-prove-writes-equiv nil))
                                                 (setq eb2 (subst (cdr match) (cdr kb) eb2 :test #'equal))))
                                             ;; 3. Congruence: replace identical (vsplat lw X) subforms with (vsplat lw (:reg vsplK))
                                             (let ((vb (gen-collect-subforms (lambda (e) (and (consp e) (eq (car e) 'vsplat) (= (length e) 3))) eb2))
                                                   (vi 0))
                                               (dolist (vs (gen-collect-subforms (lambda (e) (and (consp e) (eq (car e) 'vsplat) (= (length e) 3))) ea))
                                                 (when (member vs vb :test #'equal)
                                                   (let ((fresh `(vsplat ,(second vs) (:reg ,(intern (format nil "VSPL~D" vi) :rec)))))
                                                     (incf vi)
                                                     (setq ea (subst fresh vs ea :test #'equal)
                                                           eb2 (subst fresh vs eb2 :test #'equal))))))
                                             (proved-same-p ea eb2))))))))))
                    w-a)))))

  (defun gen-write-field (insn target vals fields)
    "the first of FIELDS on whose value INSN's write to TARGET depends, all else as in VALS: each value is tried, as two
     may mean the same (the RSP's e, 0 and 1)"
    (flet ((value (f k) (cdr (assoc target (gen-writes-concrete insn (cons (cons f k) (remove f vals :key #'car))) :test #'equal))))
      (find-if (lambda (cf) (loop with v0 = (value (first cf) 0)
                                  for k from 1 below (ash 1 (third cf))
                                    thereis (not (core::alpha-equal (value (first cf) k) v0))))
               fields)))

  (defun gen-factor-rotated-table-insn (insn host &key (prove t))
    "for ANY instruction INSN whose DEFINSN reads a constant table (aref SYM IDX), discover declaratively:
       - which non-register fields only rotate a 128-bit input register (ROT-INS)
       - which non-register fields only conjugate a 128-bit read-modify-write register (ROT-IOS)
       - which non-table side writes depend on a control field (SIDE-WRITES, covered directly on HOST)
     Then cover and SAT-prove the single canonical core0 (all rotation fields = 0) using :table ops on HOST.
     Returns a plist describing the factored instruction, or nil if INSN does not fit."
    (let* ((isa (insn-isa insn))
           (isel::*prove-isa* isa)
           (equiv-cache (make-hash-table :test 'equal))
           (fields (insn-fields insn))
           (raw-all (let ((isel::*canon-expand-calls* t)) (isel::latest-writes (isel::guest-writes insn nil)))))
      (unless (and raw-all (some (lambda (w) (isel::mentions-p (cdr w) '(aref))) raw-all))
        (return-from gen-factor-rotated-table-insn nil))
      ;; Partition fields into register-index fields (used as index of (:rf FILE field)) and control fields
      (let ((reg-fields nil) (ctrl-fields nil) (all-rfs nil))
        (dolist (w raw-all)
          (dolist (rf (append (gen-expr-refs (car w)) (gen-expr-refs (cdr w))))
            (pushnew rf all-rfs :test #'equal)
            (when (and (cddr rf) (symbolp (third rf)) (find (third rf) fields :key #'first))
              (pushnew (third rf) reg-fields))))
        (dolist (f fields)
          (unless (member (first f) reg-fields) (push f ctrl-fields)))
        (setq reg-fields (nreverse reg-fields) ctrl-fields (nreverse ctrl-fields))
        ;; Assign distinct concrete register numbers 1, 2, ... to reg-fields and 0 to ctrl-fields
        (let* ((reg-vals (loop for rf in reg-fields for k from 1 collect (cons rf k)))
               (ctrl0 (loop for f in ctrl-fields collect (cons (first f) 0)))
               (base-vals (append reg-vals ctrl0))
               (ws0 (gen-writes-concrete insn base-vals))
               ;; Side writes: non-table writes whose target is not read by any other write and whose value
               ;; varies with a control field without affecting table reads (e.g. broadcast/shuffle scratch)
               (core-reads nil)
               (side-targets nil))
          (dolist (w ws0)
            (when (isel::mentions-p (cdr w) '(aref))
              (dolist (rf (gen-expr-refs (cdr w))) (pushnew rf core-reads :test #'equal))))
          (dolist (w ws0)
            (let ((tgt (car w)))
              (when (and (consp tgt) (eq (car tgt) :place) (consp (second tgt)) (eq (car (second tgt)) :rf)
                         (not (isel::mentions-p (cdr w) '(aref)))
                         (not (member (second tgt) core-reads :test #'equal))
                         (= (gen-rf-width isa (second (second tgt))) 128)
                         (gen-write-field insn tgt base-vals ctrl-fields))
                (push tgt side-targets))))
          (let* ((core0 (remove-if (lambda (w) (member (car w) side-targets :test #'equal)) ws0))
                 ;; Collect all 128-bit indexed (:rf FILE k) read/written in core0
                 (rf-conc-map nil)
                 (rfs-in-core nil)
                 (written-rfs (loop for (tgt . nil) in core0
                                    when (and (consp tgt) (eq (car tgt) :place) (consp (second tgt)) (eq (car (second tgt)) :rf))
                                      collect (second tgt))))
            (dolist (w core0)
              (dolist (rf (gen-expr-refs (cdr w)))
                (pushnew rf rfs-in-core :test #'equal)))
            (dolist (rf (union rfs-in-core written-rfs :test #'equal))
              (pushnew (cons rf (list :reg (intern (format nil "RF~D" (length rf-conc-map)) :rec))) rf-conc-map :key #'car :test #'equal))
            ;; Discover for each control field whether it rotates an input 128-bit reg or conjugates an in-place 128-bit reg
            (let ((rot-ins nil) (rot-ios nil) (cand-128 (remove-if-not (lambda (rf) (and (cddr rf) (= (gen-rf-width isa (second rf)) 128))) rfs-in-core)))
              (dolist (cf ctrl-fields)
                (let* ((fname (first cf)) (fwidth (third cf)) (fcount (ash 1 fwidth))
                       (found nil))
                  ;; Check if core writes are invariant under cf (e.g. cf only affects side-writes)
                  (when (loop for k from 1 below fcount always
                              (let ((ck (remove-if (lambda (w) (member (car w) side-targets :test #'equal))
                                                   (gen-writes-concrete insn (cons (cons fname k) (remove fname base-vals :key #'car))))))
                                (equal ck core0)))
                    (setq found :invariant))
                  ;; Test A: input rotation of a 128-bit read register R
                  (unless found
                    (dolist (r cand-128)
                      (unless (or found (member r written-rfs :test #'equal)
                                  (find r rot-ins :key (lambda (x) (sublis reg-vals (second x))) :test #'equal))
                        (dolist (lw '(16 32 8 64))
                          (let ((period (floor 128 lw)) (proved (make-hash-table :test 'equal)))
                            (when (and (not found)
                                       (loop for k from 1 below fcount always
                                             (let* ((ck (remove-if (lambda (w) (member (car w) side-targets :test #'equal))
                                                                   (gen-writes-concrete insn (cons (cons fname k) (remove fname base-vals :key #'car)))))
                                                    (sh (* lw (mod k period)))
                                                    (rot-r (if (= sh 0) r `(rotl 128 ,r ,sh)))
                                                    (exp-k (loop for (t0 . e0) in core0 collect (cons t0 (subst rot-r r e0 :test #'equal))))
                                                    (pair (cons ck exp-k)))
                                               (or (equal ck exp-k) (gethash pair proved)
                                                   (and (gen-prove-writes-equiv isa ck exp-k rf-conc-map equiv-cache) (setf (gethash pair proved) t))))))
                              (let ((rfield (car (rassoc (third r) reg-vals))))
                                (push (list fname (list :rf (second r) rfield) lw period) rot-ins)
                                (setq found :rot-in))))))))
                  ;; Test B: read-modify-write conjugation of a 128-bit written+read register R
                  (unless found
                    (dolist (r cand-128)
                      (when (and (not found) (member r written-rfs :test #'equal)
                                 (not (find r rot-ios :key (lambda (x) (sublis reg-vals (second x))) :test #'equal)))
                        (dolist (lw '(16 32 8 64))
                          (let ((period (floor 128 lw)) (proved (make-hash-table :test 'equal)))
                            (when (and (not found)
                                       (loop for k from 1 below fcount always
                                             (let* ((ck (remove-if (lambda (w) (member (car w) side-targets :test #'equal))
                                                                   (gen-writes-concrete insn (cons (cons fname k) (remove fname base-vals :key #'car)))))
                                                    (sh (* lw (mod k period)))
                                                    (rot-in (if (= sh 0) r `(rotl 128 ,r ,sh)))
                                                    (exp-k (loop for (t0 . e0) in core0
                                                                 collect (if (equal t0 (list :place r))
                                                                             (cons t0 (if (= sh 0) e0 `(rotl 128 ,(subst rot-in r e0 :test #'equal) ,(- 128 sh))))
                                                                             (cons t0 e0))))
                                                    (pair (cons ck exp-k)))
                                               (or (equal ck exp-k) (gethash pair proved)
                                                   (and (gen-prove-writes-equiv isa ck exp-k rf-conc-map equiv-cache) (setf (gethash pair proved) t))))))
                              (let ((rfield (car (rassoc (third r) reg-vals))))
                                (push (list fname (list :rf (second r) rfield) lw period) rot-ios)
                                (setq found :rot-io))))))))
                  (unless found (return-from gen-factor-rotated-table-insn nil))))
              ;; When factoring > 1 control field, verify joint independence across all simultaneous non-zero tuples
              ;; (catches cross-term interactions between control fields and verifies side-writes depend only on their single field).
              (let ((side-dep-map nil))
                (dolist (st side-targets)
                  (let* ((dep-cf (gen-write-field insn st base-vals ctrl-fields))
                         (sf (first dep-cf)) (scount (ash 1 (third dep-cf)))
                         (expected-by-k (make-hash-table :test 'eql)))
                    (dotimes (k scount)
                      (let ((wk (gen-writes-concrete insn (cons (cons sf k) (remove sf base-vals :key #'car)))))
                        (setf (gethash k expected-by-k) (cdr (assoc st wk :test #'equal)))))
                    (push (list st dep-cf expected-by-k) side-dep-map)))
                (when (> (length ctrl-fields) 1)
                  ;; First attempt fast compositional non-interference proof on symbolic RAW-ALL:
                  ;; if every side-write mentions only its own dep-cf, and every multi-field core write
                  ;; decomposes as OUTER(io-cf, (vsplat lw X(in-cf))) where OUTER satisfies conjugation
                  ;; universally over (:reg hole) and X does not read the conjugated register, then all
                  ;; simultaneous control-field tuples are proved without enumerating the Cartesian product.
                  ;; Otherwise fall back to exhaustive tuple enumeration (up to 4096 combinations).
                  (let* ((all-cf-names (mapcar #'first ctrl-fields))
                         (side-ok
                           (every (lambda (sd)
                                    (destructuring-bind (st dep-cf exp-tbl) sd
                                      (declare (ignore exp-tbl))
                                      (let* ((w (find-if (lambda (rw) (equal (sublis reg-vals (car rw)) st)) raw-all))
                                             (other-cfs (remove (first dep-cf) all-cf-names)))
                                        (and w (not (isel::mentions-p (cdr w) other-cfs))))))
                                  side-dep-map))
                         (comp-ok
                           (and side-ok
                                (every (lambda (rw)
                                         (or (member (sublis reg-vals (car rw)) side-targets :test #'equal)
                                             (let ((used-cfs (remove-if-not (lambda (f) (isel::mentions-p (cdr rw) (list f))) all-cf-names)))
                                               (cond
                                                 ((<= (length used-cfs) 1) t)
                                                 (t
                                                  (let* ((tgt (car rw))
                                                         (rf (and (consp tgt) (eq (car tgt) :place) (second tgt)))
                                                         (ro (and rf (find rf rot-ios :key #'second :test #'equal))))
                                                    (when ro
                                                      (destructuring-bind (io-cf io-rf lw period) ro
                                                        (declare (ignore io-rf))
                                                        (let ((vsp (devreg-subform 'vsplat (cdr rw))))
                                                          (when (and vsp (eql (second vsp) lw))
                                                            (let* ((hole-vsp `(vsplat ,lw (:reg hole)))
                                                                   (outer (subst hole-vsp vsp (cdr rw) :test #'equal))
                                                                   (inner (third vsp))
                                                                   (other-cfs (remove io-cf all-cf-names))
                                                                   (inner-cfs (remove-if-not (lambda (f) (isel::mentions-p inner (list f))) all-cf-names)))
                                                              (when (and (not (isel::mentions-p outer other-cfs))
                                                                         (<= (length inner-cfs) 1)
                                                                         (not (member io-cf inner-cfs))
                                                                         (not (member rf (gen-expr-refs inner) :test #'equal)))
                                                                (let* ((cf-spec (find io-cf ctrl-fields :key #'first))
                                                                       (fcount (ash 1 (third cf-spec)))
                                                                       (outer-0 (isel::simp (sublis (list (cons io-cf 0)) outer)))
                                                                       (c-rf (sublis reg-vals rf))
                                                                       (c-outer-0 (sublis reg-vals outer-0))
                                                                       (hole-proved (make-hash-table :test 'equal)))
                                                                  (loop for k from 1 below fcount always
                                                                        (let* ((sh (* lw (mod k period)))
                                                                               (c-outer-k (sublis reg-vals (isel::simp (sublis (list (cons io-cf k)) outer))))
                                                                               (c-exp-k (if (= sh 0) c-outer-0
                                                                                            `(rotl 128 ,(subst `(rotl 128 ,c-rf ,sh) c-rf c-outer-0 :test #'equal) ,(- 128 sh))))
                                                                               (pair (cons c-outer-k c-exp-k)))
                                                                          (or (core::alpha-equal c-outer-k c-exp-k)
                                                                              (gethash pair hole-proved)
                                                                              (and (eq :proved (car (isel::prove-same
                                                                                                     (gen-rf-to-regs c-outer-k rf-conc-map)
                                                                                                     (gen-rf-to-regs c-exp-k rf-conc-map)
                                                                                                     :reg-width 128 :isa isa)))
                                                                                   (setf (gethash pair hole-proved) t))))))))))))))))))
                                       raw-all))))
                    (unless comp-ok
                      (let ((total-combos (reduce #'* ctrl-fields :key (lambda (cf) (ash 1 (third cf))))))
                        (when (> total-combos 4096) (return-from gen-factor-rotated-table-insn nil))
                        (let ((joint-proved (make-hash-table :test 'equal)))
                          (labels ((expected-core (cvals)
                                     (let ((res core0))
                                       (dolist (ri rot-ins)
                                         (destructuring-bind (cf rf lw period) ri
                                           (let* ((r (sublis reg-vals rf))
                                                  (k (cdr (assoc cf cvals)))
                                                  (sh (* lw (mod k period))))
                                             (when (/= sh 0)
                                               (let ((rot-r `(rotl 128 ,r ,sh)))
                                                 (setq res (loop for (t0 . e0) in res
                                                                 collect (cons t0 (subst rot-r r e0 :test #'equal)))))))))
                                       (dolist (ro rot-ios)
                                         (destructuring-bind (cf rf lw period) ro
                                           (let* ((r (sublis reg-vals rf))
                                                  (k (cdr (assoc cf cvals)))
                                                  (sh (* lw (mod k period))))
                                             (when (/= sh 0)
                                               (let ((rot-in `(rotl 128 ,r ,sh)))
                                                 (setq res (loop for (t0 . e0) in res
                                                                 collect (if (equal t0 (list :place r))
                                                                             (cons t0 `(rotl 128 ,(subst rot-in r e0 :test #'equal) ,(- 128 sh)))
                                                                             (cons t0 e0)))))))))
                                       res))
                                   (check-tuples (rem acc nonzero)
                                     (if (null rem)
                                         (when (>= nonzero 2)
                                           (let* ((wk (gen-writes-concrete insn (append reg-vals acc)))
                                                  (ck (remove-if (lambda (w) (member (car w) side-targets :test #'equal)) wk))
                                                  (exp-k (expected-core acc))
                                                  (pair (cons ck exp-k)))
                                             (unless (or (core::alpha-equal ck exp-k) (gethash pair joint-proved)
                                                         (and (gen-prove-writes-equiv isa ck exp-k rf-conc-map equiv-cache)
                                                              (setf (gethash pair joint-proved) t)))
                                               (return-from gen-factor-rotated-table-insn nil))
                                             (dolist (sd side-dep-map)
                                               (destructuring-bind (st dep-cf exp-tbl) sd
                                                 (let ((actual (cdr (assoc st wk :test #'equal)))
                                                       (expect (gethash (cdr (assoc (first dep-cf) acc)) exp-tbl)))
                                                   (unless (core::alpha-equal actual expect)
                                                     (return-from gen-factor-rotated-table-insn nil)))))))
                                         (let* ((cf (first rem)) (fname (first cf)) (fcount (ash 1 (third cf))))
                                           (dotimes (k fcount)
                                             (check-tuples (rest rem) (cons (cons fname k) acc)
                                                           (if (= k 0) nonzero (1+ nonzero))))))))
                            (check-tuples ctrl-fields nil 0)))))))
                ;; Now cover side-writes and canonical core0 on HOST!
                (let* ((host-tbl (if (keywordp host) (isel::isel-host host) host))
                       (tiles (funcall (isel::host-entry host-tbl :tiles)))
                       (operand (isel::host-entry host-tbl :operand))
                       (word-place (isel::host-entry host-tbl :word-place nil))
                       (sym-core0 (loop for (t0 . e0) in (gen-writes-concrete insn ctrl0)
                                        unless (member (sublis reg-vals t0) side-targets :test #'equal)
                                          collect (cons t0 e0)))
                       (side-plans nil)
                       (core-plans nil)
                       (rot-in-vars (loop for ri in rot-ins collect (cons (second ri) (gensym "RIN"))))
                       (rot-io-vars (loop for ro in rot-ios collect (cons (second ro) (cons (gensym "RIOIN") (gensym "RIOOUT"))))))
                  (unless (integerp word-place) (return-from gen-factor-rotated-table-insn nil))
                  ;; 1. Cover each side write across its control field
                  (isel::with-isel-host (host-tbl)
                    (dolist (st side-targets)
                      (let* ((sym-st (car (find-if (lambda (w) (equal (sublis reg-vals (car w)) st)) raw-all)))
                             (rf-tgt (second sym-st))
                             (dep-cf (second (assoc st side-dep-map :test #'equal)))
                             (sf (first dep-cf)) (scount (ash 1 (third dep-cf)))
                             (cases nil))
                        (dotimes (k scount)
                          (let* ((wk (gen-writes-concrete insn (cons (cons sf k) (remove sf ctrl0 :key #'car))))
                                 (expr (cdr (assoc sym-st wk :test #'equal)))
                                 (isel::*uwidth-leaf* (lambda (x) (when (and (consp x) (eq (car x) :rf)) (gen-rf-width isa (second x))))))
                            (multiple-value-bind (c p) (isel::cover expr :v128 nil (make-hash-table :test 'equal))
                              (unless c (return-from gen-factor-rotated-table-insn nil))
                              (when prove
                                (let* ((pe (isel::simp (isel::plan-expr p tiles operand)))
                                       (pr (isel::prove-same expr pe :reg-width 128 :isa isa)))
                                  (unless (eq (car pr) :proved)
                                    (return-from gen-factor-rotated-table-insn nil))))
                              (push (cons k p) cases))))
                        (push (list (list :slot (second rf-tgt) 128) sf (nreverse cases)) side-plans)))
                    ;; 2. Cover core0: extract top lane of rotated inputs via (:op :word), lift (aref SYM IDX) -> (:op (:table tid bits))
                    (let* ((memo (make-hash-table :test 'equal))
                           (table-plans nil)
                           (slot-widths nil)
                           (src-subs nil))
                      ;; Map each rotated input's top lane (lane-le lw R (1- period)) -> scalar shift of (:op :word)
                      (dolist (ri rot-ins)
                        (destructuring-bind (cf rf lw period) ri
                          (declare (ignore cf))
                          (let* ((vvar (cdr (assoc rf rot-in-vars :test #'equal)))
                                 (lane-expr `(lane-le ,lw ,rf ,(1- period)))
                                 (ash-expr `(ash ,rf ,(- lw 128)))
                                 (wrap-ash-expr `(wrap ,lw ,ash-expr))
                                 (bf-expr `(bit-field ,rf ,(- 128 lw) ,lw))
                                 (sym-src (intern (format nil "VSRC~D" (length src-subs)) :rec))
                                 (wshift (- 32 lw))
                                 (word-plan (list :op :word :i64 '(:v128) (list :leaf (list :vreg vvar))))
                                 (src-plan (if (= wshift 0) word-plan
                                               (let* ((src-expr (isel::simp `(wrap 32 (ash (:reg w0) ,(- wshift)))))
                                                      (isel::*uwidth-leaf* (lambda (x) (when (and (consp x) (eq (car x) :reg)) 32))))
                                                 (multiple-value-bind (c p) (isel::cover src-expr :i64 nil memo)
                                                   (unless c (return-from gen-factor-rotated-table-insn nil))
                                                   (when prove
                                                     (let* ((pe (isel::simp (isel::plan-expr p tiles operand)))
                                                            (pr (isel::prove-same src-expr pe :reg-width 32 :isa isa)))
                                                       (unless (eq (car pr) :proved)
                                                         (return-from gen-factor-rotated-table-insn nil))))
                                                   (subst word-plan '(:leaf (:reg w0)) p :test #'equal))))))
                            ;; Verify the composed (:op :word) + shift plan actually extracts the top LW-bit lane on HOST
                            (when prove
                              (let* ((pe (isel::simp (isel::plan-expr
                                                      (subst (list :leaf rf) (list :leaf (list :vreg vvar)) src-plan :test #'equal)
                                                      tiles operand)))
                                     (pr (isel::prove-same (isel::simp lane-expr) pe :reg-width 128 :isa isa)))
                                (unless (eq (car pr) :proved)
                                  (return-from gen-factor-rotated-table-insn nil))))
                            (dolist (le (list lane-expr wrap-ash-expr ash-expr bf-expr))
                              (push (list le sym-src src-plan lw) src-subs)))))
                      (labels ((prep-scalar (x)
                                 (cond ((atom x) x)
                                       ((assoc x src-subs :test #'equal)
                                        (list :reg (second (assoc x src-subs :test #'equal))))
                                       ((and (eq (car x) :rf) (null (cddr x)))
                                        (let ((w (gen-rf-width isa (second x))))
                                          (pushnew (cons (second x) w) slot-widths :key #'car)
                                          (list :slot (second x))))
                                       ((and (eq (car x) 'ash) (integerp (third x)) (> (third x) 0)
                                             (let ((isel::*uwidth-leaf* (lambda (z) (when (and (consp z) (eq (car z) :rf)) (gen-rf-width isa (second z))))))
                                               (<= (+ (or (isel::uwidth (second x)) 33) (third x)) 32)))
                                        `(wrap 32 (ash ,(prep-scalar (second x)) ,(third x))))
                                       (t (cons (prep-scalar (car x)) (prep-scalar (cdr x))))))
                               (lift-and-cover-tables (x)
                                 (cond ((atom x) x)
                                       ((and (eq (car x) 'aref) (= (length x) 3) (symbolp (second x)))
                                        (let* ((sym (second x))
                                               (bits (second (array-element-type (symbol-value sym))))
                                               (idx (isel::simp `(wrap 32 ,(lift-and-cover-tables (third x)))))
                                               (key (cons sym idx))
                                               (hit (assoc key table-plans :test #'equal)))
                                          (if hit (second hit)
                                              (let ((isel::*uwidth-leaf*
                                                      (lambda (z) (when (and (consp z) (member (car z) '(:slot :reg))) 32))))
                                                (multiple-value-bind (c p) (isel::cover idx :i64 nil memo)
                                                  (unless c (return-from gen-factor-rotated-table-insn nil))
                                                  (when prove
                                                    (let ((pr (isel::prove-same idx (isel::simp (isel::plan-expr p tiles operand))
                                                                                :reg-width 32 :slots slot-widths)))
                                                      (unless (eq (car pr) :proved)
                                                        (return-from gen-factor-rotated-table-insn nil))))
                                                  (let* ((tid (gen-register-table sym bits))
                                                         (tsym (intern (format nil "TBL~D" (length table-plans)) :rec))
                                                         (tplan (list :op (list :table tid bits) :i64 '(:i64) p))
                                                         (ref `(wrap ,bits (:reg ,tsym))))
                                                    (push (list key ref tsym tplan bits) table-plans)
                                                    ref))))))
                                       (t (cons (lift-and-cover-tables (car x)) (lift-and-cover-tables (cdr x))))))
                               (plug-plan (p)
                                 (let ((res p))
                                   (dolist (tp table-plans)
                                     (setq res (subst (fourth tp) (list :leaf (list :reg (third tp))) res :test #'equal)))
                                   (dolist (ss src-subs)
                                     (setq res (subst (third ss) (list :leaf (list :reg (second ss))) res :test #'equal)))
                                   res))
                               (cover-scalar-32 (expr)
                                 (let* ((prepped (isel::simp (prep-scalar expr)))
                                        (lifted (isel::simp `(wrap 32 ,(lift-and-cover-tables prepped))))
                                        (isel::*uwidth-leaf*
                                          (lambda (z) (when (and (consp z) (member (car z) '(:slot :reg))) 32))))
                                   (multiple-value-bind (c p) (isel::cover lifted :i64 nil memo)
                                     (unless c (return-from gen-factor-rotated-table-insn nil))
                                     (when prove
                                       (let ((pr (isel::prove-same lifted (isel::simp (isel::plan-expr p tiles operand))
                                                                   :reg-width 32 :slots slot-widths)))
                                         (unless (eq (car pr) :proved)
                                           (return-from gen-factor-rotated-table-insn nil))))
                                     (plug-plan p)))))
                        (dolist (w sym-core0)
                          (let* ((rf (second (car w)))
                                 (rw (gen-rf-width isa (second rf)))
                                 (rhs (cdr w))
                                 (io-entry (assoc rf rot-io-vars :test #'equal)))
                            (cond
                              ;; Conjugated 128-bit output: extract scalar lane-0 expression and SAT-prove RHS == lane-0 insert
                              (io-entry
                               (let* ((ro (find rf rot-ios :key #'second :test #'equal))
                                      (lw (third ro))
                                      (nlanes (floor 128 lw))
                                      (idx-mask (loop for j below nlanes sum (ash j (* lw (- nlanes 1 j)))))
                                      (vsplat-form (devreg-subform 'vsplat rhs))
                                      (scalar-expr (and vsplat-form (eql (second vsplat-form) lw) (third vsplat-form))))
                                 (unless scalar-expr (return-from gen-factor-rotated-table-insn nil))
                                 ;; SAT-prove that RHS actually equals the lane-0 insert of SCALAR-EXPR into RF
                                 (let ((rhs-template (isel::simp
                                                      `(vmap ,lw (lambda (n x old) (if (= n 0) x old))
                                                             ,idx-mask
                                                             (vsplat ,lw ,scalar-expr)
                                                             ,rf))))
                                   (unless (gen-prove-writes-equiv isa
                                                                   (list (cons (sublis reg-vals (car w)) (sublis reg-vals rhs)))
                                                                   (list (cons (sublis reg-vals (car w)) (sublis reg-vals rhs-template)))
                                                                   rf-conc-map)
                                     (return-from gen-factor-rotated-table-insn nil)))
                                 (let* ((sc-plan (cover-scalar-32 scalar-expr))
                                        ;; Insert low LW bits of scalar word 0 into lane 0 (top lane) of pre-rotated R
                                        (lo-lane (- (floor (+ word-place lw) lw) 1))
                                        (v-in (cadr io-entry)) (v-out (cddr io-entry))
                                        (ins-expr (isel::simp
                                                   `(vmap ,lw (lambda (n x old) (if (= n 0) x old))
                                                          ,idx-mask
                                                          (vsplat ,lw (lane-le ,lw (:rf ,(second rf) rres) ,lo-lane))
                                                          ,rf)))
                                        (isel::*uwidth-leaf* (lambda (z) (when (and (consp z) (eq (car z) :rf)) 128))))
                                   (multiple-value-bind (c ip) (isel::cover ins-expr :v128 nil memo)
                                     (unless c (return-from gen-factor-rotated-table-insn nil))
                                     (when prove
                                       (let* ((pe (isel::simp (isel::plan-expr ip tiles operand)))
                                              (pr (isel::prove-same ins-expr pe :reg-width 128 :isa isa)))
                                         (unless (eq (car pr) :proved)
                                           (return-from gen-factor-rotated-table-insn nil))))
                                     (let* ((ip1 (subst (list :leaf (list :vreg v-in)) (list :leaf rf) ip :test #'equal))
                                            (ip2 (subst (list :op :to-v128 :v128 '(:i64) sc-plan)
                                                        (list :leaf (list :rf (second rf) 'rres)) ip1 :test #'equal)))
                                       (push (cons (list :vout v-out) ip2) core-plans))))))
                              ;; Narrow scalar state slot write (e.g. rspdivout, rspdph)
                              ((and (null (cddr rf)) (<= rw 32))
                               (push (cons (list :slot (second rf) rw) (cover-scalar-32 rhs)) core-plans))
                              (t (return-from gen-factor-rotated-table-insn nil))))))
                      (let ((core-variant (list 1 nil (nreverse core-plans) nil)))
                        (when (variant-fits-p core-variant)
                          (list :insn insn :rot-ins rot-ins :rot-ios rot-ios
                                :rot-in-vars rot-in-vars :rot-io-vars rot-io-vars
                                :side-plans (nreverse side-plans)
                                :core-variant core-variant))))))))))))))

(defmacro define-rotated-table-emitters (prefix isa host &key plain-var (prove t))
  "discover, cover, SAT-prove and emit all constant-table lane-rotated instructions of ISA on HOST.
   Host backend contract required by emitted code:
     - isel host entry :WORD-PLACE (bit offset of a 32-bit scalar in a 128-bit vector reg; SAT-checked
       against top-lane extraction via (:op :word)) and :to-v128 / :word tiles;
     - plan op (:table tid bits) in GEN-VARIANT's backend emitter reading zero-extended BITS-bit
       big-endian elements from *REC-GEN-TABLES* (packed by REC-TABLE-BYTES / GEN-TABLE-POOL-LAYOUT);
     - (REC-VROTL-BYTES dst src bytes) rotating 128-bit vector reg SRC left by (mod BYTES 16) bytes into DST;
     - standard vector-rec hooks (REC-VSLOT-IN/OUT/COUNT/READ, REC-VSTATE-IN/OUT, REC-VTEMP/FREE, REC-VPIN/UNPIN)."
  (let* ((isel::*prove-isa* isa)
         (defs nil) (names nil))
    (dolist (insn (isa-insn-list isa))
      (let ((f (gen-factor-rotated-table-insn insn host :prove prove)))
        (when f
          (let* ((fn (intern (format nil "~A/~A" (symbol-name prefix) (symbol-name (insn-name insn))) :rec))
                 (rot-ins (getf f :rot-ins)) (rot-ios (getf f :rot-ios))
                 (rot-in-vars (getf f :rot-in-vars)) (rot-io-vars (getf f :rot-io-vars))
                 (side-plans (getf f :side-plans)) (core-v (getf f :core-variant)))
            (multiple-value-bind (c-emit c-count c-vars) (gen-variant (third core-v))
              (let ((side-emits nil) (side-counts nil) (side-vars nil))
                (dolist (sp side-plans)
                  (destructuring-bind (tgt sf cases) sp
                    (let ((ec nil) (cc nil))
                      (dolist (kc cases)
                        (multiple-value-bind (em ct vs) (gen-variant (list (cons tgt (cdr kc))))
                          (setq side-vars (append side-vars vs))
                          (push `(,(car kc) ,@em) ec)
                          (push `(,(car kc) ,@ct) cc)))
                      (push `(case ,sf ,@(nreverse ec)) side-emits)
                      (push `(case ,sf ,@(nreverse cc)) side-counts))))
                (let* ((all-vars (append c-vars side-vars
                                         (loop for (nil . v) in rot-in-vars collect (cons v 'u8))
                                         (loop for (nil . (vi . vo)) in rot-io-vars append (list (cons vi 'u8) (cons vo 'u8)))))
                       (pre-in (loop for (cf rf lw period) in rot-ins
                                     for v = (cdr (assoc rf rot-in-vars :test #'equal))
                                     for step = (floor lw 8)
                                     collect `(let ((r (,(if (gen-vec-file-p (second rf)) 'rec-vslot-in 'rec-vstate-in)
                                                        (rec-file-off ,(second rf) ,(third rf))))
                                                    (sh (logand ,cf ,(1- period))))
                                                (declare (type u8 r) (type u32 sh))
                                                (if (/= sh 0)
                                                    (progn (setq ,v (rec-vtemp)) (rec-vrotl-bytes ,v r (* ,step sh)) (rec-vtemp-free r 255))
                                                    (setq ,v r))
                                                (rec-vpin ,v))))
                       (pre-io (loop for (cf rf lw period) in rot-ios
                                     for vi = (cadr (assoc rf rot-io-vars :test #'equal))
                                     for step = (floor lw 8)
                                     collect `(let ((r (,(if (gen-vec-file-p (second rf)) 'rec-vslot-in 'rec-vstate-in)
                                                        (rec-file-off ,(second rf) ,(third rf))))
                                                    (sh (logand ,cf ,(1- period))))
                                                (declare (type u8 r) (type u32 sh))
                                                (if (/= sh 0)
                                                    (progn (setq ,vi (rec-vtemp)) (rec-vrotl-bytes ,vi r (* ,step sh)) (rec-vtemp-free r 255))
                                                    (setq ,vi r))
                                                (rec-vpin ,vi))))
                       (post-io (loop for (cf rf lw period) in rot-ios
                                      for vi = (cadr (assoc rf rot-io-vars :test #'equal))
                                      for vo = (cddr (assoc rf rot-io-vars :test #'equal))
                                      for step = (floor lw 8)
                                      collect `(let ((sh (logand ,cf ,(1- period))))
                                                 (declare (type u32 sh))
                                                 (rec-vunpin ,vi)
                                                 (rec-vtemp-free ,vi ,vo)
                                                 (when (/= sh 0) (rec-vrotl-bytes ,vo ,vo (- 16 (* ,step sh))))
                                                 (,(if (gen-vec-file-p (second rf)) 'rec-vslot-out 'rec-vstate-out)
                                                  (rec-file-off ,(second rf) ,(third rf)) ,vo)
                                                 (rec-vtemp-free ,vo 255))))
                       (post-in (loop for (nil . v) in rot-in-vars
                                      collect `(progn (rec-vunpin ,v) (rec-vtemp-free ,v 255))))
                       (cnt-rot (append
                                 (loop for (nil rf) in rot-ins
                                       when (gen-vec-file-p (second rf))
                                         append `((rec-vslot-count (rec-file-off ,(second rf) ,(third rf)))
                                                  (rec-vslot-read (rec-file-off ,(second rf) ,(third rf)))))
                                 (loop for (nil rf) in rot-ios
                                       when (gen-vec-file-p (second rf))
                                         append `((rec-vslot-count (rec-file-off ,(second rf) ,(third rf)))
                                                  (rec-vslot-read (rec-file-off ,(second rf) ,(third rf))))))))
                  (push (insn-name insn) names)
                  (push `(defun ,fn (insn emit)
                           (declare (type ,*rec-gen-word-type* insn))
                           (let ,(loop for (field pos width) in (insn-fields insn) collect `(,field (ldb (byte ,width ,pos) insn)))
                             (declare (ignorable ,@(mapcar #'first (insn-fields insn))))
                             (if emit
                                 (let ,(mapcar (lambda (v) `(,(car v) 0)) all-vars)
                                   (declare ,@(mapcar (lambda (v) `(type ,(cdr v) ,(car v))) all-vars)
                                            (ignorable ,@(mapcar #'car all-vars)))
                                   (rec-begin-insn)
                                   (rec-vec-begin)
                                   ,@(nreverse side-emits)
                                   ,@pre-in
                                   ,@pre-io
                                   ,@c-emit
                                   ,@post-io
                                   ,@post-in)
                                 (progn
                                   ,@(nreverse side-counts)
                                   ,@c-count
                                   (rec-need-vtemps ,(+ (length rot-ins) (length rot-ios) 4))
                                   ,@cnt-rot))
                             t))
                        defs))))))))
    `(progn
       ,@(when plain-var
           `((eval-when (:compile-toplevel :load-toplevel :execute)
               (dolist (nm ',(nreverse names)) (pushnew nm ,plain-var)))))
       ,@(nreverse defs))))
