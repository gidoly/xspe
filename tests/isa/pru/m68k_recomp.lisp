;;;; m68k_recomp.lisp - Automatic m68k -> TI PRU instruction selection, SAT proof, and execution parity.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates TI PRU in its host role (src/isel/pru.lisp):
;;;;   1. Auto-extracts PRU host tiles directly from DEFPRU semantics (zero hand-written rules).
;;;;   2. Extracts Motorola 68000 (isa.m68k::m68000) 32-bit longword semantics via GUEST-WRITES,
;;;;      tiles automatically onto PRU host tiles via COVER / EG-TILE, and SAT-proves each
;;;;      plan equivalent via PROVE-SAME.
;;;;   3. Lowers each plan into 32-bit LE PRU machine code via PRU-ASSEMBLE, executes via
;;;;      PRU-RUN, and verifies 100% execution parity against M68000-EXECUTE
;;;;      (including a composed multi-instruction m68k 32-bit kernel).

(in-package :isel)

(defun m68k-long-expr (name &optional substs)
  "Extract the 32-bit result expression of m68000 instruction NAME on D0 (mapped to (:reg x))."
  (let* ((insn (find-insn 'isa.m68k::m68000 name))
         (assume (sublis substs (guest-assumptions insn)))
         (ws (guest-writes insn assume))
         (dest (find-if (lambda (w) (and (consp (car w)) (eq (caar w) :reg))) ws))
         (raw (sublis substs (cdr dest)))
         (proj (subst '(:reg x) '(wrap 32 (:reg isa.m68k::er))
                      (subst '(:reg x) '(:reg isa.m68k::er)
                             (subst '(:reg x) '(:reg isa.m68k::dx)
                                    raw :test #'equal)
                             :test #'equal)
                      :test #'equal)))
    (simp `(wrap 32 ,proj))))

(defun pru-fold-const-expr (expr)
  "Fold constant (wrap 32 (sext k n)) forms and lower 32-bit negative u16-complement constants for LDI."
  (if (and (consp expr) (eq (car expr) 'wrap) (= (second expr) 32)
           (consp (third expr)) (eq (car (third expr)) 'sext)
           (integerp (second (third expr))) (integerp (third (third expr))))
      (let* ((k (second (third expr)))
             (n (logand (third (third expr)) (1- (ash 1 k))))
             (v (if (/= (logand n (ash 1 (1- k))) 0) (- n (ash 1 k)) n))
             (u (logand v #xFFFFFFFF)))
        (if (<= #xFFFF0000 u #xFFFFFFFF)
            `(wrap 32 (lognot ,(logxor u #xFFFFFFFF)))
            u))
      expr))

(defun pru-compile-expr (expr)
  "Automatically cover 32-bit EXPR using TI PRU host tiles (cheapest of COVER and EG-TILE)."
  (let ((leaves (list (cons '(:reg x) :i64)))
        (norm (pru-fold-const-expr expr)))
    (with-isel-host ((pru-host))
      (multiple-value-bind (tc tp) (cover norm :i64 leaves (make-hash-table :test 'equal))
        (multiple-value-bind (ec ep) (let ((*field-widths* nil))
                                       (eg-tile (static-split norm) :i64))
          (if (and ec (or (null tc) (< ec tc)))
              (values ec ep)
              (values tc tp)))))))

(defun pru-plan-expr (plan)
  "Evaluate the symbolic 32-bit expression produced by PRU tile PLAN."
  (if (eq (car plan) :leaf)
      (second plan)
      (let* ((op (second plan))
             (tile (find op (pru-tiles) :key (lambda (tl) (getf tl :op))))
             (params (getf tile :params))
             (args (mapcar #'pru-plan-expr (nthcdr 4 plan)))
             (body (getf tile :body)))
        (simp (sublis (mapcar #'cons params args) body)))))

(defun pru-lower-plan (plan dest-reg next-temp)
  "Lower PRU tile PLAN into PRU assembly forms writing result into DEST-REG.
   Input (:reg x) lives in r1. Returns (values asm-forms next-temp)."
  (if (eq (car plan) :leaf)
      (let ((v (second plan)))
        (cond ((equal v '(:reg x))
               (if (= dest-reg 1)
                   (values nil next-temp)
                   (values `((isa.pru::or_r ,dest-reg 1 1)) next-temp)))
              (t (error "unexpected leaf in pru-lower-plan: ~S" v))))
      (let* ((op (second plan))
             (insn (find-insn 'isa.pru::pru op))
             (tile (find op (pru-tiles) :key (lambda (tl) (getf tl :op))))
             (params (getf tile :params))
             (okinds (getf tile :okinds))
             (subplans (nthcdr 4 plan))
             (dest-field (second (pru-insn-result insn)))
             (asm-fields (remove-if-not #'symbolp (insn-asm insn)))
             (code nil)
             (fvals (list (cons dest-field dest-reg)))
             (tmp next-temp))
        (loop for p in params for k in okinds for sp in subplans do
          (if (eq k :i64)
              (let ((reg (if (eq p dest-field)
                             dest-reg
                             (if (and (eq (car sp) :leaf) (equal (second sp) '(:reg x)))
                                 1
                                 (prog1 tmp (incf tmp))))))
                (multiple-value-bind (sc nt) (pru-lower-plan sp reg tmp)
                  (setq code (append code sc)
                        tmp nt))
                (push (cons p reg) fvals))
              (push (cons p (second sp)) fvals)))
        (let ((args (mapcar (lambda (f)
                              (let ((pair (assoc f fvals)))
                                (unless pair
                                  (error "pru-lower-plan ~S: missing field ~S in ~S" op f fvals))
                                (cdr pair)))
                            asm-fields)))
          (values (append code (list (cons op args))) tmp)))))

(defun run-m68k-long (word d0-val)
  "Run one 16-bit m68000 instruction WORD on D0=D0-VAL -> 32-bit D0."
  (let ((cpu (isa.m68k::make-m68k)))
    (setf (aref (isa.m68k::m68k-d cpu) 0) d0-val)
    (isa.m68k::m68000-execute cpu (ash word 16))
    (logand (aref (isa.m68k::m68k-d cpu) 0) #xFFFFFFFF)))

(defun run-pru-code (forms r1-init)
  "Assemble and execute PRU instruction list FORMS with r1=R1-INIT -> final r2."
  (let* ((org #x1000)
         (cpu (isa.pru:make-pru))
         (bytes (isa.pru:pru-assemble forms org)))
    (isa.pru:pru-start cpu org)
    (loop for b in bytes for a from org do (core:mem-write 8 a b :little))
    (setf (aref (isa.pru:pru-r cpu) 1) (logand r1-init #xFFFFFFFF))
    (isa.pru:pru-run cpu (length forms))
    (aref (isa.pru:pru-r cpu) 2)))

(let ((*print-pretty* nil)
      (samples '(0 1 #x00000042 #x00007FFF #x00008000 #x12345678 #x7FFFFFFF #x80000000 #xA55A5AA5 #xFFFFFFFF)))
  ;; 1. Auto-extracted PRU host tiles
  (let ((tiles (pru-tiles)))
    (format t "pru host tiles (~D):~{ ~(~A~)~}~%"
            (length tiles) (mapcar (lambda (tl) (getf tl :op)) tiles))
    (unless (>= (length tiles) 20)
      (error "expected at least 20 auto-extracted PRU host tiles, got ~D" (length tiles))))

  ;; 2. Auto-recompile concrete m68k 32-bit instructions -> PRU + SAT proof + execution parity
  (let ((cases
          (list
           (list "clrl d0"      'isa.m68k::clrl.ea    nil                         #x4280)
           (list "notl d0"      'isa.m68k::notl.ea    nil                         #x4680)
           (list "negl d0"      'isa.m68k::negl.ea    nil                         #x4480)
           (list "addql #5,d0"  'isa.m68k::addql.i.ea '((isa.m68k::q . 5))        #x5A80)
           (list "addql #8,d0"  'isa.m68k::addql.i.ea '((isa.m68k::q . 0))        #x5080)
           (list "subql #3,d0"  'isa.m68k::subql.i.ea '((isa.m68k::q . 3))        #x5780)
           (list "moveq #x5A,d0" 'isa.m68k::moveq.i.d '((isa.m68k::my . #x5A))    #x705A)
           (list "moveq #-7,d0" 'isa.m68k::moveq.i.d  '((isa.m68k::my . #xF9))    #x70F9)))
        (proved 0) (ok 0) (tot 0))
    (dolist (c cases)
      (destructuring-bind (label name substs m68k-word) c
        (let ((expr (m68k-long-expr name substs)))
          (multiple-value-bind (cost plan) (pru-compile-expr expr)
            (unless plan
              (error "failed to cover m68k ~A: expr=~S" label expr))
            (let* ((host-expr (pru-plan-expr plan))
                   (pr (car (prove-same expr host-expr :reg-width 32 :isa 'isa.pru::pru)))
                   (forms (pru-lower-plan plan 2 3)))
              (unless (eq pr :proved)
                (error "SAT proof failed for ~A: ~S vs ~S -> ~S" label expr host-expr pr))
              (incf proved)
              (let ((c-ok 0))
                (dolist (x samples)
                  (incf tot)
                  (let ((gm (run-m68k-long m68k-word x))
                        (hm (run-pru-code forms x)))
                    (if (= gm hm)
                        (progn (incf ok) (incf c-ok))
                        (error "mismatch on ~A (in=#x~8,'0X): m68k=#x~8,'0X pru=#x~8,'0X forms=~S"
                               label x gm hm forms))))
                (format t "  ~14A [cost=~D] -> ~{~S~^ ~} | sat=~(~A~) | parity=~D/~D~%"
                        label cost forms pr c-ok (length samples))))))))
    (format t "m68k -> pru single-insn: ~D/~D SAT-proved, ~D/~D runs match~%"
            proved (length cases) ok tot))

  ;; 3. Composed multi-instruction m68k 32-bit kernel: addql #5,d0 -> notl d0 -> subql #3,d0 -> negl d0
  (let* ((k-spec '((isa.m68k::addql.i.ea ((isa.m68k::q . 5)) #x5A80)
                   (isa.m68k::notl.ea    nil                 #x4680)
                   (isa.m68k::subql.i.ea ((isa.m68k::q . 3)) #x5780)
                   (isa.m68k::negl.ea    nil                 #x4480)))
         (guest-expr '(:reg x)))
    (dolist (step k-spec)
      (let ((e (m68k-long-expr (first step) (second step))))
        (setq guest-expr (simp (subst guest-expr '(:reg x) e :test #'equal)))))
    (multiple-value-bind (cost plan) (pru-compile-expr guest-expr)
      (unless plan
        (error "failed to cover composed m68k kernel: ~S" guest-expr))
      (let* ((host-expr (pru-plan-expr plan))
             (pr (car (prove-same guest-expr host-expr :reg-width 32 :isa 'isa.pru::pru)))
             (forms (pru-lower-plan plan 2 3))
             (k-ok 0))
        (unless (eq pr :proved)
          (error "SAT proof failed for composed kernel: ~S vs ~S -> ~S" guest-expr host-expr pr))
        (dolist (x samples)
          (let ((gm x) (hm (run-pru-code forms x)))
            (dolist (step k-spec)
              (setq gm (run-m68k-long (third step) gm)))
            (if (= gm hm)
                (incf k-ok)
                (error "kernel mismatch on #x~8,'0X: m68k=#x~8,'0X pru=#x~8,'0X" x gm hm))))
        (format t "m68k -> pru composed kernel [cost=~D] -> ~{~S~^ ~} | sat=~(~A~) | parity=~D/~D~%"
                cost forms pr k-ok (length samples))))))
