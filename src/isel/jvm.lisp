;;;; jvm.lisp - the JVM as an isel host: stack tiles from the DEFJVM semantics, the stack slots named.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host layer of src/isa/jvm (docs/isa.md, "As a host"). The JVM is
;;;; a stack machine: an instruction has no register fields. Its writes,
;;;; read through symexec as any DEFINSN host's (guest.lisp: GUEST-WRITES),
;;;; are a move of sp and slots at offsets from sp or lp:
;;;;
;;;;   iadd   sp <- sp - 1, slot[sp - 2] <- slot[sp - 2] + slot[sp - 1]
;;;;   iload  sp <- sp + 1, slot[sp] <- slot[lp + index]
;;;;   istore sp <- sp - 1, slot[lp + index] <- slot[sp - 1]
;;;;
;;;; In verified code sp is the same at each pc whatever the path
;;;; ([JVMS21] 4.10.1), so the slots at offsets from sp are fixed places,
;;;; and the slot file is the GPR file (state.lisp, :role :gpr; the
;;;; maintainer chose this). JVM-STACK-NORMAL names them: the operand k
;;;; below the top before the instruction (slot[sp - k]) is the register
;;;; Sk, the one the instruction pushes at sp + k is Pk, a local at lp + n
;;;; Ln, a local at lp + FIELD the register FIELD (the field names the
;;;; register, as a register field does). sp's move is kept apart (its
;;;; delta), as the condition codes are on the PDP-11 (p11.lisp).
;;;;
;;;; A tile is then an instruction that writes one slot and moves sp, or
;;;; stores to memory and moves sp: its result is the new top of the stack
;;;; (an operation: the tile's operands are the slots it pops, deepest
;;;; first, and it pushes the result), or a local (a move: istore, iinc).
;;;; What is new to the matcher, and not written here: emitting a plan for
;;;; a stack host (its operands pushed in order, its leaves loaded, its
;;;; result stored), and verifying one (VERIFY-PLANS runs a plan on a
;;;; register host). docs/isel.md and the README's questions name the
;;;; choices. The pair jvm -> jvm (jvmjvm.lisp) prints the coverings
;;;; unverified.
;;;;
;;;; Not tiles: the two-slot results (long, double: two slot writes),
;;;; control flow (a write of npc), the object model's instructions that
;;;; read the constant pool's records (getfield ...: they read cp), the
;;;; stack's own shuffles (dup, swap: more than one write).
;;;;
;;;; Prices: src/isa/jvm/cost.lisp (core's generic CPU model by what each
;;;; body does; unverified for any JVM: the specification gives no
;;;; timing), not yet bound: every tile costs 1, 2 for one that can trap.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(jvm-stack-normal jvm-insn-result jvm-guest-result jvm-gpr-width jvm-tiles jvm-tile-of jvm-host jvm-moves jvm-why-not))

  (defun jvm-sym (name) (intern name :isa.jvm))

  (defun jvm-gpr-width (isa)
    "the slot width of JVM model ISA from its DEFREGS (:role :gpr)"
    (or (host-gpr-width isa) 32))

  (defun jvm-rf-p (x name)
    (and (consp x) (eq (car x) :rf) (string= (symbol-name (second x)) name)))

  (defun jvm-slot-place (idx)
    "the register a slot index (wrap 16 (+ (:rf R) k)) names: Sk, Pk, Ln or a
     field; nil for another index"
    (let ((y (if (and (consp idx) (eq (car idx) 'wrap) (eql (second idx) 16)) (third idx) idx)))
      (when (and (consp y) (eq (car y) '+) (= (length y) 3))
        (let ((base (second y)) (k (third y)))
          (when (and (consp base) (eq (car base) 'wrap) (eql (second base) 16))
            (return-from jvm-slot-place nil))
          (cond ((and (jvm-rf-p base "SP") (integerp k))
                 (if (< k 0) (jvm-sym (format nil "S~D" (- k))) (jvm-sym (format nil "P~D" k))))
                ((and (jvm-rf-p base "LP") (integerp k)) (jvm-sym (format nil "L~D" k)))
                ((and (jvm-rf-p base "LP") (symbolp k)) k)
                (t nil))))))

  (defun jvm-stack-normal (x)
    "X with every slot read or written at a fixed offset from sp or lp
     written (:reg NAME) (JVM-SLOT-PLACE)"
    (cond ((atom x) x)
          ((eq (car x) 'quote) x)
          ((and (eq (car x) :reg) (jvm-slot-place (second x))) (list :reg (jvm-slot-place (second x))))
          (t (cons (car x) (mapcar #'jvm-stack-normal (cdr x))))))

  (defun jvm-sp-delta (w)
    "the move of sp among the writes W ((place . value) ...): its delta, 0
     when sp is not written, nil when it is not a constant move"
    (let ((s (find-if (lambda (x) (and (consp (car x)) (eq (caar x) :place) (jvm-rf-p (second (car x)) "SP"))) w)))
      (cond ((null s) 0)
            ((let ((v (cdr s)))
               (and (consp v) (eq (car v) 'wrap) (eql (second v) 16) (consp (third v)) (eq (car (third v)) '+)
                    (jvm-rf-p (second (third v)) "SP") (integerp (third (third v)))
                    (third (third v)))))
            (t nil))))

  (defun jvm-why-not (insn)
    "-> nil when INSN gives a tile or a move (JVM-INSN-RESULT), else why not: :sp
     (sp moves by an amount not constant), :writes (more than one place: a
     two-slot result, a shuffle), :control (npc or pc), :state (it reads cp,
     a link or other state), :unknown (symexec cannot see it)"
    (multiple-value-bind (w traps) (guest-writes insn (guest-assumptions insn) :traps t)
      (let* ((d (jvm-sp-delta w))
             (rest (remove-if (lambda (x) (and (consp (car x)) (eq (caar x) :place) (jvm-rf-p (second (car x)) "SP")))
                              w))
             (key (car (first rest))) (e (cdr (first rest))))
        (cond ((some (lambda (x) (or (eq (cdr x) :unknown) (and (consp (car x)) (eq (caar x) :effect)
                                                              (not (eq (second (car x)) 'mem-write)))))
                     rest)
               (if (some (lambda (x) (and (consp (car x)) (eq (caar x) :effect) (not (eq (second (car x)) 'mem-write))))
                         rest)
                   :control :unknown))
              ((some (lambda (x) (and (consp (car x)) (eq (caar x) :place) (not (jvm-rf-p (second (car x)) "SP")))) rest)
               :control)
              ((null d) :sp)
              ((/= (length rest) 1) :writes)
              ((member :unknown traps) :unknown)
              ((or (reads-other-state-p (jvm-stack-normal e)) (some #'reads-other-state-p (mapcar #'jvm-stack-normal traps))
                   (and (eq (car key) :reg) (not (jvm-slot-place (second key)))))
               :state)
              ((not (or (eq (car key) :reg) (and (eq (car key) :effect) (eq (second key) 'mem-write) (consp e))))
               :writes)
              (t nil)))))

  (defun jvm-insn-result (insn)
    "-> the key of INSN's one write besides sp ((:reg NAME), JVM-SLOT-PLACE's,
     or (:effect mem-write)), its value and trap conditions with the slots
     named (JVM-STACK-NORMAL), and sp's delta; nil when JVM-WHY-NOT says why
     not"
    (unless (jvm-why-not insn)
      (multiple-value-bind (w traps) (guest-writes insn (guest-assumptions insn) :traps t)
        (let* ((rest (remove-if (lambda (x) (and (consp (car x)) (eq (caar x) :place)
                                                 (jvm-rf-p (second (car x)) "SP")))
                                w))
               (key (car (first rest))))
          (values (if (eq (car key) :reg) (list :reg (jvm-slot-place (second key))) key)
                  (jvm-stack-normal (cdr (first rest)))
                  (mapcar #'jvm-stack-normal traps)
                  (jvm-sp-delta w))))))

  (defun jvm-top-p (key delta)
    "does the write KEY, with sp moved by DELTA, leave its value as the new
     top of the stack (slot[sp + delta - 1])?"
    (and (eq (car key) :reg)
         (eq (second key)
             (let ((k (+ delta -1)))
               (if (< k 0) (jvm-sym (format nil "S~D" (- k))) (jvm-sym (format nil "P~D" k)))))))

  (defun jvm-operands (x)
    "the stack operands (:reg Sk) X reads, deepest first, then the others"
    (let ((regs nil))
      (labels ((walk (y) (cond ((atom y) nil)
                               ((eq (car y) 'quote) nil)
                               ((eq (car y) :reg) (pushnew (second y) regs))
                               (t (walk (car y)) (walk (cdr y))))))
        (walk x))
      (flet ((depth (r) (let ((n (symbol-name r)))
                          (if (and (> (length n) 1) (char= (char n 0) #\S)
                                   (every #'digit-char-p (subseq n 1)))
                              (parse-integer n :start 1)
                              -1))))
        (sort regs #'> :key #'depth))))

  (defun jvm-tile (insn)
    "the tile of INSN: an operation whose result is the new top, or a store;
     nil for others (JVM-MOVES has the writes of a local)"
    (multiple-value-bind (key e traps delta) (jvm-insn-result insn)
      (when (and key (or (eq (car key) :effect) (jvm-top-p key delta)))
        (let* ((store (eq (car key) :effect))
               (w (jvm-gpr-width (insn-isa insn)))
               (*uwidth-leaf* (lambda (x) (cond ((and (consp x) (eq (car x) :reg)) w)
                                                ((symbolp x) (third (find x (insn-fields insn) :key #'first)))
                                                (t nil))))
               (raw-expr (if store
                             (list (first e) (second e) (third e) `(wrap ,(second e) ,(fourth e)))
                             `(wrap ,w ,e)))
               (body (if store
                         (list (first e) (second e) (simp (third e)) (simp `(wrap ,(second e) ,(fourth e))))
                         (simp `(wrap ,w ,e))))
               (tr (mapcar (lambda (x) (simp `(b2i ,x))) traps))
               (regs (jvm-operands (list body tr)))
               (imms (loop for f in (insn-fields insn)
                           when (and (not (member (first f) regs))
                                     (or (tree-has (first f) body) (tree-has (first f) tr)))
                             collect f))
               (reg-fields (loop for r in regs
                                 when (find r (insn-fields insn) :key #'first) collect r))
               (vars (mapcar (lambda (r) (cons (list :reg r) r)) regs)))
          (list :op (insn-name insn)
                :insn (insn-name insn)
                :rkind (if store :effect :i64)
                :params (append regs (mapcar #'first imms))
                :fields (append reg-fields (mapcar #'first imms))
                :okinds (append (mapcar (lambda (r) (declare (ignore r)) :i64) regs)
                                (mapcar (lambda (f) (list :field (third f))) imms))
                :body (sublis vars body :test #'equal)
                :raw (let-inline (sublis vars raw-expr :test #'equal))
                :traps (sublis vars tr :test #'equal)
                :pops (count-if (lambda (r) (char= (char (symbol-name r) 0) #\S)) regs)
                :delta delta)))))

  (defvar *jvm-tiles* (make-hash-table :test 'eq) "a model's ISA -> its tiles")
  (defvar *jvm-tile-index* (make-hash-table :test 'eq) "a model's ISA -> hash table of :op -> tile")

  (defun jvm-tiles (isa)
    "the stack tiles of JVM model ISA"
    (or (gethash isa *jvm-tiles*)
        (let ((ts (remove nil (mapcar #'jvm-tile (isa-insn-list isa))))
              (idx (make-hash-table :test 'eq)))
          (dolist (tl ts) (setf (gethash (getf tl :op) idx) tl))
          (setf (gethash isa *jvm-tile-index*) idx
                (gethash isa *jvm-tiles*) ts))))

  (defun jvm-tile-of (isa op)
    "the stack tile OP of JVM model ISA in O(1), or nil"
    (jvm-tiles isa)
    (gethash op (gethash isa *jvm-tile-index*)))

  (defun jvm-moves (isa)
    "the instructions of ISA whose one write is a local (istore, iinc): (name local value)"
    (loop for i in (isa-insn-list isa)
          for (key e) = (multiple-value-list (jvm-insn-result i))
          when (and key (eq (car key) :reg) (not (jvm-tile i)))
            collect (list (insn-name i) (second key) e)))

  (defun jvm-host (isa)
    "the host table (tile.lisp) of JVM model ISA: its stack tiles, width facts
     from DEFREGS (HOST-GPR-WIDTH), every tile 1 (2 for one that can trap)"
    (let ((w (jvm-gpr-width isa)))
      (list :tiles (lambda () (jvm-tiles isa))
            :leaf-p #'insn-leaf-p
            :cost (lambda (op kind)
                    (declare (ignore kind))
                    (let ((tl (jvm-tile-of isa op)))
                      (if (and tl (getf tl :traps)) 2 1)))
            :bind-target (width-bind-target w)
            :operand (lambda (kind x)
                       (cond ((eq kind :i64) `(wrap ,w ,x))
                             ((and (consp kind) (eq (car kind) :field)) `(wrap ,(second kind) ,x))
                             (t x))))))

  (defun jvm-guest-result (insn)
    "-> the slot or local INSN writes (nil for a store), its value and trap
     conditions with the slots named, in the JVM host's terms; nil when it has
     no such result"
    (multiple-value-bind (key e traps) (jvm-insn-result insn)
      (when key
        (let* ((w (jvm-gpr-width (insn-isa insn)))
               (*uwidth-leaf* (lambda (x) (cond ((and (consp x) (eq (car x) :reg)) w)
                                                ((symbolp x) (third (find x (insn-fields insn) :key #'first)))
                                                (t nil)))))
          (values (if (eq (car key) :reg) (second key) nil)
                  (if (eq (car key) :reg)
                      (simp `(wrap ,w ,e))
                      (list (first e) (second e) (simp (third e)) (simp `(wrap ,(second e) ,(fourth e)))))
                  (mapcar (lambda (tr) (simp `(b2i ,tr))) traps)))))))
