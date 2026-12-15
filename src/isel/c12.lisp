;;;; c12.lisp - CDC's 12-bit line (the 160s, the PPs) as an isel host: its tiles, from the DEFC12 semantics, for any guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host layer of src/isa/cdc12 (docs/isa.md, "As a host"; its pair
;;;; name is c12, XSPE_PAIR_NAME_cdc12), as the 6502's (m65.lisp): the
;;;; accumulator A is a fixed register, the instruction's register file
;;;; of one (+RA+), and has no register field. An instruction is a tile when
;;;; what it writes, besides the step's bookkeeping, is one place: A (kind
;;;; :a) or one word of memory (:effect). Its operands are A when it reads A
;;;; and its fields (d, m, x: (:field w)). An instruction that reads P (the
;;;; relative modes, the jumps), a channel or the central memory (calls to
;;;; io.lisp's functions, effects), or loops (the block transfers) is no
;;;; tile: symexec gives it no value. The word in memory is the model's
;;;; (16-bit cells of the state's own space, src/isa/cdc12/state.lisp).
;;;;
;;;; Every model can be a host (C12-HOST of its ISA); a tile costs its time
;;;; on that model (cost.lisp: storage cycles on the 160s, minor cycles on
;;;; the PPs). No hand-written selector: the tiles are the instructions.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(c12-insn-result c12-tiles c12-host c12-memory-model c12-target))

  (defun c12-model-of (isa)
    "the model keyword of CDC 12-bit ISA (PP6000 -> :pp6000)"
    (intern (symbol-name isa) :keyword))

  (defun c12-a-p (key)
    "is KEY (a write's place) the accumulator, (:reg +RA+) or (:rf gpr 0)?"
    (and (consp key) (eq (car key) :reg) (eql (second key) 'isa.cdc12:+ra+)))

  (defun c12-bookkeeping-p (w)
    "is W the step's bookkeeping, not a result: the wait flag"
    (let ((key (car w)))
      (and (eq (car key) :place) (consp (second key))
           (member (car (second key)) '(isa.cdc12:cdc12-wait)))))

  (defun c12-insn-result (insn)
    "-> the place INSN writes ((:reg +RA+) or (:effect mem-write)) and its
     value; nil when it is no tile (two places, a read of other state, an
     unknown value)"
    (let ((w (guest-writes insn (guest-assumptions insn))))
      ;; a body symexec cannot follow (a loop, a call) gives :UNSUPPORTED
      (let ((w (and (listp w) (every #'consp w) (every (lambda (x) (consp (car x))) w)
                    (remove-if #'c12-bookkeeping-p w))))
        (when (= (length w) 1)
          (let ((key (car (first w))) (e (cdr (first w))))
            (when (and (not (eq e :unknown)) (consp key) (not (reads-other-state-p e))
                       (or (c12-a-p key)
                           (and (eq (car key) :effect) (member (second key) '(mem-write smem-write)) (consp e))))
              (values key e)))))))

  (defun c12-tile (insn width)
    "the tile of CDC 12-bit instruction INSN (its A of WIDTH bits), or nil"
    (multiple-value-bind (key e) (c12-insn-result insn)
      (when key
        (let* ((store (eq (car key) :effect))
               (body (simp (c12-memory-model e (insn-isa insn))))
               (reads-a (tree-has '(:reg isa.cdc12:+ra+) body))
               (imms (loop for f in (insn-fields insn) when (tree-has (first f) body) collect f)))
          (declare (ignorable width))
          (list :op (insn-name insn)
                :rkind (if store :effect :a)
                :params (append (and reads-a '(a)) (mapcar #'first imms))
                :okinds (append (and reads-a '(:a)) (mapcar (lambda (f) (list :field (third f))) imms))
                :body (if reads-a (subst 'a '(:reg isa.cdc12:+ra+) body :test #'equal) body)
                :clobbers nil
                :traps nil)))))

;; The memory of the guest and of the host is the same per-state space
  ;; (src/isa/cdc12/state.lisp's DEFMEM :space 16): both sides' accesses go
  ;; through HOST-MEMORY-MODEL to (c12-smem w a bits) and (c12-sstore w a v
  ;; bits), which VERIFY-PLANS's sampled state answers. Lowered to C a
  ;; tile is the instruction itself, not these functions.
  (defparameter *c12-memory* '(:order :le :space-read c12-smem :space-write c12-sstore))

  (defun c12-smem (w a space)
    "the W-bit little-endian value at A of the sampled state's memory (verification)"
    (if *verify-space-read* (funcall *verify-space-read* w a space) (error "c12-smem: no sampled state")))

  (defun c12-sstore (w a v space)
    "store V's low W bits little-endian at A of the sampled state's memory (verification)"
    (if *verify-space-write* (funcall *verify-space-write* w a v space) (error "c12-sstore: no sampled state")))

  (defun c12-memory-model (x isa)
    "X, an expression of CDC 12-bit model ISA, with its accesses in the c12 memory forms"
    (host-memory-model x (list :memory *c12-memory*) isa))

  (defvar *c12-tiles* (make-hash-table :test 'eq) "a model's ISA -> its tiles")

  (defun c12-gpr-width (isa)
    "accumulator width of CDC 12-bit model ISA, derived from DEFREGS (HOST-GPR-WIDTH)"
    (or (host-gpr-width isa)
        (isa.cdc12:cdc12-model-prop (c12-model-of isa) :awidth)))

  (defun c12-bind-target (w)
    "bind target for CDC 12-bit accumulator operands of width W"
    (lambda (tile var kind sub)
      (if (eq kind :a)
          (funcall (width-bind-target w) tile var :i64 sub)
          sub)))

  (defun c12-tiles (isa)
    "the tiles of CDC 12-bit model ISA"
    (or (gethash isa *c12-tiles*)
        (setf (gethash isa *c12-tiles*)
              (let ((w (c12-gpr-width isa)))
                (remove nil (mapcar (lambda (i) (c12-tile i w)) (isa-insn-list isa)))))))

  (defun c12-leaf-p (expr kind fields)
    "is EXPR a free operand of KIND: A for :a, or a field or constant that fits (:field w)"
    (if (eq kind :a)
        (equal expr '(:reg isa.cdc12:+ra+))
        (insn-leaf-p expr kind fields)))

  (defun c12-host (isa)
    "the host table (tile.lisp) of CDC 12-bit model ISA"
    (let ((m (c12-model-of isa)) (w (c12-gpr-width isa)))
      (list :tiles (lambda () (c12-tiles isa))
            :leaf-p #'c12-leaf-p
            :memory *c12-memory*
            :cost (lambda (op kind) (declare (ignore kind)) (or (isa.cdc12:cdc12-insn-cost-units m op) 1))
            :bind-target (c12-bind-target w)
            :operand (lambda (kind x) (if (eq kind :a) `(wrap ,w ,x) (insn-operand-value kind x))))))

  (defun c12-target (key)
    "target descriptor for a CDC 12-bit instruction write KEY: A or (:store)"
    (if (eq (car key) :reg) (list :rf 'isa.cdc12::gpr 0) '(:store))))
