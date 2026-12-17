;;;; sq.lisp - SUBLEQ as a host: an emitter of cells and the operations built of the one instruction.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SUBLEQ (src/isa/subleq) has one instruction and no register: a host
;;;; operation is a sequence of "subleq a b c" over cells. This file gives
;;;; those sequences for a 64-bit model (sq64: a cell is a 64-bit word, its
;;;; arithmetic mod 2^64, the branch on a result <= 0 as signed), in the
;;;; form of an emitter: (sq-op a b [c]) appends one instruction, an operand
;;;; a cell's address, a label or (:+ label k). Labels are resolved by
;;;; SQ-LINK. The methods are [MK2011]'s, section 4 (docs/refs.md):
;;;;
;;;;  - 4.1-4.2: a move is a clear and an add through the zero cell Z; a cell
;;;;    read or written at an address held in a cell (a pointer) is an
;;;;    instruction whose operand the code writes first (self-modifying
;;;;    operands: SQ-DEREF-ADD, SQ-DEREF-STORE, SQ-JUMP-IND);
;;;;  - 4.5: a product by doubling, a quotient by doubling and subtracting,
;;;;    one bit of the multiplier or the dividend a pass;
;;;;  - 4.6: a branch on a test made of "<= 0" tests. A zero test needs
;;;;    three: x = 0 exactly when x <= 0, -x <= 0 and x - 1 <= 0 (for x <= 0,
;;;;    -x <= 0 holds at 0 and at -2^63 alone, and x - 1 <= 0 fails at -2^63
;;;;    alone, where it wraps to 2^63 - 1); x < 0 is x <= 0 and not 0;
;;;;  - the bitwise operations, the shifts and the truncations go one bit at a
;;;;    time from the top: the sign of a cell is its top bit, and a doubling
;;;;    moves the next bit there ([ESO-SUBLEQ], "Bitwise Operators": a bit
;;;;    of each operand tested, the answer built a bit at a time; here by
;;;;    the sign of a fixed-width cell). An unsigned compare is the signed compare of both
;;;;    values plus -2^63, which flips their top bits.
;;;;
;;;; Every operation leaves Z at 0 and writes only its result and its own
;;;; temporaries. The cost of an operation is its count of cells (static)
;;;; and of instructions run (dynamic): SUBLEQ has no timing. cbcsq.lisp
;;;; counts the cells of each bitcode instruction (*CS-STATS*).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(sq-reset sq-op sq-label sq-here sq-cell sq-const sq-temp sq-temps-free sq-link
            sq-clr sq-add sq-sub sq-mov sq-neg sq-jmp sq-jle sq-jz sq-jnz sq-jneg sq-dbl
            sq-loop sq-loop-cell sq-extract sq-lowbits sq-sext sq-shr-s sq-lts sq-ltu sq-eq sq-bitwise
            sq-mul sq-divu sq-divs sq-deref-add sq-deref-store sq-load sq-store sq-jump-ind sq-bool
            sq-shl-var sq-shr-var *sq-z* *sq-one*))

  (defvar *sq-code* nil "the operands emitted, in order (the first *SQ-N*)")
  (defvar *sq-n* 0)
  (defvar *sq-org* 0 "the address of the first cell emitted")
  (defvar *sq-labels* nil "label -> address")
  (defvar *sq-data* nil "the data cells, last first: (label . initial value)")
  (defvar *sq-consts* nil "value -> its constant cell's label")
  (defvar *sq-pool* nil "the temporaries, a list of labels")
  (defvar *sq-pool-next* 0)
  (defvar *sq-z* nil "the zero cell")
  (defvar *sq-one* nil "the cell of 1")

  (defun sq-reset (org)
    (setq *sq-code* (make-array 4096) *sq-n* 0
          *sq-org* org *sq-labels* (make-hash-table :test 'eq) *sq-data* nil
          *sq-consts* (make-hash-table) *sq-pool* nil
          *sq-pool-next* 0)
    (setq *sq-z* (sq-cell 0) *sq-one* (sq-const 1)))

  (defun sq-here () (+ *sq-org* *sq-n*))
  (defun sq-push (x)
    (when (= *sq-n* (length *sq-code*))
      (let ((new (make-array (* 2 *sq-n*))))
        (dotimes (i *sq-n*) (setf (aref new i) (aref *sq-code* i)))
        (setq *sq-code* new)))
    (setf (aref *sq-code* *sq-n*) x)
    (incf *sq-n*))
  (defun sq-label (&optional (name "L")) (make-symbol name))
  (defun sq-mark (l) (setf (gethash l *sq-labels*) (sq-here)) l)

  (defun sq-op (a b &optional c)
    "one instruction A B C, C the next one when omitted -> its address"
    (let ((at (sq-here)))
      (sq-push a) (sq-push b) (sq-push (or c (+ at 3)))
      at))

  (defun sq-cell (init)
    "a fresh data cell holding INIT -> its label"
    (let ((l (sq-label "D")))
      (push (cons l init) *sq-data*)
      l))

  (defun sq-const (n)
    "the cell of the constant N mod 2^64 (never written)"
    (let ((k (wrap 64 n)))
      (or (gethash k *sq-consts*) (setf (gethash k *sq-consts*) (sq-cell (sext 64 k))))))

  (defun sq-temp ()
    "a temporary of the pool (SQ-TEMPS-FREE gives them all back)"
    ;; *SQ-POOL*: the temporaries, a list, first made first
    (when (= *sq-pool-next* (length *sq-pool*))
      (setq *sq-pool* (append *sq-pool* (list (sq-cell 0)))))
    (prog1 (nth *sq-pool-next* *sq-pool*) (incf *sq-pool-next*)))
  (defun sq-temps-free () (setq *sq-pool-next* 0))

  (defun sq-link ()
    "-> the cells from *SQ-ORG*, code then data, every label resolved"
    (let ((at (sq-here)))
      (dolist (d (reverse *sq-data*))
        (setf (gethash (car d) *sq-labels*) at)
        (incf at)))
    (flet ((val (x)
             (cond ((integerp x) x)
                   ((and (consp x) (eq (first x) :+)) (+ (gethash (second x) *sq-labels*) (third x)))
                   (t (or (gethash x *sq-labels*) (error "sq-link: no label ~S" x))))))
      (append (loop for i below *sq-n* collect (val (aref *sq-code* i))) (mapcar #'cdr (reverse *sq-data*)))))

  ;;; ---- moves and branches ([MK2011] 4.1, 4.6) ---------------------------------------------

  (defun sq-clr (x) (sq-op x x))
  (defun sq-sub (x y) "x -= y" (sq-op y x))
  (defun sq-add (x y) "x += y (x = y doubles)" (sq-op y *sq-z*) (sq-op *sq-z* x) (sq-op *sq-z* *sq-z*))
  (defun sq-mov (x y) "x := y" (unless (eq x y) (sq-clr x) (sq-add x y)))
  (defun sq-neg (x y) "x := -y" (sq-clr x) (sq-sub x y))
  (defun sq-dbl (x) (sq-add x x))
  (defun sq-jmp (l) (sq-op *sq-z* *sq-z* l))
  (defun sq-jle (x l) "to L when x <= 0, as signed" (sq-op *sq-z* x l))

  (defun sq-jz (x l)
    "to L when x = 0: x <= 0, -x <= 0 and x - 1 <= 0 (the header)"
    (let ((a (sq-label)) (b (sq-label)) (no (sq-label)) (tm (sq-temp)))
      (sq-jle x a) (sq-jmp no)
      (sq-mark a) (sq-neg tm x) (sq-jle tm b) (sq-jmp no)
      (sq-mark b) (sq-mov tm x) (sq-sub tm *sq-one*) (sq-jle tm l)
      (sq-mark no)))
  (defun sq-jnz (x l) (let ((no (sq-label))) (sq-jz x no) (sq-jmp l) (sq-mark no)))
  (defun sq-jneg (x l) "to L when x < 0" (let ((no (sq-label))) (sq-jz x no) (sq-jle x l) (sq-mark no)))

  (defun sq-bool (dst test)
    "DST := 1 when the jumps TEST emits (a function of the label to jump to) go there, else 0"
    (let ((yes (sq-label)) (end (sq-label)))
      (sq-clr dst) (funcall test yes) (sq-jmp end)
      (sq-mark yes) (sq-add dst *sq-one*)
      (sq-mark end)))

  (defun sq-loop-cell (n body)
    "BODY (a function) N times, N a cell read once (none when N <= 0)"
    (let ((c (sq-temp)) (top (sq-label)) (end (sq-label)))
      (sq-mov c n) (sq-jle c end)
      (sq-mark top) (funcall body)
      ;; the count loop of src/isa/subleq/idiom.lisp when BODY is empty
      (sq-op *sq-one* c end) (sq-jmp top)
      (sq-mark end)))
  (defun sq-loop (n body) (when (> n 0) (sq-loop-cell (sq-const n) body)))

  ;;; ---- one bit at a time --------------------------------------------------------------------

  (defun sq-top-bit (x bit)
    "BIT := the top bit of X, then X doubled"
    (let ((yes (sq-label)) (end (sq-label)))
      (sq-clr bit) (sq-jneg x yes) (sq-jmp end)
      (sq-mark yes) (sq-add bit *sq-one*)
      (sq-mark end)
      (sq-dbl x)))

  (defun sq-extract (dst x skip take)
    "DST := TAKE bits of X below its SKIP top bits, as an unsigned number"
    (let ((tm (sq-temp)) (bit (sq-temp)))
      (sq-mov tm x)
      (sq-loop skip (lambda () (sq-dbl tm)))
      (sq-clr dst)
      (sq-loop take (lambda () (sq-dbl dst) (sq-top-bit tm bit) (sq-add dst bit)))))

  (defun sq-lowbits (dst x k) (if (>= k 64) (sq-mov dst x) (sq-extract dst x (- 64 k) k)))

  (defun sq-sext (dst x k)
    "DST := the low K bits of X as signed: less 2^K when bit K-1 is set"
    (let ((tm (sq-temp)) (no (sq-label)))
      (sq-lowbits dst x k)
      (sq-mov tm dst) (sq-sub tm (sq-const (ash 1 (1- k))))
      (sq-jneg tm no)
      (sq-sub dst (sq-const (ash 1 k)))
      (sq-mark no)))

  (defun sq-shr-s (dst x k)
    "DST := X >> K, arithmetic: for X < 0, -1 - ((-1 - X) >> K)"
    (let ((neg (sq-label)) (end (sq-label)) (tm (sq-temp)))
      (sq-jneg x neg)
      (sq-extract dst x 0 (- 64 k)) (sq-jmp end)
      (sq-mark neg)
      (sq-neg tm x) (sq-sub tm *sq-one*)
      (sq-extract dst tm 0 (- 64 k))
      (sq-neg tm dst) (sq-sub tm *sq-one*) (sq-mov dst tm)
      (sq-mark end)))

  (defun sq-shl-var (dst x c)
    "DST := X << C, C a cell in [0, 63]"
    (sq-mov dst x) (sq-loop-cell c (lambda () (sq-dbl dst))))

  (defun sq-shr-var (dst x c signed)
    "DST := X >> C, C a cell in [0, 63]: the top 64 - C bits, one at a time"
    (let ((n (sq-temp)) (tm (sq-temp)) (bit (sq-temp)) (neg (sq-label)) (start (sq-label)) (end (sq-label)))
      (sq-mov n (sq-const 64)) (sq-sub n c)
      (sq-mov tm x)
      (when signed
        (sq-jneg x neg) (sq-jmp start)
        (sq-mark neg) (sq-neg tm x) (sq-sub tm *sq-one*))
      (sq-mark start)
      (sq-clr dst)
      (sq-loop-cell n (lambda () (sq-dbl dst) (sq-top-bit tm bit) (sq-add dst bit)))
      (when signed
        (sq-jneg x (setq neg (sq-label))) (sq-jmp end)
        (sq-mark neg) (sq-neg tm dst) (sq-sub tm *sq-one*) (sq-mov dst tm))
      (sq-mark end)))

  ;;; ---- compares -------------------------------------------------------------------------------

  (defun sq-lts (dst a b)
    "DST := 1 when A < B as signed: the signs first, then A - B (no overflow for equal signs)"
    (let ((an (sq-label)) (diff (sq-label)) (one (sq-label)) (zero (sq-label)) (end (sq-label)) (tm (sq-temp)))
      (sq-jneg a an)
      (sq-jneg b zero) (sq-jmp diff)
      (sq-mark an) (sq-jneg b diff) (sq-jmp one)
      (sq-mark diff) (sq-mov tm a) (sq-sub tm b) (sq-jneg tm one)
      (sq-mark zero) (sq-clr dst) (sq-jmp end)
      (sq-mark one) (sq-clr dst) (sq-add dst *sq-one*)
      (sq-mark end)))

  (defun sq-ltu (dst a b)
    "DST := 1 when A < B as unsigned: both plus -2^63, compared as signed"
    (let ((ta (sq-temp)) (tb (sq-temp)) (m (sq-const (- (ash 1 63)))))
      (sq-mov ta a) (sq-add ta m) (sq-mov tb b) (sq-add tb m)
      (sq-lts dst ta tb)))

  (defun sq-eq (dst a b)
    (let ((tm (sq-temp)))
      (sq-mov tm a) (sq-sub tm b)
      (sq-bool dst (lambda (yes) (sq-jz tm yes)))))

  ;;; ---- bitwise, product, quotient ([MK2011] 4.5) ----------------------------------------------

  (defun sq-bitwise (dst a b op)
    "DST := A OP B (:and :or :xor), 64 bits from the top"
    (let ((ta (sq-temp)) (tb (sq-temp)) (ba (sq-temp)) (bb (sq-temp)))
      (sq-mov ta a) (sq-mov tb b) (sq-clr dst)
      (sq-loop 64 (lambda ()
                    (let ((skip (sq-label)))
                      (sq-dbl dst) (sq-top-bit ta ba) (sq-top-bit tb bb)
                      (sq-add ba bb)       ; 0, 1 or 2
                      (ecase op
                        (:or (sq-jle ba skip))
                        (:and (sq-sub ba *sq-one*) (sq-jle ba skip))
                        (:xor (sq-sub ba *sq-one*) (sq-jnz ba skip)))
                      (sq-add dst *sq-one*)
                      (sq-mark skip))))))

  (defun sq-mul (dst a b)
    "DST := A * B mod 2^64: B's bits from the top, DST doubled each pass, A added for a 1"
    (let ((tb (sq-temp)) (bit (sq-temp)) (ta (sq-temp)) (tm (sq-temp)))
      (sq-mov ta a) (sq-mov tb b) (sq-clr tm)
      (sq-loop 64 (lambda ()
                    (let ((skip (sq-label)))
                      (sq-dbl tm) (sq-top-bit tb bit) (sq-jle bit skip) (sq-add tm ta)
                      (sq-mark skip))))
      (sq-mov dst tm)))

  (defun sq-divu (q r a b)
    "Q, R := A / B, A mod B unsigned (B /= 0): restoring division, a bit of A a pass. R < B < 2^64
     before a pass; when R's top bit is set, 2R + bit is 2^64 or more, more than B: subtract"
    (let ((ta (sq-temp)) (tb (sq-temp)) (tq (sq-temp)) (tr (sq-temp)) (bit (sq-temp)) (lt (sq-temp)))
      (sq-mov ta a) (sq-mov tb b) (sq-clr tq) (sq-clr tr)
      (sq-loop 64 (lambda ()
                    (let ((big (sq-label)) (take (sq-label)) (skip (sq-label)))
                      (sq-jneg tr big)
                      (sq-dbl tr) (sq-top-bit ta bit) (sq-add tr bit) (sq-dbl tq)
                      (sq-ltu lt tr tb) (sq-jnz lt skip) (sq-jmp take)
                      ;; the top bit was set: 2R + bit >= 2^64 > B, so subtract
                      (sq-mark big)
                      (sq-dbl tr) (sq-top-bit ta bit) (sq-add tr bit) (sq-dbl tq)
                      (sq-mark take)
                      (sq-sub tr tb) (sq-add tq *sq-one*)
                      (sq-mark skip))))
      (when q (sq-mov q tq))
      (when r (sq-mov r tr))))

  (defun sq-divs (q r a b)
    "Q, R := A / B truncated, A rem B, signed: the magnitudes divided, the signs put back"
    (let ((ma (sq-temp)) (mb (sq-temp)) (tq (sq-temp)) (tr (sq-temp)) (sa (sq-temp)) (sb (sq-temp)))
      (flet ((mag (m s x)
               (let ((neg (sq-label)) (end (sq-label)))
                 (sq-mov m x) (sq-clr s) (sq-jneg x neg) (sq-jmp end)
                 (sq-mark neg) (sq-neg m x) (sq-add s *sq-one*)
                 (sq-mark end))))
        (mag ma sa a) (mag mb sb b))
      (sq-divu tq tr ma mb)
      (let ((keep (sq-label)) (rkeep (sq-label)) (tm (sq-temp)))
        (sq-mov tm sa) (sq-sub tm sb) (sq-jz tm keep)
        (sq-neg tm tq) (sq-mov tq tm)
        (sq-mark keep)
        (sq-jz sa rkeep)
        (sq-neg tm tr) (sq-mov tr tm)
        (sq-mark rkeep))
      (when q (sq-mov q tq))
      (when r (sq-mov r tr))))

  ;;; ---- pointers ([MK2011] 4.2) -------------------------------------------------------------------

  (defun sq-patch (operand a)
    "the code cell OPERAND := the value of cell A"
    (let ((tm (sq-temp)))
      (sq-clr operand) (sq-neg tm a) (sq-sub operand tm)))

  (defun sq-deref-add (dst a)
    "DST += Mem[Mem[A]]: an instruction whose A operand the code writes first"
    (let ((x (sq-label "X")))
      (sq-patch x a)
      (sq-mark x) (sq-op 0 *sq-z*)
      (sq-sub dst *sq-z*) (sq-clr *sq-z*)))

  (defun sq-deref-store (a v)
    "Mem[Mem[A]] := V: a clear and a subtract of -V, their operands written first"
    (let ((y1 (sq-label "Y")) (y2 (sq-label "Y")) (tv (sq-temp)))
      (sq-patch y1 a) (sq-patch `(:+ ,y1 1) a) (sq-patch `(:+ ,y2 1) a)
      (sq-neg tv v)
      (sq-mark y1) (sq-op 0 0)
      (sq-mark y2) (sq-op tv 0)))

  (defun sq-load (dst addr n)
    "DST := the N bytes at the cells from Mem[ADDR], little-endian (a byte a cell)"
    (let ((a (sq-temp)) (tm (sq-temp)))
      (sq-clr tm)
      (loop for i from (1- n) downto 0
            do (sq-loop (if (= i (1- n)) 0 8) (lambda () (sq-dbl tm)))
               (sq-mov a addr) (unless (= i 0) (sq-add a (sq-const i)))
               (sq-deref-add tm a))
      (sq-mov dst tm)))

  (defun sq-store (addr v n)
    "the N low bytes of V to the cells from Mem[ADDR], little-endian"
    (let ((a (sq-temp)) (byte (sq-temp)))
      (dotimes (i n)
        (sq-extract byte v (- 64 (* 8 (1+ i))) 8)
        (sq-mov a addr) (unless (= i 0) (sq-add a (sq-const i)))
        (sq-deref-store a byte))))

  (defun sq-jump-ind (x table)
    "to the address in cell (X + TABLE), TABLE a constant: a jump whose C the code writes first"
    (let ((a (sq-temp)) (j (sq-label "J")))
      (sq-mov a x) (sq-add a (sq-const table))
      (sq-clr `(:+ ,j 2)) (sq-deref-add `(:+ ,j 2) a)
      (sq-mark j) (sq-op *sq-z* *sq-z* 0))))

;;; ---- generalized isel host model (sq / sq64) --------------------------------------------------
;;;
;;; Formalizes SUBLEQ (sq64) as a 0-register, cell-addressed host table (DEFINE-ISEL-HOST :sq64 /
;;; :sq) for the generic solver (tile.lisp / front.lisp / search.lisp / verify.lisp / prove.lisp).
;;; Every value lives in a 64-bit memory cell (no architectural register file); every primitive
;;; arithmetic/logic operation is destructive 2-address or a macro-op over cells maintaining *SQ-Z* = 0;
;;; guest byte memory is cell-addressed (1 byte per 64-bit cell, little-endian) via self-modifying
;;; pointer instructions (SQ-DEREF-ADD / SQ-DEREF-STORE). Cost is static SUBLEQ cell count (3 cells
;;; per instruction, 1 data cell per constant).
;;;
;;; Step 2 architectural requirements for full auto-pair codegen (regclass.lisp / cbcsq.lisp):
;;;   1. 0-register cell allocator: replace fixed-capacity DEFREGS register allocation with an
;;;      unbounded cell arena + reusable scratch pool (SQ-TEMP), pinned *SQ-Z* = 0 invariant,
;;;      destructive 2-address copy-on-live-input (SQ-MOV), and per-tile :temps accounting.
;;;   2. Multi-byte word-memory stores: tile.lisp's WORD-WRITE-FORM currently leaves
;;;      (mem-write n ...) un-decomposed when n > 8 * :word-bytes; sq works around this via
;;;      explicit (:sq-store 16/32/64) tiles until generic multi-word store lowering is added.
;;;   3. Non-delay-slot control flow: cbcsq emission needs direct conditional branch lowering
;;;      (SQ-JZ / SQ-JNZ / SQ-JLE) for (:slot npc 64) rather than materializing NPC into a cell.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(sq-host-facts sq-tiles sq-trap-tiles sq-tile-of sq-tile-cost
            sq-leaf-p sq-leaf-cost sq-operand-value sq-bind-target
            sq-unify-hook sq-alternatives sq-host *sq-memory*))

  (defparameter *sq-memory*
    '(:order :le :word-bits 64 :word-bytes 1 :read word-mem :write word-store :address-width 32)
    "sq64 byte-per-cell memory model: 1 guest byte in the low 8 bits of each 64-bit SUBLEQ cell")

  (defun sq-model-word (&optional isa)
    "Cell width of SUBLEQ model ISA from ISA.SUBLEQ when loaded, defaulting to 64 for sq64."
    (let ((pkg (find-package :isa.subleq))
          (name (if isa (symbol-name isa) "SQ64")))
      (if (and pkg (fboundp (find-symbol "SUBLEQ-MODEL-VALUE" pkg))
               (fboundp (find-symbol "SUBLEQ-MODELS" pkg))
               (let ((m (intern name :keyword)))
                 (member m (funcall (find-symbol "SUBLEQ-MODELS" pkg)))))
          (funcall (find-symbol "SUBLEQ-MODEL-VALUE" pkg)
                   (intern name :keyword) :word)
          64)))

  (defun sq-host-facts (&optional isa)
    "Declarative architecture facts of SUBLEQ host ISA for the generic solver and Step 2 cell allocator."
    (let ((w (sq-model-word isa))
          (target-isa (or isa (let ((pkg (find-package :isa.subleq)))
                                (and pkg (find-symbol "SQ64" pkg)))
                          :sq64)))
      (list :isa target-isa
            :word-bits w
            :registers 0
            :cell-addressed t
            :destructive-2addr t
            :branch-cond :leq
            :io :mk
            :insn-cells 3
            :zero-cell '*sq-z*
            :one-cell '*sq-one*
            :const-pool t
            :self-modifying-indirection t
            :memory *sq-memory*
            :step2-requirements
            '(:zero-reg-cell-allocator
              :destructive-2addr-live-copy
              :scratch-pool-temps
              :multi-byte-word-write-lowering
              :direct-branch-npc-lowering))))

  (defun sq-make-tile (op params okinds body cost &key (rkind :i64) (temps 0) traps destructive clobbers)
    (list :op op :rkind rkind :params params :okinds okinds :body body :cost cost
          :temps temps :traps traps :destructive destructive :clobbers clobbers))

  (defun sq-word-read-expr (w n addr)
    "Normalized N-bit little-endian byte-per-cell read expression matching HOST-MEMORY-MODEL (:word-bytes 1)."
    (let ((wa `(wrap 32 ,addr)))
      (if (= n 8)
          `(wrap 8 (word-mem ,w 1 :le ,wa))
          (cons 'logior
                (loop for i below (floor n 8)
                      for wi = (if (= i 0) wa `(+ ,wa ,i))
                      for piece = `(wrap 8 (word-mem ,w 1 :le ,wi))
                      collect (if (= i 0) piece `(ash ,piece ,(* 8 i))))))))

  (defun sq-make-tiles (&optional (w 64))
    "Construct (values regular-tiles trap-tiles) for W-bit SUBLEQ host."
    (let ((regular
           (append
            (list
             ;; Primitive straight-line SUBLEQ cell arithmetic & logic (cost = 3 * instructions)
             (sq-make-tile '(:sq-clr) '() '() `(wrap ,w 0) 3)
             (sq-make-tile '(:sq-sub) '(a b) '(:i64 :i64) `(wrap ,w (- a b)) 3 :destructive t)
             (sq-make-tile '(:sq-neg) '(a) '(:i64) `(wrap ,w (- a)) 6)
             (sq-make-tile '(:sq-add) '(a b) '(:i64 :i64) `(wrap ,w (+ a b)) 9 :destructive t)
             (sq-make-tile '(:sq-dbl) '(a) '(:i64) `(wrap ,w (ash a 1)) 9 :destructive t)
             ;; Two's-complement bitwise NOT via 0 - a - 1 (3 instructions = 9 cells vs 189+ for loop)
             (sq-make-tile '(:sq-not) '(a) '(:i64) `(wrap ,w (lognot a)) 9)
             ;; Boolean bit inversion (1 - bit) for 0/1 values
             (sq-make-tile '(:sq-xor-bit) '(a) '(:i64)
                           `(if (or (< a 0) (> a 1)) (undefined ,w) (logxor a 1))
                           15)
             ;; Looped 64-bit bitwise, product, and shifts (sq.lisp runtime sequences)
             (sq-make-tile '(:sq-or) '(a b) '(:i64 :i64) `(wrap ,w (logior a b)) 186 :temps 4)
             (sq-make-tile '(:sq-and) '(a b) '(:i64 :i64) `(wrap ,w (logand a b)) 189 :temps 4)
             (sq-make-tile '(:sq-xor) '(a b) '(:i64 :i64) `(wrap ,w (logxor a b)) 213 :temps 4)
             (sq-make-tile '(:sq-mul) '(a b) '(:i64 :i64) `(wrap ,w (* a b)) 147 :temps 4)
             (sq-make-tile '(:sq-shl) '(a c) '(:i64 :i64)
                           `(if (or (< c 0) (>= c ,w)) (undefined ,w) (wrap ,w (ash a c)))
                           42 :temps 1)
             (sq-make-tile '(:sq-shru) '(a c) '(:i64 :i64)
                           `(if (or (< c 0) (>= c ,w)) (undefined ,w) (wrap ,w (ash (wrap ,w a) (- c))))
                           210 :temps 3)
             (sq-make-tile '(:sq-shrs) '(a c) '(:i64 :i64)
                           `(if (or (< c 0) (>= c ,w)) (undefined ,w) (wrap ,w (ash (sext ,w a) (- c))))
                           240 :temps 3)
             ;; Signed <= 0 native branch/borrow comparisons & conditional cell selects
             (sq-make-tile '(:sq-le0) '(a) '(:i64) `(b2i (<= (sext ,w a) 0)) 18)
             (sq-make-tile '(:sq-eqz) '(a) '(:i64) `(b2i (= (wrap ,w a) 0)) 39 :temps 1)
             (sq-make-tile '(:sq-lt0) '(a) '(:i64) `(b2i (< (sext ,w a) 0)) 45 :temps 1)
             (sq-make-tile '(:sq-eq) '(a b) '(:i64 :i64) `(b2i (= (wrap ,w a) (wrap ,w b))) 54 :temps 2)
             (sq-make-tile '(:sq-ne) '(a b) '(:i64 :i64) `(b2i (/= (wrap ,w a) (wrap ,w b))) 57 :temps 2)
             (sq-make-tile '(:sq-lts) '(a b) '(:i64 :i64) `(b2i (< (sext ,w a) (sext ,w b))) 159 :temps 1)
             (sq-make-tile '(:sq-les) '(a b) '(:i64 :i64) `(b2i (<= (sext ,w a) (sext ,w b))) 174 :temps 2)
             (sq-make-tile '(:sq-ltu) '(a b) '(:i64 :i64) `(b2i (< (wrap ,w a) (wrap ,w b))) 201 :temps 3)
             (sq-make-tile '(:sq-leu) '(a b) '(:i64 :i64) `(b2i (<= (wrap ,w a) (wrap ,w b))) 216 :temps 4)
             (sq-make-tile '(:sq-select-le0) '(c a b) '(:i64 :i64 :i64)
                           `(wrap ,w (if (<= (sext ,w c) 0) a b)) 30)
             (sq-make-tile '(:sq-select-z) '(c a b) '(:i64 :i64 :i64)
                           `(wrap ,w (if (= (wrap ,w c) 0) a b)) 51 :temps 1)
             (sq-make-tile '(:sq-select-nz) '(c a b) '(:i64 :i64 :i64)
                           `(wrap ,w (if (/= (wrap ,w c) 0) a b)) 54 :temps 1)
             (sq-make-tile '(:sq-select-neg) '(c a b) '(:i64 :i64 :i64)
                           `(wrap ,w (if (< (sext ,w c) 0) a b)) 57 :temps 1)
             (sq-make-tile '(:sq-select-eq) '(x y a b) '(:i64 :i64 :i64 :i64)
                           `(wrap ,w (if (= (wrap ,w x) (wrap ,w y)) a b)) 63 :temps 2)
             (sq-make-tile '(:sq-select-lts) '(x y a b) '(:i64 :i64 :i64 :i64)
                           `(wrap ,w (if (< (sext ,w x) (sext ,w y)) a b)) 168 :temps 2)
             (sq-make-tile '(:sq-select-ltu) '(x y a b) '(:i64 :i64 :i64 :i64)
                           `(wrap ,w (if (< (wrap ,w x) (wrap ,w y)) a b)) 210 :temps 4)
             ;; Static-non-zero divisions/remainders for non-trapping callers
             (sq-make-tile '(:sq-divu-safe) '(a b) '(:i64 :i64)
                           `(if (= (wrap ,w b) 0) (undefined ,w) (wrap ,w (truncate (wrap ,w a) (wrap ,w b))))
                           375 :temps 6)
             (sq-make-tile '(:sq-remu-safe) '(a b) '(:i64 :i64)
                           `(if (= (wrap ,w b) 0) (undefined ,w) (wrap ,w (rem (wrap ,w a) (wrap ,w b))))
                           375 :temps 6)
             (sq-make-tile '(:sq-divs-safe) '(a b) '(:i64 :i64)
                           `(if (= (wrap ,w b) 0) (undefined ,w) (wrap ,w (truncate (sext ,w a) (sext ,w b))))
                           504 :temps 7)
             (sq-make-tile '(:sq-rems-safe) '(a b) '(:i64 :i64)
                           `(if (= (wrap ,w b) 0) (undefined ,w) (wrap ,w (rem (sext ,w a) (sext ,w b))))
                           504 :temps 7))
            ;; Sub-word lowbits truncations & sign extensions
            (loop for k in '(1 3 4 5 6 8 16 32)
                  when (< k w)
                    collect (sq-make-tile `(:sq-lowbits ,k) '(a) '(:i64) `(wrap ,k a) 138 :temps 2))
            (loop for k in '(8 16 32)
                  when (< k w)
                    collect (sq-make-tile `(:sq-sext ,k) '(a) '(:i64) `(wrap ,w (sext ,k a)) 186 :temps 3))
            ;; Self-modifying pointer loads & stores (byte-per-cell memory, little-endian)
            (loop for n in '(8 16 32 64)
                  for bytes = (floor n 8)
                  collect (sq-make-tile `(:sq-load ,n) '(addr) '(:i64)
                                        (sq-word-read-expr w n 'addr) (* 60 bytes) :temps 2))
            (cons (sq-make-tile '(:sq-store 8) '(addr val) '(:i64 :i64)
                                `(word-store ,w 1 :le (wrap 32 addr) (wrap 8 val))
                                200 :rkind :effect :temps 3)
                  (loop for n in '(16 32 64)
                        for bytes = (floor n 8)
                        collect (sq-make-tile `(:sq-store ,n) '(addr val) '(:i64 :i64)
                                              `(mem-write ,n (wrap 32 addr) (wrap ,n val) :le)
                                              (* 200 bytes) :rkind :effect :temps 3)))))
          (trapping
           (list
            (sq-make-tile '(:sq-divu) '(a b) '(:i64 :i64)
                          `(wrap ,w (truncate (wrap ,w a) (wrap ,w b)))
                          375 :temps 6 :traps `((b2i (= (wrap ,w b) 0))))
            (sq-make-tile '(:sq-remu) '(a b) '(:i64 :i64)
                          `(wrap ,w (rem (wrap ,w a) (wrap ,w b)))
                          375 :temps 6 :traps `((b2i (= (wrap ,w b) 0))))
            (sq-make-tile '(:sq-divs) '(a b) '(:i64 :i64)
                          `(wrap ,w (truncate (sext ,w a) (sext ,w b)))
                          504 :temps 7 :traps `((b2i (= (wrap ,w b) 0))))
            (sq-make-tile '(:sq-rems) '(a b) '(:i64 :i64)
                          `(wrap ,w (rem (sext ,w a) (sext ,w b)))
                          504 :temps 7 :traps `((b2i (= (wrap ,w b) 0)))))))
      (values regular trapping)))

  (defvar *sq-tiles-cache* (make-hash-table :test 'eql))
  (defvar *sq-trap-tiles-cache* (make-hash-table :test 'eql))
  (defvar *sq-tile-index* (make-hash-table :test 'eql))

  (defun sq-ensure-tiles (&optional (w 64))
    (unless (gethash w *sq-tiles-cache*)
      (multiple-value-bind (reg tr) (sq-make-tiles w)
        (let ((idx (make-hash-table :test 'equal)))
          (dolist (tl reg) (setf (gethash (getf tl :op) idx) tl))
          (dolist (tl tr) (setf (gethash (getf tl :op) idx) tl))
          (setf (gethash w *sq-tiles-cache*) reg
                (gethash w *sq-trap-tiles-cache*) tr
                (gethash w *sq-tile-index*) idx)))))

  (defun sq-tiles (&optional isa)
    "Non-trapping SUBLEQ host tiles for ISA (default sq64)."
    (let ((w (sq-model-word isa)))
      (sq-ensure-tiles w)
      (gethash w *sq-tiles-cache*)))

  (defun sq-trap-tiles (&optional isa)
    "Trapping division/remainder SUBLEQ host tiles for ISA (default sq64)."
    (let ((w (sq-model-word isa)))
      (sq-ensure-tiles w)
      (gethash w *sq-trap-tiles-cache*)))

  (defun sq-tile-of (op &optional isa)
    "O(1) lookup of SUBLEQ tile by :op OP."
    (let ((w (sq-model-word isa)))
      (sq-ensure-tiles w)
      (gethash op (gethash w *sq-tile-index*))))

  (defun sq-tile-cost (op kind)
    "Static SUBLEQ cell count of tile OP (3 cells per SUBLEQ instruction)."
    (declare (ignore kind))
    (let ((tl (sq-tile-of op)))
      (if tl (getf tl :cost) 1000)))

  (defun sq-leaf-p (expr kind leaves)
    "Free operands on 0-register cell-based sq64: any 64-bit guest register/slot/rf cell or
     any 64-bit static constant (materialized as a SQ-CONST data cell) for :i64; bounded
     field/constant for (:field w)."
    (cond ((eq kind :i64)
           (or (and (consp expr) (member (car expr) '(:reg :slot :fpr :rf :call-result))
                    (let ((w (uwidth expr))) (or (null w) (<= w 64))))
               (and (static-p expr)
                    (or (let ((w (uwidth expr))) (and w (<= w 64)))
                        (multiple-value-bind (lo hi) (const-range expr)
                          (and lo (>= lo (- (ash 1 63))) (< hi (ash 1 63))))))))
          ((and (consp kind) (eq (car kind) :field))
           (insn-leaf-p expr kind leaves))
          (t nil)))

  (defun sq-leaf-cost (expr kind)
    "Leaf cost on sq64: 0 cells for an existing register/slot cell, 1 data cell for a constant."
    (if (and (eq kind :i64) (static-p expr)) 1 0))

  (defun sq-operand-value (kind x)
    "Operand X as a 64-bit sq64 cell sees it."
    (cond ((eq kind :i64) `(wrap 64 ,x))
          ((and (consp kind) (eq (car kind) :field)) `(wrap ,(second kind) ,x))
          (t x)))

  (defvar *sq-bind-target-fn* (width-bind-target 64))
  (defvar *sq-unify-hook-fn* (insn-unify-hook 64))

  (defun sq-bind-target (tile var kind sub)
    "Bind target for 64-bit cell operands."
    (funcall *sq-bind-target-fn* tile var kind sub))

  (defun sq-unify-hook (pattern subject vars bindings)
    "Unify hook for 64-bit cell operands."
    (funcall *sq-unify-hook-fn* pattern subject vars bindings))

  (defun sq-alternatives (expr kind)
    "Width-64 vocabulary alternatives plus SUBLEQ-specific narrow sext lifting and complement forms."
    (let ((out (funcall (insn-alternatives 64) expr kind)))
      (when (and (eq kind :i64) (consp expr))
        (when (and (eq (car expr) 'sext) (= (length expr) 3)
                   (integerp (second expr)) (< 0 (second expr) 64)
                   (not (and (consp (third expr)) (eq (car (third expr)) 'wrap)
                             (eql (second (third expr)) 64))))
          (push `(sext 64 (wrap 64 ,expr)) out))
        (when (and (member (car expr) '(< <= > >= truncate rem)) (= (length expr) 3))
          (let* ((a (second expr)) (b (third expr))
                 (a-s (and (consp a) (eq (car a) 'sext) (integerp (second a)) (< (second a) 64)))
                 (b-s (and (consp b) (eq (car b) 'sext) (integerp (second b)) (< (second b) 64))))
            (when (or a-s b-s)
              (push `(,(car expr) ,(if a-s `(sext 64 (wrap 64 ,a)) a)
                                  ,(if b-s `(sext 64 (wrap 64 ,b)) b))
                    out))))
        (when (and (eq (car expr) 'wrap) (= (length expr) 3)
                   (integerp (second expr)) (< 0 (second expr) 64)
                   (consp (third expr)) (eq (car (third expr)) 'ash) (= (length (third expr)) 3)
                   (consp (second (third expr))) (eq (car (second (third expr))) 'sext)
                   (eql (second (second (third expr))) (second expr)))
          (let* ((k (second expr)) (ash-f (third expr)) (sx (second ash-f)) (c (third ash-f)))
            (push `(wrap ,k (wrap 64 (ash (sext 64 (wrap 64 ,sx)) ,c))) out)))
        (when (and (eq (car expr) 'wrap) (= (length expr) 3) (eql (second expr) 64)
                   (consp (third expr)) (eq (car (third expr)) 'ash) (= (length (third expr)) 3)
                   (consp (second (third expr))) (eq (car (second (third expr))) 'sext)
                   (integerp (second (second (third expr)))) (< 0 (second (second (third expr))) 64))
          (let* ((ash-f (third expr)) (sx (second ash-f)) (c (third ash-f)))
            (push `(wrap 64 (ash (sext 64 (wrap 64 ,sx)) ,c)) out)))
        (when (and (eq (car expr) 'wrap) (= (length expr) 3) (eql (second expr) 64)
                   (consp (third expr)) (eq (car (third expr)) 'logxor) (= (length (third expr)) 3)
                   (eql (third (third expr)) (1- (ash 1 64))))
          (push `(wrap 64 (lognot ,(second (third expr)))) out)))
      out))

  (defun sq-host (&optional isa &key (memory *sq-memory*))
    "Host table (tile.lisp) for SUBLEQ model ISA (default sq64)."
    (let ((w (sq-model-word isa)))
      (list :tiles (lambda () (sq-tiles isa))
            :trap-tiles (lambda () (sq-trap-tiles isa))
            :gpr-width w
            :leaf-p #'sq-leaf-p
            :leaf-cost #'sq-leaf-cost
            :cost #'sq-tile-cost
            :bind-target #'sq-bind-target
            :unify-hook #'sq-unify-hook
            :alternatives #'sq-alternatives
            :operand #'sq-operand-value
            :memory memory)))

  (define-isel-host :sq64
    :tiles sq-tiles
    :trap-tiles sq-trap-tiles
    :gpr-width 64
    :leaf-p sq-leaf-p
    :leaf-cost sq-leaf-cost
    :cost sq-tile-cost
    :bind-target sq-bind-target
    :unify-hook sq-unify-hook
    :alternatives sq-alternatives
    :operand sq-operand-value
    :memory (:order :le :word-bits 64 :word-bytes 1 :read word-mem :write word-store :address-width 32))

  (define-isel-host :sq
    :tiles sq-tiles
    :trap-tiles sq-trap-tiles
    :gpr-width 64
    :leaf-p sq-leaf-p
    :leaf-cost sq-leaf-cost
    :cost sq-tile-cost
    :bind-target sq-bind-target
    :unify-hook sq-unify-hook
    :alternatives sq-alternatives
    :operand sq-operand-value
    :memory (:order :le :word-bits 64 :word-bytes 1 :read word-mem :write word-store :address-width 32)))
