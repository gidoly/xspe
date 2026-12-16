;;;; fnprove.lisp - a guest's leaf function as one unit: its effect from the description, proved equal to a meaning.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A function found in guest code (by its words, src/core/sigmatch.lisp, or
;;;; by its symbol) can be replaced as a whole when its effect is known and
;;;; equal to a declared meaning (docs/plan.md, Track 1: proved macro
;;;; rewrites). This file does leaf functions: their forward branches as
;;;; paths, and one loop by induction on its passes. Nothing here names an
;;;; ISA or an ABI: what an instruction does is its description's
;;;; (GUEST-WRITES under the state view, *SX-STATE-VIEW*, as src/rec/devirt.lisp
;;;; and the A64 control goals read it), and which registers are arguments,
;;;; results, the link and the callee-saved ones is the ABI's
;;;; (src/core/abi.lisp).
;;;;
;;;; Running. FN-WALK runs the words from the function's entry at ORG (DECODE,
;;;; the ISA's DEFINE-DECODER, a word -> its instruction's index), each
;;;; register an expression of the registers' values at the entry, (:reg n),
;;;; and of memory. Each instruction's writes are its GUEST-WRITES with the
;;;; word's field values (FN-STEP), each register or other place it reads the
;;;; value the instructions before it left there, the pc the word's address,
;;;; the field arithmetic computed (FN-FOLD), the GPR file's :zero register
;;;; read as 0. A register of one that is written by fields and whole
;;;; (PowerPC's CR: cmpw's CR field, mfcr and mtcrf the whole) is two places
;;;; that hold one value: a read of it, or of a field, sees every write of it
;;;; before, in order (FN-REG-READ). Its next pc gives the control: the next word; a jump forward;
;;;; a conditional branch forward, whose two targets are two paths, each with
;;;; its condition; an address the function does not give (a return
;;;; through a register), which ends the path; or the two, a conditional
;;;; return (PowerPC's beqlr), whose path that takes it ends. The link is the
;;;; ABI's :link, a general register or a register of its own (PowerPC's LR,
;;;; (:rf lr)); a jump that writes it is a call. DEFCONTROL's places say the
;;;; rest (MIPS): a branch that writes the delayed next pc (:nnpc) takes
;;;; effect after its delay slot, the next word, which runs first; a load
;;;; that writes :load-delay's register and value lands after the next
;;;; instruction, which reads the register as it was; the :taken and
;;;; :delay-state places are the interpreter's and are skipped. An
;;;; instruction whose writes the state view cannot describe (a raise, an
;;;; unaligned store) is taken again with its trap conditions split off
;;;; (GUEST-WRITES :traps): its writes are those when none holds, and each
;;;; condition is a row "does not raise", proved false.
;;;;
;;;; Declared calls. A call in an instruction's body that DEFCALL declares
;;;; (src/core/call.lisp: what it reads and writes) is run from its
;;;; definition where that is described (FN-CALL-INLINE: its value, its
;;;; writes, a branch that writes a slot on one side only a trap, as
;;;; SYMEXEC-TRAPS reads a rare path; the VR4300's pc target), else kept as
;;;; a term of its arguments, (:call-result (NAME ARG ...) bits) (the
;;;; VR4300's address translation, whose TLB walk is no body symexec runs):
;;;; when it declares writing the exception place, "it raised" is a trap
;;;; condition (:call-result (raises NAME ARG ...) 1), and every other place
;;;; it declares writing is taken as written with a value of its own. A call
;;;; that reads (by its declaration) a place written since the entry is
;;;; refused, naming the place. An instruction's reads of the exception place
;;;; (DEFEXCEPTIONS :place) are 0: it runs with no exception pending, and each
;;;; call in it that may raise has its row that it does not. A meaning names
;;;; a kept call as (call NAME ARG ...) and its trap as (raises NAME ARG ...),
;;;; each ARG spelled as the instruction computes it, and gives in :clobbers
;;;; the places a call may write that the caller leaves to the function.
;;;;
;;;; Memory. The stores are kept in order. A read of memory is resolved
;;;; against them, the newest first (FN-RESOLVE): a store of the same form
;;;; (WMEM-WRITE for WMEM-READ, MEM-WRITE for MEM-READ, the same byte order),
;;;; the same width and the same address (PROVE-SAME) gives the value read; a
;;;; store proved apart (the distance between the two addresses, modulo their
;;;; views' width, FN-ADDR-VIEW: A64 el0's 39 bits, at least the store's bytes
;;;; and at most the room left by the read's; an access past the view's top
;;;; wraps onto its bottom; views of two widths are not compared) is passed
;;;; over; past them all the read is of the
;;;; memory as it was at the entry. A store that is neither (an address it
;;;; may or may not share, a narrower read inside a wider store) refuses the
;;;; read, and so does a loop's stores (their passes are not kept apart). Refused, naming the word: a word no instruction decodes; a write
;;;; the description does not give (:unknown) or that may raise; an effect
;;;; other than a store; a read of memory that a store before it may or may
;;;; not overlap (below); a call (a jump that writes the link register); a branch
;;;; back but the one loop's; a branch in a delay slot, or one that may
;;;; raise; a write to a register a load still loads (its delay slot), a load
;;;; in flight at the return or at the loop's branch back; field arithmetic whose result could be wider than 1023
;;;; bits (FN-FOLD names the shift count or width: ctil's integers at
;;;; transpile time are 1024 bits); more than 16 paths or 256 steps.
;;;;
;;;; The loop. A branch back to an earlier word H, from the word B, with no
;;;; other branch in H .. B but exits (a conditional branch before B to a word
;;;; after the loop: memcmp's b.ne; one with a delay slot leaves after it, the
;;;; slot run on both sides, before B too), is a loop; the meaning declares it:
;;;;
;;;;   :loop (:pass K :at ((REG E) ...) :stores ((BITS A V [:when TEST]) ...) :exit X [:passes N] [:bound N] [:measure M])
;;;;
;;;; Loops one after another (each header after the one before's last word)
;;;; are declared in order as :loops (SPEC ...), each SPEC as :loop's, its own
;;;; pass variable; after a counted loop (:passes N, its rows proved) its
;;;; pass K is N - 1, from which a later loop's meaning may count (a zero by
;;;; words, then the bytes left). A loop inside or across another is refused.
;;;;
;;;; REG an ABI register name, E its value at H after K passes (K a variable),
;;;; the stores one pass makes, and X: the pass K is the last when X holds.
;;;; Proved by induction, each row under the path's conditions: at the first
;;;; arrival at H each REG is E with K = 0 (loop entry); one pass from H with
;;;; each REG at E(K), for every K, gives E(K + 1), the declared stores, and
;;;; goes back exactly when X(K) does not hold (loop step, stores, goes on).
;;;; Any other place a pass writes is a leaf of its own at H, which no pass
;;;; may read before it writes it (else refused: the place carries a value
;;;; from pass to pass, and :at must name it). After the loop the path goes on
;;;; from B's next word with each REG at E(K + 1), K now the last pass, X(K)
;;;; one of its conditions; the meaning's results may name K. Each exit from
;;;; inside the body is a path of its own from its target, its test true at
;;;; the last pass K and the earlier exits' false, its registers as the pass
;;;; left them there; the loop goes on when no exit's test holds and the
;;;; branch back's does, and its words after an exit run (their traps too)
;;;; where that exit's test is false. Such a loop may leave before N passes:
;;;; :passes N (exactly N) is refused for it; :bound N says at most N (a row
;;;; that N is not 0 and X(N - 1) holds), and serves a loop that reads and
;;;; stores as :passes does (below). An exit may come before one or more
;;;; stores of its pass: those later stores do not run on the exiting pass
;;;; (each earlier pass ran the whole body, so its stores all ran, and each
;;;; pass's reads are apart from every store of every earlier pass); each
;;;; store of the pass runs when no exit before it holds ("loop store J's
;;;; condition" compares that with its :when, T when omitted, and its
;;;; address and value are proved under those conditions), and the path
;;;; after an exit takes :loop when the pass has stores. A loop that
;;;; both reads and stores memory must give :passes N: each read of a pass
;;;; (of the memory as the loop found it, past its own pass's stores, which
;;;; FN-RESOLVE took) is proved apart from each store of every earlier pass,
;;;; a second pass variable K' with K' < K < N (rows "loop read I apart from
;;;; an earlier pass's store J"). A copy's meaning then assumes its two
;;;; ranges apart in the address view (:assume).
;;;;
;;;; Termination. These rows prove partial correctness: where the loop ends,
;;;; it ends as the meaning says, but a loop that never ends is not refuted
;;;; (it would hang where a replacement returns). A counted loop declares
;;;; :passes N, an expression over the arguments alone (one that names K is
;;;; refused), and three rows prove that
;;;; it ends after exactly N passes: N is not 0, X(N - 1) holds, and no X(K)
;;;; holds for K below N - 1. A loop that may leave before its count (an exit
;;;; inside its body, memcmp's) or has no count declares a measure instead,
;;;; :measure M, an expression of K and the arguments taken as a natural
;;;; number below 2^width (the ABI's word): a row proves that M(K + 1) <
;;;; M(K) wherever X(K) does not hold, so M falls on every pass after which
;;;; the loop goes on and the loop ends within M(0) + 1 passes. A loop with
;;;; neither proves partial correctness alone; one whose end depends on memory
;;;; (a string's length, where no NUL may come) has no measure over its
;;;; arguments: its meaning names the same end (the first K with X(K)), and
;;;; its proof stays partial.
;;;;
;;;;   (fn-prove ISA ABI WORDS MEANING :decode DECODE [:org ORG])
;;;;     -> (values VERDICT ROWS)
;;;;
;;;; MEANING is (:args (NAME ...) :results (E ...) [:stores ((BITS A V [:when TEST]) ...)]
;;;; [:loop ...] [:assume (TEST ...)] [:frame N] [:clobbers (NAME ...)]): each NAME the ABI's next integer
;;;; argument register's value at the entry, each TEST of :assume a
;;;; precondition over them (every row is proved where they hold: an aligned
;;;; pointer, for a load that raises on an unaligned one), N the bytes below
;;;; the entry's stack pointer that are the function's own frame (a store
;;;; proved to lie there, in its address's view, is a row "in the frame" and
;;;; is not compared: the memory below the stack pointer is no place the
;;;; caller has; register saves), each E the value of the ABI's next integer result register,
;;;; written in core's vocabulary (memory read in the guest's own form, its
;;;; address as the description computes it). ROWS are (WHAT RESULT) for each
;;;; check, by PROVE-SAME (prove.lisp), on each path under its conditions
;;;; ("path N: " before each when there are several): the loop's rows; each
;;;; word's trap conditions false ("does not raise"); the
;;;; next pc is the link register's value at the entry, in DEFCONTROL's
;;;; :addr-width bits where the pc is that narrow, the link taken as an
;;;; instruction's address (aligned to :insn-bytes, as a call writes it:
;;;; PowerPC's blr clears its low two bits) (the function returns);
;;;; each result is its meaning; the stack pointer and every callee-saved
;;;; register written hold their entry value; the stores outside the loop are
;;;; the meaning's, one for one, but for the function's own frame; a flag or a register of another file written
;;;; is the caller's to keep (as a scratch register is) unless the ABI's
;;;; :callee-saved-bits names it, whose bits then hold their entry value (a
;;;; register written by fields, its value after them all: PowerPC's CR2-CR4); no
;;;; other place is written. VERDICT is :proved when every row is, else the
;;;; first row's verdict that is not (:refuted, with its counterexample,
;;;; :unknown or :unsupported), or :refused with FN-WALK's reason.
;;;;
;;;;   (fn-effect ISA ABI WORDS :decode DECODE [:org ORG])
;;;;     -> (values (:regs ... :others ... :stores ... :next E) nil) or (values nil why)
;;;;
;;;; is the one path of a function with no branch.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(fn-effect fn-prove))

  (defun fn-mem-read-p (x)
    "is X a read of guest memory, (WMEM-READ n a) or (MEM-READ n a)?"
    (and (consp x) (symbolp (car x)) (member (symbol-name (car x)) '("WMEM-READ" "MEM-READ") :test #'string=)))

  (defun fn-reads-memory-p (x)
    (cond ((atom x) nil) ((fn-mem-read-p x) t) (t (or (fn-reads-memory-p (car x)) (fn-reads-memory-p (cdr x))))))

  (defun fn-store-p (key)
    "is the write KEY a store, (:effect WMEM-WRITE) or (:effect MEM-WRITE)?"
    (and (consp key) (eq (car key) :effect) (symbolp (second key))
         (member (symbol-name (second key)) '("WMEM-WRITE" "MEM-WRITE") :test #'string=)))

  (defvar *fn-zero* nil "the register FN-STEP's ISA reads as 0 (its GPR file's :zero, MIPS's r0), or nil")

  (defvar *fn-isa* nil "the ISA FN-STEP runs, whose registers' fields FN-REG-SPAN places (FIELD-POSITION), or nil")

  (defun fn-key (x fields)
    "the place X with its instruction's FIELDS' values in it (a register's number, a field's index)"
    (cond ((and (symbolp x) (assoc x fields)) (cdr (assoc x fields)))
          ((atom x) x)
          ((eq (car x) 'quote) x)
          (t (cons (fn-key (car x) fields) (fn-key (cdr x) fields)))))

  (defun fn-reg-span (place)
    "PLACE as bits of a register of *FN-ISA*: a field (:flag F f [i]) -> (values F pos width), the whole of a file
     of one register (:rf F) -> (values F 0 nil); nil for another place"
    (cond ((null *fn-isa*) nil)
          ((and (consp place) (eq (car place) :rf) (symbolp (second place)) (null (cddr place)))
           (let ((f (core::regs-file *fn-isa* (second place) nil)))
             (and f (null (core::rf-count f)) (values (second place) 0 nil))))
          ((and (consp place) (eq (car place) :flag) (symbolp (second place)))
           (multiple-value-bind (w p) (field-position *fn-isa* place)
             (and (integerp w) (integerp p) (values (second place) p w))))))

  (defun fn-reg-whole (f others)
    "register F after OTHERS' writes of it (newest first, by fields or whole), from its entry value (:rf F)"
    (let ((v (list :rf f)))
      (dolist (o (reverse others) v)
        (multiple-value-bind (g q w) (fn-reg-span (car o))
          (when (and g (core::same-name-p g f))
            (setq v (if w (list 'dpb (cdr o) (list 'byte w q) v) (cdr o))))))))

  (defun fn-reg-read (x others)
    "the value of X (a place FN-REG-SPAN reads) after the writes OTHERS (newest first): the latest write of X
     itself, or of the whole register (its bits); where a write of another field that shares bits with X
     comes after those, the register's every write put in in order over its entry value (FN-REG-WHOLE). A
     field (PowerPC's CR0) and the whole register (mfcr, mtcrf) are two places that hold one value"
    (multiple-value-bind (f p w) (fn-reg-span x)
      (flet ((bits (whole) (if w (list 'ldb (list 'byte w p) whole) whole)))
        (dolist (o others x)
          (multiple-value-bind (g q v) (fn-reg-span (car o))
            (when (and g (core::same-name-p g f))
              (cond ((equal (car o) x) (return (cdr o)))
                    ((null v) (return (bits (cdr o))))
                    ;; another field: past it when it shares no bit with X
                    ((or (null w) (and (< q (+ p w)) (< p (+ q v))))
                     (return (bits (fn-reg-whole f others)))))))))))

  (defun fn-subst (x fields pc bytes regs others &optional nnpc)
    "X, an expression of one instruction's symexec under the state view (*SX-STATE-VIEW*), with its FIELDS'
     values, the pc (the symbol PC) the word's address PC, the next pc ((:slot npc)) the next word's and the
     delayed one (NNPC, DEFCONTROL :nnpc's slot) the word's after, each register (:reg n) the value REGS gives
     it (*FN-ZERO* 0) and each other place the value OTHERS gives it"
    (cond ((and (symbolp x) (assoc x fields)) (cdr (assoc x fields)))
          ((eq x 'pc) pc)
          ((atom x) x)
          ((eq (car x) 'quote) x)
          ((equal x '(:slot npc)) (+ pc bytes))
          ((and nnpc (equal x nnpc)) (+ pc bytes bytes))
          ((eq (car x) :reg)
           (let ((n (fn-subst (second x) fields pc bytes regs others nnpc)))
             (cond ((and (integerp n) (eql n *fn-zero*)) 0)
                   ((integerp n) (let ((v (assoc n regs))) (if v (cdr v) (list :reg n))))
                   (t (list :reg n)))))
          ;; a register of another file, or a field: its number or index from FIELDS, then the latest write of it
          ((member (car x) '(:rf :flag))
           (let ((k (fn-fold (fn-key x fields))))
             (cond ((fn-reg-span k) (fn-reg-read k others))
                   ((assoc k others :test #'equal) (cdr (assoc k others :test #'equal)))
                   (t k))))
          ((assoc x others :test #'equal) (cdr (assoc x others :test #'equal)))
          (t (cons (fn-subst (car x) fields pc bytes regs others nnpc)
                   (fn-subst (cdr x) fields pc bytes regs others nnpc)))))

  ;; the operations FN-FOLD computes when every operand is an integer: core's integer vocabulary
  (defparameter *fn-fold-ops*
    '("+" "-" "*" "LOGAND" "LOGIOR" "LOGXOR" "LOGNOT" "ASH" "INTEGER-LENGTH" "FLOOR" "CEILING" "MOD" "REM"
      "ONES" "WRAP" "SEXT" "ROTL" "ROTR" "MIN" "MAX" "ABS" "LOGCOUNT" "LDB" "LOGBITP" "BSWAP" "CLZ"))

  (defconstant +fn-fold-bits+ 1023
    "the widest integer FN-FOLD computes: ctil's at transpile time are 1024-bit two's complement
     (tools/btil/src/lisp.h), an operation past that an error (builtin.c, CHK-OVF)")

  (defconstant +fn-fold-mask-bits+ 510
    "the widest mask ctil makes at transpile time (builtin.c's LOW-MASK: a byte size past 510 is an error), so
     the widest WRAP, SEXT, LDB, ROTL, ROTR, BSWAP and CLZ that FN-FOLD computes")

  (defvar *fn-fold-refused* nil "why FN-FOLD left an operation of integers uncomputed, or nil")

  (defun fn-fold-past (y)
    "why computing Y, an operation of integers, could stop ctil (a result wider than +FN-FOLD-BITS+, a mask
     wider than +FN-FOLD-MASK-BITS+, a division by zero), its shift count or width named; or nil"
    (let ((name (symbol-name (car y))) (args (cdr y)))
      (flet ((len (v) (if (integerp v) (integer-length v) 0))
             (past (n what) (and (> n +fn-fold-bits+)
                                 (format nil "(~(~A~) ...) ~A: up to ~D bits, past the ~D that are computed"
                                         (car y) what n +fn-fold-bits+)))
             (wide (n what) (and (integerp n) (> n +fn-fold-mask-bits+)
                                 (format nil "(~(~A~) ...) ~A: a mask past the ~D bits that are made"
                                         (car y) what +fn-fold-mask-bits+))))
        (cond ((string= name "ASH")
               (and (integerp (second args)) (> (second args) 0)
                    (past (+ (len (first args)) (second args)) (format nil "by ~D" (second args)))))
              ((string= name "ONES")
               (past (+ (or (first args) 0) (or (second args) 0)) (format nil "of ~D bits" (first args))))
              ((string= name "LDB")
               (or (wide (second (first args)) (format nil "of ~D bits" (second (first args))))
                   (past (third (first args)) (format nil "at ~D" (third (first args))))))
              ((member name '("WRAP" "SEXT" "ROTL" "ROTR" "BSWAP" "CLZ") :test #'string=)
               (wide (first args) (format nil "of width ~D" (first args))))
              ;; the bounds below are ucas's exact ranges over operands of integer-length a, b, ... (x in -2^a ..
              ;; 2^a - 1, every point; PR #2157): a product of any number of factors, the sum of their lengths
              ;; plus one ((-2^a)(-2^b) is 2^(a + b)); a sum or a difference of n operands, the longest plus
              ;; integer-length (n - 1), at least one (a negation's too); a magnitude or a quotient, the
              ;; dividend's plus one (-2^a's magnitude, and its quotient by -1, is 2^a)
              ((string= name "*")
               (past (+ (reduce #'+ (mapcar #'len args)) 1) "of a product"))
              ((member name '("+" "-") :test #'string=)
               (past (+ (reduce #'max (mapcar #'len args) :initial-value 0) (max 1 (integer-length (- (length args) 1))))
                     "of a sum"))
              ((string= name "ABS") (past (+ (len (first args)) 1) "of a magnitude"))
              ((member name '("FLOOR" "CEILING" "MOD" "REM") :test #'string=)
               (if (eql (second args) 0)
                   (format nil "(~(~A~) ...) by zero" (car y))
                   (past (+ (len (first args)) 1) "of a quotient")))
              ((string= name "LOGBITP")
               (and (integerp (first args)) (or (< (first args) 0) (> (first args) +fn-fold-bits+))
                    (format nil "(logbitp ~D ...): no bit of the ~D that are computed" (first args) +fn-fold-bits+)))
              (t nil)))))

  (defun fn-fold (x)
    "X with each operation of *FN-FOLD-OPS* whose operands are integers (LDB's byte specifier of integers)
     computed: the fields' values make most of a description's field arithmetic constant. An operation that
     could stop ctil (FN-FOLD-PAST) is not computed: *FN-FOLD-REFUSED* says which. ONES is computed as
     (ash (lognot (ash -1 n)) pos), whose steps are no wider than its result, and a right shift by more
     than +FN-FOLD-BITS+ as the sign it leaves (ctil's ASH takes no count past 32 bits)"
    (if (or (atom x) (eq (car x) 'quote))
        x
        (let ((y (cons (car x) (mapcar #'fn-fold (cdr x)))))
          (if (and (symbolp (car y)) (member (symbol-name (car y)) *fn-fold-ops* :test #'string=)
                   (every (lambda (a) (or (integerp a)
                                          (and (consp a) (eq (car a) 'byte) (every #'integerp (cdr a)))))
                          (cdr y)))
              (let ((past (fn-fold-past y)) (name (symbol-name (car y))))
                (cond (past (setq *fn-fold-refused* past) y)
                      ((and (string= name "ONES") (<= 1 (length (cdr y)) 2) (>= (second y) 0)
                            (or (null (cddr y)) (>= (third y) 0)))
                       (ash (lognot (ash -1 (second y))) (or (third y) 0)))
                      ((and (string= name "ASH") (< (third y) (- +fn-fold-bits+)))
                       (if (< (second y) 0) -1 0))
                      (t (let ((v (eval y))) (if (integerp v) v y)))))
              y))))

  (defun fn-place-slot (isa place)
    "PLACE, a DEFCONTROL place (accessor cpu), as the state view names it, (:slot s); nil when it is none"
    (and (consp place) (let ((e (assoc (car place) (state-fields isa)))) (and e (list :slot (second e))))))

  (defun fn-control (isa)
    "ISA's control places in the state view: (values nnpc ldr ldv skip): the delayed next pc (DEFCONTROL
     :nnpc), the register and the value of a load in flight (:load-delay), and SKIP, the places a step keeps
     for the next one that this file reads from those three alone (:taken, :delay-state's flag and taken bit,
     the load's :copy). :delay-state's :kind and :target are not skipped: a branch that writes them (a slot of
     another kind) is a place the meaning does not declare"
    (let* ((c (find-control isa nil)) (ld (getf c :load-delay)) (ds (getf c :delay-state)))
      (values (fn-place-slot isa (getf c :nnpc))
              (fn-place-slot isa (getf ld :reg))
              (fn-place-slot isa (getf ld :value))
              (remove nil (mapcar (lambda (p) (fn-place-slot isa p))
                                  (list (getf c :taken) (getf ds :flag) (getf ds :taken) (getf ld :copy)))))))

  (defun fn-addr-view (addr bits)
    "ADDR, an address the description computed, as (values width sum): its view's low WIDTH bits (an outer
     (ldb (byte w 0) sum) or (wrap w sum)) and the sum inside; else BITS, the memory form's, and ADDR"
    (cond ((and (consp addr) (symbolp (car addr)) (string= (symbol-name (car addr)) "LDB")
                (consp (second addr)) (eq (car (second addr)) 'byte) (integerp (second (second addr)))
                (eql (third (second addr)) 0))
           (values (second (second addr)) (third addr)))
          ((and (consp addr) (eq (car addr) 'wrap) (integerp (second addr)))
           (values (second addr) (third addr)))
          (t (values bits addr))))

  (defun fn-apart-test (a an wa b bn wb)
    "the test that the AN bytes at A and the BN bytes at B are apart, or nil when their address views' widths
     WA and WB (FN-ADDR-VIEW: A64 el0's 39 bits, MIPS's 32, else the memory form's) differ: the distance from
     B to A, modulo the views' width, at least BN and at most 2^width - AN. In the view's width an access past
     its top wraps onto its bottom, so one that would not overlap in a wider space is taken as overlapping"
    (and (eql wa wb)
         (let ((d (list 'wrap wa (list '- a b))))
           (list 'and (list '>= d bn) (list '<= d (- (ash 1 wa) an))))))

  (defun fn-apart (a an wa b bn wb isa width &optional assume)
    "are the AN bytes at A and the BN bytes at B apart (FN-APART-TEST) for every value where the tests ASSUME
     hold (PROVE-SAME)?"
    (let ((test (fn-apart-test a an wa b bn wb)))
      (and test
           (eq (first (prove-same (list 'b2i test) 1 :reg-width width :isa isa :assume (and assume (cons 'and assume))
                                  :slots (fn-slots isa a b assume)))
               :proved))))

  (defun fn-resolve (x stores isa width &optional assume)
    "X, before its field arithmetic is computed (so each address keeps its view, FN-ADDR-VIEW), with each read
     of memory resolved against the STORES before it (oldest first; :LOOP a loop's stores; each store with its
     address's view width):
     the newest store of the same form, width and address (proved where the tests ASSUME hold: the path's
     conditions, the meaning's :assume) gives the value read; one proved apart
     is passed over; a read reaches the memory as it was at the entry past them all -> (values x why), WHY
     when a store is neither (or a loop's)"
    (labels ((walk (x)
               (if (or (atom x) (eq (car x) 'quote))
                   x
                   (let ((y (cons (car x) (mapcar #'walk (cdr x)))))
                     (if (fn-mem-read-p y) (read y) y))))
             (read (r)
               (let* ((rname (symbol-name (car r))) (n (second r)) (a (third r)) (order (fourth r))
                      (wname (if (string= rname "WMEM-READ") "WMEM-WRITE" "MEM-WRITE"))
                      (bits (if (string= rname "WMEM-READ") 64 32)))
                 (dolist (s (reverse stores) r)
                   (when (eq s :loop)
                     (return-from fn-resolve
                       (values nil (format nil "a read of ~D bits at ~S after a loop that stores (memory order across passes is not modelled yet)" n (simp a)))))
                   (destructuring-bind (sb sa sv sname sorder sview) s
                     (cond ((and (string= sname wname) (equal sorder order) (eql sb n) (integerp n)
                                 (eq (first (prove-same a sa :reg-width width :isa isa :assume (and assume (cons 'and assume))
                                                        :slots (fn-slots isa a sa assume)))
                                     :proved))
                            (return-from read sv))
                           ((and (integerp n) (integerp sb)
                                 (fn-apart a (floor n 8) (fn-addr-view a bits) sa (floor sb 8) sview isa width assume)))
                           (t (return-from fn-resolve
                                (values nil (format nil "a read of ~D bits at ~S after a store of ~D bits at ~S, neither the same place nor apart (proved): not yet"
                                                    n (simp a) sb sa))))))))))
      (values (walk x) nil)))

  (defun fn-reg-bits (isa abi-name)
    "the bits of ISA's general registers (its :gpr file's), else ABI-NAME's word: the VR4300's 64 under o32's
     32-bit words"
    (let ((g (find :gpr (core::find-regs isa nil) :key #'core::rf-role)))
      ;; the model's width, not the storage's (the MIPS state keeps 64 bits for the R3000A's 32)
      (or (and g (let ((b (let ((*isa-context* isa)) (static-value (core::rf-width g) nil)))) (and (integerp b) b)))
          (abi abi-name :word-bits) 64)))

  (defun fn-exc-place (isa)
    "the place ISA's pending exception goes to (DEFEXCEPTIONS :place), as its description writes it, or nil"
    (let ((tbl (core::find-exceptions isa nil))) (and tbl (core::exct-place tbl))))

  (defun fn-constants (x)
    "X with each symbol that names an integer constant (DEFCONSTANT: PowerPC's +SPR-LR+) its value"
    (cond ((and (symbolp x) x (not (keywordp x)) (not (eq x t)) (boundp x) (constantp x)
                (integerp (symbol-value x)))
           (symbol-value x))
          ((atom x) x)
          ((eq (car x) 'quote) x)
          (t (cons (fn-constants (car x)) (fn-constants (cdr x))))))

  (defun fn-insn-writes (insn fields traps-p exc &optional constants)
    "INSN's writes (GUEST-WRITES, under the state view, its trap conditions split off with TRAPS-P), its body's
     reads of the exception place EXC read as 0: an instruction runs with no exception pending, and a declared
     call in it that may raise has a row that it does not (FN-STEP), so the place still holds 0 after it. With
     CONSTANTS, its body's named constants their values (FN-CONSTANTS), so that a test of a field against one
     folds with the word's FIELDS (mfspr's SPR number against +SPR-LR+)"
    (if (or constants (and exc (fn-tree-has (insn-canon insn) exc)))
        (let ((copy (copy-insn-info insn)) (*insn-canon-memo* (make-hash-table :test 'eq))
              (canon (if exc (subst 0 exc (insn-canon insn) :test #'equal) (insn-canon insn))))
          (setf (gethash copy *insn-canon-memo*) (if constants (fn-constants canon) canon))
          (guest-writes copy fields :traps traps-p))
        (guest-writes insn fields :traps traps-p)))

  (defun fn-lambda-of (f)
    "the (lambda params . body) of the description function F, its declarations and documentation left out,
     or nil (a macro, CL's, core's, isel's, or no definition to read: ECL)"
    (let ((lam (and (symbolp f) (fboundp f) (not (macro-function f))
                    (let ((p (symbol-package f)))
                      (and p (not (member (package-name p) '("COMMON-LISP" "CORE" "ISEL") :test #'string=))))
                    #+ctil (%fn-lambda f) #-ctil nil)))
      ;; ctil's %FN-LAMBDA gives (params . body); a (lambda params . body) is taken too
      (when (and (consp lam) (eq (car lam) 'lambda)) (setq lam (cdr lam)))
      (when (and (consp lam) (listp (car lam))
                 (every #'symbolp (car lam)) (notany (lambda (q) (member q '(&optional &rest &key &aux &body &whole &environment))) (car lam)))
        (let ((body (cdr lam)))
          (loop while (and body (or (stringp (car body)) (and (consp (car body)) (eq (caar body) 'declare))))
                do (pop body))
          (list* 'lambda (car lam) body)))))

  (defun fn-inline-calls (form depth)
    "FORM with each call of a description function of the state (its first parameter CPU) that is no declared
     call (FN-LAMBDA-OF) put in as its body, its parameters bound to the arguments, to DEPTH levels"
    (cond ((or (atom form) (eq (car form) 'quote) (<= depth 0)) form)
          ;; a function of the state (its first parameter CPU), not an accessor (whose is an object)
          ((and (symbolp (car form)) (not (core:find-call (car form))) (fn-lambda-of (car form))
                (= (length (second (fn-lambda-of (car form)))) (length (cdr form)))
                (symbolp (first (second (fn-lambda-of (car form)))))
                (string= (symbol-name (first (second (fn-lambda-of (car form))))) "CPU"))
           (let ((lam (fn-lambda-of (car form))))
             (list* 'let (mapcar #'list (second lam) (mapcar (lambda (a) (fn-inline-calls a depth)) (cdr form)))
                    (mapcar (lambda (b) (fn-inline-calls b (- depth 1))) (cddr lam)))))
          (t (cons (car form) (mapcar (lambda (a) (fn-inline-calls a depth)) (cdr form))))))

  (defun fn-call-inline (isa form)
    "the declared call FORM, (NAME cpu ARG ...), run from its definition under the state view, a branch that
     writes a slot on one side only a trap (as SYMEXEC-TRAPS reads a rare path) -> (values value writes traps
     t), the description functions it calls put in as their bodies (FN-INLINE-CALLS), or nil when its definition
     is not there (ECL) or not described (a write, an effect or a trap it cannot give)"
    (let ((lam (fn-lambda-of (car form))))
      (when lam
        (let ((params (second lam)) (body (mapcar (lambda (b) (fn-inline-calls b 3)) (cddr lam))))
          (when (= (length params) (length (cdr form)))
            (let* ((ctrl (find-control isa nil))
                   (*sx-state-view* t) (*sx-rare-traps* t) (*assume* nil)
                   (*sx-state-fields* (mapcar (lambda (f) (cons (first f) (second f))) (state-fields isa)))
                   (*sx-control* (and (consp (getf ctrl :pc)) (consp (getf ctrl :npc))
                                      (cons (getf ctrl :pc) (getf ctrl :npc))))
                   (f1 (let ((*isa-context* isa)) (canon (list* 'let (mapcar #'list params (cdr form)) body))))
                   (r (catch 'unsupported (multiple-value-bind (v w) (sx f1 nil nil) (list v w)))))
              (unless (eq r :unsupported)
                (let ((traps nil) (writes nil))
                  (dolist (x (second r))
                    (if (and (consp (car x)) (eq (caar x) :effect) (eq (second (car x)) 'trap-cond))
                        (push (if (eq (cdr x) :unknown) :unknown (second (cdr x))) traps)
                        (push x writes)))
                  (unless (or (member :unknown traps)
                              (some (lambda (x) (or (eq (cdr x) :unknown) (and (consp (car x)) (eq (caar x) :effect))))
                                    writes))
                    (values (first r) (reverse writes) (reverse traps) t))))))))))

  (defun fn-state-slot (isa name)
    "the state view's slot of ISA's state field NAME (a declaration's slot, compared by name), or nil"
    (let ((f (find-if (lambda (f) (core::same-name-p (second f) name)) (state-fields isa))))
      (and f (list :slot (second f)))))

  (defun fn-step (isa w pc regs others stores &key decode (width 64) assume)
    "the instruction W at PC of ISA run on REGS and OTHERS (alists: register number or place -> value), after the
     STORES so far -> (values regs others new-stores next why nnext load traps): NEXT the next pc it writes (nil:
     none), WHY a refusal naming the word, NNEXT the delayed next pc (a branch with a delay slot), LOAD
     (register . value) a load whose value lands after the next instruction, TRAPS the conditions under which
     it raises (GUEST-WRITES with :traps: the writes are those when none holds). Each read of memory is
     resolved against STORES (FN-RESOLVE), WIDTH the registers' for its proofs, where the tests ASSUME hold"
    (let* ((control (find-control isa nil))
           (bytes (or (getf control :insn-bytes) 4))
           (gpr (find :gpr (core::find-regs isa nil) :key #'core::rf-role))
           (zero (and gpr (core::rf-zero gpr)))
           (insn (find (funcall decode w) (isa-insns (find-isa isa)) :key #'insn-index)))
      (unless insn
        (return-from fn-step (values nil nil nil nil (format nil "~8,'0X at ~X: no instruction" w pc))))
      (multiple-value-bind (nnpc ldr ldv skip) (fn-control isa)
        (let ((fields (mapcar (lambda (f) (cons (first f) (ldb (byte (third f) (second f)) w))) (insn-fields insn))))
        ;; the writes in the state view; an instruction with a write that view cannot describe (a raise, or a
        ;; store only an aligned address makes) is taken again with its trap conditions split off (GUEST-WRITES
        ;; :traps): its writes when none holds. Not a branch: under :traps, a branch writing a control slot on
        ;; one side only (MIPS's nnpc) is read as a rare path, a trap (SX-LONE-SLOT-WRITES)
        (multiple-value-bind (ws traps)
            (let* ((*sx-state-view* t) (exc (fn-exc-place isa)) (plain (fn-insn-writes insn fields nil exc))
                   ;; a write it cannot describe: taken again with its named constants' values, whose tests of
                   ;; a field then fold (mfspr's SPR number), and taken as that where it then describes them all
                   (folded (and (some (lambda (x) (eq (cdr x) :unknown)) plain) (fn-insn-writes insn fields nil exc t))))
              (when (and folded (notany (lambda (x) (eq (cdr x) :unknown)) folded))
                (setq plain folded))
              (cond ((notany (lambda (x) (eq (cdr x) :unknown)) plain) (values plain nil))
                    ;; a branch with a write it cannot describe (a branch-likely's nullified slot, (:effect
                    ;; nullify)) stays as it is: the write is refused by its name below
                    ((some (lambda (x) (or (equal (car x) '(:place (:slot npc))) (and nnpc (equal (car x) (list :place nnpc)))))
                           plain)
                     (values plain nil))
                    (t (fn-insn-writes insn fields t exc))))
          (let ((seen nil) (new-regs nil) (new-others nil) (new-stores nil) (next nil) (nnext nil)
                (load-reg nil) (load-val nil)
                (call-raw nil) (call-map nil) (call-traps nil) (call-writes nil) (call-others nil))
            (flet ((why (text)
                     (return-from fn-step
                       (values nil nil nil nil (format nil "~8,'0X at ~X (~(~A~)): ~A" w pc (insn-name insn) text))))
                   (sub (e) (let ((*fn-fold-refused* nil) (*fn-zero* zero) (*fn-isa* isa))
                              (multiple-value-bind (r why) (fn-resolve (fn-subst e fields pc bytes regs others nnpc)
                                                                       stores isa width assume)
                                (when why
                                  (return-from fn-step
                                    (values nil nil nil nil (format nil "~8,'0X at ~X (~(~A~)): ~A" w pc (insn-name insn) why))))
                                (let ((v (fn-fold r)))
                                  (when *fn-fold-refused*
                                    (return-from fn-step
                                      (values nil nil nil nil
                                              (format nil "~8,'0X at ~X (~(~A~)): ~A" w pc (insn-name insn) *fn-fold-refused*))))
                                  (simp v))))))
              (dolist (x ws)
                (when (eq (cdr x) :unknown)
                  (why (format nil "its write of ~S is not described" (car x))))
                )
              ;; declared calls (DEFCALL): each run from its definition where that is described (FN-CALL-INLINE),
              ;; else kept as a term of its arguments (:call-result), with a row that it does not raise when it
              ;; declares writing the exception place, and the other places it declares writing taken as written;
              ;; one that reads a place written since the entry (its declaration says what it reads) is refused.
              ;; In the writes each call is a placeholder, its value put in after they are computed
              (let ((k 0) (exc-slot (let ((e (fn-exc-place isa))) (and e (fn-place-slot isa e)))))
                (dolist (x ws)
                  (let ((key (car x)))
                    (when (and (consp key) (eq (car key) :effect) (symbolp (second key)) (core:find-call (second key))
                               (consp (cdr x)) (eq (car (cdr x)) (second key)))
                      (let* ((info (core:find-call (second key))) (raw (cdr x))
                             (ph (intern (format nil "FN-CALL-~D" k) :isel)))
                        (setq k (+ k 1))
                        (dolist (sl (append (core:call-reads-slots info) (core::call-reads-regs info)))
                          (dolist (o others)
                            (let ((pl (car o)))
                              (when (and (consp pl) (member (car pl) '(:slot :rf)) (symbolp (second pl))
                                         (core::same-name-p (second pl) sl))
                                (why (format nil "a call of ~(~A~), which reads ~(~A~), written since the entry: not yet"
                                             (car raw) sl)))))
                          (when (and gpr regs (core::same-name-p (core::rf-name gpr) sl))
                            (why (format nil "a call of ~(~A~), which reads the GPRs, written since the entry: not yet"
                                         (car raw)))))
                        (push (cons raw ph) call-raw)
                        (multiple-value-bind (val cw ctraps ok) (fn-call-inline isa raw)
                          (if ok
                              (progn (push (cons ph (sub val)) call-map)
                                     (setq call-traps (append call-traps (mapcar #'sub ctraps)))
                                     (setq call-writes (append call-writes cw)))
                              (let ((args (mapcar #'sub (cddr raw))))
                                (push (cons ph (list :call-result (cons (car raw) args) (or (core:call-result-bits info) 64)))
                                      call-map)
                                (dolist (sl (core:call-writes-slots info))
                                  (let ((slot (fn-state-slot isa sl)))
                                    (cond ((and exc-slot slot (equal slot exc-slot))
                                           (push (list '/= (list :call-result (list* 'raises (car raw) args) 1) 0) call-traps))
                                          (slot
                                           (push (cons slot (list :call-result (list* 'wrote sl (car raw) args)
                                                                  (let ((f (find (second slot) (state-fields isa) :key #'second)))
                                                                    (if (and f (integerp (cddr f))) (cddr f) 64))))
                                                 call-others)))))
                                (dolist (f (core::call-writes-regs info))
                                  (push (cons (list :rf f :any) (list :call-result (list* 'wrote f (car raw) args) 64))
                                        call-others)))))))))
                ;; the writes with each call a placeholder, the inlined calls' own writes after them
                (setq ws (append (mapcar (lambda (x) (cons (car x) (sublis call-raw (cdr x) :test #'equal)))
                                         (remove-if (lambda (x) (and (consp (car x)) (eq (caar x) :effect)
                                                                     (assoc (cdr x) call-raw :test #'equal)))
                                                    ws))
                                 call-writes)
                      traps (mapcar (lambda (c) (sublis call-raw c :test #'equal)) traps)))
              ;; latest first: a place written twice keeps its latest write; the stores in order
              (dolist (x ws)
                (let ((key (car x)))
                  (cond ((fn-store-p key)
                         (let ((s (cdr x)))
                           (push (list (second s) (sub (third s)) (sub (fourth s)) (symbol-name (first s)) (fifth s)
                                       (fn-addr-view (third s) (if (string= (symbol-name (first s)) "WMEM-WRITE") 64 32)))
                                 new-stores)))
                        ((and (consp key) (eq (car key) :effect))
                         (why (format nil "an effect, ~(~A~), other than a store: a call no DEFCALL declares the effects of"
                                      (second key))))
                        ((member key seen :test #'equal))
                        (t
                         (push key seen)
                         (cond ((eq (car key) :reg)
                                (let ((n (sub (second key))))
                                  (unless (integerp n) (why (format nil "a register write to ~S" key)))
                                  (unless (eql n zero) (push (cons n (sub (cdr x))) new-regs))))
                               ((equal key '(:place (:slot npc))) (setq next (sub (cdr x))))
                               ((and nnpc (equal key (list :place nnpc))) (setq nnext (sub (cdr x))))
                               ((and ldr (equal key (list :place ldr))) (setq load-reg (sub (cdr x))))
                               ((and ldv (equal key (list :place ldv))) (setq load-val (sub (cdr x))))
                               ((and (eq (car key) :place) (member (second key) skip :test #'equal)))
                               ;; a place's numbers and indices from the fields; the place itself is not read
                               ((eq (car key) :place) (push (cons (fn-fold (fn-key (second key) fields)) (sub (cdr x))) new-others))
                               (t (push (cons (fn-fold (fn-key key fields)) (sub (cdr x))) new-others)))))))
              (when (and next nnext)
                (why "it writes the next pc and the delayed one (a slot run on one path only): not yet"))
              (when (and load-reg (not (integerp load-reg)))
                (why (format nil "a load into ~S, no register" load-reg)))
              ;; the calls' values in place of their placeholders; the places opaque calls may write
              (flet ((put (e) (sublis call-map e)))
                (setq new-regs (mapcar (lambda (r) (cons (car r) (put (cdr r)))) new-regs)
                      new-others (append (mapcar (lambda (o) (cons (car o) (put (cdr o)))) new-others) call-others)
                      new-stores (mapcar (lambda (st) (list* (first st) (put (second st)) (put (third st)) (cdddr st)))
                                         new-stores)
                      next (put next) nnext (put nnext) load-val (put load-val)))
              ;; the instruction's writes all read the state before it
              (dolist (r new-regs) (setq regs (cons r (remove (car r) regs :key #'car))))
              (dolist (o new-others) (setq others (cons o (remove (car o) others :key #'car :test #'equal))))
              (values regs others new-stores next nil nnext
                      (and load-reg (not (eql load-reg zero)) (cons load-reg load-val))
                      (append (mapcar (lambda (c) (sublis call-map (sub c))) traps) call-traps)))))))))

  (defun fn-target (next pc bytes &optional (fall (+ pc bytes)))
    "NEXT, an instruction's next pc at PC (FALL: the address that goes on in order), as control: (:fall),
     (:jump target), (:cond test taken not-taken), (:leave next) (an address the function does not give: a
     return, through a register), or (:leave-if test next not-taken) (a conditional return: PowerPC's beqlr)"
    (cond ((null next) (list :fall))
          ((integerp next) (if (= next fall) (list :fall) (list :jump next)))
          ((and (consp next) (eq (car next) 'if) (= (length next) 4) (integerp (third next)) (integerp (fourth next)))
           (list :cond (second next) (third next) (fourth next)))
          ((and (consp next) (eq (car next) 'if) (= (length next) 4) (integerp (fourth next)))
           (list :leave-if (second next) (third next) (fourth next)))
          ((and (consp next) (eq (car next) 'if) (= (length next) 4) (integerp (third next)))
           (list :leave-if (list 'not (second next)) (fourth next) (third next)))
          (t (list :leave next))))

  (defun fn-control-of (next nnext pc bytes)
    "the control of an instruction at PC: its next pc's (FN-TARGET), or its delayed one's, which takes effect
     after the delay slot (the word after the slot going on in order) -> (values control delayed)"
    (if nnext
        (values (fn-target nnext pc bytes (+ pc bytes bytes)) t)
        (values (fn-target next pc bytes) nil)))

  (defun fn-loop-exit (c pc bytes last-pc &optional (fall (+ pc bytes)))
    "the control C of a word at PC inside a loop whose last word is at LAST-PC, as an exit from it: a conditional
     branch to after the loop that otherwise goes on in order at FALL (the word after its delay slot, where it
     has one) -> (values test target), the test under which it leaves; nil for another control"
    (when (eq (first c) :cond)
      (destructuring-bind (test taken not-taken) (cdr c)
        (cond ((and (= not-taken fall) (> taken last-pc)) (values test taken))
              ((and (= taken fall) (> not-taken last-pc)) (values (list 'not test) not-taken))))))

  (defun fn-link-place (isa abi-name)
    "the place of ABI-NAME's link register in the state view: (:reg n) for a general register, (:rf F) for a
     register of its own (PowerPC's LR); (values nil why) when it has none (the return address on the stack)"
    (let ((l (abi abi-name :link)))
      (cond ((position (string l) (abi-isa-names (abi abi-name :isa) :gprs) :test #'string-equal)
             (list :reg (abi-reg-number abi-name l)))
            ((let ((f (and (not (eq l :stack)) (core::regs-file isa l nil))))
               (and f (null (core::rf-count f)) (list :rf (core::rf-name f)))))
            (t (values nil (format nil "the ABI ~(~A~)'s link, ~(~A~), is no register of the ISA: not yet" abi-name l))))))

  (defun fn-wrote-link-p (link r o regs others)
    "did a word whose writes left R and O (from REGS and OTHERS) write the place LINK (FN-LINK-PLACE)?"
    (if (eq (car link) :reg)
        (not (eq (assoc (second link) r) (assoc (second link) regs)))
        (not (eq (assoc link o :test #'equal) (assoc link others :test #'equal)))))

  (defun fn-loop-of (isa abi-name words org decode)
    "the loops of WORDS, one after another: (values header back-edge delayed why loops), the first's as word
     indices (DELAYED: its branch back has a delay slot, the word after it, which each pass runs) and LOOPS
     every one's ((header back-edge delayed) ...) in order; (values nil nil nil) when there is none, or (values
     nil nil nil why): a call (a jump that writes ABI-NAME's link register), a branch back whose loop is not
     one straight run of words, or a loop inside or across another"
    (let* ((bytes (or (getf (find-control isa nil) :insn-bytes) 4)) (back nil) (delayed nil) (n (length words))
           (loops nil))
      (multiple-value-bind (lr why) (fn-link-place isa abi-name)
        (unless lr (return-from fn-loop-of (values nil nil nil why))))
      (loop with lr = (fn-link-place isa abi-name)
            for w in words for k from 0 for pc = (+ org (* k bytes))
            do (multiple-value-bind (r o st next why nnext) (fn-step isa w pc nil nil nil :decode decode)
                 (declare (ignore st))
                 (when why (return-from fn-loop-of (values nil nil nil why)))
                 (multiple-value-bind (c d) (fn-control-of next nnext pc bytes)
                   (when (and (eq (first c) :jump) (fn-wrote-link-p lr r o nil nil))
                     (return-from fn-loop-of
                       (values nil nil nil (format nil "~8,'0X at ~X: a call to ~X (it writes the link register): not a leaf"
                                                   w pc (second c)))))
                   (dolist (to (case (first c) (:jump (list (second c))) (:cond (cddr c))))
                     (when (<= to pc)
                       (unless (and (>= to org) (zerop (mod (- to org) bytes)))
                         (return-from fn-loop-of (values nil nil nil (format nil "a branch back to ~X, no word's start" to))))
                       ;; a loop starts after the one before it ends (its branch back's delay slot too)
                       (let ((prev (car loops)))
                         (when (and prev (<= (floor (- to org) bytes) (+ (second prev) (if (third prev) 1 0))))
                           (return-from fn-loop-of
                             (values nil nil nil (format nil "a branch back at ~X into or across the loop of ~X to ~X: not yet"
                                                         pc (+ org (* bytes (first prev))) (+ org (* bytes (second prev))))))))
                       (push (list (floor (- to org) bytes) k d) loops))))))
      (setq loops (reverse loops))
      (dolist (lp loops)
       (setq back (cons (first lp) (second lp)) delayed (third lp))
        (when (>= (+ (cdr back) (if delayed 1 0)) n)
          (return-from fn-loop-of (values nil nil nil (format nil "the loop's branch back at ~X has no delay slot word"
                                                             (+ org (* bytes (cdr back)))))))
        ;; the loop's words run straight: no other branch in them, nor in the branch back's delay slot, but an
        ;; exit (FN-LOOP-EXIT) before the branch back to a word after the loop, its delay slot (MIPS) before the
        ;; branch back too
        (loop with last-pc = (+ org (* bytes (+ (cdr back) (if delayed 1 0))))
              for k from (car back) to (+ (cdr back) (if delayed 1 0)) for pc = (+ org (* k bytes))
              unless (= k (cdr back))
                do (multiple-value-bind (r o st next why nnext) (fn-step isa (nth k words) pc nil nil nil :decode decode)
                     (declare (ignore r o st why))
                     (unless (or (eq (first (fn-control-of next nnext pc bytes)) :fall)
                                 (and (< (+ k (if nnext 1 0)) (cdr back))
                                      (multiple-value-bind (test to)
                                          (fn-loop-exit (fn-control-of next nnext pc bytes) pc bytes last-pc
                                                        (+ pc (* bytes (if nnext 2 1))))
                                        (and test (< to (+ org (* bytes n))) (zerop (mod (- to org) bytes))))))
                       (return-from fn-loop-of
                         (values nil nil nil (format nil "a branch at ~X inside the loop of ~X to ~X: not yet"
                                                     pc (+ org (* bytes (car back))) (+ org (* bytes (cdr back))))))))))
      (if loops
          (values (first (first loops)) (second (first loops)) (third (first loops)) nil loops)
          (values nil nil nil))))

  (defun fn-reads (x)
    "the reads of memory in X, each once"
    (let ((out nil))
      (labels ((walk (x) (cond ((atom x))
                               ((eq (car x) 'quote))
                               ((fn-mem-read-p x) (pushnew x out :test #'equal) (walk (cdr x)))
                               (t (walk (car x)) (walk (cdr x))))))
        (walk x))
      (reverse out)))

  (defun fn-tree-has (x leaf)
    (cond ((equal x leaf) t) ((atom x) nil) (t (or (fn-tree-has (car x) leaf) (fn-tree-has (cdr x) leaf)))))

  (defun fn-slots (isa &rest xs)
    "the (:slot name) leaves of XS with their widths: the ISA's state fields' (STATE-FIELDS: (accessor slot .
     bits)), 64 for the ones this file makes"
    (let ((names nil) (fields (mapcar (lambda (f) (cons (second f) (cddr f))) (state-fields isa))))
      (labels ((walk (x) (cond ((atom x))
                               ((and (eq (car x) :slot) (symbolp (second x))) (pushnew (second x) names))
                               (t (walk (car x)) (walk (cdr x))))))
        (dolist (x xs) (walk x)))
      (mapcar (lambda (n) (cons n (let ((f (assoc n fields))) (if (and f (integerp (cdr f))) (cdr f) 64)))) names)))

  (defun fn-loop-specs (meaning)
    "MEANING's loops, in order: its :loops, or its one :loop"
    (or (getf meaning :loops) (and (getf meaning :loop) (list (getf meaning :loop)))))

  (defun fn-pass-slot (i)
    "the leaf of the I-th loop's pass variable: (:slot fn-pass) for the first, (:slot fn-pass-I) after it"
    (list :slot (if (= i 0) 'fn-pass (intern (format nil "FN-PASS-~D" i) :isel))))

  (defun fn-pass-env (meaning)
    "each of MEANING's loops' pass variable -> its leaf (FN-PASS-SLOT)"
    (loop for sp in (fn-loop-specs meaning) for i from 0
          when (getf sp :pass) collect (cons (getf sp :pass) (fn-pass-slot i))))

  (defun fn-walk (isa abi-name words meaning &key decode (org 0) (max 256) (paths-max 16))
    "the paths of the leaf function WORDS from its entry (the header): (values paths why), each path a plist
     (:conds (test ...) :regs alist :others alist :stores list :next e :rows loop-rows :traps ((pc test) ...))"
    (let* ((bytes (or (getf (find-control isa nil) :insn-bytes) 4))
           (n (length words)) (done nil)
           (lr (fn-link-place isa abi-name))
           (env (append (loop for a in (getf meaning :args) for r in (abi-args abi-name :int)
                              collect (cons a (list :reg (abi-reg-number abi-name r))))
                        ;; every loop's pass variable: a later loop's meaning may name an earlier one's last pass
                        (fn-pass-env meaning)))
           (assume (mapcar (lambda (a) (sublis env a)) (getf meaning :assume)))
           (specs (fn-loop-specs meaning))
           (loop-spec (first specs))
           (pass (fn-pass-slot 0))
           (width (or (abi abi-name :word-bits) 64))
           (rwidth (fn-reg-bits isa abi-name)))
      (multiple-value-bind (head back delayed why loops) (fn-loop-of isa abi-name words org decode)
        (when why (return-from fn-walk (values nil why)))
        (when (and head (null loop-spec))
          (return-from fn-walk (values nil (format nil "a loop from ~X to ~X, and the meaning declares none"
                                                   (+ org (* bytes head)) (+ org (* bytes back))))))
        (when (/= (length loops) (length specs))
          (return-from fn-walk (values nil (format nil "~D loops, the meaning declares ~D" (length loops) (length specs)))))
        (labels ((at-k (e k) (sublis (cons (cons (getf loop-spec :pass) k) env) e))
                 (prove (a b conds)
                   (let ((all (append conds assume)))
                     (prove-same a b :reg-width rwidth :isa isa :assume (and all (cons 'and all))
                                     :slots (fn-slots isa a b all))))
                 (exec (k regs others stores pl conds)
                   ;; the word K, then the value of the load in flight PL (register . value), which the word read
                   ;; as it was -> (values regs others new-stores next nnext load traps called)
                   (let ((pc (+ org (* k bytes))))
                     (multiple-value-bind (r o st next why nnext load traps) (fn-step isa (nth k words) pc regs others stores
                                                                                      :decode decode :width rwidth
                                                                                      :assume (append conds assume))
                       (when why (return-from fn-walk (values nil why)))
                       (let ((called (fn-wrote-link-p lr r o regs others)))
                         (when pl
                           (unless (eq (assoc (car pl) r) (assoc (car pl) regs))
                             (return-from fn-walk
                               (values nil (format nil "~8,'0X at ~X writes R~D, which the load before it still loads (its delay slot): not yet"
                                                   (nth k words) pc (car pl)))))
                           (setq r (cons (cons (car pl) (cdr pl)) (remove (car pl) r :key #'car))))
                         (values r o st next nnext load (mapcar (lambda (c) (list pc c)) traps) called)))))
                 (run-body (regs others stores conds)
                   ;; the loop's words once, from the header: (values regs others stores continue traps exits
                   ;; st-conds read-negs), the continue test false where an exit (FN-LOOP-EXIT) leaves, each
                   ;; exit (test target regs others negs nstores) at its word, NEGS the tests of the exits
                   ;; before it, false there, as they are for the words, stores, reads and traps after them
                   (let ((st nil) (st-conds nil) (cont nil) (pl nil) (pb nil) (tr nil) (exits nil) (negs nil) (pend nil)
                         (pre-reads (fn-reads (append (mapcar #'cdr regs) (mapcar #'cdr others))))
                         (read-negs nil)
                         (last (+ back (if delayed 1 0))) (hpc (+ org (* bytes head))))
                     (loop for k from head to last
                           do (multiple-value-bind (r o s next nnext load traps) (exec k regs others (append stores st) pl
                                                                                       (append conds negs))
                                (dolist (rd (fn-reads (list (remove-if (lambda (x) (member x regs :test #'eq)) r)
                                                            (remove-if (lambda (x) (member x others :test #'eq)) o)
                                                            s next nnext load traps)))
                                  (unless (or (member rd pre-reads :test #'equal) (assoc rd read-negs :test #'equal))
                                    (push (cons rd negs) read-negs)))
                                (when s
                                  (setq st-conds (append st-conds (make-list (length s) :initial-element negs))))
                                (setq regs r others o st (append st s) pl load
                                      tr (append tr (if negs
                                                        (mapcar (lambda (tp) (list (first tp) (cons 'and (append negs (list (second tp))))))
                                                                traps)
                                                        traps)))
                                ;; an exit with a delay slot leaves after its slot, which runs on both sides
                                (when pend
                                  (when pl
                                    (return-from fn-walk
                                      (values nil (format nil "a load in flight at the loop's exit after ~X: not yet"
                                                          (+ org (* k bytes))))))
                                  (push (list (first pend) (second pend) regs others negs (length st)) exits)
                                  (setq negs (append negs (list (list 'not (first pend)))) pend nil))
                                (cond ((< k back)
                                       (multiple-value-bind (test to)
                                           (fn-loop-exit (fn-control-of next nnext (+ org (* k bytes)) bytes) (+ org (* k bytes)) bytes
                                                         (+ org (* bytes last)) (+ org (* bytes (+ k (if nnext 2 1)))))
                                         (cond ((null test))
                                               (nnext (setq pend (list test to)))
                                               (t
                                                (when pl
                                                  (return-from fn-walk
                                                    (values nil (format nil "a load in flight at the loop's exit at ~X: not yet"
                                                                        (+ org (* k bytes))))))
                                                (push (list test to regs others negs (length st)) exits)
                                                (setq negs (append negs (list (list 'not test))))))))
                                      ((= k back)
                                       (let ((c (fn-control-of next nnext (+ org (* k bytes)) bytes)))
                                         (unless (eq (first c) :cond)
                                           (return-from fn-walk
                                             (values nil (format nil "the loop's branch back at ~X is not conditional"
                                                                 (+ org (* k bytes))))))
                                         (setq pb c)))
                                      ((and (= k last) delayed)))
                                (when (and (= k last) pb)
                                  (setq cont (cond ((eql (third pb) hpc) (second pb))
                                                   ((eql (fourth pb) hpc) (list 'not (second pb)))
                                                   (t (return-from fn-walk
                                                        (values nil (format nil "the loop's branch back does not go to ~X" hpc)))))))))
                     (when pl
                       (return-from fn-walk (values nil "a load in flight at the loop's branch back: not yet")))
                     (values regs others st (if negs (cons 'and (append negs (list cont))) cont) tr (reverse exits)
                             st-conds (reverse read-negs))))
                 (run-loop (regs others stores conds)
                   ;; the loop by induction on the passes done, K (the header)
                   (let* ((at (mapcar (lambda (x) (cons (abi-reg-number abi-name (first x)) (second x)))
                                      (getf loop-spec :at)))
                          (names (mapcar (lambda (x) (cons (abi-reg-number abi-name (first x)) (first x)))
                                         (getf loop-spec :at)))
                          (k1 (list 'wrap width (list '+ pass 1)))
                          (rows nil) (carry nil))
                     (dolist (a at)
                       (push (list (format nil "loop entry ~(~A~)" (cdr (assoc (car a) names)))
                                   (prove (or (cdr (assoc (car a) regs)) (list :reg (car a))) (at-k (cdr a) 0) conds))
                             rows))
                     ;; the header after K passes: the :at registers their meaning, every other place the body
                     ;; writes a leaf of its own, which no pass may read before writing it
                     (multiple-value-bind (r1 o1) (run-body regs others stores conds)
                       (dolist (x r1)
                         (unless (or (assoc (car x) at) (equal (cdr x) (cdr (assoc (car x) regs))))
                           (push (cons (car x) (list :slot (intern (format nil "FN-CARRY-R~D" (car x)) :isel))) carry)))
                       (loop for x in o1 for i from 0
                             unless (equal (cdr x) (cdr (assoc (car x) others :test #'equal)))
                               do (push (cons (car x) (list :slot (intern (format nil "FN-CARRY-P~D" i) :isel))) carry)))
                     (let ((hregs (append (mapcar (lambda (a) (cons (car a) (at-k (cdr a) pass))) at)
                                          (remove-if-not #'integerp carry :key #'car)
                                          (remove-if (lambda (x) (or (assoc (car x) at) (assoc (car x) carry))) regs)))
                           (hothers (append (remove-if #'integerp carry :key #'car)
                                            (remove-if (lambda (x) (assoc (car x) carry :test #'equal)) others))))
                       (multiple-value-bind (r2 o2 st2 cont traps exits st-conds read-negs) (run-body hregs hothers stores conds)
                         (when (and exits (getf loop-spec :passes))
                           (return-from fn-walk
                             (values nil "a loop that leaves from inside its body runs at most N passes, not N: :passes N says exactly N")))
                         (let ((outs (append (mapcar (lambda (a) (cdr (assoc (car a) r2))) at) st2 (list cont)
                                             (mapcar #'second traps)
                                             ;; an exit's test; the registers and places it leaves the path after the loop
                                             ;; may hold a carried value (a flag the last pass set), a leaf of its own there:
                                             ;; any value, so a proof that needs it fails
                                             (mapcar #'first exits))))
                           (dolist (c carry)
                             (when (fn-tree-has outs (cdr c))
                               (return-from fn-walk
                                 (values nil (format nil "~S carries a value from one pass to the next; the loop's :at does not name it"
                                                     (if (integerp (car c)) (list :reg (car c)) (car c))))))))
                         ;; a loop that reads and stores: each pass's reads (of the memory as the loop found it, those
                         ;; its own pass did not store, where no exit before the read held) apart from every earlier
                         ;; pass's stores (which ran the whole body), K' < K < N
                         (let ((reads (fn-reads (append (mapcar #'cdr r2) (mapcar #'cdr o2) st2 (list cont)
                                                        (mapcar #'second traps) (mapcar #'first exits)
                                                        (mapcar (lambda (e) (mapcar #'cdr (third e))) exits)
                                                        (mapcar (lambda (e) (mapcar #'cdr (fourth e))) exits)))))
                           (when (and st2 reads)
                             (let ((nn (or (getf loop-spec :passes) (getf loop-spec :bound))) (pass2 (list :slot 'fn-pass2)))
                               (when (or (null nn) (fn-tree-has nn (getf loop-spec :pass)))
                                 (return-from fn-walk
                                   (values nil "a loop that reads and stores memory needs :passes N or :bound N over the arguments (each pass's reads kept apart from the earlier passes' stores, K' < K < N)")))
                               (setq nn (sublis env nn))
                               (loop for r in reads for i from 0
                                     do (loop for st in st2 for j from 0
                                              do (let* ((bits (if (string= (symbol-name (car r)) "WMEM-READ") 64 32))
                                                        (r-negs (cdr (assoc r read-negs :test #'equal)))
                                                        (test (fn-apart-test (third r) (floor (second r) 8)
                                                                             (fn-addr-view (third r) bits)
                                                                             (subst pass2 pass (second st) :test #'equal)
                                                                             (floor (first st) 8) (sixth st))))
                                                   (push (list (format nil "loop read ~D apart from an earlier pass's store ~D" i j)
                                                               (if test
                                                                   (prove (list 'b2i test) 1
                                                                          (append conds r-negs (list (list '< pass2 pass) (list '< pass nn))))
                                                                   (list :refuted "the read's and the store's address views differ")))
                                                         rows)))))))
                         (let ((step-conds (append conds (mapcar (lambda (e) (list 'not (first e))) exits))))
                           (dolist (a at)
                             (push (list (format nil "loop step ~(~A~)" (cdr (assoc (car a) names)))
                                         (prove (or (cdr (assoc (car a) r2)) (list :reg (car a))) (at-k (cdr a) k1) step-conds))
                                   rows)))
                         (let ((want (getf loop-spec :stores)))
                           (if (/= (length st2) (length want))
                               (push (list "loop stores" (list :refuted (format nil "~D stores a pass, the meaning has ~D"
                                                                                (length st2) (length want))))
                                     rows)
                               (flet ((cond-i (c) (cond ((eq c t) 1) ((null c) 0) (t (list 'b2i c)))))
                                 (loop for g in st2 for sc-negs in st-conds for m in want for i from 0
                                       do (if (/= (first g) (first m))
                                              (push (list (format nil "loop store ~D" i)
                                                          (list :refuted (format nil "~D bits, the meaning's ~D" (first g) (first m))))
                                                    rows)
                                              (let* ((has-when (member :when (cdddr m)))
                                                     (want-cond (if has-when (getf (cdddr m) :when) t))
                                                     (actual-cond (cond ((null sc-negs) t)
                                                                        ((null (cdr sc-negs)) (car sc-negs))
                                                                        (t (cons 'and sc-negs))))
                                                     (st-conds-list (append conds sc-negs)))
                                                (when (or sc-negs has-when)
                                                  (push (list (format nil "loop store ~D's condition" i)
                                                              (prove (cond-i actual-cond)
                                                                     (cond-i (if has-when (at-k want-cond pass) t))
                                                                     conds))
                                                        rows))
                                                (push (list (format nil "loop store ~D's address" i)
                                                            (prove (second g) (at-k (second m) pass) st-conds-list)) rows)
                                                (push (list (format nil "loop store ~D's value" i)
                                                            (prove (list 'wrap (first g) (third g))
                                                                   (list 'wrap (first g) (at-k (third m) pass)) st-conds-list))
                                                      rows)))))))
                         (dolist (tp traps)
                           (push (list (format nil "loop: ~X does not raise" (first tp))
                                       (prove (list 'b2i (second tp)) 0 conds))
                                 rows))
                         (push (list "loop goes on unless its exit holds"
                                     (prove (list 'b2i cont) (list 'b2i (list 'not (at-k (getf loop-spec :exit) pass))) conds))
                               rows)
                         ;; termination by a measure (:measure M): M(K), a natural number below 2^width, falls on every
                         ;; pass after which the loop goes on, so the loop ends within M(0) + 1 passes
                         (let ((mm (getf loop-spec :measure)))
                           (when mm
                             (let ((m0 (list 'wrap width (at-k mm pass))) (m1 (list 'wrap width (at-k mm k1))))
                               (push (list "loop's measure falls on each pass it goes on"
                                           (prove (list 'b2i (list 'or (at-k (getf loop-spec :exit) pass) (list '< m1 m0))) 1
                                                  conds))
                                     rows))))
                         ;; a bound (:bound N): the loop runs at least once (N /= 0) and ends by pass N - 1 (it stops at
                         ;; the first K with X(K)), so it runs at most N passes
                         (let ((nb (getf loop-spec :bound)))
                           (when nb
                             (when (fn-tree-has nb (getf loop-spec :pass))
                               (return-from fn-walk
                                 (values nil (format nil "the loop's :bound ~S names its pass variable ~(~A~): N depends on the arguments alone"
                                                     nb (getf loop-spec :pass)))))
                             (let* ((nb (sublis env nb))
                                    (end (prove (list 'b2i (at-k (getf loop-spec :exit) (list 'wrap width (list '- nb 1))))
                                                1 conds)))
                               (push (list "loop ends by pass N - 1"
                                           (if (eq (first end) :proved)
                                               (prove (list 'b2i (list '/= nb 0)) 1 conds)
                                               end))
                                     rows))))
                         ;; termination: the loop runs N passes, its exit at N - 1 and at none before
                         (let ((nn (getf loop-spec :passes)))
                           (when nn
                             (when (fn-tree-has nn (getf loop-spec :pass))
                               (return-from fn-walk
                                 (values nil (format nil "the loop's :passes ~S names its pass variable ~(~A~): N depends on the arguments alone"
                                                     nn (getf loop-spec :pass)))))
                             (let* ((nn (sublis env nn)) (last (list 'wrap width (list '- nn 1)))
                                    (x (getf loop-spec :exit)))
                               (push (list "loop runs at least once" (prove (list 'b2i (list '/= nn 0)) 1 conds)) rows)
                               (push (list "loop ends at pass N - 1" (prove (list 'b2i (at-k x last)) 1 conds)) rows)
                               (push (list "loop ends at no pass before N - 1"
                                           (prove (list 'b2i (list 'or (list '>= pass last) (list 'not (at-k x pass)))) 1 conds))
                                     rows))))
                         ;; after the loop: the pass K the last, the :at registers at K + 1; each exit from inside the
                         ;; body (target regs others conds), the pass K the last there too, its test true and the
                         ;; earlier exits' false
                         (values (append (mapcar (lambda (a) (cons (car a) (at-k (cdr a) k1))) at)
                                         (remove-if (lambda (x) (assoc (car x) at)) r2))
                                 o2
                                 (append conds (mapcar (lambda (e) (list 'not (first e))) exits)
                                         (list (at-k (getf loop-spec :exit) pass))
                                         ;; a counted loop's last pass is N - 1 (its rows prove it): a later loop's
                                         ;; meaning may count from there
                                         (let ((nn (getf loop-spec :passes)))
                                           (and nn (null exits)
                                                (list (list '= pass (list 'wrap width (list '- (sublis env nn) 1)))))))
                                 (reverse rows)
                                 st2
                                 (mapcar (lambda (e) (list (second e) (third e) (fourth e)
                                                           (append conds (fifth e) (list (first e)))))
                                         exits)))))))
          ;; a path: index, registers, other places, stores (in order, :LOOP where a loop stored), conditions, the
          ;; loop's rows, steps, PL (a load in flight), PB (a branch taking effect after this word, its delay
          ;; slot: (control . called)), TRAPS ((pc test) ...)
          (let ((todo (list (list :k 0 :regs nil :others nil :stores nil :conds nil :rows nil :steps 0
                                  :pl nil :pb nil :traps nil))))
            (loop while todo
                  do (let* ((p (pop todo))
                            (k (getf p :k)) (regs (getf p :regs)) (others (getf p :others)) (stores (getf p :stores))
                            (conds (getf p :conds)) (rows (getf p :rows)) (steps (getf p :steps))
                            (pl (getf p :pl)) (pb (getf p :pb)) (traps (getf p :traps)))
                       (loop
                         (when (>= steps max) (return-from fn-walk (values nil (format nil "no return in ~D steps" max))))
                         (when (or (< k 0) (>= k n))
                           (return-from fn-walk (values nil (format nil "a path runs to ~X, past the words" (+ org (* k bytes))))))
                         (if (let ((li (position k loops :key #'first)))
                               ;; a loop's header: the loop's words, its meaning and its pass variable
                               (when li
                                 (setq head (first (nth li loops)) back (second (nth li loops)) delayed (third (nth li loops))
                                       loop-spec (nth li specs) pass (fn-pass-slot li)))
                               li)
                             (progn
                               (when (or pl pb)
                                 (return-from fn-walk (values nil "a load or a branch in flight at the loop's header: not yet")))
                               (multiple-value-bind (r o c lrows lst exits) (run-loop regs others stores conds)
                                 ;; each exit from inside the loop's body a path of its own, from its target
                                 (dolist (e exits)
                                   (when (>= (+ (length done) (length todo)) paths-max)
                                     (return-from fn-walk (values nil (format nil "more than ~D paths" paths-max))))
                                   (push (list :k (floor (- (first e) org) bytes) :regs (second e) :others (third e)
                                               :stores (if lst (append stores (list :loop)) stores) :conds (fourth e)
                                               :rows (append rows lrows)
                                               :steps (+ steps 1) :pl nil :pb nil :traps traps)
                                         todo))
                                 ;; the loop's stores, in their place: a read after them is refused
                                 (when lst (setq stores (append stores (list :loop))))
                                 (setq regs r others o conds c rows (append rows lrows)
                                       k (+ back (if delayed 2 1)) steps (+ steps 1))))
                             (let ((pc (+ org (* k bytes))))
                               (multiple-value-bind (r o st next nnext load tr called)
                                   (exec k regs others stores pl conds)
                                 (setq regs r others o stores (append stores st) steps (+ steps 1)
                                       pl load traps (append traps tr))
                                 (let ((c nil))
                                   (cond (pb
                                          (when (or next nnext)
                                            (return-from fn-walk
                                              (values nil (format nil "~8,'0X at ~X: a branch or a jump in a delay slot (undefined on MIPS)"
                                                                  (nth k words) pc))))
                                          (setq c (car pb) called (cdr pb) pb nil))
                                         (nnext (setq pb (cons (fn-control-of nil nnext pc bytes) called)))
                                         (t (setq c (fn-target next pc bytes))))
                                   (flet ((index (to)
                                            (unless (and (> to pc) (zerop (mod (- to org) bytes)))
                                              (return-from fn-walk (values nil (format nil "a branch at ~X to ~X: not a forward one to a word" pc to))))
                                            (floor (- to org) bytes)))
                                     (if (null c)
                                         (setq k (+ k 1))   ; the delay slot is next
                                         (ecase (first c)
                                           (:fall (setq k (+ k 1)))
                                           (:jump
                                            ;; a jump that writes the link register is a call
                                            (when called
                                              (return-from fn-walk
                                                (values nil (format nil "a call to ~X at ~X (it writes the link register): not a leaf"
                                                                    (second c) pc))))
                                            (setq k (index (second c))))
                                           (:cond
                                            (when (>= (+ (length done) (length todo)) paths-max)
                                              (return-from fn-walk (values nil (format nil "more than ~D paths" paths-max))))
                                            (push (list :k (index (fourth c)) :regs regs :others others :stores stores
                                                        :conds (append conds (list (list 'not (second c)))) :rows rows
                                                        :steps steps :pl pl :pb nil :traps traps)
                                                  todo)
                                            (setq conds (append conds (list (second c))) k (index (third c))))
                                           (:leave-if
                                            ;; a conditional return: the path that takes it leaves, the other goes on
                                            (when called
                                              (return-from fn-walk
                                                (values nil (format nil "a call through a register at ~X (it writes the link register): not a leaf" pc))))
                                            (when pl
                                              (return-from fn-walk
                                                (values nil (format nil "a load into R~D still in flight at the return at ~X: not yet"
                                                                    (car pl) pc))))
                                            (when (>= (+ (length done) (length todo)) paths-max)
                                              (return-from fn-walk (values nil (format nil "more than ~D paths" paths-max))))
                                            (push (list :conds (append conds (list (second c))) :regs regs :others others
                                                        :stores stores :next (third c) :rows rows :traps traps)
                                                  done)
                                            (setq conds (append conds (list (list 'not (second c)))) k (index (fourth c))))
                                           (:leave
                                            (when pl
                                              (return-from fn-walk
                                                (values nil (format nil "a load into R~D still in flight at the return at ~X: not yet"
                                                                    (car pl) pc))))
                                            (push (list :conds conds :regs regs :others others :stores stores :next (second c)
                                                        :rows rows :traps traps)
                                                  done)
                                            (return))))))))))))
            (values (reverse done) nil))))))

  (defun fn-kept (abi-name place)
    "what ABI ABI-NAME keeps of PLACE across a call: nil (the caller's to keep: a flag or a register of
     another file that :callee-saved-bits does not name), ((lsb width) ...) (the bits it names), or :none
     (PLACE is no flag or register: the ABI says nothing of it)"
    (let ((file (cond ((and (consp place) (eq (car place) :flag) (symbolp (second place))) (second place))
                      ((and (consp place) (eq (car place) :rf) (symbolp (second place))) (second place))))
          (n (and (consp place) (eq (car place) :rf) (third place))))
      (if (null file)
          :none
          (loop for (f first last lsb width) in (abi abi-name :callee-saved-bits)
                when (and (string= (symbol-name f) (symbol-name file))
                          (or (null n) (and (integerp n) (<= first n last))))
                  collect (list lsb width)))))

  (defun fn-effect (isa abi-name words &key decode (org 0) (max 256))
    "the effect of the straight-line leaf function WORDS of ISA under the ABI ABI-NAME from its entry at ORG
     (the header), or (values nil why)"
    (multiple-value-bind (paths why) (fn-walk isa abi-name words nil :decode decode :org org :max max)
      (cond (why (values nil why))
            ((cdr paths) (values nil (format nil "~D paths (it branches): FN-PROVE takes them" (length paths))))
            (t (let ((p (first paths)))
                 (values (list :regs (sort (copy-list (getf p :regs)) #'< :key #'car) :others (getf p :others)
                               :stores (remove :loop (getf p :stores)) :next (getf p :next))
                         nil))))))

  (defun fn-meaning-calls (e)
    "E, a meaning's expression, with each (call NAME ARG ...) the term FN-STEP keeps for a declared call it
     does not run, (:call-result (NAME ARG ...) bits), and each (raises NAME ARG ...) its condition that it
     raised; each ARG computed as FN-STEP computes them (FN-FOLD, SIMP)"
    (cond ((atom e) e)
          ((eq (car e) 'quote) e)
          ((and (symbolp (car e)) (member (symbol-name (car e)) '("CALL" "RAISES") :test #'string=)
                (symbolp (second e)) (core:find-call (second e)))
           (let* ((info (core:find-call (second e)))
                  (name (core:call-name info))
                  (args (mapcar (lambda (a) (simp (fn-fold (fn-meaning-calls a)))) (cddr e))))
             (if (string= (symbol-name (car e)) "CALL")
                 (list :call-result (cons name args) (or (core:call-result-bits info) 64))
                 (list '/= (list :call-result (list* 'raises name args) 1) 0))))
          (t (cons (fn-meaning-calls (car e)) (fn-meaning-calls (cdr e))))))

  (defun fn-prove (isa abi-name words meaning &key decode (org 0))
    "(values verdict rows): is the leaf function WORDS of ISA under the ABI ABI-NAME equal to MEANING? (the header)"
    (let ((args (getf meaning :args)) (results (getf meaning :results)))
      (when (> (length args) (length (abi-args abi-name :int)))
        (return-from fn-prove
          (values (list :refused (format nil "~D arguments, the ABI ~(~A~) passes ~D in registers"
                                         (length args) abi-name (length (abi-args abi-name :int))))
                  nil)))
      (when (> (length results) (length (abi-results abi-name :int)))
        (return-from fn-prove
          (values (list :refused (format nil "~D results, the ABI ~(~A~) returns ~D in registers"
                                         (length results) abi-name (length (abi-results abi-name :int))))
                  nil)))
      (multiple-value-bind (paths why) (fn-walk isa abi-name words meaning :decode decode :org org)
        (unless paths
          (return-from fn-prove (values (list :refused why) nil)))
        (let* ((num (lambda (name) (abi-reg-number abi-name name)))
               ;; the arguments, and the loop's pass: after the loop, the last pass
               (env (append (loop for a in args for r in (abi-args abi-name :int)
                                  collect (cons a (list :reg (funcall num r))))
                            (fn-pass-env meaning)))
               (width (fn-reg-bits isa abi-name))
               (aw (getf (find-control isa nil) :addr-width))
               (ib (getf (find-control isa nil) :insn-bytes))
               (link (fn-link-place isa abi-name))
               (clobbers (getf meaning :clobbers))
               (rows nil))
          (loop for p in paths for i from 1
                do (let* ((conds (append (getf p :conds) (mapcar (lambda (a) (fn-meaning-calls (sublis env a))) (getf meaning :assume))))
                          (assume (and conds (cons 'and conds)))
                          (pre (if (cdr paths) (format nil "path ~D: " i) ""))
                          (regs (getf p :regs)))
                     (flet ((value (n) (let ((v (assoc n regs))) (if v (cdr v) (list :reg n))))
                            (row (what a b)
                              (push (list (concatenate 'string pre what)
                                          (prove-same a b :reg-width width :isa isa :assume assume
                                                          :slots (fn-slots isa a b assume)))
                                    rows))
                            (fail (what why) (push (list (concatenate 'string pre what) (list :refuted why)) rows)))
                       (dolist (r (getf p :rows)) (push (list (concatenate 'string pre (first r)) (second r)) rows))
                       ;; each word's trap conditions: the path's writes are those when none holds
                       (dolist (tp (getf p :traps))
                         (row (format nil "~X does not raise" (first tp)) (list 'b2i (second tp)) 0))
                       ;; the next pc as wide as DEFCONTROL's :addr-width says the pc is (the VR4300's 32 bits); the link
                       ;; at the entry a return address, which a call writes as an instruction's (aligned to
                       ;; :insn-bytes: PowerPC's blr goes to LR with its low two bits clear)
                       (let* ((next (getf p :next))
                              (ra (if (and (integerp ib) (> ib 1))
                                      (cons 'and (append conds (list (list '= (list 'logand link (- ib 1)) 0))))
                                      assume))
                              (a (if (and (integerp aw) (< aw width)) (list 'wrap aw next) next))
                              (b (if (and (integerp aw) (< aw width)) (list 'wrap aw link) link)))
                         (push (list (concatenate 'string pre "returns")
                                     (prove-same a b :reg-width width :isa isa :assume ra :slots (fn-slots isa a b ra)))
                               rows))
                       (loop for e in results for r in (abi-results abi-name :int)
                             do (row (format nil "~(~A~)" r) (value (funcall num r)) (fn-meaning-calls (sublis env e))))
                       (dolist (r (cons (abi abi-name :sp) (abi abi-name :callee-saved)))
                         (let ((n (funcall num r)))
                           (when (assoc n regs)
                             (row (format nil "~(~A~) kept" r) (value n) (list :reg n)))))
                       ;; the function's own frame (:frame N): a store whose bytes lie in the N below the entry's stack
                       ;; pointer, in its address's view (FN-ADDR-VIEW), is no place the caller has
                       (let ((got nil) (want (getf meaning :stores)) (frame (getf meaning :frame))
                             (sp (list :reg (funcall num (abi abi-name :sp)))))
                         (loop for g in (remove :loop (getf p :stores)) for j from 0
                               do (if (and frame (integerp (first g)))
                                      (multiple-value-bind (w e) (fn-addr-view (second g) (if (string= (fourth g) "WMEM-WRITE") 64 32))
                                        (let* ((d (list 'wrap w (list '- sp e)))
                                               (in (list 'b2i (list 'and (list '>= d (floor (first g) 8)) (list '<= d frame))))
                                               (r (prove-same in 1 :reg-width width :isa isa :assume assume
                                                                   :slots (fn-slots isa in assume))))
                                          ;; in the frame: a row, and not compared; else a store the caller sees
                                          (if (eq (first r) :proved)
                                              (push (list (format nil "~Astore ~D in the frame" pre j) r) rows)
                                              (push (cons j g) got))))
                                      (push (cons j g) got)))
                         (setq got (reverse got))
                         (let ((active nil) (bad-when nil))
                           (loop for m in want for wi from 0
                                 do (if (member :when (cdddr m))
                                        (let* ((wc (fn-meaning-calls (sublis env (getf (cdddr m) :when))))
                                               (wce (cond ((eq wc t) 1) ((null wc) 0) (t (list 'b2i wc))))
                                               (r1 (prove-same wce 1 :reg-width width :isa isa :assume assume
                                                                     :slots (fn-slots isa wce assume)))
                                               (r0 (unless (eq (first r1) :proved)
                                                     (prove-same wce 0 :reg-width width :isa isa :assume assume
                                                                       :slots (fn-slots isa wce assume)))))
                                          (cond ((eq (first r1) :proved) (push m active))
                                                ((eq (first r0) :proved))
                                                (t (setq bad-when (list wi r1)))))
                                        (push m active)))
                           (setq want (reverse active))
                           (cond (bad-when
                                  (push (list (concatenate 'string pre (format nil "store ~D's :when" (first bad-when)))
                                              (second bad-when))
                                        rows))
                                 ((/= (length got) (length want))
                                  (fail "stores" (format nil "~D stores, the meaning has ~D" (length got) (length want))))
                                 (t
                                  (loop for (j . g) in got for m in want
                                        do (if (/= (first g) (first m))
                                               (fail (format nil "store ~D" j) (format nil "~D bits, the meaning's ~D" (first g) (first m)))
                                               (progn (row (format nil "store ~D's address" j) (second g)
                                                           (fn-meaning-calls (sublis env (second m))))
                                                      ;; a store of BITS writes its value's low BITS
                                                      (row (format nil "store ~D's value" j) (list 'wrap (first g) (third g))
                                                           (list 'wrap (first g) (fn-meaning-calls (sublis env (third m))))))))))))
                       ;; the other places: a flag or a register of another file is the caller's to keep unless the
                       ;; ABI's :callee-saved-bits names it (as a scratch register is); anything else, no meaning declares.
                       ;; A register of one written by fields or whole (FN-REG-SPAN): its value after them all, in
                       ;; the bits the ABI keeps (PowerPC's CR2-CR4)
                       (let ((*fn-isa* isa) (files nil))
                         (dolist (o (getf p :others))
                           (let ((f (fn-reg-span (car o))))
                             (when f (pushnew f files :test #'core::same-name-p))))
                         (dolist (f (reverse files))
                           (let ((kept (fn-kept abi-name (list :rf f))) (whole (fn-reg-whole f (getf p :others))))
                             (when (consp kept)
                               (dolist (b kept)
                                 (row (format nil "~S kept" (list :rf f))
                                      (list 'ldb (list 'byte (second b) (first b)) whole)
                                      (list 'ldb (list 'byte (second b) (first b)) (list :rf f))))))))
                       (dolist (o (getf p :others))
                         (let ((kept (if (let ((*fn-isa* isa)) (fn-reg-span (car o)))
                                         nil
                                         (fn-kept abi-name (car o)))))
                           (cond ((null kept))
                                 ;; a place the meaning leaves to the function (:clobbers), by its name
                                 ((and (consp (car o)) (member (car (car o)) '(:slot :rf)) (symbolp (second (car o)))
                                       (member (second (car o)) clobbers :test #'core::same-name-p)))
                                 ((eq kept :none) (fail (format nil "~S" (car o)) "a place the meaning does not declare"))
                                 (t (dolist (b kept)
                                      (row (format nil "~S kept" (car o))
                                           (list 'ldb (list 'byte (second b) (first b)) (cdr o))
                                           (list 'ldb (list 'byte (second b) (first b)) (car o)))))))))))
          (setq rows (reverse rows))
          (let ((bad (find-if-not (lambda (r) (eq (first (second r)) :proved)) rows)))
            (values (if bad (cons (first (second bad)) (cons (first bad) (rest (second bad)))) (list :proved))
                    rows)))))))

;;;; The plan. A proved leaf function whose one loop stores one byte a pass
;;;; for exactly N passes is a plan (the hooks' :inline form, src/core/hook.lisp,
;;;; which a call site's host code is in place of the call, or a host call):
;;;; (:fill DST N BYTE), the byte a constant or an argument, or (:move DST SRC
;;;; N), the byte read at SRC + K. FN-PLAN takes it from the meaning FN-PROVE
;;;; proved, each part a proof: the stores' address is DST + K in its view, the
;;;; byte the argument's (or a constant), the read's address SRC + K, :passes N
;;;; an argument, and on each path that runs no pass N is 0. GUARD is the
;;;; meaning's :assume, which the call site checks before it takes the plan (a
;;;; forward copy is a move where its two ranges are apart).
;;;;
;;;;   (fn-plan ISA ABI WORDS MEANING :decode DECODE [:org ORG])
;;;;     -> (values PLAN GUARD ROWS) or (values nil WHY ROWS)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(fn-plan))

  (defun fn-plan (isa abi-name words meaning &key decode (org 0))
    "the plan the leaf function WORDS of ISA under ABI-NAME is, from MEANING proved (the header's plan)"
    (multiple-value-bind (verdict rows) (fn-prove isa abi-name words meaning :decode decode :org org)
      (flet ((no (why) (return-from fn-plan (values nil why rows))))
        (unless (eq (first verdict) :proved)
          (no (format nil "the meaning is not proved: ~(~S~)" (if (stringp (second verdict)) (second verdict) (first verdict)))))
        (let* ((lp (getf meaning :loop)) (args (getf meaning :args)) (k (getf lp :pass)) (n (getf lp :passes))
               (st (getf lp :stores))
               (env (append (loop for a in args for r in (abi-args abi-name :int)
                                  collect (cons a (list :reg (abi-reg-number abi-name r))))
                            (and k (list (cons k (list :slot 'fn-pass))))))
               (width (fn-reg-bits isa abi-name))
               (as (mapcar (lambda (a) (sublis env a)) (getf meaning :assume))))
          (when (cdr (fn-loop-specs meaning)) (no "several loops: a plan is one loop's"))
          (unless lp (no "no loop: a plan is a loop's"))
          (when (getf meaning :results)
            (no (format nil "~D result~:P: a plan's function returns none" (length (getf meaning :results)))))
          (when (getf meaning :stores) (no "stores outside the loop: a plan's are its loop's alone"))
          (unless n (no "no :passes N: a plan writes exactly N bytes, its loop proved to end after N passes"))
          (unless (and st (null (cdr st)) (eql (first (first st)) 8))
            (no (format nil "the loop's stores, ~(~S~), are not one byte a pass" st)))
          (labels ((proved-p (a b w conds)
                     (let ((x (list 'wrap w (sublis env a))) (y (list 'wrap w (sublis env b))) (c (append conds as)))
                       (eq (first (prove-same x y :reg-width width :isa isa :assume (and c (cons 'and c))
                                                  :slots (fn-slots isa x y c)))
                           :proved)))
                   (arg (e w) (find-if (lambda (x) (proved-p e x w nil)) args))
                   (plus-k (addr)
                     ;; the argument X whose X + K is ADDR in ADDR's view
                     (multiple-value-bind (w e) (fn-addr-view addr width)
                       (find-if (lambda (x) (proved-p e (list '+ x k) w nil)) args)))
                   (read-of (v)
                     ;; the byte read V is, (MEM-READ 8 A) or (WMEM-READ 8 A) under WRAP 8s, or nil
                     (cond ((and (consp v) (eq (car v) 'wrap) (eql (second v) 8)) (read-of (third v)))
                           ((and (fn-mem-read-p v) (eql (second v) 8)) v))))
            (let* ((s (first st)) (dst (plus-k (second s))) (count (arg n width)) (v (third s)) (rd (read-of v))
                   (byte (let ((c (fn-fold (simp (sublis env (list 'wrap 8 v)))))) (if (integerp c) c (arg v 8))))
                   (plan (cond ((null dst) (no (format nil "the store's address ~(~S~) is no argument plus ~(~A~)"
                                                       (second s) k)))
                               ((null count) (no (format nil ":passes ~(~S~) is no argument" n)))
                               (rd (let ((src (plus-k (third rd))))
                                     (unless src
                                       (no (format nil "the read's address ~(~S~) is no argument plus ~(~A~)" (third rd) k)))
                                     (list :move dst src count)))
                               (byte (list :fill dst count byte))
                               (t (no (format nil "the byte ~(~S~) is no constant, argument or read" v))))))
              ;; each path that runs no pass: N is 0 there (the plan then writes nothing)
              (multiple-value-bind (paths why) (fn-walk isa abi-name words meaning :decode decode :org org)
                (unless paths (no why))
                (loop for p in paths for i from 1
                      unless (some (lambda (r) (search "loop" (first r))) (getf p :rows))
                        do (let ((ok (proved-p n 0 width (getf p :conds))))
                             (setq rows (append rows (list (list (format nil "path ~D runs no pass: ~(~A~) is 0" i count)
                                                                 (if ok '(:proved) '(:refuted))))))
                             (unless ok (no (format nil "path ~D runs no pass, and ~(~A~) may not be 0 there" i count))))))
              (values plan (getf meaning :assume) rows))))))))
