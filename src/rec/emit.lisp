;;;; emit.lisp - writing a block's x86-64 or IA-32 code: registers, trampolines, fallbacks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Run-time code (the static subset): the emitters gen.lisp makes from the
;;;; isel plans call these to place guest registers in host registers, and
;;;; the translator (run.lisp) calls them for the trampolines and for the
;;;; guest instructions that have no plan. Every byte goes through the
;;;; host's emitter (x86-emit, x86-emit-mem: src/isa/x86/enc.lisp; i386-emit,
;;;; i386-emit-mem: src/isa/i386/enc.lisp), from the forms' encodings. The
;;;; code here names x86-64's forms; on IA-32 (the register map's :host) a
;;;; form of the word's width (r64, r/m64, imm64) is its 32-bit one (REC-FORM),
;;;; and the trampolines follow cdecl (below).
;;;;
;;;; The guest being translated is a context (src/rec/guest.lisp sets it at
;;;; the start of each of its blocks, from its declarations): where its GPRs,
;;;; its FPRs, its pc and npc are in its state struct, how wide they are,
;;;; how many GPRs host registers may hold, and its aliases. A fallback
;;;; takes the guest's one-instruction interpreter entry for the
;;;; instruction (its step address), which takes the state and the word and
;;;; returns true when the block must be left.
;;;;
;;;; A block is a function uint32_t block(state *cpu, uint8_t *mem):
;;;;
;;;;   exit:   add rsp, 8; pop r15 ... pop rbx; ret     <- early exits jump here
;;;;   entry:  push rbx ... push r15; sub rsp, 8        (the SysV callee-saved
;;;;           mov context, rdi; mov membase, rsi        ones it uses; rsp
;;;;                                                     16-aligned)
;;;;           mov alias, [context + gpr]  (each hot guest GPR)
;;;;           ... one guest instruction after the other ...
;;;;           mov [context + gpr], alias  (each one written)
;;;;           pc = npc = the next guest address; eax = instructions run
;;;;           add rsp, 8; pop ...; ret
;;;;
;;;; On IA-32 (cdecl: the arguments on the stack, EBX ESI EDI EBP the
;;;; callee's to keep) the same, with no membase: entry pushes the
;;;; callee-saved registers the block uses, pads the stack so that a call
;;;; with two arguments finds it 16-aligned, and loads context from its
;;;; first argument; an interpreter call pushes the instruction word and
;;;; the state and pops them after.
;;;; A linked block (define-rec-guest :chain t) takes a third argument, its host
;;;; thread's chain record (hosts.lisp), and keeps it at [rsp] (sub rsp, 16 after
;;;; the alignment), passing it on in rdx to the block it goes on to. On IA-32
;;;; it stays the third argument on the stack: a link pops the frame and jumps,
;;;; so the next block finds the caller's arguments as its own (rec-chain-arg).

(in-package :rec)

;;; ---- the host's forms and emitter ------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun i386-sym (name) (or (find-symbol name :isa.i386) (error "no ~A in ISA.I386" name)))

  (defun rec-word-name (name)
    "x86-64 form NAME as the host has it: on IA-32 its word-width operands
     (r64, r/m64, imm64) 32 bits"
    (if (rec-i386-p)
        (let ((s (symbol-name name)))
          (dolist (x '(("R/M64" . "R/M32") ("R64" . "R32") ("IMM64" . "IMM32")) s)
            (loop for at = (search (car x) s)
                  while at
                  do (setq s (concatenate 'string (subseq s 0 at) (cdr x) (subseq s (+ at (length (car x))))))))
          s)
        (symbol-name name))))

(defmacro rec-form (name)
  "the index of form NAME (an x86-64 form's name, quoted or not) on the host:
   on IA-32 its word-width operands 32 bits (REC-WORD-NAME)"
  (let ((n (if (and (consp name) (eq (car name) 'quote)) (second name) name)))
    (if (rec-i386-p)
        (list (i386-sym "I386-FORM-INDEX") (intern (rec-word-name n) :isa.i386))
        `(x86-form-index ,n))))

(defmacro rec-form-exact (name)
  "the index of the host's form NAME (a plan's: the host's own name)"
  (if (rec-i386-p)
      (list (i386-sym "I386-FORM-INDEX") (intern (symbol-name name) :isa.i386))
      `(x86-form-index ,name)))

(defmacro rec-host-case (&key x86-64 i386)
  "the forms of the host's case"
  `(progn ,@(if (rec-i386-p) i386 x86-64)))

(defmacro rec-no-index ()
  "an emitter's index for none"
  (if (rec-i386-p) 8 16))

(defmacro rec-emit-r (form reg rm vvvv imm)
  (if (rec-i386-p)
      `(progn ,vvvv (setq *rec-pos* (,(i386-sym "I386-EMIT") *rec-code* *rec-pos* ,form ,reg ,rm ,imm)))
      `(setq *rec-pos* (x86-emit *rec-code* *rec-pos* ,form ,reg ,rm ,vvvv ,imm))))

(defmacro rec-emit-m (form reg base index scale disp vvvv imm)
  (if (rec-i386-p)
      `(progn ,vvvv (setq *rec-pos* (,(i386-sym "I386-EMIT-MEM") *rec-code* *rec-pos* ,form ,reg ,base ,index ,scale
                                                                 ,disp ,imm)))
      `(setq *rec-pos* (x86-emit-mem *rec-code* *rec-pos* ,form ,reg ,base ,index ,scale ,disp ,vvvv ,imm))))

(defmacro define-rec-context ()
  "the guest context's globals, sized for every guest of the build and set
   by a guest's begin (P-begin, guest.lisp): its translator calls it first,
   and a test that emits without one calls it itself. A guest with no begin
   (one translated through block.lisp's hooks, its map without :state) has
   their initial values: the first guest's map's (its GPR count, its
   aliases, Liz's width hooks)"
  (let* ((cs (mapcar (lambda (g)
                       (if (cdr (assoc (car g) *rec-guest-states*))
                           (guest-context (car g))
                           (list :gprs (or (second (assoc :gprs (cdr g))) 32)
                                 :aliases (guest-regmap-numbers (car g) :gpr-alias))))
                     *rec-regmaps*))
         (gprs (max 1 (reduce #'max (mapcar (lambda (x) (getf x :gprs)) cs))))
         (aliases (max 1 (reduce #'max (mapcar (lambda (x) (length (getf x :aliases))) cs))))
         (first (regmap-numbers-opt :gpr-alias)))
    (when (> gprs 64)
      (error "a guest of this build holds ~D GPRs in host registers: the dirty mask has 64 bits" gprs))
    `(progn
       (defconstant +rec-gpr-capacity+ ,gprs "the most GPRs a guest of the build holds in host registers")
       (declaim (type (simple-array u8 (,gprs)) *rec-alias* *rec-uses*)
                (type (simple-array u8 (,aliases)) *rec-alias-regs*)
                (type u8 *rec-gprs* *rec-gpr-bytes* *rec-pc-bytes* *rec-nalias*)
                (type u32 *rec-gpr-base* *rec-fpr-base* *rec-pc-at* *rec-npc-at*))
       (defparameter *rec-alias* (make-array ,gprs :element-type '(unsigned-byte 8) :initial-element 255)
         "guest GPR -> its host alias in this block, or 255")
       (defparameter *rec-uses* (make-array ,gprs :element-type '(unsigned-byte 8) :initial-element 0)
         "guest GPR -> uses by the block's native instructions (to choose the hot ones)")
       (defparameter *rec-alias-regs*
         (make-array ,aliases :element-type '(unsigned-byte 8)
                     :initial-contents ',(append first (make-list (- aliases (length first)) :initial-element 255)))
         "the translated guest's alias registers")
       (defparameter *rec-nalias* ,(length first) "how many it has")
       (defparameter *rec-gprs* (rec-ngprs) "the translated guest's GPRs host registers may hold")
       (defparameter *rec-gpr-bytes* (/ (rec-gpr-bits) 8) "the size of one of its GPRs")
       (defparameter *rec-gpr-base* 0 "where its GPRs start in its state")
       (defparameter *rec-fpr-base* 0 "where its FPRs start, for a guest that has a file of them (FPR)")
       (defparameter *rec-pc-at* 0 "its pc in its state")
       (defparameter *rec-npc-at* 0 "its npc")
       (defparameter *rec-pc-bytes* (/ (rec-pc-bits) 8) "the size of its pc and npc"))))

(define-rec-context)

(declaim (type (simple-array (unsigned-byte 8) (16384)) *rec-code*)
         (type u32 *rec-pos* *rec-exit*)
         (type u64 *rec-dirty*)
         (type u8 *rec-ntemp*))

(defparameter *rec-code* (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0)
  "the block being written")
(declaim (type u32 *rec-code-limit*))
(defparameter *rec-code-limit* 16384
  "the bytes of *rec-code* a block may take (its size; a test sets less): a translator ends a block before
   an instruction that might not fit with the block's end and pool (guest.lisp, rec-room-p)")
(defconstant +rec-insn-max-bytes+ 2048
  "the most code one guest instruction may take, its plan's or its interpreter call's (rec_enc and
   rec_spuenc check every emitter under it)")
(defparameter *rec-pos* 0 "the write position in *rec-code*")
(defparameter *rec-exit* 0 "where the block's exit sequence starts")
(defparameter *rec-dirty* 0 "a bit per guest GPR whose alias holds a value not yet stored")
(defparameter *rec-ntemp* 0 "scratch registers taken by the current guest instruction")

(declaim (type u8 *rec-temps-max* *rec-npush*) (type (simple-array u8 (8)) *rec-push*))
(defparameter *rec-temps-max* 0 "the most scratch registers an instruction of the block may take")
(defparameter *rec-push* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
  "the callee-saved registers the block uses, which its trampolines save")
(defparameter *rec-npush* 0)

(defconstant +no-reg+ 255)

(declaim (type u8 *rec-chain* *rec-cell-per-inst*) (type u32 *rec-cell-now*))
(defparameter *rec-chain* 0 "1: the guest's blocks link their normal exits (hosts.lisp)")
(defparameter *rec-cell-now* 0 "the link cell of the block being written (a local table's: its first)")
(declaim (type (signed-byte 32) *rec-chain-guard*))
(defparameter *rec-chain-guard* -1
  "the offset in the guest's state of a byte that must be 0 for a normal exit to follow its link (the SPU's
   interrupt enable: an interrupt is taken between two blocks, in the run loop), or -1 for none")
(declaim (type u32 *rec-guard-jump*))
(defparameter *rec-guard-jump* 0 "where the guard's jump of the exit being written ends (rec-emit-link)")
(defparameter *rec-cell-per-inst* 0
  "1: a local table's block, whose cells are one per instance (the chain record's at 40) and hold the
   instance's epoch, which must be the record's (at 48) for the exit to follow")
(declaim (type u32 *rec-native-before*))
(defparameter *rec-native-before* 0
  "of the block's instructions written so far, the native ones (a linked block counts them in the chain record)")

;;; ---- bytes ------------------------------------------------------------------------------------

(defun rec-x86 (form reg rm vvvv imm)
  "form FORM with register operands"
  (declare (type u32 form) (type u8 reg rm vvvv) (type u64 imm))
  (rec-emit-r form reg rm vvvv imm)
  nil)

(defun rec-byte-other (a b c d)
  "a register with a byte form (EAX ECX EDX EBX) that is none of A B C D"
  (declare (type u8 a b c d))
  (let ((x 0))
    (declare (type u8 x))
    (loop (when (and (/= x a) (/= x b) (/= x c) (/= x d)) (return)) (setq x (+ x 1)))
    x))

(defun rec-x86-byte (form reg rm vvvv imm b8 mem addr)
  "form FORM whose operands B8 names (bit 0: REG, bit 1: RM) are 8-bit
   registers: on IA-32 a register without a byte form (ESI, EDI: their
   number as a byte operand is DH's or BH's) is copied into one of EAX ECX
   EDX EBX that no other operand names, kept on the stack around the form
   (PUSH, MOV and POP keep the flags). MEM: 0 registers (rec-x86), 1 guest
   memory at ADDR (rec-x86-mem; RM unused)"
  (declare (type u32 form) (type u8 reg rm vvvv b8 mem addr) (type u64 imm))
  (let ((xr reg) (xm rm) (sr 0) (sm 0))
    (declare (type u8 xr xm sr sm))
    (when (and (logbitp 0 b8) (not (rec-byte-reg-p reg)))
      (setq xr (rec-byte-other rm vvvv addr reg) sr 1)
      (rec-x86 (rec-form push.r64) 0 xr 0 0)
      (rec-mov xr reg))
    (when (and (logbitp 1 b8) (= mem 0) (not (rec-byte-reg-p rm)))
      (setq xm (rec-byte-other xr reg vvvv rm) sm 1)
      (rec-x86 (rec-form push.r64) 0 xm 0 0)
      (rec-mov xm rm))
    (if (= mem 0)
        (rec-x86 form xr xm vvvv imm)
        (rec-x86-mem form xr addr vvvv imm))
    (when (= sm 1) (rec-x86 (rec-form pop.r64) 0 xm 0 0))
    (when (= sr 1) (rec-x86 (rec-form pop.r64) 0 xr 0 0))
    nil))

(defun rec-x86-ctx (form reg disp)
  "form FORM with the memory operand [context + DISP]"
  (declare (type u32 form disp) (type u8 reg))
  (rec-emit-m form reg (rec-reg :context) (rec-no-index) 1 disp 0 0)
  nil)

(defun rec-x86-at (form reg base disp imm)
  "form FORM with the memory operand [BASE + DISP], BASE a host register"
  (declare (type u32 form) (type u8 reg base) (type (signed-byte 32) disp) (type u64 imm))
  (rec-emit-m form reg base (rec-no-index) 1 disp 0 imm)
  nil)

(defun rec-patch-rel32 (at)
  "the rel32 ending at AT jumps to the current position"
  (declare (type u32 at))
  (let ((d (wrap 32 (- *rec-pos* at))))
    (dotimes (k 4) (setf (aref *rec-code* (- at (- 4 k))) (ldb (byte 8 (* 8 k)) d))))
  nil)

(defun rec-x86-mem (form reg addr vvvv imm)
  "form FORM with the memory operand [membase + ADDR] (IA-32: [ADDR +
   guest memory's host address]): guest memory at the 32-bit guest address
   in register ADDR"
  (declare (type u32 form) (type u8 reg addr vvvv) (type u64 imm))
  (rec-host-case
    :x86-64 ((rec-emit-m form reg (rec-reg :membase) addr 1 0 vvvv imm))
    ;; IA-32: no membase (regmap.lisp): [ADDR + the host address of guest address 0], one
    ;; displacement (hosts.lisp, host-mem-base: a DOS window's 40000000h, 0 for DOS's regions), as the
    ;; signed value the encoder takes
    :i386 ((rec-emit-m form reg addr (rec-no-index) 1 (sext 32 (host-mem-base)) vvvv imm)))
  nil)

(defun rec-mov (dst src)
  (declare (type u8 dst src))
  (unless (= dst src)
    (rec-x86 (rec-form mov.r/m64.r64) src dst 0 0)))

(defun rec-x86-ctx-imm (form disp imm)
  "form FORM with the memory operand [context + DISP] and the immediate IMM"
  (declare (type u32 form disp) (type u64 imm))
  (rec-emit-m form 0 (rec-reg :context) (rec-no-index) 1 disp 0 imm)
  nil)

(defun rec-gpr-off (g)
  "the offset of the translated guest's GPR G in its state"
  (declare (type u8 g))
  (+ *rec-gpr-base* (* *rec-gpr-bytes* g)))

(defun rec-fpr-off (f)
  "the offset of the translated guest's FPR F (its double's bits)"
  (declare (type u8 f))
  (+ *rec-fpr-base* (* 8 f)))

(defun rec-pc-off () *rec-pc-at*)
(defun rec-npc-off () *rec-npc-at*)

;; a guest GPR narrower than 64 bits is held zero-extended: MOV r32, r/m32 clears the high half
(defun rec-load-gpr (r g)
  (declare (type u8 r g))
  (rec-x86-ctx (if (= *rec-gpr-bytes* 8) (rec-form mov.r64.r/m64) (rec-form mov.r32.r/m32))
               r (rec-gpr-off g)))

(defun rec-store-gpr (g r)
  (declare (type u8 r g))
  (rec-x86-ctx (if (= *rec-gpr-bytes* 8) (rec-form mov.r/m64.r64) (rec-form mov.r/m32.r32))
               r (rec-gpr-off g)))

;; a guest register wider than the host's held as 32-bit words (the SPU on
;; IA-32: src/isel/spui386.lisp): word W is at byte 4W of the GPR file, on
;; a little-endian host. No alias holds one
(defun rec-word-in (w)
  "a temporary loaded with word W of the translated guest's GPR file"
  (declare (type u32 w))
  (let ((r (rec-temp)))
    (rec-x86-ctx (rec-form mov.r32.r/m32) r (+ *rec-gpr-base* (* 4 w)))
    r))

(defun rec-word-out (w r)
  "word W of the translated guest's GPR file = register R"
  (declare (type u32 w) (type u8 r))
  (rec-x86-ctx (rec-form mov.r/m32.r32) r (+ *rec-gpr-base* (* 4 w)))
  nil)

(defun rec-state-in (off width)
  "a temporary loaded with the WIDTH-bit (32 or 64) state slot at OFF"
  (declare (type u32 off) (type u8 width))
  (let ((r (rec-temp)))
    (rec-x86-ctx (if (= width 64) (rec-form mov.r64.r/m64) (rec-form mov.r32.r/m32)) r off)
    r))

(declaim (type u8 *rec-npc-set* *rec-writes-npc*) (type u64 *rec-insn-pc*))
(defparameter *rec-writes-npc* 0
  "1: the variant an emitter's count pass chose writes npc (a branch: its
   block ends there)")
(defparameter *rec-npc-set* 0 "1: an instruction of the block set npc natively")
(declaim (type u8 *rec-no-sync*))
(defparameter *rec-no-sync* 0
  "1: the next interpreter call's npc and nnpc are already the guest's (a
   delay slot after its branch, which set them): no rec-npc-sync")
(defparameter *rec-insn-pc* 0 "the guest address of the instruction being translated")

(defun rec-state-out (off width r)
  "the WIDTH-bit (32 or 64) state slot at OFF = register R"
  (declare (type u32 off) (type u8 width r))
  (rec-x86-ctx (if (= width 64) (rec-form mov.r/m64.r64) (rec-form mov.r/m32.r32)) r off)
  (when (= off (rec-npc-off)) (setq *rec-npc-set* 1))
  nil)

(defun rec-store-u64 (off v)
  "[context + OFF] = V, through rax"
  (declare (type u32 off) (type u64 v))
  (rec-x86 (rec-form mov.r64.imm64) 0 0 0 v)
  (rec-x86-ctx (rec-form mov.r/m64.r64) 0 off))

(defmacro rec-npc-sync (pc)
  "for a guest with delay slots (the register map's :npc-step, the bytes
   of an instruction): npc and nnpc follow PC, as the guest's step expects
   them between two instructions that do not branch; nothing for another"
  (let ((k (regmap-value :npc-step 0)))
    (unless (= k 0)
      `(progn (rec-store-pc (rec-npc-off) (+ ,pc ,k))
              (rec-store-pc (rec-nnpc-off) (+ ,pc ,(* 2 k)))))))

(defun rec-store-pc (off v)
  "the guest's pc or npc at [context + OFF] = V, at its width"
  (declare (type u32 off) (type u64 v))
  (if (= *rec-pc-bytes* 8)
      (rec-store-u64 off v)
      (rec-x86-ctx-imm (rec-form mov.r/m32.imm32) off (wrap 32 v))))

(defun rec-state-field-out (off pos width r bit)
  "the WIDTH-bit field at POS of the 32-bit state slot at OFF = register R
   (BIT 1: R holds 0 or 1 already, a SETcc's); the other bits kept. R is a
   plan's result: a temporary is shifted in place, an alias copied first"
  (declare (type u32 off) (type u8 pos width r bit))
  (let ((v r) (mask (wrap 32 (ash (- (ash 1 width) 1) pos))))
    (declare (type u8 v) (type u64 mask))
    (unless (rec-temp-p r)
      (setq v (rec-temp))
      (rec-mov v r))
    (when (and (= bit 0) (< width 32))
      (rec-x86 (rec-form and.r/m32.imm32) 0 v 0 (- (ash 1 width) 1)))
    (when (> pos 0) (rec-x86 (rec-form shl.r/m32.imm8) 0 v 0 pos))
    (rec-x86-ctx-imm (rec-form and.r/m32.imm32) off (wrap 32 (lognot mask)))
    (rec-x86-ctx (rec-form or.r/m32.r32) v off)
    nil))

;;; ---- guest registers in host registers ----------------------------------------------------------

(declaim (type u32 *rec-tfree*))
(defparameter *rec-tfree* 0 "a bit per scratch register (by its index in *rec-scratch*) that is free")

(declaim (type u8 *rec-reserved*) (type (simple-array u8 (2)) *rec-kept* *rec-loaded*))
(defparameter *rec-reserved* 0
  "scratch registers (a bit per index in *rec-scratch*) that a guest's glue
   holds across an emitter's start (rec-keep, a loaded value)")
(defparameter *rec-kept* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0)
  "the registers of a plan's (:keep n) results")
(defparameter *rec-loaded* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0)
  "the registers a guest's glue loaded a value into: what a plan reads as
   (:reg 64), its low half, and (:reg 96), its high half")

(declaim (type u32 *rec-pinned* *rec-vpinned*))
(defparameter *rec-pinned* 0
  "a bit per general register (by its number) holding a value later forms of the instruction read again")
(defparameter *rec-vpinned* 0 "the same for the XMM registers (vec.lisp)")

(declaim (type u32 *rec-alias-scratch*))
(defparameter *rec-alias-scratch* 0
  "the scratch registers (a bit per index in *rec-scratch*) this block holds guest registers in: a
   register the map gives both roles (regmap.lisp) is a temporary or an alias block by block
   (rec-choose-hot)")

(declaim (type u64 *rec-call-hook*)
         (type u32 *rec-insn-word*)
         (type u8 *rec-call-hook-on* *rec-call-result* *rec-insn-bytes*))
(defparameter *rec-call-hook* 0
  "host entry (cpu insn) called right before a native defcall, or 0 for none")
(defparameter *rec-call-hook-on* 0 "1: emit the *REC-CALL-HOOK* call before a native defcall")
(defparameter *rec-insn-word* 0 "the word of the guest instruction being translated")
(defparameter *rec-call-result* +no-reg+ "scratch register holding the latest native defcall result")
(defparameter *rec-insn-bytes* 4 "the guest instruction's byte size, for pre-call npc")

(defun rec-begin-insn ()
  (setq *rec-ntemp* 0 *rec-tfree* (logand (- (ash 1 +rec-nscratch+) 1) (lognot *rec-reserved*)
                                          (lognot *rec-alias-scratch*))
        *rec-pinned* 0 *rec-vpinned* 0 *rec-call-result* +no-reg+)
  nil)

(defun rec-reserve (r)
  "scratch register R stays taken across the next emitter's start"
  (declare (type u8 r))
  (dotimes (i +rec-nscratch+)
    (when (= (aref *rec-scratch* i) r)
      (setq *rec-reserved* (logior *rec-reserved* (ash 1 i))
            *rec-tfree* (logand *rec-tfree* (lognot (ash 1 i))))))
  nil)

(defun rec-keep (n r)
  "a plan's (:keep N) result in R: kept in a temporary (copied when R is an
   alias), reserved for the glue"
  (declare (type u8 n r))
  (let ((k r))
    (declare (type u8 k))
    (unless (rec-temp-p r)
      (setq k (rec-temp))
      (rec-mov k r))
    (setf (aref *rec-kept* n) k)
    (rec-reserve k))
  nil)

(defun rec-pin (r)
  "register R holds a subplan's value that another form of the instruction
   reads again (gen.lisp computes a repeated subplan once): until REC-UNPIN
   no form may take it as its result and its temporary is not freed"
  (declare (type u8 r))
  (when (< r 16) (setq *rec-pinned* (logior *rec-pinned* (ash 1 r))))
  nil)

(defun rec-unpin (r)
  "the next form is the last of the instruction to read R"
  (declare (type u8 r))
  (when (< r 16) (setq *rec-pinned* (logand *rec-pinned* (lognot (ash 1 r)))))
  nil)

(defun rec-pinned-p (r)
  (declare (type u8 r))
  (and (< r 16) (logbitp r *rec-pinned*)))

(defun rec-temp ()
  "a scratch register for the current guest instruction: the free one
   first in *rec-scratch*. A plan's temporaries are freed by the form that
   reads them (rec-temp-free), so an instruction never takes more than the
   most it holds at once (gen.lisp's plan-temps), counted from the first"
  (let ((i 0))
    (declare (type u8 i))
    (loop (when (or (logbitp i *rec-tfree*) (>= i +rec-nscratch+)) (return)) (setq i (+ i 1)))
    (setq *rec-tfree* (logand *rec-tfree* (lognot (ash 1 i))))
    (when (>= i *rec-ntemp*) (setq *rec-ntemp* (+ i 1)))
    (aref *rec-scratch* i)))

(defun rec-temp-free (r keep)
  "register R, read by a form whose result is KEEP, holds nothing now: a
   temporary is free again (an alias or the result itself stays)"
  (declare (type u8 r keep))
  (when (and (/= r keep) (rec-temp-p r) (not (rec-pinned-p r)))
    (dotimes (i +rec-nscratch+)
      (when (= (aref *rec-scratch* i) r)
        (setq *rec-tfree* (logior *rec-tfree* (ash 1 i))))))
  nil)

(defun rec-taken-p (r)
  "does the current guest instruction hold scratch register R as a temporary?"
  (declare (type u8 r))
  (let ((taken 0))
    (declare (type u8 taken))
    (dotimes (i +rec-nscratch+)
      (when (and (= (aref *rec-scratch* i) r) (not (logbitp i *rec-tfree*)))
        (setq taken 1)))
    (= taken 1)))

(defun rec-temp-avoiding (x y)
  "a scratch register other than X and Y for the current guest instruction,
   as REC-TEMP takes one (the plan counts the two it passes over: gen.lisp's
   plan-temps)"
  (declare (type u8 x y))
  (let ((i 0))
    (declare (type u8 i))
    (loop (when (or (>= i +rec-nscratch+)
                    (and (logbitp i *rec-tfree*) (/= (aref *rec-scratch* i) x) (/= (aref *rec-scratch* i) y)))
            (return))
          (setq i (+ i 1)))
    (setq *rec-tfree* (logand *rec-tfree* (lognot (ash 1 i))))
    (when (>= i *rec-ntemp*) (setq *rec-ntemp* (+ i 1)))
    (aref *rec-scratch* i)))

(defun rec-mul-high (form want a b hi)
  "FORM, a one-operand multiply (MUL or IMUL r/m64: rdx:rax <- rax * r/m),
   of the registers A and B (the product is the same either way round),
   and -> a register holding its high half (HI 1: rdx) or its low (rax):
   WANT when it is neither of them, else a temporary. Temporaries the
   instruction holds in RAX and RDX, other than A and B, keep their values
   (push and pop around it)"
  (declare (type u32 form) (type u8 want a b hi))
  (let ((save-ax (and (rec-taken-p 0) (/= a 0) (/= b 0)))
        (save-dx (and (rec-taken-p 2) (/= a 2) (/= b 2)))
        (m 0) (r 0))
    (declare (type u8 m r))
    (when save-ax (rec-x86 (rec-form push.r64) 0 0 0 0))
    (when save-dx (rec-x86 (rec-form push.r64) 0 2 0 0))
    (cond ((= b 0) (setq m a))
          ((= a 0) (setq m b))
          (t (rec-mov 0 a) (setq m b)))
    (rec-x86 form 0 m 0 0)
    (setq r (if (and (/= want +no-reg+) (/= want 0) (/= want 2)) want (rec-temp-avoiding 0 2)))
    (rec-mov r (if (= hi 1) 2 0))
    (when save-dx (rec-x86 (rec-form pop.r64) 0 2 0 0))
    (when save-ax (rec-x86 (rec-form pop.r64) 0 0 0 0))
    r))

(defun rec-fixed-form (form want a c f)
  "FORM, a two-address form (r/m32) whose other operand is the fixed
   register F (a shift or rotate by CL: i386.lisp's :fixed), of A by C ->
   the register holding its result: WANT when it is neither F nor C, else
   A when it is a free temporary, else a new one (not F or C). A is copied
   into the result first, then C into F; a temporary F holds for another
   value keeps it (push and pop around the form, which keep no flag the
   plans read after it)"
  (declare (type u32 form) (type u8 want a c f))
  (let ((save (and (/= c f) (rec-taken-p f)))
        (r 0))
    (declare (type u8 r))
    (setq r (cond ((and (/= want +no-reg+) (/= want f) (/= want c)) want)
                  ((and (rec-temp-p a) (not (rec-pinned-p a)) (/= a f) (/= a c)) a)
                  (t (rec-temp-avoiding f c))))
    (rec-mov r a)
    (when save (rec-x86 (rec-form push.r64) 0 f 0 0))
    (rec-mov f c)
    (rec-x86 form 0 r 0 0)
    (when save (rec-x86 (rec-form pop.r64) 0 f 0 0))
    r))

(defun rec-temp-p (r)
  (declare (type u8 r))
  (and (< r 16) (logbitp r +rec-scratch-mask+) (not (rec-alias-scratch-p r))))

(defun rec-alias-scratch-p (r)
  "is R a scratch register this block holds a guest register in?"
  (declare (type u8 r))
  (let ((a nil))
    (dotimes (i +rec-nscratch+)
      (when (and (= (aref *rec-scratch* i) r) (logbitp i *rec-alias-scratch*)) (setq a t)))
    a))

(defun rec-count (g)
  "count a use of guest GPR G (the translator's first pass; none for a
   loaded value, g 64 and up)"
  (declare (type u8 g))
  (when (and (< g (rec-ngprs)) (< (aref *rec-uses* g) 255))
    (setf (aref *rec-uses* g) (+ (aref *rec-uses* g) 1)))
  nil)

(defun rec-need-temps (n)
  "an instruction of the block may take N scratch registers (the first pass)"
  (declare (type u8 n))
  (when (> n *rec-temps-max*) (setq *rec-temps-max* (min n +rec-nscratch+)))
  nil)

(defun rec-gpr-in (g)
  "a host register holding guest GPR G: its alias, or a temporary loaded from the state"
  (declare (type u8 g))
  (if (>= g (rec-ngprs))
      ;; a loaded value (rec-loaded)
      (aref *rec-loaded* (if (< g 96) 0 1))
      (let ((a (aref *rec-alias* g)))
        (if (/= a +no-reg+)
            a
            (let ((r (rec-temp)))
              (rec-load-gpr r g)
              r)))))

(defun rec-const-in (v)
  "a temporary holding the constant V"
  (declare (type u64 v))
  (let ((r (rec-temp)))
    (rec-x86 (rec-form mov.r64.imm64) 0 r 0 v)
    r))

(defun rec-gpr-want (g)
  "where the result for guest GPR G is best computed: its alias, or +no-reg+"
  (declare (type u8 g))
  (aref *rec-alias* g))

(defun rec-dest (want rwin o1 o2)
  "the register a form writes its result to. WANT: the preferred one
   (+no-reg+: any); RWIN: the register of the input the form reads as its
   destination (two-address forms; +no-reg+ for a form that only writes it);
   O1, O2: its other register inputs. A two-address form gets its first
   input copied into the result first, so the result may not be another
   input's register"
  (declare (type u8 want rwin o1 o2))
  (let ((r (cond ((and (/= want +no-reg+)
                       (or (= rwin +no-reg+) (= rwin want) (and (/= o1 want) (/= o2 want))))
                  want)
                 ((and (/= rwin +no-reg+) (rec-temp-p rwin) (not (rec-pinned-p rwin)) (/= rwin o1) (/= rwin o2)) rwin)
                 (t (rec-temp)))))
    (when (/= rwin +no-reg+) (rec-mov r rwin))
    r))

(defun rec-cc-dest (want a b)
  "the register SETcc then MOVZX write (rec-setcc), after the compare of A
   and B: WANT, else A or B when it is a temporary (the compare has read
   it) that no later form reads again (rec-pin), else a new temporary; of
   those, on IA-32, one of EAX ECX EDX EBX (a byte form) first"
  (declare (type u8 want a b))
  (let ((w (and (/= want +no-reg+) (/= want a) (/= want b)))
        (ta (and (rec-temp-p a) (not (rec-pinned-p a))))
        (tb (and (/= b +no-reg+) (rec-temp-p b) (not (rec-pinned-p b)))))
    ;; one with a byte form first (rec-setcc takes another through EAX); never a new
    ;; temporary when one of these may be had (gen.lisp's plan-temps counts none)
    (cond ((and w (rec-byte-reg-p want)) want)
          ((and ta (rec-byte-reg-p a)) a)
          ((and tb (rec-byte-reg-p b)) b)
          (w want)
          (ta a)
          (tb b)
          (t (rec-temp-byte)))))

(defun rec-byte-reg-p (r)
  "has host register R a byte form? (IA-32: EAX ECX EDX EBX only)"
  (declare (type u8 r))
  (rec-host-case :x86-64 (t) :i386 ((< r 4))))

(defun rec-temp-byte ()
  "a temporary for SETcc's result: on IA-32 one of EAX ECX EDX EBX, the
   free one first in *rec-scratch* among those (ESI and EDI, which a map
   may make temporaries, have none: ppci386m.lisp), else any (rec-setcc
   goes through EAX)"
  (rec-host-case
    :x86-64 ((rec-temp))
    :i386 ((let ((i 0))
             (declare (type u8 i))
             (loop (when (or (>= i +rec-nscratch+)
                             (and (logbitp i *rec-tfree*) (< (aref *rec-scratch* i) 4)))
                     (return))
                   (setq i (+ i 1)))
             (if (>= i +rec-nscratch+)
                 (rec-temp)
                 (progn
                   (setq *rec-tfree* (logand *rec-tfree* (lognot (ash 1 i))))
                   (when (>= i *rec-ntemp*) (setq *rec-ntemp* (+ i 1)))
                   (aref *rec-scratch* i)))))))

(defun rec-setcc (form r)
  "SETcc FORM, then MOVZX r32, r/m8: R 0 or 1 from the flags. A register
   without a byte form (IA-32's ESI, EDI) takes it through EAX, kept on the
   stack (PUSH, POP and MOVZX keep the flags)"
  (declare (type u32 form) (type u8 r))
  (if (rec-byte-reg-p r)
      (progn (rec-x86 form 0 r 0 0)
             (rec-x86 (rec-form movzx.r32.r/m8) r r 0 0))
      (progn (rec-x86 (rec-form push.r64) 0 0 0 0)
             (rec-x86 form 0 0 0 0)
             (rec-x86 (rec-form movzx.r32.r/m8) r 0 0 0)
             (rec-x86 (rec-form pop.r64) 0 0 0 0)))
  nil)

(defun rec-dest-cmov (want dest a b src)
  "the register CMOVcc writes: DEST copied in first (a move keeps the
   flags), so it may not be A, B (the producer's) or SRC; WANT preferred"
  (declare (type u8 want dest a b src))
  (let ((r (cond ((and (/= want +no-reg+) (or (= want dest) (and (/= want a) (/= want b) (/= want src))))
                  want)
                 ((and (rec-temp-p dest) (not (rec-pinned-p dest)) (/= dest a) (/= dest b) (/= dest src)) dest)
                 (t (rec-temp)))))
    (rec-mov r dest)
    r))

(defun rec-gpr-out (g r)
  "guest GPR G = host register R"
  (declare (type u8 g r))
  (let ((a (aref *rec-alias* g)))
    (if (/= a +no-reg+)
        (progn (rec-mov a r)
               (setq *rec-dirty* (logior *rec-dirty* (ash 1 g))))
        (rec-store-gpr g r))
    nil))

;;; ---- hot registers ---------------------------------------------------------------------------------

(defun rec-choose-hot ()
  "give the most used guest GPRs (two uses at least) the alias registers. A
   register the map gives both roles (an alias and a scratch one, regmap.lisp)
   is the block's temporary when its instructions need that many at once (the
   first pass's *rec-temps-max*: rec-temp takes the scratch registers in
   order), else an alias"
  (dotimes (g *rec-gprs*) (setf (aref *rec-alias* g) +no-reg+))
  (setq *rec-alias-scratch* 0)
  (dotimes (k *rec-nalias*)
    (let ((r (aref *rec-alias-regs* k)) (idx +rec-nscratch+))
      (dotimes (i +rec-nscratch+) (when (= (aref *rec-scratch* i) r) (setq idx i)))
      ;; a scratch register the block's instructions take is no alias here
      (when (or (= idx +rec-nscratch+) (>= idx *rec-temps-max*))
        (let ((best *rec-gprs*) (most 1))
          (dotimes (g *rec-gprs*)
            (when (and (> (aref *rec-uses* g) most) (= (aref *rec-alias* g) +no-reg+))
              (setq best g most (aref *rec-uses* g))))
          (when (< best *rec-gprs*)
            (setf (aref *rec-alias* best) r)
            (when (< idx +rec-nscratch+)
              (setq *rec-alias-scratch* (logior *rec-alias-scratch* (ash 1 idx)))))))))
  (rec-choose-vhot)
  nil)

(defun rec-load-hot ()
  (dotimes (g *rec-gprs*)
    (when (/= (aref *rec-alias* g) +no-reg+)
      (rec-load-gpr (aref *rec-alias* g) g)))
  (rec-vload-hot)
  nil)

(defun rec-flush-dirty ()
  "store the aliases whose guest register was written"
  (dotimes (g *rec-gprs*)
    (when (logbitp g *rec-dirty*)
      (rec-store-gpr g (aref *rec-alias* g))))
  (setq *rec-dirty* 0)
  (rec-vflush-dirty)
  nil)

;;; ---- trampolines ---------------------------------------------------------------------------------------

(defun rec-reg-used-p (r)
  "does the block use host register R: an alias given out, or a scratch
   register within the most any of its instructions takes"
  (declare (type u8 r))
  (let ((used nil))
    (dotimes (g *rec-gprs*) (when (= (aref *rec-alias* g) r) (setq used t)))
    (dotimes (i *rec-temps-max*) (when (= (aref *rec-scratch* i) r) (setq used t)))
    used))

(defun rec-choose-saved ()
  "the callee-saved registers the block's trampolines save: those it uses"
  (setq *rec-npush* 0)
  (dotimes (i (length *rec-saved*))
    (when (rec-reg-used-p (aref *rec-saved* i))
      (setf (aref *rec-push* *rec-npush*) (aref *rec-saved* i))
      (setq *rec-npush* (+ *rec-npush* 1))))
  nil)

(defmacro rec-stack-pad ()
  "the bytes below the pushes that keep the stack aligned for a call: on
   x86-64 8 when the pushes are even (the call pushed 8); on IA-32 what
   makes esp 8 mod 16 (entry: 12 mod 16), so that a call that pushes two
   arguments finds it 16-aligned"
  (if (rec-i386-p)
      '(logand (- 4 (* 4 *rec-npush*)) 15)
      '(if (evenp *rec-npush*) 8 0)))

(defun rec-chain-arg ()
  "where a linked block's chain record's address is, from the stack pointer after the entry: x86-64
   at [rsp] (rec-emit-prologue), IA-32 its third argument, above the pushes, the alignment, the
   return address and the two others"
  (rec-host-case
    :x86-64 (0)
    :i386 ((+ (rec-stack-pad) (* 4 *rec-npush*) 12))))

(defun rec-emit-pops ()
  "undo the entry's pushes and alignment"
  ;; a linked block's frame holds the chain record's address on x86-64 (rec-emit-prologue)
  (when (= *rec-chain* 1) (rec-host-case :x86-64 ((rec-x86 (rec-form add.r/m64.imm8) 0 4 0 16)) :i386 (nil)))
  (let ((pad (rec-stack-pad)))
    (declare (type u8 pad))
    (when (> pad 0) (rec-x86 (rec-form add.r/m64.imm8) 0 4 0 pad)))
  (dotimes (i *rec-npush*)
    (rec-x86 (rec-form pop.r64) 0 (aref *rec-push* (- *rec-npush* 1 i)) 0 0))
  nil)

(defun rec-emit-epilogue ()
  ;; a linked block returns the instructions of the blocks the chain ran before it too
  (when (= *rec-chain* 1)
    (rec-x86-at (rec-form mov.r64.r/m64) 1 4 (rec-chain-arg) 0)             ; rcx: the chain record
    (rec-x86-at (rec-form add.r32.r/m32) 0 1 0 0))                          ; eax += its total
  (rec-emit-pops)
  (rec-x86 (rec-form ret) 0 0 0 0))

(defun rec-emit-link (n)
  "a linked block's normal end, its pc stored: N added to the chain's total and taken from what
   is left; then straight on to the block its cell names when there is one, the guest's pc is
   its and it fits in what is left; else return, with the cell recorded for the run loop"
  (declare (type u32 n))
  (rec-host-case
    :x86-64 (
      (rec-x86-at (rec-form mov.r64.r/m64) 1 4 0 0)                             ; rcx: the chain record
      (rec-x86-at (rec-form add.r/m32.imm32) 0 1 0 n)                           ; total += n
      (rec-x86-at (rec-form sub.r/m32.imm32) 0 1 4 n)                           ; left -= n
      (rec-x86-at (rec-form add.r/m32.imm32) 0 1 16 *rec-native-before*)        ; its native ones
      (rec-x86 (rec-form mov.r64.imm64) 0 2 0 (host-code-link-at *rec-cell-now*)) ; rdx: the cell
      (when (>= *rec-chain-guard* 0)
        (rec-x86-ctx-imm (rec-form cmp.r/m8.imm8) *rec-chain-guard* 0)       ; the guard byte set:
        (rec-x86 (rec-form jne.rel32) 0 0 0 0)                                 ; back to the run loop
        (setq *rec-guard-jump* *rec-pos*))
      (when (= *rec-cell-per-inst* 1)
        (rec-x86-at (rec-form mov.r32.r/m32) 0 1 40 0)                          ; eax: the instance
        (rec-x86 (rec-form shl.r/m64.imm8) 0 0 0 5)                             ; its cell, 32 bytes each
        (rec-x86 (rec-form add.r64.r/m64) 2 0 0 0))
      (rec-x86-at (rec-form mov.r64.r/m64) 0 2 0 0)                             ; rax: its entry
      (rec-x86 (rec-form test.r/m64.r64) 0 0 0 0)
      (rec-x86 (rec-form je.rel32) 0 0 0 0)
      (let ((guard (if (>= *rec-chain-guard* 0) *rec-guard-jump* 0)) (none *rec-pos*)
            (stale0 0) (stale1 0) (short 0) (other 0))
        (when (= *rec-cell-per-inst* 1)
          (rec-x86-at (rec-form mov.r64.r/m64) 8 2 24 0)                        ; r8: the epoch it was filled in
          (rec-x86-at (rec-form mov.r64.r/m64) 6 1 48 0)                        ; rsi: this instance's page stamps
          (rec-x86-at (rec-form movzx.r32.r/m8) 7 2 20 0)                       ; edi: target block's first page
          (rec-emit-m (rec-form cmp.r64.r/m64) 8 6 7 8 0 0 0)                   ; filled epoch < stamps[p0]?
          (rec-x86 (rec-form jb.rel32) 0 0 0 0)
          (setq stale0 *rec-pos*)
          (rec-x86-at (rec-form movzx.r32.r/m8) 7 2 21 0)                       ; edi: target block's last page
          (rec-emit-m (rec-form cmp.r64.r/m64) 8 6 7 8 0 0 0)                   ; filled epoch < stamps[p1]?
          (rec-x86 (rec-form jb.rel32) 0 0 0 0)
          (setq stale1 *rec-pos*))
        (rec-x86-at (rec-form mov.r32.r/m32) 8 2 16 0)                         ; r8d: its length
        (rec-x86-at (rec-form cmp.r/m32.r32) 8 1 4 0)                          ; left < length?
        (rec-x86 (rec-form jb.rel32) 0 0 0 0)
        (setq short *rec-pos*)
        (rec-x86-at (rec-form mov.r64.r/m64) 8 2 8 0)                          ; r8: its guest pc
        (rec-x86-ctx (if (= *rec-pc-bytes* 8) (rec-form cmp.r64.r/m64) (rec-form cmp.r32.r/m32))
                     8 (rec-pc-off))
        (rec-x86 (rec-form jne.rel32) 0 0 0 0)
        (setq other *rec-pos*)
        ;; the next block's entry takes the state and memory where a call would pass them
        (rec-mov 7 (rec-reg :context))
        (rec-mov 6 (rec-reg :membase))
        (rec-x86-at (rec-form mov.r64.r/m64) 2 4 0 0)                         ; rdx: the chain record
        (rec-emit-pops)
        (rec-x86 (rec-form jmp.r/m64) 0 0 0 0)
        (rec-patch-rel32 none)
        (unless (= guard 0) (rec-patch-rel32 guard))
        (unless (= stale0 0) (rec-patch-rel32 stale0))
        (unless (= stale1 0) (rec-patch-rel32 stale1))
        (rec-patch-rel32 short)
        (rec-patch-rel32 other)
        (rec-x86-at (rec-form mov.r/m64.r64) 2 1 8 0)                          ; the cell, for the run loop
        (rec-x86 (rec-form mov.r32.imm32) 0 0 0 0)                              ; n is in the total
        (rec-emit-jmp *rec-exit*)))
    ;; IA-32: the same with ECX the chain record and EDX the cell, EAX the value compared; a 64-bit
    ;; field's address in its low word (tools/ctil/resolute/dos). The next block's entry finds the
    ;; caller's three arguments where its own call left them: the pops, then JMP. No local table
    ;; links here (*rec-cell-per-inst*: the SPU's map, spui386.lisp, :chain nil)
    :i386 (
      (rec-x86-at (rec-form mov.r32.r/m32) 1 4 (rec-chain-arg) 0)               ; ecx: the chain record
      (rec-x86-at (rec-form add.r/m32.imm32) 0 1 0 n)                           ; total += n
      (rec-x86-at (rec-form sub.r/m32.imm32) 0 1 4 n)                           ; left -= n
      (rec-x86-at (rec-form add.r/m32.imm32) 0 1 16 *rec-native-before*)        ; its native ones
      (rec-x86 (rec-form mov.r64.imm64) 0 2 0 (wrap 32 (host-code-link-at *rec-cell-now*))) ; edx: the cell
      (when (>= *rec-chain-guard* 0)
        (rec-x86-ctx-imm (rec-form cmp.r/m8.imm8) *rec-chain-guard* 0)
        (rec-x86 (rec-form jne.rel32) 0 0 0 0)
        (setq *rec-guard-jump* *rec-pos*))
      (rec-x86-at (rec-form mov.r32.r/m32) 0 2 0 0)                             ; eax: its entry
      (rec-x86 (rec-form test.r/m64.r64) 0 0 0 0)
      (rec-x86 (rec-form je.rel32) 0 0 0 0)
      (let ((guard (if (>= *rec-chain-guard* 0) *rec-guard-jump* 0)) (none *rec-pos*)
            (short 0) (other 0) (other-hi 0))
        (rec-x86-at (rec-form mov.r32.r/m32) 0 2 16 0)                          ; eax: its length
        (rec-x86-at (rec-form cmp.r/m32.r32) 0 1 4 0)                           ; left < length?
        (rec-x86 (rec-form jb.rel32) 0 0 0 0)
        (setq short *rec-pos*)
        (rec-x86-at (rec-form mov.r32.r/m32) 0 2 8 0)                           ; eax: its guest pc
        (rec-x86-ctx (rec-form cmp.r32.r/m32) 0 (rec-pc-off))
        (rec-x86 (rec-form jne.rel32) 0 0 0 0)
        (setq other *rec-pos*)
        (when (= *rec-pc-bytes* 8)
          (rec-x86-at (rec-form mov.r32.r/m32) 0 2 12 0)                        ; its high word
          (rec-x86-ctx (rec-form cmp.r32.r/m32) 0 (+ (rec-pc-off) 4))
          (rec-x86 (rec-form jne.rel32) 0 0 0 0)
          (setq other-hi *rec-pos*))
        (rec-x86-at (rec-form mov.r32.r/m32) 0 2 0 0)                           ; eax: its entry
        (rec-emit-pops)
        (rec-x86 (rec-form jmp.r/m64) 0 0 0 0)                                  ; jmp eax
        (rec-patch-rel32 none)
        (unless (= guard 0) (rec-patch-rel32 guard))
        (rec-patch-rel32 short)
        (rec-patch-rel32 other)
        (unless (= other-hi 0) (rec-patch-rel32 other-hi))
        (rec-x86-at (rec-form mov.r/m32.r32) 2 1 8 0)                           ; the cell, for the run loop
        (rec-x86 (rec-form mov.r32.imm32) 0 0 0 0)                              ; n is in the total
        (rec-emit-jmp *rec-exit*))))
  nil)

(defun rec-emit-prologue ()
  "-> the entry offset. The exit sequence comes first, so that early exits
   jump back to a known place"
  (setq *rec-pos* 0 *rec-dirty* 0 *rec-exit* 0 *rec-npc-set* 0)
  (rec-choose-saved)
  (rec-emit-epilogue)
  (let ((entry *rec-pos*) (pad (rec-stack-pad)))
    (declare (type u8 pad))
    (dotimes (i *rec-npush*)
      (rec-x86 (rec-form push.r64) 0 (aref *rec-push* i) 0 0))
    (when (> pad 0) (rec-x86 (rec-form sub.r/m64.imm8) 0 4 0 pad))
    ;; rdx: this host thread's chain record (host-code-run-chain), kept in the frame (x86-64)
    (when (= *rec-chain* 1)
      (rec-host-case
        :x86-64 ((rec-x86 (rec-form sub.r/m64.imm8) 0 4 0 16)
                 (rec-x86-at (rec-form mov.r/m64.r64) 2 4 0 0))
        ;; IA-32: it stays the third argument (rec-chain-arg)
        :i386 (nil)))
    (rec-host-case
      :x86-64 ((rec-mov (rec-reg :context) 7)                    ; rdi: the state
               (rec-mov (rec-reg :membase) 6))                   ; rsi: guest memory
      ;; cdecl: the state is the first argument, above the return address
      :i386 ((rec-emit-m (rec-form mov.r32.r/m32) (rec-reg :context) 4 8 1 (+ pad (* 4 *rec-npush*) 4) 0 0)))
    (rec-load-hot)
    entry))

(defun rec-emit-jmp (target)
  "jmp rel32 to TARGET in the block"
  (declare (type u32 target))
  (rec-x86 (rec-form jmp.rel32) 0 0 0 (wrap 32 (- target (+ *rec-pos* 5)))))

(defun rec-emit-end (pc n done)
  "the block's normal end: store what was written, pc = npc = PC, N run;
   after a native branch (it set npc), pc = npc; DONE true: the guest's
   glue wrote the pc (rec-block-end-pc)"
  (declare (type u64 pc) (type u32 n))
  (rec-flush-dirty)
  (cond
    (done nil)
    ((= *rec-npc-set* 1)
      (if (= *rec-pc-bytes* 8)
          (progn (rec-x86-ctx (rec-form mov.r64.r/m64) 0 (rec-npc-off))
                 (rec-x86-ctx (rec-form mov.r/m64.r64) 0 (rec-pc-off)))
          (progn (rec-x86-ctx (rec-form mov.r32.r/m32) 0 (rec-npc-off))
                 (rec-x86-ctx (rec-form mov.r/m32.r32) 0 (rec-pc-off)))))
    (t (rec-store-pc (rec-pc-off) pc)
       (rec-store-pc (rec-npc-off) pc)
       (rec-npc-sync pc)))
  (if (= *rec-chain* 1)
      (rec-emit-link n)
      (progn (rec-x86 (rec-form mov.r32.imm32) 0 0 0 n)
             (rec-emit-epilogue)))
  ;; the block's 128-bit constants, after its last instruction (vec.lisp)
  (rec-pool-flush))

;; A seeded variant (isel's front.lisp: a field of a slot the pair leaves out taken at a value the machine
;; declares, FPSCR[RN] = 0) is the instruction's native code only where the field has that value: the field is
;; tested first, the native code runs, and where it differs the interpreter runs the instruction instead
;; (REC-EMIT-FALLBACK). Both ways start and end with every alias stored (REC-FLUSH-DIRTY; the fallback reloads
;; them), so the code after them sees the guest registers alike.

(defun rec-seed-check (off mask set)
  "the test of a seed: TEST dword [context + OFF], MASK (the field's bits),
   then a jump to the interpreter's way where the field is not the seed's:
   JNZ for a seed of 0, JZ for one whose field is all ones (SET 1) -> where
   that jump's rel32 ends (REC-SEED-JOIN patches it)"
  (declare (type u32 off mask) (type u8 set))
  (rec-flush-dirty)
  (rec-x86-ctx-imm (rec-form test.r/m32.imm32) off mask)
  (if (= set 1)
      (rec-x86 (rec-form je.rel32) 0 0 0 0)
      (rec-x86 (rec-form jne.rel32) 0 0 0 0))
  *rec-pos*)

(defun rec-seed-join (slow insn)
  "after a seeded variant's native code: a jump past the interpreter's way,
   the interpreter's way (SLOW, REC-SEED-CHECK's jump, lands there), and the
   two joined"
  (declare (type u32 slow insn))
  (rec-flush-dirty)
  (rec-x86 (rec-form jmp.rel32) 0 0 0 0)
  (let ((done *rec-pos*))
    (declare (type u32 done))
    (rec-patch-rel32 slow)
    (rec-emit-fallback *rec-insn-pc* *rec-insn-index* insn)
    (rec-patch-rel32 done))
  nil)

(defun rec-call-arg-reg (k a0 a1 a2 a3 a4)
  "the host register holding argument K (0..4) of REC-EMIT-CALL"
  (declare (type u8 k a0 a1 a2 a3 a4))
  (case k (0 a0) (1 a1) (2 a2) (3 a3) (t a4)))

(defun rec-sysv-arg-reg (k)
  "the SysV x86-64 register number for call argument K after cpu in RDI"
  (declare (type u8 k))
  (case k (0 6) (1 2) (2 1) (3 8) (t 9)))

(defun rec-call-result-in ()
  "a fresh temporary holding the result saved from the instruction's native call"
  (let ((r (rec-temp)))
    (rec-mov r *rec-call-result*)
    r))

(defun rec-call-result-free ()
  "release the temporary holding the native call's result, if any"
  (when (/= *rec-call-result* +no-reg+)
    (rec-temp-free *rec-call-result* +no-reg+)
    (setq *rec-call-result* +no-reg+))
  nil)

(defun rec-emit-call (addr has-ret exit-off exit-mask nargs a0 a1 a2 a3 a4)
  "emit a native call to defcall entry ADDR (with NARGS scalar args in
   A0..A4). Flushes dirty aliases and sets pc/npc first, invokes
   *REC-CALL-HOOK* when enabled (lockstep), passes cpu in RDI and args in
   SysV RSI..R9, captures RAX if HAS-RET = 1, exits the block when
   ([context + EXIT-OFF] & EXIT-MASK) /= 0, and reloads hot aliases."
  (declare (type u64 addr) (type u32 exit-off exit-mask)
           (type u8 has-ret nargs a0 a1 a2 a3 a4))
  (rec-flush-dirty)
  (rec-host-case
    :x86-64 (
      (rec-x86 (rec-form push.r64) 0 (rec-reg :membase) 0 0)
      (rec-x86 (rec-form push.r64) 0 (rec-reg :context) 0 0)
      ;; Save evaluated arg registers before pc/npc store or call-hook can touch RAX/regs
      (dotimes (j nargs)
        (let ((k (- nargs 1 j)))
          (declare (type u8 k))
          (rec-x86 (rec-form push.r64) 0 (rec-call-arg-reg k a0 a1 a2 a3 a4) 0 0)))
      (rec-store-pc (rec-pc-off) *rec-insn-pc*)
      (rec-store-pc (rec-npc-off) (wrap 64 (+ *rec-insn-pc* *rec-insn-bytes*)))
      (when (/= *rec-call-hook-on* 0)
        (when (oddp nargs) (rec-x86 (rec-form sub.r/m64.imm8) 0 4 0 8))
        (rec-mov 7 (rec-reg :context))
        (rec-x86 (rec-form mov.r32.imm32) 0 6 0 *rec-insn-word*)
        (rec-x86 (rec-form mov.r64.imm64) 0 0 0 *rec-call-hook*)
        (rec-x86 (rec-form call.r/m64) 0 0 0 0)
        (when (oddp nargs) (rec-x86 (rec-form add.r/m64.imm8) 0 4 0 8)))
      (dotimes (k nargs)
        (rec-x86 (rec-form pop.r64) 0 (rec-sysv-arg-reg k) 0 0))
      (rec-x86-at (rec-form mov.r64.r/m64) 7 4 0 0)
      (rec-x86 (rec-form mov.r64.imm64) 0 0 0 addr)
      (rec-x86 (rec-form call.r/m64) 0 0 0 0)
      (rec-x86 (rec-form pop.r64) 0 (rec-reg :context) 0 0)
      (rec-x86 (rec-form pop.r64) 0 (rec-reg :membase) 0 0))
    :i386 ((error "rec-emit-call: no native defcall lowering on IA-32 yet")))
  (dotimes (k nargs)
    (rec-temp-free (rec-call-arg-reg k a0 a1 a2 a3 a4) +no-reg+))
  (when (= has-ret 1)
    (let ((res (rec-temp)))
      (declare (type u8 res))
      (rec-mov res 0)
      (setq *rec-call-result* res)))
  (when (/= exit-mask 0)
    (rec-x86-ctx-imm (rec-form test.r/m32.imm32) exit-off exit-mask)
    (rec-x86 (rec-form je.rel32) 0 0 0 0)
    (let ((cont *rec-pos*))
      (declare (type u32 cont))
      (if (= *rec-pc-bytes* 8)
          (progn (rec-x86-ctx (rec-form mov.r64.r/m64) 0 (rec-npc-off))
                 (rec-x86-ctx (rec-form mov.r/m64.r64) 0 (rec-pc-off)))
          (progn (rec-x86-ctx (rec-form mov.r32.r/m32) 0 (rec-npc-off))
                 (rec-x86-ctx (rec-form mov.r/m32.r32) 0 (rec-pc-off))))
      (when (= *rec-chain* 1)
        (rec-x86-at (rec-form mov.r64.r/m64) 1 4 0 0)
        (rec-x86-at (rec-form add.r/m32.imm32) 0 1 16 (+ *rec-native-before* 1)))
      (rec-x86 (rec-form mov.r32.imm32) 0 0 0 (+ *rec-insn-index* 1))
      (rec-emit-jmp *rec-exit*)
      (rec-patch-rel32 cont)))
  (rec-load-hot)
  nil)

(defun rec-emit-fallback (pc i insn &optional (step (rec-step-address insn)))
  "guest instruction I of the block (at PC, the word INSN) through the
   interpreter: the state is made exact, then the guest's step entry for
   INSN (at STEP; a guest through block.lisp's hooks: its rec-step-address's) runs it; a nonzero result (it branched or raised an
   exception) leaves the block with I + 1 run"
  (declare (type u64 pc step) (type u32 i insn))
  (rec-flush-dirty)
  (rec-store-pc (rec-pc-off) pc)
  (if (= *rec-no-sync* 1)
      (setq *rec-no-sync* 0)
      (rec-npc-sync pc))
  (rec-host-case
    ;; SysV: membase and context are caller-saved; two pushes keep rsp aligned
    :x86-64 ((rec-x86 (rec-form push.r64) 0 (rec-reg :membase) 0 0)
             (rec-x86 (rec-form push.r64) 0 (rec-reg :context) 0 0)
             (rec-mov 7 (rec-reg :context))                                  ; rdi: the state
             (rec-x86 (rec-form mov.r32.imm32) 0 6 0 insn)                   ; esi: the instruction word
             (rec-x86 (rec-form mov.r64.imm64) 0 0 0 step)
             (rec-x86 (rec-form call.r/m64) 0 0 0 0)
             (rec-x86 (rec-form pop.r64) 0 (rec-reg :context) 0 0)
             (rec-x86 (rec-form pop.r64) 0 (rec-reg :membase) 0 0))
    ;; cdecl: the arguments pushed right to left, popped by the caller;
    ;; context (callee-saved) survives the call
    :i386 ((rec-x86 (rec-form push.imm32) 0 0 0 insn)
           (rec-x86 (rec-form push.r32) 0 (rec-reg :context) 0 0)
           (rec-x86 (rec-form mov.r32.imm32) 0 0 0 step)
           (rec-x86 (rec-form call.r/m32) 0 0 0 0)
           (rec-x86 (rec-form add.r/m32.imm8) 0 4 0 8)))
  (rec-x86 (rec-form test.r/m8.r8) 0 0 0 0)                ; the result is a C bool in al
  (rec-x86 (rec-form je.rel8) 0 0 0 0)
  (let ((patch (- *rec-pos* 1)))
    (when (= *rec-chain* 1)
      ;; the native instructions before this one, in the chain record
      (rec-x86-at (rec-form mov.r64.r/m64) 1 4 0 0)
      (rec-x86-at (rec-form add.r/m32.imm32) 0 1 16 *rec-native-before*))
    (rec-x86 (rec-form mov.r32.imm32) 0 0 0 (+ i 1))
    (rec-emit-jmp *rec-exit*)
    (setf (aref *rec-code* patch) (- *rec-pos* (+ patch 1))))
  ;; the instruction may have written any guest register
  (rec-load-hot)
  nil)
