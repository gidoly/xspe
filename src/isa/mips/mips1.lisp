;;;; mips1.lisp - MIPS I semantics, for every model (the R3000A runs them as they are, the R5900 as MIPS III does).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each body is written from [MIPSIV] (whose MIPS I instructions are
;;;; described for 32- and 64-bit processors alike) and checked against
;;;; [R3000] and [PSXSPX] ("CPU Specifications") for the 32-bit CPU, in the
;;;; core vocabulary (docs/lisp.md). The same body serves both models:
;;;; The model helpers of state.lisp expand per model (each body runs with
;;;; its model's ISA in scope), so that on the R3000A a 32-bit result is
;;;; stored as it is and on the R5900 it is sign-extended to 64 bits
;;;; (SET-GPR32), comparisons read XLEN-bit signed values (SGPR), and a load
;;;; on the R3000A lands after its delay slot (core's SET-REG-LOAD).
;;;;
;;;; Written for the R3000A only (:only :r3000a), and left to the R5900's own
;;;; description: mult/multu (the R5900's encoding has an rd operand, which
;;;; it writes too [EEUM]) and lwr (on a 64-bit CPU a partial lwr keeps the
;;;; register's high half: the R5900's and the VR4300's). The VR4300's
;;;; mult, multu, div and divu are its own (mips4k.lisp: what its multiplier
;;;; and divider do with registers that are not sign-extended words), and
;;;; its sra and srav shift the whole register ([AETHER64] interp.c).
;;;; The Allegrex, 32-bit as the R3000A, shares them (its mult, multu, div
;;;; and lwr are the R3000A's [PPSSPP] Interpreter.cpp, its load without a
;;;; delay); its divu by zero is its own (allegrex.lisp).
;;;;
;;;; Loads and stores reach memory through WITH-VADDR and BYTE-LANE
;;;; (state.lisp): one body for the little-endian models (an address
;;;; error for a misaligned address) and the big-endian VR4300, which
;;;; translates the address first (its TLB exceptions).
;;;;
;;;; Values [MIPSIV] leaves undefined are the R3000A's, as [PSXSPX] ("CPU ALU
;;;; Opcodes", "Multiply/divide") measured them: div and divu by zero, and
;;;; -2^31 / -1, return the table's HI and LO (no exception). The R5900
;;;; shares the bodies, so it gets the same values (unverified on the EE).
;;;;
;;;; Every GPR write goes through core's SET-REG of gpr (directly or through
;;;; SET-GPR32, SET-GPRX) or SET-REG-LOAD: the R3000A's step reads the
;;;; written register from those forms to commit the load in flight exactly
;;;; (exec.lisp).
;;;;
;;;; :asm specs (asm.lisp): a field name, (simm f) a signed immediate in
;;;; field f, (b-rel f) a branch target (a label or a byte offset from the
;;;; delay slot), (j-abs f) a jump target (a label or an address in the same
;;;; 256 MiB region).

(in-package :isa.mips)

;;; ---- helpers -----------------------------------------------------------------------

;; the value of GPR N as a load merging with it sees it: on a model with a
;; load delay slot, the value of a load still in flight to N (the previous
;; instruction's), else the register. lwl/lwr after a load of the same
;; register merge with the loaded value, not the stale one [PSXSPX] "Unaligned
;; Load/Store" ("no delay required between lwl and lwr").
(defmacro gpr-inflight (n &environment env)
  (if (static-value '(model-has :load-delay) env)
      `(if (= (mips-lfr cpu) ,n) (mips-lfv cpu) (reg gpr ,n))
      `(reg gpr ,n)))


;; what SRA and SRAV shift right: the word of GPR N, sign-extended
;; ([MIPSIV]); the VR4300 shifts the whole 64-bit register and keeps the
;; low 32 bits, so the high word's bits shift in ([AETHER64] interp.c,
;; "SRA quirk")
(defmacro sra-source (n &environment env)
  (if (eq (env-mips-model env) :vr4300)
      `(sext 64 (reg gpr ,n))
      `(sext 32 (reg gpr ,n))))

;;; ---- arithmetic ([MIPSIV] ADD ADDI ADDU ADDIU SUB SUBU) ------------------------------

;; ADD: "temp <- GPR[rs] + GPR[rt]; if (32_bit_arithmetic_overflow) then
;; SignalException(IntegerOverflow) else GPR[rd] <- sign_extend(temp31..0)"
(defmips add (:asm "add" rd rs rt) (:doc "Add Word")
  (if (= (add-overflow 32 (reg gpr rs) (reg gpr rt)) 1)
      (raise :overflow)
      (set-gpr32 rd (+ (reg gpr rs) (reg gpr rt)))))

;; ADDI: "temp <- GPR[rs] + sign_extend(immediate); if
;; (32_bit_arithmetic_overflow) then SignalException(IntegerOverflow) else
;; GPR[rt] <- sign_extend(temp31..0)"
(defmips addi (:asm "addi" rt rs (simm imm)) (:doc "Add Immediate Word")
  (if (= (add-overflow 32 (reg gpr rs) (sext 16 imm)) 1)
      (raise :overflow)
      (set-gpr32 rt (+ (reg gpr rs) (sext 16 imm)))))

;; ADDU: "temp <- GPR[rs] + GPR[rt]; GPR[rd] <- sign_extend(temp31..0)" (no
;; overflow exception)
(defmips addu (:asm "addu" rd rs rt) (:doc "Add Unsigned Word")
  (set-gpr32 rd (+ (reg gpr rs) (reg gpr rt))))

;; ADDIU: "temp <- GPR[rs] + sign_extend(immediate); GPR[rt] <- sign_extend(temp31..0)"
(defmips addiu (:asm "addiu" rt rs (simm imm)) (:doc "Add Immediate Unsigned Word")
  (set-gpr32 rt (+ (reg gpr rs) (sext 16 imm))))

;; SUB: "temp <- GPR[rs] - GPR[rt]; if (32_bit_arithmetic_overflow) then
;; SignalException(IntegerOverflow) else GPR[rd] <- sign_extend(temp31..0)":
;; the overflow is the signed difference not fitting 32 bits
(defmips sub (:asm "sub" rd rs rt) (:doc "Subtract Word")
  (if (= (sub-overflow 32 (reg gpr rs) (reg gpr rt)) 1)
      (raise :overflow)
      (set-gpr32 rd (- (reg gpr rs) (reg gpr rt)))))

;; SUBU: "temp <- GPR[rs] - GPR[rt]; GPR[rd] <- sign_extend(temp31..0)"
(defmips subu (:asm "subu" rd rs rt) (:doc "Subtract Unsigned Word")
  (set-gpr32 rd (- (reg gpr rs) (reg gpr rt))))

;;; ---- logical ([MIPSIV] AND OR XOR NOR ANDI ORI XORI LUI) ---------------------
;;; on the whole register: "GPR[rd] <- GPR[rs] and GPR[rt]"

(defmips and (:asm "and" rd rs rt) (:doc "And")
  (set-reg gpr rd (logand (reg gpr rs) (reg gpr rt))))

(defmips or (:asm "or" rd rs rt) (:doc "Or")
  (set-reg gpr rd (logior (reg gpr rs) (reg gpr rt))))

(defmips xor (:asm "xor" rd rs rt) (:doc "Exclusive Or")
  (set-reg gpr rd (logxor (reg gpr rs) (reg gpr rt))))

;; NOR: "GPR[rd] <- GPR[rs] nor GPR[rt]", XLEN bits
(defmips nor (:asm "nor" rd rs rt) (:doc "Not Or")
  (set-gprx rd (lognot (logior (reg gpr rs) (reg gpr rt)))))

;; ANDI, ORI, XORI: "GPR[rt] <- zero_extend(immediate) and GPR[rs]"
(defmips andi (:asm "andi" rt rs imm) (:doc "And Immediate")
  (set-reg gpr rt (logand (reg gpr rs) imm)))

(defmips ori (:asm "ori" rt rs imm) (:doc "Or Immediate")
  (set-reg gpr rt (logior (reg gpr rs) imm)))

(defmips xori (:asm "xori" rt rs imm) (:doc "Exclusive Or Immediate")
  (set-reg gpr rt (logxor (reg gpr rs) imm)))

;; LUI: "GPR[rt] <- sign_extend(immediate || 0^16)"
(defmips lui (:asm "lui" rt imm) (:doc "Load Upper Immediate")
  (set-gpr32 rt (ash imm 16)))

;;; ---- shifts ([MIPSIV] SLL SRL SRA SLLV SRLV SRAV) -------------------------------------
;;; on the low 32 bits of GPR[rt], the result sign-extended; the variable
;;; shifts take "s <- GPR[rs]4..0"

;; The shifts by an immediate have no rs, and the R5900 does not look at the field's bits ([PCSX2]
;; R5900OpcodeTables.cpp takes a SPECIAL instruction by its function field alone): a game library's routine runs
;; its constant 00FF00FFh, DSRA32 into register 0, on its way to its return. The generated encodings ask for
;; zeros there, so the R5900's are given again with the field free. The R3000A keeps them: [R3000] gives the
;; field as 00000, and [PSXSPX] leaves nonzero bits open.
(defmipsenc sll "000000 ..... rt:5 rd:5 sa:5 000000" :in (:r5900) :args "d,w,<" :pinfo (:wr-1 :rd-2))
(defmipsenc srl "000000 ..... rt:5 rd:5 sa:5 000010" :in (:r5900) :args "d,w,<" :pinfo (:wr-1 :rd-2))
(defmipsenc sra "000000 ..... rt:5 rd:5 sa:5 000011" :in (:r5900) :args "d,w,<" :pinfo (:wr-1 :rd-2))

;; SLL: "s <- sa; temp <- GPR[rt](31-s)..0 || 0^s; GPR[rd] <- sign_extend(temp)"
(defmips sll (:asm "sll" rd rt sa) (:doc "Shift Word Left Logical")
  (set-gpr32 rd (ash (wrap 32 (reg gpr rt)) sa)))

;; SRL: "s <- sa; temp <- 0^s || GPR[rt]31..s; GPR[rd] <- sign_extend(temp)"
(defmips srl (:asm "srl" rd rt sa) (:doc "Shift Word Right Logical")
  (set-gpr32 rd (ash (wrap 32 (reg gpr rt)) (- sa))))

;; SRA: "s <- sa; temp <- (GPR[rt]31)^s || GPR[rt]31..s; GPR[rd] <- sign_extend(temp)"
(defmips sra (:asm "sra" rd rt sa) (:doc "Shift Word Right Arithmetic")
  (set-gpr32 rd (ash (sra-source rt) (- sa))))

;; SLLV: "s <- GPR[rs]4..0; temp <- GPR[rt](31-s)..0 || 0^s; GPR[rd] <- sign_extend(temp)"
(defmips sllv (:asm "sllv" rd rt rs) (:doc "Shift Word Left Logical Variable")
  (set-gpr32 rd (ash (wrap 32 (reg gpr rt)) (wrap 5 (reg gpr rs)))))

;; SRLV: "s <- GPR[rs]4..0; temp <- 0^s || GPR[rt]31..s; GPR[rd] <- sign_extend(temp)"
(defmips srlv (:asm "srlv" rd rt rs) (:doc "Shift Word Right Logical Variable")
  (set-gpr32 rd (ash (wrap 32 (reg gpr rt)) (- (wrap 5 (reg gpr rs))))))

;; SRAV: "s <- GPR[rs]4..0; temp <- (GPR[rt]31)^s || GPR[rt]31..s; GPR[rd] <- sign_extend(temp)"
(defmips srav (:asm "srav" rd rt rs) (:doc "Shift Word Right Arithmetic Variable")
  (set-gpr32 rd (ash (sra-source rt) (- (wrap 5 (reg gpr rs))))))

;;; ---- comparisons ([MIPSIV] SLT SLTU SLTI SLTIU) --------------------------------------

;; SLT: "if GPR[rs] < GPR[rt] then GPR[rd] <- 0^(GPRLEN-1) || 1 else 0",
;; signed; SLTU unsigned. Both compare the whole register.
(defmips slt (:asm "slt" rd rs rt) (:doc "Set on Less Than")
  (set-reg gpr rd (b2i (< (sgpr rs) (sgpr rt)))))

(defmips sltu (:asm "sltu" rd rs rt) (:doc "Set on Less Than Unsigned")
  (set-reg gpr rd (b2i (< (xgpr rs) (xgpr rt)))))

;; SLTI: "if GPR[rs] < sign_extend(immediate) then GPR[rt] <- 0^(GPRLEN-1) || 1"
(defmips slti (:asm "slti" rt rs (simm imm)) (:doc "Set on Less Than Immediate")
  (set-reg gpr rt (b2i (< (sgpr rs) (sext 16 imm)))))

;; SLTIU: the same unsigned, the immediate still sign-extended to GPRLEN
;; bits first ([PSXSPX]: "[0..7FFFh] U [FFFF8000h..FFFFFFFFh]")
(defmips sltiu (:asm "sltiu" rt rs (simm imm)) (:doc "Set on Less Than Immediate Unsigned")
  (set-reg gpr rt (b2i (< (xgpr rs) (xwrap (sext 16 imm))))))

;;; ---- multiply and divide ([MIPSIV] MULT MULTU DIV DIVU MFHI MFLO MTHI MTLO) -------

;; MULT: "prod <- GPR[rs]31..0 * GPR[rt]31..0; LO <- sign_extend(prod31..0);
;; HI <- sign_extend(prod63..32)", signed. The R3000A's (rs, rt only).
(defmips mult (:only :r3000a :allegrex) (:asm "mult" rs rt) (:doc "Multiply Word")
  (let ((p (* (sext 32 (reg gpr rs)) (sext 32 (reg gpr rt)))))
    (progn (set-reg lo (reg32 p)) (set-reg hi (reg32 (ash p -32))))))

;; MULTU: the same, unsigned (the VR4300's too: [AETHER64] interp.c, the
;; words' product)
(defmips multu (:only :r3000a :vr4300 :allegrex) (:asm "multu" rs rt) (:doc "Multiply Unsigned Word")
  (let ((p (* (wrap 32 (reg gpr rs)) (wrap 32 (reg gpr rt)))))
    (progn (set-reg lo (reg32 p)) (set-reg hi (reg32 (ash p -32))))))

;; DIV: "q <- GPR[rs]31..0 div GPR[rt]31..0; LO <- sign_extend(q31..0);
;; r <- GPR[rs]31..0 mod GPR[rt]31..0; HI <- sign_extend(r31..0)", signed,
;; the quotient truncated toward zero and the remainder of the dividend's
;; sign. Undefined in [MIPSIV] for a zero divisor and -2^31 / -1; the
;; R3000A gives [PSXSPX]: "div 0..+7FFFFFFFh 0 --> Hi=Rs Lo=-1", "div
;; -80000000h..-1 0 --> Rs, +1", "div -80000000h -1 --> 0, -80000000h" (no
;; exception).
(defmips div (:only :r3000a :allegrex) (:asm "div" rs rt) (:doc "Divide Word")
  (let ((n (sext 32 (reg gpr rs))) (d (sext 32 (reg gpr rt))))
    (cond ((= d 0)
           (progn (set-reg lo (reg32 (if (< n 0) 1 -1))) (set-reg hi (reg32 n))))
          ((and (= n #x-80000000) (= d -1))
           (progn (set-reg lo (reg32 n)) (set-reg hi 0)))
          (t
           (let ((q (truncate n d)))
             (progn (set-reg lo (reg32 q)) (set-reg hi (reg32 (- n (* q d))))))))))

;; DIVU: the same, unsigned; by zero [PSXSPX]: "divu 0..FFFFFFFFh 0 --> Rs FFFFFFFFh"
;; (the VR4300's [AETHER64] interp.c: LO all ones, HI the dividend)
(defmips divu (:only :r3000a :vr4300) (:asm "divu" rs rt) (:doc "Divide Unsigned Word")
  (let ((n (wrap 32 (reg gpr rs))) (d (wrap 32 (reg gpr rt))))
    (if (= d 0)
        (progn (set-reg lo (reg32 #xFFFFFFFF)) (set-reg hi (reg32 n)))
        (let ((q (truncate n d)))
          (progn (set-reg lo (reg32 q)) (set-reg hi (reg32 (- n (* q d)))))))))

;; MFHI: "GPR[rd] <- HI"; MFLO: "GPR[rd] <- LO"
(defmips mfhi (:asm "mfhi" rd) (:doc "Move From HI")
  (set-reg gpr rd (reg hi)))

(defmips mflo (:asm "mflo" rd) (:doc "Move From LO")
  (set-reg gpr rd (reg lo)))

;; MTHI: "HI <- GPR[rs]"; MTLO: "LO <- GPR[rs]"
(defmips mthi (:asm "mthi" rs) (:doc "Move To HI")
  (set-reg hi (reg gpr rs)))

(defmips mtlo (:asm "mtlo" rs) (:doc "Move To LO")
  (set-reg lo (reg gpr rs)))

;;; ---- loads ([MIPSIV] LB LBU LH LHU LW LWL LWR) ---------------------------------------
;;; "vAddr <- sign_extend(offset) + GPR[base]"; a misaligned address is an
;;; address error and rt is left as it is ([PSXSPX] "Load instructions").
;;; WITH-VADDR (state.lisp) checks the alignment, and on the VR4300
;;; translates the address (a TLB exception leaves rt as it is too).

;; LB: "GPR[rt] <- sign_extend(memword7+8*byte..8*byte)"; LBU zero-extends
(defmips lb (:asm "lb" rt (simm imm) rs) (:doc "Load Byte")
  (with-vaddr (a (vaddr rs imm) :load 1)
    (set-reg-load gpr rt (reg32 (sext 8 (mem 8 a))))))

(defmips lbu (:asm "lbu" rt (simm imm) rs) (:doc "Load Byte Unsigned")
  (with-vaddr (a (vaddr rs imm) :load 1)
    (set-reg-load gpr rt (mem 8 a))))

;; LH: "if vAddr0 /= 0 then SignalException(AddressError) ... GPR[rt] <-
;; sign_extend(memword15+8*byte..8*byte)"; LHU zero-extends
(defmips lh (:asm "lh" rt (simm imm) rs) (:doc "Load Halfword")
  (with-vaddr (a (vaddr rs imm) :load 2)
    (set-reg-load gpr rt (reg32 (sext 16 (mem 16 a))))))

(defmips lhu (:asm "lhu" rt (simm imm) rs) (:doc "Load Halfword Unsigned")
  (with-vaddr (a (vaddr rs imm) :load 2)
    (set-reg-load gpr rt (mem 16 a))))

;; LW: "if vAddr1..0 /= 0 then SignalException(AddressError) ... GPR[rt] <-
;; sign_extend(memword)"
(defmips lw (:asm "lw" rt (simm imm) rs) (:doc "Load Word")
  (with-vaddr (a (vaddr rs imm) :load 4)
    (set-reg-load gpr rt (reg32 (mem 32 a)))))

;; LWL: the word containing vAddr, shifted so that the byte at vAddr is the
;; register's most significant, replaces the register's high 8 * (b + 1)
;; bits, b the byte's lane in the word (BYTE-LANE: the byte offset in a
;; little-endian model, 3 minus it in a big-endian one); the other bits
;; are the register's ([MIPSIV] LWL, [PSXSPX] "Unaligned Load/Store
;; (Details)": "lwl [N*4+0] transfer upper 8bit of Rt ... lwl [N*4+3]
;; transfer whole 32bit"; big-endian, [AETHER64] interp.c exec_lwl: "rt =
;; (mem << 8k) merged over rt's low 8k bits"). The result is sign-extended
;; from 32 bits. It merges with a load of rt still in flight
;; (GPR-INFLIGHT). A TLB exception of the word reports vAddr itself.
(defmips lwl (:asm "lwl" rt (simm imm) rs) (:doc "Load Word Left")
  (let* ((va (vaddr rs imm)) (b (byte-lane 2 va)))
    (with-vaddr (a (- va (wrap 2 va)) :load 4 :aligned t :fault va)
      (let ((m (mem 32 a)))
        (set-reg-load gpr rt (reg32 (logior (wrap 32 (ash m (- 24 (* 8 b))))
                                            (logand (gpr-inflight rt) (ash #x00FFFFFF (- (* 8 b)))))))))))

;; LWR: the word containing vAddr, shifted so that the byte at vAddr is the
;; register's least significant, replaces the register's low 8 * (4 - b)
;; bits ("lwr [N*4+0] transfer whole 32bit of Rt ... lwr [N*4+3] transfer
;; lower 8bit"). The R3000A's; it merges with a load of rt still in flight.
(defmips lwr (:only :r3000a :allegrex) (:asm "lwr" rt (simm imm) rs) (:doc "Load Word Right")
  (let* ((va (vaddr rs imm)) (b (byte-lane 2 va)))
    (with-vaddr (a (- va (wrap 2 va)) :load 4 :aligned t :fault va)
      (let ((m (mem 32 a)))
        (set-reg-load gpr rt (reg32 (logior (ash m (- (* 8 b)))
                                            (logand (gpr-inflight rt) (wrap 32 (ash #xFFFFFF00 (- 24 (* 8 b))))))))))))

;; LWR on a 64-bit CPU ([MIPSIV] LWR, PCSX2's interpreter [PCSX2], the
;; VR4300's [AETHER64] interp.c exec_lwr: "only a load that reaches bit 31
;; sign-extends"): the merged word is sign-extended when the whole word was
;; loaded (b 0); otherwise only the low 32 bits change and the high 32 keep
;; their value.
(defmips lwr (:only :r5900 :vr4300) (:asm "lwr" rt (simm imm) rs) (:doc "Load Word Right")
  (let* ((va (vaddr rs imm)) (b (byte-lane 2 va)))
    (with-vaddr (a (- va (wrap 2 va)) :load 4 :aligned t :fault va)
      (let* ((m (mem 32 a))
             (w (logior (ash m (- (* 8 b))) (logand (reg gpr rt) (wrap 32 (ash #xFFFFFF00 (- 24 (* 8 b))))))))
        (if (= b 0)
            (set-reg gpr rt (wrap 64 (sext 32 w)))
            (set-reg gpr rt (logior (logand (reg gpr rt) #xFFFFFFFF00000000) (wrap 32 w))))))))

;;; ---- stores ([MIPSIV] SB SH SW SWL SWR) ------------------------------------------

;; SB: "memory[vAddr] <- GPR[rt]7..0", the register driven on A's byte
;; lanes (SET-MEM-LANES, state.lisp: what a machine's bus receives)
(defmips sb (:asm "sb" rt (simm imm) rs) (:doc "Store Byte")
  (with-vaddr (a (vaddr rs imm) :store 1)
    (set-mem-lanes 8 a (reg gpr rt))))

;; SH: "if vAddr0 /= 0 then SignalException(AddressError) ... memory[vAddr] <- GPR[rt]15..0"
(defmips sh (:asm "sh" rt (simm imm) rs) (:doc "Store Halfword")
  (with-vaddr (a (vaddr rs imm) :store 2)
    (set-mem-lanes 16 a (reg gpr rt))))

;; SW: "memory[vAddr] <- GPR[rt]31..0"
(defmips sw (:asm "sw" rt (simm imm) rs) (:doc "Store Word")
  (with-vaddr (a (vaddr rs imm) :store 4)
    (set-mem 32 a (reg gpr rt))))

;; SWL: the register's high 8 * (b + 1) bits to the bytes of the word from
;; its start up to vAddr ("swl [N*4+0] transfer upper 8bit of Rt to [N*4+0]
;; ... swl [N*4+3] whole 32bit"; big-endian, [AETHER64] exec_swl: rt >> 8k
;; to the bytes k..3); the word's other bytes are left. Written as a
;; read-modify-write of the aligned word, which is the same for memory
;; (not for a device register with side effects on reads, which the
;; machine's memory map handles).
(defmips swl (:asm "swl" rt (simm imm) rs) (:doc "Store Word Left")
  (let* ((va (vaddr rs imm)) (b (byte-lane 2 va)))
    (with-vaddr (w (- va (wrap 2 va)) :store 4 :aligned t :fault va)
      (let ((m (mem 32 w)))
        (set-mem 32 w (logior (logand m (wrap 32 (ash #xFFFFFF00 (* 8 b))))
                              (ash (wrap 32 (reg gpr rt)) (- (* 8 b) 24))))))))

;; SWR: the register's low 8 * (4 - b) bits to the bytes of the word from
;; vAddr to its end ("swr [N*4+0] transfer whole 32bit ... swr [N*4+3]
;; lower 8bit")
(defmips swr (:asm "swr" rt (simm imm) rs) (:doc "Store Word Right")
  (let* ((va (vaddr rs imm)) (b (byte-lane 2 va)))
    (with-vaddr (w (- va (wrap 2 va)) :store 4 :aligned t :fault va)
      (let ((m (mem 32 w)))
        (set-mem 32 w (logior (logand m (ash #x00FFFFFF (- (* 8 b) 24)))
                              (wrap 32 (ash (reg gpr rt) (* 8 b)))))))))

;;; ---- branches and jumps ([MIPSIV] BEQ BNE BLEZ BGTZ BLTZ BGEZ BLTZAL BGEZAL J JAL JR JALR)
;;; "the instruction in the delay slot is executed" before the target

;; BEQ: "target <- sign_extend(offset || 0^2); condition <- GPR[rs] = GPR[rt];
;; if condition then PC <- PC + target" (PC the delay slot's address)
(defmips beq (:asm "beq" rs rt (b-rel offset)) (:doc "Branch on Equal")
  (when (= (reg gpr rs) (reg gpr rt))
    (branch-to (branch-target offset))))

(defmips bne (:asm "bne" rs rt (b-rel offset)) (:doc "Branch on Not Equal")
  (when (/= (reg gpr rs) (reg gpr rt))
    (branch-to (branch-target offset))))

;; BLEZ: "condition <- GPR[rs] <= 0", BGTZ "> 0", BLTZ "< 0", BGEZ ">= 0",
;; GPR[rs] signed
(defmips blez (:asm "blez" rs (b-rel offset)) (:doc "Branch on Less Than or Equal to Zero")
  (when (<= (sgpr rs) 0)
    (branch-to (branch-target offset))))

(defmips bgtz (:asm "bgtz" rs (b-rel offset)) (:doc "Branch on Greater Than Zero")
  (when (> (sgpr rs) 0)
    (branch-to (branch-target offset))))

(defmips bltz (:asm "bltz" rs (b-rel offset)) (:doc "Branch on Less Than Zero")
  (when (< (sgpr rs) 0)
    (branch-to (branch-target offset))))

(defmips bgez (:asm "bgez" rs (b-rel offset)) (:doc "Branch on Greater Than or Equal to Zero")
  (when (>= (sgpr rs) 0)
    (branch-to (branch-target offset))))

;; BLTZAL: "condition <- GPR[rs] < 0; GPR[31] <- PC + 8; if condition then
;; PC <- PC + target": the link is written whether or not the branch is
;; taken, and the condition reads rs before it ([PSXSPX] "jumps and
;; branches": "if rs is $ra, then the value used for the comparison is $ra's
;; value before linking")
(defmips bltzal (:asm "bltzal" rs (b-rel offset)) (:doc "Branch on Less Than Zero and Link")
  (let ((c (< (sgpr rs) 0)))
    (set-reg gpr 31 (link-value))
    (when c (branch-to (branch-target offset)))))

(defmips bgezal (:asm "bgezal" rs (b-rel offset)) (:doc "Branch on Greater Than or Equal to Zero and Link")
  (let ((c (>= (sgpr rs) 0)))
    (set-reg gpr 31 (link-value))
    (when c (branch-to (branch-target offset)))))

;; J: "PC <- PC(GPRLEN-1)..28 || instr_index || 0^2", PC the delay slot's
;; (PC-REL: the next instruction's address with :rel-npc)
(defmips j (:asm "j" (j-abs target)) (:doc "Jump")
  (branch-to (j-target target)))

;; JAL: as J, and "GPR[31] <- PC + 8"
(defmips jal (:asm "jal" (j-abs target)) (:doc "Jump and Link")
  (set-reg gpr 31 (link-value))
  (branch-to (j-target target)))

;; JR: "temp <- GPR[rs]; PC <- temp" (an address with its low two bits set
;; raises an address error at the fetch, exec.lisp; the Allegrex drops them,
;; model/allegrex.lisp :jr-align)
(defmips jr (:asm "jr" rs) (:doc "Jump Register")
  (branch-to (jump-target (reg gpr rs))))

;; JALR: "temp <- GPR[rs]; GPR[rd] <- PC + 8; PC <- temp": rs is read
;; before rd is written
(defmips jalr (:asm "jalr" rd rs) (:doc "Jump and Link Register")
  (let ((target (jump-target (reg gpr rs))))
    (set-reg gpr rd (link-value))
    (branch-to target)))

;;; ---- exceptions ([MIPSIV] SYSCALL BREAK) --------------------------------------------
;;; "A system call exception occurs, immediately and unconditionally
;;; transferring control to the exception handler"; the code field is the
;;; handler's to read from the instruction word

(defmips syscall (:asm "syscall" code) (:doc "System Call")
  (raise :syscall))

(defmips break (:asm "break" code code2) (:doc "Breakpoint")
  (raise :breakpoint))
