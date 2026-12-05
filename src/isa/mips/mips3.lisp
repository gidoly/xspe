;;;; mips3.lisp - MIPS II, III and IV instructions of the R5900 and the VR4300: 64-bit arithmetic, doubleword memory, likely branches, traps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Written from [MIPSIV] (C. Price, MIPS IV Instruction Set, revision 3.2,
;;;; MIPS Technologies, 1995), quoting its Operation sections, in the core
;;;; vocabulary. The R5900 and the VR4300 have these encodings
;;;; (gen/opcodes.lisp: the R3000A is MIPS I), so each DEFMIPS here makes
;;;; R5900/NAME and VR4300/NAME (movn, movz and pref are MIPS IV: the
;;;; R5900's only); what MIPS III has and the R5900 lacks (ll/sc, lld/scd,
;;;; the double FPU) is the VR4300's (mips4k.lisp, fpu4k.lisp), and so is
;;;; its CACHE (cache4k.lisp). Where PCSX2's interpreter [PCSX2]
;;;; (pcsx2/R5900OpcodeImpl.cpp at commit 2d5faa6) settles a detail the
;;;; manual leaves to the implementation, it is cited; the VR4300's results
;;;; are [AETHER64]'s (src/cpu/interp.c), the same as these.
;;;;
;;;; The R5900 is a 64-bit MIPS III CPU [EECORE] ch. 1: these read and write
;;;; the low 64 bits of its GPRs (gpr); the high 64 bits (gprhi) are the
;;;; multimedia instructions' (mmi.lisp) and are left as they are.
;;;;
;;;; The VR4300 reserves its 64-bit operations (the doubleword arithmetic,
;;;; shifts and memory, LWU) in user and supervisor mode without that
;;;; mode's 64-bit addressing: OP64 wraps them, a reserved instruction
;;;; there. LLE only (';; LLE:'): commercial games run in kernel mode.

(in-package :isa.mips)

;; (op64 body...): a 64-bit operation (DADD, DSLL, LD ...): reserved, an
;; RI exception, in user or supervisor mode without that mode's 64-bit
;; addressing ([AETHER64] interp.c allow_64bit). The VR4300's only: the
;; other models run BODY as it is.
(defmacro op64 (&body body &environment env)
  (let ((body1 (if (cdr body) `(progn ,@body) (car body))))
    (if (eq (env-mips-model env) :vr4300)
        `(build-case (:hle ,body1)
                     ;; LLE: 64-bit operations refused in 32-bit user mode (games run in kernel mode)
                     (t (if (or (= (vr4300-mode (vr-status)) 0) (vr4300-wide-p (vr-status)))
                            ,body1
                            (raise :illegal))))
        body1)))

;;; ---- 64-bit arithmetic ([MIPSIV] DADD DADDU DADDI DADDIU DSUB DSUBU) -----------

;; DADD: "temp <- GPR[rs] + GPR[rt]; if (64_bit_arithmetic_overflow) then
;; SignalException(IntegerOverflow) else GPR[rd] <- temp"
(defmips dadd (:asm "dadd" rd rs rt) (:doc "Doubleword Add")
  (op64
    (if (= (add-overflow 64 (reg gpr rs) (reg gpr rt)) 1)
        (raise :overflow)
        (set-reg gpr rd (wrap 64 (+ (reg gpr rs) (reg gpr rt)))))))

;; DADDU: "GPR[rd] <- GPR[rs] + GPR[rt]" (no overflow exception)
(defmips daddu (:asm "daddu" rd rs rt) (:doc "Doubleword Add Unsigned")
  (op64
    (set-reg gpr rd (wrap 64 (+ (reg gpr rs) (reg gpr rt))))))

;; DADDI: "temp <- GPR[rs] + sign_extend(immediate); if
;; (64_bit_arithmetic_overflow) then SignalException(IntegerOverflow) else
;; GPR[rt] <- temp"
(defmips daddi (:asm "daddi" rt rs (simm imm)) (:doc "Doubleword Add Immediate")
  (op64
    (if (= (add-overflow 64 (reg gpr rs) (sext 16 imm)) 1)
        (raise :overflow)
        (set-reg gpr rt (wrap 64 (+ (reg gpr rs) (sext 16 imm)))))))

;; DADDIU: "GPR[rt] <- GPR[rs] + sign_extend(immediate)"
(defmips daddiu (:asm "daddiu" rt rs (simm imm)) (:doc "Doubleword Add Immediate Unsigned")
  (op64
    (set-reg gpr rt (wrap 64 (+ (reg gpr rs) (sext 16 imm))))))

;; DSUB: "temp <- GPR[rs] - GPR[rt]; if (64_bit_arithmetic_overflow) then
;; SignalException(IntegerOverflow) else GPR[rd] <- temp". The overflow of
;; a - b is that of a + (-b) with a carry in: a + ~b + 1.
(defmips dsub (:asm "dsub" rd rs rt) (:doc "Doubleword Subtract")
  (op64
    (if (= (add-overflow 64 (reg gpr rs) (wrap 64 (lognot (reg gpr rt))) 1) 1)
        (raise :overflow)
        (set-reg gpr rd (wrap 64 (- (reg gpr rs) (reg gpr rt)))))))

;; DSUBU: "GPR[rd] <- GPR[rs] - GPR[rt]"
(defmips dsubu (:asm "dsubu" rd rs rt) (:doc "Doubleword Subtract Unsigned")
  (op64
    (set-reg gpr rd (wrap 64 (- (reg gpr rs) (reg gpr rt))))))

;;; ---- 64-bit shifts ([MIPSIV] DSLL DSRL DSRA DSLL32 DSRL32 DSRA32 DSLLV DSRLV DSRAV)
;;; the 32 forms shift by sa + 32; the variable forms by "GPR[rs]5..0"

;; as the word shifts' (mips1.lisp): the R5900 does not look at the rs field of a shift by an immediate
(defmipsenc dsll "000000 ..... rt:5 rd:5 sa:5 111000" :in (:r5900) :args "d,w,<" :pinfo (:wr-1 :rd-2))
(defmipsenc dsrl "000000 ..... rt:5 rd:5 sa:5 111010" :in (:r5900) :args "d,w,<" :pinfo (:wr-1 :rd-2))
(defmipsenc dsra "000000 ..... rt:5 rd:5 sa:5 111011" :in (:r5900) :args "d,w,<" :pinfo (:wr-1 :rd-2))
(defmipsenc dsll32 "000000 ..... rt:5 rd:5 sa:5 111100" :in (:r5900) :args "d,w,<" :pinfo (:wr-1 :rd-2))
(defmipsenc dsrl32 "000000 ..... rt:5 rd:5 sa:5 111110" :in (:r5900) :args "d,w,<" :pinfo (:wr-1 :rd-2))
(defmipsenc dsra32 "000000 ..... rt:5 rd:5 sa:5 111111" :in (:r5900) :args "d,w,<" :pinfo (:wr-1 :rd-2))

(defmips dsll (:asm "dsll" rd rt sa) (:doc "Doubleword Shift Left Logical")
  (op64
    (set-reg gpr rd (wrap 64 (ash (reg gpr rt) sa)))))

(defmips dsrl (:asm "dsrl" rd rt sa) (:doc "Doubleword Shift Right Logical")
  (op64
    (set-reg gpr rd (wrap 64 (ash (reg gpr rt) (- sa))))))

(defmips dsra (:asm "dsra" rd rt sa) (:doc "Doubleword Shift Right Arithmetic")
  (op64
    (set-reg gpr rd (wrap 64 (ash (sext 64 (reg gpr rt)) (- sa))))))

(defmips dsll32 (:asm "dsll32" rd rt sa) (:doc "Doubleword Shift Left Logical Plus 32")
  (op64
    (set-reg gpr rd (wrap 64 (ash (reg gpr rt) (+ sa 32))))))

(defmips dsrl32 (:asm "dsrl32" rd rt sa) (:doc "Doubleword Shift Right Logical Plus 32")
  (op64
    (set-reg gpr rd (wrap 64 (ash (reg gpr rt) (- (+ sa 32)))))))

(defmips dsra32 (:asm "dsra32" rd rt sa) (:doc "Doubleword Shift Right Arithmetic Plus 32")
  (op64
    (set-reg gpr rd (wrap 64 (ash (sext 64 (reg gpr rt)) (- (+ sa 32)))))))

(defmips dsllv (:asm "dsllv" rd rt rs) (:doc "Doubleword Shift Left Logical Variable")
  (op64
    (set-reg gpr rd (wrap 64 (ash (reg gpr rt) (wrap 6 (reg gpr rs)))))))

(defmips dsrlv (:asm "dsrlv" rd rt rs) (:doc "Doubleword Shift Right Logical Variable")
  (op64
    (set-reg gpr rd (wrap 64 (ash (reg gpr rt) (- (wrap 6 (reg gpr rs))))))))

(defmips dsrav (:asm "dsrav" rd rt rs) (:doc "Doubleword Shift Right Arithmetic Variable")
  (op64
    (set-reg gpr rd (wrap 64 (ash (sext 64 (reg gpr rt)) (- (wrap 6 (reg gpr rs))))))))

;;; ---- conditional moves ([MIPSIV] MOVN MOVZ, MIPS IV) ------------------------------

;; MOVN: "if GPR[rt] /= 0 then GPR[rd] <- GPR[rs]"
(defmips movn (:asm "movn" rd rs rt) (:doc "Move Conditional on Not Zero")
  (when (/= (reg gpr rt) 0)
    (set-reg gpr rd (reg gpr rs))))

;; MOVZ: "if GPR[rt] = 0 then GPR[rd] <- GPR[rs]"
(defmips movz (:asm "movz" rd rs rt) (:doc "Move Conditional on Zero")
  (when (= (reg gpr rt) 0)
    (set-reg gpr rd (reg gpr rs))))

;;; ---- doubleword and unsigned word memory ([MIPSIV] LD SD LWU LDL LDR SDL SDR) ------
;;; In the model's byte order (the R5900 little-endian [EECORE] 1.1, the
;;; VR4300 big-endian), through WITH-VADDR and BYTE-LANE (state.lisp).

;; LD: "if vAddr2..0 /= 0 then SignalException(AddressError) ... GPR[rt] <- memdouble"
(defmips ld (:asm "ld" rt (simm imm) rs) (:doc "Load Doubleword")
  (op64
    (with-vaddr (a (vaddr rs imm) :load 8)
      (set-reg-load gpr rt (mem 64 a)))))

;; SD: "memory[vAddr] <- GPR[rt]"
(defmips sd (:asm "sd" rt (simm imm) rs) (:doc "Store Doubleword")
  (op64
    (with-vaddr (a (vaddr rs imm) :store 8)
      (set-mem 64 a (reg gpr rt)))))

;; LWU: "GPR[rt] <- 0^32 || memword" (zero-extended)
(defmips lwu (:asm "lwu" rt (simm imm) rs) (:doc "Load Word Unsigned")
  (op64
    (with-vaddr (a (vaddr rs imm) :load 4)
      (set-reg-load gpr rt (mem 32 a)))))

;; LDL/LDR: "merge the most (least) significant part of the unaligned
;; doubleword at vAddr into GPR[rt]". With s the byte's lane in the
;; doubleword (BYTE-LANE: vAddr2..0 little-endian, 7 minus it big-endian)
;; and D the aligned doubleword holding vAddr: LDL puts the bytes of D from
;; lane 0 to s into the top s+1 bytes of rt (rt <- D << 8(7-s) | rt's low
;; 8(7-s) bits); LDR puts the lanes s to 7 into the low 8-s bytes (rt <- D
;; >> 8s | rt's top 8s bits). The same tables are PCSX2's LDL_MASK/LDR_MASK
;; and, big-endian, [AETHER64] interp.c exec_ldl/exec_ldr.
(defmips ldl (:asm "ldl" rt (simm imm) rs) (:doc "Load Doubleword Left")
  (op64
    (let* ((va (vaddr rs imm)) (k (* 8 (- 7 (byte-lane 3 va)))))
      (with-vaddr (a (- va (wrap 3 va)) :load 8 :aligned t :fault va)
        (let ((d (mem 64 a)))
          (set-reg-load gpr rt (logior (wrap 64 (ash d k)) (logand (reg gpr rt) (ones k)))))))))

(defmips ldr (:asm "ldr" rt (simm imm) rs) (:doc "Load Doubleword Right")
  (op64
    (let* ((va (vaddr rs imm)) (k (* 8 (byte-lane 3 va))))
      (with-vaddr (a (- va (wrap 3 va)) :load 8 :aligned t :fault va)
        (let ((d (mem 64 a)))
          (set-reg-load gpr rt (logior (ash d (- k)) (logand (reg gpr rt) (wrap 64 (lognot (ones (- 64 k))))))))))))

;; SDL/SDR: the mirror images: SDL stores rt's top s+1 bytes at lanes 0..s
;; of D, SDR rt's low 8-s bytes at lanes s..7
(defmips sdl (:asm "sdl" rt (simm imm) rs) (:doc "Store Doubleword Left")
  (op64
    (let* ((va (vaddr rs imm)) (k (* 8 (byte-lane 3 va))))
      (with-vaddr (b (- va (wrap 3 va)) :store 8 :aligned t :fault va)
        (let ((d (mem 64 b)))
          (set-mem 64 b (logior (ash (reg gpr rt) (- (- 56 k))) (logand d (wrap 64 (lognot (ones (+ k 8))))))))))))

(defmips sdr (:asm "sdr" rt (simm imm) rs) (:doc "Store Doubleword Right")
  (op64
    (let* ((va (vaddr rs imm)) (k (* 8 (byte-lane 3 va))))
      (with-vaddr (b (- va (wrap 3 va)) :store 8 :aligned t :fault va)
        (let ((d (mem 64 b)))
          (set-mem 64 b (logior (wrap 64 (ash (reg gpr rt) k)) (logand d (ones k)))))))))

;;; ---- branch likely ([MIPSIV] BEQL BNEL BLEZL BGTZL BLTZL BGEZL BLTZALL BGEZALL) ---
;;; "if condition then PC <- PC + target else NullifyCurrentInstruction()":
;;; the delay slot runs only when the branch is taken (NULLIFY)

(defmips beql (:asm "beql" rs rt (b-rel offset)) (:doc "Branch on Equal Likely")
  (if (= (reg gpr rs) (reg gpr rt))
      (branch-to (branch-target offset))
      (nullify)))

(defmips bnel (:asm "bnel" rs rt (b-rel offset)) (:doc "Branch on Not Equal Likely")
  (if (/= (reg gpr rs) (reg gpr rt))
      (branch-to (branch-target offset))
      (nullify)))

(defmips blezl (:asm "blezl" rs (b-rel offset)) (:doc "Branch on Less Than or Equal to Zero Likely")
  (if (<= (sgpr rs) 0)
      (branch-to (branch-target offset))
      (nullify)))

(defmips bgtzl (:asm "bgtzl" rs (b-rel offset)) (:doc "Branch on Greater Than Zero Likely")
  (if (> (sgpr rs) 0)
      (branch-to (branch-target offset))
      (nullify)))

(defmips bltzl (:asm "bltzl" rs (b-rel offset)) (:doc "Branch on Less Than Zero Likely")
  (if (< (sgpr rs) 0)
      (branch-to (branch-target offset))
      (nullify)))

(defmips bgezl (:asm "bgezl" rs (b-rel offset)) (:doc "Branch on Greater Than or Equal to Zero Likely")
  (if (>= (sgpr rs) 0)
      (branch-to (branch-target offset))
      (nullify)))

;; BLTZALL, BGEZALL: "GPR[31] <- PC + 8" whether or not the branch is taken;
;; the condition reads rs before the link writes r31
(defmips bltzall (:asm "bltzall" rs (b-rel offset)) (:doc "Branch on Less Than Zero and Link Likely")
  (let ((c (< (sgpr rs) 0)))
    (set-reg gpr 31 (link-value))
    (if c (branch-to (branch-target offset)) (nullify))))

(defmips bgezall (:asm "bgezall" rs (b-rel offset)) (:doc "Branch on Greater Than or Equal to Zero and Link Likely")
  (let ((c (>= (sgpr rs) 0)))
    (set-reg gpr 31 (link-value))
    (if c (branch-to (branch-target offset)) (nullify))))

;;; ---- traps ([MIPSIV] TEQ TGE TGEU TLT TLTU TNE and the immediate forms, MIPS II) ---
;;; "if GPR[rs] >= GPR[rt] then SignalException(Trap)": whole registers,
;;; signed or unsigned; an immediate is sign-extended (also for the
;;; unsigned compares: "the 16-bit immediate is sign-extended ... and
;;; compared as unsigned"). The code field is for the handler only.

(defmips teq (:asm "teq" rs rt code2) (:doc "Trap if Equal")
  (when (= (reg gpr rs) (reg gpr rt)) (raise :trap)))
(defmips tne (:asm "tne" rs rt code2) (:doc "Trap if Not Equal")
  (when (/= (reg gpr rs) (reg gpr rt)) (raise :trap)))
(defmips tge (:asm "tge" rs rt code2) (:doc "Trap if Greater or Equal")
  (when (>= (sgpr rs) (sgpr rt)) (raise :trap)))
(defmips tgeu (:asm "tgeu" rs rt code2) (:doc "Trap if Greater or Equal Unsigned")
  (when (>= (xgpr rs) (xgpr rt)) (raise :trap)))
(defmips tlt (:asm "tlt" rs rt code2) (:doc "Trap if Less Than")
  (when (< (sgpr rs) (sgpr rt)) (raise :trap)))
(defmips tltu (:asm "tltu" rs rt code2) (:doc "Trap if Less Than Unsigned")
  (when (< (xgpr rs) (xgpr rt)) (raise :trap)))

(defmips teqi (:asm "teqi" rs (simm imm)) (:doc "Trap if Equal Immediate")
  (when (= (sgpr rs) (sext 16 imm)) (raise :trap)))
(defmips tnei (:asm "tnei" rs (simm imm)) (:doc "Trap if Not Equal Immediate")
  (when (/= (sgpr rs) (sext 16 imm)) (raise :trap)))
(defmips tgei (:asm "tgei" rs (simm imm)) (:doc "Trap if Greater or Equal Immediate")
  (when (>= (sgpr rs) (sext 16 imm)) (raise :trap)))
(defmips tgeiu (:asm "tgeiu" rs (simm imm)) (:doc "Trap if Greater or Equal Immediate Unsigned")
  (when (>= (xgpr rs) (wrap 64 (sext 16 imm))) (raise :trap)))
(defmips tlti (:asm "tlti" rs (simm imm)) (:doc "Trap if Less Than Immediate")
  (when (< (sgpr rs) (sext 16 imm)) (raise :trap)))
(defmips tltiu (:asm "tltiu" rs (simm imm)) (:doc "Trap if Less Than Immediate Unsigned")
  (when (< (xgpr rs) (wrap 64 (sext 16 imm))) (raise :trap)))

;;; ---- no effect on the architected state --------------------------------------------

;; SYNC (stype 0, also written sync.l) and SYNC.P: "order loads and stores"
;; / wait for the pipeline [EECORE] SYNC.stype. The interpreter completes
;; every access in program order, so both are no-ops (as PCSX2's SYNC()).
(defmips sync (:asm "sync") (:doc "Synchronize Shared Memory (sync.l)")
  nil)
(defmips sync.p (:asm "sync.p") (:doc "Synchronize the Pipeline")
  nil)

;; PREF: "a hint ... does not change the architecturally visible state"
;; [MIPSIV] PREF.
(defmips pref (:asm "pref" op (simm imm) rs) (:doc "Prefetch")
  nil)

;; CACHE: operations on the instruction and data caches and the BTAC
;; [EECORE] CACHE (op: IXIN, DHWBIN ...). No cache is modelled: a no-op on
;; the state. Code that relies on a cache line's contents (a write-back
;; cache read through an uncached alias before the writeback) is the
;; machine's to model.
(defmips cache (:only :r5900) (:asm "cache" op (simm imm) rs) (:doc "Cache Operation")
  nil)
