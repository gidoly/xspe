;;;; emitrv64.lisp - writing a block's RV64 code: the host layer of the recompiler on RISC-V 64 (RV64G / LP64D).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every instruction choice (moves, immediates, ALU, shifts, slot/memory loads & stores,
;;;; branches, jumps, calls, returns, atomics, barriers) and frame layout (prologue/epilogue,
;;;; selective callee-saved registers, leaf frame omission, thunks) is derived from DEFABI
;;;; (src/core/abi.lisp), DEFABI-RELOCS (src/isa/rv64/rv64i.lisp), and src/isa/rv64 DEFINSNs
;;;; via emitsolv.lisp and emitcore.lisp.

(in-package :rec)

;;; ---- encoder, DEFABI registers/frame, and DEFABI-RELOCS/DEFINSN packing ----------------------------

(define-rec-word-encoder isa.rv64::rv64 rv64-enc-insn rv64w rec-rv64
  :nop-word (rv64w addi :rd 0 :rs1 0 :imm12 0))

(define-rec-abi-layout :rv64 rv64-abi rv64-frame rv64-call-frame rv64-abi-val rec-rv64-chain-entry-off
  :extra-slots 1 :call-args 5 :chain-fixed-words 3)

(defconstant +rv64-zr+   (rv64-abi-val :reserved :zero) "zero register (DEFABI :reserved :zero)")
(defconstant +rv64-ra+   (rv64-abi-val :reg :link) "link register (DEFABI :link)")
(defconstant +rv64-sp+   (rv64-abi-val :reg :sp) "stack pointer (DEFABI :sp)")
(defconstant +rv64-tp+   (rv64-abi-val :reserved :tls) "thread pointer (DEFABI :reserved :tls)")
(defconstant +rv64-ip0+  (rv64-abi-val :own 0) "emitter scratch 0 (host-layer :rv64 :own)")
(defconstant +rv64-ip1+  (rv64-abi-val :own 1) "emitter scratch 1 (host-layer :rv64 :own)")
(defconstant +rv64-a0+   (rv64-abi-val :arg 0) "first integer argument register (DEFABI :args)")
(defconstant +rv64-a1+   (rv64-abi-val :arg 1) "second integer argument register (DEFABI :args)")
(defconstant +rv64-a2+   (rv64-abi-val :arg 2) "third integer argument register (DEFABI :args)")
(defconstant +rv64-ret0+ (rv64-abi-val :result 0) "integer return register (DEFABI :results)")
(defconstant +rv64-t2+   (rv64-abi-val :temp 0) "volatile scratch 0 (chain record / dense-table temp, DEFABI)")
(defconstant +rv64-t3+   (rv64-abi-val :temp 1) "volatile scratch 1 (link cell, DEFABI)")
(defconstant +rv64-t4+   (rv64-abi-val :temp 2) "volatile scratch 2 (guest PC / probe key, DEFABI)")
(defconstant +rv64-t5+   (rv64-abi-val :temp 3) "volatile scratch 3 (table base / guard acc, DEFABI)")
(defconstant +rv64-t6+   (rv64-abi-val :temp 4) "volatile scratch 4 (index / guard tmp, DEFABI)")
(defconstant +rv64-frame-size+     (rv64-abi-val :frame :size))
(defconstant +rv64-lr-off+         (rv64-abi-val :frame :lr-off))
(defconstant +rv64-chain-slot+     (rv64-abi-val :frame :extra-base))
(defconstant +rv64-arg-frame-size+ (rv64-abi-val :cframe :size))
(defconstant +rv64-arg-save-base+  (rv64-abi-val :cframe :save-base))

(defmacro rv64-s-word (insn val-key val-reg rs1 imm)
  "encode an S-type store word deriving the split immediate widths directly from DEFINSN fields"
  (let* ((i (rv64-enc-insn insn))
         (fhi (find "IMM12HI" (insn-fields i) :key (lambda (f) (symbol-name (first f))) :test #'string=))
         (flo (find "IMM12LO" (insn-fields i) :key (lambda (f) (symbol-name (first f))) :test #'string=))
         (vi (gensym "IMM")))
    `(let ((,vi ,imm))
       (declare (type u64 ,vi))
       (rv64w ,insn ,val-key ,val-reg :rs1 ,rs1
              :imm12hi (ldb (byte ,(third fhi) ,(third flo)) ,vi)
              :imm12lo (ldb (byte ,(third flo) 0) ,vi)))))

(defmacro rv64-store (insn rs2 rs1 imm)
  "encode an integer S-type store (sb/sh/sw/sd) with signed 12-bit offset IMM"
  `(rv64-s-word ,insn :rs2 ,rs2 ,rs1 ,imm))

(defmacro rv64-fstore (insn fs2 rs1 imm)
  "encode an FP S-type store (fsw/fsd) with signed 12-bit offset IMM"
  `(rv64-s-word ,insn :fs2 ,fs2 ,rs1 ,imm))

(defmacro define-rv64-reloc-packers ()
  `(progn
     (defun rv64-jimm (d)
       "pack signed byte offset D into JAL's jimm20 field derived from DEFABI-RELOCS :jal"
       (declare (type u64 d))
       ,(core:reloc-pack-field-expr (rv64-abi) :jal 'jimm20 'd))

     (defmacro rv64-branch (insn rs1 rs2 d)
       "encode a B-type branch with signed byte offset D derived from DEFABI-RELOCS :branch"
       (let ((vd (gensym "D")))
         `(let ((,vd ,d))
            (declare (type u64 ,vd))
            ,(core:reloc-pack-word-form (rv64-abi) :branch 'isa.rv64::rv64
                                        `(rv64w ,insn :rs1 ,rs1 :rs2 ,rs2) vd))))))
(define-rv64-reloc-packers)

(defun rec-rv64-jal (rd d)
  "emit JAL RD, D (signed byte offset)"
  (declare (type u8 rd) (type u64 d))
  (rec-rv64 (rv64w jal :rd rd :jimm20 (rv64-jimm d)))
  nil)

;;; ---- DEFINSN-derived scalar ALU, moves, immediates, memory and control (emitsolv.lisp) -------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rv64-solv (key)
    (solv-expand-template key
      :emit-fn 'rec-rv64 :word-macro 'rv64w
      :ip0 '+rv64-ip0+ :ip1 '+rv64-ip1+ :ip2 '+rv64-ip1+
      :mov-fn 'rec-mov :imm-fn 'rec-mov-imm :imm32-fn 'rec-rv64-imm32
      :add-fn 'rec-rv64-add :sub-fn 'rec-rv64-sub :and-fn 'rec-rv64-and
      :or-fn 'rec-rv64-or :shli-fn 'rec-rv64-slli :mem-fn 'rec-rv64-base-mem
      :add-sp-fn 'rec-rv64-add-sp :narrow-fn 'rv64-narrow)))

(defmacro define-rv64-derived-primitives ()
  `(progn
     (defun rec-mov (dst src)
       "host register DST = SRC (derived from DEFINSN)"
       (declare (type u8 dst src))
       (unless (= dst src) ,(rv64-solv :mov))
       nil)

     (defun rec-rv64-add (dst a b) (declare (type u8 dst a b)) ,(rv64-solv :add) nil)
     (defun rec-rv64-sub (dst a b) (declare (type u8 dst a b)) ,(rv64-solv :sub) nil)
     (defun rec-rv64-and (dst a b) (declare (type u8 dst a b)) ,(rv64-solv :and) nil)
     (defun rec-rv64-or  (dst a b) (declare (type u8 dst a b)) ,(rv64-solv :or)  nil)
     (defun rec-rv64-xor (dst a b) (declare (type u8 dst a b)) ,(rv64-solv :xor) nil)
     (defun rec-rv64-mul (dst a b) (declare (type u8 dst a b)) ,(rv64-solv :mul) nil)

     (defun rec-rv64-slli (dst src n)
       (declare (type u8 dst src n))
       (if (= n 0) (rec-mov dst src) ,(rv64-solv :shli))
       nil)

     (defun rec-rv64-srli (dst src n)
       (declare (type u8 dst src n))
       (if (= n 0) (rec-mov dst src) ,(rv64-solv :shri))
       nil)

     (defun rec-rv64-srai (dst src n)
       (declare (type u8 dst src n))
       (if (= n 0) (rec-mov dst src) ,(rv64-solv :srai))
       nil)

     (defun rec-rv64-imm32 (r v)
       "materialize sign-extended 32-bit value V into register R in 1 or 2 instructions (derived from DEFINSN)"
       (declare (type u8 r) (type u64 v))
       ,(rv64-solv :imm32)
       nil)

     (defun rec-mov-imm (r v)
       "materialize any 64-bit value V into register R without clobbering any other register (derived from DEFINSN)"
       (declare (type u8 r) (type u64 v))
       ,(rv64-solv :imm)
       nil)

     (defun rec-rv64-imm64-fixed (r v)
       "materialize any 64-bit value V into register R in exactly 8 words (32 bytes) for live cell repatch"
       (declare (type u8 r) (type u64 v))
       ,(rv64-solv :imm64-fixed)
       nil)

     (defun rec-rv64-add-sp (delta)
       "adjust stack pointer by signed byte DELTA (derived from DEFINSN)"
       (declare (type (signed-byte 32) delta))
       (unless (= delta 0) ,(rv64-solv :add-sp))
       nil)

     (defun rec-rv64-base-mem (size load r base off)
       "load (LOAD 1, zero-extended) or store SIZE bytes (1/2/4/8) of register R at [BASE + OFF] (derived from DEFINSN)"
       (declare (type u8 size load r base) (type u32 off))
       (if (= load 1) ,(rv64-solv :load-mem) ,(rv64-solv :store-mem))
       nil)

     (defun rec-rv64-jump-raw (d)
       (declare (type u64 d))
       (let ((mark 0)) (declare (type u32 mark)) ,(rv64-solv :jump) mark))

     (defun rec-rv64-jump-reg (r) (declare (type u8 r)) ,(rv64-solv :jump-reg) nil)
     (defun rec-rv64-ret () ,(rv64-solv :ret) nil)
     (defun rec-rv64-call-reg (r) (declare (type u8 r)) ,(rv64-solv :call-reg) nil)

     (defun rec-rv64-call-aot (addr kind)
       "emit PC-relative AUIPC + JALR call to ADDR noted as KIND (derived from DEFINSN)"
       (declare (type u64 addr) (type u8 kind))
       ,(rv64-solv :call-aot)
       nil)

     (defun rec-rv64-aot-addr (r sym)
       "register R = address of SYM via PC-relative AUIPC + ADDI noted kind 4 (derived from DEFINSN)"
       (declare (type u8 r) (type u32 sym))
       ,(rv64-solv :addr-aot)
       nil)

     (defun rec-aot-emit-jump (pc kind)
       "emit a +/-2 GiB PC-relative jump to PC noted as KIND (derived from DEFINSN)"
       (declare (type u64 pc) (type u8 kind))
       ,(rv64-solv :jump-aot)
       nil)

     (defun rec-rv64-branch-eq (a b)
       (declare (type u8 a b))
       (let ((mark 0)) (declare (type u32 mark)) ,(rv64-solv :branch-eq) mark))

     (defun rec-rv64-branch-ne (a b)
       (declare (type u8 a b))
       (let ((mark 0)) (declare (type u32 mark)) ,(rv64-solv :branch-ne) mark))

     (defun rec-rv64-branch-geu (a b)
       (declare (type u8 a b))
       (let ((mark 0)) (declare (type u32 mark)) ,(rv64-solv :branch-geu) mark))

     (defun rec-rv64-branch-ltu (a b)
       (declare (type u8 a b))
       (let ((mark 0)) (declare (type u32 mark)) ,(rv64-solv :branch-ltu) mark))

     (defun rec-aot-emit-branch-z-skip (r nz)
       "emit a skip branch when R /= 0 (NZ = 1) or R = 0 (NZ = 0) -> patch pos (derived from DEFINSN)"
       (declare (type u8 r nz))
       (let ((mark 0)) (declare (type u32 mark)) ,(rv64-solv :branch-z) mark))

     (defun rec-aot-jump-len () ,(or (isa-solved :jump-len) 8))))
(define-rv64-derived-primitives)

(defun rec-aot-emit-tls-ie (sym)
  "the address of an object file's thread-local SYM: tp + the word of the GOT that the AUIPC (kind 15) and the LD reach"
  (declare (type u32 sym))
  (rec-rv64 (rv64w auipc :rd +rv64-ip0+ :imm20 0))
  (rec-aot-note sym 15)
  (rec-rv64 (rv64w ld :rd +rv64-ip0+ :rs1 +rv64-ip0+ :imm12 0))
  (rec-rv64 (rv64w add :rd +rv64-ip0+ :rs1 +rv64-ip0+ :rs2 +rv64-tp+))
  (rec-store-gpr 0 +rv64-ip0+)
  1)

;;; ---- state, guest memory, and intra-block branch patching ------------------------------------------

(defun rec-rv64-ctx (size load r off)
  "load or store SIZE bytes (1/2/4/8) of register R at [context + OFF]"
  (declare (type u8 size load r) (type u32 off))
  (rec-rv64-base-mem size load r (rec-reg :context) off))

(define-rec-shift-bitops rv64-narrow rv64-insert
  :word-bits 64 :ip1 +rv64-ip1+ :mov-fn rec-mov
  :and-fn rec-rv64-and :or-fn rec-rv64-or :shli-fn rec-rv64-slli :shri-fn rec-rv64-srli)

(define-rec-state rec-rv64-ctx rv64-narrow rv64-insert +rv64-ip0+ +rv64-ip1+)

(defun rec-rv64-mem (load width r addr)
  "load (LOAD 1, zero-extended) or store WIDTH bits (8/16/32/64) of R at [membase + ADDR]"
  (declare (type u8 load width r addr))
  (rec-rv64-add +rv64-ip0+ (rec-reg :membase) addr)
  (rec-rv64-base-mem (rec-slot-bytes width) load r +rv64-ip0+ 0)
  nil)

(define-rec-simple-wide-space rec-rv64-space rec-rv64-mem :narrow-fn rv64-narrow :ip1 +rv64-ip1+)

(defun rec-emit-jmp (target)
  "unconditional jump to TARGET offset in *rec-code*"
  (declare (type u32 target))
  (rec-rv64-jump-raw (wrap 64 (- target *rec-pos*)))
  nil)

(define-rec-reloc-patcher :rv64 isa.rv64::rv64)

(defmacro rv64-skip () '(rec-rv64-jump-raw 0))

;;; ---- DEFABI-derived frame, chaining, and table probe -----------------------------------------------

(define-rec-fixed-frame-aot +rv64-ip1+ :custom-choose-saved t)

(define-rec-derived-frame :rv64
  :extra-slots 1 :a0 +rv64-a0+ :a1 +rv64-a1+ :a2 +rv64-a2+
  :sp +rv64-sp+ :lr +rv64-ra+ :mem-fn rec-rv64-base-mem :add-sp-fn rec-rv64-add-sp
  :chain-epilogue (progn
                    (rec-rv64-base-mem 8 1 +rv64-ip0+ +rv64-sp+ +rv64-chain-slot+)
                    (rec-rv64-base-mem 4 1 +rv64-ip1+ +rv64-ip0+ 0)
                    (rec-rv64 (rv64w addw :rd +rv64-ret0+ :rs1 +rv64-ret0+ :rs2 +rv64-ip1+)))
  :ret-insn (rec-rv64-ret))

(define-rec-cell-repatch 32 +rv64-t3+ rec-rv64-imm64-fixed)

(defun rec-rv64-record-add (base off v sub)
  "add V (or subtract when SUB is 1) to the u32 chain record field at [BASE + OFF] (clobbers ip0/ip1)"
  (declare (type u8 base sub) (type u32 off v))
  (rec-rv64-base-mem 4 1 +rv64-ip0+ base off)
  (let ((d (if (= sub 1) (wrap 64 (- (wrap 64 v))) (wrap 64 v))))
    (declare (type u64 d))
    (if (and (>= (sext 64 d) -2048) (<= (sext 64 d) 2047))
        (rec-rv64 (rv64w addiw :rd +rv64-ip0+ :rs1 +rv64-ip0+ :imm12 (ldb (byte 12 0) d)))
        (progn (rec-mov-imm +rv64-ip1+ d)
               (rec-rv64 (rv64w addw :rd +rv64-ip0+ :rs1 +rv64-ip0+ :rs2 +rv64-ip1+)))))
  (rec-rv64-base-mem 4 0 +rv64-ip0+ base off)
  nil)

(defmacro rv64-link-epoch-page (off)
  `(progn
     (rec-rv64-base-mem 1 1 +rv64-t6+ +rv64-t3+ ,off)
     (rec-rv64-slli +rv64-t6+ +rv64-t6+ 3)
     (rec-rv64-add +rv64-t6+ +rv64-t5+ +rv64-t6+)
     (rec-rv64-base-mem 8 1 +rv64-t6+ +rv64-t6+ 0)
     (rec-rv64-branch-ltu +rv64-ip1+ +rv64-t6+)))

(define-rec-probe-stub
  :ctx rec-rv64-ctx :key +rv64-t4+ :tbl +rv64-t5+
  :shr-key (rec-rv64-srli +rv64-a1+ +rv64-t4+ shift)
  :mul (rec-rv64-mul +rv64-a1+ +rv64-a1+ +rv64-t5+)
  :shr-slot (rec-rv64-srli +rv64-a1+ +rv64-a1+ (- 64 bits))
  :add1-key (rec-rv64 (rv64w addi :rd +rv64-t4+ :rs1 +rv64-t4+ :imm12 1))
  :load-tag-acq (progn
                  (rec-rv64-slli +rv64-t6+ +rv64-a1+ 3)
                  (rec-rv64-add +rv64-t6+ +rv64-t5+ +rv64-t6+)
                  (rec-rv64-base-mem 8 1 +rv64-ip1+ +rv64-t6+ 0)
                  (rec-rv64 (rv64w fence :fm 0 :pred #b0010 :succ #b0011 :rs1 0 :rd 0)))
  :beq-tag (rec-rv64-branch-eq +rv64-ip1+ +rv64-t4+)
  :bez-tag (rec-aot-emit-branch-z-skip +rv64-ip1+ 0)
  :next-slot (progn
               (rec-rv64 (rv64w addi :rd +rv64-a1+ :rs1 +rv64-a1+ :imm12 1))
               (rec-mov-imm +rv64-t6+ (- (ash 1 bits) 1))
               (rec-rv64-and +rv64-a1+ +rv64-a1+ +rv64-t6+))
  :jmp (rec-emit-jmp loop)
  :load-u8 (progn (rec-rv64-add +rv64-t6+ +rv64-t5+ +rv64-a1+)
                  (rec-rv64-base-mem 1 1 +rv64-ip1+ +rv64-t6+ 0))
  :bnz-u8 (rec-aot-emit-branch-z-skip +rv64-ip1+ 1)
  :sub1-u32 (rec-rv64 (rv64w addiw :rd +rv64-ip1+ :rs1 +rv64-ip1+ :imm12 (ldb (byte 12 0) -1)))
  :load-left (rec-rv64-base-mem 4 1 +rv64-t5+ +rv64-t2+ 4)
  :bgeu-u32 (progn (rv64-narrow +rv64-ip1+ +rv64-ip1+ 32)
                   (rec-rv64-branch-geu +rv64-ip1+ +rv64-t5+))
  :load-entry (progn (rec-rv64-slli +rv64-t6+ +rv64-a1+ 2)
                     (rec-rv64-add +rv64-t6+ +rv64-t5+ +rv64-t6+)
                     (rec-rv64-base-mem 4 1 +rv64-ip0+ +rv64-t6+ 0))
  :add-base (rec-rv64-add +rv64-ip0+ +rv64-t5+ +rv64-ip0+)
  :inc-probed (progn
                (rec-rv64-base-mem 4 1 +rv64-t5+ +rv64-t2+ 36)
                (rec-rv64 (rv64w addiw :rd +rv64-t5+ :rs1 +rv64-t5+ :imm12 1))
                (rec-rv64-base-mem 4 0 +rv64-t5+ +rv64-t2+ 36))
  :zero-ret (rec-mov +rv64-ip0+ +rv64-zr+)
  :ret-insn (rec-rv64-ret))

(define-rec-link-helpers :write-from-at t)

(define-rec-link-probe
  :ctx rec-rv64-ctx :base-mem rec-rv64-base-mem :key +rv64-t4+ :ip0 +rv64-ip0+
  :or-key (rec-rv64-or +rv64-t4+ +rv64-t4+ +rv64-ip0+)
  :call-stub (rec-rv64-call-reg +rv64-ip0+)
  :bnz-hit (rec-rv64 (rv64-branch bne +rv64-ip0+ +rv64-zr+ (wrap 64 (- hit *rec-pos*)))))

(defmacro rv64-ras-bz (r) `(rec-aot-emit-branch-z-skip ,r 0))
(defmacro rv64-ras-addi (d s i) `(rec-rv64 (rv64w addi :rd ,d :rs1 ,s :imm12 ,i)))
(defmacro rv64-ras-andi (d s m) `(rec-rv64 (rv64w andi :rd ,d :rs1 ,s :imm12 ,m)))
(defmacro rv64-ras-z64 (b o) `(rec-rv64-base-mem 8 0 +rv64-zr+ ,b ,o))

(defun rec-emit-link (n cost)
  "RV64 linked block exit (2-way inline cache, direct post-prologue chain jump, optional table probe)"
  (declare (type u32 n cost))
  (emit-rec-two-way-link
    :begin (progn
             (rec-rv64-base-mem 8 1 +rv64-t2+ +rv64-sp+ +rv64-chain-slot+)
             (rec-rv64-record-add +rv64-t2+ 0 n 0)
             (rec-rv64-record-add +rv64-t2+ 4 cost 1)
             (rec-rv64-record-add +rv64-t2+ 16 *rec-native-before* 0))
    :zero-ret (rec-mov +rv64-a0+ +rv64-zr+)
    :load-cell (rec-rv64-imm64-fixed +rv64-t3+ (host-code-link-at *rec-cell-now*))
    :guard-byte (progn (rec-rv64-ctx 1 1 +rv64-ip0+ *rec-chain-guard*)
                       (rec-aot-emit-branch-z-skip +rv64-ip0+ 1))
    :step-inst (progn
                 (rec-rv64-base-mem 4 1 +rv64-ip0+ +rv64-t2+ 40)
                 (rec-rv64-slli +rv64-ip0+ +rv64-ip0+ (rec-inst-cells-shift))
                 (rec-rv64-add +rv64-t3+ +rv64-t3+ +rv64-ip0+))
    :load-pc (progn
               (rec-rv64-ctx (if (= *rec-pc-bytes* 8) 8 4) 1 +rv64-t4+ (rec-pc-off))
               (when (>= *rec-link-ctx-off* 0)
                 (rec-rv64-ctx 8 1 +rv64-ip0+ *rec-link-ctx-off*)
                 (rec-rv64-xor +rv64-t4+ +rv64-t4+ +rv64-ip0+)))
    :load-entry-zero (progn (rec-rv64-base-mem 8 1 +rv64-ip0+ +rv64-t3+ 0)
                            (rec-aot-emit-branch-z-skip +rv64-ip0+ 0))
    :test-key (progn (rec-rv64-base-mem 8 1 +rv64-ip1+ +rv64-t3+ 8)
                     (rec-rv64-branch-ne +rv64-ip1+ +rv64-t4+))
    :epoch-prep (progn (rec-rv64-base-mem 8 1 +rv64-ip1+ +rv64-t3+ 24)
                       (rec-rv64-base-mem 8 1 +rv64-t5+ +rv64-t2+ 48))
    :epoch-page rv64-link-epoch-page
    :test-short (progn (rec-rv64-base-mem 4 1 +rv64-ip1+ +rv64-t3+ 16)
                       (rec-rv64-base-mem 4 1 +rv64-t5+ +rv64-t2+ 4)
                       (rec-rv64-branch-ltu +rv64-t5+ +rv64-ip1+))
    :emit-hit (progn
                (rec-rv64 (rv64w addi :rd +rv64-ip0+ :rs1 +rv64-ip0+ :imm12 (rec-rv64-chain-entry-off)))
                (rec-rv64-jump-reg +rv64-ip0+))
    :advance-way1 (rec-rv64 (rv64w addi :rd +rv64-t3+ :rs1 +rv64-t3+ :imm12 32))
    :store-missed (rec-rv64-base-mem 8 0 +rv64-t3+ +rv64-t2+ 8)
    :probe (rec-emit-link-probe hit)
    :ras (:chain +rv64-t2+ :cell +rv64-t3+ :pc +rv64-t4+ :entry +rv64-ip0+ :tmp +rv64-ip1+
          :mem rec-rv64-base-mem :bz rv64-ras-bz :bne rec-rv64-branch-ne
          :add-imm rv64-ras-addi :and-imm rv64-ras-andi :add rec-rv64-add
          :shl rec-rv64-slli :shr rec-rv64-srli :zero64 rv64-ras-z64))
  nil)

;;; ---- scalar host protocol, exits, traps, seeds and calls --------------------------------------------

(define-rec-no-fp-mode)

(define-rec-scalar-host)
(define-rec-block-exit +rv64-ret0+ rv64-skip)

(define-rec-scalar-ops
  :ctx rec-rv64-ctx :ip0 +rv64-ip0+ :ip1 +rv64-ip1+
  :and32 (rec-rv64-and +rv64-ip1+ +rv64-ip1+ +rv64-ip0+)
  :or32  (rec-rv64-or  +rv64-ip1+ +rv64-ip1+ +rv64-ip0+)
  :seed-zero (progn (rec-rv64-and +rv64-ip1+ +rv64-ip1+ +rv64-ip0+)
                    (rec-aot-emit-branch-z-skip +rv64-ip1+ 1))
  :seed-nonzero (progn (rec-rv64-and +rv64-ip1+ +rv64-ip1+ +rv64-ip0+)
                       (when (/= expect mask) (rec-mov-imm +rv64-ip0+ expect))
                       (rec-rv64-branch-ne +rv64-ip1+ +rv64-ip0+)))

(defun rec-trap-check (r)
  "branch to fallback when low 32 bits of R /= 0 -> patch pos"
  (declare (type u8 r))
  (rec-rv64 (rv64w addiw :rd +rv64-ip0+ :rs1 r :imm12 0))
  (rec-aot-emit-branch-z-skip +rv64-ip0+ 1))

(defun rec-cond-skip (r)
  "branch past instruction body when low 32 bits of R = 0 -> patch pos"
  (declare (type u8 r))
  (rec-rv64 (rv64w addiw :rd +rv64-ip0+ :rs1 r :imm12 0))
  (rec-aot-emit-branch-z-skip +rv64-ip0+ 0))

(define-rec-entry-call :a0 +rv64-a0+ :target +rv64-ip0+ :base-mem rec-rv64-base-mem
  :aot (rec-rv64-call-aot addr kind)
  :call-reg (rec-rv64-call-reg +rv64-ip0+))

(defun rec-rv64-step-continues ()
  "branch past early exit if C bool return in a0 (low byte) is 0 -> patch pos"
  (rec-rv64 (rv64w andi :rd +rv64-ip0+ :rs1 +rv64-ret0+ :imm12 #xFF))
  (rec-aot-emit-branch-z-skip +rv64-ip0+ 0))

(defun rec-mov-u32 (dst src)
  "zero-extend low 32 bits of SRC into DST"
  (declare (type u8 dst src))
  (rv64-narrow dst src 32)
  nil)

(defun rec-emit-mask-u32 (dst src mask)
  "DST = (u32)SRC & MASK (zero-extended to 64 bits)"
  (declare (type u8 dst src) (type u32 mask))
  (cond ((= mask #xFFFFFFFF) (rec-mov-u32 dst src))
        ((<= mask #x7FF) (rec-rv64 (rv64w andi :rd dst :rs1 src :imm12 mask)))
        (t (rec-mov-imm +rv64-ip0+ mask)
           (rec-rv64-and dst src +rv64-ip0+)))
  nil)

(defun rec-emit-cmp-u32-branch (r limit mode)
  "compare 32-bit R against unsigned LIMIT and branch: MODE 0: <, 1: >=, 2: > -> patch pos"
  (declare (type u8 r mode) (type u32 limit))
  (rec-mov-imm +rv64-ip0+ limit)
  (case mode
    (0 (rec-rv64-branch-ltu r +rv64-ip0+))
    (1 (rec-rv64-branch-geu r +rv64-ip0+))
    (t (rec-rv64-branch-ltu +rv64-ip0+ r))))

(defun rec-emit-test-u32-nz (r mask)
  "branch out when ((u32)(R & MASK)) != 0 -> patch pos"
  (declare (type u8 r) (type u32 mask))
  (rec-emit-mask-u32 +rv64-ip0+ r mask)
  (rec-aot-emit-branch-z-skip +rv64-ip0+ 1))

(defun rec-emit-stack-add (r imm32)
  "R += (u32)IMM32 (signed 32-bit delta)"
  (declare (type u8 r) (type u32 imm32))
  (rec-mov-imm +rv64-ip0+ (sext 32 imm32))
  (rec-rv64-add r r +rv64-ip0+)
  nil)

(define-rec-guest-guards
  :ctx rec-rv64-ctx :base-mem rec-rv64-base-mem :ip0 +rv64-ip0+ :acc +rv64-t5+ :tmp +rv64-t6+ :a0 +rv64-a0+ :a1 +rv64-a1+
  :sub-imm32-in-place (unless (= base 0)
                        (rec-mov-imm +rv64-ip0+ base)
                        (rec-rv64-sub dst dst +rv64-ip0+)
                        (rec-mov-u32 dst dst))
  :sub-imm32-copy (if (= base 0)
                      (rec-mov-u32 dst src)
                      (progn (rec-mov-imm +rv64-ip0+ base)
                             (rec-rv64-sub dst src +rv64-ip0+)
                             (rec-mov-u32 dst dst)))
  :sub-imm32-gpr (unless (= base 0)
                   (rec-mov-imm +rv64-ip0+ base)
                   (rec-rv64-sub +rv64-t6+ +rv64-t6+ +rv64-ip0+))
  :add-base-u32 (rec-rv64-add h base +rv64-ip0+)
  :code-line-sub (progn (rec-mov-imm l base)
                        (rec-rv64-sub k addr l)
                        (rec-mov-u32 k k))
  :code-line-shr (rec-rv64-srli k k shift)
  :code-line-load-bnz (progn (rec-rv64-add +rv64-ip0+ l k)
                             (rec-rv64-base-mem 1 1 +rv64-ip0+ +rv64-ip0+ 0)
                             (rec-aot-emit-branch-z-skip +rv64-ip0+ 1))
  :stack-sub64 (rec-rv64-sub k h membase)
  :stack-shr64 (rec-rv64-srli k k shift)
  :stack-load-bnz (progn (rec-rv64-add +rv64-ip0+ l k)
                         (rec-rv64-base-mem 1 1 +rv64-ip0+ +rv64-ip0+ 0)
                         (rec-aot-emit-branch-z-skip +rv64-ip0+ 1))
  :xor64 (rec-rv64-xor +rv64-t5+ +rv64-t5+ +rv64-t6+)
  :xor3 (rec-rv64-xor dst a b)
  :or64 (rec-rv64-or +rv64-t5+ +rv64-t5+ +rv64-t6+)
  :guard-finish (rec-aot-emit-branch-z-skip +rv64-t5+ 1)
  :save-cell-chain (progn
                     (rec-rv64-add-sp (- +rv64-arg-frame-size+))
                     (rec-rv64-base-mem 8 0 +rv64-t2+ +rv64-sp+ +rv64-arg-save-base+)
                     (rec-rv64-base-mem 8 0 +rv64-t3+ +rv64-sp+ (+ +rv64-arg-save-base+ 8)))
  :cell-index-shift (progn (rec-rv64-sub +rv64-a1+ +rv64-t3+ +rv64-ip0+)
                           (rec-rv64-srli +rv64-a1+ +rv64-a1+ 5))
  :restore-cell-chain (progn
                        (rec-rv64-base-mem 8 1 +rv64-t2+ +rv64-sp+ +rv64-arg-save-base+)
                        (rec-rv64-base-mem 8 1 +rv64-t3+ +rv64-sp+ (+ +rv64-arg-save-base+ 8))
                        (rec-rv64-add-sp +rv64-arg-frame-size+))
  :guard-call-bnz (progn (rec-rv64 (rv64w andi :rd +rv64-ip0+ :rs1 +rv64-ret0+ :imm12 #xFF))
                         (rec-aot-emit-branch-z-skip +rv64-ip0+ 1)))

(define-rec-call-helpers
  :ctx rec-rv64-ctx :ip0 +rv64-ip0+ :ip1 +rv64-ip1+
  :save-args-fn rec-rv64-save-args :restore-args-fn rec-rv64-restore-args
  :mask-clear-fn rec-rv64-mask-clear :chain-pos-fn rec-rv64-chain-pos
  :sp-sub-arg (rec-rv64-add-sp (- +rv64-arg-frame-size+))
  :sp-add-arg (rec-rv64-add-sp +rv64-arg-frame-size+)
  :save-arg-k (rec-rv64-base-mem 8 0 r +rv64-sp+ (+ +rv64-arg-save-base+ (* 8 k)))
  :load-arg-k (rec-rv64-base-mem 8 1 (+ +rv64-a1+ k) +rv64-sp+ (+ +rv64-arg-save-base+ (* 8 k)))
  :mask-clear-branch (progn (rec-rv64-and +rv64-ip1+ +rv64-ip1+ +rv64-ip0+)
                            (rec-aot-emit-branch-z-skip +rv64-ip1+ 0))
  :load-chain-r (rec-rv64-base-mem 8 1 r +rv64-sp+ +rv64-chain-slot+)
  :load-chain-u32 (rec-rv64-base-mem 4 1 r r 0)
  :add-chain-imm (rec-rv64 (rv64w addiw :rd r :rs1 r :imm12 i))
  :chain-add-native (progn (rec-rv64-base-mem 8 1 +rv64-t2+ +rv64-sp+ +rv64-chain-slot+)
                           (rec-rv64-record-add +rv64-t2+ 16 delta 0)))

(define-rec-scalar-calls +rv64-a0+ +rv64-a1+ +rv64-a2+ +rv64-ret0+ rec-rv64-save-args rec-rv64-restore-args rec-rv64-step-continues rec-rv64-mask-clear
  :fallback-chain t :call-chain t :chain-pos rec-rv64-chain-pos)

(define-rec-zero-wait-note
  :inc-count (rec-rv64-record-add scratch 0 1 0)
  :chain-pos-fn rec-rv64-chain-pos :pos-reg +rv64-ip1+
  :store-pos (rec-rv64-base-mem 4 0 +rv64-ip1+ scratch 4))

;;; ---- ahead-of-time host hooks (aot.lisp) ------------------------------------------------------------

(define-rec-aot-branch-ops
  :cmp-npc-jne (progn (rec-mov-imm +rv64-ip0+ pc) (rec-rv64-branch-ne +rv64-ip1+ +rv64-ip0+))
  :branch-z (let ((over (rec-aot-emit-branch-z-skip reg (- 1 nz))))
              (declare (type u32 over))
              (rec-rv64-jump-raw 0)
              (rec-aot-note target kind)
              (rec-patch-rel32 over))
  :extend-ret (case kind
                (0 (rec-rv64-slli +rv64-ret0+ +rv64-ret0+ 56) (rec-rv64-srai +rv64-ret0+ +rv64-ret0+ 56))
                (1 (rec-rv64 (rv64w andi :rd +rv64-ret0+ :rs1 +rv64-ret0+ :imm12 #xFF)))
                (2 (rec-rv64-slli +rv64-ret0+ +rv64-ret0+ 48) (rec-rv64-srai +rv64-ret0+ +rv64-ret0+ 48))
                (3 (rv64-narrow +rv64-ret0+ +rv64-ret0+ 16))
                (4 (rec-rv64 (rv64w addiw :rd +rv64-ret0+ :rs1 +rv64-ret0+ :imm12 0)))
                (5 (rv64-narrow +rv64-ret0+ +rv64-ret0+ 32))))

(defun rec-aot-jump-notes () 2)

(define-rec-aot-dense-indirect
  :ctx rec-rv64-ctx :ip1 +rv64-ip1+ :a0 +rv64-a0+
  :range-check (progn
                 (rec-mov-imm +rv64-ip0+ base)
                 (rec-rv64-sub +rv64-ip0+ +rv64-ip1+ +rv64-ip0+)
                 (rec-mov-imm +rv64-t2+ (* 8 ncode))
                 (rec-rv64-branch-geu +rv64-ip0+ +rv64-t2+))
  :load-entry-zero (progn
                     (rec-rv64-srli +rv64-ip0+ +rv64-ip0+ 3)
                     (rec-rv64-slli +rv64-ip0+ +rv64-ip0+ 2)
                     (rec-rv64-aot-addr +rv64-t2+ table-sym)
                     (rec-rv64-add +rv64-t2+ +rv64-t2+ +rv64-ip0+)
                     (rec-rv64-base-mem 4 1 +rv64-t2+ +rv64-t2+ 0)
                     (rec-aot-emit-branch-z-skip +rv64-t2+ 0))
  :compute-target-inline (progn
                           (rec-rv64-aot-addr +rv64-ip0+ text-sym)
                           (rec-rv64-add +rv64-ip0+ +rv64-ip0+ +rv64-t2+)
                           (rec-rv64 (rv64w addi :rd +rv64-ip0+ :rs1 +rv64-ip0+ :imm12 (ldb (byte 12 0) -1))))
  :compute-target-stub (progn
                         (rec-rv64-aot-addr +rv64-ip0+ text-sym)
                         (rec-rv64-add +rv64-ip0+ +rv64-ip0+ +rv64-t2+)
                         (rec-rv64 (rv64w addi :rd +rv64-ip0+ :rs1 +rv64-ip0+ :imm12 (ldb (byte 12 0) (- (the (signed-byte 32) save-k) 1)))))
  :jump-target (rec-rv64-jump-reg +rv64-ip0+))

;;; ---- atomics and memory ordering (derived from core:atomic-strategy & core:order) ------------------

(defmacro rv64-atomic-ll (width rd rs1)
  (let* ((st (atomic-strategy 'isa.rv64::rv64 :op :cas :width width :order :seq-cst))
         (ll (getf st :ll)) (f (getf st :ll-fields)))
    (unless ll (error "emitrv64: no atomic LL strategy for width ~D" width))
    `(rec-rv64 (rv64w ,(insn-name ll) ,@f :rs1 ,rs1 :rd ,rd))))

(defmacro rv64-atomic-sc (width rd rs2 rs1)
  (let* ((st (atomic-strategy 'isa.rv64::rv64 :op :cas :width width :order :seq-cst))
         (sc (getf st :sc)) (f (getf st :sc-fields)))
    (unless sc (error "emitrv64: no atomic SC strategy for width ~D" width))
    `(rec-rv64 (rv64w ,(insn-name sc) ,@f :rs2 ,rs2 :rs1 ,rs1 :rd ,rd))))

(defmacro rv64-atomic-amo-dispatch (op-var width rs2 rs1 rd)
  `(case ,op-var
     ,@(loop for (code kw) in '((#x25 :add) (#x26 :and) (#x27 :or) (#x28 :xor) (t :swap))
             for st = (atomic-strategy 'isa.rv64::rv64 :op kw :width width :order :seq-cst)
             for insn = (getf st :insn)
             for f = (getf st :fields)
             do (unless (and (eq (getf st :kind) :direct) insn)
                  (error "emitrv64: no direct atomic ~S at width ~D" kw width))
             collect `(,code (rec-rv64 (rv64w ,(insn-name insn) ,@f :rs2 ,rs2 :rs1 ,rs1 :rd ,rd))))))

(defun rec-rv64-aot-atomic-subword (op wc rd val)
  "8-bit (WC 0) or 16-bit (WC 1) atomic RMW/CAS via 32-bit container LL/SC derived from
   core:atomic-strategy; byte addr in +rv64-ip0+, rb value in VAL (a scratch temp)"
  (declare (type u8 op wc rd val))
  (let ((bits (if (= wc 0) 8 16))
        (mask (if (= wc 0) #xFF #xFFFF))
        (sh (rec-temp))
        (smask (rec-temp))
        (aux (rec-temp)))
    (declare (type u8 bits sh smask aux) (type u32 mask))
    ;; sh = (ea & 3) << 3; +rv64-ip0+ = aligned word addr (ea & ~3)
    (rec-rv64 (rv64w andi :rd sh :rs1 +rv64-ip0+ :imm12 3))
    (rec-rv64-slli sh sh 3)
    (rec-rv64 (rv64w andi :rd +rv64-ip0+ :rs1 +rv64-ip0+ :imm12 (ldb (byte 12 0) -4)))
    (rec-mov-imm smask mask)
    (rec-rv64-and val val smask)
    (rec-rv64 (rv64w sll :rd val :rs1 val :rs2 sh))
    (when (= op #x24)
      (rec-rv64-and aux +rv64-a0+ smask)
      (rec-rv64 (rv64w sll :rd aux :rs1 aux :rs2 sh)))
    (rec-rv64 (rv64w sll :rd smask :rs1 smask :rs2 sh))
    (let ((again *rec-pos*) (differ 0))
      (declare (type u32 again differ))
      (rv64-atomic-ll 8 +rv64-ip1+ +rv64-ip0+)
      (if (= op #x24)
          (progn
            ;; +rv64-a0+ = old lane bits (shifted); aux = expected lane bits (shifted)
            (rec-rv64-and +rv64-a0+ +rv64-ip1+ smask)
            (setq differ (rec-rv64-branch-ne +rv64-a0+ aux))
            (rec-rv64-xor +rv64-ip1+ +rv64-ip1+ aux)
            (rec-rv64-or +rv64-ip1+ +rv64-ip1+ val)
            (rv64-atomic-sc 8 +rv64-a0+ +rv64-ip1+ +rv64-ip0+)
            (rec-rv64 (rv64-branch bne +rv64-a0+ +rv64-zr+ (wrap 64 (- again *rec-pos*))))
            (rec-mov +rv64-a0+ aux)
            (rec-patch-rel32 differ)
            (rec-rv64 (rv64w srl :rd +rv64-ip1+ :rs1 +rv64-a0+ :rs2 sh)))
          (progn
            ;; aux = old lane bits (shifted); +rv64-ip1+ = new 32-bit word
            (rec-rv64-and aux +rv64-ip1+ smask)
            (case op
              (#x29
                (rec-rv64-xor +rv64-ip1+ +rv64-ip1+ aux)
                (rec-rv64-or +rv64-ip1+ +rv64-ip1+ val))
              (#x25
                (rec-rv64-add +rv64-a0+ aux val)
                (rec-rv64-and +rv64-a0+ +rv64-a0+ smask)
                (rec-rv64-xor +rv64-ip1+ +rv64-ip1+ aux)
                (rec-rv64-or +rv64-ip1+ +rv64-ip1+ +rv64-a0+))
              (#x26
                (rec-rv64-and +rv64-a0+ aux val)
                (rec-rv64-xor +rv64-ip1+ +rv64-ip1+ aux)
                (rec-rv64-or +rv64-ip1+ +rv64-ip1+ +rv64-a0+))
              (#x27 (rec-rv64-or +rv64-ip1+ +rv64-ip1+ val))
              (t (rec-rv64-xor +rv64-ip1+ +rv64-ip1+ val)))
            (rv64-atomic-sc 8 +rv64-a0+ +rv64-ip1+ +rv64-ip0+)
            (rec-rv64 (rv64-branch bne +rv64-a0+ +rv64-zr+ (wrap 64 (- again *rec-pos*))))
            (rec-rv64 (rv64w srl :rd +rv64-ip1+ :rs1 aux :rs2 sh)))))
    (rv64-narrow +rv64-ip1+ +rv64-ip1+ bits)
    (rec-store-gpr rd +rv64-ip1+)
    (rec-temp-free aux +no-reg+)
    (rec-temp-free smask +no-reg+)
    (rec-temp-free sh +no-reg+))
  nil)

;; RVWMO keeps none; FENCE names the accesses before (PRED) and after (SUCC), R 2 and W 1. FM 8 is FENCE.TSO ([RVUNPRIV] 2.7)
(define-rec-order :keeps ()
  :barriers (((:ll) 2 (rec-rv64 (rv64w fence :fm 0 :pred 2 :succ 2 :rs1 0 :rd 0)))
             ((:ll :ls) 2 (rec-rv64 (rv64w fence :fm 0 :pred 2 :succ 3 :rs1 0 :rd 0)))
             ((:ss) 2 (rec-rv64 (rv64w fence :fm 0 :pred 1 :succ 1 :rs1 0 :rd 0)))
             ((:ls :ss) 2 (rec-rv64 (rv64w fence :fm 0 :pred 3 :succ 1 :rs1 0 :rd 0)))
             ((:ll :ls :ss) 2 (rec-rv64 (rv64w fence :fm 8 :pred 3 :succ 3 :rs1 0 :rd 0)))
             ((:ll :ls :ss :sl) 3 (rec-rv64 (rv64w fence :fm 0 :pred 3 :succ 3 :rs1 0 :rd 0)))))

(defun rec-aot-emit-atomic (op wc rd ra rb)
  "emit RV64A sequentially-consistent atomic derived from core:atomic-strategy with state flushed"
  (declare (type u8 op wc rd ra rb))
  (if (= op #x2A)
      (when (/= wc 3) (rec-rv64 (rv64w fence :fm 0 :pred 3 :succ 3 :rs1 0 :rd 0)))   ; every kind but the compiler's own
      (let ((val (rec-temp)))
        (declare (type u8 val))
        ;; load rb and (for CAS) expected rd before +rv64-ip0+ so far context offsets never clobber +rv64-ip0+
        (rec-load-gpr val rb)
        (when (= op #x24) (rec-load-gpr +rv64-a0+ rd))
        (rec-load-gpr +rv64-ip0+ ra)
        (rec-rv64-add +rv64-ip0+ (rec-reg :membase) +rv64-ip0+)
        (if (< wc 2)
            (rec-rv64-aot-atomic-subword op wc rd val)
            (progn
              (cond ((= op #x24)
                     (let ((exp (rec-temp)))
                       (declare (type u8 exp))
                       (if (= wc 2)
                           (rec-rv64 (rv64w addiw :rd exp :rs1 +rv64-a0+ :imm12 0))
                           (rec-mov exp +rv64-a0+))
                       (let ((again *rec-pos*) (differ 0))
                         (declare (type u32 again differ))
                         (if (= wc 2)
                             (rv64-atomic-ll 32 +rv64-ip1+ +rv64-ip0+)
                             (rv64-atomic-ll 64 +rv64-ip1+ +rv64-ip0+))
                         (setq differ (rec-rv64-branch-ne +rv64-ip1+ exp))
                         (if (= wc 2)
                             (rv64-atomic-sc 32 +rv64-a0+ val +rv64-ip0+)
                             (rv64-atomic-sc 64 +rv64-a0+ val +rv64-ip0+))
                         (rec-rv64 (rv64-branch bne +rv64-a0+ +rv64-zr+ (wrap 64 (- again *rec-pos*))))
                         (rec-patch-rel32 differ))
                       (rec-temp-free exp +no-reg+)))
                    ((= wc 2) (rv64-atomic-amo-dispatch op 32 val +rv64-ip0+ +rv64-ip1+))
                    (t (rv64-atomic-amo-dispatch op 64 val +rv64-ip0+ +rv64-ip1+)))
              (when (= wc 2) (rv64-narrow +rv64-ip1+ +rv64-ip1+ 32))
              (rec-store-gpr rd +rv64-ip1+)))
        (rec-temp-free val +no-reg+)))
  nil)

;;; ---- hcall FP marshaling, narrow return extension, and DEFABI C-to-CBC thunk -----------------------

(defun rec-rv64-aot-fp-ctx (load double f g)
  "FLW/FLD or FSD of F<F> at guest register G's slot in the state"
  (declare (type u8 load double f) (type u16 g))
  (let* ((off (rec-gpr-off g)) (c (rec-reg :context)) (base c) (disp off))
    (declare (type u32 off disp) (type u8 c base))
    (when (>= off 2048)
      (rec-mov-imm +rv64-ip0+ off)
      (rec-rv64-add +rv64-ip0+ c +rv64-ip0+)
      (setq base +rv64-ip0+ disp 0))
    (rec-rv64 (if (= load 1)
                  (if (= double 1) (rv64w fld :fd f :rs1 base :imm12 disp)
                      (rv64w flw :fd f :rs1 base :imm12 disp))
                  (rv64-fstore fsd f base disp))))
  nil)

(define-rec-aot-hcall-fp :rv64
  :fp-load-form (rec-rv64-aot-fp-ctx 1 double hw g)
  :fp-store-double-form (rec-rv64-aot-fp-ctx 0 1 :rf g)
  :fp-ret-single-form (progn (rec-rv64 (rv64w fmv.x.w :rd :ri :fs1 :rf))
                             (rv64-narrow :ri :ri 32)
                             (rec-store-gpr g :ri)))

(define-rec-aot-thunk :rv64
  :save-base 16
  :prologue (progn (rec-rv64-add-sp :tf-neg-fb) (rec-rv64-base-mem 8 0 :tf-link :tf-sp 0))
  :save-int (rec-rv64-base-mem 8 0 :tf-r :tf-sp :tf-off)
  :save-float (rec-rv64 (rv64-fstore fsd :tf-r :tf-sp :tf-off))
  :load-desc (rec-rv64-aot-addr :tf-a0 0)
  :load-args (rec-rv64 (rv64w addi :rd :tf-a1 :rs1 :tf-sp :imm12 :tf-sbase))
  :call (rec-rv64-call-aot 0 0)
  :return-float (rec-rv64 (rv64w fmv.d.x :fd :tf-rf :rs1 :tf-ri))
  :epilogue (progn (rec-rv64-base-mem 8 1 :tf-link :tf-sp 0)
                   (rec-rv64-add-sp :tf-fb)
                   (rec-rv64-ret)))
